//! Turning one or more `TypeSystemDocument`s into a [`Schema`], and refusing the ones that are
//! not schemas.
//!
//! # Everything happens here, once
//!
//! The builder interns, merges extensions, injects the built-in and introspection definitions,
//! resolves every type reference, runs draft §3 "Type Validation", and flattens the result into
//! the tables validation reads. A server pays for all of it at startup and nothing per request —
//! which is the whole reason the representation looks the way it does.
//!
//! # The source type stops at the door
//!
//! [`SchemaBuilder::document`] is generic over the document's source slice `S`, bounded by
//! `AsRef<[u8]>` — the bound the entire `tokora` source lattice satisfies, from `&str` through
//! `bytes::Bytes` to `HipStr`. Names are copied into the schema's own arena as they are interned,
//! so the finished [`Schema`] borrows nothing and a single builder may be fed documents with
//! *different* `S` types. The generic parameter never appears on `Schema`.

use std::{
  borrow::ToOwned,
  string::{String, ToString},
  vec,
  vec::Vec,
};

use core::alloc::Layout;

use tokora::{Parse as _, Parser, SimpleSpan, span::AsSpan};

use crate::kernel::{self as semantics, duplicates::NARROW_LIST};
use smear_parser::{
  graphql::{
    GraphQL,
    ast::{
      ConstDirective, ConstDirectives, ConstInputValue, ConstObjectField, DirectiveDefinition,
      EnumTypeDefinition, EnumValuesDefinition, FieldsDefinition, ImplementInterfaces,
      InputFieldsDefinition, InputObjectTypeDefinition, InputValueDefinition,
      InterfaceTypeDefinition, Location, Name, ObjectTypeDefinition, OperationType,
      ScalarTypeDefinition, SchemaDefinition, StringValue, Type, TypeDefinition, TypeExtension,
      TypeSystemDefinition, TypeSystemDefinitionOrExtension, TypeSystemDocument,
      TypeSystemExtension, UnionMemberTypes, UnionTypeDefinition,
    },
    error::GraphqlErrors,
    syntactic::{GraphqlLexer, type_system_document},
  },
  lexer::{error::StringValueError, string_value_len, string_value_pieces},
};

use self::{
  declared::{Args, ArgsMut, Declared},
  print::{Measure, SLOT, Unprinted},
};
use super::{
  builtin,
  error::{
    DocumentSpan, SchemaError, SchemaErrorKind, SchemaErrors, directive_coordinate, owner_path,
  },
  literal::{BuiltInScalar, FloatShape, IntShape, LiteralShape, fits_i32, is_finite},
  repr::{
    ConstKind, DefaultKind, Deprecation, DirectiveDef, DirectiveLocation, DirectiveLocations,
    DirectiveMeta, EnumValueMeta, FieldDef, FieldMeta, InputValueDef, InputValueMeta,
    MAX_DIRECTIVE_ARGUMENTS, MAX_FIELD_ARGUMENTS, MAX_SYMBOLS, MAX_WRAPPERS, NO_DEFAULT, NameIndex,
    PackedType, Range32, RootOperation, Schema, Sym, Text, TypeDef, TypeFlags, TypeId, TypeKind,
    TypeMeta, default::Node, is_name, is_reserved,
  },
};

// The canonical text of a default value, and the string escaping the introspection door shares.
// No outer doc comment, for the reason `mod.rs` records on `diagnostic`: the file's own header is
// the one fragment, so its links resolve where it is written.
pub(crate) mod print;

/// The placeholder a type reference carries until its base name is resolved.
const UNRESOLVED: TypeId = TypeId::new(u32::MAX);

/// The specified `@deprecated` directive, matched by name off the *applied* list.
///
/// By name rather than by identity, for the reason [`BuiltInScalar::from_name`] reads names: a
/// document may spell `directive @deprecated(…)` out and replace the injected definition — a
/// printed schema does — and it is still the specification's directive.
const DEPRECATED: &str = "deprecated";

/// The specified `@oneOf` directive. Matched by name, for the reason [`DEPRECATED`] is.
const ONE_OF: &str = "oneOf";

/// The specified `@specifiedBy` directive. Matched by name, for the reason [`DEPRECATED`] is.
const SPECIFIED_BY: &str = "specifiedBy";

/// The placeholder a bare `@deprecated` — one that writes no `reason` — carries until
/// [`SchemaBuilder::resolve_bare_deprecations`] gives it the reason its definition's default
/// supplies.
///
/// A placeholder because the usage is read before that definition is known: a document may
/// replace `@deprecated` further down, or in a later document, and the specified one is injected
/// only once every document has been read. The handle is one no arena issues — [`Text::NONE`]'s
/// offset, with a length `NONE` does not have — so it is never mistaken for a `null` reason, and
/// the one question anything asks of it before it is replaced, whether the element is deprecated,
/// it answers truly.
const BARE_DEPRECATION: Deprecation = Deprecation::Deprecated(Text::new(u32::MAX, 1));

// ---------------------------------------------------------------------------------------------
// interning
// ---------------------------------------------------------------------------------------------

/// The largest possible-object table this addresses, in `u64` words.
///
/// `TypeDef::possible_start` is a `u32` **word** offset into one table, so past this a composite's
/// offset wraps and `Schema::possible_objects` hands back another type's bitset. Derived from that
/// width and from nothing else. The table is held as well to what one allocation of words can
/// hold, the lower bar on a 32-bit target; an allocator that refuses memory below both aborts the
/// build, as `std`'s collections do.
const MAX_POSSIBLE_WORDS: u32 = u32::MAX;

/// The largest number of rows one flat aggregate table in a [`Schema`] may hold.
///
/// Every group of fields, input values, implemented interfaces, union members or enum values is
/// addressed by a [`Range32`] of two `u32` row offsets, and the flatten-time implementor counting
/// sort accumulates `u32` offsets of the same width. Past this limit — or, on a 32-bit target,
/// past what one allocation of a table, its parallel metadata, or its merged raw declaration list
/// can hold — the build refuses rather than wrapping or panicking. An allocator refusal below
/// those limits aborts, as `std`'s collections do.
const MAX_TABLE_ROWS: u32 = u32::MAX;

/// The larger of two sizes, usable in `const` contexts.
const fn max_size(a: usize, b: usize) -> usize {
  if a > b { a } else { b }
}

/// The most rows a flat aggregate table may hold on this target when its widest parallel table
/// stores rows of `row_bytes` bytes: [`MAX_TABLE_ROWS`], capped on a 32-bit target at what one
/// allocation of that width can hold.
const fn max_table_rows(row_bytes: usize) -> u32 {
  let limit = semantics::interner::MAX_ALLOCATION_BYTES / row_bytes;
  if limit < MAX_TABLE_ROWS as usize {
    limit as u32
  } else {
    MAX_TABLE_ROWS
  }
}

/// Per-table row ceilings enforced during [`SchemaBuilder::flatten`].
///
/// Passed as a parameter rather than read from constants inside so unit tests can stand at each
/// table's exact boundary — acceptance at the largest representable end and typed refusal one row
/// past it — without allocating four billion rows.
#[derive(Debug, Clone, Copy)]
struct TableLimits {
  fields: u32,
  inputs: u32,
  input_field_ranks: u32,
  input_attention: u32,
  interfaces: u32,
  members: u32,
  enum_values: u32,
  implementors: u32,
}

impl TableLimits {
  /// The shipped ceilings: [`MAX_TABLE_ROWS`] (`u32::MAX`) on 64-bit targets, and on 32-bit
  /// targets the smaller of `u32::MAX` and what one allocation of the table or its parallel
  /// metadata can hold.
  const DEFAULT: Self = Self {
    fields: max_table_rows(max_size(
      max_size(
        core::mem::size_of::<FieldDef>(),
        core::mem::size_of::<FieldMeta>(),
      ),
      core::mem::size_of::<u32>(),
    )),
    inputs: max_table_rows(max_size(
      max_size(
        core::mem::size_of::<InputValueDef>(),
        core::mem::size_of::<InputValueMeta>(),
      ),
      core::mem::size_of::<u32>(),
    )),
    input_field_ranks: max_table_rows(core::mem::size_of::<u32>()),
    input_attention: max_table_rows(core::mem::size_of::<u32>()),
    interfaces: max_table_rows(max_size(
      core::mem::size_of::<TypeId>(),
      core::mem::size_of::<u32>(),
    )),
    members: max_table_rows(core::mem::size_of::<TypeId>()),
    enum_values: max_table_rows(max_size(
      max_size(
        core::mem::size_of::<Sym>(),
        core::mem::size_of::<EnumValueMeta>(),
      ),
      core::mem::size_of::<u32>(),
    )),
    implementors: max_table_rows(core::mem::size_of::<u32>()),
  };

  /// Clamps every field to [`Self::DEFAULT`] so even an injected limit on a 32-bit target cannot
  /// exceed what one allocation of the table or its parallel metadata can hold.
  #[inline]
  const fn clamped(self) -> Self {
    const fn min_u32(a: u32, b: u32) -> u32 {
      if a < b { a } else { b }
    }
    Self {
      fields: min_u32(self.fields, Self::DEFAULT.fields),
      inputs: min_u32(self.inputs, Self::DEFAULT.inputs),
      input_field_ranks: min_u32(self.input_field_ranks, Self::DEFAULT.input_field_ranks),
      input_attention: min_u32(self.input_attention, Self::DEFAULT.input_attention),
      interfaces: min_u32(self.interfaces, Self::DEFAULT.interfaces),
      members: min_u32(self.members, Self::DEFAULT.members),
      enum_values: min_u32(self.enum_values, Self::DEFAULT.enum_values),
      implementors: min_u32(self.implementors, Self::DEFAULT.implementors),
    }
  }
}

const _: () = {
  // Per-type `Range32` offset tables (`input_rank_of`, `input_attention_of`) are bounded by
  // `types: Vec<TypeDef>` so they cannot exceed a single allocation on 32-bit targets.
  assert!(core::mem::size_of::<Range32>() <= core::mem::size_of::<TypeDef>());
};

/// The growable half of the name arena.
///
/// The finished [`Schema`] keeps `strings` and `spans` and a probe-only [`NameIndex`]; this map
/// exists only while building, which is why the schema has no hash map in it at all.
///
/// # What a build makes of a refusal
///
/// [`SchemaBuilder::finish`] reads [`Interner::refused`] as the build's refusal, and
/// [`SchemaErrorKind::TooManyInternedBytes`] is what a build past
/// [`MAX_ARENA_BYTES`](semantics::interner::MAX_ARENA_BYTES) sees, or on a 32-bit target past what
/// one allocation of the arena's tables can hold: the ceilings turn both rows of the
/// [`semantics::interner::Interner`] header into it.
///
/// The build is over by the time anything reads the placeholder a refused intern answers with:
/// [`SchemaBuilder::finish`] turns a refusal into [`SchemaErrorKind::TooManyInternedBytes`] before
/// the §3 passes run, so the collisions a shared placeholder would make are never reported.
///
/// **[`MAX_ARENA_SYMBOLS`](semantics::interner::MAX_ARENA_SYMBOLS) is not [`MAX_SYMBOLS`].** That
/// is the bound [`NameIndex::build`] can *index*, it is `1 << 30`, and `flatten` still refuses
/// against it as [`SchemaErrorKind::TooManyNames`]. The arena's is the bound a `Sym` can
/// *address*, which is the cast's own question.
type Interner = semantics::interner::Interner<Sym>;

// Here and not beside `Sym` in `repr/name.rs`, because `tests/smear-noatomic` compiles `repr/`
// alone through `#[path]`, and `semantics` does not exist there.
impl semantics::interner::Symbol for Sym {
  #[inline]
  fn from_index(index: u32) -> Self {
    Self::new(index)
  }

  #[inline]
  fn index(self) -> u32 {
    self.get()
  }
}

// ---------------------------------------------------------------------------------------------
// the text arena
// ---------------------------------------------------------------------------------------------

/// The largest text arena a build fills, in bytes.
///
/// A [`Text`] addresses its string by a `u32` offset and length, and [`Text::NONE`] is the offset
/// `u32::MAX`, so the arena stops one byte short of it and no string it issues can start at the
/// sentinel. The interval is [`MAX_ARENA_BYTES`](semantics::interner::MAX_ARENA_BYTES)'s — a
/// parsed document's strings are disjoint tokens of a source this workspace addresses with `u32`
/// spans, so only an assembled tree comes near it — and so is the refusal,
/// [`SchemaErrorKind::TooManyInternedBytes`].
const MAX_TEXT_BYTES: u32 = u32::MAX - 1;

/// The growable half of the schema's text arena: every string the finished [`Schema`] keeps.
///
/// Descriptions, deprecation reasons, `specifiedByURL`s and the canonical text of each default, in
/// the order the documents and then the built-ins are read, and last the one reason every bare
/// `@deprecated` shares. The finished schema takes the whole `String` as its arena, so every byte
/// here is a byte draft §4 returns; nothing else is written, except for what a definition or an
/// extension carried when the build then drops it — a duplicate, or an extension it cannot apply
/// — which refuses the build anyway.
///
/// # What bounds it
///
/// A parsed document's strings are disjoint tokens and none decodes to more than it spells; a
/// printed default adds a space per separator and an escape per control character, so a parsed
/// document's arena is a small multiple of its source at worst. An assembled tree has no such
/// bound — a cloned leaf costs its bytes again in every default it sits in, the shape [`RawShape`]
/// measures for the literal arena — and [`MAX_TEXT_BYTES`] is what bounds that, refusing rather
/// than wrapping, as [`Interner`] does.
struct TextArena {
  text: String,
  /// Set when a string would have carried the arena past its ceiling, or the walk that keeps a
  /// default was refused at a limit, and read by [`SchemaBuilder::finish`] as the build's refusal.
  refused: bool,
  /// The most bytes the arena may hold: [`MAX_TEXT_BYTES`], which only a test lowers, to stand at a
  /// ceiling it can afford through the builder's own doors.
  ceiling: u32,
}

impl Default for TextArena {
  fn default() -> Self {
    Self {
      text: String::new(),
      refused: false,
      ceiling: MAX_TEXT_BYTES,
    }
  }
}

impl core::fmt::Debug for TextArena {
  /// The arena's shape, never its contents, for the reason [`Interner`]'s `Debug` gives.
  fn fmt(&self, f: &mut core::fmt::Formatter<'_>) -> core::fmt::Result {
    f.debug_struct("TextArena")
      .field("bytes", &self.text.len())
      .field("refused", &self.refused)
      .finish()
  }
}

impl TextArena {
  /// Makes room for `len` more bytes and answers the [`Text`] that will name them — where they
  /// start and how long they are — or refuses at the ceiling.
  ///
  /// Asked before anything is written, so a refusal leaves the arena as it was, and the room is
  /// reserved from the length about to be written — one growth at most per string, and none when
  /// [`SchemaBuilder::inject`] has already reserved the built-ins' share.
  fn admit(&mut self, len: usize) -> Option<Text> {
    self.admit_within(len, self.ceiling)
  }

  /// [`TextArena::admit`] with the ceiling supplied, for the reason [`Interner::intern_within`]
  /// takes its two: a test can stand at a ceiling it can afford, and this is the whole mechanism.
  ///
  /// The arena's limit is the ceiling and what one allocation can hold, the lower bar on a 32-bit
  /// target, where one allocation stops at `isize::MAX`, inside what a `u32` offset addresses. The
  /// room is reserved as [`grown_capacity`](semantics::interner::grown_capacity) sizes it, so that
  /// no growth below the limit can overflow capacity.
  fn admit_within(&mut self, len: usize, max_bytes: u32) -> Option<Text> {
    let Some(text) = self.bound(len, max_bytes) else {
      self.refused = true;
      return None;
    };
    // A piece that fits the room already held, which is most of them, grows nothing.
    if self.text.capacity() - self.text.len() < len {
      let limit = (max_bytes as usize).min(semantics::interner::MAX_ALLOCATION_BYTES);
      let target =
        semantics::interner::grown_capacity(self.text.len(), self.text.capacity(), len, 8, limit);
      self.text.reserve_exact(target - self.text.len());
    }
    Some(text)
  }

  /// Whether `len` more bytes would be admitted: [`TextArena::admit`]'s check, asked without
  /// reserving anything, so that a caller writing to two destinations can ask both before either
  /// grows.
  fn has_room(&self, len: usize) -> bool {
    self.bound(len, self.ceiling).is_some()
  }

  /// The [`Text`] `len` more bytes would take: `None` once the arena has refused, past `max_bytes`,
  /// and past what one allocation can hold on this target.
  fn bound(&self, len: usize, max_bytes: u32) -> Option<Text> {
    let start = self.text.len();
    let end = start.checked_add(len)?;
    match (u32::try_from(start), u32::try_from(end)) {
      (Ok(first), Ok(last))
        if !self.refused && last <= max_bytes && Layout::array::<u8>(end).is_ok() =>
      {
        Some(Text::new(first, last - first))
      }
      _ => None,
    }
  }

  /// Appends the value a `StringValue` spelling denotes.
  ///
  /// [`Text::NONE`] when the arena is full, which [`SchemaBuilder::finish`] reports for the build.
  ///
  /// # One walk, nearly always
  ///
  /// A value is never longer than its spelling: every escape is longer than the character it stands
  /// for, and a block string's dedent and joined terminators only remove bytes. So when the arena
  /// already has room for the whole spelling, the value is written straight into it, with no sizing
  /// walk and nothing to reserve — every string the built-ins inject until the last few of their
  /// exact reservation, and every string a document carries between two of the arena's doublings.
  /// Only a string that may not fit is sized first, so that the one growth it costs, and the
  /// ceiling it is held to, are its exact length's.
  fn string(&mut self, spelling: &[u8]) -> Result<Text, StringValueError> {
    let start = self.text.len();
    // The capacity test first: it bounds the sum below, so neither side can overflow.
    if !self.refused
      && self.text.capacity() - start >= spelling.len()
      && start + spelling.len() <= self.ceiling as usize
    {
      if let Err(error) = string_value_pieces(spelling, |piece| {
        self.text.push_str(piece);
        Ok(())
      }) {
        self.text.truncate(start);
        return Err(error);
      }
      // Both fit a `u32`: the value ends at or before the ceiling.
      return Ok(Text::new(start as u32, (self.text.len() - start) as u32));
    }
    let len = string_value_len(spelling)?;
    let Some(text) = self.admit(len) else {
      return Ok(Text::NONE);
    };
    // Cannot refuse: the sizing walk above read the same spelling and accepted it.
    string_value_pieces(spelling, |piece| {
      self.text.push_str(piece);
      Ok(())
    })?;
    Ok(text)
  }

  /// Appends text that is already what the arena keeps: a piece of a default's canonical text, as
  /// the walk that keeps the default puts it, or the reason a bare `@deprecated` shares, copied
  /// from the default tables.
  ///
  /// [`Text::NONE`] when the arena is full, as [`TextArena::string`].
  fn copy(&mut self, text: &str) -> Text {
    let Some(handle) = self.admit(text.len()) else {
      return Text::NONE;
    };
    self.text.push_str(text);
    handle
  }
}

/// The most nodes the default tables hold: within `u32`, so that every child range ends within the
/// width, and within what one allocation of nodes can hold, the lower bar on a 32-bit target. The
/// count may reach `u32::MAX` while every root's index stays below it, and so below
/// [`NO_DEFAULT`].
const MAX_DEFAULT_NODES: usize = {
  let nodes = semantics::interner::MAX_ALLOCATION_BYTES / core::mem::size_of::<Node>();
  if nodes < u32::MAX as usize {
    nodes
  } else {
    u32::MAX as usize
  }
};

/// The most bytes of string values the default tables hold: within `u32`, which addresses them,
/// and within what one allocation can hold.
const MAX_DEFAULT_STRING_BYTES: usize = {
  let bytes = semantics::interner::MAX_ALLOCATION_BYTES;
  if bytes < u32::MAX as usize {
    bytes
  } else {
    u32::MAX as usize
  }
};

/// The growable half of the schema's default tables: every declared default's values, and each
/// string's value, decoded.
///
/// Each default is one contiguous run of [`Node`]s, its root first and then each list's or object's
/// children as one run after their parent. A string's node ranges into `strings`; every other
/// node's range, and each object field's name, is the canonical text the text arena already
/// holds, so nothing is copied. [`print::keep`] writes all three in one walk, and the finished
/// [`Schema`] takes the two tables whole.
///
/// A dropped definition's defaults stay, as its text stays in the arena: every build that drops a
/// definition is refused, so no finished schema holds one.
struct DefaultTables {
  nodes: Vec<Node>,
  strings: String,
  /// The most nodes the tables may hold: [`MAX_DEFAULT_NODES`], which only a test lowers.
  node_limit: usize,
  /// The most string bytes they may hold: [`MAX_DEFAULT_STRING_BYTES`], which only a test lowers.
  string_limit: usize,
}

impl Default for DefaultTables {
  fn default() -> Self {
    Self {
      nodes: Vec::new(),
      strings: String::new(),
      node_limit: MAX_DEFAULT_NODES,
      string_limit: MAX_DEFAULT_STRING_BYTES,
    }
  }
}

impl core::fmt::Debug for DefaultTables {
  /// The tables' shape, never their contents, for the reason [`Interner`]'s `Debug` gives:
  /// `SchemaBuilder`'s `Debug` reaches them, and a default's width is the caller's.
  fn fmt(&self, f: &mut core::fmt::Formatter<'_>) -> core::fmt::Result {
    f.debug_struct("DefaultTables")
      .field("nodes", &self.nodes.len())
      .field("strings", &self.strings.len())
      .finish()
  }
}

impl DefaultTables {
  /// Whether `nodes` more nodes and `strings` more string bytes would fit under the limits, asked
  /// without reserving anything.
  fn has_room(&self, nodes: usize, strings: usize) -> bool {
    self
      .nodes
      .len()
      .checked_add(nodes)
      .is_some_and(|len| len <= self.node_limit)
      && self
        .strings
        .len()
        .checked_add(strings)
        .is_some_and(|len| len <= self.string_limit)
  }

  /// Reserves a run of `count` slots and answers where it starts, or `None` past the node limit,
  /// which is asked before anything grows.
  fn reserve(&mut self, count: usize) -> Option<u32> {
    let first = self.nodes.len();
    let end = first
      .checked_add(count)
      .filter(|end| *end <= self.node_limit)?;
    semantics::interner::reserve_within(&mut self.nodes, count, self.node_limit);
    self.nodes.resize(end, SLOT);
    // Below the node limit, which is within `u32`.
    Some(first as u32)
  }

  /// Appends a piece of a string's value, or answers `false` past the string limit, which is asked
  /// before anything grows.
  fn push_str(&mut self, piece: &str) -> bool {
    let len = self.strings.len();
    if !len
      .checked_add(piece.len())
      .is_some_and(|end| end <= self.string_limit)
    {
      return false;
    }
    if self.strings.capacity() - len < piece.len() {
      let target = semantics::interner::grown_capacity(
        len,
        self.strings.capacity(),
        piece.len(),
        8,
        self.string_limit,
      );
      self.strings.reserve_exact(target - len);
    }
    self.strings.push_str(piece);
    true
  }

  /// The value of the string default whose root is at `root`, decoded: the one read the build
  /// makes of a default before any [`Schema`] exists, for the reason a bare `@deprecated` shares.
  /// `None` for a root of another kind, and for [`NO_DEFAULT`].
  fn string_value(&self, root: u32) -> Option<&str> {
    let node = self
      .nodes
      .get(root as usize)
      .filter(|node| node.kind == ConstKind::String)?;
    self
      .strings
      .get(node.span.start() as usize..node.span.end() as usize)
  }
}

/// The first directive a written list applies under `name`.
///
/// By name, for the reason [`DEPRECATED`] is: the specified directives keep their meaning when a
/// document spells their definitions out.
fn applied<'a, S>(
  directives: Option<&'a ConstDirectives<S>>,
  name: &str,
) -> Option<&'a ConstDirective<S>>
where
  S: AsRef<[u8]>,
{
  directives?
    .directives()
    .iter()
    .find(|directive| directive.name().source().as_ref() == name.as_bytes())
}

/// The value one usage writes for the argument `name`.
fn argument<'a, S>(directive: &'a ConstDirective<S>, name: &[u8]) -> Option<&'a ConstInputValue<S>>
where
  S: AsRef<[u8]>,
{
  directive
    .arguments()?
    .arguments()
    .iter()
    .find(|argument| argument.name().source().as_ref() == name)
    .map(|argument| argument.value())
}

// ---------------------------------------------------------------------------------------------
// the owned intermediate model
// ---------------------------------------------------------------------------------------------

/// An interned name with the position and document it was read from.
#[derive(Debug, Clone, Copy)]
struct Located {
  sym: Sym,
  span: SimpleSpan,
  document: u32,
}

/// The head of an owner path: a name the arena holds, or the `schema` definition, which has none.
#[derive(Debug, Clone, Copy)]
enum Head {
  Schema,
  Named(Sym),
}

/// Where a §3 diagnostic is reported, held as symbols and rendered only if one is reported.
///
/// # Why not the `String` it prints as
///
/// Every owner path §3 prints is a type or directive name, then at most a member of it, then at
/// most an argument of that member, and — for a directive *usage* — the `@name` that keeps a
/// usage's arguments from reading as the element's own. Four symbols say all of them.
///
/// Building the `String` instead costs an allocation and a copy per *candidate*, and the passes
/// have far more candidates than diagnostics: an empty build injects ninety-odd built-in items and
/// reports nothing about any of them. `validate_directive_usages` cost 6.4 µs on a schema with
/// zero directive usages, all of it owner and path strings built before the empty list was
/// looked at.
#[derive(Debug, Clone, Copy)]
struct Coordinate {
  head: Head,
  member: Option<Sym>,
  argument: Option<Sym>,
  /// The `@name` a directive *usage*'s coordinate ends with.
  directive: Option<Sym>,
}

impl Coordinate {
  const fn schema() -> Self {
    Self {
      head: Head::Schema,
      member: None,
      argument: None,
      directive: None,
    }
  }

  const fn named(head: Sym) -> Self {
    Self {
      head: Head::Named(head),
      member: None,
      argument: None,
      directive: None,
    }
  }

  /// The same owner, one segment deeper: a field of a type, or an argument of a field.
  const fn then(self, segment: Sym) -> Self {
    match (self.member, self.argument) {
      (None, _) => Self {
        member: Some(segment),
        ..self
      },
      (Some(_), None) => Self {
        argument: Some(segment),
        ..self
      },
      // Unreachable: no §3 owner is four names deep. Deepening a full path would silently drop a
      // segment, so the last one wins rather than vanishing.
      (Some(_), Some(_)) => Self {
        argument: Some(segment),
        ..self
      },
    }
  }

  /// The coordinate of a directive *usage* written on this element.
  const fn at_directive(self, directive: Sym) -> Self {
    Self {
      directive: Some(directive),
      ..self
    }
  }
}

/// Which input-value list a check is looking at, since it cannot hold a borrow of one.
#[derive(Debug, Clone, Copy)]
enum ArgumentsOf {
  /// The arguments of one field.
  Field(FieldOf),
  /// The arguments of the directive definition at this index.
  Directive(usize),
}

/// Which directive-usage list a check is looking at, for the reason [`ArgumentsOf`] exists.
#[derive(Debug, Clone, Copy)]
enum DirectivesOf {
  Schema,
  /// The usages on the type at this index.
  Type(usize),
  /// The usages on one field.
  Field(FieldOf),
  /// The usages on one argument of a field.
  FieldArgument(FieldArgumentOf),
  /// The usages on one field of an input object.
  InputField(FieldOf),
  /// The usages on one value of an enum.
  EnumValue(EnumValueOf),
  /// The usages on the directive definition at this index.
  Directive(usize),
  /// The usages on one argument of a directive definition.
  DirectiveArgument(DirectiveArgumentOf),
}

/// One field of a type, by position: [`ArgumentsOf::Field`]'s payload, and the payload of
/// [`DirectivesOf::Field`] and [`DirectivesOf::InputField`] too, which read the same two indices.
#[derive(Debug, Clone, Copy)]
struct FieldOf {
  /// The index of the type.
  ty: usize,
  /// The index of the field in the type's list: its fields, or its input fields.
  field: usize,
}

/// One argument of a field, by position: [`DirectivesOf::FieldArgument`]'s payload.
#[derive(Debug, Clone, Copy)]
struct FieldArgumentOf {
  /// The index of the type.
  ty: usize,
  /// The index of the field in the type's fields.
  field: usize,
  /// The index of the argument in the field's arguments.
  arg: usize,
}

/// One value of an enum, by position: [`DirectivesOf::EnumValue`]'s payload.
#[derive(Debug, Clone, Copy)]
struct EnumValueOf {
  /// The index of the type.
  ty: usize,
  /// The index of the value in the type's enum values.
  value: usize,
}

/// One argument of a directive definition, by position: [`DirectivesOf::DirectiveArgument`]'s
/// payload.
#[derive(Debug, Clone, Copy)]
struct DirectiveArgumentOf {
  /// The index of the directive definition.
  directive: usize,
  /// The index of the argument in the definition's arguments.
  arg: usize,
}

/// What one declared argument list's three §3.6.1 rules are called.
///
/// A field's arguments and a directive definition's are the same three rules read twice, under six
/// names: draft §3.6.1(2.1) uniqueness, (2.2) the reserved prefix and (2.4.2) "must be an input
/// type". The caller supplies the names its half of the specification uses, and they travel as one
/// value for the reason [`Blame`] does — three parameters that are always passed together are one
/// parameter.
#[derive(Debug, Clone, Copy)]
struct ArgumentRules {
  duplicate: SchemaErrorKind,
  reserved: SchemaErrorKind,
  not_input: SchemaErrorKind,
}

/// What a failing literal is reported as, in symbols rather than in text.
#[derive(Debug, Clone, Copy)]
struct Blame {
  owner: Coordinate,
  subject: Sym,
  /// What the caller wants "this literal does not fit" called. See
  /// [`check_const_value`](SchemaBuilder::check_const_value).
  mismatch: SchemaErrorKind,
  document: u32,
}

/// The graph node a type reference reaches, dropped when the reference never resolved.
///
/// See [`SchemaBuilder::cyclic_directives`] for what the offset addresses.
fn push_type(base: TypeId, first_type_node: u32, reaches: &mut Vec<u32>) {
  if base != UNRESOLVED {
    reaches.push(first_type_node + base.get());
  }
}

/// [`semantics::duplicates::Duplicates`] over [`Sym`]: the index every duplicate-name rule in this
/// file reads.
///
/// # The shape this replaces
///
/// Every duplicate-name rule in draft §3 asks "was this name already written in this list", and
/// the obvious way to answer it is to keep the names written so far and scan them:
/// `seen.iter().find(|(sym, _)| *sym == name)`. That was written eight times in this file, and
/// **one** of the eight has a ceiling on it — [`MAX_FIELD_ARGUMENTS`] and
/// [`MAX_DIRECTIVE_ARGUMENTS`] hold a *declared* argument list at sixty-four. Nothing bounds a
/// type's fields, its `implements` list, a union's members, an enum's values, an input object's
/// fields, the directives written at one location, or the arguments written at one usage, so on
/// each of those seven the scan is `Θ(list²)` over a width the document chooses.
///
/// A ceiling is the wrong instrument there, and it is the argument that chose one for the
/// argument lists read the other way round: four-figure enum-value and field lists are ordinary
/// in real schemas, so a number that refuses them refuses valid input. What is wrong is not the
/// width, it is the cost per unit of width. Measured on `type Query` with N one-argument fields,
/// `Schema::build` alone with the parse outside the clock: 0.639 ms at 1 k, 3.749 at 4 k, 44.128
/// at 16 k and **585.305 at 64 k** — top-step exponent 1.86, against 127.577 ms for a control
/// spreading the same declarations over N types with every list length one. al8n/smear#198.
///
/// # Why the diagnostic does not move
///
/// Sorting the *pair* is what keeps the diagnostic still: [`SchemaBuilder::push_related`] relates
/// a duplicate to the span of the **first** occurrence, and these rules report in source order, so
/// an index that resolved `first` by whatever the sort put in front would move a blessed
/// diagnostic while looking like a cost change.
///
/// # Not a hash map
///
/// The finished [`Schema`] deliberately holds no hash map at all — see [`Interner`], which is the
/// one in the workspace and exists only while building.
type Duplicates = semantics::duplicates::Duplicates<Sym>;

/// The position of a name in one type's field list, asked by a name from a *different* list.
///
/// # Why this is not [`Duplicates`], which is the neighbouring question
///
/// [`Duplicates`] is addressed by **position**: `first(position, name)` answers "did an earlier
/// position of *this* list write this name", and its sorted index is one entry per position with
/// the names already discarded. Draft §3.6.1's conformance pass asks the other question — "which
/// position of the *implementor's* list wrote the name this *interface* field carries" — and the
/// sorted pairs that built that index are gone by the time it could be asked. So the type is not
/// reusable here, and neither is its `Vec<u32>`.
///
/// # What it replaces
///
/// `model.types[index].fields.iter().position(..)`, restarted for every interface field. A valid
/// interface and object with the same `N` fields in source order did `N(N+1)/2` symbol
/// comparisons, and **nothing bounds a field list** — the argument [`NARROW_LIST`] already makes
/// about enum values and fields is that four-figure lists are ordinary, so a ceiling here would
/// refuse valid documents rather than bound the scan. Fitted at 1.83 in the exponent over
/// 1 k–64 k and 2.00 over the top step of that ladder, 1.507 s at 64 k, on a document
/// `Schema::build` **accepts**; 1.03 and 40 ms with the list indexed. al8n/smear#198.
///
/// # A table indexed by [`Sym`], which [`Duplicates`] rejected for a reason that is not this site's
///
/// That header rules the shape out because it "does not survive the nesting": a field list is
/// walked *around* its arguments' lists, so one slot per symbol shared across a nested pair has
/// the inner list erase the outer's record of the same name. This pass nests no second field
/// index inside the first — it holds one implementor's list while reading interface *names* —
/// so the condition that shape fails under is absent, and what is left is `O(1)` per lookup
/// against the sorted index's `O(log N)`, over one table for the whole pass instead of one
/// allocation per implementing type.
///
/// The table is put back rather than reallocated, and [`Positions::drop`] is what puts it back:
/// a slot left set would answer the *next* type's lookup with a position in a list that type
/// does not have, which is a wrong span on a diagnostic rather than a cost.
///
/// # If you change this, a fixture dump will not tell you
///
/// The first-occurrence rule below was proved by *planting its negation* — recording the last
/// occurrence instead — and the twenty hand-written fixtures this branch had used twice, **wide
/// ones written for exactly this property included**, came back byte-identical. A duplicate field
/// name is benign for every rule here unless the two occurrences differ in a way some rule reads,
/// and hand-picking a fixture that satisfies that is harder than it looks.
///
/// What caught it was four thousand *derived* schemas: 320 923 diagnostics across eighteen kinds,
/// of which the plant moved 197 804 lines. So the instrument for a change here is a derived
/// corpus diffed against the previous commit's binary, not a fixture list — and the plant is what
/// says the corpus can see the change at all. al8n/smear#198.
enum Positions<'f, 's> {
  /// At or below [`NARROW_LIST`]: the scan, whose cost per lookup the ceiling on that constant is
  /// what bounds, exactly as the argument lists' scan is bounded.
  Scan(&'f [RawField]),
  /// Past it: `Sym` to the first position of `fields` that wrote it, [`Positions::ABSENT`]
  /// everywhere else, over a table sized to the whole symbol space.
  Index(IndexedPositions<'f, 's>),
}

/// A wide field list and the table that says where each of its names first sits:
/// [`Positions::Index`]'s payload.
struct IndexedPositions<'f, 's> {
  /// The list the table indexes.
  fields: &'f [RawField],
  /// `Sym` to the first position of `fields` that wrote it, [`Positions::ABSENT`] everywhere else.
  of_sym: &'s mut [u32],
}

impl<'f, 's> Positions<'f, 's> {
  /// No position wrote this name. Not a position a document can reach: a field needs bytes, a
  /// span is a `u32`, so a list of `u32::MAX` fields does not fit in a document this crate can
  /// address.
  const ABSENT: u32 = u32::MAX;

  /// Resolves one type's field list, borrowing the pass's table only when the list is wide
  /// enough to want it. `symbols` is the interner's width, which is what the table is addressed
  /// by; it is grown once, on the first wide list, and never for a schema that has none.
  fn over(fields: &'f [RawField], symbols: usize, of_sym: &'s mut Vec<u32>) -> Self {
    if fields.len() <= NARROW_LIST {
      return Self::Scan(fields);
    }
    if of_sym.len() < symbols {
      of_sym.resize(symbols, Self::ABSENT);
    }
    for (at, field) in fields.iter().enumerate() {
      let slot = &mut of_sym[field.name.sym.get() as usize];
      // First occurrence wins, which is what the scan answered. A type that writes one name twice
      // is a `DuplicateFieldName` already, and the span every rule below blames is the first
      // one's; letting the second overwrite it would move a blessed diagnostic while looking
      // like a cost change.
      if *slot == Self::ABSENT {
        *slot = at as u32;
      }
    }
    Self::Index(IndexedPositions { fields, of_sym })
  }

  /// The first position that wrote `name`, or `None`.
  fn of(&self, name: Sym) -> Option<usize> {
    match self {
      Self::Scan(fields) => fields.iter().position(|field| field.name.sym == name),
      Self::Index(IndexedPositions { of_sym, .. }) => match of_sym[name.get() as usize] {
        Self::ABSENT => None,
        at => Some(at as usize),
      },
    }
  }
}

impl Drop for Positions<'_, '_> {
  /// Clears exactly the slots this list wrote, which is `O(fields)` and not `O(symbols)`.
  fn drop(&mut self) {
    let Self::Index(IndexedPositions { fields, of_sym }) = self else {
      return;
    };
    for field in *fields {
      of_sym[field.name.sym.get() as usize] = Self::ABSENT;
    }
  }
}

/// The first position of a name in one **written** list — a literal's own entries — asked by names
/// from the declaration the reader is walking at the same time.
///
/// # Why this is neither [`Duplicates`] nor [`Positions`], which are the two neighbours
///
/// [`Duplicates`] is addressed by **position** and its sorted index has discarded the names, so it
/// cannot answer "which position of *this* list holds the name that *other* list carries" at all.
/// [`Positions`] answers exactly that question, and its payload is one slot per [`Sym`] over the
/// whole symbol space — the shape [`Duplicates`]'s header rules out because it "does not survive
/// the nesting", and which [`Positions`] takes only because draft §3.6.1's conformance pass holds
/// one implementor's list at a time and nests no second index inside it.
///
/// A value per list rather than a table, because what these index is a **literal**: its entries
/// belong to the one node that wrote them, so there is nothing for a table to be keyed by. The
/// *declaration* side is the half that is a function of a type, and [`DeclaredNames`] is that half
/// — which is also where the nesting hazard went. [`Positions`]'s payload could not have served
/// either: one slot per [`Sym`] over the whole symbol space is a `&mut` scratch, and the checks
/// that read literals run over [`Model`], the read-only half that carries no scratch to clear.
///
/// So this is one value per list, made out of the sorted pairs [`Duplicates`] already uses, built
/// where the list is read and dropped before the frame that read it returns.
///
/// # Sorting the pair, so `first` is still the first
///
/// Equal names order by ascending position, so the head of a run is the first occurrence and not
/// merely one of them — which is the answer [`Iterator::find`] gave. A type that writes one input
/// field twice is a `DuplicateInputFieldName` already, and a literal that writes one entry twice is
/// checked against the same declaration both times; resolving either by whatever the sort put in
/// front would move a blessed diagnostic while looking like a cost change.
///
/// # The switch is on the number of *asks*, not on the length of the list
///
/// [`Duplicates`] and [`Positions`] both switch on the list they index, because there those two
/// numbers are the same one. Here they are not: `Q` lookups into a list of `D` names cost `Q × D`
/// scanned and `D log D + Q log D` indexed, so the sort pays for itself once `Q` passes `log D` —
/// and it *loses* on a wide declared list asked one question, which is an ordinary small literal
/// offered to a wide input object. [`NARROW_LIST`] is the threshold on `Q` for the reason it is the
/// threshold anywhere else: below it the scan costs a constant times the list, which is the walk
/// the caller was making regardless.
///
/// # What it replaces
///
/// `fields.iter().any(..)`, restarted for every required field an input object declares — draft
/// 5.6.4's SDL twin, `Θ(literal × required)` — and the same scan asked the other way round in
/// [`SchemaBuilder::validate_input_object_default_cycles`], which reads one map node once per
/// declared field. `input Wide` with `N` fields and one default writing those same `N` entries is
/// `O(N)` of source, and both were `Θ(N²)` on it: 1.98 in the exponent over 1 k–64 k, 2.02 over the
/// top step, **3.197 s** at 64 k — on a schema `Schema::build` **accepts**. Indexed, the ladder is
/// 0.99 and **42 ms** at 64 k; read off a low end near one millisecond, so carried out to 256 k
/// where the floor cannot be what is being measured: 1.12 over 64 k–256 k, 196 ms.
///
/// Draft 5.6.2's twin — `declared.iter().find(..)`, restarted for every field the literal writes —
/// was the third, and is [`DeclaredNames`]'s: a scan over the *declaration* is a question one table
/// per type answers for every literal at once, and a value per list answered it once per literal
/// and once per nesting level.
///
/// That second reader is **gone**, and not because the index was slow. Asking a map node once per
/// declared field is the shape whose count is a product, and no index makes a product linear:
/// [`SchemaBuilder::validate_input_object_default_cycles`] now reads a literal the way
/// [`SchemaBuilder::check_const_value`] reads one — entry first, resolved against the declaration
/// through [`DeclaredNames`]. What is left here is the required-field pass, which asks one
/// literal `Θ(required)` questions and is a value per list for the reason above. al8n/smear#198.
enum Names {
  /// At or below [`NARROW_LIST`] asks: the scan, whose per-lookup cost that ceiling is what bounds,
  /// exactly as it bounds the declared argument lists'.
  Scan,
  /// Past it: the names sorted once, so membership is a binary search.
  Sorted(Vec<Sym>),
}

/// A name and the position of the list entry that wrote it.
///
/// Ordered by name, and by position among equal names — the field order is the key order, so the
/// derived `Ord` is the sort [`DeclaredNames`] relies on for `first`.
#[derive(Debug, Clone, Copy, PartialEq, Eq, PartialOrd, Ord)]
struct NamePosition {
  /// The name the entry wrote.
  name: Sym,
  /// The entry's position in its list.
  position: u32,
}

impl Names {
  /// Indexes one list of `len` entries, `name` addressing it, against the `asks` lookups that
  /// are coming.
  fn over(len: usize, asks: usize, name: impl Fn(usize) -> Sym) -> Self {
    if asks <= NARROW_LIST {
      return Self::Scan;
    }
    let mut order: Vec<Sym> = (0..len).map(name).collect();
    order.sort_unstable();
    Self::Sorted(order)
  }

  /// Whether any entry wrote `wanted`. `name` is the accessor `over` was given, because the narrow
  /// arm stores nothing.
  fn contains(&self, len: usize, wanted: Sym, name: impl Fn(usize) -> Sym) -> bool {
    match self {
      Self::Scan => (0..len).any(|at| name(at) == wanted),
      Self::Sorted(order) => order.binary_search(&wanted).is_ok(),
    }
  }
}

/// The first position of each name one **type declares** — an input object's fields, an enum's
/// values — addressed by name, built at most once per type and shared by every literal offered to
/// it.
///
/// # One slot per type, and a type declares one of these lists
///
/// [`RawType`] carries a list for every kind, but its `kind` is fixed before any of this runs —
/// `apply_extensions` is finished by the time `validate` starts — and
/// [`SchemaBuilder::check_const_value`] dispatches on that `kind`. So the two lists one slot may be
/// asked about are never both asked about, and one `asks` count and one sort per type index cover
/// both without a second table to resize and without a kind tag to keep them apart.
///
/// # Why the declared side is a table per type and the written side stays a value per list
///
/// [`Names`] is a value per list, and that is what made it correct for a nested literal — and also
/// what made it a cost per level. [`SchemaBuilder::check_const_value`] recurses into a nested
/// entry while the surrounding loop still needs the outer index, so a value built for the outer
/// literal is *live* for the whole of the inner one, and one built for a sibling literal is built
/// again from nothing. A directive default holding an `N`-deep literal of one `D`-wide input type,
/// sixty-five fields per level with the recursive field first, therefore retained `Θ(N × D)` pairs
/// and sorted `Θ(N × D log D)` of them on `Θ(N + D)` of SDL `Schema::build` **accepts** — and
/// `Schema::build` carries no proof of a literal's depth, so a parser-bounded `N` still multiplies
/// a large declaration by whatever that bound is, once per literal that reaches the type.
///
/// A declaration does not change while a literal is read, so the index a nested literal wants is
/// the *same* index: it is a function of the type and not of the literal. One table keyed by type
/// removes the rebuild and the retention together, which is what picks it over materialising each
/// level's resolved fields and dropping the index before recursing — that removes only the
/// retention, and leaves the sort per level standing.
///
/// A *written* list is not a function of any type, so there is nothing for a shared table to be
/// keyed by, and [`Names`] stays what indexes one: the literal's own entries, asked by the names
/// the declaration carries.
///
/// # The switch is on the asks this declaration has answered, not on one literal's
///
/// [`Names::over`] decides per literal, because a value per list knows nothing about the last one.
/// A table does, and the two numbers it can compare are the right ones: `Q` lookups into a list of
/// `D` names cost `Q × D` scanned and `D log D + Q log D` indexed, and `Q` is the number of asks
/// this *declaration* has answered across the whole build rather than the width of whichever
/// literal is asking now. So the sort is paid for once, by whichever ask crosses [`NARROW_LIST`],
/// and a wide declaration asked one question by each of many small literals — the case a
/// per-literal switch reads as narrow every time, and rescans in full every time — crosses it too.
///
/// What that costs before the index exists is at most [`NARROW_LIST`] scans of the declaration,
/// which is the same constant times the same list the caller was walking regardless.
///
/// # What it replaces
///
/// `declared.iter().find(..)`, restarted for every field an input-object literal writes, and then
/// [`Names::over`] rebuilt at every level and every sibling. The nested fixture above was 1.66 in
/// the exponent over 16 k–64 k and 851 ms at 64 k, and is 1.03 and 20 ms.
///
/// And `enum_values.iter().any(..)`, restarted for every member an enum literal writes — the same
/// mechanism a fourth time, in a spelling none of the three sweeps before it went looking for.
/// `ok(p: [E] = [Vlast …M times])` in front of a `D`-value `enum E` is `Θ(M + D)` of SDL and was
/// `Θ(M × D)` of build, on a default `Schema::build` **accepts**. The literal writes the LAST value
/// because a scan reaching its answer at the first position hides the whole product.
///
/// **Swept on `M` and `D` independently, the product is invisible in the exponent**: with the other
/// axis fixed at 4 000 the scan is 1.0 in the exponent over 1 k–128 k on both, because a fixed
/// second factor is a constant. What it is worth is the constant — 314 ms at `M` = 128 k against
/// 21 ms, 346 ms at `D` = 128 k against 54 ms — and the count, which is where a product shows:
/// `M × D` declared slots examined, 512 000 000 at either end, against 1 843 232 and 10 562 912.
/// Swept together at 1 k/4 k/16 k/64 k/128 k the exponent is the product's: **1.89** over the
/// ladder and 1.98–2.15 over the top step, **10.1 s** and 16 384 000 000 slots examined at 128 k,
/// against **1.05**, **78 ms** and 12 670 912. al8n/smear#198.
#[derive(Debug, Default)]
struct DeclaredNames {
  /// One slot per type index, filled on demand.
  of_type: Vec<Declaration>,
}

/// What one type's declared names have cost so far, and the index once one is paid for.
#[derive(Debug, Default)]
struct Declaration {
  /// Asks this declaration has answered by scanning, across the whole build.
  asks: u32,
  /// The names and their positions, sorted once, so a lookup is a binary search.
  order: Option<Vec<NamePosition>>,
}

impl DeclaredNames {
  /// The first position of `wanted` in `types[base]`'s declared input fields, or `None`.
  fn first(&mut self, types: &[RawType], base: usize, wanted: Sym) -> Option<usize> {
    let declared = &types[base].input_fields;
    self.position(types.len(), base, declared, |field| field.name.sym, wanted)
  }

  /// Whether `types[base]` declares `wanted` among its enum values.
  ///
  /// The membership half of the same question, asked of the other list one slot may hold — see the
  /// header for why one slot holds both.
  fn has_enum_value(&mut self, types: &[RawType], base: usize, wanted: Sym) -> bool {
    let declared = &types[base].enum_values;
    self
      .position(types.len(), base, declared, |value| value.name.sym, wanted)
      .is_some()
  }

  /// The first position of `wanted` in `declared`, `types` being how many slots the table needs and
  /// `name` how a position of `declared` is read.
  ///
  /// Sorted pairs order equal names by ascending position, so the head of a run is the first
  /// occurrence and not merely one of them — the answer the scan it replaces gave, and the one a
  /// type that declares a name twice needs, because moving it would move a blessed diagnostic
  /// while looking like a cost change.
  fn position<T>(
    &mut self,
    types: usize,
    base: usize,
    declared: &[T],
    name: impl Fn(&T) -> Sym,
    wanted: Sym,
  ) -> Option<usize> {
    if self.of_type.len() < types {
      self.of_type.resize_with(types, Declaration::default);
    }
    let slot = &mut self.of_type[base];
    if slot.order.is_none() {
      if slot.asks < NARROW_LIST as u32 {
        slot.asks += 1;
        return declared.iter().position(|entry| name(entry) == wanted);
      }
      let mut sorted: Vec<NamePosition> = declared
        .iter()
        .enumerate()
        .map(|(at, entry)| NamePosition {
          name: name(entry),
          position: at as u32,
        })
        .collect();
      sorted.sort_unstable();
      slot.order = Some(sorted);
    }
    let order = slot.order.as_ref().expect("the index was just filled");
    let at = order.partition_point(|entry| entry.name < wanted);
    match order.get(at) {
      Some(entry) if entry.name == wanted => Some(entry.position as usize),
      _ => None,
    }
  }
}

/// A type reference whose base has been interned but not yet resolved.
#[derive(Debug, Clone, Copy)]
struct RawTypeRef {
  base: Located,
  span: SimpleSpan,
  packed: PackedType,
  too_deep: bool,
}

/// A type reference [`SchemaBuilder::resolve_type_refs`] will report, held until the push loops at
/// the end: the base as written, where the reference sits, and the span to blame.
///
/// Both of its report lists, the references that name nothing and the ones past the nesting
/// ceiling, hold these.
#[derive(Debug, Clone, Copy)]
struct Unresolved {
  /// The base name as written, with the document it was read from.
  at: Located,
  /// The field, argument or input field the reference is written on.
  path: Coordinate,
  /// The span the diagnostic points at.
  span: SimpleSpan,
}

/// The input object a field ties its owner to under `InputObjectHasUnbreakableCycle`:
/// [`SchemaBuilder::input_link`]'s answer.
#[derive(Debug, Clone, Copy)]
struct InputLink {
  /// The index of the input object type the field names.
  target: usize,
  /// Whether the field is nullable.
  nullable: bool,
}

/// A directive written on a type-system element, kept whole.
///
/// The definition it names may not have been read yet — it may not even be in this document — so
/// nothing about a usage can be decided at ingest. What is only knowable *here* is the syntactic
/// position, so [`RawDirectiveUse::location`] is recorded at ingest and everything else is
/// deferred to [`SchemaBuilder::validate_directive_usages`].
#[derive(Debug)]
struct RawDirectiveUse {
  name: Located,
  /// The whole `@name(…)`, which is what a missing argument is blamed on: there is no argument to
  /// point at.
  span: SimpleSpan,
  location: DirectiveLocation,
  args: Vec<RawArgument>,
}

#[derive(Debug)]
struct RawArgument {
  name: Located,
  value: RawValue,
}

/// How many nested list and input-object literals one constant value may open.
///
/// # Why a ceiling exists here at all
///
/// `SchemaBuilder::const_value` folds a constant literal with an explicit stack — one frame per
/// open container — and every one of those frames, plus the output vector it carries, is reached
/// through an **infallible** allocation. [`Schema::build`] and [`SchemaBuilder::document`] take a
/// `&TypeSystemDocument<S>`, and every carrier on the route to a constant literal has a public
/// constructor, so the literal's nesting is the *caller's* and not a parser's. Without a ceiling a
/// hand-built literal is a process abort — `memory allocation of N bytes failed` — where the whole
/// point of the door is that it answers [`SchemaErrors`].
///
/// This is the difference between here and al8n/smear#199, which met the same growth inside a
/// `Drop`: a `Drop` has no return value and no caller to tell, so stating the bound was the honest
/// answer there. `Schema::build` returns a `Result`. **Refusing is available, so refusing is what
/// happens** — and it happens before the frame is pushed, not after the allocator has been asked.
///
/// # Why 1024 — the interval, then the pick inside it
///
/// | bound | from | value |
/// |---|---|---|
/// | lower: the deepest literal smear's own doors produce | the lossless door at `HARD_MAX`, measured | **255** |
/// | upper: the deepest literal any tree a projection descends can carry | `MAX_GREEN_DEPTH`, one green level per container at least | **1024** |
///
/// The lower row is measured rather than reasoned. `parse_type_system_document_with_limits` at
/// `LosslessLimits::with_max_nesting_depth(HARD_MAX)` over `scalar Foo @x(a: [[…1…]])`, projected
/// with `project_type_system_document`: 255 brackets parses clean and yields **255 open containers**
/// (256 levels counting the innermost leaf); 256 brackets does not parse clean at all, because the
/// `(` of the argument list spends one of the same budget. So 255 is what the door at the widest
/// ceiling smear itself installs can hand this function, and a ceiling below it would make the
/// builder refuse a document this workspace's own parser had just accepted — the window
/// al8n/smear#198 closed on the projection side.
///
/// The upper row is the point past which a higher ceiling buys a caller nothing. A literal
/// container costs at least one green level, so a tree that `smear_parser::lossless::project`'s
/// walks will descend at all — they refuse past `MAX_GREEN_DEPTH`, 1024 — carries at most 1024 of
/// them; the shape that comes closest is the list value at 1.020 green levels a bracket, which
/// reaches 1003. Above the row, the only literals admitted are ones no smear door can deliver,
/// which is precisely the population this ceiling exists to bound.
///
/// **The pick is the top of the interval, and the asymmetry runs the other way from `HARD_MAX`'s.**
/// A ceiling that is too low refuses a literal a door could have produced. A ceiling that is too
/// high does *not* re-open the abort — the storage is still bounded, by a bigger constant — so
/// nothing here trades a diagnostic against a crash, and the only cost of the top of the interval
/// is the number in the next section.
///
/// # What it costs, measured
///
/// Peak live bytes across the whole `Schema::build`, `aarch64-apple-darwin`, unoptimised, the
/// document built before the instrument is armed, against a build over `type Query { ok: Int }`
/// that peaks at **67 940** bytes with no literal in it at all:
///
/// | literal | peak | over the floor |
/// |---|---|---|
/// | 1024 nested lists — exactly the ceiling, not refused | **139 637** | 2.06x |
/// | 1024 nested one-field objects — the same | **164 189** | 2.42x |
/// | any list chain past the ceiling: 1 025, 2 001, 20 001, 200 001 containers | **140 007** | 2.06x |
/// | any object chain past it | **164 583** | 2.42x |
///
/// The last two rows are one number each and not a range: the peak, and the allocation count with
/// it, stop moving with the literal's depth altogether — 200 001 containers cost what 1 025 do. So
/// the ceiling turns an unbounded, caller-chosen amplification into about 160 KiB. See
/// `SchemaBuilder::const_value` for the per-level bands those two rows sit at the end of, and for
/// what the ceiling does *not* cover: a literal's **width** costs one reduced value an entry, which
/// has no ceiling and is measured there against the band an ordinary literal-free document opens.
///
/// # What a caller past it sees
///
/// [`SchemaErrorKind::ConstantValueTooDeep`], once for the literal, at the span of the first
/// container past the ceiling and naming the argument or input value the literal was written for.
/// The refused container is replaced by a marker that stands for the skipped subtree and answers
/// no question about it — not by an empty container, which is a claim about content nothing read —
/// so the rest of the document is still checked and every other defect in it still reported. And
/// the build refuses, because a non-empty error list is what `SchemaBuilder::finish` reads.
pub const MAX_CONST_VALUE_DEPTH: usize = 1024;

/// The most `(type, undeclared transitive interface)` pairs one build reports.
///
/// # The first of the three draft §3 rules whose output is not linear in the document that buys it
///
/// Every refusal in this module but these three is one per element the document wrote: a field, an
/// argument, a directive usage, a name — the other two are
/// [`MAX_INTERFACE_IMPLEMENTATION_MISMATCHES`]'s (the other half of the same pass) and
/// [`MAX_MISSING_REQUIRED_INPUT_OBJECT_FIELDS`]'s (omitted required input-object fields in
/// constant values). Draft §3.6.1/§3.7.1 is not — it obliges a type to declare
/// every interface its declared interfaces declare, transitively, and a document may write `Θ(K)`
/// of SDL whose distinct violations number `Θ(K²)`:
///
/// ```graphql
/// interface J0 { f: Int }  # ... J1 .. J{K-1}
/// interface Hub implements J0 & … & J{K-1} { f: Int }
/// interface T0 implements Hub { f: Int }  # ... T1 .. T{K-1}
/// ```
///
/// Each `T{i}` is missing each `J{j}`, and each `J{j}` is one hop from `Hub`, so the pairs are
/// `K²` however the rule is read — one hop or transitively. **`K` = 2 000 is 147 KiB of SDL and
/// 4 000 000 pairs**, and the chain `interface I{k} implements I{k-1}` is the same shape reached
/// transitively: 8 000 interfaces are 342 KiB and 31 988 001 pairs. Deduplicating does not touch
/// either — the pairs are already distinct — so this is the rule's answer and not waste around
/// it, and there is no reading of the rule that makes it smaller.
///
/// A ceiling is therefore the only thing that bounds this list, which is what this constant is.
///
/// # The number, and what it costs
///
/// Peak live bytes across `Schema::build`, `aarch64-apple-darwin`, release, measured on the
/// chain above with the document parsed before the instrument is armed:
///
/// | `N` | SDL | pairs the rule owes | reported | build | peak | uncapped peak |
/// |---|---|---|---|---|---|---|
/// | 1 000 | 41 786 | 498 501 | 16 384 | 1.80 ms | 1.95 MB | 49.04 MB |
/// | 2 000 | 85 785 | 1 997 001 | 16 384 | 2.64 ms | 2.47 MB | 197.35 MB |
/// | 4 000 | 173 785 | 7 994 001 | 16 384 | 4.44 ms | 3.46 MB | 791.77 MB |
/// | 8 000 | 349 785 | 31 988 001 | 16 384 | 8.15 ms | **5.49 MB** | **3172.03 MB** |
///
/// A diagnostic costs 82 bytes measured over that population, so the ceiling is 1.4 MB of
/// diagnostics and it is flat down the column; what still moves across the rows is the document,
/// not the list. The `hub` above is the same statement with no walk anywhere in it: 318.29 ms and
/// 389.52 MB uncapped at `K` = 2 000, **3.83 ms and 3.46 MB** with the ceiling.
///
/// The pick is what an honest schema does not reach and a broken one does not need: a document
/// with 16 384 `(type, undeclared transitive interface)` pairs has, on average, more missing
/// declarations than a real schema has types, and what the ceiling costs it is a flag rather than
/// a wrong answer. Raising it buys nothing but bytes at 82 each; lowering it truncates documents
/// that are merely large. It is not a per-type allowance for the reason the shape above gives:
/// the pairs are quadratic in the schema and not in any one declaration, so a per-type number
/// would bound nothing.
///
/// # What a caller past it sees
///
/// The first 16 384 pairs, in the order the builder found them, and
/// [`SchemaErrors::is_exhaustive`] reading `false` — which `Display` renders. Every other rule
/// still runs and every other diagnostic is still reported: the ceiling stops one list, not the
/// pass. And the build refuses, because a non-empty error list is what [`SchemaBuilder::finish`]
/// reads.
pub const MAX_MISSING_TRANSITIVE_INTERFACES: usize = 16_384;

/// The most draft `IsValidImplementation` mismatches one build reports.
///
/// # The second rule with that shape, and it is the other half of the same pass
///
/// Draft §3.6.3's `IsValidImplementation` obliges an implementing type to answer *every field of
/// every interface it declares*, and every argument of every one of those fields. So its
/// diagnostics are one per `(implementor, declared interface, interface field)` triple, and a
/// document buys the triples by writing only two of the three factors:
///
/// ```graphql
/// interface I { f0: ID!  f1: ID!  # … f{M-1}
/// }
/// type T0 implements I { z: Int }  # … T{K-1}, each declaring `I` and covering none of it
/// ```
///
/// `Θ(M + K)` of SDL, `M × K` distinct [`SchemaErrorKind::MissingInterfaceField`]s — each with its
/// own owner, subject and span, so this is the rule's answer and not repetition around it — the
/// repetitions a duplicate `implements` entry used to buy are already gone, removed by the
/// `ROOTED` guard in the pass this ceiling belongs to. **`M` = `K` = 8 192 is 366 KiB of SDL and
/// 67 108 864 diagnostics.**
///
/// # Why all six of the rule's kinds are charged and not the two that fire on an absence
///
/// `MissingInterfaceField` and [`SchemaErrorKind::MissingInterfaceFieldArgument`] fire on what the
/// implementor did *not* write, which is what makes the shape above cost `Θ(1)` of SDL per
/// diagnostic. The other four — [`SchemaErrorKind::InvalidInterfaceFieldType`],
/// [`SchemaErrorKind::InterfaceFieldNotDeprecated`],
/// [`SchemaErrorKind::InvalidInterfaceFieldArgumentType`] and
/// [`SchemaErrorKind::UnexpectedRequiredArgument`] — each need a field the implementor *did*
/// write, and the reading that follows from it is that the document paid for them in SDL. **It did
/// not**, because the declared list is a third factor: `K` interfaces of `K` fields beside `K`
/// types declaring all of them and writing all `K` fields with the wrong type is `Θ(K²)` of SDL
/// and `K³` diagnostics, every one of them an `InvalidInterfaceFieldType` over a field its
/// implementor wrote out in full.
///
/// | `K` | SDL | diagnostics | peak, uncapped |
/// |---|---|---|---|
/// | 16 | 7 075 | 4 096 | 520 208 |
/// | 32 | 27 971 | 32 768 | 3 335 928 |
/// | 64 | 111 235 | 262 144 | 24 879 920 |
/// | 128 | 454 459 | 2 097 152 | **194 464 528** |
///
/// 8.00 per doubling on the diagnostics against 4.00 for the SDL — **1.50 in the exponent**. So
/// the ceiling is the rule's and not one kind's, and all six push sites are charged against it.
///
/// # The number, and what it costs
///
/// Peak live bytes across `Schema::build`, `aarch64-apple-darwin`, release, on the `M` = `K`
/// shape above with the document parsed before the instrument is armed:
///
/// | `M` = `K` | SDL | mismatches the rule owes | reported | build | peak | uncapped build | uncapped peak |
/// |---|---|---|---|---|---|---|---|
/// | 1 024 | 44 923 | 1 048 576 | 16 384 | 1.99 ms | 2.47 MB | 46.4 ms | 93.16 MB |
/// | 2 048 | 92 027 | 4 194 304 | 16 384 | 3.23 ms | 3.48 MB | 188.9 ms | 375.00 MB |
/// | 4 096 | 186 235 | 16 777 216 | 16 384 | 5.70 ms | 5.49 MB | 786.1 ms | 1504.93 MB |
/// | 8 192 | 374 651 | 67 108 864 | 16 384 | 18.90 ms | 9.51 MB | 3769.7 ms | **6029.69 MB** |
///
/// A diagnostic of this family costs 89.9 bytes measured over that population, so the ceiling is
/// 1.47 MB of diagnostics and it is flat down the column; what still moves across the rows is the
/// document, not the list. The `K` = 128 row of the section above is the same statement for the
/// four kinds that need a written field: 194.46 MB and 266.4 ms uncapped, **6.59 MB and 8.9 ms**
/// with the ceiling.
///
/// **The interval, and why the pick is not the middle of it.** The low end is what a document
/// whose mismatches it *did* pay for in SDL can reach: the four kinds above need a written field,
/// so a schema that declares one interface per implementor cannot earn more of them than it wrote
/// field declarations — 16 384 of them is 203 467 bytes, **199 KiB**, on the fixture above written
/// with every field present and wrong, and that document reports all 16 384 with
/// [`SchemaErrors::is_exhaustive`] still `true`. Below the ceiling, therefore, sits every document
/// under that size whose diagnostics are charged to what it wrote, and the schemas that reach it
/// are the ones whose count comes out of the product rather than out of the text. The high end is
/// the column above: 16 384 at 89.9 bytes is 1.47 MB against 6.03 GB, and raising it buys nothing
/// but bytes at 89.9 each. The pick is the same number as
/// [`MAX_MISSING_TRANSITIVE_INTERFACES`] because the derivation is the same one over a population
/// of the same character — a caller that reads one list reads the other — and **not** because the
/// two share a budget; they do not, and the paragraph below is why.
///
/// It is not a per-implementor allowance, for the reason [`MAX_MISSING_TRANSITIVE_INTERFACES`]
/// gives about a per-type one: `A` per implementor is `K × A` for the pass, so the peak would
/// track the document instead of being a constant, and `SchemaErrors::is_exhaustive` would then
/// answer a different question for each of the two ceilings.
///
/// # Why this is a second budget and not a share of the first
///
/// A single budget spent by both rules would make [`SchemaErrors::is_exhaustive`] answer for one
/// list rather than two, and could not be gamed by spreading a document's cost across the
/// families. It loses on what it costs a caller, and the cost is measurable rather than argued.
/// The two lists are interleaved per implementing type, so a shared budget lets a document whose
/// transitivity list fills the ceiling report **none** of its missing fields — a family it never
/// mentions, discovered only after the first is repaired and the build is run again — and which
/// family is starved depends on the order the types happen to appear in. Round 3's hub at
/// `K` = 2 000, which owes 4 000 000 transitive pairs, with one further type missing one interface
/// field: **16 384 pairs and that one `MissingInterfaceField`** under two budgets; under one, the
/// same 16 384 pairs and `W.q` gone.
///
/// Separate budgets guarantee each list its own first 16 384. What the shared budget buys against
/// that is a factor of two on the worst case, and a factor of two on a constant is a constant: the
/// total is `2 × 16 384` diagnostics however a document spreads itself, which is the property a
/// ceiling exists for. Separate constants are also separately derivable, which the sections above
/// and [`MAX_MISSING_TRANSITIVE_INTERFACES`]'s are; one number covering both would be one
/// derivation applied to a population it was not taken over.
///
/// # What a caller past it sees
///
/// The first 16 384 mismatches, in the order the builder found them, and
/// [`SchemaErrors::is_exhaustive`] reading `false` — which `Display` renders. Every other rule
/// still runs and every other diagnostic is still reported, this pass's transitivity half
/// included: the ceiling stops one list, not the pass. And the build refuses, because a non-empty
/// error list is what [`SchemaBuilder::finish`] reads.
pub const MAX_INTERFACE_IMPLEMENTATION_MISMATCHES: usize = 16_384;

/// The most omitted required input-object field diagnostics one build reports across constant
/// values.
///
/// # The third rule with that shape
///
/// Draft §3.10.1 obliges every input-object literal in a constant default value or applied
/// directive argument to supply every required field of its input object. Unlike declared field
/// and directive argument lists (which [`MAX_FIELD_ARGUMENTS`] and [`MAX_DIRECTIVE_ARGUMENTS`]
/// cap at 64), an input object has no small ceiling on its declared fields: an input object with
/// `R` required fields beside a list default or directive argument carrying `M` empty `{}` object
/// literals is `Θ(R + M)` of SDL and `R × M` distinct
/// [`SchemaErrorKind::MissingRequiredInputObjectField`] diagnostics (for instance, `8 192 × 8 192
/// = 67 108 864` diagnostics from ~100 KiB of SDL).
///
/// # Why only omissions are charged, and why the budget is build-wide and separate
///
/// An explicit `null` for a required field (`{ x: null }`) requires a written field entry in the
/// SDL, so those diagnostics are linear in the input and stay uncharged. Only omitted fields —
/// enumerated when closing an input-object literal — amplify multiplicatively.
///
/// The budget spans the whole build across every constant-value check (field argument defaults,
/// input-field defaults, directive argument defaults, and applied directive arguments), because
/// `M` separate defaults or usages targeting the same `R`-field input object produce the same
/// `R × M` product as one list literal. It is separate from [`MAX_MISSING_TRANSITIVE_INTERFACES`]
/// and [`MAX_INTERFACE_IMPLEMENTATION_MISMATCHES`] so one quadratic diagnostic family never
/// starves another.
///
/// Once the ceiling is exceeded, omitted-field enumeration stops before indexing written entries
/// or scanning required fields, bounding both diagnostic allocations and the `O(M × R)` scan.
///
/// # What a caller past it sees
///
/// The first 16 384 omitted required input-object field diagnostics, in the order the builder
/// found them, and [`SchemaErrors::is_exhaustive`] reading `false` — which `Display` renders.
/// Every other rule — including written-field checks (undefined fields, explicit `null` for a
/// required field, value type mismatches) and later passes — still runs and still reports. And
/// the build refuses, because a non-empty error list is what [`SchemaBuilder::finish`] reads.
pub const MAX_MISSING_REQUIRED_INPUT_OBJECT_FIELDS: usize = 16_384;

/// A constant literal, reduced to what a type check reads, with the position to blame.
#[derive(Debug)]
struct RawValue {
  span: SimpleSpan,
  shape: RawShape,
}

/// A container of children a release has taken over but not drained.
enum Spent {
  /// A list literal's entries, drained where they were allocated.
  Values(vec::IntoIter<RawValue>),
  /// An object literal's fields, drained where they were allocated.
  Fields(vec::IntoIter<RawObjectField>),
}

/// Hands `shape`'s children over, leaving it a leaf.
///
/// `mem::take` rather than a read: the container is moved out whole, so no element is ever copied
/// from one buffer to another and the caller can release what is left in a single frame.
fn spend(shape: &mut RawShape, sources: &mut Vec<Spent>) {
  match shape {
    RawShape::List(values) if !values.is_empty() => {
      sources.push(Spent::Values(core::mem::take(values).into_iter()));
    }
    RawShape::Object(fields) if !fields.is_empty() => {
      sources.push(Spent::Fields(core::mem::take(fields).into_iter()));
    }
    _ => {}
  }
}

impl Drop for RawValue {
  /// Releases a literal without a native frame per level.
  ///
  /// # Why this exists at all
  ///
  /// [`SchemaBuilder::const_value`] builds one of these for every constant literal in the document,
  /// mirroring the literal's own shape, and the literal's depth is the caller's:
  /// [`Schema::build`] takes a `&TypeSystemDocument<S>` and every carrier on the route to a const
  /// directive argument has a public constructor. Making that reduction a loop moved the abort
  /// rather than removing it — measured on `aarch64-apple-darwin`, unoptimised, with the document
  /// built on another thread, `Schema::build` went from dying at **1 545** levels of list literal on
  /// a 2 MiB thread to dying at **7 737**, and the second number is this glue at 271 bytes a level
  /// where the reduction cost 1 357. A release is not a call anyone makes and there is no
  /// diagnostic to return, so it goes the same way the parser's value tree went in al8n/smear#199.
  ///
  /// # The invariant
  ///
  /// **Anything not handed over is released here, so anything not handed over must be a leaf.** A
  /// child released inside this loop re-enters this `drop`, and that is exactly two frames deep
  /// because [`spend`] has already emptied its container: the re-entered call finds nothing to hand
  /// over, allocates nothing, and returns.
  ///
  /// A source is dropped the moment its last child is taken, so a chain of one-element lists costs
  /// one entry at any depth rather than one per level; a container is taken over whole, so a
  /// literal of a million scalars costs one entry too. What is left is one entry per ancestor with
  /// an unvisited child — the literal's *branching* nesting.
  ///
  /// `sources` grows through an infallible `push` like every other work list here, and here that is
  /// answerable rather than merely stated: the only thing that builds a [`RawValue`] is
  /// [`SchemaBuilder::const_value`], which refuses past [`MAX_CONST_VALUE_DEPTH`] open containers,
  /// so the branching nesting this walks is bounded by that ceiling before the value exists.
  ///
  /// # The other two derived walks are gone rather than unreachable
  ///
  /// A release was the one of the three that fires without a call being made, and for one round it
  /// was the only one repaired: `Debug` and `Clone` were left derived, on the argument that nothing
  /// in this crate formats or clones a [`RawValue`] and the type is private.
  ///
  /// **The privacy argument was wrong about `Debug`, and it was wrong at the public door.**
  /// [`SchemaBuilder`] derives `Debug`; its `types` and `extensions` reach a [`RawValue`] through
  /// [`RawType`], [`RawField`], [`RawDirectiveUse`] and [`RawArgument`], so `{builder:?}` between
  /// [`SchemaBuilder::document`] and [`SchemaBuilder::finish`] — which the chaining `&mut Self`
  /// invites — walked the whole literal one native frame per level. Measured on
  /// `aarch64-apple-darwin`, unoptimised, formatting a builder holding one list literal nested `D`
  /// levels: **1 016 to 1 037 bytes of stack per level**, dying at `D` = 130 on a 128 KiB thread,
  /// 256 on 256 KiB, 508 on 512 KiB and 1 012 on 1 MiB. The death is
  /// `fatal runtime error: stack overflow` — an abort, not a diagnostic and not a `catch_unwind`.
  /// [`MAX_CONST_VALUE_DEPTH`] does not bound it: 1 024 levels is what the ceiling *admits*, and
  /// that is a megabyte of frames.
  ///
  /// So [`RawShape`] formats itself without descending, and `Clone` is not derived anywhere on this
  /// family at all. A trait that is not implemented cannot be reached by a caller nobody has
  /// written yet, which is the difference between this and an unreachability argument.
  fn drop(&mut self) {
    let mut sources: Vec<Spent> = Vec::new();
    spend(&mut self.shape, &mut sources);
    loop {
      let mut value = match sources.last_mut() {
        None => return,
        Some(Spent::Values(rest)) => {
          let Some(value) = rest.next() else {
            sources.pop();
            continue;
          };
          if rest.as_slice().is_empty() {
            sources.pop();
          }
          value
        }
        Some(Spent::Fields(rest)) => {
          let Some(field) = rest.next() else {
            sources.pop();
            continue;
          };
          if rest.as_slice().is_empty() {
            sources.pop();
          }
          // The name is a `Located`, which owns nothing this loop can reach.
          field.value
        }
      };
      spend(&mut value.shape, &mut sources);
      // Released here with an empty container: one re-entry, no descent.
    }
  }
}

/// The literal itself.
///
/// Everything a type check reads, and nothing else. Only the enum arm keeps bytes; the two numeric
/// arms keep a **verdict**; every other arm is decided by shape alone, so a `String`'s bytes are
/// dropped rather than copied into the builder.
///
/// # What keeping a spelling cost, and why only one arm still does
///
/// Each of the three non-obvious arms once held a `Box<[u8]>` filled with `source().as_ref().into()`
/// — **an allocation and a copy per occurrence**. That is the one place in this reduction where the
/// output is not injective into the tree it reads, and the amplification is unbounded from a
/// bounded input: `ConstInputValue` is public and `Clone`, a clone of a leaf copies the `S` and not
/// the bytes behind it, so `N` clones of one `B`-byte literal are `O(B + N)` live in the caller's
/// hand and were `O(N × B)` retained here. Measured on `aarch64-apple-darwin`, unoptimised, as the
/// band between the peak live bytes of the caller's own tree and the peak across `Schema::build`
/// over it, `N` list entries each a clone of one parsed `B`-byte leaf:
///
/// | | `B` = 8 | 64 | 256 | 1 024 | 4 096 |
/// |---|---|---|---|---|---|
/// | `N` = 1 000 | 78 710 | 134 710 | 326 710 | 1 094 710 | 4 166 710 |
/// | 8 000 | 470 710 | 918 710 | 2 454 710 | 8 598 710 | **33 174 710** |
///
/// The fit is exact and it has two terms: `∂/∂N` is `B + 48` and `∂/∂B` is `N`. The 48 is the
/// [`RawValue`] the reduction is entitled to — one per `ConstInputValue`, which is what makes the
/// rest of it injective — and the `N × B` beside it was that copy. The caller's own tree over the
/// same grid is `88N` and does not move with `B` at all.
///
/// **[`MAX_CONST_VALUE_DEPTH`] does not see it**: the shape above is one list one level deep, so
/// the ceiling is read once with no frame open. A width ceiling would not have been the answer
/// either — the population that reaches this is ordinary valid documents, and a constant that
/// admitted them would have to admit the amplification too.
///
/// Interning replaced the copy with a [`Sym`] into [`SchemaBuilder`]'s literal arena, so the
/// retained bytes became **one copy per distinct spelling** rather than one per occurrence. That
/// bounds repetition and nothing else, and a parse is not injective into the bytes it reads:
/// `IntValue::graphql` is a **public** associated parser — `graphql_slice_api!` generates one for
/// each of the three arms — so a caller may run it over every suffix of one buffer and hold `B`
/// leaves that borrow the same `B` bytes. Measured through `Schema::build`'s own door, as the
/// literal arena after one assembled document whose single list holds those leaves:
///
/// | `B` | 10 | 30 | 100 | 300 |
/// |---|---|---|---|---|
/// | `Int`, interned | 55 | 465 | 5 050 | 45 150 |
/// | `Int`, reduced | **0** | **0** | **0** | **0** |
/// | `Float`, interned | 52 | 462 | 5 047 | 45 147 |
/// | `Float`, reduced | **0** | **0** | **0** | **0** |
/// | `Enum`, interned | 55 | 465 | 5 050 | 45 150 |
///
/// The interned fit is `B(B+1)/2` exactly and the ratio is `(B+1)/2`, so there is no size at which
/// it flattens. (`Float`'s row is three short because the last two suffixes of any buffer are not
/// floats.)
///
/// # The two numeric arms: a verdict retains nothing
///
/// `fits_i32` and `is_finite` are **all** a numeric spelling is ever read for — see
/// [`LiteralShape`] — and both are answerable where the literal is read. So they are answered
/// there, and what this enum carries is the `bool`s: both for an integer, which may stand for a
/// `Float`, in an [`IntShape`], and `is_finite` for a float, in a [`FloatShape`]. The growth is not bounded, it is *gone*: zero retained at
/// every `B` above, and one range decision per literal instead of one per check.
///
/// The trade this reverses was made deliberately and is worth naming. Keeping the spelling let all
/// three arms share one mechanism, at the price of a bound; the price was justified by
/// `BuiltInScalar::accepts`'s parameter being the shared contract that
/// `the_two_coercion_tables_agree` holds the compiler's second table against. That test is
/// **behavioural** — it drives `Schema::build` and the request door over the same twenty literals
/// past six scalars and compares verdicts — so it neither mentions `accepts` nor compiles against
/// it, and it passes unchanged. What the uniformity actually bought was a bound the suffix grid
/// above then proved does not hold.
///
/// # The enum arm keeps interning, and here is what bounds it
///
/// An enum member's spelling is not resolved here. It is looked up in the **name** arena against
/// the members the document declares, in `check_const_value`, and a member declared further down
/// the document — or in a later one — is not a symbol when the literal is reduced. There is no
/// verdict to compute at reduction time, because the fact the verdict would be about does not
/// exist yet.
///
/// Interning it into the name arena instead would resolve that ordering and is the wrong trade
/// twice: a spelling that names no declared member would mint a symbol in a space that is
/// **dense-indexed** — `type_of_sym`, `directive_of_sym` and `Positions`'s table are all
/// `Θ(symbols)` — and it would ride into the finished [`Schema`], whose arena outlives the build,
/// where today the literal arena is dropped by [`SchemaBuilder::flatten`].
///
/// So it stays, and what bounds it is [`MAX_ARENA_BYTES`](semantics::interner::MAX_ARENA_BYTES)
/// rather than this reduction: past four gigabytes the arena refuses and the build answers
/// [`SchemaErrorKind::TooManyInternedBytes`], which arrives at `B ≈ 92 682` — a 92 KB input. What
/// does **not** bound it: dedup, because the spellings are genuinely distinct;
/// [`MAX_CONST_VALUE_DEPTH`], because this is width and not depth; and the privacy of the leaf
/// constructors, because `EnumValue::graphql` is public. The family is one door wide now instead
/// of three.
enum RawShape {
  Null,
  Boolean,
  /// An integer literal, reduced to [`fits_i32`](crate::schema::literal::fits_i32) and
  /// [`is_finite`](crate::schema::literal::is_finite).
  Int(IntShape),
  /// A floating-point literal, reduced to [`is_finite`](crate::schema::literal::is_finite).
  Float(FloatShape),
  String,
  /// An enum member's spelling, interned. The one arm that still retains bytes; see the header.
  Enum(Sym),
  List(Vec<RawValue>),
  Object(Vec<RawObjectField>),
  /// A container past [`MAX_CONST_VALUE_DEPTH`], standing for the whole subtree it opened.
  ///
  /// **Not a shape any caller wrote.** It is the reduction saying it stopped here, and the
  /// [`SchemaErrorKind::ConstantValueTooDeep`] naming the literal is already in the error list by
  /// the time anything reads it. Every walk over a [`RawValue`] treats it as terminal and asks it
  /// nothing, because there is nothing to ask: the content it stands for was never built.
  ///
  /// What stood here was an empty container of the refused kind, and that is a statement about
  /// the skipped content rather than an absence of one — a statement no reader can tell from the
  /// caller's own `[]` or `{}`. [`SchemaBuilder::check_const_value`] read it as an object with no
  /// fields and reported every required field of the target missing from a subtree that may
  /// supply all of them; [`map_nodes`] offered it to the cycle rule as a map node supplying
  /// nothing, which is what makes that rule descend into a field's *own* default. A validator
  /// that invents defects is worse than one that stops, because the stop is visible.
  ///
  /// **What dropping the kind costs, measured.** The empty container carried one TRUE fact beside
  /// the false one — whether the refused node was a list or a map — and the coercion table could
  /// answer from it: `input B { s: Int, a: B }` with a chain whose innermost `s` is refused
  /// reported `ConstantValueTooDeep` *and* the coercion failure at that node, and now reports only
  /// the first. That verdict is about the refused node itself, on a document the ceiling is
  /// already refusing, so it is redundant rather than lost — and keeping the kind would put
  /// "which container is this" back in front of every walk, which is the question the sentinel
  /// made unsafe to ask. A coercion failure ELSEWHERE in the same literal is unaffected: the root
  /// of a literal is never refused, because the ceiling is read with no frame open.
  Refused,
}

impl core::fmt::Debug for RawShape {
  /// Formats a literal's shape **without descending into it**, which is the whole of the impl.
  ///
  /// A derived `Debug` here is a recursive walk with a native frame per level, reachable from
  /// [`SchemaBuilder`]'s own derived `Debug` — see [`RawValue`]'s release for the measurement and
  /// for why the depth ceiling is not a bound on it. Formatting the two containers as a count is
  /// the answer rather than an iterative renderer for the same reason the count is enough: a
  /// literal's *contents* are the caller's bytes and are unbounded in width as well as depth, so a
  /// `Debug` that printed them would be sized by the document either way.
  ///
  /// What a reader loses is a list's entries and an object's fields. What survives is every
  /// question a builder is actually debugged against — which shape a literal reduced to, how wide
  /// its top level is, and whether the ceiling refused it.
  fn fmt(&self, f: &mut core::fmt::Formatter<'_>) -> core::fmt::Result {
    match self {
      Self::Null => f.write_str("Null"),
      Self::Boolean => f.write_str("Boolean"),
      Self::Int(IntShape {
        fits_i32,
        is_finite,
      }) => f
        .debug_struct("Int")
        .field("fits_i32", fits_i32)
        .field("is_finite", is_finite)
        .finish(),
      Self::Float(FloatShape { is_finite }) => f.debug_tuple("Float").field(is_finite).finish(),
      Self::String => f.write_str("String"),
      Self::Enum(sym) => f.debug_tuple("Enum").field(sym).finish(),
      Self::List(values) => write!(f, "List({} entries)", values.len()),
      Self::Object(fields) => write!(f, "Object({} fields)", fields.len()),
      Self::Refused => f.write_str("Refused"),
    }
  }
}

impl RawShape {
  /// The shape, as the coercion table names it — `None` for a refused subtree, which has no
  /// content for the table to read and no answer to give it.
  const fn shape(&self) -> Option<LiteralShape> {
    match self {
      Self::Null => Some(LiteralShape::Null),
      Self::Boolean => Some(LiteralShape::Boolean),
      Self::Int(int) => Some(LiteralShape::Int(*int)),
      Self::Float(float) => Some(LiteralShape::Float(*float)),
      Self::String => Some(LiteralShape::String),
      Self::Enum(_) => Some(LiteralShape::Enum),
      Self::List(_) => Some(LiteralShape::List),
      Self::Object(_) => Some(LiteralShape::Object),
      Self::Refused => None,
    }
  }
}

#[derive(Debug)]
struct RawObjectField {
  name: Located,
  value: RawValue,
}

#[derive(Debug)]
struct RawInput {
  name: Located,
  ty: RawTypeRef,
  default: DefaultKind,
  /// The default literal itself, kept only while building.
  ///
  /// [`DefaultKind`] is the reduction the finished [`Schema`] carries — draft 5.4.3, 5.6.4 and
  /// 5.8.5 never read a default's *value* — but two §3 rules do: 3.6.1(2.4.5) type-checks it, and
  /// 3.10.1(4) walks the graph these literals induce. Both run inside the build, so the literal is
  /// retained here and dropped by [`SchemaBuilder::flatten`] rather than reaching the schema.
  ///
  /// What does reach it is [`RawInput::default_text`], the literal printed — draft §4's
  /// `defaultValue`, which no validation rule reads either — and [`RawInput::default_root`], the
  /// literal's values in the default tables, which execution reads.
  default_value: Option<RawValue>,
  directives: Vec<RawDirectiveUse>,
  /// The description, decoded into the text arena.
  description: Text,
  /// The `@deprecated` written on the input value, its reason decoded into the text arena, or
  /// [`BARE_DEPRECATION`] for a bare one until its definition's default is known.
  deprecation: Deprecation,
  /// The default's canonical text, written into the text arena by the walk that kept it.
  default_text: Text,
  /// The default's root in the default tables, written by the same walk, or [`NO_DEFAULT`].
  /// [`place_inputs`] copies it into the schema's `default_of`.
  default_root: u32,
}

impl RawInput {
  /// Whether a value must be supplied for this input: non-null, with no default to fall back on.
  fn is_required(&self) -> bool {
    self.ty.packed.is_non_null() && !self.default.is_present()
  }
}

/// The declared argument list and the ceiling that decides who may read it.
///
/// A module of its own — inside this file, whose every other item is a sibling — because Rust's
/// privacy is per module and the whole mechanism is the private field. `Declared`'s `Vec` is
/// unreachable from the rest of `builder.rs`, so [`Declared::read`] is the only way to a
/// `&[RawInput]` and there is no second way for a consumer to find.
mod declared {
  // `Vec` by name, because this module is `mod`-scoped and a prelude is not: the crate root aliases
  // `alloc` to `std` under `no_std`, so the outer file's `use std::vec::Vec` is the only thing that
  // resolves the name and an inner module does not inherit it. Without this, `smear-compiler` with
  // `graphql` and without `std` — a cell `cargo hack --each-feature` builds — is three `E0425`s,
  // and it is what has kept both `build` and both `clippy` jobs red since this module landed.
  use std::vec::Vec;

  use super::RawInput;

  /// A *declared* argument list — a field's or a directive definition's — held behind the ceiling
  /// that decides whether reading it is bounded work.
  ///
  /// # What a reader cannot do
  ///
  /// There is no accessor that hands over the list. [`Declared::read`] answers with [`Args`],
  /// whose two arms have to be destructured, and the over-limit arm carries nothing. A consumer
  /// written next year by someone who has never heard of `MAX_FIELD_ARGUMENTS` cannot scan an
  /// over-limit list by forgetting to check for one: forgetting does not compile.
  ///
  /// # Why the ceilings were not enough on their own
  ///
  /// Each of the two ceilings was first written as a `continue` in front of the one walk that had
  /// been measured, and review then found the next consumer — twice, at two walks that were never
  /// on that path. Every directive *usage* re-scanned the oversized declared list once per written
  /// argument, `Θ(declared × written)`; interface conformance scanned both sides of an
  /// over-limit field, `Θ(own × interface)`. A guard in front of one caller bounds one caller.
  /// The list is what every caller has in common, so the guard belongs on the list, and the next
  /// consumer meets it without anyone having remembered to put it there.
  ///
  /// # And what no reader can reach, because it is no longer here
  ///
  /// A gate on the read is still a gate on *readers*. `Declared` derived [`Clone`] when this
  /// module landed, and a derived `Clone` copies the private field without asking
  /// [`Declared::read`] anything — so interface conformance, which copies a whole `RawField` once
  /// per implementor *before* it reaches the gate, performed `Θ(implementors × declared)` deep
  /// [`RawInput`] clones over a document of size `O(implementors + declared)` and only then refused
  /// the schema. The ceiling kept the diagnostics and lost the resource.
  ///
  /// So the refusal is a *state* rather than a comparison, decided in `Declared::from` and holding
  /// nothing: `args` is `None`, and the `Vec` is dropped at the moment the length is first known.
  /// There is no payload for a `Deref`, a serialiser or an iterator adaptor written later to
  /// reach. The guarantee stops depending on every reader remembering, on every derive having been
  /// audited, and on this module's boundary holding against traits nobody has written yet.
  ///
  /// `Clone` is no longer derived here — nor anywhere on the [`RawValue`] family, whose release
  /// carries why — so the copy the paragraph above measured is now unwritable rather than
  /// unwritten. The state is still what the guarantee rests on: it is what makes the *`Debug`* on
  /// this type, and any trait a later round adds, cost nothing over an over-limit list.
  ///
  /// # Why at construction, and not later
  ///
  /// Both construction sites — [`SchemaBuilder::fields`](super::SchemaBuilder::fields) and
  /// [`SchemaBuilder::directive_definition`](super::SchemaBuilder::directive_definition) — hand
  /// over a list that is already whole, and nothing appends to one afterwards:
  /// [`apply_extensions`](super::SchemaBuilder::apply_extensions) extends a type's *fields*,
  /// never an existing field's arguments. The length at `from` is final, so refusing there means
  /// no phase ever holds an over-limit payload, rather than one phase dropping what the phases
  /// before it carried.
  ///
  /// Neither ceiling diagnostic needs anything from the payload to survive it. Both are built from
  /// the *owner's* [`Located`](super::Located) — the field's name, the directive's name — which
  /// lives beside this list and not in it, and neither message renders a count. Nothing had to be
  /// captured on the way past.
  ///
  /// # Why the list is not truncated instead
  ///
  /// Cutting an over-limit list down to `CEILING` would bound every scan with no gate at all, and
  /// it would **invent** diagnostics: an interface field whose arguments are cut to sixty-four
  /// reports `MissingInterfaceFieldArgument` for arguments the document genuinely wrote. Dropping
  /// the list whole is not that, and [`Args::Refused`] is the difference: a refused list answers
  /// `Refused` and never "empty", so every consumer skips the entire check exactly as it did while
  /// the payload was still there, and no diagnostic moves.
  ///
  /// # What the skipped work costs
  ///
  /// Nothing a caller can observe. `SchemaBuilder::finish` returns `Err` for any recorded error,
  /// so a schema carrying `TooManyFieldArguments` or `TooManyDirectiveArguments` is never handed
  /// out; every diagnostic a refused list suppresses is one about a document that is refused
  /// already, for a reason the refusal names. al8n/smear#198.
  #[derive(Debug)]
  pub(super) struct Declared<const CEILING: u32> {
    /// The declared arguments, or `None` — the ceiling refused this list and the arguments were
    /// dropped where that was decided. The two states are not "long" and "short" but "may be read"
    /// and "does not exist", which is why a field declaring no arguments at all is `Some(&[])`.
    args: Option<Vec<RawInput>>,
  }

  /// What a [`Declared`] list answers when a reader asks for its arguments.
  pub(super) enum Args<'a> {
    /// At or below the ceiling: the scan the reader is about to do is the one the ceiling bounds.
    Bounded(&'a [RawInput]),
    /// Past it, and recorded as such. No list here, on purpose — the reader's very next line is
    /// where the decision to skip has to be written.
    Refused,
  }

  /// [`Args`] for the passes that rewrite the arguments in place:
  /// [`resolve_type_refs`](super::SchemaBuilder::resolve_type_refs) and
  /// [`resolve_bare_deprecations`](super::SchemaBuilder::resolve_bare_deprecations).
  pub(super) enum ArgsMut<'a> {
    /// At or below the ceiling.
    Bounded(&'a mut [RawInput]),
    /// Past it.
    Refused,
  }

  impl<const CEILING: u32> Declared<CEILING> {
    /// Whether the ceiling refused this list — which is what the refusal site records the
    /// diagnostic for. No other reader has to ask, because [`Declared::read`] asks on its behalf.
    ///
    /// A length comparison answered the same question one round ago and cannot answer it now:
    /// there is no length left to compare, which is the whole of the repair.
    pub(super) fn refused(&self) -> bool {
      self.args.is_none()
    }

    /// The arguments, if the ceiling admits them.
    pub(super) fn read(&self) -> Args<'_> {
      match &self.args {
        Some(args) => Args::Bounded(args),
        None => Args::Refused,
      }
    }

    /// The arguments to resolve in place, if the ceiling admits them.
    pub(super) fn read_mut(&mut self) -> ArgsMut<'_> {
      match &mut self.args {
        Some(args) => ArgsMut::Bounded(args),
        None => ArgsMut::Refused,
      }
    }
  }

  /// Where the ceiling is applied, and the only way a `Vec<RawInput>` becomes a `Declared`.
  ///
  /// The over-limit arm drops `args` instead of storing it. The copy a derived `Clone` used to
  /// make, the walk a reader would have done, and the bytes the list would have occupied for the
  /// rest of the build are then work that does not exist, rather than work every consumer is
  /// trusted to decline.
  impl<const CEILING: u32> From<Vec<RawInput>> for Declared<CEILING> {
    fn from(args: Vec<RawInput>) -> Self {
      match args.len() > CEILING as usize {
        false => Self { args: Some(args) },
        true => Self { args: None },
      }
    }
  }
}

#[derive(Debug)]
struct RawField {
  name: Located,
  ty: RawTypeRef,
  args: Declared<MAX_FIELD_ARGUMENTS>,
  directives: Vec<RawDirectiveUse>,
  /// Whether `@deprecated` is written on this field, decided once where the list is built.
  ///
  /// Draft `IsValidImplementation` 2.6 asks it of BOTH sides of every pair the conformance pass
  /// forms, and [`is_deprecated`] answers by scanning a written directive list and comparing each
  /// name's *text*. The pair count is the rule's own extent — an implementor's field against an
  /// interface's, once each — but the scan is a third factor multiplying it, and nothing bounds a
  /// field's directive list. `K` interfaces declaring one field, in front of one implementor whose
  /// field carries `D` directives, asks the implementor's own list `K` times: `Θ(K + D)` of SDL,
  /// `Θ(K × D)` of build — 1.77 in the exponent over 500–8 000 with `K = D`, 1.97 over the top
  /// step and **299.5 ms** at 8 000, on a schema `Schema::build` **accepts**, against 0.78, 1.05
  /// and **10.3 ms**.
  ///
  /// A bit on the field rather than a table beside the pass, because the answer is a property of
  /// the declaration and not of the pair: an extension appends new fields and never edits one that
  /// is already here, so what is decided at ingest is still true at conformance. al8n/smear#198.
  deprecated: bool,
  /// The description, decoded into the text arena.
  description: Text,
  /// The `@deprecated` written on the field, its reason decoded into the text arena, or
  /// [`BARE_DEPRECATION`] for a bare one until its definition's default is known — what draft §4
  /// returns, where [`RawField::deprecated`] is what `IsValidImplementation` asks.
  deprecation: Deprecation,
}

#[derive(Debug)]
struct RawEnumValue {
  name: Located,
  directives: Vec<RawDirectiveUse>,
  /// The description, decoded into the text arena.
  description: Text,
  /// The `@deprecated` written on the value, its reason decoded into the text arena, or
  /// [`BARE_DEPRECATION`] for a bare one until its definition's default is known.
  deprecation: Deprecation,
}

#[derive(Debug)]
struct RawType {
  name: Located,
  kind: TypeKind,
  built_in: bool,
  /// The definition collides with an introspection type, already reported as
  /// `RedefinedBuiltInType`; the reserved-name rule stays quiet so one defect reports once.
  collides_with_built_in: bool,
  implements: Vec<Located>,
  fields: Vec<RawField>,
  input_fields: Vec<RawInput>,
  members: Vec<Located>,
  enum_values: Vec<RawEnumValue>,
  directives: Vec<RawDirectiveUse>,
  /// The interface closure, filled in during validation.
  closure: Vec<u32>,
  /// The resolved type index of each of [`members`](RawType::members), sorted, filled in during
  /// validation beside the closure.
  ///
  /// Draft §3.6.1's covariance check asks "is this object a member of that union" once per field an
  /// interface declares, and [`Model::is_sub_type`] answered it by scanning `members` and resolving
  /// each entry's name. `Θ(interface fields × union members)`, with a ceiling on neither: a
  /// `K`-member union behind `F` interface fields whose implementor names the LAST member is
  /// `Θ(F + K)` of SDL and was `Θ(F × K)` of build — with `F = K`, 1.48 in the exponent over
  /// 1 k–16 k, 1.81 over the top step and **156.6 ms** at 16 000, on a schema `Schema::build`
  /// **accepts**, against 0.95 and **28.2 ms**. Sorted once per union, the answer is a binary
  /// search.
  ///
  /// Empty for every other kind, and empty for a member that names nothing — which is the
  /// `UndefinedUnionMember` refusal, and an answer of `false` either way.
  sorted_members: Vec<u32>,
  /// The positions of [`input_fields`](RawType::input_fields) that [`RawInput::is_required`]
  /// answers `true` for, filled in during validation beside the closure.
  ///
  /// Draft 5.6.4's omitted half asks "which required field did this literal not write", once per
  /// literal offered to this type, and the list is what makes the answer proportional to what it
  /// reports instead of to the declaration. Sieving it at the literal is a walk over every declared
  /// field for a type that may have no required field at all: `input Wide` with `N` fields and `N`
  /// input objects defaulting to `{}` of it is `O(N)` of source, `Θ(N²)` of sieve — 1.97 in the
  /// exponent over the top step of 1 k–16 k and **1.470 s** at 16 k, on a schema `Schema::build`
  /// **accepts**. al8n/smear#198.
  required_input_fields: Vec<u32>,
  /// Whether `@oneOf` is applied to an input object, which makes it draft §3.10.1's OneOf Input
  /// Object, filled in during validation once every extension is merged. `false` for every other
  /// kind.
  one_of: bool,
  /// The description, decoded into the text arena.
  description: Text,
  /// A scalar's `@specifiedBy(url:)`, decoded into the text arena — from the definition or from an
  /// `extend scalar`, which is the one place a type's own text can be added after the definition.
  specified_by: Text,
}

impl RawType {
  fn new(name: Located, kind: TypeKind, built_in: bool) -> Self {
    Self {
      name,
      kind,
      built_in,
      collides_with_built_in: false,
      implements: Vec::new(),
      fields: Vec::new(),
      input_fields: Vec::new(),
      members: Vec::new(),
      enum_values: Vec::new(),
      directives: Vec::new(),
      closure: Vec::new(),
      sorted_members: Vec::new(),
      required_input_fields: Vec::new(),
      one_of: false,
      description: Text::NONE,
      specified_by: Text::NONE,
    }
  }
}

#[derive(Debug)]
struct RawDirectiveDef {
  name: Located,
  args: Declared<MAX_DIRECTIVE_ARGUMENTS>,
  /// The directives written on the definition, at `DIRECTIVE_DEFINITION` (draft §3.13), followed
  /// by the ones its `extend directive`s provide (§3.13.6), which
  /// [`apply_extensions`](SchemaBuilder::apply_extensions) appends: a definition and its
  /// extensions are one location.
  directives: Vec<RawDirectiveUse>,
  locations: DirectiveLocations,
  repeatable: bool,
  built_in: bool,
  /// The description, decoded into the text arena.
  description: Text,
  /// The `@deprecated` written on the definition, its reason decoded into the text arena, or else
  /// the first one its `extend directive`s provide, which
  /// [`apply_extensions`](SchemaBuilder::apply_extensions) takes: what draft §4.2.6's
  /// `isDeprecated` and `deprecationReason` return. A bare one is [`BARE_DEPRECATION`] until its
  /// definition's default is known.
  deprecation: Deprecation,
}

/// A schema, type or directive extension, converted to owned form and applied once every
/// document has been read.
#[derive(Debug, Default)]
struct RawExtension {
  target: Option<Located>,
  kind: Option<TypeKind>,
  /// The directive an `extend directive` names, for draft §3.13.6's "The previous directive must
  /// already be defined". `None` for a schema or type extension.
  directive: Option<Located>,
  implements: Vec<Located>,
  fields: Vec<RawField>,
  input_fields: Vec<RawInput>,
  members: Vec<Located>,
  enum_values: Vec<RawEnumValue>,
  directives: Vec<RawDirectiveUse>,
  /// Root operations, for a `extend schema` rather than a type extension.
  roots: Vec<(RootOperation, Located)>,
  /// Where an `extend schema` was written — its whole span, and the document it was read from —
  /// for draft §3.3.2's "The Schema must already be defined", which has nothing narrower to point
  /// at. `None` for a type or directive extension, which [`target`](RawExtension::target) or
  /// [`directive`](RawExtension::directive) locates.
  schema: Option<DocumentSpan>,
  /// An `extend scalar`'s `@specifiedBy(url:)`, decoded into the text arena.
  specified_by: Text,
  /// An `extend directive`'s `@deprecated`, its reason decoded into the text arena, or
  /// [`BARE_DEPRECATION`] for a bare one until its definition's default is known.
  deprecation: Deprecation,
}

// ---------------------------------------------------------------------------------------------
// the built-in documents
// ---------------------------------------------------------------------------------------------

/// The three constant SDL documents every build injects, parsed.
///
/// Held together rather than separately so the whole set is one `OnceLock` and one initialisation
/// rather than three. It borrows the `&'static str` constants it was parsed from, so the value is
/// `'static` itself and shareable — every field of the AST over a `&'static str` is `Send + Sync`,
/// which the assertion below is the standing proof of.
#[derive(Debug)]
struct BuiltIns {
  introspection: TypeSystemDocument<&'static str>,
  scalars: TypeSystemDocument<&'static str>,
  directives: TypeSystemDocument<&'static str>,
  /// The bytes the three add to the text arena when every one of their definitions is injected.
  ///
  /// [`SchemaBuilder::inject`] reserves this, when it fits, before it injects anything, so the
  /// built-ins' descriptions and defaults — a constant few kilobytes every build decodes again into
  /// a schema of its own — cost the arena one growth rather than one per doubling. Derived from the
  /// documents where they are parsed, so it is computed once per process wherever the parse is
  /// cached and cannot drift from what injection writes.
  text_bytes: usize,
  /// The nodes the three add to the default tables, one per value of every default they declare,
  /// counted where [`BuiltIns::text_bytes`] is and reserved with it.
  default_nodes: usize,
  /// The bytes of string values the three add to the default tables, counted and reserved the same
  /// way.
  default_strings: usize,
}

impl BuiltIns {
  fn parse() -> Self {
    let introspection = SchemaBuilder::parse_builtin(builtin::INTROSPECTION_SDL);
    let scalars = SchemaBuilder::parse_builtin(builtin::BUILT_IN_SCALARS_SDL);
    let directives = SchemaBuilder::parse_builtin(builtin::BUILT_IN_DIRECTIVES_SDL);
    let mut defaults = Measure::default();
    let text_bytes = [&introspection, &scalars, &directives]
      .into_iter()
      .map(|document| built_in_text_bytes(document, &mut defaults))
      .sum();
    Self {
      introspection,
      scalars,
      directives,
      text_bytes,
      default_nodes: defaults.nodes,
      default_strings: defaults.values,
    }
  }
}

/// The bytes one built-in document adds to the text arena: every description it carries and every
/// default it prints, each as ingest writes it.
///
/// The built-in SDL applies no directive, so it writes no deprecation reason and no
/// `specifiedByURL`; `the_built_in_text_reservation_is_exact` is what notices if that stops being
/// true.
fn built_in_text_bytes(
  document: &TypeSystemDocument<&'static str>,
  defaults: &mut Measure,
) -> usize {
  fn described(description: Option<&StringValue<&'static str>>) -> usize {
    description.map_or(0, |description| {
      string_value_len(description.source().as_bytes()).unwrap_or(0)
    })
  }
  fn inputs(values: &[InputValueDefinition<&'static str>], defaults: &mut Measure) -> usize {
    values
      .iter()
      .map(|value| {
        let printed = value.default_value().map_or(0, |default| {
          let mut measure = Measure::default();
          match print::canonical(default.value(), &mut measure) {
            Ok(()) => {
              defaults.nodes += measure.nodes;
              defaults.values += measure.values;
              measure.bytes
            }
            Err(_) => 0,
          }
        });
        described(value.description()) + printed
      })
      .sum::<usize>()
  }
  fn fields(fields: Option<&FieldsDefinition<&'static str>>, defaults: &mut Measure) -> usize {
    fields.map_or(0, |fields| {
      fields
        .field_definitions()
        .iter()
        .map(|field| {
          let args = field.arguments_definition().map_or(0, |arguments| {
            inputs(arguments.input_value_definitions(), defaults)
          });
          described(field.description()) + args
        })
        .sum::<usize>()
    })
  }

  document
    .definitions()
    .iter()
    .map(|entry| {
      let TypeSystemDefinitionOrExtension::Definition(definition) = entry else {
        return 0;
      };
      let members = match definition.node() {
        TypeSystemDefinition::Type(TypeDefinition::Object(def)) => {
          fields(def.fields_definition(), defaults)
        }
        TypeSystemDefinition::Type(TypeDefinition::Interface(def)) => {
          fields(def.fields_definition(), defaults)
        }
        TypeSystemDefinition::Type(TypeDefinition::Enum(def)) => {
          def.enum_values_definition().map_or(0, |values| {
            values
              .enum_value_definitions()
              .iter()
              .map(|value| described(value.description()))
              .sum::<usize>()
          })
        }
        TypeSystemDefinition::Type(TypeDefinition::InputObject(def)) => {
          def.fields_definition().map_or(0, |fields| {
            inputs(fields.input_value_definitions(), defaults)
          })
        }
        TypeSystemDefinition::Directive(def) => def.arguments_definition().map_or(0, |arguments| {
          inputs(arguments.input_value_definitions(), defaults)
        }),
        TypeSystemDefinition::Type(TypeDefinition::Scalar(_) | TypeDefinition::Union(_))
        | TypeSystemDefinition::Schema(_) => 0,
      };
      described(definition.description()) + members
    })
    .sum()
}

/// What lets the parsed documents live in a `static`: a shared reference to one crosses threads.
///
/// Asserted rather than assumed, because the AST offers an `Arc`-backed list-type spelling and a
/// future field that reached for a non-`Sync` cell would otherwise fail at the `OnceLock` with an
/// error that names the lock rather than the type that broke it.
const _: () = {
  const fn sync<T: Sync>() {}
  let _ = sync::<BuiltIns>;
};

// ---------------------------------------------------------------------------------------------
// the read-only half
// ---------------------------------------------------------------------------------------------

/// Everything a draft §3 check reads, borrowed apart from what it writes.
///
/// # What this is for
///
/// A §3 check reads the merged model and appends a diagnostic, and `&mut self` cannot do both at
/// once: `self.push(…)` may not be called while `&self.types[…]` is alive. The other way round it
/// is to copy whatever will be read — but the copy is then made once per *candidate*: one per
/// type, per field, per argument, per directive usage, over a merged schema whose ninety-odd
/// built-in items produce no diagnostic at all. The copies are deep, too, because a [`RawInput`]
/// owns its directives and its default literal.
///
/// Naming the read side as its own set of field borrows makes the two disjoint instead, so a
/// literal is checked where it lies and an owner path rendered only when something is reported.
#[derive(Clone, Copy)]
struct Model<'a> {
  types: &'a [RawType],
  directives: &'a [RawDirectiveDef],
  /// `Sym` to an index into `types`; `u32::MAX` for "not a type".
  type_of_sym: &'a [u32],
  /// `Sym` to an index into `directives`; `u32::MAX` for "not a directive".
  directive_of_sym: &'a [u32],
  schema_directives: &'a [RawDirectiveUse],
  interner: &'a Interner,
  /// The literal spellings, deduplicated. See [`SchemaBuilder::literals`].
  literals: &'a Interner,
  /// See [`SchemaBuilder::built_in_document`].
  built_in_document: Option<u32>,
}

impl<'a> Model<'a> {
  fn text(&self, sym: Sym) -> &'a str {
    self.interner.text(sym)
  }

  fn owner(&self, at: Coordinate) -> String {
    render_owner(self.interner, at)
  }

  fn type_index(&self, sym: Sym) -> Option<usize> {
    index_of(self.type_of_sym, sym)
  }

  fn directive_index(&self, sym: Sym) -> Option<usize> {
    index_of(self.directive_of_sym, sym)
  }

  /// Draft's `IsValidImplementationFieldType`.
  fn is_valid_implementation_type(&self, field: PackedType, implemented: PackedType) -> bool {
    if field.is_non_null() {
      return self.is_valid_implementation_type(field.nullable(), implemented.nullable());
    }
    if let (Some(item), Some(implemented_item)) = (field.list_item(), implemented.list_item()) {
      return self.is_valid_implementation_type(item, implemented_item);
    }
    if field == implemented {
      return true;
    }
    if field.wrappers() != implemented.wrappers() {
      return false;
    }
    self.is_sub_type(field.base_id(), implemented.base_id())
  }

  /// Whether `candidate` is one of `abstract_type`'s possible types, in the draft's wider sense:
  /// union membership, or the interface closure — which, unlike the runtime possible-object
  /// bitsets, includes interfaces implementing interfaces.
  ///
  /// # Both arms are searched, not scanned
  ///
  /// This runs once per field an interface declares, per type implementing it, and both
  /// populations it consults are the document's. `members.iter().any(..)` and
  /// `closure.contains(..)` were therefore two products, one per arm — see
  /// [`RawType::sorted_members`] for the union half's numbers, and the closure half is the same
  /// sentence about an object's interface list: `Θ(interface fields × closure)`, answered on the
  /// first entry only when the interface asked about happens to sort first. `F` fields typed as the
  /// LAST of a `K`-interface closure, `F = K`, is 1.18 in the exponent over 1 k–16 k, 1.34 over the
  /// top step and 38.5 ms at 16 000, against 1.07, 1.14 and 26.6 ms.
  ///
  /// Both lists are already sorted where they are built — [`SchemaBuilder::compute_closures`] sorts
  /// the closure, [`SchemaBuilder::index_union_members`] the members — so neither arm needed an
  /// index built here, only a search instead of a walk.
  fn is_sub_type(&self, candidate: TypeId, abstract_type: TypeId) -> bool {
    if candidate == UNRESOLVED || abstract_type == UNRESOLVED {
      return false;
    }
    let target = &self.types[abstract_type.get() as usize];
    match target.kind {
      TypeKind::Union => target
        .sorted_members
        .binary_search(&candidate.get())
        .is_ok(),
      TypeKind::Interface => self.types[candidate.get() as usize]
        .closure
        .binary_search(&abstract_type.get())
        .is_ok(),
      _ => false,
    }
  }

  fn render_type(&self, packed: PackedType) -> String {
    struct Rendered<'a>(PackedType, &'a str);
    impl core::fmt::Display for Rendered<'_> {
      fn fmt(&self, f: &mut core::fmt::Formatter<'_>) -> core::fmt::Result {
        self.0.write(f, self.1)
      }
    }
    Rendered(packed, self.text(packed.base())).to_string()
  }

  /// One declared argument list, through the ceiling that decides whether it may be walked.
  ///
  /// The only reader of either list in this file, now that `SchemaBuilder` has no accessor of its
  /// own: a `&mut self` pass reaches it through [`SchemaBuilder::split`], which is what the read
  /// and write halves were separated for. See [`Declared`].
  fn arguments(&self, at: ArgumentsOf) -> Args<'a> {
    match at {
      ArgumentsOf::Field(FieldOf { ty, field }) => self.types[ty].fields[field].args.read(),
      ArgumentsOf::Directive(index) => self.directives[index].args.read(),
    }
  }

  fn directive_uses(&self, at: DirectivesOf) -> &'a [RawDirectiveUse] {
    match at {
      DirectivesOf::Schema => self.schema_directives,
      DirectivesOf::Type(ty) => &self.types[ty].directives,
      DirectivesOf::Field(FieldOf { ty, field }) => &self.types[ty].fields[field].directives,
      // The two argument arms are the only ones whose list is behind a ceiling, and their
      // `Refused` arm is unreachable: an `arg` position exists only because the loop that minted
      // it read the same list through the gate and stopped when the gate refused. An empty list
      // is what an unreachable arm should degrade to here — no directive to check, so nothing
      // reported — rather than a diagnostic invented about a list nobody may look at.
      DirectivesOf::FieldArgument(FieldArgumentOf { ty, field, arg }) => {
        match self.types[ty].fields[field].args.read() {
          Args::Bounded(args) => &args[arg].directives,
          Args::Refused => &[],
        }
      }
      DirectivesOf::InputField(FieldOf { ty, field }) => {
        &self.types[ty].input_fields[field].directives
      }
      DirectivesOf::EnumValue(EnumValueOf { ty, value }) => {
        &self.types[ty].enum_values[value].directives
      }
      DirectivesOf::Directive(index) => &self.directives[index].directives,
      DirectivesOf::DirectiveArgument(DirectiveArgumentOf { directive, arg }) => {
        match self.directives[directive].args.read() {
          Args::Bounded(args) => &args[arg].directives,
          Args::Refused => &[],
        }
      }
    }
  }
}

/// Renders a [`Coordinate`] the way the diagnostics have always spelled one.
///
/// Through [`owner_path`] and [`directive_coordinate`] rather than by concatenating here, so the
/// text is the output of the same two functions every eager caller used to call.
fn render_owner(interner: &Interner, at: Coordinate) -> String {
  let mut segments: [&str; 3] = [""; 3];
  segments[0] = match at.head {
    Head::Schema => "schema",
    Head::Named(sym) => interner.text(sym),
  };
  let mut len = 1;
  if let Some(member) = at.member {
    segments[len] = interner.text(member);
    len += 1;
  }
  if let Some(argument) = at.argument {
    segments[len] = interner.text(argument);
    len += 1;
  }
  let path = owner_path(&segments[..len]);
  match at.directive {
    Some(directive) => directive_coordinate(&path, interner.text(directive)),
    None => path,
  }
}

/// A `Sym` to the index of what it names, over a table that spells "nothing" as `u32::MAX`.
///
/// One body and four callers: [`SchemaBuilder`] and [`Model`] each ask it about types and about
/// directives. Written once because two halves of the same builder answering the same question
/// differently is a defect no test would name — and because the fourth copy of a four-line
/// predicate is where that starts.
fn index_of(table: &[u32], sym: Sym) -> Option<usize> {
  match table.get(sym.get() as usize) {
    Some(&index) if index != u32::MAX => Some(index as usize),
    _ => None,
  }
}

/// Whether `@deprecated` is applied in this directive list.
///
/// A free function over the arena rather than a method, because both halves of
/// [`SchemaBuilder::split`] ask it: the read half while walking a list it is holding, and the
/// `&mut self` passes while walking one they re-address.
fn is_deprecated(interner: &Interner, directives: &[RawDirectiveUse]) -> bool {
  directives
    .iter()
    .any(|used| interner.text(used.name.sym) == DEPRECATED)
}

/// Charges one draft `IsValidImplementation` mismatch against
/// [`MAX_INTERFACE_IMPLEMENTATION_MISMATCHES`], and answers whether it may be reported.
///
/// `false` is the ceiling, and it means *stop* rather than *skip*: the caller reports nothing and
/// leaves the loop, which is what keeps the count and the scan on the same side of the ceiling.
/// Skipping instead would pay the whole `Θ(implementors × declared × fields)` product to deliver a
/// list that stopped growing at the first 16 384.
///
/// A free function and not a closure because the count is read at six push sites inside three
/// nested loops, each of which is already holding the error list and the model apart across
/// [`SchemaBuilder::split`].
#[inline]
fn charge(mismatches: &mut usize, truncated: &mut bool) -> bool {
  if *mismatches == MAX_INTERFACE_IMPLEMENTATION_MISMATCHES {
    *truncated = true;
    return false;
  }
  *mismatches += 1;
  true
}

fn push_owned(
  errors: &mut Vec<SchemaError>,
  kind: SchemaErrorKind,
  subject: &str,
  owner: String,
  at: Located,
) {
  errors.push(
    SchemaError::new(kind, subject, at.span)
      .owned_by(owner)
      .in_document(at.document),
  );
}

/// Reports at a position no interned name stands for — a literal, or a whole directive usage.
fn push_at(
  errors: &mut Vec<SchemaError>,
  kind: SchemaErrorKind,
  subject: &str,
  owner: String,
  span: SimpleSpan,
  document: u32,
) {
  errors.push(
    SchemaError::new(kind, subject, span)
      .owned_by(owner)
      .in_document(document),
  );
}

/// Reports at `at` and points back at `related`, each in the document it was read from.
///
/// The two need not share one: a duplicate repeats a definition that may be in another of the
/// builder's documents, so the related position is a [`Located`] and keeps its own.
///
/// Except in an injected built-in definition, at or past `built_in_document`, where the related
/// position is not recorded at all: no source the caller supplied holds those bytes, so a label
/// there would send a renderer past the end of the caller's sources.
fn push_related(
  errors: &mut Vec<SchemaError>,
  built_in_document: Option<u32>,
  kind: SchemaErrorKind,
  subject: &str,
  owner: Option<String>,
  at: Located,
  related: Located,
) {
  let mut error = SchemaError::new(kind, subject, at.span).in_document(at.document);
  if built_in_document.is_none_or(|built_in| related.document < built_in) {
    error = error.related_to(related.span, related.document);
  }
  if let Some(owner) = owner {
    error = error.owned_by(owner);
  }
  errors.push(error);
}

/// Build-wide budget for omitted required input-object fields across every
/// [`SchemaBuilder::check_const_value`] call.
///
/// Separate from [`MAX_MISSING_TRANSITIVE_INTERFACES`] and
/// [`MAX_INTERFACE_IMPLEMENTATION_MISMATCHES`] so one quadratic diagnostic family never starves
/// another, and held on [`SchemaBuilder`] because `check_const_value` runs across multiple passes.
#[derive(Debug, Default)]
struct OmittedInputFields {
  count: usize,
  truncated: bool,
  /// Optional test-only override lowering [`MAX_MISSING_REQUIRED_INPUT_OBJECT_FIELDS`] so unit
  /// tests can exercise truncation without 16,385-omission fixtures. `NonZeroUsize` keeps the
  /// ceiling strictly positive, preserving [`SchemaErrors`]'s invariant that a truncated build
  /// always carries at least one diagnostic.
  #[cfg(test)]
  limit: Option<core::num::NonZeroUsize>,
}

impl OmittedInputFields {
  #[cfg(test)]
  #[inline]
  fn ceiling(&self) -> usize {
    self
      .limit
      .map_or(MAX_MISSING_REQUIRED_INPUT_OBJECT_FIELDS, |limit| {
        limit.get().min(MAX_MISSING_REQUIRED_INPUT_OBJECT_FIELDS)
      })
  }

  /// Whether the omitted-field ceiling has already been exceeded.
  #[inline]
  fn is_truncated(&self) -> bool {
    self.truncated
  }

  /// Charges one omitted required input-object field against the build-wide budget, returning
  /// `false` once the ceiling has been exceeded.
  #[inline]
  fn charge(&mut self) -> bool {
    #[cfg(test)]
    let ceiling = self.ceiling();
    #[cfg(not(test))]
    let ceiling = MAX_MISSING_REQUIRED_INPUT_OBJECT_FIELDS;
    if self.count >= ceiling {
      self.truncated = true;
      return false;
    }
    self.count += 1;
    true
  }
}

/// The mutable halves literal checks write to: the error list, the per-type declaration index,
/// and the build-wide omitted-required-field budget.
struct LiteralState<'a> {
  errors: &'a mut Vec<SchemaError>,
  names: &'a mut DeclaredNames,
  omitted: &'a mut OmittedInputFields,
}

/// The disjoint borrows [`SchemaBuilder::split_indexed`] hands out: the read side and the
/// mutable literal-checking state.
struct SplitIndexed<'a> {
  model: Model<'a>,
  state: LiteralState<'a>,
}

// ---------------------------------------------------------------------------------------------
// the builder
// ---------------------------------------------------------------------------------------------

/// Accumulates type-system documents and produces a [`Schema`].
///
/// Documents are read in the order they are given; extensions are applied only once every
/// document has been read, so an `extend type Foo` may precede `type Foo` and may live in a
/// different document.
///
/// # Stated capacity limits
///
/// Every flat aggregate table in a finished [`Schema`] — fields, input values (field arguments,
/// input-object fields, directive arguments, and the synthetic `__type(name:)` argument),
/// input-object field ranks and attention lists, implemented interfaces, union members, enum
/// values, and the flatten-time implementor table — holds at most `u32::MAX` rows (and, on a
/// 32-bit target, no more than one allocation of a table, its parallel metadata, or a raw
/// declaration or extension list can hold). A build past any of those limits refuses with
/// [`SchemaErrorKind::TooManyNames`], the same refusal path used past [`MAX_SYMBOLS`], and never
/// wraps or panics. An allocator that refuses memory below the stated limits aborts the build, as
/// `std`'s collections do.
#[derive(Debug, Default)]
pub struct SchemaBuilder {
  interner: Interner,
  /// The spellings the **enum** arm keeps, one copy per distinct spelling.
  ///
  /// The one arm of the three that still retains bytes, because its verdict is not decidable where
  /// the literal is read: see [`RawShape`] for that, for what the numeric arms retain instead, and
  /// for the measurement of what interning replaced.
  ///
  /// A second arena rather than a second use of `interner`, for two reasons that both bite. The
  /// name arena's symbol space is dense-indexed — `type_of_sym`, `directive_of_sym` and
  /// `Positions`'s table are all `Θ(symbols)` — so a member spelling that names nothing declared
  /// would widen every one of them for a lookup that can never hit; and the finished [`Schema`]
  /// keeps that arena, so the spelling would outlive the build that read it. This one is dropped
  /// with the builder: [`SchemaBuilder::flatten`] destructures the name arena out and lets the rest
  /// go.
  literals: Interner,
  types: Vec<RawType>,
  /// `Sym` to an index into `types`, dense over the symbol space; `u32::MAX` for "not a type".
  type_of_sym: Vec<u32>,
  directives: Vec<RawDirectiveDef>,
  /// `Sym` to an index into `directives`; `u32::MAX` for "not a directive".
  directive_of_sym: Vec<u32>,
  roots: [Option<Located>; 3],
  /// The `schema` definition's span, and the document it was read from.
  schema_definition: Option<DocumentSpan>,
  /// `SCHEMA`-location directives, from the `schema` definition and every `extend schema`.
  ///
  /// One list rather than one per definition, because apollo and the draft both treat the schema
  /// and its extensions as a single location for the repeatability rule.
  schema_directives: Vec<RawDirectiveUse>,
  extensions: Vec<RawExtension>,
  errors: Vec<SchemaError>,
  document: u32,
  /// The document index the injected built-in definitions report under — one past the last
  /// document the caller supplied — recorded as they are injected, and `None` until then.
  ///
  /// No source the caller holds has that index, so a related position at or past it is not
  /// recorded: see [`push_related`].
  built_in_document: Option<u32>,
  /// One lookup index per input object, shared by every literal validation. Empty until a
  /// declaration is asked; see [`DeclaredNames`].
  declared_names: DeclaredNames,
  /// Set when any of the three ceilings that stop a list rather than the pass —
  /// [`MAX_MISSING_TRANSITIVE_INTERFACES`], [`MAX_INTERFACE_IMPLEMENTATION_MISMATCHES`], and
  /// [`MAX_MISSING_REQUIRED_INPUT_OBJECT_FIELDS`] — stopped one, and read by
  /// [`SchemaBuilder::finish`] to decide which [`SchemaErrors`] constructor the refusal takes.
  ///
  /// ONE FLAG FOR ALL THREE, because [`SchemaErrors::is_exhaustive`] answers whether a ceiling
  /// stopped the list and not which. The budgets are separate — one list truncating must not
  /// delete the others, which is [`MAX_INTERFACE_IMPLEMENTATION_MISMATCHES`]'s own header — and
  /// what a caller reads off the result is the same sentence either way: something the builder
  /// had to say is not here.
  truncated: bool,
  /// Build-wide budget for omitted required input-object fields in constant values.
  omitted_input_fields: OmittedInputFields,
  /// The strings the finished schema keeps. See [`TextArena`].
  texts: TextArena,
  /// Whether ingest read a bare `@deprecated`, so that
  /// [`SchemaBuilder::resolve_bare_deprecations`] walks the tables, and writes the reason they
  /// share, for a build that has one to resolve and for no other.
  bare_deprecations: bool,
  /// Set when ingest met a single declaration or extension list past its row ceiling (or, on a
  /// 32-bit target, past what one allocation of its raw rows can hold), and read by
  /// [`SchemaBuilder::finish`] as [`SchemaErrorKind::TooManyNames`].
  table_refused: bool,
  /// Optional test-only override capping [`SchemaBuilder::admit_raw_list`] so unit tests can
  /// exercise raw-list short-circuiting without multi-million-element AST fixtures.
  #[cfg(test)]
  raw_list_limit: Option<u32>,
  /// The `schema` definition's description, decoded into [`SchemaBuilder::texts`].
  schema_description: Text,
  /// Every declared default's values. See [`DefaultTables`].
  defaults: DefaultTables,
}

impl SchemaBuilder {
  /// Creates an empty builder.
  #[inline]
  pub fn new() -> Self {
    Self::default()
  }

  /// Reads one type-system document.
  ///
  /// Definitions are recorded immediately; extensions are deferred to [`SchemaBuilder::finish`].
  /// Errors are accumulated rather than returned, so a caller sees every problem in every
  /// document at the end rather than one at a time.
  ///
  /// # A leaf reads the same every time
  ///
  /// Every leaf of `doc`, a name, a string, a number or an enum value, must give the same bytes on
  /// every call to `as_ref`: the build reads a leaf more than once, and checks a default from one
  /// read and keeps it from another. A source whose bytes change between reads is a logic error,
  /// as a `HashMap` key whose hash changes is. The build's outcome is then unspecified: it may
  /// refuse, keep a default other than the one it validated, or panic. It is never undefined
  /// behaviour.
  pub fn document<S>(&mut self, doc: &TypeSystemDocument<S>) -> &mut Self
  where
    S: AsRef<[u8]>,
  {
    for entry in doc.definitions() {
      // A refused build reads nothing more: no arena grows again, and every row a definition adds
      // would be dropped with the build. See [`SchemaBuilder::refused`].
      if self.refused() || self.table_refused {
        break;
      }
      match entry {
        TypeSystemDefinitionOrExtension::Definition(described) => {
          self.definition(described.node(), described.description(), false);
        }
        TypeSystemDefinitionOrExtension::Extension(extension) => {
          self.extension(extension);
        }
      }
    }
    self.document += 1;
    self
  }

  /// Consumes the builder and produces a schema, or every reason it is not one.
  ///
  /// Refuses with [`SchemaErrorKind::TooManyNames`] if distinct names exceed [`MAX_SYMBOLS`] or if
  /// any flat aggregate table — fields, input values, input-object field ranks and attention lists,
  /// implemented interfaces, union members, enum values, or implementor pairs — exceeds `u32::MAX`
  /// rows (or, on a 32-bit target, what one allocation of the table, its parallel metadata, or a
  /// raw declaration or extension list can hold).
  pub fn finish(self) -> Result<Schema, SchemaErrors> {
    self.finish_within(TableLimits::DEFAULT)
  }

  fn finish_within(mut self, limits: TableLimits) -> Result<Schema, SchemaErrors> {
    let limits = limits.clamped();
    // The arenas are asked after each of the steps that write to them: ingest reads the document's
    // own names and literals, injection reads the built-ins', resolving the bare `@deprecated`s
    // writes the one reason they share, and applying an extension only resolves symbols already
    // in. The first ask is what keeps injection from running over a refused arena at all — every
    // built-in name would come back as the same placeholder, and `type_definition` would file each
    // one as a redefinition of the last — and the second keeps the extensions from being applied
    // to a build injection refused.
    if self.table_refused {
      return Err(too_many_names());
    }
    if let Some(refusal) = self.arena_refusal() {
      return Err(refusal);
    }

    // Injection precedes extension so that `extend scalar Int @tag(...)` — extending something
    // the specification provided rather than something the document defined — is not reported as
    // an undefined target. Whether a built-in is injected at all is decided by the *definitions*,
    // all of which are already in, so the order does not change what gets replaced.
    self.inject_built_ins();
    if let Some(refusal) = self.arena_refusal() {
      return Err(refusal);
    }
    // The presumed roots precede extension too: an `extend schema` beside no `schema` definition
    // extends the schema that omitting one defines, so that schema's roots are in place first.
    self.presume_default_roots();
    self
      .apply_extensions(limits)
      .map_err(TableLimitExceeded::into_schema_errors)?;
    // Last of the steps that complete the definitions, because it reads the effective
    // `@deprecated`, which injection decides, and patches what the extensions carried in with them.
    self.resolve_bare_deprecations();

    if let Some(refusal) = self.arena_refusal() {
      return Err(refusal);
    }

    self
      .check_table_limits(limits)
      .map_err(TableLimitExceeded::into_schema_errors)?;

    self.validate();

    if !self.errors.is_empty() {
      // The three ceilings that stop a list rather than the pass:
      // [`MAX_MISSING_TRANSITIVE_INTERFACES`], [`MAX_INTERFACE_IMPLEMENTATION_MISMATCHES`], and
      // [`MAX_MISSING_REQUIRED_INPUT_OBJECT_FIELDS`], each holding a separate budget against one
      // flag. Every other refusal path below and above this one hands `SchemaErrors::new` a list
      // that is every reason it has.
      return Err(if self.truncated {
        SchemaErrors::truncated(self.errors)
      } else {
        SchemaErrors::new(self.errors)
      });
    }
    self.flatten(limits)
  }

  /// The one diagnostic a build whose arena stopped growing can honestly make.
  ///
  /// Exactly one, and everything accumulated before it is dropped rather than reported beside it.
  /// A refused arena answers every later spelling with the same placeholder, so what the rules see
  /// is one name defined over and over: padding an arena to `u32::MAX` under a document holding a
  /// single type produced **fifteen** duplicate-definition diagnostics, none of which is about
  /// anything the caller wrote. A refusal ends the document, the way a nesting refusal does —
  /// al8n/smear#179.
  ///
  /// The span is the document's default rather than a position, because there is no position: the
  /// arena is full, not the spelling that found it full, and the next spelling of any length would
  /// have been refused just the same.
  fn arena_refusal(&self) -> Option<SchemaErrors> {
    self.refused().then(|| {
      SchemaErrors::new(vec![SchemaError::new(
        SchemaErrorKind::TooManyInternedBytes,
        "schema",
        SimpleSpan::default(),
      )])
    })
  }

  /// Whether the build has refused: one of its three arenas — the names, the enum spellings and
  /// the text — has stopped growing.
  ///
  /// The one predicate every arena answers to, and it allocates nothing. Each site about to write
  /// to an arena asks it first, so once one arena refuses, none grows again, which is what makes
  /// it terminal; [`SchemaBuilder::finish`] reads it as the build's refusal.
  #[inline]
  fn refused(&self) -> bool {
    self.interner.refused().is_some() || self.literals.refused().is_some() || self.texts.refused
  }

  /// Checks whether a single declaration or extension list of `len` raw rows of `T` fits under
  /// `limit` (and, on a 32-bit target, within one allocation of `T`). Sets `self.table_refused`
  /// when over the limit so ingest skips collecting the list and [`SchemaBuilder::finish`] returns
  /// [`SchemaErrorKind::TooManyNames`].
  #[inline]
  fn admit_raw_list<T>(&mut self, len: usize, limit: u32) -> bool {
    let cap = limit.min(max_table_rows(core::mem::size_of::<T>()));
    #[cfg(test)]
    let cap = self
      .raw_list_limit
      .map_or(cap, |override_cap| cap.min(override_cap));
    if !self.table_refused && row_index(u64::try_from(len).unwrap_or(u64::MAX), cap).is_ok() {
      return true;
    }
    self.reject_raw_list()
  }

  #[cold]
  #[inline(never)]
  fn reject_raw_list(&mut self) -> bool {
    if !self.refused() {
      self.table_refused = true;
    }
    false
  }

  /// Checks a type or extension's field list and every nested field argument list against their
  /// raw-row ceilings before ingest allocates any raw vectors or records diagnostics for that
  /// declaration.
  #[inline]
  fn admit_fields<S>(&mut self, fields: Option<&FieldsDefinition<S>>) -> bool
  where
    S: AsRef<[u8]>,
  {
    let Some(fields) = fields else {
      return true;
    };
    let entries = fields.field_definitions();
    if !self.admit_raw_list::<RawField>(entries.len(), TableLimits::DEFAULT.fields) {
      return false;
    }
    for field in entries {
      if let Some(arguments) = field.arguments_definition()
        && !self.admit_raw_list::<RawInput>(
          arguments.input_value_definitions().len(),
          TableLimits::DEFAULT.inputs,
        )
      {
        return false;
      }
    }
    true
  }

  // -- error helpers --------------------------------------------------------------------------

  fn push(&mut self, kind: SchemaErrorKind, subject: &str, at: Located) {
    self
      .errors
      .push(SchemaError::new(kind, subject, at.span).in_document(at.document));
  }

  fn push_owned(&mut self, kind: SchemaErrorKind, subject: &str, owner: String, at: Located) {
    push_owned(&mut self.errors, kind, subject, owner, at);
  }

  fn push_related(
    &mut self,
    kind: SchemaErrorKind,
    subject: &str,
    owner: Option<String>,
    at: Located,
    related: Located,
  ) {
    push_related(
      &mut self.errors,
      self.built_in_document,
      kind,
      subject,
      owner,
      at,
      related,
    );
  }

  /// The read side and the write side, borrowed apart. See [`Model`].
  fn split(&mut self) -> (Model<'_>, &mut Vec<SchemaError>) {
    let SplitIndexed { model, state } = self.split_indexed();
    (model, state.errors)
  }

  /// [`split`](SchemaBuilder::split), with the literal-checking index and omitted-field budget
  /// borrowed apart from the read side.
  ///
  /// Field borrows rather than locals, because the index is a function of the declarations alone
  /// and the omitted-field budget is build-wide: the checks that read literals are reached from
  /// multiple `&mut self` passes, and an index per pass would sort one declaration once for each
  /// of them. See [`DeclaredNames`] and [`MAX_MISSING_REQUIRED_INPUT_OBJECT_FIELDS`].
  fn split_indexed(&mut self) -> SplitIndexed<'_> {
    SplitIndexed {
      model: Model {
        types: &self.types,
        directives: &self.directives,
        type_of_sym: &self.type_of_sym,
        directive_of_sym: &self.directive_of_sym,
        schema_directives: &self.schema_directives,
        interner: &self.interner,
        literals: &self.literals,
        built_in_document: self.built_in_document,
      },
      state: LiteralState {
        errors: &mut self.errors,
        names: &mut self.declared_names,
        omitted: &mut self.omitted_input_fields,
      },
    }
  }

  // -- interning ------------------------------------------------------------------------------

  /// Interns a name, or once the build has refused, answers the name arena's placeholder and
  /// writes nothing. See [`SchemaBuilder::refused`].
  #[inline]
  fn intern_name(&mut self, bytes: &[u8]) -> Sym {
    if self.refused() {
      return self.interner.refuse();
    }
    self.interner.intern(bytes)
  }

  /// Interns an enum member's spelling, as [`SchemaBuilder::intern_name`] interns a name.
  #[inline]
  fn intern_spelling(&mut self, bytes: &[u8]) -> Sym {
    if self.refused() {
      return self.literals.refuse();
    }
    self.literals.intern(bytes)
  }

  fn located<S>(&mut self, name: &Name<S>) -> Located
  where
    S: AsRef<[u8]>,
  {
    let bytes = name.source().as_ref();
    let span = *name.as_span();
    let document = self.document;
    if !is_name(bytes) {
      // Unreachable from parsed input; reachable from a hand-assembled AST, and the arena's
      // ASCII invariant is what makes `Schema::name` infallible, so it is checked.
      let rendered = String::from_utf8_lossy(bytes).to_string();
      self.errors.push(
        SchemaError::new(SchemaErrorKind::InvalidName, &rendered, span).in_document(document),
      );
      let sym = self.intern_name(b"__invalid");
      return Located {
        sym,
        span,
        document,
      };
    }
    let sym = self.intern_name(bytes);
    Located {
      sym,
      span,
      document,
    }
  }

  fn text(&self, sym: Sym) -> &str {
    self.interner.text(sym)
  }

  /// Renders a [`Coordinate`], for the callers that have `&self` rather than a [`Model`].
  fn owner(&self, at: Coordinate) -> String {
    render_owner(&self.interner, at)
  }

  // -- the text arena -------------------------------------------------------------------------

  /// Decodes a description into the text arena, or answers [`Text::NONE`] for none.
  fn describe<S>(&mut self, description: Option<&StringValue<S>>, subject: Head) -> Text
  where
    S: AsRef<[u8]>,
  {
    match description {
      Some(description) => self.keep(description, subject),
      None => Text::NONE,
    }
  }

  /// Decodes one string the schema keeps into the text arena, refusing one it cannot read.
  ///
  /// A string the schema does not keep — any other directive argument — is never decoded at all:
  /// [`RawShape::String`] is a shape, and its bytes are dropped where the literal is read.
  fn keep<S>(&mut self, value: &StringValue<S>, subject: Head) -> Text
  where
    S: AsRef<[u8]>,
  {
    if self.refused() {
      return Text::NONE;
    }
    match self.texts.string(value.source().as_ref()) {
      Ok(text) => text,
      Err(_) => {
        self.unreadable(subject, *value.span());
        Text::NONE
      }
    }
  }

  /// Keeps a declared default: one walk writes its canonical text into the text arena and its
  /// values into the default tables, and answers the canonical text and the root's slot, or
  /// [`NO_DEFAULT`] for a default it does not keep.
  ///
  /// # Refused at the first piece past a limit
  ///
  /// Each write is checked against its destination's limit before it is made. A default past one
  /// is refused at that piece, what it wrote is truncated, and the refusal is the build's, as a
  /// full arena is; the capacity it grew stays. A string the walk cannot read is reported, and a
  /// literal past the depth `const_value` refused a moment ago is not reported again. A build that
  /// has already refused, through any of its arenas, reports that refusal alone, so its default is
  /// not walked at all.
  fn print_default<S>(&mut self, value: &ConstInputValue<S>, subject: Sym) -> (Text, u32)
  where
    S: AsRef<[u8]>,
  {
    if self.refused() {
      return (Text::NONE, NO_DEFAULT);
    }
    match print::keep(value, &mut self.texts, &mut self.defaults) {
      Ok((root, text)) => (text, root),
      Err(Unprinted::Refused) => {
        self.texts.refused = true;
        (Text::NONE, NO_DEFAULT)
      }
      // `const_value` refused this literal for its depth a moment ago, and one defect reports once.
      Err(Unprinted::TooDeep) => (Text::NONE, NO_DEFAULT),
      Err(Unprinted::Unreadable(span)) => {
        self.unreadable(Head::Named(subject), span);
        (Text::NONE, NO_DEFAULT)
      }
    }
  }

  /// Reports text the schema would keep and cannot, as [`SchemaErrorKind::UnreadableText`].
  ///
  /// Refused rather than stored lossily, as [`SchemaErrorKind::InvalidName`] refuses a name: a
  /// replacement character in a description is a different description, and the arena is a `str`
  /// so that every reader of it can be infallible.
  fn unreadable(&mut self, subject: Head, span: SimpleSpan) {
    let subject = match subject {
      Head::Schema => String::from("schema"),
      Head::Named(sym) => self.text(sym).to_owned(),
    };
    self.errors.push(
      SchemaError::new(SchemaErrorKind::UnreadableText, &subject, span).in_document(self.document),
    );
  }

  /// Reads the `@deprecated` applied in a written list, its reason decoded into the text arena.
  ///
  /// A written `reason` that is a string is decoded. Any other — `null`, or a value of another
  /// shape — answers `Deprecated(Text::NONE)`, deprecated with `null` for a reason. Against the
  /// specified `reason: String!` (draft §3.13.3) every such value reaches `check_const_value` and
  /// is `InvalidDirectiveArgumentValue`, so that answer is for a build that is refused; a document
  /// that redefines `@deprecated` with a `reason` that accepts the value builds with it.
  ///
  /// A bare one answers [`BARE_DEPRECATION`], and the build records that it read one: its reason
  /// is its definition's default, which is not known yet. See
  /// [`SchemaBuilder::resolve_bare_deprecations`].
  fn deprecation<S>(&mut self, directives: Option<&ConstDirectives<S>>, subject: Sym) -> Deprecation
  where
    S: AsRef<[u8]>,
  {
    let Some(directive) = applied(directives, DEPRECATED) else {
      return Deprecation::NotDeprecated;
    };
    match argument(directive, b"reason") {
      None => {
        self.bare_deprecations = true;
        BARE_DEPRECATION
      }
      Some(ConstInputValue::String(reason)) => {
        Deprecation::Deprecated(self.keep(reason, Head::Named(subject)))
      }
      Some(_) => Deprecation::Deprecated(Text::NONE),
    }
  }

  /// Gives every bare `@deprecated` the reason its definition's default supplies, in place of the
  /// [`BARE_DEPRECATION`] ingest recorded.
  ///
  /// Draft §6.4.1's `CoerceArgumentValues` gives an argument that is not written its definition's
  /// default, and a usage's `reason` is read by the same rule. The definition is the effective
  /// `@deprecated`: a document's own, which replaces the specified one, or else the specified
  /// one. graphql-js reads every bare `@deprecated` against its own specified definition instead,
  /// so a document that replaces it with another default reads differently there.
  ///
  /// # Why here
  ///
  /// The effective definition is known only once [`SchemaBuilder::inject_built_ins`] has run,
  /// after every document has been read, so a usage cannot be resolved where it is read: the
  /// replacement may come after it, or in a later document. [`apply_extensions`] has run too, so
  /// an `extend directive`'s `@deprecated` and the members an extension adds are already in the
  /// two tables walked here.
  ///
  /// And nothing reads a reason before this. Of the steps that run first, only [`apply_extensions`]
  /// reads a [`Deprecation`] at all, to ask whether a directive is already deprecated, which the
  /// placeholder answers truly. The draft §3 passes that run after never read one — they ask
  /// whether `@deprecated` is written, of the directive lists — and [`SchemaBuilder::flatten`],
  /// which copies every reason into the schema, runs last.
  ///
  /// # What it costs
  ///
  /// Nothing for a build that read no bare `@deprecated`. For one that did, a walk over the tables
  /// and one string in the text arena, written once and shared by every usage, under the arena's
  /// own ceiling: a refusal there is the `TooManyInternedBytes` [`SchemaBuilder::finish`] asks for
  /// next.
  ///
  /// [`apply_extensions`]: SchemaBuilder::apply_extensions
  fn resolve_bare_deprecations(&mut self) {
    if !self.bare_deprecations {
      return;
    }
    let resolved = Deprecation::Deprecated(self.bare_deprecation_reason());
    let resolve = |deprecation: &mut Deprecation| {
      if *deprecation == BARE_DEPRECATION {
        *deprecation = resolved;
      }
    };
    for ty in &mut self.types {
      for field in &mut ty.fields {
        resolve(&mut field.deprecation);
        if let ArgsMut::Bounded(args) = field.args.read_mut() {
          for arg in args {
            resolve(&mut arg.deprecation);
          }
        }
      }
      for field in &mut ty.input_fields {
        resolve(&mut field.deprecation);
      }
      for value in &mut ty.enum_values {
        resolve(&mut value.deprecation);
      }
    }
    for directive in &mut self.directives {
      resolve(&mut directive.deprecation);
      if let ArgsMut::Bounded(args) = directive.args.read_mut() {
        for arg in args {
          resolve(&mut arg.deprecation);
        }
      }
    }
  }

  /// The reason a bare `@deprecated` takes: the default of the effective definition's `reason`,
  /// read as [`SchemaBuilder::deprecation`] reads a written one.
  ///
  /// A string is the reason, decoded into the text arena — `No longer supported` for the specified
  /// definition. Everything else answers [`Text::NONE`], deprecated with `null` for a reason: a
  /// `null` default; no default, which is `null` for a nullable `reason` and, for a non-null one,
  /// a usage the build refuses as `MissingRequiredDirectiveArgument`; a definition with no
  /// `reason` at all; and a default of another shape, as a written reason of that shape answers.
  ///
  /// The value is read from the default tables, where the walk that kept the default decoded it,
  /// and copied into the arena as it is.
  fn bare_deprecation_reason(&mut self) -> Text {
    if self.refused() {
      return Text::NONE;
    }
    // Injection put the specified definition in unless a document had defined its own, so this is
    // found on every build that reaches here; `Text::NONE` is the answer that invents nothing.
    let Some(index) = self
      .interner
      .lookup(DEPRECATED.as_bytes())
      .and_then(|sym| self.directive_index(sym))
    else {
      return Text::NONE;
    };
    // A list past its ceiling is a refused build, and the arguments are not there to read.
    let Args::Bounded(args) = self.directives[index].args.read() else {
      return Text::NONE;
    };
    let Some(root) = args
      .iter()
      .find(|arg| self.interner.text(arg.name.sym) == "reason")
      .map(|reason| reason.default_root)
    else {
      return Text::NONE;
    };
    // Read from the builder's own tables: no `Schema` exists yet to lend the public view.
    match self.defaults.string_value(root) {
      Some(reason) => self.texts.copy(reason),
      None => Text::NONE,
    }
  }

  /// Reads the `url` of the `@specifiedBy` applied in a written list, decoded into the text arena.
  ///
  /// [`Text::NONE`] when there is none, or when its `url` is not a string, which
  /// `MissingRequiredDirectiveArgument` and `InvalidDirectiveArgumentValue` report.
  fn specified_by<S>(&mut self, directives: Option<&ConstDirectives<S>>, subject: Sym) -> Text
  where
    S: AsRef<[u8]>,
  {
    match applied(directives, SPECIFIED_BY).and_then(|directive| argument(directive, b"url")) {
      Some(ConstInputValue::String(url)) => self.keep(url, Head::Named(subject)),
      _ => Text::NONE,
    }
  }

  // -- ingest ---------------------------------------------------------------------------------

  fn definition<S>(
    &mut self,
    definition: &TypeSystemDefinition<S>,
    description: Option<&StringValue<S>>,
    built_in: bool,
  ) where
    S: AsRef<[u8]>,
  {
    match definition {
      TypeSystemDefinition::Type(ty) => self.type_definition(ty, description, built_in),
      TypeSystemDefinition::Directive(directive) => {
        self.directive_definition(directive, description, built_in)
      }
      TypeSystemDefinition::Schema(schema) => self.schema_definition(schema, description),
    }
  }

  fn type_definition<S>(
    &mut self,
    definition: &TypeDefinition<S>,
    description: Option<&StringValue<S>>,
    built_in: bool,
  ) where
    S: AsRef<[u8]>,
  {
    match definition {
      TypeDefinition::Scalar(def) => self.scalar(def, description, built_in),
      TypeDefinition::Object(def) => self.object(def, description, built_in),
      TypeDefinition::Interface(def) => self.interface(def, description, built_in),
      TypeDefinition::Union(def) => self.union(def, description, built_in),
      TypeDefinition::Enum(def) => self.enumeration(def, description, built_in),
      TypeDefinition::InputObject(def) => self.input_object(def, description, built_in),
    }
  }

  fn finish_type<S>(&mut self, mut raw: RawType, description: Option<&StringValue<S>>)
  where
    S: AsRef<[u8]>,
  {
    raw.description = self.describe(description, Head::Named(raw.name.sym));
    self.record_type(raw);
  }

  fn record_type(&mut self, raw: RawType) {
    let sym = raw.name.sym;
    if let Some(previous) = self.type_index(sym) {
      let related = self.types[previous].name;
      let subject = self.text(sym).to_owned();
      self.push_related(
        SchemaErrorKind::DuplicateTypeName,
        &subject,
        None,
        raw.name,
        related,
      );
      return;
    }
    let index = self.types.len() as u32;
    self.set_type_index(sym, index);
    self.types.push(raw);
  }

  fn type_index(&self, sym: Sym) -> Option<usize> {
    index_of(&self.type_of_sym, sym)
  }

  fn set_type_index(&mut self, sym: Sym, index: u32) {
    let slot = sym.get() as usize;
    if self.type_of_sym.len() <= slot {
      self.type_of_sym.resize(slot + 1, u32::MAX);
    }
    self.type_of_sym[slot] = index;
  }

  fn directive_index(&self, sym: Sym) -> Option<usize> {
    index_of(&self.directive_of_sym, sym)
  }

  fn set_directive_index(&mut self, sym: Sym, index: u32) {
    let slot = sym.get() as usize;
    if self.directive_of_sym.len() <= slot {
      self.directive_of_sym.resize(slot + 1, u32::MAX);
    }
    self.directive_of_sym[slot] = index;
  }

  fn scalar<S>(
    &mut self,
    def: &ScalarTypeDefinition<S>,
    description: Option<&StringValue<S>>,
    built_in: bool,
  ) where
    S: AsRef<[u8]>,
  {
    let name = self.located(def.name());
    let mut raw = RawType::new(name, TypeKind::Scalar, built_in);
    raw.directives = self.directive_uses(def.directives(), DirectiveLocation::Scalar);
    raw.specified_by = self.specified_by(def.directives(), name.sym);
    self.finish_type(raw, description);
  }

  fn object<S>(
    &mut self,
    def: &ObjectTypeDefinition<S>,
    description: Option<&StringValue<S>>,
    built_in: bool,
  ) where
    S: AsRef<[u8]>,
  {
    if let Some(list) = def.implements()
      && !self.admit_raw_list::<Located>(list.interfaces().len(), MAX_TABLE_ROWS)
    {
      return;
    }
    if !self.admit_fields(def.fields_definition()) {
      return;
    }
    let name = self.located(def.name());
    let mut raw = RawType::new(name, TypeKind::Object, built_in);
    raw.implements = self.implements(def.implements());
    raw.directives = self.directive_uses(def.directives(), DirectiveLocation::Object);
    raw.fields = self.fields(def.fields_definition());
    self.finish_type(raw, description);
  }

  fn interface<S>(
    &mut self,
    def: &InterfaceTypeDefinition<S>,
    description: Option<&StringValue<S>>,
    built_in: bool,
  ) where
    S: AsRef<[u8]>,
  {
    if let Some(list) = def.implements()
      && !self.admit_raw_list::<Located>(list.interfaces().len(), MAX_TABLE_ROWS)
    {
      return;
    }
    if !self.admit_fields(def.fields_definition()) {
      return;
    }
    let name = self.located(def.name());
    let mut raw = RawType::new(name, TypeKind::Interface, built_in);
    raw.implements = self.implements(def.implements());
    raw.directives = self.directive_uses(def.directives(), DirectiveLocation::Interface);
    raw.fields = self.fields(def.fields_definition());
    self.finish_type(raw, description);
  }

  fn union<S>(
    &mut self,
    def: &UnionTypeDefinition<S>,
    description: Option<&StringValue<S>>,
    built_in: bool,
  ) where
    S: AsRef<[u8]>,
  {
    if let Some(list) = def.member_types()
      && !self.admit_raw_list::<Located>(list.members().len(), MAX_TABLE_ROWS)
    {
      return;
    }
    let name = self.located(def.name());
    let mut raw = RawType::new(name, TypeKind::Union, built_in);
    raw.directives = self.directive_uses(def.directives(), DirectiveLocation::Union);
    raw.members = self.members(def.member_types());
    self.finish_type(raw, description);
  }

  fn enumeration<S>(
    &mut self,
    def: &EnumTypeDefinition<S>,
    description: Option<&StringValue<S>>,
    built_in: bool,
  ) where
    S: AsRef<[u8]>,
  {
    if let Some(values) = def.enum_values_definition()
      && !self.admit_raw_list::<RawEnumValue>(
        values.enum_value_definitions().len(),
        TableLimits::DEFAULT.enum_values,
      )
    {
      return;
    }
    let name = self.located(def.name());
    let mut raw = RawType::new(name, TypeKind::Enum, built_in);
    raw.directives = self.directive_uses(def.directives(), DirectiveLocation::Enum);
    raw.enum_values = self.enum_values(def.enum_values_definition());
    self.finish_type(raw, description);
  }

  fn input_object<S>(
    &mut self,
    def: &InputObjectTypeDefinition<S>,
    description: Option<&StringValue<S>>,
    built_in: bool,
  ) where
    S: AsRef<[u8]>,
  {
    if let Some(fields) = def.fields_definition()
      && !self.admit_raw_list::<RawInput>(
        fields.input_value_definitions().len(),
        TableLimits::DEFAULT.inputs,
      )
    {
      return;
    }
    let name = self.located(def.name());
    let mut raw = RawType::new(name, TypeKind::InputObject, built_in);
    raw.directives = self.directive_uses(def.directives(), DirectiveLocation::InputObject);
    raw.input_fields = self.input_fields(def.fields_definition());
    self.finish_type(raw, description);
  }

  fn directive_definition<S>(
    &mut self,
    def: &DirectiveDefinition<S>,
    description: Option<&StringValue<S>>,
    built_in: bool,
  ) where
    S: AsRef<[u8]>,
  {
    if let Some(arguments) = def.arguments_definition()
      && !self.admit_raw_list::<RawInput>(
        arguments.input_value_definitions().len(),
        TableLimits::DEFAULT.inputs,
      )
    {
      return;
    }
    let name = self.located(def.name());
    let description = self.describe(description, Head::Named(name.sym));
    let args = match def.arguments_definition() {
      Some(arguments) => self.input_values(
        arguments.input_value_definitions(),
        DirectiveLocation::ArgumentDefinition,
      ),
      None => Vec::new(),
    };
    let directives = self.directive_uses(def.directives(), DirectiveLocation::DirectiveDefinition);
    let deprecation = self.deprecation(def.directives(), name.sym);
    let mut locations = DirectiveLocations::EMPTY;
    for location in def.locations().locations() {
      if let Some(mapped) = map_location(location) {
        locations.insert(mapped);
      }
    }
    let repeatable = def.repeatable();

    if let Some(previous) = self.directive_index(name.sym) {
      let related = self.directives[previous].name;
      let subject = self.text(name.sym).to_owned();
      self.push_related(
        SchemaErrorKind::DuplicateDirectiveDefinition,
        &subject,
        None,
        name,
        related,
      );
      return;
    }
    let index = self.directives.len() as u32;
    self.set_directive_index(name.sym, index);
    self.directives.push(RawDirectiveDef {
      name,
      args: args.into(),
      directives,
      locations,
      repeatable,
      built_in,
      description,
      deprecation,
    });
  }

  fn schema_definition<S>(
    &mut self,
    def: &SchemaDefinition<S>,
    description: Option<&StringValue<S>>,
  ) where
    S: AsRef<[u8]>,
  {
    let span = *def.span();
    if let Some(previous) = self.schema_definition {
      self.errors.push(
        SchemaError::new(SchemaErrorKind::DuplicateSchemaDefinition, "schema", span)
          .in_document(self.document)
          .related_to(previous.span, previous.document),
      );
      return;
    }
    self.schema_definition = Some(DocumentSpan {
      span,
      document: self.document,
    });
    self.schema_description = self.describe(description, Head::Schema);
    let directives = self.directive_uses(def.directives(), DirectiveLocation::Schema);
    self.schema_directives.extend(directives);
    for root in def
      .root_operation_types_definition()
      .root_operation_type_definitions()
    {
      let operation = map_operation(root.operation_type());
      let target = self.located(root.name());
      self.set_root(operation, target);
    }
  }

  fn set_root(&mut self, operation: RootOperation, target: Located) {
    if let Some(previous) = self.roots[operation.index()] {
      let subject = operation.as_str();
      self.push_related(
        SchemaErrorKind::DuplicateRootOperationType,
        subject,
        None,
        target,
        previous,
      );
      return;
    }
    self.roots[operation.index()] = Some(target);
  }

  fn implements<S, C>(
    &mut self,
    implements: Option<&ImplementInterfaces<Name<S>, C>>,
  ) -> Vec<Located>
  where
    S: AsRef<[u8]>,
    C: AsRef<[Name<S>]>,
  {
    match implements {
      None => Vec::new(),
      Some(list) => list
        .interfaces()
        .iter()
        .map(|name| {
          // Interned from the borrowed slice: `to_owned()` stood here, which is an allocation and
          // a copy of a caller-sized name per interface written, and the interner copies what it
          // keeps anyway. The borrow is the argument's and not `self`'s, so nothing needed it.
          let span = *name.as_span();
          let document = self.document;
          let sym = self.intern_name(name.source().as_ref());
          Located {
            sym,
            span,
            document,
          }
        })
        .collect(),
    }
  }

  fn members<S, C>(&mut self, members: Option<&UnionMemberTypes<Name<S>, C>>) -> Vec<Located>
  where
    S: AsRef<[u8]>,
    C: AsRef<[Name<S>]>,
  {
    match members {
      None => Vec::new(),
      Some(list) => list
        .members()
        .iter()
        .map(|name| {
          // The same removal as [`SchemaBuilder::implements`]'s, for the same reason.
          let span = *name.as_span();
          let document = self.document;
          let sym = self.intern_name(name.source().as_ref());
          Located {
            sym,
            span,
            document,
          }
        })
        .collect(),
    }
  }

  /// Converts a directive list to owned form, tagging each usage with the position it was written
  /// at.
  ///
  /// The location is the caller's to supply because it is the one fact the directive node does not
  /// carry: `@d` is the same three tokens on an object type and on an enum value.
  fn directive_uses<S>(
    &mut self,
    directives: Option<&ConstDirectives<S>>,
    location: DirectiveLocation,
  ) -> Vec<RawDirectiveUse>
  where
    S: AsRef<[u8]>,
  {
    let Some(list) = directives else {
      return Vec::new();
    };
    list
      .directives()
      .iter()
      .map(|directive| {
        let name = self.located(directive.name());
        let args = match directive.arguments() {
          None => Vec::new(),
          Some(arguments) => arguments
            .arguments()
            .iter()
            .map(|argument| RawArgument {
              name: self.located(argument.name()),
              value: self.const_value(argument.name(), argument.value()),
            })
            .collect(),
        };
        RawDirectiveUse {
          name,
          span: *directive.span(),
          location,
          args,
        }
      })
      .collect()
  }

  /// Reduces a constant literal to the shape and spelling a type check reads.
  ///
  /// # Why this is a loop
  ///
  /// It recursed, on the argument that the AST handed in was built by a recursive-descent parser
  /// and would be dropped recursively, so a literal deep enough to overflow here could not have
  /// been parsed in the first place. **Neither half of that argument holds.**
  ///
  /// The parser is not the only way in. [`Schema::build`] and [`SchemaBuilder::document`] take a
  /// `&TypeSystemDocument<S>`, and the carriers on the route to a constant literal — a scalar
  /// definition, a const directive, a const argument, and the value enum itself — each have a
  /// public constructor, so `scalar Foo @x(a: [[[…]]])` is safe code no parse ever saw. And
  /// al8n/smear#199 gave the value tree an iterative release, so the drop that was supposed to give
  /// out first no longer does.
  ///
  /// Measured on `aarch64-apple-darwin`, unoptimised, one child process per depth with the document
  /// built on another thread: `Schema::build` over exactly that document aborted at **1 545** levels
  /// of list literal on a 2 MiB thread — libtest's, tokio's and `std::thread::spawn`'s — 389 on
  /// 512 KiB and 196 on 256 KiB. An object literal is worse by about a tenth.
  ///
  /// # What the loop holds
  ///
  /// One frame per **open container**, holding the output vector that container is being built
  /// into, and the *borrowed* iterator over its remaining children. Children are never copied into
  /// a work list, so the peak follows the literal's nesting and not its width.
  ///
  /// **It is not free, and it is not smaller than what it builds.** Measured on the same host, as
  /// peak live bytes across the whole `Schema::build` with the document built before the instrument
  /// is armed: a flat literal of N empty lists peaks at **48 bytes an entry**, which is the
  /// [`RawValue`] tree and nothing else — one frame serves the whole width, and the allocation count
  /// does not move with N at all (215 either side of an eightfold widening). A chain of N
  /// one-element lists peaks between **138 and 224 bytes a container**, an object chain between
  /// **162 and 248**, because there is a frame per container and the `Vec` holding them doubles: the
  /// low end of each band is a count just under a power of two and the high end is a count just over
  /// one. So on the adversarial shape the frames are two to four times the tree they are producing.
  ///
  /// An earlier revision of this paragraph recorded the chain band as *199 to 223*. The high end is
  /// right and the low end was a sample rather than a minimum: at 1 001 containers the reading is
  /// 138.4 bytes each and at 8 001 it is 138.1, because the frame vector's capacity is then almost
  /// exactly the count. The band is the doubling, so both of its ends have to be taken from where
  /// the doubling puts them.
  ///
  /// # Why a loop still needed a ceiling
  ///
  /// Making the walk iterative moved the growth from the native stack to the heap, and that is the
  /// point — but `frames.push` and `Vec::with_capacity` are **infallible** allocation paths, so a
  /// caller-built literal deep enough still ends the process rather than the build. That is the
  /// abort al8n/smear#199 had no answer for, because it was inside a `Drop`; here there is one.
  /// [`Schema::build`] returns `Result<_, SchemaErrors>`, so the ceiling is a refusal a caller can
  /// read: past [`MAX_CONST_VALUE_DEPTH`] open containers the literal is refused with
  /// [`SchemaErrorKind::ConstantValueTooDeep`], **before** the frame that would have carried it is
  /// pushed and before its output vector is reserved.
  ///
  /// The refusal is per literal and it substitutes [`RawShape::Refused`], so the walk finishes and
  /// every other defect in the document is still reported. It substitutes a MARKER and not an empty
  /// container of the refused kind, which is what stood here: an empty container is a claim about
  /// the skipped content — "this object supplies no fields" — and it is a claim no reader can tell
  /// from the caller's own `{}`. [`SchemaBuilder::check_const_value`] believed it and reported
  /// every required field of the target missing from a subtree that may supply all of them. Only
  /// the first refused container is reported: the levels under it are never read, so there is
  /// nothing further to say about them.
  ///
  /// **What the ceiling does and does not cover.** It bounds the growth that follows the literal's
  /// *nesting* — the frame stack and the one output vector per level — which is the term with no
  /// bound in the input. It does not bound the growth that follows the literal's *width*: a list of
  /// a million entries still reserves a million [`RawValue`]s, 48 bytes each, and an object's
  /// fields 72.
  ///
  /// An earlier revision justified leaving that uncovered with "the width-driven request is
  /// proportional to a tree the allocator has already satisfied once", and **that is not an
  /// argument**: the caller's tree is still LIVE while the reduction runs, so having fitted the
  /// tree says nothing about fitting the tree *and* its reduction. What stands here instead is a
  /// measurement of the band those two footprints leave between them — the allocator limits that
  /// admit the caller's document and abort the build. Peak live bytes, `aarch64-apple-darwin`,
  /// unoptimised, one process per row, N = 8 000:
  ///
  /// | document | building it peaks at | `Schema::build` peaks at | band |
  /// |---|---|---|---|
  /// | hand-built list literal, N entries | 709 289 | 1 162 639 | **453 350** — 0.64x |
  /// | hand-built object literal, N fields | 1 157 291 | 1 803 383 | **646 092** — 0.56x |
  /// | the same list literal, PARSED from SDL | 1 104 538 | 1 207 552 | **103 014** — 0.09x |
  /// | N one-field object types, **no literal at all** | 12 277 717 | 33 292 363 | **21 014 646** — 1.71x |
  ///
  /// The band is real and it is this reduction's: 48N of the first row's is the output vector, a
  /// limit of 900 000 bytes on that row aborts at the 384 000-byte reservation, and the width term
  /// is 48.0 bytes an entry fitted over 1 000–8 000 (72.0 for the object row).
  ///
  /// **And a width ceiling still could not buy anything, which is what the last row is for.** That
  /// row is ordinary SDL `Schema::build` accepts, no ceiling refuses, and no literal appears in it
  /// — every allocation it makes is sized by the input just as this one is — and its band is 46
  /// times wider absolutely and 2.7 times wider against its own document. A caller whose allocator
  /// limit sits in this reduction's band has one sitting in that document's band too, so refusing
  /// wide literals would leave the abort exactly where it was and read as a guarantee it does not
  /// keep. The set `try_reserve` would have to reach to keep it is not "the sites whose size is
  /// chosen by the input" narrowed down — the last row is what happens when every such site is
  /// counted, and it is the whole builder.
  ///
  /// The parsed row says the same thing from the other side: at N = 8 000 the parse peaks 358 336
  /// bytes above the AST it leaves resident, so on the route a deployment actually takes the
  /// reduction fits almost entirely inside a band the parse has already opened — the band widens by
  /// 3.9 bytes an entry there rather than 48.
  ///
  /// What separates this from the depth term is not the size of the band but the shape of the
  /// growth. The reduction is injective into the tree it reads — one [`RawValue`] per
  /// `ConstInputValue` (48 against 88 bytes) and one [`RawObjectField`] per `ConstObjectField` (72
  /// against 144) — so widening the literal cannot make the output outgrow the input that named
  /// it. Past the ceiling above, the frames were two to four times the tree they produced and
  /// nothing in the input bounded how many of them there were.
  ///
  /// An object field's name is interned when the field is reached and not when it is queued, so the
  /// symbols are minted in the same order the recursion minted them; the name waits on its own
  /// frame while the value below it is reduced, which is what `pending` is for.
  fn const_value<S>(&mut self, subject: &Name<S>, value: &ConstInputValue<S>) -> RawValue
  where
    S: AsRef<[u8]>,
  {
    /// A container whose children are still being reduced.
    enum Frame<'a, S> {
      List(ListFrame<'a, S>),
      Object(ObjectFrame<'a, S>),
    }

    /// A list whose entries are still being reduced: [`Frame::List`]'s payload.
    struct ListFrame<'a, S> {
      span: SimpleSpan,
      values: Vec<RawValue>,
      rest: core::slice::Iter<'a, ConstInputValue<S>>,
    }

    /// An object whose fields are still being reduced: [`Frame::Object`]'s payload.
    struct ObjectFrame<'a, S> {
      span: SimpleSpan,
      fields: Vec<RawObjectField>,
      /// The name of the field whose value is being reduced right now.
      ///
      /// One at a time, because the walk is depth-first: a frame reaches its next field only
      /// once the previous field's whole subtree has been folded into `fields`.
      pending: Option<Located>,
      rest: core::slice::Iter<'a, ConstObjectField<S>>,
    }

    let mut frames: Vec<Frame<'_, S>> = Vec::new();
    let mut answer: Option<RawValue> = None;
    let mut current: Option<&ConstInputValue<S>> = Some(value);
    // Where the first container past `MAX_CONST_VALUE_DEPTH` was written, once one has been.
    let mut refused: Option<SimpleSpan> = None;

    loop {
      let Some(value) = current.take() else {
        // Nothing in hand: take the next child of the innermost open container, or close it.
        match frames.last_mut() {
          None => break,
          Some(Frame::List(ListFrame { rest, .. })) => match rest.next() {
            Some(entry) => current = Some(entry),
            None => {
              let Some(Frame::List(ListFrame { span, values, .. })) = frames.pop() else {
                unreachable!("the frame just matched as a list")
              };
              emit(
                &mut frames,
                &mut answer,
                RawValue {
                  span,
                  shape: RawShape::List(values),
                },
              );
            }
          },
          Some(Frame::Object(ObjectFrame { rest, pending, .. })) => match rest.next() {
            Some(field) => {
              *pending = Some(self.located(field.name()));
              current = Some(field.value());
            }
            None => {
              let Some(Frame::Object(ObjectFrame { span, fields, .. })) = frames.pop() else {
                unreachable!("the frame just matched as an object")
              };
              emit(
                &mut frames,
                &mut answer,
                RawValue {
                  span,
                  shape: RawShape::Object(fields),
                },
              );
            }
          },
        }
        continue;
      };

      let span = *value.as_span();
      let shape = match value {
        ConstInputValue::Null(_) => RawShape::Null,
        ConstInputValue::Boolean(_) => RawShape::Boolean,
        ConstInputValue::String(_) => RawShape::String,
        // Reduced to the verdict where the spelling is in hand, so nothing is retained: see
        // [`RawShape`] for what retaining it cost and [`LiteralShape`] for why this is the same
        // answer read at a different time.
        ConstInputValue::Int(int) => {
          let spelling: &[u8] = int.source().as_ref();
          RawShape::Int(IntShape {
            fits_i32: fits_i32(spelling),
            is_finite: is_finite(spelling),
          })
        }
        ConstInputValue::Float(float) => RawShape::Float(FloatShape {
          is_finite: is_finite(float.source().as_ref()),
        }),
        // The one arm that cannot: an enum member's spelling is resolved against the declared
        // members, and a member declared later in this document — or in a later one — is not a
        // symbol yet. Interned rather than copied, one copy per distinct spelling.
        ConstInputValue::Enum(member) => {
          RawShape::Enum(self.intern_spelling(member.source().as_ref()))
        }
        // The ceiling is read BEFORE either allocation the arm would make — the frame and the
        // output vector it reserves — so the refusal costs nothing the abort it replaces would
        // have spent. `RawShape::Refused` takes the subtree's place, which is what lets the walk
        // finish and the rest of the document still be checked WITHOUT any walk behind this one
        // reading a claim about what was skipped. The kind is not kept: nothing downstream asks a
        // refused subtree a question, so a list one and an object one would answer alike.
        ConstInputValue::List(list) => {
          if frames.len() < MAX_CONST_VALUE_DEPTH {
            let entries = list.values();
            frames.push(Frame::List(ListFrame {
              span,
              values: Vec::with_capacity(entries.len()),
              rest: entries.iter(),
            }));
            continue;
          }
          refused.get_or_insert(span);
          RawShape::Refused
        }
        ConstInputValue::Object(object) => {
          if frames.len() < MAX_CONST_VALUE_DEPTH {
            let fields = object.fields();
            frames.push(Frame::Object(ObjectFrame {
              span,
              fields: Vec::with_capacity(fields.len()),
              pending: None,
              rest: fields.iter(),
            }));
            continue;
          }
          refused.get_or_insert(span);
          RawShape::Refused
        }
      };
      emit(&mut frames, &mut answer, RawValue { span, shape });
    }

    if let Some(span) = refused {
      // Rendered lossily for the same reason `located` renders an invalid name that way: the
      // subject is a caller's `S`, and a refusal must not be the thing that decides it is UTF-8.
      let name = String::from_utf8_lossy(subject.source().as_ref()).into_owned();
      self.errors.push(
        SchemaError::new(SchemaErrorKind::ConstantValueTooDeep, &name, span)
          .in_document(self.document),
      );
    }

    /// Folds a finished value into the container it belongs to, or into the answer.
    fn emit<S>(frames: &mut [Frame<'_, S>], answer: &mut Option<RawValue>, value: RawValue) {
      match frames.last_mut() {
        None => *answer = Some(value),
        Some(Frame::List(ListFrame { values, .. })) => values.push(value),
        Some(Frame::Object(ObjectFrame {
          fields, pending, ..
        })) => fields.push(RawObjectField {
          name: pending
            .take()
            .expect("an object frame reached a value with no field name waiting on it"),
          value,
        }),
      }
    }

    answer.expect("the walk folds exactly one value into the answer")
  }

  fn fields<S>(&mut self, fields: Option<&FieldsDefinition<S>>) -> Vec<RawField>
  where
    S: AsRef<[u8]>,
  {
    let Some(fields) = fields else {
      return Vec::new();
    };
    fields
      .field_definitions()
      .iter()
      .map(|field| {
        let name = self.located(field.name());
        let description = self.describe(field.description(), Head::Named(name.sym));
        let ty = self.type_ref(field.ty());
        let args = match field.arguments_definition() {
          Some(arguments) => self.input_values(
            arguments.input_value_definitions(),
            DirectiveLocation::ArgumentDefinition,
          ),
          None => Vec::new(),
        };
        let directives =
          self.directive_uses(field.directives(), DirectiveLocation::FieldDefinition);
        let deprecated = is_deprecated(&self.interner, &directives);
        let deprecation = self.deprecation(field.directives(), name.sym);
        RawField {
          name,
          ty,
          args: args.into(),
          directives,
          deprecated,
          description,
          deprecation,
        }
      })
      .collect()
  }

  fn input_fields<S>(&mut self, fields: Option<&InputFieldsDefinition<S>>) -> Vec<RawInput>
  where
    S: AsRef<[u8]>,
  {
    match fields {
      None => Vec::new(),
      Some(fields) => self.input_values(
        fields.input_value_definitions(),
        DirectiveLocation::InputFieldDefinition,
      ),
    }
  }

  /// One `InputValueDefinition` list, owned.
  ///
  /// `location` is what the same production is called in the two places it appears: an argument of
  /// a field or a directive is an `ARGUMENT_DEFINITION`, a field of an input object is an
  /// `INPUT_FIELD_DEFINITION`.
  fn input_values<S>(
    &mut self,
    values: &[InputValueDefinition<S>],
    location: DirectiveLocation,
  ) -> Vec<RawInput>
  where
    S: AsRef<[u8]>,
  {
    values
      .iter()
      .map(|value| {
        let name = self.located(value.name());
        let description = self.describe(value.description(), Head::Named(name.sym));
        let ty = self.type_ref(value.ty());
        let default_value = value
          .default_value()
          .map(|default| self.const_value(value.name(), default.value()));
        let (default_text, default_root) = match value.default_value() {
          Some(default) => self.print_default(default.value(), name.sym),
          None => (Text::NONE, NO_DEFAULT),
        };
        let default = match &default_value {
          None => DefaultKind::Absent,
          Some(value) if matches!(value.shape, RawShape::Null) => DefaultKind::Null,
          Some(_) => DefaultKind::NonNull,
        };
        let directives = self.directive_uses(value.directives(), location);
        let deprecation = self.deprecation(value.directives(), name.sym);
        RawInput {
          name,
          ty,
          default,
          default_value,
          directives,
          description,
          deprecation,
          default_text,
          default_root,
        }
      })
      .collect()
  }

  fn enum_values<S>(&mut self, values: Option<&EnumValuesDefinition<S>>) -> Vec<RawEnumValue>
  where
    S: AsRef<[u8]>,
  {
    let Some(values) = values else {
      return Vec::new();
    };
    values
      .enum_value_definitions()
      .iter()
      .map(|value| {
        let name = self.located(value.value());
        let description = self.describe(value.description(), Head::Named(name.sym));
        let directives = self.directive_uses(value.directives(), DirectiveLocation::EnumValue);
        let deprecation = self.deprecation(value.directives(), name.sym);
        RawEnumValue {
          name,
          directives,
          description,
          deprecation,
        }
      })
      .collect()
  }

  /// Flattens a type reference into a base name plus a wrapper word.
  ///
  /// # The chain is walked once and remembered in a fixed window
  ///
  /// This recursed, one native frame per `[`, on the argument [`SchemaBuilder::const_value`]'s
  /// header used to make for both of them: the AST came from a recursive-descent parser and would
  /// be dropped recursively anyway. **Neither half of that holds.** `Type: From<ListType<Self>>` is
  /// public, so the chain is built with a loop and no parser sees it; and al8n/smear#199 gave the
  /// enum an iterative release, so the drop that was supposed to give out first no longer does.
  /// Measured on `aarch64-apple-darwin`, unoptimised, one child process per depth with the document
  /// built on another thread: `Schema::build` over `type Q { f: [[…Int…]] }` aborted at **4 524**
  /// brackets on a 2 MiB thread and **570** on 256 KiB.
  ///
  /// The wrappers are applied innermost first and the chain is walked outermost first, so something
  /// has to be remembered across the turn. It is **not** the chain: [`PackedType`] holds
  /// [`MAX_WRAPPERS`] codes and saturates, and every list level costs at least one code, so no level
  /// outside the innermost `MAX_WRAPPERS` can change either the word or the `too_deep` flag. What is
  /// kept is a ring of that many `required` bits — a fixed 15 bytes, at any depth.
  fn type_ref<S>(&mut self, ty: &Type<Name<S>>) -> RawTypeRef
  where
    S: AsRef<[u8]>,
  {
    /// The innermost levels whose `required` bit can still reach the packed word.
    const WINDOW: usize = MAX_WRAPPERS as usize;

    // The outermost span is the reference's, and the walk below leaves it behind at the first step.
    let span = match ty {
      Type::Name(named) => *named.span(),
      Type::List(list) => *list.span(),
    };
    let mut window = [false; WINDOW];
    let mut levels = 0usize;
    let mut cursor = ty;
    let named = loop {
      match cursor {
        Type::Name(named) => break named,
        Type::List(list) => {
          window[levels % WINDOW] = list.required();
          levels += 1;
          cursor = list.ty();
        }
      }
    };

    let base = self.located(named.name());
    let mut packed = PackedType::named(base.sym, UNRESOLVED);
    // A level the window could not hold is a level whose `list` code the word had no room for:
    // `WINDOW` levels fill it on their own, so anything past that is refused before it is read.
    let mut too_deep = levels > WINDOW;
    let push =
      |packed: &mut PackedType, too_deep: &mut bool, code: fn(PackedType) -> Option<PackedType>| {
        match code(*packed) {
          Some(next) => *packed = next,
          None => *too_deep = true,
        }
      };
    if named.required() {
      push(&mut packed, &mut too_deep, PackedType::push_non_null);
    }
    for level in (levels.saturating_sub(WINDOW)..levels).rev() {
      push(&mut packed, &mut too_deep, PackedType::push_list);
      if window[level % WINDOW] {
        push(&mut packed, &mut too_deep, PackedType::push_non_null);
      }
    }

    RawTypeRef {
      base,
      span,
      packed,
      too_deep,
    }
  }

  fn extension<S>(&mut self, extension: &TypeSystemExtension<S>)
  where
    S: AsRef<[u8]>,
  {
    let mut raw = RawExtension::default();
    match extension {
      TypeSystemExtension::Schema(schema) => {
        raw.schema = Some(DocumentSpan {
          span: *schema.span(),
          document: self.document,
        });
        raw.directives = self.directive_uses(schema.directives(), DirectiveLocation::Schema);
        if let Some(roots) = schema.root_operation_types_definition() {
          for root in roots.root_operation_type_definitions() {
            let operation = map_operation(root.operation_type());
            let target = self.located(root.name());
            raw.roots.push((operation, target));
          }
        }
      }
      TypeSystemExtension::Type(ty) => match ty {
        TypeExtension::Scalar(def) => {
          let target = self.located(def.name());
          raw.target = Some(target);
          raw.kind = Some(TypeKind::Scalar);
          raw.directives = self.directive_uses(Some(def.directives()), DirectiveLocation::Scalar);
          raw.specified_by = self.specified_by(Some(def.directives()), target.sym);
        }
        TypeExtension::Object(def) => {
          if let Some(list) = def.implements()
            && !self.admit_raw_list::<Located>(list.interfaces().len(), MAX_TABLE_ROWS)
          {
            return;
          }
          if !self.admit_fields(def.fields_definition()) {
            return;
          }
          raw.target = Some(self.located(def.name()));
          raw.kind = Some(TypeKind::Object);
          raw.implements = self.implements(def.implements());
          raw.directives = self.directive_uses(def.directives(), DirectiveLocation::Object);
          raw.fields = self.fields(def.fields_definition());
        }
        TypeExtension::Interface(def) => {
          if let Some(list) = def.implements()
            && !self.admit_raw_list::<Located>(list.interfaces().len(), MAX_TABLE_ROWS)
          {
            return;
          }
          if !self.admit_fields(def.fields_definition()) {
            return;
          }
          raw.target = Some(self.located(def.name()));
          raw.kind = Some(TypeKind::Interface);
          raw.implements = self.implements(def.implements());
          raw.directives = self.directive_uses(def.directives(), DirectiveLocation::Interface);
          raw.fields = self.fields(def.fields_definition());
        }
        TypeExtension::Union(def) => {
          if let Some(list) = def.member_types()
            && !self.admit_raw_list::<Located>(list.members().len(), MAX_TABLE_ROWS)
          {
            return;
          }
          raw.target = Some(self.located(def.name()));
          raw.kind = Some(TypeKind::Union);
          raw.directives = self.directive_uses(def.directives(), DirectiveLocation::Union);
          raw.members = self.members(def.member_types());
        }
        TypeExtension::Enum(def) => {
          if let Some(values) = def.enum_values_definition()
            && !self.admit_raw_list::<RawEnumValue>(
              values.enum_value_definitions().len(),
              TableLimits::DEFAULT.enum_values,
            )
          {
            return;
          }
          raw.target = Some(self.located(def.name()));
          raw.kind = Some(TypeKind::Enum);
          raw.directives = self.directive_uses(def.directives(), DirectiveLocation::Enum);
          raw.enum_values = self.enum_values(def.enum_values_definition());
        }
        TypeExtension::InputObject(def) => {
          if let Some(fields) = def.fields_definition()
            && !self.admit_raw_list::<RawInput>(
              fields.input_value_definitions().len(),
              TableLimits::DEFAULT.inputs,
            )
          {
            return;
          }
          raw.target = Some(self.located(def.name()));
          raw.kind = Some(TypeKind::InputObject);
          raw.directives = self.directive_uses(def.directives(), DirectiveLocation::InputObject);
          raw.input_fields = self.input_fields(def.fields_definition());
        }
      },
      TypeSystemExtension::Directive(def) => {
        let target = self.located(def.name());
        raw.directive = Some(target);
        raw.directives = self.directive_uses(
          Some(def.directives()),
          DirectiveLocation::DirectiveDefinition,
        );
        raw.deprecation = self.deprecation(Some(def.directives()), target.sym);
      }
    }
    self.extensions.push(raw);
  }

  /// Draft §3.3.1's default root operation type names, for a document that omits the `schema`
  /// definition: "The "Query" type is presumed to be the query root operation type of the schema"
  /// (Example 41), and `Mutation` and `Subscription` likewise.
  ///
  /// Run before [`apply_extensions`](SchemaBuilder::apply_extensions) rather than by
  /// [`resolve_roots`](SchemaBuilder::resolve_roots), because these are the roots an
  /// `extend schema` extends. `resolve_roots` records what an extension that provides one of them
  /// again is told.
  fn presume_default_roots(&mut self) {
    // "The type system definition language can omit the schema definition when each root
    // operation type uses its respective default root type name". So the defaults stand in for an
    // omitted `schema` definition and for nothing else. A document that writes one names every
    // root it has, and an object type that is merely called `Mutation` beside
    // `schema { query: Query }` is not the mutation root: Example 42 is "a valid GraphQL schema
    // without a mutation root operation type, even though it contains a type named "Mutation"".
    // An `extend schema` is not a definition, so on its own it keeps the defaults.
    if self.schema_definition.is_some() {
      return;
    }
    for operation in RootOperation::ALL {
      let name = operation.default_type_name();
      if let Some(sym) = self.interner.lookup(name.as_bytes())
        && let Some(index) = self.type_index(sym)
        && self.types[index].kind == TypeKind::Object
      {
        self.roots[operation.index()] = Some(self.types[index].name);
      }
    }
  }

  fn apply_extensions(&mut self, limits: TableLimits) -> Result<(), TableLimitExceeded> {
    // Draft §3.3.2: "The Schema must already be defined." A `schema` definition defines it, and so
    // does omitting one beside an object type named `Query`, which `presume_default_roots` has
    // just made the query root (§3.3.1, Example 41). Decided once, before any extension adds a
    // root of its own.
    let schema_defined =
      self.schema_definition.is_some() || self.roots[RootOperation::Query.index()].is_some();
    let extensions = core::mem::take(&mut self.extensions);
    for extension in extensions {
      // Draft §3.13.6: "The previous directive must already be defined", which a built-in is,
      // since injection precedes this. The extension's directives join the definition's own list,
      // because the two are one location: `directive @e @d` plus `extend directive @e @d` repeats
      // a non-repeatable `@d`, and a directive the extension provides is one the definition
      // reaches when `validate_directive_cycles` asks whether it reaches itself.
      //
      // A `@deprecated` the extension provides deprecates the directive, unless the definition or
      // an earlier extension already did: graphql-js reads the definition first and then its
      // extensions in order. Two of them are `DuplicateDirectiveUse` anyway, so the order decides
      // nothing about a schema that builds.
      if let Some(target) = extension.directive {
        match self.directive_index(target.sym) {
          Some(index) => {
            let directive = &mut self.directives[index];
            directive.directives.extend(extension.directives);
            if !directive.deprecation.is_deprecated() {
              directive.deprecation = extension.deprecation;
            }
          }
          None => {
            let subject = self.text(target.sym).to_owned();
            self.push(SchemaErrorKind::UndefinedExtensionTarget, &subject, target);
          }
        }
        continue;
      }
      let Some(target) = extension.target else {
        if !schema_defined && let Some(DocumentSpan { span, document }) = extension.schema {
          self.errors.push(
            SchemaError::new(
              SchemaErrorKind::SchemaExtensionWithoutSchema,
              "schema",
              span,
            )
            .in_document(document),
          );
        }
        // `extend schema`. Its directives join the schema definition's own list, because the two
        // are one location: `schema @d` plus `extend schema @d` repeats a non-repeatable `@d`.
        self.schema_directives.extend(extension.directives);
        for (operation, located) in extension.roots {
          self.set_root(operation, located);
        }
        continue;
      };
      let Some(index) = self.type_index(target.sym) else {
        let subject = self.text(target.sym).to_owned();
        self.push(SchemaErrorKind::UndefinedExtensionTarget, &subject, target);
        continue;
      };
      if self.types[index].kind != extension.kind.unwrap_or(self.types[index].kind) {
        let subject = self.text(target.sym).to_owned();
        let related = self.types[index].name;
        self.push_related(
          SchemaErrorKind::ExtensionKindMismatch,
          &subject,
          None,
          target,
          related,
        );
        continue;
      }
      // Draft §3 reserves the `__`-prefixed names for "the introspection system as defined by this
      // specification", and what an extension adds to one of its types beside directives changes
      // that system. Such an extension contributes nothing, its directives included, as one of the
      // wrong kind contributes nothing. A type a document defines under an introspection type's
      // name is not injected, so this reads the injected types alone.
      let directives_alone = extension.implements.is_empty()
        && extension.fields.is_empty()
        && extension.input_fields.is_empty()
        && extension.members.is_empty()
        && extension.enum_values.is_empty();
      if !directives_alone
        && self.types[index].built_in
        && is_reserved(self.text(target.sym).as_bytes())
      {
        let subject = self.text(target.sym).to_owned();
        self.push(
          SchemaErrorKind::IntrospectionTypeExtension,
          &subject,
          target,
        );
        continue;
      }
      // Draft §3.10.3(5): "the `@oneOf` directive must not be provided by an Input Object type
      // extension". Here and not in `validate_types` because this is the last moment the
      // provenance exists: one line further down the extension's directives join the definition's
      // and nothing can tell which list a `@oneOf` came from.
      //
      // Scoped to an input object target so that one mistake produces one diagnostic:
      // `extend type T @oneOf` is already `UnsupportedDirectiveLocation`, and saying it twice
      // would be worse than saying it once.
      if self.types[index].kind == TypeKind::InputObject {
        let provided: Vec<Located> = extension
          .directives
          .iter()
          .filter(|used| self.text(used.name.sym) == ONE_OF)
          .map(|used| used.name)
          .collect();
        let subject = self.text(target.sym).to_owned();
        for at in provided {
          self.push_owned(
            SchemaErrorKind::OneOfOnInputObjectExtension,
            ONE_OF,
            subject.clone(),
            at,
          );
        }
      }

      let raw = &mut self.types[index];
      extend_within(&mut raw.implements, extension.implements, MAX_TABLE_ROWS)?;
      extend_within(&mut raw.fields, extension.fields, limits.fields)?;
      extend_within(
        &mut raw.input_fields,
        extension.input_fields,
        limits.inputs.min(limits.input_field_ranks),
      )?;
      extend_within(&mut raw.members, extension.members, MAX_TABLE_ROWS)?;
      extend_within(
        &mut raw.enum_values,
        extension.enum_values,
        limits.enum_values,
      )?;
      raw.directives.extend(extension.directives);
      // A second `@specifiedBy` is `DuplicateDirectiveUse`, so at most one of the two is written on
      // any schema that builds.
      if raw.specified_by.is_none() {
        raw.specified_by = extension.specified_by;
      }
    }
    Ok(())
  }

  /// Checks aggregate row-count limits once extensions are merged, before
  /// [`SchemaBuilder::validate`] runs.
  ///
  /// Running this pass up front guarantees two invariants for validation:
  /// - each type's merged `fields`, `input_fields`, and `enum_values` list has length at most
  ///   `u32::MAX`, so validation indices (`Positions`, `DeclaredNames`, `required_input_fields`,
  ///   `coverable`, and `supplied_here`) never wrap a position or collide with `Positions::ABSENT`;
  /// - schemas whose final fields (including synthetic `__typename`, `__schema`, and `__type`),
  ///   input values (input-object fields, bounded field and directive arguments, and synthetic
  ///   `__type(name:)`), enum values, resolved union members, implemented interfaces, or object
  ///   implementor pairs already exceed their limits refuse before validation or flattening
  ///   allocates tables proportional to those totals (`compute_closures`, `index_union_members`,
  ///   `collect_required_input_fields`, `finite_input_objects`,
  ///   `validate_input_object_default_cycles`, and `flatten`).
  fn check_table_limits(&self, limits: TableLimits) -> Result<(), TableLimitExceeded> {
    let mut fields: u64 = 0;
    let mut composite_types: u64 = 0;
    let mut input_fields: u64 = 0;
    let mut enum_values: u64 = 0;
    let mut members: u64 = 0;
    let mut raw_interfaces: u64 = 0;
    let mut raw_implementors: u64 = 0;
    for raw in &self.types {
      fields = fields.saturating_add(u64::try_from(raw.fields.len()).unwrap_or(u64::MAX));
      if raw.kind.is_composite() {
        composite_types = composite_types.saturating_add(1);
      }
      input_fields =
        input_fields.saturating_add(u64::try_from(raw.input_fields.len()).unwrap_or(u64::MAX));
      enum_values =
        enum_values.saturating_add(u64::try_from(raw.enum_values.len()).unwrap_or(u64::MAX));
      if !raw.members.is_empty() {
        let resolved = raw
          .members
          .iter()
          .filter(|member| self.type_index(member.sym).is_some())
          .count();
        members = members.saturating_add(u64::try_from(resolved).unwrap_or(u64::MAX));
      }
      if !raw.implements.is_empty() {
        let count = u64::try_from(raw.implements.len()).unwrap_or(u64::MAX);
        raw_interfaces = raw_interfaces.saturating_add(count);
        if raw.kind == TypeKind::Object {
          raw_implementors = raw_implementors.saturating_add(count);
        }
      }
    }
    row_index(fields, limits.fields)?;
    row_index(input_fields, limits.inputs)?;
    row_index(input_fields, limits.input_field_ranks)?;
    if input_fields > u64::from(limits.input_attention) {
      self.check_input_attention_limit(limits.input_attention)?;
    }
    row_index(enum_values, limits.enum_values)?;
    row_index(members, limits.members)?;
    let max_fields = fields.saturating_add(composite_types).saturating_add(2);
    let max_inputs = input_fields
      .saturating_add(fields.saturating_mul(u64::from(MAX_FIELD_ARGUMENTS)))
      .saturating_add(
        u64::try_from(self.directives.len())
          .unwrap_or(u64::MAX)
          .saturating_mul(u64::from(MAX_DIRECTIVE_ARGUMENTS)),
      )
      .saturating_add(1);
    if max_fields > u64::from(limits.fields) || max_inputs > u64::from(limits.inputs) {
      self.check_final_row_totals(limits)?;
    }
    if raw_interfaces > u64::from(limits.interfaces)
      || raw_implementors > u64::from(limits.implementors)
    {
      self.check_interface_limits(limits)?;
    }
    Ok(())
  }

  /// Computes the exact final `fields` and `inputs` row counts — including bounded field and
  /// directive arguments plus synthetic `__typename`, `__schema`, `__type`, and `__type(name:)`
  /// rows — before validation or flattening allocates tables proportional to those totals.
  ///
  /// Refused argument lists (`Args::Refused`) contribute zero here so an individually over-limit
  /// list still reaches validation and reports `TooManyFieldArguments` or
  /// `TooManyDirectiveArguments` when the bounded and synthetic rows fit.
  #[cold]
  #[inline(never)]
  fn check_final_row_totals(&self, limits: TableLimits) -> Result<(), TableLimitExceeded> {
    let type_id_of = |name: &[u8]| -> TypeId {
      self
        .interner
        .lookup(name)
        .and_then(|sym| self.type_index(sym))
        .map(|index| TypeId::new(index as u32))
        .unwrap_or(UNRESOLVED)
    };
    let string_id = type_id_of(b"String");
    let schema_type_id = type_id_of(b"__Schema");
    let type_type_id = type_id_of(b"__Type");
    let typename_sym = self.interner.lookup(builtin::TYPENAME_FIELD.as_bytes());
    let schema_field_sym = self.interner.lookup(builtin::SCHEMA_FIELD.as_bytes());
    let type_field_sym = self.interner.lookup(builtin::TYPE_FIELD.as_bytes());
    let type_arg_sym = self
      .interner
      .lookup(builtin::TYPE_FIELD_ARGUMENT.as_bytes());
    let query_root = self.roots[RootOperation::Query.index()]
      .and_then(|root| self.type_index(root.sym))
      .filter(|&index| self.types[index].kind == TypeKind::Object)
      .map(|index| TypeId::new(index as u32))
      .unwrap_or(UNRESOLVED);

    let mut total_fields: u64 = 0;
    let mut total_inputs: u64 = 0;
    for (index, raw) in self.types.iter().enumerate() {
      let id = TypeId::new(index as u32);
      match raw.kind {
        TypeKind::Object | TypeKind::Interface | TypeKind::Union => {
          let mut group_fields = u64::try_from(raw.fields.len()).unwrap_or(u64::MAX);
          for field in &raw.fields {
            if let Args::Bounded(declared) = field.args.read() {
              total_inputs =
                total_inputs.saturating_add(u64::try_from(declared.len()).unwrap_or(u64::MAX));
              row_index(total_inputs, limits.inputs)?;
            }
          }
          if let (Some(typename), true) = (typename_sym, string_id != UNRESOLVED)
            && !raw.fields.iter().any(|field| field.name.sym == typename)
          {
            group_fields = group_fields.saturating_add(1);
          }
          if id == query_root {
            if let (Some(name), true) = (schema_field_sym, schema_type_id != UNRESOLVED)
              && !raw.fields.iter().any(|field| field.name.sym == name)
            {
              group_fields = group_fields.saturating_add(1);
            }
            if let (Some(name), Some(_), true) = (
              type_field_sym,
              type_arg_sym,
              type_type_id != UNRESOLVED && string_id != UNRESOLVED,
            ) && !raw.fields.iter().any(|field| field.name.sym == name)
            {
              group_fields = group_fields.saturating_add(1);
              total_inputs = total_inputs.saturating_add(1);
              row_index(total_inputs, limits.inputs)?;
            }
          }
          total_fields = total_fields.saturating_add(group_fields);
          row_index(total_fields, limits.fields)?;
        }
        TypeKind::InputObject => {
          total_inputs =
            total_inputs.saturating_add(u64::try_from(raw.input_fields.len()).unwrap_or(u64::MAX));
          row_index(total_inputs, limits.inputs)?;
        }
        _ => {}
      }
    }
    for raw in &self.directives {
      if let Args::Bounded(declared) = raw.args.read() {
        total_inputs =
          total_inputs.saturating_add(u64::try_from(declared.len()).unwrap_or(u64::MAX));
        row_index(total_inputs, limits.inputs)?;
      }
    }
    Ok(())
  }

  /// Counts required or defaulted input-object fields across all input objects, refusing past
  /// `limit` before `validate` or `flatten` allocates `InputObjectTables::attention`.
  #[cold]
  #[inline(never)]
  fn check_input_attention_limit(&self, limit: u32) -> Result<(), TableLimitExceeded> {
    let mut attention: u64 = 0;
    for raw in &self.types {
      if raw.kind == TypeKind::InputObject {
        for field in &raw.input_fields {
          if field.ty.packed.is_non_null() || field.default.is_present() {
            attention = attention.saturating_add(1);
            row_index(attention, limit)?;
          }
        }
      }
    }
    Ok(())
  }

  /// Counts distinct resolved `implements` entries per owner using one reusable scratch buffer,
  /// refusing past `limits.interfaces` or `limits.implementors` before `compute_closures` retains
  /// every owner's closure.
  #[cold]
  #[inline(never)]
  fn check_interface_limits(&self, limits: TableLimits) -> Result<(), TableLimitExceeded> {
    let mut interfaces: u64 = 0;
    let mut implementors: u64 = 0;
    let mut scratch: Vec<u32> = Vec::new();
    for (index, raw) in self.types.iter().enumerate() {
      if raw.implements.is_empty() {
        continue;
      }
      scratch.clear();
      let self_id = (raw.kind == TypeKind::Interface).then_some(index as u32);
      for declared in &raw.implements {
        if let Some(target) = self.type_index(declared.sym) {
          let target = target as u32;
          if self_id != Some(target) {
            scratch.push(target);
          }
        }
      }
      scratch.sort_unstable();
      scratch.dedup();
      let count = u64::try_from(scratch.len()).unwrap_or(u64::MAX);
      interfaces = interfaces.saturating_add(count);
      row_index(interfaces, limits.interfaces)?;
      if raw.kind == TypeKind::Object {
        implementors = implementors.saturating_add(count);
        row_index(implementors, limits.implementors)?;
      }
    }
    Ok(())
  }

  // -- built-ins ------------------------------------------------------------------------------

  /// Parses one of the crate's own SDL constants.
  ///
  /// # Panics
  ///
  /// If a constant in [`builtin`] stops parsing, which is a defect in this crate rather than in
  /// any input. `builtin_sdl_parses` in the build test suite is the standing guard.
  fn parse_builtin(sdl: &'static str) -> TypeSystemDocument<&'static str> {
    Parser::with_parser::<
      GraphqlLexer<'static, str>,
      TypeSystemDocument<&'static str>,
      GraphqlErrors<&'static str>,
      _,
      GraphQL,
    >(type_system_document)
    .parse_str(sdl)
    .expect("smear's own built-in SDL must parse; this is a defect in smear, not in the input")
  }

  /// Reads the three built-in documents, parsing them at most once per process.
  ///
  /// The parse is 15.2 µs of a 42.6 µs empty build, and it is the same 15.2 µs every time: the
  /// input is three `&'static str` constants of this crate's own. Caching it is what takes the
  /// build's corpus-independent cost from 8.9x `apollo-compiler`'s to something comparable, since
  /// apollo caches its equivalent the same way.
  ///
  /// # Not on a core without `std`
  ///
  /// [`OnceLock`](std::sync::OnceLock) is not in `alloc`, and the `validator` feature does not
  /// imply `std` — the schema representation reaches a Cortex-M0+ with no compare-and-swap, and a
  /// cache that needed one would take that away for a startup cost such a target pays once. So the
  /// `not(std)` arm parses per build. The two arms call the same
  /// [`parse_builtin`](SchemaBuilder::parse_builtin), so `builtin_sdl_parses` guards both, and
  /// `a_warm_schema_build_allocates_only_for_the_schema` carries a ceiling for each.
  #[cfg(feature = "std")]
  fn built_ins() -> &'static BuiltIns {
    static CACHE: std::sync::OnceLock<BuiltIns> = std::sync::OnceLock::new();
    CACHE.get_or_init(BuiltIns::parse)
  }

  fn inject_built_ins(&mut self) {
    #[cfg(feature = "std")]
    let built_ins = Self::built_ins();
    #[cfg(not(feature = "std"))]
    let built_ins = &BuiltIns::parse();
    self.inject(built_ins);
  }

  fn inject(&mut self, built_ins: &BuiltIns) {
    // Anything injected here belongs to no document the caller supplied; `self.document` is
    // already one past the last real index, which is what an injected definition reports under.
    self.built_in_document = Some(self.document);

    // The built-ins' descriptions and defaults, reserved as one growth before any is decoded. Exact
    // when every built-in is injected; a document that spells one out leaves the difference unused,
    // and `flatten`'s `into_boxed_str` gives it back.
    //
    // Reserved only when the share fits under the arena's limit: it is added to an arena that may
    // already be large, and on a 32-bit target the sum can pass what one allocation holds. A share
    // that does not fit is not reserved, and each built-in the build injects is then admitted on
    // its own, which is where the arena refuses, if it does.
    if self.texts.has_room(built_ins.text_bytes) {
      self.texts.text.reserve_exact(built_ins.text_bytes);
    }
    // The default tables' share, the same way: exact, and only when it fits.
    if self
      .defaults
      .has_room(built_ins.default_nodes, built_ins.default_strings)
    {
      self.defaults.nodes.reserve_exact(built_ins.default_nodes);
      self
        .defaults
        .strings
        .reserve_exact(built_ins.default_strings);
    }

    // The introspection meta-schema is unconditional: an introspection query must validate
    // against every schema. A user definition of one of its types collides.
    for entry in built_ins.introspection.definitions() {
      let TypeSystemDefinitionOrExtension::Definition(described) = entry else {
        continue;
      };
      let TypeSystemDefinition::Type(ty) = described.node() else {
        continue;
      };
      let name = type_definition_name(ty);
      match self.interner.lookup(name.as_bytes()).and_then(|sym| {
        self
          .type_index(sym)
          .map(|index| (sym, self.types[index].name))
      }) {
        Some((sym, at)) => {
          let subject = self.text(sym).to_owned();
          self.push(SchemaErrorKind::RedefinedBuiltInType, &subject, at);
          if let Some(index) = self.type_index(sym) {
            self.types[index].collides_with_built_in = true;
          }
        }
        None => self.type_definition(ty, described.description(), true),
      }
    }

    // Built-in scalars and directives are replaceable: a document that spells one out keeps its
    // own, which is what makes a printed schema re-readable.
    for entry in built_ins.scalars.definitions() {
      let TypeSystemDefinitionOrExtension::Definition(described) = entry else {
        continue;
      };
      let TypeSystemDefinition::Type(ty) = described.node() else {
        continue;
      };
      let name = type_definition_name(ty);
      let taken = self
        .interner
        .lookup(name.as_bytes())
        .is_some_and(|sym| self.type_index(sym).is_some());
      if !taken {
        self.type_definition(ty, described.description(), true);
      }
    }

    for entry in built_ins.directives.definitions() {
      let TypeSystemDefinitionOrExtension::Definition(described) = entry else {
        continue;
      };
      let TypeSystemDefinition::Directive(def) = described.node() else {
        continue;
      };
      let taken = self
        .interner
        .lookup(def.name().source().as_bytes())
        .is_some_and(|sym| self.directive_index(sym).is_some());
      if !taken {
        self.directive_definition(def, described.description(), true);
      }
    }

    // The three meta-field names, interned now so flattening never has to grow the arena.
    self.intern_name(builtin::TYPENAME_FIELD.as_bytes());
    self.intern_name(builtin::SCHEMA_FIELD.as_bytes());
    self.intern_name(builtin::TYPE_FIELD.as_bytes());
    self.intern_name(builtin::TYPE_FIELD_ARGUMENT.as_bytes());
  }

  // -- validation (draft §3) --------------------------------------------------------------------

  fn validate(&mut self) {
    self.resolve_roots();
    self.resolve_type_refs();
    self.compute_closures();
    self.index_union_members();
    self.collect_required_input_fields();
    self.mark_one_of_input_objects();
    self.validate_types();
    self.validate_directive_definitions();
    self.validate_directive_usages();
    self.truncated |= self.omitted_input_fields.is_truncated();
    self.validate_interface_implementations();
    self.validate_input_object_cycles();
    self.validate_input_object_default_cycles();
    self.validate_directive_cycles();
  }

  fn resolve_roots(&mut self) {
    // The roots are all in by now: the `schema` definition's, or the defaults
    // `presume_default_roots` put in for an omitted one, and then each `extend schema`'s. An
    // extension that provides a root the schema already has was refused as
    // `DuplicateRootOperationType` by `set_root`, a presumed root included: "A schema defines the
    // initial root operation type for each kind of operation it supports", and omitting the
    // definition defines the schema, presumed roots and all, as surely as writing it (Example 41).
    // graphql-js diverges here, and lets the extension's root replace the presumed one in silence.
    for operation in RootOperation::ALL {
      let Some(root) = self.roots[operation.index()] else {
        if operation == RootOperation::Query {
          // At the `schema` definition, in the document it was read from; with none, at the
          // start of the first document, since the refusal is about the document as a whole.
          let DocumentSpan { span, document } = self.schema_definition.unwrap_or_default();
          self.errors.push(
            SchemaError::new(
              SchemaErrorKind::MissingQueryRootOperationType,
              "query",
              span,
            )
            .in_document(document),
          );
        }
        continue;
      };
      match self.type_index(root.sym) {
        None => {
          let subject = self.text(root.sym).to_owned();
          self.push(SchemaErrorKind::UndefinedRootOperationType, &subject, root);
          self.roots[operation.index()] = None;
        }
        Some(index) if self.types[index].kind != TypeKind::Object => {
          let subject = self.text(root.sym).to_owned();
          self.push(SchemaErrorKind::RootOperationTypeNotObject, &subject, root);
          self.roots[operation.index()] = None;
        }
        Some(_) => {}
      }
    }

    // Draft §3.3: "The `query`, `mutation`, and `subscription` root types must all be different
    // types if provided."
    //
    // Run after the loop above rather than inside it, over what survived: a root that named
    // nothing, or named something that is not an object, has already been reported and cleared, so
    // one mistake still produces one diagnostic. The three defaults cannot collide — they are three
    // distinct names — so this can only fire on a `schema` block or an `extend schema`.
    for operation in RootOperation::ALL {
      let Some(root) = self.roots[operation.index()] else {
        continue;
      };
      let earlier = RootOperation::ALL
        .iter()
        .take_while(|previous| **previous != operation)
        .find_map(|previous| self.roots[previous.index()].filter(|other| other.sym == root.sym));
      if let Some(first) = earlier {
        let subject = self.text(root.sym).to_owned();
        self.push_related(
          SchemaErrorKind::SharedRootOperationType,
          &subject,
          None,
          root,
          first,
        );
      }
    }
  }

  /// Resolves every type reference's base to a type index, reporting the ones that name nothing.
  ///
  /// The two report lists carry the offending position's [`Coordinate`] rather than its rendered
  /// path: the loops below visit every field, argument and input field of every type — the
  /// built-in ones included — and all but the handful that fail need no path at all. Rendering is
  /// deferred to the push loops at the end, where `&mut self` is free anyway.
  fn resolve_type_refs(&mut self) {
    let mut unresolved: Vec<Unresolved> = Vec::new();
    let mut too_deep: Vec<Unresolved> = Vec::new();

    for index in 0..self.types.len() {
      let owner = Coordinate::named(self.types[index].name.sym);

      for field in 0..self.types[index].fields.len() {
        let path = owner.then(self.types[index].fields[field].name.sym);
        Self::resolve_one(
          &self.type_of_sym,
          &mut self.types[index].fields[field].ty,
          path,
          &mut unresolved,
          &mut too_deep,
        );
        // A refused list is not resolved, for the reason no later pass reads one: the field is
        // already refused, `finish` will not hand the schema out, and an `UndefinedType` naming
        // an argument of a field nobody may declare is a diagnostic about the wrong defect. See
        // [`Declared`].
        if let ArgsMut::Bounded(args) = self.types[index].fields[field].args.read_mut() {
          for arg in args {
            let path = path.then(arg.name.sym);
            Self::resolve_one(
              &self.type_of_sym,
              &mut arg.ty,
              path,
              &mut unresolved,
              &mut too_deep,
            );
          }
        }
      }

      for field in 0..self.types[index].input_fields.len() {
        let path = owner.then(self.types[index].input_fields[field].name.sym);
        Self::resolve_one(
          &self.type_of_sym,
          &mut self.types[index].input_fields[field].ty,
          path,
          &mut unresolved,
          &mut too_deep,
        );
      }
    }

    for index in 0..self.directives.len() {
      let owner = Coordinate::named(self.directives[index].name.sym);
      if let ArgsMut::Bounded(args) = self.directives[index].args.read_mut() {
        for arg in args {
          let path = owner.then(arg.name.sym);
          Self::resolve_one(
            &self.type_of_sym,
            &mut arg.ty,
            path,
            &mut unresolved,
            &mut too_deep,
          );
        }
      }
    }

    for Unresolved { at, path, .. } in unresolved {
      let subject = self.text(at.sym).to_owned();
      let path = self.owner(path);
      self.push_owned(SchemaErrorKind::UndefinedType, &subject, path, at);
    }
    for Unresolved { at, path, span } in too_deep {
      let subject = self.text(at.sym).to_owned();
      let path = self.owner(path);
      let mut at = at;
      at.span = span;
      self.push_owned(SchemaErrorKind::TypeReferenceTooDeep, &subject, path, at);
    }
  }

  fn resolve_one(
    type_of_sym: &[u32],
    reference: &mut RawTypeRef,
    path: Coordinate,
    unresolved: &mut Vec<Unresolved>,
    too_deep: &mut Vec<Unresolved>,
  ) {
    if reference.too_deep {
      too_deep.push(Unresolved {
        at: reference.base,
        path,
        span: reference.span,
      });
    }
    let slot = reference.base.sym.get() as usize;
    match type_of_sym.get(slot) {
      Some(&index) if index != u32::MAX => {
        reference.packed = PackedType::from_parts(
          reference.base.sym,
          TypeId::new(index),
          reference.packed.wrappers(),
        );
      }
      _ => unresolved.push(Unresolved {
        at: reference.base,
        path,
        span: reference.span,
      }),
    }
  }

  /// Fills every type's interface closure, reporting interfaces that implement themselves.
  ///
  /// # The closure of a schema that is built is the list the document already wrote
  ///
  /// Draft §3.6.1/§3.7.1 oblige a type to declare every interface its declared interfaces declare,
  /// transitively. [`SchemaBuilder::validate_interface_implementations`] enforces that, and this
  /// pass is entitled to the consequence: on a document the build **accepts**, `implements` is
  /// already transitively closed, so the closure IS the declared list — resolved, deduplicated
  /// and sorted. A traversal has nothing left to discover, which is the whole claim: this list is
  /// read by [`Model::is_sub_type`], by the possible-type table and by [`Schema::interfaces_of`],
  /// and the last two run only on a document the build accepted.
  ///
  /// The **refused** population is where the two lists differ, and the rule that names each
  /// difference enumerates them itself, out of this list, charged to the diagnostics it reports
  /// and stopped by [`MAX_MISSING_TRANSITIVE_INTERFACES`] — which is a ceiling that rule needs
  /// however the requirement is read, because its output is quadratic in the schema by
  /// construction and one hop deep at its worst. That argument is
  /// [`SchemaBuilder::validate_interface_implementations`]'s; what belongs here is that no pass
  /// pays for it in front of the rule any more, and that nothing downstream reads a closure
  /// computed for a document nobody accepted.
  ///
  /// A depth-first traversal stood here anyway, and it ran **before** the check whose result it
  /// was standing on. So the population it walked was never the accepted one: it was every
  /// document, and on a refused one the two lists are as far apart as the document cares to
  /// write them.
  ///
  /// `interface I{k} implements I{k-1}` for `N` interfaces — each declaring only its immediate
  /// parent, which is the mistake §3.7.1 exists to name — is `Θ(N)` of SDL and was `Θ(N²)` of walk
  /// **and of retained bytes**, bought before the diagnostic that rejects the document is raised:
  ///
  /// | `N` | SDL | closure entries stored | walk | peak bytes |
  /// |---|---|---|---|---|
  /// | 1 000 | 42 787 | 499 500 | 5.62 ms | 3.2 MB |
  /// | 2 000 | 87 786 | 1 999 000 | 24.9 ms | 11.8 MB |
  /// | 4 000 | 177 786 | 7 998 000 | 95.9 ms | 45.2 MB |
  /// | 8 000 | 357 786 | 31 996 000 | **398 ms** | **177 MB** |
  ///
  /// 1.97 in the exponent over the document's own bytes, on 349 KiB of SDL.
  ///
  /// The **accepted** population pays it too, one exponent lower. A transitively complete chain —
  /// `interface I{k} implements I0 & … & I{k-1}`, which is what §3.7.1 requires a chain to be
  /// spelled as — is `Θ(N²)` of SDL, and the walk re-read every ancestor's whole declared list on
  /// the way past it: `Θ(N³)`, 1.47 in the exponent over its own bytes, **6.97 s** at `N` = 2 000
  /// against 14.3 MB of SDL.
  ///
  /// Resolving the declared list is 1.00 in the exponent on both, and it is a smaller number as
  /// well as a flatter one: 8 000 interfaces cost 7 999 entries, 187 us and 3.97 MB where the walk
  /// cost 31 996 000, 398 ms and 177 MB, and the whole build over that document goes from 2.737 s
  /// and **3172.03 MB** to **8.15 ms and 5.49 MB** — with the rule's answer still exhaustive to
  /// its ceiling, which is what those 5.49 cover and the walk's 3172.03 did not buy. What the
  /// accepted chain stores is unchanged to the entry, which is the claim — the same list, not a
  /// smaller one — and 1.190 s against 8.071 s over it.
  ///
  /// # What the walk was carrying that a resolved list is not
  ///
  /// Two things, and both survive.
  ///
  /// An interface that implements itself was found by asking whether the closure contained its
  /// own index — true exactly when the interface is reachable from itself, so it caught a cycle
  /// of any length and not only `interface I implements I`. A declared list reaches one step, so
  /// the loop below asks the second step outright, and no further: a cycle of three or more is
  /// refused by the transitive interface it fails to declare, which is what the reference
  /// implementation reports for it too. The loop's own comment carries where that question may
  /// be asked and what it costs in the one place it may not.
  ///
  /// The membership mark that #198 put here to answer "have I got this one already" in `O(1)` is
  /// what a `sort_unstable` + `dedup` answers now. It is the walk's own property and not a new
  /// one — a traversal that marks cannot emit a node twice — kept where the list is built rather
  /// than rested on the [`SchemaErrorKind::DuplicateImplementsInterface`] that
  /// [`SchemaBuilder::validate_implements`] separately raises for the only input that could
  /// produce one. The sort is load-bearing beyond order: [`Model::is_sub_type`] binary
  /// searches this list, and so does the cycle question below. One `bool` per type index is what
  /// [`Positions`] and the transitivity rule's own `declared_here` still are. al8n/smear#198,
  /// and #202's second follow-up.
  fn compute_closures(&mut self) {
    let count = self.types.len();
    for index in 0..count {
      if self.types[index].implements.is_empty() {
        continue;
      }
      let mut closure: Vec<u32> = Vec::with_capacity(self.types[index].implements.len());
      for declared in &self.types[index].implements {
        if let Some(target) = self.type_index(declared.sym) {
          closure.push(target as u32);
        }
      }
      closure.sort_unstable();
      closure.dedup();
      self.types[index].closure = closure;
    }

    // Reachable from itself, which is what the walk answered by asking whether the closure it had
    // just built contained the type it had built it for. Two steps is as far as the declared list
    // reaches, and it is as far as this has to: a cycle longer than that is refused by the
    // transitive interface it fails to declare — the rule at
    // [`SchemaBuilder::validate_interface_implementations`] carries that argument, and the
    // exhaustive differential over every four-type interface graph is what checked it.
    //
    // The second step is a binary search of a list this pass sorted and
    // [`Model::is_sub_type`] already reads that way, `Θ(declared × log declared)` over the
    // schema — and it is HERE rather than in the rule's own loop, which is the one loop in the
    // build whose trip count is a product of two dimensions the document chooses. Measured on the
    // transitively complete chain at `N` = 500, interleaved, five reps: 19.5 ms for that loop as
    // it stands against 51-72 ms with this question asked inside it, in three shapes — a branch
    // per entry, the same branch with the report `#[cold]` and out of line, and the search hoisted
    // to once per pair. All three cost it; none of them belongs to it.
    for index in 0..count {
      if self.types[index].kind != TypeKind::Interface {
        continue;
      }
      if self.types[index].closure.contains(&(index as u32)) {
        let at = self.types[index].name;
        let subject = self.text(at.sym).to_owned();
        self.push(SchemaErrorKind::SelfImplementingInterface, &subject, at);
        // Break the cycle so nothing downstream walks it.
        self.types[index].closure.retain(|id| *id != index as u32);
        continue;
      }
      let two_step = {
        let types = &self.types;
        types[index].closure.iter().any(|&other| {
          types[other as usize]
            .closure
            .binary_search(&(index as u32))
            .is_ok()
        })
      };
      if two_step {
        let at = self.types[index].name;
        let subject = self.text(at.sym).to_owned();
        self.push(SchemaErrorKind::SelfImplementingInterface, &subject, at);
      }
    }
  }

  /// Fills [`RawType::sorted_members`], one pass over the members the whole schema declares.
  ///
  /// Here rather than at ingest because an `extend union` appends to `members` after the definition
  /// was read, and after [`SchemaBuilder::resolve_type_refs`] because it is the resolved index that
  /// is stored. Nothing it reads changes during validation.
  fn index_union_members(&mut self) {
    for index in 0..self.types.len() {
      if self.types[index].kind != TypeKind::Union {
        continue;
      }
      let mut sorted: Vec<u32> = self.types[index]
        .members
        .iter()
        .filter_map(|member| self.type_index(member.sym).map(|at| at as u32))
        .collect();
      sorted.sort_unstable();
      self.types[index].sorted_members = sorted;
    }
  }

  /// Fills [`RawType::required_input_fields`], one pass over the input fields the whole schema
  /// declares.
  ///
  /// Here rather than at ingest because an `extend input` appends to `input_fields` after the
  /// definition was read, and here rather than at the literal because the literal is the site the
  /// field exists to keep proportional. Nothing it reads changes during validation:
  /// [`RawInput::is_required`] is a `Non-Null` wrapper and a `DefaultKind`, both fixed when the
  /// declaration was ingested.
  ///
  /// Deduplicated by [`Sym`], keeping the first required declaration of each name in declaration
  /// order (matching [`DeclaredNames::first`]). Duplicate input field declarations are reported by
  /// `validate_input_object`; keeping duplicate entries here would let a type declaring `x: Int!`
  /// `R` times against `M` literals writing `{ x: 1 }` run `R × M` satisfied membership checks
  /// without ever hitting [`MAX_MISSING_REQUIRED_INPUT_OBJECT_FIELDS`].
  fn collect_required_input_fields(&mut self) {
    let mut seen: Vec<u32> = Vec::new();
    let mut stamp: u32 = 0;

    for index in 0..self.types.len() {
      if self.types[index].kind != TypeKind::InputObject {
        continue;
      }
      let fields = &self.types[index].input_fields;
      let mut required: Vec<u32> = Vec::new();
      if fields.len() <= NARROW_LIST {
        for (at, field) in fields.iter().enumerate() {
          if !field.is_required() {
            continue;
          }
          let sym = field.name.sym;
          if required
            .iter()
            .any(|&earlier| fields[earlier as usize].name.sym == sym)
          {
            continue;
          }
          required.push(at as u32);
        }
      } else {
        // Allocate the stamp table only when a wide input object has at least two required fields.
        // `self.types.len() <= MAX_SYMBOLS <= 2^30 < u32::MAX`, so `stamp` never wraps across one
        // pass over `self.types`.
        let mut has_stamp = false;
        for (at, field) in fields.iter().enumerate() {
          if !field.is_required() {
            continue;
          }
          if required.is_empty() {
            required.push(at as u32);
            continue;
          }
          if !has_stamp {
            if seen.len() < self.interner.len() as usize {
              seen.resize(self.interner.len() as usize, 0);
            }
            stamp += 1;
            let first_sym = fields[required[0] as usize].name.sym;
            seen[first_sym.get() as usize] = stamp;
            has_stamp = true;
          }
          let slot = field.name.sym.get() as usize;
          if seen[slot] == stamp {
            continue;
          }
          seen[slot] = stamp;
          required.push(at as u32);
        }
      }
      self.types[index].required_input_fields = required;
    }
  }

  /// Fills [`RawType::one_of`], one pass over the input objects the whole schema declares.
  ///
  /// `@oneOf` is read here rather than at ingest so an extension that adds it is seen. Adding it
  /// *is* draft §3.10.3(5)'s refusal, reported by `apply_extensions`; the flag is still set from
  /// the merged list so that §3.10.3(6) — the OneOf constraints over the extension's own fields —
  /// is checked rather than hidden behind that refusal. The field constraints, the
  /// unbreakable-cycle rule and the coercion of a constant value read this one answer.
  fn mark_one_of_input_objects(&mut self) {
    for index in 0..self.types.len() {
      if self.types[index].kind == TypeKind::InputObject {
        self.types[index].one_of = self.has_directive(index, ONE_OF);
      }
    }
  }

  fn validate_types(&mut self) {
    for index in 0..self.types.len() {
      let kind = self.types[index].kind;
      let built_in = self.types[index].built_in;
      let at = self.types[index].name;
      let owner = Coordinate::named(at.sym);

      if !built_in
        && !self.types[index].collides_with_built_in
        && is_reserved(self.text(at.sym).as_bytes())
      {
        let name = self.text(at.sym).to_owned();
        self.push(SchemaErrorKind::ReservedTypeName, &name, at);
      }

      let one_of = self.types[index].one_of;

      match kind {
        TypeKind::Scalar => self.validate_scalar(index, owner),
        TypeKind::Object | TypeKind::Interface => {
          self.validate_fields(index, owner);
          self.validate_implements(index, owner);
        }
        TypeKind::Union => self.validate_union(index, owner),
        TypeKind::Enum => self.validate_enum(index, owner),
        TypeKind::InputObject => self.validate_input_object(index, owner, one_of),
      }
    }
  }

  /// Draft §3.13.4: `@specifiedBy` "must not appear on built-in scalar types".
  ///
  /// Read off the merged list, so a `@specifiedBy` that an `extend scalar` adds is refused where
  /// it is written, as one on the definition is. Being built in is decided by the name, as
  /// [`BuiltInScalar::from_name`] decides it everywhere: a document that spells `scalar Int` out
  /// still defines the specification's `Int`.
  fn validate_scalar(&mut self, index: usize, owner: Coordinate) {
    if BuiltInScalar::from_name(self.text(self.types[index].name.sym).as_bytes()).is_none() {
      return;
    }
    for position in 0..self.types[index].directives.len() {
      let used = self.types[index].directives[position].name;
      if self.text(used.sym) != SPECIFIED_BY {
        continue;
      }
      let owner = self.owner(owner);
      self.push_owned(
        SchemaErrorKind::SpecifiedByOnBuiltInScalar,
        SPECIFIED_BY,
        owner,
        used,
      );
    }
  }

  fn has_directive(&self, index: usize, name: &str) -> bool {
    self.types[index]
      .directives
      .iter()
      .any(|used| self.text(used.name.sym) == name)
  }

  fn validate_fields(&mut self, index: usize, owner: Coordinate) {
    if self.types[index].fields.is_empty() {
      let at = self.types[index].name;
      let subject = self.owner(owner);
      self.push(SchemaErrorKind::EmptyFieldsDefinition, &subject, at);
      return;
    }

    let mut seen = Duplicates::over(self.types[index].fields.len(), |at| {
      self.types[index].fields[at].name.sym
    });
    for field in 0..self.types[index].fields.len() {
      let at = self.types[index].fields[field].name;
      let path = owner.then(at.sym);

      if let Some(earlier) = seen.first(field, at.sym) {
        let first = self.types[index].fields[earlier].name;
        let name = self.text(at.sym).to_owned();
        let owner = self.owner(owner);
        self.push_related(
          SchemaErrorKind::DuplicateFieldName,
          &name,
          Some(owner),
          at,
          first,
        );
      }

      if !self.types[index].built_in && is_reserved(self.text(at.sym).as_bytes()) {
        let name = self.text(at.sym).to_owned();
        let owner = self.owner(owner);
        self.push_owned(SchemaErrorKind::ReservedFieldName, &name, owner, at);
      }

      let base = self.types[index].fields[field].ty.packed.base_id();
      if base != UNRESOLVED && !self.types[base.get() as usize].kind.is_output() {
        let subject = self
          .text(self.types[base.get() as usize].name.sym)
          .to_owned();
        let path = self.owner(path);
        let mut where_ = at;
        where_.span = self.types[index].fields[field].ty.span;
        self.push_owned(
          SchemaErrorKind::FieldTypeNotOutputType,
          &subject,
          path,
          where_,
        );
      }

      // Draft §6.4.1 `CoerceArgumentValues` iterates this whole list at every runtime position of
      // the field, so `positions × declared` is a product an executor meets once per response. It
      // can charge the positions — they are the driver's — and it cannot charge `declared` without
      // billing a request for the service's own design-time width. So the deployment's factor is
      // bounded where the deployment writes it. See `MAX_FIELD_ARGUMENTS`. al8n/smear#198.
      //
      // The refusal is RECORDED here and ENFORCED by [`Declared`], and that split is what
      // distinguishes this from the two shapes that came before it. Ordering the check in front of
      // the argument walk settled only the diagnostics — a field a thousand arguments wide would
      // otherwise report a thousand argument diagnostics ahead of the one saying why the field is
      // refused. Adding a `continue` bounded the one walk the check stood in front of. Review then
      // found two more walks it did not stand in front of at all: a directive usage's scan of its
      // definition's declared list, and interface conformance's scan of both sides of a field.
      // A guard in front of one caller bounds one caller.
      //
      // So there is no `continue` here any more. Below this line the list is reached only through
      // `Declared::read`, which hands an over-limit list to nobody — this pass included, and a
      // pass written next year included, without either having been told about the ceiling.
      //
      // And the list is gone by the time this asks. `Declared::from` decided the refusal and
      // dropped the arguments; what survives to here is the state, plus the field's own name and
      // span, which is all either half of this diagnostic ever read.
      if self.types[index].fields[field].args.refused() {
        let name = self.text(at.sym).to_owned();
        let owner = self.owner(owner);
        self.push_owned(SchemaErrorKind::TooManyFieldArguments, &name, owner, at);
      }

      let built_in = self.types[index].built_in;
      let SplitIndexed { model, mut state } = self.split_indexed();
      Self::validate_arguments(
        model,
        &mut state,
        ArgumentsOf::Field(FieldOf { ty: index, field }),
        path,
        built_in,
        ArgumentRules {
          duplicate: SchemaErrorKind::DuplicateArgumentName,
          reserved: SchemaErrorKind::ReservedArgumentName,
          not_input: SchemaErrorKind::ArgumentTypeNotInputType,
        },
      );
    }
  }

  /// One declared argument list, against the §3.6.1 rules that read the arguments themselves.
  ///
  /// Over a [`Model`] and the error list rather than `&mut self`, which is what lets the gated
  /// list be read **once** and held for the whole walk: every rule below reports through `errors`,
  /// the half [`SchemaBuilder::split`] keeps disjoint from the half the list lives in. The shape
  /// this replaces re-addressed the list at each of seven reads, because a `&self.types[…].args`
  /// could not survive a `self.push*` — and each of those reads would now be a separate encounter
  /// with the gate, saying seven times what the first `let` says once.
  fn validate_arguments(
    model: Model<'_>,
    state: &mut LiteralState<'_>,
    args: ArgumentsOf,
    owner: Coordinate,
    built_in: bool,
    rules: ArgumentRules,
  ) {
    // The gate, and the whole of the bound on this pass. Its caller records the refusal; nothing
    // here needs to know that, because a refused list hands out no arguments to walk. `Duplicates`
    // is the scan the previous round kept, and this is the one §3 list a ceiling holds at
    // sixty-four — written through the shared type all the same, because a copy of the shape kept
    // because a ceiling happens to hold this one list today is the copy the next ceiling change
    // re-opens.
    let Args::Bounded(declared) = model.arguments(args) else {
      return;
    };

    let mut seen = Duplicates::over(declared.len(), |at| declared[at].name.sym);
    for (index, argument) in declared.iter().enumerate() {
      let at = argument.name;
      let ty = argument.ty;
      let required = argument.is_required();

      if let Some(earlier) = seen.first(index, at.sym) {
        let first = declared[earlier].name;
        let name = model.text(at.sym).to_owned();
        let owner = model.owner(owner);
        push_related(
          state.errors,
          model.built_in_document,
          rules.duplicate,
          &name,
          Some(owner),
          at,
          first,
        );
      }

      if !built_in && is_reserved(model.text(at.sym).as_bytes()) {
        let name = model.text(at.sym).to_owned();
        let owner = model.owner(owner);
        push_owned(state.errors, rules.reserved, &name, owner, at);
      }

      let base = ty.packed.base_id();
      if base != UNRESOLVED && !model.types[base.get() as usize].kind.is_input() {
        let subject = model
          .text(model.types[base.get() as usize].name.sym)
          .to_owned();
        let path = model.owner(owner.then(at.sym));
        let mut where_ = at;
        where_.span = ty.span;
        push_owned(state.errors, rules.not_input, &subject, path, where_);
      }

      // Draft §3.6.1(2.4.4.1): "if argument type is Non-Null and a default value is not defined,
      // the `@deprecated` directive must not be applied to this argument" — which is exactly
      // `is_required`.
      if required && is_deprecated(model.interner, &argument.directives) {
        let name = model.text(at.sym).to_owned();
        let owner = model.owner(owner);
        push_owned(
          state.errors,
          SchemaErrorKind::DeprecatedRequiredArgument,
          &name,
          owner,
          at,
        );
      }

      // Draft §3.6.1(2.4.5): "if the argument has a default value it must be compatible with
      // `argumentType` as per the coercion rules for that type" — the same coercion procedure a
      // directive argument's *supplied* value goes through, so the two cannot answer differently.
      if let Some(default) = argument.default_value.as_ref() {
        Self::check_const_value(
          model,
          state,
          default,
          ty.packed,
          Blame {
            owner,
            subject: at.sym,
            mismatch: SchemaErrorKind::InvalidDefaultValue,
            document: at.document,
          },
        );
      }
    }
  }

  fn validate_implements(&mut self, index: usize, owner: Coordinate) {
    let mut seen = Duplicates::over(self.types[index].implements.len(), |at| {
      self.types[index].implements[at].sym
    });
    for position in 0..self.types[index].implements.len() {
      let declared = self.types[index].implements[position];
      if let Some(earlier) = seen.first(position, declared.sym) {
        let first = self.types[index].implements[earlier];
        let name = self.text(declared.sym).to_owned();
        let owner = self.owner(owner);
        self.push_related(
          SchemaErrorKind::DuplicateImplementsInterface,
          &name,
          Some(owner),
          declared,
          first,
        );
        continue;
      }

      let kind = match self.type_index(declared.sym) {
        None => Some(SchemaErrorKind::UndefinedImplementsInterface),
        Some(target) if self.types[target].kind != TypeKind::Interface => {
          Some(SchemaErrorKind::ImplementsNonInterface)
        }
        Some(_) => None,
      };
      if let Some(kind) = kind {
        let name = self.text(declared.sym).to_owned();
        let owner = self.owner(owner);
        self.push_owned(kind, &name, owner, declared);
      }
    }
  }

  fn validate_union(&mut self, index: usize, owner: Coordinate) {
    if self.types[index].members.is_empty() {
      let at = self.types[index].name;
      let subject = self.owner(owner);
      self.push(SchemaErrorKind::EmptyUnionMembers, &subject, at);
      return;
    }
    let mut seen = Duplicates::over(self.types[index].members.len(), |at| {
      self.types[index].members[at].sym
    });
    for position in 0..self.types[index].members.len() {
      let member = self.types[index].members[position];
      if let Some(earlier) = seen.first(position, member.sym) {
        let first = self.types[index].members[earlier];
        let name = self.text(member.sym).to_owned();
        let owner = self.owner(owner);
        self.push_related(
          SchemaErrorKind::DuplicateUnionMember,
          &name,
          Some(owner),
          member,
          first,
        );
        continue;
      }

      let kind = match self.type_index(member.sym) {
        None => Some(SchemaErrorKind::UndefinedUnionMember),
        Some(target) if self.types[target].kind != TypeKind::Object => {
          Some(SchemaErrorKind::UnionMemberNotObject)
        }
        Some(_) => None,
      };
      if let Some(kind) = kind {
        let name = self.text(member.sym).to_owned();
        let owner = self.owner(owner);
        self.push_owned(kind, &name, owner, member);
      }
    }
  }

  fn validate_enum(&mut self, index: usize, owner: Coordinate) {
    if self.types[index].enum_values.is_empty() {
      let at = self.types[index].name;
      let subject = self.owner(owner);
      self.push(SchemaErrorKind::EmptyEnumValues, &subject, at);
      return;
    }
    let built_in = self.types[index].built_in;
    let mut seen = Duplicates::over(self.types[index].enum_values.len(), |at| {
      self.types[index].enum_values[at].name.sym
    });
    for position in 0..self.types[index].enum_values.len() {
      let value = self.types[index].enum_values[position].name;
      if let Some(earlier) = seen.first(position, value.sym) {
        let first = self.types[index].enum_values[earlier].name;
        let name = self.text(value.sym).to_owned();
        let owner = self.owner(owner);
        self.push_related(
          SchemaErrorKind::DuplicateEnumValue,
          &name,
          Some(owner),
          value,
          first,
        );
      }
      if !built_in && is_reserved(self.text(value.sym).as_bytes()) {
        let name = self.text(value.sym).to_owned();
        let owner = self.owner(owner);
        self.push_owned(SchemaErrorKind::ReservedEnumValueName, &name, owner, value);
      }
    }
  }

  fn validate_input_object(&mut self, index: usize, owner: Coordinate, one_of: bool) {
    if self.types[index].input_fields.is_empty() {
      let at = self.types[index].name;
      let subject = self.owner(owner);
      self.push(SchemaErrorKind::EmptyInputFields, &subject, at);
      return;
    }
    let built_in = self.types[index].built_in;
    let mut seen = Duplicates::over(self.types[index].input_fields.len(), |at| {
      self.types[index].input_fields[at].name.sym
    });
    for position in 0..self.types[index].input_fields.len() {
      let field = &self.types[index].input_fields[position];
      let at = field.name;
      let ty = field.ty;
      let required = field.is_required();
      let has_default = field.default.is_present();

      if let Some(earlier) = seen.first(position, at.sym) {
        let first = self.types[index].input_fields[earlier].name;
        let name = self.text(at.sym).to_owned();
        let owner = self.owner(owner);
        self.push_related(
          SchemaErrorKind::DuplicateInputFieldName,
          &name,
          Some(owner),
          at,
          first,
        );
      }

      if !built_in && is_reserved(self.text(at.sym).as_bytes()) {
        let name = self.text(at.sym).to_owned();
        let owner = self.owner(owner);
        self.push_owned(SchemaErrorKind::ReservedInputFieldName, &name, owner, at);
      }

      let base = ty.packed.base_id();
      if base != UNRESOLVED && !self.types[base.get() as usize].kind.is_input() {
        let subject = self
          .text(self.types[base.get() as usize].name.sym)
          .to_owned();
        let path = self.owner(owner.then(at.sym));
        let mut where_ = at;
        where_.span = ty.span;
        self.push_owned(
          SchemaErrorKind::InputFieldTypeNotInputType,
          &subject,
          path,
          where_,
        );
      }

      // Draft §3.10.1(2.4.1), the input-field twin of §3.6.1(2.4.4.1).
      if required
        && is_deprecated(
          &self.interner,
          &self.types[index].input_fields[position].directives,
        )
      {
        let name = self.text(at.sym).to_owned();
        let owner = self.owner(owner);
        self.push_owned(
          SchemaErrorKind::DeprecatedRequiredInputField,
          &name,
          owner,
          at,
        );
      }

      // The same coercion §3.6.1(2.4.5) demands of an argument's default, at the position the
      // draft's numbered list leaves implicit. See `SchemaErrorKind::InvalidDefaultValue`.
      //
      // Read in place rather than taken: an input object may declare a default of its own type,
      // and the check reads `input_fields` — the very list this loop is walking.
      if self.types[index].input_fields[position]
        .default_value
        .is_some()
      {
        let SplitIndexed { model, mut state } = self.split_indexed();
        let default = model.types[index].input_fields[position]
          .default_value
          .as_ref()
          .expect("just observed to be present");
        Self::check_const_value(
          model,
          &mut state,
          default,
          ty.packed,
          Blame {
            owner,
            subject: at.sym,
            mismatch: SchemaErrorKind::InvalidDefaultValue,
            document: at.document,
          },
        );
      }

      if one_of {
        if ty.packed.is_non_null() {
          let name = self.text(at.sym).to_owned();
          let owner = self.owner(owner);
          self.push_owned(SchemaErrorKind::OneOfFieldNotNullable, &name, owner, at);
        }
        if has_default {
          let name = self.text(at.sym).to_owned();
          let owner = self.owner(owner);
          self.push_owned(SchemaErrorKind::OneOfFieldHasDefault, &name, owner, at);
        }
      }
    }
  }

  fn validate_directive_definitions(&mut self) {
    for index in 0..self.directives.len() {
      let at = self.directives[index].name;
      let built_in = self.directives[index].built_in;

      if !built_in && is_reserved(self.text(at.sym).as_bytes()) {
        let name = self.text(at.sym).to_owned();
        self.push(SchemaErrorKind::ReservedDirectiveName, &name, at);
      }

      // The second population of the same list, refused the same way and enforced by the same
      // gate. A directive definition's arguments go through `validate_arguments` exactly as a
      // field's do; and the width is read again at every usage a document writes, which is the
      // product `MAX_DIRECTIVE_ARGUMENTS` states and the scan review found second. The field
      // ceiling did not reach here — one constant enforced at one site — which is the shape
      // [`Declared`] retires: the ceiling now travels with the list rather than with the site,
      // and past it the list is not carried at all. al8n/smear#198.
      if self.directives[index].args.refused() {
        let name = self.text(at.sym).to_owned();
        self.push(SchemaErrorKind::TooManyDirectiveArguments, &name, at);
      }

      let SplitIndexed { model, mut state } = self.split_indexed();
      Self::validate_arguments(
        model,
        &mut state,
        ArgumentsOf::Directive(index),
        Coordinate::named(at.sym),
        built_in,
        ArgumentRules {
          duplicate: SchemaErrorKind::DuplicateDirectiveArgumentName,
          reserved: SchemaErrorKind::ReservedDirectiveArgumentName,
          not_input: SchemaErrorKind::DirectiveArgumentTypeNotInputType,
        },
      );
    }
  }

  // -- validation: directive usages (draft §3.13, at a use site) ------------------------------

  /// Every directive written on a type-system element, against the definition it names.
  ///
  /// This is the SDL half of six rules the executable side already runs per request — draft 5.7.1,
  /// 5.7.2, 5.7.3, 5.4.1, 5.4.3 and 5.6.1 — and it asks them of the one place they would otherwise
  /// never be asked. A server builds its schema once and then trusts it, so a directive misuse
  /// that survives the build is never diagnosed at all.
  ///
  /// It runs after [`SchemaBuilder::resolve_type_refs`] because an argument's declared type has to
  /// be resolved before a value can be checked against it, and after
  /// [`SchemaBuilder::apply_extensions`] because a definition and its extensions are one location.
  fn validate_directive_usages(&mut self) {
    let SplitIndexed { model, mut state } = self.split_indexed();
    Self::check_directive_uses(
      model,
      &mut state,
      DirectivesOf::Schema,
      Coordinate::schema(),
    );

    for ty in 0..model.types.len() {
      let owner = Coordinate::named(model.types[ty].name.sym);
      Self::check_directive_uses(model, &mut state, DirectivesOf::Type(ty), owner);

      for field in 0..model.types[ty].fields.len() {
        let path = owner.then(model.types[ty].fields[field].name.sym);
        Self::check_directive_uses(
          model,
          &mut state,
          DirectivesOf::Field(FieldOf { ty, field }),
          path,
        );

        // The gate decides whether this field's arguments are visited at all, which is also
        // what makes `DirectivesOf::FieldArgument`'s own refused arm unreachable: an `arg`
        // position exists only for a list admitted here.
        if let Args::Bounded(declared) = model.arguments(ArgumentsOf::Field(FieldOf { ty, field }))
        {
          for (arg, argument) in declared.iter().enumerate() {
            let path = path.then(argument.name.sym);
            Self::check_directive_uses(
              model,
              &mut state,
              DirectivesOf::FieldArgument(FieldArgumentOf { ty, field, arg }),
              path,
            );
          }
        }
      }

      for field in 0..model.types[ty].input_fields.len() {
        let path = owner.then(model.types[ty].input_fields[field].name.sym);
        Self::check_directive_uses(
          model,
          &mut state,
          DirectivesOf::InputField(FieldOf { ty, field }),
          path,
        );
      }

      for value in 0..model.types[ty].enum_values.len() {
        let path = owner.then(model.types[ty].enum_values[value].name.sym);
        Self::check_directive_uses(
          model,
          &mut state,
          DirectivesOf::EnumValue(EnumValueOf { ty, value }),
          path,
        );
      }
    }

    for directive in 0..model.directives.len() {
      let owner = Coordinate::named(model.directives[directive].name.sym);
      Self::check_directive_uses(model, &mut state, DirectivesOf::Directive(directive), owner);
      if let Args::Bounded(declared) = model.arguments(ArgumentsOf::Directive(directive)) {
        for (arg, argument) in declared.iter().enumerate() {
          let path = owner.then(argument.name.sym);
          Self::check_directive_uses(
            model,
            &mut state,
            DirectivesOf::DirectiveArgument(DirectiveArgumentOf { directive, arg }),
            path,
          );
        }
      }
    }
  }

  /// One element's directive list: defined, allowed here, not repeated, and correctly argued.
  ///
  /// Over a [`Model`] rather than `&mut self` so that the list can be read where it lies. The
  /// owner arrives as a [`Coordinate`]: this runs once per type, field, argument, input field,
  /// enum value, directive and directive argument in the merged schema, and most of those carry no
  /// directive at all — the pass cost 6.4 µs on a document with none, all of it owner paths built
  /// before the empty list was looked at.
  fn check_directive_uses(
    model: Model<'_>,
    state: &mut LiteralState<'_>,
    at: DirectivesOf,
    owner: Coordinate,
  ) {
    // Only a definition the schema knows can be known non-repeatable, so an undefined directive
    // written twice is the undefined-directive mistake twice over and not also this one.
    let mut seen = Duplicates::over(model.directive_uses(at).len(), |position| {
      model.directive_uses(at)[position].name.sym
    });

    for index in 0..model.directive_uses(at).len() {
      let used = &model.directive_uses(at)[index];
      let Some(definition) = model.directive_index(used.name.sym) else {
        let name = model.text(used.name.sym).to_owned();
        push_owned(
          state.errors,
          SchemaErrorKind::UndefinedDirective,
          &name,
          model.owner(owner),
          used.name,
        );
        continue;
      };

      // The `&&` is what keeps a repeatable directive out of the record, exactly as the `match`
      // arm it replaced did: `Duplicates::first` is asked only where the rule applies.
      if !model.directives[definition].repeatable
        && let Some(earlier) = seen.first(index, used.name.sym)
      {
        let first = model.directive_uses(at)[earlier].name;
        let name = model.text(used.name.sym).to_owned();
        push_related(
          state.errors,
          model.built_in_document,
          SchemaErrorKind::DuplicateDirectiveUse,
          &name,
          Some(model.owner(owner)),
          used.name,
          first,
        );
      }

      // The whole of the location rule: one shift and one `AND` against the word the definition
      // was reduced to at ingest — the same `DirectiveLocations::contains` the executable rules
      // call, so the two cannot answer differently.
      if !model.directives[definition]
        .locations
        .contains(used.location)
      {
        let name = model.text(used.name.sym).to_owned();
        push_owned(
          state.errors,
          SchemaErrorKind::UnsupportedDirectiveLocation,
          &name,
          model.owner(owner),
          used.name,
        );
      }

      Self::check_directive_arguments(model, state, at, index, definition, owner);
    }
  }

  /// One usage's arguments, against the ones its definition declares.
  fn check_directive_arguments(
    model: Model<'_>,
    state: &mut LiteralState<'_>,
    at: DirectivesOf,
    index: usize,
    definition: usize,
    owner: Coordinate,
  ) {
    let used = &model.directive_uses(at)[index];
    // Rendered only where one is reported. `check_directive_arguments` runs for every well-formed
    // usage too, and a supergraph has thousands of them.
    let coordinate = owner.at_directive(used.name.sym);

    // Draft 5.4.2's SDL twin. Unlike the repeatability rule above, this one needs nothing from the
    // definition — an argument written twice is a mistake whether or not the directive declares it
    // — so it is checked for every written argument, including one that is about to be reported
    // as undefined. It is above the gate for that same reason: it reads the usage, which no
    // ceiling holds, and `Duplicates` is what bounds it.
    let mut seen = Duplicates::over(used.args.len(), |at| used.args[at].name.sym);
    for (position, argument) in used.args.iter().enumerate() {
      if let Some(earlier) = seen.first(position, argument.name.sym) {
        let first = used.args[earlier].name;
        let name = model.text(argument.name.sym).to_owned();
        push_related(
          state.errors,
          model.built_in_document,
          SchemaErrorKind::DuplicateDirectiveArgumentUse,
          &name,
          Some(model.owner(coordinate)),
          argument.name,
          first,
        );
      }
    }

    // Everything below reads the DEFINITION's declared list once per written argument, and that
    // is the `Θ(declared × written)` review found here: a definition past its ceiling is refused
    // at build, and every usage of it then re-scanned the oversized list anyway. The refusal is
    // recorded where the definition is validated; this is the reader being told, by the list.
    let Args::Bounded(declared) = model.arguments(ArgumentsOf::Directive(definition)) else {
      return;
    };

    for argument in &used.args {
      let Some(expected) = declared.iter().find(|d| d.name.sym == argument.name.sym) else {
        let name = model.text(argument.name.sym).to_owned();
        push_owned(
          state.errors,
          SchemaErrorKind::UndefinedDirectiveArgument,
          &name,
          model.owner(coordinate),
          argument.name,
        );
        continue;
      };

      // An explicit `null` for a required argument is the required-argument mistake, not a
      // value-type one: one defect, one diagnostic, and it is the one that names the obligation.
      if expected.is_required() && matches!(argument.value.shape, RawShape::Null) {
        let name = model.text(argument.name.sym).to_owned();
        push_owned(
          state.errors,
          SchemaErrorKind::MissingRequiredDirectiveArgument,
          &name,
          model.owner(coordinate),
          argument.name,
        );
        continue;
      }

      Self::check_const_value(
        model,
        state,
        &argument.value,
        expected.ty.packed,
        Blame {
          owner: coordinate,
          subject: argument.name.sym,
          mismatch: SchemaErrorKind::InvalidDirectiveArgumentValue,
          document: argument.name.document,
        },
      );
    }

    for expected in declared {
      if !expected.is_required() {
        continue;
      }
      let supplied = used
        .args
        .iter()
        .any(|argument| argument.name.sym == expected.name.sym);
      if supplied {
        continue;
      }
      // Nothing was written, so the usage itself is what the omission is blamed on.
      let name = model.text(expected.name.sym).to_owned();
      push_at(
        state.errors,
        SchemaErrorKind::MissingRequiredDirectiveArgument,
        &name,
        model.owner(coordinate),
        used.span,
        used.name.document,
      );
    }
  }

  /// One constant literal against the type declared for its position.
  ///
  /// The decision procedure is draft 5.6.1's, and the coercion table it consults is the one the
  /// executable rules consult: `null` only where the position is nullable, a non-list value
  /// standing for the one-element list containing it at any depth, an enum literal that must name
  /// a member, a OneOf input object's literal that must hold exactly one entry and not a `null`
  /// one, and a scalar that must be spelled the way its built-in says — with a custom scalar
  /// accepting anything, because only the service knows how to read one.
  ///
  /// What it deliberately does not report is a mistake some *other* rule already owns: an
  /// unresolved base type is the undefined-type refusal, and an output type in an input position
  /// is the directive-argument-type refusal. Reporting either again would make one defect print
  /// twice.
  ///
  /// # Two callers, one procedure, two names for the same verdict
  ///
  /// A directive usage's *supplied* argument and an `InputValueDefinition`'s *default* are the
  /// same question asked of two positions, so `mismatch` is what the caller wants the "this
  /// literal does not fit" verdict called —
  /// [`InvalidDirectiveArgumentValue`](SchemaErrorKind::InvalidDirectiveArgumentValue) for the
  /// first, [`InvalidDefaultValue`](SchemaErrorKind::InvalidDefaultValue) for the second — and it
  /// is the only thing that differs. The two input-object kinds are *not* parameterised: an
  /// input-object literal naming a field the type does not declare, or omitting a required one, is
  /// the same mistake with the same coordinate wherever the literal is written, and giving it two
  /// names would say otherwise.
  ///
  /// # Why it is a loop
  ///
  /// It descended one native frame per level of literal, through two sites: a list entry offered to
  /// the item type, and an input-object field offered to its declared type. The first is bounded —
  /// [`PackedType`] holds [`MAX_WRAPPERS`] wrappers and a list position past that has no item type
  /// to strip — and **the second is not**: `input A { a: A }` is a legal nullable self-reference, so
  /// `{ a: { a: … } }` offered to `A` descends as far as the literal goes. Measured on
  /// `aarch64-apple-darwin`, unoptimised, one child process per depth with the document built on
  /// another thread: `Schema::build` over exactly that aborted at **1 327** levels on a 2 MiB
  /// thread, 334 on 512 KiB and 168 on 256 KiB — shallower than
  /// [`SchemaBuilder::const_value`]'s own boundary, so it is the first thing to give out once that
  /// one is a loop.
  ///
  /// What replaces the frames is one entry per **open literal**, holding the borrowed iterator over
  /// what is left of it. Nothing about which diagnostic is reported, in what order, or with which
  /// span changes: a level's fields are all offered before the level is closed, and the omitted-
  /// required pass runs at that close, exactly where the frame used to return.
  ///
  /// `levels` grows infallibly, and it is bounded by the literal rather than by the type graph: the
  /// walk descends only where the literal does, and the literal was built by
  /// [`SchemaBuilder::const_value`] under [`MAX_CONST_VALUE_DEPTH`]. `input A { a: A }` is still a
  /// legal self-reference and the type side is still unbounded; what ends the descent is the value,
  /// which now has an end.
  fn check_const_value(
    model: Model<'_>,
    state: &mut LiteralState<'_>,
    value: &RawValue,
    expected: PackedType,
    blame: Blame,
  ) {
    /// A container the check has opened and not finished.
    ///
    /// One entry per **open literal**, holding the borrowed iterator over what is left of it — so
    /// the peak follows the literal's nesting and never its width, and no entry is ever a copy of a
    /// child. That is the same shape [`SchemaBuilder::const_value`] builds the literal with.
    enum Level<'a> {
      /// A list literal's entries, every one of them offered to the same item type.
      Entries(EntriesLevel<'a>),
      /// An input-object literal's fields, plus what the omitted-required pass will need once they
      /// run out.
      Fields(FieldsLevel<'a>),
    }

    /// A list literal's open level: [`Level::Entries`]'s payload.
    struct EntriesLevel<'a> {
      rest: core::slice::Iter<'a, RawValue>,
      item: PackedType,
    }

    /// An input-object literal's open level: [`Level::Fields`]'s payload.
    struct FieldsLevel<'a> {
      rest: core::slice::Iter<'a, RawObjectField>,
      base: usize,
      written: &'a [RawObjectField],
      span: SimpleSpan,
    }

    /// What the innermost open level had left, read without holding a borrow on the stack.
    enum Step<'a> {
      Entry(EntryStep<'a>),
      Field(FieldStep<'a>),
      Close,
    }

    /// The next entry of a list level, and the item type it is offered to: [`Step::Entry`]'s
    /// payload.
    struct EntryStep<'a> {
      value: &'a RawValue,
      item: PackedType,
    }

    /// The next field of an input-object level, and the index of the input object type whose
    /// declaration it is looked up in: [`Step::Field`]'s payload.
    struct FieldStep<'a> {
      field: &'a RawObjectField,
      base: usize,
    }

    let reject = |errors: &mut Vec<SchemaError>, span| {
      let subject = model.text(blame.subject).to_owned();
      push_at(
        errors,
        blame.mismatch,
        &subject,
        model.owner(blame.owner),
        span,
        blame.document,
      );
    };

    let mut levels: Vec<Level<'_>> = Vec::new();
    let mut current: Option<(&RawValue, PackedType)> = Some((value, expected));

    loop {
      let Some((value, expected)) = current.take() else {
        let step = match levels.last_mut() {
          None => return,
          Some(Level::Entries(EntriesLevel { rest, item })) => match rest.next() {
            Some(entry) => Step::Entry(EntryStep {
              value: entry,
              item: *item,
            }),
            None => Step::Close,
          },
          Some(Level::Fields(FieldsLevel { rest, base, .. })) => match rest.next() {
            Some(field) => Step::Field(FieldStep { field, base: *base }),
            None => Step::Close,
          },
        };
        match step {
          Step::Entry(EntryStep { value: entry, item }) => current = Some((entry, item)),
          Step::Field(FieldStep { field, base }) => {
            let object = Coordinate::named(model.types[base].name.sym);
            let Some(declared) = state
              .names
              .first(model.types, base, field.name.sym)
              .map(|at| &model.types[base].input_fields[at])
            else {
              // Draft 5.6.2's SDL twin.
              let name = model.text(field.name.sym).to_owned();
              push_owned(
                state.errors,
                SchemaErrorKind::UndefinedInputObjectField,
                &name,
                model.owner(object),
                field.name,
              );
              continue;
            };
            // Draft 5.6.4's SDL twin, the explicit-`null` half. Reported here rather than let
            // through to the value check below so that `{ x: null }` for a required `x` produces
            // the obligation once, and not also a non-null coercion failure. Linear in the written
            // literal, so it is not charged against `MAX_MISSING_REQUIRED_INPUT_OBJECT_FIELDS`.
            if declared.is_required() && matches!(field.value.shape, RawShape::Null) {
              let name = model.text(field.name.sym).to_owned();
              push_at(
                state.errors,
                SchemaErrorKind::MissingRequiredInputObjectField,
                &name,
                model.owner(object),
                field.value.span,
                blame.document,
              );
              continue;
            }
            current = Some((&field.value, declared.ty.packed));
          }
          Step::Close => {
            let Some(Level::Fields(FieldsLevel {
              base,
              written,
              span,
              ..
            })) = levels.pop()
            else {
              // A list level has nothing owed when its entries run out.
              continue;
            };
            // Check truncation before `Names::over` and the required-field scan so both diagnostic
            // allocations and the `O(literals × required)` scan stop once the ceiling is exceeded.
            if state.omitted.is_truncated() {
              continue;
            }
            let required = &model.types[base].required_input_fields;
            if required.is_empty() {
              continue;
            }
            // Draft 5.6.4's SDL twin, the omitted half. Nothing was written, so the literal itself
            // is what the omission is blamed on — the same choice `check_directive_arguments` makes
            // for an omitted required argument.
            //
            // Over the required positions rather than over the declaration, and the literal indexed
            // rather than rescanned: the two factors of the same product, one bounded by
            // [`MAX_MISSING_REQUIRED_INPUT_OBJECT_FIELDS`] and the other by [`Names`] — which stays
            // a value per list here, because what it indexes is the literal's own entries and no
            // type keys those. It is built once this level's fields are all done and dropped before
            // the next step, so no second one is ever live under it. Source order is the
            // declaration's either way, because `required_input_fields` is filled by ascending
            // position.
            let object = Coordinate::named(model.types[base].name.sym);
            let of_written = Names::over(written.len(), required.len(), |at| written[at].name.sym);
            for &position in required {
              let declared = &model.types[base].input_fields[position as usize];
              if of_written.contains(written.len(), declared.name.sym, |at| written[at].name.sym) {
                continue;
              }
              if !state.omitted.charge() {
                break;
              }
              push_at(
                state.errors,
                SchemaErrorKind::MissingRequiredInputObjectField,
                model.text(declared.name.sym),
                model.owner(object),
                span,
                blame.document,
              );
            }
          }
        }
        continue;
      };

      // A subtree `const_value` refused. Every question below is a question about the literal's
      // own content, and the content is not here — so none of them has an answer, and answering
      // anyway is how this pass fabricated a defect. Terminal: the walk resumes with the siblings,
      // which ARE here, and the build refuses on the `ConstantValueTooDeep` already in the list.
      if matches!(value.shape, RawShape::Refused) {
        continue;
      }

      if matches!(value.shape, RawShape::Null) {
        if expected.is_non_null() {
          reject(state.errors, value.span);
        }
        continue;
      }

      // Strip the outer non-null, then apply the singleton-to-list coercion: a non-list value in a
      // list position is the one-element list containing it, at any depth.
      let mut expected = expected.nullable();
      while expected.is_list() && !matches!(value.shape, RawShape::List(_)) {
        let Some(item) = expected.list_item() else {
          break;
        };
        expected = item.nullable();
      }

      if expected.is_list() {
        let (Some(item), RawShape::List(entries)) = (expected.list_item(), &value.shape) else {
          continue;
        };
        levels.push(Level::Entries(EntriesLevel {
          rest: entries.iter(),
          item,
        }));
        continue;
      }

      let base = expected.base_id();
      if base == UNRESOLVED {
        continue;
      }
      let base = base.get() as usize;

      match model.types[base].kind {
        TypeKind::InputObject => {
          let RawShape::Object(fields) = &value.shape else {
            reject(state.errors, value.span);
            continue;
          };
          // The literal is named by the input object it is being offered to, not by the argument
          // that carries it: `In.y` is what apollo's `UndefinedInputValue` says and what a nested
          // literal needs, because `Query.@v.p` cannot tell an offending field of the outer object
          // from one of the inner. The span still points at the field, so the usage is one lookup
          // away. The level below carries the coordinate implicitly, as `base`.
          //
          // One index per input OBJECT, held by the caller and shared by every literal offered to
          // this type — the nested entry the level below is about to offer to a second one
          // included. A value per literal is what this was, and it was live across that recursion
          // and built again for every sibling; [`DeclaredNames`] carries what that cost.
          //
          // Draft §3.10.1, a OneOf Input Object's input coercion: "the value to be coerced must
          // contain exactly one entry and that entry must not be null or the null literal". Asked
          // before the fields are offered, and the fields are offered all the same — "All Input
          // Object input coercion rules must also apply to a OneOf Input Object" — so a field that
          // does not fit is still a diagnostic of its own. A `null` for a field the type does not
          // declare, or for a required one, is already the undefined-field or required-field
          // diagnostic the level below reports, and one defect reports once.
          if model.types[base].one_of {
            match fields.as_slice() {
              [entry] => {
                if matches!(entry.value.shape, RawShape::Null)
                  && state
                    .names
                    .first(model.types, base, entry.name.sym)
                    .is_some_and(|at| !model.types[base].input_fields[at].is_required())
                {
                  reject(state.errors, entry.value.span);
                }
              }
              _ => reject(state.errors, value.span),
            }
          }
          levels.push(Level::Fields(FieldsLevel {
            rest: fields.iter(),
            base,
            written: fields,
            span: value.span,
          }));
        }
        TypeKind::Enum => {
          // One index per ENUM, shared by every literal offered to it, for the reason the input
          // object's is shared: the declaration is a function of the type, and a list literal writes
          // as many members as it likes against it. `any` over the declared values, restarted per
          // written member, is [`DeclaredNames`]'s mechanism in a spelling the sweeps that found the
          // other three did not reach — see its header.
          //
          // The written member is resolved against the NAME arena here rather than where it was
          // reduced, and that ordering is load-bearing: a literal is reduced as its definition is
          // read, so an enum value declared further down the document — or in a later one — is not
          // a symbol yet. What the literal interner holds is the spelling; what says whether it
          // names a member is this lookup, and it runs once every declaration is in.
          let member = match &value.shape {
            RawShape::Enum(spelling) => model
              .interner
              .lookup(model.literals.bytes(*spelling))
              .is_some_and(|sym| state.names.has_enum_value(model.types, base, sym)),
            _ => false,
          };
          if !member {
            reject(state.errors, value.span);
          }
        }
        TypeKind::Scalar => {
          // A custom scalar accepts every literal, so only the five built-ins have anything to say.
          let name = model.text(model.types[base].name.sym);
          let accepted = match value.shape.shape() {
            // Terminal above, so this is unreachable rather than lenient — and it is written as
            // "nothing to reject" because a refused subtree has no shape the table could weigh.
            None => true,
            Some(shape) => {
              BuiltInScalar::from_name(name.as_bytes()).is_none_or(|scalar| scalar.accepts(shape))
            }
          };
          if !accepted {
            reject(state.errors, value.span);
          }
        }
        // An object, interface or union declared as an argument type is already the
        // `DirectiveArgumentTypeNotInputType` refusal; there is no value that would fit it.
        TypeKind::Object | TypeKind::Interface | TypeKind::Union => {}
      }
    }
  }

  /// Draft §3.6.1/§3.7.1: transitivity, covariance of field types, invariance of argument types.
  ///
  /// # Over the split, and this pass is what [`Model`] was separated for
  ///
  /// Every list this reads belongs to a type it is *not* reporting on — the interface's fields,
  /// the interface's closure — and `self.push_*` cannot be called while one of them is borrowed.
  /// The shape that stood here bought its way past that with `clone`, once per implementor, and
  /// the copies were deep: a [`RawField`] owns its directives, and every [`RawInput`] under it
  /// owns its own directives and its default literal, each an arbitrarily large tree.
  ///
  /// Two products came out of that, and only one of them is the ceiling's.
  ///
  /// - `Θ(implementors × declared arguments)`, from cloning an interface field whose argument
  ///   list a ceiling had *already* refused. [`Declared`] now drops a refused list where the
  ///   refusal is decided, so there is nothing left of it to copy.
  /// - `Θ(implementors × literal size)`, from cloning the default literals and directive
  ///   arguments of a field whose declared list is perfectly legal. **No ceiling bounds this
  ///   one**: *one* argument under the limit, carrying one large default, is enough — so neither
  ///   this ceiling nor a wider one could have closed it. Fitted at 2.00 in the exponent over
  ///   1k–64k and 85 s at the top of that ladder, on a document `Schema::build` **accepts**.
  ///
  /// So the copies are gone rather than bounded: the pass reads through [`Model`] and reports
  /// through the error list, the two halves borrowed apart. Nothing about which diagnostic is
  /// reported, in what order, or with which span depends on that — the loops below are the ones
  /// that were here, reading `&model.types[…]` where they read a copy. al8n/smear#198.
  ///
  /// # Every dimension a document chooses here, and the two that are not linear in what it wrote
  ///
  /// The three products above were each found by a review that named one shape. This is the census
  /// they were the exceptions to — one ladder per dimension the document picks, each doubled to the
  /// top of the range, with the pass timed on its own. Measured on the shape this pass runs over,
  /// not on the whole build. **Every fixture in it is a document whose implementors COVER their
  /// interfaces**, which is the qualifier that made it read as complete when it was not; the
  /// refused counterparts are the second table.
  ///
  /// | dimension | fixture | ladder | SDL per doubling | this pass | exponent in SDL |
  /// |---|---|---|---|---|---|
  /// | implementing types | one interface, `K` objects | 1 k–16 k | 2.03 | 2.0 | 1.00 |
  /// | interfaces one type declares | `type T implements J0 & … & J{K-1} & I` | 1 k–16 k | 2.03 | 1.9 | 0.97 |
  /// | the same, refused | `I` omitted from `T`, so `K` diagnostics | 1 k–16 k | 2.03 | 1.90 | 0.91 |
  /// | fields per interface | one interface of `M` fields | 1 k–16 k | 2.06 | 2.0 | 0.97 |
  /// | **their product** | `K` interfaces of 32 fields, one implementor | 500–8 k | 2.00 | 1.98 | 0.99 |
  /// | arguments per field | — | — | — | — | bounded |
  /// | declared × what each declares | the transitively complete chain | 125–1 k | 4.09 | 6.88–7.70 | **1.46** |
  ///
  /// [`MAX_FIELD_ARGUMENTS`] holds **both** sides of the two loops draft `IsValidImplementation`
  /// 2.4 and 2.5 scan against each other, so the argument row's product is at most 4 096 per field
  /// pair however the document is written. Everything above it is a list this pass reads once per
  /// implementing type, and an implementing type that reads a list is a type that had to declare
  /// one.
  ///
  /// **What every row above has in common is that its implementors answer their interfaces.** Turn
  /// the same dimensions into a document that does not, and the count is the product rather than
  /// the sum — the pairs are still one per obligation §3.6.3 states, so this is the rule's output
  /// and not waste around it, and [`MAX_INTERFACE_IMPLEMENTATION_MISMATCHES`] is what bounds the
  /// list. Whole-build figures, since on these shapes the build *is* this pass:
  ///
  /// | dimension | fixture | ladder | SDL/doubling | diagnostics/doubling | exponent in SDL | uncapped peak at the top | capped |
  /// |---|---|---|---|---|---|---|---|
  /// | implementors × fields | one interface of `M` fields, `K` types covering none | 1 k–8 k | 2.02 | 4.00 | **1.97** | 6029.69 MB | 16 384 / 9.51 MB |
  /// | implementors × declared × fields | `K` interfaces of `K` fields, `K` types writing every field wrong | 16–128 | 4.00 | 8.00 | **1.50** | 194.46 MB | 16 384 / 6.59 MB |
  ///
  /// The second row is what says the ceiling belongs to the rule and not to the two kinds that
  /// fire on an absence: every diagnostic in it is an [`SchemaErrorKind::InvalidInterfaceFieldType`]
  /// over a field its implementor wrote out in full, and it is still `Θ(SDL^1.50)`.
  ///
  /// The last row is `Θ(SDL^1.46)` and it does not have a repair in it. `interface I{k} implements
  /// I0 & … & I{k-1}` is what §3.7.1 requires a chain to be spelled as, so its SDL is already
  /// `Θ(N²)`, and the rule obliges every `(T, I, J)` triple with `I` declared by `T` and `J`
  /// declared by `I` — `Θ(N³)`, 137 ms at `N` = 1 000 over 3.43 MB of SDL. The reference
  /// implementation states the rule over the same triples and pays the same product; verifying
  /// that a relation is transitively closed *while naming each pair that is not* is that product.
  /// What was NOT the rule's is that this loop used to read `J` out of a transitive closure rather
  /// than out of `I`'s declared list, which is unbounded above it on a document the build refuses
  /// — that is [`SchemaBuilder::compute_closures`]'s header and it is repaired there.
  ///
  /// # The third product, which is neither a copy nor a ceiling's
  ///
  /// Finding the implementor's field restarted a linear scan of its **whole** field list for
  /// every interface field, so a valid interface and object with the same `N` fields in source
  /// order — the honest case, not an adversarial one — did `N(N+1)/2` symbol comparisons.
  /// [`Positions`] indexes that list once per implementing type and the loop reads it, at 1.83
  /// in the exponent over 1 k–64 k before and 1.03 after. Its header carries why the shape
  /// [`Duplicates`] rejected is the right one *here*, and why the first occurrence still wins.
  fn validate_interface_implementations(&mut self) {
    let (model, errors) = self.split();
    let symbols = model.interner.len() as usize;
    // One table for the whole pass, lazily grown by the first implementing type wide enough to
    // index and handed back to the next one by [`Positions::drop`]. A schema whose types
    // implement nothing, or implement narrowly, never allocates it.
    let mut of_sym: Vec<u32> = Vec::new();
    // One byte per type index, marking the interfaces THIS type declares, for the rules below.
    // Same table for the whole pass and cleared by the declaration that wrote it, so a schema
    // whose types implement nothing never allocates it. See the rules' own comments.
    //
    // THREE STATES AND NOT A `bool`, because two questions are asked of one slot and the second is
    // what bounds the pass. `DECLARED` answers "is this pair already satisfied", which is what
    // decides whether a reached type is named. `ROOTED` answers "has this interface already been
    // read for this implementor", which is what makes a DUPLICATE `implements` entry cost nothing:
    // it gates the transitive enumeration AND the field-coverage loop, which are the two rules
    // that read a declared entry's own lists. `ROOTED` implies `DECLARED`, since a root is an
    // entry of this declaration, which is why it is one table rather than two and why the ordinary
    // read is `== NOT_DECLARED` rather than a second test.
    const NOT_DECLARED: u8 = 0;
    const DECLARED: u8 = 1;
    const ROOTED: u8 = 2;
    let mut declared_here: Vec<u8> = Vec::new();
    // The transitivity rule's own three, for the same reason and with the same lifetime.
    // `reached` marks a type this implementor's ancestor enumeration has already answered for —
    // one diagnostic per `(implementor, interface)` pair rather than one per path that arrives at
    // it — and `trail` is what clears it, `O(reached)` rather than `O(types)`. `frontier` is the
    // enumeration's explicit stack.
    let mut reached: Vec<bool> = Vec::new();
    let mut trail: Vec<u32> = Vec::new();
    let mut frontier: Vec<u32> = Vec::new();
    // `MAX_MISSING_TRANSITIVE_INTERFACES` is a ceiling on the pass and not on a type: the pairs
    // are quadratic in the schema, not in any one declaration, so a per-type allowance would
    // bound nothing. Once it trips the enumeration stops for the rest of the pass and every other
    // rule below carries on.
    let mut named: usize = 0;
    let mut truncated = false;
    // The field-coverage half's own, and it is a SECOND budget rather than a share of the first:
    // the two lists are interleaved per implementing type, so one budget would let a document's
    // missing transitive declarations consume the whole of it and report none of its missing
    // fields — a family it would never mention, with which one is starved decided by the order the
    // types appear in. [`MAX_INTERFACE_IMPLEMENTATION_MISMATCHES`] carries the rest of that, and
    // the sum of two constants is still a constant. Both flags feed one
    // [`SchemaErrors::is_exhaustive`], which asks whether a ceiling stopped the list and not which.
    let mut mismatches: usize = 0;
    let mut mismatches_truncated = false;
    for index in 0..model.types.len() {
      if !matches!(
        model.types[index].kind,
        TypeKind::Object | TypeKind::Interface
      ) {
        continue;
      }
      // Nothing below has anything to say about a type that implements nothing, and every
      // introspection type is one — so the owner name is rendered after the question is asked
      // rather than before it.
      if model.types[index].implements.is_empty() {
        continue;
      }
      let owner = model.text(model.types[index].name.sym).to_owned();
      let declared: &[Located] = &model.types[index].implements;
      // Built once per implementing type and read by every interface it declares, which is the
      // whole of the repair: the loop below is the one that was here, in the order it was in.
      let positions = Positions::over(&model.types[index].fields, symbols, &mut of_sym);
      if declared_here.len() < model.types.len() {
        declared_here.resize(model.types.len(), NOT_DECLARED);
        reached.resize(model.types.len(), false);
      }
      // Every entry, duplicates included: this pass is what the ordinary `DECLARED` read answers
      // from, and it runs to completion before any slot is promoted to `ROOTED` below.
      for entry in declared {
        if let Some(at) = model.type_index(entry.sym) {
          declared_here[at] = DECLARED;
        }
      }

      for entry in declared {
        let Some(interface) = model.type_index(entry.sym) else {
          continue;
        };
        if model.types[interface].kind != TypeKind::Interface {
          continue;
        }

        // ONE PASS PER DISTINCT RESOLVED INTERFACE, and it is the same root for both rules below.
        //
        // `type T implements I & I & … & I` resolves every occurrence to the same interface, and
        // both rules then ask the same question of the same two lists: the enumeration re-reads
        // `I`'s closure, and field coverage re-reads `I`'s whole field list. The second is
        // `Θ(entries × fields)` with a ceiling on neither factor — one interface of `M` covered
        // fields declared `M` times is 20.1 ms at `M` = 2 048 and 1.211 s at 16 384, 4× per
        // doubling, and the same shape MISSING its fields was 4 196 351 diagnostics and 711 MB out
        // of 33 KiB of SDL at `M` = 2 048. Both halves of that are still this guard's:
        // `MAX_INTERFACE_IMPLEMENTATION_MISMATCHES` now bounds the list, so the second figure
        // would be the ceiling and not 4 196 351 — but it bounds a list and not a SCAN, and the
        // first figure is a document that earns no diagnostic at all, which no ceiling on
        // diagnostics can see.
        //
        // A DUPLICATE ENTRY IS ITSELF A REFUSAL, which is what makes a second pass a repetition
        // rather than a reason. [`SchemaBuilder::validate_implements`] runs earlier in the same
        // [`SchemaBuilder::validate`] and raises
        // [`SchemaErrorKind::DuplicateImplementsInterface`] at EVERY repeated position, carrying
        // that position's own span and the first occurrence's as its related one — so a document
        // that reaches this loop with a duplicate is already refused, and every span a second
        // occurrence could name here is one the error list already names. Five of the six rules
        // below blame the implementor's own field or argument, so a second occurrence's report is
        // equal to the first's byte for byte; the sixth,
        // [`SchemaErrorKind::MissingInterfaceField`], blames the `entry`, and that span is
        // exactly its duplicate diagnostic's. Reporting once, at the first entry, therefore
        // removes repetitions and no reason. Checked over 200 000 random documents: no verdict
        // moves, no `is_exhaustive` moves, the 29 230 accepted schemas' fingerprints are
        // identical, and the remaining list is a SUBSEQUENCE of the old one on every document —
        // so nothing is added and nothing reorders. 649 352 diagnostics go, 589 007 of them
        // byte-identical copies of one still in the list and 60 345 of them
        // `MissingInterfaceField` at a span some `DuplicateImplementsInterface` still names, with
        // that diagnostic's own related span carrying the surviving copy. Nothing else.
        //
        // PROMOTED HERE AND NOT INSIDE THE ENUMERATION, so that this is the same dedup on both
        // sides of [`MAX_MISSING_TRANSITIVE_INTERFACES`]. A mark set under `!truncated` would
        // make which entries are read depend on where the ceiling fell, and a document that
        // truncated would then report its later duplicates again.
        if declared_here[interface] == ROOTED {
          continue;
        }
        declared_here[interface] = ROOTED;

        // Transitivity: every interface reachable from a declared one must also be declared here.
        //
        // # The enumeration is HERE, and it is charged to what it reports
        //
        // The requirement is transitive and the diagnostic set is therefore the transitive one —
        // `SchemaErrors`'s own header is the sentence that says so, and a one-hop reading makes it
        // false: `D <- C <- B <- A`, each declaring only its parent, owes `B -> D`, `A -> C` AND
        // `A -> D`, and a reading that names the first two sends the author round again for the
        // third. What is NOT here any more is a *stored* transitive closure computed in front of
        // this rule for every type in the document, which is what
        // [`SchemaBuilder::compute_closures`]'s header carries: on the accepted population that
        // walk re-derived a list §3.7.1 obliges the document to have already written — `Θ(N³)`,
        // and 8.071 s of build at `N` = 2 000 against 1.190 s, to produce a list identical to the
        // declared one — and on the refused population it retained `Θ(N²)` `u32`s before any
        // diagnostic was raised.
        //
        // So the ancestors are enumerated where the answer is consumed, out of the resolved list
        // rather than out of a second copy of it, and only for a pair the document actually got
        // wrong: `frontier` is pushed exactly once per diagnostic named, so a type whose declared
        // interfaces are transitively closed — which is every type of every document this rule
        // lets through — walks its own declared list and stops. That is the one-hop loop's trip
        // count, and it is why the accepted population pays nothing for this being exhaustive.
        //
        // # The ceiling, and why the rule needs one that no reading of it removes
        //
        // The pairs are quadratic in the schema by construction. `interface Hub implements J0 & …
        // & J{K-1}` beside `K` interfaces declaring only `Hub` is `Θ(K)` of SDL in which every
        // `T{i}` is missing every `J{j}`, and every one of those pairs is ONE HOP — 147 KiB and
        // 4 000 000 of them at `K` = 2 000, reachable by no walk at all. The chain is the same
        // shape reached transitively. [`MAX_MISSING_TRANSITIVE_INTERFACES`] is where the list
        // stops, [`SchemaErrors::is_exhaustive`] is how a caller is told, and the enumeration
        // stops with it so a truncated build pays for the list it delivered and not for the one it
        // did not.
        //
        // # What the ceiling rests on, which is the frontier's two push sites and not a count
        //
        // The ceiling counts diagnostics and the cost is scans, so the two are only tied together
        // by an invariant over where the frontier is pushed. It has exactly two push sites and
        // each is charged to something the document wrote:
        //
        // * the ROOT push, once per DISTINCT declared entry — the `ROOTED` mark set just above
        //   this block is what makes it once, and it is charged to a resolved `implements`
        //   reference;
        // * the TRANSITIVE push, immediately below `named += 1` and reachable only through the
        //   `reached` mark, so it is charged to a diagnostic and stops with the ceiling.
        //
        // Both marks are set BEFORE the push and cleared only when the implementor is done, and a
        // `ROOTED` slot is `DECLARED`, so the transitive site can never re-push a root. Therefore
        // no type is expanded twice for one implementor, and this implementor's whole enumeration
        // reads at most `Σ over the schema |closure|` — the document's own resolved
        // `implements` references — however its declarations are spelled.
        //
        // "One node expanded per diagnostic named" is the weaker claim that was here, and
        // DUPLICATE ENTRIES are what made it false. `type Query implements Hub & … & Hub` with a
        // `Hub` declaring 16 384 interfaces resolves every occurrence to the same root: the first
        // names 16 384 pairs and marks every one of them `reached`, and each of the other 16 383
        // re-reads the whole closure and names NOTHING — 268 million iterations under 1 MiB of
        // SDL, with no 16 385th missing pair to trip `truncated`, so the ceiling never fired.
        // `reached` suppressed the diagnostic body and not the scan. Widening the duplicate count
        // alone bought 16 384 iterations per six bytes: 738 ms at 976 KiB, 1.489 s at 1.33 MiB,
        // linear in the duplicates and unbounded above. It is `ROOTED` that charges that shape,
        // and the two-push-site invariant is what says the next shape of it cannot exist.
        //
        // The identity is a BOUND rather than an equality, and the bound is the rule's own: a
        // root's scan is one `(T, I, J)` triple per entry, which is exactly what draft §3.7.1
        // obliges this rule to check, and the header's census prices it. What the ceiling stops is
        // the other site.
        //
        // # What the exhaustive set is checked against
        //
        // Exhaustively over every implements-graph on four types under every interface/object
        // labelling, 1 048 576 documents, and over 600 000 random graphs on five to seven: the
        // accept/refuse verdict never moves, and the set of `(owner, subject)` pairs is exactly
        // the stored-closure rule's. al8n/smear#202's second follow-up, and its own.
        //
        // `needed == index` is `T implements I` where `I implements T`, which is a cycle and not a
        // missing declaration; [`SchemaBuilder::compute_closures`] reports it, for the reason its
        // own comment gives about which loop that question may be asked in.
        //
        // Read off the mark rather than by rescanning `declared`. The scan was
        // `Θ(Σ closure × declared)` with a ceiling on neither factor, and it answered on the first
        // entry only when the missing one happened to be written first: `interface J{i} implements
        // I` for `K` values of `i`, and `type T implements J0 & … & J{K-1} & I`, is `Θ(K)` of SDL
        // and `Θ(K²)` here — 1.71 in the exponent over 1 k–16 k, 1.87 over the top step and
        // **187.3 ms** at `K` = 16 000, on a schema `Schema::build` **accepts**. Writing `I` first
        // instead hides the whole product, which is why the fixture writes it last.
        if !truncated {
          frontier.push(interface as u32);
          while let Some(current) = frontier.pop() {
            // `closure` and not `implements`: [`SchemaBuilder::compute_closures`] has already
            // resolved this list to type indices, deduplicated it and sorted it, so the step is a
            // `u32` compare rather than a symbol lookup per edge. Reading `implements` here
            // instead costs the accepted transitively complete chain 3.6x — 4.66 s against 1.28 s
            // at `N` = 2 000 — because that population's whole cost IS this loop's trip count.
            for &needed in &model.types[current as usize].closure {
              let needed = needed as usize;
              if needed == index || reached[needed] {
                continue;
              }
              reached[needed] = true;
              trail.push(needed as u32);
              if declared_here[needed] == NOT_DECLARED {
                if named == MAX_MISSING_TRANSITIVE_INTERFACES {
                  truncated = true;
                  frontier.clear();
                  break;
                }
                named += 1;
                let subject = model.text(model.types[needed].name.sym).to_owned();
                push_owned(
                  errors,
                  SchemaErrorKind::MissingTransitiveInterface,
                  &subject,
                  owner.clone(),
                  *entry,
                );
                // Expanded, because what a required interface requires is required here too —
                // and expanded ONLY here, which is what keeps the accepted population's cost the
                // one-hop loop's. A `needed` this type DOES declare is an `entry` of its own and
                // the loop above expands it there; a declared entry that is not an interface is
                // skipped there, and its ancestors were never this rule's either.
                frontier.push(needed as u32);
              }
            }
            if truncated {
              break;
            }
          }
        }

        // Field coverage, covariance, and argument invariance.
        //
        // THE NAMES ARE RENDERED ON THE DIAGNOSTIC PATH AND NOT IN FRONT OF IT. `field_name` and
        // the interface argument's name were owned copies taken once per pair this loop LOOKS at,
        // and every rule below reads one only to report — so a document that covers its interface
        // correctly, which is every document this rule lets through, allocated and dropped one
        // `String` per (declared entry, interface field) pair and one more per argument of each.
        // `UnexpectedRequiredArgument` below already rendered inside its `if` and is the shape the
        // rest now have. Same diagnostics, same spans; `Interner::text` is a slice of the arena and
        // the copy only ever existed to be handed to a `push`. Measured on one interface of 8 192
        // covered fields declared 8 192 times — the shape a duplicate entry makes quadratic —
        // 406.91 MB of allocation and 2.023 s before, 4.25 MB and 0.299 s after; and on the same
        // schema written once, 4.584 MB and 4.71 ms against 4.535 MB and 4.58 ms, the difference
        // being exactly the 8 192 names.
        //
        // THE TRIP COUNT IS THE `ROOTED` GUARD'S, above. This loop reads `I`'s whole field list,
        // and it used to read it once per occurrence of `I` in the declared list — `Θ(entries ×
        // fields)`, on a document already refused for the duplicate itself. What made that a
        // decision rather than a patch is that a duplicate entry has a span of its own and
        // [`SchemaErrorKind::MissingInterfaceField`] blames it; the guard's own comment carries
        // why that span is one the error list already names, and therefore why reporting once, at
        // the first entry, is the same information.
        // THE CEILING IS THE PASS'S, AND IT IS THIS RULE'S OWN RATHER THAN A SHARE OF THE
        // TRANSITIVITY LIST'S. `MAX_INTERFACE_IMPLEMENTATION_MISMATCHES` is where the six rules
        // below stop; its header carries the shape that makes them quadratic in a linear document,
        // why all six push sites are charged and not only the two that fire on an absence, and why
        // one budget shared with `MAX_MISSING_TRANSITIVE_INTERFACES` would let a document report
        // none of its missing fields at all.
        //
        // THE CHARGE IS BEFORE THE PUSH AND THE REFUSAL LEAVES THE LOOP, so the count is exactly
        // the ceiling rather than the ceiling plus one field pair's arguments, and a build that
        // trips it pays for the list it delivered and not for the one it did not. Skipping the
        // push and carrying on would leave the whole `Θ(implementors × declared × fields)` scan in
        // front of a list that stopped growing.
        if !mismatches_truncated {
          let interface_fields: &[RawField] = &model.types[interface].fields;
          'fields: for interface_field in interface_fields {
            let Some(position) = positions.of(interface_field.name.sym) else {
              if !charge(&mut mismatches, &mut mismatches_truncated) {
                break 'fields;
              }
              push_owned(
                errors,
                SchemaErrorKind::MissingInterfaceField,
                model.text(interface_field.name.sym),
                owner.clone(),
                *entry,
              );
              continue;
            };
            let own: &RawField = &model.types[index].fields[position];

            if !model.is_valid_implementation_type(own.ty.packed, interface_field.ty.packed) {
              if !charge(&mut mismatches, &mut mismatches_truncated) {
                break 'fields;
              }
              let path = owner_path(&[&owner, model.text(interface_field.name.sym)]);
              let expected = model.render_type(interface_field.ty.packed);
              push_owned(
                errors,
                SchemaErrorKind::InvalidInterfaceFieldType,
                &expected,
                path,
                own.name,
              );
            }

            // `IsValidImplementation` 2.6: "if `field` is deprecated then `implementedField` must
            // also be deprecated". The span is the implementing field, which is where the edit goes;
            // `related` points at the interface field, which is the other half of the obligation.
            if own.deprecated && !interface_field.deprecated {
              if !charge(&mut mismatches, &mut mismatches_truncated) {
                break 'fields;
              }
              push_related(
                errors,
                model.built_in_document,
                SchemaErrorKind::InterfaceFieldNotDeprecated,
                model.text(interface_field.name.sym),
                Some(owner.clone()),
                own.name,
                interface_field.name,
              );
            }

            // Draft `IsValidImplementation` 2.4 and 2.5 read both argument lists, and each loop
            // scans the other list once per entry — `Θ(own × interface)`, which is the third
            // consumer review found walking a list a ceiling had already refused. Both sides are
            // asked, and it has to be both: a refused list is not an empty one, so pairing a
            // refused side against a live one would report every argument of the live side as
            // missing from a list nobody may look at. That is exactly the diagnostic truncating an
            // over-limit list would have invented, reached from the other direction.
            let (Args::Bounded(interface_args), Args::Bounded(own_args)) =
              (interface_field.args.read(), own.args.read())
            else {
              continue;
            };

            for interface_arg in interface_args {
              match own_args
                .iter()
                .find(|a| a.name.sym == interface_arg.name.sym)
              {
                None => {
                  if !charge(&mut mismatches, &mut mismatches_truncated) {
                    break 'fields;
                  }
                  let path = owner_path(&[&owner, model.text(interface_field.name.sym)]);
                  push_owned(
                    errors,
                    SchemaErrorKind::MissingInterfaceFieldArgument,
                    model.text(interface_arg.name.sym),
                    path,
                    own.name,
                  );
                }
                Some(own_arg) => {
                  if own_arg.ty.packed != interface_arg.ty.packed {
                    if !charge(&mut mismatches, &mut mismatches_truncated) {
                      break 'fields;
                    }
                    let path = owner_path(&[
                      &owner,
                      model.text(interface_field.name.sym),
                      model.text(interface_arg.name.sym),
                    ]);
                    let expected = model.render_type(interface_arg.ty.packed);
                    push_owned(
                      errors,
                      SchemaErrorKind::InvalidInterfaceFieldArgumentType,
                      &expected,
                      path,
                      own_arg.name,
                    );
                  }
                }
              }
            }

            for own_arg in own_args {
              let declared_by_interface = interface_args
                .iter()
                .any(|a| a.name.sym == own_arg.name.sym);
              if declared_by_interface {
                continue;
              }
              if own_arg.ty.packed.is_non_null() && !own_arg.default.is_present() {
                if !charge(&mut mismatches, &mut mismatches_truncated) {
                  break 'fields;
                }
                let path = owner_path(&[&owner, model.text(interface_field.name.sym)]);
                push_owned(
                  errors,
                  SchemaErrorKind::UnexpectedRequiredArgument,
                  model.text(own_arg.name.sym),
                  path,
                  own_arg.name,
                );
              }
            }
          }
        }
      }

      // Exactly the slots this declaration wrote, which is `O(declared)` and not `O(types)` — the
      // same accounting [`Positions::drop`] does one line above, for the same table. A `ROOTED`
      // slot is one of them: it was promoted from a `DECLARED` this list wrote, so clearing by
      // `declared` clears both states and the next implementor sees `NOT_DECLARED` everywhere.
      for entry in declared {
        if let Some(at) = model.type_index(entry.sym) {
          declared_here[at] = NOT_DECLARED;
        }
      }
      // And exactly the slots the enumeration wrote, which is what makes one table serve every
      // implementing type in the schema.
      for &at in &trail {
        reached[at as usize] = false;
      }
      trail.clear();
    }
    self.truncated |= truncated | mismatches_truncated;
  }

  /// Draft §3.10: "InputObjectHasUnbreakableCycle(inputObject) must be false."
  ///
  /// # The draft's algorithm, as a least fixed point
  ///
  /// `InputObjectHasUnbreakableCycle` walks an input object's fields with the objects on the
  /// current path in `visited`, answers `true` on reaching one of them again, and has two arms:
  ///
  /// - "If inputObject is a OneOf Input Object", it is unbreakable when every one of its fields
  ///   is. Exactly one field is given, so one field that can be given a finite value breaks it.
  /// - "Otherwise", it is unbreakable when any of its non-null fields is, because a non-null field
  ///   cannot be left out.
  ///
  /// `InputFieldTypeHasUnbreakableCycle` decides a field: a list never is, since it may be empty;
  /// a non-null type is decided by the type it wraps; a scalar or an enum never is; an input
  /// object is the question again.
  ///
  /// Transcribed as written, the walk explores what it reaches once per path that reaches it, so
  /// a chain of `N` input objects, each naming the next in two non-null fields, is `2^N` paths.
  /// What it answers is the complement of a least fixed point, which is what this computes
  /// instead. An input object is *finite* — some finite value satisfies it — when it is a OneOf
  /// with a field that is a list, a scalar, an enum or a finite input object, or when it is an
  /// ordinary input object whose every non-null singular field names a finite input object; and
  /// nothing else is. The objects those two rules never reach are exactly the ones the draft's
  /// walk leads back into `visited` by every way out. [`finite_input_objects`] propagates the
  /// rules over the links in reverse, so the pass is linear in the fields the document declares
  /// and holds no frame per level; `a_deep_one_of_cycle_does_not_recurse` is the guard.
  ///
  /// # One diagnostic per cycle, and which kind
  ///
  /// The draft refuses every input object it answers `true` for, the objects that merely reach an
  /// unbreakable cycle as well as the ones on it. What is reported is the cycle. The walk below
  /// follows, among the objects that are not finite, the links that keep each one so, and reports
  /// the field that closes a cycle, once per owning type, as the walk before it did. A cycle whose
  /// every link is non-null is [`SchemaErrorKind::CircularNonNullInputField`], the rule this pass
  /// was before OneOf input objects. A cycle with a nullable link is held closed only by a OneOf
  /// none of whose fields can be given a finite value, and is
  /// [`SchemaErrorKind::CircularOneOfInputField`], because the other kind's "no nullable or list
  /// link" is not true of it.
  ///
  /// Every object that is not finite links to another that is not, except a OneOf with no fields
  /// at all, which the draft's "for each field" answers `true` for and which `EmptyInputFields`
  /// has already refused. So unless such a OneOf is all that keeps them from being finite, the
  /// objects that are not finite hold a cycle, and the walk reports one.
  ///
  /// [`finite_input_objects`]: SchemaBuilder::finite_input_objects
  fn validate_input_object_cycles(&mut self) {
    let Some(finite) = self.finite_input_objects() else {
      return;
    };
    let count = self.types.len();
    if (0..count).all(|index| self.types[index].kind != TypeKind::InputObject || finite[index]) {
      return;
    }

    // 0 = unvisited, 1 = on the current path, 2 = settled.
    let mut colour = vec![0u8; count];
    let mut reported = vec![false; count];
    // Where on the path an object sits while it is on it.
    let mut depth = vec![0u32; count];
    // Explicit stack: (type, next field to examine, nullable links on the path down to it).
    let mut stack: Vec<(usize, usize, u32)> = Vec::new();

    for start in 0..count {
      if self.types[start].kind != TypeKind::InputObject || finite[start] || colour[start] != 0 {
        continue;
      }
      colour[start] = 1;
      depth[start] = 0;
      stack.push((start, 0, 0));
      while let Some((current, cursor, nullable)) = stack.pop() {
        if cursor >= self.types[current].input_fields.len() {
          colour[current] = 2;
          continue;
        }
        stack.push((current, cursor + 1, nullable));
        let field = &self.types[current].input_fields[cursor];
        let at = field.name;
        let Some(InputLink {
          target,
          nullable: link_is_nullable,
        }) = self.input_link(current, field.ty.packed)
        else {
          continue;
        };
        if finite[target] {
          continue;
        }
        let through = nullable + u32::from(link_is_nullable);
        match colour[target] {
          0 => {
            colour[target] = 1;
            depth[target] = stack.len() as u32;
            stack.push((target, 0, through));
          }
          1 if !reported[current] => {
            reported[current] = true;
            // The cycle is the path from `target` down to here, then this link back up to it, so
            // its nullable links are the ones counted since `target`, and this one.
            let kind = if through == stack[depth[target] as usize].2 {
              SchemaErrorKind::CircularNonNullInputField
            } else {
              SchemaErrorKind::CircularOneOfInputField
            };
            let owner = self.text(self.types[current].name.sym).to_owned();
            let name = self.text(at.sym).to_owned();
            self.push_owned(kind, &name, owner, at);
          }
          _ => {}
        }
      }
    }
  }

  /// Which input objects some finite value satisfies: the least fixed point
  /// [`validate_input_object_cycles`](SchemaBuilder::validate_input_object_cycles) describes, so
  /// an input object is `false` here exactly when the draft's `InputObjectHasUnbreakableCycle` is
  /// true of it. Every other kind of type is `false` and means nothing.
  ///
  /// `None` when the schema has no input object, which is most builds, so that they allocate
  /// nothing here.
  fn finite_input_objects(&self) -> Option<Vec<bool>> {
    let objects = self
      .types
      .iter()
      .filter(|ty| ty.kind == TypeKind::InputObject)
      .count();
    if objects == 0 {
      return None;
    }
    let count = self.types.len();
    let mut finite = vec![false; count];
    // Per ordinary input object, how many of its links still name an object not known to be
    // finite. A OneOf needs only one of its links, so its count is never read.
    let mut waiting = vec![0usize; count];
    // The links grouped by target: the owners of the links into `t` are
    // `owners[start[t]..start[t + 1]]`. `usize` rather than `u32` because links summed across all
    // input objects can exceed `u32::MAX` before `flatten` refuses the `inputs` table.
    let mut start = vec![0usize; count + 1];
    // Each object is pushed once, as it is found finite.
    let mut ready: Vec<usize> = Vec::with_capacity(objects);

    for owner in 0..count {
      if self.types[owner].kind != TypeKind::InputObject {
        continue;
      }
      let mut leaves = false;
      for field in &self.types[owner].input_fields {
        match self.input_link(owner, field.ty.packed) {
          Some(InputLink { target, .. }) => {
            start[target + 1] += 1;
            waiting[owner] += 1;
          }
          None => leaves = true,
        }
      }
      let satisfied = if self.types[owner].one_of {
        leaves
      } else {
        waiting[owner] == 0
      };
      if satisfied {
        finite[owner] = true;
        ready.push(owner);
      }
    }
    for target in 0..count {
      start[target + 1] += start[target];
    }
    let mut owners = vec![0u32; start[count]];
    let mut next = start.clone();
    for owner in 0..count {
      if self.types[owner].kind != TypeKind::InputObject {
        continue;
      }
      for field in &self.types[owner].input_fields {
        if let Some(InputLink { target, .. }) = self.input_link(owner, field.ty.packed) {
          owners[next[target]] = owner as u32;
          next[target] += 1;
        }
      }
    }

    while let Some(target) = ready.pop() {
      for &owner in &owners[start[target]..start[target + 1]] {
        let owner = owner as usize;
        if finite[owner] {
          continue;
        }
        if !self.types[owner].one_of {
          waiting[owner] -= 1;
          if waiting[owner] != 0 {
            continue;
          }
        }
        finite[owner] = true;
        ready.push(owner);
      }
    }
    Some(finite)
  }

  /// The input object one field of `owner` ties it to under `InputObjectHasUnbreakableCycle`, and
  /// whether the field is nullable.
  ///
  /// `None` for a field that never holds a cycle closed: a list, which may be empty; a scalar or an
  /// enum; a nullable field of an ordinary input object, which may be left out; and a type that
  /// did not resolve or is not an input type, which another rule has already refused. A nullable
  /// field of a OneOf is still a link, because the one field a OneOf is given may not be `null`.
  fn input_link(&self, owner: usize, packed: PackedType) -> Option<InputLink> {
    let nullable = !packed.is_non_null();
    if nullable && !self.types[owner].one_of {
      return None;
    }
    if packed.nullable().depth() != 0 {
      return None;
    }
    let base = packed.base_id();
    if base == UNRESOLVED {
      return None;
    }
    let base = base.get() as usize;
    (self.types[base].kind == TypeKind::InputObject).then_some(InputLink {
      target: base,
      nullable,
    })
  }

  /// Draft §3.10.1(4): `InputObjectDefaultValueHasCycle(inputObject)` must be false.
  ///
  /// # What the rule is actually about
  ///
  /// Not the type graph — [`SchemaBuilder::validate_input_object_cycles`] owns that, and
  /// `input A { b: B = {} } input B { a: A = {} }` passes it, because every link is nullable. It is
  /// the *defaults*: coercing `{}` for an `A` has to supply `A.b`, whose default is `{}`, whose
  /// coercion has to supply `B.a`, whose default is `{}`… A service that tried to materialise the
  /// value would not stop.
  ///
  /// # The draft's two mutually recursive functions, as one iterative walk
  ///
  /// `InputObjectDefaultValueHasCycle(object, value, visited)` asks each field of `object` about
  /// `value`; `InputFieldDefaultValueHasCycle(field, value, visited)` descends either into the
  /// entry `value` supplies for that field — leaving `visited` alone, because the caller wrote
  /// that literal out — or, when it supplies none, into the field's *own* default, adding the
  /// field to `visited` first and returning true if it was already there.
  ///
  /// Only the second kind of descent grows `visited`, so the walk's depth is bounded by the number
  /// of defaulted fields in the document — which is bounded by nothing but the document. That is
  /// the same reason [`SchemaBuilder::validate_directive_cycles`] and the type-graph walk are
  /// iterative, and `a_deep_input_chain_does_not_recurse` is the standing guard: a recursive
  /// implementation would put an SDL's input-object chain on the call stack. Recursion over a
  /// *literal* is still fine — [`SchemaBuilder::const_value`] argues why — so unwrapping the list
  /// nesting in `value` is the one recursive step, in [`map_nodes`].
  ///
  /// # One diagnostic per cycle
  ///
  /// Every input object on the path when a cycle is found is marked, and a marked object is not
  /// walked again from the top. Without that, `A → B → A` reports twice, once from each end. The
  /// cost is the same one [`SchemaBuilder::validate_input_object_cycles`] pays for its colouring:
  /// a second, independent cycle through an already-implicated object waits for the next build.
  ///
  /// # Settling, and what "explored" has to mean for it to be sound
  ///
  /// A frame retires only when its whole sub-exploration finished, and nothing prunes that
  /// exploration except the cycle test itself — which does not prune, it `break`s the entire walk.
  /// So a retired frame's object has had every path below it followed to the end with no repeat,
  /// and starting a fresh walk there would re-derive that at the cost of the whole subtree over
  /// again. Without the skip a chain of `N` defaulted input objects costs `O(N²)`:
  /// `a_deep_defaulted_input_chain_does_not_recurse` is twenty thousand links long and takes
  /// **41.5 s** with it removed against **under one second** with it — measured, not estimated. It
  /// is the standing guard on this and on the iterative shape both.
  ///
  /// **What that argument leaves out is *which* paths "every path below it" is.** A frame reached
  /// through a caller's *supplied* literal descends into that literal, and the draft is explicit
  /// that the field's own default is then never consulted — so such a frame explores a different
  /// question from `InputObjectDefaultValueHasCycle(object, {})`, and finishing it establishes
  /// nothing about the empty-map one. Settling from it made **declaration order decide the
  /// verdict**: with `input Outer { b: Bad = { loop: null } }` read before `input Bad { loop: Bad =
  /// {} }`, `Outer`'s walk marked `Bad` settled through the supplied `{ loop: null }`, the
  /// canonical start at `Bad` was then skipped, and `SchemaBuilder::finish` **accepted a schema
  /// carrying the default cycle this rule exists to refuse**. The same two definitions in the other
  /// order were refused. `input_object_default_cycle_verdict_is_declaration_order_independent` is
  /// the guard.
  ///
  /// **So what settles is a FIELD, not an object.** A frame pushed to follow one field's own
  /// default settles that field when it retires, and a frame reached through a caller's supplied
  /// literal settles nothing, because the literal it read was not the field's own. Written that
  /// way the rule is the three-colour walk over the *field* graph that
  /// [`SchemaBuilder::validate_input_object_cycles`] runs over the type graph — `Unsettled`,
  /// `Descending`, `Settled` — and the two questions this header has to answer are the two that
  /// colouring already answers.
  ///
  /// *Does a settled field stay settled?* When a field settles, every field reachable from it is
  /// already settled: each edge out of its default led to a field that was settled, or to one that
  /// was unsettled and was then followed to the end, or to one that was `Descending` — and that
  /// last is the cycle, which `break`s the walk so that nothing under it settles at all. A settled
  /// field is therefore never `Descending` again, so skipping it can neither hide a cycle nor
  /// change which cycle is found first: the entries it would have contributed explore a region
  /// that is settled all the way down. The paragraph above is what makes this true one field at a
  /// time — settling is written at exactly ONE place, the retire step of a frame carrying the
  /// field whose own default it descended into, and `break` does not reach that step.
  ///
  /// *When is an OBJECT settled, then?* When every coverable field of it is — derived rather than
  /// flagged, as the length of the run of its coverable fields that have not settled yet. There is
  /// no second notion to disagree with the first: the start loop skips a start whose run is empty,
  /// and a descent asks the fields the run still holds. That is why `N` input objects defaulting to
  /// `{}` of one wide type cost `O(N)` rather than a fresh `Θ(width)` work list each — and it says
  /// strictly more than the per-object flag could, because the fields may settle in different
  /// frames.
  ///
  /// # What settling per OBJECT cost, on a document `Schema::build` accepts
  ///
  /// The flag sat on the object and was written only by a frame whose work list **covered** the
  /// canonical exploration: every coverable field of that object asked with nothing supplied, in
  /// that one frame. `M` sibling literals each supplying one of a `D`-wide object's fields make
  /// **every** frame fall short of that, so the object never settled and each of the `M` descents
  /// built and walked the `D` fields it did not supply:
  ///
  /// ```graphql
  /// input Outer { w: [Wide] = [{f: {g0: null}} … ×M] }
  /// input Wide  { f: Leaf }
  /// input Leaf  { g0: G = {} … gD: G = {} }
  /// ```
  ///
  /// `Θ(M + D)` of SDL, `Θ(M × D)` of walk, `finish` returns `Ok`, and no ceiling and no refusal
  /// path is in front of either factor. Per field, the first descent settles `g1 … gD` and every
  /// later one asks only `g0` — the field its sibling supplied, which is the one thing that
  /// descent could still learn about. Medians of nine interleaved rounds, release, Apple M1 Max:
  /// **313 ms → 28 ms** at `M = 64_000, D = 128`; **709 ms → 56 ms** at twice the siblings;
  /// **635 ms → 27 ms** at twice the width — flat in `D`, which is the product being gone rather
  /// than smaller. Allocation events, which are what the work lists are, read 8 832 830 → 256 837
  /// on the first of those. The **peak** does not move, and could not: al8n/smear#198 had already
  /// taken the live work list to `M + D` entries and only one level's list is live at a time, so
  /// this is a repair to the walk and not to its footprint. al8n/smear#200.
  ///
  /// `a_wide_input_object_costs_its_width_once_however_many_siblings_descend_into_it` is the guard,
  /// and it reads the interaction rather than either slope — widening the target must cost the same
  /// at `M` siblings as at `2M` — because both slopes are honest on their own.
  ///
  /// # The same width, once per NESTED visit — and why "once" needed a second sentence
  ///
  /// Settling per field fixes what a *repeat* descent costs. It says nothing about what a descent
  /// holds while it is still open, and a frame that appends its omitted fields at descent time
  /// holds the width from the moment it is pushed — before any of those fields can have settled.
  /// A **supplied** entry is processed first and can re-enter the same object, so the omissions
  /// of every frame above are still unwalked when the next one is built:
  ///
  /// ```graphql
  /// input Outer { w: Wide = {c0: {}} }
  /// input Wide  { c0: A0 = null … cM: AM = null   g0: G = {} … gD: G = {} }
  /// input Ai    { w: Wide = {c{i+1}: {}} }
  /// ```
  ///
  /// A legitimate own-default chain of `M` distinct fields, every default shallow, every one of
  /// them acyclic — and `M` nested visits to `Wide` each carrying `Θ(M + D)` entries that nothing
  /// has settled. `Θ(M × (M + D))` of walk **and of live storage** out of `Θ(M + D)` of accepted
  /// SDL, which ends in an allocator abort rather than a diagnostic. Compaction cannot reach it:
  /// the entries are already copied into the ancestors' lists. Not a regression — `fcd7f5e` builds
  /// the same lists, within 0.03% on both counts — and the sibling guard is blind to it, because
  /// there the frame that carries the width has no supplied entry to re-enter through.
  ///
  /// **So a frame's live work is its supplied entries until its supplied branches have returned.**
  /// The omissions come after, out of the frame's own run cursor. At `M = 4000, D = 128`: peak
  /// **528.9 MB → 5.0 MB**, allocation events **618 233 → 58 112**; doubling the links takes the
  /// peak 1.99× where it took it 3.94×, and widening `Wide` costs 501 events at `2M` against 502
  /// at `M` — the same number, where it was 242 502 against 121 500. The sibling shape above is
  /// unmoved: 256 830 events against 256 837, because the supply runs share one buffer rather than
  /// allocating per frame. `a_reentrant_own_default_chain_pays_one_width_once_not_once_per_nested_visit`
  /// is the guard, and it reads the width interaction off the EVENT count — which counts calls, so
  /// the allocator's capacity ladder is not in it — and the slope in `M` off the peak.
  ///
  /// # The same width again, once per visit led by an OMISSION — and what closes the class
  ///
  /// Waiting behind a supplied branch was half of it. A frame waits behind its OMITTED branches
  /// too, and the omissions were still *a list*, built in one go the moment the supplied entries
  /// ran out. The first of them can re-enter the same object, and the rest of the list stays live
  /// while the child builds another:
  ///
  /// ```graphql
  /// input Wide { c0: A0 = {} … cM: AM = {}   g0: G = {} … gD: G = {} }
  /// input Ai   { w: Wide = {c0: null … ci: null} }
  /// ```
  ///
  /// `Wide` frame `i` is reached through `A{i-1}.w`'s own default, which supplies `c0 … c{i-1}`, so
  /// it omits `c{i} … cM` and every `g`, and asks `c{i}` first. `M` open frames, each retaining a
  /// `(M − i) + D` tail: `Θ(M × D + M²)` of walk and of live storage out of `Θ(M² + D)` of accepted
  /// SDL — and `D` is free to be far larger than `M`, so this is not bounded by the source at any
  /// exponent. Acyclic throughout: every `c` on the path is supplied one level down.
  ///
  /// **A lazier list would have fixed the peak and left the time.** A frame that resumes after its
  /// descendants settled its whole tail still has to step over that tail to find that out — the
  /// same `Θ(M × D)`, one reading across. So the list is gone entirely: an omission phase is a
  /// cursor into the object's run, `next_unsettled_at` steps over what has settled in amortised
  /// constant time, and the merge against the frame's retained supply span steps over what every
  /// node wrote. At `M = 1000, D = 1000`: allocation events **1 532 286 → 26 771**, peak
  /// **70.3 MB → 50.3 MB**, of which the 50 MB is the model and not the walk; widening `Wide` by
  /// 1992 fields costs the peak 1.995× as much at `2M` links as at `M` with the tail retained and
  /// **0.989×** without it. `an_omission_led_reentry_chain_pays_the_unrelated_tail_once` is the
  /// guard.
  ///
  /// **Which is what closes the class.** The width of an object is walked by the frames that ask
  /// its fields, once per field over the whole build, and copied by none.
  ///
  /// **How that rule is decided is not the rule.** Written out as "every declared field", it read
  /// the whole declaration once to clear its per-field marks and once again to answer —
  /// *whatever the descent was about to do*, the descent that pushes no work at all included. Its complement is the
  /// subset that decides it: `coverable` holds, per object, the fields that are not inert, so
  /// "every declared field was asked or is inert" is "every coverable field was asked", and an
  /// object with none of them has nothing that could be asked. That is what makes the no-map
  /// descent `O(1)` — a value unwrapping to no map node runs the draft's "for each field in
  /// `inputObject`" zero times, so it asks nothing, and a descent that asks nothing reads no
  /// width. The marks are stamped with the descent that wrote them rather than cleared for it, so
  /// the other width-proportional pass goes too. What al8n/smear#200 made of that run is the
  /// sections above: it is immutable, and where a reader of it should look next — past everything
  /// that has SETTLED — is [`next_unsettled_at`], not a rewrite of the run.
  ///
  /// # A frame's WORK is a second population, and narrowing it twice did not remove the product
  ///
  /// Two revisions tried. The first recognised a descent into a *single* empty map and built the
  /// work list over the whole declaration everywhere else. The second built it over `descendable`
  /// — `coverable` without the "carries a default" clause — and coalesced the empty map nodes,
  /// which between them made `[{} × M]` of a `D`-field object of nullable scalars cost one entry
  /// instead of `M × D`. Each was correct about the fixture in front of it, and each left the
  /// product standing one literal away, because **each narrowed a population that a literal
  /// writing something walks straight past**: `input Outer { w: [Wide] = [{f0: null} … ×M] }` in
  /// front of `input Wide { f0: Leaf = {} … fD: Leaf = {} }` over an acyclic `input Leaf { x: Int }`.
  ///
  /// No node is empty, so nothing coalesces; every one of `Wide`'s `D` fields names an input
  /// object and carries a default, so `descendable` and `coverable` are the whole declaration;
  /// and `f0` is supplied by every node, so `Wide` never settles. `Θ(M × D)` work entries on
  /// `O(M + D)` of SDL `finish` ACCEPTS, out of repeating one single-field map — and widening the
  /// predicate again would fix this fixture and leave the next one.
  ///
  /// So the loop is **inverted** rather than narrowed a third time. A frame's work is built from
  /// what the caller WROTE: one entry per map entry naming a descendable field — a total the
  /// document bounds, because every one of those entries was written once in the SDL — plus one
  /// entry per coverable field that some node left out, which is `Θ(coverable)` for the whole
  /// descent and not per node. A declared field is never visited once per map node, so there is
  /// no pair of nested loops left for a fixture to multiply, and that is a property a later
  /// reader checks by *looking at the loop* instead of by finding the literal that gets through
  /// it. The comment at the loop states it.
  ///
  /// The multiplicity goes with the nesting. `(field, None)` means "descend into this field's own
  /// default", which does not depend on WHICH node omitted it, so `M` omissions were `M` byte-
  /// identical entries and are now one — the argument the empty-node coalescing made, made where
  /// it belongs. The coalescing itself is gone: a node with no entries now contributes nothing to
  /// enumerate, so there is nothing left for a special case to skip.
  ///
  /// **What an ASK is did not change, and neither did how it is decided.** Asked-with-nothing-
  /// supplied is still exactly "some map node of this level omitted it". What changed is which
  /// side of that is counted. Scanning the declaration per node stamped the fields a node OMITTED;
  /// enumerating entries stamps the fields a node SUPPLIED, and a field is asked when the nodes
  /// that supplied it are short of the nodes there are. No node can supply a field twice — an
  /// entry repeated inside one node is one supply, which is what reading the *first* occurrence
  /// meant — so `supplied < maps.len()` and "some node omitted it" are the same statement, and a
  /// descent pushes the ask for every field of `target`'s run that satisfies it.
  ///
  /// Resolving a written name through [`DeclaredNames`] resolves it to the FIRST declaration
  /// carrying it, which is what [`SchemaBuilder::check_const_value`] does with the same literal.
  /// The direction that is gone gave every declaration of a repeated name the same written value;
  /// a type declaring one input field `D` times under `M` nodes is that product again, and such a
  /// type is a `DuplicateInputFieldName` refusal in every case, so no schema changes verdict over
  /// it.
  ///
  /// The population that stood in for the rule before this was **`N` input types with a valid
  /// `w: [Wide] = []` in front of a `D`-field `Wide` holding one defaulted input-object field**:
  /// each empty list produces no map, so it can settle nothing, and it repeated both `D`-wide
  /// passes. `Θ(N + D)` of accepted SDL, `Θ(N × D)` of build — 1.90 in the exponent over
  /// 16 k–128 k and **34.9 s** at 128 k, against 1.06 and **160 ms**. al8n/smear#198.
  ///
  /// # Over the split, and the factor here is not a count of fields
  ///
  /// Every literal this walk descends into belongs to a field it is *not* reporting on, and the
  /// shape that stood here bought its way past `&mut self` with `clone` three times over: the
  /// field's own default, the entry a map node supplies for a declared field, and the work entry
  /// again as it is consumed. Each is a deep copy of a [`RawValue`] tree, which the document
  /// alone bounds — the sentence [`SchemaBuilder::validate_interface_implementations`] was
  /// repaired under, and this is the rest of the set it covers.
  ///
  /// What multiplies it here is not a field count. A level's work list holds one entry per (map
  /// node, field) pair, so a literal unwrapping to `M` map nodes asks each of the target's fields
  /// `M` times and the copies are made per ask, not per field. `input Outer { o: [Mid] = [{} {}
  /// …] }` in front of a single `Mid.m` whose own default is one large literal is therefore
  /// `Θ(M × literal)`: one field, one default, on a document `Schema::build` **accepts**. Fitted
  /// at 1.99 in the exponent over 1k–64k and **29.6 s** at the top of that ladder, against 1.01
  /// and **5.6 ms** with the work list holding `&RawValue`. No ceiling stands in front of either
  /// factor, so no ceiling could have closed it.
  ///
  /// The walk therefore reads through [`Model`] and reports through the error list, borrowed
  /// apart. The frames, their order, the spans and the settling are the ones that were here;
  /// only the ownership moved. al8n/smear#198.
  fn validate_input_object_default_cycles(&mut self) {
    /// One level of `InputObjectDefaultValueHasCycle`: an input object, and the work its
    /// `defaultValue` produced.
    struct Frame<'a> {
      /// The field of the enclosing object whose *own* default this frame descended into — its
      /// dense id, and its position in that object's coverable run — if that is why the frame
      /// exists. Grey while the frame is open, and **settled** when it retires: which is the
      /// whole of the settling rule, and the only place a field becomes settled or leaves a run.
      /// A frame reached through a caller's supplied literal has nothing here, so it settles
      /// nothing.
      pushed: Option<(usize, usize)>,
      /// The entries the literal WROTE, `(field index in `object`, the value written)` — and
      /// ONLY those. One per map entry naming a field that can descend, which the document
      /// bounds because each was written once in the SDL.
      ///
      /// The other half of the draft's "for each field in inputObject" — the fields no node
      /// named — is not here and is not a list anywhere: `omitting` below hands them out one at
      /// a time, straight off the object's run. The header says what a list of them cost, twice.
      ///
      /// Borrowed out of the model rather than owned; the header says why.
      work: Vec<(usize, &'a RawValue)>,
      cursor: usize,
      /// The object whose fields this frame asks about, so a frame can name the field it blames.
      object: usize,
      /// Where in `supplied_here` this frame's run of fields that EVERY map node supplied lies,
      /// ascending — so `skip` can merge against it — and `skip`, how far that merge has got.
      ///
      /// Taken at descent time, out of the entry loop, because that is the only time the supply
      /// marks are this frame's: `supplied_in[id] >= since` reads "some node of this descent"
      /// only until a NESTED descent into the same object stamps a later node id over it, and a
      /// deferred read would then take the nested frame's supply for this one's and never ask a
      /// field with nothing supplied — leaving its own default unexplored and a cycle through it
      /// unfound. What is deferred is WHEN a field is asked, never the question of who supplied
      /// what.
      ///
      /// Bounded by the entries the literal wrote, not by the declaration: a field reaches the
      /// node count exactly once, at the node that completes it, so it is pushed there.
      ///
      /// A span rather than a `Vec` because these runs nest exactly as the frames do — a frame's
      /// run is written before its children exist and dropped when it retires — so one shared
      /// buffer holds all of them and a frame costs no allocation for having one. Which is not a
      /// micro-economy: a `Vec` here is one allocation per DESCENT, and the shapes the header
      /// describes are `M` descents.
      supplied_from: usize,
      supplied_len: usize,
      skip: usize,
      /// The next position in `object`'s coverable run this frame will consider — the whole of
      /// what it holds for the fields it has yet to ask about, three words instead of a list.
      ///
      /// `Some` from the moment the frame is pushed, because the written entries are handed out
      /// first regardless (`work` is read before this is). `None` means the frame asks no
      /// omissions at all: its run is exhausted, or it read no map node and so asks nothing.
      omitting: Option<usize>,
    }

    /// One question the draft's "for each field in inputObject" asks, and which of its two arms
    /// it is — the distinction the whole settling rule turns on, so it is a type rather than an
    /// `Option` whose `None` case a reader has to reconstruct.
    #[derive(Clone, Copy)]
    enum Ask<'a> {
      /// The caller's literal named this field, so the walk descends into that literal and the
      /// field's own default is never consulted. Nothing settles from this.
      Supplied(SuppliedField<'a>),
      /// No node of this level named it, so the walk descends into the field's OWN default —
      /// and its `position` is where the field sits in its object's coverable run, which is what
      /// the settling step needs to take it out of every later frame's way.
      Omitted(OmittedField),
    }

    /// A field the caller's literal named, and the literal it gave it: [`Ask::Supplied`]'s payload.
    #[derive(Clone, Copy)]
    struct SuppliedField<'a> {
      /// The field's position in its object's input fields.
      field: usize,
      /// The literal the caller wrote for it.
      literal: &'a RawValue,
    }

    /// A field no node of the level named: [`Ask::Omitted`]'s payload.
    #[derive(Clone, Copy)]
    struct OmittedField {
      /// The field's position in its object's input fields.
      field: usize,
      /// Where the field sits in its object's coverable run.
      position: usize,
    }

    /// What the walk knows about one input field's own `defaultValue`, which is the granularity
    /// the settling rule is stated at. See the header.
    #[derive(Clone, Copy, PartialEq, Eq)]
    enum Settling {
      /// Nothing yet, or a walk that stopped before it could say.
      Unsettled,
      /// A frame below is following this field's own default right now, so meeting it again is
      /// the cycle.
      Descending,
      /// A frame followed this field's own default to the end and met nothing it had pushed.
      Settled,
    }

    /// The first position of `coverable` at or after `position` whose field has not settled, in
    /// amortised constant time — a disjoint-set forest over run POSITIONS, read with path
    /// halving.
    ///
    /// Positions rather than fields because that is the question a frame asks: *where do I look
    /// next*, in declaration order, having settled nothing myself. A per-field mark answers "is
    /// this one settled" and leaves the walking to the caller, and the walking is the cost — a
    /// frame resuming after its descendants settled a whole tail would step over that tail one
    /// field at a time, once per frame, which is the product this replaces.
    ///
    /// The union is always `p → p + 1` and is performed once, where a field settles, so there is
    /// no rank to keep and no way for the structure to disagree with `settling`: one site writes
    /// both. `coverable` is one flat array over every object, so a find may run off the end of
    /// its own object's run into the next one's — harmless, because every caller clamps at its
    /// `coverable_base[object + 1]` and anything at or past that reads as "nothing left". The
    /// last slot is the terminal sentinel that stops the last object.
    fn next_unsettled_at(parent: &mut [usize], mut position: usize) -> usize {
      while parent[position] != position {
        parent[position] = parent[parent[position]];
        position = parent[position];
      }
      position
    }

    let SplitIndexed { model, state } = self.split_indexed();
    let errors = state.errors;
    let names = state.names;
    let count = model.types.len();
    // A dense id per input field, so path membership is a bit rather than a search.
    let mut field_base: Vec<usize> = vec![0; count + 1];
    for index in 0..count {
      field_base[index + 1] = field_base[index] + model.types[index].input_fields.len();
    }
    let total_fields = field_base[count];

    // The fields a frame has to have ASKED for its work to cover `(object, {})`, per object, as
    // one flat list with `coverable_base` addressing it — the shape `field_base` above already
    // uses. A field naming no input object, or carrying no default, returns immediately whichever
    // way it is asked, so it is inert and covering it is nothing to cover; every other declared
    // field is here, and an object is settled exactly when every one of these has settled.
    //
    // Derived once, in `Θ(input fields)`, so that a descent's two questions are answered over
    // this subset rather than over the whole declaration. What that replaces is the reason:
    // every descent cleared and resized a per-field mark to the target's full declared width and
    // then scanned every declaration, EVEN WHEN `map_nodes` produced no map at all and the frame it
    // pushed had no work in it. `N` input types with a valid `w: [Wide] = []` in front of a
    // `D`-field `Wide` is `Θ(N + D)` of SDL `Schema::build` ACCEPTS: an empty list unwraps to no
    // map, so it can settle nothing and repeats both `D`-wide passes `N` times. 1.90 in the
    // exponent over 16 k–128 k and 34.9 s at 128 k. al8n/smear#198.
    //
    // It is also what a descent's WORK is built over, on the side a literal does not write: a
    // coverable field no node supplied is asked, and asked with nothing supplied is the descent
    // into that field's own default. The side a literal *does* write is enumerated from the
    // literal, so no second subset of the declaration is derived for it — a field whose named
    // type is not an input object is turned away by an `O(1)` test on the entry that named it,
    // not by being kept out of a list built in advance.
    let mut coverable_base: Vec<usize> = vec![0; count + 1];
    let mut coverable: Vec<u32> = Vec::new();
    // Built once and never rewritten — which is the difference between this and the two shapes
    // the header describes: a frame reads the run, it does not own a copy of any part of it.
    for index in 0..count {
      for (at, field) in model.types[index].input_fields.iter().enumerate() {
        let base = field.ty.packed.base_id();
        if base != UNRESOLVED
          && model.types[base.get() as usize].kind == TypeKind::InputObject
          && field.default_value.is_some()
        {
          coverable.push(at as u32);
        }
      }
      coverable_base[index + 1] = coverable.len();
    }

    let mut implicated = vec![false; count];
    // Per input field: the walk's white, grey and black. `Settled` is what a completed descent
    // into that field's OWN default writes, and it is the only settled there is — an object is
    // settled when none of its coverable fields is left, which is what `live` below counts.
    let mut settling = vec![Settling::Unsettled; total_fields];
    // Where a frame looks next, as parent pointers over `coverable` POSITIONS: see
    // [`next_unsettled_at`]. `settling` says what is true of a field and this says where the
    // fields that are still worth asking about are, so that neither a start nor a resumed frame
    // walks over the ones that are not. One slot past the last position is the terminal sentinel.
    let mut next_unsettled: Vec<usize> = (0..=coverable.len()).collect();
    // Which input field each map node SUPPLIED, addressed by the same dense id `settling` uses.
    // `supplied_in` is the node that last wrote the field and `supplied_by` how many nodes of the
    // descent now running have, and the pair answers both questions one pass over the entries can
    // raise: an entry repeated inside one node is one supply, and a field every node wrote was
    // asked by none of them.
    //
    // STAMPED rather than cleared, for the reason the answer is read over `coverable` at all: that
    // subset may be empty while the declaration is wide, so a clear proportional to the
    // declaration would be a width-proportional pass in front of a descent that reads none of it.
    // Node stamps are global and strictly increasing, and a descent's nodes are the contiguous run
    // that begins where its map loop begins, so `supplied_in[id] >= since` is "this descent", with
    // no second counter to keep in step. `u64` because a stamp that wraps is a stamp that answers
    // for a node that did not write, and no walk can make 2^64 of them; zero is therefore never a
    // live stamp, which is what lets the whole array start there.
    let mut supplied_in: Vec<u64> = vec![0; total_fields];
    let mut supplied_by: Vec<usize> = vec![0; total_fields];
    let mut node: u64 = 0;
    // Every open frame's run of fields that every node of its level supplied, end to end. The
    // frames' runs nest, so one buffer serves them all and no frame allocates for its own; the
    // whole thing is bounded by the entries the document wrote. `Frame::omitting` says what a run
    // is for and why it cannot be recomputed later.
    let mut supplied_here: Vec<u32> = Vec::new();

    for start in 0..count {
      if model.types[start].kind != TypeKind::InputObject || implicated[start] {
        continue;
      }
      // The draft's top-level call: `defaultValue` is an empty map, so every field is asked, and
      // none of them is supplied a value. Asked with nothing supplied descends into the field's
      // own default, so the ones that do are exactly the coverable fields still unsettled, and the
      // rest — inert, or settled by an earlier descent that already followed that default to the
      // end — are the declaration's whole width popped and `continue`d past. The descent below
      // reaches the same list from the other side: an empty map writes no entry, so every
      // coverable field is one no node supplied.
      //
      // "Every coverable field of this object has settled" is "the first position of its run
      // that has not is past the end of its run", derived rather than flagged and answered in
      // amortised constant time. It is the start loop's whole skip.
      let base = coverable_base[start];
      if next_unsettled_at(&mut next_unsettled, base) >= coverable_base[start + 1] {
        continue;
      }
      let mut stack = vec![Frame {
        pushed: None,
        // The empty-map call writes no entry, so every coverable field is one no node supplied
        // and the frame's whole work is its omissions.
        work: Vec::new(),
        cursor: 0,
        object: start,
        supplied_from: supplied_here.len(),
        supplied_len: 0,
        skip: supplied_here.len(),
        omitting: Some(base),
      }];

      let mut found: Option<(usize, usize)> = None;
      while let Some(frame) = stack.last_mut() {
        let object = frame.object;
        // The draft's "for each field in inputObject", in two arms and in that order: the
        // entries the literal wrote, then the fields no node wrote. Nothing between the two is
        // materialised — the second arm is answered from the object's run, ONE field per turn,
        // so a frame that is waiting on a descendant holds three words and not a tail. The
        // header says what a tail cost, both times it was one.
        let ask = if let Some(&(field_index, value)) = frame.work.get(frame.cursor) {
          frame.cursor += 1;
          Ask::Supplied(SuppliedField {
            field: field_index,
            literal: value,
          })
        } else {
          // The next field of `object`'s run this frame still has something to learn from:
          // past the ones that have SETTLED, in one step whoever settled them, and past the
          // ones EVERY node of this level supplied, by the merge against this frame's own span.
          // Neither is a walk over the declaration, and neither leaves anything behind.
          //
          // Answering it here rather than at descent time cannot move a verdict. What this
          // hands out differs from the list descent time would have built by exactly the fields
          // that settled in between, and a settled field's whole reachable region is settled, so
          // skipping it can neither hide a cycle nor reorder the one that is found. Declaration
          // order is the run's own order, untouched.
          let mut taken = None;
          if let Some(mut position) = frame.omitting {
            let end = coverable_base[object + 1];
            let span_end = frame.supplied_from + frame.supplied_len;
            loop {
              position = next_unsettled_at(&mut next_unsettled, position);
              if position >= end {
                break;
              }
              let at = coverable[position];
              while frame.skip < span_end && supplied_here[frame.skip] < at {
                frame.skip += 1;
              }
              position += 1;
              if frame.skip < span_end && supplied_here[frame.skip] == at {
                frame.skip += 1;
                continue;
              }
              taken = Some((at as usize, position - 1));
              break;
            }
            frame.omitting = taken.map(|_| position);
          }
          match taken {
            Some((field_index, position)) => Ask::Omitted(OmittedField {
              field: field_index,
              position,
            }),
            None => {
              // The rule, in one line. This frame descended into one field's own default and
              // followed every path out of it to the end without meeting a field it had itself
              // pushed, so that field's default is acyclic — whatever the caller above it
              // supplied, because the literal this frame read was the field's own. The header
              // says why that does not depend on the path, and why nothing below can put it
              // back. Settling it and taking it out of its run are the same event, written
              // here and nowhere else.
              let pushed = frame.pushed;
              let supplied_from = frame.supplied_from;
              debug_assert_eq!(
                supplied_here.len(),
                supplied_from + frame.supplied_len,
                "a frame's supplied run is the top of the buffer when its children have gone"
              );
              if let Some((id, position)) = pushed {
                settling[id] = Settling::Settled;
                let onward = next_unsettled_at(&mut next_unsettled, position + 1);
                next_unsettled[position] = onward;
              }
              supplied_here.truncate(supplied_from);
              stack.pop();
              continue;
            }
          }
        };
        let field_index = match ask {
          Ask::Supplied(SuppliedField { field, .. }) | Ask::Omitted(OmittedField { field, .. }) => {
            field
          }
        };

        // `InputFieldDefaultValueHasCycle`. A field whose named type is not an input object can
        // hold no cycle, whatever its default says.
        let field = &model.types[object].input_fields[field_index];
        let base = field.ty.packed.base_id();
        if base == UNRESOLVED {
          continue;
        }
        let target = base.get() as usize;
        if model.types[target].kind != TypeKind::InputObject {
          continue;
        }

        let descend_into = match ask {
          // The caller's literal named this field, so the field's own default is never consulted
          // and `visited` does not grow.
          Ask::Supplied(SuppliedField { literal, .. }) => literal,
          // The field's own default, which is the descent `visited` grows for.
          Ask::Omitted(..) => match field.default_value.as_ref() {
            Some(default) => default,
            None => continue,
          },
        };

        let declared = &model.types[target].input_fields;
        let mut maps: Vec<&[RawObjectField]> = Vec::new();
        map_nodes(descend_into, &mut maps);

        let pushed = match ask {
          Ask::Supplied(..) => None,
          Ask::Omitted(OmittedField { position, .. }) => {
            let id = field_base[object] + field_index;
            match settling[id] {
              // Grey: the exploration below this field comes back to it.
              Settling::Descending => {
                found = Some((object, field_index));
                break;
              }
              // Black: this field's own default was followed to the end already, and every field
              // that default can reach was black before it turned black itself. There is nothing
              // under it to find and no order in which finding it could differ, so it is not
              // asked again — which is where the width goes.
              //
              // The backstop, not the mechanism: `next_unsettled` is what stops a frame from
              // REACHING a settled field, and the two are written at one site, so this arm is
              // how they would announce having come apart rather than a case the walk relies on.
              Settling::Settled => continue,
              Settling::Unsettled => {
                settling[id] = Settling::Descending;
                Some((id, position))
              }
            }
          }
        };

        // The rule, over the subset that can still fail it. A field asked with nothing supplied is
        // the one whose *own* default this frame descends into, which is what the empty-map call
        // does to every field; an inert field is settled by being inert, and a field an earlier
        // descent already followed to the end is settled by that. So a descent asks `target`'s
        // coverable fields that are still unsettled and that some node of this level left out —
        // and `target` itself is settled when that run empties, which is the only sense in which
        // an object settles.
        //
        // What this loop builds is the SUPPLIED half and the one fact the omitted half needs. The
        // omitted half itself is built when the supplied half has returned; the retire step says
        // why, and `Frame::omitting` says why the fact has to be taken here.
        let mut work = Vec::new();
        let supplied_from = supplied_here.len();
        let mut asks = false;
        if !maps.is_empty() {
          asks = true;
          // **What the two loops below enumerate is every entry these map nodes WROTE, once each,
          // and every coverable field of `target`, once for the whole descent — and never a
          // declared field once per map node.** Neither loop is inside the other, so there is no
          // pair for a literal to multiply: the header's three fixtures each got through a
          // narrower predicate, and a predicate is not what stops this one.
          let since = node + 1;
          for &map in &maps {
            node += 1;
            for entry in map {
              // Draft 5.6.2's direction, and [`SchemaBuilder::check_const_value`]'s: the written
              // name is resolved against the declaration, through the one index per type that
              // every literal offered to `target` shares. An entry naming nothing `target`
              // declares is invisible to this rule, exactly as it was when the declaration did
              // the asking.
              let Some(index) = names.first(model.types, target, entry.name.sym) else {
                continue;
              };
              // A field whose named type is not an input object can hold no cycle whatever this
              // entry says about it, so it is turned away here rather than kept out of a subset
              // built in advance — and turning it away costs one test on an entry that exists,
              // not one per declared field per node.
              let base = declared[index].ty.packed.base_id();
              if base == UNRESOLVED
                || model.types[base.get() as usize].kind != TypeKind::InputObject
              {
                continue;
              }
              let id = field_base[target] + index;
              // Reading the first occurrence, written as a mark rather than as a lookup: a node
              // that writes one name twice supplies it once, which is the answer the sorted pairs
              // gave and the one a repeated entry needs, because descending into the second copy
              // as well would explore a literal the draft's `value[field]` never selects.
              if supplied_in[id] == node {
                continue;
              }
              supplied_by[id] = if supplied_in[id] >= since {
                supplied_by[id] + 1
              } else {
                1
              };
              supplied_in[id] = node;
              // Every node of this level has now written it, so no node omitted it and the
              // omission phase must pass over it. Recorded HERE, at the node that completes the
              // count, because the count is only this descent's until a nested one restamps it —
              // and recorded once, because the count passes through `maps.len()` exactly once.
              if supplied_by[id] == maps.len() {
                supplied_here.push(index as u32);
              }
              // The caller's literal named this field, so the walk descends into that literal and
              // the field's own default is never consulted.
              work.push((index, &entry.value));
            }
          }
          // Ascending, which the merge in the omission arm needs and the entry order does not
          // give: a field enters the run at whichever node completed its count. The sort is over
          // what the LITERAL wrote, never over the declaration.
          supplied_here[supplied_from..].sort_unstable();
        }
        stack.push(Frame {
          pushed,
          work,
          cursor: 0,
          object: target,
          supplied_from,
          supplied_len: supplied_here.len() - supplied_from,
          skip: supplied_from,
          // A descent that reads no map node runs the draft's "for each field in inputObject"
          // zero times, so it asks nothing at all — no entry, and no omission either.
          omitting: asks.then(|| coverable_base[target]),
        });
      }

      // The path is per-start, so a walk that stopped early has to put the marks back — to
      // `Unsettled`, not to `Settled`: `break` skips the retire step, and a frame it skipped
      // followed no path to the end. A stale grey would make the *next* start report a cycle it
      // never walked into, and a settled here would be the walk certifying the field it was in
      // the middle of failing to certify.
      for frame in &stack {
        if let Some((id, _)) = frame.pushed {
          settling[id] = Settling::Unsettled;
        }
      }
      // The runs of the frames that never reached their omission phase go with them.
      supplied_here.clear();

      let Some((object, field_index)) = found else {
        debug_assert!(stack.is_empty(), "a completed walk retires every frame");
        continue;
      };
      for frame in &stack {
        implicated[frame.object] = true;
      }
      implicated[object] = true;
      let owner = model.text(model.types[object].name.sym).to_owned();
      let at = model.types[object].input_fields[field_index].name;
      let name = model.text(at.sym).to_owned();
      push_owned(
        errors,
        SchemaErrorKind::InputObjectDefaultValueCycle,
        &name,
        owner,
        at,
      );
    }
  }

  /// Draft §3.13: a directive definition must not refer to itself, directly or indirectly, and
  /// §3.13.6's rules 3 and 4 hold the directives an `extend directive` provides to the same.
  ///
  /// The rule is exactly "is this directive reachable from itself", over one graph with two kinds
  /// of node — a directive, and a type an argument accepts — because the path between two
  /// directives runs through the directives written on their definitions and the types their
  /// arguments name. An extension's directives are in its definition's list by the time this
  /// runs, so "references the previous directive" is the same question.
  ///
  /// # What a walk per directive cost, on a document `Schema::build` accepts
  ///
  /// The shape that stood here ran one reachability walk from every directive, and allocated the
  /// two schema-wide visitation vectors **inside** that loop. Two independent `Θ(N²)` terms came
  /// out of that, and both were measured on documents `Schema::build` **accepts**:
  ///
  /// - The **initialisation**, which `N` distinct zero-argument directives with no dependency
  ///   edge at all — nothing to walk, nothing to find — paid in full. It is the quieter of the
  ///   two, because ingesting `N` definitions is itself linear and hides it: 1.39 in the exponent
  ///   over 1 k–256 k, and only over the ladder's top step, 1.62, does the square show. 793 ms at
  ///   256 k, against 106 ms and 1.04 now.
  /// - The **traversal**, which a long *acyclic* chain `@d0 ← @d1 ← … ← @dN` paid by being walked
  ///   again from every starting directive — a term stamping the visitation would have left
  ///   exactly where it was. 1.97 in the exponent over 1 k–64 k, 2.04 over the top step, and
  ///   26.1 s at 64 k, against 56 ms and 1.07 now.
  ///
  /// al8n/smear#198.
  ///
  /// # One graph, one pass
  ///
  /// [`SchemaBuilder::cyclic_directives`] builds that graph once and runs Tarjan over it, so
  /// every directive's answer comes out of a single `O(nodes + edges)` traversal. "Reachable from
  /// itself" is "in a strongly connected component with a second member, or carrying an edge to
  /// itself", and the second disjunct is not a special case to be tidied away: a directive naming
  /// itself directly is a component of one, which is otherwise indistinguishable from an acyclic
  /// node.
  ///
  /// # What does not change
  ///
  /// The cycle is still reported only on the directive that is on it. A directive `@b` that
  /// merely uses a self-referential `@a` is not itself self-referential — `@a` is not reachable
  /// *back* to `@b`, so they are not in one component — and blaming it would put the diagnostic
  /// on the wrong definition, the same refinement apollo-compiler makes.
  ///
  /// Diagnostics are emitted by ascending directive index, which is the order the definitions
  /// were read in, which is the order the walk-per-directive loop produced them in.
  fn validate_directive_cycles(&mut self) {
    let directives = self.directives.len();
    if directives == 0 {
      return;
    }
    let cyclic = self.cyclic_directives();
    for (index, &on_cycle) in cyclic.iter().enumerate() {
      if !on_cycle {
        continue;
      }
      let at = self.directives[index].name;
      let name = self.text(at.sym).to_owned();
      self.push(SchemaErrorKind::SelfReferentialDirective, &name, at);
    }
  }

  /// Which directives are reachable from themselves, one bit per directive index.
  ///
  /// # The graph
  ///
  /// Node `d` below [`SchemaBuilder::directives`]`.len()` is that directive; node
  /// `directives + t` is type `t`. A directive reaches the directives written on its definition,
  /// its extensions included, and on its arguments, and the base types its arguments accept; a
  /// type reaches the directives written on it, on its input fields and on its enum values, and
  /// the base types its input fields accept.
  ///
  /// A directive whose argument list a ceiling refused reaches **nothing**, exactly as it seeded
  /// nothing before. A cycle through a directive that will not build is a second diagnostic about
  /// a schema the first one has already refused.
  fn cyclic_directives(&self) -> Vec<bool> {
    let directives = self.directives.len();
    semantics::scc::on_cycle(
      directives + self.types.len(),
      directives,
      |node, reaches| self.dependencies(node, reaches),
    )
  }

  /// The nodes one node of [`SchemaBuilder::cyclic_directives`]'s graph reaches in one step,
  /// written into `reaches`, which is cleared first.
  fn dependencies(&self, node: usize, reaches: &mut Vec<u32>) {
    reaches.clear();
    let directives = self.directives.len();
    let first_type_node = directives as u32;

    if node < directives {
      // Unless the ceiling holds this list, in which case the definition reaches nothing.
      let Args::Bounded(args) = self.directives[node].args.read() else {
        return;
      };
      self.push_directive_uses(&self.directives[node].directives, reaches);
      for arg in args {
        self.push_directive_uses(&arg.directives, reaches);
        push_type(arg.ty.packed.base_id(), first_type_node, reaches);
      }
      return;
    }

    let raw = &self.types[node - directives];
    self.push_directive_uses(&raw.directives, reaches);
    for field in &raw.input_fields {
      self.push_directive_uses(&field.directives, reaches);
      push_type(field.ty.packed.base_id(), first_type_node, reaches);
    }
    for value in &raw.enum_values {
      self.push_directive_uses(&value.directives, reaches);
    }
  }

  fn push_directive_uses(&self, uses: &[RawDirectiveUse], reaches: &mut Vec<u32>) {
    for used in uses {
      if let Some(index) = self.directive_index(used.name.sym) {
        reaches.push(index as u32);
      }
    }
  }

  // -- flattening -------------------------------------------------------------------------------

  fn flatten(self, limits: TableLimits) -> Result<Schema, SchemaErrors> {
    let limits = limits.clamped();
    // The interner's map is released last of everything `flatten` owns, which is why its slot is
    // declared first. Releasing a `RawValue` allocates, so where the map sits in that teardown is
    // part of the build's allocation timeline, and `smear/tests/validator_allocation.rs` reads
    // that timeline exactly.
    let mut _retired = None;
    let Self {
      interner,
      types: raw_types,
      type_of_sym: raw_type_of_sym,
      directives: raw_directives,
      roots: raw_roots,
      texts,
      schema_description,
      defaults,
      ..
    } = self;

    let symbol_count = interner.len();
    // `raw_type_of_sym` is the builder's own symbol-to-index map; reusing it keeps flattening
    // linear instead of rescanning the type table for every member and root.
    let id_of = |sym: Sym| -> Option<TypeId> {
      match raw_type_of_sym.get(sym.get() as usize) {
        Some(&index) if index != u32::MAX => Some(TypeId::new(index)),
        _ => None,
      }
    };
    if symbol_count > MAX_SYMBOLS {
      return Err(too_many_names());
    }

    let string_id = interner
      .lookup(b"String")
      .and_then(id_of)
      .unwrap_or(UNRESOLVED);
    let schema_type_id = interner
      .lookup(b"__Schema")
      .and_then(id_of)
      .unwrap_or(UNRESOLVED);
    let type_type_id = interner
      .lookup(b"__Type")
      .and_then(id_of)
      .unwrap_or(UNRESOLVED);
    let typename_sym = interner.lookup(builtin::TYPENAME_FIELD.as_bytes());
    let schema_field_sym = interner.lookup(builtin::SCHEMA_FIELD.as_bytes());
    let type_field_sym = interner.lookup(builtin::TYPE_FIELD.as_bytes());
    let type_arg_sym = interner.lookup(builtin::TYPE_FIELD_ARGUMENT.as_bytes());

    let query_root = raw_roots[RootOperation::Query.index()]
      .and_then(|root| id_of(root.sym))
      .unwrap_or(UNRESOLVED);

    // Object ordinals, in type-id order.
    let mut objects: Vec<TypeId> = Vec::new();
    let mut ordinal_of: Vec<u32> = vec![TypeDef::NONE; raw_types.len()];
    for (index, raw) in raw_types.iter().enumerate() {
      if raw.kind == TypeKind::Object {
        ordinal_of[index] = objects.len() as u32;
        objects.push(TypeId::new(index as u32));
      }
    }
    let possible_words = objects.len().div_ceil(64).max(1) as u32;

    // The possible-object table, sized before a word of it is written.
    //
    // # An object's row is a shared slice, not a row of its own
    //
    // `possible` was one row of `possible_words` words per *composite*, and an object is a
    // composite, so an ordinary document of `N` object types — `type T implements Node` repeated,
    // which is what a generated schema looks like — allocated `N × ceil(N / 64)` words. Measured
    // on `aarch64-apple-darwin`, over SDL `Schema::build` accepts, ratios per doubling 3.97 / 3.98
    // / 3.93:
    //
    // | object types | SDL bytes | table bytes | over the SDL |
    // |---|---|---|---|
    // | 500 | 18 940 | 32 512 | 1.7x |
    // | 1 000 | 37 940 | 129 024 | 3.4x |
    // | 2 000 | 76 940 | 514 048 | 6.7x |
    // | 4 000 | 154 940 | 2 020 032 | 13.0x |
    //
    // By that law 100 000 object types — about 2.3 MB of SDL — is 1.25 GB, and the `resize` that
    // reached it was infallible, so the process aborted. **This one needs no assembled AST**: it is
    // the only member of the family on the honest population.
    //
    // An object's set is a singleton, `{itself}`, so `N` of the `N + abstract` rows differed only
    // in *where* their one bit was. The rows for objects therefore overlap inside a shared
    // identity block, one block per bit position: block `b` is `2 × words - 1` words, all zero
    // except the middle one, which is `1 << b`. The object with ordinal `k` reads the `words`-long
    // window starting `words - 1 - k / 64` into block `k % 64`, which puts that middle word at
    // position `k / 64` of the window — exactly the row `set_bit` used to write. The window is
    // inside its block at both ends because `0 <= k / 64 <= words - 1`.
    //
    // Nothing above this changes: `possible_start` is still a word offset, `possible_objects` still
    // hands back `possible_words` words, and the four readers on `Schema` are untouched. What
    // changes is the size, from `objects × ceil(objects / 64)` words to `min(64, objects) ×
    // (2 × ceil(objects / 64) - 1)` — under two words per object, linear — plus one row per
    // interface and union, which is the term this does not remove.
    //
    // # Why the table is materialised at all
    //
    // `flatten` never asks the relation: it writes the table and reads nothing back. Every query is
    // a later caller's, and every one of them is per *request* — draft 5.5.2.3 once per fragment
    // spread, §6.3's `DoesFragmentTypeApply` once per conditioned selection per response object,
    // and the executor's abstract-type resolution once per abstract-typed value. Answering on
    // demand from the tables this is derived from means visiting every type, because a `Schema`
    // records the relation the other way round — an object names its interfaces, and there is no
    // implementor list to intersect. Measured in release on the same schemas, one
    // `possible_objects_intersect` over two disjoint interfaces: **21 ns against 7.656 µs at 4 000
    // objects, 349x**, and 282x to 393x across the ladder. That trades a startup allocation for
    // per-request work, which is the opposite of what this module is for.
    let abstract_rows = raw_types
      .iter()
      .filter(|raw| raw.kind.is_abstract())
      .count();
    let Some(mut possible) = possible_table(
      objects.len(),
      abstract_rows,
      possible_words,
      MAX_POSSIBLE_WORDS,
    ) else {
      return Err(SchemaErrors::new(vec![SchemaError::new(
        SchemaErrorKind::PossibleTypeTableTooLarge,
        "schema",
        SimpleSpan::default(),
      )]));
    };

    // Every interface's implementors, from the closures that name them, in one pass over the
    // objects.
    //
    // Draft §3.7 states the set the other way round — an interface's possible objects are the
    // objects that declare it — and the loop below stated it that way too: for each interface,
    // every type in the schema, and for each object among them a scan of its closure. That is
    // `Θ(interfaces × types × closure)` with a ceiling on none of the three, and it runs in
    // `flatten`, which is reached only when the build has **accepted** the document. `N`
    // implementor-less interfaces beside `N` objects is `Θ(N)` of SDL and was `Θ(N²)` here: 1.87
    // in the exponent over 500–4 000 and **55.4 ms** at `N` = 4 000, against 1.00 and 3.6 ms.
    //
    // A counting sort rather than a `Vec` per interface, because one row per interface is one
    // allocation per interface where this is two for the schema, and because the rows are read
    // once each in the loop below. The membership question disappears with the direction: an
    // object's closure names the interfaces it implements, so walking it emits exactly the pairs
    // the scan was looking for and no pair it was not. Bit order within a word is not a
    // representation: `set_bit` is idempotent and the bitset is a set. al8n/smear#198.
    let mut implementor_base: Vec<u32> = vec![0; raw_types.len() + 1];
    for raw in &raw_types {
      if raw.kind == TypeKind::Object {
        for &interface in &raw.closure {
          implementor_base[interface as usize + 1] += 1;
        }
      }
    }
    implementor_prefix_sum(&mut implementor_base, limits.implementors)
      .map_err(TableLimitExceeded::into_schema_errors)?;
    let mut implementors: Vec<u32> = vec![0; implementor_base[raw_types.len()] as usize];
    {
      let mut cursor = implementor_base.clone();
      for (index, raw) in raw_types.iter().enumerate() {
        if raw.kind == TypeKind::Object {
          for &interface in &raw.closure {
            implementors[cursor[interface as usize] as usize] = ordinal_of[index];
            cursor[interface as usize] += 1;
          }
        }
      }
    }

    let mut types: Vec<TypeDef> = Vec::with_capacity(raw_types.len());
    let mut type_meta: Vec<TypeMeta> = Vec::with_capacity(raw_types.len());
    let mut fields: Vec<FieldDef> = Vec::new();
    let mut inputs: Vec<InputValueDef> = Vec::new();
    let mut interfaces: Vec<TypeId> = Vec::new();
    let mut members: Vec<TypeId> = Vec::new();
    let mut enum_values: Vec<Sym> = Vec::new();

    for (index, raw) in raw_types.iter().enumerate() {
      let id = TypeId::new(index as u32);

      let interfaces_range = if raw.closure.is_empty() {
        Range32::EMPTY
      } else {
        let range = row_range(interfaces.len(), raw.closure.len(), limits.interfaces)
          .map_err(TableLimitExceeded::into_schema_errors)?;
        semantics::interner::reserve_within(
          &mut interfaces,
          raw.closure.len(),
          limits.interfaces as usize,
        );
        interfaces.extend(raw.closure.iter().map(|i| TypeId::new(*i)));
        range
      };

      let members_range = if raw.members.is_empty() {
        Range32::EMPTY
      } else {
        let count = raw
          .members
          .iter()
          .filter(|member| id_of(member.sym).is_some())
          .count();
        if count == 0 {
          Range32::EMPTY
        } else {
          let range = row_range(members.len(), count, limits.members)
            .map_err(TableLimitExceeded::into_schema_errors)?;
          semantics::interner::reserve_within(&mut members, count, limits.members as usize);
          for member in &raw.members {
            if let Some(target) = id_of(member.sym) {
              members.push(target);
            }
          }
          range
        }
      };

      let enum_range = if raw.enum_values.is_empty() {
        Range32::EMPTY
      } else {
        let range = row_range(enum_values.len(), raw.enum_values.len(), limits.enum_values)
          .map_err(TableLimitExceeded::into_schema_errors)?;
        let mut values: Vec<Sym> = raw.enum_values.iter().map(|value| value.name.sym).collect();
        values.sort_unstable();
        semantics::interner::reserve_within(
          &mut enum_values,
          values.len(),
          limits.enum_values as usize,
        );
        enum_values.extend(values);
        range
      };

      let fields_range = match raw.kind {
        TypeKind::Object | TypeKind::Interface | TypeKind::Union => {
          let rows_cap = raw
            .fields
            .len()
            .saturating_add(3)
            .min(limits.fields as usize);
          let mut rows: Vec<FieldDef> = Vec::with_capacity(rows_cap);
          for field in &raw.fields {
            // Unreachable, and reported rather than assumed. `finish` returns `Err` for any
            // recorded error and an over-limit list records one, so flattening never meets a
            // refused list. What the arm must not do is degrade quietly: an empty argument range
            // is a schema that silently drops arguments the document wrote, which is the one
            // outcome worse than the refusal this returns.
            let Args::Bounded(declared) = field.args.read() else {
              return Err(SchemaErrors::new(vec![
                SchemaError::new(
                  SchemaErrorKind::TooManyFieldArguments,
                  interner.text(field.name.sym),
                  field.name.span,
                )
                .in_document(field.name.document),
              ]));
            };
            let args_range = if declared.is_empty() {
              Range32::EMPTY
            } else {
              let range = row_range(inputs.len(), declared.len(), limits.inputs)
                .map_err(TableLimitExceeded::into_schema_errors)?;
              let mut args: Vec<InputValueDef> = declared
                .iter()
                .map(|arg| InputValueDef::new(arg.name.sym, arg.ty.packed, arg.default))
                .collect();
              args.sort_unstable_by_key(|arg| arg.name().get());
              semantics::interner::reserve_within(&mut inputs, args.len(), limits.inputs as usize);
              inputs.extend(args);
              range
            };
            rows.push(FieldDef::new(field.name.sym, field.ty.packed, args_range));
          }

          // The meta-fields, on the types draft §4.4 puts them on. Check the fields limit before
          // each push so `rows` never grows past `limits.fields` (or `isize::MAX` on 32-bit).
          if let (Some(typename), true) = (typename_sym, string_id != UNRESOLVED)
            && !rows.iter().any(|row| row.name() == typename)
          {
            row_range(fields.len(), rows.len().saturating_add(1), limits.fields)
              .map_err(TableLimitExceeded::into_schema_errors)?;
            let ty = PackedType::named(raw_types[string_id.get() as usize].name.sym, string_id);
            let ty = ty.push_non_null().unwrap_or(ty);
            rows.push(FieldDef::new(typename, ty, Range32::EMPTY));
          }
          if id == query_root {
            if let (Some(name), true) = (schema_field_sym, schema_type_id != UNRESOLVED)
              && !rows.iter().any(|row| row.name() == name)
            {
              row_range(fields.len(), rows.len().saturating_add(1), limits.fields)
                .map_err(TableLimitExceeded::into_schema_errors)?;
              let ty = PackedType::named(
                raw_types[schema_type_id.get() as usize].name.sym,
                schema_type_id,
              );
              let ty = ty.push_non_null().unwrap_or(ty);
              rows.push(FieldDef::new(name, ty, Range32::EMPTY));
            }
            if let (Some(name), Some(arg), true) = (
              type_field_sym,
              type_arg_sym,
              type_type_id != UNRESOLVED && string_id != UNRESOLVED,
            ) && !rows.iter().any(|row| row.name() == name)
            {
              row_range(fields.len(), rows.len().saturating_add(1), limits.fields)
                .map_err(TableLimitExceeded::into_schema_errors)?;
              let args_range = row_range(inputs.len(), 1, limits.inputs)
                .map_err(TableLimitExceeded::into_schema_errors)?;
              let arg_ty =
                PackedType::named(raw_types[string_id.get() as usize].name.sym, string_id);
              let arg_ty = arg_ty.push_non_null().unwrap_or(arg_ty);
              semantics::interner::reserve_within(&mut inputs, 1, limits.inputs as usize);
              inputs.push(InputValueDef::new(arg, arg_ty, DefaultKind::Absent));
              let ty = PackedType::named(
                raw_types[type_type_id.get() as usize].name.sym,
                type_type_id,
              );
              rows.push(FieldDef::new(name, ty, args_range));
            }
          }

          let range = row_range(fields.len(), rows.len(), limits.fields)
            .map_err(TableLimitExceeded::into_schema_errors)?;
          rows.sort_unstable_by_key(|row| row.name().get());
          semantics::interner::reserve_within(&mut fields, rows.len(), limits.fields as usize);
          fields.extend(rows);
          range
        }
        TypeKind::InputObject => {
          if raw.input_fields.is_empty() {
            Range32::EMPTY
          } else {
            let range = row_range(inputs.len(), raw.input_fields.len(), limits.inputs)
              .map_err(TableLimitExceeded::into_schema_errors)?;
            let mut rows: Vec<InputValueDef> = raw
              .input_fields
              .iter()
              .map(|field| InputValueDef::new(field.name.sym, field.ty.packed, field.default))
              .collect();
            rows.sort_unstable_by_key(|row| row.name().get());
            semantics::interner::reserve_within(&mut inputs, rows.len(), limits.inputs as usize);
            inputs.extend(rows);
            range
          }
        }
        _ => Range32::EMPTY,
      };

      let possible_start = match raw.kind {
        // The window into the shared identity block, described where the table is sized. No row is
        // allocated and no bit is written: the block already says `{itself}`.
        TypeKind::Object => {
          let ordinal = ordinal_of[index];
          (ordinal % 64) * (2 * possible_words - 1) + possible_words - 1 - ordinal / 64
        }
        TypeKind::Union => {
          let start = possible.len() as u32;
          possible.resize(possible.len() + possible_words as usize, 0);
          for member in &raw.members {
            if let Some(target) = id_of(member.sym) {
              let ordinal = ordinal_of[target.get() as usize];
              set_bit(&mut possible, start, ordinal);
            }
          }
          start
        }
        TypeKind::Interface => {
          let start = possible.len() as u32;
          possible.resize(possible.len() + possible_words as usize, 0);
          let row = implementor_base[index] as usize..implementor_base[index + 1] as usize;
          for &ordinal in &implementors[row] {
            set_bit(&mut possible, start, ordinal);
          }
          start
        }
        _ => TypeDef::NONE,
      };

      let mut flags = TypeFlags::EMPTY;
      if raw.built_in {
        flags = flags.union(TypeFlags::BUILT_IN);
      }
      if raw
        .directives
        .iter()
        .any(|used| interner.text(used.name.sym) == "oneOf")
      {
        flags = flags.union(TypeFlags::ONE_OF);
      }

      types.push(TypeDef::new(
        raw.name.sym,
        raw.kind,
        flags,
        fields_range,
        interfaces_range,
        members_range,
        enum_range,
        possible_start,
        ordinal_of[index],
      ));
      type_meta.push(TypeMeta::new(raw.description, raw.specified_by));
    }

    let mut directives: Vec<DirectiveDef> = Vec::with_capacity(raw_directives.len());
    for raw in &raw_directives {
      // Unreachable for the reason the field arm above states, and refused rather than emptied
      // for the same one.
      let Args::Bounded(declared) = raw.args.read() else {
        return Err(SchemaErrors::new(vec![
          SchemaError::new(
            SchemaErrorKind::TooManyDirectiveArguments,
            interner.text(raw.name.sym),
            raw.name.span,
          )
          .in_document(raw.name.document),
        ]));
      };
      let args_range = if declared.is_empty() {
        Range32::EMPTY
      } else {
        let range = row_range(inputs.len(), declared.len(), limits.inputs)
          .map_err(TableLimitExceeded::into_schema_errors)?;
        let mut args: Vec<InputValueDef> = declared
          .iter()
          .map(|arg| InputValueDef::new(arg.name.sym, arg.ty.packed, arg.default))
          .collect();
        args.sort_unstable_by_key(|arg| arg.name().get());
        semantics::interner::reserve_within(&mut inputs, args.len(), limits.inputs as usize);
        inputs.extend(args);
        range
      };
      directives.push(DirectiveDef::new(
        raw.name.sym,
        raw.locations,
        args_range,
        raw.repeatable,
        raw.built_in,
      ));
    }
    directives.sort_unstable_by_key(|directive| directive.name().get());

    // What draft §4 returns beyond the shape: one metadata row per table row, and each group's
    // declaration order beside it.
    //
    // # A second pass, over the finished tables
    //
    // The tables above are sorted group by group as they are built, and every row is placed here by
    // a binary search for its name in its group — which is unique on every document the build
    // accepts, since draft §3 refuses a duplicate in each of these groups. Doing it after rather
    // than during is what sizes each table from a length that is already final: one allocation of
    // exactly its length apiece, nothing to grow and nothing to shrink, and none at all for a table
    // that is empty — `interface_order`, until anything implements anything. No group allocates a
    // scratch buffer of its own.
    let mut field_meta = vec![FieldMeta::EMPTY; fields.len()];
    let mut field_order = vec![0u32; fields.len()];
    let mut input_meta = vec![InputValueMeta::EMPTY; inputs.len()];
    let mut input_order = vec![0u32; inputs.len()];
    let mut enum_value_meta = vec![EnumValueMeta::EMPTY; enum_values.len()];
    let mut enum_value_order = vec![0u32; enum_values.len()];
    let mut interface_order = vec![0u32; interfaces.len()];
    let mut directive_meta = vec![DirectiveMeta::EMPTY; directives.len()];
    let mut directive_order = vec![0u32; directives.len()];
    // Each declared default's root in the default tables, copied from its input value as the
    // value is placed.
    let mut default_of = vec![NO_DEFAULT; inputs.len()];
    // Per-input-object tables built in a single sized allocation each so schemas without input
    // objects (or without required/defaulted input fields) pay no allocation at all:
    // `input_attention` lists required or defaulted fields in declaration order, and
    // `input_field_ranks` is the O(1) inverse of `input_order` for each input object.
    let mut total_input_object_fields: u64 = 0;
    let mut total_input_attention: u64 = 0;
    for def in &types {
      if def.kind() == TypeKind::InputObject {
        let rows = def.fields().slice(&inputs);
        total_input_object_fields =
          total_input_object_fields.saturating_add(u64::try_from(rows.len()).unwrap_or(u64::MAX));
        for field_def in rows {
          if field_def.ty().is_non_null() || field_def.default_kind().is_present() {
            total_input_attention = total_input_attention.saturating_add(1);
          }
        }
      }
    }
    let total_input_object_fields = row_index(total_input_object_fields, limits.input_field_ranks)
      .map_err(TableLimitExceeded::into_schema_errors)?
      as usize;
    let total_input_attention = row_index(total_input_attention, limits.input_attention)
      .map_err(TableLimitExceeded::into_schema_errors)? as usize;
    let mut input_rank_of: Vec<Range32> = if total_input_object_fields > 0 {
      vec![Range32::EMPTY; types.len()]
    } else {
      Vec::new()
    };
    let mut input_field_ranks: Vec<u32> = vec![0u32; total_input_object_fields];
    let mut input_attention_of: Vec<Range32> = if total_input_attention > 0 {
      vec![Range32::EMPTY; types.len()]
    } else {
      Vec::new()
    };
    let mut input_attention: Vec<u32> = Vec::with_capacity(total_input_attention);
    let mut rank_cursor = 0usize;

    // The meta-fields come after a group's declared fields, in the order the loop above appended
    // them, which is also the order their names were interned in.
    let meta_fields = [typename_sym, schema_field_sym, type_field_sym];
    for (type_idx, (raw, def)) in raw_types.iter().zip(&types).enumerate() {
      match raw.kind {
        TypeKind::Object | TypeKind::Interface | TypeKind::Union => {
          let group = def.fields();
          let rows = group.slice(&fields);
          let mut positions = DeclaredOrder::new(group_mut(&mut field_order, group));
          for field in &raw.fields {
            let Some(at) = position_of_field(rows, field.name.sym) else {
              continue;
            };
            positions.push(at);
            field_meta[group.start() as usize + at] =
              FieldMeta::new(field.description, field.deprecation);
            if let Args::Bounded(declared) = field.args.read() {
              place_inputs(
                Placed {
                  meta: &mut input_meta,
                  order: &mut input_order,
                  default_of: &mut default_of,
                },
                &inputs,
                rows[at].args(),
                declared,
              );
            }
          }
          for name in meta_fields.into_iter().flatten() {
            if let Some(at) = position_of_field(rows, name) {
              positions.push(at);
            }
          }
          positions.finish();
        }
        TypeKind::InputObject => {
          let group = def.fields();
          place_inputs(
            Placed {
              meta: &mut input_meta,
              order: &mut input_order,
              default_of: &mut default_of,
            },
            &inputs,
            group,
            &raw.input_fields,
          );
          let rows = group.slice(&inputs);
          if !rows.is_empty() {
            let rank_range = row_range(rank_cursor, rows.len(), limits.input_field_ranks)
              .map_err(TableLimitExceeded::into_schema_errors)?;
            let ranks =
              &mut input_field_ranks[rank_range.start() as usize..rank_range.end() as usize];
            let attn_start = input_attention.len();
            for (decl_rank, &at_u32) in group.slice(&input_order).iter().enumerate() {
              let at = at_u32 as usize;
              ranks[at] = decl_rank as u32;
              let field_def = rows[at];
              if field_def.ty().is_non_null() || field_def.default_kind().is_present() {
                row_range(input_attention.len(), 1, limits.input_attention)
                  .map_err(TableLimitExceeded::into_schema_errors)?;
                input_attention.push(at_u32);
              }
            }
            input_rank_of[type_idx] = rank_range;
            rank_cursor = rank_range.end() as usize;
            let attn_count = input_attention.len() - attn_start;
            if attn_count > 0 {
              input_attention_of[type_idx] =
                row_range(attn_start, attn_count, limits.input_attention)
                  .map_err(TableLimitExceeded::into_schema_errors)?;
            }
          }
        }
        TypeKind::Enum => {
          let group = def.enum_values();
          let values = group.slice(&enum_values);
          let mut positions = DeclaredOrder::new(group_mut(&mut enum_value_order, group));
          for value in &raw.enum_values {
            let Ok(at) = values.binary_search(&value.name.sym) else {
              continue;
            };
            positions.push(at);
            enum_value_meta[group.start() as usize + at] =
              EnumValueMeta::new(value.description, value.deprecation);
          }
          positions.finish();
        }
        TypeKind::Scalar => {}
      }

      // The closure is the declared list sorted by type id on every document the build accepts —
      // `compute_closures` carries that argument — so the order is the `implements` list mapped
      // into it.
      let group = def.interfaces();
      let implemented = group.slice(&interfaces);
      write_order(
        group_mut(&mut interface_order, group),
        raw
          .implements
          .iter()
          .map(|declared| id_of(declared.sym).and_then(|id| implemented.binary_search(&id).ok())),
      );
    }

    for raw in &raw_directives {
      let Some(at) = position_of_directive(&directives, raw.name.sym) else {
        continue;
      };
      directive_meta[at] = DirectiveMeta::new(raw.description, raw.deprecation);
      if let Args::Bounded(declared) = raw.args.read() {
        place_inputs(
          Placed {
            meta: &mut input_meta,
            order: &mut input_order,
            default_of: &mut default_of,
          },
          &inputs,
          directives[at].args(),
          declared,
        );
      }
    }
    write_order(
      &mut directive_order,
      raw_directives
        .iter()
        .map(|raw| position_of_directive(&directives, raw.name.sym)),
    );

    let mut type_of_sym = vec![u32::MAX; symbol_count as usize];
    for (index, raw) in raw_types.iter().enumerate() {
      type_of_sym[raw.name.sym.get() as usize] = index as u32;
    }

    let semantics::interner::InternerParts {
      bytes: strings,
      spans,
      retired,
    } = interner.into_parts();
    _retired = Some(retired);
    let strings = strings.into_boxed_slice();
    // Mapped in place: a `ByteRange` and a `Range32` are both two `u32`s, so collecting from the
    // interner's `Vec` reuses its buffer, and the build allocates no more than a plain hand-over.
    let spans = spans
      .into_iter()
      .map(|range| Range32::new(range.start(), range.end()))
      .collect::<Vec<_>>()
      .into_boxed_slice();
    let index = {
      let spans_ref = &spans;
      let strings_ref = &strings;
      NameIndex::build(symbol_count, |sym| {
        let range = spans_ref[sym as usize];
        &strings_ref[range.start() as usize..range.end() as usize]
      })
    };
    let Some(index) = index else {
      return Err(too_many_names());
    };

    let roots = [
      raw_roots[0].and_then(|root| id_of(root.sym)),
      raw_roots[1].and_then(|root| id_of(root.sym)),
      raw_roots[2].and_then(|root| id_of(root.sym)),
    ];

    Ok(Schema {
      strings,
      spans,
      index,
      types: types.into_boxed_slice(),
      type_of_sym: type_of_sym.into_boxed_slice(),
      fields: fields.into_boxed_slice(),
      inputs: inputs.into_boxed_slice(),
      interfaces: interfaces.into_boxed_slice(),
      members: members.into_boxed_slice(),
      enum_values: enum_values.into_boxed_slice(),
      possible: possible.into_boxed_slice(),
      possible_words,
      objects: objects.into_boxed_slice(),
      directives: directives.into_boxed_slice(),
      roots,
      // The arena as ingest left it. `inject` reserved the built-ins' share exactly, so on a build
      // that injected every built-in this is a hand-over rather than a shrink.
      text: texts.text.into_boxed_str(),
      description: schema_description,
      type_meta: type_meta.into_boxed_slice(),
      field_meta: field_meta.into_boxed_slice(),
      input_meta: input_meta.into_boxed_slice(),
      enum_value_meta: enum_value_meta.into_boxed_slice(),
      directive_meta: directive_meta.into_boxed_slice(),
      field_order: field_order.into_boxed_slice(),
      input_order: input_order.into_boxed_slice(),
      enum_value_order: enum_value_order.into_boxed_slice(),
      interface_order: interface_order.into_boxed_slice(),
      directive_order: directive_order.into_boxed_slice(),
      default_nodes: defaults.nodes.into_boxed_slice(),
      default_strings: defaults.strings.into_boxed_str(),
      default_of: default_of.into_boxed_slice(),
      input_tables: if input_field_ranks.is_empty() {
        None
      } else {
        Some(std::boxed::Box::new(super::repr::InputObjectTables {
          attention_of: input_attention_of.into_boxed_slice(),
          attention: input_attention.into_boxed_slice(),
          rank_of: input_rank_of.into_boxed_slice(),
          field_ranks: input_field_ranks.into_boxed_slice(),
        }))
      },
    })
  }
}

/// Internal zero-sized marker returned when an aggregate table row count or offset exceeds its
/// stated limit, converted once to [`SchemaErrors`] via [`TableLimitExceeded::into_schema_errors`].
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
struct TableLimitExceeded;

impl TableLimitExceeded {
  #[cold]
  #[inline(never)]
  fn into_schema_errors(self) -> SchemaErrors {
    too_many_names()
  }
}

/// The typed refusal shared by [`MAX_SYMBOLS`] and the flat aggregate tables' row limits.
#[cold]
#[inline(never)]
fn too_many_names() -> SchemaErrors {
  SchemaErrors::new(vec![SchemaError::new(
    SchemaErrorKind::TooManyNames,
    "schema",
    SimpleSpan::default(),
  )])
}

/// Narrows an aggregate table offset or row count to `u32`, refusing past `limit`.
///
/// Every narrowing of an aggregate table's offset or count — fields, input values, implemented
/// interfaces, union members, enum values, and the implementor prefix sum — routes through this
/// helper so that no table silently wraps or panics past [`MAX_TABLE_ROWS`].
#[inline]
fn row_index(len: u64, limit: u32) -> Result<u32, TableLimitExceeded> {
  match u32::try_from(len) {
    Ok(index) if index <= limit => Ok(index),
    _ => Err(TableLimitExceeded),
  }
}

/// Computes the `[start, start + count)` range for a group about to be appended to an aggregate
/// table, checking both endpoints against `limit` through [`row_index`] before any row is
/// appended.
#[inline]
fn row_range(start: usize, count: usize, limit: u32) -> Result<Range32, TableLimitExceeded> {
  let start_u64 = u64::try_from(start).unwrap_or(u64::MAX);
  let count_u64 = u64::try_from(count).unwrap_or(u64::MAX);
  let end = row_index(start_u64.saturating_add(count_u64), limit)?;
  let start = row_index(start_u64, limit)?;
  Ok(Range32::new(start, end))
}

/// Appends `src` to `dst`, refusing through [`row_range`] before growing `dst` if the merged
/// length would pass `limit` or, on a 32-bit target, what one allocation of `T` can hold.
fn extend_within<T>(dst: &mut Vec<T>, src: Vec<T>, limit: u32) -> Result<(), TableLimitExceeded> {
  if src.is_empty() {
    return Ok(());
  }
  let cap = limit.min(max_table_rows(core::mem::size_of::<T>()));
  row_range(dst.len(), src.len(), cap)?;
  semantics::interner::reserve_within(dst, src.len(), cap as usize);
  dst.extend(src);
  Ok(())
}

/// Turns per-interface implementor counts into exclusive prefix offsets, routing every running
/// total through [`row_index`] so the prefix sum refuses past `limit` rather than wrapping.
fn implementor_prefix_sum(counts: &mut [u32], limit: u32) -> Result<(), TableLimitExceeded> {
  let mut sum: u64 = 0;
  for slot in counts.iter_mut() {
    sum = sum.saturating_add(u64::from(*slot));
    *slot = row_index(sum, limit)?;
  }
  Ok(())
}

/// The position of a name in a field group — a binary search, the group being sorted by symbol.
fn position_of_field(rows: &[FieldDef], name: Sym) -> Option<usize> {
  rows
    .binary_search_by_key(&name.get(), |row| row.name().get())
    .ok()
}

/// The position of a name in an argument or input-field group.
fn position_of_input(rows: &[InputValueDef], name: Sym) -> Option<usize> {
  rows
    .binary_search_by_key(&name.get(), |row| row.name().get())
    .ok()
}

/// The position of a name in the directive table.
fn position_of_directive(rows: &[DirectiveDef], name: Sym) -> Option<usize> {
  rows
    .binary_search_by_key(&name.get(), |row| row.name().get())
    .ok()
}

/// The rows of a table a group covers, to be written — [`Range32::slice`] for a table being filled.
fn group_mut<T>(table: &mut [T], group: Range32) -> &mut [T] {
  let start = (group.start() as usize).min(table.len());
  let end = (group.end() as usize).clamp(start, table.len());
  &mut table[start..end]
}

/// The tables [`place_inputs`] writes, three row for row with the input-value table.
struct Placed<'a> {
  meta: &'a mut [InputValueMeta],
  order: &'a mut [u32],
  default_of: &'a mut [u32],
}

/// One argument or input-field group's metadata, declaration order and declared defaults, from the
/// list the document wrote. Each default's root is copied from its [`RawInput`].
fn place_inputs(
  tables: Placed<'_>,
  inputs: &[InputValueDef],
  group: Range32,
  declared: &[RawInput],
) {
  let Placed {
    meta,
    order,
    default_of,
  } = tables;
  let rows = group.slice(inputs);
  let mut positions = DeclaredOrder::new(group_mut(order, group));
  for value in declared {
    let Some(at) = position_of_input(rows, value.name.sym) else {
      continue;
    };
    positions.push(at);
    let row = group.start() as usize + at;
    meta[row] = InputValueMeta::new(value.description, value.deprecation, value.default_text);
    default_of[row] = value.default_root;
  }
  positions.finish();
}

/// One group's declaration order, written as its rows are placed: slot `k` of the group's slice of
/// an order table gets the position, in the sorted group, of the `k`-th row the document wrote.
///
/// The same order [`write_order`] writes, from the binary search that placed each row's metadata
/// rather than a second one — for a field, an argument or an enum value, every row of a schema.
struct DeclaredOrder<'a> {
  slots: &'a mut [u32],
  written: usize,
}

impl<'a> DeclaredOrder<'a> {
  fn new(slots: &'a mut [u32]) -> Self {
    Self { slots, written: 0 }
  }

  /// Records where the next row the document wrote sits in the sorted group.
  fn push(&mut self, position: usize) {
    if let Some(slot) = self.slots.get_mut(self.written) {
      *slot = position as u32;
    }
    self.written += 1;
  }

  /// Ends the group. A document the build accepts declares each row once, so exactly one entry
  /// per row was pushed; anything else is written as the sorted order instead, as [`write_order`]
  /// writes it, so the table stays a permutation of its group whatever reached it.
  fn finish(self) {
    if self.written != self.slots.len() {
      for (position, slot) in self.slots.iter_mut().enumerate() {
        *slot = position as u32;
      }
    }
  }
}

/// Writes one group's declaration order over its slice of an order table: slot `k` holds the
/// position, in the sorted group, of the `k`-th entry the document wrote.
///
/// On a document the build accepts, `declared` is a permutation of the group, because each group's
/// names are unique there. Anything else — a name that resolves nowhere, more or fewer entries than
/// the group has rows — is written as the sorted order instead, so every order table is a
/// permutation of its groups whatever reached it, and no accessor reading one can be sent off the
/// end of a group.
fn write_order(order: &mut [u32], declared: impl Iterator<Item = Option<usize>>) {
  let mut written = 0;
  let mut placed = true;
  for position in declared {
    match (position, order.get_mut(written)) {
      (Some(position), Some(slot)) => {
        *slot = position as u32;
        written += 1;
      }
      _ => {
        placed = false;
        break;
      }
    }
  }
  if !placed || written != order.len() {
    for (position, slot) in order.iter_mut().enumerate() {
      *slot = position as u32;
    }
  }
}

/// The possible-object table, sized and reserved before a bit of it is written, or `None` when it
/// does not fit: past `max_words`, or past what one allocation of words can hold on this target.
///
/// Returns the table holding only its **identity blocks** — the shared storage every object type's
/// bitset is a window into, described in [`SchemaBuilder::flatten`]. One row per interface and
/// union is appended by the caller as it walks the types.
///
/// `max_words` is a parameter rather than [`MAX_POSSIBLE_WORDS`] read inside, for the reason
/// [`Interner::intern_within`] takes its two: the shipped ceiling is four billion words and no
/// suite allocates 34 GB, so a cell driven to an injected ceiling exercises the same guard a
/// document past the real one would. `flatten` adds only the constant.
fn possible_table(
  objects: usize,
  abstract_rows: usize,
  words: u32,
  max_words: u32,
) -> Option<Vec<u64>> {
  // One block per bit position that some object's ordinal uses, `2 * words - 1` words each.
  let blocks = objects.min(64) as u64;
  let block = 2 * words as u64 - 1;
  // In `u64` throughout: the two products are `Θ(objects)` and `Θ(interfaces × objects / 64)`, and
  // both overflow a 32-bit `usize` long before they reach the ceiling below.
  let len = (blocks * block).checked_add(abstract_rows as u64 * words as u64)?;
  if len > max_words as u64 {
    return None;
  }
  // What one allocation of words can hold is the table's other limit, the lower bar on a 32-bit
  // target, and it too is asked before anything is reserved. The reservation is then `std`'s, and
  // an allocator refusal aborts.
  let len = usize::try_from(len)
    .ok()
    .filter(|len| Layout::array::<u64>(*len).is_ok())?;
  let mut table: Vec<u64> = Vec::with_capacity(len);
  for bit in 0..blocks {
    table.resize(table.len() + words as usize - 1, 0);
    table.push(1u64 << bit);
    table.resize(table.len() + words as usize - 1, 0);
  }
  Some(table)
}

fn set_bit(words: &mut [u64], start: u32, ordinal: u32) {
  if ordinal == TypeDef::NONE {
    return;
  }
  let word = start as usize + (ordinal / 64) as usize;
  if let Some(slot) = words.get_mut(word) {
    *slot |= 1u64 << (ordinal % 64);
  }
}

/// Every map node a default value unwraps to, in the order the draft would reach them.
///
/// `InputObjectDefaultValueHasCycle` handles a list by recursing into each item against the *same*
/// input object, and a map by asking each of that object's fields about it; every other shape
/// contributes nothing. Flattening the list nesting up front is what lets
/// [`SchemaBuilder::validate_input_object_default_cycles`] hold one work list per level instead of
/// a second stack for it.
///
/// It recursed, on the line [`SchemaBuilder::const_value`] used to draw — over a *literal*, whose
/// depth the parser has already bounded, rather than over the type graph, whose depth it has not.
/// **The parser is not the only thing that builds a literal**, and `const_value`'s own header
/// derives the public route that builds one at any depth. The list nesting is walked with an
/// explicit stack of borrowed iterators instead: one entry per open list, never one per item, and
/// document order preserved because each level is drained before the level under it is resumed.
/// That stack is bounded the same way the other two literal walks are — by
/// [`MAX_CONST_VALUE_DEPTH`], applied where the literal is built.
fn map_nodes<'a>(value: &'a RawValue, out: &mut Vec<&'a [RawObjectField]>) {
  let mut rest: Vec<core::slice::Iter<'a, RawValue>> = Vec::new();
  let mut current = Some(value);
  loop {
    let Some(value) = current.take() else {
      match rest.last_mut() {
        None => return,
        Some(items) => match items.next() {
          Some(item) => current = Some(item),
          None => {
            rest.pop();
          }
        },
      }
      continue;
    };
    // Exhaustive rather than `_`, so that a shape added later has to be decided here instead of
    // defaulting to "contributes nothing" — which is the right answer for every scalar and the
    // wrong one for anything that can hold a field.
    match &value.shape {
      RawShape::List(items) => rest.push(items.iter()),
      RawShape::Object(fields) => out.push(fields),
      // A refused subtree contributes NO map node, and an empty one is not the same answer: a map
      // node is the claim "these are the fields this node supplies", so an empty one says every
      // field was omitted — which is exactly the ask that makes the caller descend into a field's
      // own `defaultValue` and mark it on the path. Contributing none says nothing at all about
      // content that was never read.
      RawShape::Refused => {}
      RawShape::Null
      | RawShape::Boolean
      | RawShape::Int(_)
      | RawShape::Float(_)
      | RawShape::String
      | RawShape::Enum(_) => {}
    }
  }
}

fn map_operation(operation: &OperationType) -> RootOperation {
  match operation {
    OperationType::Query(_) => RootOperation::Query,
    OperationType::Mutation(_) => RootOperation::Mutation,
    _ => RootOperation::Subscription,
  }
}

fn map_location(location: &Location) -> Option<DirectiveLocation> {
  DirectiveLocation::from_name(location.as_str())
}

#[cfg(test)]
mod tests;

/// The name of a type definition, as a `&str` over the built-in SDL's `&'static str` source.
///
/// Used for both the introspection types and the built-in scalars; the two differ in what the
/// caller does when the name is already taken, not in how it is read.
fn type_definition_name(definition: &TypeDefinition<&'static str>) -> &'static str {
  match definition {
    TypeDefinition::Scalar(def) => def.name().source(),
    TypeDefinition::Object(def) => def.name().source(),
    TypeDefinition::Interface(def) => def.name().source(),
    TypeDefinition::Union(def) => def.name().source(),
    TypeDefinition::Enum(def) => def.name().source(),
    TypeDefinition::InputObject(def) => def.name().source(),
  }
}

impl Schema {
  /// Builds a schema from one type-system document.
  ///
  /// Draft §3 "Type Validation" runs here: a document that is not a valid schema comes back as
  /// [`SchemaErrors`] rather than as a `Schema` nobody checked.
  ///
  /// Use [`SchemaBuilder`] directly when the schema spans several documents.
  #[inline]
  pub fn build<S>(document: &TypeSystemDocument<S>) -> Result<Self, SchemaErrors>
  where
    S: AsRef<[u8]>,
  {
    let mut builder = SchemaBuilder::new();
    builder.document(document);
    builder.finish()
  }
}
