//! The schema representation: interned names, flat tables, packed type references and
//! possible-object bitsets.
//!
//! # This module is deliberately dependency-free
//!
//! Nothing here names anything outside `core` and `alloc`. Not the parser, not `tokora`, not the
//! rest of `smear` — no `crate::` path appears in any file of this directory. That is not tidiness,
//! it is the load-bearing property the design rests on, and it is checked rather than asserted:
//! the `smear-noatomic` workspace member compiles *these very files* for `thumbv6m-none-eabi`
//! (Cortex-M0+, no native compare-and-swap) as `#![no_std]` + `alloc` + `#![forbid(unsafe_code)]`
//! with an empty `[dependencies]` table. If a `use` in this directory ever reaches outside
//! `core`/`alloc`, that build fails.
//!
//! # No `Arc`, no atomics, no interior mutability
//!
//! A build-once, read-many value needs no shared-ownership primitive: validation takes
//! `&Schema`. So the "may not assume `Arc`" constraint is honoured by being vacuous rather than
//! by a feature tier — on a target with atomics a caller may wrap the schema in
//! `alloc::sync::Arc`, on one without it in `portable_atomic_util::Arc`, and this crate needs to
//! know about neither. The corollary the rest of the validator depends on: [`Schema`] is
//! `Send + Sync` by construction, which is what forbids lazy interning and per-query memoisation
//! inside it.

// Crate-visible rather than private so that the builder, the one place a default's nodes are
// written, can name the node type: it has no public constructor. A plain comment rather than a doc
// comment, so that the module's own header is its one doc fragment.
pub(crate) mod default;
mod location;
mod meta;
/// Crate-visible rather than private so that the module's hash is reachable from the one other
/// place in `smear` that indexes names by bytes — draft §6.3's collection. Deliberately not a
/// `#[cfg(feature = …)]` re-export: this directory is compiled standalone by `smear-noatomic`,
/// which declares no features at all, and a gate naming one would warn there.
pub(crate) mod name;
mod table;
mod ty;

pub use default::{ConstKind, DefaultChildren, DefaultNode, DefaultValue};
pub use location::{DirectiveLocation, DirectiveLocations};
pub use meta::{
  Deprecation, DirectiveMeta, EnumValueMeta, FieldMeta, InputValueMeta, Text, TypeMeta,
};
pub use name::{MAX_SYMBOLS, NameIndex, Range32, Sym, is_name, is_name_tail, is_reserved};
pub use table::{
  DirectiveDef, FieldDef, FieldRow, InputValueDef, MAX_DIRECTIVE_ARGUMENTS, MAX_FIELD_ARGUMENTS,
  RootOperation, TypeDef, TypeFlags, TypeRef,
};
pub use ty::{DefaultKind, MAX_WRAPPERS, PackedType, TypeId, TypeKind};

use std::boxed::Box;

/// The sentinel [`Schema::type_of_sym`] stores for a symbol that names no type.
const NOT_A_TYPE: u32 = u32::MAX;

/// The sentinel [`Schema::default_of`] stores for an input value that declares no default.
///
/// Crate-visible because the builder writes the table. The default table holds at most
/// `u32::MAX` nodes, so every root's index is below `u32::MAX`, and no default's root is at this
/// position.
pub(crate) const NO_DEFAULT: u32 = u32::MAX;

/// A built, immutable GraphQL schema.
///
/// One owned value with no borrows of the SDL it came from: names are interned into a byte arena,
/// every child list is a range into a flat table, and schema-side default values are reduced to
/// [`DefaultKind`] for validation and kept whole, in two tables a [`DefaultValue`] reads, for
/// execution. What
/// draft §4 introspection returns beyond the shape — descriptions, deprecation, `specifiedByURL`
/// and each default's canonical text — is decoded into a text arena the schema owns and addressed
/// by [`Text`]. That is what lets a `Schema` be built from a `TypeSystemDocument<S>` for *any*
/// source slice type and then outlive it — `'static`-able, `Send + Sync`, and safe to hand across
/// an FFI boundary without keeping the request buffer alive.
///
/// All the cost is in the build. Everything a validation rule would otherwise derive per query is
/// precomputed here: field lookup tables sorted for binary search, interface implementors as
/// possible-object bitsets, directive locations as a `u32` mask.
#[derive(Debug)]
pub struct Schema {
  /// Every interned name's bytes, concatenated.
  pub(crate) strings: Box<[u8]>,
  /// `Sym` to the range of its bytes in [`Schema::strings`].
  pub(crate) spans: Box<[Range32]>,
  /// Name bytes to `Sym`.
  pub(crate) index: NameIndex,
  /// Type definitions; a [`TypeId`] indexes this table.
  pub(crate) types: Box<[TypeDef]>,
  /// `Sym` to [`TypeId`], dense over the symbol space; [`NOT_A_TYPE`] where the name is not a
  /// type's.
  pub(crate) type_of_sym: Box<[u32]>,
  /// Every field row, grouped by owning type, each group sorted by `Sym`.
  pub(crate) fields: Box<[FieldDef]>,
  /// Every input-value row — field arguments, directive arguments and input-object fields —
  /// grouped by owner, each group sorted by `Sym`.
  pub(crate) inputs: Box<[InputValueDef]>,
  /// Interface closures, grouped by implementing type.
  pub(crate) interfaces: Box<[TypeId]>,
  /// Union members, grouped by union.
  pub(crate) members: Box<[TypeId]>,
  /// Enum value symbols, grouped by enum, each group sorted.
  pub(crate) enum_values: Box<[Sym]>,
  /// Concatenated possible-object bitsets, [`Schema::possible_words`] words per composite type.
  pub(crate) possible: Box<[u64]>,
  /// How many `u64` words one possible-object bitset occupies.
  pub(crate) possible_words: u32,
  /// Object ordinal to [`TypeId`] — the inverse of [`TypeDef::object_ordinal`].
  pub(crate) objects: Box<[TypeId]>,
  /// Directive definitions, sorted by `Sym`.
  pub(crate) directives: Box<[DirectiveDef]>,
  /// The query, mutation and subscription roots, indexed by [`RootOperation::index`].
  pub(crate) roots: [Option<TypeId>; 3],
  /// Every string draft §4 returns that the schema keeps — descriptions, deprecation reasons,
  /// `specifiedByURL`s and the canonical text of each default — decoded and concatenated. A
  /// [`Text`] addresses it.
  pub(crate) text: Box<str>,
  /// The schema definition's own description.
  pub(crate) description: Text,
  /// One row per row of [`Schema::types`].
  pub(crate) type_meta: Box<[TypeMeta]>,
  /// One row per row of [`Schema::fields`].
  pub(crate) field_meta: Box<[FieldMeta]>,
  /// One row per row of [`Schema::inputs`].
  pub(crate) input_meta: Box<[InputValueMeta]>,
  /// One row per row of [`Schema::enum_values`].
  pub(crate) enum_value_meta: Box<[EnumValueMeta]>,
  /// One row per row of [`Schema::directives`].
  pub(crate) directive_meta: Box<[DirectiveMeta]>,
  /// Aligned with [`Schema::fields`]: over each type's group, that group's positions in the order
  /// the document declared them, the three meta-fields last.
  ///
  /// The tables stay sorted by [`Sym`] for the binary search every lookup is, and draft §4 lists a
  /// type's members in the order the SDL wrote them — the order graphql-js and every SDL printer
  /// reproduce — so the declaration order is a permutation kept beside each group rather than the
  /// order the group is stored in. The four tables after this one are the same thing for theirs.
  pub(crate) field_order: Box<[u32]>,
  /// Aligned with [`Schema::inputs`]: every argument group and input-object field group in
  /// declaration order.
  pub(crate) input_order: Box<[u32]>,
  /// Aligned with [`Schema::enum_values`].
  pub(crate) enum_value_order: Box<[u32]>,
  /// Aligned with [`Schema::interfaces`]: each type's `implements` list as written, where the
  /// group itself is the closure sorted by type id.
  pub(crate) interface_order: Box<[u32]>,
  /// Aligned with [`Schema::directives`]: the document's directives in the order it defined them,
  /// then the specified ones it did not spell out.
  pub(crate) directive_order: Box<[u32]>,
  /// Every declared default's values, each literal one contiguous run: its root, then its values,
  /// children after their parent. [`Schema::default_of`] names each root's position.
  ///
  /// A side table of the defaults alone, rather than a literal on every input row: most input
  /// values declare none. A node's text is a range of the schema's text arena, the canonical text
  /// the row's metadata already names, or for a string a range of [`Schema::default_strings`].
  pub(crate) default_nodes: Box<[default::Node]>,
  /// Each string default's value, decoded, in the order the literals spell them.
  pub(crate) default_strings: Box<str>,
  /// Aligned with [`Schema::inputs`]: each row's default's root in [`Schema::default_nodes`], or
  /// [`NO_DEFAULT`] where the input value declares none.
  pub(crate) default_of: Box<[u32]>,
  /// Per-input-object sparse coercion tables (attention lists and inverse declaration ranks),
  /// absent when the schema declares no input-object fields.
  pub(crate) input_tables: Option<Box<InputObjectTables>>,
}

/// Precomputed input-object field tables kept out of line on [`Schema`] so schemas without input
/// objects pay no allocation and [`Schema`] itself stays compact on hot execution paths.
#[derive(Debug)]
pub(crate) struct InputObjectTables {
  /// Per-type range into [`Self::attention`] for input objects that have at least one required or
  /// defaulted field; empty when no input object in the schema has one.
  pub(crate) attention_of: Box<[Range32]>,
  /// Concatenated positions (into [`Schema::input_fields_of`]) of each input object's required or
  /// defaulted fields, in declaration order.
  pub(crate) attention: Box<[u32]>,
  /// Per-type range into [`Self::field_ranks`] for input objects.
  pub(crate) rank_of: Box<[Range32]>,
  /// Concatenated inverse declaration-order permutations for input-object fields: at offset
  /// `range.start() + at`, holds the declaration-order rank of `input_fields_of(id)[at]`.
  pub(crate) field_ranks: Box<[u32]>,
}

impl Schema {
  // -- names --------------------------------------------------------------------------------

  /// Returns an interned name's bytes.
  ///
  /// # Panics
  ///
  /// If `sym` was issued by a different schema and is out of range here. Symbols are only
  /// meaningful against the schema that produced them.
  #[inline]
  pub fn name_bytes(&self, sym: Sym) -> &[u8] {
    let range = self.spans[sym.get() as usize];
    &self.strings[range.start() as usize..range.end() as usize]
  }

  /// Returns an interned name.
  ///
  /// # Panics
  ///
  /// As [`Schema::name_bytes`].
  #[inline]
  pub fn name(&self, sym: Sym) -> &str {
    // The arena is ASCII by construction: the builder rejects anything outside
    // `/[_A-Za-z][_0-9A-Za-z]*/` before it is interned, so the fallback is unreachable.
    core::str::from_utf8(self.name_bytes(sym)).unwrap_or("")
  }

  /// Resolves source bytes to their symbol, or `None` when the schema never interned that name.
  ///
  /// A miss is the common case on the validation fast path — an undefined field, an undefined
  /// type — and it costs one hash and one probe.
  #[inline]
  pub fn sym(&self, bytes: &[u8]) -> Option<Sym> {
    let strings = &self.strings;
    let spans = &self.spans;
    self.index.get(bytes, |s| {
      let range = spans[s as usize];
      &strings[range.start() as usize..range.end() as usize]
    })
  }

  /// Returns how many distinct names the schema interned.
  #[inline]
  pub fn symbol_count(&self) -> u32 {
    self.spans.len() as u32
  }

  // -- types --------------------------------------------------------------------------------

  /// Returns every type definition, indexed by [`TypeId`].
  #[inline]
  pub fn types(&self) -> &[TypeDef] {
    &self.types
  }

  /// Returns a type definition by id.
  #[inline]
  pub fn type_def(&self, id: TypeId) -> &TypeDef {
    &self.types[id.get() as usize]
  }

  /// Resolves a type name's symbol to its id.
  #[inline]
  pub fn type_of_sym(&self, sym: Sym) -> Option<TypeId> {
    let id = *self.type_of_sym.get(sym.get() as usize)?;
    (id != NOT_A_TYPE).then(|| TypeId::new(id))
  }

  /// Resolves source bytes to a type id and its row.
  #[inline]
  pub fn type_by_name(&self, bytes: &[u8]) -> Option<TypeRef<'_>> {
    let id = self.type_of_sym(self.sym(bytes)?)?;
    Some((id, self.type_def(id)))
  }

  /// Returns the object types, in object-ordinal order.
  #[inline]
  pub fn object_types(&self) -> &[TypeId] {
    &self.objects
  }

  // -- fields and inputs --------------------------------------------------------------------

  /// Returns a type's field group — empty unless the type is composite.
  ///
  /// A union's group holds exactly `__typename`, which is what makes draft 5.3.1's "only
  /// `__typename` may be selected on a union" fall out of the ordinary field lookup instead of
  /// needing a rule of its own.
  #[inline]
  pub fn fields_of(&self, id: TypeId) -> &[FieldDef] {
    let def = self.type_def(id);
    if def.kind().is_composite() {
      def.fields().slice(&self.fields)
    } else {
      &[]
    }
  }

  /// Returns an input object's field group — empty unless the type is an input object.
  #[inline]
  pub fn input_fields_of(&self, id: TypeId) -> &[InputValueDef] {
    let def = self.type_def(id);
    match def.kind() {
      TypeKind::InputObject => def.fields().slice(&self.inputs),
      _ => &[],
    }
  }

  /// Looks a field up on an object or interface type — binary search over the sym-sorted group.
  #[inline]
  pub fn field(&self, id: TypeId, name: Sym) -> Option<&FieldDef> {
    let group = self.fields_of(id);
    group
      .binary_search_by_key(&name.get(), |f| f.name().get())
      .ok()
      .map(|i| &group[i])
  }

  /// Returns how many rows of fields the schema has, over all of its types.
  ///
  /// The index of each [`FieldRow`] is below it. The meta-fields have rows too: `__typename` on
  /// each composite type, and `__schema` and `__type` on the query root.
  #[inline]
  pub fn field_count(&self) -> u32 {
    self.fields.len() as u32
  }

  /// Returns the field at `row`, or `None` for a row that no field of this schema has.
  #[inline]
  pub fn field_at(&self, row: FieldRow) -> Option<&FieldDef> {
    self.fields.get(row.get() as usize)
  }

  /// Looks a field up as [`field`](Self::field) does, and returns its row with it.
  #[inline]
  pub fn field_row(&self, id: TypeId, name: Sym) -> Option<(FieldRow, &FieldDef)> {
    let start = self.type_def(id).fields().start();
    let group = self.fields_of(id);
    group
      .binary_search_by_key(&name.get(), |f| f.name().get())
      .ok()
      .map(|i| (row_in_group(start, i), &group[i]))
  }

  /// Iterates each field of a type with its row, in the order of [`fields_of`](Self::fields_of).
  #[inline]
  pub fn field_rows(&self, id: TypeId) -> impl ExactSizeIterator<Item = (FieldRow, &FieldDef)> {
    let start = self.type_def(id).fields().start();
    self
      .fields_of(id)
      .iter()
      .enumerate()
      .map(move |(at, field)| (row_in_group(start, at), field))
  }

  /// Looks an input-object field up — binary search over the sym-sorted group.
  #[inline]
  pub fn input_field(&self, id: TypeId, name: Sym) -> Option<&InputValueDef> {
    let group = self.input_fields_of(id);
    group
      .binary_search_by_key(&name.get(), |f| f.name().get())
      .ok()
      .map(|i| &group[i])
  }

  /// Returns an argument group named by a [`FieldDef`] or a [`DirectiveDef`].
  #[inline]
  pub fn inputs(&self, args: Range32) -> &[InputValueDef] {
    args.slice(&self.inputs)
  }

  /// Looks an argument up in a group — binary search over the sym-sorted group.
  #[inline]
  pub fn input(&self, args: Range32, name: Sym) -> Option<&InputValueDef> {
    let group = self.inputs(args);
    group
      .binary_search_by_key(&name.get(), |a| a.name().get())
      .ok()
      .map(|i| &group[i])
  }

  /// Returns an enum's value symbols, sorted.
  #[inline]
  pub fn enum_values_of(&self, id: TypeId) -> &[Sym] {
    self.type_def(id).enum_values().slice(&self.enum_values)
  }

  /// Returns whether an enum defines a value — binary search over the sorted group.
  #[inline]
  pub fn has_enum_value(&self, id: TypeId, value: Sym) -> bool {
    self
      .enum_values_of(id)
      .binary_search_by_key(&value.get(), Sym::get)
      .is_ok()
  }

  /// Returns a type's interface closure.
  ///
  /// Draft §3.7 requires every transitively implemented interface to be declared, so in any
  /// schema that builds this is also the declared set.
  #[inline]
  pub fn interfaces_of(&self, id: TypeId) -> &[TypeId] {
    self.type_def(id).interfaces().slice(&self.interfaces)
  }

  /// Returns a union's member types.
  #[inline]
  pub fn members_of(&self, id: TypeId) -> &[TypeId] {
    self.type_def(id).members().slice(&self.members)
  }

  // -- declared defaults --------------------------------------------------------------------

  /// Returns the default an argument declares, as the literal it wrote, or `None` when it declares
  /// none.
  ///
  /// `args` is a [`FieldDef`]'s or a [`DirectiveDef`]'s argument range and `at` a position in
  /// [`Schema::inputs`] of it, so the answer belongs to the row whose [`DefaultKind`] says whether
  /// a default is declared. It is the value draft §6.4.1 gives an argument the request does not
  /// supply.
  #[inline]
  pub fn input_default(&self, args: Range32, at: usize) -> Option<DefaultValue<'_>> {
    self.default_at(*args.slice(&self.default_of).get(at)?)
  }

  /// Returns the default an input object's field declares, as the literal it wrote, or `None`
  /// when it declares none and for every kind but an input object.
  ///
  /// `at` is a position in [`Schema::input_fields_of`]. It is the value draft §3.10's input
  /// coercion gives a field that the value being coerced leaves out.
  ///
  /// # Panics
  ///
  /// As [`Schema::type_meta`].
  #[inline]
  pub fn input_field_default(&self, id: TypeId, at: usize) -> Option<DefaultValue<'_>> {
    let def = self.type_def(id);
    match def.kind() {
      TypeKind::InputObject => self.default_at(*def.fields().slice(&self.default_of).get(at)?),
      _ => None,
    }
  }

  /// The default at a position [`Schema::default_of`] holds: `None` for [`NO_DEFAULT`], and for a
  /// position past the table, which only a handle another schema issued can lead to.
  #[inline]
  fn default_at(&self, index: u32) -> Option<DefaultValue<'_>> {
    match index {
      NO_DEFAULT => None,
      index => Some(DefaultValue {
        schema: self,
        root: self.default_nodes.get(index as usize)?,
      }),
    }
  }

  // -- directives ---------------------------------------------------------------------------

  /// Returns every directive definition, sorted by name symbol.
  #[inline]
  pub fn directives(&self) -> &[DirectiveDef] {
    &self.directives
  }

  /// Looks a directive definition up by name symbol.
  #[inline]
  pub fn directive(&self, name: Sym) -> Option<&DirectiveDef> {
    self
      .directives
      .binary_search_by_key(&name.get(), |d| d.name().get())
      .ok()
      .map(|i| &self.directives[i])
  }

  /// Looks a directive definition up by source bytes.
  #[inline]
  pub fn directive_by_name(&self, bytes: &[u8]) -> Option<&DirectiveDef> {
    self.directive(self.sym(bytes)?)
  }

  // -- roots --------------------------------------------------------------------------------

  /// Returns a root operation type, or `None` when the schema does not define one.
  ///
  /// A `None` query root cannot occur: draft §3.3 requires it and the build refuses without it.
  #[inline]
  pub fn root(&self, operation: RootOperation) -> Option<TypeId> {
    self.roots[operation.index()]
  }

  // -- possible-object bitsets --------------------------------------------------------------

  /// Returns how many `u64` words one possible-object bitset occupies.
  #[inline]
  pub fn possible_words(&self) -> u32 {
    self.possible_words
  }

  /// Returns a composite type's possible-object bitset, or `None` for a non-composite type.
  ///
  /// The bit at index `n` is set when the object type with ordinal `n` is a possible runtime type
  /// of this one: an object's set is a singleton, an interface's is its implementors (transitive),
  /// and a union's is its members.
  #[inline]
  pub fn possible_objects(&self, id: TypeId) -> Option<&[u64]> {
    let start = self.type_def(id).possible_start();
    if start == TypeDef::NONE {
      return None;
    }
    let start = start as usize;
    let end = start + self.possible_words as usize;
    self.possible.get(start..end)
  }

  /// Returns whether two composite types share a possible object type.
  ///
  /// This one word-`AND` per 64 object types is the whole of draft 5.5.2.3 — all four of its
  /// subsections — and it also serves 5.3.2's abstract/concrete parent split.
  #[inline]
  pub fn possible_objects_intersect(&self, a: TypeId, b: TypeId) -> bool {
    match (self.possible_objects(a), self.possible_objects(b)) {
      (Some(a), Some(b)) => a.iter().zip(b.iter()).any(|(x, y)| x & y != 0),
      _ => false,
    }
  }

  /// Iterates a composite type's possible object types, in ordinal order.
  pub fn possible_object_ids(&self, id: TypeId) -> impl Iterator<Item = TypeId> + '_ {
    let words = self.possible_objects(id).unwrap_or(&[]);
    words.iter().enumerate().flat_map(move |(word, bits)| {
      (0..64u32)
        .filter(move |bit| bits & (1u64 << bit) != 0)
        .map(move |bit| self.objects[(word as u32 * 64 + bit) as usize])
    })
  }

  /// Returns whether `object` is a possible runtime type of the composite type `id`.
  #[inline]
  pub fn is_possible_object(&self, id: TypeId, object: TypeId) -> bool {
    let ordinal = self.type_def(object).object_ordinal();
    if ordinal == TypeDef::NONE {
      return false;
    }
    match self.possible_objects(id) {
      Some(words) => {
        let word = (ordinal / 64) as usize;
        words
          .get(word)
          .is_some_and(|bits| bits & (1u64 << (ordinal % 64)) != 0)
      }
      None => false,
    }
  }

  // -- what draft §4 returns beyond the shape -----------------------------------------------
  //
  // Every `*_meta*` accessor is row for row with the table accessor of the same name, and every
  // `*_order*` one lists positions into that same slice in the order the document wrote them. The
  // tables themselves stay sorted by symbol, for the binary search every lookup above is.

  /// Reads a [`Text`] out of this schema's text arena: `None` for [`Text::NONE`].
  ///
  /// The arena is UTF-8 because the build refuses any text that is not, as
  /// `SchemaErrorKind::UnreadableText` — named rather than linked, because this module is also
  /// compiled standalone by `smear-noatomic`, which has no error vocabulary to resolve the link
  /// against — so reading it is infallible.
  ///
  /// A handle another schema issued reads whatever this arena holds at its offsets, or `None` where
  /// they fall outside it or inside a character: like a [`Sym`], a handle means something only to
  /// the schema that issued it.
  #[inline]
  pub fn text(&self, text: Text) -> Option<&str> {
    text.slice(&self.text)
  }

  /// Returns the description the `schema` definition carries: draft §4's `__Schema.description`.
  #[inline]
  pub fn description(&self) -> Option<&str> {
    self.text(self.description)
  }

  /// Returns a type's description and `@specifiedBy`, the row beside [`Schema::type_def`]'s.
  ///
  /// # Panics
  ///
  /// If `id` was issued by a different schema and is out of range here, as [`Schema::type_def`]
  /// does.
  #[inline]
  pub fn type_meta(&self, id: TypeId) -> &TypeMeta {
    &self.type_meta[id.get() as usize]
  }

  /// Returns a scalar's `specifiedByURL` — the `url` its `@specifiedBy` names — and `None` for a
  /// scalar without one and for every other kind.
  ///
  /// # Panics
  ///
  /// As [`Schema::type_meta`].
  #[inline]
  pub fn specified_by_url(&self, id: TypeId) -> Option<&str> {
    self.text(self.type_meta(id).specified_by())
  }

  /// Returns a type's field metadata, row for row with [`Schema::fields_of`].
  #[inline]
  pub fn field_meta_of(&self, id: TypeId) -> &[FieldMeta] {
    let def = self.type_def(id);
    if def.kind().is_composite() {
      def.fields().slice(&self.field_meta)
    } else {
      &[]
    }
  }

  /// Returns a type's fields in the order the document declared them, as positions into
  /// [`Schema::fields_of`]. The three meta-fields come last.
  #[inline]
  pub fn field_order_of(&self, id: TypeId) -> &[u32] {
    let def = self.type_def(id);
    if def.kind().is_composite() {
      def.fields().slice(&self.field_order)
    } else {
      &[]
    }
  }

  /// Iterates a type's fields in declaration order, each beside its metadata.
  pub fn fields_in_order(&self, id: TypeId) -> impl Iterator<Item = (&FieldDef, &FieldMeta)> + '_ {
    ordered(
      self.field_order_of(id),
      self.fields_of(id),
      self.field_meta_of(id),
    )
  }

  /// Returns an input object's field metadata, row for row with [`Schema::input_fields_of`].
  #[inline]
  pub fn input_field_meta_of(&self, id: TypeId) -> &[InputValueMeta] {
    let def = self.type_def(id);
    match def.kind() {
      TypeKind::InputObject => def.fields().slice(&self.input_meta),
      _ => &[],
    }
  }

  /// Returns an input object's fields in the order the document declared them, as positions into
  /// [`Schema::input_fields_of`].
  #[inline]
  pub fn input_field_order_of(&self, id: TypeId) -> &[u32] {
    let def = self.type_def(id);
    match def.kind() {
      TypeKind::InputObject => def.fields().slice(&self.input_order),
      _ => &[],
    }
  }

  /// Returns the positions (into [`Schema::input_fields_of`]) of an input object's fields that
  /// need attention when absent — every field with a declared default and every non-null field
  /// without one — in the order the document declared them.
  ///
  /// Empty for every kind but an input object, and for input objects whose fields are all nullable
  /// without defaults. Allocation-free.
  ///
  /// # Panics
  ///
  /// As [`Schema::type_meta`].
  #[inline]
  pub fn input_field_required_or_defaulted_of(&self, id: TypeId) -> &[u32] {
    let def = self.type_def(id);
    match def.kind() {
      TypeKind::InputObject => match self.input_tables.as_deref() {
        Some(tables) => match tables.attention_of.get(id.get() as usize) {
          Some(range) => range.slice(&tables.attention),
          None => &[],
        },
        None => &[],
      },
      _ => &[],
    }
  }

  /// Returns the declaration-order rank (`0..fields.len()`) of an input object's field at
  /// position `at` in [`Schema::input_fields_of`], or `None` for any non-input-object type or an
  /// out-of-range `at`.
  ///
  /// The inverse of [`Schema::input_field_order_of`], read in `O(1)` without allocation.
  ///
  /// # Panics
  ///
  /// As [`Schema::type_meta`].
  #[inline]
  pub fn input_field_rank(&self, id: TypeId, at: usize) -> Option<u32> {
    let def = self.type_def(id);
    match def.kind() {
      TypeKind::InputObject => {
        let tables = self.input_tables.as_deref()?;
        let range = tables.rank_of.get(id.get() as usize)?;
        range.slice(&tables.field_ranks).get(at).copied()
      }
      _ => None,
    }
  }

  /// Iterates an input object's fields in declaration order, each beside its metadata.
  pub fn input_fields_in_order(
    &self,
    id: TypeId,
  ) -> impl Iterator<Item = (&InputValueDef, &InputValueMeta)> + '_ {
    ordered(
      self.input_field_order_of(id),
      self.input_fields_of(id),
      self.input_field_meta_of(id),
    )
  }

  /// Returns the metadata of an argument group named by a [`FieldDef`] or a [`DirectiveDef`], row
  /// for row with [`Schema::inputs`].
  #[inline]
  pub fn input_meta(&self, args: Range32) -> &[InputValueMeta] {
    args.slice(&self.input_meta)
  }

  /// Returns an argument group in the order the document declared it, as positions into
  /// [`Schema::inputs`].
  #[inline]
  pub fn input_order(&self, args: Range32) -> &[u32] {
    args.slice(&self.input_order)
  }

  /// Iterates an argument group in declaration order, each beside its metadata.
  pub fn inputs_in_order(
    &self,
    args: Range32,
  ) -> impl Iterator<Item = (&InputValueDef, &InputValueMeta)> + '_ {
    ordered(
      self.input_order(args),
      self.inputs(args),
      self.input_meta(args),
    )
  }

  /// Returns an enum's value metadata, row for row with [`Schema::enum_values_of`].
  #[inline]
  pub fn enum_value_meta_of(&self, id: TypeId) -> &[EnumValueMeta] {
    self.type_def(id).enum_values().slice(&self.enum_value_meta)
  }

  /// Returns an enum's values in the order the document declared them, as positions into
  /// [`Schema::enum_values_of`].
  #[inline]
  pub fn enum_value_order_of(&self, id: TypeId) -> &[u32] {
    self
      .type_def(id)
      .enum_values()
      .slice(&self.enum_value_order)
  }

  /// Iterates an enum's values in declaration order, each beside its metadata.
  pub fn enum_values_in_order(
    &self,
    id: TypeId,
  ) -> impl Iterator<Item = (Sym, &EnumValueMeta)> + '_ {
    ordered(
      self.enum_value_order_of(id),
      self.enum_values_of(id),
      self.enum_value_meta_of(id),
    )
    .map(|(value, meta)| (*value, meta))
  }

  /// Returns a type's `implements` list in the order the document wrote it, as positions into
  /// [`Schema::interfaces_of`] — which is the same set sorted by type id.
  #[inline]
  pub fn interface_order_of(&self, id: TypeId) -> &[u32] {
    self.type_def(id).interfaces().slice(&self.interface_order)
  }

  /// Iterates a type's interfaces in the order its `implements` list wrote them.
  pub fn interfaces_in_order(&self, id: TypeId) -> impl Iterator<Item = TypeId> + '_ {
    let interfaces = self.interfaces_of(id);
    self
      .interface_order_of(id)
      .iter()
      .filter_map(move |&at| interfaces.get(at as usize).copied())
  }

  /// Returns the directive metadata, row for row with [`Schema::directives`].
  #[inline]
  pub fn directive_meta(&self) -> &[DirectiveMeta] {
    &self.directive_meta
  }

  /// Returns the directive definitions in the order they were defined, as positions into
  /// [`Schema::directives`]: the document's own first, then each specified directive it did not
  /// spell out.
  #[inline]
  pub fn directive_order(&self) -> &[u32] {
    &self.directive_order
  }

  /// Iterates the directive definitions in definition order, each beside its metadata.
  pub fn directives_in_order(&self) -> impl Iterator<Item = (&DirectiveDef, &DirectiveMeta)> + '_ {
    ordered(
      &self.directive_order,
      &self.directives,
      &self.directive_meta,
    )
  }
}

/// The row of the field at position `at` of the group that begins at `start`.
///
/// The builder refuses a schema of more than `u32::MAX` rows of fields, so for a position in a
/// group neither the narrowing nor the sum can overflow, and no field's row is `u32::MAX`.
#[inline]
const fn row_in_group(start: u32, at: usize) -> FieldRow {
  FieldRow::new(start + at as u32)
}

/// One group's rows beside their metadata, in the order an order table lists them.
///
/// Positions the group does not hold are skipped rather than indexed: every table is built as one
/// permutation per group, so none is skipped on a schema this crate built, and the accessors above
/// stay total over a handle that was not.
fn ordered<'a, T, M>(
  order: &'a [u32],
  rows: &'a [T],
  meta: &'a [M],
) -> impl Iterator<Item = (&'a T, &'a M)> + 'a {
  order
    .iter()
    .filter_map(move |&at| Some((rows.get(at as usize)?, meta.get(at as usize)?)))
}

// The static facts the whole design rests on, checked by the compiler rather than argued. A
// `Cell`, an `Rc` or a raw pointer anywhere in the tables would fail this. `DefaultValue` is named
// on its own because a resolver is handed one: a view that borrows the schema, so it is
// `Send + Sync` as the schema is.
const _: () = {
  const fn assert_send_sync<T: Send + Sync>() {}
  let _ = assert_send_sync::<Schema>;
  let _ = assert_send_sync::<TypeDef>;
  let _ = assert_send_sync::<PackedType>;
  let _ = assert_send_sync::<DefaultValue<'static>>;
};
