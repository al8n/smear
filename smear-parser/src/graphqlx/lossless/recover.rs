//! Recovery: a grammar error becomes a diagnostic and, where there is anything to attribute, an
//! `Error` node; the parse then continues. `finish` gap-tiles anything left uncovered, so text
//! fidelity holds regardless.
//!
//! # What is here and what is in the substrate
//!
//! Everything below is **table**: the head sets an "expected one of" diagnostic names, this
//! dialect's balanced pairs, and its restart predicate. The *logic* — report, skip,
//! attribute, guarantee progress — is [`crate::lossless::recover`]'s, shared with GraphQL, and its
//! module docs carry the reasoning about `sync_balanced`'s two no-progress cases and the
//! termination rule that follows from them.
//!
//! # The one place this dialect's tables genuinely differ: `<>` is a fourth balanced pair
//!
//! GraphQL's `delimiters` classifier has three pairs. GraphQLx's has four, because its lexer
//! depth-counts `<` and `>` alongside the other three (`increase_recursion!` / `decrease_recursion!`
//! on `b'<'` and `b'>'`, `smear-lexer/src/graphqlx/syntactic/mod.rs:807-814`). Without the fourth
//! pair a recovery inside `type T<A` would treat the `<` as neutral and the *first* `>` it met at
//! any nesting as an ordinary token, so a skip that started inside a generic list would run past
//! the list's own closer. The pair is not decoration: it is what makes recovery inside the whole
//! generics area terminate where the grammar does.
//!
//! The wrappers at the bottom exist so a production still writes
//! `unexpected::<Src, Ctx>(inp, VALUE_HEADS)` rather than a five-argument call naming this
//! dialect's tables at every site. They add no behaviour, exactly as `trivia.rs`'s do — with the
//! two a module's body adds to the set: `skip_mod_junk` is the substrate's report followed by its
//! resync, one call where the body would write two, and `skip_one` is the one-token step every
//! helper there falls back to, spelled where a loop can take it by itself.

use smear_lexer::graphqlx::lossless::{LosslessToken, LosslessTokenKind as Kind};
use tokora::{
  SimpleSpan,
  cache::{Cache as _, PeekedTokenExt as _},
  error::{UnclosedAngle, UnclosedBrace, UnclosedBracket, UnclosedParen},
  input::Balance,
  span::Spanned,
  utils::{
    DowncastRef,
    typenum::{U2, U3, U4, U5},
  },
};

use crate::graphqlx::{GraphQLx, kinds::SyntaxKind as K};

crate::lossless::directive_location_predicate!(smear_lexer::graphqlx::ContextualKeyword);

use super::{
  FromLeadingSeparator, GraphqlxLosslessLexer, GraphqlxLosslessToken, Keyword,
  trivia::{expect, kind_of, peek_as, peek_kind},
};
use crate::lossless::recover::keyword_of;

/// The comparisons the frontier's lookups make, read by this crate's own tests, which hold them
/// linear in the length of a list. Thread-local, as `relex` is.
#[cfg(all(test, feature = "std"))]
pub(crate) mod compares {
  use core::cell::Cell;

  std::thread_local! {
    static COMPARED: Cell<usize> = const { Cell::new(0) };
  }

  /// Counts one comparison of a frontier lookup.
  pub(crate) fn bump() {
    COMPARED.with(|compared| compared.set(compared.get() + 1));
  }

  /// The comparisons of frontier lookups on this thread since the last take.
  pub(crate) fn take() -> usize {
    COMPARED.with(|compared| compared.replace(0))
  }
}

/// What the probes on this layer's input lex again, read by this crate's own tests: each
/// look-ahead and each speculation it gives back records the source it read past the lexer's
/// frontier, from where the frontier stood to where it stopped, which the parse then lexes a
/// second time. `the_probes_lex_each_token_at_most_twice` holds every valid text to one such read
/// over any token, within the bound its doc states. Thread-local, as `item_end` is, so that each
/// reading belongs to the parses of the test that made it.
#[cfg(all(test, feature = "std"))]
pub(crate) mod relex {
  use core::cell::RefCell;
  use std::vec::Vec;

  std::thread_local! {
    static READ: RefCell<Vec<(&'static str, usize, usize)>> = const { RefCell::new(Vec::new()) };
  }

  /// Records that a probe at `site` read the source from `from` to `to` past the frontier and gave
  /// it back.
  pub(crate) fn record(site: &'static str, from: usize, to: usize) {
    if to > from {
      READ.with(|read| read.borrow_mut().push((site, from, to)));
    }
  }

  /// What the probes read past the frontier on this thread since the last take.
  pub(crate) fn take() -> Vec<(&'static str, usize, usize)> {
    READ.with(|read| core::mem::take(&mut *read.borrow_mut()))
  }
}

/// The token kinds a `Value` may begin with — what an "expected a value" diagnostic names.
///
/// `true`, `false`, `null`, `set` and `map` are `Identifier`s to the lexer, so none of them needs
/// an entry of its own; the value dispatcher separates them on their spelling, not on their kind.
///
/// **`Tilde`, `DotDot`, `Caret` and `Char` are here and are not in GraphQL's set.** A root's sigil
/// opens a rooted enum value (`^::ns::Colour`), and a `char` literal is a value of its own, two
/// value heads this dialect has and the other does not. `PathSeparator` is not: a `::` only joins,
/// so no value starts with one.
pub(crate) const VALUE_HEADS: &[Kind] = &[
  Kind::Dollar,
  Kind::Int,
  Kind::Float,
  Kind::InlineString,
  Kind::BlockString,
  Kind::Char,
  Kind::LBracket,
  Kind::LBrace,
  Kind::Identifier,
  Kind::Tilde,
  Kind::DotDot,
  Kind::Caret,
];

/// The token kinds a `Value[Const]` may begin with — [`VALUE_HEADS`] without the `$`.
///
/// `VariableValue` is not a production of `Value[Const]` at all, so a const position expects
/// everything a value position does *except* a variable. The two sets are written out rather than
/// filtered because both are consumed as `&'static [Kind]`, and a `const fn` filter over a slice
/// cannot produce one.
pub(crate) const CONST_VALUE_HEADS: &[Kind] = &[
  Kind::Int,
  Kind::Float,
  Kind::InlineString,
  Kind::BlockString,
  Kind::Char,
  Kind::LBracket,
  Kind::LBrace,
  Kind::Identifier,
  Kind::Tilde,
  Kind::DotDot,
  Kind::Caret,
];

/// The token kinds an `ObjectField` may begin with.
///
/// A field's key is a plain [`Name`](crate::graphqlx::kinds::SyntaxKind::Name), **not** a path:
/// `graphqlx/syntactic/value.rs`'s `object_field` is `name then_ignore(colon) then(value)`. Only
/// the *value* side widened.
pub(crate) const OBJECT_FIELD_HEADS: &[Kind] = &[Kind::Identifier];

/// The token kinds a `Type` may begin with — **five**, against GraphQL's two.
///
/// A path's name, one of its root sigils `~`, `..` and `^`, or a list type's `[`
/// (`graphqlx/syntactic/ty.rs:38-49`). The `!` is not among them: it is a *suffix* folded into the
/// node it follows, so no type reference ever starts with one, and a `!` in head position is
/// exactly the mistake this set names. Nor is `::`, which only joins two segments.
pub(crate) const TYPE_HEADS: &[Kind] = &[
  Kind::Identifier,
  Kind::Tilde,
  Kind::DotDot,
  Kind::Caret,
  Kind::LBracket,
];

/// The token kinds a `Path` — and therefore a `TypePath` — may begin with: a name, or one of the
/// three root sigils.
pub(crate) const PATH_HEADS: &[Kind] = &[Kind::Identifier, Kind::Tilde, Kind::DotDot, Kind::Caret];

/// The token kinds an `Argument` may begin with.
///
/// An argument's key is a plain [`Name`](crate::graphqlx::kinds::SyntaxKind::Name), the same
/// ruling [`OBJECT_FIELD_HEADS`] records: `graphqlx/syntactic/argument/mod.rs`'s `argument` is
/// `take_argument_name then_ignore(colon) then(value)`, so only the value side widened.
pub(crate) const ARGUMENT_HEADS: &[Kind] = &[Kind::Identifier];

/// The token kinds a `Selection` may begin with.
pub(crate) const SELECTION_HEADS: &[Kind] = &[Kind::Identifier, Kind::Spread];

/// The token kinds that may follow a `...` — **six**, against GraphQL's three.
///
/// The three root sigils are the extra ones and they are a whole arm rather than a wider name: a
/// `...` before `~`, `..` or `^` opens a rooted fragment spread
/// (`graphqlx/syntactic/selection/mod.rs:459-462`).
pub(crate) const SPREAD_TAIL_HEADS: &[Kind] = &[
  Kind::Identifier,
  Kind::Tilde,
  Kind::DotDot,
  Kind::Caret,
  Kind::At,
  Kind::LBrace,
];

/// The token kinds a `TypeCondition` may begin with.
///
/// `on` is an `Identifier` to the lexer, and the type after it is a
/// [`TypePath`](crate::graphqlx::kinds::SyntaxKind::TypePath) rather than GraphQL's bare named
/// type — so a root's sigil is a head here and is not one in GraphQL's set.
pub(crate) const TYPE_CONDITION_HEADS: &[Kind] =
  &[Kind::Identifier, Kind::Tilde, Kind::DotDot, Kind::Caret];

/// The token kinds a `VariableDefinition` may begin with.
///
/// **Three, against GraphQL's one.** Divergence 12: a GraphQLx variable definition may carry a
/// leading description (`graphqlx/syntactic/executable/mod.rs:343-346`), so the two string kinds
/// are heads here and the `$` is only the most common one.
pub(crate) const VARIABLE_DEFINITION_HEADS: &[Kind] =
  &[Kind::InlineString, Kind::BlockString, Kind::Dollar];

/// The token kinds an `ExecutableDefinition` may begin with: a description, the shorthand's `{`,
/// or one of the four keyword spellings, all of which are `Identifier`s.
pub(crate) const EXECUTABLE_DEFINITION_HEADS: &[Kind] = &[
  Kind::InlineString,
  Kind::BlockString,
  Kind::LBrace,
  Kind::Identifier,
];

/// The token kinds a bare `Name` position admits — an operation's name, a generic parameter, a
/// fragment's name, a directive location.
pub(crate) const NAME_HEADS: &[Kind] = &[Kind::Identifier];

/// The token kinds an operation type may begin with.
///
/// [`NAME_HEADS`]'s set under its own name: `query`, `mutation` and `subscription` are ordinary
/// identifiers, so the *kind* answers nothing and only a spelling test can — which is why the
/// diagnostic naming this set is always accompanied by one.
pub(crate) const OPERATION_TYPE_HEADS: &[Kind] = &[Kind::Identifier];

/// The token kinds a described SDL member may begin with: its description, or its own name.
pub(crate) const DESCRIBED_MEMBER_HEADS: &[Kind] =
  &[Kind::InlineString, Kind::BlockString, Kind::Identifier];

/// The token kinds that may follow a description on a definition: the keyword that opens the
/// described definition, and nothing else.
///
/// Every alternative carrying a `Description?` opens with a keyword — an `Identifier` to the
/// lexer. The one that does not is the shorthand `OperationDefinition : SelectionSet`, which is
/// why this set excludes the `{` that [`EXECUTABLE_DEFINITION_HEADS`] admits.
pub(crate) const DESCRIBED_DEFINITION_HEADS: &[Kind] = &[Kind::Identifier];

/// The token kinds a type-system definition may begin with — a description, or one of the eight
/// keyword spellings, all of which are `Identifier`s.
pub(crate) const TYPE_SYSTEM_DEFINITION_HEADS: &[Kind] =
  &[Kind::InlineString, Kind::BlockString, Kind::Identifier];

/// The `{` a schema definition's root-operation block must open with.
pub(crate) const ROOT_OPERATION_TYPES_HEADS: &[Kind] = &[Kind::LBrace];

/// The `{` a fields or input-fields block must open with — divergence 16's expectation, at the
/// three definition sites where a present `where` makes the block mandatory.
pub(crate) const FIELDS_BLOCK_HEADS: &[Kind] = &[Kind::LBrace];

/// The token kinds a mixed document entry may begin with: a description, a `use` item, an
/// extension, a definition keyword, or the shorthand operation's `{`.
pub(crate) const DEFINITION_HEADS: &[Kind] = &[
  Kind::InlineString,
  Kind::BlockString,
  Kind::LBrace,
  Kind::Identifier,
];

/// The token kinds an executable-document entry may begin with.
pub(crate) const EXECUTABLE_ENTRY_HEADS: &[Kind] = &[
  Kind::InlineString,
  Kind::BlockString,
  Kind::LBrace,
  Kind::Identifier,
];

/// The token kinds a type-system-document entry may begin with — no `{`, the shorthand operation
/// not being a type-system definition.
pub(crate) const TYPE_SYSTEM_ENTRY_HEADS: &[Kind] =
  &[Kind::InlineString, Kind::BlockString, Kind::Identifier];

/// The token kinds a type-system extension's shape keyword may be.
pub(crate) const TYPE_EXTENSION_HEADS: &[Kind] = &[Kind::Identifier];

/// The token kinds an extension's tail may begin with — the "at least one component" report.
///
/// Every one of `syntactic/`'s eight extension tails refuses an empty tail: seven through a
/// `(None, None, …) => Err` arm, and a directive extension by requiring its directives outright. A
/// bare `extend type T` re-prints as valid text, so the verdict is the only witness the rule has.
pub(crate) const EXTENSION_TAIL_HEADS: &[Kind] =
  &[Kind::At, Kind::LBrace, Kind::Equal, Kind::Identifier];

/// The token kinds that may follow `use`: a path's name, a root's sigil, or the inline string a
/// source is.
pub(crate) const USE_TREE_HEADS: &[Kind] = &[
  Kind::Identifier,
  Kind::Tilde,
  Kind::DotDot,
  Kind::Caret,
  Kind::InlineString,
];

/// The token kinds a use tree's `::`, or a bare root, continues into: a name, the glob `*`, or a
/// group's `{`.
pub(crate) const USE_SCOPE_HEADS: &[Kind] = &[Kind::Identifier, Kind::Asterisk, Kind::LBrace];

/// The token kinds a tree inside a group may begin with: a name, and nothing else — no root and no
/// string source.
pub(crate) const USE_MEMBER_HEADS: &[Kind] = &[Kind::Identifier];

/// The one token kind a string source may be.
///
/// **Inline only.** `graphqlx/syntactic/use_tree.rs` reads a source through `inline_string_value`,
/// so a block string is a grammar error there even though the node above it is a `StringValue`
/// either way.
pub(crate) const USE_SOURCE_HEADS: &[Kind] = &[Kind::InlineString];

/// What may follow a `use` item's glob or group: nothing of the item's own. The item ends there,
/// so an `as` after one is reported against no head at all.
pub(crate) const USE_ITEM_END_HEADS: &[Kind] = &[];

/// The `{` a module's body must open with, after its name.
///
/// Required: an empty body is written `{}`, and a module with no braces at all is a grammar error
/// in both suites.
pub(crate) const MOD_BODY_HEADS: &[Kind] = &[Kind::LBrace];

/// The token kinds an item of a module's body may begin with: a description, or the keyword of a
/// `use` item, a module, a type-system definition or an extension — all `Identifier`s.
///
/// The set a type-system document's entry admits, under its own name, because what it names is a
/// different position: inside a body a `}` ends the run, and an executable definition's keyword
/// starts no item at all.
pub(crate) const MOD_ITEM_HEADS: &[Kind] =
  &[Kind::InlineString, Kind::BlockString, Kind::Identifier];

/// The `=` a union's members must open with — divergence 17's expectation, which is `Equal` and
/// **not** `LBrace`: a union's `where` requires the members *before* it where an object's requires
/// the block *after* it.
pub(crate) const UNION_MEMBERS_HEADS: &[Kind] = &[Kind::Equal];

/// The `)` a parenthesised list closes with: what such a list reports as expected where it stops
/// short of one, at a `}` that belongs to a block around it. See [`closes_enclosing_block`].
pub(crate) const PARENS_CLOSER_HEADS: &[Kind] = &[Kind::RParen];

/// The `]` a list type or a list value closes with, reported as [`PARENS_CLOSER_HEADS`] is.
pub(crate) const LIST_CLOSER_HEADS: &[Kind] = &[Kind::RBracket];

/// The `>` a generic list closes with, reported as [`PARENS_CLOSER_HEADS`] is.
pub(crate) const ANGLE_CLOSER_HEADS: &[Kind] = &[Kind::RAngle];

/// The two brackets a typed form opens with after its type path: `{` for a typed object and `(`
/// for a typed value. What a schema value reports as expected where type arguments are followed by
/// neither.
pub(crate) const TYPED_FORM_HEADS: &[Kind] = &[Kind::LBrace, Kind::LParen];

/// The `}` a `const { … }` block closes with: what its body reports as expected where something
/// ended the expression without being the block's own, a `,` among them. A set, a map, an object
/// and a typed object inside a block report the same where something ended a member without being
/// their own.
pub(crate) const BRACE_CLOSER_HEADS: &[Kind] = &[Kind::RBrace];

/// What may begin a term inside a `const { … }` block, what a missing operand is reported through:
/// a prefix operator, `-` or `!`, and an operand's heads, the scalars' tokens, a prefixed string
/// and a `char` literal, a name, a root's sigil, the `(` of a parenthesis, the `[` of a list and
/// the `{` of an object. A number carries no sign there, so a `-` is the prefix operator; and no
/// variable begins a term, as in a constant position.
///
/// Read by no test of contents: a report through it renders no expectation. [`begins_block_operand`]
/// is the junk skip's own question, and leaves the two prefix operators out.
pub(crate) const BLOCK_OPERAND_HEADS: &[Kind] = &[
  Kind::Minus,
  Kind::Bang,
  Kind::Int,
  Kind::Float,
  Kind::InlineString,
  Kind::BlockString,
  Kind::Char,
  Kind::PrefixedString,
  Kind::Identifier,
  Kind::Tilde,
  Kind::DotDot,
  Kind::Caret,
  Kind::LParen,
  Kind::LBracket,
  Kind::LBrace,
];

/// What may follow an operand inside a `const { … }` block and go on with the expression: one of
/// the ten operators, or a `,`. A report through this set renders as
/// [`OperatorOrSeparator`](crate::graphqlx::error::Expectation::OperatorOrSeparator), which no other
/// set of this module has the contents of.
pub(crate) const OPERATOR_OR_SEPARATOR_HEADS: &[Kind] = &[
  Kind::Asterisk,
  Kind::Slash,
  Kind::Percent,
  Kind::Plus,
  Kind::Minus,
  Kind::Shl,
  Kind::Shr,
  Kind::Ampersand,
  Kind::Caret,
  Kind::Pipe,
  Kind::Separator,
];

/// The two tokens a `const { … }` block opens with, `const` and `{`: what a schema position offers
/// where its value would be an expression. A report through this set renders as
/// [`ConstBlock`](crate::graphqlx::error::Expectation::ConstBlock), which no other set of this module
/// has the contents of.
pub(crate) const CONST_BLOCK_HEADS: &[Kind] = &[Kind::Identifier, Kind::LBrace];

/// The `:` between an object field's name and its value: what a field inside a block reports where
/// the `:` is missing, since the field reads it rather than expects it. A report through this set
/// renders as [`Colon`](crate::graphqlx::error::Expectation::Colon), as a declined `expect` of the
/// `:` does, and no other set of this module has the contents of.
pub(crate) const COLON_HEADS: &[Kind] = &[Kind::Colon];

/// The `=>` between a map entry's key and its value, reported as [`COLON_HEADS`] is, and rendering
/// as [`FatArrow`](crate::graphqlx::error::Expectation::FatArrow).
pub(crate) const FAT_ARROW_HEADS: &[Kind] = &[Kind::FatArrow];

/// A `const { … }` block around a typed object at an item's end, `const` and `{`, what a constant's
/// value and a definition's default report where a `{` follows the path at their top: no typed object
/// may stand at an item's end. A report through this set renders as
/// [`BlockAtItemEnd`](crate::graphqlx::error::Expectation::BlockAtItemEnd).
///
/// The `{` is named twice so that no other set of this module has these contents: a set is read by
/// what it holds, and [`CONST_BLOCK_HEADS`] holds the two tokens once each.
pub(crate) const ITEM_END_BLOCK_HEADS: &[Kind] = &[Kind::Identifier, Kind::LBrace, Kind::LBrace];

/// The next item, what an object or an input object reports where an `=` follows its body: the
/// default of either is derived from its fields. A report through this set renders as
/// [`DerivedDefault`](crate::graphqlx::error::Expectation::DerivedDefault).
///
/// The `=` is named twice so that no other set of this module has these contents: a set is read by
/// what it holds, and [`UNION_MEMBERS_HEADS`] holds the `=` once, rendering nothing.
pub(crate) const DERIVED_DEFAULT_HEADS: &[Kind] = &[Kind::Equal, Kind::Equal];

/// The `:` after a constant's name, what a constant reports where a `<` follows its name: a
/// constant takes no type parameter. A report through this set renders as
/// [`ConstantColon`](crate::graphqlx::error::Expectation::ConstantColon).
///
/// The `:` is named twice so that no other set of this module has these contents: a set is read by
/// what it holds, and [`COLON_HEADS`] holds the `:` once.
pub(crate) const CONSTANT_COLON_HEADS: &[Kind] = &[Kind::Colon, Kind::Colon];

/// The `=` before a constant's value, what a constant reports where its `=` is missing. A report
/// through this set renders as [`Equal`](crate::graphqlx::error::Expectation::Equal), as a declined
/// `expect` of the `=` does.
///
/// The `=` is named three times so that no other set of this module has these contents: a set is
/// read by what it holds, [`UNION_MEMBERS_HEADS`] holds the `=` once and renders nothing, and
/// [`DERIVED_DEFAULT_HEADS`] holds it twice.
pub(crate) const EQUAL_HEADS: &[Kind] = &[Kind::Equal, Kind::Equal, Kind::Equal];

/// The `{` a set's or a map's members open with after its `!`: what one inside a block reports
/// where the `{` is missing, since the form reads it rather than expects it. A report through this
/// set renders as [`LBrace`](crate::graphqlx::error::Expectation::LBrace), as a declined `expect` of
/// the `{` does.
///
/// The `{` is named twice so that no other set of this module has these contents. A set is read by
/// what it holds, and three others hold the `{` alone and render with no expectation: a module's
/// body, a schema's operation types and a definition's fields, whose messages stay as they are.
pub(crate) const COLLECTION_BODY_HEADS: &[Kind] = &[Kind::LBrace, Kind::LBrace];

/// What the productions around one inside a `const { … }` block read next, as far out as the
/// nearest production delimited by braces: a set over `,`, `=>`, `)`, `]`, `>` and `:`, and the ten
/// binary operators' tokens as one.
///
/// Inside a block every token is an operand's, a delimiter, or junk, and each delimiter is the
/// next read of exactly one production. A brace-delimited production — the block, an object, a
/// typed object, a set and a map — ends at its own `}` or at the end of input, so nothing outside
/// it reads past it, and the set its inside is handed starts again: [`Owners::MEMBERS`], the `,`
/// its members are separated by, with the `=>` beside it while a map entry's key is read. Every
/// other production adds what it reads itself: a parenthesis and a typed value their `)`, a list
/// its `]` and its `,`, type arguments their `>`, and a list type its `]`. A field reading on to
/// its `:` adds that `:`. A production that is not brace-delimited leaves a token of the set it was
/// handed to the production that reads it, and reports its own closer missing in front of it; the
/// innermost production that reads a token takes it, so a list reads its own `,` and `]` before it
/// asks the set.
///
/// The operators are an expression's own, and only an operand's junk is handed them, through
/// [`with_operators`](Self::with_operators): the run where an operand stands stops in front of the
/// operator after it, which the expression reads next. No production an operand reads is handed
/// them, since inside a parenthesis or a list the operators are that inner expression's.
///
/// `Copy` and passed by value, one byte, so handing it down costs what the `&'static [Kind]` it
/// replaces did, which held the caller's delimiter and no one else's.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub(crate) struct Owners(u8);

impl Owners {
  /// What the expression a block holds is handed: nothing, since the block's `}` ends it and it has
  /// no members.
  pub(crate) const NONE: Self = Self(0);

  /// What a member of an object, a typed object, a set or a map is handed: the `,` between two.
  pub(crate) const MEMBERS: Self = Self(Self::bit(Kind::Separator));

  /// The one bit the ten binary operators' tokens share.
  const OPERATORS: u8 = 1 << 6;

  /// The one bit `kind` has in the set, or none for a kind no production around another reads.
  const fn bit(kind: Kind) -> u8 {
    match kind {
      Kind::Separator => 1,
      Kind::FatArrow => 1 << 1,
      Kind::RParen => 1 << 2,
      Kind::RBracket => 1 << 3,
      Kind::RAngle => 1 << 4,
      Kind::Colon => 1 << 5,
      Kind::Asterisk
      | Kind::Slash
      | Kind::Percent
      | Kind::Plus
      | Kind::Minus
      | Kind::Shl
      | Kind::Shr
      | Kind::Ampersand
      | Kind::Caret
      | Kind::Pipe => Self::OPERATORS,
      _ => 0,
    }
  }

  /// This set and `kind`, which the production handing the set down reads next.
  #[inline]
  pub(crate) const fn with(self, kind: Kind) -> Self {
    Self(self.0 | Self::bit(kind))
  }

  /// This set and the ten binary operators' tokens: what an operand's junk is handed, so that its
  /// run stops in front of the operator the expression reads next.
  #[inline]
  pub(crate) const fn with_operators(self) -> Self {
    Self(self.0 | Self::OPERATORS)
  }

  /// Whether a production around the one holding this set reads `kind` next.
  #[inline]
  pub(crate) const fn owns(self, kind: Kind) -> bool {
    self.0 & Self::bit(kind) != 0
  }
}

/// Whether `kind` begins an operand inside a `const { … }` block: the operand heads of
/// [`BLOCK_OPERAND_HEADS`], without its two prefix operators, and the `$` of a variable, which a
/// block reports and still builds.
///
/// A run of junk stops in front of an operand and not in front of a `-` or a `!`: after an
/// expression has ended, a prefix operator taken alone would only be reported again by the block's
/// body, so `1 @ -2` is two reports and not three.
#[inline]
pub(crate) const fn begins_block_operand(kind: Kind) -> bool {
  matches!(
    kind,
    Kind::Dollar
      | Kind::Int
      | Kind::Float
      | Kind::InlineString
      | Kind::BlockString
      | Kind::Char
      | Kind::PrefixedString
      | Kind::Identifier
      | Kind::Tilde
      | Kind::DotDot
      | Kind::Caret
      | Kind::LParen
      | Kind::LBracket
      | Kind::LBrace
  )
}

/// Whether `kind` is written only as a binary operator inside a `const { … }` block: `*`, `/`,
/// `%`, `+`, `<<`, `>>`, `&` and `|`. At an operand's head it begins no term, so an operand is
/// missing in front of it, and the expression's driver takes it as the operator after the hole.
/// The other two binary operators are more there: a `-` is a prefix operator at a term's head, and
/// a `^` begins a path.
#[inline]
pub(crate) const fn is_binary_only(kind: Kind) -> bool {
  matches!(
    kind,
    Kind::Asterisk
      | Kind::Slash
      | Kind::Percent
      | Kind::Plus
      | Kind::Shl
      | Kind::Shr
      | Kind::Ampersand
      | Kind::Pipe
  )
}

/// Whether `kind` is one of the nine tokens an expression's operator is written with outside a
/// block: `+`, `-`, `*`, `/`, `%`, `<<`, `&`, `|` and `!`.
#[inline]
pub(crate) const fn is_operator(kind: Kind) -> bool {
  matches!(
    kind,
    Kind::Plus
      | Kind::Minus
      | Kind::Asterisk
      | Kind::Slash
      | Kind::Percent
      | Kind::Shl
      | Kind::Ampersand
      | Kind::Pipe
      | Kind::Bang
  )
}

/// Whether `kind`, directly after a value where no second value may follow, can only go on with an
/// expression: an operator's token, a `>`, which closes nothing there, a `^`, or a `(`. A number
/// whose token begins with `-` goes on with one too, which its kind cannot say: see
/// [`super::trivia::peek_signed_number`].
#[inline]
pub(crate) const fn continues_an_expression(kind: Kind) -> bool {
  is_operator(kind) || matches!(kind, Kind::RAngle | Kind::Caret | Kind::LParen)
}

/// Whether `kind` is a number's, whose token may begin with `-`.
#[inline]
pub(crate) const fn is_number(kind: Kind) -> bool {
  matches!(kind, Kind::Int | Kind::Float)
}

/// Whether `kind` can begin a value.
///
/// [`VALUE_HEADS`] as a predicate. The two are kept in step by
/// `the_value_head_set_and_predicate_agree` in `tests/lossless_x_value.rs` rather than by one being
/// derived from the other: the set is consumed as a `&'static [Kind]` by the diagnostic path and a
/// `const fn` cannot filter a slice into another one, and the predicate is consumed by a `match`
/// guard, which cannot read a slice at all without a linear scan on every member of every
/// collection literal.
///
/// The **non**-const set is the right one even inside a const collection: a `$` in a const position
/// is reported by `value` and then parsed anyway, so a member loop that refused to enter `value`
/// on a `$` would turn a diagnostic into a skipped region.
#[inline]
pub(crate) const fn starts_value(kind: Kind) -> bool {
  matches!(
    kind,
    Kind::Dollar
      | Kind::Int
      | Kind::Float
      | Kind::InlineString
      | Kind::BlockString
      | Kind::Char
      | Kind::LBracket
      | Kind::LBrace
      | Kind::Identifier
      | Kind::Tilde
      | Kind::DotDot
      | Kind::Caret
  )
}

/// Whether a type is read at a head of `kind`, where a type stands: a path's name or its root's
/// sigil, a list's `[`, and the `::` a path cannot start with, which `ty.rs`'s `type_ref` refuses as
/// the syntactic layer's `ty` does and reads the path behind. The one type-head predicate: every
/// type position asks it, and every transition into one, a union's member, an alias's type and a
/// constant's among them. [`TYPE_HEADS`] is what a head that starts no type is reported against,
/// which names no `::`, as the syntactic layer's expectation does not; the same test that pins
/// [`starts_value`] against [`VALUE_HEADS`] pins the two apart by exactly the `::`. A type argument
/// behind the first alone is asked otherwise, by the syntactic layer's repetition, which reads no
/// `::`.
#[inline]
pub(crate) const fn starts_type(kind: Kind) -> bool {
  matches!(
    kind,
    Kind::Identifier
      | Kind::Tilde
      | Kind::DotDot
      | Kind::Caret
      | Kind::LBracket
      | Kind::PathSeparator
  )
}

/// Whether `kind` closes one of this dialect's four delimiter pairs.
///
/// Asked where the grammar requires exactly one component — a type after a `:`, a value after an
/// `=` — and the head starts none. A closer there is the closer of the block the position stands
/// in, so it is reported and left for that block's own loop, where every other head is junk to
/// consume. Consuming it would cost the block its end and everything after the block with it.
#[inline]
pub(crate) const fn is_closer(kind: Kind) -> bool {
  matches!(
    kind,
    Kind::RParen | Kind::RBracket | Kind::RBrace | Kind::RAngle
  )
}

/// Whether a `}` at the head of a list delimited by `(`, `[` or `<` belongs to a block around the
/// list, and so is not the list's to consume.
///
/// `open_at` is the lexer's count of open braces right after the list's own opener was read, and
/// `now` is the count at the committed position: the `}` at the head is only peeked, so it is not
/// in `now` yet. The `}` closes a brace that was open before the list began exactly when one was
/// (`open_at > 0`) and the list's own content has left none of its own open (`now <= open_at`).
/// The list then reports its own closer as missing and returns, and the block's loop finds its `}`
/// where it stands. Taking it as junk would cost the block its end, and hand the list everything
/// after the block.
///
/// In the two other cases the `}` stays junk of the list. With no brace open before the list it
/// closes nothing and is a stray; with more open now than then it closes a brace the list's own
/// content opened. A `)`, `]` or `>` that is not the list's own is junk too, as it has always
/// been: no count tells a stray one from an enclosing one.
#[inline]
pub(crate) const fn closes_enclosing_block(open_at: usize, now: usize) -> bool {
  open_at > 0 && now <= open_at
}

// `starts_description` — the one two-kind test every described position makes. Generated from
// Task 7's frozen macro rather than written out, so a dialect cannot forget `BlockString` in one
// of the places it asks. It lives here beside `starts_value` and `starts_type` because it is the
// same kind of thing: a head predicate over the lexer's vocabulary, consumed by a `match` guard.
//
// GraphQLx asks it in more places than GraphQL does — divergence 12 puts a description on a
// variable definition and on an executable definition, neither of which GraphQL has.
crate::lossless::description_head_predicate!(smear_lexer::graphqlx::lossless::LosslessTokenKind);

pub(crate) use crate::lossless::recover::opener_span;

/// Where a recovery is willing to stop: a token that could start something the caller knows how to
/// parse, or a closer the enclosing shape knows how to consume.
///
/// The closers are in the set even though nothing starts with one — stopping *before* `]` is what
/// lets an enclosing `list_value` close on its own delimiter instead of running to end of input.
/// The skip stops at this only where its depth over every pair is zero, so a `]` inside nesting it
/// opened is crossed rather than mistaken for the enclosing one. No hole
/// [`crate::lossless::recover::unexpected`] keeps holds a `}` met while none of the skip's own
/// braces was open: see its docs.
///
/// # One set, not one per position
///
/// The set is deliberately the **union** of every head this suite can restart at, rather than the
/// caller's own head set. A recovery that stopped only at heads the *current* production accepts
/// would run past the closer that ends it, and past the head of the sibling that follows — so a
/// stray token inside a field would cost the rest of the selection set. Stopping early costs at
/// most one extra `Error` node; stopping late costs a subtree.
///
/// # What this dialect adds to GraphQL's set, and what it deliberately does not
///
/// `Tilde`, `DotDot`, `Caret`, `Char` and `RAngle` are in, and so are a block's `Separator` and
/// prefixed string, which only a lexer in a block's mode makes, so no skip outside a block changes
/// for them; `PathSeparator`, `LAngle`, `FatArrow`,
/// `Asterisk`, `Plus` and `Minus` are out. A root's sigil starts a rooted path, which is a value and
/// a type head, so a skip that ran past one would fold a whole rooted name into the junk before it.
/// A `char` literal starts a value, as a number does. A `>` closes a generic list — the same
/// argument the other three closers make. The six that stay out begin no production this suite can
/// restart at: `::` and `=>` only ever join or separate, `<` only ever *follows* a path, and
/// `*`/`+`/`-` reach the tree through recovery alone. Stopping at one of those would only split one
/// `Error` node into two.
#[inline]
fn is_sync_point(kind: Kind) -> bool {
  matches!(
    kind,
    Kind::Dollar
      | Kind::Int
      | Kind::Float
      | Kind::InlineString
      | Kind::BlockString
      | Kind::Char
      | Kind::LBracket
      | Kind::LBrace
      | Kind::Identifier
      | Kind::Tilde
      | Kind::DotDot
      | Kind::Caret
      | Kind::Spread
      | Kind::RBracket
      | Kind::RBrace
      | Kind::RParen
      | Kind::RAngle
      | Kind::Separator
      | Kind::PrefixedString
  )
}

/// Where a document loop is willing to restart after an entry failed: the head of another entry.
///
/// **Sixteen spellings against GraphQL's thirteen** — `use`, `mod` and `const` are the extra three,
/// and the absence of any would cost every such entry after a broken definition. `extend` is in the set
/// for the reason GraphQL's is: an extension is an entry even though it is not a definition. The
/// set is shared by the three roots, so the executable root restarts at a `mod` too, and reports
/// it there.
#[inline]
fn is_definition_start(kind: Kind, keyword: Option<Keyword>) -> bool {
  match kind {
    Kind::InlineString | Kind::BlockString => true,
    Kind::Identifier => restarts_a_root(keyword),
    _ => false,
  }
}

/// Whether `keyword` is one of the sixteen spellings [`is_definition_start`] restarts a root at.
///
/// One table for the two: a list on a header ends in front of no keyword a root would not restart
/// at.
#[inline]
const fn restarts_a_root(keyword: Option<Keyword>) -> bool {
  matches!(
    keyword,
    Some(
      Keyword::Query
        | Keyword::Mutation
        | Keyword::Subscription
        | Keyword::Fragment
        | Keyword::Schema
        | Keyword::Directive
        | Keyword::Scalar
        | Keyword::Type
        | Keyword::Interface
        | Keyword::Union
        | Keyword::Enum
        | Keyword::Input
        | Keyword::Extend
        | Keyword::Use
        | Keyword::Mod
        | Keyword::Const
    )
  )
}

/// GraphQLx's **four** delimiter pairs, for the recovery scans' depth counting.
///
/// The pair identity is a `u8` rather than a bespoke enum because a scan asks it one thing:
/// whether it is `b'{'`. Both scans count every pair in one depth, blind to which closer answers
/// which opener; [`crate::lossless::recover::unexpected`] also watches the braces it opens, and
/// keeps no hole holding a `}` it did not open.
///
/// The `<>` row is the difference from GraphQL's classifier, and the module docs say why dropping
/// it would break recovery for the whole generics area rather than merely coarsening it.
#[inline]
fn delimiters(kind: &Kind) -> Balance<u8> {
  match kind {
    Kind::LParen => Balance::Open(b'('),
    Kind::RParen => Balance::Close(b'('),
    Kind::LBracket => Balance::Open(b'['),
    Kind::RBracket => Balance::Close(b'['),
    Kind::LBrace => Balance::Open(b'{'),
    Kind::RBrace => Balance::Close(b'{'),
    Kind::LAngle => Balance::Open(b'<'),
    Kind::RAngle => Balance::Close(b'<'),
    _ => Balance::Neutral,
  }
}

/// Whether `keyword` opens an item of a module's body: a `use` item, a module, a constant, a
/// type-system definition or an extension.
///
/// The SDL root's entries, which is what a body holds. An executable definition's keyword is not
/// among them, so a query or a fragment in a body is junk between two items.
#[inline]
pub(crate) const fn starts_mod_item(keyword: Option<Keyword>) -> bool {
  matches!(
    keyword,
    Some(
      Keyword::Use
        | Keyword::Mod
        | Keyword::Const
        | Keyword::Extend
        | Keyword::Schema
        | Keyword::Directive
        | Keyword::Scalar
        | Keyword::Type
        | Keyword::Interface
        | Keyword::Union
        | Keyword::Enum
        | Keyword::Input
    )
  )
}

/// Where a module's body is willing to restart after an item failed or junk stood between two:
/// the head of an item — a description's string, or a keyword of [`starts_mod_item`] — or a `}`.
///
/// The `}` is in the set so that the scan stops **before** the body's closer instead of running
/// past it. Whether a `}` at hand *is* the body's closer is not this predicate's to say: the body
/// decides it by the lexer's count of open braces, and
/// [`resync_to_closing`](crate::lossless::recover::resync_to_closing) keeps a `}` that closes
/// wreckage from ever being asked.
#[inline]
fn is_mod_restart_point(kind: Kind, keyword: Option<Keyword>) -> bool {
  match kind {
    Kind::InlineString | Kind::BlockString | Kind::RBrace => true,
    Kind::Identifier => starts_mod_item(keyword),
    _ => false,
  }
}

/// The one pair a module's body is delimited by, for the scan that resynchronises inside one.
///
/// **Braces alone, where [`delimiters`] has four pairs.** A body follows the braces as written,
/// by the lexer's own count of them, and the scan has to agree with that count token for token.
/// With the other three pairs neutral, an unclosed `(`, `[` or `<` in the wreckage hides no item
/// head from the predicate and no `)`, `]` or `>` can close a brace.
#[inline]
fn braces(kind: &Kind) -> Balance<u8> {
  match kind {
    Kind::LBrace => Balance::Open(b'{'),
    Kind::RBrace => Balance::Close(b'{'),
    _ => Balance::Neutral,
  }
}

// ---------------------------------------------------------------------------------------------
// A list on a definition's header, and what it ends in front of.
//
// A list between parentheses stands in a member where a member's production calls it, and on a
// header where a definition's own production does. A member's list ends at the `}` of the braces it
// stands in. A header's has no such `}`, since no brace of its definition is open, so one that has
// lost its `)` read the definition's body as members and the next definition's keyword as a
// member's name, and lost both definitions at the `:` it then missed: smear issue #295. The
// header's entries, `directive.rs`'s `header_directives` and `definition.rs`'s
// `header_arguments_definition`, take their owner as one of the markers below. Such a list ends,
// unclosed, in front of what its owner reads next and in front of the start of a definition, where
// a test below finds that to be what stands at its head, and it reads as before everywhere else. A
// member's entries are not touched.
//
// A head a valid list can hold, a name or a description's string, is decided through the peek
// window, read no further than the member there would read and no further than the cache retains,
// and past it by a look-ahead that is given back, and a stop reports the `:` that member would
// miss, the token the read found. The read reports nothing: the window's fill is kept only where it
// met no lexical error, and a lexical error the read meets is no token behind the name, so the
// member meets it where it stands and reports it first (Codex #323 R8). A head no valid
// list holds is reported first, as `unexpected` reports it, and decided behind that report by a
// look-ahead that is given back. So is a directive definition's location spelled like a keyword a
// root restarts at, which no valid location is: the locations end in front of it only where the
// definition that keyword begins reads its head, and then its header, with no report by its own
// production's steps, and main's reading of the token behind the name builds nothing there, or
// where the head is an operation's with no name at a mixed root or a whole extension's, whose node
// holds main's. Everywhere else the name is a location, as main reads it.
//
// A look-ahead finds its evidence only where every token it crosses on the way passes one step,
// `cross`: no name a root restarts at with anything but a `:` behind it, no `{` but the owner's
// body's, no word the owner's list stops at directly inside a directive's arguments, and no
// bracket that closes out of order or nests deeper than the parse has left. Behind their own
// report, main's skip and root rebuild a definition from any part of the text that nobody asked,
// so the step asks every part.
// ---------------------------------------------------------------------------------------------

/// Whether `keyword` names what an `extend` extends: the eight `extension.rs`'s
/// `type_system_extension` dispatches on.
#[inline]
const fn is_extendable(keyword: Option<Keyword>) -> bool {
  matches!(
    keyword,
    Some(
      Keyword::Schema
        | Keyword::Directive
        | Keyword::Scalar
        | Keyword::Type
        | Keyword::Interface
        | Keyword::Union
        | Keyword::Enum
        | Keyword::Input
    )
  )
}

/// Whether `where`, `repeatable` or `on` is the word its owner reads next where a token of `kind`,
/// spelled `spelled`, stands behind it: a `:` makes the word a member's name, and a keyword a root
/// restarts at the start of a definition.
#[inline]
const fn word_goes_on(kind: Kind, spelled: Option<Keyword>) -> bool {
  match kind {
    Kind::Colon => false,
    Kind::Identifier => !restarts_a_root(spelled),
    _ => true,
  }
}

/// Whether a name spelled `keyword`, which a look-ahead crosses on its way to its evidence, may be
/// the keyword of a definition that begins there, `behind` the kind of the token behind it: the
/// keyword is one a root restarts at, and anything but a `:` stands behind it, the end of input
/// included. Main's skip and root, behind their own report, build a definition at such a name, a
/// bare one where nothing names it, so what follows it is no evidence for the owner. Every name
/// crossed is asked so, at every depth: a directive's, a member's, a step of a path, and any
/// inside a directive's arguments, a path's type arguments or a body. Behind a `:` the name is a
/// member's: a definition main builds from a keyword with a `:` or the end of input behind it is
/// not counted lost, and the end of input refuses all the same, which only removes stops.
#[inline]
const fn may_start(keyword: Option<Keyword>, behind: Option<Kind>) -> bool {
  restarts_a_root(keyword) && !matches!(behind, Some(Kind::Colon))
}

/// How many brackets a look-ahead's crossing holds open at most. A crossing that would nest
/// deeper finds no evidence, which only removes stops; the bound keeps the crossing's state in a
/// fixed array.
const CROSS_CAP: usize = 32;

/// The brackets a look-ahead's crossing holds open, innermost last, each as the closer that
/// answers it: one stack over every pair this dialect has, `()`, `[]` and `<>`, with the opener
/// of what it crosses at its bottom: a body's own `{`, or a group's own `(` or `<`. Where the
/// location rule crosses a header's argument list, an object value's `{` is held on it too, and
/// its `}` answers it.
#[derive(Debug, Clone, Copy)]
pub(crate) struct Crossing {
  closers: [Kind; CROSS_CAP],
  depth: usize,
}

impl Crossing {
  /// A crossing that holds nothing open.
  const fn new() -> Self {
    Self {
      closers: [Kind::RParen; CROSS_CAP],
      depth: 0,
    }
  }

  /// How many brackets it holds open.
  const fn depth(&self) -> usize {
    self.depth
  }

  /// The closer that answers the innermost bracket it holds open, where it holds one.
  const fn innermost(&self) -> Option<Kind> {
    if self.depth == 0 {
      None
    } else {
      Some(self.closers[self.depth - 1])
    }
  }

  /// Holds open a bracket that `closer` answers: `false` where [`CROSS_CAP`] are open already.
  const fn enter(&mut self, closer: Kind) -> bool {
    if self.depth == CROSS_CAP {
      return false;
    }
    self.closers[self.depth] = closer;
    self.depth += 1;
    true
  }

  /// Closes the innermost bracket it holds open.
  const fn leave(&mut self) {
    self.depth = self.depth.saturating_sub(1);
  }
}

/// Whether the reading that would take a look-ahead's evidence has room for `stack` frames, the
/// brackets the crossing holds open where it asks, the one at hand among them, at a parser depth
/// of `depth` under a ceiling of `limitation`, with two frames kept back. Both numbers are the
/// parser's own, `InputRef::recursion`'s, which every production that reads a bracket descends
/// against; the lexer's tally of open brackets is no measure of them, since a closer that answers
/// nothing lowers it while the frames stay held.
#[inline]
const fn fits(depth: usize, limitation: usize, stack: usize) -> bool {
  stack.saturating_add(2) <= limitation.saturating_sub(depth)
}

/// How many tokens a look-ahead takes at most, trivia among them, from where it starts. One that
/// would take more finds no evidence, and the list reads as main reads it. The bound keeps what a
/// look-ahead lexes, and gives back to be lexed again, to a constant at each head it is made at,
/// however long a run of trivia or of crossed tokens stands there. A run of lexer errors is no
/// token: tokora lexes it whole inside the one read that meets it and hands the parser none of
/// it, so the cap does not count it, and a look-ahead lexes such a run in full where it reaches
/// one, and reads no further, a lexical error ahead. What it lexes there, with everything else it
/// lexes, is left out of the recovery scan allowance and counted by the look-ahead meter instead,
/// which bounds the runs the cap cannot: `crate::lossless::recover::allowances` reads both.
///
/// The read of an item's head is not cut by it (Codex #323 R8). That read stops at the token that
/// decides the last decision it is made for, its head's and those of the heads behind it a probe of
/// the same loop asks at, each of which reads at most [`HEAD_TOKENS`] tokens that are no trivia
/// behind its head; it is longer than a few tokens only across a run of such heads, and then every
/// probe behind its first reads what it read, through the loop's [`Frontier`], and lexes nothing.
/// A cap would cut such a run, and the probe behind the cut would lex again what the read in front
/// of it lexed, since a look-ahead begins where the parse stands (al8n/tokora#401). Uncut, each
/// token of the run is lexed by one probe and by the parse, and the look-ahead meter bounds the
/// whole.
pub(crate) const LOOK_AHEAD_CAP: usize = 256;

/// The last place of the peek window [`window_at`] reads, the head at 0, where the cache retains
/// that many: the window holds five tokens.
const WINDOW_LAST: usize = 4;

/// What a look-ahead may still take of [`LOOK_AHEAD_CAP`], and whether it has met the cap, behind
/// which nothing it reads is evidence; where the last token it read ends; and whether it met a
/// lexical error ahead, behind which nothing it reads is evidence either (Codex #323 R8).
///
/// A probe never reports: what it lexes it gives back, a lexer's report with it, and the parse
/// reports it where it reads it, in the order of the source. So a lexical error a probe meets is
/// no token and no end of input to it, but its own answer, [`Reach::lexical`], on which no
/// decision is made as though the source behind it were absent. It shows as source between two
/// tokens that neither holds, a run the lexer passed over with its report: each token read is held
/// to begin where the last one read ends. Only a run past `lexed`, the end of the last token lexed
/// before the probe began, is one the probe met: a run in front of that was lexed, and reported,
/// by the parse.
#[derive(Debug, Clone, Copy)]
pub(crate) struct Reach {
  left: usize,
  spent: bool,
  last: usize,
  lexed: usize,
  lexical: bool,
}

impl Reach {
  /// The whole of [`LOOK_AHEAD_CAP`], from the token that ends at `last`, the probe begun where
  /// the last token lexed ends at `lexed`.
  const fn new(last: usize, lexed: usize) -> Self {
    Self {
      left: LOOK_AHEAD_CAP,
      spent: false,
      last,
      lexed,
      lexical: false,
    }
  }

  /// A reach no count of tokens spends, as [`Reach::new`] begins one: a read whose length the
  /// decisions it is made for bound, as an item's head's does.
  pub(crate) const fn unbounded(last: usize, lexed: usize) -> Self {
    Self {
      left: usize::MAX,
      spent: false,
      last,
      lexed,
      lexical: false,
    }
  }

  /// Whether a token that begins at `start`, read behind the last, stands behind a lexical error
  /// the probe met.
  const fn behind_error(&self, start: usize) -> bool {
    start != self.last && self.last >= self.lexed
  }

  /// Whether the look-ahead has met the cap.
  const fn spent(&self) -> bool {
    self.spent
  }

  /// Whether the look-ahead met a lexical error ahead.
  pub(crate) const fn lexical(&self) -> bool {
    self.lexical
  }

  /// Whether the end of input, met behind the last token read, stands behind a lexical error the
  /// probe met: source of `end`'s length goes on past that token.
  const fn ends_behind_error(&self, end: usize) -> bool {
    end > self.last && self.last >= self.lexed
  }

  /// One token more: `false` where the cap is met, which spends the reach.
  const fn take(&mut self) -> bool {
    if self.left == 0 {
      self.spent = true;
      return false;
    }
    self.left -= 1;
    true
  }
}

/// The owner of a list on a definition's header, as a type: what the owner's production reads
/// behind the list, in front of which the list ends.
///
/// A marker has no size, so a call passes nothing for one, and each constant is folded into the
/// loop compiled for its owner. Every marker states all four.
pub(crate) trait Header: Copy {
  /// A body, `{ … }`, behind the owner's directives: an object, an interface, an input object, an
  /// enum, a schema, and the extension of each.
  const BODY: bool;
  /// A union's members, `= …`: a union and its extension.
  const MEMBERS: bool;
  /// A `where` clause behind the owner's directives: a scalar, an object, an interface, an input
  /// object, a union, and the extensions of the last four.
  const WHERE: bool;
  /// `repeatable` and `on`: a directive definition, behind its own list and behind its
  /// directives.
  const TAIL: bool;
}

/// A scalar definition's header: a `where` clause.
#[derive(Debug, Clone, Copy)]
pub(crate) struct ScalarHeader;

impl Header for ScalarHeader {
  const BODY: bool = false;
  const MEMBERS: bool = false;
  const WHERE: bool = true;
  const TAIL: bool = false;
}

/// An object's, an interface's and an input object's header, and their extensions': a `where`
/// clause, then a body.
#[derive(Debug, Clone, Copy)]
pub(crate) struct FieldsHeader;

impl Header for FieldsHeader {
  const BODY: bool = true;
  const MEMBERS: bool = false;
  const WHERE: bool = true;
  const TAIL: bool = false;
}

/// An enum's and a schema's header, and their extensions': a body.
#[derive(Debug, Clone, Copy)]
pub(crate) struct BodyHeader;

impl Header for BodyHeader {
  const BODY: bool = true;
  const MEMBERS: bool = false;
  const WHERE: bool = false;
  const TAIL: bool = false;
}

/// A union's header and its extension's: the members, then a `where` clause.
#[derive(Debug, Clone, Copy)]
pub(crate) struct UnionHeader;

impl Header for UnionHeader {
  const BODY: bool = false;
  const MEMBERS: bool = true;
  const WHERE: bool = true;
  const TAIL: bool = false;
}

/// A directive definition's header, behind its own list and behind its directives: `repeatable`,
/// then `on`.
#[derive(Debug, Clone, Copy)]
pub(crate) struct DirectiveHeader;

impl Header for DirectiveHeader {
  const BODY: bool = false;
  const MEMBERS: bool = false;
  const WHERE: bool = false;
  const TAIL: bool = true;
}

/// A scalar extension's header and a directive extension's: nothing behind the directives.
#[derive(Debug, Clone, Copy)]
pub(crate) struct BareHeader;

impl Header for BareHeader {
  const BODY: bool = false;
  const MEMBERS: bool = false;
  const WHERE: bool = false;
  const TAIL: bool = false;
}

/// Whether a list on `owner`'s header asks at a head of `kind` that no valid list holds: at a `{`
/// where the owner reads a body, at an `=` where it reads a union's members, and at each other
/// such head its caller hands it.
#[inline]
pub(crate) fn asks<O: Header>(_: O, kind: Kind) -> bool {
  match kind {
    Kind::LBrace => O::BODY,
    Kind::Equal => O::MEMBERS,
    _ => true,
  }
}

/// Whether `keyword` is a word `owner` reads next: `where` where the owner reads one, and
/// `repeatable` and `on` on a directive definition.
#[inline]
fn ends_at_word<O: Header>(_: O, keyword: Option<Keyword>) -> bool {
  match keyword {
    Some(Keyword::Where) => O::WHERE,
    Some(Keyword::Repeatable | Keyword::On) => O::TAIL,
    _ => false,
  }
}

/// Where a directive definition stands, as a type: whether the root around it reads the executable
/// definitions, which decides what main's reading builds behind a location spelled like a keyword.
///
/// A marker has no size, so a call passes nothing for one, and the constant is folded into each
/// instance of the chain that carries it: `definition.rs`'s `type_system_definition_at`, its
/// `directive_definition`, `directive_locations` and `location_name`, and [`location_ends`].
pub(crate) trait Items: Copy {
  /// `query`, `mutation`, `subscription` and `fragment` start definitions, and a `{` a shorthand
  /// operation: at a mixed root. At a type-system root and in a module's body they are junk.
  const EXECUTABLE: bool;
}

/// A mixed root's items: every definition, the executable ones among them.
#[derive(Debug, Clone, Copy)]
pub(crate) struct MixedItems;

impl Items for MixedItems {
  const EXECUTABLE: bool = true;
}

/// A type-system root's items, and a module's body's at every root: the `use` items, the modules,
/// and the type-system definitions and extensions.
#[derive(Debug, Clone, Copy)]
pub(crate) struct SchemaItems;

impl Items for SchemaItems {
  const EXECUTABLE: bool = false;
}

/// Whether `items` reads the executable definitions: whether a query may begin after an item.
#[inline]
pub(crate) fn executable<I: Items>(_: I) -> bool {
  I::EXECUTABLE
}

// ---------------------------------------------------------------------------------------------
// WHERE AN ITEM STARTS. One predicate, `item_start`, answers it for every recovery that asks: a
// list or a run left open, a member list, a part an item reported missing, and a head a part left
// behind its report. It asks under the policy of the loop around the item the recovery stands in,
// at a mixed root the executable definitions among the items, and it asks of a description, or of
// a keyword that loop reads, two things: whether the production the recovery stands in can go on
// with the head's first tokens, which `takes` decides, and, only where it cannot, whether the head
// of an item stands there, the shape each kind of item's head has, which `heads_item` decides of
// the keyword and the token behind it. So `type ::` goes on as a path, and `type Name =` starts an
// item. The location rule asks a stricter question of the same heads, whether the definition a
// location's keyword begins reads its head and its header clean, since main reads that keyword
// as a location, and its own reader, `head_ahead`, implies each kind's shape here.
// ---------------------------------------------------------------------------------------------

/// The items the loop around a recovery reads, which the recovery may leave to it.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub(crate) struct Policy {
  /// Whether an executable definition is one: at a mixed root, outside a module's body.
  executable: bool,
  /// Whether an item starts here at all: not inside a definition's body, whose loop reads its
  /// members, a name spelled like a keyword among them, so that a recovery that ended there would
  /// leave its head to a member that reports it a second time.
  items: bool,
}

impl Policy {
  /// A type-system root's, and a module's body's at every root.
  pub(crate) const SCHEMA: Self = Self {
    executable: false,
    items: true,
  };
  /// A mixed root's, which reads the executable definitions too.
  pub(crate) const MIXED: Self = Self {
    executable: true,
    items: true,
  };

  /// The policy of the loop `items` names.
  #[inline]
  pub(crate) fn of<I: Items>(items: I) -> Self {
    Self {
      executable: executable(items),
      items: true,
    }
  }

  /// The policy inside a definition's body, where no item starts.
  #[inline]
  pub(crate) const fn in_body(self) -> Self {
    Self {
      executable: self.executable,
      items: false,
    }
  }

  /// Whether an executable definition may start behind the item this policy's loop reads: at a
  /// mixed root, outside a module's body and outside a definition's body. The syntactic layer's
  /// `QUERIES` says the same of a type-system definition.
  #[inline]
  pub(crate) const fn executable_follows(self) -> bool {
    self.executable && self.items
  }
}

/// What the production a recovery stands in reads from the head on, which an item's head is read
/// against.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub(crate) enum Goes {
  /// Nothing an item's head begins with: a list type's `]` behind its one type, a typed value's
  /// `)` behind its one value, a run at an item's end, and a head a part of an item reported.
  Closer,
  /// A member: a name, and then `wanted`, an object field's `:`, a directive argument's or an
  /// argument definition's; or, where `keyed`, a map entry's key, a value, and its `=>`. A
  /// described argument definition is asked at its name, behind its description, as an
  /// undescribed one is.
  Member { keyed: bool, wanted: Kind },
  /// A run of what [`Of`] names, which closes on its closer.
  Run(Of),
}

/// What a run reads.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub(crate) enum Of {
  /// A type-argument list's types.
  Types,
  /// A definition's type parameters: names, each with a type behind an `=` where it has a default.
  Params,
  /// A value list's values, or a set's members.
  Values,
}

/// Where a run's production stands behind the tokens of a head [`takes`] has taken, which decides
/// what the next token may be: a run of types, of parameters or of values each has the one step
/// below, and none reads what another does (Codex #323 R16).
///
/// Read against the syntactic layer's own productions: a type is `Path TypeGenerics? !?` or
/// `[ Type ] !?` (`syntactic/ty.rs`), a path is `(Root ::)* Name (:: Name)*` with a root's `::`
/// required and a `..` the only root that repeats (`syntactic/mod.rs`'s `path` and `path_root`), a
/// parameter is `Name (= Type)?` (`syntactic/generic/mod.rs`), and a value is a literal, a path, a
/// rooted path or a collection constructor, in a schema position, which every run of values is
/// (`syntactic/value.rs`).
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub(crate) enum Flow {
  /// A type or a value begins: at the head of a run of types or values, and behind what completes
  /// one and goes no further, a literal, or a type's `!`.
  Fresh,
  /// A parameter's name must begin: at the head of a run of parameters, and behind a default's
  /// last type.
  Names,
  /// A parameter's name was read: another name begins, or the `=` of its default.
  Name,
  /// The `=` of a parameter's default was read: a type begins.
  Default,
  /// A path's name was read: its `::` goes on with it, a collection's `!` follows `set` or `map`
  /// alone, and what completes a type or a value begins another, or, in a run of parameters, the
  /// next parameter's name.
  Path {
    /// Whether the path is the one name `set` or `map`, which a `!` turns into a collection.
    collection: bool,
  },
  /// A root's sigil was read, `~`, `^` or `..`: its `::` is the one token that follows.
  Rooted {
    /// Whether the root is a `..`, which another `..` may follow behind its `::`.
    parent: bool,
  },
  /// A `::` was read: a name follows, and behind a `..`'s a `..` may.
  Joined {
    /// Whether the `::` stands behind a `..`.
    parent: bool,
  },
  /// A collection's `!` was read: its `{` is the one token that follows, which no run reads on
  /// past.
  Closed,
}

impl Flow {
  /// Where the run `goes` names stands at its head.
  const fn start(goes: Goes) -> Self {
    match goes {
      Goes::Run(Of::Params) => Self::Names,
      _ => Self::Fresh,
    }
  }

  /// Where a type, a value or a path begins with a token of `kind`, spelled `spelled`: a name, a
  /// root's sigil, and in a run of values a literal. A `true`, a `false` and a `null` are values,
  /// not names, where they begin one.
  const fn begins(of: Of, kind: Kind, spelled: Option<Keyword>) -> Option<Self> {
    match kind {
      Kind::Identifier => Some(if matches!(of, Of::Values) {
        match spelled {
          Some(Keyword::True | Keyword::False | Keyword::Null) => Self::Fresh,
          Some(Keyword::Set | Keyword::Map) => Self::Path { collection: true },
          _ => Self::Path { collection: false },
        }
      } else {
        Self::Path { collection: false }
      }),
      Kind::Tilde | Kind::Caret => Some(Self::Rooted { parent: false }),
      Kind::DotDot => Some(Self::Rooted { parent: true }),
      Kind::Int | Kind::Float | Kind::InlineString | Kind::BlockString | Kind::Char
        if matches!(of, Of::Values) =>
      {
        Some(Self::Fresh)
      }
      _ => None,
    }
  }

  /// Where the run `of` stands behind a token of `kind`, spelled `spelled`, read from `self`:
  /// `None` where its production cannot take the token there.
  const fn step(self, of: Of, kind: Kind, spelled: Option<Keyword>) -> Option<Self> {
    match self {
      Self::Closed => None,
      Self::Fresh => Self::begins(of, kind, spelled),
      Self::Names => match kind {
        Kind::Identifier => Some(Self::Name),
        _ => None,
      },
      Self::Name => match kind {
        Kind::Identifier => Some(Self::Name),
        Kind::Equal => Some(Self::Default),
        _ => None,
      },
      Self::Default => Self::begins(of, kind, spelled),
      Self::Rooted { parent } => match kind {
        Kind::PathSeparator => Some(Self::Joined { parent }),
        _ => None,
      },
      Self::Joined { parent } => match kind {
        Kind::Identifier => Some(Self::Path { collection: false }),
        Kind::DotDot if parent => Some(Self::Rooted { parent: true }),
        _ => None,
      },
      Self::Path { collection } => match (of, kind) {
        (_, Kind::PathSeparator) => Some(Self::Joined { parent: false }),
        (Of::Types, Kind::Bang) => Some(Self::Fresh),
        (Of::Params, Kind::Bang) => Some(Self::Names),
        (Of::Values, Kind::Bang) if collection => Some(Self::Closed),
        (Of::Params, Kind::Identifier) => Some(Self::Name),
        (Of::Params, _) | (_, Kind::Bang) => None,
        (_, _) => Self::begins(of, kind, spelled),
      },
    }
  }
}

impl Of {
  /// Whether `kind` is a token the run's production is written with, which it takes at some
  /// position: where it cannot take one at this position the token violates the production, and a
  /// recovery leaves it to the production, which reports it. A token written with none of them is
  /// where the run may end.
  const fn written_with(self, kind: Kind) -> bool {
    match self {
      Self::Types => matches!(
        kind,
        Kind::Identifier
          | Kind::Tilde
          | Kind::DotDot
          | Kind::Caret
          | Kind::PathSeparator
          | Kind::Bang
      ),
      Self::Params => matches!(kind, Kind::Equal) || Self::Types.written_with(kind),
      Self::Values => starts_value(kind) || continues_a_value(kind),
    }
  }
}

/// The answer of the last [`list_ends_at_item`] probe and the head it was asked at, in bytes.
#[allow(type_alias_bounds)]
pub(crate) type Decided<'inp, Src: tokora::Source<usize> + ?Sized> =
  Option<(usize, Start<GraphqlxLosslessToken<'inp, Src>>)>;

/// Where an item starts, as [`item_start`] answers.
#[derive(Debug, Clone)]
pub(crate) enum Start<T> {
  /// No item starts at the head, and the production reads on.
  No,
  /// An item starts at the head. The production cannot go on at `found`, a token of the head
  /// behind its first that is no trivia, or, where `found` is `None`, at the head's first token
  /// itself: its report stands there.
  At {
    found: Option<Spanned<T, SimpleSpan>>,
  },
}

/// How many tokens of an item's head that are no trivia [`item_start`] reads against the
/// production: a description, a keyword, a name, and the token behind the name, which begins its
/// header.
const HEAD_TOKENS: usize = 4;

/// Whether the head of the item `keyword` begins stands there, a token of `kind`, spelled
/// `spelled`, behind the keyword: the shape of each kind's head. A type definition's, a module's
/// and a constant's have a name, a directive definition's an `@`, a schema's its directives' `@`
/// or its block's `{`, an extension's the keyword of what it extends, a `use` item's the first part
/// of its tree, an operation's a name, its selection set, its variables, its directives or its
/// type parameters, and a fragment's a name or its type parameters. A name is any name, as the
/// declaration's own identifier rule reads it, `const type` among them, where the production
/// around the head cannot go on; where `open`, both readings still stand, and a name spelled like a
/// keyword a root restarts at is none, so `type type` is no start.
const fn heads_item(
  keyword: Option<Keyword>,
  kind: Kind,
  spelled: Option<Keyword>,
  open: bool,
) -> bool {
  let name = matches!(kind, Kind::Identifier) && !(open && restarts_a_root(spelled));
  match keyword {
    Some(
      Keyword::Scalar
      | Keyword::Type
      | Keyword::Interface
      | Keyword::Union
      | Keyword::Enum
      | Keyword::Input
      | Keyword::Mod
      | Keyword::Const,
    ) => name,
    Some(Keyword::Directive) => matches!(kind, Kind::At),
    Some(Keyword::Schema) => matches!(kind, Kind::At | Kind::LBrace),
    Some(Keyword::Extend) => matches!(kind, Kind::Identifier) && is_extendable(spelled),
    Some(Keyword::Use) => {
      name
        || matches!(
          kind,
          Kind::InlineString | Kind::Tilde | Kind::Caret | Kind::DotDot
        )
    }
    Some(Keyword::Query | Keyword::Mutation | Keyword::Subscription) => {
      name || matches!(kind, Kind::LBrace | Kind::LParen | Kind::At | Kind::LAngle)
    }
    Some(Keyword::Fragment) => name || matches!(kind, Kind::LAngle),
    _ => false,
  }
}

/// Whether the production `goes` names takes the `at`-th token of a head that is no trivia, of
/// `kind`, spelled `spelled`: `Some(true)` where it takes it and the next token decides,
/// `Some(false)` where it cannot take it and the run may end there, and `None` where it goes on
/// past what a head can decide: a member written whole, a key that goes on as a path or a typed
/// form, a bracket a run or a key opens, a run's closer, and, in a run, a token its production is
/// written with that it cannot take there. The last is a token that violates the production, which
/// the production reports where it reads it, so no item starts at the head: a `::` behind a
/// literal, a `!` behind a parameter's name, an operator behind a value (Codex #323 R14, R16).
///
/// `flow` is where a run stands behind the tokens taken, which a taken token moves; it is
/// [`Flow::start`] at the head, and a member's or a closer's does not move.
fn takes(
  goes: Goes,
  at: usize,
  kind: Kind,
  spelled: Option<Keyword>,
  flow: &mut Flow,
) -> Option<bool> {
  match goes {
    Goes::Closer => Some(false),
    Goes::Member { keyed, wanted } => {
      if at == 0 {
        match kind {
          Kind::LBracket | Kind::LBrace if keyed => None,
          kind if keyed => Some(starts_value(kind)),
          kind => Some(kind == Kind::Identifier),
        }
      } else if kind == wanted || (keyed && continues_a_value(kind)) {
        None
      } else {
        Some(false)
      }
    }
    Goes::Run(of @ (Of::Types | Of::Params)) => match kind {
      Kind::LBracket | Kind::LAngle | Kind::RBracket | Kind::RAngle => None,
      kind => run_takes(of, kind, spelled, flow),
    },
    Goes::Run(of @ Of::Values) => match kind {
      Kind::LBracket
      | Kind::LBrace
      | Kind::LParen
      | Kind::LAngle
      | Kind::RBracket
      | Kind::RBrace
      | Kind::RParen
      | Kind::RAngle => None,
      kind => run_takes(of, kind, spelled, flow),
    },
  }
}

/// [`takes`] for a run of `of`, past the brackets: where `flow` goes on with the token, it takes
/// it; where the production is written with the token and cannot take it there, the token violates
/// it and the answer is `None`; where it is written with no such token, the run may end there.
fn run_takes(of: Of, kind: Kind, spelled: Option<Keyword>, flow: &mut Flow) -> Option<bool> {
  match flow.step(of, kind, spelled) {
    Some(next) => {
      *flow = next;
      Some(true)
    }
    None if of.written_with(kind) => None,
    None => Some(false),
  }
}

/// Whether a token of `kind`, behind the first token of a map's key, settles the key as the
/// entry's: the entry's `=>`, or a token a value goes on with. [`takes`] answers `None` for a key
/// there, so no item starts at the key, and this is that answer.
#[inline]
pub(crate) fn settles_key(kind: Kind) -> bool {
  takes(
    Goes::Member {
      keyed: true,
      wanted: Kind::FatArrow,
    },
    1,
    kind,
    None,
    &mut Flow::Fresh,
  )
  .is_none()
}

/// Whether a token of `kind` goes on with a value that a name stands at the head of, as the
/// syntactic layer's value reads it: a path's `::`, a typed object's `{`, a typed value's `(`, a
/// typed form's `<`, a collection's `!` behind `set` or `map`, and in a schema position an
/// expression's operator, which a block is offered for.
const fn continues_a_value(kind: Kind) -> bool {
  matches!(
    kind,
    Kind::PathSeparator | Kind::LBrace | Kind::LParen | Kind::LAngle | Kind::Bang
  ) || continues_an_expression(kind)
}

/// Whether `keyword` is an executable definition's: `query`, `mutation`, `subscription` and
/// `fragment`.
#[inline]
const fn is_executable_keyword(keyword: Option<Keyword>) -> bool {
  matches!(
    keyword,
    Some(Keyword::Query | Keyword::Mutation | Keyword::Subscription | Keyword::Fragment)
  )
}

/// Whether `keyword` is an operation's type: `query`, `mutation` or `subscription`.
#[inline]
const fn is_operation_keyword(keyword: Option<Keyword>) -> bool {
  matches!(
    keyword,
    Some(Keyword::Query | Keyword::Mutation | Keyword::Subscription)
  )
}

/// Whether a root that reads the executable definitions where `executable` says so dispatches at
/// a name spelled `keyword`: every keyword a root restarts at at a mixed root, and at a type-system
/// root and in a module's body those [`starts_mod_item`] names.
#[inline]
const fn dispatches(keyword: Option<Keyword>, executable: bool) -> bool {
  restarts_a_root(keyword) && (executable || !is_executable_keyword(keyword))
}

/// Whether a token of `kind` starts a path: a name, or a root's sigil.
#[inline]
const fn is_path_head(kind: Option<Kind>) -> bool {
  matches!(
    kind,
    Some(Kind::Identifier | Kind::Tilde | Kind::DotDot | Kind::Caret)
  )
}

/// Lenient(B), the location rule's reading of main at `b`, the first token that is no trivia
/// behind the keyword-spelled location, spelled `spelled`: whether main, which reads the name as a
/// location and goes on at `b`, certainly builds nothing counted there. It reads `b` and, at a
/// keyword the root dispatches, the token behind it, which `ends` says is a `:` or the end of
/// input. It succeeds, and so answers `false`, at a `|`, any `}`, a string, a `{` where the root
/// reads a shorthand operation, and a keyword the root dispatches with a token behind it that is
/// neither; it fails, and so answers `true`, at everything else: junk, such a keyword with a `:`
/// or the end of input behind it, and a `{` where the root reads no shorthand. A selection that
/// raises leaves no shorthand behind, so the success at a `{` is a doubt resolved to main.
///
/// A `where` at `b` is the directive definition's own clause to main, and the caller decides it
/// before this test where the head ends at it: [`where_fails_ahead`] reads the clause. Where the
/// head reads past a `where`, an operation's or a fragment's name, this test fails, as main's
/// clause does there.
#[inline]
const fn main_builds_nothing(
  b: Kind,
  spelled: Option<Keyword>,
  ends: bool,
  executable: bool,
) -> bool {
  match b {
    Kind::Pipe | Kind::RBrace | Kind::InlineString | Kind::BlockString => false,
    Kind::LBrace => !executable,
    Kind::Identifier if dispatches(spelled, executable) => ends,
    _ => true,
  }
}

/// Whether `word`, the keyword a name behind a definition named `where` spells, is a word the
/// header of the definition `keyword` begins reads at its first step: `implements` behind any of
/// the six type kinds, `where` behind a scalar, an object, an interface or an input object, and
/// `as` behind a `use` item.
#[inline]
const fn opens_header(keyword: Option<Keyword>, word: Option<Keyword>) -> bool {
  match word {
    Some(Keyword::Implements) => matches!(
      keyword,
      Some(
        Keyword::Scalar
          | Keyword::Type
          | Keyword::Interface
          | Keyword::Union
          | Keyword::Enum
          | Keyword::Input
      )
    ),
    Some(Keyword::Where) => matches!(
      keyword,
      Some(Keyword::Scalar | Keyword::Type | Keyword::Interface | Keyword::Input)
    ),
    Some(Keyword::As) => matches!(keyword, Some(Keyword::Use)),
    _ => false,
  }
}

/// What the first member of a body is, where the location rule asks for its must step behind the
/// body's `{`.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub(crate) enum First {
  /// A field: its name, then a `(` or a `:`.
  Field,
  /// An input value: its name, then a `:`.
  InputValue,
  /// Not asked: an enum's first value.
  Unasked,
}

/// One place of the peek window, as a head's read takes it.
#[derive(Debug, Clone)]
pub(crate) enum Seen<T> {
  /// Not read: the window came back short of the place, where the input ends in front of it.
  Short,
  /// A trivia token, and where it stands.
  Trivia(SimpleSpan),
  /// A significant token: its kind, the keyword it spells where it spells one, and the token
  /// itself with its span.
  Token(Kind, Option<Keyword>, Spanned<T, SimpleSpan>),
}

/// What a head's read takes of `entry`, the window's token and its span where it holds one.
#[inline]
fn seen<S>(entry: Option<(&LosslessToken<S>, &SimpleSpan)>) -> Seen<LosslessToken<S>>
where
  LosslessToken<S>: Clone + DowncastRef<Keyword>,
{
  match entry {
    None => Seen::Short,
    Some((token, span)) if token.is_trivia() => Seen::Trivia(*span),
    Some((token, span)) => Seen::Token(
      token.kind(),
      keyword_of(token),
      Spanned::new(*span, Clone::clone(token)),
    ),
  }
}

/// The probe frontier of one loop that asks [`item_start`] at its heads (Codex #323 R6, R7, R8):
/// the tokens that are no trivia the last probe that read read from its head on, the head first,
/// in order, through the peek window and its one look-ahead, as [`read_from_head`] reads them,
/// and how that read ended.
///
/// A probe reads until its own decision is settled and, behind it, the decision of every head it
/// read that a probe of the same loop may ask at, a description or a keyword the loop reads, with
/// no cap on the count: a run of such heads is read once, each token of it lexed by this read and
/// by the parse, and by nothing else. So a head behind it finds the tokens its decision asks of
/// here, and its probe lexes nothing. Where the read that left them met the end of input, a
/// lexical error or a stop, or the look-ahead meter was shut, a head whose decision runs past them
/// reads them as that read did: the end of input as no token, a lexical error as no evidence, and
/// a shut meter as a cut. A head not here reads for itself.
///
/// A member's speculation that is given back, a name's with no `:` behind it or a map key's whose
/// next token settles nothing, hands what it read to the probe at the same head through it, by
/// [`Frontier::hand`], so that probe lexes nothing again either. Each loop that asks at its heads
/// holds one for all the probes it makes and the speculations in front of them, and every other
/// probe holds its own, so no probe reads a frontier another loop left.
#[derive(Debug)]
pub(crate) struct Frontier<T> {
  read: std::vec::Vec<Behind<T>>,
  ended: Ended,
  /// The place in `read` the last head located stood at, where [`Frontier::locate`] begins its
  /// search for the next: a loop's heads are asked in the order of the source.
  at: usize,
  /// Whether a read behind a head goes on for the decisions of the heads behind it. A loop's
  /// frontier does, since it keeps the tokens for its later probes; a probe's own, discarded after
  /// one decision, reads the head's decision only (Codex #323 R10).
  chain: bool,
}

impl<T> Default for Frontier<T> {
  fn default() -> Self {
    Self {
      read: std::vec::Vec::new(),
      ended: Ended::Read,
      at: 0,
      chain: true,
    }
  }
}

impl<T> Frontier<T> {
  /// A frontier for one probe whose tokens are discarded behind its one decision: its read stops
  /// at the token that settles that decision, and chains no look-ahead through the heads behind
  /// it, which no later probe would read there (Codex #323 R10).
  pub(crate) fn single() -> Self {
    Self {
      chain: false,
      ..Self::default()
    }
  }
}

/// Where the token `seen` begins, counted in tests as one comparison of a lookup.
fn start_of<T>(seen: &Behind<T>) -> usize {
  #[cfg(all(test, feature = "std"))]
  compares::bump();
  seen.found.span.start()
}

impl<T> Frontier<T> {
  /// Where in the tokens recorded the token that starts at `head` stands, where it is one of them.
  /// They are in the order of the source and a loop asks at its heads in that order, so the search
  /// begins at the place the last head stood and gallops forward: a head that follows the last
  /// costs a comparison or two whatever the length of what is recorded, and a run of heads costs
  /// time linear in the tokens it crosses (Codex #323 R9).
  fn locate(&mut self, head: usize) -> Option<usize> {
    let len = self.read.len();
    let from = self.at.min(len);
    let here = self.read.get(from).map(start_of);
    let found = if here == Some(head) {
      Some(from)
    } else if here.is_some_and(|here| here < head) {
      let mut bound = 1;
      while from + bound < len && start_of(&self.read[from + bound]) < head {
        bound *= 2;
      }
      let end = (from + bound + 1).min(len);
      self.read[from..end]
        .binary_search_by_key(&head, start_of)
        .ok()
        .map(|index| from + index)
    } else {
      self.read[..from].binary_search_by_key(&head, start_of).ok()
    };
    if let Some(index) = found {
      self.at = index;
    }
    found
  }

  /// The tokens recorded behind the token that starts at `head`, where it is one of them, as
  /// [`Frontier::locate`] finds it.
  fn behind(&mut self, head: usize) -> Option<&[Behind<T>]> {
    let index = self.locate(head)?;
    self.read.get(index + 1..)
  }

  /// Whether the tokens behind a head, `behind`, settle the decision `first` begins, or no read
  /// past them could find more for it: the read that left them ended at anything but a decided
  /// decision.
  fn settles(&self, behind: &[Behind<T>], first: Settles) -> bool {
    let mut settles = first;
    behind
      .iter()
      .any(|token| !settles.reads_on(token.kind, token.spelled))
      || self.ended != Ended::Read
  }

  /// Empties it for a read from a new head.
  fn reset(&mut self) {
    self.read.clear();
    self.ended = Ended::Read;
    self.at = 0;
  }

  /// What a member's speculation read and gave back, handed to the probe at the same head that
  /// follows it (Codex #323 R6): `read`, the head and the tokens behind it, each read by
  /// [`head_seen`], in place of any read before, and how the read `ended` behind them. The probe
  /// decides on them and reads nothing, so what the speculation lexed is lexed once more, by the
  /// parse, and by nothing else.
  pub(crate) fn hand(&mut self, read: &[Option<Behind<T>>], ended: Ended)
  where
    T: Clone,
  {
    self.reset();
    self.read.extend(read.iter().flatten().cloned());
    self.ended = ended;
  }
}

/// Where the decision of one head stands in a read of the tokens behind it, as the loop in
/// [`item_start`] reads them, so that a read stops at the token that settles it and lexes nothing
/// behind it (Codex #323 R6): not behind a run's closer, which the read behind the run crosses
/// next and an item's end may read ahead of again.
#[derive(Debug, Clone, Copy)]
pub(crate) struct Settles {
  goes: Goes,
  /// The place, among the head's tokens that are no trivia, of the next token read.
  read: usize,
  /// The place of the keyword, behind a description where one stands.
  keyword_at: usize,
  /// Whether the production stopped at a token read already.
  stopped: bool,
  /// Where the production stands behind the tokens read: what the next token follows.
  flow: Flow,
}

impl Settles {
  /// The decision of a head of `kind`, spelled `spelled`, a description's where `described`,
  /// against `goes`, before a token behind it is read: `None` where the production goes on past
  /// the head itself, which settles it with nothing read.
  fn new(goes: Goes, kind: Kind, spelled: Option<Keyword>, described: bool) -> Option<Self> {
    let mut flow = Flow::start(goes);
    let stopped = !takes(goes, 0, kind, spelled, &mut flow)?;
    Some(Self {
      goes,
      read: 1,
      keyword_at: usize::from(described),
      stopped,
      flow,
    })
  }

  /// Whether the decision reads on behind a token of `kind`, spelled `spelled`, the next it reads,
  /// as the loop in [`item_start`] does: not at a token the production goes on past, which decides
  /// it, and behind a token it stops at, only to the token behind the keyword.
  fn reads_on(&mut self, kind: Kind, spelled: Option<Keyword>) -> bool {
    if !self.stopped {
      match takes(self.goes, self.read, kind, spelled, &mut self.flow) {
        None => return false,
        Some(false) => self.stopped = true,
        Some(true) => {}
      }
    }
    self.read += 1;
    (!self.stopped && self.read < HEAD_TOKENS) || self.read <= self.keyword_at + 1
  }
}

/// The decisions one read of the tokens behind a head is still made for: the head's own, and,
/// where `chain`, the decision of every head behind it that a probe of the same loop may ask at, a
/// description or a keyword the loop's `policy` reads, each begun where its head is read. The read
/// goes on while any is undecided. A head's decision asks of at most [`HEAD_TOKENS`] tokens behind
/// it, so no more than that many are undecided at once.
#[derive(Debug, Clone, Copy)]
pub(crate) struct Reads {
  goes: Goes,
  policy: Policy,
  chain: bool,
  undecided: [Option<Settles>; HEAD_TOKENS],
}

impl Reads {
  /// A read for the decision `first`, and where `chain`, for every head behind it.
  fn new(goes: Goes, policy: Policy, first: Settles, chain: bool) -> Self {
    let mut undecided = [None; HEAD_TOKENS];
    undecided[0] = Some(first);
    Self {
      goes,
      policy,
      chain,
      undecided,
    }
  }

  /// A read of the one token behind a head.
  fn one() -> Self {
    let first = Settles {
      goes: Goes::Closer,
      read: 1,
      keyword_at: 0,
      stopped: true,
      flow: Flow::Fresh,
    };
    Self::new(Goes::Closer, Policy::SCHEMA, first, false)
  }

  /// Whether a decision is still undecided.
  fn reads_on(&self) -> bool {
    self.undecided.iter().any(Option::is_some)
  }

  /// A token of `kind`, spelled `spelled`, read: every undecided decision takes it, and where it
  /// is a head a probe of the loop may ask at, its own decision begins behind it.
  fn read(&mut self, kind: Kind, spelled: Option<Keyword>) {
    for slot in &mut self.undecided {
      if let Some(settles) = slot
        && !settles.reads_on(kind, spelled)
      {
        *slot = None;
      }
    }
    let described = matches!(kind, Kind::InlineString | Kind::BlockString);
    let head =
      described || (kind == Kind::Identifier && dispatches(spelled, self.policy.executable));
    if self.chain
      && head
      && let Some(settles) = Settles::new(self.goes, kind, spelled, described)
      && let Some(slot) = self.undecided.iter_mut().find(|slot| slot.is_none())
    {
      *slot = Some(settles);
    }
  }
}

/// How a read of the tokens behind a head ended.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub(crate) enum Ended {
  /// Every decision it was made for is decided: a read past it could find more.
  Read,
  /// The look-ahead meter was shut, and nothing past the cache was read; or the read was not to
  /// read past the cache.
  Meter,
  /// The end of input ended it.
  Input,
  /// A lexical error or a stop ahead ended it, which is no evidence: no decision is made as though
  /// the source behind it were absent, and the parse reports it where it reads it (Codex #323 R8).
  Lexical,
}

/// A token that is no trivia behind a head, as a probe read it.
#[derive(Debug, Clone)]
pub(crate) struct Behind<T> {
  /// Its kind.
  kind: Kind,
  /// The keyword it spells, where it spells one.
  spelled: Option<Keyword>,
  /// The token and its span, as the probe read them: what a stop reports in place of the `:`.
  found: Spanned<T, SimpleSpan>,
}

// ---------------------------------------------------------------------------------------------
// The wrappers. Each one binds this dialect's tables to `crate::lossless::recover`'s logic and adds
// nothing else; the `lossless_production!` bundle is what makes them nameable from a production
// without a turbofish per argument.
//
// The substrate's restart predicate takes `fn(&L::Token) -> bool`, never `fn(Kind) -> bool`, so
// that it never has to name a kind space. The adapter is a non-capturing closure at the call site
// rather than a named item: written as a `fn` it would need the token's `Token<'a>` bound restated,
// because a lossless `Token` impl is generated per concrete slice type — and inside a
// `lossless_production!` body that bound is already in scope.
// ---------------------------------------------------------------------------------------------

use crate::lossless::lossless_production;

lossless_production! {
  dialect = graphqlx::lossless;
  expressions;

  /// A list ran to end of input before its `]` arrived. [`crate::lossless::recover::unclosed`]
  /// with this pair's marker.
  fn unclosed_list<'inp, Src, Ctx>(inp, open: SimpleSpan) {
    crate::lossless::recover::unclosed(
      inp,
      UnclosedBracket::<SimpleSpan, GraphQLx>::bracket_of(open),
    )
  }

  /// A brace-delimited value — an object, a `set!{ … }` or a `map!{ … }` — ran to end of input
  /// before its `}` arrived.
  fn unclosed_object<'inp, Src, Ctx>(inp, open: SimpleSpan) {
    crate::lossless::recover::unclosed(inp, UnclosedBrace::<SimpleSpan, GraphQLx>::brace_of(open))
  }

  /// A parenthesised list — an argument list or a variables definition — ran to end of input
  /// before its `)` arrived.
  fn unclosed_parens<'inp, Src, Ctx>(inp, open: SimpleSpan) {
    crate::lossless::recover::unclosed(inp, UnclosedParen::<SimpleSpan, GraphQLx>::paren_of(open))
  }

  /// A generic list ran to end of input before its `>` arrived.
  ///
  /// **The pair GraphQL has no counterpart for**, and the reason
  /// [`FromUnclosed`](tokora::emitter::FromUnclosed) is generic over the delimiter marker: one impl
  /// covers all four pairs, so this one costs a constructor call and no new bound. It reaches
  /// `Unclosed::Angle` rather than the catch-all's untyped note because `lossless/mod.rs` lists
  /// `"<>"` — pinned by `tests/lossless_x_errors.rs`.
  fn unclosed_angle<'inp, Src, Ctx>(inp, open: SimpleSpan) {
    crate::lossless::recover::unclosed(inp, UnclosedAngle::<SimpleSpan, GraphQLx>::angle_of(open))
  }

  /// Nothing that could start one of `expected` is here. **Report, and consume nothing.**
  /// [`crate::lossless::recover::report_unexpected`]; that function's docs say when to reach for it
  /// rather than for [`unexpected`], and each of the shapes it serves is a bug if it consumes.
  fn report_unexpected<'inp, Src, Ctx>(inp, expected: &'static [Kind]) {
    crate::lossless::recover::report_unexpected(inp, expected)
  }

  /// A `::` at the head, where a type or a value begins: a path's root is written in front of its
  /// first `::`, so this one roots nothing. Reported as the syntactic layer's `ty` and value refuse
  /// it, `leading-path-separator` at the `::`, and **nothing is consumed**: the caller takes the
  /// `::` behind the report, alone, and reads what stands behind it.
  fn report_leading_separator<'inp, Src, Ctx>(inp) {
    if let Some(span) = inp.peek_head_map(|token| *token.span)? {
      inp.emit_error(Spanned::new(span, FromLeadingSeparator::leading_separator(span)))?;
    }
    Ok(())
  }

  /// Nothing that could start one of `expected` is here, and there is still input.
  /// [`crate::lossless::recover::unexpected`] with this dialect's four pairs and its restart
  /// predicate.
  ///
  /// Inside a `const { … }` block, where the lexer's state says it is, this is a guard that no
  /// text reaches: every production there recovers through `value.rs`'s `block_junk`, which reads
  /// a bracket through the production that owns its closer. Here it reports and takes one token,
  /// so the shared scan, whose one depth over every pair reads past what a block's productions
  /// read next, never runs in the block's mode.
  fn unexpected<'inp, Src, Ctx>(inp, expected: &'static [Kind]) {
    if inp.state().in_const_block() {
      crate::lossless::recover::report_unexpected(inp, expected)?;
      return skip_one::<Src, Ctx>(inp);
    }
    // #168's scan allowance. Read here rather than inside the substrate helper because the
    // committed side is `smear-lexer`'s token tally and `crate::lossless::recover` may not name
    // that crate — `lossless_isolation.rs` enforces it. **Both numbers are produce-events**, and
    // the byte count that reads so naturally in this position is the unsound version: one comment
    // token carries arbitrarily many bytes, so bytes grow without the meter growing and the guard
    // stays open. See `allowances`.
    let (exhausted, _) = crate::lossless::recover::allowances(
      inp.token_budget(),
      inp.state().token().tokens(),
    );
    crate::lossless::recover::unexpected(
      inp,
      expected,
      delimiters,
      |t| is_sync_point(kind_of(t)),
      K::Error.raw(),
      exhausted,
    )
  }

  /// A document entry returned `Err`: skip its wreckage and stop **before** the next entry's head.
  ///
  /// [`crate::lossless::recover::resync_to`], which reports nothing — the failed entry's own
  /// `expect` already emitted at the position the failure happened, and a second diagnostic here
  /// would point at whatever the resync happens to start on.
  fn resync_to_definition<'inp, Src, Ctx>(inp) {
    // #168's scan allowance. Read here rather than inside the substrate helper because the
    // committed side is `smear-lexer`'s token tally and `crate::lossless::recover` may not name
    // that crate — `lossless_isolation.rs` enforces it. **Both numbers are produce-events**, and
    // the byte count that reads so naturally in this position is the unsound version: one comment
    // token carries arbitrarily many bytes, so bytes grow without the meter growing and the guard
    // stays open. See `allowances`.
    let (exhausted, _) = crate::lossless::recover::allowances(
      inp.token_budget(),
      inp.state().token().tokens(),
    );
    crate::lossless::recover::resync_to(
      inp,
      delimiters,
      |t| is_definition_start(kind_of(t), keyword_of(t)),
      K::Error.raw(),
      exhausted,
    )
  }

  /// An item of a module's body returned `Err`: skip its wreckage and stop **before** the body's
  /// next restart point — the head of an item, or the `}` that ends the body.
  ///
  /// [`crate::lossless::recover::resync_to_closing`], which reports nothing, with the one pair a
  /// body is delimited by. `floor` is how many braces were open once the body's own `{` was read.
  /// The braces open above it now are the ones the wreckage opened and did not close, and the
  /// scan spends that many `}` on the wreckage before anything can restart the body.
  ///
  /// # What the skip does not promise
  ///
  /// Which `}` ends the body is the brace count's to say, in the body itself, and never this
  /// skip's: so nothing below can put an item in the wrong module, and what it costs is
  /// diagnostics.
  ///
  /// - **A skip that does not scan.** Under an exhausted scan allowance, or after a scan that ran
  ///   to the end of the text without finding a restart point, one token is taken into an
  ///   `Error` node and the body's next turn starts from the token after it. An item keyword
  ///   inside the wreckage can then start an item, and the item stands in the module the braces
  ///   say it does.
  /// - **A string inside parentheses.** The scan balances braces alone, so a string between a
  ///   `(` and its `)` is a restart point like any other: the next turn reads it as a
  ///   description, and the rest of the parenthesised run is junk of its own.
  fn resync_to_mod_item<'inp, Src, Ctx>(inp, floor: usize) {
    // One read of the lexer's state serves both numbers, and it is read here rather than inside
    // the substrate helper for the reason `resync_to_definition` gives: the state is
    // `smear-lexer`'s, and `crate::lossless::recover` may not name that crate. It is the state at
    // the committed position, so a head that is only peeked is in neither number.
    let state: super::LexerState = inp.state();
    let (exhausted, _) = crate::lossless::recover::allowances(
      inp.token_budget(),
      state.token().tokens(),
    );
    crate::lossless::recover::resync_to_closing(
      inp,
      braces,
      |t| is_mod_restart_point(kind_of(t), keyword_of(t)),
      state.brace_depth().saturating_sub(floor),
      K::Error.raw(),
      exhausted,
    )
  }

  /// Something that starts no item stands between two items of a module's body. **One report**,
  /// at the run's first token, and then [`resync_to_mod_item`] skips to the body's next restart
  /// point.
  ///
  /// When the head of an item or the body's `}` follows the run and the scan allowance is open,
  /// the whole run costs that one diagnostic and one `Error` node, where a report for each token
  /// would cost one of each per token. A `}` that closes a brace the junk opened is part of the
  /// run: `floor` is what tells it from the body's own. Otherwise the skip takes one token and the
  /// next turn reports again, so the run costs a report per token: [`resync_to_mod_item`] says
  /// when that happens, and why it misplaces nothing.
  fn skip_mod_junk<'inp, Src, Ctx>(inp, floor: usize) {
    crate::lossless::recover::report_unexpected(inp, MOD_ITEM_HEADS)?;
    resync_to_mod_item::<Src, Ctx>(inp, floor)
  }

  /// One token, whatever it is, into an `Error` node, and nothing at the end of input.
  ///
  /// What a loop does when a turn of it has left the input where it found it, so that its
  /// termination rests on the position and not on what any production happens to consume.
  fn skip_one<'inp, Src, Ctx>(inp) {
    let mark = inp.cst_mark();
    if inp.try_expect_or_stop(|_| true)?.is_some() {
      inp.cst_start_at(mark, K::Error.raw());
      inp.cst_finish(K::Error.raw());
    }
    Ok(())
  }
}

// ---------------------------------------------------------------------------------------------
// What a list on a definition's header reads at its head before it ends there. The window reads
// are for a head a valid list can hold and make no report but the stop's own; the look-ahead is for
// a head no valid list holds, is made behind that head's report, and is given back. A directive
// definition's location spelled like a definition's keyword is decided by one look-ahead of the
// same kind, the location rule's: a head reader per keyword, each the unconditional prefix of that
// definition's production written step by step; Lenient's test of main's reading at the token
// behind the name, main's `where` clause among it; and a header reader per kind, which reads the
// rest of the header by the production's steps, crossing each group to its closer, and a body's
// first member's must step.
//
// Every token a look-ahead crosses on its way to its evidence passes `cross`. A reader takes no
// token itself but the structure it reads, the head, an `@`, an `=`, a `|`, a path's sigils and
// `::`, the owner's body's `{` and `}` and a group's own opener and closer, and its terminal
// evidence. Every token it takes, trivia among them, it takes through `kind_ahead` and
// `take_ahead`, within `LOOK_AHEAD_CAP`.
// ---------------------------------------------------------------------------------------------

lossless_production! {
  dialect = graphqlx::lossless;
  expressions;

  /// The token at `at` of the peek window, the head at 0, read through the narrowest window that
  /// holds it, where the active cache retains that window: [`Seen::Short`] where it does not, and
  /// where the window comes back short of it at the end of input. Each place is read once, as
  /// [`window_ahead`] asks for it, so a read lexes no place past the last one it asks for. A stop
  /// or an error the fill meets is returned, for the speculation around it to take back.
  fn window_at<'inp, Src, Ctx>(
    inp,
    at: usize,
    out: &mut Seen<GraphqlxLosslessToken<'inp, Src>>,
  ) {
    let cache = inp.cache();
    if at >= cache.len().saturating_add(cache.remaining()) {
      *out = Seen::Short;
      return Ok(());
    }
    *out = match at {
      1 => inp.peek_map::<U2, _, _>(|window| {
        seen(window.get(1).map(|entry| (entry.token(), entry.span())))
      })?,
      2 => inp.peek_map::<U3, _, _>(|window| {
        seen(window.get(2).map(|entry| (entry.token(), entry.span())))
      })?,
      3 => inp.peek_map::<U4, _, _>(|window| {
        seen(window.get(3).map(|entry| (entry.token(), entry.span())))
      })?,
      4 => inp.peek_map::<U5, _, _>(|window| {
        seen(window.get(4).map(|entry| (entry.token(), entry.span())))
      })?,
      _ => Seen::Short,
    };
    Ok(())
  }

  /// The tokens behind the head the cache retains, read through the peek window while `reads` has
  /// a decision undecided, each that is no trivia pushed onto `frontier`, which holds the head:
  /// by a peek that fills the cache, made inside a speculation that keeps the fill where it met no
  /// lexical error, so that the parse reads those tokens from the cache and valid input lexes
  /// nothing twice (Codex #323 R4, R6). Where the fill meets a lexical error, as [`Reach`] finds
  /// one, a stop, or the end of input behind a run of lexer errors, the speculation is given back
  /// with every report the fill made, and `frontier` ends there, [`Ended::Lexical`]: a probe
  /// reports nothing (Codex #323 R8). It keeps the tokens it read in front of the error, which the
  /// parse lexes again behind it. `taken` is the window's last place read, the head at 0, and
  /// `past` says whether a decision is still undecided where the window runs out of the cache.
  fn window_ahead<'inp, Src, Ctx>(
    inp,
    reads: &mut Reads,
    frontier: &mut Frontier<GraphqlxLosslessToken<'inp, Src>>,
    taken: &mut usize,
    past: &mut bool,
  ) {
    *taken = 0;
    *past = false;
    let Some(head_end) = frontier.read.last().map(|head| head.found.span.end()) else {
      return Ok(());
    };
    let last_at = {
      let cache = inp.cache();
      WINDOW_LAST.min(cache.len().saturating_add(cache.remaining()).saturating_sub(1))
    };
    let end: usize = tokora::Source::len(inp.source());
    let mut reach = Reach::unbounded(head_end, *inp.offset());
    let mut ended = Ended::Read;
    #[cfg(all(test, feature = "std"))]
    let from = *inp.offset();
    let read = &mut frontier.read;
    let kept = inp.attempt(|inp| {
      let kept = 'window: {
        let mut at = 0;
        while reads.reads_on() {
          if at >= last_at {
            *past = true;
            break 'window Some(());
          }
          at += 1;
          let mut token = Seen::Short;
          if window_at::<Src, Ctx>(inp, at, &mut token).is_err() {
            break 'window None;
          }
          let span = match &token {
            Seen::Short => {
              if reach.ends_behind_error(end) {
                break 'window None;
              }
              ended = Ended::Input;
              break 'window Some(());
            }
            Seen::Trivia(span) => *span,
            Seen::Token(_, _, found) => found.span,
          };
          if reach.behind_error(span.start()) {
            break 'window None;
          }
          reach.last = span.end();
          *taken = at;
          if let Seen::Token(kind, spelled, found) = token {
            reads.read(kind, spelled);
            read.push(Behind {
              kind,
              spelled,
              found,
            });
          }
        }
        Some(())
      };
      // What a fill given back lexed, the parse lexes again.
      #[cfg(all(test, feature = "std"))]
      if kept.is_none() {
        relex::record("window", from, *inp.offset());
      }
      kept
    });
    frontier.ended = if kept.is_some() {
      ended
    } else {
      Ended::Lexical
    };
    Ok(())
  }

  /// A read of the tokens behind the head, from scratch, onto `frontier`, which holds the head and
  /// then what is read: through the peek window, by [`window_ahead`], and where `read_on` and a
  /// decision is still undecided where the window runs out of the cache, past it by
  /// [`looks_behind`]. It reads while `reads` has a decision undecided.
  fn read_from_head<'inp, Src, Ctx>(
    inp,
    reads: &mut Reads,
    read_on: bool,
    frontier: &mut Frontier<GraphqlxLosslessToken<'inp, Src>>,
  ) {
    frontier.reset();
    let mut head = None;
    head_seen::<Src, Ctx>(inp, &mut head)?;
    let Some(head) = head else {
      frontier.ended = Ended::Input;
      return Ok(());
    };
    frontier.read.push(head);
    let mut taken = 0;
    let mut past = false;
    window_ahead::<Src, Ctx>(inp, reads, frontier, &mut taken, &mut past)?;
    if past && frontier.ended == Ended::Read {
      if !read_on {
        frontier.ended = Ended::Meter;
        return Ok(());
      }
      looks_behind::<Src, Ctx>(inp, taken, reads, frontier)?;
    }
    Ok(())
  }

  /// The first token that is no trivia behind the head, read as [`read_from_head`] reads one:
  /// `None` where the look-ahead meter is shut with the window spent, or the read meets the end of
  /// input, a lexical error or a stop. `cut` says, for a `None`, whether the meter shut the read.
  fn token_behind<'inp, Src, Ctx>(
    inp,
    out: &mut Option<Behind<GraphqlxLosslessToken<'inp, Src>>>,
    cut: &mut bool,
  ) {
    let mut read = Frontier::default();
    read_from_head::<Src, Ctx>(inp, &mut Reads::one(), true, &mut read)?;
    *out = read.read.get(1).cloned();
    *cut = out.is_none() && read.ended == Ended::Meter;
    Ok(())
  }

  /// The tokens that are no trivia behind the window, pushed onto `frontier` in order, read by
  /// ONE look-ahead, given back, that takes the head and the window's `taken` places behind it,
  /// which the cache holds, and crosses the trivia among and behind the tokens it reads with no
  /// charge, as [`tokens_behind_ahead`] does. It reads while `reads` has a decision undecided,
  /// and no token behind the one that decides the last, so a probe lexes what it reads past the
  /// cache once more than the parse does and no more (al8n/tokora#401 is what would let it lex
  /// nothing again).
  ///
  /// It reports nothing: what it lexes it gives back with every report, and a lexical error it
  /// meets ends it, [`Ended::Lexical`], keeping what it read in front of the error, so the parse
  /// reports the error where it reads it, in the order of the source (Codex #323 R8). The end
  /// says the rest: every decision decided, the look-ahead meter shut with nothing read, or the
  /// end of input.
  fn looks_behind<'inp, Src, Ctx>(
    inp,
    taken: usize,
    reads: &mut Reads,
    frontier: &mut Frontier<GraphqlxLosslessToken<'inp, Src>>,
  ) {
    // `unexpected`'s guard and the look-ahead meter; `allowances` says what each is.
    let (_, look_ahead_open) = crate::lossless::recover::allowances(
      inp.token_budget(),
      inp.state().token().tokens(),
    );
    if !look_ahead_open {
      frontier.ended = Ended::Meter;
      return Ok(());
    }
    #[cfg(all(test, feature = "std"))]
    let from = *inp.offset();
    let read = &mut frontier.read;
    let how = inp.look_ahead(|inp| {
      let mut reach = Reach::unbounded(inp.span().end(), *inp.offset());
      let mut how = Ended::Read;
      let done =
        tokens_behind_ahead::<Src, Ctx>(inp, taken, reads, &mut reach, read, &mut how).is_ok();
      #[cfg(all(test, feature = "std"))]
      relex::record("item head", from, *inp.offset());
      if done { how } else { Ended::Lexical }
    });
    frontier.ended = how;
    Ok(())
  }

  /// A read of the tokens behind the head, from scratch, onto `frontier`, as [`read_from_head`]
  /// reads them: while a decision is undecided, the head's, `first`, and that of every head behind
  /// it a probe of the loop may ask at, so that the loop's later probes read here.
  fn read_behind<'inp, Src, Ctx>(
    inp,
    policy: Policy,
    first: Settles,
    read_on: bool,
    frontier: &mut Frontier<GraphqlxLosslessToken<'inp, Src>>,
  ) {
    let mut reads = Reads::new(first.goes, policy, first, frontier.chain);
    read_from_head::<Src, Ctx>(inp, &mut reads, read_on, frontier)
  }

  /// Where an item starts at the head, under `policy`, against what the production a recovery
  /// stands in reads from the head on, which `goes` names: [`Start::At`] where `policy` lets an
  /// item start at all, outside a definition's body; a description, a keyword `policy`'s loop
  /// reads, or at a mixed root a shorthand query's `{`, stands at the head; the production cannot
  /// go on at one of the head's first [`HEAD_TOKENS`] tokens that are no trivia, which [`takes`]
  /// decides of each in turn; and the head of an item stands there: the keyword and the token
  /// behind it, which [`heads_item`] decides, behind a description neither a `use` item's keyword
  /// nor an extension's, which their production refuses there; or a `{` that the `}` balancing it
  /// answers ahead, which [`closes_ahead`] reads, so that a query left open is no item and no `{`
  /// carries both the production's report and the query's, or that the read's bound leaves
  /// undecided, which is left to the document. Everywhere else [`Start::No`], and the
  /// production reads on: where it takes the head's first tokens, `type ::` going on as a path,
  /// and where a token it asks of is not read. The tokens behind the head's first are read through
  /// the window, and where `read_on`, past it by one look-ahead, across any trivia, as
  /// [`read_from_head`] reads them; the read goes on while this decision, or that of a head behind
  /// it a probe of the same loop may ask at, is undecided, and reads no token behind the one that
  /// decides the last, as [`Reads`] says. Where `frontier`, the
  /// loop's, holds what this decision asks of, the decision reads it there and lexes nothing, as
  /// [`Frontier`] says. Where the token behind the keyword is not read because the look-ahead
  /// meter is shut, the keyword is kept, since the production cannot go on there anyway; a lexical
  /// error in front of a token the decision asks of decides nothing, and the production reads on to
  /// meet it and report it first (Codex #323 R8). Nothing is consumed, and nothing is reported. The
  /// one predicate of where an item starts: see the section above.
  fn item_start<'inp, Src, Ctx>(
    inp,
    policy: Policy,
    goes: Goes,
    read_on: bool,
    frontier: &mut Frontier<GraphqlxLosslessToken<'inp, Src>>,
    out: &mut Start<GraphqlxLosslessToken<'inp, Src>>,
  ) {
    *out = Start::No;
    if !policy.items {
      return Ok(());
    }
    let Some(head) = peek_kind::<Src, Ctx>(inp)? else {
      return Ok(());
    };
    let described = matches!(head, Kind::InlineString | Kind::BlockString);
    // A shorthand operation's head is its `{`, an item a mixed root reads.
    let shorthand = head == Kind::LBrace && policy.executable;
    let keyword = if described || shorthand {
      None
    } else {
      peek_as::<Src, Ctx, Keyword>(inp)?
    };
    if !described
      && !shorthand
      && (head != Kind::Identifier || !dispatches(keyword, policy.executable))
    {
      return Ok(());
    }
    // The head's tokens that are no trivia, as far as they are read: each one's kind and the
    // keyword it spells.
    let mut tokens: [(Kind, Option<Keyword>); HEAD_TOKENS] = [(head, keyword); HEAD_TOKENS];
    let mut flow = Flow::start(goes);
    let mut stop = match takes(goes, 0, head, keyword, &mut flow) {
      None => return Ok(()),
      Some(false) => Some(None),
      Some(true) => None,
    };
    if shorthand {
      if let Some(found) = stop {
        let mut closes = false;
        closes_ahead::<Src, Ctx>(inp, &mut closes)?;
        if closes {
          *out = Start::At { found };
        }
      }
      return Ok(());
    }
    // The shape asks of the keyword, behind a description where one stands, and the token behind.
    let keyword_at = usize::from(described);
    let first = Settles {
      goes,
      read: 1,
      keyword_at,
      stopped: stop.is_some(),
      flow,
    };
    // The loop's frontier: where the last probe that read read this head and what this decision
    // asks of, the decision reads it there and nothing is lexed. Anywhere else this probe reads
    // from the head on, for its own decision and those of the heads behind it, and what it reads
    // is the frontier.
    let head_at = inp.peek_head_map(|token| token.span.start())?;
    // Located once, and again only behind a read that began the frontier over: both questions of a
    // head ask of the one suffix (Codex #323 R9).
    let mut located = head_at.and_then(|at| frontier.locate(at));
    let settled =
      located.is_some_and(|index| frontier.settles(&frontier.read[index + 1..], first));
    if !settled {
      read_behind::<Src, Ctx>(inp, policy, first, read_on, frontier)?;
      located = head_at.and_then(|at| frontier.locate(at));
    }
    let behind = located.map_or(&[][..], |index| &frontier.read[index + 1..]);
    let cut = frontier.ended == Ended::Meter;
    let mut read = 1;
    let mut kept = false;
    while (stop.is_none() && read < HEAD_TOKENS) || read <= keyword_at + 1 {
      let Some(token) = behind.get(read - 1) else {
        // A token the production's answer waits on is no evidence; one the shape alone asks of
        // keeps the keyword where only the budget stopped the read.
        kept = stop.is_some() && cut && read == keyword_at + 1;
        break;
      };
      tokens[read] = (token.kind, token.spelled);
      if stop.is_none() {
        match takes(goes, read, token.kind, token.spelled, &mut flow) {
          None => return Ok(()),
          Some(false) => stop = Some(Some(token.found.clone())),
          Some(true) => {}
        }
      }
      read += 1;
    }
    let Some(found) = stop else {
      return Ok(());
    };
    let (kind, keyword) = tokens[keyword_at];
    let stands = if read > keyword_at + 1 {
      let (b, spelled) = tokens[keyword_at + 1];
      kind == Kind::Identifier
        && dispatches(keyword, policy.executable)
        && !(described && matches!(keyword, Some(Keyword::Use | Keyword::Extend)))
        && heads_item(keyword, b, spelled, false)
    } else {
      kept
        && kind == Kind::Identifier
        && dispatches(keyword, policy.executable)
        && !(described && matches!(keyword, Some(Keyword::Use | Keyword::Extend)))
    };
    if stands {
      *out = Start::At { found };
    }
    Ok(())
  }

  /// The report a member's `expect` makes where `found` stands in place of its `:`: the same
  /// code, the same span and the same token found, built from what the read that made the stop
  /// read. Nothing is read again, so no budget spent since can leave the stop without its report.
  fn colon_missing<'inp, Src, Ctx>(
    inp,
    found: Spanned<GraphqlxLosslessToken<'inp, Src>, SimpleSpan>,
  ) {
    missing_at::<Src, Ctx>(inp, found, Kind::Colon)
  }

  /// The report a production makes where `found` stands in place of the `wanted` it reads next,
  /// a token an item's head holds behind the head, which [`item_start`] read: the same code, the
  /// same span and the same token found as the production's own `expect` would make there, as
  /// [`colon_missing`] makes for a member's `:`.
  fn missing_at<'inp, Src, Ctx>(
    inp,
    found: Spanned<GraphqlxLosslessToken<'inp, Src>, SimpleSpan>,
    wanted: Kind,
  ) {
    inp.emit_error(crate::lossless::trivia::expected_at::<
      GraphqlxLosslessLexer<'inp, Src>,
      Ctx,
      GraphQLx,
    >(found, wanted))?;
    Ok(())
  }

  /// Where a delimiter left open, at a head inside it, ends in front of an item that starts there,
  /// under `policy`, against what it reads, which `goes` names, its closer `closer` and the heads
  /// `heads` it reports a head against: [`item_start`]'s answer, and where an item starts, the
  /// report the delimiter makes there, against `heads` at the head and as the `closer` missing at
  /// a token behind it, as the syntactic layer's own read reports it. `opened` is how many brackets
  /// stood open behind the delimiter's opener: where more stand open at the head, a delimiter
  /// inside it ended there already and reported, so this one ends with no report of its own.
  /// `frontier` is the delimiter's loop's, which it holds for every head it asks at. `ends` says
  /// whether it ends. Nothing is consumed.
  #[allow(clippy::too_many_arguments)]
  fn ends_at_item<'inp, Src, Ctx>(
    inp,
    policy: Policy,
    goes: Goes,
    closer: Kind,
    heads: &'static [Kind],
    opened: usize,
    frontier: &mut Frontier<GraphqlxLosslessToken<'inp, Src>>,
    ends: &mut bool,
  ) {
    let inner = inp.state().depth() > opened;
    let mut start = Start::No;
    item_start::<Src, Ctx>(inp, policy, goes, true, frontier, &mut start)?;
    let Start::At { found, .. } = start else {
      return Ok(());
    };
    *ends = true;
    match found {
      _ if inner => Ok(()),
      None => report_unexpected::<Src, Ctx>(inp, heads),
      Some(found) => missing_at::<Src, Ctx>(inp, found, closer),
    }
  }

  /// [`ends_at_item`] for the closer check of a list type, which asks it of the head with a
  /// frontier of its own that chains nothing, since the one decision is all it reads, and answers
  /// each head once: `decided`, the answer at the last head asked, is kept by the nested lists a
  /// type holds, which unwind at the one head one after another, each asking what the inner one
  /// did, so the keyword run behind the head and the trivia in it are read once, not once for each
  /// list (Codex #323 R11).
  fn list_ends_at_item<'inp, Src, Ctx>(
    inp,
    policy: Policy,
    closer: Kind,
    heads: &'static [Kind],
    opened: usize,
    decided: &mut Decided<'inp, Src>,
    ends: &mut bool,
  ) {
    let inner = inp.state().depth() > opened;
    let head_at = inp.peek_head_map(|token| token.span.start())?;
    let kept = match (&*decided, head_at) {
      (Some((at, start)), Some(head)) if *at == head => Some(start.clone()),
      _ => None,
    };
    let start = match kept {
      Some(start) => start,
      None => {
        let mut start = Start::No;
        item_start::<Src, Ctx>(
          inp,
          policy,
          Goes::Closer,
          true,
          &mut Frontier::single(),
          &mut start,
        )?;
        if let Some(head) = head_at {
          *decided = Some((head, start.clone()));
        }
        start
      }
    };
    let Start::At { found, .. } = start else {
      return Ok(());
    };
    *ends = true;
    match found {
      _ if inner => Ok(()),
      None => report_unexpected::<Src, Ctx>(inp, heads),
      Some(found) => missing_at::<Src, Ctx>(inp, found, closer),
    }
  }

  /// The token at the head that is no trivia, as [`Behind`] holds one: what a speculation reads to
  /// hand to the probe that follows it, through [`Frontier::hand`]. `None` at the end of input.
  /// Its caller has peeked the head, so this reads the cache and lexes nothing.
  fn head_seen<'inp, Src, Ctx>(inp, out: &mut Option<Behind<GraphqlxLosslessToken<'inp, Src>>>) {
    *out = inp
      .peek_head_map(|token| Spanned::new(*token.span, Clone::clone(token.data)))?
      .map(|found| Behind {
        kind: found.data.kind(),
        spelled: keyword_of(&found.data),
        found,
      });
    Ok(())
  }

  /// Whether [`name_ends_header`] asks anything of the name at the head, at a member position of a
  /// list on `owner`'s header whose `(` the brace count `open_at` stood at: a name spelled like a
  /// keyword `policy`'s loop reads, or like a word the owner reads, with the brace count what it
  /// was behind the `(`. Reads the head's spelling and nothing behind it.
  fn name_asks<'inp, Src, Ctx>(
    inp,
    open_at: usize,
    owner: impl Header,
    policy: Policy,
    asks: &mut bool,
  ) {
    let keyword = peek_as::<Src, Ctx, Keyword>(inp)?;
    *asks = (ends_at_word(owner, keyword) || dispatches(keyword, policy.executable))
      && inp.state().brace_depth() == open_at;
    Ok(())
  }

  /// Whether [`item_start`] asks anything of the name at the head, under `policy`: a name spelled
  /// like a keyword the loop reads, where an item may start at all. Reads the head's spelling and
  /// nothing behind it.
  fn names_an_item<'inp, Src, Ctx>(inp, policy: Policy, asks: &mut bool) {
    *asks = policy.items
      && peek_kind::<Src, Ctx>(inp)? == Some(Kind::Identifier)
      && dispatches(peek_as::<Src, Ctx, Keyword>(inp)?, policy.executable);
    Ok(())
  }

  /// Whether [`item_start`] asks anything of the head of a map's key, under `policy`: a name
  /// spelled like a keyword the loop reads, or a string, which may be an item's description,
  /// where an item may start at all. Reads the head's spelling and nothing behind it.
  fn key_asks<'inp, Src, Ctx>(inp, policy: Policy, asks: &mut bool) {
    *asks = false;
    if policy.items {
      *asks = match peek_kind::<Src, Ctx>(inp)? {
        Some(Kind::InlineString | Kind::BlockString) => true,
        Some(Kind::Identifier) => {
          dispatches(peek_as::<Src, Ctx, Keyword>(inp)?, policy.executable)
        }
        _ => false,
      };
    }
    Ok(())
  }

  /// A member's name at the head, read whole where `wanted`, its `:` or a map entry's `=>`,
  /// stands behind it: the name is taken, the trivia behind it crossed, and `mark` is the anchor in
  /// front of the name that the member's node opens at, which the caller retro-wraps. Where
  /// `wanted` does not stand there, nothing is taken and `mark` is `None`.
  ///
  /// Valid input first (Codex #323 R5): a member whose name has its `:` behind it is valid
  /// input's, read once by the speculation it commits, so no question asked of the name lexes what
  /// it read a second time. Only a member with no `:` there is given back, and the name is then
  /// asked whether an item starts at it: the name and the token behind it, which the speculation
  /// read, are handed to that question through `frontier`, so it reads them there and lexes
  /// nothing again (Codex #323 R6). The speculation covers the name and the token behind it alone.
  ///
  /// A lexical error behind the name is reported where the member reads it, in the order of the
  /// source: the speculation that keeps what it read reads it where the member would, and one
  /// given back takes its report back, and hands over the name alone, with the error ahead of it
  /// as the frontier's end, so the question decides nothing on what stands behind the error
  /// (Codex #323 R8).
  fn name_wanted<'inp, Src, Ctx>(
    inp,
    wanted: Kind,
    frontier: &mut Frontier<GraphqlxLosslessToken<'inp, Src>>,
    mark: &mut Option<tokora::cst::EventMark>,
  ) {
    #[cfg(all(test, feature = "std"))]
    let from = *inp.offset();
    *mark = inp.attempt(|inp| {
      let mark = inp.cst_mark();
      let mut head = None;
      let seen = head_seen::<Src, Ctx>(inp, &mut head).is_ok();
      let named = seen && expect::<Src, Ctx>(inp, Kind::Identifier).is_ok();
      let mut next = None;
      let mut lexical = false;
      let peeked = named && peek_kind_lexed::<Src, Ctx>(inp, &mut next, &mut lexical).is_ok();
      let taken = peeked && next == Some(wanted);
      if named && !taken {
        let mut behind = None;
        let ended = if lexical {
          Ended::Lexical
        } else if !peeked || head_seen::<Src, Ctx>(inp, &mut behind).is_err() || behind.is_none()
        {
          Ended::Input
        } else {
          Ended::Read
        };
        frontier.hand(&[head, behind], ended);
        #[cfg(all(test, feature = "std"))]
        relex::record("member", from, *inp.offset());
      }
      taken.then_some(mark)
    });
    Ok(())
  }

  /// Inside a speculation that keeps what it reads where it decides to, the kind of the next token
  /// that is no trivia, the trivia in front of it taken, as [`peek_kind`] reads it, and `lexical`,
  /// whether the read met a lexical error in front of that token, or in front of the end of input
  /// where it found none, which it reads as [`Reach`] says. The speculation reads past the error as
  /// the production would, and decides on the token behind it only to keep what it read; given
  /// back, it hands over nothing behind the error.
  fn peek_kind_lexed<'inp, Src, Ctx>(inp, out: &mut Option<Kind>, lexical: &mut bool) {
    let mut reach = Reach::unbounded(inp.span().end(), *inp.offset());
    inp.skip_while(|token| {
      if reach.behind_error(token.span.start()) {
        reach.lexical = true;
      }
      let trivia = token.is_trivia();
      if trivia {
        reach.last = token.span.end();
      }
      trivia
    })?;
    *out = peek_kind::<Src, Ctx>(inp)?;
    let end: usize = tokora::Source::len(inp.source());
    *lexical = reach.lexical() || (out.is_none() && reach.ends_behind_error(end));
    Ok(())
  }

  /// At a name at a member position of a list on `owner`'s header: whether the list ends in front
  /// of it, which it does at the start of a definition and at `where`, `repeatable` or `on` where
  /// the owner reads the word, each by what stands behind the name; and where it ends, the report
  /// the member there would make first, the `:` it misses at the token behind the name.
  ///
  /// The spelling is asked first, so a member named like none of those words costs one test of
  /// it. Only behind a spelling that matches are the brace count, which must be what it was behind
  /// the list's `(`, and the token behind the name read: through the peek window as far as the
  /// cache retains it, and past it by a look-ahead, given back, that crosses any trivia with no
  /// charge, as [`token_behind`] reads one, or where the speculation in front of it read them, from
  /// `frontier`. It reads no further than that member reads to its `:`, and reports nothing: a
  /// lexical error in front of the token behind the name leaves no token there, and no stop, so the
  /// member reads on and reports the error where it stands (Codex #323 R8). The look-ahead lexes
  /// what it crosses a second time, where the member reads it. A described member of a directive
  /// definition's own list is asked here too, at its name, behind its description, which stays the
  /// member's.
  ///
  /// What begins at the stop reads on as it reads at a root, and may take in what main reads as a
  /// definition, as a definition or a where clause that begins in the junk does: at a mixed root,
  /// `type T @d(x: 1 type U { f: Int }` builds `U` where main builds the operation `{ f: Int }`,
  /// and `type T @d(x: 1 where K: L { f: Int }` reads `{ f: Int }` as `T`'s body behind its where
  /// clause. Both are among the costs of a stop the repair accepts; no look-ahead decides them.
  fn name_ends_header<'inp, Src, Ctx>(
    inp,
    open_at: usize,
    owner: impl Header,
    policy: Policy,
    frontier: &mut Frontier<GraphqlxLosslessToken<'inp, Src>>,
    ends: &mut bool,
  ) {
    let keyword = peek_as::<Src, Ctx, Keyword>(inp)?;
    let word = ends_at_word(owner, keyword);
    if !word && !dispatches(keyword, policy.executable) {
      return Ok(());
    }
    if inp.state().brace_depth() != open_at {
      return Ok(());
    }
    if word {
      // The stop reports at the token behind the word, so where the read finds none there is no
      // stop. Where the speculation in front of this read the name, the token behind it is the one
      // it handed over through `frontier`, and nothing is read again.
      let head_at = inp.peek_head_map(|token| token.span.start())?;
      let mut behind = None;
      match head_at.and_then(|at| frontier.behind(at)) {
        Some(read) => behind = read.first().cloned(),
        None => token_behind::<Src, Ctx>(inp, &mut behind, &mut false)?,
      }
      if let Some(behind) = behind
        && word_goes_on(behind.kind, behind.spelled)
      {
        colon_missing::<Src, Ctx>(inp, behind.found)?;
        *ends = true;
      }
      return Ok(());
    }
    let mut start = Start::No;
    item_start::<Src, Ctx>(
      inp,
      policy,
      Goes::Member {
        keyed: false,
        wanted: Kind::Colon,
      },
      true,
      frontier,
      &mut start,
    )?;
    if let Start::At {
      found: Some(found), ..
    } = start
    {
      colon_missing::<Src, Ctx>(inp, found)?;
      *ends = true;
    }
    Ok(())
  }

  /// Behind a report a part of an item made at the head without consuming it, where nothing of the
  /// item reads that head: the head is left where the loop around the item takes it without a
  /// report of its own, and skipped everywhere else, so that no token carries two reports.
  ///
  /// It is left at the end of input; at a `}` while a brace is open, which closes a block the item
  /// stands in, a module's body; and at the head of an item the loop reads, a description, a
  /// keyword or a mixed root's shorthand `{`, which [`item_start`] decides under the loop's
  /// policy. Anything else is skipped as [`unexpected`] skips behind its report, under the
  /// allowance read here, before the window is.
  fn leave_or_skip<'inp, Src, Ctx>(inp, items: impl Items) {
    let (exhausted, _) = crate::lossless::recover::allowances(
      inp.token_budget(),
      inp.state().token().tokens(),
    );
    let left = match peek_kind::<Src, Ctx>(inp)? {
      None => true,
      Some(Kind::RBrace) => inp.state().brace_depth() > 0,
      Some(Kind::Identifier | Kind::InlineString | Kind::BlockString | Kind::LBrace) => {
        let mut start = Start::No;
        item_start::<Src, Ctx>(
          inp,
          Policy::of(items),
          Goes::Closer,
          true,
          &mut Frontier::single(),
          &mut start,
        )?;
        matches!(start, Start::At { .. })
      }
      Some(_) => false,
    };
    if left {
      return Ok(());
    }
    skip_unexpected::<Src, Ctx>(inp, exhausted)
  }

  /// Behind the report of a name where a directive definition reads a location, a name whose
  /// spelling is no location's: whether the locations end in front of it, which leaves it to the
  /// item loop. They end only at a name spelled like a keyword a root restarts at, and only where
  /// one look-ahead, given back, finds [`competing_ahead`]'s answer: the definition that keyword
  /// begins reads its head by its own production with no report and no part left unread, and then
  /// either one of LG2's two clauses holds or main's reading of the token behind the name builds
  /// nothing there and the definition's header reads clean too. Everywhere else the name is a
  /// location, as main reads it: at a name spelled like no such keyword; at an operation's or a
  /// fragment's keyword where `items` reads no executable definition, without a look-ahead; where
  /// the look-ahead meter is shut; and where the look-ahead meets a stop or an error, or would take
  /// more than [`LOOK_AHEAD_CAP`] tokens.
  ///
  /// No valid location is spelled like such a keyword, so no valid document makes the look-ahead.
  /// What it lexes, at most [`LOOK_AHEAD_CAP`] tokens and any run of lexer errors among them, the
  /// durable produce-event budget sees. The allowance does not: the look-ahead is tokora's
  /// `InputRef::look_ahead`, which counts what it lexed apart and puts back the tokens the cache
  /// held, and the look-ahead meter counts it instead. `crate::lossless::recover::allowances` says
  /// what each is.
  fn location_ends<'inp, Src, Ctx>(
    inp,
    keyword: Option<Keyword>,
    items: impl Items,
    ends: &mut bool,
  ) {
    if !restarts_a_root(keyword) {
      return Ok(());
    }
    // At a type-system root and in a module's body an operation's or a fragment's keyword starts
    // nothing.
    if is_executable_keyword(keyword) && !executable(items) {
      return Ok(());
    }
    // `unexpected`'s guard and the look-ahead meter; `allowances` says what each is.
    let (_, look_ahead_open) = crate::lossless::recover::allowances(
      inp.token_budget(),
      inp.state().token().tokens(),
    );
    let mut starts = false;
    if look_ahead_open {
      // Taken back always: every token the look-ahead reads, every report a lexer makes inside it
      // and any stop it meets go with it, and what it lexed is left out of the allowance.
      #[cfg(all(test, feature = "std"))]
      let from = *inp.offset();
      starts = inp.look_ahead(|inp| {
        let mut reach = Reach::new(inp.span().end(), *inp.offset());
        let mut decided = false;
        let read =
          competing_ahead::<Src, Ctx>(inp, keyword, items, &mut reach, &mut decided).is_ok();
        #[cfg(all(test, feature = "std"))]
        relex::record("location", from, *inp.offset());
        read && decided && !reach.spent() && !reach.lexical()
      });
    }
    *ends = starts;
    Ok(())
  }

  /// [`unexpected`] behind its report: [`crate::lossless::recover::skip_unexpected`] with this
  /// dialect's four pairs and its restart predicate, under the allowance `exhausted` that its
  /// caller read where [`unexpected`] reads it. In a `const { … }` block it takes one token, as
  /// [`unexpected`] does there.
  fn skip_unexpected<'inp, Src, Ctx>(inp, exhausted: bool) {
    if inp.state().in_const_block() {
      return skip_one::<Src, Ctx>(inp);
    }
    crate::lossless::recover::skip_unexpected(
      inp,
      delimiters,
      |t| is_sync_point(kind_of(t)),
      K::Error.raw(),
      exhausted,
    )
  }

  /// [`unexpected`] at a head no valid list holds, at a member position of a list on `owner`'s
  /// header in which nothing the list has read leaves a brace open: its report first, then a
  /// look-ahead, given back, for what the owner reads next, and its skip only where the look-ahead
  /// finds nothing. Where it finds something the list ends in front of the head, which the report
  /// has named.
  ///
  /// The report goes first so that nothing the look-ahead spends of a durable budget can stop the
  /// parse in front of it, and the head is reported once whichever way the look-ahead goes. The
  /// allowance and the look-ahead meter are read where [`unexpected`] reads its allowance, in
  /// front of the report. Where the allowance is spent no look-ahead is made, and the skip takes
  /// what [`unexpected`]'s would; where the meter alone is shut no look-ahead is made either, and
  /// the head reads as [`unexpected`] reads it.
  ///
  /// What the look-ahead costs is what it lexes: at most [`LOOK_AHEAD_CAP`] tokens, trivia among
  /// them, the one it stops at and any run of lexer errors among them, which the cap cannot count,
  /// once at this head. The durable produce-event budget sees all of it, as the real cost it is.
  /// The allowance does not: the look-ahead is tokora's `InputRef::look_ahead`, which counts what
  /// it lexed apart and puts back the tokens the cache held, so the skip behind it lexes none of
  /// them again. The look-ahead meter counts it instead.
  fn unexpected_or_ends<'inp, Src, Ctx>(
    inp,
    expected: &'static [Kind],
    open_at: usize,
    owner: impl Header,
    ends: &mut bool,
  ) {
    if inp.state().in_const_block() {
      return unexpected::<Src, Ctx>(inp, expected);
    }
    // `unexpected`'s guard, read where it reads it, and the look-ahead meter; `allowances` says
    // what each is.
    let (exhausted, look_ahead_open) = crate::lossless::recover::allowances(
      inp.token_budget(),
      inp.state().token().tokens(),
    );
    crate::lossless::recover::report_unexpected(inp, expected)?;
    if look_ahead_open {
      // Taken back always: every token the look-ahead reads, every report a lexer makes inside it
      // and any stop it meets go with it, and what it lexed is left out of the allowance. A stop
      // or an error is no evidence, and the skip below then meets it for real.
      #[cfg(all(test, feature = "std"))]
      let from = *inp.offset();
      let found = inp.look_ahead(|inp| {
        let mut reach = Reach::new(inp.span().end(), *inp.offset());
        let mut read = false;
        let done = ahead::<Src, Ctx>(inp, open_at, owner, &mut reach, &mut read).is_ok();
        #[cfg(all(test, feature = "std"))]
        relex::record("header list", from, *inp.offset());
        done && read && !reach.spent() && !reach.lexical()
      });
      if found {
        *ends = true;
        return Ok(());
      }
    }
    skip_unexpected::<Src, Ctx>(inp, exhausted)
  }

  /// What a look-ahead reads at a head no valid list holds, on `owner`'s header: whether what the
  /// owner reads next stands there.
  ///
  /// - **A `{`:** the owner's body, read by [`body_ahead`]. The `}` that answers it is written,
  ///   and behind it stands the end of input, a `}` that closes a block around the list, or the
  ///   start of a definition.
  /// - **An `@`:** the owner's next directive. One or more, each an `@`, its path and its
  ///   arguments where a `(` follows, and behind them what may stand behind a body, or what the
  ///   owner reads next by its own test.
  /// - **An `=`:** a union's members. A `|` or none, paths between `|`, and behind them what may
  ///   stand behind a body, or a `where` by its test.
  /// - **A string:** the description of a definition that starts behind it.
  ///
  /// Every token it crosses on the way to what it asks about passes [`cross`], and where that
  /// refuses one it finds nothing. So it finds nothing where a definition may begin in what it
  /// crosses, at any depth, where a `{` but the owner's body's stands there, where a directive's
  /// arguments hold a word the owner's list stops at, and where a bracket closes out of order or
  /// nests deeper than the parse has left. Where it meets the end of input in place of what it
  /// asks about, it finds nothing either.
  ///
  /// Every token it takes, trivia among them, it takes within `reach`, through [`kind_ahead`] and
  /// [`take_ahead`], so it takes no more than [`LOOK_AHEAD_CAP`]: where it would, `reach` is spent
  /// and what it read is no evidence, whatever it would have answered.
  fn ahead<'inp, Src, Ctx>(
    inp,
    open_at: usize,
    owner: impl Header,
    reach: &mut Reach,
    found: &mut bool,
  ) {
    let mut head = None;
    kind_ahead::<Src, Ctx>(inp, reach, &mut head)?;
    match head {
      Some(Kind::LBrace) => body_ahead::<Src, Ctx>(inp, open_at, owner, true, reach, found),
      Some(Kind::At) => directives_ahead::<Src, Ctx>(inp, open_at, owner, reach, found),
      Some(Kind::Equal) => members_ahead::<Src, Ctx>(inp, open_at, owner, reach, found),
      Some(Kind::InlineString | Kind::BlockString) => {
        take_ahead::<Src, Ctx>(inp, reach)?;
        starts_ahead::<Src, Ctx>(inp, reach, found)
      }
      _ => Ok(()),
    }
  }

  /// The kind of the next token that is no trivia, ahead, the trivia in front of it taken within
  /// `reach`. `None` at the end of input, and where `reach` is spent: where it is already, and
  /// where the trivia would take the look-ahead past [`LOOK_AHEAD_CAP`], which spends it there.
  ///
  /// A reader projects a keyword, by `peek_as`, only behind a `Some` this answered: behind `None`
  /// a spent reach can leave a run of trivia ahead, which the projection would skip through no
  /// meter and the look-ahead would pay for past its cap.
  fn kind_ahead<'inp, Src, Ctx>(inp, reach: &mut Reach, out: &mut Option<Kind>) {
    next_kind_ahead::<Src, Ctx>(inp, reach, true, out)
  }

  /// The kind of the next token that is no trivia, ahead, the trivia in front of it taken: within
  /// `reach` where `charge`, and free where not. `None` at the end of input; where `reach` is
  /// spent, where it is already, and where the trivia would take the look-ahead past
  /// [`LOOK_AHEAD_CAP`]; and where the lexer passed over source in front of the token, or in
  /// front of the end of input, a lexical error, which [`Reach::lexical`] then says, and behind
  /// which nothing is read. Each token is held to begin where the last one read ends, which is how
  /// a lexical error shows: it is no token, and its report, made inside the look-ahead, is given
  /// back with it (Codex #323 R8).
  fn next_kind_ahead<'inp, Src, Ctx>(
    inp,
    reach: &mut Reach,
    charge: bool,
    out: &mut Option<Kind>,
  ) {
    *out = None;
    if reach.spent() || reach.lexical() {
      return Ok(());
    }
    inp.skip_while(|token| {
      if reach.behind_error(token.span.start()) {
        reach.lexical = true;
        return false;
      }
      let take = token.is_trivia() && (!charge || reach.take());
      if take {
        reach.last = token.span.end();
      }
      take
    })?;
    if reach.lexical() {
      return Ok(());
    }
    if !reach.spent() {
      *out = peek_kind::<Src, Ctx>(inp)?;
      // The end of input: where source the lexer passed over stands in front of it, the read met a
      // lexical error there, which is no end of input.
      let end: usize = tokora::Source::len(inp.source());
      if out.is_none() && reach.ends_behind_error(end) {
        reach.lexical = true;
      }
    }
    Ok(())
  }

  /// Whether the `{` at the head may stand for a shorthand query: a shorthand query's head is its
  /// whole selection set, so a `{` the `}` balancing it answers ahead, read by a look-ahead given
  /// back, as [`braces_ahead`] reads it, is one, and a `{` the end of input or a stop leaves open
  /// is none. Where the read's bound stops it first, the look-ahead meter shut or the reach spent,
  /// the answer is not "none" but "not decided", and the `{` is left to the document, which reads
  /// it as the query it may be: a production that cannot go on at the `{` discards nothing on a
  /// bound's account (Codex #323 R5). A lexical error ahead is no end of input, and leaves it not
  /// decided too: the query meets the error where it stands and reports it there (Codex #323 R8).
  ///
  /// Only malformed input asks it: a `{` behind delimiters left open. The query behind `depth`
  /// lists left open is read ahead once in all, at any depth, and at most [`LOOK_AHEAD_CAP`]
  /// tokens that are no trivia: the lists unwind at the one head one after another, and the
  /// answer at that head is kept by its offset (`list_ends_at_item`'s `decided`), so the lists
  /// enclosing the innermost reuse it and read nothing again. The lists of one type share the one
  /// closer and policy, so the kept answer is the one each would have read. The test
  /// `nested_open_lists_ask_a_shorthand_query_once_in_total` holds it (Codex #323 R7 and R11,
  /// al8n/smear#326).
  fn closes_ahead<'inp, Src, Ctx>(inp, closes: &mut bool) {
    // `unexpected`'s guard and the look-ahead meter; `allowances` says what each is.
    let (_, look_ahead_open) = crate::lossless::recover::allowances(
      inp.token_budget(),
      inp.state().token().tokens(),
    );
    if !look_ahead_open {
      *closes = true;
      return Ok(());
    }
    #[cfg(all(test, feature = "std"))]
    let from = *inp.offset();
    *closes = inp.look_ahead(|inp| {
      let mut reach = Reach::new(inp.span().end(), *inp.offset());
      let mut found = false;
      let read = braces_ahead::<Src, Ctx>(inp, &mut reach, &mut found).is_ok();
      #[cfg(all(test, feature = "std"))]
      relex::record("shorthand", from, *inp.offset());
      (read && found) || reach.spent() || reach.lexical()
    });
    Ok(())
  }

  /// Ahead, from the `{` at the head, the `}` that balances it: every `{` opens one more and every
  /// `}` closes one, and `found` says the head's closed. Only a token that is no trivia is taken
  /// within `reach`, the trivia crossed with no charge, as [`tokens_behind_ahead`] crosses it; a
  /// lexical error ahead ends the read, as [`next_kind_ahead`] says.
  fn braces_ahead<'inp, Src, Ctx>(inp, reach: &mut Reach, found: &mut bool) {
    let mut open = 0usize;
    loop {
      let mut kind = None;
      next_kind_ahead::<Src, Ctx>(inp, reach, false, &mut kind)?;
      let Some(kind) = kind else {
        return Ok(());
      };
      match kind {
        Kind::LBrace => open += 1,
        Kind::RBrace => {
          open = open.saturating_sub(1);
          if open == 0 {
            *found = true;
            return Ok(());
          }
        }
        _ => {}
      }
      take_ahead::<Src, Ctx>(inp, reach)?;
      if reach.spent() {
        return Ok(());
      }
    }
  }

  /// Ahead, the tokens that are no trivia behind the window, for [`looks_behind`]: the head and
  /// the window's `taken` places behind it, which the cache holds, are taken, whatever each is,
  /// and behind them each token, the trivia among them crossed with no charge, so a run of blanks
  /// of any length in front of the next token leaves it read (Codex #323 R4). Each read token is
  /// pushed onto `out` while `reads` has a decision undecided; the last is read and not taken, so
  /// nothing behind it is lexed. Where the input ends, or a lexical error stands ahead, as
  /// [`next_kind_ahead`] finds one, the read stops there, and `ended` says which.
  fn tokens_behind_ahead<'inp, Src, Ctx>(
    inp,
    taken: usize,
    reads: &mut Reads,
    reach: &mut Reach,
    out: &mut std::vec::Vec<Behind<GraphqlxLosslessToken<'inp, Src>>>,
    ended: &mut Ended,
  ) {
    // The head, at the cursor, which the probe's caller peeked, and the window's places behind it.
    for _ in 0..=taken {
      take_ahead::<Src, Ctx>(inp, reach)?;
    }
    let mut first = true;
    while reads.reads_on() {
      if !first {
        take_ahead::<Src, Ctx>(inp, reach)?;
      }
      first = false;
      let mut kind = None;
      next_kind_ahead::<Src, Ctx>(inp, reach, false, &mut kind)?;
      if reach.lexical() {
        *ended = Ended::Lexical;
        return Ok(());
      }
      let found = match kind {
        Some(_) => inp.peek_head_map(|token| Spanned::new(*token.span, Clone::clone(token.data)))?,
        None => None,
      };
      let Some(found) = found else {
        *ended = Ended::Input;
        return Ok(());
      };
      let kind = found.data.kind();
      let spelled = keyword_of(&found.data);
      reads.read(kind, spelled);
      out.push(Behind {
        kind,
        spelled,
        found,
      });
    }
    Ok(())
  }

  /// One token ahead taken, within `reach`: where none of it is left, nothing is taken and `reach`
  /// is spent. The token is held to begin where the last one read ends, as [`next_kind_ahead`]
  /// holds one.
  fn take_ahead<'inp, Src, Ctx>(inp, reach: &mut Reach) {
    if reach.take()
      && let Some(token) = inp.try_expect_or_stop(|_| true)?
    {
      if reach.behind_error(token.span.start()) {
        reach.lexical = true;
      }
      reach.last = token.span.end();
    }
    Ok(())
  }

  /// A body ahead, at its `{`: the `}` that answers it, every token between crossed by [`cross`]
  /// with the body's `{` at the bottom of what the crossing holds open, and behind it what
  /// [`behind_ahead`] finds. So nothing inside may begin a definition, no `{` stands inside, and
  /// every bracket inside closes in order: the body's `}` ends it only where nothing above its `{`
  /// is open. A bracket the body leaves open would hide what stands behind it from main's scan,
  /// which counts the closers blind to which opener each answers, and main's walk would then read
  /// the body.
  ///
  /// `end_counts` says whether the end of input behind the body is evidence. Behind a body reached
  /// through a directive it is not: at a mixed root main's walk reads that `{` as an operation.
  fn body_ahead<'inp, Src, Ctx>(
    inp,
    open_at: usize,
    owner: impl Header,
    end_counts: bool,
    reach: &mut Reach,
    found: &mut bool,
  ) {
    let mut crossing = Crossing::new();
    let mut refused = false;
    opener::<Src, Ctx>(inp, &mut crossing, Kind::RBrace, reach, &mut refused)?;
    while !refused {
      let mut head = None;
      kind_ahead::<Src, Ctx>(inp, reach, &mut head)?;
      match head {
        None => return Ok(()),
        Some(Kind::RBrace) if crossing.depth() == 1 => {
          take_ahead::<Src, Ctx>(inp, reach)?;
          return behind_ahead::<Src, Ctx>(inp, open_at, end_counts, reach, found);
        }
        Some(_) => {
          cross::<Src, Ctx>(inp, owner, &mut crossing, false, false, reach, &mut refused)?
        }
      }
    }
    Ok(())
  }

  /// A group ahead, at its opener: the opener taken through [`opener`], so it is held open at the
  /// bottom of the crossing and asked for the nesting the parse has left as every bracket inside
  /// it is, every token behind it crossed by [`cross`], and the `closer` that ends the group
  /// taken: a directive's arguments, `(` to `)`, or a path's type arguments, `<` to `>`. With
  /// nothing open inside, only `closer` ends it, and any other closer refuses. `words` asks
  /// [`cross`] for the owner's words where nothing but the group's opener is open, which a
  /// directive's arguments do. `objects` admits an object value's `{` inside, held open until its
  /// `}`, as [`cross`] says. `written` says whether the whole group is, with nothing in it
  /// refused.
  fn group_ahead<'inp, Src, Ctx>(
    inp,
    owner: impl Header,
    closer: Kind,
    words: bool,
    objects: bool,
    reach: &mut Reach,
    written: &mut bool,
  ) {
    let mut crossing = Crossing::new();
    let mut refused = false;
    opener::<Src, Ctx>(inp, &mut crossing, closer, reach, &mut refused)?;
    while !refused {
      let mut head = None;
      kind_ahead::<Src, Ctx>(inp, reach, &mut head)?;
      match head {
        None => return Ok(()),
        Some(kind) if kind == closer && crossing.depth() == 1 => {
          take_ahead::<Src, Ctx>(inp, reach)?;
          *written = true;
          return Ok(());
        }
        Some(_) => {
          cross::<Src, Ctx>(inp, owner, &mut crossing, words, objects, reach, &mut refused)?
        }
      }
    }
    Ok(())
  }

  /// An opener ahead, taken and held open on `crossing`, answered by `closer`: `refused` says
  /// where that would nest past [`CROSS_CAP`], or past what [`fits`] finds the parse has left.
  /// Every production the reading that would take the evidence runs at an opener requests a
  /// frame of the parser there, where main scans the brackets flat, and a refusal at the parse's
  /// nesting ceiling would end the document.
  fn opener<'inp, Src, Ctx>(
    inp,
    crossing: &mut Crossing,
    closer: Kind,
    reach: &mut Reach,
    refused: &mut bool,
  ) {
    let (depth, limitation) = (inp.recursion().depth(), inp.recursion().limitation());
    if crossing.enter(closer) && fits(depth, limitation, crossing.depth()) {
      take_ahead::<Src, Ctx>(inp, reach)?;
    } else {
      *refused = true;
    }
    Ok(())
  }

  /// One token a look-ahead crosses on its way to its evidence, taken, and asked: `refused` says
  /// where nothing behind it can be evidence for `owner`, since main's skip and root, behind their
  /// own report, rebuild a definition from any token at any depth. That is so at
  ///
  /// - a name [`may_start`] finds the keyword of a definition;
  /// - a `{`, since only the owner's body opens one, and that one its reader takes itself, unless
  ///   `objects` admits it: the location rule crosses a header's argument list, where a `{` is an
  ///   object value, a typed object's body or a collection's, and holds it open on `crossing`
  ///   until the `}` that answers it;
  /// - where `objects` admits a `{`, `const` with a `{` behind it, which opens a block the parse
  ///   lexes in the block's own mode;
  /// - where `words` asks it, with nothing but the group's own opener open: a word the owner's
  ///   list stops at, by [`ends_at_word`], with a token behind it [`word_goes_on`] accepts, since
  ///   a directive's arguments end there in the reading that would take the evidence;
  /// - `set` or `map` with a `!` behind it, where [`fits`] finds no room for one frame more than
  ///   the crossing holds: the reading that would take the evidence requests a frame for the
  ///   collection there, in front of the `{` it then asks for;
  /// - a closer that does not answer the innermost bracket `crossing` holds open;
  /// - an opener [`opener`] refuses;
  /// - the end of input.
  ///
  /// Nothing is taken at a `{` or a closer it refuses, nor at the end of input.
  fn cross<'inp, Src, Ctx>(
    inp,
    owner: impl Header,
    crossing: &mut Crossing,
    words: bool,
    objects: bool,
    reach: &mut Reach,
    refused: &mut bool,
  ) {
    let mut head = None;
    kind_ahead::<Src, Ctx>(inp, reach, &mut head)?;
    match head {
      Some(Kind::LBrace) if objects => {
        opener::<Src, Ctx>(inp, crossing, Kind::RBrace, reach, refused)?
      }
      None | Some(Kind::LBrace) => *refused = true,
      Some(Kind::Identifier) => {
        let keyword = peek_as::<Src, Ctx, Keyword>(inp)?;
        take_ahead::<Src, Ctx>(inp, reach)?;
        let word = words && crossing.depth() == 1 && ends_at_word(owner, keyword);
        let collection = matches!(keyword, Some(Keyword::Set | Keyword::Map));
        let block = objects && matches!(keyword, Some(Keyword::Const));
        if restarts_a_root(keyword) || word || collection || block {
          let mut behind = None;
          kind_ahead::<Src, Ctx>(inp, reach, &mut behind)?;
          let word_ends = match behind {
            Some(kind) if word => word_goes_on(kind, peek_as::<Src, Ctx, Keyword>(inp)?),
            _ => false,
          };
          let (depth, limitation) = (inp.recursion().depth(), inp.recursion().limitation());
          let frame = collection
            && behind == Some(Kind::Bang)
            && !fits(depth, limitation, crossing.depth().saturating_add(1));
          *refused = may_start(keyword, behind)
            || word_ends
            || frame
            || (block && behind == Some(Kind::LBrace));
        }
      }
      Some(Kind::LParen) => opener::<Src, Ctx>(inp, crossing, Kind::RParen, reach, refused)?,
      Some(Kind::LBracket) => opener::<Src, Ctx>(inp, crossing, Kind::RBracket, reach, refused)?,
      Some(Kind::LAngle) => opener::<Src, Ctx>(inp, crossing, Kind::RAngle, reach, refused)?,
      Some(closer @ (Kind::RParen | Kind::RBracket | Kind::RAngle | Kind::RBrace)) => {
        if crossing.innermost() == Some(closer) {
          crossing.leave();
          take_ahead::<Src, Ctx>(inp, reach)?;
        } else {
          *refused = true;
        }
      }
      Some(_) => take_ahead::<Src, Ctx>(inp, reach)?,
    }
    Ok(())
  }

  /// What may stand behind a body, the owner's directives or a union's members, ahead: the end of
  /// input where `end_counts` says so, a `}` that closes a block around the list, by the brace
  /// count at that `}`, or the start of a definition, a description's string in front of it or
  /// not.
  fn behind_ahead<'inp, Src, Ctx>(
    inp,
    open_at: usize,
    end_counts: bool,
    reach: &mut Reach,
    found: &mut bool,
  ) {
    let mut head = None;
    kind_ahead::<Src, Ctx>(inp, reach, &mut head)?;
    match head {
      None => *found = end_counts,
      Some(Kind::RBrace) => *found = closes_enclosing_block(open_at, inp.state().brace_depth()),
      Some(Kind::InlineString | Kind::BlockString) => {
        take_ahead::<Src, Ctx>(inp, reach)?;
        starts_ahead::<Src, Ctx>(inp, reach, found)?;
      }
      Some(Kind::Identifier) => starts_ahead::<Src, Ctx>(inp, reach, found)?,
      Some(_) => {}
    }
    Ok(())
  }

  /// The start of a definition ahead, at a name: a keyword a root restarts at, and the head of the
  /// item it begins by [`heads_item`]'s shape of the token behind it, read across any trivia, both
  /// readings still standing there. The end of input behind the name is no evidence.
  fn starts_ahead<'inp, Src, Ctx>(inp, reach: &mut Reach, found: &mut bool) {
    let mut head = None;
    kind_ahead::<Src, Ctx>(inp, reach, &mut head)?;
    if head != Some(Kind::Identifier) {
      return Ok(());
    }
    let keyword = peek_as::<Src, Ctx, Keyword>(inp)?;
    if !restarts_a_root(keyword) {
      return Ok(());
    }
    take_ahead::<Src, Ctx>(inp, reach)?;
    let mut behind = None;
    kind_ahead::<Src, Ctx>(inp, reach, &mut behind)?;
    if let Some(kind) = behind {
      *found = heads_item(keyword, kind, peek_as::<Src, Ctx, Keyword>(inp)?, true);
    }
    Ok(())
  }

  /// The location rule's look-ahead, at a location spelled `keyword`, a keyword a root restarts at:
  /// whether the locations end in front of it, in this order.
  ///
  /// 1. The keyword `K` taken, and the head of the definition it begins read by [`head_ahead`],
  ///    `B` the first token behind `K`. A head that is not clean answers no.
  /// 2. LG2's clause A: an operation's keyword at a mixed root with a `{` at `B` answers yes, since
  ///    the operation's selection set is the shorthand main reads there. Clause B: `extend`
  ///    answers yes, since [`head_ahead`] reads an extension clean only where its tail is its
  ///    definition's.
  /// 3. Lenient(B), [`main_builds_nothing`]: where main's reading at `B` may build something, no.
  ///    Where the head ends at `B` the token behind it is read for the test, across any trivia.
  ///    Where it ends at a definition named `where`, that token, `T`, decides which reads it:
  ///    where `T` heads no path, main's clause reports there and the header is read from `T`;
  ///    where `T` is a word the header reads first, by [`opens_header`], the header decides alone;
  ///    at any other path head the header is whole in front of `T`, but for a union's, and main's
  ///    clause, read by [`where_fails_ahead`], decides.
  /// 4. Where `K` is a type kind's, `directive`, `use` or `mod`, the header, [`header_ahead`],
  ///    answers; every other `K` answers yes.
  fn competing_ahead<'inp, Src, Ctx>(
    inp,
    keyword: Option<Keyword>,
    items: impl Items,
    reach: &mut Reach,
    ends: &mut bool,
  ) {
    take_ahead::<Src, Ctx>(inp, reach)?;
    let mut b = None;
    kind_ahead::<Src, Ctx>(inp, reach, &mut b)?;
    // Step 0: the end of input or a `:` behind the keyword heads nothing.
    let Some(b) = b.filter(|kind| *kind != Kind::Colon) else {
      return Ok(());
    };
    let spelled = peek_as::<Src, Ctx, Keyword>(inp)?;
    // The head of an item stands there, by the one shape every recovery asks of it, its name by the
    // declaration's own rule; the location's own steps then read it whole, and main's reading of
    // the token behind decides a name spelled like a keyword below.
    if !heads_item(keyword, b, spelled, false) {
      return Ok(());
    }
    let mut past = false;
    let mut last = None;
    let mut clean = false;
    head_ahead::<Src, Ctx>(inp, keyword, reach, &mut past, &mut last, &mut clean)?;
    if !clean {
      return Ok(());
    }
    if is_operation_keyword(keyword) && executable(items) && b == Kind::LBrace {
      *ends = true;
      return Ok(());
    }
    if keyword == Some(Keyword::Extend) {
      *ends = true;
      return Ok(());
    }
    if !past {
      let mut behind = None;
      kind_ahead::<Src, Ctx>(inp, reach, &mut behind)?;
      if spelled == Some(Keyword::Where) {
        let word = if behind == Some(Kind::Identifier) {
          peek_as::<Src, Ctx, Keyword>(inp)?
        } else {
          None
        };
        if is_path_head(behind) && !opens_header(keyword, word) {
          // The header is whole in front of `T`, but a union's, whose `where` needs its members,
          // and a module's, whose body's `{` is a must step `T` is not.
          if keyword == Some(Keyword::Mod)
            || (keyword == Some(Keyword::Union) && word == Some(Keyword::Where))
          {
            return Ok(());
          }
          return where_fails_ahead::<Src, Ctx>(inp, reach, ends);
        }
      } else if !main_builds_nothing(
        b,
        spelled,
        matches!(behind, None | Some(Kind::Colon)),
        executable(items),
      ) {
        return Ok(());
      }
    } else if !main_builds_nothing(b, spelled, false, executable(items)) {
      return Ok(());
    }
    match keyword {
      Some(
        Keyword::Scalar
        | Keyword::Type
        | Keyword::Interface
        | Keyword::Union
        | Keyword::Enum
        | Keyword::Input
        | Keyword::Directive
        | Keyword::Use
        | Keyword::Mod,
      ) => header_ahead::<Src, Ctx>(inp, keyword, last, reach, ends),
      _ => {
        *ends = true;
        Ok(())
      }
    }
  }

  /// Main's reading of a directive definition's `where` clause at `T`, the path head behind its
  /// `where`: whether it reports or raises at its head, which leaves main no definition counted
  /// there. Its first predicate's path is read as `ty.rs`'s `type_path` reads it, and `fails` says
  /// where a sigil has no `::` or a `::` no name, where the token behind the path is neither a `:`
  /// nor a `<`, and where no path head stands behind the `:`. Type arguments behind the path are a
  /// part this does not read, and it succeeds there.
  fn where_fails_ahead<'inp, Src, Ctx>(inp, reach: &mut Reach, fails: &mut bool) {
    let mut rooted = false;
    root_ahead::<Src, Ctx>(inp, reach, &mut rooted)?;
    if !rooted {
      *fails = true;
      return Ok(());
    }
    let mut head = None;
    loop {
      kind_ahead::<Src, Ctx>(inp, reach, &mut head)?;
      if head != Some(Kind::Identifier) {
        *fails = true;
        return Ok(());
      }
      take_ahead::<Src, Ctx>(inp, reach)?;
      kind_ahead::<Src, Ctx>(inp, reach, &mut head)?;
      if head != Some(Kind::PathSeparator) {
        break;
      }
      take_ahead::<Src, Ctx>(inp, reach)?;
    }
    match head {
      Some(Kind::Colon) => {
        take_ahead::<Src, Ctx>(inp, reach)?;
        kind_ahead::<Src, Ctx>(inp, reach, &mut head)?;
        *fails = !is_path_head(head);
      }
      Some(Kind::LAngle) => {}
      _ => *fails = true,
    }
    Ok(())
  }

  /// Strict(K): the head of the definition `keyword` begins, ahead, behind the keyword, read as
  /// that definition's production reads it. `clean` says whether every step of it is there, read
  /// with no report and no `Err`, with every name it takes behind its first token passing
  /// [`may_start`] and room by [`fits`] for every opener it reads. `past` says whether it reads
  /// past its first token, `B`, and `last` is the kind of the last token a `use` item's head reads.
  ///
  /// - A type kind's head is its name, `B` itself, and a module's its name.
  /// - A constant's is its name, its `:` and its type's first step, by [`type_start_ahead`]: what
  ///   the constant reads with no report in front of its value, which no reader here has.
  /// - A directive definition's is its `@` and name.
  /// - A schema's is its directives, each an `@` and a path, then its block's `{` and first
  ///   mapping, `Op : P₀`.
  /// - An operation's is its name and an angle list behind it, where they stand, and its selection
  ///   set's `{`: a `(`, an `@` or a `where` there is a part the head does not read.
  /// - A fragment's is an angle list, its name, which is not spelled `on`, an angle list, `on`, its
  ///   type's path, and its selection set's `{`.
  /// - An extension's is the kind it extends, which `scalar` and `directive` are not, its one plain
  ///   name and the first part of its tail as the kind reads it. A schema's extension reads the
  ///   schema's head, and its directives alone are a whole tail.
  /// - A `use` item's is its tree's first part: a name, an inline string, or a root and a name, a
  ///   `*` or a group's `{`.
  fn head_ahead<'inp, Src, Ctx>(
    inp,
    keyword: Option<Keyword>,
    reach: &mut Reach,
    past: &mut bool,
    last: &mut Option<Kind>,
    clean: &mut bool,
  ) {
    let mut head = None;
    kind_ahead::<Src, Ctx>(inp, reach, &mut head)?;
    match keyword {
      Some(
        Keyword::Scalar
        | Keyword::Type
        | Keyword::Interface
        | Keyword::Union
        | Keyword::Enum
        | Keyword::Input
        | Keyword::Mod,
      ) => {
        if head == Some(Kind::Identifier) {
          take_ahead::<Src, Ctx>(inp, reach)?;
          *clean = true;
        }
        Ok(())
      }
      Some(Keyword::Directive) => {
        *past = true;
        if head == Some(Kind::At) {
          take_ahead::<Src, Ctx>(inp, reach)?;
          name_crossed::<Src, Ctx>(inp, BareHeader, reach, clean)?;
        }
        Ok(())
      }
      Some(Keyword::Const) => {
        *past = true;
        if head == Some(Kind::Identifier) {
          take_ahead::<Src, Ctx>(inp, reach)?;
          kind_ahead::<Src, Ctx>(inp, reach, &mut head)?;
          if head == Some(Kind::Colon) {
            take_ahead::<Src, Ctx>(inp, reach)?;
            type_start_ahead::<Src, Ctx>(inp, BareHeader, reach, clean)?;
          }
        }
        Ok(())
      }
      Some(Keyword::Schema) => {
        *past = true;
        schema_head_ahead::<Src, Ctx>(inp, false, reach, clean)
      }
      Some(Keyword::Query | Keyword::Mutation | Keyword::Subscription) => {
        *past = true;
        if head == Some(Kind::Identifier) {
          take_ahead::<Src, Ctx>(inp, reach)?;
          kind_ahead::<Src, Ctx>(inp, reach, &mut head)?;
          if head == Some(Kind::LAngle) {
            let mut read = false;
            angle_head_ahead::<Src, Ctx>(inp, reach, &mut read)?;
            if !read {
              return Ok(());
            }
            kind_ahead::<Src, Ctx>(inp, reach, &mut head)?;
          }
        }
        if head == Some(Kind::LBrace) {
          *clean = fits(inp.recursion().depth(), inp.recursion().limitation(), 1);
        }
        Ok(())
      }
      Some(Keyword::Fragment) => {
        *past = true;
        fragment_head_ahead::<Src, Ctx>(inp, reach, clean)
      }
      Some(Keyword::Extend) => {
        *past = true;
        extension_head_ahead::<Src, Ctx>(inp, reach, clean)
      }
      Some(Keyword::Use) => match head {
        Some(Kind::Identifier | Kind::InlineString) => {
          take_ahead::<Src, Ctx>(inp, reach)?;
          *last = head;
          *clean = true;
          Ok(())
        }
        Some(Kind::Tilde | Kind::Caret | Kind::DotDot) => {
          *past = true;
          let mut rooted = false;
          root_ahead::<Src, Ctx>(inp, reach, &mut rooted)?;
          if !rooted {
            return Ok(());
          }
          kind_ahead::<Src, Ctx>(inp, reach, &mut head)?;
          *last = head;
          match head {
            Some(Kind::Identifier) => name_crossed::<Src, Ctx>(inp, BareHeader, reach, clean)?,
            Some(Kind::Asterisk) => {
              take_ahead::<Src, Ctx>(inp, reach)?;
              *clean = true;
            }
            Some(Kind::LBrace) => {
              *clean = fits(inp.recursion().depth(), inp.recursion().limitation(), 1);
            }
            _ => {}
          }
          Ok(())
        }
        _ => Ok(()),
      },
      _ => Ok(()),
    }
  }

  /// An angle list ahead in a head, at its `<`, as `generic.rs`'s `angle_name_list` and
  /// `definition_type_generics` read it: the `<`, with room for its frame, one name or more, each
  /// crossed by [`name_crossed`], and the `>`. Anything else inside, a default among it, is a part
  /// a head does not read. `read` says whether the list is all there.
  fn angle_head_ahead<'inp, Src, Ctx>(inp, reach: &mut Reach, read: &mut bool) {
    if !fits(inp.recursion().depth(), inp.recursion().limitation(), 1) {
      return Ok(());
    }
    take_ahead::<Src, Ctx>(inp, reach)?;
    let mut names = false;
    loop {
      let mut head = None;
      kind_ahead::<Src, Ctx>(inp, reach, &mut head)?;
      match head {
        Some(Kind::Identifier) => {
          let mut named = false;
          name_crossed::<Src, Ctx>(inp, BareHeader, reach, &mut named)?;
          if !named {
            return Ok(());
          }
          names = true;
        }
        Some(Kind::RAngle) => {
          take_ahead::<Src, Ctx>(inp, reach)?;
          *read = names;
          return Ok(());
        }
        _ => return Ok(()),
      }
    }
  }

  /// A schema's head ahead, behind its keyword, or behind `extend schema` where `extension` says
  /// so: its directives, each an `@` and a path, then its block's `{` and first mapping, read by
  /// [`mapping_ahead`]. A `(` or a `<` behind a directive's path is a part the head does not read.
  /// Where no `{` stands behind the directives, the head is clean only behind `extend schema` with
  /// one directive or more, whose directives are a whole tail.
  fn schema_head_ahead<'inp, Src, Ctx>(inp, extension: bool, reach: &mut Reach, clean: &mut bool) {
    let mut directives = false;
    loop {
      let mut head = None;
      kind_ahead::<Src, Ctx>(inp, reach, &mut head)?;
      match head {
        Some(Kind::At) => {
          take_ahead::<Src, Ctx>(inp, reach)?;
          let mut rooted = false;
          root_ahead::<Src, Ctx>(inp, reach, &mut rooted)?;
          if !rooted {
            return Ok(());
          }
          let mut named = false;
          path_names_ahead::<Src, Ctx>(inp, BodyHeader, reach, &mut named)?;
          if !named {
            return Ok(());
          }
          directives = true;
        }
        Some(Kind::LBrace) => return mapping_ahead::<Src, Ctx>(inp, reach, clean),
        Some(Kind::LParen | Kind::LAngle) => return Ok(()),
        _ => {
          *clean = extension && directives;
          return Ok(());
        }
      }
    }
  }

  /// A schema's block ahead, at its `{`, through its first mapping: the `{`, with room for its
  /// frame, an operation's type, a `:` and a path's start, by [`path_start_ahead`].
  fn mapping_ahead<'inp, Src, Ctx>(inp, reach: &mut Reach, clean: &mut bool) {
    if !fits(inp.recursion().depth(), inp.recursion().limitation(), 1) {
      return Ok(());
    }
    take_ahead::<Src, Ctx>(inp, reach)?;
    let mut head = None;
    kind_ahead::<Src, Ctx>(inp, reach, &mut head)?;
    if head != Some(Kind::Identifier) || !is_operation_keyword(peek_as::<Src, Ctx, Keyword>(inp)?) {
      return Ok(());
    }
    take_ahead::<Src, Ctx>(inp, reach)?;
    kind_ahead::<Src, Ctx>(inp, reach, &mut head)?;
    if head != Some(Kind::Colon) {
      return Ok(());
    }
    take_ahead::<Src, Ctx>(inp, reach)?;
    path_start_ahead::<Src, Ctx>(inp, BodyHeader, reach, clean)
  }

  /// A fragment's head ahead, behind its keyword: an angle list where one stands, its name, which
  /// is not spelled `on`, an angle list where one stands, `on`, its type's path, and its selection
  /// set's `{`, with room for its frame. A `<` behind the path, and an `@` or a `where` where the
  /// `{` goes, are parts the head does not read.
  fn fragment_head_ahead<'inp, Src, Ctx>(inp, reach: &mut Reach, clean: &mut bool) {
    let mut head = None;
    kind_ahead::<Src, Ctx>(inp, reach, &mut head)?;
    let generic = head == Some(Kind::LAngle);
    if generic {
      let mut read = false;
      angle_head_ahead::<Src, Ctx>(inp, reach, &mut read)?;
      if !read {
        return Ok(());
      }
      kind_ahead::<Src, Ctx>(inp, reach, &mut head)?;
    }
    if head != Some(Kind::Identifier) || peek_as::<Src, Ctx, Keyword>(inp)? == Some(Keyword::On) {
      return Ok(());
    }
    // The name is `B` itself unless an angle list stands in front of it.
    if generic {
      let mut named = false;
      name_crossed::<Src, Ctx>(inp, BareHeader, reach, &mut named)?;
      if !named {
        return Ok(());
      }
    } else {
      take_ahead::<Src, Ctx>(inp, reach)?;
    }
    kind_ahead::<Src, Ctx>(inp, reach, &mut head)?;
    if head == Some(Kind::LAngle) {
      let mut read = false;
      angle_head_ahead::<Src, Ctx>(inp, reach, &mut read)?;
      if !read {
        return Ok(());
      }
      kind_ahead::<Src, Ctx>(inp, reach, &mut head)?;
    }
    if head != Some(Kind::Identifier) || peek_as::<Src, Ctx, Keyword>(inp)? != Some(Keyword::On) {
      return Ok(());
    }
    take_ahead::<Src, Ctx>(inp, reach)?;
    let mut rooted = false;
    root_ahead::<Src, Ctx>(inp, reach, &mut rooted)?;
    if !rooted {
      return Ok(());
    }
    let mut named = false;
    path_names_ahead::<Src, Ctx>(inp, BodyHeader, reach, &mut named)?;
    if !named {
      return Ok(());
    }
    kind_ahead::<Src, Ctx>(inp, reach, &mut head)?;
    if head == Some(Kind::LBrace) {
      *clean = fits(inp.recursion().depth(), inp.recursion().limitation(), 1);
    }
    Ok(())
  }

  /// An extension's head ahead, behind `extend`: the keyword of the kind it extends, which is
  /// neither `scalar` nor `directive`, and then, for a schema, the schema's head, read by
  /// [`schema_head_ahead`]; for every other kind one plain name, with no `::` or `<` behind it, and
  /// the first part of its tail as the kind reads it: `implements`, an `&` or none, and a path's
  /// start, or an `@` and a path's start, for each; a `where`, a path, a `:` and a path's start for
  /// an object, an interface and an input object; an `=`, a `|` or none, and a path's start for a
  /// union; and a body's `{`, with room for its frame, for an object, an interface, an input object
  /// and an enum. Each of these kinds' tail is its definition's, call for call, so the extension
  /// holds main's definition where that builds.
  fn extension_head_ahead<'inp, Src, Ctx>(inp, reach: &mut Reach, clean: &mut bool) {
    let mut head = None;
    kind_ahead::<Src, Ctx>(inp, reach, &mut head)?;
    // Every keyword is projected only behind a `Some` that `kind_ahead` read within the reach:
    // a projection skips trivia through no meter.
    if head != Some(Kind::Identifier) {
      return Ok(());
    }
    let kind = peek_as::<Src, Ctx, Keyword>(inp)?;
    if !is_extendable(kind) || matches!(kind, Some(Keyword::Scalar | Keyword::Directive)) {
      return Ok(());
    }
    take_ahead::<Src, Ctx>(inp, reach)?;
    if kind == Some(Keyword::Schema) {
      return schema_head_ahead::<Src, Ctx>(inp, true, reach, clean);
    }
    let mut named = false;
    name_crossed::<Src, Ctx>(inp, BodyHeader, reach, &mut named)?;
    if !named {
      return Ok(());
    }
    kind_ahead::<Src, Ctx>(inp, reach, &mut head)?;
    let word = if head == Some(Kind::Identifier) {
      peek_as::<Src, Ctx, Keyword>(inp)?
    } else {
      None
    };
    let fields = matches!(
      kind,
      Some(Keyword::Type | Keyword::Interface | Keyword::Input)
    );
    let body = fields || kind == Some(Keyword::Enum);
    match head {
      Some(Kind::At) => {
        take_ahead::<Src, Ctx>(inp, reach)?;
        path_start_ahead::<Src, Ctx>(inp, BodyHeader, reach, clean)
      }
      Some(Kind::Identifier) if word == Some(Keyword::Implements) => {
        take_ahead::<Src, Ctx>(inp, reach)?;
        kind_ahead::<Src, Ctx>(inp, reach, &mut head)?;
        if head == Some(Kind::Ampersand) {
          take_ahead::<Src, Ctx>(inp, reach)?;
        }
        path_start_ahead::<Src, Ctx>(inp, BodyHeader, reach, clean)
      }
      Some(Kind::Identifier) if fields && word == Some(Keyword::Where) => {
        take_ahead::<Src, Ctx>(inp, reach)?;
        let mut rooted = false;
        root_ahead::<Src, Ctx>(inp, reach, &mut rooted)?;
        if !rooted {
          return Ok(());
        }
        let mut pathed = false;
        path_names_ahead::<Src, Ctx>(inp, BodyHeader, reach, &mut pathed)?;
        if !pathed {
          return Ok(());
        }
        kind_ahead::<Src, Ctx>(inp, reach, &mut head)?;
        if head != Some(Kind::Colon) {
          return Ok(());
        }
        take_ahead::<Src, Ctx>(inp, reach)?;
        path_start_ahead::<Src, Ctx>(inp, BodyHeader, reach, clean)
      }
      Some(Kind::Equal) if kind == Some(Keyword::Union) => {
        take_ahead::<Src, Ctx>(inp, reach)?;
        kind_ahead::<Src, Ctx>(inp, reach, &mut head)?;
        if head == Some(Kind::Pipe) {
          take_ahead::<Src, Ctx>(inp, reach)?;
        }
        type_start_ahead::<Src, Ctx>(inp, BodyHeader, reach, clean)
      }
      Some(Kind::LBrace) if body => {
        *clean = fits(inp.recursion().depth(), inp.recursion().limitation(), 1);
        Ok(())
      }
      _ => Ok(()),
    }
  }

  /// A path's start ahead, as a head reads it: a root, by [`root_ahead`], and one name crossed by
  /// [`name_crossed`]. `read` says whether both are there and the name passes.
  fn path_start_ahead<'inp, Src, Ctx>(inp, owner: impl Header, reach: &mut Reach, read: &mut bool) {
    let mut rooted = false;
    root_ahead::<Src, Ctx>(inp, reach, &mut rooted)?;
    if !rooted {
      return Ok(());
    }
    name_crossed::<Src, Ctx>(inp, owner, reach, read)
  }

  /// Header(K), N2f: the rest of the header of the definition `keyword` begins, ahead, behind its
  /// head, read by that definition's production's steps. `clean` says whether every step is there,
  /// read with no report and no `Err`, every name taken passing [`may_start`] through [`cross`],
  /// and every group crossed to its closer in order and within [`fits`]: a definition's generics
  /// and a path's type arguments by [`group_ahead`] and [`angle_crossed_ahead`], and every
  /// directive's arguments, and a directive definition's own, with an object value's `{` admitted
  /// among what they hold. Each is crossed with the owner marker its production hands its header's
  /// lists. `last` is the kind of the last token a `use` item's head read.
  ///
  /// - A scalar's header is its generics, `implements` and its interfaces, its directives and a
  ///   `where` clause, each where it stands.
  /// - An object's, an interface's and an input object's is the same, and a body, where one
  ///   stands, through its first member's must step; behind a `where` the body must stand.
  /// - An alias's, a `type` whose generics, where they stand, an `=` follows, is that `=` and its
  ///   type's first step, by [`type_start_ahead`].
  /// - An enum's is its generics, interfaces and directives and a body, where one stands.
  /// - A union's is its generics, interfaces and directives, and behind an `=` its members and a
  ///   `where` clause; a `where` with no members in front of it is not clean.
  /// - A directive definition's is its generics and own arguments, where they stand, its
  ///   directives, `repeatable` where it stands, `on`, its locations, each spelled as one, and a
  ///   `where` clause.
  /// - A `use` item's is the rest of its tree, by [`use_header_ahead`].
  /// - A module's is its body's `{` and the first item's must step, by [`mod_header_ahead`].
  fn header_ahead<'inp, Src, Ctx>(
    inp,
    keyword: Option<Keyword>,
    last: Option<Kind>,
    reach: &mut Reach,
    clean: &mut bool,
  ) {
    let mut read = false;
    let mut head = None;
    match keyword {
      Some(Keyword::Scalar) => {
        header_prefix_ahead::<Src, Ctx>(inp, ScalarHeader, reach, &mut read)?;
        if !read {
          return Ok(());
        }
        optional_where_ahead::<Src, Ctx>(inp, ScalarHeader, reach, clean)
      }
      Some(Keyword::Type | Keyword::Interface | Keyword::Input) => {
        let mut generics = false;
        generics_ahead::<Src, Ctx>(inp, FieldsHeader, reach, &mut generics)?;
        if !generics {
          return Ok(());
        }
        kind_ahead::<Src, Ctx>(inp, reach, &mut head)?;
        if keyword == Some(Keyword::Type) && head == Some(Kind::Equal) {
          take_ahead::<Src, Ctx>(inp, reach)?;
          return type_start_ahead::<Src, Ctx>(inp, BareHeader, reach, clean);
        }
        header_rest_ahead::<Src, Ctx>(inp, FieldsHeader, reach, &mut read)?;
        if !read {
          return Ok(());
        }
        kind_ahead::<Src, Ctx>(inp, reach, &mut head)?;
        if head == Some(Kind::Identifier)
          && peek_as::<Src, Ctx, Keyword>(inp)? == Some(Keyword::Where)
        {
          read = false;
          let mut stop = None;
          where_header_ahead::<Src, Ctx>(inp, FieldsHeader, reach, &mut read, &mut stop)?;
          // Behind a `where` the body must stand where the production's clause stops, which may be
          // a token the reader's window has already taken.
          if !read || stop != Some(Kind::LBrace) {
            return Ok(());
          }
        }
        let first = if keyword == Some(Keyword::Input) {
          First::InputValue
        } else {
          First::Field
        };
        body_ahead_first::<Src, Ctx>(inp, first, reach, clean)
      }
      Some(Keyword::Enum) => {
        header_prefix_ahead::<Src, Ctx>(inp, BodyHeader, reach, &mut read)?;
        if !read {
          return Ok(());
        }
        body_ahead_first::<Src, Ctx>(inp, First::Unasked, reach, clean)
      }
      Some(Keyword::Union) => {
        header_prefix_ahead::<Src, Ctx>(inp, UnionHeader, reach, &mut read)?;
        if !read {
          return Ok(());
        }
        kind_ahead::<Src, Ctx>(inp, reach, &mut head)?;
        if head == Some(Kind::Equal) {
          take_ahead::<Src, Ctx>(inp, reach)?;
          read = false;
          separated_types_ahead::<Src, Ctx>(inp, UnionHeader, Kind::Pipe, reach, &mut read)?;
          if !read {
            return Ok(());
          }
          return optional_where_ahead::<Src, Ctx>(inp, UnionHeader, reach, clean);
        }
        *clean = head != Some(Kind::Identifier)
          || peek_as::<Src, Ctx, Keyword>(inp)? != Some(Keyword::Where);
        Ok(())
      }
      Some(Keyword::Directive) => {
        kind_ahead::<Src, Ctx>(inp, reach, &mut head)?;
        if head == Some(Kind::LAngle) {
          angle_crossed_ahead::<Src, Ctx>(inp, DirectiveHeader, reach, &mut read)?;
          if !read {
            return Ok(());
          }
          read = false;
          kind_ahead::<Src, Ctx>(inp, reach, &mut head)?;
        }
        if head == Some(Kind::LParen) {
          group_ahead::<Src, Ctx>(inp, DirectiveHeader, Kind::RParen, true, true, reach, &mut read)?;
          if !read {
            return Ok(());
          }
          read = false;
        }
        header_directives_ahead::<Src, Ctx>(inp, DirectiveHeader, reach, &mut read)?;
        if !read {
          return Ok(());
        }
        read = false;
        locations_ahead::<Src, Ctx>(inp, reach, &mut read)?;
        if !read {
          return Ok(());
        }
        optional_where_ahead::<Src, Ctx>(inp, DirectiveHeader, reach, clean)
      }
      Some(Keyword::Use) => use_header_ahead::<Src, Ctx>(inp, last, reach, clean),
      Some(Keyword::Mod) => mod_header_ahead::<Src, Ctx>(inp, reach, clean),
      _ => Ok(()),
    }
  }

  /// A module's header ahead, behind its name: its body's `{`, a must step, taken through
  /// [`opener`] within [`fits`], since `document.rs`'s `mod_body` requests a frame there, and the
  /// body's first item's must step: a `}`, a description's string, or a keyword a module's body
  /// dispatches, by [`starts_mod_item`]. Anything else there the body reports as junk.
  fn mod_header_ahead<'inp, Src, Ctx>(inp, reach: &mut Reach, clean: &mut bool) {
    let mut head = None;
    kind_ahead::<Src, Ctx>(inp, reach, &mut head)?;
    if head != Some(Kind::LBrace) {
      return Ok(());
    }
    let mut crossing = Crossing::new();
    let mut refused = false;
    opener::<Src, Ctx>(inp, &mut crossing, Kind::RBrace, reach, &mut refused)?;
    if refused {
      return Ok(());
    }
    kind_ahead::<Src, Ctx>(inp, reach, &mut head)?;
    *clean = match head {
      Some(Kind::RBrace | Kind::InlineString | Kind::BlockString) => true,
      Some(Kind::Identifier) => starts_mod_item(peek_as::<Src, Ctx, Keyword>(inp)?),
      _ => false,
    };
    Ok(())
  }

  /// A header's generics, interfaces and directives ahead: an angle list crossed by
  /// [`angle_crossed_ahead`], `implements` and its interfaces, each a path read by [`path_ahead`]
  /// with an `&` or none in front of the first and an `&` between each two, and the directives,
  /// read by [`header_directives_ahead`], each where it stands. `read` says whether all of them
  /// that stand are written, with nothing in them refused.
  fn header_prefix_ahead<'inp, Src, Ctx>(
    inp,
    owner: impl Header,
    reach: &mut Reach,
    read: &mut bool,
  ) {
    let mut generics = false;
    generics_ahead::<Src, Ctx>(inp, owner, reach, &mut generics)?;
    if !generics {
      return Ok(());
    }
    header_rest_ahead::<Src, Ctx>(inp, owner, reach, read)
  }

  /// A definition's generics ahead, where its `<` stands, crossed by [`angle_crossed_ahead`]:
  /// `read` says whether they are all there, or none stands.
  fn generics_ahead<'inp, Src, Ctx>(inp, owner: impl Header, reach: &mut Reach, read: &mut bool) {
    let mut head = None;
    kind_ahead::<Src, Ctx>(inp, reach, &mut head)?;
    if head == Some(Kind::LAngle) {
      return angle_crossed_ahead::<Src, Ctx>(inp, owner, reach, read);
    }
    *read = true;
    Ok(())
  }

  /// A type's first step ahead, as `ty.rs`'s `type_ref` reads it: a list's `[`, with room for its
  /// frame, or a path's start, by [`path_start_ahead`]. `read` says whether it is there.
  fn type_start_ahead<'inp, Src, Ctx>(
    inp,
    owner: impl Header,
    reach: &mut Reach,
    read: &mut bool,
  ) {
    let mut head = None;
    kind_ahead::<Src, Ctx>(inp, reach, &mut head)?;
    if head == Some(Kind::LBracket) {
      *read = fits(inp.recursion().depth(), inp.recursion().limitation(), 1);
      return Ok(());
    }
    path_start_ahead::<Src, Ctx>(inp, owner, reach, read)
  }

  /// A header's `implements` and its interfaces, and its directives, ahead, each where it stands,
  /// behind the definition's generics: the rest of [`header_prefix_ahead`].
  fn header_rest_ahead<'inp, Src, Ctx>(
    inp,
    owner: impl Header,
    reach: &mut Reach,
    read: &mut bool,
  ) {
    let mut head = None;
    kind_ahead::<Src, Ctx>(inp, reach, &mut head)?;
    if head == Some(Kind::Identifier)
      && peek_as::<Src, Ctx, Keyword>(inp)? == Some(Keyword::Implements)
    {
      take_ahead::<Src, Ctx>(inp, reach)?;
      let mut written = false;
      separated_paths_ahead::<Src, Ctx>(inp, owner, Kind::Ampersand, reach, &mut written)?;
      if !written {
        return Ok(());
      }
    }
    header_directives_ahead::<Src, Ctx>(inp, owner, reach, read)
  }

  /// An angle list on a header ahead, at its `<`: [`group_ahead`]'s crossing to its `>`, with no
  /// object value admitted, which refuses an empty list as well, since the production reports
  /// one. `written` says whether the list is all there, with something in it and nothing refused.
  fn angle_crossed_ahead<'inp, Src, Ctx>(
    inp,
    owner: impl Header,
    reach: &mut Reach,
    written: &mut bool,
  ) {
    let mut crossing = Crossing::new();
    let mut refused = false;
    opener::<Src, Ctx>(inp, &mut crossing, Kind::RAngle, reach, &mut refused)?;
    let mut empty = true;
    while !refused {
      let mut head = None;
      kind_ahead::<Src, Ctx>(inp, reach, &mut head)?;
      match head {
        None => return Ok(()),
        Some(Kind::RAngle) if crossing.depth() == 1 => {
          take_ahead::<Src, Ctx>(inp, reach)?;
          *written = !empty;
          return Ok(());
        }
        Some(_) => {
          empty = false;
          cross::<Src, Ctx>(inp, owner, &mut crossing, false, false, reach, &mut refused)?;
        }
      }
    }
    Ok(())
  }

  /// A header's directives ahead, each an `@`, a path read by [`path_ahead`], and where a `(`
  /// follows the path, its arguments crossed by [`group_ahead`] with `owner`'s words asked and an
  /// object value admitted, as long as an `@` follows. `read` says whether every one of them is
  /// written, with nothing in them refused.
  fn header_directives_ahead<'inp, Src, Ctx>(
    inp,
    owner: impl Header,
    reach: &mut Reach,
    read: &mut bool,
  ) {
    loop {
      let mut head = None;
      kind_ahead::<Src, Ctx>(inp, reach, &mut head)?;
      if head != Some(Kind::At) {
        *read = true;
        return Ok(());
      }
      take_ahead::<Src, Ctx>(inp, reach)?;
      let mut written = false;
      path_ahead::<Src, Ctx>(inp, owner, reach, &mut written)?;
      if !written {
        return Ok(());
      }
      kind_ahead::<Src, Ctx>(inp, reach, &mut head)?;
      if head == Some(Kind::LParen) {
        written = false;
        group_ahead::<Src, Ctx>(inp, owner, Kind::RParen, true, true, reach, &mut written)?;
        if !written {
          return Ok(());
        }
      }
    }
  }

  /// A `separator` or none, then paths read by [`path_ahead`] with a `separator` between each two:
  /// `implements &? R (& R)*` behind `implements`, and `= |? R (| R)*` behind the `=`. `read` says
  /// whether every path stands there, with nothing in it refused.
  fn separated_paths_ahead<'inp, Src, Ctx>(
    inp,
    owner: impl Header,
    separator: Kind,
    reach: &mut Reach,
    read: &mut bool,
  ) {
    let mut head = None;
    kind_ahead::<Src, Ctx>(inp, reach, &mut head)?;
    if head == Some(separator) {
      take_ahead::<Src, Ctx>(inp, reach)?;
    }
    loop {
      kind_ahead::<Src, Ctx>(inp, reach, &mut head)?;
      if !is_path_head(head) {
        return Ok(());
      }
      let mut written = false;
      path_ahead::<Src, Ctx>(inp, owner, reach, &mut written)?;
      if !written {
        return Ok(());
      }
      kind_ahead::<Src, Ctx>(inp, reach, &mut head)?;
      if head != Some(separator) {
        *read = true;
        return Ok(());
      }
      take_ahead::<Src, Ctx>(inp, reach)?;
    }
  }

  /// [`separated_paths_ahead`] for a union's members, which are types: a `separator` or none, then
  /// types read by [`type_ahead`] with a `separator` between each two. `read` says whether every
  /// type stands there whole, with nothing in it refused.
  fn separated_types_ahead<'inp, Src, Ctx>(
    inp,
    owner: impl Header,
    separator: Kind,
    reach: &mut Reach,
    read: &mut bool,
  ) {
    let mut head = None;
    kind_ahead::<Src, Ctx>(inp, reach, &mut head)?;
    if head == Some(separator) {
      take_ahead::<Src, Ctx>(inp, reach)?;
    }
    loop {
      kind_ahead::<Src, Ctx>(inp, reach, &mut head)?;
      // A `::` begins a type the production refuses, so no head reads clean behind one.
      if !head.is_some_and(|kind| starts_type(kind) && kind != Kind::PathSeparator) {
        return Ok(());
      }
      let mut written = false;
      type_ahead::<Src, Ctx>(inp, owner, reach, &mut written)?;
      if !written {
        return Ok(());
      }
      kind_ahead::<Src, Ctx>(inp, reach, &mut head)?;
      if head != Some(separator) {
        *read = true;
        return Ok(());
      }
      take_ahead::<Src, Ctx>(inp, reach)?;
    }
  }

  /// A type ahead, as `ty.rs`'s `type_ref` reads a union's member: the `[` of each list it nests,
  /// with room for the frame each takes, a path, by [`path_ahead`], and behind the path and behind
  /// each list's `]` a `!` where one stands. `written` says whether the whole of it is, with
  /// nothing in it refused.
  fn type_ahead<'inp, Src, Ctx>(inp, owner: impl Header, reach: &mut Reach, written: &mut bool) {
    let mut lists = 0_usize;
    let mut head = None;
    kind_ahead::<Src, Ctx>(inp, reach, &mut head)?;
    while head == Some(Kind::LBracket) {
      lists += 1;
      if !fits(inp.recursion().depth(), inp.recursion().limitation(), lists) {
        return Ok(());
      }
      take_ahead::<Src, Ctx>(inp, reach)?;
      kind_ahead::<Src, Ctx>(inp, reach, &mut head)?;
    }
    let mut path = false;
    path_ahead::<Src, Ctx>(inp, owner, reach, &mut path)?;
    if !path {
      return Ok(());
    }
    kind_ahead::<Src, Ctx>(inp, reach, &mut head)?;
    if head == Some(Kind::Bang) {
      take_ahead::<Src, Ctx>(inp, reach)?;
    }
    for _ in 0..lists {
      kind_ahead::<Src, Ctx>(inp, reach, &mut head)?;
      if head != Some(Kind::RBracket) {
        return Ok(());
      }
      take_ahead::<Src, Ctx>(inp, reach)?;
      kind_ahead::<Src, Ctx>(inp, reach, &mut head)?;
      if head == Some(Kind::Bang) {
        take_ahead::<Src, Ctx>(inp, reach)?;
      }
    }
    *written = true;
    Ok(())
  }

  /// A `where` clause ahead where one stands, read by [`where_header_ahead`]; where none stands,
  /// the header ends clean there.
  fn optional_where_ahead<'inp, Src, Ctx>(
    inp,
    owner: impl Header,
    reach: &mut Reach,
    clean: &mut bool,
  ) {
    let mut head = None;
    kind_ahead::<Src, Ctx>(inp, reach, &mut head)?;
    if head == Some(Kind::Identifier) && peek_as::<Src, Ctx, Keyword>(inp)? == Some(Keyword::Where) {
      // The clause ends the header, so where it stops does not matter here.
      let mut stop = None;
      return where_header_ahead::<Src, Ctx>(inp, owner, reach, clean, &mut stop);
    }
    *clean = true;
    Ok(())
  }

  /// A `where` clause on a header ahead, at its `where`, as `generic.rs`'s `where_clause` reads it:
  /// the `where`, a path head behind it, and predicates, each a path, a `:`, and bounds with an `&`
  /// between each two, every path read by [`path_ahead`]; another predicate wherever the
  /// production's two-token window reads one, a name with a `:`, a `::` or a `<` behind it, or a
  /// root's sigil with a `::`. The first name of a predicate the window reads is asked as
  /// [`cross`] asks one. `read` says whether every step is there, with nothing in it refused.
  ///
  /// `stop` is the kind of the token the production's clause stops in front of. Where the window
  /// declines another predicate, that is the name or the sigil it probed, which this reader has
  /// taken to read the token behind it, so a caller that reads on behind the clause asks `stop`,
  /// and not the token at hand.
  fn where_header_ahead<'inp, Src, Ctx>(
    inp,
    owner: impl Header,
    reach: &mut Reach,
    read: &mut bool,
    stop: &mut Option<Kind>,
  ) {
    take_ahead::<Src, Ctx>(inp, reach)?;
    let mut head = None;
    kind_ahead::<Src, Ctx>(inp, reach, &mut head)?;
    if !is_path_head(head) {
      return Ok(());
    }
    let mut written = false;
    path_ahead::<Src, Ctx>(inp, owner, reach, &mut written)?;
    loop {
      if !written {
        return Ok(());
      }
      kind_ahead::<Src, Ctx>(inp, reach, &mut head)?;
      if head != Some(Kind::Colon) {
        return Ok(());
      }
      take_ahead::<Src, Ctx>(inp, reach)?;
      loop {
        kind_ahead::<Src, Ctx>(inp, reach, &mut head)?;
        if !is_path_head(head) {
          return Ok(());
        }
        written = false;
        path_ahead::<Src, Ctx>(inp, owner, reach, &mut written)?;
        if !written {
          return Ok(());
        }
        kind_ahead::<Src, Ctx>(inp, reach, &mut head)?;
        if head != Some(Kind::Ampersand) {
          break;
        }
        take_ahead::<Src, Ctx>(inp, reach)?;
      }
      written = false;
      match head {
        Some(Kind::Identifier) => {
          let keyword = peek_as::<Src, Ctx, Keyword>(inp)?;
          take_ahead::<Src, Ctx>(inp, reach)?;
          let mut behind = None;
          kind_ahead::<Src, Ctx>(inp, reach, &mut behind)?;
          if !matches!(behind, Some(Kind::Colon | Kind::PathSeparator | Kind::LAngle)) {
            *stop = Some(Kind::Identifier);
            *read = true;
            return Ok(());
          }
          if may_start(keyword, behind) {
            return Ok(());
          }
          path_tail_ahead::<Src, Ctx>(inp, owner, reach, &mut written)?;
        }
        Some(sigil @ (Kind::Tilde | Kind::Caret | Kind::DotDot)) => {
          take_ahead::<Src, Ctx>(inp, reach)?;
          kind_ahead::<Src, Ctx>(inp, reach, &mut head)?;
          if head != Some(Kind::PathSeparator) {
            *stop = Some(sigil);
            *read = true;
            return Ok(());
          }
          take_ahead::<Src, Ctx>(inp, reach)?;
          // Behind a first `.. ::` the production reads only more of them before the name; a
          // `~ ::` or a `^ ::` is a first root alone.
          let mut rooted = true;
          if sigil == Kind::DotDot {
            rooted = false;
            parents_ahead::<Src, Ctx>(inp, reach, &mut rooted)?;
          }
          if !rooted {
            return Ok(());
          }
          let mut named = false;
          path_names_ahead::<Src, Ctx>(inp, owner, reach, &mut named)?;
          if !named {
            return Ok(());
          }
          type_arguments_ahead::<Src, Ctx>(inp, owner, reach, &mut written)?;
        }
        _ => {
          *stop = head;
          *read = true;
          return Ok(());
        }
      }
    }
  }

  /// A directive definition's tail ahead, behind its directives: `repeatable` where it stands,
  /// `on`, a `|` or none, and locations with a `|` between each two, each a name spelled as a
  /// location. `read` says whether all of it is there.
  fn locations_ahead<'inp, Src, Ctx>(inp, reach: &mut Reach, read: &mut bool) {
    let mut head = None;
    kind_ahead::<Src, Ctx>(inp, reach, &mut head)?;
    // Each word is projected only behind a name `kind_ahead` read within the reach: a projection
    // skips trivia through no meter, and a spent reach reads `None` with trivia still ahead.
    if head != Some(Kind::Identifier) {
      return Ok(());
    }
    let mut word = peek_as::<Src, Ctx, Keyword>(inp)?;
    if word == Some(Keyword::Repeatable) {
      take_ahead::<Src, Ctx>(inp, reach)?;
      kind_ahead::<Src, Ctx>(inp, reach, &mut head)?;
      if head != Some(Kind::Identifier) {
        return Ok(());
      }
      word = peek_as::<Src, Ctx, Keyword>(inp)?;
    }
    if word != Some(Keyword::On) {
      return Ok(());
    }
    take_ahead::<Src, Ctx>(inp, reach)?;
    kind_ahead::<Src, Ctx>(inp, reach, &mut head)?;
    if head == Some(Kind::Pipe) {
      take_ahead::<Src, Ctx>(inp, reach)?;
    }
    loop {
      kind_ahead::<Src, Ctx>(inp, reach, &mut head)?;
      if head != Some(Kind::Identifier)
        || !peek_as::<Src, Ctx, Keyword>(inp)?.is_some_and(is_directive_location)
      {
        return Ok(());
      }
      take_ahead::<Src, Ctx>(inp, reach)?;
      kind_ahead::<Src, Ctx>(inp, reach, &mut head)?;
      if head != Some(Kind::Pipe) {
        *read = true;
        return Ok(());
      }
      take_ahead::<Src, Ctx>(inp, reach)?;
    }
  }

  /// The rest of a `use` item's tree ahead, behind its head's last token, of kind `last`, as
  /// `use_tree.rs` reads it: behind a name, `:: Name` as long as a name follows each `::`, each
  /// crossed by [`name_crossed`], then a `::` into a `*` or a group's `{`, with room for its frame,
  /// or `as` and a name crossed the same, or nothing; behind a `*`, no `as`; behind a group's `{`,
  /// nothing, the group ending the header. An `as` behind a `*` is reported, so it is not clean.
  fn use_header_ahead<'inp, Src, Ctx>(
    inp,
    last: Option<Kind>,
    reach: &mut Reach,
    clean: &mut bool,
  ) {
    let mut head = None;
    kind_ahead::<Src, Ctx>(inp, reach, &mut head)?;
    match last {
      Some(Kind::Asterisk) => {
        *clean = head != Some(Kind::Identifier)
          || peek_as::<Src, Ctx, Keyword>(inp)? != Some(Keyword::As);
        return Ok(());
      }
      Some(Kind::LBrace) => {
        *clean = true;
        return Ok(());
      }
      Some(Kind::Identifier) => {}
      _ => return Ok(()),
    }
    loop {
      match head {
        Some(Kind::PathSeparator) => {
          take_ahead::<Src, Ctx>(inp, reach)?;
          kind_ahead::<Src, Ctx>(inp, reach, &mut head)?;
          match head {
            Some(Kind::Identifier) => {
              let mut named = false;
              name_crossed::<Src, Ctx>(inp, BareHeader, reach, &mut named)?;
              if !named {
                return Ok(());
              }
              kind_ahead::<Src, Ctx>(inp, reach, &mut head)?;
            }
            Some(Kind::Asterisk) => {
              take_ahead::<Src, Ctx>(inp, reach)?;
              kind_ahead::<Src, Ctx>(inp, reach, &mut head)?;
              *clean = head != Some(Kind::Identifier)
                || peek_as::<Src, Ctx, Keyword>(inp)? != Some(Keyword::As);
              return Ok(());
            }
            Some(Kind::LBrace) => {
              *clean = fits(inp.recursion().depth(), inp.recursion().limitation(), 1);
              return Ok(());
            }
            _ => return Ok(()),
          }
        }
        Some(Kind::Identifier) if peek_as::<Src, Ctx, Keyword>(inp)? == Some(Keyword::As) => {
          take_ahead::<Src, Ctx>(inp, reach)?;
          return name_crossed::<Src, Ctx>(inp, BareHeader, reach, clean);
        }
        _ => {
          *clean = true;
          return Ok(());
        }
      }
    }
  }

  /// The end of a header ahead, where a body may stand: nothing more where no `{` stands there;
  /// at a `{`, room for the body's frame, and behind it the step `first`'s production requires
  /// next. A description's string may lead the member, and then its name must stand behind it; a
  /// field's name must have a `(` or a `:` behind it, and an input value's a `:`. Any other first
  /// token decides nothing, since the body's own loop reports it, and an enum's first value is not
  /// asked.
  fn body_ahead_first<'inp, Src, Ctx>(inp, first: First, reach: &mut Reach, clean: &mut bool) {
    let mut head = None;
    kind_ahead::<Src, Ctx>(inp, reach, &mut head)?;
    if head != Some(Kind::LBrace) {
      *clean = true;
      return Ok(());
    }
    if !fits(inp.recursion().depth(), inp.recursion().limitation(), 1) {
      return Ok(());
    }
    if first == First::Unasked {
      *clean = true;
      return Ok(());
    }
    take_ahead::<Src, Ctx>(inp, reach)?;
    kind_ahead::<Src, Ctx>(inp, reach, &mut head)?;
    let described = matches!(head, Some(Kind::InlineString | Kind::BlockString));
    if described {
      take_ahead::<Src, Ctx>(inp, reach)?;
      kind_ahead::<Src, Ctx>(inp, reach, &mut head)?;
    }
    if head != Some(Kind::Identifier) {
      *clean = !described;
      return Ok(());
    }
    take_ahead::<Src, Ctx>(inp, reach)?;
    kind_ahead::<Src, Ctx>(inp, reach, &mut head)?;
    *clean = head == Some(Kind::Colon) || (first == First::Field && head == Some(Kind::LParen));
    Ok(())
  }

  /// The owner's next directive ahead, at its `@`: each `@`, its path, read by [`path_ahead`],
  /// and where a `(` follows the path, its arguments, read by [`group_ahead`] with the owner's
  /// words asked, again while an `@` follows; and behind them what [`next_ahead`] finds. Where a
  /// path or arguments are unwritten, or crossed into a refusal, nothing is found.
  fn directives_ahead<'inp, Src, Ctx>(
    inp,
    open_at: usize,
    owner: impl Header,
    reach: &mut Reach,
    found: &mut bool,
  ) {
    loop {
      let mut head = None;
      kind_ahead::<Src, Ctx>(inp, reach, &mut head)?;
      if head != Some(Kind::At) {
        break;
      }
      take_ahead::<Src, Ctx>(inp, reach)?;
      let mut written = false;
      path_ahead::<Src, Ctx>(inp, owner, reach, &mut written)?;
      if written {
        let mut next = None;
        kind_ahead::<Src, Ctx>(inp, reach, &mut next)?;
        if next == Some(Kind::LParen) {
          written = false;
          group_ahead::<Src, Ctx>(inp, owner, Kind::RParen, true, false, reach, &mut written)?;
        }
      }
      if !written {
        return Ok(());
      }
    }
    next_ahead::<Src, Ctx>(inp, open_at, owner, reach, found)
  }

  /// What may stand behind the owner's directives, ahead: what [`behind_ahead`] finds, or what the
  /// owner reads next by its own test, a body behind a `{` where it reads one, with no end of
  /// input behind that body as evidence, a union's members behind an `=` where it reads them, and
  /// `where`, `repeatable` or `on` where it reads the word.
  fn next_ahead<'inp, Src, Ctx>(
    inp,
    open_at: usize,
    owner: impl Header,
    reach: &mut Reach,
    found: &mut bool,
  ) {
    let mut head = None;
    kind_ahead::<Src, Ctx>(inp, reach, &mut head)?;
    let word = head == Some(Kind::Identifier)
      && ends_at_word(owner, peek_as::<Src, Ctx, Keyword>(inp)?);
    match head {
      Some(Kind::LBrace) if asks(owner, Kind::LBrace) => {
        body_ahead::<Src, Ctx>(inp, open_at, owner, false, reach, found)
      }
      Some(Kind::Equal) if asks(owner, Kind::Equal) => {
        members_ahead::<Src, Ctx>(inp, open_at, owner, reach, found)
      }
      Some(Kind::Identifier) if word => {
        take_ahead::<Src, Ctx>(inp, reach)?;
        word_ahead::<Src, Ctx>(inp, reach, found)
      }
      _ => behind_ahead::<Src, Ctx>(inp, open_at, true, reach, found),
    }
  }

  /// A union's members ahead, at its `=`: types, a list and a `!` among them, with a `|` or none in
  /// front of the first and a `|` between each two, read by [`separated_types_ahead`]; and behind
  /// them the union's default, whose `=` the union reads at its end, what [`behind_ahead`] finds,
  /// or a `where` by its test where the owner reads one. Where a type is unwritten, or crossed into
  /// a refusal, nothing is found.
  fn members_ahead<'inp, Src, Ctx>(
    inp,
    open_at: usize,
    owner: impl Header,
    reach: &mut Reach,
    found: &mut bool,
  ) {
    take_ahead::<Src, Ctx>(inp, reach)?;
    let mut read = false;
    separated_types_ahead::<Src, Ctx>(inp, owner, Kind::Pipe, reach, &mut read)?;
    if !read {
      return Ok(());
    }
    let mut tail = None;
    kind_ahead::<Src, Ctx>(inp, reach, &mut tail)?;
    if tail == Some(Kind::Equal) {
      *found = true;
      return Ok(());
    }
    if tail == Some(Kind::Identifier) && ends_at_word(owner, peek_as::<Src, Ctx, Keyword>(inp)?) {
      take_ahead::<Src, Ctx>(inp, reach)?;
      return word_ahead::<Src, Ctx>(inp, reach, found);
    }
    behind_ahead::<Src, Ctx>(inp, open_at, true, reach, found)
  }

  /// The word its owner reads next, ahead, the word taken: [`word_goes_on`]'s test of the token
  /// behind it, read across any trivia. The end of input behind the word is no evidence.
  fn word_ahead<'inp, Src, Ctx>(inp, reach: &mut Reach, found: &mut bool) {
    let mut behind = None;
    kind_ahead::<Src, Ctx>(inp, reach, &mut behind)?;
    if let Some(kind) = behind {
      *found = word_goes_on(kind, peek_as::<Src, Ctx, Keyword>(inp)?);
    }
    Ok(())
  }

  /// A path ahead, as a directive's name and a union's member are written, which `ty.rs`'s
  /// `type_path` reads: a root, by [`root_ahead`]; a name, and `:: Name` any number of times, by
  /// [`path_names_ahead`]; and where a `<` follows, its type arguments, by
  /// [`type_arguments_ahead`]. `written` says whether the whole of it is, with nothing in it
  /// refused.
  fn path_ahead<'inp, Src, Ctx>(inp, owner: impl Header, reach: &mut Reach, written: &mut bool) {
    let mut rooted = false;
    root_ahead::<Src, Ctx>(inp, reach, &mut rooted)?;
    if !rooted {
      return Ok(());
    }
    let mut named = false;
    path_names_ahead::<Src, Ctx>(inp, owner, reach, &mut named)?;
    if !named {
      return Ok(());
    }
    type_arguments_ahead::<Src, Ctx>(inp, owner, reach, written)
  }

  /// A path's root ahead: `~ ::` or `^ ::` once, `.. ::` any number of times, or none. `read` says
  /// whether every sigil has its `::`.
  fn root_ahead<'inp, Src, Ctx>(inp, reach: &mut Reach, read: &mut bool) {
    let mut head = None;
    kind_ahead::<Src, Ctx>(inp, reach, &mut head)?;
    match head {
      Some(Kind::Tilde | Kind::Caret) => {
        take_ahead::<Src, Ctx>(inp, reach)?;
        kind_ahead::<Src, Ctx>(inp, reach, &mut head)?;
        if head != Some(Kind::PathSeparator) {
          return Ok(());
        }
        take_ahead::<Src, Ctx>(inp, reach)?;
        *read = true;
        Ok(())
      }
      _ => parents_ahead::<Src, Ctx>(inp, reach, read),
    }
  }

  /// `.. ::` ahead any number of times, or none: a root of parents, as `ty.rs`'s `path_root` reads
  /// it from its first `..`, and all it reads behind a first `.. ::`, where a `~ ::` or a `^ ::`
  /// stands in no path. `read` says whether every `..` has its `::`.
  fn parents_ahead<'inp, Src, Ctx>(inp, reach: &mut Reach, read: &mut bool) {
    let mut head = None;
    kind_ahead::<Src, Ctx>(inp, reach, &mut head)?;
    while head == Some(Kind::DotDot) {
      take_ahead::<Src, Ctx>(inp, reach)?;
      kind_ahead::<Src, Ctx>(inp, reach, &mut head)?;
      if head != Some(Kind::PathSeparator) {
        return Ok(());
      }
      take_ahead::<Src, Ctx>(inp, reach)?;
      kind_ahead::<Src, Ctx>(inp, reach, &mut head)?;
    }
    *read = true;
    Ok(())
  }

  /// A path's names ahead, behind its root: a name, and `:: Name` any number of times, each name
  /// crossed by [`cross`]. `read` says whether every name stands there and passes: a `::` with no
  /// name behind it leaves it unread.
  fn path_names_ahead<'inp, Src, Ctx>(
    inp,
    owner: impl Header,
    reach: &mut Reach,
    read: &mut bool,
  ) {
    let mut crossing = Crossing::new();
    let mut refused = false;
    let mut head = None;
    loop {
      kind_ahead::<Src, Ctx>(inp, reach, &mut head)?;
      if head != Some(Kind::Identifier) {
        return Ok(());
      }
      cross::<Src, Ctx>(inp, owner, &mut crossing, false, false, reach, &mut refused)?;
      if refused {
        return Ok(());
      }
      kind_ahead::<Src, Ctx>(inp, reach, &mut head)?;
      if head != Some(Kind::PathSeparator) {
        *read = true;
        return Ok(());
      }
      take_ahead::<Src, Ctx>(inp, reach)?;
    }
  }

  /// A path's type arguments ahead, where a `<` follows its names, read by [`group_ahead`] to
  /// their `>`; where none follows, nothing. `written` says whether they are all there, with
  /// nothing in them refused, or that none stand there.
  fn type_arguments_ahead<'inp, Src, Ctx>(
    inp,
    owner: impl Header,
    reach: &mut Reach,
    written: &mut bool,
  ) {
    let mut head = None;
    kind_ahead::<Src, Ctx>(inp, reach, &mut head)?;
    if head == Some(Kind::LAngle) {
      return group_ahead::<Src, Ctx>(inp, owner, Kind::RAngle, false, false, reach, written);
    }
    *written = true;
    Ok(())
  }

  /// The rest of a path ahead, behind its first name, which its caller has taken: `:: Name` any
  /// number of times, by [`path_names_ahead`], and its type arguments, by
  /// [`type_arguments_ahead`]. `written` says whether the whole of it is, with nothing in it
  /// refused.
  fn path_tail_ahead<'inp, Src, Ctx>(
    inp,
    owner: impl Header,
    reach: &mut Reach,
    written: &mut bool,
  ) {
    let mut head = None;
    kind_ahead::<Src, Ctx>(inp, reach, &mut head)?;
    if head == Some(Kind::PathSeparator) {
      take_ahead::<Src, Ctx>(inp, reach)?;
      let mut named = false;
      path_names_ahead::<Src, Ctx>(inp, owner, reach, &mut named)?;
      if !named {
        return Ok(());
      }
    }
    type_arguments_ahead::<Src, Ctx>(inp, owner, reach, written)
  }

  /// A name ahead, crossed by [`cross`]: `written` says whether one stands there and is not
  /// refused.
  fn name_crossed<'inp, Src, Ctx>(inp, owner: impl Header, reach: &mut Reach, written: &mut bool) {
    let mut head = None;
    kind_ahead::<Src, Ctx>(inp, reach, &mut head)?;
    if head != Some(Kind::Identifier) {
      return Ok(());
    }
    let mut crossing = Crossing::new();
    let mut refused = false;
    cross::<Src, Ctx>(inp, owner, &mut crossing, false, false, reach, &mut refused)?;
    *written = !refused;
    Ok(())
  }
}

#[cfg(test)]
mod tests;
