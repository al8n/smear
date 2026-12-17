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

use smear_lexer::graphqlx::lossless::LosslessTokenKind as Kind;
use tokora::{
  SimpleSpan,
  error::{UnclosedAngle, UnclosedBrace, UnclosedBracket, UnclosedParen},
  input::Balance,
};

use crate::graphqlx::{GraphQLx, kinds::SyntaxKind as K};

use super::{Keyword, trivia::kind_of};
use crate::lossless::recover::keyword_of;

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

/// Whether `kind` can begin a type reference — [`TYPE_HEADS`] as a predicate, kept in step with the
/// set by the same test that pins [`starts_value`] against [`VALUE_HEADS`].
#[inline]
pub(crate) const fn starts_type(kind: Kind) -> bool {
  matches!(
    kind,
    Kind::Identifier | Kind::Tilde | Kind::DotDot | Kind::Caret | Kind::LBracket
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
    Kind::Identifier => matches!(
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
      )
    ),
    _ => false,
  }
}

/// Whether `keyword` is one of the sixteen spellings [`is_definition_start`] restarts a root at.
        | Keyword::Const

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

/// Where a run's production stands behind the tokens of a head [`takes`] has taken, which decides
/// what the next token may be: a run of types, of parameters or of values each has the one step
/// below, and none reads what another does.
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

/// Whether the production `goes` names takes the `at`-th token of a head that is no trivia, of
/// `kind`, spelled `spelled`: `Some(true)` where it takes it and the next token decides,
/// `Some(false)` where it cannot take it and the run may end there, and `None` where it goes on
/// past what a head can decide: a member written whole, a key that goes on as a path or a typed
/// form, a bracket a run or a key opens, a run's closer, and, in a run, a token its production is
/// written with that it cannot take there. The last is a token that violates the production, which
/// the production reports where it reads it, so no item starts at the head: a `::` behind a
/// literal, a `!` behind a parameter's name, an operator behind a value.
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
      kind => run_takes(of, kind, spelled, flow),
    Goes::Run(of @ Of::Values) => match kind {
      kind => run_takes(of, kind, spelled, flow),
    },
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

    None,
    &mut Flow::Fresh,
    behind
      .iter()
      .any(|token| !settles.reads_on(token.kind, token.spelled))
      || self.ended != Ended::Read

  /// Where the production stands behind the tokens read: what the next token follows.
  flow: Flow,

  /// The decision of a head of `kind`, spelled `spelled`, a description's where `described`,
  /// against `goes`, before a token behind it is read: `None` where the production goes on past
  /// the head itself, which settles it with nothing read.
  fn new(goes: Goes, kind: Kind, spelled: Option<Keyword>, described: bool) -> Option<Self> {
    let mut flow = Flow::start(goes);
    let stopped = !takes(goes, 0, kind, spelled, &mut flow)?;
      flow,
  }

  /// Whether the decision reads on behind a token of `kind`, spelled `spelled`, the next it reads,
  /// as the loop in [`item_start`] does: not at a token the production goes on past, which decides
  /// it, and behind a token it stops at, only to the token behind the keyword.
  fn reads_on(&mut self, kind: Kind, spelled: Option<Keyword>) -> bool {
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
    // stays open. See `scan_allowance_exhausted`.
    let exhausted = crate::lossless::recover::scan_allowance_exhausted(
      inp.token_budget().spent(),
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
    // stays open. See `scan_allowance_exhausted`.
    let exhausted = crate::lossless::recover::scan_allowance_exhausted(
      inp.token_budget().spent(),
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
    let exhausted: bool = crate::lossless::recover::scan_allowance_exhausted(
      inp.token_budget().spent(),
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
  expressions;

    let mut flow = Flow::start(goes);
    let mut stop = match takes(goes, 0, head, keyword, &mut flow) {
    };
    Ok(())

  /// Behind a report a part of an item made at the head without consuming it, where nothing of the
  /// item reads that head: the head is left where the loop around the item takes it without a
  /// report of its own, and skipped everywhere else, so that no token carries two reports.
  ///
  fn leave_or_skip<'inp, Src, Ctx>(inp, items: impl Items) {
    let (exhausted, _) = crate::lossless::recover::allowances(
      inp.token_budget(),
      inp.state().token().tokens(),
    );
    let left = match peek_kind::<Src, Ctx>(inp)? {
      None => true,
      Some(Kind::RBrace) => inp.state().brace_depth() > 0,
      Some(_) => false,
    };
    if left {
      return Ok(());
    }
    skip_unexpected::<Src, Ctx>(inp, exhausted)
  }

  /// Only malformed input asks it: a `{` behind delimiters left open. The query behind `depth`
  /// lists left open is read ahead once in all, at any depth, and at most [`LOOK_AHEAD_CAP`] tokens
  /// that are no trivia: the lists unwind at the one head one after another, and the answer at that
  /// head is kept by its offset (`list_ends_at_item`'s `decided`), so the lists enclosing the
  /// innermost reuse it and read nothing again. The lists of one type share the one closer and
  /// policy, so the kept answer is the one each would have read. The test
  /// `nested_open_lists_ask_a_shorthand_query_once_in_total` holds it (al8n/smear#326).
#[cfg(test)]
mod tests;
