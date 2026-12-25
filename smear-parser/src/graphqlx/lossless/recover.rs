//! What this dialect's productions do when a token is wrong: [`crate::lossless::recover`], with this
//! dialect's tables, and the looks that decide whether a list ends in front of an item.
//!
//! The tables are the sets of kinds that an error names as expected, the pairs, and the tokens at which
//! the parse goes on.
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
//! A production writes `unexpected(inp, VALUE_HEADS)`, and the functions below hand this dialect's tables
//! on. Two more are a module's body's: `skip_mod_junk` is the report followed by the search, and
//! `skip_one` is the one token that every search ends with that found nothing.

use smear_lexer::graphqlx::lossless::LosslessTokenKind as Kind;
use tokora::{
  SimpleSpan,
  error::{UnclosedAngle, UnclosedBrace, UnclosedBracket, UnclosedParen},
  input::Balance,
  span::Spanned,
};

crate::lossless::directive_location_predicate!(smear_lexer::graphqlx::ContextualKeyword);

use super::{
  GraphqlxLosslessContext, GraphqlxLosslessInput, Keyword, LeadingSeparator,
  trivia::{expect, kind_behind, kind_of, peek_keyword, peek_kind},
};
use crate::{
  graphqlx::{GraphQLx, kinds::SyntaxKind as K},
  lossless::{
    meter::Meters as _,
    recover::{allowances, keyword_of, look, may_look},
    tk::{Context, PResult, cst::EventMark, input::Tok},
  },
};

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
// A head a valid list can hold, a name or a description's string, is decided by the tokens behind it,
// read no further than the member there would read, and a stop reports the `:` that member would
// miss, at the token the read found. The read reports nothing: a refused text is no token behind the
// name, so the member meets it where it stands and reports it first. A head no valid list holds is reported
// first, as `unexpected` reports it, and decided behind that report by a look-ahead that is given
// back. So is a directive definition's location spelled like a keyword a root restarts at, which no
// valid location is: the locations end in front of it only where the definition that keyword begins
// reads its head, and then its header, with no report by its own production's steps, and main's
// reading of the token behind the name builds nothing there, or where the head is an operation's
// with no name at a mixed root or a whole extension's, whose node holds main's. Everywhere else the
// name is a location, as main reads it.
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
/// brackets the crossing holds open where it asks, the one at hand among them, with two frames kept
/// back. The levels are the parser's own, which every production that reads a bracket descends
/// against; the lexer's tally of open brackets is no measure of them, since a closer that answers
/// nothing lowers it while the frames stay held.
#[inline]
fn fits<'inp, C: Context<'inp>>(inp: &GraphqlxLosslessInput<'inp, C>, stack: usize) -> bool {
  stack.saturating_add(2) <= inp.levels_left()
}

/// How many tokens a look-ahead takes at most, trivia among them, from where it starts. One that
/// would take more finds no evidence, and the list reads as main reads it. The bound keeps what a
/// look costs to a constant at each head it is made at, however long a run of trivia or of crossed
/// tokens stands there. A run of texts that the lexer refuses is no token, so the cap does not count
/// it: a look crosses one such run, and reads no further behind it. The
/// [meter](crate::lossless::meter::Meter) counts those too, and bounds what the cap cannot.
///
/// The read of an item's head is not cut by it. It stops at the token that decides, which is one of
/// the first [`HEAD_TOKENS`] that are no trivia, and crosses the trivia between them however long that
/// is. Only the meter bounds it, so that a few blanks more do not change what a head is.
pub(crate) const LOOK_AHEAD_CAP: usize = 256;

/// How many tokens behind a head a probe reads all the same, trivia among them, where looks have cost
/// so much already that no other is made.
const WINDOW: usize = 4;

/// What a look-ahead may still take, and whether it has come to the end of that: nothing that it reads
/// is evidence then. It knows as well whether the look has met a text that the lexer refuses, behind
/// which nothing is evidence either.
///
/// A look tells nothing: what is told in it goes back with it, and the parse tells it when it comes
/// there, in the order of the source. So a refused text ahead is no token and no end of the source to a
/// look, but an answer of its own, [`Reach::lexical`], and nothing is decided as though what stands
/// behind it were not there. What stands in front of the next token is not ahead: the parse has read
/// that token, and has told it.
#[derive(Debug, Clone, Copy)]
pub(crate) struct Reach {
  left: usize,
  spent: bool,
  /// How many texts the lexer had refused when the look began.
  refused: usize,
}

impl Reach {
  /// The whole of [`LOOK_AHEAD_CAP`], for a look that begins here.
  fn new<'inp, C: GraphqlxLosslessContext<'inp>>(inp: &GraphqlxLosslessInput<'inp, C>) -> Self {
    Self::within(inp, LOOK_AHEAD_CAP)
  }

  /// A reach that no count of tokens spends: for a look whose length the decision bounds that it is made
  /// for.
  pub(crate) fn unbounded<'inp, C: GraphqlxLosslessContext<'inp>>(
    inp: &GraphqlxLosslessInput<'inp, C>,
  ) -> Self {
    Self::within(inp, usize::MAX)
  }

  fn within<'inp, C: GraphqlxLosslessContext<'inp>>(
    inp: &GraphqlxLosslessInput<'inp, C>,
    left: usize,
  ) -> Self {
    Self {
      left,
      spent: false,
      refused: inp.emitter().meter().refused(),
    }
  }

  /// Whether the look has come to its end.
  const fn spent(&self) -> bool {
    self.spent
  }

  /// Whether the look has met a text that the lexer refuses.
  pub(crate) fn lexical<'inp, C: GraphqlxLosslessContext<'inp>>(
    &self,
    inp: &GraphqlxLosslessInput<'inp, C>,
  ) -> bool {
    inp.emitter().meter().refused() != self.refused
  }

  /// One token more: `false` where the end is met, which spends the reach.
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

/// The answer of the last [`list_ends_at_item`] and the head it was asked at, in bytes.
#[allow(type_alias_bounds)]
pub(crate) type Decided<'inp, C: Context<'inp>> = Option<(usize, Start<Tok<'inp, C>>)>;

/// Where an item starts, as [`item_start`] answers.
#[derive(Debug, Clone, Copy)]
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

/// The location rule's reading of main at `b`, the first token that is no trivia behind the
/// keyword-spelled location, spelled `spelled`: whether main, which reads the name as a location
/// and goes on at `b`, certainly builds nothing counted there. It reads `b` and, at a keyword the
/// root dispatches, the token behind it, which `ends` says is a `:` or the end of input. It
/// succeeds, and so answers `false`, at a `|`, any `}`, a string, a `{` where the root reads a
/// shorthand operation, and a keyword the root dispatches with a token behind it that is neither;
/// it fails, and so answers `true`, at everything else: junk, such a keyword with a `:` or the end
/// of input behind it, and a `{` where the root reads no shorthand. A selection that raises leaves
/// no shorthand behind, so the success at a `{` is a doubt resolved to main.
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

/// A token that is no trivia behind a head, as a probe read it.
#[derive(Debug, Clone, Copy)]
struct Behind<T> {
  /// Its kind.
  kind: Kind,
  /// The keyword it spells, where it spells one.
  spelled: Option<Keyword>,
  /// The token and its span: what a stop reports in place of the `:`.
  found: Spanned<T, SimpleSpan>,
}

// ---------------------------------------------------------------------------------------------
// This dialect's tables, bound to the logic of `crate::lossless::recover`: that one takes a predicate
// over tokens, since it knows no kind of either dialect.
// ---------------------------------------------------------------------------------------------

/// A list ran to end of input before its `]` arrived. [`crate::lossless::recover::unclosed`]
/// with this pair's marker.
pub(crate) fn unclosed_list<'inp, C: GraphqlxLosslessContext<'inp>>(
  inp: &mut GraphqlxLosslessInput<'inp, C>,
  open: SimpleSpan,
) -> PResult<'inp, (), C> {
  crate::lossless::recover::unclosed(
    inp,
    UnclosedBracket::<SimpleSpan, GraphQLx>::bracket_of(open),
  )
}

/// A brace-delimited value — an object, a `set!{ … }` or a `map!{ … }` — ran to end of input
/// before its `}` arrived.
pub(crate) fn unclosed_object<'inp, C: GraphqlxLosslessContext<'inp>>(
  inp: &mut GraphqlxLosslessInput<'inp, C>,
  open: SimpleSpan,
) -> PResult<'inp, (), C> {
  crate::lossless::recover::unclosed(inp, UnclosedBrace::<SimpleSpan, GraphQLx>::brace_of(open))
}

/// A parenthesised list — an argument list or a variables definition — ran to end of input
/// before its `)` arrived.
pub(crate) fn unclosed_parens<'inp, C: GraphqlxLosslessContext<'inp>>(
  inp: &mut GraphqlxLosslessInput<'inp, C>,
  open: SimpleSpan,
) -> PResult<'inp, (), C> {
  crate::lossless::recover::unclosed(inp, UnclosedParen::<SimpleSpan, GraphQLx>::paren_of(open))
}

/// A generic list ran to end of input before its `>` arrived.
///
/// The pair GraphQL has no counterpart for. `lossless/mod.rs` lists `"<>"`, so it is
/// `Unclosed::Angle` and no untyped note: `tests/lossless_x_errors.rs`.
pub(crate) fn unclosed_angle<'inp, C: GraphqlxLosslessContext<'inp>>(
  inp: &mut GraphqlxLosslessInput<'inp, C>,
  open: SimpleSpan,
) -> PResult<'inp, (), C> {
  crate::lossless::recover::unclosed(inp, UnclosedAngle::<SimpleSpan, GraphQLx>::angle_of(open))
}

/// Nothing that could start one of `expected` is here. **Report, and consume nothing.**
/// [`crate::lossless::recover::report_unexpected`]; that function's docs say when to reach for it
/// rather than for [`unexpected`], and each of the shapes it serves is a bug if it consumes.
pub(crate) fn report_unexpected<'inp, C: GraphqlxLosslessContext<'inp>>(
  inp: &mut GraphqlxLosslessInput<'inp, C>,
  expected: &'static [Kind],
) -> PResult<'inp, (), C> {
  crate::lossless::recover::report_unexpected(inp, expected)
}

/// A `::` at the head, where a type or a value begins: a path's root is written in front of its
/// first `::`, so this one roots nothing. Reported as the syntactic layer's `ty` and value refuse
/// it, `leading-path-separator` at the `::`, and **nothing is consumed**: the caller takes the
/// `::` behind the report, alone, and reads what stands behind it.
pub(crate) fn report_leading_separator<'inp, C: GraphqlxLosslessContext<'inp>>(
  inp: &mut GraphqlxLosslessInput<'inp, C>,
) -> PResult<'inp, (), C> {
  match inp.peek_head_map(|token| *token.span)? {
    Some(span) => inp.emit(span, LeadingSeparator(span).into()),
    None => Ok(()),
  }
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
pub(crate) fn unexpected<'inp, C: GraphqlxLosslessContext<'inp>>(
  inp: &mut GraphqlxLosslessInput<'inp, C>,
  expected: &'static [Kind],
) -> PResult<'inp, (), C> {
  if inp.state().in_const_block() {
    crate::lossless::recover::report_unexpected(inp, expected)?;
    return skip_one(inp);
  }
  let (exhausted, _) = allowances(inp);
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
pub(crate) fn resync_to_definition<'inp, C: GraphqlxLosslessContext<'inp>>(
  inp: &mut GraphqlxLosslessInput<'inp, C>,
) -> PResult<'inp, (), C> {
  let (exhausted, _) = allowances(inp);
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
pub(crate) fn resync_to_mod_item<'inp, C: GraphqlxLosslessContext<'inp>>(
  inp: &mut GraphqlxLosslessInput<'inp, C>,
  floor: usize,
) -> PResult<'inp, (), C> {
  let (exhausted, _) = allowances(inp);
  // The state is the one behind the last token taken, so a head that is only peeked is not in it.
  let open = inp.state().brace_depth();
  crate::lossless::recover::resync_to_closing(
    inp,
    braces,
    |t| is_mod_restart_point(kind_of(t), keyword_of(t)),
    open.saturating_sub(floor),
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
pub(crate) fn skip_mod_junk<'inp, C: GraphqlxLosslessContext<'inp>>(
  inp: &mut GraphqlxLosslessInput<'inp, C>,
  floor: usize,
) -> PResult<'inp, (), C> {
  crate::lossless::recover::report_unexpected(inp, MOD_ITEM_HEADS)?;
  resync_to_mod_item(inp, floor)
}

/// One token, whatever it is, into an `Error` node, and nothing at the end of input.
///
/// What a loop does when a turn of it has left the input where it found it, so that its
/// termination rests on the position and not on what any production happens to consume.
pub(crate) fn skip_one<'inp, C: GraphqlxLosslessContext<'inp>>(
  inp: &mut GraphqlxLosslessInput<'inp, C>,
) -> PResult<'inp, (), C> {
  crate::lossless::recover::take_as_error(inp, K::Error.raw())
}

// ---------------------------------------------------------------------------------------------
// What a list on a definition's header reads at its head before it ends there. What is read of the
// tokens behind a head is for a head a valid list can hold, and makes no report but the stop's own; the
// other looks are for a head no valid list holds, and are made behind that head's report. A directive
// definition's location spelled like a definition's keyword is decided by one look-ahead of the
// same kind, the location rule's: a head reader per keyword, each the unconditional prefix of that
// definition's production written step by step; the test of main's reading at the token behind the
// name, main's `where` clause among it; and a header reader per kind, which reads the rest of the
// header by the production's steps, crossing each group to its closer, and a body's first member's
// must step.
//
// Every token a look-ahead crosses on its way to its evidence passes `cross`. A reader takes no
// token itself but the structure it reads, the head, an `@`, an `=`, a `|`, a path's sigils and
// `::`, the owner's body's `{` and `}` and a group's own opener and closer, and its terminal
// evidence. Every token it takes, trivia among them, it takes through `kind_ahead` and
// `take_ahead`, within `LOOK_AHEAD_CAP`.
// ---------------------------------------------------------------------------------------------

/// Shows `f` the tokens behind the next one, one after another and without the trivia, until `f` has
/// seen enough and gives `false`. Nothing is taken, and nothing is told.
///
/// They end where the source does, and in front of a stop or a text that the lexer refuses: the parse
/// goes on to that place, and tells it there. They end as well where [no look](may_look) is made any
/// more, behind the first [`WINDOW`] tokens. Only then is the answer `true`: more could be known.
fn read_behind<'inp, C: GraphqlxLosslessContext<'inp>>(
  inp: &mut GraphqlxLosslessInput<'inp, C>,
  mut f: impl FnMut(Behind<Tok<'inp, C>>) -> bool,
) -> bool {
  let left = if may_look(inp) { usize::MAX } else { WINDOW };
  look(inp, |inp| {
    let mut reach = Reach::within(inp, left);
    // A stop ends the tokens, as said above.
    let _ = tokens_ahead(inp, &mut reach, &mut f);
    reach.spent()
  })
}

/// [`read_behind`]'s look, from the head on.
fn tokens_ahead<'inp, C: GraphqlxLosslessContext<'inp>>(
  inp: &mut GraphqlxLosslessInput<'inp, C>,
  reach: &mut Reach,
  f: &mut impl FnMut(Behind<Tok<'inp, C>>) -> bool,
) -> PResult<'inp, (), C> {
  let mut goes_on = true;
  while goes_on {
    take_ahead(inp, reach)?;
    let mut head = None;
    kind_ahead(inp, reach, &mut head)?;
    let Some(kind) = head else {
      return Ok(());
    };
    let spelled = peek_keyword(inp)?;
    let found = inp.peek_head_map(|token| Spanned::new(*token.span, *token.data))?;
    goes_on = found.is_some_and(|found| {
      f(Behind {
        kind,
        spelled,
        found,
      })
    });
  }
  Ok(())
}

/// The token behind the next one, without the trivia between the two: see [`read_behind`].
fn token_behind<'inp, C: GraphqlxLosslessContext<'inp>>(
  inp: &mut GraphqlxLosslessInput<'inp, C>,
) -> Option<Behind<Tok<'inp, C>>> {
  let mut behind = None;
  read_behind(inp, |token| {
    behind = Some(token);
    false
  });
  behind
}

/// Where an item starts at the head, under `policy`, against what the production a recovery
/// stands in reads from the head on, which `goes` names. [`Start::At`] where
///
/// - `policy` lets an item start at all, outside a definition's body;
/// - a description, a keyword `policy`'s loop reads, or at a mixed root a shorthand query's `{`,
///   stands at the head;
/// - the production cannot go on at one of the head's first [`HEAD_TOKENS`] tokens that are no
///   trivia, which [`takes`] decides of each in turn;
/// - and the head of an item stands there: the keyword and the token behind it, which [`heads_item`]
///   decides, behind a description neither a `use` item's keyword nor an extension's, which their
///   production refuses there; or a `{` that the `}` balancing it answers ahead, which
///   [`closes_ahead`] reads, so that a query left open is no item and no `{` carries both the
///   production's report and the query's, or that the read's bound leaves undecided, which is left
///   to the document.
///
/// Everywhere else [`Start::No`], and the production reads on: where it takes the head's first
/// tokens, `type ::` going on as a path, and where a token it asks of is not read. The tokens behind
/// the head are read by [`read_behind`], across any trivia, and no further than the one that decides.
/// Where the token behind the keyword is not read because no look is made any more, the keyword is
/// kept, since the production cannot go on there anyway; a refused text in front of a token the
/// decision asks of decides nothing, and the production reads on to meet it and report it first.
/// Nothing is consumed, and nothing is reported. The one predicate of where an item starts: see the
/// section above.
pub(crate) fn item_start<'inp, C: GraphqlxLosslessContext<'inp>>(
  inp: &mut GraphqlxLosslessInput<'inp, C>,
  policy: Policy,
  goes: Goes,
) -> PResult<'inp, Start<Tok<'inp, C>>, C> {
  if !policy.items {
    return Ok(Start::No);
  }
  let Some(head) = peek_kind(inp)? else {
    return Ok(Start::No);
  };
  let described = matches!(head, Kind::InlineString | Kind::BlockString);
  // A shorthand query, one whole `{ … }`.
  let shorthand = head == Kind::LBrace && policy.executable;
  let keyword = if described || shorthand {
    None
  } else {
    peek_keyword(inp)?
  };
  if !described
    && !shorthand
    && (head != Kind::Identifier || !dispatches(keyword, policy.executable))
  {
    return Ok(Start::No);
  }
  let mut flow = Flow::start(goes);
  // The token the production cannot go on at, once there is one: `Some(None)` is the head itself.
  let mut stop = match takes(goes, 0, head, keyword, &mut flow) {
    None => return Ok(Start::No),
    Some(false) => Some(None),
    Some(true) => None,
  };
  if shorthand {
    return Ok(match stop {
      Some(found) if closes_ahead(inp) => Start::At { found },
      _ => Start::No,
    });
  }
  // The keyword's place: the head, or behind a description.
  let keyword_at = usize::from(described);
  let mut tokens = [(head, keyword); HEAD_TOKENS];
  let mut read = 1;
  let mut goes_past = false;
  let is_cut = read_behind(inp, |token| {
    tokens[read] = (token.kind, token.spelled);
    if stop.is_none() {
      match takes(goes, read, token.kind, token.spelled, &mut flow) {
        None => {
          goes_past = true;
          return false;
        }
        Some(false) => stop = Some(Some(token.found)),
        Some(true) => {}
      }
    }
    read += 1;
    (stop.is_none() && read < HEAD_TOKENS) || read <= keyword_at + 1
  });
  let found = match stop {
    Some(found) if !goes_past => found,
    _ => return Ok(Start::No),
  };
  let (kind, keyword) = tokens[keyword_at];
  let opens = kind == Kind::Identifier
    && dispatches(keyword, policy.executable)
    && !(described && matches!(keyword, Some(Keyword::Use | Keyword::Extend)));
  let stands = if read > keyword_at + 1 {
    let (behind, spelled) = tokens[keyword_at + 1];
    heads_item(keyword, behind, spelled, false)
  } else {
    is_cut && read == keyword_at + 1
  };
  Ok(if opens && stands {
    Start::At { found }
  } else {
    Start::No
  })
}

/// The report a member's `expect` makes where `found` stands in place of its `:`: the same
/// code, the same span and the same token found, built from what the read that made the stop
/// read. Nothing is read again, so no budget spent since can leave the stop without its report.
pub(crate) fn colon_missing<'inp, C: GraphqlxLosslessContext<'inp>>(
  inp: &mut GraphqlxLosslessInput<'inp, C>,
  found: Spanned<Tok<'inp, C>, SimpleSpan>,
) -> PResult<'inp, (), C> {
  missing_at(inp, found, Kind::Colon)
}

/// The report a production makes where `found` stands in place of the `wanted` it reads next,
/// a token an item's head holds behind the head, which [`item_start`] read: the same code, the
/// same span and the same token found as the production's own `expect` would make there, as
/// [`colon_missing`] makes for a member's `:`.
pub(crate) fn missing_at<'inp, C: GraphqlxLosslessContext<'inp>>(
  inp: &mut GraphqlxLosslessInput<'inp, C>,
  found: Spanned<Tok<'inp, C>, SimpleSpan>,
  wanted: Kind,
) -> PResult<'inp, (), C> {
  let at = found.span;
  inp.emit(at, crate::lossless::trivia::expected_at::<C>(found, wanted))
}

/// Whether a delimiter left open, at a head inside it, ends in front of an item that starts there,
/// under `policy`, against what it reads, which `goes` names, its closer `closer` and the heads
/// `heads` it reports a head against: [`item_start`]'s answer, and where an item starts, the
/// report the delimiter makes there, against `heads` at the head and as the `closer` missing at
/// a token behind it, as the syntactic layer's own read reports it. `opened` is how many brackets
/// stood open behind the delimiter's opener: where more stand open at the head, a delimiter
/// inside it ended there already and reported, so this one ends with no report of its own.
/// Nothing is consumed.
pub(crate) fn ends_at_item<'inp, C: GraphqlxLosslessContext<'inp>>(
  inp: &mut GraphqlxLosslessInput<'inp, C>,
  policy: Policy,
  goes: Goes,
  closer: Kind,
  heads: &'static [Kind],
  opened: usize,
) -> PResult<'inp, bool, C> {
  let start = item_start(inp, policy, goes)?;
  ends_at(inp, start, closer, heads, opened)
}

/// [`ends_at_item`]'s report, for the answer that [`item_start`] has given.
fn ends_at<'inp, C: GraphqlxLosslessContext<'inp>>(
  inp: &mut GraphqlxLosslessInput<'inp, C>,
  start: Start<Tok<'inp, C>>,
  closer: Kind,
  heads: &'static [Kind],
  opened: usize,
) -> PResult<'inp, bool, C> {
  let Start::At { found } = start else {
    return Ok(false);
  };
  let is_told = inp.state().depth() > opened;
  match found {
    _ if is_told => {}
    None => report_unexpected(inp, heads)?,
    Some(found) => missing_at(inp, found, closer)?,
  }
  Ok(true)
}

/// [`ends_at_item`] for the closer check of a list type, which answers each head once. `decided` is the
/// answer at the last head asked, and the nested lists a type holds share it: they unwind at the one
/// head one after another, each asking what the inner one did, so the keyword run behind the head and
/// the trivia in it are read once, not once for each list.
pub(crate) fn list_ends_at_item<'inp, C: GraphqlxLosslessContext<'inp>>(
  inp: &mut GraphqlxLosslessInput<'inp, C>,
  policy: Policy,
  closer: Kind,
  heads: &'static [Kind],
  opened: usize,
  decided: &mut Decided<'inp, C>,
) -> PResult<'inp, bool, C> {
  let head_at = inp.peek_head_map(|token| token.span.start())?;
  let start = match (*decided, head_at) {
    (Some((at, start)), Some(head)) if at == head => start,
    _ => {
      let start = item_start(inp, policy, Goes::Closer)?;
      if let Some(head) = head_at {
        *decided = Some((head, start));
      }
      start
    }
  };
  ends_at(inp, start, closer, heads, opened)
}

/// Whether [`name_ends_header`] asks anything of the name at the head, at a member position of a
/// list on `owner`'s header whose `(` the brace count `open_at` stood at: a name spelled like a
/// keyword `policy`'s loop reads, or like a word the owner reads, with the brace count what it
/// was behind the `(`. Reads the head's spelling and nothing behind it.
pub(crate) fn name_asks<'inp, C: GraphqlxLosslessContext<'inp>>(
  inp: &mut GraphqlxLosslessInput<'inp, C>,
  open_at: usize,
  owner: impl Header,
  policy: Policy,
) -> PResult<'inp, bool, C> {
  let keyword = peek_keyword(inp)?;
  Ok(
    (ends_at_word(owner, keyword) || dispatches(keyword, policy.executable))
      && inp.state().brace_depth() == open_at,
  )
}

/// Whether [`item_start`] asks anything of the name at the head, under `policy`: a name spelled
/// like a keyword the loop reads, where an item may start at all. Reads the head's spelling and
/// nothing behind it.
pub(crate) fn names_an_item<'inp, C: GraphqlxLosslessContext<'inp>>(
  inp: &mut GraphqlxLosslessInput<'inp, C>,
  policy: Policy,
) -> PResult<'inp, bool, C> {
  Ok(
    policy.items
      && peek_kind(inp)? == Some(Kind::Identifier)
      && dispatches(peek_keyword(inp)?, policy.executable),
  )
}

/// Whether [`item_start`] asks anything of the head of a map's key, under `policy`: a name
/// spelled like a keyword the loop reads, or a string, which may be an item's description,
/// where an item may start at all. Reads the head's spelling and nothing behind it.
pub(crate) fn key_asks<'inp, C: GraphqlxLosslessContext<'inp>>(
  inp: &mut GraphqlxLosslessInput<'inp, C>,
  policy: Policy,
) -> PResult<'inp, bool, C> {
  Ok(
    policy.items
      && match peek_kind(inp)? {
        Some(Kind::InlineString | Kind::BlockString) => true,
        Some(Kind::Identifier) => dispatches(peek_keyword(inp)?, policy.executable),
        _ => false,
      },
  )
}

/// A member's name at the head, taken where `wanted`, its `:`, stands behind it. The answer is the
/// mark in front of the name, at which the caller opens the member's node. Where `wanted` does not
/// stand there, nothing is taken, and the name is asked whether an item starts at it.
///
/// A refused text between the two decides nothing: the parse tells it when it comes to it.
pub(crate) fn name_wanted<'inp, C: GraphqlxLosslessContext<'inp>>(
  inp: &mut GraphqlxLosslessInput<'inp, C>,
  wanted: Kind,
) -> PResult<'inp, Option<EventMark>, C> {
  if kind_behind(inp)? != Some(wanted) {
    return Ok(None);
  }
  let mark = inp.cst_mark();
  expect(inp, Kind::Identifier)?;
  Ok(Some(mark))
}

/// At a name at a member position of a list on `owner`'s header: whether the list ends in front
/// of it, which it does at the start of a definition and at `where`, `repeatable` or `on` where
/// the owner reads the word, each by what stands behind the name; and where it ends, the report
/// the member there would make first, the `:` it misses at the token behind the name.
///
/// The spelling is asked first, so a member named like none of those words costs one test of it.
/// Only behind a spelling that matches are the brace count, which must be what it was behind the
/// list's `(`, and the token behind the name read, across any trivia, as [`token_behind`] reads one.
/// It reads no further than that member reads to its `:`, and reports nothing: a refused text in front
/// of the token behind the name leaves no token there, and no stop, so the member reads on and reports
/// it where it stands. A described member of a directive definition's own list is asked here too, at
/// its name, behind its description, which stays the member's.
///
/// What begins at the stop reads on as it reads at a root, and may take in what main reads as a
/// definition, as a definition or a where clause that begins in the junk does: at a mixed root,
/// `type T @d(x: 1 type U { f: Int }` builds `U` where main builds the operation `{ f: Int }`,
/// and `type T @d(x: 1 where K: L { f: Int }` reads `{ f: Int }` as `T`'s body behind its where
/// clause. Both are among the costs of a stop the repair accepts; no look-ahead decides them.
pub(crate) fn name_ends_header<'inp, C: GraphqlxLosslessContext<'inp>>(
  inp: &mut GraphqlxLosslessInput<'inp, C>,
  open_at: usize,
  owner: impl Header,
  policy: Policy,
) -> PResult<'inp, bool, C> {
  if !name_asks(inp, open_at, owner, policy)? {
    return Ok(false);
  }
  let keyword = peek_keyword(inp)?;
  // The stop reports at a token behind the name, so where none is read there is no stop.
  let found = if ends_at_word(owner, keyword) {
    token_behind(inp)
      .filter(|behind| word_goes_on(behind.kind, behind.spelled))
      .map(|behind| behind.found)
  } else {
    let goes = Goes::Member {
      keyed: false,
      wanted: Kind::Colon,
    };
    match item_start(inp, policy, goes)? {
      Start::At { found } => found,
      Start::No => None,
    }
  };
  match found {
    Some(found) => colon_missing(inp, found).map(|()| true),
    None => Ok(false),
  }
}

/// Behind a report a part of an item made at the head without consuming it, where nothing of the
/// item reads that head: the head is left where the loop around the item takes it without a
/// report of its own, and skipped everywhere else, so that no token carries two reports.
///
/// It is left at the end of input; at a `}` while a brace is open, which closes a block the item
/// stands in, a module's body; and at the head of an item the loop reads, a description, a
/// keyword or a mixed root's shorthand `{`, which [`item_start`] decides under the loop's
/// policy. Anything else is skipped as [`unexpected`] skips behind its report, under the
/// allowance read here, before that look is made.
pub(crate) fn leave_or_skip<'inp, C: GraphqlxLosslessContext<'inp>>(
  inp: &mut GraphqlxLosslessInput<'inp, C>,
  items: impl Items,
) -> PResult<'inp, (), C> {
  let (exhausted, _) = allowances(inp);
  let left = match peek_kind(inp)? {
    None => true,
    Some(Kind::RBrace) => inp.state().brace_depth() > 0,
    Some(Kind::Identifier | Kind::InlineString | Kind::BlockString | Kind::LBrace) => {
      let start = item_start(inp, Policy::of(items), Goes::Closer)?;
      matches!(start, Start::At { .. })
    }
    Some(_) => false,
  };
  if left {
    return Ok(());
  }
  skip_unexpected(inp, exhausted)
}

/// Behind the report of a name where a directive definition reads a location, a name whose
/// spelling is no location's: whether the locations end in front of it, which leaves it to the
/// item loop. They end only at a name spelled like a keyword a root restarts at, and only where
/// one look-ahead, given back, finds [`competing_ahead`]'s answer: the definition that keyword
/// begins reads its head by its own production with no report and no part left unread, and then
/// either one of the two clauses of [`competing_ahead`]'s second step holds or main's reading of
/// the token behind the name builds nothing there and the definition's header reads clean too.
/// Everywhere else the name is a location, as main reads it: at a name spelled like no such
/// keyword; at an operation's or a fragment's keyword where `items` reads no executable
/// definition, without a look-ahead; where no look is made any more; and where the look-ahead
/// meets a stop or a refused text, or would take more than [`LOOK_AHEAD_CAP`] tokens.
///
/// No valid location is spelled like such a keyword, so no valid document makes the look-ahead.
pub(crate) fn location_ends<'inp, C: GraphqlxLosslessContext<'inp>>(
  inp: &mut GraphqlxLosslessInput<'inp, C>,
  keyword: Option<Keyword>,
  items: impl Items,
  ends: &mut bool,
) -> PResult<'inp, (), C> {
  if !restarts_a_root(keyword) {
    return Ok(());
  }
  // At a type-system root and in a module's body an operation's or a fragment's keyword starts
  // nothing.
  if is_executable_keyword(keyword) && !executable(items) {
    return Ok(());
  }
  let (_, look_ahead_open) = allowances(inp);
  *ends = look_ahead_open
    && look(inp, |inp| {
      let mut reach = Reach::new(inp);
      let mut decided = false;
      let read = competing_ahead(inp, keyword, items, &mut reach, &mut decided).is_ok();
      read && decided && !reach.spent() && !reach.lexical(inp)
    });
  Ok(())
}

/// [`unexpected`] behind its report: [`crate::lossless::recover::skip_unexpected`] with this
/// dialect's four pairs and its restart predicate, under the allowance `exhausted` that its
/// caller read where [`unexpected`] reads it. In a `const { … }` block it takes one token, as
/// [`unexpected`] does there.
pub(crate) fn skip_unexpected<'inp, C: GraphqlxLosslessContext<'inp>>(
  inp: &mut GraphqlxLosslessInput<'inp, C>,
  exhausted: bool,
) -> PResult<'inp, (), C> {
  if inp.state().in_const_block() {
    return skip_one(inp);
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
/// The report goes first, so the head is reported once whichever way the look-ahead goes. The
/// allowances are read where [`unexpected`] reads its own, in front of the report. Where searches have
/// none left no look-ahead is made, and the skip takes what [`unexpected`]'s would; where looks alone
/// have none left no look-ahead is made either, and the head reads as [`unexpected`] reads it.
pub(crate) fn unexpected_or_ends<'inp, C: GraphqlxLosslessContext<'inp>>(
  inp: &mut GraphqlxLosslessInput<'inp, C>,
  expected: &'static [Kind],
  open_at: usize,
  owner: impl Header,
  ends: &mut bool,
) -> PResult<'inp, (), C> {
  if inp.state().in_const_block() {
    return unexpected(inp, expected);
  }
  let (exhausted, look_ahead_open) = allowances(inp);
  crate::lossless::recover::report_unexpected(inp, expected)?;
  if look_ahead_open {
    // A stop is no evidence, and neither is a refused text: the skip below meets it, and tells it.
    let found = look(inp, |inp| {
      let mut reach = Reach::new(inp);
      let mut read = false;
      let done = ahead(inp, open_at, owner, &mut reach, &mut read).is_ok();
      done && read && !reach.spent() && !reach.lexical(inp)
    });
    if found {
      *ends = true;
      return Ok(());
    }
  }
  skip_unexpected(inp, exhausted)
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
pub(crate) fn ahead<'inp, C: GraphqlxLosslessContext<'inp>>(
  inp: &mut GraphqlxLosslessInput<'inp, C>,
  open_at: usize,
  owner: impl Header,
  reach: &mut Reach,
  found: &mut bool,
) -> PResult<'inp, (), C> {
  let mut head = None;
  kind_ahead(inp, reach, &mut head)?;
  match head {
    Some(Kind::LBrace) => body_ahead(inp, open_at, owner, true, reach, found),
    Some(Kind::At) => directives_ahead(inp, open_at, owner, reach, found),
    Some(Kind::Equal) => members_ahead(inp, open_at, owner, reach, found),
    Some(Kind::InlineString | Kind::BlockString) => {
      take_ahead(inp, reach)?;
      starts_ahead(inp, reach, found)
    }
    _ => Ok(()),
  }
}

/// The kind of the next token that is no trivia, ahead, the trivia in front of it taken within
/// `reach`. `None` at the end of input, and where `reach` is spent: where it is already, and
/// where the trivia would take the look-ahead past [`LOOK_AHEAD_CAP`], which spends it there.
///
/// A reader asks for a keyword only behind a `Some` this answered: behind `None` a spent reach can
/// leave a run of trivia ahead, which that question would cross, past the cap.
pub(crate) fn kind_ahead<'inp, C: GraphqlxLosslessContext<'inp>>(
  inp: &mut GraphqlxLosslessInput<'inp, C>,
  reach: &mut Reach,
  out: &mut Option<Kind>,
) -> PResult<'inp, (), C> {
  next_kind_ahead(inp, reach, true, out)
}

/// The kind of the next token that is no trivia, ahead, the trivia in front of it taken: within
/// `reach` where `charge`, and free where not. `None` at the end of input; where `reach` is
/// spent, where it is already, and where the trivia would take the look-ahead past its end; and where
/// a text that the lexer refuses stands in front of the token, or in front of the end of input, which
/// [`Reach::lexical`] then says, and behind which nothing is read.
pub(crate) fn next_kind_ahead<'inp, C: GraphqlxLosslessContext<'inp>>(
  inp: &mut GraphqlxLosslessInput<'inp, C>,
  reach: &mut Reach,
  charge: bool,
  out: &mut Option<Kind>,
) -> PResult<'inp, (), C> {
  *out = None;
  if reach.spent() || reach.lexical(inp) {
    return Ok(());
  }
  inp.skip_while(|token| token.is_trivia() && (!charge || reach.take()))?;
  if !reach.spent() {
    let head = peek_kind(inp)?;
    if !reach.lexical(inp) {
      *out = head;
    }
  }
  Ok(())
}

/// Whether the `{` at the head may stand for a shorthand query: a shorthand query's head is its
/// whole selection set, so a `{` the `}` balancing it answers ahead, read by a look-ahead given
/// back, as [`braces_ahead`] reads it, is one, and a `{` the end of input or a stop leaves open
/// is none. Where the read's bound stops it first, no look made any more or the reach spent,
/// the answer is not "none" but "not decided", and the `{` is left to the document, which reads
/// it as the query it may be: a production that cannot go on at the `{` discards nothing on a
/// bound's account. A refused text ahead is no end of input, and leaves it not decided too: the
/// query meets it where it stands and reports it there.
///
/// Only malformed input asks it: a `{` behind delimiters left open. The query behind `depth`
/// lists left open is read ahead once in all, at any depth, and at most [`LOOK_AHEAD_CAP`] tokens
/// that are no trivia: the lists unwind at the one head one after another, and the answer at that
/// head is kept by its offset (`list_ends_at_item`'s `decided`), so the lists enclosing the
/// innermost reuse it and read nothing again. The lists of one type share the one closer and
/// policy, so the kept answer is the one each would have read. The test
/// `nested_open_lists_decide_where_the_item_starts_once` holds it (al8n/smear#326).
fn closes_ahead<'inp, C: GraphqlxLosslessContext<'inp>>(
  inp: &mut GraphqlxLosslessInput<'inp, C>,
) -> bool {
  let (_, look_ahead_open) = allowances(inp);
  !look_ahead_open
    || look(inp, |inp| {
      let mut reach = Reach::new(inp);
      let mut found = false;
      match braces_ahead(inp, &mut reach, &mut found) {
        Ok(()) => found || reach.spent() || reach.lexical(inp),
        // A stop leaves the `{` open.
        Err(_) => false,
      }
    })
}

/// Ahead, from the `{` at the head, the `}` that balances it: every `{` opens one more and every
/// `}` closes one, and `found` says the head's closed. Only a token that is no trivia is taken
/// within `reach`, the trivia crossed with no charge; a refused text ahead ends the read, as
/// [`next_kind_ahead`] says.
pub(crate) fn braces_ahead<'inp, C: GraphqlxLosslessContext<'inp>>(
  inp: &mut GraphqlxLosslessInput<'inp, C>,
  reach: &mut Reach,
  found: &mut bool,
) -> PResult<'inp, (), C> {
  let mut open = 0usize;
  loop {
    let mut kind = None;
    next_kind_ahead(inp, reach, false, &mut kind)?;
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
    take_ahead(inp, reach)?;
    if reach.spent() {
      return Ok(());
    }
  }
}

/// One token ahead taken, within `reach`: where none of it is left, nothing is taken and `reach`
/// is spent.
pub(crate) fn take_ahead<'inp, C: GraphqlxLosslessContext<'inp>>(
  inp: &mut GraphqlxLosslessInput<'inp, C>,
  reach: &mut Reach,
) -> PResult<'inp, (), C> {
  if reach.take() && !inp.is_end()? {
    inp.take();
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
pub(crate) fn body_ahead<'inp, C: GraphqlxLosslessContext<'inp>>(
  inp: &mut GraphqlxLosslessInput<'inp, C>,
  open_at: usize,
  owner: impl Header,
  end_counts: bool,
  reach: &mut Reach,
  found: &mut bool,
) -> PResult<'inp, (), C> {
  let mut crossing = Crossing::new();
  let mut refused = false;
  opener(inp, &mut crossing, Kind::RBrace, reach, &mut refused)?;
  while !refused {
    let mut head = None;
    kind_ahead(inp, reach, &mut head)?;
    match head {
      None => return Ok(()),
      Some(Kind::RBrace) if crossing.depth() == 1 => {
        take_ahead(inp, reach)?;
        return behind_ahead(inp, open_at, end_counts, reach, found);
      }
      Some(_) => cross(inp, owner, &mut crossing, false, false, reach, &mut refused)?,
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
pub(crate) fn group_ahead<'inp, C: GraphqlxLosslessContext<'inp>>(
  inp: &mut GraphqlxLosslessInput<'inp, C>,
  owner: impl Header,
  closer: Kind,
  words: bool,
  objects: bool,
  reach: &mut Reach,
  written: &mut bool,
) -> PResult<'inp, (), C> {
  let mut crossing = Crossing::new();
  let mut refused = false;
  opener(inp, &mut crossing, closer, reach, &mut refused)?;
  while !refused {
    let mut head = None;
    kind_ahead(inp, reach, &mut head)?;
    match head {
      None => return Ok(()),
      Some(kind) if kind == closer && crossing.depth() == 1 => {
        take_ahead(inp, reach)?;
        *written = true;
        return Ok(());
      }
      Some(_) => cross(
        inp,
        owner,
        &mut crossing,
        words,
        objects,
        reach,
        &mut refused,
      )?,
    }
  }
  Ok(())
}

/// An opener ahead, taken and held open on `crossing`, answered by `closer`: `refused` says
/// where that would nest past [`CROSS_CAP`], or past what [`fits`] finds the parse has left.
/// Every production the reading that would take the evidence runs at an opener requests a
/// frame of the parser there, where main scans the brackets flat, and a refusal at the parse's
/// nesting ceiling would end the document.
pub(crate) fn opener<'inp, C: GraphqlxLosslessContext<'inp>>(
  inp: &mut GraphqlxLosslessInput<'inp, C>,
  crossing: &mut Crossing,
  closer: Kind,
  reach: &mut Reach,
  refused: &mut bool,
) -> PResult<'inp, (), C> {
  if crossing.enter(closer) && fits(inp, crossing.depth()) {
    take_ahead(inp, reach)?;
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
pub(crate) fn cross<'inp, C: GraphqlxLosslessContext<'inp>>(
  inp: &mut GraphqlxLosslessInput<'inp, C>,
  owner: impl Header,
  crossing: &mut Crossing,
  words: bool,
  objects: bool,
  reach: &mut Reach,
  refused: &mut bool,
) -> PResult<'inp, (), C> {
  let mut head = None;
  kind_ahead(inp, reach, &mut head)?;
  match head {
    Some(Kind::LBrace) if objects => opener(inp, crossing, Kind::RBrace, reach, refused)?,
    None | Some(Kind::LBrace) => *refused = true,
    Some(Kind::Identifier) => {
      let keyword = peek_keyword(inp)?;
      take_ahead(inp, reach)?;
      let word = words && crossing.depth() == 1 && ends_at_word(owner, keyword);
      let collection = matches!(keyword, Some(Keyword::Set | Keyword::Map));
      let block = objects && matches!(keyword, Some(Keyword::Const));
      if restarts_a_root(keyword) || word || collection || block {
        let mut behind = None;
        kind_ahead(inp, reach, &mut behind)?;
        let word_ends = match behind {
          Some(kind) if word => word_goes_on(kind, peek_keyword(inp)?),
          _ => false,
        };
        let frame = collection
          && behind == Some(Kind::Bang)
          && !fits(inp, crossing.depth().saturating_add(1));
        *refused = may_start(keyword, behind)
          || word_ends
          || frame
          || (block && behind == Some(Kind::LBrace));
      }
    }
    Some(Kind::LParen) => opener(inp, crossing, Kind::RParen, reach, refused)?,
    Some(Kind::LBracket) => opener(inp, crossing, Kind::RBracket, reach, refused)?,
    Some(Kind::LAngle) => opener(inp, crossing, Kind::RAngle, reach, refused)?,
    Some(closer @ (Kind::RParen | Kind::RBracket | Kind::RAngle | Kind::RBrace)) => {
      if crossing.innermost() == Some(closer) {
        crossing.leave();
        take_ahead(inp, reach)?;
      } else {
        *refused = true;
      }
    }
    Some(_) => take_ahead(inp, reach)?,
  }
  Ok(())
}

/// What may stand behind a body, the owner's directives or a union's members, ahead: the end of
/// input where `end_counts` says so, a `}` that closes a block around the list, by the brace
/// count at that `}`, or the start of a definition, a description's string in front of it or
/// not.
pub(crate) fn behind_ahead<'inp, C: GraphqlxLosslessContext<'inp>>(
  inp: &mut GraphqlxLosslessInput<'inp, C>,
  open_at: usize,
  end_counts: bool,
  reach: &mut Reach,
  found: &mut bool,
) -> PResult<'inp, (), C> {
  let mut head = None;
  kind_ahead(inp, reach, &mut head)?;
  match head {
    None => *found = end_counts,
    Some(Kind::RBrace) => *found = closes_enclosing_block(open_at, inp.state().brace_depth()),
    Some(Kind::InlineString | Kind::BlockString) => {
      take_ahead(inp, reach)?;
      starts_ahead(inp, reach, found)?;
    }
    Some(Kind::Identifier) => starts_ahead(inp, reach, found)?,
    Some(_) => {}
  }
  Ok(())
}

/// The start of a definition ahead, at a name: a keyword a root restarts at, and the head of the
/// item it begins by [`heads_item`]'s shape of the token behind it, read across any trivia, both
/// readings still standing there. The end of input behind the name is no evidence.
pub(crate) fn starts_ahead<'inp, C: GraphqlxLosslessContext<'inp>>(
  inp: &mut GraphqlxLosslessInput<'inp, C>,
  reach: &mut Reach,
  found: &mut bool,
) -> PResult<'inp, (), C> {
  let mut head = None;
  kind_ahead(inp, reach, &mut head)?;
  if head != Some(Kind::Identifier) {
    return Ok(());
  }
  let keyword = peek_keyword(inp)?;
  if !restarts_a_root(keyword) {
    return Ok(());
  }
  take_ahead(inp, reach)?;
  let mut behind = None;
  kind_ahead(inp, reach, &mut behind)?;
  if let Some(kind) = behind {
    *found = heads_item(keyword, kind, peek_keyword(inp)?, true);
  }
  Ok(())
}

/// The location rule's look-ahead, at a location spelled `keyword`, a keyword a root restarts at:
/// whether the locations end in front of it, in this order.
///
/// 1. The keyword `K` taken, and the head of the definition it begins read by [`head_ahead`],
///    `B` the first token behind `K`. A head that is not clean answers no.
/// 2. Clause A: an operation's keyword at a mixed root with a `{` at `B` answers yes, since the
///    operation's selection set is the shorthand main reads there. Clause B: `extend` answers
///    yes, since [`head_ahead`] reads an extension clean only where its tail is its definition's.
/// 3. [`main_builds_nothing`]: where main's reading at `B` may build something, no. Where the
///    head ends at `B` the token behind it is read for the test, across any trivia. Where it ends
///    at a definition named `where`, that token, `T`, decides which reads it: where `T` heads no
///    path, main's clause reports there and the header is read from `T`; where `T` is a word the
///    header reads first, by [`opens_header`], the header decides alone; at any other path head
///    the header is whole in front of `T`, but for a union's, and main's clause, read by
///    [`where_fails_ahead`], decides.
/// 4. Where `K` is a type kind's, `directive`, `use` or `mod`, the header, [`header_ahead`],
///    answers; every other `K` answers yes.
pub(crate) fn competing_ahead<'inp, C: GraphqlxLosslessContext<'inp>>(
  inp: &mut GraphqlxLosslessInput<'inp, C>,
  keyword: Option<Keyword>,
  items: impl Items,
  reach: &mut Reach,
  ends: &mut bool,
) -> PResult<'inp, (), C> {
  take_ahead(inp, reach)?;
  let mut b = None;
  kind_ahead(inp, reach, &mut b)?;
  // Step 0: the end of input or a `:` behind the keyword heads nothing.
  let Some(b) = b.filter(|kind| *kind != Kind::Colon) else {
    return Ok(());
  };
  let spelled = peek_keyword(inp)?;
  // The head of an item stands there, by the one shape every recovery asks of it, its name by the
  // declaration's own rule; the location's own steps then read it whole, and main's reading of
  // the token behind decides a name spelled like a keyword below.
  if !heads_item(keyword, b, spelled, false) {
    return Ok(());
  }
  let mut past = false;
  let mut last = None;
  let mut clean = false;
  head_ahead(inp, keyword, reach, &mut past, &mut last, &mut clean)?;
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
    kind_ahead(inp, reach, &mut behind)?;
    if spelled == Some(Keyword::Where) {
      let word = if behind == Some(Kind::Identifier) {
        peek_keyword(inp)?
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
        return where_fails_ahead(inp, reach, ends);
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
    ) => header_ahead(inp, keyword, last, reach, ends),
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
pub(crate) fn where_fails_ahead<'inp, C: GraphqlxLosslessContext<'inp>>(
  inp: &mut GraphqlxLosslessInput<'inp, C>,
  reach: &mut Reach,
  fails: &mut bool,
) -> PResult<'inp, (), C> {
  let mut rooted = false;
  root_ahead(inp, reach, &mut rooted)?;
  if !rooted {
    *fails = true;
    return Ok(());
  }
  let mut head = None;
  loop {
    kind_ahead(inp, reach, &mut head)?;
    if head != Some(Kind::Identifier) {
      *fails = true;
      return Ok(());
    }
    take_ahead(inp, reach)?;
    kind_ahead(inp, reach, &mut head)?;
    if head != Some(Kind::PathSeparator) {
      break;
    }
    take_ahead(inp, reach)?;
  }
  match head {
    Some(Kind::Colon) => {
      take_ahead(inp, reach)?;
      kind_ahead(inp, reach, &mut head)?;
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
pub(crate) fn head_ahead<'inp, C: GraphqlxLosslessContext<'inp>>(
  inp: &mut GraphqlxLosslessInput<'inp, C>,
  keyword: Option<Keyword>,
  reach: &mut Reach,
  past: &mut bool,
  last: &mut Option<Kind>,
  clean: &mut bool,
) -> PResult<'inp, (), C> {
  let mut head = None;
  kind_ahead(inp, reach, &mut head)?;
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
        take_ahead(inp, reach)?;
        *clean = true;
      }
      Ok(())
    }
    Some(Keyword::Directive) => {
      *past = true;
      if head == Some(Kind::At) {
        take_ahead(inp, reach)?;
        name_crossed(inp, BareHeader, reach, clean)?;
      }
      Ok(())
    }
    Some(Keyword::Const) => {
      *past = true;
      if head == Some(Kind::Identifier) {
        take_ahead(inp, reach)?;
        kind_ahead(inp, reach, &mut head)?;
        if head == Some(Kind::Colon) {
          take_ahead(inp, reach)?;
          type_start_ahead(inp, BareHeader, reach, clean)?;
        }
      }
      Ok(())
    }
    Some(Keyword::Schema) => {
      *past = true;
      schema_head_ahead(inp, false, reach, clean)
    }
    Some(Keyword::Query | Keyword::Mutation | Keyword::Subscription) => {
      *past = true;
      if head == Some(Kind::Identifier) {
        take_ahead(inp, reach)?;
        kind_ahead(inp, reach, &mut head)?;
        if head == Some(Kind::LAngle) {
          let mut read = false;
          angle_head_ahead(inp, reach, &mut read)?;
          if !read {
            return Ok(());
          }
          kind_ahead(inp, reach, &mut head)?;
        }
      }
      if head == Some(Kind::LBrace) {
        *clean = fits(inp, 1);
      }
      Ok(())
    }
    Some(Keyword::Fragment) => {
      *past = true;
      fragment_head_ahead(inp, reach, clean)
    }
    Some(Keyword::Extend) => {
      *past = true;
      extension_head_ahead(inp, reach, clean)
    }
    Some(Keyword::Use) => match head {
      Some(Kind::Identifier | Kind::InlineString) => {
        take_ahead(inp, reach)?;
        *last = head;
        *clean = true;
        Ok(())
      }
      Some(Kind::Tilde | Kind::Caret | Kind::DotDot) => {
        *past = true;
        let mut rooted = false;
        root_ahead(inp, reach, &mut rooted)?;
        if !rooted {
          return Ok(());
        }
        kind_ahead(inp, reach, &mut head)?;
        *last = head;
        match head {
          Some(Kind::Identifier) => name_crossed(inp, BareHeader, reach, clean)?,
          Some(Kind::Asterisk) => {
            take_ahead(inp, reach)?;
            *clean = true;
          }
          Some(Kind::LBrace) => {
            *clean = fits(inp, 1);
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
pub(crate) fn angle_head_ahead<'inp, C: GraphqlxLosslessContext<'inp>>(
  inp: &mut GraphqlxLosslessInput<'inp, C>,
  reach: &mut Reach,
  read: &mut bool,
) -> PResult<'inp, (), C> {
  if !fits(inp, 1) {
    return Ok(());
  }
  take_ahead(inp, reach)?;
  let mut names = false;
  loop {
    let mut head = None;
    kind_ahead(inp, reach, &mut head)?;
    match head {
      Some(Kind::Identifier) => {
        let mut named = false;
        name_crossed(inp, BareHeader, reach, &mut named)?;
        if !named {
          return Ok(());
        }
        names = true;
      }
      Some(Kind::RAngle) => {
        take_ahead(inp, reach)?;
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
pub(crate) fn schema_head_ahead<'inp, C: GraphqlxLosslessContext<'inp>>(
  inp: &mut GraphqlxLosslessInput<'inp, C>,
  extension: bool,
  reach: &mut Reach,
  clean: &mut bool,
) -> PResult<'inp, (), C> {
  let mut directives = false;
  loop {
    let mut head = None;
    kind_ahead(inp, reach, &mut head)?;
    match head {
      Some(Kind::At) => {
        take_ahead(inp, reach)?;
        let mut rooted = false;
        root_ahead(inp, reach, &mut rooted)?;
        if !rooted {
          return Ok(());
        }
        let mut named = false;
        path_names_ahead(inp, BodyHeader, reach, &mut named)?;
        if !named {
          return Ok(());
        }
        directives = true;
      }
      Some(Kind::LBrace) => return mapping_ahead(inp, reach, clean),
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
pub(crate) fn mapping_ahead<'inp, C: GraphqlxLosslessContext<'inp>>(
  inp: &mut GraphqlxLosslessInput<'inp, C>,
  reach: &mut Reach,
  clean: &mut bool,
) -> PResult<'inp, (), C> {
  if !fits(inp, 1) {
    return Ok(());
  }
  take_ahead(inp, reach)?;
  let mut head = None;
  kind_ahead(inp, reach, &mut head)?;
  if head != Some(Kind::Identifier) || !is_operation_keyword(peek_keyword(inp)?) {
    return Ok(());
  }
  take_ahead(inp, reach)?;
  kind_ahead(inp, reach, &mut head)?;
  if head != Some(Kind::Colon) {
    return Ok(());
  }
  take_ahead(inp, reach)?;
  path_start_ahead(inp, BodyHeader, reach, clean)
}

/// A fragment's head ahead, behind its keyword: an angle list where one stands, its name, which
/// is not spelled `on`, an angle list where one stands, `on`, its type's path, and its selection
/// set's `{`, with room for its frame. A `<` behind the path, and an `@` or a `where` where the
/// `{` goes, are parts the head does not read.
pub(crate) fn fragment_head_ahead<'inp, C: GraphqlxLosslessContext<'inp>>(
  inp: &mut GraphqlxLosslessInput<'inp, C>,
  reach: &mut Reach,
  clean: &mut bool,
) -> PResult<'inp, (), C> {
  let mut head = None;
  kind_ahead(inp, reach, &mut head)?;
  let generic = head == Some(Kind::LAngle);
  if generic {
    let mut read = false;
    angle_head_ahead(inp, reach, &mut read)?;
    if !read {
      return Ok(());
    }
    kind_ahead(inp, reach, &mut head)?;
  }
  if head != Some(Kind::Identifier) || peek_keyword(inp)? == Some(Keyword::On) {
    return Ok(());
  }
  // The name is `B` itself unless an angle list stands in front of it.
  if generic {
    let mut named = false;
    name_crossed(inp, BareHeader, reach, &mut named)?;
    if !named {
      return Ok(());
    }
  } else {
    take_ahead(inp, reach)?;
  }
  kind_ahead(inp, reach, &mut head)?;
  if head == Some(Kind::LAngle) {
    let mut read = false;
    angle_head_ahead(inp, reach, &mut read)?;
    if !read {
      return Ok(());
    }
    kind_ahead(inp, reach, &mut head)?;
  }
  if head != Some(Kind::Identifier) || peek_keyword(inp)? != Some(Keyword::On) {
    return Ok(());
  }
  take_ahead(inp, reach)?;
  let mut rooted = false;
  root_ahead(inp, reach, &mut rooted)?;
  if !rooted {
    return Ok(());
  }
  let mut named = false;
  path_names_ahead(inp, BodyHeader, reach, &mut named)?;
  if !named {
    return Ok(());
  }
  kind_ahead(inp, reach, &mut head)?;
  if head == Some(Kind::LBrace) {
    *clean = fits(inp, 1);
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
pub(crate) fn extension_head_ahead<'inp, C: GraphqlxLosslessContext<'inp>>(
  inp: &mut GraphqlxLosslessInput<'inp, C>,
  reach: &mut Reach,
  clean: &mut bool,
) -> PResult<'inp, (), C> {
  let mut head = None;
  kind_ahead(inp, reach, &mut head)?;
  // A keyword is asked for only behind a `Some` that `kind_ahead` read within the reach.
  if head != Some(Kind::Identifier) {
    return Ok(());
  }
  let kind = peek_keyword(inp)?;
  if !is_extendable(kind) || matches!(kind, Some(Keyword::Scalar | Keyword::Directive)) {
    return Ok(());
  }
  take_ahead(inp, reach)?;
  if kind == Some(Keyword::Schema) {
    return schema_head_ahead(inp, true, reach, clean);
  }
  let mut named = false;
  name_crossed(inp, BodyHeader, reach, &mut named)?;
  if !named {
    return Ok(());
  }
  kind_ahead(inp, reach, &mut head)?;
  let word = if head == Some(Kind::Identifier) {
    peek_keyword(inp)?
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
      take_ahead(inp, reach)?;
      path_start_ahead(inp, BodyHeader, reach, clean)
    }
    Some(Kind::Identifier) if word == Some(Keyword::Implements) => {
      take_ahead(inp, reach)?;
      kind_ahead(inp, reach, &mut head)?;
      if head == Some(Kind::Ampersand) {
        take_ahead(inp, reach)?;
      }
      path_start_ahead(inp, BodyHeader, reach, clean)
    }
    Some(Kind::Identifier) if fields && word == Some(Keyword::Where) => {
      take_ahead(inp, reach)?;
      let mut rooted = false;
      root_ahead(inp, reach, &mut rooted)?;
      if !rooted {
        return Ok(());
      }
      let mut pathed = false;
      path_names_ahead(inp, BodyHeader, reach, &mut pathed)?;
      if !pathed {
        return Ok(());
      }
      kind_ahead(inp, reach, &mut head)?;
      if head != Some(Kind::Colon) {
        return Ok(());
      }
      take_ahead(inp, reach)?;
      path_start_ahead(inp, BodyHeader, reach, clean)
    }
    Some(Kind::Equal) if kind == Some(Keyword::Union) => {
      take_ahead(inp, reach)?;
      kind_ahead(inp, reach, &mut head)?;
      if head == Some(Kind::Pipe) {
        take_ahead(inp, reach)?;
      }
      type_start_ahead(inp, BodyHeader, reach, clean)
    }
    Some(Kind::LBrace) if body => {
      *clean = fits(inp, 1);
      Ok(())
    }
    _ => Ok(()),
  }
}

/// A path's start ahead, as a head reads it: a root, by [`root_ahead`], and one name crossed by
/// [`name_crossed`]. `read` says whether both are there and the name passes.
pub(crate) fn path_start_ahead<'inp, C: GraphqlxLosslessContext<'inp>>(
  inp: &mut GraphqlxLosslessInput<'inp, C>,
  owner: impl Header,
  reach: &mut Reach,
  read: &mut bool,
) -> PResult<'inp, (), C> {
  let mut rooted = false;
  root_ahead(inp, reach, &mut rooted)?;
  if !rooted {
    return Ok(());
  }
  name_crossed(inp, owner, reach, read)
}

/// The rest of the header of the definition `keyword` begins, ahead, behind its head, read by
/// that definition's production's steps. `clean` says whether every step is there, read with no
/// report and no `Err`, every name taken passing [`may_start`] through [`cross`], and every group
/// crossed to its closer in order and within [`fits`]: a definition's generics and a path's type
/// arguments by [`group_ahead`] and [`angle_crossed_ahead`], and every directive's arguments, and
/// a directive definition's own, with an object value's `{` admitted among what they hold. Each
/// is crossed with the owner marker its production hands its header's lists. `last` is the kind
/// of the last token a `use` item's head read.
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
pub(crate) fn header_ahead<'inp, C: GraphqlxLosslessContext<'inp>>(
  inp: &mut GraphqlxLosslessInput<'inp, C>,
  keyword: Option<Keyword>,
  last: Option<Kind>,
  reach: &mut Reach,
  clean: &mut bool,
) -> PResult<'inp, (), C> {
  let mut read = false;
  let mut head = None;
  match keyword {
    Some(Keyword::Scalar) => {
      header_prefix_ahead(inp, ScalarHeader, reach, &mut read)?;
      if !read {
        return Ok(());
      }
      optional_where_ahead(inp, ScalarHeader, reach, clean)
    }
    Some(Keyword::Type | Keyword::Interface | Keyword::Input) => {
      let mut generics = false;
      generics_ahead(inp, FieldsHeader, reach, &mut generics)?;
      if !generics {
        return Ok(());
      }
      kind_ahead(inp, reach, &mut head)?;
      if keyword == Some(Keyword::Type) && head == Some(Kind::Equal) {
        take_ahead(inp, reach)?;
        return type_start_ahead(inp, BareHeader, reach, clean);
      }
      header_rest_ahead(inp, FieldsHeader, reach, &mut read)?;
      if !read {
        return Ok(());
      }
      kind_ahead(inp, reach, &mut head)?;
      if head == Some(Kind::Identifier) && peek_keyword(inp)? == Some(Keyword::Where) {
        read = false;
        let mut stop = None;
        where_header_ahead(inp, FieldsHeader, reach, &mut read, &mut stop)?;
        // Behind a `where` the body must stand where the production's clause stops, which may be
        // a token that the reader has taken already.
        if !read || stop != Some(Kind::LBrace) {
          return Ok(());
        }
      }
      let first = if keyword == Some(Keyword::Input) {
        First::InputValue
      } else {
        First::Field
      };
      body_ahead_first(inp, first, reach, clean)
    }
    Some(Keyword::Enum) => {
      header_prefix_ahead(inp, BodyHeader, reach, &mut read)?;
      if !read {
        return Ok(());
      }
      body_ahead_first(inp, First::Unasked, reach, clean)
    }
    Some(Keyword::Union) => {
      header_prefix_ahead(inp, UnionHeader, reach, &mut read)?;
      if !read {
        return Ok(());
      }
      kind_ahead(inp, reach, &mut head)?;
      if head == Some(Kind::Equal) {
        take_ahead(inp, reach)?;
        read = false;
        separated_types_ahead(inp, UnionHeader, Kind::Pipe, reach, &mut read)?;
        if !read {
          return Ok(());
        }
        return optional_where_ahead(inp, UnionHeader, reach, clean);
      }
      *clean = head != Some(Kind::Identifier) || peek_keyword(inp)? != Some(Keyword::Where);
      Ok(())
    }
    Some(Keyword::Directive) => {
      kind_ahead(inp, reach, &mut head)?;
      if head == Some(Kind::LAngle) {
        angle_crossed_ahead(inp, DirectiveHeader, reach, &mut read)?;
        if !read {
          return Ok(());
        }
        read = false;
        kind_ahead(inp, reach, &mut head)?;
      }
      if head == Some(Kind::LParen) {
        group_ahead(
          inp,
          DirectiveHeader,
          Kind::RParen,
          true,
          true,
          reach,
          &mut read,
        )?;
        if !read {
          return Ok(());
        }
        read = false;
      }
      header_directives_ahead(inp, DirectiveHeader, reach, &mut read)?;
      if !read {
        return Ok(());
      }
      read = false;
      locations_ahead(inp, reach, &mut read)?;
      if !read {
        return Ok(());
      }
      optional_where_ahead(inp, DirectiveHeader, reach, clean)
    }
    Some(Keyword::Use) => use_header_ahead(inp, last, reach, clean),
    Some(Keyword::Mod) => mod_header_ahead(inp, reach, clean),
    _ => Ok(()),
  }
}

/// A module's header ahead, behind its name: its body's `{`, a must step, taken through
/// [`opener`] within [`fits`], since `document.rs`'s `mod_body` requests a frame there, and the
/// body's first item's must step: a `}`, a description's string, or a keyword a module's body
/// dispatches, by [`starts_mod_item`]. Anything else there the body reports as junk.
pub(crate) fn mod_header_ahead<'inp, C: GraphqlxLosslessContext<'inp>>(
  inp: &mut GraphqlxLosslessInput<'inp, C>,
  reach: &mut Reach,
  clean: &mut bool,
) -> PResult<'inp, (), C> {
  let mut head = None;
  kind_ahead(inp, reach, &mut head)?;
  if head != Some(Kind::LBrace) {
    return Ok(());
  }
  let mut crossing = Crossing::new();
  let mut refused = false;
  opener(inp, &mut crossing, Kind::RBrace, reach, &mut refused)?;
  if refused {
    return Ok(());
  }
  kind_ahead(inp, reach, &mut head)?;
  *clean = match head {
    Some(Kind::RBrace | Kind::InlineString | Kind::BlockString) => true,
    Some(Kind::Identifier) => starts_mod_item(peek_keyword(inp)?),
    _ => false,
  };
  Ok(())
}

/// A header's generics, interfaces and directives ahead: an angle list crossed by
/// [`angle_crossed_ahead`], `implements` and its interfaces, each a path read by [`path_ahead`]
/// with an `&` or none in front of the first and an `&` between each two, and the directives,
/// read by [`header_directives_ahead`], each where it stands. `read` says whether all of them
/// that stand are written, with nothing in them refused.
pub(crate) fn header_prefix_ahead<'inp, C: GraphqlxLosslessContext<'inp>>(
  inp: &mut GraphqlxLosslessInput<'inp, C>,
  owner: impl Header,
  reach: &mut Reach,
  read: &mut bool,
) -> PResult<'inp, (), C> {
  let mut generics = false;
  generics_ahead(inp, owner, reach, &mut generics)?;
  if !generics {
    return Ok(());
  }
  header_rest_ahead(inp, owner, reach, read)
}

/// A definition's generics ahead, where its `<` stands, crossed by [`angle_crossed_ahead`]:
/// `read` says whether they are all there, or none stands.
pub(crate) fn generics_ahead<'inp, C: GraphqlxLosslessContext<'inp>>(
  inp: &mut GraphqlxLosslessInput<'inp, C>,
  owner: impl Header,
  reach: &mut Reach,
  read: &mut bool,
) -> PResult<'inp, (), C> {
  let mut head = None;
  kind_ahead(inp, reach, &mut head)?;
  if head == Some(Kind::LAngle) {
    return angle_crossed_ahead(inp, owner, reach, read);
  }
  *read = true;
  Ok(())
}

/// A type's first step ahead, as `ty.rs`'s `type_ref` reads it: a list's `[`, with room for its
/// frame, or a path's start, by [`path_start_ahead`]. `read` says whether it is there.
pub(crate) fn type_start_ahead<'inp, C: GraphqlxLosslessContext<'inp>>(
  inp: &mut GraphqlxLosslessInput<'inp, C>,
  owner: impl Header,
  reach: &mut Reach,
  read: &mut bool,
) -> PResult<'inp, (), C> {
  let mut head = None;
  kind_ahead(inp, reach, &mut head)?;
  if head == Some(Kind::LBracket) {
    *read = fits(inp, 1);
    return Ok(());
  }
  path_start_ahead(inp, owner, reach, read)
}

/// A header's `implements` and its interfaces, and its directives, ahead, each where it stands,
/// behind the definition's generics: the rest of [`header_prefix_ahead`].
pub(crate) fn header_rest_ahead<'inp, C: GraphqlxLosslessContext<'inp>>(
  inp: &mut GraphqlxLosslessInput<'inp, C>,
  owner: impl Header,
  reach: &mut Reach,
  read: &mut bool,
) -> PResult<'inp, (), C> {
  let mut head = None;
  kind_ahead(inp, reach, &mut head)?;
  if head == Some(Kind::Identifier) && peek_keyword(inp)? == Some(Keyword::Implements) {
    take_ahead(inp, reach)?;
    let mut written = false;
    separated_paths_ahead(inp, owner, Kind::Ampersand, reach, &mut written)?;
    if !written {
      return Ok(());
    }
  }
  header_directives_ahead(inp, owner, reach, read)
}

/// An angle list on a header ahead, at its `<`: [`group_ahead`]'s crossing to its `>`, with no
/// object value admitted, which refuses an empty list as well, since the production reports
/// one. `written` says whether the list is all there, with something in it and nothing refused.
pub(crate) fn angle_crossed_ahead<'inp, C: GraphqlxLosslessContext<'inp>>(
  inp: &mut GraphqlxLosslessInput<'inp, C>,
  owner: impl Header,
  reach: &mut Reach,
  written: &mut bool,
) -> PResult<'inp, (), C> {
  let mut crossing = Crossing::new();
  let mut refused = false;
  opener(inp, &mut crossing, Kind::RAngle, reach, &mut refused)?;
  let mut empty = true;
  while !refused {
    let mut head = None;
    kind_ahead(inp, reach, &mut head)?;
    match head {
      None => return Ok(()),
      Some(Kind::RAngle) if crossing.depth() == 1 => {
        take_ahead(inp, reach)?;
        *written = !empty;
        return Ok(());
      }
      Some(_) => {
        empty = false;
        cross(inp, owner, &mut crossing, false, false, reach, &mut refused)?;
      }
    }
  }
  Ok(())
}

/// A header's directives ahead, each an `@`, a path read by [`path_ahead`], and where a `(`
/// follows the path, its arguments crossed by [`group_ahead`] with `owner`'s words asked and an
/// object value admitted, as long as an `@` follows. `read` says whether every one of them is
/// written, with nothing in them refused.
pub(crate) fn header_directives_ahead<'inp, C: GraphqlxLosslessContext<'inp>>(
  inp: &mut GraphqlxLosslessInput<'inp, C>,
  owner: impl Header,
  reach: &mut Reach,
  read: &mut bool,
) -> PResult<'inp, (), C> {
  loop {
    let mut head = None;
    kind_ahead(inp, reach, &mut head)?;
    if head != Some(Kind::At) {
      *read = true;
      return Ok(());
    }
    take_ahead(inp, reach)?;
    let mut written = false;
    path_ahead(inp, owner, reach, &mut written)?;
    if !written {
      return Ok(());
    }
    kind_ahead(inp, reach, &mut head)?;
    if head == Some(Kind::LParen) {
      written = false;
      group_ahead(inp, owner, Kind::RParen, true, true, reach, &mut written)?;
      if !written {
        return Ok(());
      }
    }
  }
}

/// A `separator` or none, then paths read by [`path_ahead`] with a `separator` between each two:
/// `implements &? R (& R)*` behind `implements`, and `= |? R (| R)*` behind the `=`. `read` says
/// whether every path stands there, with nothing in it refused.
pub(crate) fn separated_paths_ahead<'inp, C: GraphqlxLosslessContext<'inp>>(
  inp: &mut GraphqlxLosslessInput<'inp, C>,
  owner: impl Header,
  separator: Kind,
  reach: &mut Reach,
  read: &mut bool,
) -> PResult<'inp, (), C> {
  let mut head = None;
  kind_ahead(inp, reach, &mut head)?;
  if head == Some(separator) {
    take_ahead(inp, reach)?;
  }
  loop {
    kind_ahead(inp, reach, &mut head)?;
    if !is_path_head(head) {
      return Ok(());
    }
    let mut written = false;
    path_ahead(inp, owner, reach, &mut written)?;
    if !written {
      return Ok(());
    }
    kind_ahead(inp, reach, &mut head)?;
    if head != Some(separator) {
      *read = true;
      return Ok(());
    }
    take_ahead(inp, reach)?;
  }
}

/// [`separated_paths_ahead`] for a union's members, which are types: a `separator` or none, then
/// types read by [`type_ahead`] with a `separator` between each two. `read` says whether every
/// type stands there whole, with nothing in it refused.
pub(crate) fn separated_types_ahead<'inp, C: GraphqlxLosslessContext<'inp>>(
  inp: &mut GraphqlxLosslessInput<'inp, C>,
  owner: impl Header,
  separator: Kind,
  reach: &mut Reach,
  read: &mut bool,
) -> PResult<'inp, (), C> {
  let mut head = None;
  kind_ahead(inp, reach, &mut head)?;
  if head == Some(separator) {
    take_ahead(inp, reach)?;
  }
  loop {
    kind_ahead(inp, reach, &mut head)?;
    // A `::` begins a type the production refuses, so no head reads clean behind one.
    if !head.is_some_and(|kind| starts_type(kind) && kind != Kind::PathSeparator) {
      return Ok(());
    }
    let mut written = false;
    type_ahead(inp, owner, reach, &mut written)?;
    if !written {
      return Ok(());
    }
    kind_ahead(inp, reach, &mut head)?;
    if head != Some(separator) {
      *read = true;
      return Ok(());
    }
    take_ahead(inp, reach)?;
  }
}

/// A type ahead, as `ty.rs`'s `type_ref` reads a union's member: the `[` of each list it nests,
/// with room for the frame each takes, a path, by [`path_ahead`], and behind the path and behind
/// each list's `]` a `!` where one stands. `written` says whether the whole of it is, with
/// nothing in it refused.
pub(crate) fn type_ahead<'inp, C: GraphqlxLosslessContext<'inp>>(
  inp: &mut GraphqlxLosslessInput<'inp, C>,
  owner: impl Header,
  reach: &mut Reach,
  written: &mut bool,
) -> PResult<'inp, (), C> {
  let mut lists = 0_usize;
  let mut head = None;
  kind_ahead(inp, reach, &mut head)?;
  while head == Some(Kind::LBracket) {
    lists += 1;
    if !fits(inp, lists) {
      return Ok(());
    }
    take_ahead(inp, reach)?;
    kind_ahead(inp, reach, &mut head)?;
  }
  let mut path = false;
  path_ahead(inp, owner, reach, &mut path)?;
  if !path {
    return Ok(());
  }
  kind_ahead(inp, reach, &mut head)?;
  if head == Some(Kind::Bang) {
    take_ahead(inp, reach)?;
  }
  for _ in 0..lists {
    kind_ahead(inp, reach, &mut head)?;
    if head != Some(Kind::RBracket) {
      return Ok(());
    }
    take_ahead(inp, reach)?;
    kind_ahead(inp, reach, &mut head)?;
    if head == Some(Kind::Bang) {
      take_ahead(inp, reach)?;
    }
  }
  *written = true;
  Ok(())
}

/// A `where` clause ahead where one stands, read by [`where_header_ahead`]; where none stands,
/// the header ends clean there.
pub(crate) fn optional_where_ahead<'inp, C: GraphqlxLosslessContext<'inp>>(
  inp: &mut GraphqlxLosslessInput<'inp, C>,
  owner: impl Header,
  reach: &mut Reach,
  clean: &mut bool,
) -> PResult<'inp, (), C> {
  let mut head = None;
  kind_ahead(inp, reach, &mut head)?;
  if head == Some(Kind::Identifier) && peek_keyword(inp)? == Some(Keyword::Where) {
    // The clause ends the header, so where it stops does not matter here.
    let mut stop = None;
    return where_header_ahead(inp, owner, reach, clean, &mut stop);
  }
  *clean = true;
  Ok(())
}

/// A `where` clause on a header ahead, at its `where`, as `generic.rs`'s `where_clause` reads it:
/// the `where`, a path head behind it, and predicates, each a path, a `:`, and bounds with an `&`
/// between each two, every path read by [`path_ahead`]; another predicate wherever two tokens say one
/// follows, as they do for the production: a name with a `:`, a `::` or a `<` behind it, or a
/// root's sigil with a `::`. The first name of such a predicate is asked as [`cross`] asks one.
/// `read` says whether every step is there, with nothing in it refused.
///
/// `stop` is the kind of the token the production's clause stops in front of. Where the two tokens say
/// that no predicate follows, that is the first of them, a name or a sigil, which this reader has
/// taken to read the token behind it, so a caller that reads on behind the clause asks `stop`,
/// and not the token at hand.
pub(crate) fn where_header_ahead<'inp, C: GraphqlxLosslessContext<'inp>>(
  inp: &mut GraphqlxLosslessInput<'inp, C>,
  owner: impl Header,
  reach: &mut Reach,
  read: &mut bool,
  stop: &mut Option<Kind>,
) -> PResult<'inp, (), C> {
  take_ahead(inp, reach)?;
  let mut head = None;
  kind_ahead(inp, reach, &mut head)?;
  if !is_path_head(head) {
    return Ok(());
  }
  let mut written = false;
  path_ahead(inp, owner, reach, &mut written)?;
  loop {
    if !written {
      return Ok(());
    }
    kind_ahead(inp, reach, &mut head)?;
    if head != Some(Kind::Colon) {
      return Ok(());
    }
    take_ahead(inp, reach)?;
    loop {
      kind_ahead(inp, reach, &mut head)?;
      if !is_path_head(head) {
        return Ok(());
      }
      written = false;
      path_ahead(inp, owner, reach, &mut written)?;
      if !written {
        return Ok(());
      }
      kind_ahead(inp, reach, &mut head)?;
      if head != Some(Kind::Ampersand) {
        break;
      }
      take_ahead(inp, reach)?;
    }
    written = false;
    match head {
      Some(Kind::Identifier) => {
        let keyword = peek_keyword(inp)?;
        take_ahead(inp, reach)?;
        let mut behind = None;
        kind_ahead(inp, reach, &mut behind)?;
        if !matches!(
          behind,
          Some(Kind::Colon | Kind::PathSeparator | Kind::LAngle)
        ) {
          *stop = Some(Kind::Identifier);
          *read = true;
          return Ok(());
        }
        if may_start(keyword, behind) {
          return Ok(());
        }
        path_tail_ahead(inp, owner, reach, &mut written)?;
      }
      Some(sigil @ (Kind::Tilde | Kind::Caret | Kind::DotDot)) => {
        take_ahead(inp, reach)?;
        kind_ahead(inp, reach, &mut head)?;
        if head != Some(Kind::PathSeparator) {
          *stop = Some(sigil);
          *read = true;
          return Ok(());
        }
        take_ahead(inp, reach)?;
        // Behind a first `.. ::` the production reads only more of them before the name; a
        // `~ ::` or a `^ ::` is a first root alone.
        let mut rooted = true;
        if sigil == Kind::DotDot {
          rooted = false;
          parents_ahead(inp, reach, &mut rooted)?;
        }
        if !rooted {
          return Ok(());
        }
        let mut named = false;
        path_names_ahead(inp, owner, reach, &mut named)?;
        if !named {
          return Ok(());
        }
        type_arguments_ahead(inp, owner, reach, &mut written)?;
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
pub(crate) fn locations_ahead<'inp, C: GraphqlxLosslessContext<'inp>>(
  inp: &mut GraphqlxLosslessInput<'inp, C>,
  reach: &mut Reach,
  read: &mut bool,
) -> PResult<'inp, (), C> {
  let mut head = None;
  kind_ahead(inp, reach, &mut head)?;
  // A word is asked for only behind a name that `kind_ahead` read within the reach.
  if head != Some(Kind::Identifier) {
    return Ok(());
  }
  let mut word = peek_keyword(inp)?;
  if word == Some(Keyword::Repeatable) {
    take_ahead(inp, reach)?;
    kind_ahead(inp, reach, &mut head)?;
    if head != Some(Kind::Identifier) {
      return Ok(());
    }
    word = peek_keyword(inp)?;
  }
  if word != Some(Keyword::On) {
    return Ok(());
  }
  take_ahead(inp, reach)?;
  kind_ahead(inp, reach, &mut head)?;
  if head == Some(Kind::Pipe) {
    take_ahead(inp, reach)?;
  }
  loop {
    kind_ahead(inp, reach, &mut head)?;
    if head != Some(Kind::Identifier) || !peek_keyword(inp)?.is_some_and(is_directive_location) {
      return Ok(());
    }
    take_ahead(inp, reach)?;
    kind_ahead(inp, reach, &mut head)?;
    if head != Some(Kind::Pipe) {
      *read = true;
      return Ok(());
    }
    take_ahead(inp, reach)?;
  }
}

/// The rest of a `use` item's tree ahead, behind its head's last token, of kind `last`, as
/// `use_tree.rs` reads it: behind a name, `:: Name` as long as a name follows each `::`, each
/// crossed by [`name_crossed`], then a `::` into a `*` or a group's `{`, with room for its frame,
/// or `as` and a name crossed the same, or nothing; behind a `*`, no `as`; behind a group's `{`,
/// nothing, the group ending the header. An `as` behind a `*` is reported, so it is not clean.
pub(crate) fn use_header_ahead<'inp, C: GraphqlxLosslessContext<'inp>>(
  inp: &mut GraphqlxLosslessInput<'inp, C>,
  last: Option<Kind>,
  reach: &mut Reach,
  clean: &mut bool,
) -> PResult<'inp, (), C> {
  let mut head = None;
  kind_ahead(inp, reach, &mut head)?;
  match last {
    Some(Kind::Asterisk) => {
      *clean = head != Some(Kind::Identifier) || peek_keyword(inp)? != Some(Keyword::As);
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
        take_ahead(inp, reach)?;
        kind_ahead(inp, reach, &mut head)?;
        match head {
          Some(Kind::Identifier) => {
            let mut named = false;
            name_crossed(inp, BareHeader, reach, &mut named)?;
            if !named {
              return Ok(());
            }
            kind_ahead(inp, reach, &mut head)?;
          }
          Some(Kind::Asterisk) => {
            take_ahead(inp, reach)?;
            kind_ahead(inp, reach, &mut head)?;
            *clean = head != Some(Kind::Identifier) || peek_keyword(inp)? != Some(Keyword::As);
            return Ok(());
          }
          Some(Kind::LBrace) => {
            *clean = fits(inp, 1);
            return Ok(());
          }
          _ => return Ok(()),
        }
      }
      Some(Kind::Identifier) if peek_keyword(inp)? == Some(Keyword::As) => {
        take_ahead(inp, reach)?;
        return name_crossed(inp, BareHeader, reach, clean);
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
pub(crate) fn body_ahead_first<'inp, C: GraphqlxLosslessContext<'inp>>(
  inp: &mut GraphqlxLosslessInput<'inp, C>,
  first: First,
  reach: &mut Reach,
  clean: &mut bool,
) -> PResult<'inp, (), C> {
  let mut head = None;
  kind_ahead(inp, reach, &mut head)?;
  if head != Some(Kind::LBrace) {
    *clean = true;
    return Ok(());
  }
  if !fits(inp, 1) {
    return Ok(());
  }
  if first == First::Unasked {
    *clean = true;
    return Ok(());
  }
  take_ahead(inp, reach)?;
  kind_ahead(inp, reach, &mut head)?;
  let described = matches!(head, Some(Kind::InlineString | Kind::BlockString));
  if described {
    take_ahead(inp, reach)?;
    kind_ahead(inp, reach, &mut head)?;
  }
  if head != Some(Kind::Identifier) {
    *clean = !described;
    return Ok(());
  }
  take_ahead(inp, reach)?;
  kind_ahead(inp, reach, &mut head)?;
  *clean = head == Some(Kind::Colon) || (first == First::Field && head == Some(Kind::LParen));
  Ok(())
}

/// The owner's next directive ahead, at its `@`: each `@`, its path, read by [`path_ahead`],
/// and where a `(` follows the path, its arguments, read by [`group_ahead`] with the owner's
/// words asked, again while an `@` follows; and behind them what [`next_ahead`] finds. Where a
/// path or arguments are unwritten, or crossed into a refusal, nothing is found.
pub(crate) fn directives_ahead<'inp, C: GraphqlxLosslessContext<'inp>>(
  inp: &mut GraphqlxLosslessInput<'inp, C>,
  open_at: usize,
  owner: impl Header,
  reach: &mut Reach,
  found: &mut bool,
) -> PResult<'inp, (), C> {
  loop {
    let mut head = None;
    kind_ahead(inp, reach, &mut head)?;
    if head != Some(Kind::At) {
      break;
    }
    take_ahead(inp, reach)?;
    let mut written = false;
    path_ahead(inp, owner, reach, &mut written)?;
    if written {
      let mut next = None;
      kind_ahead(inp, reach, &mut next)?;
      if next == Some(Kind::LParen) {
        written = false;
        group_ahead(inp, owner, Kind::RParen, true, false, reach, &mut written)?;
      }
    }
    if !written {
      return Ok(());
    }
  }
  next_ahead(inp, open_at, owner, reach, found)
}

/// What may stand behind the owner's directives, ahead: what [`behind_ahead`] finds, or what the
/// owner reads next by its own test, a body behind a `{` where it reads one, with no end of
/// input behind that body as evidence, a union's members behind an `=` where it reads them, and
/// `where`, `repeatable` or `on` where it reads the word.
pub(crate) fn next_ahead<'inp, C: GraphqlxLosslessContext<'inp>>(
  inp: &mut GraphqlxLosslessInput<'inp, C>,
  open_at: usize,
  owner: impl Header,
  reach: &mut Reach,
  found: &mut bool,
) -> PResult<'inp, (), C> {
  let mut head = None;
  kind_ahead(inp, reach, &mut head)?;
  let word = head == Some(Kind::Identifier) && ends_at_word(owner, peek_keyword(inp)?);
  match head {
    Some(Kind::LBrace) if asks(owner, Kind::LBrace) => {
      body_ahead(inp, open_at, owner, false, reach, found)
    }
    Some(Kind::Equal) if asks(owner, Kind::Equal) => {
      members_ahead(inp, open_at, owner, reach, found)
    }
    Some(Kind::Identifier) if word => {
      take_ahead(inp, reach)?;
      word_ahead(inp, reach, found)
    }
    _ => behind_ahead(inp, open_at, true, reach, found),
  }
}

/// A union's members ahead, at its `=`: types, a list and a `!` among them, with a `|` or none in
/// front of the first and a `|` between each two, read by [`separated_types_ahead`]; and behind
/// them the union's default, whose `=` the union reads at its end, what [`behind_ahead`] finds,
/// or a `where` by its test where the owner reads one. Where a type is unwritten, or crossed into
/// a refusal, nothing is found.
pub(crate) fn members_ahead<'inp, C: GraphqlxLosslessContext<'inp>>(
  inp: &mut GraphqlxLosslessInput<'inp, C>,
  open_at: usize,
  owner: impl Header,
  reach: &mut Reach,
  found: &mut bool,
) -> PResult<'inp, (), C> {
  take_ahead(inp, reach)?;
  let mut read = false;
  separated_types_ahead(inp, owner, Kind::Pipe, reach, &mut read)?;
  if !read {
    return Ok(());
  }
  let mut tail = None;
  kind_ahead(inp, reach, &mut tail)?;
  if tail == Some(Kind::Equal) {
    *found = true;
    return Ok(());
  }
  if tail == Some(Kind::Identifier) && ends_at_word(owner, peek_keyword(inp)?) {
    take_ahead(inp, reach)?;
    return word_ahead(inp, reach, found);
  }
  behind_ahead(inp, open_at, true, reach, found)
}

/// The word its owner reads next, ahead, the word taken: [`word_goes_on`]'s test of the token
/// behind it, read across any trivia. The end of input behind the word is no evidence.
pub(crate) fn word_ahead<'inp, C: GraphqlxLosslessContext<'inp>>(
  inp: &mut GraphqlxLosslessInput<'inp, C>,
  reach: &mut Reach,
  found: &mut bool,
) -> PResult<'inp, (), C> {
  let mut behind = None;
  kind_ahead(inp, reach, &mut behind)?;
  if let Some(kind) = behind {
    *found = word_goes_on(kind, peek_keyword(inp)?);
  }
  Ok(())
}

/// A path ahead, as a directive's name and a union's member are written, which `ty.rs`'s
/// `type_path` reads: a root, by [`root_ahead`]; a name, and `:: Name` any number of times, by
/// [`path_names_ahead`]; and where a `<` follows, its type arguments, by
/// [`type_arguments_ahead`]. `written` says whether the whole of it is, with nothing in it
/// refused.
pub(crate) fn path_ahead<'inp, C: GraphqlxLosslessContext<'inp>>(
  inp: &mut GraphqlxLosslessInput<'inp, C>,
  owner: impl Header,
  reach: &mut Reach,
  written: &mut bool,
) -> PResult<'inp, (), C> {
  let mut rooted = false;
  root_ahead(inp, reach, &mut rooted)?;
  if !rooted {
    return Ok(());
  }
  let mut named = false;
  path_names_ahead(inp, owner, reach, &mut named)?;
  if !named {
    return Ok(());
  }
  type_arguments_ahead(inp, owner, reach, written)
}

/// A path's root ahead: `~ ::` or `^ ::` once, `.. ::` any number of times, or none. `read` says
/// whether every sigil has its `::`.
pub(crate) fn root_ahead<'inp, C: GraphqlxLosslessContext<'inp>>(
  inp: &mut GraphqlxLosslessInput<'inp, C>,
  reach: &mut Reach,
  read: &mut bool,
) -> PResult<'inp, (), C> {
  let mut head = None;
  kind_ahead(inp, reach, &mut head)?;
  match head {
    Some(Kind::Tilde | Kind::Caret) => {
      take_ahead(inp, reach)?;
      kind_ahead(inp, reach, &mut head)?;
      if head != Some(Kind::PathSeparator) {
        return Ok(());
      }
      take_ahead(inp, reach)?;
      *read = true;
      Ok(())
    }
    _ => parents_ahead(inp, reach, read),
  }
}

/// `.. ::` ahead any number of times, or none: a root of parents, as `ty.rs`'s `path_root` reads
/// it from its first `..`, and all it reads behind a first `.. ::`, where a `~ ::` or a `^ ::`
/// stands in no path. `read` says whether every `..` has its `::`.
pub(crate) fn parents_ahead<'inp, C: GraphqlxLosslessContext<'inp>>(
  inp: &mut GraphqlxLosslessInput<'inp, C>,
  reach: &mut Reach,
  read: &mut bool,
) -> PResult<'inp, (), C> {
  let mut head = None;
  kind_ahead(inp, reach, &mut head)?;
  while head == Some(Kind::DotDot) {
    take_ahead(inp, reach)?;
    kind_ahead(inp, reach, &mut head)?;
    if head != Some(Kind::PathSeparator) {
      return Ok(());
    }
    take_ahead(inp, reach)?;
    kind_ahead(inp, reach, &mut head)?;
  }
  *read = true;
  Ok(())
}

/// A path's names ahead, behind its root: a name, and `:: Name` any number of times, each name
/// crossed by [`cross`]. `read` says whether every name stands there and passes: a `::` with no
/// name behind it leaves it unread.
pub(crate) fn path_names_ahead<'inp, C: GraphqlxLosslessContext<'inp>>(
  inp: &mut GraphqlxLosslessInput<'inp, C>,
  owner: impl Header,
  reach: &mut Reach,
  read: &mut bool,
) -> PResult<'inp, (), C> {
  let mut crossing = Crossing::new();
  let mut refused = false;
  let mut head = None;
  loop {
    kind_ahead(inp, reach, &mut head)?;
    if head != Some(Kind::Identifier) {
      return Ok(());
    }
    cross(inp, owner, &mut crossing, false, false, reach, &mut refused)?;
    if refused {
      return Ok(());
    }
    kind_ahead(inp, reach, &mut head)?;
    if head != Some(Kind::PathSeparator) {
      *read = true;
      return Ok(());
    }
    take_ahead(inp, reach)?;
  }
}

/// A path's type arguments ahead, where a `<` follows its names, read by [`group_ahead`] to
/// their `>`; where none follows, nothing. `written` says whether they are all there, with
/// nothing in them refused, or that none stand there.
pub(crate) fn type_arguments_ahead<'inp, C: GraphqlxLosslessContext<'inp>>(
  inp: &mut GraphqlxLosslessInput<'inp, C>,
  owner: impl Header,
  reach: &mut Reach,
  written: &mut bool,
) -> PResult<'inp, (), C> {
  let mut head = None;
  kind_ahead(inp, reach, &mut head)?;
  if head == Some(Kind::LAngle) {
    return group_ahead(inp, owner, Kind::RAngle, false, false, reach, written);
  }
  *written = true;
  Ok(())
}

/// The rest of a path ahead, behind its first name, which its caller has taken: `:: Name` any
/// number of times, by [`path_names_ahead`], and its type arguments, by
/// [`type_arguments_ahead`]. `written` says whether the whole of it is, with nothing in it
/// refused.
pub(crate) fn path_tail_ahead<'inp, C: GraphqlxLosslessContext<'inp>>(
  inp: &mut GraphqlxLosslessInput<'inp, C>,
  owner: impl Header,
  reach: &mut Reach,
  written: &mut bool,
) -> PResult<'inp, (), C> {
  let mut head = None;
  kind_ahead(inp, reach, &mut head)?;
  if head == Some(Kind::PathSeparator) {
    take_ahead(inp, reach)?;
    let mut named = false;
    path_names_ahead(inp, owner, reach, &mut named)?;
    if !named {
      return Ok(());
    }
  }
  type_arguments_ahead(inp, owner, reach, written)
}

/// A name ahead, crossed by [`cross`]: `written` says whether one stands there and is not
/// refused.
pub(crate) fn name_crossed<'inp, C: GraphqlxLosslessContext<'inp>>(
  inp: &mut GraphqlxLosslessInput<'inp, C>,
  owner: impl Header,
  reach: &mut Reach,
  written: &mut bool,
) -> PResult<'inp, (), C> {
  let mut head = None;
  kind_ahead(inp, reach, &mut head)?;
  if head != Some(Kind::Identifier) {
    return Ok(());
  }
  let mut crossing = Crossing::new();
  let mut refused = false;
  cross(inp, owner, &mut crossing, false, false, reach, &mut refused)?;
  *written = !refused;
  Ok(())
}

#[cfg(test)]
mod tests;
