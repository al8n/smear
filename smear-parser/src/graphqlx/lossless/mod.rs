//! The GraphQLx lossless parser suite: a `rowan` CST over the trivia-surfacing lexer.
//!
//! The second assembly over [`crate::lossless`]. Everything grammar-independent — the kind-space
//! contract, the trivia atoms, the `Parse` surface, the coverage shims, the typed-wrapper macro —
//! is the substrate's and is shared with GraphQL verbatim; what is here is the GraphQLx-specific
//! half: which lexer, which kind space, which error container, and which delimiter pairs.
//!
//! # The four places this dialect is genuinely different, not merely renamed
//!
//! - **A fourth balanced pair.** GraphQLx's `<>` is depth-counted by the lexer alongside `()`,
//!   `[]` and `{}` (`smear-lexer/src/graphqlx/syntactic/mod.rs:807-814`), so the `unclosed` list
//!   below has four entries and [`crate::graphqlx::error::Unclosed`] a fourth variant.
//! - **A wider image space.** Seventeen images GraphQL has no counterpart for — `<`, `>`, `::`,
//!   `~`, `..`, `^`, `=>`, `*`, `+`, `-`, `/`, `%`, `<<`, `>>`, a separating `,`, a character
//!   literal and a prefixed string — which is why [`crate::graphqlx::kinds::SyntaxKind`] cannot be
//!   GraphQL's space with a tail appended, and why [`kind_map`] is not GraphQL's mapper with arms
//!   added.
//! - **A different expectation vocabulary.** The two dialects' `Expectation` enums agree on their
//!   first nine variants and neither is a superset, so this module's private `expectation_of` is
//!   hand-written per dialect. It is the one member the design's measurement showed survives every
//!   shape of every shared-prefix scheme.
//! - **`#[non_exhaustive]` on the lexer's token and kind enums.** GraphQL's are not marked, so its
//!   [`kind_map`] can be exhaustive; GraphQLx's are, and `#[non_exhaustive]` binds across the
//!   *crate* boundary, so a match written here needs a wildcard arm no matter what. See
//!   [`kind_map`]'s own docs for what stands in for the compiler's exhaustiveness check.

use smear_lexer::graphqlx::{
  error::LexerErrors,
  lossless::{LosslessLexer, LosslessToken, LosslessTokenKind},
};
use tokora::{
  InputRef,
  // Aliased because this module also declares a `Lexer` **type alias** — the name the shared
  // macros in `crate::lossless` reach this dialect's lexer by — and a trait and a type alias share
  // one namespace.
  Lexer as TokoraLexer,
  SimpleSpan,
  Source,
  error::{
    NonAssociativeChain, PrattStackFull, RecursionLimitReached, UnexpectedEoLhs, UnexpectedEoRhs,
  },
  input::Descent,
  state::LimitExceeded,
  utils::Expected,
};

use crate::{
  combinator::old::ErrorOf,
  graphqlx::{
    GraphQLx,
    error::{Error as DialectError, ErrorData, Errors as DialectErrors, Expectation},
  },
  lossless::depth::FromNestingLimit,
};

pub use crate::graphqlx::kinds::GraphQLxLang;

/// A GraphQLx lossless syntax node.
pub type SyntaxNode = rowan_0_17::SyntaxNode<GraphQLxLang>;
/// A GraphQLx lossless syntax token.
pub type SyntaxToken = rowan_0_17::SyntaxToken<GraphQLxLang>;
/// A node-or-token in the GraphQLx lossless CST.
pub type SyntaxElement = rowan_0_17::SyntaxElement<GraphQLxLang>;

/// The source slice emitted by [`GraphqlxLosslessLexer`] for `Src`.
///
/// Declared before the lexer alias, not after it as in `syntactic/`, because the lexer alias is
/// written in terms of this one.
#[allow(type_alias_bounds)]
pub type GraphqlxLosslessSlice<'inp, Src: Source<usize> + ?Sized> =
  <Src as Source<usize>>::Slice<'inp>;

/// The concrete lexer used by GraphQLx lossless productions over `Src`.
///
/// **Note the argument.** `LosslessLexer<'a, S = &'a str>` in
/// `smear-lexer/src/graphqlx/lossless/mod.rs` is parameterised by the **slice** type, not by the
/// source type — unlike `SyntacticLexer`, which takes the source. Writing
/// `LosslessLexer<'inp, Src>` here compiles into a lexer over the wrong token and then fails far
/// away, at the first `Lexer<'inp>` obligation.
#[allow(type_alias_bounds)]
pub type GraphqlxLosslessLexer<'inp, Src: Source<usize> + ?Sized> =
  LosslessLexer<'inp, GraphqlxLosslessSlice<'inp, Src>>;

/// The concrete token emitted by [`GraphqlxLosslessLexer`] for `Src`.
#[allow(type_alias_bounds)]
pub type GraphqlxLosslessToken<'inp, Src: Source<usize> + ?Sized> =
  LosslessToken<GraphqlxLosslessSlice<'inp, Src>>;

/// The parser error emitted by a GraphQLx lossless production.
#[allow(type_alias_bounds)]
pub type GraphqlxLosslessError<'inp, Src: Source<usize> + ?Sized, Ctx>
where
  GraphqlxLosslessLexer<'inp, Src>: TokoraLexer<'inp>,
  Ctx: tokora::ParseContext<'inp, GraphqlxLosslessLexer<'inp, Src>, GraphQLx>,
= ErrorOf<'inp, GraphqlxLosslessLexer<'inp, Src>, Ctx, GraphQLx>;

/// A mutable GraphQLx lossless parser input over `Src` and parser context `Ctx`.
#[allow(type_alias_bounds)]
pub type GraphqlxLosslessInput<'inp, 'input, Src: Source<usize> + ?Sized, Ctx>
where
  GraphqlxLosslessLexer<'inp, Src>: TokoraLexer<'inp>,
  Ctx: tokora::ParseContext<'inp, GraphqlxLosslessLexer<'inp, Src>, GraphQLx>,
= InputRef<'inp, 'input, GraphqlxLosslessLexer<'inp, Src>, Ctx, GraphQLx>;

// ---------------------------------------------------------------------------------------------
// The eight names the shared macros in `crate::lossless` reach this dialect by.
//
// Aliases, not renames, exactly as GraphQL's are: the `GraphqlxLossless*` spellings stay, because
// they are what every signature in this suite reads. What these buy is that
// `lossless_production!` and `lossless_drivers!` — written once, over `Input`, `Error`, `Token`,
// `Lexer`, `LexerState`, `Brand`, `TokenKind` and `Keyword` — apply here with nothing but a
// `dialect =` header.
//
// The macros take **two fixed idents** (`graphqlx::lossless`), not a `$dialect:path`. That is not
// a style choice: a `:path` fragment is an opaque AST node, so `$dialect::Input<…>` parses as an
// associated item, and a `$($d:ident)::+` run cannot nest inside the repetition that walks the
// productions. The consequence is the one this module satisfies by existing: a dialect lives at
// exactly `crate::<a>::<b>`.
// ---------------------------------------------------------------------------------------------

/// This dialect's tokora grammar brand.
pub type Brand = GraphQLx;

/// This dialect's lossless token-kind vocabulary.
pub type TokenKind = LosslessTokenKind;

/// This dialect's contextual-keyword projection — the door a production reads a keyword's
/// *spelling* through, since every one of them arrives as an ordinary identifier token.
///
/// GraphQLx has forty-six of them against GraphQL's thirty-nine: `use`, `mod`, `as`, `where`,
/// `set`, `map` and `const` are keywords here and ordinary names there.
pub type Keyword = smear_lexer::graphqlx::ContextualKeyword;

/// [`GraphqlxLosslessLexer`], under the name the shared macros reach it by.
#[allow(type_alias_bounds)]
pub type Lexer<'inp, Src: Source<usize> + ?Sized> = GraphqlxLosslessLexer<'inp, Src>;

/// The state this dialect's lossless lex runs under, which holds its resource budget — the Logos
/// `Extras`, and the [`Lexer::State`](tokora::Lexer::State) the shared production bundle pins.
///
/// Pinned rather than left as a projection because a production has to *read* it: the nesting
/// ceiling a parse was configured with lives here, and this module's `descend` hands it to the
/// parser-frame budget. Over a generic `Src` the projection has nothing to normalize against
/// without the equality, exactly as the token's `Kind` does not.
pub type LexerState = smear_lexer::graphqlx::lossless::LosslessState;

/// [`GraphqlxLosslessToken`], under the name the shared macros reach it by.
#[allow(type_alias_bounds)]
pub type Token<'inp, Src: Source<usize> + ?Sized> = GraphqlxLosslessToken<'inp, Src>;

/// [`GraphqlxLosslessInput`], under the name the shared macros reach it by.
#[allow(type_alias_bounds)]
pub type Input<'inp, 'input, Src: Source<usize> + ?Sized, Ctx> =
  GraphqlxLosslessInput<'inp, 'input, Src, Ctx>;

/// [`GraphqlxLosslessError`], under the name the shared macros reach it by.
#[allow(type_alias_bounds)]
pub type Error<'inp, Src: Source<usize> + ?Sized, Ctx> = GraphqlxLosslessError<'inp, Src, Ctx>;

/// Enters one level of parser recursion under the budget the door installed.
///
/// A pass-through to [`crate::lossless::depth::descend`], which is where the reasoning lives, and
/// it is deliberately still a per-dialect function after losing its body. It used to read
/// `inp.state().max_nesting_depth()` and hand the number down, because the substrate may not name
/// `smear-lexer`; the ceiling now arrives as the parse's own
/// [`RecursionLimiter`](tokora::state::RecursionLimiter), installed once at the
/// door, so there is no number left to read on this side of the line. What the wrapper still buys
/// is that every production writes one call against this dialect's concrete input, error and
/// brand, so a bound that stops holding is reported here rather than at twenty-eight call sites.
///
/// **Bind the guard for the whole frame** — `let mut frame = descend(inp)?; let inp = &mut *frame;`
/// — because dropping it early releases the level before the recursion it was taken for, which
/// type-checks and silently reinstates the unbounded descent.
///
/// **Take the level once the opener is known to be there.** At the wall a frame taken for a
/// bracket that is not there is refused as the nesting limit, which ends the document, where the
/// syntactic layer reports the missing bracket as an unexpected token. A production whose caller
/// has not peeked its opener asks for it first, as `selection_set` and `collection_body` do.
#[inline]
pub(crate) fn descend<'r, 'inp, 'input, Src, Ctx>(
  inp: &'r mut GraphqlxLosslessInput<'inp, 'input, Src, Ctx>,
) -> Result<
  Descent<'r, 'inp, 'input, GraphqlxLosslessLexer<'inp, Src>, Ctx, GraphQLx>,
  GraphqlxLosslessError<'inp, Src, Ctx>,
>
where
  Src: Source<usize> + ?Sized,
  GraphqlxLosslessToken<'inp, Src>: tokora::Token<'inp, Kind = TokenKind>
    + tokora::lexer::FromLogos<'inp>
    + Clone
    + tokora::utils::DowncastRef<Keyword>,
  GraphqlxLosslessLexer<'inp, Src>: TokoraLexer<
      'inp,
      Token = GraphqlxLosslessToken<'inp, Src>,
      Span = SimpleSpan,
      Offset = usize,
      State = LexerState,
    >,
  Ctx: tokora::ParseContext<'inp, GraphqlxLosslessLexer<'inp, Src>, GraphQLx>,
  GraphqlxLosslessError<'inp, Src, Ctx>:
    From<RecursionLimitReached<usize, GraphQLx>> + FromNestingLimit,
{
  crate::lossless::depth::descend(inp)
}

/// One error value a GraphQLx lossless parse can record.
///
/// The dialect's own error, **re-keyed** to the lossless token kind and the lossless lexer's
/// state error. [`GraphqlxError`](crate::graphqlx::error::GraphqlxError) cannot serve: it pins
/// `SyntacticTokenKind`, which has no image for a trivia token, so a lossless "unexpected token"
/// would have to invent a kind for the comment or the newline it found.
pub type GraphqlxLosslessErrorValue<S> =
  DialectError<S, LosslessTokenKind, char, Expectation, LimitExceeded>;

/// The error container the lossless driver pins for `Verbose`.
///
/// Productions never name this: they name [`GraphqlxLosslessError`], which projects the error out
/// of the parse context, and constrain it with `From<…>` bounds. Only
/// [`runner::parse_document`] — the one place a concrete context is chosen — has to say which
/// container that is.
pub type GraphqlxLosslessErrors<S> =
  DialectErrors<S, LosslessTokenKind, char, Expectation, LimitExceeded>;

crate::lossless::lossless_error_impls! {
  errors       = GraphqlxLosslessErrors;
  value        = GraphqlxLosslessErrorValue;
  token        = LosslessToken;
  kind         = LosslessTokenKind;
  lexer_errors = LexerErrors;
  error_data   = ErrorData;
  expectation  = expectation_of;
  // **Four pairs, and the fourth is not decoration.** GraphQLx's lexer depth-counts `<` and `>`
  // alongside the other three (`increase_recursion!`/`decrease_recursion!`,
  // `smear-lexer/src/graphqlx/syntactic/mod.rs:807-814`), so `<…>` is a genuinely balanced pair
  // and an unterminated one has a real report to make. `unclosed_angle` already existed on the
  // dialect error (`graphqlx/error/mod.rs:473`), so the fourth pair costs nothing here and does
  // not fall through to the catch-all's `ErrorData::Other("unclosed delimiter")`.
  unclosed     = {
    "[]" => unclosed_list,
    "()" => unclosed_parentheses,
    "{}" => unclosed_object,
    "<>" => unclosed_angle,
  };
}

/// A dialect error container that can name a path refused for the `::` it starts with: the
/// syntactic layer's `leading-path-separator`, which tokora has no error type for.
///
/// A trait rather than a `From` bound, for [`FromNestingLimit`]'s reason, and so that the
/// `lossless_production!` bundle carries it with no lifetime or source of its own beside the
/// expression driver's refusals.
pub(crate) trait FromLeadingSeparator {
  /// The `::` at `span` starts a path, where a path's root is written in front of its first `::`.
  fn leading_separator(span: SimpleSpan) -> Self;
}

impl<S> FromLeadingSeparator for GraphqlxLosslessErrors<S> {
  #[inline]
  fn leading_separator(span: SimpleSpan) -> Self {
    GraphqlxLosslessErrorValue::leading_path_separator(span).into()
  }
}

// THE FOUR REFUSALS OF TOKORA'S FLAT EXPRESSION DRIVER, written here rather than in
// `lossless_error_impls!` because this dialect alone reads an expression, and GraphQL's container
// converts none of them. As in the syntactic container, whose conversions carry why, no parse
// raises one: a missing operand routes on its terminal mark as the end of input does, a repeated
// non-associative operator is a token refusal, and a full stack is terminal.
impl<S, Lang: ?Sized> From<UnexpectedEoLhs<usize, Lang>> for GraphqlxLosslessErrors<S> {
  #[inline]
  fn from(err: UnexpectedEoLhs<usize, Lang>) -> Self {
    missing_operand(err.offset(), err.is_terminal())
  }
}

impl<S, Lang: ?Sized> From<UnexpectedEoRhs<usize, Lang>> for GraphqlxLosslessErrors<S> {
  #[inline]
  fn from(err: UnexpectedEoRhs<usize, Lang>) -> Self {
    missing_operand(err.offset(), err.is_terminal())
  }
}

impl<S, Lang: ?Sized> From<NonAssociativeChain<usize, Lang>> for GraphqlxLosslessErrors<S> {
  #[inline]
  fn from(err: NonAssociativeChain<usize, Lang>) -> Self {
    let offset = err.offset();
    GraphqlxLosslessErrorValue::maybe_unexpected_token(
      None,
      Expectation::Unspecified,
      SimpleSpan::new(offset, offset),
    )
    .into()
  }
}

impl<S, Lang: ?Sized> From<PrattStackFull<usize, Lang>> for GraphqlxLosslessErrors<S> {
  #[inline]
  fn from(err: PrattStackFull<usize, Lang>) -> Self {
    let offset = err.offset();
    GraphqlxLosslessErrorValue::terminal_end_of_input(SimpleSpan::new(offset, offset)).into()
  }
}

/// An operand the expression driver found missing at `offset`: the end of input that stands in
/// for a scanner's stop where `terminal` holds, and otherwise a refusal against a constant value.
#[inline]
fn missing_operand<S>(offset: usize, terminal: bool) -> GraphqlxLosslessErrors<S> {
  let span = SimpleSpan::new(offset, offset);
  if terminal {
    GraphqlxLosslessErrorValue::terminal_end_of_input(span).into()
  } else {
    GraphqlxLosslessErrorValue::maybe_unexpected_token(None, Expectation::ConstInputValue, span)
      .into()
  }
}

/// The lossless twin of `error.rs`'s `expectation_from_token_kind`.
///
/// `ErrorData::UnexpectedToken` has one expectation slot, so a multi-kind or absent expectation
/// falls back to `Unspecified` exactly as the syntactic mapping does. Every trivia kind falls back
/// too:
/// no production expects a comment or a newline — trivia is skipped into the tree by the atom
/// set, never demanded — so those arms are unreachable in practice rather than merely lossy.
///
/// # This is GraphQLx's table, not GraphQL's with rows added
///
/// Two rows differ from the GraphQL twin in a way that looks like a bug and is not.
/// [`Int`](LosslessTokenKind::Int) and [`Float`](LosslessTokenKind::Float) map to
/// [`Expectation::InputValue`], not to `IntValue`/`FloatValue`, because that is what GraphQLx's
/// own `expectation_from_token_kind` (`graphqlx/error/mod.rs:768-769`) does — and the two
/// GraphQLx layers agreeing matters more than the two dialects agreeing, since it is the
/// *syntactic* suite this one is compared against. `IntValue` and `FloatValue` exist in the enum
/// and are reached from productions that name a value shape directly.
///
/// The ten rows GraphQL has no counterpart for — `<`, `>`, `*`, `+`, `-`, `::`, `~`, `..`, `^`,
/// `=>` — are ten of the seventeen images that widened the kind space. No production expects the
/// other seven, `/`, `%`, `<<`, `>>`, a separating `,`, a character literal and a prefixed string,
/// so they have no row.
///
/// A report through a head set answers [`Expectation::Unspecified`], whatever the set, but for nine
/// sets read by their contents: inside a `const { … }` block, what may follow an operand, which
/// answers [`Expectation::OperatorOrSeparator`]; the two tokens a block opens with, offered where a
/// schema position's value would be an expression, which answers [`Expectation::ConstBlock`]; the
/// `:`, the `=>` and the `{` a block's field, map entry and collection read rather than expect,
/// which answer [`Expectation::Colon`], [`Expectation::FatArrow`] and [`Expectation::LBrace`] as a
/// declined `expect` of each does; the block offered around a typed object at an item's end, which
/// answers [`Expectation::BlockAtItemEnd`]; the next item, offered where an object or an input
/// object writes a default, which answers [`Expectation::DerivedDefault`]; and a constant's `:`
/// behind its name, and its `=`, which answer [`Expectation::ConstantColon`] and
/// [`Expectation::Equal`]. Each is what the syntactic layer's refusal there says.
fn expectation_of(expected: Option<Expected<'_, LosslessTokenKind>>) -> Expectation {
  match expected {
    Some(Expected::OneOf(set)) if set.as_slice() == recover::OPERATOR_OR_SEPARATOR_HEADS => {
      Expectation::OperatorOrSeparator
    }
    Some(Expected::OneOf(set)) if set.as_slice() == recover::CONST_BLOCK_HEADS => {
      Expectation::ConstBlock
    }
    Some(Expected::OneOf(set)) if set.as_slice() == recover::COLON_HEADS => Expectation::Colon,
    Some(Expected::OneOf(set)) if set.as_slice() == recover::FAT_ARROW_HEADS => {
      Expectation::FatArrow
    }
    Some(Expected::OneOf(set)) if set.as_slice() == recover::COLLECTION_BODY_HEADS => {
      Expectation::LBrace
    }
    Some(Expected::OneOf(set)) if set.as_slice() == recover::ITEM_END_BLOCK_HEADS => {
      Expectation::BlockAtItemEnd
    }
    Some(Expected::OneOf(set)) if set.as_slice() == recover::DERIVED_DEFAULT_HEADS => {
      Expectation::DerivedDefault
    }
    Some(Expected::OneOf(set)) if set.as_slice() == recover::CONSTANT_COLON_HEADS => {
      Expectation::ConstantColon
    }
    Some(Expected::OneOf(set)) if set.as_slice() == recover::EQUAL_HEADS => Expectation::Equal,
    Some(Expected::One(kind)) => match kind {
      LosslessTokenKind::Identifier => Expectation::Name,
      LosslessTokenKind::Int => Expectation::InputValue,
      LosslessTokenKind::Float => Expectation::InputValue,
      LosslessTokenKind::InlineString => Expectation::InlineString,
      LosslessTokenKind::BlockString => Expectation::BlockString,
      LosslessTokenKind::Dollar => Expectation::Dollar,
      LosslessTokenKind::FatArrow => Expectation::FatArrow,
      LosslessTokenKind::LAngle => Expectation::LAngle,
      LosslessTokenKind::RAngle => Expectation::RAngle,
      LosslessTokenKind::LParen => Expectation::LParen,
      LosslessTokenKind::RParen => Expectation::RParen,
      LosslessTokenKind::Spread => Expectation::Spread,
      LosslessTokenKind::Colon => Expectation::Colon,
      LosslessTokenKind::Equal => Expectation::Equal,
      LosslessTokenKind::Asterisk => Expectation::Asterisk,
      LosslessTokenKind::At => Expectation::At,
      LosslessTokenKind::LBracket => Expectation::LBracket,
      LosslessTokenKind::RBracket => Expectation::RBracket,
      LosslessTokenKind::LBrace => Expectation::LBrace,
      LosslessTokenKind::RBrace => Expectation::RBrace,
      LosslessTokenKind::Pipe => Expectation::Pipe,
      LosslessTokenKind::Bang => Expectation::Bang,
      LosslessTokenKind::Ampersand => Expectation::Ampersand,
      LosslessTokenKind::Plus => Expectation::Plus,
      LosslessTokenKind::Minus => Expectation::Minus,
      LosslessTokenKind::PathSeparator => Expectation::PathSeparator,
      LosslessTokenKind::Tilde => Expectation::Tilde,
      LosslessTokenKind::DotDot => Expectation::DotDot,
      LosslessTokenKind::Caret => Expectation::Caret,
      _ => Expectation::Unspecified,
    },
    _ => Expectation::Unspecified,
  }
}

pub mod ast;
pub mod coverage;
pub mod definition;
pub mod directive;
pub mod document;
pub mod executable;
pub mod extension;
pub mod generic;
pub mod kind_map;
pub mod project;
pub mod recover;
pub mod runner;
pub mod selection;
pub mod trivia;
pub mod ty;
pub mod use_tree;
pub mod value;

#[cfg(test)]
mod tests;

// The three document roots this suite parses, all at the same module level: the mixed one
// (`parse_document`), the SDL-only one and the executable-only one. A consumer picks a root here,
// once, rather than parsing the mixed form and filtering the tree.
//
// TWO FAMILIES PER ROOT, and the shapes differ. The `parse_*` doors are `fn(&str) -> Parse`; the
// `parse_*_from` siblings beside them take any `crate::lossless::LosslessSource` and answer
// `Result<Parse, Refused>`, because a source that is not `&str` can fail the two requirements a
// green tree has of one — valid UTF-8, and a length it can address.
pub use runner::{
  Parse, parse_document, parse_document_from, parse_document_from_with_limits,
  parse_document_with_limits, parse_executable_document, parse_executable_document_from,
  parse_executable_document_from_with_limits, parse_executable_document_with_limits,
  parse_type_system_document, parse_type_system_document_from,
  parse_type_system_document_from_with_limits, parse_type_system_document_with_limits, profile,
};

// Beside the roots, and named for the symmetry the substrate's header states:
// `parse_document(src) -> Parse`, `project(&parse, src) -> Result<Document, _>`;
// `parse_executable_document(src) -> Parse`,
// `project_executable_document(&parse, src) -> Result<ExecutableDocument, _>`; and the same pair
// again at the SDL root. Every root has a projection, and each single-half root has a recovering
// one beside it. `Recovery` is the substrate's — it says how much of a tree the recovering door
// could see and nothing about a dialect — so it is re-exported here rather than copied.
pub use crate::lossless::project::{Recovery, Unverified};
pub use project::{
  ProjectError, ProjectErrorKind, Verified, project, project_executable_document,
  project_executable_document_recovered, project_executable_document_verified,
  project_type_system_document, project_type_system_document_recovered,
  project_type_system_document_verified, verify_parse,
};
