//! The GraphQL lossless parser suite: a `rowan` CST over the trivia-surfacing lexer.

use smear_lexer::graphql::{
  error::LexerErrors,
  lossless::{LosslessLexer, LosslessToken, LosslessTokenKind},
};
use tokora::{
  SimpleSpan, Source,
  error::{UnclosedBrace, UnclosedBracket, UnclosedParen},
  state::LimitExceeded,
  utils::{DowncastRef, Expected},
};

use crate::{
  graphql::{
    GraphQL,
    error::{Error as DialectError, ErrorData, Errors as DialectErrors, Expectation},
  },
  lossless::{
    LosslessContext,
    tk::{self, Context},
  },
};

pub use crate::graphql::kinds::GraphQLLang;

/// A GraphQL lossless syntax node.
pub type SyntaxNode = rowan_0_17::SyntaxNode<GraphQLLang>;
/// A GraphQL lossless syntax token.
pub type SyntaxToken = rowan_0_17::SyntaxToken<GraphQLLang>;
/// A node-or-token in the GraphQL lossless CST.
pub type SyntaxElement = rowan_0_17::SyntaxElement<GraphQLLang>;

/// The source slice emitted by [`GraphqlLosslessLexer`] for `Src`.
#[allow(type_alias_bounds)]
pub type GraphqlLosslessSlice<'inp, Src: Source<usize> + ?Sized> =
  <Src as Source<usize>>::Slice<'inp>;

/// The concrete lexer used by GraphQL lossless productions over `Src`.
///
/// `LosslessLexer` has the **slice** as its parameter, and not the source as `SyntacticLexer` has.
/// `LosslessLexer<'inp, Src>` is a type as well, and no lexer: the compiler says so far from here.
#[allow(type_alias_bounds)]
pub type GraphqlLosslessLexer<'inp, Src: Source<usize> + ?Sized> =
  LosslessLexer<'inp, GraphqlLosslessSlice<'inp, Src>>;

/// The concrete token emitted by [`GraphqlLosslessLexer`] for `Src`.
#[allow(type_alias_bounds)]
pub type GraphqlLosslessToken<'inp, Src: Source<usize> + ?Sized> =
  LosslessToken<GraphqlLosslessSlice<'inp, Src>>;

/// The error that a GraphQL lossless production in context `C` ends with.
#[allow(type_alias_bounds)]
pub type GraphqlLosslessError<'inp, C: Context<'inp>> = C::Error;

/// A GraphQL lossless parser input in context `C`.
#[allow(type_alias_bounds)]
pub type GraphqlLosslessInput<'inp, C: Context<'inp>> = tk::Input<'inp, C>;

/// What a GraphQL lossless production asks of the context it runs in, and all of it.
///
/// The lexer gives this dialect's tokens and counts its limits, and the error takes a pair that is not
/// ended. What every dialect's productions ask besides is [`LosslessContext`].
///
/// Every context that fits is one.
pub trait GraphqlLosslessContext<'inp>:
  LosslessContext<'inp>
  + Context<
    'inp,
    Lang = GraphQL,
    Lexer: tk::Lexer<
      'inp,
      Token: tokora::Token<'inp, Kind = LosslessTokenKind> + DowncastRef<Keyword>,
      State = LexerState,
    >,
    Error: From<UnclosedBracket<SimpleSpan, GraphQL>>
             + From<UnclosedBrace<SimpleSpan, GraphQL>>
             + From<UnclosedParen<SimpleSpan, GraphQL>>,
  >
{
}

impl<'inp, C> GraphqlLosslessContext<'inp> for C where
  C: LosslessContext<'inp>
    + Context<
      'inp,
      Lang = GraphQL,
      Lexer: tk::Lexer<
        'inp,
        Token: tokora::Token<'inp, Kind = LosslessTokenKind> + DowncastRef<Keyword>,
        State = LexerState,
      >,
      Error: From<UnclosedBracket<SimpleSpan, GraphQL>>
               + From<UnclosedBrace<SimpleSpan, GraphQL>>
               + From<UnclosedParen<SimpleSpan, GraphQL>>,
    >
{
}

// ---------------------------------------------------------------------------------------------
// The names by which the shared macros in `crate::lossless` reach this dialect: each dialect has the
// same ones beside its own spellings.
// ---------------------------------------------------------------------------------------------

/// This dialect's tokora grammar brand.
pub type Brand = GraphQL;

/// This dialect's lossless token-kind vocabulary.
pub type TokenKind = LosslessTokenKind;

/// This dialect's contextual-keyword projection — the door a production reads a keyword's
/// *spelling* through, since every one of them arrives as an ordinary identifier token.
pub type Keyword = smear_lexer::graphql::ContextualKeyword;

/// [`GraphqlLosslessLexer`], under the name the shared macros reach it by.
#[allow(type_alias_bounds)]
pub type Lexer<'inp, Src: Source<usize> + ?Sized> = GraphqlLosslessLexer<'inp, Src>;

/// The resource budget this dialect's lossless lex runs under, which is the lexer's state.
///
/// A production reads it: how many braces are open tells which one a `}` ends.
pub type LexerState = smear_lexer::limits::LosslessLimits;

/// [`GraphqlLosslessToken`], under the name the shared macros reach it by.
#[allow(type_alias_bounds)]
pub type Token<'inp, Src: Source<usize> + ?Sized> = GraphqlLosslessToken<'inp, Src>;

/// [`GraphqlLosslessInput`], under the name the shared macros reach it by.
#[allow(type_alias_bounds)]
pub type Input<'inp, C: Context<'inp>> = GraphqlLosslessInput<'inp, C>;

/// [`GraphqlLosslessError`], under the name the shared macros reach it by.
#[allow(type_alias_bounds)]
pub type Error<'inp, C: Context<'inp>> = GraphqlLosslessError<'inp, C>;

/// One error value a GraphQL lossless parse can record.
///
/// The dialect's own error, **re-keyed** to the lossless token kind and the lossless lexer's
/// state error. `GraphqlError` cannot serve: it pins `SyntacticTokenKind`, which has no image
/// for a trivia token, so a lossless "unexpected token" would have to invent a kind for the
/// comment or the newline it found.
pub type GraphqlLosslessErrorValue<S> =
  DialectError<S, LosslessTokenKind, char, Expectation, LimitExceeded>;

/// The error container the lossless driver pins for `Verbose`.
///
/// Productions never name this. Only [`runner::parse_document`] — the one place a concrete context is
/// chosen — has to say which container that is.
pub type GraphqlLosslessErrors<S> =
  DialectErrors<S, LosslessTokenKind, char, Expectation, LimitExceeded>;

crate::lossless::lossless_error_impls! {
  errors       = GraphqlLosslessErrors;
  value        = GraphqlLosslessErrorValue;
  token        = LosslessToken;
  kind         = LosslessTokenKind;
  lexer_errors = LexerErrors;
  error_data   = ErrorData;
  expectation  = expectation_of;
  unclosed     = {
    "[]" => unclosed_list,
    "()" => unclosed_parentheses,
    "{}" => unclosed_object,
  };
}

/// The lossless twin of `error.rs`'s `expectation_from_token_kind`.
///
/// `ErrorData::UnexpectedToken` has one expectation slot, so a multi-kind or absent expectation
/// falls back to `Unspecified` exactly as the syntactic mapping does. Every trivia kind falls back
/// too:
/// no production expects a comment or a newline — trivia is skipped into the tree by the atom
/// set, never demanded — so those arms are unreachable in practice rather than merely lossy.
fn expectation_of(expected: Option<Expected<'_, LosslessTokenKind>>) -> Expectation {
  match expected {
    Some(Expected::One(kind)) => match kind {
      LosslessTokenKind::Identifier => Expectation::Name,
      LosslessTokenKind::Int => Expectation::IntValue,
      LosslessTokenKind::Float => Expectation::FloatValue,
      LosslessTokenKind::InlineString => Expectation::InlineString,
      LosslessTokenKind::BlockString => Expectation::BlockString,
      LosslessTokenKind::Dollar => Expectation::Dollar,
      LosslessTokenKind::LParen => Expectation::LParen,
      LosslessTokenKind::RParen => Expectation::RParen,
      LosslessTokenKind::Spread => Expectation::Spread,
      LosslessTokenKind::Colon => Expectation::Colon,
      LosslessTokenKind::Equal => Expectation::Equal,
      LosslessTokenKind::At => Expectation::At,
      LosslessTokenKind::LBracket => Expectation::LBracket,
      LosslessTokenKind::RBracket => Expectation::RBracket,
      LosslessTokenKind::LBrace => Expectation::LBrace,
      LosslessTokenKind::RBrace => Expectation::RBrace,
      LosslessTokenKind::Pipe => Expectation::Pipe,
      LosslessTokenKind::Bang => Expectation::Bang,
      LosslessTokenKind::Ampersand => Expectation::Ampersand,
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
pub mod kind_map;
pub mod project;
pub mod recover;
pub mod runner;
pub mod selection;
pub mod trivia;
pub mod ty;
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

// Beside the roots, and named for the symmetry: `parse_document(src) -> Parse`,
// `project(&parse, src) -> Result<Document, _>`; `parse_executable_document(src) -> Parse`,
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
