#![cfg(any(feature = "graphql", feature = "graphqlx"))]

use smear_lexer::{
  tk::{Context, FatalContext, Halt, Input, Lexer, PResult, parse::parse},
  tokora::error::{Unclosed, UnexpectedEot, UnexpectedToken},
};

#[cfg(feature = "graphql")]
use smear_lexer::graphql::syntactic::SyntacticLexer;

#[cfg(feature = "graphqlx")]
use smear_lexer::graphqlx::syntactic::SyntacticLexer as GxLexer;

/// An error that keeps nothing: all that the atoms and the lists can meet, a stop, and the lexer
/// errors of either dialect are the same to it. So an atom is instantiated here with no dialect's
/// own error, which the parser defines in a later layer.
#[derive(Debug)]
struct TestError;

impl<'a, T, Kind: Clone, S, Lang: ?Sized> From<UnexpectedToken<'a, T, Kind, S, Lang>>
  for TestError
{
  fn from(_: UnexpectedToken<'a, T, Kind, S, Lang>) -> Self {
    Self
  }
}

impl<O, Lang: ?Sized, Set: Clone + 'static> From<UnexpectedEot<O, Lang, Set>> for TestError {
  fn from(_: UnexpectedEot<O, Lang, Set>) -> Self {
    Self
  }
}

impl<D, S, Lang: ?Sized> From<Unclosed<D, S, Lang>> for TestError {
  fn from(_: Unclosed<D, S, Lang>) -> Self {
    Self
  }
}

impl<O> From<Halt<O>> for TestError {
  fn from(_: Halt<O>) -> Self {
    Self
  }
}

#[cfg(feature = "graphql")]
impl<Char, StateError> From<smear_lexer::graphql::error::LexerErrors<Char, StateError>>
  for TestError
{
  fn from(_: smear_lexer::graphql::error::LexerErrors<Char, StateError>) -> Self {
    Self
  }
}

#[cfg(feature = "graphqlx")]
impl<Char, StateError> From<smear_lexer::graphqlx::error::LexerErrors<Char, StateError>>
  for TestError
{
  fn from(_: smear_lexer::graphqlx::error::LexerErrors<Char, StateError>) -> Self {
    Self
  }
}

type Cx<'inp, L> = FatalContext<'inp, L, TestError>;

fn assert_ctx<'inp, L: Lexer<'inp>>()
where
  Cx<'inp, L>: Context<'inp>,
{
}

#[test]
fn a_context_holds_for_both_dialects_and_sources() {
  #[cfg(feature = "graphql")]
  {
    assert_ctx::<SyntacticLexer<'_, str>>();
    assert_ctx::<SyntacticLexer<'_, [u8]>>();
  }
  #[cfg(feature = "graphqlx")]
  {
    assert_ctx::<GxLexer<'_, str>>();
    assert_ctx::<GxLexer<'_, [u8]>>();
  }
}

/// Is there a token in `source`?
fn begins<'inp, L>(source: &'inp L::Source) -> PResult<'inp, bool, Cx<'inp, L>>
where
  L: Lexer<'inp, State: Default>,
  Cx<'inp, L>: Context<'inp, Lexer = L, Error = TestError>,
  <Cx<'inp, L> as Context<'inp>>::Emitter: Default,
{
  parse::<Cx<'inp, L>, _>(
    |inp: &mut Input<'inp, Cx<'inp, L>>| inp.next().map(|token| token.is_some()),
    source,
  )
}

#[cfg(feature = "graphql")]
#[test]
fn trivial_parse_drives_over_str_and_slice() {
  assert!(matches!(
    begins::<SyntacticLexer<'_, str>>("query"),
    Ok(true)
  ));
  assert!(matches!(
    begins::<SyntacticLexer<'_, [u8]>>(b"query"),
    Ok(true)
  ));
}

#[cfg(feature = "graphqlx")]
#[test]
fn trivial_parse_drives_over_str_and_slice_graphqlx() {
  assert!(matches!(begins::<GxLexer<'_, str>>("query"), Ok(true)));
  assert!(matches!(begins::<GxLexer<'_, [u8]>>(b"query"), Ok(true)));
}

/// What a list between two marks gives, and what it tells of them.
#[cfg(feature = "graphql")]
mod enclosed {
  use std::vec::Vec;

  use smear_lexer::{
    SyntaxErrorKind::{self, UnclosedDelimiter, UnexpectedToken},
    graphql::syntactic::{SyntacticLexer, SyntacticTokenKind as Kind},
    tk::{Input, Limits, ParserContext, parse::parse_with},
    tokora::{SimpleSpan, emitter::Verbose, punct::Bracket},
  };

  use super::super::{Enclosed, enclosed};
  use crate::graphql::{GraphQL, error::GraphqlErrors};

  type Errors<'inp> = GraphqlErrors<&'inp str>;
  type Cx<'inp> = ParserContext<
    'inp,
    SyntacticLexer<'inp, str>,
    Errors<'inp>,
    Verbose<Errors<'inp>, SimpleSpan, GraphQL>,
    GraphQL,
  >;
  type Told = Vec<(usize, usize, SyntaxErrorKind)>;

  /// The names between `[` and `]` in `source`, under an emitter that goes on: the list or the
  /// error that ended it, what was told, and the place where the next token begins.
  fn names<'inp>(
    source: &'inp str,
  ) -> (Result<Enclosed<SimpleSpan>, SyntaxErrorKind>, Told, usize) {
    let mut next = 0;
    let (list, emitter) = parse_with::<Cx<'inp>, _>(
      |inp: &mut Input<'inp, Cx<'inp>>| {
        let list = enclosed::<_, Bracket, _>(inp, |inp, kind, names| {
          let begins = kind == Kind::Identifier;
          if begins {
            names.push(inp.take());
          }
          Ok(begins)
        })?;
        next = inp.here()?;
        Ok(list)
      },
      source,
      Default::default(),
      Verbose::new(),
      Limits::default(),
    );
    let told = emitter
      .errors()
      .values()
      .flatten()
      .flat_map(|errors| errors.iter());
    let told = told.map(|error| (error.span().start(), error.span().end(), error.kind()));
    let list = list.map_err(|failure| failure.into_error()[0].kind());
    (list, told.collect(), next)
  }

  #[test]
  fn a_closed_list_reaches_to_its_closing_mark() {
    let (list, told, next) = names("[a b] c");
    let list = list.unwrap();
    assert_eq!(list.span, SimpleSpan::new(0, 5));
    assert_eq!(
      list.elements,
      [SimpleSpan::new(1, 2), SimpleSpan::new(3, 4)]
    );
    assert_eq!(list.closer, Some(SimpleSpan::new(4, 5)));
    assert_eq!(told, []);
    assert_eq!(next, 6);

    let (list, told, _) = names("[]");
    let list = list.unwrap();
    assert_eq!(list.span, SimpleSpan::new(0, 2));
    assert!(list.elements.is_empty());
    assert_eq!(list.closer, Some(SimpleSpan::new(1, 2)));
    assert_eq!(told, []);
  }

  #[test]
  fn a_list_that_another_token_ends_leaves_it() {
    let (list, told, next) = names("[a { b]");
    let list = list.unwrap();
    assert_eq!(list.span, SimpleSpan::new(0, 2));
    assert_eq!(list.elements, [SimpleSpan::new(1, 2)]);
    assert_eq!(list.closer, None);
    assert_eq!(told, [(3, 4, UnexpectedToken)]);
    assert_eq!(next, 3);
  }

  #[test]
  fn a_list_that_nothing_closes_is_told_where_it_opens() {
    let (list, told, _) = names(" [a b");
    let list = list.unwrap();
    assert_eq!(list.span, SimpleSpan::new(1, 5));
    assert_eq!(list.elements.len(), 2);
    assert_eq!(list.closer, None);
    assert_eq!(told, [(1, 2, UnclosedDelimiter)]);
  }

  #[test]
  fn a_token_in_the_place_of_the_opening_mark_begins_an_element() {
    let (list, told, _) = names("a b]");
    let list = list.unwrap();
    assert_eq!(list.span, SimpleSpan::new(0, 4));
    assert_eq!(list.elements.len(), 2);
    // Not both marks are there.
    assert_eq!(list.closer, None);
    assert_eq!(told, [(0, 1, UnexpectedToken)]);
  }

  #[test]
  fn a_token_that_was_told_for_the_opening_mark_is_not_told_again() {
    let (list, told, next) = names("  {");
    let list = list.unwrap();
    assert_eq!(list.span, SimpleSpan::new(2, 2));
    assert!(list.elements.is_empty());
    assert_eq!(told, [(2, 3, UnexpectedToken)]);
    assert_eq!(next, 2);

    // An element stands between them, so this is another one.
    let (_, told, _) = names("a {");
    assert_eq!(told, [(0, 1, UnexpectedToken), (2, 3, UnexpectedToken)]);

    // Nothing is open that the end of the source could leave open.
    let (_, told, _) = names("a");
    assert_eq!(told, [(0, 1, UnexpectedToken)]);
  }

  #[test]
  fn no_list_begins_at_the_end_of_the_source() {
    let (list, told, _) = names(" ");
    assert_eq!(list.unwrap_err(), SyntaxErrorKind::UnexpectedEndOfInput);
    assert_eq!(told, []);
  }
}
