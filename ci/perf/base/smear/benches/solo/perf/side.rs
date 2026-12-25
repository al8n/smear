//! `smear/benches/solo/perf/side.rs` for a merge base from before tokora's new input.

use std::iter;

use smear::{
  lexer::{
    graphql::syntactic as graphql_lexer,
    graphqlx::syntactic as graphqlx_lexer,
    tokora::{Parse as _, Parser, lexer::Lexer as _},
  },
  parser::graphqlx::{
    GraphQLx,
    ast::ExecutableDocument,
    error::GraphqlxErrors,
    syntactic::{GraphqlxLexer, executable_document},
  },
};

/// `source` through GraphQLx's syntactic parser, at its executable root.
pub fn parse_graphqlx_executable_document(source: &str) -> ExecutableDocument<&str> {
  Parser::with_parser::<
    GraphqlxLexer<'_, str>,
    ExecutableDocument<&str>,
    GraphqlxErrors<&str>,
    _,
    GraphQLx,
  >(executable_document)
  .parse_str(source)
  .unwrap_or_else(|errors| panic!("a perf corpus document does not parse as GraphQLx: {errors:?}"))
}

/// An item of GraphQL's syntactic lexer over a `str`: a token, or the errors of one lexeme.
pub type GraphqlItem<'a> =
  Result<graphql_lexer::SyntacticToken<&'a str>, graphql_lexer::SyntacticLexerErrors>;

/// The items of GraphQL's syntactic lexer over `source`.
#[inline]
pub fn graphql_items(source: &str) -> impl Iterator<Item = GraphqlItem<'_>> {
  let mut lexer = graphql_lexer::SyntacticLexer::<str>::new(source);
  iter::from_fn(move || lexer.lex())
}

/// An item of GraphQLx's syntactic lexer over a `str`: a token, or the errors of one lexeme.
pub type GraphqlxItem<'a> =
  Result<graphqlx_lexer::SyntacticToken<&'a str>, graphqlx_lexer::SyntacticLexerErrors>;

/// The items of GraphQLx's syntactic lexer over `source`.
#[inline]
pub fn graphqlx_items(source: &str) -> impl Iterator<Item = GraphqlxItem<'_>> {
  let mut lexer = graphqlx_lexer::SyntacticLexer::<str>::new(source);
  iter::from_fn(move || lexer.lex())
}
