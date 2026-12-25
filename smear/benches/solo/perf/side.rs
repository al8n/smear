//! What the workloads ask of smear that the merge base may spell in another way.
//!
//! A comparison builds both of its sides with this harness. Where the interface that a workload goes
//! through changes, the merge base gets a copy of this file that it can compile, from
//! `ci/perf/base/`: see `materialise` in `ci/perf/run.sh`.

use smear::{
  lexer::{
    Tokens, graphql::syntactic as graphql_lexer, graphqlx::syntactic as graphqlx_lexer,
    tokora::lexer::Lexed,
  },
  parser::graphqlx::{ast::ExecutableDocument, syntactic},
};

/// `source` through GraphQLx's syntactic parser, at its executable root, for which that dialect's
/// layer has no door.
pub fn parse_graphqlx_executable_document(source: &str) -> ExecutableDocument<&str> {
  syntactic::parse(syntactic::executable_document, source).unwrap_or_else(|errors| {
    panic!("a perf corpus document does not parse as GraphQLx: {errors:?}")
  })
}

/// An item of GraphQL's syntactic lexer over a `str`: a token, or the errors of one lexeme.
pub type GraphqlItem<'a> = Lexed<'a, graphql_lexer::SyntacticToken<&'a str>>;

/// The items of GraphQL's syntactic lexer over `source`.
#[inline]
pub fn graphql_items(source: &str) -> impl Iterator<Item = GraphqlItem<'_>> {
  Tokens::<graphql_lexer::SyntacticLexer<'_>>::new(source).map(|item| item.data)
}

/// An item of GraphQLx's syntactic lexer over a `str`: a token, or the errors of one lexeme.
pub type GraphqlxItem<'a> = Lexed<'a, graphqlx_lexer::SyntacticToken<&'a str>>;

/// The items of GraphQLx's syntactic lexer over `source`.
#[inline]
pub fn graphqlx_items(source: &str) -> impl Iterator<Item = GraphqlxItem<'_>> {
  Tokens::<graphqlx_lexer::SyntacticLexer<'_>>::new(source).map(|item| item.data)
}
