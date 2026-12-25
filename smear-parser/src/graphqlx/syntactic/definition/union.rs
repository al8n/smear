//! GraphQLx union type definitions and member paths.

use super::*;
use crate::combinator::old::{pipe, try_pipe};

fn union_members_after_equal<'inp, Src, Ctx>(
  inp: &mut GraphqlxInput<'inp, '_, Src, Ctx>,
  start: usize,
) -> Result<UnionMemberTypes<GraphqlxSlice<'inp, Src>>, GraphqlxError<'inp, Src, Ctx>>
where
  Src: Source<usize> + ?Sized,
  GraphqlxSlice<'inp, Src>: Slice<'inp> + Clone + 'inp + crate::value::Leaf,
  <GraphqlxSlice<'inp, Src> as Slice<'inp>>::Char: tokora::utils::IsAsciiChar,
  GraphqlxToken<'inp, Src>: Token<'inp, Kind = SyntacticTokenKind>,
  GraphqlxLexer<'inp, Src>: Lexer<
      'inp,
      Source = Src,
      Token = GraphqlxToken<'inp, Src>,
      Span = SimpleSpan,
      Offset = usize,
      State = smear_lexer::graphqlx::syntactic::SyntacticState,
    >,
  Ctx: ParseCtx<'inp, GraphqlxLexer<'inp, Src>, GraphQLx>,
  GraphqlxError<'inp, Src, Ctx>: From<DialectGraphqlxError<GraphqlxSlice<'inp, Src>>>,
{
  let _leading = try_pipe(inp)?;
  let first = take_type(inp)?;
  let members: Vec<super::super::ast::Type<GraphqlxSlice<'inp, Src>>> = pipe
    .ignore_then(take_type)
    .repeated_while::<_, U1>(decide_pipe_tail::<Src, Ctx>)
    .collect_with(Vec::from([first]))
    .parse_input(inp)?;
  let end = members
    .last()
    .expect("union member clauses contain their first type")
    .span()
    .end();
  Ok(UnionMemberTypes::new(SimpleSpan::new(start, end), members))
}

definition_parser!(
  /// Parses a committed GraphQLx union member clause.
  ///
  /// Each member is a type: a qualified, generic-capable path, a list, and either written with `!`,
  /// a GraphQLx extension.
  ///
  /// See the [GraphQL Union Member Types specification](https://spec.graphql.org/draft/#UnionMemberTypes).
  pub union_members,
  inp,
  UnionMemberTypes<GraphqlxSlice<'inp, Src>>,
  [],
  {
    match try_equal(inp)? {
      ParseAttempt::Accept(equal) => union_members_after_equal(inp, equal.span().start()),
      ParseAttempt::Decline => expected_definition_phase(inp, Expectation::Equal),
    }
  }
);

definition_parser!(
  /// Attempts a GraphQLx union member clause without consuming when `=` is absent.
  ///
  /// See the [GraphQL Union Member Types specification](https://spec.graphql.org/draft/#UnionMemberTypes).
  pub try_union_members,
  inp,
  ParseAttempt<UnionMemberTypes<GraphqlxSlice<'inp, Src>>>,
  [],
  {
    match try_equal(inp)? {
      ParseAttempt::Accept(equal) => {
        union_members_after_equal(inp, equal.span().start()).map(ParseAttempt::Accept)
      }
      ParseAttempt::Decline => Ok(ParseAttempt::Decline),
    }
  }
);

/// A union's tail after its `union`, its default read at an item's end, `QUERIES` saying whether a
/// query may begin after it. A union with no members takes no default: an `=` after its directives
/// opens its members.
pub(super) fn union_after_keyword<'inp, Src, Ctx, const QUERIES: bool>(
  inp: &mut GraphqlxInput<'inp, '_, Src, Ctx>,
  start: usize,
) -> Result<UnionTypeDefinition<GraphqlxSlice<'inp, Src>>, GraphqlxError<'inp, Src, Ctx>>
where
  Src: Source<usize> + ?Sized,
  GraphqlxSlice<'inp, Src>: Slice<'inp> + Clone + 'inp + crate::value::Leaf,
  <GraphqlxSlice<'inp, Src> as Slice<'inp>>::Char: tokora::utils::IsAsciiChar,
  GraphqlxToken<'inp, Src>: Token<'inp, Kind = SyntacticTokenKind> + DowncastRef<ContextualKeyword>,
  GraphqlxLexer<'inp, Src>: Lexer<
      'inp,
      Source = Src,
      Token = GraphqlxToken<'inp, Src>,
      Span = SimpleSpan,
      Offset = usize,
      State = smear_lexer::graphqlx::syntactic::SyntacticState,
    >,
  Ctx: ParseCtx<'inp, GraphqlxLexer<'inp, Src>, GraphQLx>,
  GraphqlxError<'inp, Src, Ctx>: From<DialectGraphqlxError<GraphqlxSlice<'inp, Src>>>,
  GraphqlxError<'inp, Src, Ctx>: FromExpressionRefusals<GraphQLx>,
{
  let name = definition_name(inp)?;
  let implements: Option<ImplementInterfaces<GraphqlxSlice<'inp, Src>>> =
    try_implements(inp)?.into();
  let directives = optional_const_directives(inp)?;
  let members = try_union_members(inp)?;
  // A clause no members precede is refused at its keyword, before it is read.
  if matches!(&members, ParseAttempt::Decline) && at_where(inp)? {
    return expected_definition_phase(inp, Expectation::Equal);
  }
  let where_clause = match try_where_clause_before::<Src, Ctx, QUERIES>(inp)? {
    ParseAttempt::Accept(where_clause) => Some(where_clause),
    ParseAttempt::Decline => None,
  };
  let member_types = match (members, where_clause) {
    (ParseAttempt::Accept(members), Some(where_clause)) => Some(Constrained::new(
      SimpleSpan::new(members.span().start(), where_clause.span().end()),
      Some(where_clause),
      members,
    )),
    (ParseAttempt::Accept(members), None) => {
      let span = *members.span();
      Some(Constrained::new(span, None, members))
    }
    (ParseAttempt::Decline, None) => None,
    (ParseAttempt::Decline, Some(_)) => unreachable!("a where clause requires union members"),
  };
  // The second `=` is the default, the first having opened the members.
  let default_value = if member_types.is_some() {
    optional_definition_default::<Src, Ctx, QUERIES>(inp)?
  } else {
    None
  };
  Ok(UnionTypeDefinition::new(
    SimpleSpan::new(start, inp.span().end()),
    name,
    implements,
    directives,
    member_types,
    default_value,
  ))
}

definition_parser!(
  /// Parses a GraphQLx union type definition.
  ///
  /// GraphQLx adds generic headers, qualified paths, an `implements` clause, `where` clauses and
  /// a default after the members.
  ///
  /// See the [GraphQL Union Type Definition specification](https://spec.graphql.org/draft/#UnionTypeDefinition).
  pub union_type_definition,
  inp,
  UnionTypeDefinition<GraphqlxSlice<'inp, Src>>,
  [contextual, expressions],
  {
    let start = take_contextual_keyword(inp, ContextualKeyword::Union)?.start();
    union_after_keyword::<Src, Ctx, true>(inp, start)
  }
);

impl_definition_api!(
  /// Parses a GraphQLx union member clause.
  ///
  /// Qualified member paths are a GraphQLx extension.
  ///
  /// See the [GraphQL Union Member Types specification](https://spec.graphql.org/draft/#UnionMemberTypes).
  S,
  UnionMemberTypes<S>,
  union_members,
  []
);
impl_definition_api!(
  /// Parses a GraphQLx union type definition.
  ///
  /// GraphQLx adds generic headers, qualified paths, an `implements` clause, `where` clauses and
  /// a default after the members.
  ///
  /// See the [GraphQL Union Type Definition specification](https://spec.graphql.org/draft/#UnionTypeDefinition).
  S,
  UnionTypeDefinition<S>,
  union_type_definition,
  [contextual, expressions]
);
