//! GraphQLx interface type definitions.

use super::*;

/// An interface's tail after its `interface`, its default read at an item's end, `QUERIES` saying
/// whether a query may begin after it.
pub(super) fn interface_after_keyword<'inp, Src, Ctx, const QUERIES: bool>(
  inp: &mut GraphqlxInput<'inp, '_, Src, Ctx>,
  start: usize,
) -> Result<InterfaceTypeDefinition<GraphqlxSlice<'inp, Src>>, GraphqlxError<'inp, Src, Ctx>>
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
  let where_clause = match try_where_clause_before::<Src, Ctx, QUERIES>(inp)? {
    ParseAttempt::Accept(where_clause) => Some(where_clause),
    ParseAttempt::Decline => None,
  };
  let fields_definition = match (where_clause, try_fields_definition(inp)?) {
    (Some(where_clause), ParseAttempt::Accept(fields)) => Some(Constrained::new(
      SimpleSpan::new(where_clause.span().start(), fields.span().end()),
      Some(where_clause),
      fields,
    )),
    (Some(_), ParseAttempt::Decline) => {
      return expected_definition_phase(inp, Expectation::LBrace);
    }
    (None, ParseAttempt::Accept(fields)) => {
      let span = *fields.span();
      Some(Constrained::new(span, None, fields))
    }
    (None, ParseAttempt::Decline) => None,
  };
  let default_value = optional_definition_default::<Src, Ctx, QUERIES>(inp)?;
  Ok(InterfaceTypeDefinition::new(
    SimpleSpan::new(start, inp.span().end()),
    name,
    implements,
    directives,
    fields_definition,
    default_value,
  ))
}

definition_parser!(
  /// Parses a GraphQLx interface type definition.
  ///
  /// GraphQLx adds generic headers, qualified paths, `where` clauses and a default at the end.
  ///
  /// See the [GraphQL Interface Type Definition specification](https://spec.graphql.org/draft/#InterfaceTypeDefinition).
  pub interface_type_definition,
  inp,
  InterfaceTypeDefinition<GraphqlxSlice<'inp, Src>>,
  [contextual, expressions],
  {
    let start = take_contextual_keyword(inp, ContextualKeyword::Interface)?.start();
    interface_after_keyword::<Src, Ctx, true>(inp, start)
  }
);

impl_definition_api!(
  /// Parses a GraphQLx interface type definition.
  ///
  /// GraphQLx adds generic headers, qualified paths, `where` clauses and a default at the end.
  ///
  /// See the [GraphQL Interface Type Definition specification](https://spec.graphql.org/draft/#InterfaceTypeDefinition).
  S,
  InterfaceTypeDefinition<S>,
  interface_type_definition,
  [contextual, expressions]
);
