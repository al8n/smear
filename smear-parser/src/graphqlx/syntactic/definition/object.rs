//! GraphQLx object type definitions.

use super::*;

pub(super) fn object_after_keyword<'inp, Src, Ctx>(
  inp: &mut GraphqlxInput<'inp, '_, Src, Ctx>,
  start: usize,
) -> Result<ObjectTypeDefinition<GraphqlxSlice<'inp, Src>>, GraphqlxError<'inp, Src, Ctx>>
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
  object_after_implements::<Src, Ctx, true>(inp, start, name, implements)
}

/// A `type` definition's tail after its name and its parameters: an alias where an `=` follows
/// them, and an object everywhere else.
///
/// One read of the staged head decides, the read the object's `implements` clause makes: an `=`
/// makes the definition an alias, a name the clause, and anything else an object with no clause.
pub(super) fn type_after_keyword<'inp, Src, Ctx, const QUERIES: bool>(
  inp: &mut GraphqlxInput<'inp, '_, Src, Ctx>,
  start: usize,
) -> Result<TypeDefinition<GraphqlxSlice<'inp, Src>>, GraphqlxError<'inp, Src, Ctx>>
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
  let implements = match super::super::peek_kind(inp)? {
    Some(SyntacticTokenKind::Equal) => {
      return super::alias::alias_after_name::<Src, Ctx, QUERIES>(inp, start, name)
        .map(|alias| TypeDefinition::Alias(Box::new(alias)));
    }
    Some(SyntacticTokenKind::Identifier) => try_implements(inp)?.into(),
    _ => None,
  };
  object_after_implements::<Src, Ctx, QUERIES>(inp, start, name, implements)
    .map(TypeDefinition::Object)
}

/// An object's tail after its name and its `implements` clause: its directives, its `where` clause
/// and its fields, and the refusal of a default after them.
fn object_after_implements<'inp, Src, Ctx, const QUERIES: bool>(
  inp: &mut GraphqlxInput<'inp, '_, Src, Ctx>,
  start: usize,
  name: DefinitionName<GraphqlxSlice<'inp, Src>>,
  implements: Option<ImplementInterfaces<GraphqlxSlice<'inp, Src>>>,
) -> Result<ObjectTypeDefinition<GraphqlxSlice<'inp, Src>>, GraphqlxError<'inp, Src, Ctx>>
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
  refuse_derived_default(inp)?;
  Ok(ObjectTypeDefinition::new(
    SimpleSpan::new(start, inp.span().end()),
    name,
    implements,
    directives,
    fields_definition,
  ))
}

definition_parser!(
  /// Parses a GraphQLx object type definition.
  ///
  /// GraphQLx adds generic headers, qualified paths, and `where` clauses.
  ///
  /// See the [GraphQL Object Type Definition specification](https://spec.graphql.org/draft/#ObjectTypeDefinition).
  pub object_type_definition,
  inp,
  ObjectTypeDefinition<GraphqlxSlice<'inp, Src>>,
  [contextual, expressions],
  {
    let start = take_contextual_keyword(inp, ContextualKeyword::Type)?.start();
    object_after_keyword(inp, start)
  }
);

impl_definition_api!(
  /// Parses a GraphQLx object type definition.
  ///
  /// GraphQLx adds generic headers, qualified paths, and `where` clauses.
  ///
  /// See the [GraphQL Object Type Definition specification](https://spec.graphql.org/draft/#ObjectTypeDefinition).
  S,
  ObjectTypeDefinition<S>,
  object_type_definition,
  [contextual, expressions]
);
