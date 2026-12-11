//! GraphQLx type aliases, `type Name TypeParams? = Type WhereClause?`.

use super::*;

/// An alias's tail after its name and its parameters, the `=` at the head: the type it names and
/// its `where` clause. It spans from `start` to the type's or the clause's end.
///
/// Out of line: an object, which nearly every `type` definition is, holds none of this in its frame.
#[inline(never)]
pub(super) fn alias_after_name<'inp, Src, Ctx, const QUERIES: bool>(
  inp: &mut GraphqlxInput<'inp, '_, Src, Ctx>,
  start: usize,
  name: DefinitionName<GraphqlxSlice<'inp, Src>>,
) -> Result<TypeAliasDefinition<GraphqlxSlice<'inp, Src>>, GraphqlxError<'inp, Src, Ctx>>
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
  if let ParseAttempt::Decline = try_equal(inp)? {
    return expected_definition_phase(inp, Expectation::Equal);
  }
  let ty = take_type(inp)?;
  let where_clause = match try_where_clause_before::<Src, Ctx, QUERIES>(inp)? {
    ParseAttempt::Accept(where_clause) => Some(where_clause),
    ParseAttempt::Decline => None,
  };
  Ok(TypeAliasDefinition::new(
    SimpleSpan::new(start, inp.span().end()),
    name,
    ty,
    where_clause,
  ))
}

definition_parser!(
  /// Parses a GraphQLx type alias, `type Name TypeParams? = Type WhereClause?`.
  ///
  /// Anything but `=` behind the name and its parameters is refused there, against
  /// `Expectation::Equal`: an object is read by [`object_type_definition`](super::object_type_definition).
  pub type_alias_definition,
  inp,
  TypeAliasDefinition<GraphqlxSlice<'inp, Src>>,
  [contextual, expressions],
  {
    let start = take_contextual_keyword(inp, ContextualKeyword::Type)?.start();
    let name = definition_name(inp)?;
    alias_after_name::<Src, Ctx, true>(inp, start, name)
  }
);

impl_definition_api!(
  /// Parses a GraphQLx type alias, `type Name TypeParams? = Type WhereClause?`.
  S,
  TypeAliasDefinition<S>,
  type_alias_definition,
  [contextual, expressions]
);
