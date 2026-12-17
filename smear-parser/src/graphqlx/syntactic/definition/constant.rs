//! GraphQLx constants, `Description? const Name : Type = Value`: an item as a module is.

use super::*;

/// A constant's tail after its `const`, started at `start` and described by `description`, boxed
/// into the item `Item` that holds it. Its value is read at an item's end, `QUERIES` saying whether
/// a query may begin after the constant.
///
/// The name, then a `:`, the type, an `=` and the value, each refused where it is missing: a `<`
/// behind the name against `Expectation::ConstantColon`, since a constant takes no type parameter,
/// and a missing `=` against `Expectation::Equal`. What goes on with an expression after the value
/// is refused at its token, against the block it offers. The constant spans from `start` to its
/// value's end, and its value from the `=`.
///
/// Out of line, and the item built here: the frame of the item loop that calls it holds none of the
/// constant's locals and no slot for its result.
#[inline(never)]
pub(crate) fn const_item_after_keyword<'inp, Src, Ctx, Item, const QUERIES: bool>(
  inp: &mut GraphqlxInput<'inp, '_, Src, Ctx>,
  start: usize,
  description: Option<StringValue<GraphqlxSlice<'inp, Src>>>,
) -> Result<Item, GraphqlxError<'inp, Src, Ctx>>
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
  Item: From<Box<ConstDefinition<GraphqlxSlice<'inp, Src>>>>,
{
  let name = take_name(inp)?;
  if super::super::peek_kind(inp)? == Some(SyntacticTokenKind::LAngle) {
    return unexpected_here(inp, Expectation::ConstantColon);
  }
  take_colon(inp)?;
  let ty = take_type(inp)?;
  let equal_start = match try_equal(inp)? {
    ParseAttempt::Accept(equal) => equal.span().start(),
    ParseAttempt::Decline => return expected_definition_phase(inp, Expectation::Equal),
  };
  let value = super::super::value::schema_item_value_body::<Src, Ctx, QUERIES>(inp)?;
  let end = inp.span().end();
  super::super::value::refuse_expression_after(inp)?;
  Ok(Item::from(Box::new(ConstDefinition::new(
    SimpleSpan::new(start, end),
    description,
    name,
    ty,
    DefaultInputValue::new(SimpleSpan::new(equal_start, end), value),
  ))))
}

definition_parser!(
  /// Parses a GraphQLx constant, `Description? const Name : Type = Value`.
  ///
  /// Its value is read at an item's end, where no typed object stands at the top, and a query may
  /// begin after it: see [`schema_item_value`](super::super::value::schema_item_value).
  pub const_definition,
  inp,
  ConstDefinition<GraphqlxSlice<'inp, Src>>,
  [contextual, expressions],
  {
    let description = description(inp)?;
    let keyword = take_contextual_keyword(inp, ContextualKeyword::Const)?;
    let start = description
      .as_ref()
      .map_or(keyword.start(), |description| description.span().start());
    const_item_after_keyword::<Src, Ctx, Box<ConstDefinition<GraphqlxSlice<'inp, Src>>>, true>(
      inp,
      start,
      description,
    )
    .map(|constant| *constant)
  }
);

impl_definition_api!(
  /// Parses a GraphQLx constant, `Description? const Name : Type = Value`.
  S,
  ConstDefinition<S>,
  const_definition,
  [contextual, expressions]
);
