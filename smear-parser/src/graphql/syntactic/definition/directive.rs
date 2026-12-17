//! SDL directive definition and location parsing.

use super::*;
use crate::combinator::try_pipe;

/// Maps a location keyword onto its [`Location`], or `None` when the keyword names none.
///
/// `pub(crate)` rather than private since #58: the CST-to-AST projection has to answer the same
/// question off a tree token, and a second copy of this twenty-arm table is a place the two
/// layers could disagree about what `INPUT_FIELD_DEFINITION` means.
#[inline]
pub(crate) fn classify_location(keyword: ContextualKeyword, span: SimpleSpan) -> Option<Location> {
  Some(match keyword {
    ContextualKeyword::QueryLocation => ExecutableDirectiveLocation::query(span).into(),
    ContextualKeyword::MutationLocation => ExecutableDirectiveLocation::mutation(span).into(),
    ContextualKeyword::SubscriptionLocation => {
      ExecutableDirectiveLocation::subscription(span).into()
    }
    ContextualKeyword::FieldLocation => ExecutableDirectiveLocation::field(span).into(),
    ContextualKeyword::FragmentDefinitionLocation => {
      ExecutableDirectiveLocation::fragment_definition(span).into()
    }
    ContextualKeyword::FragmentSpreadLocation => {
      ExecutableDirectiveLocation::fragment_spread(span).into()
    }
    ContextualKeyword::InlineFragmentLocation => {
      ExecutableDirectiveLocation::inline_fragment(span).into()
    }
    ContextualKeyword::VariableDefinitionLocation => {
      ExecutableDirectiveLocation::variable_definition(span).into()
    }
    ContextualKeyword::SchemaLocation => TypeSystemDirectiveLocation::schema(span).into(),
    ContextualKeyword::ScalarLocation => TypeSystemDirectiveLocation::scalar(span).into(),
    ContextualKeyword::ObjectLocation => TypeSystemDirectiveLocation::object(span).into(),
    ContextualKeyword::FieldDefinitionLocation => {
      TypeSystemDirectiveLocation::field_definition(span).into()
    }
    ContextualKeyword::ArgumentDefinitionLocation => {
      TypeSystemDirectiveLocation::argument_definition(span).into()
    }
    ContextualKeyword::InterfaceLocation => TypeSystemDirectiveLocation::interface(span).into(),
    ContextualKeyword::UnionLocation => TypeSystemDirectiveLocation::union(span).into(),
    ContextualKeyword::EnumLocation => TypeSystemDirectiveLocation::r#enum(span).into(),
    ContextualKeyword::EnumValueLocation => TypeSystemDirectiveLocation::enum_value(span).into(),
    ContextualKeyword::InputObjectLocation => {
      TypeSystemDirectiveLocation::input_object(span).into()
    }
    ContextualKeyword::InputFieldDefinitionLocation => {
      TypeSystemDirectiveLocation::input_field_definition(span).into()
    }
    ContextualKeyword::DirectiveDefinitionLocation => {
      TypeSystemDirectiveLocation::directive_definition(span).into()
    }
    _ => return None,
  })
}

definition_parser!(
  /// Parses one GraphQL directive location.
  ///
  /// It consumes one token and classifies its contextual keyword once.
  /// See the [GraphQL Directive Location specification](https://spec.graphql.org/draft/#DirectiveLocation).
  pub location,
  inp,
  Location,
  [contextual],
  {
    match inp.next_or_stop()? {
      Some(spanned) => {
        let (span, token) = spanned.into_components();
        match token
          .downcast_ref()
          .and_then(|keyword| classify_location(keyword, span))
        {
          Some(location) => Ok(location),
          None => Err(
            DialectGraphqlError::unexpected_token(
              token.kind(),
              Expectation::DirectiveLocation,
              span,
            )
            .into(),
          ),
        }
      }
      None => expected_definition_phase(inp, Expectation::DirectiveLocation),
    }
  }
);

/// Consumes and classifies the next token only when it names a GraphQL directive location.
///
/// Non-location tokens and genuine end of input return `Ok(None)` without consuming input;
/// terminal scanner stops propagate unchanged.
#[inline]
fn try_location<'inp, Src, Ctx>(
  inp: &mut GraphqlInput<'inp, '_, Src, Ctx>,
) -> Result<Option<Location>, GraphqlError<'inp, Src, Ctx>>
where
  Src: Source<usize> + ?Sized,
  GraphqlSlice<'inp, Src>: Slice<'inp> + Clone + 'inp,
  GraphqlToken<'inp, Src>: DowncastRef<ContextualKeyword>,
  GraphqlLexer<'inp, Src>:
    Lexer<'inp, Source = Src, Token = GraphqlToken<'inp, Src>, Span = SimpleSpan, Offset = usize>,
  Ctx: ParseCtx<'inp, GraphqlLexer<'inp, Src>, GraphQL>,
  GraphqlError<'inp, Src, Ctx>: From<DialectGraphqlError<GraphqlSlice<'inp, Src>>>,
{
  Ok(
    inp
      .try_expect_map_or_stop(|token| {
        token
          .data
          .downcast_ref()
          .and_then(|keyword| classify_location(keyword, *token.span))
      })?
      .map(|(location, _)| location),
  )
}

/// Emits a missing-location diagnostic through the emitter without consuming the head token.
#[cold]
#[inline(never)]
fn emit_missing_location<'inp, Src, Ctx>(
  inp: &mut GraphqlInput<'inp, '_, Src, Ctx>,
) -> Result<(), GraphqlError<'inp, Src, Ctx>>
where
  Src: Source<usize> + ?Sized,
  GraphqlSlice<'inp, Src>: Slice<'inp> + Clone + 'inp,
  GraphqlLexer<'inp, Src>:
    Lexer<'inp, Source = Src, Token = GraphqlToken<'inp, Src>, Span = SimpleSpan, Offset = usize>,
  Ctx: ParseCtx<'inp, GraphqlLexer<'inp, Src>, GraphQL>,
  GraphqlError<'inp, Src, Ctx>: From<DialectGraphqlError<GraphqlSlice<'inp, Src>>>,
{
  let (span, err) = match inp.peek_head_map(|token| (*token.span, token.data.kind()))? {
    Some((span, kind)) => (
      span,
      DialectGraphqlError::unexpected_token(kind, Expectation::DirectiveLocation, span).into(),
    ),
    None => {
      let offset = inp.span().end();
      let span = SimpleSpan::new(offset, offset);
      (
        span,
        DialectGraphqlError::maybe_unexpected_token(None, Expectation::DirectiveLocation, span)
          .into(),
      )
    }
  };
  inp.emit_error(Spanned::new(span, err))
}

definition_parser!(
  /// Parses a nonempty SDL directive-locations list.
  ///
  /// A leading `|` is accepted; a missing location after `on` or `|` and an
  /// adjacent location without `|` are reported through the emitter while
  /// leaving unrelated following tokens unread for recovery.
  /// See the [GraphQL Directive Locations specification](https://spec.graphql.org/draft/#DirectiveLocations).
  pub directive_locations,
  inp,
  DirectiveLocations<Location>,
  [contextual],
  {
    let mut locations = Vec::new();
    let (mut start, mut end) = match try_pipe(inp)? {
      ParseAttempt::Accept(pipe) => (Some(pipe.span().start()), Some(pipe.span().end())),
      ParseAttempt::Decline => (None, None),
    };
    if let Some(first) = try_location(inp)? {
      start.get_or_insert(first.span().start());
      end = Some(first.span().end());
      locations.push(first);
    } else {
      emit_missing_location(inp)?;
    }
    loop {
      match try_pipe(inp)? {
        ParseAttempt::Accept(pipe) => {
          start.get_or_insert(pipe.span().start());
          end = Some(pipe.span().end());
          if let Some(next) = try_location(inp)? {
            end = Some(next.span().end());
            locations.push(next);
          } else {
            emit_missing_location(inp)?;
          }
        }
        ParseAttempt::Decline => {
          let missing_pipe = inp
            .peek_head_map(|token| {
              token
                .data
                .downcast_ref()
                .and_then(|keyword| classify_location(keyword, *token.span))
                .map(|_| (*token.span, token.data.kind()))
            })?
            .flatten();
          let Some((span, kind)) = missing_pipe else {
            break;
          };
          let err = DialectGraphqlError::unexpected_token(kind, Expectation::Pipe, span).into();
          inp.emit_error(Spanned::new(span, err))?;
          let Some(next) = try_location(inp)? else {
            break;
          };
          start.get_or_insert(next.span().start());
          end = Some(next.span().end());
          locations.push(next);
        }
      }
    }
    let span = match (start, end) {
      (Some(start), Some(end)) => SimpleSpan::new(start, end),
      _ => {
        let offset = inp.span().end();
        SimpleSpan::new(offset, offset)
      }
    };
    Ok(DirectiveLocations::new(span, locations))
  }
);

/// Enters a directive-definition tail after its `directive` keyword was consumed.
pub(super) fn directive_after_keyword<'inp, Src, Ctx>(
  inp: &mut GraphqlInput<'inp, '_, Src, Ctx>,
  start: usize,
) -> Result<DirectiveDefinition<GraphqlSlice<'inp, Src>>, GraphqlError<'inp, Src, Ctx>>
where
  Src: Source<usize> + ?Sized,
  GraphqlSlice<'inp, Src>: Slice<'inp> + Clone + 'inp + crate::value::Leaf,
  GraphqlLexer<'inp, Src>:
    Lexer<'inp, Source = Src, Token = GraphqlToken<'inp, Src>, Span = SimpleSpan, Offset = usize>,
  GraphqlToken<'inp, Src>: DowncastRef<ContextualKeyword>,
  Ctx: ParseCtx<'inp, GraphqlLexer<'inp, Src>, GraphQL>,
  GraphqlError<'inp, Src, Ctx>: From<DialectGraphqlError<GraphqlSlice<'inp, Src>>>,
{
  guard_definition_phase(inp, Expectation::At, |token| token.is_at())?;
  at(inp)?;
  let name = take_name(inp)?;
  let arguments_definition = match try_arguments_definition(inp)? {
    ParseAttempt::Accept(arguments) => Some(arguments),
    ParseAttempt::Decline => None,
  };
  let directives = optional_const_directives(inp)?;
  let repeatable = matches!(try_repeatable_keyword(inp)?, ParseAttempt::Accept(_));
  take_contextual_keyword(inp, ContextualKeyword::On)?;
  let locations = directive_locations(inp)?;
  Ok(DirectiveDefinition::new(
    SimpleSpan::new(start, locations.span().end()),
    name,
    arguments_definition,
    directives,
    repeatable,
    locations,
  ))
}

definition_parser!(
  /// Parses a directive definition.
  ///
  /// See the [GraphQL Directive Definition specification](https://spec.graphql.org/draft/#DirectiveDefinition).
  pub directive_definition,
  inp,
  DirectiveDefinition<GraphqlSlice<'inp, Src>>,
  [contextual],
  {
    let start = take_contextual_keyword(inp, ContextualKeyword::Directive)?.start();
    directive_after_keyword(inp, start)
  }
);

impl_definition_api!(
  /// Parses a directive definition.
  ///
  /// See the [GraphQL Directive Definition specification](https://spec.graphql.org/draft/#DirectiveDefinition).
  S,
  DirectiveDefinition<S>,
  directive_definition,
  [contextual]
);

impl DirectiveLocations<Location> {
  /// Parses a nonempty SDL directive-locations list.
  ///
  /// The lexer source is inferred from `inp`.
  /// See the [GraphQL Directive Locations specification](https://spec.graphql.org/draft/#DirectiveLocations).
  pub fn graphql<'inp, Src, Ctx>(
    inp: &mut GraphqlInput<'inp, '_, Src, Ctx>,
  ) -> Result<Self, GraphqlError<'inp, Src, Ctx>>
  where
    Src: Source<usize> + ?Sized,
    GraphqlSlice<'inp, Src>: Slice<'inp> + Clone + 'inp + crate::value::Leaf,
    GraphqlLexer<'inp, Src>:
      Lexer<'inp, Source = Src, Token = GraphqlToken<'inp, Src>, Span = SimpleSpan, Offset = usize>,
    GraphqlToken<'inp, Src>: DowncastRef<ContextualKeyword>,
    Ctx: ParseCtx<'inp, GraphqlLexer<'inp, Src>, GraphQL>,
    GraphqlError<'inp, Src, Ctx>: From<DialectGraphqlError<GraphqlSlice<'inp, Src>>>,
  {
    directive_locations(inp)
  }
}

impl Location {
  /// Parses one SDL directive location.
  ///
  /// The lexer source is inferred from `inp`.
  /// See the [GraphQL Directive Location specification](https://spec.graphql.org/draft/#DirectiveLocation).
  pub fn graphql<'inp, Src, Ctx>(
    inp: &mut GraphqlInput<'inp, '_, Src, Ctx>,
  ) -> Result<Self, GraphqlError<'inp, Src, Ctx>>
  where
    Src: Source<usize> + ?Sized,
    GraphqlSlice<'inp, Src>: Slice<'inp> + Clone + 'inp + crate::value::Leaf,
    GraphqlLexer<'inp, Src>:
      Lexer<'inp, Source = Src, Token = GraphqlToken<'inp, Src>, Span = SimpleSpan, Offset = usize>,
    GraphqlToken<'inp, Src>: DowncastRef<ContextualKeyword>,
    Ctx: ParseCtx<'inp, GraphqlLexer<'inp, Src>, GraphQL>,
    GraphqlError<'inp, Src, Ctx>: From<DialectGraphqlError<GraphqlSlice<'inp, Src>>>,
  {
    location(inp)
  }
}
