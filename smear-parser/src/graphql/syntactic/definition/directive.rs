//! SDL directive definition and location parsing.

use super::*;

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

/// First-token probe for [`directive_locations`]: consumes a leading `|` or
/// first location in one scan, or reports the unread head / genuine EOF without re-lexing.
enum LeadingStep {
  Pipe(SimpleSpan),
  Location(Location),
  Unexpected(SimpleSpan, SyntacticTokenKind),
  Eof,
}

/// Probe for a required directive location: consumes a recognized location in
/// one scan, or reports the unread head / genuine EOF without re-lexing.
enum LocationProbe {
  Location(Location),
  Unexpected(SimpleSpan, SyntacticTokenKind),
  Eof,
}

/// Tail-step probe for [`directive_locations`]: consumes `|`, identifies an
/// adjacent location missing its `|` without consuming it, or ends the list in one scan.
enum NextLocationStep {
  Pipe(SimpleSpan),
  MissingPipe(SimpleSpan, SyntacticTokenKind),
  End,
}

/// Probes the first token of a directive-locations list in a single scan.
#[inline]
fn probe_leading<'inp, Src, Ctx>(
  inp: &mut GraphqlInput<'inp, '_, Src, Ctx>,
) -> Result<LeadingStep, GraphqlError<'inp, Src, Ctx>>
where
  Src: Source<usize> + ?Sized,
  GraphqlSlice<'inp, Src>: Slice<'inp> + Clone + 'inp,
  GraphqlToken<'inp, Src>: DowncastRef<ContextualKeyword>,
  GraphqlLexer<'inp, Src>:
    Lexer<'inp, Source = Src, Token = GraphqlToken<'inp, Src>, Span = SimpleSpan, Offset = usize>,
  Ctx: ParseCtx<'inp, GraphqlLexer<'inp, Src>, GraphQL>,
  GraphqlError<'inp, Src, Ctx>: From<DialectGraphqlError<GraphqlSlice<'inp, Src>>>,
{
  enum Matched {
    Pipe(SimpleSpan),
    Location(Location),
  }

  let mut rejected = None;
  if let Some((matched, _)) = inp.try_expect_map_or_stop(|token| {
    if token.data.is_pipe() {
      Some(Matched::Pipe(*token.span))
    } else if let Some(location) = token
      .data
      .downcast_ref()
      .and_then(|keyword| classify_location(keyword, *token.span))
    {
      Some(Matched::Location(location))
    } else {
      rejected = Some((*token.span, token.data.kind()));
      None
    }
  })? {
    return Ok(match matched {
      Matched::Pipe(span) => LeadingStep::Pipe(span),
      Matched::Location(location) => LeadingStep::Location(location),
    });
  }
  Ok(match rejected {
    Some((span, kind)) => LeadingStep::Unexpected(span, kind),
    None => LeadingStep::Eof,
  })
}

/// Consumes and classifies the next token only when it names a GraphQL directive location.
///
/// Non-location tokens remain unread at the head and are returned in
/// [`LocationProbe::Unexpected`] without re-lexing; genuine end of input
/// returns [`LocationProbe::Eof`]; terminal scanner stops propagate unchanged.
#[inline]
fn probe_location<'inp, Src, Ctx>(
  inp: &mut GraphqlInput<'inp, '_, Src, Ctx>,
) -> Result<LocationProbe, GraphqlError<'inp, Src, Ctx>>
where
  Src: Source<usize> + ?Sized,
  GraphqlSlice<'inp, Src>: Slice<'inp> + Clone + 'inp,
  GraphqlToken<'inp, Src>: DowncastRef<ContextualKeyword>,
  GraphqlLexer<'inp, Src>:
    Lexer<'inp, Source = Src, Token = GraphqlToken<'inp, Src>, Span = SimpleSpan, Offset = usize>,
  Ctx: ParseCtx<'inp, GraphqlLexer<'inp, Src>, GraphQL>,
  GraphqlError<'inp, Src, Ctx>: From<DialectGraphqlError<GraphqlSlice<'inp, Src>>>,
{
  let mut rejected = None;
  if let Some((location, _)) = inp.try_expect_map_or_stop(|token| {
    if let Some(location) = token
      .data
      .downcast_ref()
      .and_then(|keyword| classify_location(keyword, *token.span))
    {
      Some(location)
    } else {
      rejected = Some((*token.span, token.data.kind()));
      None
    }
  })? {
    return Ok(LocationProbe::Location(location));
  }
  Ok(match rejected {
    Some((span, kind)) => LocationProbe::Unexpected(span, kind),
    None => LocationProbe::Eof,
  })
}

/// Probes the separator slot of a directive-locations list in a single scan.
#[inline]
fn probe_next_location_step<'inp, Src, Ctx>(
  inp: &mut GraphqlInput<'inp, '_, Src, Ctx>,
) -> Result<NextLocationStep, GraphqlError<'inp, Src, Ctx>>
where
  Src: Source<usize> + ?Sized,
  GraphqlSlice<'inp, Src>: Slice<'inp> + Clone + 'inp,
  GraphqlToken<'inp, Src>: DowncastRef<ContextualKeyword>,
  GraphqlLexer<'inp, Src>:
    Lexer<'inp, Source = Src, Token = GraphqlToken<'inp, Src>, Span = SimpleSpan, Offset = usize>,
  Ctx: ParseCtx<'inp, GraphqlLexer<'inp, Src>, GraphQL>,
  GraphqlError<'inp, Src, Ctx>: From<DialectGraphqlError<GraphqlSlice<'inp, Src>>>,
{
  let mut missing_pipe = None;
  if let Some((span, _)) = inp.try_expect_map_or_stop(|token| {
    if token.data.is_pipe() {
      return Some(*token.span);
    }
    if token
      .data
      .downcast_ref()
      .and_then(|keyword| classify_location(keyword, *token.span))
      .is_some()
    {
      missing_pipe = Some((*token.span, token.data.kind()));
    }
    None
  })? {
    return Ok(NextLocationStep::Pipe(span));
  }
  Ok(match missing_pipe {
    Some((span, kind)) => NextLocationStep::MissingPipe(span, kind),
    None => NextLocationStep::End,
  })
}

/// Emits a missing-location diagnostic through the emitter without consuming or
/// re-lexing the head token.
///
/// Returns `Ok(true)` only when the emitter accepted the diagnostic and the
/// unread head is another `|`, so recovery advances across consecutive pipes
/// without re-probing EOF or unrelated trailing tokens.
#[cold]
#[inline(never)]
fn emit_missing_location<'inp, Src, Ctx>(
  inp: &mut GraphqlInput<'inp, '_, Src, Ctx>,
  found: Option<(SimpleSpan, SyntacticTokenKind)>,
) -> Result<bool, GraphqlError<'inp, Src, Ctx>>
where
  Src: Source<usize> + ?Sized,
  GraphqlSlice<'inp, Src>: Slice<'inp> + Clone + 'inp,
  GraphqlLexer<'inp, Src>:
    Lexer<'inp, Source = Src, Token = GraphqlToken<'inp, Src>, Span = SimpleSpan, Offset = usize>,
  Ctx: ParseCtx<'inp, GraphqlLexer<'inp, Src>, GraphQL>,
  GraphqlError<'inp, Src, Ctx>: From<DialectGraphqlError<GraphqlSlice<'inp, Src>>>,
{
  let (span, err, is_pipe) = match found {
    Some((span, kind)) => (
      span,
      DialectGraphqlError::unexpected_token(kind, Expectation::DirectiveLocation, span).into(),
      kind == SyntacticTokenKind::Pipe,
    ),
    None => {
      let offset = inp.span().end();
      let span = SimpleSpan::new(offset, offset);
      (
        span,
        DialectGraphqlError::maybe_unexpected_token(None, Expectation::DirectiveLocation, span)
          .into(),
        false,
      )
    }
  };
  inp.emit_error(Spanned::new(span, err))?;
  Ok(is_pipe)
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
    let (mut start, mut end) = (None, None);
    let mut keep_going = true;

    match probe_leading(inp)? {
      LeadingStep::Pipe(pipe_span) => {
        start = Some(pipe_span.start());
        end = Some(pipe_span.end());
        match probe_location(inp)? {
          LocationProbe::Location(first) => {
            end = Some(first.span().end());
            locations.push(first);
          }
          LocationProbe::Unexpected(span, kind) => {
            keep_going = emit_missing_location(inp, Some((span, kind)))?;
          }
          LocationProbe::Eof => {
            keep_going = emit_missing_location(inp, None)?;
          }
        }
      }
      LeadingStep::Location(first) => {
        start = Some(first.span().start());
        end = Some(first.span().end());
        locations.push(first);
      }
      LeadingStep::Unexpected(span, kind) => {
        keep_going = emit_missing_location(inp, Some((span, kind)))?;
      }
      LeadingStep::Eof => {
        keep_going = emit_missing_location(inp, None)?;
      }
    }

    while keep_going {
      match probe_next_location_step(inp)? {
        NextLocationStep::Pipe(pipe_span) => {
          start.get_or_insert(pipe_span.start());
          end = Some(pipe_span.end());
          match probe_location(inp)? {
            LocationProbe::Location(next) => {
              end = Some(next.span().end());
              locations.push(next);
            }
            LocationProbe::Unexpected(span, kind) => {
              keep_going = emit_missing_location(inp, Some((span, kind)))?;
            }
            LocationProbe::Eof => {
              keep_going = emit_missing_location(inp, None)?;
            }
          }
        }
        NextLocationStep::MissingPipe(span, kind) => {
          let err = DialectGraphqlError::unexpected_token(kind, Expectation::Pipe, span).into();
          inp.emit_error(Spanned::new(span, err))?;
          match probe_location(inp)? {
            LocationProbe::Location(next) => {
              start.get_or_insert(next.span().start());
              end = Some(next.span().end());
              locations.push(next);
            }
            LocationProbe::Unexpected(_, _) | LocationProbe::Eof => break,
          }
        }
        NextLocationStep::End => break,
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
