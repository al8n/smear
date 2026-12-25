//! SDL directive definition and location parsing.

use smear_lexer::graphql::keyword::contextual_keyword;

use super::{arguments::eat_arguments_definition, *};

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

/// The location that the head names, if it names one.
#[inline]
fn peek_location<'inp, C: GraphqlContext<'inp>>(
  inp: &mut GraphqlInput<'inp, C>,
) -> PResult<'inp, Option<Location>, C> {
  Ok(match inp.head()? {
    Some(head) if head.kind() == Kind::Identifier => contextual_keyword(head.text().as_ref())
      .and_then(|keyword| classify_location(keyword, head.span())),
    _ => None,
  })
}

/// Parses one GraphQL directive location.
///
/// It takes one token, whatever that is.
///
/// See the [GraphQL Directive Location specification](https://spec.graphql.org/draft/#DirectiveLocation).
pub fn location<'inp, C: GraphqlContext<'inp>>(
  inp: &mut GraphqlInput<'inp, C>,
) -> PResult<'inp, Location, C> {
  match peek_location(inp)? {
    Some(location) => {
      inp.take();
      Ok(location)
    }
    None => {
      let refused = unexpected(inp, Expectation::DirectiveLocation);
      Err(take_refused(inp, refused))
    }
  }
}

/// Takes the location that a list wants, or tells that it is missing. It answers whether the list
/// goes on: behind a location, and where the token that stands in its place is another `|`, so that
/// recovery advances over a run of them and leaves every other token alone.
#[inline]
fn wanted_location<'inp, C: GraphqlContext<'inp>>(
  inp: &mut GraphqlInput<'inp, C>,
  locations: &mut Vec<Location, C::Alloc>,
) -> PResult<'inp, bool, C> {
  match peek_location(inp)? {
    Some(location) => {
      inp.take();
      inp.push_into(locations, location)?;
      Ok(true)
    }
    None => tell(inp, Expectation::DirectiveLocation),
  }
}

/// Tells that the head, which stays, is not `expected`, and answers whether it is a `|`.
#[cold]
#[inline(never)]
fn tell<'inp, C: GraphqlContext<'inp>>(
  inp: &mut GraphqlInput<'inp, C>,
  expected: Expectation,
) -> PResult<'inp, bool, C> {
  let end = inp.offset();
  let head = inp.head()?.map(|head| (head.kind(), head.span()));
  let (span, error) = match head {
    Some((kind, span)) => (span, Error::unexpected_token(kind, expected, span)),
    None => {
      let span = SimpleSpan::new(end, end);
      (span, Error::maybe_unexpected_token(None, expected, span))
    }
  };
  inp.emit(span, error.into())?;
  Ok(matches!(head, Some((Kind::Pipe, _))))
}

/// Parses a nonempty SDL directive-locations list.
///
/// A leading `|` is accepted; a missing location after `on` or `|` and an
/// adjacent location without `|` are reported through the emitter while
/// leaving unrelated following tokens unread for recovery.
/// See the [GraphQL Directive Locations specification](https://spec.graphql.org/draft/#DirectiveLocations).
pub fn directive_locations<'inp, C: GraphqlContext<'inp>>(
  inp: &mut GraphqlInput<'inp, C>,
) -> PResult<'inp, DirectiveLocations<Location, Vec<Location, C::Alloc>>, C> {
  let (behind, start) = (inp.offset(), inp.here()?);
  let mut locations = list(inp);
  inp.eat(Kind::Pipe)?;
  let mut goes_on = wanted_location(inp, &mut locations)?;
  while goes_on {
    if inp.eat(Kind::Pipe)?.is_some() {
      goes_on = wanted_location(inp, &mut locations)?;
    } else if let Some(location) = peek_location(inp)? {
      tell(inp, Expectation::Pipe)?;
      inp.take();
      inp.push_into(&mut locations, location)?;
    } else {
      break;
    }
  }
  // A list that took nothing stands behind the last token, as every empty node does.
  let is_empty = inp.offset() == behind;
  let span = inp.since(if is_empty { behind } else { start });
  Ok(DirectiveLocations::new(span, locations))
}

/// Parses the committed tail of a directive definition behind its keyword, which begins at `start`.
pub(super) fn directive_after_keyword<'inp, C: GraphqlContext<'inp>>(
  inp: &mut GraphqlInput<'inp, C>,
  start: usize,
) -> PResult<'inp, DirectiveDefinition<C::Slice, C::Alloc>, C> {
  take(inp, Kind::At, Expectation::At)?;
  let name = take_name(inp)?;
  let arguments_definition = eat_arguments_definition(inp)?;
  let directives = eat_const_directives(inp)?;
  let repeatable = peek_keyword(inp)? == Some(ContextualKeyword::Repeatable);
  if repeatable {
    inp.take();
  }
  take_keyword(inp, ContextualKeyword::On)?;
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

/// Parses a directive definition.
///
/// See the [GraphQL Directive Definition specification](https://spec.graphql.org/draft/#DirectiveDefinition).
pub fn directive_definition<'inp, C: GraphqlContext<'inp>>(
  inp: &mut GraphqlInput<'inp, C>,
) -> PResult<'inp, DirectiveDefinition<C::Slice, C::Alloc>, C> {
  let start = take_keyword(inp, ContextualKeyword::Directive)?.start();
  directive_after_keyword(inp, start)
}

graphql_api! {
  /// Parses a directive definition.
  ///
  /// See the [GraphQL Directive Definition specification](https://spec.graphql.org/draft/#DirectiveDefinition).
  S in A, DirectiveDefinition<S, A>, directive_definition;
}

impl<A: Allocator + Clone> DirectiveLocations<Location, Vec<Location, A>> {
  /// Parses a nonempty SDL directive-locations list.
  ///
  /// See the [GraphQL Directive Locations specification](https://spec.graphql.org/draft/#DirectiveLocations).
  #[inline]
  pub fn graphql<'inp, C: GraphqlContext<'inp, Alloc = A>>(
    inp: &mut GraphqlInput<'inp, C>,
  ) -> PResult<'inp, Self, C> {
    directive_locations(inp)
  }
}

impl Location {
  /// Parses one SDL directive location.
  ///
  /// See the [GraphQL Directive Location specification](https://spec.graphql.org/draft/#DirectiveLocation).
  #[inline]
  pub fn graphql<'inp, C: GraphqlContext<'inp>>(
    inp: &mut GraphqlInput<'inp, C>,
  ) -> PResult<'inp, Self, C> {
    location(inp)
  }
}
