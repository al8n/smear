//! GraphQLx SDL directive definitions and directive locations.

use smear_lexer::graphqlx::keyword::contextual_keyword;

use super::{arguments::eat_arguments_definition, *};

/// The location table, shared with the CST → AST projection.
///
/// `pub(crate)`, as the vanilla dialect's twin is and for its reason: the
/// projection reads a directive location off a tree token's text and must classify it the way this
/// production does, and a second copy of the table would be a spelling the two could disagree
/// about.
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

/// Parses one GraphQLx directive location.
///
/// See the [GraphQL Directive Locations specification](https://spec.graphql.org/draft/#DirectiveLocations).
pub fn location<'inp, C: GraphqlxContext<'inp>>(
  inp: &mut GraphqlxInput<'inp, C>,
) -> PResult<'inp, Location, C> {
  let location = match inp.head()? {
    Some(head) if head.kind() == Kind::Identifier => contextual_keyword(head.text().as_ref())
      .and_then(|keyword| classify_location(keyword, head.span())),
    _ => None,
  };
  match location {
    Some(location) => {
      inp.take();
      Ok(location)
    }
    None => Err(refuse_leaf(
      inp,
      Expectation::Production("a directive location"),
    )),
  }
}

/// Parses a nonempty GraphQLx directive-locations list.
///
/// See the [GraphQL Directive Locations specification](https://spec.graphql.org/draft/#DirectiveLocations).
pub fn directive_locations<'inp, C: GraphqlxContext<'inp>>(
  inp: &mut GraphqlxInput<'inp, C>,
) -> PResult<'inp, DirectiveLocations<SimpleSpan, Vec<Location, C::Alloc>>, C> {
  let start = inp.here()?;
  inp.eat(Kind::Pipe)?;
  let first = location(inp)?;
  let mut locations = list_of(inp, first)?;
  while inp.eat(Kind::Pipe)?.is_some() {
    make_room(inp, &mut locations)?;
    locations.push(location(inp)?);
  }
  Ok(DirectiveLocations::new(inp.since(start), locations))
}

/// A directive definition's tail behind its `directive`, which is at `start`. It stands at `place`.
pub(super) fn directive_after_keyword<'inp, C: GraphqlxContext<'inp>>(
  inp: &mut GraphqlxInput<'inp, C>,
  start: usize,
  place: Place,
) -> PResult<'inp, DirectiveDefinition<C::Slice, SimpleSpan, C::Alloc>, C> {
  take(inp, Kind::At, Expectation::At)?;
  let name = definition_name(inp)?;
  let arguments_definition = eat_arguments_definition(inp)?;
  let directives = eat_schema_directives(inp)?;
  let repeatable = eat_keyword(inp, ContextualKeyword::Repeatable)?.is_some();
  take_keyword(inp, ContextualKeyword::On)?;
  let locations = directive_locations(inp)?;
  let where_clause = eat_where_clause(inp, place)?;
  let span = inp.since(locations.span().start());
  let locations = Constrained::new(span, where_clause, locations);
  Ok(DirectiveDefinition::new(
    inp.since(start),
    name,
    arguments_definition,
    directives,
    repeatable,
    locations,
  ))
}

/// Parses a GraphQLx directive definition.
///
/// GraphQLx accepts its extended type and constant-value forms in directive
/// arguments.
///
/// See the [GraphQL Directive Definition specification](https://spec.graphql.org/draft/#DirectiveDefinition).
pub fn directive_definition<'inp, C: GraphqlxContext<'inp>>(
  inp: &mut GraphqlxInput<'inp, C>,
) -> PResult<'inp, DirectiveDefinition<C::Slice, SimpleSpan, C::Alloc>, C> {
  let start = take_keyword(inp, ContextualKeyword::Directive)?.start();
  directive_after_keyword(inp, start, Place::Mixed)
}

graphqlx_api! {
  /// Parses a GraphQLx directive definition.
  ///
  /// GraphQLx accepts its extended type and constant-value forms in directive
  /// arguments.
  ///
  /// See the [GraphQL Directive Definition specification](https://spec.graphql.org/draft/#DirectiveDefinition).
  S in A, DirectiveDefinition<S, SimpleSpan, A>, directive_definition;
}

impl<A: Allocator + Clone> DirectiveLocations<SimpleSpan, Vec<Location, A>> {
  /// Parses a nonempty GraphQLx directive-locations list.
  ///
  /// See the [GraphQL Directive Locations specification](https://spec.graphql.org/draft/#DirectiveLocations).
  #[inline]
  pub fn graphqlx<'inp, C: GraphqlxContext<'inp, Alloc = A>>(
    inp: &mut GraphqlxInput<'inp, C>,
  ) -> PResult<'inp, Self, C> {
    directive_locations(inp)
  }
}

impl Location {
  /// Parses one GraphQLx directive location.
  ///
  /// See the [GraphQL Directive Locations specification](https://spec.graphql.org/draft/#DirectiveLocations).
  #[inline]
  pub fn graphqlx<'inp, C: GraphqlxContext<'inp>>(
    inp: &mut GraphqlxInput<'inp, C>,
  ) -> PResult<'inp, Self, C> {
    location(inp)
  }
}
