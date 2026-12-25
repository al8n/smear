//! GraphQL SDL type-system definition and document productions.

use super::{
  directive::directive_after_keyword, extension::type_system_extension_after_extend,
  schema::schema_after_keyword, type_definition::eat_type_definition, *,
};

/// Parses a type-system definition if `keyword`, which the caller has seen at the head, begins one.
pub(crate) fn eat_type_system_definition<'inp, C: GraphqlContext<'inp>>(
  inp: &mut GraphqlInput<'inp, C>,
  keyword: ContextualKeyword,
) -> PResult<'inp, Option<TypeSystemDefinition<C::Slice, C::Alloc>>, C> {
  Ok(Some(match keyword {
    ContextualKeyword::Schema => {
      let start = inp.take().start();
      TypeSystemDefinition::Schema(schema_after_keyword(inp, start)?)
    }
    ContextualKeyword::Directive => {
      let start = inp.take().start();
      TypeSystemDefinition::Directive(directive_after_keyword(inp, start)?)
    }
    keyword => match eat_type_definition(inp, keyword)? {
      Some(definition) => TypeSystemDefinition::Type(definition),
      None => return Ok(None),
    },
  }))
}

/// Parses one GraphQL type-system definition, which its contextual keyword tells.
///
/// This production does not consume a description itself; use
/// [`described_type_system_definition`] or
/// [`type_system_definition_or_extension`] for an optional leading description.
///
/// See the [GraphQL Type System Definition specification](https://spec.graphql.org/draft/#TypeSystemDefinition).
pub fn type_system_definition<'inp, C: GraphqlContext<'inp>>(
  inp: &mut GraphqlInput<'inp, C>,
) -> PResult<'inp, TypeSystemDefinition<C::Slice, C::Alloc>, C> {
  if let Some(keyword) = peek_keyword(inp)?
    && let Some(definition) = eat_type_system_definition(inp, keyword)?
  {
    return Ok(definition);
  }
  Err(unexpected(
    inp,
    Expectation::Production("a type-system definition"),
  ))
}

/// Parses a type-system definition with one optional leading description.
///
/// See the [GraphQL Description specification](https://spec.graphql.org/draft/#Description)
/// and [Type System Definition specification](https://spec.graphql.org/draft/#TypeSystemDefinition).
pub fn described_type_system_definition<'inp, C: GraphqlContext<'inp>>(
  inp: &mut GraphqlInput<'inp, C>,
) -> PResult<'inp, DescribedTypeSystemDefinition<C::Slice, C::Alloc>, C> {
  let start = inp.here()?;
  let description = description(inp)?;
  let definition = type_system_definition(inp)?;
  Ok(Described::new(inp.since(start), description, definition))
}

/// Parses a type-system definition or extension.
///
/// A string is a description and commits the next head to a definition; `extend` commits the next
/// head to an extension; a definition's keyword enters its tail directly.
///
/// See the [GraphQL Type System Definition specification](https://spec.graphql.org/draft/#TypeSystemDefinition)
/// and [Type System Extension specification](https://spec.graphql.org/draft/#TypeSystemExtension).
pub fn type_system_definition_or_extension<'inp, C: GraphqlContext<'inp>>(
  inp: &mut GraphqlInput<'inp, C>,
) -> PResult<'inp, TypeSystemDefinitionOrExtension<C::Slice, C::Alloc>, C> {
  if let Some(Kind::InlineString | Kind::BlockString) = inp.peek()? {
    return described_type_system_definition(inp).map(TypeSystemDefinitionOrExtension::Definition);
  }
  let start = inp.here()?;
  match peek_keyword(inp)? {
    Some(ContextualKeyword::Extend) => {
      inp.take();
      return type_system_extension_after_extend(inp, start)
        .map(TypeSystemDefinitionOrExtension::Extension);
    }
    Some(keyword) => {
      if let Some(definition) = eat_type_system_definition(inp, keyword)? {
        let definition = Described::new(inp.since(start), None, definition);
        return Ok(TypeSystemDefinitionOrExtension::Definition(definition));
      }
    }
    None => {}
  }
  Err(unexpected(
    inp,
    Expectation::Production("a type-system definition or an extension"),
  ))
}

/// Parses a nonempty GraphQL type-system document.
///
/// See the [GraphQL Type System Document specification](https://spec.graphql.org/draft/#TypeSystemDocument).
pub fn type_system_document<'inp, C: GraphqlContext<'inp>>(
  inp: &mut GraphqlInput<'inp, C>,
) -> PResult<'inp, TypeSystemDocument<C::Slice, C::Alloc>, C> {
  let start = inp.here()?;
  let mut definitions = list(inp);
  while !inp.is_end()? {
    make_room(inp, &mut definitions)?;
    definitions.push(type_system_definition_or_extension(inp)?);
  }
  if definitions.is_empty() {
    refuse_empty_document(
      inp,
      Expectation::Production("a type-system definition or an extension"),
    )?;
  }
  Ok(TypeSystemDocument::new(inp.since(start), definitions))
}

graphql_api! {
  /// Parses one GraphQL type-system definition.
  ///
  /// See the [GraphQL Type System Definition specification](https://spec.graphql.org/draft/#TypeSystemDefinition).
  S in A, TypeSystemDefinition<S, A>, type_system_definition;

  /// Parses a type-system definition with one optional leading description.
  ///
  /// See the [GraphQL Description specification](https://spec.graphql.org/draft/#Description).
  S in A, Described<TypeSystemDefinition<S, A>, S>, described_type_system_definition;

  /// Parses a type-system definition or extension.
  ///
  /// See the [GraphQL Type System Document specification](https://spec.graphql.org/draft/#TypeSystemDocument).
  S in A, TypeSystemDefinitionOrExtension<S, A>, type_system_definition_or_extension;

  /// Parses a nonempty GraphQL type-system document.
  ///
  /// See the [GraphQL Type System Document specification](https://spec.graphql.org/draft/#TypeSystemDocument).
  S in A, TypeSystemDocument<S, A>, type_system_document;
}
