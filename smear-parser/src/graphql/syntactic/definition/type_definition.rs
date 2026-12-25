//! SDL named type-definition dispatch.

use super::{
  enum_type::enum_after_keyword, input_object::input_object_after_keyword,
  interface::interface_after_keyword, object::object_after_keyword, scalar::scalar_after_keyword,
  union::union_after_keyword, *,
};

/// Parses the committed tail of a named type definition, whose keyword begins at `start`, if
/// `keyword` begins one. The caller has looked at the keyword, and this takes it.
pub(super) fn eat_type_definition<'inp, C: GraphqlContext<'inp>>(
  inp: &mut GraphqlInput<'inp, C>,
  keyword: ContextualKeyword,
) -> PResult<'inp, Option<TypeDefinition<C::Slice, C::Alloc>>, C> {
  Ok(Some(match keyword {
    ContextualKeyword::Scalar => {
      let start = inp.take().start();
      TypeDefinition::Scalar(scalar_after_keyword(inp, start)?)
    }
    ContextualKeyword::Type => {
      let start = inp.take().start();
      TypeDefinition::Object(object_after_keyword(inp, start)?)
    }
    ContextualKeyword::Interface => {
      let start = inp.take().start();
      TypeDefinition::Interface(interface_after_keyword(inp, start)?)
    }
    ContextualKeyword::Union => {
      let start = inp.take().start();
      TypeDefinition::Union(union_after_keyword(inp, start)?)
    }
    ContextualKeyword::Enum => {
      let start = inp.take().start();
      TypeDefinition::Enum(enum_after_keyword(inp, start)?)
    }
    ContextualKeyword::Input => {
      let start = inp.take().start();
      TypeDefinition::InputObject(input_object_after_keyword(inp, start)?)
    }
    _ => return Ok(None),
  }))
}

/// Parses a GraphQL named type definition, which its contextual keyword tells.
///
/// See the [GraphQL Type Definition specification](https://spec.graphql.org/draft/#TypeDefinition).
pub fn type_definition<'inp, C: GraphqlContext<'inp>>(
  inp: &mut GraphqlInput<'inp, C>,
) -> PResult<'inp, TypeDefinition<C::Slice, C::Alloc>, C> {
  if let Some(keyword) = peek_keyword(inp)?
    && let Some(definition) = eat_type_definition(inp, keyword)?
  {
    return Ok(definition);
  }
  Err(unexpected(
    inp,
    Expectation::Production("a type definition"),
  ))
}

/// Parses a type definition with its optional leading description.
///
/// Once a string description is accepted, an invalid following head is a
/// committed type-definition diagnostic.
/// See the [GraphQL Type Definition specification](https://spec.graphql.org/draft/#TypeDefinition).
pub fn described_type_definition<'inp, C: GraphqlContext<'inp>>(
  inp: &mut GraphqlInput<'inp, C>,
) -> PResult<'inp, Described<TypeDefinition<C::Slice, C::Alloc>, C::Slice>, C> {
  let start = inp.here()?;
  let description = description(inp)?;
  let definition = type_definition(inp)?;
  Ok(Described::new(inp.since(start), description, definition))
}

graphql_api! {
  /// Parses a named SDL type definition.
  ///
  /// See the [GraphQL Type Definition specification](https://spec.graphql.org/draft/#TypeDefinition).
  S in A, TypeDefinition<S, A>, type_definition;

  /// Parses a named SDL type definition with its optional description.
  ///
  /// See the [GraphQL Type Definition specification](https://spec.graphql.org/draft/#TypeDefinition).
  S in A, Described<TypeDefinition<S, A>, S>, described_type_definition;
}
