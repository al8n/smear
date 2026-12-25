//! GraphQLx named type-definition dispatch.

use super::{
  enum_type::enum_after_keyword, input_object::input_object_after_keyword,
  interface::interface_after_keyword, object::type_after_keyword, scalar::scalar_after_keyword,
  union::union_after_keyword, *,
};

/// Parses the named type definition that `keyword`, the head, begins at `place`. `None` says that it
/// begins none, and then nothing was taken.
#[inline]
pub(super) fn eat_type_definition<'inp, C: GraphqlxContext<'inp>>(
  inp: &mut GraphqlxInput<'inp, C>,
  keyword: ContextualKeyword,
  place: Place,
) -> PResult<'inp, Option<TypeDefinition<C::Slice, SimpleSpan, C::Alloc>>, C> {
  Ok(Some(match keyword {
    ContextualKeyword::Type => {
      let start = inp.take().start();
      type_after_keyword(inp, start, place)?
    }
    ContextualKeyword::Interface => {
      let start = inp.take().start();
      TypeDefinition::Interface(interface_after_keyword(inp, start, place)?)
    }
    ContextualKeyword::Enum => {
      let start = inp.take().start();
      TypeDefinition::Enum(enum_after_keyword(inp, start, place)?)
    }
    ContextualKeyword::Input => {
      let start = inp.take().start();
      TypeDefinition::InputObject(input_object_after_keyword(inp, start, place)?)
    }
    ContextualKeyword::Union => {
      let start = inp.take().start();
      TypeDefinition::Union(union_after_keyword(inp, start, place)?)
    }
    ContextualKeyword::Scalar => {
      let start = inp.take().start();
      TypeDefinition::Scalar(scalar_after_keyword(inp, start, place)?)
    }
    _ => return Ok(None),
  }))
}

/// Parses one GraphQLx named type definition, told by its first token.
///
/// GraphQLx adds generic headers, qualified paths, and `where` clauses to
/// the corresponding GraphQL type-definition forms.
///
/// See the [GraphQL Type Definition specification](https://spec.graphql.org/draft/#TypeDefinition).
pub fn type_definition<'inp, C: GraphqlxContext<'inp>>(
  inp: &mut GraphqlxInput<'inp, C>,
) -> PResult<'inp, TypeDefinition<C::Slice, SimpleSpan, C::Alloc>, C> {
  if let Some(keyword) = peek_keyword(inp)?
    && let Some(definition) = eat_type_definition(inp, keyword, Place::Mixed)?
  {
    return Ok(definition);
  }
  Err(unexpected(
    inp,
    Expectation::Production("a type definition"),
  ))
}

/// Parses one GraphQLx named type definition with an optional description.
///
/// See the [GraphQL Type Definition specification](https://spec.graphql.org/draft/#TypeDefinition).
pub fn described_type_definition<'inp, C: GraphqlxContext<'inp>>(
  inp: &mut GraphqlxInput<'inp, C>,
) -> PResult<'inp, Described<TypeDefinition<C::Slice, SimpleSpan, C::Alloc>, C::Slice>, C> {
  let start = inp.here()?;
  let description = description(inp)?;
  let definition = type_definition(inp)?;
  Ok(Described::new(inp.since(start), description, definition))
}

graphqlx_api! {
  /// Parses one GraphQLx named type definition.
  ///
  /// GraphQLx adds generic headers, qualified paths, and `where` clauses to
  /// the corresponding GraphQL type-definition forms.
  ///
  /// See the [GraphQL Type Definition specification](https://spec.graphql.org/draft/#TypeDefinition).
  S in A, TypeDefinition<S, SimpleSpan, A>, type_definition;

  /// Parses one GraphQLx named type definition with an optional description.
  ///
  /// See the [GraphQL Type Definition specification](https://spec.graphql.org/draft/#TypeDefinition).
  S in A, Described<TypeDefinition<S, SimpleSpan, A>, S>, described_type_definition;
}
