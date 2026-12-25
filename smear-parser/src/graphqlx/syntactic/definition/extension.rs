//! GraphQLx type-system extension productions.

use super::{
  enum_type::eat_enum_values_definition, implements::eat_implements, union::constrained_members, *,
};
use crate::graphqlx::ast::{
  EnumTypeExtensionData, ExtensionDirectives, ExtensionFields, ExtensionMembers,
  ExtensionOperations, ExtensionValues, InputObjectTypeExtensionData, InterfaceTypeExtensionData,
  ObjectTypeExtensionData, ScalarTypeExtensionData, SchemaExtensionData, UnionTypeExtensionData,
};

// Each of these parses the committed tail of an extension behind both of its keywords; `start` is
// where `extend` begins, and `place` where the extension stands. One that extends nothing is refused
// at what stands in the extension's place.

fn scalar_extension_after_keyword<'inp, C: GraphqlxContext<'inp>>(
  inp: &mut GraphqlxInput<'inp, C>,
  start: usize,
) -> PResult<'inp, ScalarTypeExtension<C::Slice, SimpleSpan, C::Alloc>, C> {
  let name = extension_name(inp)?;
  let implements = eat_implements(inp)?;
  let directives = eat_schema_directives(inp)?;
  let data = match (implements, directives) {
    (implements, Some(directives)) => {
      ScalarTypeExtensionData::Directives(ExtensionDirectives::new(implements, directives))
    }
    (Some(implements), None) => ScalarTypeExtensionData::Implements(implements),
    (None, None) => {
      return Err(unexpected(
        inp,
        Expectation::Production("`implements` or directives"),
      ));
    }
  };
  Ok(ScalarTypeExtension::new(inp.since(start), name, data))
}

fn directive_extension_after_keyword<'inp, C: GraphqlxContext<'inp>>(
  inp: &mut GraphqlxInput<'inp, C>,
  start: usize,
) -> PResult<'inp, DirectiveExtension<C::Slice, SimpleSpan, C::Alloc>, C> {
  take(inp, Kind::At, Expectation::At)?;
  let name = extension_name(inp)?;
  match eat_schema_directives(inp)? {
    Some(directives) => Ok(DirectiveExtension::new(inp.since(start), name, directives)),
    None => Err(unexpected(inp, Expectation::At)),
  }
}

fn object_extension_after_keyword<'inp, C: GraphqlxContext<'inp>>(
  inp: &mut GraphqlxInput<'inp, C>,
  start: usize,
  place: Place,
) -> PResult<'inp, ObjectTypeExtension<C::Slice, SimpleSpan, C::Alloc>, C> {
  let name = extension_name(inp)?;
  let implements = eat_implements(inp)?;
  let directives = eat_schema_directives(inp)?;
  let fields = constrained_body(inp, place, fields_definition)?;
  let data = match (implements, directives, fields) {
    (implements, directives, Some(fields)) => {
      ObjectTypeExtensionData::Fields(ExtensionFields::new(implements, directives, fields))
    }
    (implements, Some(directives), None) => {
      ObjectTypeExtensionData::Directives(ExtensionDirectives::new(implements, directives))
    }
    (Some(implements), None, None) => ObjectTypeExtensionData::Implements(implements),
    (None, None, None) => {
      return Err(unexpected(
        inp,
        Expectation::Production("`implements`, directives or a fields definition"),
      ));
    }
  };
  Ok(ObjectTypeExtension::new(inp.since(start), name, data))
}

fn interface_extension_after_keyword<'inp, C: GraphqlxContext<'inp>>(
  inp: &mut GraphqlxInput<'inp, C>,
  start: usize,
  place: Place,
) -> PResult<'inp, InterfaceTypeExtension<C::Slice, SimpleSpan, C::Alloc>, C> {
  let name = extension_name(inp)?;
  let implements = eat_implements(inp)?;
  let directives = eat_schema_directives(inp)?;
  let fields = constrained_body(inp, place, fields_definition)?;
  let data = match (implements, directives, fields) {
    (implements, directives, Some(fields)) => {
      InterfaceTypeExtensionData::Fields(ExtensionFields::new(implements, directives, fields))
    }
    (implements, Some(directives), None) => {
      InterfaceTypeExtensionData::Directives(ExtensionDirectives::new(implements, directives))
    }
    (Some(implements), None, None) => InterfaceTypeExtensionData::Implements(implements),
    (None, None, None) => {
      return Err(unexpected(
        inp,
        Expectation::Production("`implements`, directives or a fields definition"),
      ));
    }
  };
  Ok(InterfaceTypeExtension::new(inp.since(start), name, data))
}

fn union_extension_after_keyword<'inp, C: GraphqlxContext<'inp>>(
  inp: &mut GraphqlxInput<'inp, C>,
  start: usize,
  place: Place,
) -> PResult<'inp, UnionTypeExtension<C::Slice, SimpleSpan, C::Alloc>, C> {
  let name = extension_name(inp)?;
  let implements = eat_implements(inp)?;
  let directives = eat_schema_directives(inp)?;
  let members = constrained_members(inp, place)?;
  let data = match (implements, directives, members) {
    (implements, directives, Some(members)) => {
      UnionTypeExtensionData::Members(ExtensionMembers::new(implements, directives, members))
    }
    (implements, Some(directives), None) => {
      UnionTypeExtensionData::Directives(ExtensionDirectives::new(implements, directives))
    }
    (Some(implements), None, None) => UnionTypeExtensionData::Implements(implements),
    (None, None, None) => {
      return Err(unexpected(
        inp,
        Expectation::Production("`implements`, directives or union member types"),
      ));
    }
  };
  Ok(UnionTypeExtension::new(inp.since(start), name, data))
}

fn enum_extension_after_keyword<'inp, C: GraphqlxContext<'inp>>(
  inp: &mut GraphqlxInput<'inp, C>,
  start: usize,
) -> PResult<'inp, EnumTypeExtension<C::Slice, SimpleSpan, C::Alloc>, C> {
  let name = extension_name(inp)?;
  let implements = eat_implements(inp)?;
  let directives = eat_schema_directives(inp)?;
  let values = eat_enum_values_definition(inp)?;
  let data = match (implements, directives, values) {
    (implements, directives, Some(values)) => {
      EnumTypeExtensionData::Values(ExtensionValues::new(implements, directives, values))
    }
    (implements, Some(directives), None) => {
      EnumTypeExtensionData::Directives(ExtensionDirectives::new(implements, directives))
    }
    (Some(implements), None, None) => EnumTypeExtensionData::Implements(implements),
    (None, None, None) => {
      return Err(unexpected(
        inp,
        Expectation::Production("`implements`, directives or an enum values definition"),
      ));
    }
  };
  Ok(EnumTypeExtension::new(inp.since(start), name, data))
}

fn input_object_extension_after_keyword<'inp, C: GraphqlxContext<'inp>>(
  inp: &mut GraphqlxInput<'inp, C>,
  start: usize,
  place: Place,
) -> PResult<'inp, InputObjectTypeExtension<C::Slice, SimpleSpan, C::Alloc>, C> {
  let name = extension_name(inp)?;
  let implements = eat_implements(inp)?;
  let directives = eat_schema_directives(inp)?;
  let fields = constrained_body(inp, place, input_fields_definition)?;
  let data = match (implements, directives, fields) {
    (implements, directives, Some(fields)) => {
      InputObjectTypeExtensionData::Fields(ExtensionFields::new(implements, directives, fields))
    }
    (implements, Some(directives), None) => {
      InputObjectTypeExtensionData::Directives(ExtensionDirectives::new(implements, directives))
    }
    (Some(implements), None, None) => InputObjectTypeExtensionData::Implements(implements),
    (None, None, None) => {
      return Err(unexpected(
        inp,
        Expectation::Production("`implements`, directives or an input fields definition"),
      ));
    }
  };
  Ok(InputObjectTypeExtension::new(inp.since(start), name, data))
}

fn schema_extension_after_keyword<'inp, C: GraphqlxContext<'inp>>(
  inp: &mut GraphqlxInput<'inp, C>,
  start: usize,
) -> PResult<'inp, SchemaExtension<C::Slice, SimpleSpan, C::Alloc>, C> {
  let directives = eat_schema_directives(inp)?;
  let operations = optional(inp, Kind::LBrace, root_operation_types_definition)?;
  let data = match (directives, operations) {
    (directives, Some(operations)) => {
      SchemaExtensionData::Operations(ExtensionOperations::new(directives, operations))
    }
    (Some(directives), None) => SchemaExtensionData::Directives(directives),
    (None, None) => {
      return Err(unexpected(
        inp,
        Expectation::Production("directives or a root operation types definition"),
      ));
    }
  };
  Ok(SchemaExtension::new(inp.since(start), data))
}

/// Parses the type extension that `keyword`, the head, begins behind an `extend` at `start`. `None`
/// says that it begins none, and then nothing was taken.
fn eat_type_extension<'inp, C: GraphqlxContext<'inp>>(
  inp: &mut GraphqlxInput<'inp, C>,
  keyword: ContextualKeyword,
  start: usize,
  place: Place,
) -> PResult<'inp, Option<TypeExtension<C::Slice, SimpleSpan, C::Alloc>>, C> {
  Ok(Some(match keyword {
    ContextualKeyword::Scalar => {
      inp.take();
      TypeExtension::Scalar(scalar_extension_after_keyword(inp, start)?)
    }
    ContextualKeyword::Type => {
      inp.take();
      TypeExtension::Object(object_extension_after_keyword(inp, start, place)?)
    }
    ContextualKeyword::Interface => {
      inp.take();
      TypeExtension::Interface(interface_extension_after_keyword(inp, start, place)?)
    }
    ContextualKeyword::Union => {
      inp.take();
      TypeExtension::Union(union_extension_after_keyword(inp, start, place)?)
    }
    ContextualKeyword::Enum => {
      inp.take();
      TypeExtension::Enum(enum_extension_after_keyword(inp, start)?)
    }
    ContextualKeyword::Input => {
      inp.take();
      TypeExtension::InputObject(input_object_extension_after_keyword(inp, start, place)?)
    }
    _ => return Ok(None),
  }))
}

/// Parses the committed tail of a type-system extension at `place`, behind an `extend` at `start`.
pub(in crate::graphqlx::syntactic) fn type_system_extension_after_extend<
  'inp,
  C: GraphqlxContext<'inp>,
>(
  inp: &mut GraphqlxInput<'inp, C>,
  start: usize,
  place: Place,
) -> PResult<'inp, TypeSystemExtension<C::Slice, SimpleSpan, C::Alloc>, C> {
  match peek_keyword(inp)? {
    Some(ContextualKeyword::Schema) => {
      inp.take();
      return schema_extension_after_keyword(inp, start).map(TypeSystemExtension::Schema);
    }
    Some(ContextualKeyword::Directive) => {
      inp.take();
      return directive_extension_after_keyword(inp, start).map(TypeSystemExtension::Directive);
    }
    Some(keyword) => {
      if let Some(extension) = eat_type_extension(inp, keyword, start, place)? {
        return Ok(TypeSystemExtension::Type(extension));
      }
    }
    None => {}
  }
  Err(unexpected(
    inp,
    Expectation::Production("a type-system extension"),
  ))
}

/// Takes `extend` and `keyword`, and gives where the first begins.
fn take_extend<'inp, C: GraphqlxContext<'inp>>(
  inp: &mut GraphqlxInput<'inp, C>,
  keyword: ContextualKeyword,
) -> PResult<'inp, usize, C> {
  let start = take_keyword(inp, ContextualKeyword::Extend)?.start();
  take_keyword(inp, keyword)?;
  Ok(start)
}

/// Parses a GraphQLx scalar type extension.
///
/// See the [GraphQL Type System Extension specification](https://spec.graphql.org/draft/#TypeSystemExtension).
pub fn scalar_type_extension<'inp, C: GraphqlxContext<'inp>>(
  inp: &mut GraphqlxInput<'inp, C>,
) -> PResult<'inp, ScalarTypeExtension<C::Slice, SimpleSpan, C::Alloc>, C> {
  let start = take_extend(inp, ContextualKeyword::Scalar)?;
  scalar_extension_after_keyword(inp, start)
}

/// Parses a GraphQLx object type extension.
///
/// GraphQLx adds generic arguments, qualified paths, and `where` clauses.
///
/// See the [GraphQL Type System Extension specification](https://spec.graphql.org/draft/#TypeSystemExtension).
pub fn object_type_extension<'inp, C: GraphqlxContext<'inp>>(
  inp: &mut GraphqlxInput<'inp, C>,
) -> PResult<'inp, ObjectTypeExtension<C::Slice, SimpleSpan, C::Alloc>, C> {
  let start = take_extend(inp, ContextualKeyword::Type)?;
  object_extension_after_keyword(inp, start, Place::Mixed)
}

/// Parses a GraphQLx interface type extension.
///
/// GraphQLx adds generic arguments, qualified paths, and `where` clauses.
///
/// See the [GraphQL Type System Extension specification](https://spec.graphql.org/draft/#TypeSystemExtension).
pub fn interface_type_extension<'inp, C: GraphqlxContext<'inp>>(
  inp: &mut GraphqlxInput<'inp, C>,
) -> PResult<'inp, InterfaceTypeExtension<C::Slice, SimpleSpan, C::Alloc>, C> {
  let start = take_extend(inp, ContextualKeyword::Interface)?;
  interface_extension_after_keyword(inp, start, Place::Mixed)
}

/// Parses a GraphQLx union type extension.
///
/// GraphQLx adds generic arguments, qualified paths, and `where` clauses.
///
/// See the [GraphQL Type System Extension specification](https://spec.graphql.org/draft/#TypeSystemExtension).
pub fn union_type_extension<'inp, C: GraphqlxContext<'inp>>(
  inp: &mut GraphqlxInput<'inp, C>,
) -> PResult<'inp, UnionTypeExtension<C::Slice, SimpleSpan, C::Alloc>, C> {
  let start = take_extend(inp, ContextualKeyword::Union)?;
  union_extension_after_keyword(inp, start, Place::Mixed)
}

/// Parses a GraphQLx enum type extension.
///
/// GraphQLx adds generic arguments, qualified paths, and `where` clauses.
///
/// See the [GraphQL Type System Extension specification](https://spec.graphql.org/draft/#TypeSystemExtension).
pub fn enum_type_extension<'inp, C: GraphqlxContext<'inp>>(
  inp: &mut GraphqlxInput<'inp, C>,
) -> PResult<'inp, EnumTypeExtension<C::Slice, SimpleSpan, C::Alloc>, C> {
  let start = take_extend(inp, ContextualKeyword::Enum)?;
  enum_extension_after_keyword(inp, start)
}

/// Parses a GraphQLx input object type extension.
///
/// GraphQLx adds generic arguments, qualified paths, and `where` clauses.
///
/// See the [GraphQL Type System Extension specification](https://spec.graphql.org/draft/#TypeSystemExtension).
pub fn input_object_type_extension<'inp, C: GraphqlxContext<'inp>>(
  inp: &mut GraphqlxInput<'inp, C>,
) -> PResult<'inp, InputObjectTypeExtension<C::Slice, SimpleSpan, C::Alloc>, C> {
  let start = take_extend(inp, ContextualKeyword::Input)?;
  input_object_extension_after_keyword(inp, start, Place::Mixed)
}

/// Parses a GraphQLx schema extension.
///
/// See the [GraphQL Type System Extension specification](https://spec.graphql.org/draft/#TypeSystemExtension).
pub fn schema_extension<'inp, C: GraphqlxContext<'inp>>(
  inp: &mut GraphqlxInput<'inp, C>,
) -> PResult<'inp, SchemaExtension<C::Slice, SimpleSpan, C::Alloc>, C> {
  let start = take_extend(inp, ContextualKeyword::Schema)?;
  schema_extension_after_keyword(inp, start)
}

/// Parses a GraphQLx directive extension.
///
/// Its directives are mandatory, and its target is a generic-capable extension path.
///
/// See the [GraphQL Directive Extension specification](https://spec.graphql.org/draft/#DirectiveExtension).
pub fn directive_extension<'inp, C: GraphqlxContext<'inp>>(
  inp: &mut GraphqlxInput<'inp, C>,
) -> PResult<'inp, DirectiveExtension<C::Slice, SimpleSpan, C::Alloc>, C> {
  let start = take_extend(inp, ContextualKeyword::Directive)?;
  directive_extension_after_keyword(inp, start)
}

/// Parses a GraphQLx named type extension, told by the token behind its `extend`.
///
/// See the [GraphQL Type System Extension specification](https://spec.graphql.org/draft/#TypeSystemExtension).
pub fn type_extension<'inp, C: GraphqlxContext<'inp>>(
  inp: &mut GraphqlxInput<'inp, C>,
) -> PResult<'inp, TypeExtension<C::Slice, SimpleSpan, C::Alloc>, C> {
  let start = take_keyword(inp, ContextualKeyword::Extend)?.start();
  if let Some(keyword) = peek_keyword(inp)?
    && let Some(extension) = eat_type_extension(inp, keyword, start, Place::Mixed)?
  {
    return Ok(extension);
  }
  Err(unexpected(inp, Expectation::Production("a type extension")))
}

/// Parses a GraphQLx type-system extension, told by the token behind its `extend`.
///
/// See the [GraphQL Type System Extension specification](https://spec.graphql.org/draft/#TypeSystemExtension).
pub fn type_system_extension<'inp, C: GraphqlxContext<'inp>>(
  inp: &mut GraphqlxInput<'inp, C>,
) -> PResult<'inp, TypeSystemExtension<C::Slice, SimpleSpan, C::Alloc>, C> {
  let start = take_keyword(inp, ContextualKeyword::Extend)?.start();
  type_system_extension_after_extend(inp, start, Place::Mixed)
}

graphqlx_api! {
  /// Parses a GraphQLx scalar type extension.
  ///
  /// See the [GraphQL Type System Extension specification](https://spec.graphql.org/draft/#TypeSystemExtension).
  S in A, ScalarTypeExtension<S, SimpleSpan, A>, scalar_type_extension;

  /// Parses a GraphQLx object type extension.
  ///
  /// GraphQLx adds generic arguments, qualified paths, and `where` clauses.
  ///
  /// See the [GraphQL Type System Extension specification](https://spec.graphql.org/draft/#TypeSystemExtension).
  S in A, ObjectTypeExtension<S, SimpleSpan, A>, object_type_extension;

  /// Parses a GraphQLx interface type extension.
  ///
  /// GraphQLx adds generic arguments, qualified paths, and `where` clauses.
  ///
  /// See the [GraphQL Type System Extension specification](https://spec.graphql.org/draft/#TypeSystemExtension).
  S in A, InterfaceTypeExtension<S, SimpleSpan, A>, interface_type_extension;

  /// Parses a GraphQLx union type extension.
  ///
  /// GraphQLx adds generic arguments, qualified paths, and `where` clauses.
  ///
  /// See the [GraphQL Type System Extension specification](https://spec.graphql.org/draft/#TypeSystemExtension).
  S in A, UnionTypeExtension<S, SimpleSpan, A>, union_type_extension;

  /// Parses a GraphQLx enum type extension.
  ///
  /// GraphQLx adds generic arguments, qualified paths, and `where` clauses.
  ///
  /// See the [GraphQL Type System Extension specification](https://spec.graphql.org/draft/#TypeSystemExtension).
  S in A, EnumTypeExtension<S, SimpleSpan, A>, enum_type_extension;

  /// Parses a GraphQLx input object type extension.
  ///
  /// GraphQLx adds generic arguments, qualified paths, and `where` clauses.
  ///
  /// See the [GraphQL Type System Extension specification](https://spec.graphql.org/draft/#TypeSystemExtension).
  S in A, InputObjectTypeExtension<S, SimpleSpan, A>, input_object_type_extension;

  /// Parses a GraphQLx schema extension.
  ///
  /// See the [GraphQL Type System Extension specification](https://spec.graphql.org/draft/#TypeSystemExtension).
  S in A, SchemaExtension<S, SimpleSpan, A>, schema_extension;

  /// Parses a GraphQLx directive extension.
  ///
  /// See the [GraphQL Directive Extension specification](https://spec.graphql.org/draft/#DirectiveExtension).
  S in A, DirectiveExtension<S, SimpleSpan, A>, directive_extension;

  /// Parses a GraphQLx named type extension.
  ///
  /// See the [GraphQL Type System Extension specification](https://spec.graphql.org/draft/#TypeSystemExtension).
  S in A, TypeExtension<S, SimpleSpan, A>, type_extension;

  /// Parses a GraphQLx type-system extension.
  ///
  /// See the [GraphQL Type System Extension specification](https://spec.graphql.org/draft/#TypeSystemExtension).
  S in A, TypeSystemExtension<S, SimpleSpan, A>, type_system_extension;
}
