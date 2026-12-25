//! GraphQL SDL type-system extension productions.

use super::{
  enum_type::eat_enum_values_definition, field::eat_fields_definition, implements::eat_implements,
  input_object::eat_input_fields_definition, union::eat_union_members, *,
};

use crate::type_system::{
  EnumTypeExtensionData, ExtensionDirectives, ExtensionFields, ExtensionInputFields,
  ExtensionMembers, ExtensionOperations, ExtensionValues, InputObjectTypeExtensionData,
  InterfaceTypeExtensionData, ObjectTypeExtensionData, SchemaExtensionData, UnionTypeExtensionData,
};

// Each of these parses the committed tail of an extension behind both of its keywords; `start` is
// where `extend` begins. One that extends nothing is refused at what stands in the extension's
// place.

fn scalar_extension_after_keyword<'inp, C: GraphqlContext<'inp>>(
  inp: &mut GraphqlInput<'inp, C>,
  start: usize,
) -> PResult<'inp, ScalarTypeExtension<C::Slice, C::Alloc>, C> {
  let name = take_name(inp)?;
  match eat_const_directives(inp)? {
    Some(directives) => Ok(ScalarTypeExtension::new(inp.since(start), name, directives)),
    None => Err(unexpected(inp, Expectation::At)),
  }
}

fn directive_extension_after_keyword<'inp, C: GraphqlContext<'inp>>(
  inp: &mut GraphqlInput<'inp, C>,
  start: usize,
) -> PResult<'inp, DirectiveExtension<C::Slice, C::Alloc>, C> {
  take(inp, Kind::At, Expectation::At)?;
  let name = take_name(inp)?;
  match eat_const_directives(inp)? {
    Some(directives) => Ok(DirectiveExtension::new(inp.since(start), name, directives)),
    None => Err(unexpected(inp, Expectation::At)),
  }
}

fn object_extension_after_keyword<'inp, C: GraphqlContext<'inp>>(
  inp: &mut GraphqlInput<'inp, C>,
  start: usize,
) -> PResult<'inp, ObjectTypeExtension<C::Slice, C::Alloc>, C> {
  let name = take_name(inp)?;
  let implements = eat_implements(inp)?;
  let directives = eat_const_directives(inp)?;
  let fields = eat_fields_definition(inp)?;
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

fn interface_extension_after_keyword<'inp, C: GraphqlContext<'inp>>(
  inp: &mut GraphqlInput<'inp, C>,
  start: usize,
) -> PResult<'inp, InterfaceTypeExtension<C::Slice, C::Alloc>, C> {
  let name = take_name(inp)?;
  let implements = eat_implements(inp)?;
  let directives = eat_const_directives(inp)?;
  let fields = eat_fields_definition(inp)?;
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

fn union_extension_after_keyword<'inp, C: GraphqlContext<'inp>>(
  inp: &mut GraphqlInput<'inp, C>,
  start: usize,
) -> PResult<'inp, UnionTypeExtension<C::Slice, C::Alloc>, C> {
  let name = take_name(inp)?;
  let directives = eat_const_directives(inp)?;
  let members = eat_union_members(inp)?;
  let data = match (directives, members) {
    (directives, Some(members)) => {
      UnionTypeExtensionData::Members(ExtensionMembers::new(directives, members))
    }
    (Some(directives), None) => UnionTypeExtensionData::Directives(directives),
    (None, None) => {
      return Err(unexpected(
        inp,
        Expectation::Production("directives or union member types"),
      ));
    }
  };
  Ok(UnionTypeExtension::new(inp.since(start), name, data))
}

fn enum_extension_after_keyword<'inp, C: GraphqlContext<'inp>>(
  inp: &mut GraphqlInput<'inp, C>,
  start: usize,
) -> PResult<'inp, EnumTypeExtension<C::Slice, C::Alloc>, C> {
  let name = take_name(inp)?;
  let directives = eat_const_directives(inp)?;
  let values = eat_enum_values_definition(inp)?;
  let data = match (directives, values) {
    (directives, Some(values)) => {
      EnumTypeExtensionData::Values(ExtensionValues::new(directives, values))
    }
    (Some(directives), None) => EnumTypeExtensionData::Directives(directives),
    (None, None) => {
      return Err(unexpected(
        inp,
        Expectation::Production("directives or an enum values definition"),
      ));
    }
  };
  Ok(EnumTypeExtension::new(inp.since(start), name, data))
}

fn input_object_extension_after_keyword<'inp, C: GraphqlContext<'inp>>(
  inp: &mut GraphqlInput<'inp, C>,
  start: usize,
) -> PResult<'inp, InputObjectTypeExtension<C::Slice, C::Alloc>, C> {
  let name = take_name(inp)?;
  let directives = eat_const_directives(inp)?;
  let fields = eat_input_fields_definition(inp)?;
  let data = match (directives, fields) {
    (directives, Some(fields)) => {
      InputObjectTypeExtensionData::Fields(ExtensionInputFields::new(directives, fields))
    }
    (Some(directives), None) => InputObjectTypeExtensionData::Directives(directives),
    (None, None) => {
      return Err(unexpected(
        inp,
        Expectation::Production("directives or an input fields definition"),
      ));
    }
  };
  Ok(InputObjectTypeExtension::new(inp.since(start), name, data))
}

fn schema_extension_after_keyword<'inp, C: GraphqlContext<'inp>>(
  inp: &mut GraphqlInput<'inp, C>,
  start: usize,
) -> PResult<'inp, SchemaExtension<C::Slice, C::Alloc>, C> {
  let directives = eat_const_directives(inp)?;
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

/// Parses the committed tail of a type extension if `keyword`, which the caller has seen at the
/// head, begins one. `start` is where `extend` begins.
fn eat_type_extension<'inp, C: GraphqlContext<'inp>>(
  inp: &mut GraphqlInput<'inp, C>,
  keyword: ContextualKeyword,
  start: usize,
) -> PResult<'inp, Option<TypeExtension<C::Slice, C::Alloc>>, C> {
  Ok(Some(match keyword {
    ContextualKeyword::Scalar => {
      inp.take();
      TypeExtension::Scalar(scalar_extension_after_keyword(inp, start)?)
    }
    ContextualKeyword::Type => {
      inp.take();
      TypeExtension::Object(object_extension_after_keyword(inp, start)?)
    }
    ContextualKeyword::Interface => {
      inp.take();
      TypeExtension::Interface(interface_extension_after_keyword(inp, start)?)
    }
    ContextualKeyword::Union => {
      inp.take();
      TypeExtension::Union(union_extension_after_keyword(inp, start)?)
    }
    ContextualKeyword::Enum => {
      inp.take();
      TypeExtension::Enum(enum_extension_after_keyword(inp, start)?)
    }
    ContextualKeyword::Input => {
      inp.take();
      TypeExtension::InputObject(input_object_extension_after_keyword(inp, start)?)
    }
    _ => return Ok(None),
  }))
}

/// Parses a type-system extension behind its `extend`, which begins at `start`.
pub(crate) fn type_system_extension_after_extend<'inp, C: GraphqlContext<'inp>>(
  inp: &mut GraphqlInput<'inp, C>,
  start: usize,
) -> PResult<'inp, TypeSystemExtension<C::Slice, C::Alloc>, C> {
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
      if let Some(extension) = eat_type_extension(inp, keyword, start)? {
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

/// Parses `extend` and `keyword`, and gives where the first begins.
fn take_extend<'inp, C: GraphqlContext<'inp>>(
  inp: &mut GraphqlInput<'inp, C>,
  keyword: ContextualKeyword,
) -> PResult<'inp, usize, C> {
  let start = take_keyword(inp, ContextualKeyword::Extend)?.start();
  take_keyword(inp, keyword)?;
  Ok(start)
}

/// Parses a scalar type extension.
///
/// See the [GraphQL Scalar Type Extension specification](https://spec.graphql.org/draft/#ScalarTypeExtension).
pub fn scalar_type_extension<'inp, C: GraphqlContext<'inp>>(
  inp: &mut GraphqlInput<'inp, C>,
) -> PResult<'inp, ScalarTypeExtension<C::Slice, C::Alloc>, C> {
  let start = take_extend(inp, ContextualKeyword::Scalar)?;
  scalar_extension_after_keyword(inp, start)
}

/// Parses an object type extension.
///
/// See the [GraphQL Object Type Extension specification](https://spec.graphql.org/draft/#ObjectTypeExtension).
pub fn object_type_extension<'inp, C: GraphqlContext<'inp>>(
  inp: &mut GraphqlInput<'inp, C>,
) -> PResult<'inp, ObjectTypeExtension<C::Slice, C::Alloc>, C> {
  let start = take_extend(inp, ContextualKeyword::Type)?;
  object_extension_after_keyword(inp, start)
}

/// Parses an interface type extension.
///
/// See the [GraphQL Interface Type Extension specification](https://spec.graphql.org/draft/#InterfaceTypeExtension).
pub fn interface_type_extension<'inp, C: GraphqlContext<'inp>>(
  inp: &mut GraphqlInput<'inp, C>,
) -> PResult<'inp, InterfaceTypeExtension<C::Slice, C::Alloc>, C> {
  let start = take_extend(inp, ContextualKeyword::Interface)?;
  interface_extension_after_keyword(inp, start)
}

/// Parses a union type extension.
///
/// See the [GraphQL Union Type Extension specification](https://spec.graphql.org/draft/#UnionTypeExtension).
pub fn union_type_extension<'inp, C: GraphqlContext<'inp>>(
  inp: &mut GraphqlInput<'inp, C>,
) -> PResult<'inp, UnionTypeExtension<C::Slice, C::Alloc>, C> {
  let start = take_extend(inp, ContextualKeyword::Union)?;
  union_extension_after_keyword(inp, start)
}

/// Parses an enum type extension.
///
/// See the [GraphQL Enum Type Extension specification](https://spec.graphql.org/draft/#EnumTypeExtension).
pub fn enum_type_extension<'inp, C: GraphqlContext<'inp>>(
  inp: &mut GraphqlInput<'inp, C>,
) -> PResult<'inp, EnumTypeExtension<C::Slice, C::Alloc>, C> {
  let start = take_extend(inp, ContextualKeyword::Enum)?;
  enum_extension_after_keyword(inp, start)
}

/// Parses an input object type extension.
///
/// See the [GraphQL Input Object Type Extension specification](https://spec.graphql.org/draft/#InputObjectTypeExtension).
pub fn input_object_type_extension<'inp, C: GraphqlContext<'inp>>(
  inp: &mut GraphqlInput<'inp, C>,
) -> PResult<'inp, InputObjectTypeExtension<C::Slice, C::Alloc>, C> {
  let start = take_extend(inp, ContextualKeyword::Input)?;
  input_object_extension_after_keyword(inp, start)
}

/// Parses a schema extension.
///
/// See the [GraphQL Schema Extension specification](https://spec.graphql.org/draft/#SchemaExtension).
pub fn schema_extension<'inp, C: GraphqlContext<'inp>>(
  inp: &mut GraphqlInput<'inp, C>,
) -> PResult<'inp, SchemaExtension<C::Slice, C::Alloc>, C> {
  let start = take_extend(inp, ContextualKeyword::Schema)?;
  schema_extension_after_keyword(inp, start)
}

/// Parses a directive extension.
///
/// Its directives are mandatory: the grammar gives it no other tail.
/// See the [GraphQL Directive Extension specification](https://spec.graphql.org/draft/#DirectiveExtension).
pub fn directive_extension<'inp, C: GraphqlContext<'inp>>(
  inp: &mut GraphqlInput<'inp, C>,
) -> PResult<'inp, DirectiveExtension<C::Slice, C::Alloc>, C> {
  let start = take_extend(inp, ContextualKeyword::Directive)?;
  directive_extension_after_keyword(inp, start)
}

/// Parses a named type extension, which the keyword behind `extend` tells.
///
/// See the [GraphQL Type Extension specification](https://spec.graphql.org/draft/#TypeExtension).
pub fn type_extension<'inp, C: GraphqlContext<'inp>>(
  inp: &mut GraphqlInput<'inp, C>,
) -> PResult<'inp, TypeExtension<C::Slice, C::Alloc>, C> {
  let start = take_keyword(inp, ContextualKeyword::Extend)?.start();
  if let Some(keyword) = peek_keyword(inp)?
    && let Some(extension) = eat_type_extension(inp, keyword, start)?
  {
    return Ok(extension);
  }
  Err(unexpected(inp, Expectation::Production("a type extension")))
}

/// Parses a schema, directive or named type extension, which the keyword behind `extend` tells.
///
/// See the [GraphQL Type System Extension specification](https://spec.graphql.org/draft/#TypeSystemExtension).
pub fn type_system_extension<'inp, C: GraphqlContext<'inp>>(
  inp: &mut GraphqlInput<'inp, C>,
) -> PResult<'inp, TypeSystemExtension<C::Slice, C::Alloc>, C> {
  let start = take_keyword(inp, ContextualKeyword::Extend)?.start();
  type_system_extension_after_extend(inp, start)
}

graphql_api! {
  /// Parses a scalar type extension.
  ///
  /// See the [GraphQL Scalar Type Extension specification](https://spec.graphql.org/draft/#ScalarTypeExtension).
  S in A, ScalarTypeExtension<S, A>, scalar_type_extension;

  /// Parses an object type extension.
  ///
  /// See the [GraphQL Object Type Extension specification](https://spec.graphql.org/draft/#ObjectTypeExtension).
  S in A, ObjectTypeExtension<S, A>, object_type_extension;

  /// Parses an interface type extension.
  ///
  /// See the [GraphQL Interface Type Extension specification](https://spec.graphql.org/draft/#InterfaceTypeExtension).
  S in A, InterfaceTypeExtension<S, A>, interface_type_extension;

  /// Parses a union type extension.
  ///
  /// See the [GraphQL Union Type Extension specification](https://spec.graphql.org/draft/#UnionTypeExtension).
  S in A, UnionTypeExtension<S, A>, union_type_extension;

  /// Parses an enum type extension.
  ///
  /// See the [GraphQL Enum Type Extension specification](https://spec.graphql.org/draft/#EnumTypeExtension).
  S in A, EnumTypeExtension<S, A>, enum_type_extension;

  /// Parses an input object type extension.
  ///
  /// See the [GraphQL Input Object Type Extension specification](https://spec.graphql.org/draft/#InputObjectTypeExtension).
  S in A, InputObjectTypeExtension<S, A>, input_object_type_extension;

  /// Parses a schema extension.
  ///
  /// See the [GraphQL Schema Extension specification](https://spec.graphql.org/draft/#SchemaExtension).
  S in A, SchemaExtension<S, A>, schema_extension;

  /// Parses a directive extension.
  ///
  /// See the [GraphQL Directive Extension specification](https://spec.graphql.org/draft/#DirectiveExtension).
  S in A, DirectiveExtension<S, A>, directive_extension;

  /// Parses a named type extension.
  ///
  /// See the [GraphQL Type Extension specification](https://spec.graphql.org/draft/#TypeExtension).
  S in A, TypeExtension<S, A>, type_extension;

  /// Parses a schema, directive or named type extension.
  ///
  /// See the [GraphQL Type System Extension specification](https://spec.graphql.org/draft/#TypeSystemExtension).
  S in A, TypeSystemExtension<S, A>, type_system_extension;
}
