//! GraphQLx-specialized type-system (SDL) AST aliases and enums.
//!
//! The shared type-system carriers retain standard GraphQL structure. This
//! module binds their names to GraphQLx paths and generic wrappers, including
//! the `where` positions supported by the GraphQLx grammar.
//!
//! Scalars, enums, unions and input objects may implement interfaces here, where
//! GraphQL gives them no `implements` clause, so their definitions and extensions
//! bind carriers of GraphQLx's own with an `implements` slot after the name, and
//! the payloads of their extensions are GraphQLx's own as well. A field definition
//! may write a default, and so may an interface, so each binds a carrier of
//! GraphQLx's own too.

use core::alloc::Allocator;
use derive_more::{From, IsVariant, TryUnwrap, Unwrap};
use std::{alloc::Global, boxed::Box};
use tokora::{
  SimpleSpan,
  span::{AsSpan, IntoSpan},
  utils::IntoComponents,
};

use super::{
  ConstDirectives, Constrained, DefaultInputValue, DefaultVec, DefinitionName, Described,
  ExtensionName, Name, OperationType, Type, TypePath, WhereClause,
};
use crate::value::node_traits;

pub use crate::{
  generic::{
    EnumTypeExtensionData, ExtensionMembers, ExtensionValues, InputObjectTypeExtensionData,
    ScalarTypeExtensionData, UnionTypeExtensionData,
  },
  type_system::{
    ExecutableDirectiveLocation, ExtensionDirectives, ExtensionFields, ExtensionOperations,
    InterfaceTypeExtensionData, Location, ObjectTypeExtensionData, SchemaExtensionData,
    TypeSystemDirectiveLocation,
  },
};

/// A GraphQLx list of directive locations.
pub type DirectiveLocations<Span = SimpleSpan, Container = DefaultVec<Location<Span>>> =
  crate::type_system::DirectiveLocations<Location<Span>, Container, Span>;

/// An `implements` clause whose interfaces are generic-capable GraphQLx paths.
pub type ImplementInterfaces<
  S,
  Span = SimpleSpan,
  A = Global,
  Ty = Type<S, Span, A>,
  Container = DefaultVec<TypePath<S, Span, A, Ty>, A>,
> = crate::type_system::ImplementInterfaces<TypePath<S, Span, A, Ty>, Container, Span>;

/// A GraphQLx union-member clause whose members are types: a generic-capable path, a list, and
/// either written with `!`.
///
/// It holds [`Type`], as `TypeGenerics` does, and takes no `Ty`: a member is a type and nothing
/// else, so `S` would name nothing in a clause over another one. A union generic over its type
/// holds [`UnionMemberTypesOf`], the clause over that type.
pub type UnionMemberTypes<
  S,
  Span = SimpleSpan,
  A = Global,
  Container = DefaultVec<Type<S, Span, A>, A>,
> = UnionMemberTypesOf<Type<S, Span, A>, Span, Container>;

/// A union-member clause over any member type `Ty`, which [`UnionTypeDefinition`] and
/// [`UnionTypeExtension`] hold where their `Ty` is not [`Type`]: a consumer that stands a type of
/// its own in for `Ty` builds the clause of a union over it here, from its span and its members.
///
/// [`UnionMemberTypes`] is this clause over [`Type`], the one a parser of this dialect reads, and
/// the name to reach for unless `Ty` is another type.
///
/// ```
/// use smear_parser::graphqlx::ast::{
///   Constrained, DefinitionName, Name, UnionMemberTypesOf, UnionTypeDefinition,
/// };
/// use std::alloc::Global;
/// use tokora::SimpleSpan;
///
/// // A union over a member type of the caller's own, as a GraphQLx-only consumer builds one.
/// let members: UnionMemberTypesOf<u32> =
///   UnionMemberTypesOf::new(SimpleSpan::new(8, 12), std::vec![1, 2]);
/// assert_eq!(members.members(), [1, 2]);
///
/// let at = SimpleSpan::new(6, 7);
/// let name = DefinitionName::new(at, Name::new(at, "U"), None);
/// let union: UnionTypeDefinition<&str, SimpleSpan, Global, u32> = UnionTypeDefinition::new(
///   SimpleSpan::new(0, 12),
///   name,
///   None,
///   None,
///   Some(Constrained::new(SimpleSpan::new(8, 12), None, members)),
///   None,
/// );
/// let clause = union.member_types().expect("the clause");
/// assert_eq!(clause.target().members(), [1, 2]);
/// ```
pub type UnionMemberTypesOf<Ty, Span = SimpleSpan, Container = DefaultVec<Ty>> =
  crate::type_system::UnionMemberTypes<Ty, Container, Span>;

/// Definition of the arguments accepted by a field or directive.
pub type ArgumentsDefinition<
  S,
  Span = SimpleSpan,
  A = Global,
  Ty = Type<S, Span, A>,
  Container = DefaultVec<InputValueDefinition<S, Span, A, Ty>, A>,
> = crate::type_system::ArgumentsDefinition<InputValueDefinition<S, Span, A, Ty>, Container, Span>;

/// A described GraphQLx input value definition.
pub type InputValueDefinition<S, Span = SimpleSpan, A = Global, Ty = Type<S, Span, A>> = Described<
  crate::type_system::InputValueDefinition<
    Name<S, Span>,
    Ty,
    DefaultInputValue<S, Span, A>,
    ConstDirectives<S, Span, A>,
    Span,
  >,
  S,
  Span,
>;

/// A braced collection of GraphQLx input value definitions.
pub type InputFieldsDefinition<
  S,
  Span = SimpleSpan,
  A = Global,
  Ty = Type<S, Span, A>,
  Container = DefaultVec<InputValueDefinition<S, Span, A, Ty>, A>,
> =
  crate::type_system::InputFieldsDefinition<InputValueDefinition<S, Span, A, Ty>, Container, Span>;

/// A described GraphQLx field definition, with a default between its type and its directives.
pub type FieldDefinition<S, Span = SimpleSpan, A = Global, Ty = Type<S, Span, A>> = Described<
  crate::generic::FieldDefinition<
    Name<S, Span>,
    ArgumentsDefinition<S, Span, A, Ty>,
    Ty,
    Box<DefaultInputValue<S, Span, A>, A>,
    ConstDirectives<S, Span, A>,
    Span,
  >,
  S,
  Span,
>;

/// A braced collection of GraphQLx field definitions.
pub type FieldsDefinition<
  S,
  Span = SimpleSpan,
  A = Global,
  Ty = Type<S, Span, A>,
  Container = DefaultVec<FieldDefinition<S, Span, A, Ty>, A>,
> = crate::type_system::FieldsDefinition<FieldDefinition<S, Span, A, Ty>, Container, Span>;

/// A GraphQLx field collection preceded by an optional `where` clause.
pub type ConstrainedFieldsDefinition<S, Span = SimpleSpan, A = Global, Ty = Type<S, Span, A>> =
  Constrained<FieldsDefinition<S, Span, A, Ty>, WhereClause<S, Span, A, Ty>, Span>;

/// A GraphQLx input-field collection preceded by an optional `where` clause.
pub type ConstrainedInputFieldsDefinition<S, Span = SimpleSpan, A = Global, Ty = Type<S, Span, A>> =
  Constrained<InputFieldsDefinition<S, Span, A, Ty>, WhereClause<S, Span, A, Ty>, Span>;

/// A described GraphQLx enum value definition.
pub type EnumValueDefinition<S, Span = SimpleSpan, A = Global> = Described<
  crate::type_system::EnumValueDefinition<Name<S, Span>, ConstDirectives<S, Span, A>, Span>,
  S,
  Span,
>;

/// A braced collection of GraphQLx enum value definitions.
pub type EnumValuesDefinition<
  S,
  Span = SimpleSpan,
  A = Global,
  Container = DefaultVec<EnumValueDefinition<S, Span, A>, A>,
> = crate::type_system::EnumValuesDefinition<EnumValueDefinition<S, Span, A>, Container, Span>;

/// A GraphQLx scalar type definition with optional generic parameters, an
/// optional `implements` clause, an optional `where` clause, and an optional
/// default that ends it.
pub type ScalarTypeDefinition<S, Span = SimpleSpan, A = Global, Ty = Type<S, Span, A>> =
  crate::generic::ScalarTypeDefinition<
    DefinitionName<S, Span, A, Ty>,
    ImplementInterfaces<S, Span, A, Ty>,
    ConstDirectives<S, Span, A>,
    WhereClause<S, Span, A, Ty>,
    Box<DefaultInputValue<S, Span, A>, A>,
    Span,
  >;

/// A described GraphQLx scalar type definition.
pub type DescribedScalarTypeDefinition<S, Span = SimpleSpan, A = Global, Ty = Type<S, Span, A>> =
  Described<ScalarTypeDefinition<S, Span, A, Ty>, S, Span>;

/// A GraphQLx object type definition with generic declaration and optional
/// `where` clause before its fields.
pub type ObjectTypeDefinition<S, Span = SimpleSpan, A = Global, Ty = Type<S, Span, A>> =
  crate::type_system::ObjectTypeDefinition<
    DefinitionName<S, Span, A, Ty>,
    ImplementInterfaces<S, Span, A, Ty>,
    ConstDirectives<S, Span, A>,
    ConstrainedFieldsDefinition<S, Span, A, Ty>,
    Span,
  >;

/// A described GraphQLx object type definition.
pub type DescribedObjectTypeDefinition<S, Span = SimpleSpan, A = Global, Ty = Type<S, Span, A>> =
  Described<ObjectTypeDefinition<S, Span, A, Ty>, S, Span>;

/// A GraphQLx interface type definition with generic declaration, optional
/// `where` clause before its fields, and an optional default that ends it.
pub type InterfaceTypeDefinition<S, Span = SimpleSpan, A = Global, Ty = Type<S, Span, A>> =
  crate::generic::InterfaceTypeDefinition<
    DefinitionName<S, Span, A, Ty>,
    ImplementInterfaces<S, Span, A, Ty>,
    ConstDirectives<S, Span, A>,
    ConstrainedFieldsDefinition<S, Span, A, Ty>,
    Box<DefaultInputValue<S, Span, A>, A>,
    Span,
  >;

/// A described GraphQLx interface type definition.
pub type DescribedInterfaceTypeDefinition<S, Span = SimpleSpan, A = Global, Ty = Type<S, Span, A>> =
  Described<InterfaceTypeDefinition<S, Span, A, Ty>, S, Span>;

/// A GraphQLx union type definition with generic declaration, an optional
/// `implements` clause, an optional `where` clause after its member paths, and
/// an optional default that ends it.
pub type UnionTypeDefinition<S, Span = SimpleSpan, A = Global, Ty = Type<S, Span, A>> =
  crate::generic::UnionTypeDefinition<
    DefinitionName<S, Span, A, Ty>,
    ImplementInterfaces<S, Span, A, Ty>,
    ConstDirectives<S, Span, A>,
    Constrained<UnionMemberTypesOf<Ty, Span, DefaultVec<Ty, A>>, WhereClause<S, Span, A, Ty>, Span>,
    Box<DefaultInputValue<S, Span, A>, A>,
    Span,
  >;

/// A described GraphQLx union type definition.
pub type DescribedUnionTypeDefinition<S, Span = SimpleSpan, A = Global, Ty = Type<S, Span, A>> =
  Described<UnionTypeDefinition<S, Span, A, Ty>, S, Span>;

/// A GraphQLx enum type definition with optional generic parameters, an
/// optional `implements` clause, and an optional default that ends it.
pub type EnumTypeDefinition<S, Span = SimpleSpan, A = Global, Ty = Type<S, Span, A>> =
  crate::generic::EnumTypeDefinition<
    DefinitionName<S, Span, A, Ty>,
    ImplementInterfaces<S, Span, A, Ty>,
    ConstDirectives<S, Span, A>,
    EnumValuesDefinition<S, Span, A>,
    Box<DefaultInputValue<S, Span, A>, A>,
    Span,
  >;

/// A described GraphQLx enum type definition.
pub type DescribedEnumTypeDefinition<S, Span = SimpleSpan, A = Global, Ty = Type<S, Span, A>> =
  Described<EnumTypeDefinition<S, Span, A, Ty>, S, Span>;

/// A GraphQLx input object type definition with generic declaration, an
/// optional `implements` clause, and an optional `where` clause before its input
/// fields.
pub type InputObjectTypeDefinition<S, Span = SimpleSpan, A = Global, Ty = Type<S, Span, A>> =
  crate::generic::InputObjectTypeDefinition<
    DefinitionName<S, Span, A, Ty>,
    ImplementInterfaces<S, Span, A, Ty>,
    ConstDirectives<S, Span, A>,
    ConstrainedInputFieldsDefinition<S, Span, A, Ty>,
    Span,
  >;

/// A described GraphQLx input object type definition.
pub type DescribedInputObjectTypeDefinition<
  S,
  Span = SimpleSpan,
  A = Global,
  Ty = Type<S, Span, A>,
> = Described<InputObjectTypeDefinition<S, Span, A, Ty>, S, Span>;

/// A GraphQLx root operation type definition with a generic-capable path.
pub type RootOperationTypeDefinition<S, Span = SimpleSpan, A = Global, Ty = Type<S, Span, A>> =
  crate::type_system::RootOperationTypeDefinition<
    TypePath<S, Span, A, Ty>,
    OperationType<Span>,
    Span,
  >;

/// A braced collection of GraphQLx root operation type definitions.
pub type RootOperationTypesDefinition<
  S,
  Span = SimpleSpan,
  A = Global,
  Ty = Type<S, Span, A>,
  Container = DefaultVec<RootOperationTypeDefinition<S, Span, A, Ty>, A>,
> = crate::type_system::RootOperationTypesDefinition<
  RootOperationTypeDefinition<S, Span, A, Ty>,
  Container,
  Span,
>;

/// A GraphQLx schema definition.
pub type SchemaDefinition<S, Span = SimpleSpan, A = Global, Ty = Type<S, Span, A>> =
  crate::type_system::SchemaDefinition<
    ConstDirectives<S, Span, A>,
    RootOperationTypesDefinition<S, Span, A, Ty>,
    Span,
  >;

/// A described GraphQLx schema definition.
pub type DescribedSchemaDefinition<S, Span = SimpleSpan, A = Global, Ty = Type<S, Span, A>> =
  Described<SchemaDefinition<S, Span, A, Ty>, S, Span>;

/// A GraphQLx directive definition with generic declaration, optional directives
/// of its own after its arguments, and an optional `where` clause after its
/// directive locations.
pub type DirectiveDefinition<S, Span = SimpleSpan, A = Global, Ty = Type<S, Span, A>> =
  crate::type_system::DirectiveDefinition<
    DefinitionName<S, Span, A, Ty>,
    ArgumentsDefinition<S, Span, A, Ty>,
    ConstDirectives<S, Span, A>,
    Constrained<
      DirectiveLocations<Span, DefaultVec<Location<Span>, A>>,
      WhereClause<S, Span, A, Ty>,
      Span,
    >,
    Span,
  >;

/// A GraphQLx directive extension with a generic-capable extension path.
pub type DirectiveExtension<S, Span = SimpleSpan, A = Global> =
  crate::type_system::DirectiveExtension<
    ExtensionName<S, Span, A>,
    ConstDirectives<S, Span, A>,
    Span,
  >;

/// A GraphQLx scalar type extension with a generic-capable extension path, adding
/// interfaces, directives, or both.
pub type ScalarTypeExtension<S, Span = SimpleSpan, A = Global, Ty = Type<S, Span, A>> =
  crate::generic::ScalarTypeExtension<
    ExtensionName<S, Span, A>,
    ImplementInterfaces<S, Span, A, Ty>,
    ConstDirectives<S, Span, A>,
    Span,
  >;

/// A GraphQLx object type extension with generic arguments and an optional
/// `where` clause before its fields.
pub type ObjectTypeExtension<S, Span = SimpleSpan, A = Global, Ty = Type<S, Span, A>> =
  crate::type_system::ObjectTypeExtension<
    ExtensionName<S, Span, A>,
    ImplementInterfaces<S, Span, A, Ty>,
    ConstDirectives<S, Span, A>,
    ConstrainedFieldsDefinition<S, Span, A, Ty>,
    Span,
  >;

/// A GraphQLx interface type extension with generic arguments and an optional
/// `where` clause before its fields.
pub type InterfaceTypeExtension<S, Span = SimpleSpan, A = Global, Ty = Type<S, Span, A>> =
  crate::type_system::InterfaceTypeExtension<
    ExtensionName<S, Span, A>,
    ImplementInterfaces<S, Span, A, Ty>,
    ConstDirectives<S, Span, A>,
    ConstrainedFieldsDefinition<S, Span, A, Ty>,
    Span,
  >;

/// A GraphQLx union type extension with generic arguments, optional added
/// interfaces, and an optional `where` clause after its member paths.
pub type UnionTypeExtension<S, Span = SimpleSpan, A = Global, Ty = Type<S, Span, A>> =
  crate::generic::UnionTypeExtension<
    ExtensionName<S, Span, A>,
    ImplementInterfaces<S, Span, A, Ty>,
    ConstDirectives<S, Span, A>,
    Constrained<UnionMemberTypesOf<Ty, Span, DefaultVec<Ty, A>>, WhereClause<S, Span, A, Ty>, Span>,
    Span,
  >;

/// A GraphQLx enum type extension with a generic-capable extension path and
/// optional added interfaces.
pub type EnumTypeExtension<S, Span = SimpleSpan, A = Global, Ty = Type<S, Span, A>> =
  crate::generic::EnumTypeExtension<
    ExtensionName<S, Span, A>,
    ImplementInterfaces<S, Span, A, Ty>,
    ConstDirectives<S, Span, A>,
    EnumValuesDefinition<S, Span, A>,
    Span,
  >;

/// A GraphQLx input object type extension with generic arguments, optional added
/// interfaces, and an optional `where` clause before its input fields.
pub type InputObjectTypeExtension<S, Span = SimpleSpan, A = Global, Ty = Type<S, Span, A>> =
  crate::generic::InputObjectTypeExtension<
    ExtensionName<S, Span, A>,
    ImplementInterfaces<S, Span, A, Ty>,
    ConstDirectives<S, Span, A>,
    ConstrainedInputFieldsDefinition<S, Span, A, Ty>,
    Span,
  >;

/// A GraphQLx schema extension.
pub type SchemaExtension<S, Span = SimpleSpan, A = Global, Ty = Type<S, Span, A>> =
  crate::type_system::SchemaExtension<
    ConstDirectives<S, Span, A>,
    RootOperationTypesDefinition<S, Span, A, Ty>,
    Span,
  >;

/// A GraphQLx named type definition.
#[derive(From, IsVariant, TryUnwrap, Unwrap)]
#[unwrap(ref, ref_mut)]
#[try_unwrap(ref, ref_mut)]
#[non_exhaustive]
pub enum TypeDefinition<S, Span = SimpleSpan, A: Allocator = Global, Ty = Type<S, Span, A>> {
  /// A scalar type definition.
  Scalar(ScalarTypeDefinition<S, Span, A, Ty>),
  /// An object type definition.
  Object(ObjectTypeDefinition<S, Span, A, Ty>),
  /// An interface type definition.
  Interface(InterfaceTypeDefinition<S, Span, A, Ty>),
  /// A union type definition.
  Union(UnionTypeDefinition<S, Span, A, Ty>),
  /// An enum type definition.
  Enum(EnumTypeDefinition<S, Span, A, Ty>),
  /// An input object type definition.
  InputObject(InputObjectTypeDefinition<S, Span, A, Ty>),
  /// A type alias, `type Name = Type`.
  Alias(Box<TypeAliasDefinition<S, Span, A, Ty>, A>),
}

node_traits!(
  TypeDefinition<S, Span, A, Ty>,
  [S, Span, Ty] in A,
  [Debug, Clone, PartialEq, Eq],
  { enum Scalar, Object, Interface, Union, Enum, InputObject, Alias }
);

impl<S, Span, A: Allocator, Ty> TypeDefinition<S, Span, A, Ty> {
  /// Returns the complete type-definition span.
  #[inline]
  pub fn span(&self) -> &Span {
    match self {
      Self::Scalar(value) => value.span(),
      Self::Object(value) => value.span(),
      Self::Interface(value) => value.span(),
      Self::Union(value) => value.span(),
      Self::Enum(value) => value.span(),
      Self::InputObject(value) => value.span(),
      Self::Alias(value) => value.span(),
    }
  }
}

impl<S, Span, A: Allocator, Ty> AsSpan<Span> for TypeDefinition<S, Span, A, Ty> {
  #[inline]
  fn as_span(&self) -> &Span {
    self.span()
  }
}

impl<S, Span, A: Allocator, Ty> IntoSpan<Span> for TypeDefinition<S, Span, A, Ty> {
  #[inline]
  fn into_span(self) -> Span {
    match self {
      Self::Scalar(value) => value.into_span(),
      Self::Object(value) => value.into_span(),
      Self::Interface(value) => value.into_span(),
      Self::Union(value) => value.into_span(),
      Self::Enum(value) => value.into_span(),
      Self::InputObject(value) => value.into_span(),
      Self::Alias(value) => value.into_span(),
    }
  }
}

/// A type alias, `type Name TypeParams? = Type WhereClause?`: a name for a type, which its
/// parameters and its `where` clause may constrain. Its description is the [`Described`] around
/// the definition.
pub struct TypeAliasDefinition<S, Span = SimpleSpan, A: Allocator = Global, Ty = Type<S, Span, A>> {
  span: Span,
  name: DefinitionName<S, Span, A, Ty>,
  ty: Ty,
  where_clause: Option<WhereClause<S, Span, A, Ty>>,
}

node_traits!(
  TypeAliasDefinition<S, Span, A, Ty>,
  [S, Span, Ty] in A,
  [Debug, Clone, PartialEq, Eq],
  { struct TypeAliasDefinition: span, name, ty, where_clause }
);

impl<S, Span, A: Allocator, Ty> TypeAliasDefinition<S, Span, A, Ty> {
  /// Creates a type alias from its complete span, its name with its parameters, its type and its
  /// `where` clause.
  #[inline]
  pub const fn new(
    span: Span,
    name: DefinitionName<S, Span, A, Ty>,
    ty: Ty,
    where_clause: Option<WhereClause<S, Span, A, Ty>>,
  ) -> Self {
    Self {
      span,
      name,
      ty,
      where_clause,
    }
  }

  /// Returns the complete alias span, from its `type` to its type's or its clause's end.
  #[inline]
  pub const fn span(&self) -> &Span {
    &self.span
  }

  /// Returns the alias's name, with its type parameters.
  #[inline]
  pub const fn name(&self) -> &DefinitionName<S, Span, A, Ty> {
    &self.name
  }

  /// Returns the type the alias names.
  #[inline]
  pub const fn ty(&self) -> &Ty {
    &self.ty
  }

  /// Returns the alias's `where` clause, if one is written.
  #[inline]
  pub const fn where_clause(&self) -> Option<&WhereClause<S, Span, A, Ty>> {
    self.where_clause.as_ref()
  }
}

impl<S, Span, A: Allocator, Ty> AsSpan<Span> for TypeAliasDefinition<S, Span, A, Ty> {
  #[inline]
  fn as_span(&self) -> &Span {
    self.span()
  }
}

impl<S, Span, A: Allocator, Ty> IntoSpan<Span> for TypeAliasDefinition<S, Span, A, Ty> {
  #[inline]
  fn into_span(self) -> Span {
    self.span
  }
}

/// `TypeAliasDefinition` taken apart: every field, in the order it is written.
pub struct TypeAliasDefinitionComponents<S, Span, A: Allocator, Ty> {
  /// The complete alias span, from its `type` to its type's or its clause's end.
  pub span: Span,
  /// The alias's name, with its type parameters.
  pub name: DefinitionName<S, Span, A, Ty>,
  /// The type the alias names.
  pub ty: Ty,
  /// The alias's `where` clause, if one is written.
  pub where_clause: Option<WhereClause<S, Span, A, Ty>>,
}

node_traits!(
  TypeAliasDefinitionComponents<S, Span, A, Ty>,
  [S, Span, Ty] in A,
  [Debug, Clone, PartialEq, Eq],
  { struct TypeAliasDefinitionComponents: span, name, ty, where_clause }
);

impl<S, Span, A: Allocator, Ty> IntoComponents for TypeAliasDefinition<S, Span, A, Ty> {
  type Components = TypeAliasDefinitionComponents<S, Span, A, Ty>;

  #[inline]
  fn into_components(self) -> Self::Components {
    TypeAliasDefinitionComponents {
      span: self.span,
      name: self.name,
      ty: self.ty,
      where_clause: self.where_clause,
    }
  }
}

/// A GraphQLx named type extension.
pub type TypeExtension<S, Span = SimpleSpan, A = Global, Ty = Type<S, Span, A>> =
  crate::type_system::TypeExtension<
    ScalarTypeExtension<S, Span, A, Ty>,
    ObjectTypeExtension<S, Span, A, Ty>,
    InterfaceTypeExtension<S, Span, A, Ty>,
    UnionTypeExtension<S, Span, A, Ty>,
    EnumTypeExtension<S, Span, A, Ty>,
    InputObjectTypeExtension<S, Span, A, Ty>,
  >;

/// A GraphQLx type-system definition: a named type, directive, or schema.
pub type TypeSystemDefinition<S, Span = SimpleSpan, A = Global, Ty = Type<S, Span, A>> =
  crate::type_system::TypeSystemDefinition<
    TypeDefinition<S, Span, A, Ty>,
    DirectiveDefinition<S, Span, A, Ty>,
    SchemaDefinition<S, Span, A, Ty>,
  >;

/// A described GraphQLx type-system definition.
pub type DescribedTypeSystemDefinition<S, Span = SimpleSpan, A = Global, Ty = Type<S, Span, A>> =
  Described<TypeSystemDefinition<S, Span, A, Ty>, S, Span>;

/// A GraphQLx type-system extension: a named type, directive, or schema extension.
pub type TypeSystemExtension<S, Span = SimpleSpan, A = Global, Ty = Type<S, Span, A>> =
  crate::type_system::TypeSystemExtension<
    TypeExtension<S, Span, A, Ty>,
    DirectiveExtension<S, Span, A>,
    SchemaExtension<S, Span, A, Ty>,
  >;

/// A described GraphQLx type-system definition or a type-system extension.
pub type TypeSystemDefinitionOrExtension<S, Span = SimpleSpan, A = Global, Ty = Type<S, Span, A>> =
  crate::type_system::TypeSystemDefinitionOrExtension<
    DescribedTypeSystemDefinition<S, Span, A, Ty>,
    TypeSystemExtension<S, Span, A, Ty>,
  >;
