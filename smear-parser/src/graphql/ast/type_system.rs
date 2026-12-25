//! GraphQL-specialized type-system (SDL) AST node aliases.
//!
//! The shared type-system carriers live at crate level. This module binds them
//! to GraphQL names, types, constant values, directives, and operation kinds.
//! [`TypeDefinition`] remains a concrete, exhaustively matchable GraphQL enum.

use core::alloc::Allocator;
use derive_more::{From, IsVariant, TryUnwrap, Unwrap};
use std::alloc::Global;
use tokora::{
  SimpleSpan as Span,
  span::{AsSpan, IntoSpan},
};

use super::{
  ConstDirectives, DefaultInputValue, DefaultVec, Described, ExecutableDefinition, Name,
  OperationType, Type,
};
use crate::value::node_traits;

pub use crate::type_system::{
  DirectiveLocations, EnumTypeExtensionData, ExecutableDirectiveLocation, ExtensionDirectives,
  ExtensionFields, ExtensionInputFields, ExtensionMembers, ExtensionOperations, ExtensionValues,
  ImplementInterfaces, InputObjectTypeExtensionData, InterfaceTypeExtensionData, Location,
  ObjectTypeExtensionData, SchemaExtensionData, TypeSystemDirectiveLocation, UnionMemberTypes,
  UnionTypeExtensionData,
};

/// Definition of the arguments accepted by a field or directive
/// (`( InputValueDefinition+ )`).
pub type ArgumentsDefinition<S, A = Global, Ty = Type<Name<S>, A>> =
  crate::type_system::ArgumentsDefinition<
    InputValueDefinition<S, A, Ty>,
    DefaultVec<InputValueDefinition<S, A, Ty>, A>,
  >;

/// Input value definition (an input object field or a field/directive argument),
/// carrying an optional leading description
/// (`Description? Name ':' Type DefaultValue? Directives?`).
pub type InputValueDefinition<S, A = Global, Ty = Type<Name<S>, A>> = Described<
  crate::type_system::InputValueDefinition<
    Name<S>,
    Ty,
    DefaultInputValue<S, A>,
    ConstDirectives<S, A>,
  >,
  S,
>;

/// List of input field definitions for an input object type
/// (`{ InputValueDefinition+ }`).
pub type InputFieldsDefinition<S, A = Global, Ty = Type<Name<S>, A>> =
  crate::type_system::InputFieldsDefinition<
    InputValueDefinition<S, A, Ty>,
    DefaultVec<InputValueDefinition<S, A, Ty>, A>,
  >;

/// Field definition in an object or interface type, carrying an optional leading
/// description (`Description? Name ArgumentsDefinition? ':' Type Directives?`).
pub type FieldDefinition<S, A = Global, Ty = Type<Name<S>, A>> = Described<
  crate::type_system::FieldDefinition<
    Name<S>,
    ArgumentsDefinition<S, A, Ty>,
    Ty,
    ConstDirectives<S, A>,
  >,
  S,
>;

/// List of field definitions for an object or interface type
/// (`{ FieldDefinition+ }`).
pub type FieldsDefinition<S, A = Global, Ty = Type<Name<S>, A>> =
  crate::type_system::FieldsDefinition<
    FieldDefinition<S, A, Ty>,
    DefaultVec<FieldDefinition<S, A, Ty>, A>,
  >;

/// Scalar type definition (`scalar Name Directives?`).
pub type ScalarTypeDefinition<S, A = Global> =
  crate::type_system::ScalarTypeDefinition<Name<S>, ConstDirectives<S, A>>;

/// Scalar type definition with an optional leading description.
pub type DescribedScalarTypeDefinition<S, A = Global> = Described<ScalarTypeDefinition<S, A>, S>;

/// Object type definition
/// (`type Name ImplementsInterfaces? Directives? FieldsDefinition?`).
pub type ObjectTypeDefinition<S, A = Global, Ty = Type<Name<S>, A>> =
  crate::type_system::ObjectTypeDefinition<
    Name<S>,
    ImplementInterfaces<Name<S>, DefaultVec<Name<S>, A>>,
    ConstDirectives<S, A>,
    FieldsDefinition<S, A, Ty>,
  >;

/// Object type definition with an optional leading description.
pub type DescribedObjectTypeDefinition<S, A = Global, Ty = Type<Name<S>, A>> =
  Described<ObjectTypeDefinition<S, A, Ty>, S>;

/// Interface type definition
/// (`interface Name ImplementsInterfaces? Directives? FieldsDefinition?`).
pub type InterfaceTypeDefinition<S, A = Global, Ty = Type<Name<S>, A>> =
  crate::type_system::InterfaceTypeDefinition<
    Name<S>,
    ImplementInterfaces<Name<S>, DefaultVec<Name<S>, A>>,
    ConstDirectives<S, A>,
    FieldsDefinition<S, A, Ty>,
  >;

/// Interface type definition with an optional leading description.
pub type DescribedInterfaceTypeDefinition<S, A = Global, Ty = Type<Name<S>, A>> =
  Described<InterfaceTypeDefinition<S, A, Ty>, S>;

/// Union type definition (`union Name Directives? UnionMemberTypes?`).
pub type UnionTypeDefinition<S, A = Global> = crate::type_system::UnionTypeDefinition<
  Name<S>,
  ConstDirectives<S, A>,
  UnionMemberTypes<Name<S>, DefaultVec<Name<S>, A>>,
>;

/// Union type definition with an optional leading description.
pub type DescribedUnionTypeDefinition<S, A = Global> = Described<UnionTypeDefinition<S, A>, S>;

/// Enum value definition, carrying an optional leading description
/// (`Description? EnumValue Directives?`).
pub type EnumValueDefinition<S, A = Global> =
  Described<crate::type_system::EnumValueDefinition<Name<S>, ConstDirectives<S, A>>, S>;

/// List of enum value definitions (`{ EnumValueDefinition+ }`).
pub type EnumValuesDefinition<S, A = Global> = crate::type_system::EnumValuesDefinition<
  EnumValueDefinition<S, A>,
  DefaultVec<EnumValueDefinition<S, A>, A>,
>;

/// Enum type definition (`enum Name Directives? EnumValuesDefinition?`).
pub type EnumTypeDefinition<S, A = Global> = crate::type_system::EnumTypeDefinition<
  Name<S>,
  ConstDirectives<S, A>,
  EnumValuesDefinition<S, A>,
>;

/// Enum type definition with an optional leading description.
pub type DescribedEnumTypeDefinition<S, A = Global> = Described<EnumTypeDefinition<S, A>, S>;

/// Input object type definition (`input Name Directives? InputFieldsDefinition?`).
pub type InputObjectTypeDefinition<S, A = Global, Ty = Type<Name<S>, A>> =
  crate::type_system::InputObjectTypeDefinition<
    Name<S>,
    ConstDirectives<S, A>,
    InputFieldsDefinition<S, A, Ty>,
  >;

/// Input object type definition with an optional leading description.
pub type DescribedInputObjectTypeDefinition<S, A = Global, Ty = Type<Name<S>, A>> =
  Described<InputObjectTypeDefinition<S, A, Ty>, S>;

/// Scalar type extension (`extend scalar Name Directives`).
pub type ScalarTypeExtension<S, A = Global> =
  crate::type_system::ScalarTypeExtension<Name<S>, ConstDirectives<S, A>>;

/// Object type extension (`extend type Name` plus a nonempty extension payload).
pub type ObjectTypeExtension<S, A = Global, Ty = Type<Name<S>, A>> =
  crate::type_system::ObjectTypeExtension<
    Name<S>,
    ImplementInterfaces<Name<S>, DefaultVec<Name<S>, A>>,
    ConstDirectives<S, A>,
    FieldsDefinition<S, A, Ty>,
  >;

/// Interface type extension (`extend interface Name` plus a nonempty extension payload).
pub type InterfaceTypeExtension<S, A = Global, Ty = Type<Name<S>, A>> =
  crate::type_system::InterfaceTypeExtension<
    Name<S>,
    ImplementInterfaces<Name<S>, DefaultVec<Name<S>, A>>,
    ConstDirectives<S, A>,
    FieldsDefinition<S, A, Ty>,
  >;

/// Union type extension (`extend union Name` plus directives or member types).
pub type UnionTypeExtension<S, A = Global> = crate::type_system::UnionTypeExtension<
  Name<S>,
  ConstDirectives<S, A>,
  UnionMemberTypes<Name<S>, DefaultVec<Name<S>, A>>,
>;

/// Enum type extension (`extend enum Name` plus directives or values).
pub type EnumTypeExtension<S, A = Global> =
  crate::type_system::EnumTypeExtension<Name<S>, ConstDirectives<S, A>, EnumValuesDefinition<S, A>>;

/// Input object type extension (`extend input Name` plus directives or fields).
pub type InputObjectTypeExtension<S, A = Global, Ty = Type<Name<S>, A>> =
  crate::type_system::InputObjectTypeExtension<
    Name<S>,
    ConstDirectives<S, A>,
    InputFieldsDefinition<S, A, Ty>,
  >;

/// Directive definition
/// (`directive '@' Name ArgumentsDefinition? Directives? repeatable? 'on' DirectiveLocations`).
pub type DirectiveDefinition<S, A = Global, Ty = Type<Name<S>, A>> =
  crate::type_system::DirectiveDefinition<
    Name<S>,
    ArgumentsDefinition<S, A, Ty>,
    ConstDirectives<S, A>,
    DirectiveLocations<Location, DefaultVec<Location, A>>,
  >;

/// Directive extension (`extend directive '@' Name Directives`).
pub type DirectiveExtension<S, A = Global> =
  crate::type_system::DirectiveExtension<Name<S>, ConstDirectives<S, A>>;

/// Root operation type definition (`OperationType ':' Name`).
pub type RootOperationTypeDefinition<S> =
  crate::type_system::RootOperationTypeDefinition<Name<S>, OperationType>;

/// List of root operation type definitions for a schema
/// (`{ RootOperationTypeDefinition+ }`).
pub type RootOperationTypesDefinition<S, A = Global> =
  crate::type_system::RootOperationTypesDefinition<
    RootOperationTypeDefinition<S>,
    DefaultVec<RootOperationTypeDefinition<S>, A>,
  >;

/// Schema definition (`schema Directives? RootOperationTypesDefinition`).
pub type SchemaDefinition<S, A = Global> =
  crate::type_system::SchemaDefinition<ConstDirectives<S, A>, RootOperationTypesDefinition<S, A>>;

/// Schema definition with an optional leading description.
pub type DescribedSchemaDefinition<S, A = Global> = Described<SchemaDefinition<S, A>, S>;

/// A GraphQL type definition — one of the six named type-system shapes.
#[derive(From, Unwrap, IsVariant, TryUnwrap)]
#[unwrap(ref, ref_mut)]
#[try_unwrap(ref, ref_mut)]
pub enum TypeDefinition<S, A: Allocator = Global, Ty = Type<Name<S>, A>> {
  /// The scalar type definition.
  Scalar(ScalarTypeDefinition<S, A>),
  /// The object type definition.
  Object(ObjectTypeDefinition<S, A, Ty>),
  /// The interface type definition.
  Interface(InterfaceTypeDefinition<S, A, Ty>),
  /// The union type definition.
  Union(UnionTypeDefinition<S, A>),
  /// The enum type definition.
  Enum(EnumTypeDefinition<S, A>),
  /// The input object type definition.
  InputObject(InputObjectTypeDefinition<S, A, Ty>),
}

node_traits!(
  TypeDefinition<S, A, Ty>,
  [S, Ty] in A,
  [Debug, Clone, PartialEq, Eq],
  { enum Scalar, Object, Interface, Union, Enum, InputObject }
);

impl<S, A: Allocator, Ty> AsSpan<Span> for TypeDefinition<S, A, Ty> {
  #[inline]
  fn as_span(&self) -> &Span {
    self.span()
  }
}

impl<S, A: Allocator, Ty> IntoSpan<Span> for TypeDefinition<S, A, Ty> {
  #[inline]
  fn into_span(self) -> Span {
    match self {
      Self::Scalar(value) => value.into_span(),
      Self::Object(value) => value.into_span(),
      Self::Interface(value) => value.into_span(),
      Self::Union(value) => value.into_span(),
      Self::Enum(value) => value.into_span(),
      Self::InputObject(value) => value.into_span(),
    }
  }
}

impl<S, A: Allocator, Ty> TypeDefinition<S, A, Ty> {
  /// Returns the span of the type definition.
  #[inline]
  pub const fn span(&self) -> &Span {
    match self {
      Self::Scalar(value) => value.span(),
      Self::Object(value) => value.span(),
      Self::Interface(value) => value.span(),
      Self::Union(value) => value.span(),
      Self::Enum(value) => value.span(),
      Self::InputObject(value) => value.span(),
    }
  }
}

/// A GraphQL type extension — one of the six named type-system extension shapes.
pub type TypeExtension<S, A = Global, Ty = Type<Name<S>, A>> = crate::type_system::TypeExtension<
  ScalarTypeExtension<S, A>,
  ObjectTypeExtension<S, A, Ty>,
  InterfaceTypeExtension<S, A, Ty>,
  UnionTypeExtension<S, A>,
  EnumTypeExtension<S, A>,
  InputObjectTypeExtension<S, A, Ty>,
>;

/// Schema extension (`extend schema` plus directives or root operation types).
pub type SchemaExtension<S, A = Global> =
  crate::type_system::SchemaExtension<ConstDirectives<S, A>, RootOperationTypesDefinition<S, A>>;

/// Type-system definition: a named type, directive, or schema definition.
pub type TypeSystemDefinition<S, A = Global, Ty = Type<Name<S>, A>> =
  crate::type_system::TypeSystemDefinition<
    TypeDefinition<S, A, Ty>,
    DirectiveDefinition<S, A, Ty>,
    SchemaDefinition<S, A>,
  >;

/// Type-system definition with one optional leading description.
pub type DescribedTypeSystemDefinition<S, A = Global, Ty = Type<Name<S>, A>> =
  Described<TypeSystemDefinition<S, A, Ty>, S>;

/// Type-system extension: a named type, directive, or schema extension.
pub type TypeSystemExtension<S, A = Global, Ty = Type<Name<S>, A>> =
  crate::type_system::TypeSystemExtension<
    TypeExtension<S, A, Ty>,
    DirectiveExtension<S, A>,
    SchemaExtension<S, A>,
  >;

/// A type-system definition (with optional description) or extension.
pub type TypeSystemDefinitionOrExtension<S, A = Global, Ty = Type<Name<S>, A>> =
  crate::type_system::TypeSystemDefinitionOrExtension<
    DescribedTypeSystemDefinition<S, A, Ty>,
    TypeSystemExtension<S, A, Ty>,
  >;

/// A nonempty GraphQL type-system document.
pub type TypeSystemDocument<S, A = Global, Ty = Type<Name<S>, A>> = crate::executable::Document<
  TypeSystemDefinitionOrExtension<S, A, Ty>,
  Span,
  DefaultVec<TypeSystemDefinitionOrExtension<S, A, Ty>, A>,
>;

/// A GraphQL definition: either a type-system or executable definition.
pub type Definition<S, A = Global, Ty = Type<Name<S>, A>> =
  crate::executable::Definition<TypeSystemDefinition<S, A, Ty>, ExecutableDefinition<S, A, Ty>>;

/// A GraphQL definition with an optional leading description.
///
/// Every keyworded definition carries one, executable and type-system alike. The
/// shorthand `OperationDefinition : SelectionSet` is the one alternative that
/// does not.
pub type DescribedDefinition<S, A = Global, Ty = Type<Name<S>, A>> =
  Described<Definition<S, A, Ty>, S>;

/// A GraphQL definition with an optional description, or a type-system extension.
pub type DefinitionOrExtension<S, A = Global, Ty = Type<Name<S>, A>> =
  crate::executable::DefinitionOrExtension<
    DescribedDefinition<S, A, Ty>,
    TypeSystemExtension<S, A, Ty>,
  >;

/// A nonempty full GraphQL document.
///
/// Its entries may be executable definitions, type-system definitions, or
/// type-system extensions. Descriptions belong to definitions of either family;
/// a type-system extension never carries one.
pub type Document<S, A = Global, Ty = Type<Name<S>, A>> = crate::executable::Document<
  DefinitionOrExtension<S, A, Ty>,
  Span,
  DefaultVec<DefinitionOrExtension<S, A, Ty>, A>,
>;
