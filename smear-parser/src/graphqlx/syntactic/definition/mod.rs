//! GraphQLx SDL definition productions.
//!
//! The module mirrors the standard GraphQL SDL surface while binding every
//! name-bearing position to GraphQLx paths and generic carriers. A definition's
//! and an extension's keyword is read once before its committed tail. A head that begins nothing
//! stays.

use core::alloc::Allocator;
use std::{boxed::Box, vec::Vec};

use smear_lexer::{
  graphqlx::{
    ContextualKeyword,
    syntactic::{SyntacticToken, SyntacticTokenKind as Kind},
  },
  tk::{PResult, ParseAttempt, punct::Pair},
};
use tokora::{
  SimpleSpan,
  punct::{Brace, Paren},
  span::AsSpan,
};

use super::{
  GraphqlxContext, GraphqlxInput,
  directive::eat_schema_directives,
  eat_keyword,
  generic::{Place, definition_name, eat_where_clause, extension_name, type_path},
  graphqlx_api, name_at_head, peek_keyword, refuse_empty, refuse_empty_document, refuse_leaf, take,
  take_keyword, take_name,
  ty::ty,
  unexpected,
  value::{
    eat_string, refuse_expression_after, schema_default_value, schema_item_value_at, schema_value,
  },
};
use crate::{
  combinator::{Enclosed, enclosed, list, list_of, make_room},
  generic::FieldDefinition as FieldDefinitionCore,
  graphqlx::{
    ast::{
      ArgumentsDefinition, ConstDefinition, Constrained, DefaultInputValue, DefinitionName,
      Described, DescribedTypeSystemDefinition, DirectiveDefinition, DirectiveExtension,
      DirectiveLocations, EnumTypeDefinition, EnumTypeExtension, EnumValueDefinition,
      EnumValuesDefinition, FieldDefinition, FieldsDefinition, ImplementInterfaces,
      InputFieldsDefinition, InputObjectTypeDefinition, InputObjectTypeExtension,
      InputValueDefinition, InterfaceTypeDefinition, InterfaceTypeExtension, Location, Name,
      ObjectTypeDefinition, ObjectTypeExtension, OperationType, RootOperationTypeDefinition,
      RootOperationTypesDefinition, ScalarTypeDefinition, ScalarTypeExtension, SchemaDefinition,
      SchemaExtension, StringValue, TypeAliasDefinition, TypeDefinition, TypeExtension,
      TypeSystemDefinition, TypeSystemDefinitionOrExtension, TypeSystemDocument,
      TypeSystemExtension, UnionMemberTypes, UnionTypeDefinition, UnionTypeExtension, WhereClause,
    },
    error::Expectation,
  },
  type_system::{
    EnumValueDefinition as EnumValueDefinitionCore, ExecutableDirectiveLocation,
    InputValueDefinition as InputValueDefinitionCore, TypeSystemDirectiveLocation,
  },
};

mod support;
use support::*;

mod description;
pub use description::description;

mod input_value;
pub use input_value::input_value_definition;

mod arguments;
pub use arguments::{arguments_definition, try_arguments_definition};

mod field;
pub use field::{field_definition, fields_definition, try_fields_definition};

mod implements;
pub use implements::{implements, try_implements};

mod scalar;
pub use scalar::scalar_type_definition;

mod object;
pub use object::object_type_definition;

mod alias;
pub use alias::type_alias_definition;

mod constant;
pub(super) use constant::const_after_keyword;
pub use constant::const_definition;

mod interface;
pub use interface::interface_type_definition;

mod union;
pub use union::{try_union_members, union_members, union_type_definition};

mod enum_type;
pub use enum_type::{
  enum_type_definition, enum_value_definition, enum_values_definition, try_enum_values_definition,
};

mod input_object;
pub use input_object::{
  input_fields_definition, input_object_type_definition, try_input_fields_definition,
};

mod directive;
#[cfg(all(feature = "rowan_0_17", feature = "std"))]
pub(crate) use directive::classify_location;
pub use directive::{directive_definition, directive_locations, location};

mod schema;
pub use schema::{
  root_operation_type_definition, root_operation_types_definition, schema_definition,
};

mod type_definition;
pub use type_definition::{described_type_definition, type_definition};

mod extension;
pub(super) use extension::type_system_extension_after_extend;
pub use extension::{
  directive_extension, enum_type_extension, input_object_type_extension, interface_type_extension,
  object_type_extension, scalar_type_extension, schema_extension, type_extension,
  type_system_extension, union_type_extension,
};

mod document;
pub use document::{
  described_type_system_definition, mod_definition, type_system_definition,
  type_system_definition_or_extension, type_system_document, type_system_item,
};
pub(super) use document::{eat_type_system_definition, mod_definition_after_keyword};

#[cfg(test)]
mod tests;
