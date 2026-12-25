//! GraphQL SDL definition productions over the concrete syntactic lexer.
//!
//! These parsers follow the same rules as the executable and value suites: collection openers have a
//! declining `try_` entry point, and type-definition dispatch reads its contextual-keyword head once
//! before entering a committed branch. A head that begins nothing stays.

use core::alloc::Allocator;
use std::vec::Vec;

use smear_lexer::{
  graphql::{
    ContextualKeyword,
    syntactic::{SyntacticToken, SyntacticTokenKind as Kind},
  },
  tk::{PResult, ParseAttempt, punct::Pair},
};
use tokora::{
  SimpleSpan,
  punct::{Brace, Paren},
};

use super::{
  GraphqlContext, GraphqlInput, directive::eat_const_directives, executable::operation_type,
  graphql_api, peek_keyword, refuse_empty, refuse_empty_document, take, take_keyword, take_name,
  take_refused, ty::ty, unexpected, value::default_value,
};
use crate::{
  combinator::{Enclosed, enclosed, list, make_room},
  graphql::{
    ast::{
      ArgumentsDefinition, Described, DescribedTypeSystemDefinition, DirectiveDefinition,
      DirectiveExtension, DirectiveLocations, EnumTypeDefinition, EnumTypeExtension,
      EnumValueDefinition, EnumValuesDefinition, FieldDefinition, FieldsDefinition,
      ImplementInterfaces, InputFieldsDefinition, InputObjectTypeDefinition,
      InputObjectTypeExtension, InputValueDefinition, InterfaceTypeDefinition,
      InterfaceTypeExtension, Location, Name, ObjectTypeDefinition, ObjectTypeExtension,
      RootOperationTypeDefinition, RootOperationTypesDefinition, ScalarTypeDefinition,
      ScalarTypeExtension, SchemaDefinition, SchemaExtension, StringValue, TypeDefinition,
      TypeExtension, TypeSystemDefinition, TypeSystemDefinitionOrExtension, TypeSystemDocument,
      TypeSystemExtension, UnionMemberTypes, UnionTypeDefinition, UnionTypeExtension,
    },
    error::{Expectation, GraphqlError as Error},
  },
  type_system::{
    EnumValueDefinition as EnumValueDefinitionCore, ExecutableDirectiveLocation,
    FieldDefinition as FieldDefinitionCore, InputValueDefinition as InputValueDefinitionCore,
    TypeSystemDirectiveLocation,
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
pub(crate) use extension::type_system_extension_after_extend;
pub use extension::{
  directive_extension, enum_type_extension, input_object_type_extension, interface_type_extension,
  object_type_extension, scalar_type_extension, schema_extension, type_extension,
  type_system_extension, union_type_extension,
};

mod document;
pub(crate) use document::eat_type_system_definition;
pub use document::{
  described_type_system_definition, type_system_definition, type_system_definition_or_extension,
  type_system_document,
};

#[cfg(test)]
mod tests;
