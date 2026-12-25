//! GraphQLx SDL definition productions.
//!
//! The module mirrors the standard GraphQL SDL surface while binding every
//! name-bearing position to GraphQLx paths and generic carriers.  Definition
//! and extension dispatch consume their contextual keyword once, then enter a
//! committed tail; none of the syntactic fast paths use transactions.

use std::{boxed::Box, vec::Vec};

use smear_lexer::graphqlx::{ContextualKeyword, syntactic::SyntacticTokenKind};
use tokora::{
  Accumulator, Action, EmitterView, Lexer, ParseAttempt, ParseInput, ParseTokenChoice, SimpleSpan,
  Slice, Source, Token, TryParseInput,
  cache::{Peeked, PeekedTokenExt},
  span::Spanned,
  utils::{DowncastRef, typenum::U1},
};

use super::{
  GraphqlxError, GraphqlxInput, GraphqlxLexer, GraphqlxSlice, GraphqlxToken,
  generic::{at_where, definition_name, extension_name, try_where_clause_before, type_path},
  keyword_of, refuse_empty_delimited, refuse_empty_document,
  ty::ty,
  unexpected_here,
  value::schema_default_value,
};
use crate::{
  combinator::old::{FromExpressionRefusals, ParseCtx, try_at, try_colon, try_equal},
  generic::FieldDefinition as FieldDefinitionCore,
  graphqlx::{
    GraphQLx,
    ast::{
      ArgumentsDefinition, ConstDefinition, ConstDirectives, Constrained, DefaultInputValue,
      DefinitionName, Described, DescribedTypeSystemDefinition, DirectiveDefinition,
      DirectiveExtension, DirectiveLocations, EnumTypeDefinition, EnumTypeExtension,
      EnumValueDefinition, EnumValuesDefinition, FieldDefinition, FieldsDefinition,
      ImplementInterfaces, InputFieldsDefinition, InputObjectTypeDefinition,
      InputObjectTypeExtension, InputValueDefinition, InterfaceTypeDefinition,
      InterfaceTypeExtension, Location, Name, ObjectTypeDefinition, ObjectTypeExtension,
      RootOperationTypeDefinition, RootOperationTypesDefinition, ScalarTypeDefinition,
      ScalarTypeExtension, SchemaDefinition, SchemaExtension, StringValue, TypeAliasDefinition,
      TypeDefinition, TypeExtension, TypePath, TypeSystemDefinition,
      TypeSystemDefinitionOrExtension, TypeSystemDocument, TypeSystemExtension, UnionMemberTypes,
      UnionTypeDefinition, UnionTypeExtension, WhereClause,
    },
    error::{Expectation, GraphqlxError as DialectGraphqlxError},
  },
  type_system::{
    EnumValueDefinition as EnumValueDefinitionCore, ExecutableDirectiveLocation,
    InputValueDefinition as InputValueDefinitionCore, TypeSystemDirectiveLocation,
  },
};

macro_rules! definition_parser {
  ($(#[$meta:meta])* $visibility:vis $name:ident, $input:ident, $output:ty, [], $body:block) => {
    definition_parser!(@impl $(#[$meta])* $visibility $name, $input, $output, [], $body);
  };
  ($(#[$meta:meta])* $visibility:vis $name:ident, $input:ident, $output:ty, [contextual], $body:block) => {
    definition_parser!(
      @impl
      $(#[$meta])*
      $visibility $name,
      $input,
      $output,
      [GraphqlxToken<'inp, Src>: DowncastRef<ContextualKeyword>,],
      $body
    );
  };
  // A production that can reach a `const { … }` block, whose expression tokora's flat driver
  // reads: its error converts the driver's four refusals too.
  ($(#[$meta:meta])* $visibility:vis $name:ident, $input:ident, $output:ty, [contextual, expressions], $body:block) => {
    definition_parser!(
      @impl
      $(#[$meta])*
      $visibility $name,
      $input,
      $output,
      [
        GraphqlxToken<'inp, Src>: DowncastRef<ContextualKeyword>,
        GraphqlxError<'inp, Src, Ctx>: FromExpressionRefusals<GraphQLx>,
      ],
      $body
    );
  };
  (@impl $(#[$meta:meta])* $visibility:vis $name:ident, $input:ident, $output:ty, [$($bounds:tt)*], $body:block) => {
    $(#[$meta])*
    $visibility fn $name<'inp, Src, Ctx>(
      $input: &mut GraphqlxInput<'inp, '_, Src, Ctx>,
    ) -> Result<$output, GraphqlxError<'inp, Src, Ctx>>
    where
      Src: Source<usize> + ?Sized,
      GraphqlxSlice<'inp, Src>: Slice<'inp> + Clone + 'inp + crate::value::Leaf,
      <GraphqlxSlice<'inp, Src> as Slice<'inp>>::Char: tokora::utils::IsAsciiChar,
      GraphqlxLexer<'inp, Src>: Lexer<
        'inp,
        Source = Src,
        Token = GraphqlxToken<'inp, Src>,
        Span = SimpleSpan,
        Offset = usize,
        State = smear_lexer::graphqlx::syntactic::SyntacticState,
      >,
      Ctx: ParseCtx<'inp, GraphqlxLexer<'inp, Src>, GraphQLx>,
      $($bounds)*
      GraphqlxError<'inp, Src, Ctx>: From<DialectGraphqlxError<GraphqlxSlice<'inp, Src>>>,
    $body
  };
}

macro_rules! impl_definition_api {
  ($(#[$meta:meta])* $slice:ident, $node:ty, $parser:ident, []) => {
    impl_definition_api!(@impl $(#[$meta])* $slice, $node, $parser, []);
  };
  ($(#[$meta:meta])* $slice:ident, $node:ty, $parser:ident, [contextual]) => {
    impl_definition_api!(
      @impl
      $(#[$meta])*
      $slice,
      $node,
      $parser,
      [GraphqlxToken<'inp, Src>: DowncastRef<ContextualKeyword>,]
    );
  };
  ($(#[$meta:meta])* $slice:ident, $node:ty, $parser:ident, [contextual, expressions]) => {
    impl_definition_api!(
      @impl
      $(#[$meta])*
      $slice,
      $node,
      $parser,
      [
        GraphqlxToken<'inp, Src>: DowncastRef<ContextualKeyword>,
        GraphqlxError<'inp, Src, Ctx>: FromExpressionRefusals<GraphQLx>,
      ]
    );
  };
  (@impl $(#[$meta:meta])* $slice:ident, $node:ty, $parser:ident, [$($bounds:tt)*]) => {
    impl<$slice> $node {
      $(#[$meta])*
      /// The lexer source is inferred from `inp`.
      pub fn graphqlx<'inp, Src, Ctx>(
        inp: &mut GraphqlxInput<'inp, '_, Src, Ctx>,
      ) -> Result<Self, GraphqlxError<'inp, Src, Ctx>>
      where
        Src: Source<usize, Slice<'inp> = $slice> + ?Sized,
        $slice: Slice<'inp> + Clone + 'inp + $crate::value::Leaf,
        <$slice as Slice<'inp>>::Char: tokora::utils::IsAsciiChar,
        GraphqlxLexer<'inp, Src>: Lexer<
          'inp,
          Source = Src,
          Token = GraphqlxToken<'inp, Src>,
          Span = SimpleSpan,
          Offset = usize,
          State = smear_lexer::graphqlx::syntactic::SyntacticState,
        >,
        Ctx: ParseCtx<'inp, GraphqlxLexer<'inp, Src>, GraphQLx>,
        $($bounds)*
        GraphqlxError<'inp, Src, Ctx>: From<DialectGraphqlxError<$slice>>,
      {
        $parser(inp)
      }
    }
  };
}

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
pub use constant::const_definition;
pub(crate) use constant::const_item_after_keyword;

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
pub use document::{
  described_type_system_definition, mod_definition, type_system_definition,
  type_system_definition_or_extension, type_system_document, type_system_item,
};
pub(crate) use document::{mod_definition_after_keyword, type_system_definition_after_keyword};

#[cfg(test)]
mod tests;
