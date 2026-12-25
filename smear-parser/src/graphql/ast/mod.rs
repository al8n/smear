//! GraphQL AST node types and GraphQL-specialized aliases over shared carriers.
//!
//! Copied type-only from the frozen `smear-parser` crate (`graphql/ast/`): the node
//! types the productions return, keyed by the source slice `S` with spans pinned to
//! [`SimpleSpan`](tokora::SimpleSpan). Source-independent carriers are shared at
//! crate level and specialized here for GraphQL. The productions are rebuilt on
//! the atom layer, wave by wave.
//!
//! # Where a tree lies
//!
//! A node that holds a list, or a value behind a pointer, names the allocator `A` that they have their
//! memory from: [`Global`](std::alloc::Global), the heap of the program, where it is not said. `A` is
//! the last parameter but for those whose defaults lie in it. So `Document<&str>` is what it always
//! was, and `Document<&str, &Arena>` lies in an arena, with all that is in it:
//! [`syntactic::parse_in`](crate::graphql::syntactic::parse_in) gives that one.
//!
//! What makes a node from its parts takes a list as it is, so a tree in an arena can be made by hand as
//! well. What makes a pointer or a list itself, as `From<ListType<_>>` for a type does, is there for the
//! heap of the program alone.

use std::{alloc::Global, vec::Vec};

pub use argument::*;
pub use directive::*;
pub use executable::*;
pub use field::*;
pub use name::*;
pub use ty::*;
pub use type_system::*;
pub use value::*;

/// The materialised-number value tree: the same shape with a numeric `Int` leaf and an `f64`
/// `Float` one.
///
/// A module rather than a flat re-export because every name in it collides with its slice twin
/// by design. `materialized::InputValue<S, I>` is a second `enum`, variant for variant the shape
/// of [`InputValue`], and every one of its leaves except `Int` and `Float` is the *same type* the
/// slice tree holds. Each name also keeps its slice twin's arity and argument positions with `I`
/// inserted, so moving a consumer between the sets is a change of import plus one word.
///
/// **`I` is the width, and both readings of GraphQL's `Int` are instantiations of this one tree.**
/// [`i32`] is what draft §3.5.1 specifies; [`i64`] takes draft §2.9.1's unbounded grammar at its
/// word and accepts literals the specification does not. A refusal names its
/// [`IntWidth`](crate::graphql::error::IntWidth), so the two stay distinguishable in the error as
/// well as in the type.
///
/// Two enums rather than one at two instantiations is a decision the module's own header argues,
/// and the short version is that a type alias cannot be used as a module: `use InputValue::{Int}`
/// has to keep compiling. That argument is about the boundary between the *slice* tree and this
/// one and says nothing about the width — `I` is a parameter on an `enum`, so the variant imports
/// resolve at every width. What it costs — the variant list written twice — is charged to
/// `every_value_tree_declares_the_same_variants` rather than to the next reader.
#[cfg(feature = "materialized-numbers")]
#[cfg_attr(docsrs, doc(cfg(feature = "materialized-numbers")))]
pub mod materialized;

mod argument;
mod directive;
mod executable;
mod field;
mod name;
mod ty;
mod type_system;
mod value;

/// The default container type used for AST collections (lists, objects).
pub type DefaultVec<T, A = Global> = Vec<T, A>;

// What `IntoComponents::into_components` returns for the nodes above: one struct per node, with
// every field named and public, in the order the node writes them. A pattern needs no type
// arguments, so a consumer destructures a node with
// `let ArgumentComponents { span, name, value } = argument.into_components();`. A plain comment
// rather than a doc comment, because rustdoc would merge a doc comment into the page of every
// struct below.
pub use crate::{
  argument::{ArgumentComponents, ArgumentListComponents},
  directive::{DirectiveComponents, DirectivesComponents},
  executable::{
    DescribedComponents, DocumentComponents, FragmentDefinitionComponents,
    NamedOperationDefinitionComponents, VariableDefinitionComponents,
    VariablesDefinitionComponents,
  },
  selection::{
    AliasComponents, FieldComponents, FragmentSpreadComponents, InlineFragmentComponents,
    SelectionSetComponents, TypeConditionComponents,
  },
  ty::{ListTypeComponents, NamedTypeComponents},
  type_system::{
    ArgumentsDefinitionComponents, DirectiveDefinitionComponents, DirectiveExtensionComponents,
    DirectiveLocationsComponents, EnumTypeDefinitionComponents, EnumTypeExtensionComponents,
    EnumValueDefinitionComponents, EnumValuesDefinitionComponents,
    ExecutableDirectiveLocationComponents, FieldDefinitionComponents, FieldsDefinitionComponents,
    ImplementInterfacesComponents, InputFieldsDefinitionComponents,
    InputObjectTypeDefinitionComponents, InputObjectTypeExtensionComponents,
    InputValueDefinitionComponents, InterfaceTypeDefinitionComponents,
    InterfaceTypeExtensionComponents, LocationComponents, ObjectTypeDefinitionComponents,
    ObjectTypeExtensionComponents, RootOperationTypeDefinitionComponents,
    RootOperationTypesDefinitionComponents, ScalarTypeDefinitionComponents,
    ScalarTypeExtensionComponents, SchemaDefinitionComponents, SchemaExtensionComponents,
    TypeSystemDirectiveLocationComponents, UnionMemberTypesComponents,
    UnionTypeDefinitionComponents, UnionTypeExtensionComponents,
  },
  value::{
    BlockStringValueComponents, BooleanValueComponents, DefaultInputValueComponents,
    EnumValueComponents, FloatValueComponents, InlineStringValueComponents, IntValueComponents,
    ListComponents, NullValueComponents, ObjectComponents, ObjectFieldComponents,
    StringValueComponents, VariableValueComponents,
  },
};

/// The container the value and selection carriers hold their children in, and the trait that lets
/// it take one apart.
///
/// Re-exported here because it is the default `Container` argument of every value alias below, so
/// it reaches a consumer's signatures whether or not they name it. [`Nested`] is a `Vec` in every
/// respect a consumer can observe; what it adds is the iterative release that keeps a value nested
/// through these carriers from aborting the process on the way out, however deep it is. That
/// ranges over every recursive position the grammar forms, and not over a node a caller stored in
/// `S` unless that `S` is a [`Leaf`] — see [`Nested`]'s own documentation, which states the
/// difference. [`Nestable`] is sealed, which fixes who may implement it and says nothing about
/// what a payload may be; [`Leaf`] is the trait that does, and it is deliberately **not** sealed.
/// A consumer instantiating `S` with an owned representation of their own implements it, in one
/// line, and takes the obligation it names.
///
/// It is the default container of the selection aliases too, for the same reason and against the
/// same defect: an inline fragment owns a nested selection set and a field owns an optional one.
///
/// [`Worklist`], [`NestNode`] and [`Absent`] travel with them because they are in
/// [`Nestable`]'s own signature: the trait hands its children to a [`Worklist`], and its `Node` is
/// bounded by [`NestNode`], whose two carrier lanes a node without them fills with [`Absent`]. A
/// trait nobody outside this crate can implement is still one a consumer reads.
pub use crate::value::{Absent, Leaf, NestNode, Nestable, Nested, Worklist};
