//! GraphQLx AST node types and aliases over the shared parser-next carriers.
//!
//! The aliases bind shared nodes to the [`GraphQLx`]
//! marker while preserving the source slice type supplied by the concrete lexer.
//!
//! # Where a tree lies
//!
//! A node that holds a list, or a value behind a pointer, names the allocator `A` that they have their
//! memory from: [`Global`], the heap of the program, where it is not said. `A`
//! stands behind the source slice and the span, in front of the parameters whose defaults lie in it. So
//! `Document<&str>` is what it always was, and `Document<&str, SimpleSpan, &Arena>` lies in an arena,
//! with all that is in it: [`syntactic::parse_in`](crate::graphqlx::syntactic::parse_in) gives that
//! one. An alias whose name ends in `Of` takes a container of any kind in the allocator's stead.
//!
//! What makes a node from its parts takes a list as it is, so a tree in an arena can be made by hand as
//! well. What makes a pointer or a list itself, as `ConstBlock::new` does, is there for the heap of the
//! program alone.

use core::alloc::Allocator;
use std::{alloc::Global, boxed::Box, vec::Vec};
use tokora::{
  SimpleSpan,
  span::{AsSpan, IntoSpan},
  utils::IntoComponents,
};

use crate::{
  graphqlx::GraphQLx,
  value::{Container, Sealed, node_traits},
};

/// GraphQLx argument AST aliases.
pub mod argument;
/// GraphQLx directive AST aliases.
pub mod directive;
/// GraphQLx document AST aliases, top-level variants and inline modules.
pub mod document;
/// GraphQLx executable-definition AST aliases and enums.
pub mod executable;
/// GraphQLx generic-definition AST aliases.
pub mod generic;
/// GraphQLx selection and field AST aliases.
pub mod selection;
/// GraphQLx type-system AST aliases and enums.
pub mod type_system;
/// GraphQLx `use` item AST nodes.
pub mod use_tree;
/// GraphQLx value nodes of the dialect's own.
pub mod value;

pub use argument::*;
pub use directive::*;
pub use document::*;
pub use executable::*;
pub use generic::*;
pub use selection::*;
pub use type_system::*;
pub use use_tree::*;
pub use value::*;

/// The default collection container used by GraphQLx AST collections.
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
  generic::{
    ConstrainedComponents, DefinitionNameComponents, DefinitionTypeGenericsComponents,
    DefinitionTypeParamComponents, EnumTypeDefinitionComponents, EnumTypeExtensionComponents,
    ExecutableDefinitionHeaderComponents, ExecutableDefinitionNameComponents,
    ExecutableDefinitionTypeGenericsComponents, ExtensionNameComponents,
    ExtensionTypeGenericsComponents, ExtensionTypeParamComponents, FieldDefinitionComponents,
    InputObjectTypeDefinitionComponents, InputObjectTypeExtensionComponents,
    InterfaceTypeDefinitionComponents, ScalarTypeDefinitionComponents,
    ScalarTypeExtensionComponents, TypePathComponents, UnionTypeDefinitionComponents,
    UnionTypeExtensionComponents, WhereClauseComponents, WherePredicateComponents,
  },
  path::PathComponents,
  selection::{
    AliasComponents, FieldComponents, FragmentSpreadComponents, InlineFragmentComponents,
    SelectionSetComponents, TypeConditionComponents,
  },
  ty::{DefinitionTypePathComponents, ListTypeComponents, TypeGenericsComponents},
  type_system::{
    ArgumentsDefinitionComponents, DirectiveDefinitionComponents, DirectiveExtensionComponents,
    DirectiveLocationsComponents, EnumValueDefinitionComponents, EnumValuesDefinitionComponents,
    ExecutableDirectiveLocationComponents, FieldsDefinitionComponents,
    ImplementInterfacesComponents, InputFieldsDefinitionComponents, InputValueDefinitionComponents,
    InterfaceTypeExtensionComponents, LocationComponents, ObjectTypeDefinitionComponents,
    ObjectTypeExtensionComponents, RootOperationTypeDefinitionComponents,
    RootOperationTypesDefinitionComponents, SchemaDefinitionComponents, SchemaExtensionComponents,
    TypeSystemDirectiveLocationComponents, UnionMemberTypesComponents,
  },
  value::{
    BlockStringValueComponents, BooleanValueComponents, DefaultInputValueComponents,
    EnumValueComponents, FloatValueComponents, InlineStringValueComponents, IntValueComponents,
    ListComponents, MapComponents, MapEntryComponents, NullValueComponents, ObjectComponents,
    ObjectFieldComponents, SetComponents, StringValueComponents, VariableValueComponents,
  },
};

/// The two shapes the carriers hold their nesting children in, and the traits that decide what may
/// stand in each.
///
/// Re-exported here because both reach a consumer's signatures whether or not they name them.
/// [`Nested`] is the default `Container` argument of every value alias below, of
/// [`SelectionSet`] and of [`DefinitionTypePath`]'s type arguments, the container a
/// [`UseTreeKind::Group`] holds its trees in, and the one a [`ModDefinition`] holds its items in;
/// [`Nest`] is the payload type of a public [`Type`] variant, so it reaches a consumer's
/// `match` as well. [`Nested`] is a `Vec` in every respect a consumer can observe and [`Nest`]
/// answers as the pointer it wraps does; what each adds is the iterative release that keeps a
/// value, a selection, a type, a use tree or a module nested through these carriers from aborting
/// the process on the way out, however deep it is. That ranges over every recursive position the
/// grammar forms, and over
/// a node a caller stored in `S` or in `Span` as well, because both are [`Leaf`] — see
/// [`Nested`]'s own documentation, which states the scope. [`Nestable`], [`NestPtr`] and
/// [`SoleNestPtr`] are all sealed, which fixes who may implement them and says nothing about what
/// a payload may be; [`Leaf`] is the trait that does, for `S`, and it is deliberately **not**
/// sealed. `Span` carries the same bound here, and this pair is why it needs one: it is the only
/// one that leaves `Span` a parameter rather than pinning it to [`SimpleSpan`], so it is the only
/// dialect in which a span can own a value tree.
///
/// All ten are exported, and the list is not decorative: a consumer who builds this crate with
/// `graphqlx` and without `graphql` has this module as their only door onto them. The last three
/// are in [`Nestable`]'s own signature — it hands its children to a [`Worklist`], its `Node` is
/// bounded by [`NestNode`], and a node whose grammar has no object or map carrier fills those two
/// lanes with [`Absent`].
pub use crate::value::{
  Absent, Leaf, Nest, NestNode, NestPtr, Nestable, Nested, NewNestPtr, SoleNestPtr, Worklist,
};

/// A GraphQLx name.
#[allow(type_alias_bounds)]
pub type Name<S: ?Sized, Span = SimpleSpan> = crate::name::Name<S, Span, GraphQLx>;

/// A GraphQLx path: an optional [`PathRoot`], then `::`-separated names.
pub type Path<S, Span = SimpleSpan, A = Global> = PathOf<S, Span, DefaultVec<Name<S, Span>, A>>;

/// [`Path`] with its names in a container of any kind.
pub type PathOf<S, Span, Container> = crate::path::Path<Name<S, Span>, Span, Container>;

/// The root a GraphQLx [`Path`] starts at: none, `~::`, `^::`, or `..::` repeated.
pub use crate::path::PathRoot;

/// What [`PathRoot::Parent`] holds: the `..::` span and how many times it is written.
pub use crate::path::ParentRoot;

/// A GraphQLx boolean literal.
pub type BooleanValue<S, Span = SimpleSpan> = crate::value::BooleanValue<S, Span, GraphQLx>;

/// A GraphQLx string literal.
pub type StringValue<S, Span = SimpleSpan> = crate::value::StringValue<S, Span, GraphQLx>;

/// A GraphQLx inline string literal.
pub type InlineStringValue<S, Span = SimpleSpan> =
  crate::value::InlineStringValue<S, Span, GraphQLx>;

/// A GraphQLx block string literal.
pub type BlockStringValue<S, Span = SimpleSpan> = crate::value::BlockStringValue<S, Span, GraphQLx>;

/// A GraphQLx integer literal preserving its decimal, hexadecimal, binary, or
/// octal lexer representation while exposing the source slice as `S`.
pub type IntValue<S, Span = SimpleSpan> =
  crate::value::IntValue<smear_lexer::graphqlx::LitInt<S>, Span, GraphQLx>;

/// A GraphQLx floating-point literal preserving its decimal or hexadecimal
/// lexer representation while exposing the source slice as `S`.
pub type FloatValue<S, Span = SimpleSpan> =
  crate::value::FloatValue<smear_lexer::graphqlx::LitFloat<S>, Span, GraphQLx>;

/// The GraphQLx `null` literal.
pub type NullValue<S, Span = SimpleSpan> = crate::value::NullValue<S, Span, GraphQLx>;

/// A GraphQLx enum value represented by a complete path.
pub type EnumValue<S, Span = SimpleSpan, A = Global> =
  crate::value::EnumValue<Path<S, Span, A>, Span, GraphQLx>;

/// A GraphQLx variable value.
pub type VariableValue<S, Span = SimpleSpan> = crate::value::VariableValue<Name<S, Span>, Span>;

/// A GraphQLx list value.
pub type List<S, Span = SimpleSpan, A = Global, Container = Nested<InputValue<S, Span, A>, A>> =
  crate::value::List<InputValue<S, Span, A>, Span, Container>;

/// A GraphQLx set value.
pub type Set<S, Span = SimpleSpan, A = Global, Container = Nested<InputValue<S, Span, A>, A>> =
  crate::value::Set<InputValue<S, Span, A>, Span, Container>;

/// A GraphQLx map entry.
pub type MapEntry<S, Span = SimpleSpan, A = Global> =
  crate::value::MapEntry<InputValue<S, Span, A>, InputValue<S, Span, A>, Span>;

/// A GraphQLx map value.
pub type Map<S, Span = SimpleSpan, A = Global, Container = Nested<MapEntry<S, Span, A>, A>> =
  crate::value::Map<InputValue<S, Span, A>, InputValue<S, Span, A>, Span, Container>;

/// A GraphQLx object field.
pub type ObjectField<S, Span = SimpleSpan, A = Global> =
  crate::value::ObjectField<Name<S, Span>, InputValue<S, Span, A>, Span>;

/// A GraphQLx object value.
pub type Object<S, Span = SimpleSpan, A = Global, Container = Nested<ObjectField<S, Span, A>, A>> =
  crate::value::Object<Name<S, Span>, InputValue<S, Span, A>, Span, Container>;

/// A constant GraphQLx list value.
pub type ConstList<
  S,
  Span = SimpleSpan,
  A = Global,
  Container = Nested<ConstInputValue<S, Span, A>, A>,
> = crate::value::List<ConstInputValue<S, Span, A>, Span, Container>;

/// A constant GraphQLx set value.
pub type ConstSet<
  S,
  Span = SimpleSpan,
  A = Global,
  Container = Nested<ConstInputValue<S, Span, A>, A>,
> = crate::value::Set<ConstInputValue<S, Span, A>, Span, Container>;

/// A constant GraphQLx map entry.
pub type ConstMapEntry<S, Span = SimpleSpan, A = Global> =
  crate::value::MapEntry<ConstInputValue<S, Span, A>, ConstInputValue<S, Span, A>, Span>;

/// A constant GraphQLx map value.
pub type ConstMap<
  S,
  Span = SimpleSpan,
  A = Global,
  Container = Nested<ConstMapEntry<S, Span, A>, A>,
> = crate::value::Map<ConstInputValue<S, Span, A>, ConstInputValue<S, Span, A>, Span, Container>;

/// A constant GraphQLx object field.
pub type ConstObjectField<S, Span = SimpleSpan, A = Global> =
  crate::value::ObjectField<Name<S, Span>, ConstInputValue<S, Span, A>, Span>;

/// A constant GraphQLx object value.
pub type ConstObject<
  S,
  Span = SimpleSpan,
  A = Global,
  Container = Nested<ConstObjectField<S, Span, A>, A>,
> = crate::value::Object<Name<S, Span>, ConstInputValue<S, Span, A>, Span, Container>;

/// A GraphQLx default input value assignment.
pub type DefaultInputValue<S, Span = SimpleSpan, A = Global> =
  crate::value::DefaultInputValue<ConstInputValue<S, Span, A>, Span>;

/// A GraphQLx input value, including variables and extended collections.
///
/// # This enum declares no `Drop`, and that is load-bearing
///
/// Releasing a deeply nested one used to abort the process, one native frame per level. The repair
/// is [`Nested`], the container the four nesting arms hold their children in
/// — **not** a `Drop` on this enum, which would have cost every by-value `unwrap_*` and
/// `try_unwrap_*` to `E0509`.
///
/// This dialect has **four** nesting variants rather than GraphQL's two, and a map entry nests
/// through both halves, so it is the one where the defect had the most ways in.
///
/// The repair covers every recursive position the *grammar* forms, and it covers a node a caller
/// stored in a payload as well: both `S` and `Span` are [`Leaf`] (`al8n/smear#176`). `Span`
/// mattered most here — this is the only pair that leaves it a parameter rather than pinning it to
/// [`SimpleSpan`], every carrier holds one by value and every one of their constructors is public
/// — so the bound sits on all eight of those constructors and on the four that seat a `Name`. See
/// [`Nested`]'s own documentation.
#[derive(
  derive_more::From, derive_more::IsVariant, derive_more::TryUnwrap, derive_more::Unwrap,
)]
#[unwrap(ref, ref_mut)]
#[try_unwrap(ref, ref_mut)]
pub enum InputValue<S, Span = SimpleSpan, A: Allocator = Global> {
  /// A variable reference (`$name`).
  Variable(VariableValue<S, Span>),
  /// A boolean literal.
  Boolean(BooleanValue<S, Span>),
  /// A string literal.
  String(StringValue<S, Span>),
  /// A floating-point literal.
  Float(FloatValue<S, Span>),
  /// An integer literal.
  Int(IntValue<S, Span>),
  /// An enum path.
  Enum(EnumValue<S, Span, A>),
  /// The `null` literal.
  Null(NullValue<S, Span>),
  /// A list literal.
  List(List<S, Span, A>),
  /// A `set!{ ... }` literal.
  Set(Set<S, Span, A>),
  /// A `map!{ key => value ... }` literal.
  Map(Map<S, Span, A>),
  /// An object literal.
  Object(Object<S, Span, A>),
  /// A `char` literal.
  Char(CharValue<S, Span>),
}

node_traits!(
  InputValue<S, Span, A>,
  [S, Span] in A,
  [Debug, Clone, PartialEq, Eq],
  { enum Variable, Boolean, String, Float, Int, Enum, Null, List, Set, Map, Object, Char }
);

impl<S, Span, A: Allocator> AsSpan<Span> for InputValue<S, Span, A> {
  #[inline]
  fn as_span(&self) -> &Span {
    match self {
      Self::Variable(value) => value.as_span(),
      Self::Boolean(value) => value.as_span(),
      Self::String(value) => value.as_span(),
      Self::Float(value) => value.as_span(),
      Self::Int(value) => value.as_span(),
      Self::Enum(value) => value.as_span(),
      Self::Null(value) => value.as_span(),
      Self::List(value) => value.as_span(),
      Self::Set(value) => value.as_span(),
      Self::Map(value) => value.as_span(),
      Self::Object(value) => value.as_span(),
      Self::Char(value) => value.as_span(),
    }
  }
}

impl<S, Span, A: Allocator> IntoSpan<Span> for InputValue<S, Span, A> {
  #[inline]
  fn into_span(self) -> Span {
    match self {
      Self::Variable(value) => value.into_span(),
      Self::Boolean(value) => value.into_span(),
      Self::String(value) => value.into_span(),
      Self::Float(value) => value.into_span(),
      Self::Int(value) => value.into_span(),
      Self::Enum(value) => value.into_span(),
      Self::Null(value) => value.into_span(),
      Self::List(value) => value.into_span(),
      Self::Set(value) => value.into_span(),
      Self::Map(value) => value.into_span(),
      Self::Object(value) => value.into_span(),
      Self::Char(value) => value.into_span(),
    }
  }
}

impl<S, Span, A: Allocator> Sealed for InputValue<S, Span, A> {}

impl<S, Span, A: Allocator> NestNode for InputValue<S, Span, A> {
  type Field = ObjectField<S, Span, A>;
  type Entry = MapEntry<S, Span, A>;
}

impl<S, Span, A: Allocator> Nestable for InputValue<S, Span, A> {
  /// The value tree: rank 1. It holds no type node and no selection.
  const RANK: u8 = 1;

  type Node = Self;
  type Alloc = A;

  #[inline]
  fn unlink(&mut self, worklist: &mut Worklist<Self>) {
    match self {
      // These arms hold no value of this enum, so nothing is handed over. They do hold `S` and
      // `Span`, and both are `Leaf`: each has declared that its release reaches no node, which is
      // the property this arm needs of everything it drops (al8n/smear#176). `Span` matters here
      // and nowhere else — this is the only pair that leaves it a parameter.
      Self::Variable(_)
      | Self::Boolean(_)
      | Self::String(_)
      | Self::Float(_)
      | Self::Int(_)
      | Self::Enum(_)
      | Self::Null(_)
      | Self::Char(_) => {}
      Self::List(list) => worklist.adopt(list.values_mut()),
      Self::Set(set) => worklist.adopt(set.values_mut()),
      // A map entry's KEY is an input value too, and it nests exactly as the value does — the one
      // place in either dialect where a single child slot yields two subtrees. The container of
      // entries is handed over as it stands and each entry forwards its own two halves when the
      // walk reaches it, in place of flattening all 2N of them into the worklist up front.
      Self::Map(map) => worklist.adopt_entries(map.entries_mut()),
      Self::Object(object) => worklist.adopt_fields(object.fields_mut()),
    }
  }

  #[inline]
  fn keep(&mut self, worklist: &mut Worklist<Self>) {
    match self {
      Self::List(list) => worklist.leave(list.values_mut()),
      Self::Set(set) => worklist.leave(set.values_mut()),
      Self::Map(map) => worklist.leave_entries(map.entries_mut()),
      Self::Object(object) => worklist.leave_fields(object.fields_mut()),
      _ => {}
    }
  }

  #[inline]
  fn keeping(self, worklist: &mut Worklist<Self>) -> Self {
    match worklist.take() {
      Some(Container::Nodes(nodes)) => {
        Self::List(List::from_parts(self.into_span(), Nested::new(nodes)))
      }
      Some(Container::Fields(fields)) => {
        Self::Object(Object::from_parts(self.into_span(), Nested::new(fields)))
      }
      Some(Container::Entries(entries)) => {
        Self::Map(Map::from_parts(self.into_span(), Nested::new(entries)))
      }
      None => self,
    }
  }
}

/// A GraphQLx constant input value, which cannot contain a variable.
///
/// Like [`InputValue`], it declares no `Drop`; the release is [`Nested`]'s and [`Nest`]'s.
///
/// # Which forms a position may hold
///
/// One enum serves an executable document's constant positions, a schema position and a
/// `const { … }` block, and the productions decide which variants each may produce:
///
/// - no [`TypedObject`](Self::TypedObject), [`Typed`](Self::Typed) or [`Block`](Self::Block) is
///   produced in an executable document, where a variable's default and its directives read the
///   constant grammar alone;
/// - [`Paren`](Self::Paren), [`Expression`](Self::Expression), [`Bytes`](Self::Bytes) and
///   [`Id`](Self::Id) stand only under a [`Block`](Self::Block), whose grammar alone reads them.
///
/// # The typed forms stand behind a pointer
///
/// A typed form holds a [`TypePath`] and a value, more than every other variant, so held in place
/// it would grow every constant value of every document by the difference. Behind a pointer each
/// variant is one word, and the enum keeps its size. A typed value's pointer is a [`Nest`], since
/// the value it ascribes is held in place in its node and that pointer is what releases it in a
/// loop. A typed object's fields are a [`Nested`] already, so its pointer is a plain `Box`.
#[derive(derive_more::IsVariant, derive_more::TryUnwrap, derive_more::Unwrap)]
#[unwrap(ref, ref_mut)]
#[try_unwrap(ref, ref_mut)]
pub enum ConstInputValue<S, Span = SimpleSpan, A: Allocator = Global> {
  /// A boolean literal.
  Boolean(BooleanValue<S, Span>),
  /// A string literal.
  String(StringValue<S, Span>),
  /// A floating-point literal.
  Float(FloatValue<S, Span>),
  /// An integer literal.
  Int(IntValue<S, Span>),
  /// An enum path.
  Enum(EnumValue<S, Span, A>),
  /// The `null` literal.
  Null(NullValue<S, Span>),
  /// A constant list literal.
  List(ConstList<S, Span, A>),
  /// A constant set literal.
  Set(ConstSet<S, Span, A>),
  /// A constant map literal.
  Map(ConstMap<S, Span, A>),
  /// A constant object literal.
  Object(ConstObject<S, Span, A>),
  /// A `char` literal.
  Char(CharValue<S, Span>),
  /// A typed object, `Point { x: 1 }` — a schema position's form alone.
  TypedObject(Box<TypedObjectValue<S, Span, A>, A>),
  /// A typed value, `Url("x")` — a schema position's form alone.
  Typed(Nest<Box<TypedValue<S, Span, A>, A>>),
  /// A `const { … }` block — a schema position's form, and a block's.
  Block(ConstBlock<S, Span, A>),
  /// A parenthesis, `(1)` — under a block alone.
  Paren(ParenValue<S, Span, A>),
  /// A bytes value, `b"…"` — under a block alone.
  Bytes(BytesValue<S, Span>),
  /// An id value, `i"…"` — under a block alone.
  Id(IdValue<S, Span>),
  /// An expression with an operator, `1 + 2` or `-1` — under a block alone. An operand with no
  /// operator is the value itself.
  Expression(Expression<S, Span, A>),
}

node_traits!(
  ConstInputValue<S, Span, A>,
  [S, Span] in A,
  [Debug, Clone, PartialEq, Eq],
  { enum Boolean, String, Float, Int, Enum, Null, List, Set, Map, Object, Char, TypedObject, Typed, Block, Paren, Bytes, Id, Expression }
);

impl<S, Span, A: Allocator> AsSpan<Span> for ConstInputValue<S, Span, A> {
  #[inline]
  fn as_span(&self) -> &Span {
    match self {
      Self::Boolean(value) => value.as_span(),
      Self::String(value) => value.as_span(),
      Self::Float(value) => value.as_span(),
      Self::Int(value) => value.as_span(),
      Self::Enum(value) => value.as_span(),
      Self::Null(value) => value.as_span(),
      Self::List(value) => value.as_span(),
      Self::Set(value) => value.as_span(),
      Self::Map(value) => value.as_span(),
      Self::Object(value) => value.as_span(),
      Self::Char(value) => value.as_span(),
      Self::TypedObject(value) => value.as_span(),
      Self::Typed(value) => value.as_span(),
      Self::Block(value) => value.as_span(),
      Self::Paren(value) => value.as_span(),
      Self::Bytes(value) => value.as_span(),
      Self::Id(value) => value.as_span(),
      Self::Expression(value) => value.as_span(),
    }
  }
}

impl<S, Span, A: Allocator> IntoSpan<Span> for ConstInputValue<S, Span, A> {
  #[inline]
  fn into_span(self) -> Span {
    match self {
      Self::Boolean(value) => value.into_span(),
      Self::String(value) => value.into_span(),
      Self::Float(value) => value.into_span(),
      Self::Int(value) => value.into_span(),
      Self::Enum(value) => value.into_span(),
      Self::Null(value) => value.into_span(),
      Self::List(value) => value.into_span(),
      Self::Set(value) => value.into_span(),
      Self::Map(value) => value.into_span(),
      Self::Object(value) => value.into_span(),
      Self::Char(value) => value.into_span(),
      Self::TypedObject(value) => (*value).into_span(),
      // `into_sole` rather than a deref, as `Type`'s pointer arm reads its span: the span is owned
      // and carries no `Copy` bound, so the pointee has to come back out.
      Self::Typed(value) => value.into_sole().into_span(),
      Self::Block(value) => value.into_span(),
      Self::Paren(value) => value.into_span(),
      Self::Bytes(value) => value.into_span(),
      Self::Id(value) => value.into_span(),
      Self::Expression(value) => value.into_span(),
    }
  }
}

impl<S, Span, A: Allocator> Sealed for ConstInputValue<S, Span, A> {}

impl<S, Span, A: Allocator> NestNode for ConstInputValue<S, Span, A> {
  type Field = ConstObjectField<S, Span, A>;
  type Entry = ConstMapEntry<S, Span, A>;
}

// ── THE RANK EDGE, ASSERTED ─────────────────────────────────────────────────────────────────────
//
// A typed form names its type, and a constant value drops that type **in place**: a `TypePath`
// holds `Type` nodes, a node of a lower-ranked tree with an iterative release of its own, so
// dropping one here costs this release O(1) native frames however deep it is — the invariant on
// `Nestable::unlink`. One concrete instantiation is enough: `RANK` does not depend on the
// payload parameters.
const _: () = assert!(
  <Type<&'static str> as Nestable>::RANK < <ConstInputValue<&'static str> as Nestable>::RANK,
  "a typed form drops its type in place, so the type tree must rank below the constant value tree",
);

impl<S, Span, A: Allocator> Nestable for ConstInputValue<S, Span, A> {
  /// The constant value tree: rank 2. A typed form holds a type, which it drops in place — see the
  /// assertion above — and no value holds a selection.
  const RANK: u8 = 2;

  type Node = Self;
  type Alloc = A;

  #[inline]
  fn unlink(&mut self, worklist: &mut Worklist<Self>) {
    loop {
      let child = match self {
        // These arms hold no value of this enum, so nothing is handed over. They do hold `S` and
        // `Span`, and both are `Leaf`: each has declared that its release reaches no node, which is
        // the property this arm needs of everything it drops (al8n/smear#176). `Span` matters here,
        // and in the expression's arm below, which drops its operators' spans in place: this is the
        // only pair that leaves it a parameter.
        Self::Boolean(_)
        | Self::String(_)
        | Self::Float(_)
        | Self::Int(_)
        | Self::Enum(_)
        | Self::Null(_)
        | Self::Char(_)
        | Self::Bytes(_)
        | Self::Id(_) => return,
        Self::List(list) => return worklist.adopt(list.values_mut()),
        Self::Set(set) => return worklist.adopt(set.values_mut()),
        // A map entry's KEY is an input value too, and it nests exactly as the value does — the one
        // place in either dialect where a single child slot yields two subtrees.
        Self::Map(map) => return worklist.adopt_entries(map.entries_mut()),
        // The operands are handed over as a list's elements are. The operators are leaves, each a
        // span and a kind, and are dropped in place.
        Self::Expression(expression) => return worklist.adopt(expression.operands_mut()),
        Self::Object(object) => return worklist.adopt_fields(object.fields_mut()),
        // The type path is dropped in place, by the rank edge asserted above; the fields are handed
        // over as an object's are.
        Self::TypedObject(object) => return worklist.adopt_fields(object.fields_mut()),
        Self::Block(block) => block.take_value(),
        Self::Paren(paren) => paren.take_value(),
        Self::Typed(nest) => nest.take().map(TypedValue::into_value),
      };
      // A chain of blocks, of parentheses and of typed values is followed in the place where it
      // begins. A `Box` has no other owner, so there is a value behind each.
      match child {
        Some(child) => *self = child,
        None => return,
      }
    }
  }

  #[inline]
  fn keep(&mut self, worklist: &mut Worklist<Self>) {
    match self {
      Self::List(list) => worklist.leave(list.values_mut()),
      Self::Set(set) => worklist.leave(set.values_mut()),
      Self::Map(map) => worklist.leave_entries(map.entries_mut()),
      Self::Expression(expression) => worklist.leave(expression.operands_mut()),
      Self::Object(object) => worklist.leave_fields(object.fields_mut()),
      Self::TypedObject(object) => worklist.leave_fields(object.fields_mut()),
      _ => {}
    }
  }

  #[inline]
  fn keeping(self, worklist: &mut Worklist<Self>) -> Self {
    match worklist.take() {
      Some(Container::Nodes(nodes)) => {
        Self::List(ConstList::from_parts(self.into_span(), Nested::new(nodes)))
      }
      Some(Container::Fields(fields)) => Self::Object(ConstObject::from_parts(
        self.into_span(),
        Nested::new(fields),
      )),
      Some(Container::Entries(entries)) => {
        Self::Map(ConstMap::from_parts(self.into_span(), Nested::new(entries)))
      }
      None => self,
    }
  }
}

impl<S, Span, A: Allocator> Sealed for TypedValue<S, Span, A> {}

/// The pointee side of the walk: a typed value is `(span, type, value)`, and the value is the one
/// child it hands over. Its type path is dropped in place, by the rank edge asserted beside
/// [`ConstInputValue`]'s own impl.
impl<S, Span, A: Allocator> Nestable for TypedValue<S, Span, A> {
  /// A carrier of the constant value tree: it takes the rank of the value it wraps.
  const RANK: u8 = <ConstInputValue<S, Span, A> as Nestable>::RANK;

  type Node = ConstInputValue<S, Span, A>;
  type Alloc = A;

  #[inline]
  fn unlink(&mut self, worklist: &mut Worklist<ConstInputValue<S, Span, A>>) {
    self.value_mut().unlink(worklist);
  }

  #[inline]
  fn keep(&mut self, worklist: &mut Worklist<ConstInputValue<S, Span, A>>) {
    self.value_mut().keep(worklist);
  }
}

/// Generic type arguments used by a GraphQLx type path.
///
/// `Container` is a plain `Vec` here and [`Nested`] inside [`DefinitionTypePath`], which is the
/// one of the two that closes a cycle — see that alias.
pub type TypeGenerics<
  S,
  Span = SimpleSpan,
  A = Global,
  Container = DefaultVec<Type<S, Span, A>, A>,
> = crate::ty::TypeGenerics<Type<S, Span, A>, Span, Container>;

/// A path type, its optional generic type arguments, and a non-null modifier.
///
/// `TypeContainer` is [`Nested`], and this is this dialect's *second* route into [`Type`]: a path's
/// arguments are types, so `A<B<C<…>>>` nests without passing through the pointer arm. [`Nest`]
/// cannot see that cycle — there is no owned pointer in it — so the container is what stands in
/// it, exactly as it does for the value collections.
pub type DefinitionTypePath<
  S,
  Span = SimpleSpan,
  A = Global,
  PathContainer = DefaultVec<Name<S, Span>, A>,
  TypeContainer = Nested<Type<S, Span, A>, A>,
> = crate::ty::DefinitionTypePath<
  Name<S, Span>,
  Type<S, Span, A>,
  Span,
  PathContainer,
  TypeContainer,
>;

/// A recursive GraphQLx type reference.
///
/// # This enum declares no `Drop`, and that is load-bearing
///
/// Releasing a deeply nested one used to abort the process, one native frame per level, and no
/// parse was needed to build one: every carrier's constructor is public, so a caller can grow the
/// nesting in a loop and merely leaving scope was enough. The repair is [`Nest`] in the pointer
/// arm and [`Nested`] in [`TypeGenerics`] — **not** a `Drop` on this enum, which `E0509` would
/// have charged every by-value `unwrap_*` and `try_unwrap_*` for, and which for a
/// single-owned-child cycle could not have been written at all. [`Nest`]'s own documentation
/// derives why.
///
/// This dialect nests two ways where vanilla GraphQL nests one, and both are covered:
/// [`Nestable`] below is the walk, and it matches without a wildcard arm so a third is a compile
/// error here rather than a silent return to recursing.
///
/// `Drop` is one of **four** generated impls that descend one frame per level on this enum, and
/// the derived `Debug`, `Clone` and `PartialEq` still do. This removes the only one of the four
/// that fires without a call being made. What standing a [`Nest`] in an arm costs the others was
/// measured on `graphql::ast::Type`, whose arm has the same shape; `value/nesting.rs`'s header has
/// the table, and the short version is nothing in a release build and a stated charge in a debug
/// one.
///
/// The count was three, and `PartialEq` is what made it four (al8n/smear#58). The CST → AST
/// projection's differential gate is *the projected value equals the parsed one*, which is not a
/// well-typed sentence without it, and the vanilla dialect's twin has carried the derive since
/// that gate's first half. A comparison is a call, so the arithmetic above is unchanged: what
/// fires unbidden is still only the release, and that is still the one this enum does not declare.
#[derive(
  derive_more::From, derive_more::IsVariant, derive_more::TryUnwrap, derive_more::Unwrap,
)]
#[unwrap(ref, ref_mut)]
#[try_unwrap(ref, ref_mut)]
pub enum Type<S, Span = SimpleSpan, A: Allocator = Global> {
  /// A namespaced path with optional generic arguments.
  Path(DefinitionTypePath<S, Span, A>),
  /// A list type (`[T]`).
  List(Nest<Box<crate::ty::ListType<Self, Span>, A>>),
}

node_traits!(
  Type<S, Span, A>,
  [S, Span] in A,
  [Debug, Clone, PartialEq, Eq],
  { enum Path, List }
);

impl<S, Span, A: Allocator> Sealed for Type<S, Span, A> {}

/// A type's children are types, so neither carrier lane exists on this enum: an object field and
/// a map entry are *value* carriers. A path's type arguments are handed over by
/// [`Worklist::adopt`], and a list type's element is followed in its place.
impl<S, Span, A: Allocator> NestNode for Type<S, Span, A> {
  type Field = Absent<Self>;
  type Entry = Absent<Self>;
}

impl<S, Span, A: Allocator> Nestable for Type<S, Span, A> {
  /// The type tree: rank 1. It holds no value node and no selection.
  const RANK: u8 = 1;

  type Node = Self;
  type Alloc = A;

  #[inline]
  fn unlink(&mut self, worklist: &mut Worklist<Self>) {
    loop {
      let child = match self {
        // A path holds no type EXCEPT through its generic arguments, which is the arm a reading of
        // the pointer variant alone would miss.
        Self::Path(path) => {
          if let Some(generics) = path.type_generics_mut() {
            worklist.adopt(generics.params_mut());
          }
          return;
        }
        // A chain of these arms is followed in the place where it begins. There is nothing only when a
        // pointer is shared and another owner remains, which a `Box` never is.
        Self::List(nest) => match nest.take() {
          Some(list) => list.into_components().ty,
          None => return,
        },
      };
      *self = child;
    }
  }

  #[inline]
  fn keep(&mut self, worklist: &mut Worklist<Self>) {
    match self {
      Self::Path(path) => {
        if let Some(generics) = path.type_generics_mut() {
          worklist.leave(generics.params_mut());
        }
      }
      Self::List(_) => {}
    }
  }
}

impl<S, Span, A: Allocator> Sealed for crate::ty::ListType<Type<S, Span, A>, Span> {}

/// The pointee side of the walk: a list carrier is `(span, element, required)`.
impl<S, Span, A: Allocator> Nestable for crate::ty::ListType<Type<S, Span, A>, Span> {
  /// The type tree: rank 1. It holds no value node and no selection.
  const RANK: u8 = 1;

  type Node = Type<S, Span, A>;
  type Alloc = A;

  #[inline]
  fn unlink(&mut self, worklist: &mut Worklist<Type<S, Span, A>>) {
    self.ty_mut().unlink(worklist);
  }

  #[inline]
  fn keep(&mut self, worklist: &mut Worklist<Type<S, Span, A>>) {
    self.ty_mut().keep(worklist);
  }
}

impl<S, Span, A: Allocator> Type<S, Span, A> {
  /// Returns the span covering this complete type reference.
  #[inline]
  pub fn span(&self) -> &Span {
    match self {
      Self::Path(value) => value.span(),
      Self::List(value) => value.span(),
    }
  }

  /// Returns whether this type reference is non-null.
  #[inline]
  pub fn required(&self) -> bool {
    match self {
      Self::Path(value) => value.required(),
      Self::List(value) => value.required(),
    }
  }
}

impl<S, Span, A: Allocator> AsSpan<Span> for Type<S, Span, A> {
  #[inline]
  fn as_span(&self) -> &Span {
    self.span()
  }
}

impl<S, Span, A: Allocator> IntoSpan<Span> for Type<S, Span, A> {
  #[inline]
  fn into_span(self) -> Span {
    match self {
      Self::Path(value) => value.into_span(),
      // `into_sole` rather than a deref: the span is owned and `Span` carries no `Copy` bound in
      // this dialect, so the pointee has to come back out. `Box` is the sole owner, which is what
      // makes that infallible.
      Self::List(value) => value.into_sole().into_span(),
    }
  }
}

#[cfg(test)]
mod tests;
