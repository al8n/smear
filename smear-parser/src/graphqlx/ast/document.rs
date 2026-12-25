//! GraphQLx document AST aliases, the top-level entries `use` items stand among, and the inline
//! modules a type-system entry may be.

use core::alloc::Allocator;
use derive_more::{From, IsVariant, TryUnwrap, Unwrap};
use std::{alloc::Global, boxed::Box};
use tokora::{
  SimpleSpan,
  span::{AsSpan, IntoSpan},
  utils::IntoComponents,
};

use super::{
  ConstInputValue, DefaultInputValue, DefaultVec, Described, DescribedExecutableDefinition,
  DescribedTypeSystemDefinition, ExecutableDefinition, Leaf, Name, Nested, StringValue, Type,
  TypeSystemDefinition, TypeSystemExtension, UseDefinition, UseTree,
};
use crate::value::{Absent, NestNode, Nestable, Sealed, Worklist, node_traits};

/// A GraphQLx definition: either type-system or executable syntax.
pub type Definition<S, Span = SimpleSpan, A = Global, Ty = Type<S, Span, A>> =
  crate::executable::Definition<
    TypeSystemDefinition<S, Span, A, Ty>,
    ExecutableDefinition<S, Span, A, Ty>,
  >;

/// A described GraphQLx definition.
pub type DescribedDefinition<S, Span = SimpleSpan, A = Global, Ty = Type<S, Span, A>> =
  Described<Definition<S, Span, A, Ty>, S, Span>;

/// A described GraphQLx definition or a type-system extension.
pub type DefinitionOrExtension<S, Span = SimpleSpan, A = Global, Ty = Type<S, Span, A>> =
  crate::executable::DefinitionOrExtension<
    DescribedDefinition<S, Span, A, Ty>,
    TypeSystemExtension<S, Span, A, Ty>,
  >;

/// A GraphQLx type-system entry: a `use` item, an inline module, a definition or an extension.
///
/// The one entry a type-system document and a module's body both hold, so a module may hold
/// another module.
///
/// # This enum declares no `Drop`, and that is load-bearing
///
/// A [`ModDefinition`] holds these in a [`Nested`] container, and every constructor involved is
/// public, so a caller can nest modules in a loop that no parser sees. The release is that
/// container's, fed by this enum's [`Nestable`] impl, and walks the modules off the native stack. A
/// `Drop` here would cost every by-value `unwrap_*` and `try_unwrap_*` to `E0509`.
#[derive(From, IsVariant, TryUnwrap, Unwrap)]
#[unwrap(ref, ref_mut)]
#[try_unwrap(ref, ref_mut)]
#[non_exhaustive]
pub enum TypeSystemItem<S, Span = SimpleSpan, A: Allocator = Global, Ty = Type<S, Span, A>> {
  /// A `use` item.
  Use(UseDefinition<S, Span, A>),
  /// An inline module, `mod name { … }`.
  Mod(ModDefinition<S, Span, A, Ty>),
  /// A constant, `const Name : Type = Value`, an item as a module is.
  Const(Box<ConstDefinition<S, Span, A, Ty>, A>),
  /// A described type-system definition.
  Definition(DescribedTypeSystemDefinition<S, Span, A, Ty>),
  /// A type-system extension.
  Extension(TypeSystemExtension<S, Span, A, Ty>),
}

node_traits!(
  TypeSystemItem<S, Span, A, Ty>,
  [S, Span, Ty] in A,
  [Debug, Clone, PartialEq, Eq],
  { enum Use, Mod, Const, Definition, Extension }
);

impl<S, Span, A: Allocator, Ty> TypeSystemItem<S, Span, A, Ty> {
  /// Returns the complete top-level entry span.
  #[inline]
  pub fn span(&self) -> &Span {
    match self {
      Self::Use(item) => item.span(),
      Self::Mod(module) => module.span(),
      Self::Const(constant) => constant.span(),
      Self::Definition(definition) => definition.span(),
      Self::Extension(extension) => extension.span(),
    }
  }
}

impl<S, Span, A: Allocator, Ty> AsSpan<Span> for TypeSystemItem<S, Span, A, Ty> {
  #[inline]
  fn as_span(&self) -> &Span {
    self.span()
  }
}

impl<S, Span, A: Allocator, Ty> IntoSpan<Span> for TypeSystemItem<S, Span, A, Ty> {
  #[inline]
  fn into_span(self) -> Span {
    match self {
      Self::Use(item) => item.into_span(),
      Self::Mod(module) => module.into_span(),
      Self::Const(constant) => constant.into_span(),
      Self::Definition(definition) => definition.into_span(),
      Self::Extension(extension) => extension.into_span(),
    }
  }
}

impl<S, Span, A: Allocator, Ty> Sealed for TypeSystemItem<S, Span, A, Ty> {}

/// An item's children are items, and a module holds them directly. Neither carrier lane exists
/// here: an object field and a map entry are *value* carriers.
impl<S, Span, A: Allocator, Ty> NestNode for TypeSystemItem<S, Span, A, Ty> {
  type Field = Absent<Self>;
  type Entry = Absent<Self>;
}

// ── THE RANK EDGES, ASSERTED ────────────────────────────────────────────────────────────────────
//
// An item hands over only a module's items. Everything else it holds is dropped with it, **in
// place**: a definition's directives and default values hold `ConstInputValue` nodes, its fields' and
// arguments' types hold `Type` nodes, and a `use` item holds a `UseTree`. Each of those is a node of
// a lower-ranked tree with an iterative release of its own, so dropping one here costs this release
// O(1) native frames however deep it is — the invariant on `Nestable::unlink`.
//
// One concrete instantiation each is enough: `RANK` does not depend on the payload parameters.
const _: () = assert!(
  <ConstInputValue<&'static str> as Nestable>::RANK
    < <TypeSystemItem<&'static str> as Nestable>::RANK,
  "an item drops constant values in place, so the value tree must rank below the item tree",
);

const _: () = assert!(
  <Type<&'static str> as Nestable>::RANK < <TypeSystemItem<&'static str> as Nestable>::RANK,
  "an item drops a field's type in place, so the type tree must rank below the item tree",
);

const _: () = assert!(
  <UseTree<&'static str> as Nestable>::RANK < <TypeSystemItem<&'static str> as Nestable>::RANK,
  "an item drops a `use` item's tree in place, so the use tree must rank below the item tree",
);

impl<S, Span, A: Allocator, Ty> Nestable for TypeSystemItem<S, Span, A, Ty> {
  /// The module item tree: rank 3. It drops constant value, type and use nodes in place — see the
  /// assertions above — and holds no selection. The constant value tree is rank 2, since a typed
  /// form holds a type, so this tree ranks above it.
  const RANK: u8 = 3;

  type Node = Self;
  type Alloc = A;

  #[inline]
  fn unlink(&mut self, worklist: &mut Worklist<Self>) {
    // The match has no wildcard arm although the enum is `#[non_exhaustive]`, which it can do
    // because the impl is inside the defining crate: a fifth variant is a compile error here
    // rather than a silent return to recursing.
    match self {
      // These arms hold no item. What they hold is a leaf or a node of a lower-ranked tree, which is
      // what the assertions above check.
      Self::Use(_) | Self::Const(_) | Self::Definition(_) | Self::Extension(_) => {}
      // span, description, name — dropped in place, all three leaves.
      Self::Mod(module) => worklist.adopt(module.items_mut()),
    }
  }

  #[inline]
  fn keep(&mut self, worklist: &mut Worklist<Self>) {
    if let Self::Mod(module) = self {
      worklist.leave(module.items_mut());
    }
  }
}

/// An inline module, `Description? mod Name { ModItem* }`.
///
/// A namespace: its items are a type-system document's — `use` items, modules, definitions and
/// extensions — and an empty one is a module with nothing in it. No operation and no fragment may
/// stand in one. A description, when one is written, is the module's own, and the module's span
/// starts at it.
///
/// # This type declares no `Drop`, and that is load-bearing
///
/// A module holds items, an item may be a module, and every constructor here is public, so a caller
/// can nest one in a loop that no parser sees. The items sit in a [`Nested`] container and are
/// released by its loop rather than by one native frame per level; a `Drop` here would cost the
/// by-value [`IntoComponents`] destructuring to `E0509`.
pub struct ModDefinition<S, Span = SimpleSpan, A: Allocator = Global, Ty = Type<S, Span, A>> {
  span: Span,
  description: Option<StringValue<S, Span>>,
  name: Name<S, Span>,
  items: Nested<TypeSystemItem<S, Span, A, Ty>, A>,
}

node_traits!(
  ModDefinition<S, Span, A, Ty>,
  [S, Span, Ty] in A,
  [Debug, Clone, PartialEq, Eq],
  { struct ModDefinition: span, description, name, items }
);

impl<S, Span, A: Allocator, Ty> ModDefinition<S, Span, A, Ty> {
  /// Creates a module from its complete span, its description, its name and its items.
  ///
  /// `S` and `Span` are [`Leaf`]: a module's items are released by a loop that drops every name,
  /// description and definition in place, so neither may own a node of its own
  /// (`al8n/smear#176`). Every item shares the module's `S` and `Span`, so the bound here reaches
  /// all of them.
  #[inline]
  pub const fn new(
    span: Span,
    description: Option<StringValue<S, Span>>,
    name: Name<S, Span>,
    items: Nested<TypeSystemItem<S, Span, A, Ty>, A>,
  ) -> Self
  where
    S: Leaf,
    Span: Leaf,
  {
    Self {
      span,
      description,
      name,
      items,
    }
  }

  /// Returns the complete module span, from its description or its `mod` to its `}`.
  #[inline]
  pub const fn span(&self) -> &Span {
    &self.span
  }

  /// Returns the module's description, if one was written.
  #[inline]
  pub const fn description(&self) -> Option<&StringValue<S, Span>> {
    self.description.as_ref()
  }

  /// Returns the module's name.
  #[inline]
  pub const fn name(&self) -> &Name<S, Span> {
    &self.name
  }

  /// Returns the module's items, in source order.
  #[inline]
  pub fn items(&self) -> &[TypeSystemItem<S, Span, A, Ty>] {
    self.items.as_slice()
  }

  /// Consumes this module and returns its items.
  #[inline]
  pub fn into_items(self) -> Nested<TypeSystemItem<S, Span, A, Ty>, A> {
    self.items
  }

  /// The items, for the release to take out where this node lies.
  #[inline]
  pub(crate) const fn items_mut(&mut self) -> &mut Nested<TypeSystemItem<S, Span, A, Ty>, A> {
    &mut self.items
  }
}

impl<S, Span, A: Allocator, Ty> AsSpan<Span> for ModDefinition<S, Span, A, Ty> {
  #[inline]
  fn as_span(&self) -> &Span {
    self.span()
  }
}

impl<S, Span, A: Allocator, Ty> IntoSpan<Span> for ModDefinition<S, Span, A, Ty> {
  #[inline]
  fn into_span(self) -> Span {
    self.span
  }
}

/// `ModDefinition` taken apart: every field, in the order it is written.
pub struct ModDefinitionComponents<S, Span, A: Allocator, Ty> {
  /// The complete module span, from its description or its `mod` to its `}`.
  pub span: Span,
  /// The module's description, if one was written.
  pub description: Option<StringValue<S, Span>>,
  /// The module's name.
  pub name: Name<S, Span>,
  /// The module's items, in source order.
  pub items: Nested<TypeSystemItem<S, Span, A, Ty>, A>,
}

node_traits!(
  ModDefinitionComponents<S, Span, A, Ty>,
  [S, Span, Ty] in A,
  [Debug, Clone, PartialEq, Eq],
  { struct ModDefinitionComponents: span, description, name, items }
);

impl<S, Span, A: Allocator, Ty> IntoComponents for ModDefinition<S, Span, A, Ty> {
  type Components = ModDefinitionComponents<S, Span, A, Ty>;

  #[inline]
  fn into_components(self) -> Self::Components {
    ModDefinitionComponents {
      span: self.span,
      description: self.description,
      name: self.name,
      items: self.items,
    }
  }
}

/// A constant, `Description? const Name : Type = Value`: an item as a module is, whose value is a
/// schema value at an item's end.
pub struct ConstDefinition<S, Span = SimpleSpan, A: Allocator = Global, Ty = Type<S, Span, A>> {
  span: Span,
  description: Option<StringValue<S, Span>>,
  name: Name<S, Span>,
  ty: Ty,
  value: DefaultInputValue<S, Span, A>,
}

node_traits!(
  ConstDefinition<S, Span, A, Ty>,
  [S, Span, Ty] in A,
  [Debug, Clone, PartialEq, Eq],
  { struct ConstDefinition: span, description, name, ty, value }
);

impl<S, Span, A: Allocator, Ty> ConstDefinition<S, Span, A, Ty> {
  /// Creates a constant from its complete span, its description, its name, its type and its value,
  /// from the `=` to the value's end.
  ///
  /// `S` and `Span` are [`Leaf`], as a default's are: the value is released by a loop that drops
  /// every name and span in place.
  #[inline]
  pub const fn new(
    span: Span,
    description: Option<StringValue<S, Span>>,
    name: Name<S, Span>,
    ty: Ty,
    value: DefaultInputValue<S, Span, A>,
  ) -> Self
  where
    S: Leaf,
    Span: Leaf,
  {
    Self {
      span,
      description,
      name,
      ty,
      value,
    }
  }

  /// Returns the complete constant span, from its description or its `const` to its value's end.
  #[inline]
  pub const fn span(&self) -> &Span {
    &self.span
  }

  /// Returns the constant's description, if one was written.
  #[inline]
  pub const fn description(&self) -> Option<&StringValue<S, Span>> {
    self.description.as_ref()
  }

  /// Returns the constant's name.
  #[inline]
  pub const fn name(&self) -> &Name<S, Span> {
    &self.name
  }

  /// Returns the constant's type.
  #[inline]
  pub const fn ty(&self) -> &Ty {
    &self.ty
  }

  /// Returns the constant's value, from its `=` to the value's end.
  ///
  /// It is written at an item's end, so no typed object stands at its top: the value at its top is
  /// never a typed object, though one may stand inside a block or an aggregate it holds.
  #[inline]
  pub const fn value(&self) -> &DefaultInputValue<S, Span, A> {
    &self.value
  }
}

impl<S, Span, A: Allocator, Ty> AsSpan<Span> for ConstDefinition<S, Span, A, Ty> {
  #[inline]
  fn as_span(&self) -> &Span {
    self.span()
  }
}

impl<S, Span, A: Allocator, Ty> IntoSpan<Span> for ConstDefinition<S, Span, A, Ty> {
  #[inline]
  fn into_span(self) -> Span {
    self.span
  }
}

/// `ConstDefinition` taken apart: every field, in the order it is written.
pub struct ConstDefinitionComponents<S, Span, A: Allocator, Ty> {
  /// The complete constant span, from its description or its `const` to its value's end.
  pub span: Span,
  /// The constant's description, if one was written.
  pub description: Option<StringValue<S, Span>>,
  /// The constant's name.
  pub name: Name<S, Span>,
  /// The constant's type.
  pub ty: Ty,
  /// The constant's value, from its `=` to the value's end.
  pub value: DefaultInputValue<S, Span, A>,
}

node_traits!(
  ConstDefinitionComponents<S, Span, A, Ty>,
  [S, Span, Ty] in A,
  [Debug, Clone, PartialEq, Eq],
  { struct ConstDefinitionComponents: span, description, name, ty, value }
);

impl<S, Span, A: Allocator, Ty> IntoComponents for ConstDefinition<S, Span, A, Ty> {
  type Components = ConstDefinitionComponents<S, Span, A, Ty>;

  #[inline]
  fn into_components(self) -> Self::Components {
    ConstDefinitionComponents {
      span: self.span,
      description: self.description,
      name: self.name,
      ty: self.ty,
      value: self.value,
    }
  }
}

/// A top-level GraphQLx executable entry: a `use` item or an executable definition.
///
/// An executable document holds no module: `mod` is not one of its heads.
#[derive(From, IsVariant, TryUnwrap, Unwrap)]
#[unwrap(ref, ref_mut)]
#[try_unwrap(ref, ref_mut)]
#[non_exhaustive]
pub enum UseOrExecutableDefinition<
  S,
  Span = SimpleSpan,
  A: Allocator = Global,
  Ty = Type<S, Span, A>,
> {
  /// A `use` item.
  Use(UseDefinition<S, Span, A>),
  /// A described executable definition.
  Definition(DescribedExecutableDefinition<S, Span, A, Ty>),
}

node_traits!(
  UseOrExecutableDefinition<S, Span, A, Ty>,
  [S, Span, Ty] in A,
  [Debug, Clone, PartialEq, Eq],
  { enum Use, Definition }
);

impl<S, Span, A: Allocator, Ty> UseOrExecutableDefinition<S, Span, A, Ty> {
  /// Returns the complete top-level entry span.
  #[inline]
  pub fn span(&self) -> &Span {
    match self {
      Self::Use(item) => item.span(),
      Self::Definition(definition) => definition.span(),
    }
  }
}

impl<S, Span, A: Allocator, Ty> AsSpan<Span> for UseOrExecutableDefinition<S, Span, A, Ty> {
  #[inline]
  fn as_span(&self) -> &Span {
    self.span()
  }
}

impl<S, Span, A: Allocator, Ty> IntoSpan<Span> for UseOrExecutableDefinition<S, Span, A, Ty> {
  #[inline]
  fn into_span(self) -> Span {
    match self {
      Self::Use(item) => item.into_span(),
      Self::Definition(definition) => definition.into_span(),
    }
  }
}

/// A complete top-level GraphQLx entry: a `use` item, an inline module, an executable or
/// type-system definition, or a type-system extension.
#[derive(From, IsVariant, TryUnwrap, Unwrap)]
#[unwrap(ref, ref_mut)]
#[try_unwrap(ref, ref_mut)]
#[non_exhaustive]
pub enum DocumentItem<S, Span = SimpleSpan, A: Allocator = Global, Ty = Type<S, Span, A>> {
  /// A `use` item.
  Use(UseDefinition<S, Span, A>),
  /// An inline module, `mod name { … }`, whose body holds type-system items only.
  Mod(ModDefinition<S, Span, A, Ty>),
  /// A constant, `const Name : Type = Value`, an item as a module is.
  Const(Box<ConstDefinition<S, Span, A, Ty>, A>),
  /// A described executable or type-system definition.
  Definition(DescribedDefinition<S, Span, A, Ty>),
  /// A type-system extension.
  Extension(TypeSystemExtension<S, Span, A, Ty>),
}

node_traits!(
  DocumentItem<S, Span, A, Ty>,
  [S, Span, Ty] in A,
  [Debug, Clone, PartialEq, Eq],
  { enum Use, Mod, Const, Definition, Extension }
);

impl<S, Span, A: Allocator, Ty> DocumentItem<S, Span, A, Ty> {
  /// Returns the complete top-level entry span.
  #[inline]
  pub fn span(&self) -> &Span {
    match self {
      Self::Use(item) => item.span(),
      Self::Mod(module) => module.span(),
      Self::Const(constant) => constant.span(),
      Self::Definition(definition) => definition.span(),
      Self::Extension(extension) => extension.span(),
    }
  }
}

impl<S, Span, A: Allocator, Ty> AsSpan<Span> for DocumentItem<S, Span, A, Ty> {
  #[inline]
  fn as_span(&self) -> &Span {
    self.span()
  }
}

impl<S, Span, A: Allocator, Ty> IntoSpan<Span> for DocumentItem<S, Span, A, Ty> {
  #[inline]
  fn into_span(self) -> Span {
    match self {
      Self::Use(item) => item.into_span(),
      Self::Mod(module) => module.into_span(),
      Self::Const(constant) => constant.into_span(),
      Self::Definition(definition) => definition.into_span(),
      Self::Extension(extension) => extension.into_span(),
    }
  }
}

/// A GraphQLx type-system document, whose entries are [`TypeSystemItem`]s.
pub type TypeSystemDocument<
  S,
  Span = SimpleSpan,
  A = Global,
  Ty = Type<S, Span, A>,
  Container = DefaultVec<TypeSystemItem<S, Span, A, Ty>, A>,
> = crate::executable::Document<TypeSystemItem<S, Span, A, Ty>, Span, Container>;

/// A GraphQLx executable document, whose entries are `use` items and executable definitions.
pub type ExecutableDocument<
  S,
  Span = SimpleSpan,
  A = Global,
  Ty = Type<S, Span, A>,
  Container = DefaultVec<UseOrExecutableDefinition<S, Span, A, Ty>, A>,
> = crate::executable::Document<UseOrExecutableDefinition<S, Span, A, Ty>, Span, Container>;

/// A complete GraphQLx document, whose entries may be `use` items, inline modules, executable
/// definitions, type-system definitions and type-system extensions.
pub type Document<
  S,
  Span = SimpleSpan,
  A = Global,
  Ty = Type<S, Span, A>,
  Container = DefaultVec<DocumentItem<S, Span, A, Ty>, A>,
> = crate::executable::Document<DocumentItem<S, Span, A, Ty>, Span, Container>;
