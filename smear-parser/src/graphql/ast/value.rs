use core::{alloc::Allocator, mem::needs_drop};
use derive_more::{From, IsVariant, TryUnwrap, Unwrap};
use std::alloc::Global;
use tokora::{
  SimpleSpan,
  span::{AsSpan, IntoSpan},
};

use super::Name;
use crate::{
  graphql::GraphQL,
  value::{Absent, Container, NestNode, Nestable, Nested, Sealed, node_traits},
};

/// A GraphQL boolean literal.
pub type BooleanValue<S, Span = SimpleSpan> = crate::value::BooleanValue<S, Span, GraphQL>;

/// A GraphQL enum literal.
pub type EnumValue<S, Span = SimpleSpan> = crate::value::EnumValue<S, Span, GraphQL>;

/// A GraphQL floating-point literal.
pub type FloatValue<S, Span = SimpleSpan> = crate::value::FloatValue<S, Span, GraphQL>;

/// A GraphQL integer literal.
pub type IntValue<S, Span = SimpleSpan> = crate::value::IntValue<S, Span, GraphQL>;

/// The GraphQL `null` literal.
pub type NullValue<S, Span = SimpleSpan> = crate::value::NullValue<S, Span, GraphQL>;

/// A GraphQL string literal.
pub type StringValue<S, Span = SimpleSpan> = crate::value::StringValue<S, Span, GraphQL>;

/// A GraphQL inline string literal.
pub type InlineStringValue<S, Span = SimpleSpan> =
  crate::value::InlineStringValue<S, Span, GraphQL>;

/// A GraphQL block string literal.
pub type BlockStringValue<S, Span = SimpleSpan> = crate::value::BlockStringValue<S, Span, GraphQL>;

/// A GraphQL variable value that can appear in queries and mutations.
pub type VariableValue<S, Span = SimpleSpan> = crate::value::VariableValue<Name<S>, Span>;

/// List value in GraphQL (can contain variables).
pub type List<S, A = Global, Container = Nested<InputValue<S, A>, A>> =
  crate::value::List<InputValue<S, A>, SimpleSpan, Container>;

/// Object value in GraphQL (can contain variables).
pub type Object<S, A = Global, Container = Nested<ObjectField<S, A>, A>> =
  crate::value::Object<Name<S>, InputValue<S, A>, SimpleSpan, Container>;

/// Object field in GraphQL (can contain variables).
pub type ObjectField<S, A = Global> = crate::value::ObjectField<Name<S>, InputValue<S, A>>;

/// Constant list value in GraphQL (no variables).
pub type ConstList<S, A = Global, Container = Nested<ConstInputValue<S, A>, A>> =
  crate::value::List<ConstInputValue<S, A>, SimpleSpan, Container>;

/// Constant object value in GraphQL (no variables).
pub type ConstObject<S, A = Global, Container = Nested<ConstObjectField<S, A>, A>> =
  crate::value::Object<Name<S>, ConstInputValue<S, A>, SimpleSpan, Container>;

/// Constant object field in GraphQL (no variables).
pub type ConstObjectField<S, A = Global> =
  crate::value::ObjectField<Name<S>, ConstInputValue<S, A>>;

/// Default value for input fields and arguments, using constant expressions
/// (`= ConstValue`). Copied type-only from the frozen `graphql/ast/default.rs`.
pub type DefaultInputValue<S, A = Global> = crate::value::DefaultInputValue<ConstInputValue<S, A>>;

/// GraphQL input value (executable context).
///
/// # This enum declares no `Drop`, and that is load-bearing
///
/// Releasing a deeply nested one used to abort the process, one native frame per level. The repair
/// is [`Nested`], the container the `List` and `Object` arms hold their
/// children in — **not** a `Drop` on this enum, which would have cost every by-value `unwrap_*` and
/// `try_unwrap_*` to `E0509`. Everything `derive_more` generated before is generated now.
///
/// [`Nestable`] below is how the release reaches this enum's children. It reaches every child the
/// *grammar* can put in a recursive position, and it never had to reach a node a caller stored in
/// `S`: [`Leaf`](super::Leaf) is the bound the four `Name` doors carry, so an `S` that owns one of these cannot
/// be seated in a tree at all (`al8n/smear#176`). `Span` carries the same bound, though this
/// dialect pins it to `SimpleSpan` and so could never have exercised it; GraphQLx is where that
/// axis is reachable. See [`Nested`]'s own documentation.
///
/// **This tree carries the repair even though the issue that prompted it was raised against the
/// materialised twin**, and the reason is that the defect is a property of the shape rather than of
/// the payload: this enum nests through the same `List` and `Object` carriers, holds them the same
/// way, and is just as available to a `graphql_proto::Values` driver — nothing anywhere selects the
/// materialised tree for that job.
#[derive(From, IsVariant, Unwrap, TryUnwrap)]
#[unwrap(ref, ref_mut)]
#[try_unwrap(ref, ref_mut)]
pub enum InputValue<S, A: Allocator = Global> {
  /// Variable reference (e.g., `$userId`).
  Variable(VariableValue<S>),
  /// Boolean value (`true` or `false`).
  Boolean(BooleanValue<S>),
  /// String value (inline or block string).
  String(StringValue<S>),
  /// Floating-point number.
  Float(FloatValue<S>),
  /// Integer number.
  Int(IntValue<S>),
  /// Enum value name.
  Enum(EnumValue<S>),
  /// The `null` literal.
  Null(NullValue<S>),
  /// List of values.
  List(List<S, A>),
  /// Object value with named fields.
  Object(Object<S, A>),
}

node_traits!(
  InputValue<S, A>,
  [S] in A,
  [Debug, Clone, PartialEq, Eq],
  { enum Variable, Boolean, String, Float, Int, Enum, Null, List, Object }
);

impl<S, A: Allocator> Sealed for InputValue<S, A> {}

impl<S, A: Allocator> NestNode for InputValue<S, A> {
  type Field = ObjectField<S, A>;
  /// GraphQL has no map literal; GraphQLx's [`InputValue`](crate::graphqlx::ast::InputValue) is
  /// the enum that fills this lane.
  type Entry = Absent<Self>;
}

impl<S, A: Allocator> Nestable for InputValue<S, A> {
  /// The value tree: rank 1. It holds no type node and no selection.
  const RANK: u8 = 1;

  const DROPS_PAYLOADS: bool = needs_drop::<(S, A)>();

  type Alloc = A;
  type Children = Container<Self>;

  #[inline]
  fn unlink(&mut self) -> Option<Container<Self>> {
    match self {
      // These arms hold no `InputValue`, so they are released with what holds them.
      // What they do hold is `S`, and `S` is a `Leaf`: the crate's own is a source slice and a
      // caller's is a type that has declared its release reaches no node, which is exactly the
      // property this arm needs and did not used to have (al8n/smear#176).
      Self::Variable(_)
      | Self::Boolean(_)
      | Self::String(_)
      | Self::Float(_)
      | Self::Int(_)
      | Self::Enum(_)
      | Self::Null(_) => None,
      Self::List(list) => list.values_mut().take_some().map(Container::Nodes),
      // A field is `(span, name, value)` and only the value holds an `InputValue`. The container
      // is taken as it stands: projecting it onto its values would copy every one.
      Self::Object(object) => object.fields_mut().take_some().map(Container::Fields),
    }
  }

  #[inline]
  fn relink(&mut self, children: Container<Self>) -> Option<Container<Self>> {
    match (self, children) {
      (Self::List(list), Container::Nodes(nodes)) => list.values_mut().refill(nodes),
      (Self::Object(object), Container::Fields(fields)) => object.fields_mut().refill(fields),
      (_, children) => return Some(children),
    }
    None
  }

  #[inline]
  fn remade(self, children: Container<Self>) -> Self {
    match children {
      Container::Nodes(nodes) => Self::List(List::from_parts(self.into_span(), Nested::new(nodes))),
      Container::Fields(fields) => {
        Self::Object(Object::from_parts(self.into_span(), Nested::new(fields)))
      }
      // This dialect has no map.
      Container::Entries(_) => self,
    }
  }
}

impl<S, A: Allocator> AsSpan<SimpleSpan> for InputValue<S, A> {
  #[inline]
  fn as_span(&self) -> &SimpleSpan {
    match self {
      Self::Variable(v) => v.as_span(),
      Self::Boolean(v) => v.as_span(),
      Self::String(v) => v.as_span(),
      Self::Float(v) => v.as_span(),
      Self::Int(v) => v.as_span(),
      Self::Enum(v) => v.as_span(),
      Self::Null(v) => v.as_span(),
      Self::List(v) => v.as_span(),
      Self::Object(v) => v.as_span(),
    }
  }
}

impl<S, A: Allocator> IntoSpan<SimpleSpan> for InputValue<S, A> {
  #[inline]
  fn into_span(self) -> SimpleSpan {
    match self {
      Self::Variable(v) => v.into_span(),
      Self::Boolean(v) => v.into_span(),
      Self::String(v) => v.into_span(),
      Self::Float(v) => v.into_span(),
      Self::Int(v) => v.into_span(),
      Self::Enum(v) => v.into_span(),
      Self::Null(v) => v.into_span(),
      Self::List(v) => v.into_span(),
      Self::Object(v) => v.into_span(),
    }
  }
}

/// GraphQL constant input value (schema context).
///
/// The `From` conversions are how the shared value productions build this tree: a production
/// names the leaf it just read and converts, so one body serves both this tree and its
/// materialised twin. [`InputValue`] has derived them since it was written, and this enum gaining
/// them is the **only** change the materialisation axis makes to this file. It is additive.
///
/// Like [`InputValue`], it declares no `Drop`; the release is [`Nested`]'s.
#[derive(From, IsVariant, Unwrap, TryUnwrap)]
#[unwrap(ref, ref_mut)]
#[try_unwrap(ref, ref_mut)]
pub enum ConstInputValue<S, A: Allocator = Global> {
  /// Boolean value (`true` or `false`).
  Boolean(BooleanValue<S>),
  /// String value (inline or block string).
  String(StringValue<S>),
  /// Floating-point number.
  Float(FloatValue<S>),
  /// Integer number.
  Int(IntValue<S>),
  /// Enum value name.
  Enum(EnumValue<S>),
  /// The `null` literal.
  Null(NullValue<S>),
  /// List of constant values.
  List(ConstList<S, A>),
  /// Object value with named fields (all values must be constant).
  Object(ConstObject<S, A>),
}

node_traits!(
  ConstInputValue<S, A>,
  [S] in A,
  [Debug, Clone, PartialEq, Eq],
  { enum Boolean, String, Float, Int, Enum, Null, List, Object }
);

impl<S, A: Allocator> Sealed for ConstInputValue<S, A> {}

impl<S, A: Allocator> NestNode for ConstInputValue<S, A> {
  type Field = ConstObjectField<S, A>;
  type Entry = Absent<Self>;
}

impl<S, A: Allocator> Nestable for ConstInputValue<S, A> {
  /// The value tree: rank 1. It holds no type node and no selection.
  const RANK: u8 = 1;

  const DROPS_PAYLOADS: bool = needs_drop::<(S, A)>();

  type Alloc = A;
  type Children = Container<Self>;

  #[inline]
  fn unlink(&mut self) -> Option<Container<Self>> {
    match self {
      Self::Boolean(_)
      | Self::String(_)
      | Self::Float(_)
      | Self::Int(_)
      | Self::Enum(_)
      | Self::Null(_) => None,
      Self::List(list) => list.values_mut().take_some().map(Container::Nodes),
      Self::Object(object) => object.fields_mut().take_some().map(Container::Fields),
    }
  }

  #[inline]
  fn relink(&mut self, children: Container<Self>) -> Option<Container<Self>> {
    match (self, children) {
      (Self::List(list), Container::Nodes(nodes)) => list.values_mut().refill(nodes),
      (Self::Object(object), Container::Fields(fields)) => object.fields_mut().refill(fields),
      (_, children) => return Some(children),
    }
    None
  }

  #[inline]
  fn remade(self, children: Container<Self>) -> Self {
    match children {
      Container::Nodes(nodes) => {
        Self::List(ConstList::from_parts(self.into_span(), Nested::new(nodes)))
      }
      Container::Fields(fields) => Self::Object(ConstObject::from_parts(
        self.into_span(),
        Nested::new(fields),
      )),
      // This dialect has no map.
      Container::Entries(_) => self,
    }
  }
}

impl<S, A: Allocator> AsSpan<SimpleSpan> for ConstInputValue<S, A> {
  #[inline]
  fn as_span(&self) -> &SimpleSpan {
    match self {
      Self::Boolean(v) => v.as_span(),
      Self::String(v) => v.as_span(),
      Self::Float(v) => v.as_span(),
      Self::Int(v) => v.as_span(),
      Self::Enum(v) => v.as_span(),
      Self::Null(v) => v.as_span(),
      Self::List(v) => v.as_span(),
      Self::Object(v) => v.as_span(),
    }
  }
}

impl<S, A: Allocator> IntoSpan<SimpleSpan> for ConstInputValue<S, A> {
  #[inline]
  fn into_span(self) -> SimpleSpan {
    match self {
      Self::Boolean(v) => v.into_span(),
      Self::String(v) => v.into_span(),
      Self::Float(v) => v.into_span(),
      Self::Int(v) => v.into_span(),
      Self::Enum(v) => v.into_span(),
      Self::Null(v) => v.into_span(),
      Self::List(v) => v.into_span(),
      Self::Object(v) => v.into_span(),
    }
  }
}
