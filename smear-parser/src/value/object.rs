use core::{marker::PhantomData, mem::needs_drop};
use std::vec::Vec;

use tokora::{
  SimpleSpan,
  span::{AsSpan, IntoSpan},
  utils::IntoComponents,
};

/// A named field in an input object value.
#[derive(Debug, Clone, PartialEq, Eq, Copy)]
pub struct ObjectField<Name, Value, Span = SimpleSpan> {
  span: Span,
  name: Name,
  value: Value,
}

impl<Name, Value, Span> ObjectField<Name, Value, Span> {
  /// Creates an object field from its span, name, and value.
  #[inline]
  pub const fn new(span: Span, name: Name, value: Value) -> Self
  where
    Name: crate::value::Leaf,
    Span: crate::value::Leaf,
  {
    Self { span, name, value }
  }

  /// Returns the span covering the complete field.
  #[inline]
  pub const fn span(&self) -> &Span {
    &self.span
  }

  /// Returns the field name.
  #[inline]
  pub const fn name(&self) -> &Name {
    &self.name
  }

  /// Returns the field value.
  #[inline]
  pub const fn value(&self) -> &Value {
    &self.value
  }
}

impl<Name, Value, Span> AsSpan<Span> for ObjectField<Name, Value, Span> {
  #[inline]
  fn as_span(&self) -> &Span {
    self.span()
  }
}

impl<Name, Value, Span> IntoSpan<Span> for ObjectField<Name, Value, Span> {
  #[inline]
  fn into_span(self) -> Span {
    self.span
  }
}

/// A field is not itself a value, so the children that it gives are the *value*'s.
impl<Name, Value: crate::value::Nestable, Span> crate::value::Sealed
  for ObjectField<Name, Value, Span>
{
}

impl<Name, Value: crate::value::Nestable, Span> crate::value::Nestable
  for ObjectField<Name, Value, Span>
{
  /// A field is a carrier, not a node: it takes the rank of the value it wraps.
  const RANK: u8 = Value::RANK;

  const DROPS_PAYLOADS: bool = Value::DROPS_PAYLOADS || needs_drop::<(Name, Span)>();

  type Alloc = Value::Alloc;
  type Children = Value::Children;

  #[inline]
  fn unlink(&mut self) -> Option<Value::Children> {
    // `Value` is the only `Nestable` slot, so it is the only one that has children to give. `Name` and
    // `Span` are released with the field, which is why `ObjectField::new` makes both a `Leaf`:
    // whatever a caller chose for them has declared that its own release reaches no node
    // (al8n/smear#176).
    self.value.unlink()
  }

  #[inline]
  fn relink(&mut self, children: Value::Children) -> Option<Value::Children> {
    self.value.relink(children)
  }

  #[inline]
  fn remade(self, children: Value::Children) -> Self {
    Self {
      span: self.span,
      name: self.name,
      value: self.value.remade(children),
    }
  }
}

/// `ObjectField` taken apart: every field, in the order it is written.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub struct ObjectFieldComponents<Name, Value, Span> {
  /// The span covering the complete field.
  pub span: Span,
  /// The field name.
  pub name: Name,
  /// The field value.
  pub value: Value,
}

impl<Name, Value, Span> IntoComponents for ObjectField<Name, Value, Span> {
  type Components = ObjectFieldComponents<Name, Value, Span>;

  #[inline]
  fn into_components(self) -> Self::Components {
    ObjectFieldComponents {
      span: self.span,
      name: self.name,
      value: self.value,
    }
  }
}

/// An input object value with its enclosing source span.
#[derive(Debug, PartialEq, Eq, Clone)]
pub struct Object<Name, Value, Span = SimpleSpan, Container = Vec<ObjectField<Name, Value, Span>>> {
  span: Span,
  fields: Container,
  _field: PhantomData<(Name, Value)>,
}

impl<Name, Value, Span, Container> Object<Name, Value, Span, Container> {
  /// Creates an object value from its span and fields.
  #[inline]
  pub const fn new(span: Span, fields: Container) -> Self
  where
    Span: crate::value::Leaf,
  {
    Self::from_parts(span, fields)
  }

  /// The same with a span that comes out of another node, so that its obligation was taken there.
  #[inline]
  pub(crate) const fn from_parts(span: Span, fields: Container) -> Self {
    Self {
      span,
      fields,
      _field: PhantomData,
    }
  }

  /// Returns the span covering the complete object.
  #[inline]
  pub const fn span(&self) -> &Span {
    &self.span
  }

  /// Returns the parsed object fields.
  #[inline]
  pub fn fields(&self) -> &[ObjectField<Name, Value, Span>]
  where
    Container: AsRef<[ObjectField<Name, Value, Span>]>,
  {
    self.fields.as_ref()
  }

  /// Consumes this object and returns its fields.
  #[inline]
  pub fn into_fields(self) -> Container {
    self.fields
  }

  /// The fields, for the release to take out where this node lies.
  #[inline]
  pub(crate) const fn fields_mut(&mut self) -> &mut Container {
    &mut self.fields
  }
}

impl<Name, Value, Span, Container> AsSpan<Span> for Object<Name, Value, Span, Container> {
  #[inline]
  fn as_span(&self) -> &Span {
    self.span()
  }
}

impl<Name, Value, Span, Container> IntoSpan<Span> for Object<Name, Value, Span, Container> {
  #[inline]
  fn into_span(self) -> Span {
    self.span
  }
}

/// `Object` taken apart: every field, in the order it is written.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct ObjectComponents<Span, Container> {
  /// The span covering the complete object.
  pub span: Span,
  /// The parsed object fields.
  pub fields: Container,
}

impl<Name, Value, Span, Container> IntoComponents for Object<Name, Value, Span, Container> {
  type Components = ObjectComponents<Span, Container>;

  #[inline]
  fn into_components(self) -> Self::Components {
    ObjectComponents {
      span: self.span,
      fields: self.fields,
    }
  }
}
