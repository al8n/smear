use core::marker::PhantomData;
use std::vec::Vec;

use tokora::{
  SimpleSpan,
  span::{AsSpan, IntoSpan},
  utils::IntoComponents,
};

/// A list value with its enclosing source span.
#[derive(Debug, PartialEq, Eq, Clone)]
pub struct List<Value, Span = SimpleSpan, Container = Vec<Value>> {
  span: Span,
  values: Container,
  _value: PhantomData<Value>,
}

impl<Value, Span, Container> List<Value, Span, Container> {
  /// Creates a list value from its span and elements.
  #[inline]
  pub const fn new(span: Span, values: Container) -> Self
  where
    Span: crate::value::Leaf,
  {
    Self::from_parts(span, values)
  }

  /// The same with a span that comes out of another node, so that its obligation was taken there.
  #[inline]
  pub(crate) const fn from_parts(span: Span, values: Container) -> Self {
    Self {
      span,
      values,
      _value: PhantomData,
    }
  }

  /// Returns the span covering the complete list.
  #[inline]
  pub const fn span(&self) -> &Span {
    &self.span
  }

  /// Returns the parsed list elements.
  #[inline]
  pub fn values(&self) -> &[Value]
  where
    Container: AsRef<[Value]>,
  {
    self.values.as_ref()
  }

  /// Consumes this list and returns its values.
  #[inline]
  pub fn into_values(self) -> Container {
    self.values
  }

  /// The elements, for the release to take out where this node lies.
  #[inline]
  pub(crate) const fn values_mut(&mut self) -> &mut Container {
    &mut self.values
  }
}

impl<Value, Span, Container> AsSpan<Span> for List<Value, Span, Container> {
  #[inline]
  fn as_span(&self) -> &Span {
    self.span()
  }
}

impl<Value, Span, Container> IntoSpan<Span> for List<Value, Span, Container> {
  #[inline]
  fn into_span(self) -> Span {
    self.span
  }
}

/// `List` taken apart: every field, in the order it is written.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct ListComponents<Span, Container> {
  /// The span covering the complete list.
  pub span: Span,
  /// The parsed list elements.
  pub values: Container,
}

impl<Value, Span, Container> IntoComponents for List<Value, Span, Container> {
  type Components = ListComponents<Span, Container>;

  #[inline]
  fn into_components(self) -> Self::Components {
    ListComponents {
      span: self.span,
      values: self.values,
    }
  }
}
