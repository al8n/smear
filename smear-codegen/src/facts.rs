//! What the base knows about one Rust type, at whichever position it stands (design §3.4).

use smear_compiler::graphqlx::Collection;
use syn::{Attribute, ExprPath};
use vitrina_codegen::PinnedView;

/// What the base knows about one Rust type, recorded for the type and never for a scalar
/// (design §3.4): its view, whether it is `Copy` and implements `Default`, its literal
/// constructor, its collection shape, and the extra attributes of a field of it.
///
/// A fact follows its Rust type to every position, a route's included, whatever the position's
/// schema type is. [`GenCx::type_info`](crate::GenCx::type_info) answers the facts recorded for a
/// type.
#[derive(Clone, Debug, PartialEq, Eq)]
pub struct TypeInfo {
  view: Option<PinnedView>,
  copy: bool,
  default: bool,
  literal: Option<ExprPath>,
  literal_const: bool,
  collection: Option<Collection>,
  field_attrs: Vec<Attribute>,
}

impl TypeInfo {
  /// The type's recorded view, the view type with the function that makes it from the type, or
  /// `None` when it views as `&T`.
  #[inline]
  pub const fn view(&self) -> Option<&PinnedView> {
    self.view.as_ref()
  }

  /// Whether the type is recorded `Copy`.
  #[inline]
  pub const fn is_copy(&self) -> bool {
    self.copy
  }

  /// Whether the type is recorded to implement `Default`.
  #[inline]
  pub const fn is_default(&self) -> bool {
    self.default
  }

  /// The type's literal constructor: a path to `fn(&str) -> T`, which lowers a custom scalar's
  /// literal kept as written (design §8.2).
  #[inline]
  pub const fn literal(&self) -> Option<&ExprPath> {
    self.literal.as_ref()
  }

  /// Whether the literal constructor is a `const fn`.
  #[inline]
  pub const fn is_literal_const(&self) -> bool {
    self.literal_const
  }

  /// The collection the type is, when it implements vitrina's `Mapping` or `Set`, which makes a
  /// non-null field of it `map`- or `set`-shaped (design §7.2).
  #[inline]
  pub const fn collection(&self) -> Option<Collection> {
    self.collection
  }

  /// The extra attributes of a field of the type.
  #[inline]
  pub const fn field_attrs(&self) -> &[Attribute] {
    self.field_attrs.as_slice()
  }
}
