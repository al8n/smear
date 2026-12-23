//! A layout owner made of two.

use smear_compiler::graphqlx::{Def, Member, Model, TypeExpr};
use syn::Ident;
use vitrina_codegen::{FieldModel, VariantModel};

use crate::{GenCx, Generator, Items, Position, RustType};

/// A layout owner made of two: each definition is, whole, the one's or the other's.
///
/// Every hook of a definition, of its parts and of its positions reaches its one owner, and
/// [`program`](Generator::program) reaches both. A hook that a generator's default calls for a part is
/// that generator's own: the second's default enum calls the second's
/// [`enum_value`](Generator::enum_value).
///
/// One library may own some definitions, and be a [`Plugin`](crate::Plugin) for all of them. It then
/// adds an impl to an item once: as the owner, or as the plugin.
pub struct PerDefinition<'g, A: ?Sized, B: ?Sized, F> {
  first: &'g A,
  second: &'g B,
  is_second: F,
}

impl<'g, A, B, F> PerDefinition<'g, A, B, F>
where
  A: Generator + ?Sized,
  B: Generator + ?Sized,
  F: Fn(Def<'_>) -> bool,
{
  /// `second` owns each definition that `is_second` picks, and `first` every other. The run's options
  /// are `first`'s.
  pub const fn new(first: &'g A, second: &'g B, is_second: F) -> Self {
    Self {
      first,
      second,
      is_second,
    }
  }
}

/// Calls the hook `$hook` of the owner of `$def`.
macro_rules! forward {
  ($self:ident, $def:expr, $hook:ident($($argument:expr),*)) => {
    if ($self.is_second)($def) {
      $self.second.$hook($($argument),*)
    } else {
      $self.first.$hook($($argument),*)
    }
  };
}

impl<A, B, F> Generator for PerDefinition<'_, A, B, F>
where
  A: Generator + ?Sized,
  B: Generator + ?Sized,
  F: Fn(Def<'_>) -> bool,
{
  type Options = A::Options;

  fn options(&self) -> &A::Options {
    self.first.options()
  }

  fn object(&self, cx: &mut GenCx<'_, '_>, def: Def<'_>) -> Items {
    forward!(self, def, object(cx, def))
  }

  fn input_object(&self, cx: &mut GenCx<'_, '_>, def: Def<'_>) -> Items {
    forward!(self, def, input_object(cx, def))
  }

  fn enumeration(&self, cx: &mut GenCx<'_, '_>, def: Def<'_>) -> Items {
    forward!(self, def, enumeration(cx, def))
  }

  fn interface(&self, cx: &mut GenCx<'_, '_>, def: Def<'_>) -> Items {
    forward!(self, def, interface(cx, def))
  }

  fn union(&self, cx: &mut GenCx<'_, '_>, def: Def<'_>) -> Items {
    forward!(self, def, union(cx, def))
  }

  fn alias(&self, cx: &mut GenCx<'_, '_>, def: Def<'_>) -> Items {
    forward!(self, def, alias(cx, def))
  }

  fn constant(&self, cx: &mut GenCx<'_, '_>, def: Def<'_>) -> Items {
    forward!(self, def, constant(cx, def))
  }

  fn other(&self, cx: &mut GenCx<'_, '_>, def: Def<'_>) -> Items {
    forward!(self, def, other(cx, def))
  }

  fn field(&self, cx: &mut GenCx<'_, '_>, owner: Def<'_>, field: Member<'_>) -> Option<FieldModel> {
    forward!(self, owner, field(cx, owner, field))
  }

  fn arguments(&self, cx: &mut GenCx<'_, '_>, owner: Def<'_>, field: Member<'_>) -> Items {
    forward!(self, owner, arguments(cx, owner, field))
  }

  fn argument(
    &self,
    cx: &mut GenCx<'_, '_>,
    owner: Def<'_>,
    argument: Member<'_>,
  ) -> Option<FieldModel> {
    forward!(self, owner, argument(cx, owner, argument))
  }

  fn enum_value(
    &self,
    cx: &mut GenCx<'_, '_>,
    owner: Def<'_>,
    value: Member<'_>,
  ) -> Option<VariantModel> {
    forward!(self, owner, enum_value(cx, owner, value))
  }

  fn one_of_field(
    &self,
    cx: &mut GenCx<'_, '_>,
    owner: Def<'_>,
    field: Member<'_>,
  ) -> Option<VariantModel> {
    forward!(self, owner, one_of_field(cx, owner, field))
  }

  fn union_member(
    &self,
    cx: &mut GenCx<'_, '_>,
    owner: Def<'_>,
    member: TypeExpr<'_>,
  ) -> Option<VariantModel> {
    forward!(self, owner, union_member(cx, owner, member))
  }

  fn rust_type(&self, cx: &mut GenCx<'_, '_>, at: Position<'_>) -> Option<RustType> {
    let owner = match &at {
      Position::Member(member) => cx.model().def(member.owner()),
      Position::UnionMember { union, .. } => *union,
      Position::TypeParamDefault { def, .. } | Position::Aliased(def) | Position::Constant(def) => {
        *def
      }
    };
    forward!(self, owner, rust_type(cx, at))
  }

  fn singular(&self, cx: &mut GenCx<'_, '_>, field: Member<'_>) -> Option<Ident> {
    let owner = cx.model().def(field.owner());
    forward!(self, owner, singular(cx, field))
  }

  fn extra_items(&self, cx: &mut GenCx<'_, '_>, def: Def<'_>) -> Items {
    forward!(self, def, extra_items(cx, def))
  }

  fn program(&self, cx: &mut GenCx<'_, '_>, model: &Model) -> Items {
    let mut items = self.first.program(cx, model);
    for item in self.second.program(cx, model) {
      items.push(item);
    }
    items
  }
}

#[cfg(test)]
mod tests;
