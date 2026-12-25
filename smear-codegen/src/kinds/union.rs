//! Unions as value enums of newtype variants.

use smear_compiler::graphqlx::{Def, TypeExpr, union_member_key};
use vitrina_codegen::{ItemModel, VariantModel};

use crate::{
  GenCx, Generator, Item, Items,
  kinds::{
    check_implements, default_impl, has_packvec_key,
    interface::marks_elsewhere,
    mutable_key_allow_attr,
    object::derives_default,
    serde,
    value_enum::{add_families, check_params, enum_model},
  },
  types::generics::check_bounds,
};

/// The base's `Generator::union`: an enum with a variant for each member the schema writes, in order.
/// Each marker of this tree that it lists writes its own impl, beside the marker.
pub(crate) fn default_union<G: Generator + ?Sized>(
  cx: &mut GenCx<'_, '_>,
  g: &G,
  def: Def<'_>,
) -> Items {
  check_implements(cx, def, false);
  check_bounds(cx, def);
  let Some(ident) = cx.rust_name(def.id()).cloned() else {
    return Items::new();
  };
  if def.type_params().next().is_some() && !check_params(cx, def) {
    return Items::new();
  }

  let mut model = enum_model(cx, def, ident);
  let form = serde::union_form(cx, def);
  if form == Some(serde::Form::Tagged) {
    model.push_item_attr(serde::tag());
  }
  let mut packvec_key = false;
  for &member in def.union_members() {
    let written = cx.model().type_expr(member);
    if let Some(mut variant) = g.union_member(cx, def, written) {
      packvec_key |= cx.union_type(member).is_some_and(has_packvec_key);
      let name = match form {
        Some(serde::Form::Tagged) => serde::tagged_object(cx, written).map(String::from),
        Some(serde::Form::Keyed) => union_member_key(cx.model(), member),
        None => None,
      };
      if let Some(attr) = name.and_then(|name| serde::rename(&name, variant.ident())) {
        variant.push_attr(attr);
      }
      model.push_variant(variant);
    }
  }
  if packvec_key {
    model.push_item_attr(mutable_key_allow_attr());
  }
  let derived = derives_default(model.derives());
  let mut items = Items::new().with(Item::model(def.location(), ItemModel::Enum(model)));
  if !derived
    && let Some(path) = cx.path_to(def.id())
    && let Some(item) = default_impl(cx, def, 0, &path)
  {
    items.push(item);
  }
  for item in marks_elsewhere(cx, def) {
    items.push(item);
  }
  items
}

/// The base's `Generator::union_member`. It has no docs: vitrina copies a variant's onto its methods,
/// and what a member's definition says is said of the definition.
pub(crate) fn default_union_member(
  cx: &GenCx<'_, '_>,
  member: TypeExpr<'_>,
) -> Option<VariantModel> {
  let ident = cx.union_variant(member.id()).cloned()?;
  let ty = cx.union_type(member.id())?.ty().clone();
  let mut variant = VariantModel::new(ident).with_payload(ty);
  add_families(
    &mut variant,
    cx.tables().claims().union_variant(member.id()),
  );
  Some(variant)
}

#[cfg(test)]
mod tests;
