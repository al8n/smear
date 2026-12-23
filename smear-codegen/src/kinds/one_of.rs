//! `@oneOf` input objects as value enums of newtype variants (design §7.5, §7.4).

use smear_compiler::graphqlx::{Def, Member};
use vitrina_codegen::{ItemModel, VariantModel};

use crate::{
  GenCx, Generator, Item, Items,
  docs::rustdoc,
  kinds::{
    check_implements, deprecated_attr, has_packvec_key,
    interface::marks_elsewhere,
    mutable_key_allow_attr, serde,
    value_enum::{add_families, check_params, enum_model},
  },
};

/// The base's `Generator::input_object` implementation for `@oneOf` input objects (design §7.5).
pub(crate) fn default_one_of<G: Generator + ?Sized>(
  cx: &mut GenCx<'_, '_>,
  g: &G,
  def: Def<'_>,
) -> Items {
  check_implements(cx, def, false);
  crate::types::generics::check_bounds(cx, def);
  let Some(ident) = cx.rust_name(def.id()).cloned() else {
    return Items::new();
  };

  if def.type_params().next().is_some() && !check_params(cx, def) {
    return Items::new();
  }

  let mut model = enum_model(cx, def, ident);
  let mut need_mutable_key_allow = false;
  for &field_id in cx.tables().outline().members(def.id()) {
    let field = cx.model().member(field_id);
    if let Some(mut variant) = g.one_of_field(cx, def, field) {
      if serde::switched(cx.options()).is_some()
        && let Some(attr) = serde::rename(field.name(), variant.ident())
      {
        variant.push_attr(attr);
      }
      if cx.field_type(field_id).is_some_and(has_packvec_key) {
        need_mutable_key_allow = true;
      }
      model.push_variant(variant);
    }
  }
  if need_mutable_key_allow {
    model.push_item_attr(mutable_key_allow_attr());
  }

  let mut items = Items::new().with(Item::model(def.location(), ItemModel::Enum(model)));
  for item in marks_elsewhere(cx, def) {
    items.push(item);
  }
  items
}

/// The base's `Generator::one_of_field` implementation (design §7.5, §7.10).
pub(crate) fn default_one_of_field<G: Generator + ?Sized>(
  cx: &mut GenCx<'_, '_>,
  _g: &G,
  _owner: Def<'_>,
  field: Member<'_>,
) -> Option<VariantModel> {
  let ident = cx.tables().variant_name(field.id()).cloned()?;
  let rt = cx.field_type(field.id()).cloned()?;

  let mut variant = VariantModel::new(ident).with_payload(rt.ty().clone());
  if let Some(desc) = field.description() {
    variant.set_docs(rustdoc(desc.text()));
  }
  if let Some(attr) = deprecated_attr(cx.model(), field) {
    variant.push_attr(attr);
  }

  add_families(&mut variant, cx.tables().claims().variant(field.id()));
  Some(variant)
}

#[cfg(test)]
mod tests;
