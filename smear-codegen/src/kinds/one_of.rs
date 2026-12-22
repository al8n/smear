//! `@oneOf` input objects as value enums of newtype variants (design §7.5, §7.4).

use smear_compiler::graphqlx::{Def, Member};
use syn::parse_quote;
use vitrina_codegen::{EnumModel, ItemModel, TryUnwrapSpec, UnwrapSpec, VariantModel, ViewImpl};

use crate::{
  GenCx, Generator, Item, Items,
  docs::{of_definition, rustdoc},
  kinds::{
    camel_allow_attr, check_implements, deprecated_attr, has_packvec_key, mutable_key_allow_attr,
    value_enum::check_params,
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

  let mut model = EnumModel::new(ident)
    .with_vis(parse_quote!(pub))
    .with_crate_path(cx.options().vitrina())
    .with_derives(cx.options().derives().value_enums())
    .with_view_impl(ViewImpl::ByRef)
    .with_item_attr(parse_quote!(#[allow(clippy::large_enum_variant)]));

  let generics = crate::types::generics::build_generics(cx, def);
  if !generics.params.is_empty() {
    model.set_generics(generics);
  }

  model.set_docs(of_definition(cx, def, None));
  if cx.tables().names().camel_allow(def.id()) {
    model.push_item_attr(camel_allow_attr());
  }

  let mut need_mutable_key_allow = false;
  for &field_id in cx.tables().outline().members(def.id()) {
    let field = cx.model().member(field_id);
    if let Some(variant) = g.one_of_field(cx, def, field) {
      if cx.field_type(field_id).is_some_and(has_packvec_key) {
        need_mutable_key_allow = true;
      }
      model.push_variant(variant);
    }
  }
  if need_mutable_key_allow {
    model.push_item_attr(mutable_key_allow_attr());
  }

  Items::new().with(Item::model(def.location(), ItemModel::Enum(model)))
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

  if let Some(plan) = cx.tables().claims().variant(field.id()) {
    for &skipped in plan.skipped() {
      variant.families_mut().push_skip(skipped);
    }
    if plan.unwrap() {
      variant.families_mut().push_unwrap(UnwrapSpec::new());
    }
    if plan.try_unwrap() {
      variant.families_mut().push_try_unwrap(TryUnwrapSpec::new());
    }
  } else {
    variant
      .families_mut()
      .push_unwrap(UnwrapSpec::new())
      .push_try_unwrap(TryUnwrapSpec::new());
  }

  Some(variant)
}

#[cfg(test)]
mod tests;
