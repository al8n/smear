//! `@oneOf` input objects as value enums of newtype variants (design §7.5, §7.4).

use smear_compiler::graphqlx::{Def, Diagnostic, Member};
use syn::parse_quote;
use vitrina_codegen::{EnumModel, ItemModel, TryUnwrapSpec, UnwrapSpec, VariantModel, ViewImpl};

use crate::{
  DiagnosticKind, GenCx, Generator, Item, Items,
  docs::rustdoc,
  kinds::{camel_allow_attr, check_implements, deprecated_attr},
};

/// The base's `Generator::input_object` implementation for `@oneOf` input objects (design §7.5).
pub(crate) fn default_one_of<G: Generator + ?Sized>(
  cx: &mut GenCx<'_, '_>,
  g: &G,
  def: Def<'_>,
) -> Items {
  check_implements(cx, def, false);
  let Some(ident) = cx.rust_name(def.id()).cloned() else {
    return Items::new();
  };

  let mut model = EnumModel::new(ident)
    .with_vis(parse_quote!(pub))
    .with_crate_path(cx.options().vitrina())
    .with_derives(cx.options().derives().value_enums())
    .with_view_impl(ViewImpl::ByRef)
    .with_item_attr(parse_quote!(#[allow(clippy::large_enum_variant)]));

  if let Some(desc) = def.description() {
    model.set_docs(rustdoc(desc.text()));
  }
  if cx.tables().names().camel_allow(def.id()) {
    model.push_item_attr(camel_allow_attr());
  }

  for field_id in def.input_fields() {
    let field = cx.model().member(field_id);
    if let Some(variant) = g.one_of_field(cx, def, field) {
      model.push_variant(variant);
    }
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
  // Under a waived `one-of-field-not-nullable`, refuse the non-null field rather than emitting
  // misleading code (design §2.2).
  if let Some(expr_id) = field.ty()
    && cx.model().ty(cx.model().type_expr(expr_id).ty()).non_null()
  {
    let kind = DiagnosticKind::Unsupported;
    cx.report(
      Diagnostic::builder(kind.code(), field.location())
        .severity(kind.severity())
        .message("a non-null field on a `@oneOf` input object is not supported")
        .build(),
    );
    return None;
  }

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
