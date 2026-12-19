//! Enums (design §7.4, §7.10): unit variants, derives with B-tree ordering, `as_str`, `is_`
//! predicates and view impls.

use std::collections::BTreeSet;

use smear_compiler::graphqlx::{Def, DefId, Member, Model, Namespace, TyKind};
use syn::parse_quote;
use vitrina_codegen::{AsStrSpec, CommonOptions, EnumModel, ItemModel, VariantModel, ViewImpl};

use crate::{
  GenCx, Generator, Item, Items,
  docs::rustdoc,
  kinds::{camel_allow_attr, check_implements, deprecated_attr, merge_derives},
  types::views::unit_enums_derive_copy,
  walk::{Disposition, Kind},
};

/// Documentation line appended to enums that derive `PartialOrd` and `Ord` for a B-tree collection.
pub(crate) const ORDERED_DOC: &str =
  "Ordered by declaration, because a B-tree map or set of this schema keys on it.";

/// Stage 9 (Phase 1A): finds every emitted enum the program writes as the key of a `BTreeMap` or
/// the member of a `BTreeSet` (design §7.4, T16).
pub(crate) fn ordered_enums(model: &Model, dispositions: &[Disposition]) -> BTreeSet<DefId> {
  let mut ordered = BTreeSet::new();
  for canonical in ["^::alloc::BTreeMap", "^::alloc::BTreeSet"] {
    let Some(collection_id) = model.lookup(Namespace::Type, canonical) else {
      continue;
    };
    for &ty_id in model.instantiations(collection_id) {
      let TyKind::Named(named) = model.ty(ty_id).kind() else {
        continue;
      };
      let Some(&key_ty) = named.args().first() else {
        continue;
      };
      if let TyKind::Named(key_named) = model.ty(key_ty).kind() {
        let key_def = key_named.def();
        if matches!(
          dispositions.get(key_def.get() as usize),
          Some(Disposition::Emit(Kind::Enum))
        ) {
          ordered.insert(key_def);
        }
      }
    }
  }
  ordered
}

/// The base's `Generator::enumeration` implementation (design §7.4).
pub(crate) fn default_enum<G: Generator + ?Sized>(
  cx: &mut GenCx<'_, '_>,
  g: &G,
  def: Def<'_>,
) -> Items {
  check_implements(cx, def, true);
  let Some(ident) = cx.rust_name(def.id()).cloned() else {
    return Items::new();
  };

  let ordered = cx.tables().ordered_enum(def.id());
  let mut derives = cx.options().derives().unit_enums();
  if ordered {
    derives = merge_derives(derives, &[parse_quote!(PartialOrd), parse_quote!(Ord)]);
  }

  let view_impl = if unit_enums_derive_copy(cx.options()) {
    ViewImpl::ByCopy
  } else {
    ViewImpl::ByRef
  };

  let mut docs = def
    .description()
    .map(|desc| rustdoc(desc.text()))
    .unwrap_or_default();
  if ordered {
    if !docs.is_empty() {
      docs.push(String::new());
    }
    docs.push(String::from(ORDERED_DOC));
  }

  let mut model = EnumModel::new(ident)
    .with_vis(parse_quote!(pub))
    .with_crate_path(cx.options().vitrina())
    .with_derives(derives)
    .with_docs(docs)
    .with_as_str(AsStrSpec::new().with_common(CommonOptions::new().with_constness(true)))
    .with_view_impl(view_impl);

  if cx.tables().names().camel_allow(def.id()) {
    model.push_item_attr(camel_allow_attr());
  }

  for value_id in def.enum_values() {
    let value = cx.model().member(value_id);
    if let Some(variant) = g.enum_value(cx, def, value) {
      model.push_variant(variant);
    }
  }

  Items::new().with(Item::model(def.location(), ItemModel::Enum(model)))
}

/// The base's `Generator::enum_value` implementation (design §7.4, §7.10).
pub(crate) fn default_enum_value<G: Generator + ?Sized>(
  cx: &mut GenCx<'_, '_>,
  _g: &G,
  _owner: Def<'_>,
  value: Member<'_>,
) -> Option<VariantModel> {
  let ident = cx.tables().variant_name(value.id()).cloned()?;
  let mut variant = VariantModel::new(ident).with_str(value.name().to_owned());

  if let Some(desc) = value.description() {
    variant.set_docs(rustdoc(desc.text()));
  }
  if let Some(attr) = deprecated_attr(cx.model(), value) {
    variant.push_attr(attr);
  }
  if let Some(plan) = cx.tables().claims().variant(value.id()) {
    for &skipped in plan.skipped() {
      variant.families_mut().push_skip(skipped);
    }
  }

  Some(variant)
}

#[cfg(test)]
mod tests;
