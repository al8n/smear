//! `@oneOf` input objects as value enums of newtype variants (design §7.5, §7.4).

use std::collections::BTreeSet;

use smear_compiler::graphqlx::{Def, DefId, Diagnostic, Member};
use syn::parse_quote;
use vitrina_codegen::{EnumModel, ItemModel, TryUnwrapSpec, UnwrapSpec, VariantModel, ViewImpl};

use crate::{
  DiagnosticKind, GenCx, Generator, Item, Items,
  docs::rustdoc,
  kinds::{
    camel_allow_attr, check_implements, deprecated_attr, has_packvec_key, mutable_key_allow_attr,
  },
  rust_type::{Leaf, Lower},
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

  if def.type_params().next().is_some() && !check_generic_one_of(cx, def) {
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

  if let Some(desc) = def.description() {
    model.set_docs(rustdoc(desc.text()));
  }
  if cx.tables().names().camel_allow(def.id()) {
    model.push_item_attr(camel_allow_attr());
  }

  let mut need_mutable_key_allow = false;
  for field_id in def.input_fields() {
    let field = cx.model().member(field_id);
    if let Some(variant) = g.one_of_field(cx, def, field) {
      if cx
        .field_type(field_id)
        .and_then(|rt| rt.lower())
        .is_some_and(has_packvec_key)
      {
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

/// Checks design §5.4 / §7.5's two value-enum requirements on a generic `@oneOf`:
/// 1. every type parameter must be named by at least one variant payload outside `def`'s own
///    occurrences (otherwise rustc reports E0392);
/// 2. every bounded parameter's projection (`T::NonNull`) must be named by at least one variant
///    payload (otherwise built-in derives miss the `T::NonNull` bound).
fn check_generic_one_of(cx: &mut GenCx<'_, '_>, def: Def<'_>) -> bool {
  let mut used_params = BTreeSet::new();
  let mut used_projections = BTreeSet::new();
  for field_id in def.input_fields() {
    let Some(rt) = cx.field_type(field_id) else {
      continue;
    };
    let Some(lower) = rt.lower() else {
      continue;
    };
    collect_variant_param_uses(
      def.id(),
      lower,
      false,
      &mut used_params,
      &mut used_projections,
    );
  }

  let mut ok = true;
  for param in def.type_params() {
    if !used_params.contains(&param.index()) {
      let kind = DiagnosticKind::Unsupported;
      cx.report(
        Diagnostic::builder(kind.code(), param.location())
          .severity(kind.severity())
          .message(format!(
            "generic `@oneOf` input object `{}` has type parameter `{}` used by no variant",
            def.name(),
            param.name()
          ))
          .build(),
      );
      ok = false;
    }
  }
  for &bounded_idx in cx.bounded(def.id()).to_vec().iter() {
    if !used_projections.contains(&bounded_idx) {
      let at = def
        .type_params()
        .nth(bounded_idx as usize)
        .map_or_else(|| def.location(), |p| p.location());
      let kind = DiagnosticKind::Unsupported;
      cx.report(
        Diagnostic::builder(kind.code(), at)
          .severity(kind.severity())
          .message(format!(
            "generic `@oneOf` input object `{}` bounds a type parameter whose projection is named \
             by no variant",
            def.name()
          ))
          .build(),
      );
      ok = false;
    }
  }
  ok
}

fn collect_variant_param_uses(
  owner: DefId,
  lower: &Lower,
  inside_self: bool,
  used_params: &mut BTreeSet<u32>,
  used_projections: &mut BTreeSet<u32>,
) {
  match lower {
    Lower::Option(_, inner) | Lower::Box(inner) | Lower::Vec(_, inner) => {
      collect_variant_param_uses(owner, inner, inside_self, used_params, used_projections);
    }
    Lower::Leaf(leaf) => match leaf {
      Leaf::Param {
        def,
        index,
        non_null,
      } if *def == owner => {
        if !inside_self {
          used_params.insert(*index);
        }
        if *non_null {
          used_projections.insert(*index);
        }
      }
      Leaf::Map { key, value, .. } => {
        collect_variant_param_uses(owner, key, inside_self, used_params, used_projections);
        collect_variant_param_uses(owner, value, inside_self, used_params, used_projections);
      }
      Leaf::Set { member, .. } => {
        collect_variant_param_uses(owner, member, inside_self, used_params, used_projections);
      }
      Leaf::Generated { def, args, .. } => {
        let nested_self = inside_self || *def == owner;
        for arg in args {
          collect_variant_param_uses(owner, arg, nested_self, used_params, used_projections);
        }
      }
      Leaf::ExternGeneric { args, .. } => {
        for arg in args {
          collect_variant_param_uses(owner, arg, inside_self, used_params, used_projections);
        }
      }
      _ => {}
    },
  }
}

#[cfg(test)]
mod tests;
