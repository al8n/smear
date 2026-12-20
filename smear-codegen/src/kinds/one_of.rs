//! `@oneOf` input objects as value enums of newtype variants (design §7.5, §7.4).

use std::{
  collections::{BTreeMap, BTreeSet},
  sync::Arc,
};

use smear_compiler::graphqlx::{Def, DefId, Diagnostic, Member, MemberId, Model, SourceMap};
use syn::parse_quote;
use vitrina_codegen::{EnumModel, ItemModel, TryUnwrapSpec, UnwrapSpec, VariantModel, ViewImpl};

use crate::{
  DiagnosticKind, GenCx, Generator, Item, Items, RustType, base,
  docs::rustdoc,
  kinds::{
    camel_allow_attr, check_implements, deprecated_attr, has_packvec_key, mutable_key_allow_attr,
  },
  rust_type::{Leaf, Lower},
  walk::{Disposition, Kind},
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

/// Computes the least fixed point of `(one_of_def, param_index)` pairs that have a well-founded
/// (non-cyclic) use in Rust across all emitted generic `@oneOf` enums.
///
/// An occurrence of another generic `@oneOf` enum `F` at argument `j` counts as using a parameter
/// only once `(F, j)` itself has a well-founded use, preventing mutually recursive `@oneOf` enums
/// from passing with parameters that Rust rejects with E0392. Generic structs carry `__phantom`
/// for every parameter, so passing a parameter through a struct counts directly.
pub(crate) fn compute_used_params(
  model: &Model,
  sources: &SourceMap,
  dispositions: &[Disposition],
  field_types: &BTreeMap<MemberId, RustType>,
) -> BTreeSet<(DefId, u32)> {
  let generic_one_ofs: BTreeSet<DefId> = model
    .defs()
    .into_iter()
    .filter(|&def_id| {
      matches!(
        dispositions.get(def_id.get() as usize),
        Some(Disposition::Emit(Kind::InputObject))
      ) && {
        let def = model.def(def_id);
        def.type_params().next().is_some() && base::is_one_of(model, sources, def)
      }
    })
    .collect();

  if generic_one_ofs.is_empty() {
    return BTreeSet::new();
  }

  let mut used: BTreeSet<(DefId, u32)> = BTreeSet::new();
  let mut waiters: BTreeMap<(DefId, u32), Vec<(DefId, &Lower)>> = BTreeMap::new();
  let mut walk: Vec<(DefId, &Lower)> = Vec::new();

  for &def_id in &generic_one_ofs {
    let def = model.def(def_id);
    for field_id in def.input_fields() {
      if let Some(lower) = field_types.get(&field_id).and_then(RustType::lower) {
        walk.push((def_id, lower));
      }
    }
  }

  while let Some((owner, lower)) = walk.pop() {
    match lower {
      Lower::Option(_, inner) | Lower::Box(inner) | Lower::Vec(_, inner) => {
        walk.push((owner, inner.as_ref()));
      }
      Lower::Leaf(leaf) => match leaf {
        Leaf::Param { def, index, .. } if *def == owner => {
          let fact = (owner, *index);
          if used.insert(fact)
            && let Some(waiting) = waiters.remove(&fact)
          {
            walk.extend(waiting);
          }
        }
        Leaf::Map { key, value, .. } => {
          walk.push((owner, key.as_ref()));
          walk.push((owner, value.as_ref()));
        }
        Leaf::Set { member, .. } => walk.push((owner, member.as_ref())),
        Leaf::Generated { def, args, .. } => {
          if generic_one_ofs.contains(def) {
            for (idx, arg) in args.iter().enumerate() {
              let key = (*def, idx as u32);
              if used.contains(&key) {
                walk.push((owner, arg.as_ref()));
              } else {
                waiters.entry(key).or_default().push((owner, arg.as_ref()));
              }
            }
          } else {
            for arg in args {
              walk.push((owner, arg.as_ref()));
            }
          }
        }
        Leaf::ExternGeneric { args, .. } => {
          for arg in args {
            walk.push((owner, arg.as_ref()));
          }
        }
        _ => {}
      },
    }
  }
  used
}

/// Checks design §5.4 / §7.5's two value-enum requirements on a generic `@oneOf`:
/// 1. every type parameter must have a well-founded (non-recursive) use across generic `@oneOf`
///    variants (otherwise rustc reports E0392);
/// 2. every bounded parameter's projection (`T::NonNull`) must be named by at least one variant
///    payload (otherwise built-in derives miss the `T::NonNull` bound).
fn check_generic_one_of(cx: &mut GenCx<'_, '_>, def: Def<'_>) -> bool {
  let mut used_projections = BTreeSet::new();
  for field_id in def.input_fields() {
    let Some(lower) = cx.field_type(field_id).and_then(RustType::lower) else {
      continue;
    };
    collect_variant_projections(def.id(), lower, &mut used_projections);
  }

  let mut ok = true;
  for param in def.type_params() {
    if !cx.tables().one_of_param_used(def.id(), param.index()) {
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

fn collect_variant_projections(owner: DefId, root: &Lower, used_projections: &mut BTreeSet<u32>) {
  let mut stack = vec![root];
  while let Some(lower) = stack.pop() {
    match lower {
      Lower::Option(_, inner) | Lower::Box(inner) | Lower::Vec(_, inner) => {
        stack.push(inner.as_ref());
      }
      Lower::Leaf(leaf) => match leaf {
        Leaf::Param {
          def,
          index,
          non_null: true,
        } if *def == owner => {
          used_projections.insert(*index);
        }
        Leaf::Map { key, value, .. } => {
          stack.push(key.as_ref());
          stack.push(value.as_ref());
        }
        Leaf::Set { member, .. } => stack.push(member.as_ref()),
        Leaf::Generated { args, .. } | Leaf::ExternGeneric { args, .. } => {
          stack.extend(args.iter().map(Arc::as_ref));
        }
        _ => {}
      },
    }
  }
}

#[cfg(test)]
mod tests;
