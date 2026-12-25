//! What every value enum with type parameters must have, a `@oneOf`'s and a union's alike: its variants
//! are all that Rust sees of its parameters.

use std::{
  collections::{BTreeMap, BTreeSet},
  rc::Rc,
};

use smear_compiler::graphqlx::{Def, DefId, Diagnostic, MemberId, Model, TyKind, TypeExprId};
use syn::{Ident, ext::IdentExt, parse_quote};
use tokora::diagnostic::Location;
use vitrina_codegen::{EnumModel, ItemModel, TryUnwrapSpec, UnwrapSpec, VariantModel, ViewImpl};

use crate::{
  DiagnosticKind, GenCx, ItemBody, Items, RustType,
  docs::of_definition,
  kinds::{camel_allow_attr, families::VariantPlan, serde},
  options::DeriveKind,
  outline::{Outline, Whose},
  rust_type::{Leaf, Lower},
  types::generics::build_generics,
  walk::{Disposition, Kind},
};

/// The enum `ident` of `def`, a `@oneOf` or a union, with no variant yet.
pub(crate) fn enum_model(cx: &GenCx<'_, '_>, def: Def<'_>, ident: Ident) -> EnumModel {
  let mut model = EnumModel::new(ident)
    .with_vis(parse_quote!(pub))
    .with_crate_path(cx.options().vitrina())
    .with_derives(cx.options().derives_of(DeriveKind::ValueEnum))
    .with_view_impl(ViewImpl::ByRef)
    .with_item_attr(parse_quote!(#[allow(clippy::large_enum_variant)]));
  let generics = build_generics(cx, def);
  if !generics.params.is_empty() {
    model.set_generics(generics);
  }
  model.set_docs(of_definition(cx, def, None));
  if cx.tables().names().camel_allow(def.id()) {
    model.push_item_attr(camel_allow_attr());
  }
  for attr in serde::item_attrs(cx, Whose::Def(def.id())) {
    model.push_item_attr(attr);
  }
  model
}

/// Gives `variant` the methods that `plan` leaves it: with no plan, all of them.
pub(crate) fn add_families(variant: &mut VariantModel, plan: Option<&VariantPlan>) {
  let families = variant.families_mut();
  for &skipped in plan.map_or(&[][..], VariantPlan::skipped) {
    families.push_skip(skipped);
  }
  if plan.is_none_or(VariantPlan::unwrap) {
    families.push_unwrap(UnwrapSpec::new());
  }
  if plan.is_none_or(VariantPlan::try_unwrap) {
    families.push_try_unwrap(TryUnwrapSpec::new());
  }
}

/// Whether the variants of the union `def`'s enum, among `items`, have a name each; each whose name an
/// earlier one has is reported. It
/// reads the enum as the hooks left it, since one may have renamed a variant, dropped it or added it.
pub(crate) fn check_names(cx: &mut GenCx<'_, '_>, def: Def<'_>, items: &Items) -> bool {
  let model = cx.model();
  let name = cx.rust_name(def.id());
  let Some(item) = items.iter().find_map(|item| match item.body() {
    ItemBody::Model(ItemModel::Enum(item)) if Some(item.ident()) == name => Some(item),
    _ => None,
  }) else {
    return true;
  };
  // The members of each name, in order: the variants of that name are theirs, in that order.
  let mut members: BTreeMap<String, Vec<TypeExprId>> = BTreeMap::new();
  for &member in def.union_members() {
    if let Some(name) = cx.union_variant(member) {
      let named = members.entry(name.unraw().to_string()).or_default();
      named.push(member);
    }
  }
  let mut distinct = true;
  // The first variant of each name, and how many have it.
  let mut seen: BTreeMap<String, (Option<TypeExprId>, usize)> = BTreeMap::new();
  for variant in item.variants() {
    #[cfg(test)]
    crate::steps::tick();
    let name = variant.ident().unraw().to_string();
    let member = |nth: usize| members.get(&name).and_then(|named| named.get(nth)).copied();
    let Some((first, count)) = seen.get_mut(&name) else {
      let first = member(0);
      seen.insert(name, (first, 1));
      continue;
    };
    let (first, later) = (*first, member(*count));
    *count += 1;
    let at = |member: Option<TypeExprId>| -> Location {
      member.map_or_else(|| def.location(), |id| model.type_expr(id).location())
    };
    let named = |member: Option<TypeExprId>| match model.ty(model.type_expr(member?).ty()).kind() {
      TyKind::Named(named) => Some(named.def()),
      _ => None,
    };
    let help = if named(first).is_some() && named(first) == named(later) {
      "name one of them through an alias, `type Users = Page<User>`, or rename one in the \
       `union_member` hook"
    } else {
      "rename one where it is imported, `use geo::User as GeoUser`, or give one definition a Rust \
       name with `@rust(name: \"…\")`, or rename one in the `union_member` hook"
    };
    let kind = DiagnosticKind::NameCollision;
    cx.report(
      Diagnostic::builder(kind.code(), at(later))
        .severity(kind.severity())
        .message(format!(
          "two variants of the union `{}` are named `{name}`",
          def.name()
        ))
        .label(at(first), "the first")
        .help(help)
        .build(),
    );
    distinct = false;
  }
  distinct
}

/// Computes the least fixed point of `(value_enum, param_index)` pairs that have a well-founded
/// (non-cyclic) use in Rust across all emitted generic value enums.
///
/// An occurrence of another generic value enum `F` at argument `j` counts as using a parameter
/// only once `(F, j)` itself has a well-founded use, preventing mutually recursive enums
/// from passing with parameters that Rust rejects with E0392. Generic structs carry `__phantom`
/// for every parameter, so passing a parameter through a struct counts directly.
pub(crate) fn compute_used_params(
  model: &Model,
  outline: &Outline,
  field_types: &BTreeMap<MemberId, RustType>,
  union_types: &BTreeMap<TypeExprId, RustType>,
) -> BTreeSet<(DefId, u32)> {
  let generic_enums: BTreeSet<DefId> = model
    .defs()
    .into_iter()
    .filter(|&def_id| {
      matches!(
        outline.disposition(def_id),
        Disposition::Emit(Kind::InputObject { one_of: true } | Kind::Union)
      ) && model.def(def_id).type_params().next().is_some()
    })
    .collect();

  if generic_enums.is_empty() {
    return BTreeSet::new();
  }

  let mut used: BTreeSet<(DefId, u32)> = BTreeSet::new();
  let mut waiters: BTreeMap<(DefId, u32), Vec<(DefId, &Lower)>> = BTreeMap::new();
  let mut walk: Vec<(DefId, &Lower)> = Vec::new();

  for &def_id in &generic_enums {
    for field_id in outline.members(def_id) {
      if let Some(rust_type) = field_types.get(field_id) {
        walk.push((def_id, rust_type.lower().as_ref()));
      }
    }
    for member in model.def(def_id).union_members() {
      if let Some(rust_type) = union_types.get(member) {
        walk.push((def_id, rust_type.lower().as_ref()));
      }
    }
  }

  while let Some((owner, lower)) = walk.pop() {
    #[cfg(test)]
    crate::steps::tick();
    match lower {
      Lower::Option(inner) | Lower::Presence(inner) | Lower::Box(inner) | Lower::Vec(inner) => {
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
          if generic_enums.contains(def) {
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
        Leaf::Interface { args, .. } | Leaf::ExternGeneric { args, .. } => {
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

/// Checks the two requirements on `def`, a value enum with type parameters:
/// 1. every type parameter must have a well-founded (non-recursive) use across generic value
///    enums (otherwise rustc reports E0392);
/// 2. every bounded parameter's projection (`T::NonNull`) must be named by at least one variant
///    payload (otherwise built-in derives miss the `T::NonNull` bound).
pub(crate) fn check_params(cx: &mut GenCx<'_, '_>, def: Def<'_>) -> bool {
  let what = if cx.tables().is_one_of(def.id()) {
    "`@oneOf` input object"
  } else {
    "union"
  };
  let mut used_projections = BTreeSet::new();
  for &field_id in cx.tables().outline().members(def.id()) {
    if let Some(rust_type) = cx.field_type(field_id) {
      collect_variant_projections(def.id(), rust_type.lower(), &mut used_projections);
    }
  }
  for &member in def.union_members() {
    if let Some(rust_type) = cx.tables().union_type(member) {
      collect_variant_projections(def.id(), rust_type.lower(), &mut used_projections);
    }
  }

  let mut ok = true;
  for param in def.type_params() {
    if !cx.tables().param_used(def.id(), param.index()) {
      let kind = DiagnosticKind::Unsupported;
      cx.report(
        Diagnostic::builder(kind.code(), param.location())
          .severity(kind.severity())
          .message(format!(
            "generic {what} `{}` has type parameter `{}` used by no variant",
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
            "generic {what} `{}` bounds a type parameter whose projection is named \
             by no variant",
            def.name()
          ))
          .help(
            "hold the member through an object with no type parameter, or have the item it passes \
             the parameter to read it one way",
          )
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
      Lower::Option(inner) | Lower::Presence(inner) | Lower::Box(inner) | Lower::Vec(inner) => {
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
        Leaf::Generated { args, .. }
        | Leaf::Interface { args, .. }
        | Leaf::ExternGeneric { args, .. } => {
          stack.extend(args.iter().map(Rc::as_ref));
        }
        _ => {}
      },
    }
  }
}
