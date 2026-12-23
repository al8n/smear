//! Enums (design §7.4, §7.10): unit variants, derives with B-tree ordering, `as_str`, `is_`
//! predicates and view impls.

use std::collections::BTreeSet;

use smear_compiler::graphqlx::{Def, DefId, Member, Model, TyId, TyKind};
use syn::parse_quote;
use vitrina_codegen::{
  AsStrSpec, CommonOptions, EnumModel, FromStrSpec, ItemModel, VariantModel, ViewImpl,
};

use crate::{
  GenCx, Generator, Item, Items,
  docs::{of_definition, rustdoc},
  kinds::{
    camel_allow_attr, check_implements, default_impl, deprecated_attr, interface::marks_elsewhere,
    merge_derives, object::derives_default, serde,
  },
  options::DeriveKind,
  outline::{Outline, Whose},
  types::{
    Seen,
    generics::{Generics, emitted_default_flags},
    position_repr,
    size::Sizes,
    views::unit_enums_derive_copy,
  },
  walk::{Disposition, Kind},
};

/// Documentation line appended to enums that derive `PartialOrd` and `Ord` for a B-tree collection.
pub(crate) const ORDERED_DOC: &str =
  "Ordered by declaration, because a B-tree map or set of this schema keys on it.";

/// Stage 9: finds every enum the program writes as the key of a `BTreeMap` or the member
/// of a `BTreeSet`, directly or through a B-tree-keyed type parameter (design §7.4, T16, CG6).
///
/// It is read as if the run had no plan: the run that writes an enum orders it when any run of the
/// analysis could key a B-tree on it.
pub(crate) fn ordered_enums(
  model: &Model,
  outline: &Outline,
  routes: Seen<'_>,
  generics: &Generics,
  sizes: &Sizes,
) -> BTreeSet<DefId> {
  let mut ordered = BTreeSet::new();
  let mut mark_if_enum = |ty_id: TyId| {
    if let TyKind::Named(key_named) = model.ty(ty_id).kind() {
      let key_def = key_named.def();
      if matches!(outline.in_program(key_def), Disposition::Emit(Kind::Enum)) {
        ordered.insert(key_def);
      }
    }
  };

  // Direct closed instantiations of every B-tree collection (built-in or routed via `@extern` /
  // schema `@repr(for:)`).
  for collection_id in model.defs() {
    if !routes.is_btree(collection_id) {
      continue;
    }
    for &ty_id in model.instantiations(collection_id) {
      #[cfg(test)]
      crate::steps::tick();
      if let TyKind::Named(named) = model.ty(ty_id).kind()
        && let Some(&key_ty) = named.args().first()
      {
        mark_if_enum(key_ty);
      }
    }
  }

  // Closed instantiations of unrouted generic definitions whose parameters reach a B-tree key
  // (CG6). A routed definition's instantiations belong to its routed Rust type, handled above if
  // that route is itself a B-tree collection.
  for &(def_id, param_idx) in generics.btree_keyed_entries() {
    if routes.is_routed(def_id) {
      continue;
    }
    for &ty_id in model.instantiations(def_id) {
      #[cfg(test)]
      crate::steps::tick();
      if let TyKind::Named(named) = model.ty(ty_id).kind()
        && let Some(&arg_ty) = named.args().get(param_idx as usize)
      {
        mark_if_enum(arg_ty);
      }
    }
  }

  // Open occurrences inside generic definitions (e.g., `BTreeMap<Color, V>` or `Ranked<Color, V>`)
  // and emitted type parameter defaults (including chained defaults such as `Duo<A = Color, K = A>`
  // where `K` is B-tree-keyed) are not in `Model::instantiations`, so walk them directly.
  for def_id in model.defs() {
    let Disposition::Emit(Kind::Object | Kind::InputObject { .. } | Kind::Union | Kind::Alias) =
      outline.in_program(def_id)
    else {
      continue;
    };
    let def = model.def(def_id);
    let mut stack: Vec<TyId> = Vec::new();
    for &member_id in outline.schema_members(def_id) {
      #[cfg(test)]
      crate::steps::tick();
      let member = model.member(member_id);
      if position_repr(model, member).is_some() {
        continue;
      }
      if let Some(expr_id) = member.ty() {
        stack.push(model.type_expr(expr_id).ty());
      }
    }
    let union = def.union_members().iter();
    stack.extend(union.map(|&member| model.type_expr(member).ty()));
    stack.extend(def.aliased().map(|of| model.type_expr(of).ty()));
    let params: Vec<_> = def.type_params().collect();
    let emit_flags = emitted_default_flags(model, def, sizes);
    // CG4 guarantees emitted parameter defaults only reference strictly earlier parameters, so one
    // forward pass resolves every chained default target in O(n).
    let mut resolved_defaults: Vec<Option<TyId>> = vec![None; params.len()];
    for (idx, (param, &emitted)) in params.iter().zip(emit_flags.iter()).enumerate() {
      #[cfg(test)]
      crate::steps::tick();
      if !emitted {
        continue;
      }
      let Some(expr_id) = param.default() else {
        continue;
      };
      let default_ty = model.type_expr(expr_id).ty();
      stack.push(default_ty);
      let terminal = match model.ty(default_ty).kind() {
        TyKind::Param(p) if p.def() == def_id => {
          let target = p.index() as usize;
          if target < idx {
            resolved_defaults[target]
          } else {
            None
          }
        }
        _ => Some(default_ty),
      };
      resolved_defaults[idx] = terminal;
      if generics.is_btree_keyed(def_id, param.index())
        && let Some(terminal_ty) = terminal
      {
        mark_if_enum(terminal_ty);
      }
    }
    // No run writes a type past the ceiling, and a member that every run leaves out was not judged.
    stack.retain(|&ty_id| sizes.fits(model, ty_id));
    while let Some(ty_id) = stack.pop() {
      #[cfg(test)]
      crate::steps::tick();
      match model.ty(ty_id).kind() {
        TyKind::List(elem) => stack.push(elem),
        TyKind::Named(named) => {
          let target = named.def();
          if routes.is_routed(target) {
            if routes.is_generic_routed(target) {
              if routes.is_btree(target)
                && let Some(&key_ty) = named.args().first()
              {
                mark_if_enum(key_ty);
              }
              stack.extend(named.args().iter().copied());
            }
            continue;
          }
          if routes.is_btree(target)
            && let Some(&key_ty) = named.args().first()
          {
            mark_if_enum(key_ty);
          }
          for (idx, &arg_ty) in named.args().iter().enumerate() {
            if generics.is_btree_keyed(target, idx as u32) {
              mark_if_enum(arg_ty);
            }
            stack.push(arg_ty);
          }
        }
        _ => {}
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
  let mut derives = cx.options().derives_of(DeriveKind::UnitEnum);
  if ordered {
    derives = merge_derives(derives, &[parse_quote!(PartialOrd), parse_quote!(Ord)]);
  }

  let view_impl = if unit_enums_derive_copy(cx.options()) {
    ViewImpl::ByCopy
  } else {
    ViewImpl::ByRef
  };

  let mut model = EnumModel::new(ident)
    .with_vis(parse_quote!(pub))
    .with_crate_path(cx.options().vitrina())
    .with_derives(derives)
    .with_docs(of_definition(cx, def, ordered.then_some(ORDERED_DOC)))
    .with_as_str(AsStrSpec::new().with_common(CommonOptions::new().with_constness(true)))
    .with_view_impl(view_impl);

  if cx.tables().names().camel_allow(def.id()) {
    model.push_item_attr(camel_allow_attr());
  }
  for attr in serde::item_attrs(cx, Whose::Def(def.id())) {
    model.push_item_attr(attr);
  }
  if cx.options().display() {
    model.set_display(true);
    // With no name for its error, which was reported, an enum is not read from a string.
    if let Some(error) = cx.tables().names().parse_error(def.id()) {
      model.set_parse(FromStrSpec::new().with_error(error.clone()));
    }
  }

  for &value_id in cx.tables().outline().members(def.id()) {
    let value = cx.model().member(value_id);
    if let Some(mut variant) = g.enum_value(cx, def, value) {
      if serde::switched(cx.options()).is_some()
        && let Some(attr) = serde::rename(value.name(), variant.ident())
      {
        variant.push_attr(attr);
      }
      model.push_variant(variant);
    }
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
