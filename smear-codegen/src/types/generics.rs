//! Stage 6: the three least fixed points over generic definitions (design §5.3, §5.4, §7.4; CG4,
//! CG6):
//!
//! 1. **bounded** (`T: ::vitrina::Nullness<…Scope>`): parameters whose non-null projection `T::NonNull`
//!    the item reads directly or passes to another bounded parameter;
//! 2. **held by value**: parameters a generic struct or `@oneOf` enum holds without indirection,
//!    which Stage 8's recursion graph follows through generic instantiations;
//! 3. **B-tree-keyed**: parameters that reach a `BTreeMap` key or `BTreeSet` member, which Stage 9
//!    uses to derive `PartialOrd`/`Ord` on enums passed through them.

use std::collections::{BTreeMap, BTreeSet};

use proc_macro2::Span;
use smear_compiler::graphqlx::{Def, DefId, Diagnostic, MemberId, Model, SourceMap, TyId, TyKind};
use syn::{
  GenericParam, Generics as SynGenerics, Ident, Type, TypeParam, TypeParamBound, parse_quote,
};

use crate::{
  DiagnosticKind, GenCx, base,
  types::{Reprs, position_repr},
  walk::{Disposition, Kind},
};

/// Stage 6's three least fixed points across all emitted generic definitions.
pub(crate) struct Generics {
  /// Sorted bounded parameter indices per generic definition.
  bounded: BTreeMap<DefId, Vec<u32>>,
  /// `(def, param_index)` pairs held by value (no `Box`/`Vec`/collection indirection).
  held_by_value: BTreeSet<(DefId, u32)>,
  /// `(def, param_index)` pairs reaching a `BTreeMap` key or `BTreeSet` member.
  btree_keyed: BTreeSet<(DefId, u32)>,
}

impl Generics {
  /// An empty table, before Stage 6 runs.
  pub(crate) fn empty() -> Self {
    Self {
      bounded: BTreeMap::new(),
      held_by_value: BTreeSet::new(),
      btree_keyed: BTreeSet::new(),
    }
  }

  /// Stage 6: computes `bounded`, `held_by_value`, and `btree_keyed` as least fixed points over
  /// every emitted generic definition.
  pub(crate) fn build(
    model: &Model,
    sources: &SourceMap,
    dispositions: &[Disposition],
    reprs: &Reprs,
  ) -> Self {
    let emitted_generics: Vec<(DefId, Kind, bool)> = model
      .defs()
      .into_iter()
      .filter_map(|def_id| {
        let Disposition::Emit(kind @ (Kind::Object | Kind::InputObject)) =
          dispositions.get(def_id.get() as usize).copied()?
        else {
          return None;
        };
        let def = model.def(def_id);
        if def.type_params().next().is_none() {
          return None;
        }
        let is_one_of = kind == Kind::InputObject && base::is_one_of(model, sources, def);
        Some((def_id, kind, is_one_of))
      })
      .collect();

    // 1. Bounded parameters least fixed point (design §5.4).
    let mut bounded_set: BTreeSet<(DefId, u32)> = BTreeSet::new();
    loop {
      let before = bounded_set.len();
      for &(def_id, kind, is_one_of) in &emitted_generics {
        let def = model.def(def_id);
        for member_id in def_members(def, kind) {
          let member = model.member(member_id);
          if position_repr(model, member).is_some() {
            continue;
          }
          let Some(expr_id) = member.ty() else {
            continue;
          };
          let ty_id = model.type_expr(expr_id).ty();
          collect_bounded(model, reprs, def_id, ty_id, is_one_of, &mut bounded_set);
        }

        // Emitted trailing defaults (CG4) are part of the Rust item signature, so any `P!` or
        // bounded occurrence in an emitted default also bounds `P`.
        let emit_flags = emitted_default_flags(model, def);
        for (param, &emit) in def.type_params().zip(emit_flags.iter()) {
          if !emit {
            continue;
          }
          if let Some(default_expr) = param.default() {
            let ty_id = model.type_expr(default_expr).ty();
            collect_bounded(model, reprs, def_id, ty_id, false, &mut bounded_set);
          }
        }
      }
      if bounded_set.len() == before {
        break;
      }
    }

    let mut bounded: BTreeMap<DefId, Vec<u32>> = BTreeMap::new();
    for &(def_id, idx) in &bounded_set {
      bounded.entry(def_id).or_default().push(idx);
    }

    // 2. Held-by-value least fixed point (design §5.3).
    let mut held_by_value: BTreeSet<(DefId, u32)> = BTreeSet::new();
    loop {
      let before = held_by_value.len();
      for &(def_id, kind, _) in &emitted_generics {
        let def = model.def(def_id);
        for member_id in def_members(def, kind) {
          let member = model.member(member_id);
          if position_repr(model, member).is_some() || crate::types::wrap::has_heap(model, member) {
            continue;
          }
          let Some(expr_id) = member.ty() else {
            continue;
          };
          let ty_id = model.type_expr(expr_id).ty();
          collect_held_by_value(
            model,
            dispositions,
            reprs,
            def_id,
            ty_id,
            &mut held_by_value,
          );
        }
      }
      if held_by_value.len() == before {
        break;
      }
    }

    // 3. B-tree-keyed least fixed point (design §7.4, CG6).
    let mut btree_keyed: BTreeSet<(DefId, u32)> = BTreeSet::new();
    loop {
      let before = btree_keyed.len();
      for &(def_id, kind, _) in &emitted_generics {
        let def = model.def(def_id);
        for member_id in def_members(def, kind) {
          let member = model.member(member_id);
          if position_repr(model, member).is_some() {
            continue;
          }
          let Some(expr_id) = member.ty() else {
            continue;
          };
          let ty_id = model.type_expr(expr_id).ty();
          collect_btree_keyed(model, reprs, def_id, ty_id, &mut btree_keyed);
        }
        for param in def.type_params() {
          if let Some(default_expr) = param.default() {
            let ty_id = model.type_expr(default_expr).ty();
            collect_btree_keyed(model, reprs, def_id, ty_id, &mut btree_keyed);
          }
        }
      }
      if btree_keyed.len() == before {
        break;
      }
    }

    Self {
      bounded,
      held_by_value,
      btree_keyed,
    }
  }

  /// The sorted indices of `def`'s type parameters that carry `vitrina::Nullness<Scope>`.
  #[inline]
  pub(crate) fn bounded(&self, def: DefId) -> &[u32] {
    self.bounded.get(&def).map_or(&[], Vec::as_slice)
  }

  /// Whether parameter `index` of `def` is bounded by `vitrina::Nullness<Scope>`.
  #[inline]
  pub(crate) fn is_bounded(&self, def: DefId, index: u32) -> bool {
    self.bounded(def).binary_search(&index).is_ok()
  }

  /// Whether parameter `index` of `def` is held by value without indirection (design §5.3).
  #[inline]
  pub(crate) fn held_by_value(&self, def: DefId, index: u32) -> bool {
    self.held_by_value.contains(&(def, index))
  }

  /// Whether parameter `index` of `def` reaches a `BTreeMap` key or `BTreeSet` member (CG6).
  #[cfg_attr(
    not(test),
    expect(
      dead_code,
      reason = "tests query individual parameter btree-keyed status"
    )
  )]
  #[inline]
  pub(crate) fn btree_keyed(&self, def: DefId, index: u32) -> bool {
    self.btree_keyed.contains(&(def, index))
  }

  /// Every `(def, param_index)` pair reaching a `BTreeMap` key or `BTreeSet` member.
  #[inline]
  pub(crate) fn btree_keyed_entries(&self) -> &BTreeSet<(DefId, u32)> {
    &self.btree_keyed
  }
}

/// Returns the fields or input fields of `def` according to `kind`.
fn def_members(def: Def<'_>, kind: Kind) -> impl Iterator<Item = MemberId> {
  let range = match kind {
    Kind::InputObject => def.input_fields(),
    _ => def.fields(),
  };
  range.into_iter()
}

/// Rule 1 & Rule 2 traversal for `bounded` (design §5.4).
fn collect_bounded(
  model: &Model,
  reprs: &Reprs,
  owner: DefId,
  root_ty: TyId,
  force_non_null: bool,
  bounded: &mut BTreeSet<(DefId, u32)>,
) {
  let mut stack = vec![(root_ty, force_non_null)];
  while let Some((ty_id, forced)) = stack.pop() {
    let ty = model.ty(ty_id);
    match ty.kind() {
      TyKind::Param(param) if param.def() == owner => {
        if forced || ty.non_null() {
          bounded.insert((owner, param.index()));
        }
      }
      TyKind::List(elem) => stack.push((elem, false)),
      TyKind::Named(named) => {
        if reprs.is_concrete_routed(named.def()) {
          continue;
        }
        let target = named.def();
        for (idx, &arg_ty_id) in named.args().iter().enumerate() {
          // Rule 2: passing `P` or `P!` to a bounded parameter of `target` bounds `P`.
          if bounded.contains(&(target, idx as u32))
            && let TyKind::Param(param) = model.ty(arg_ty_id).kind()
            && param.def() == owner
          {
            bounded.insert((owner, param.index()));
          }
          // Recurse into every argument (note: collection keys/members are already `non_null()`
          // in `NamedTy::args()`, so Rule 1 naturally fires on them here).
          stack.push((arg_ty_id, false));
        }
      }
      _ => {}
    }
  }
}

/// Traversal for `held_by_value` (design §5.3).
fn collect_held_by_value(
  model: &Model,
  dispositions: &[Disposition],
  reprs: &Reprs,
  owner: DefId,
  root_ty: TyId,
  held: &mut BTreeSet<(DefId, u32)>,
) {
  let mut stack = vec![root_ty];
  while let Some(ty_id) = stack.pop() {
    match model.ty(ty_id).kind() {
      TyKind::Param(param) if param.def() == owner => {
        held.insert((owner, param.index()));
      }
      TyKind::Named(named) => {
        let target = named.def();
        if reprs.is_concrete_routed(target) || reprs.is_builtin_collection(target) {
          continue;
        }
        let target_def = model.def(target);
        if reprs.is_generic_routed(target) {
          // An extern generic scalar that is no collection counts every argument as held by value.
          if target_def.collection().is_none() {
            for &arg in named.args() {
              stack.push(arg);
            }
          }
          continue;
        }
        if matches!(
          dispositions.get(target.get() as usize),
          Some(Disposition::Emit(Kind::Object | Kind::InputObject))
        ) {
          for (idx, &arg) in named.args().iter().enumerate() {
            if held.contains(&(target, idx as u32)) {
              stack.push(arg);
            }
          }
        }
      }
      // Lists (`Vec`) and unresolved types hold no parameter by value.
      _ => {}
    }
  }
}

/// Traversal for `btree_keyed` (design §7.4, CG6).
fn collect_btree_keyed(
  model: &Model,
  reprs: &Reprs,
  owner: DefId,
  root_ty: TyId,
  keyed: &mut BTreeSet<(DefId, u32)>,
) {
  let mut stack = vec![root_ty];
  while let Some(ty_id) = stack.pop() {
    match model.ty(ty_id).kind() {
      TyKind::List(elem) => stack.push(elem),
      TyKind::Named(named) => {
        let target = named.def();
        if reprs.is_concrete_routed(target) {
          continue;
        }
        if reprs.is_btree(target)
          && let Some(&first_arg) = named.args().first()
          && let TyKind::Param(param) = model.ty(first_arg).kind()
          && param.def() == owner
        {
          keyed.insert((owner, param.index()));
        }
        for (idx, &arg_ty_id) in named.args().iter().enumerate() {
          if keyed.contains(&(target, idx as u32))
            && let TyKind::Param(param) = model.ty(arg_ty_id).kind()
            && param.def() == owner
          {
            keyed.insert((owner, param.index()));
          }
          stack.push(arg_ty_id);
        }
      }
      _ => {}
    }
  }
}

/// Computes, for each type parameter of `def`, whether its default may be emitted in Rust as part
/// of a trailing suffix (design §5.4, CG4): a parameter keeps its default iff it has one, that
/// default names no parameter of `def` at or after its own index, and every later parameter keeps
/// its default too.
pub(crate) fn emitted_default_flags(model: &Model, def: Def<'_>) -> Vec<bool> {
  let params: Vec<_> = def.type_params().collect();
  let mut flags = vec![false; params.len()];
  let mut suffix_open = true;
  for i in (0..params.len()).rev() {
    if !suffix_open {
      continue;
    }
    let Some(default_expr) = params[i].default() else {
      suffix_open = false;
      continue;
    };
    let ty_id = model.type_expr(default_expr).ty();
    if mentions_param_from(model, def.id(), ty_id, i as u32) {
      suffix_open = false;
    } else {
      flags[i] = true;
    }
  }
  flags
}

/// Whether `root_ty` references any parameter `(owner, idx)` with `idx >= min_index`.
fn mentions_param_from(model: &Model, owner: DefId, root_ty: TyId, min_index: u32) -> bool {
  let mut stack = vec![root_ty];
  while let Some(ty_id) = stack.pop() {
    match model.ty(ty_id).kind() {
      TyKind::Param(param) if param.def() == owner && param.index() >= min_index => return true,
      TyKind::List(elem) => stack.push(elem),
      TyKind::Named(named) => stack.extend(named.args().iter().copied()),
      _ => {}
    }
  }
  false
}

/// Checks `def.bounds()` (`where T: …`): drops `core`'s `MapKey` silently and reports every other
/// bound as `smear::codegen::unsupported` in Part 1 (design §5.4, T5).
pub(crate) fn check_bounds(cx: &mut GenCx<'_, '_>, def: Def<'_>) {
  let model = cx.model();
  let map_key = model.builtins().map_key();
  for bound in def.bounds() {
    let expr = model.type_expr(bound.interface());
    match model.ty(expr.ty()).kind() {
      TyKind::Unresolved => {
        cx.report_unresolved(expr.location(), "this bound did not resolve");
      }
      TyKind::Named(named) if named.def() == map_key => {
        // `MapKey` is dropped: Rust collections carry their own key bounds where used.
      }
      _ => {
        let kind = DiagnosticKind::Unsupported;
        cx.report(
          Diagnostic::builder(kind.code(), bound.location())
            .severity(kind.severity())
            .message("a type parameter bound is not generated by this release")
            .build(),
        );
      }
    }
  }
}

/// Builds the `syn::Generics` for a generic item `def`, with `vitrina::Nullness<Scope>` bounds on
/// bounded parameters and trailing defaults per CG4.
pub(crate) fn build_generics(cx: &GenCx<'_, '_>, def: Def<'_>) -> SynGenerics {
  let params_list: Vec<_> = def.type_params().collect();
  if params_list.is_empty() {
    return SynGenerics::default();
  }

  let emit_flags = emitted_default_flags(cx.model(), def);
  let scope_path = cx.scope_path();
  let vitrina_path = cx.options().vitrina();

  let mut generics = SynGenerics {
    lt_token: Some(Default::default()),
    params: Default::default(),
    gt_token: Some(Default::default()),
    where_clause: None,
  };

  for (param, &emit_default) in params_list.iter().zip(emit_flags.iter()) {
    let Some(ident) = cx.tables().names().type_param(def.id(), param.index()) else {
      continue;
    };
    let mut bounds: syn::punctuated::Punctuated<TypeParamBound, syn::Token![+]> =
      Default::default();
    if cx.tables().generics().is_bounded(def.id(), param.index()) {
      bounds.push(parse_quote!(#vitrina_path::Nullness<#scope_path>));
    }
    let default = if emit_default {
      cx.tables()
        .param_default(def.id(), param.index())
        .map(|rt| rt.ty().clone())
    } else {
      None
    };
    let tp = TypeParam {
      attrs: Vec::new(),
      ident: ident.clone(),
      colon_token: if bounds.is_empty() {
        None
      } else {
        Some(Default::default())
      },
      bounds,
      eq_token: default.as_ref().map(|_| Default::default()),
      default,
    };
    generics.params.push(GenericParam::Type(tp));
  }

  generics
}

/// Builds the `__phantom` marker field for a generic struct (design §5.4, T2):
/// `__phantom: ::core::marker::PhantomData<fn() -> (T, …, T::NonNull, …)>`, with every family
/// skipped and `Init::Value(::core::marker::PhantomData)`.
pub(crate) fn build_phantom_field(
  cx: &GenCx<'_, '_>,
  def: Def<'_>,
) -> Option<vitrina_codegen::FieldModel> {
  let mut elems: Vec<Type> = Vec::new();
  for param in def.type_params() {
    let ident = cx.tables().names().type_param(def.id(), param.index())?;
    elems.push(parse_quote!(#ident));
  }
  if elems.is_empty() {
    return None;
  }
  for &idx in cx.bounded(def.id()) {
    let ident = cx.tables().names().type_param(def.id(), idx)?;
    elems.push(parse_quote!(#ident::NonNull));
  }
  let tuple_ty: Type = if elems.len() == 1 {
    let only = &elems[0];
    parse_quote!((#only,))
  } else {
    parse_quote!((#(#elems),*))
  };
  let phantom_ty: Type = parse_quote!(::core::marker::PhantomData<fn() -> #tuple_ty>);

  let field = vitrina_codegen::FieldModel::new(
    vitrina_codegen::FieldIdent::Named(Ident::new("__phantom", Span::call_site())),
    phantom_ty,
  )
  .with_families(vitrina_codegen::Families::new().with_skip_all(true))
  .with_ctor_role(
    vitrina_codegen::CtorRole::new().with_init(vitrina_codegen::Init::Value(parse_quote!(
      ::core::marker::PhantomData
    ))),
  );
  Some(field)
}

#[cfg(test)]
mod tests;
