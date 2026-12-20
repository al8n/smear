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
  GenericParam, Generics as SynGenerics, Ident, Path, Type, TypeParam, TypeParamBound,
  ext::IdentExt,
  parse_quote,
  visit_mut::{self, VisitMut},
};

use crate::{
  DiagnosticKind, GenCx, base,
  facts::Facts,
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
  /// Stage 6: computes `bounded`, `held_by_value`, and `btree_keyed` as least fixed points over
  /// every emitted generic definition.
  pub(crate) fn build(
    model: &Model,
    sources: &SourceMap,
    dispositions: &[Disposition],
    reprs: &Reprs,
    facts: &Facts,
  ) -> Self {
    let def_count = model.defs().len() as usize;
    let mut is_emitted_generic = vec![false; def_count];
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
        def.type_params().next()?;
        is_emitted_generic[def_id.get() as usize] = true;
        let is_one_of = kind == Kind::InputObject && base::is_one_of(model, sources, def);
        Some((def_id, kind, is_one_of))
      })
      .collect();

    // Precompute CG4 emitted trailing default flags once per emitted generic definition.
    let emit_flags_by_def: Vec<Vec<bool>> = emitted_generics
      .iter()
      .map(|&(def_id, _, _)| emitted_default_flags(model, model.def(def_id)))
      .collect();

    // 1. Bounded parameters least fixed point in O(V + E) via reverse-dependency worklist
    //    (design §5.4).
    let mut bounded_set: BTreeSet<(DefId, u32)> = BTreeSet::new();
    let mut bounded_rev: BTreeMap<(DefId, u32), Vec<(DefId, u32)>> = BTreeMap::new();
    let mut bounded_work: Vec<(DefId, u32)> = Vec::new();
    for (&(def_id, kind, is_one_of), emit_flags) in
      emitted_generics.iter().zip(emit_flags_by_def.iter())
    {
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
        seed_bounded(
          model,
          reprs,
          &is_emitted_generic,
          def_id,
          ty_id,
          is_one_of,
          &mut bounded_set,
          &mut bounded_work,
          &mut bounded_rev,
        );
      }

      // Emitted trailing defaults (CG4) are part of the Rust item signature, so any `P!` or
      // bounded occurrence in an emitted default also bounds `P`.
      for (param, &emit) in def.type_params().zip(emit_flags.iter()) {
        if !emit {
          continue;
        }
        if let Some(default_expr) = param.default() {
          let ty_id = model.type_expr(default_expr).ty();
          seed_bounded(
            model,
            reprs,
            &is_emitted_generic,
            def_id,
            ty_id,
            false,
            &mut bounded_set,
            &mut bounded_work,
            &mut bounded_rev,
          );
        }
      }
    }
    propagate_param_facts(&mut bounded_set, &mut bounded_work, &bounded_rev);

    let mut bounded: BTreeMap<DefId, Vec<u32>> = BTreeMap::new();
    for &(def_id, idx) in &bounded_set {
      bounded.entry(def_id).or_default().push(idx);
    }

    // 2. Held-by-value least fixed point in O(V + E) via waiter queue (design §5.3).
    let mut held_by_value: BTreeSet<(DefId, u32)> = BTreeSet::new();
    let mut held_waiters: BTreeMap<(DefId, u32), Vec<(DefId, TyId)>> = BTreeMap::new();
    let mut held_walk: Vec<(DefId, TyId)> = Vec::new();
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
        held_walk.push((def_id, model.type_expr(expr_id).ty()));
      }
    }
    while let Some((owner, ty_id)) = held_walk.pop() {
      match model.ty(ty_id).kind() {
        TyKind::Param(param) if param.def() == owner => {
          let fact = (owner, param.index());
          if held_by_value.insert(fact)
            && let Some(waiting) = held_waiters.remove(&fact)
          {
            held_walk.extend(waiting);
          }
        }
        TyKind::Named(named) => {
          let target = named.def();
          if reprs.is_routed(target) {
            if reprs.extern_holds_args_by_value(model, facts, target) {
              for &arg in named.args() {
                held_walk.push((owner, arg));
              }
            }
            continue;
          }
          if reprs.is_builtin_collection(target) {
            continue;
          }
          if is_emitted_generic
            .get(target.get() as usize)
            .copied()
            .unwrap_or(false)
          {
            for (idx, &arg) in named.args().iter().enumerate() {
              let key = (target, idx as u32);
              if held_by_value.contains(&key) {
                held_walk.push((owner, arg));
              } else {
                held_waiters.entry(key).or_default().push((owner, arg));
              }
            }
          }
        }
        // Lists (`Vec`) and unresolved types hold no parameter by value.
        _ => {}
      }
    }

    // 3. B-tree-keyed least fixed point in O(V + E) via reverse-dependency worklist (design §7.4,
    //    CG6).
    let mut btree_keyed: BTreeSet<(DefId, u32)> = BTreeSet::new();
    let mut btree_rev: BTreeMap<(DefId, u32), Vec<(DefId, u32)>> = BTreeMap::new();
    let mut btree_work: Vec<(DefId, u32)> = Vec::new();
    for (&(def_id, kind, _), emit_flags) in emitted_generics.iter().zip(emit_flags_by_def.iter()) {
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
        seed_btree_keyed(
          model,
          reprs,
          &is_emitted_generic,
          def_id,
          ty_id,
          &mut btree_keyed,
          &mut btree_work,
          &mut btree_rev,
        );
      }
      for (param, &emit) in def.type_params().zip(emit_flags.iter()) {
        if !emit {
          continue;
        }
        if let Some(default_expr) = param.default() {
          let ty_id = model.type_expr(default_expr).ty();
          seed_btree_keyed(
            model,
            reprs,
            &is_emitted_generic,
            def_id,
            ty_id,
            &mut btree_keyed,
            &mut btree_work,
            &mut btree_rev,
          );
        }
      }
    }
    propagate_param_facts(&mut btree_keyed, &mut btree_work, &btree_rev);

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

  /// Whether parameter `index` of `def` reaches a `BTreeMap` key or `BTreeSet` member.
  #[inline]
  pub(crate) fn is_btree_keyed(&self, def: DefId, index: u32) -> bool {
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

/// Propagates parameter-slot facts backwards along reverse-dependency edges in O(V + E).
fn propagate_param_facts(
  facts: &mut BTreeSet<(DefId, u32)>,
  worklist: &mut Vec<(DefId, u32)>,
  rev: &BTreeMap<(DefId, u32), Vec<(DefId, u32)>>,
) {
  while let Some(fact) = worklist.pop() {
    if let Some(dependents) = rev.get(&fact) {
      for &dep in dependents {
        if facts.insert(dep) {
          worklist.push(dep);
        }
      }
    }
  }
}

/// Seeds direct Rule 1 `bounded` facts and records Rule 2 reverse-dependency edges in one pass
/// (design §5.4). Replaced generic definitions (`reprs.is_routed`) never pass their own schema
/// bounds to callers; their mapped type arguments are still traversed.
#[allow(
  clippy::too_many_arguments,
  reason = "single-pass worklist seeder passes the read-only model/tables alongside three outputs"
)]
fn seed_bounded(
  model: &Model,
  reprs: &Reprs,
  is_emitted_generic: &[bool],
  owner: DefId,
  root_ty: TyId,
  force_non_null: bool,
  bounded: &mut BTreeSet<(DefId, u32)>,
  worklist: &mut Vec<(DefId, u32)>,
  rev: &mut BTreeMap<(DefId, u32), Vec<(DefId, u32)>>,
) {
  let mut stack = vec![(root_ty, force_non_null)];
  while let Some((ty_id, forced)) = stack.pop() {
    let ty = model.ty(ty_id);
    match ty.kind() {
      TyKind::Param(param) if param.def() == owner => {
        if forced || ty.non_null() {
          let fact = (owner, param.index());
          if bounded.insert(fact) {
            worklist.push(fact);
          }
        }
      }
      TyKind::List(elem) => stack.push((elem, false)),
      TyKind::Named(named) => {
        let target = named.def();
        if reprs.is_routed(target) {
          if reprs.is_generic_routed(target) {
            for &arg_ty_id in named.args() {
              stack.push((arg_ty_id, false));
            }
          }
          continue;
        }
        let target_is_generic = is_emitted_generic
          .get(target.get() as usize)
          .copied()
          .unwrap_or(false);
        for (idx, &arg_ty_id) in named.args().iter().enumerate() {
          // Rule 2: passing `P` or `P!` to a bounded parameter of unrouted `target` bounds `P`.
          if target_is_generic
            && let TyKind::Param(param) = model.ty(arg_ty_id).kind()
            && param.def() == owner
          {
            rev
              .entry((target, idx as u32))
              .or_default()
              .push((owner, param.index()));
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

/// Seeds direct B-tree key facts and records reverse-dependency edges in one pass (design §7.4,
/// CG6). Replaced generic definitions (`reprs.is_routed`) are judged by their effective storage
/// (`reprs.is_btree`), never by their replaced schema body.
#[allow(
  clippy::too_many_arguments,
  reason = "single-pass worklist seeder passes the read-only model/tables alongside three outputs"
)]
fn seed_btree_keyed(
  model: &Model,
  reprs: &Reprs,
  is_emitted_generic: &[bool],
  owner: DefId,
  root_ty: TyId,
  keyed: &mut BTreeSet<(DefId, u32)>,
  worklist: &mut Vec<(DefId, u32)>,
  rev: &mut BTreeMap<(DefId, u32), Vec<(DefId, u32)>>,
) {
  let mut stack = vec![root_ty];
  while let Some(ty_id) = stack.pop() {
    match model.ty(ty_id).kind() {
      TyKind::List(elem) => stack.push(elem),
      TyKind::Named(named) => {
        let target = named.def();
        if reprs.is_routed(target) {
          if reprs.is_generic_routed(target) {
            if reprs.is_btree(model, target)
              && let Some(&first_arg) = named.args().first()
              && let TyKind::Param(param) = model.ty(first_arg).kind()
              && param.def() == owner
            {
              let fact = (owner, param.index());
              if keyed.insert(fact) {
                worklist.push(fact);
              }
            }
            for &arg_ty_id in named.args() {
              stack.push(arg_ty_id);
            }
          }
          continue;
        }
        if reprs.is_btree(model, target)
          && let Some(&first_arg) = named.args().first()
          && let TyKind::Param(param) = model.ty(first_arg).kind()
          && param.def() == owner
        {
          let fact = (owner, param.index());
          if keyed.insert(fact) {
            worklist.push(fact);
          }
        }
        let target_is_generic = is_emitted_generic
          .get(target.get() as usize)
          .copied()
          .unwrap_or(false);
        for (idx, &arg_ty_id) in named.args().iter().enumerate() {
          if target_is_generic
            && let TyKind::Param(param) = model.ty(arg_ty_id).kind()
            && param.def() == owner
          {
            rev
              .entry((target, idx as u32))
              .or_default()
              .push((owner, param.index()));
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

  let mut earlier_params: BTreeSet<String> = BTreeSet::new();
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
        .map(|rt| {
          let mut ty = rt.ty().clone();
          QualifyDefaultProjections {
            param_names: &earlier_params,
            vitrina_path: &vitrina_path,
            scope_path: &scope_path,
          }
          .visit_type_mut(&mut ty);
          ty
        })
    } else {
      None
    };
    earlier_params.insert(ident.unraw().to_string());
    let tp = TypeParam {
      attrs: Vec::new(),
      ident: ident.clone(),
      colon_token: if bounds.is_empty() {
        None
      } else {
        Some(Default::default())
      },
      bounds,
      default: default.map(|ty| (Default::default(), ty)),
    };
    generics.params.push(GenericParam::Type(tp));
  }

  generics
}

/// Rewrites shorthand `T::NonNull` projections recursively inside emitted generic parameter
/// defaults to `<T as #vitrina_path::Nullness<#scope_path>>::NonNull`, which rustc requires in
/// generic default positions (E0220).
struct QualifyDefaultProjections<'a> {
  param_names: &'a BTreeSet<String>,
  vitrina_path: &'a Path,
  scope_path: &'a Path,
}

impl VisitMut for QualifyDefaultProjections<'_> {
  fn visit_type_mut(&mut self, ty: &mut Type) {
    if let Type::Path(tp) = ty
      && tp.qself.is_none()
      && tp.path.leading_colon.is_none()
      && tp.path.segments.len() == 2
    {
      let first = &tp.path.segments[0];
      let second = &tp.path.segments[1];
      if first.arguments.is_none()
        && second.ident == "NonNull"
        && second.arguments.is_none()
        && self.param_names.contains(&first.ident.unraw().to_string())
      {
        let param_ident = &first.ident;
        let vitrina = self.vitrina_path;
        let scope = self.scope_path;
        let replacement: Type = parse_quote!(<#param_ident as #vitrina::Nullness<#scope>>::NonNull);
        *ty = replacement;
        return;
      }
    }
    visit_mut::visit_type_mut(self, ty);
  }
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
