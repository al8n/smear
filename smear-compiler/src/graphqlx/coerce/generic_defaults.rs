//! Parameter-typed defaults (D9, D10, §4.5:860–881).
//!
//! Every default whose written type (or written typed form) names a type parameter of its owning
//! generic definition is checked at the definition:
//!
//! - **§4.5:880 empties-alone coercion:** a default made of empty collections (`[]`, `set!{}`,
//!   `map!{}`) and nested lists thereof written outside a `const { … }` block is coerced once into
//!   real `ValueKind::List` / `Set` / `Map` rows of its open type, rather than kept as a literal.
//! - **D10 exemption:** a default is exempt from D9 when no literal of it stands at a type
//!   parameter (empty lists/sets/maps, nested empty lists, custom non-collection scalars per DC25,
//!   `null` at a nullable non-parameter type, and `const { … }` blocks wrapping exempt shapes).
//! - **D9 check:** any non-exempt default requires every referenced type parameter (transitively
//!   through parameter default types) to declare a default type — otherwise coercion reports
//!   `smear::graphqlx::parameter-typed-default` at the default, labelled at each missing parameter.
//!   When every referenced parameter has a default type, coercion substitutes those defaults and
//!   judges the default at the definition, reporting any misfit with `"under the default type
//!   arguments"`.
//!
//! Every traversal here is iterative (explicit heap stacks only, zero recursion). Non-generic
//! schemas and closed defaults never enter this module.

use std::{borrow::Cow, collections::BTreeSet, format, vec, vec::Vec};

use tokora::diagnostic::Location;

use crate::graphqlx::{
  code::DiagnosticKind,
  diagnostic::{Diagnostic, Excerpt, Message},
  id::{DefId, TyId, ValueId},
  model::{Collection, DefKind, Shape},
  raw::{RawKind, RawNode, RawTree, RawTypedObject},
  types::{Limit, Spent, Stop},
};

use super::{Asker, CloseTask, Coercion, Count, CountKey, Held, Mode, Site, defaults::DefaultNode};

/// One iterative task while coercing an empties-alone open default (§4.5:880).
#[derive(Clone, Copy)]
enum EmptyTask {
  Make { node: u32, ty: TyId },
  Close(CloseTask),
}

/// One iterative frame while substituting `owner`'s default type parameters into an open `TyId`.
enum SubstTask {
  Enter(TyId),
  BuildList {
    non_null: bool,
  },
  BuildNamed {
    def: DefId,
    non_null: bool,
    len: usize,
  },
}

impl Coercion<'_, '_, '_> {
  /// Whether `tree`, written against open `root_ty`, is made of empties alone outside any
  /// `const { … }` block (`[]`, `set!{}`, `map!{}`, `[[]]`, `[set!{}]`, `[map!{}]`, …; §4.5:880).
  pub(super) fn is_empties_alone(&self, tree: u32, root_ty: TyId) -> bool {
    if self.builder.ty_closed(root_ty) {
      return false;
    }
    let Some(raw_tree) = self.raw.trees.get(tree as usize).copied() else {
      return false;
    };
    let mut stack: Vec<(u32, TyId)> = vec![(raw_tree.root, root_ty)];
    while let Some((node, cur_ty)) = stack.pop() {
      if self.raw.in_block(node) {
        return false;
      }
      let Some(raw) = self.raw.nodes.get(node as usize).copied() else {
        return false;
      };
      match (raw.kind, self.builder.ty_shape(cur_ty)) {
        (RawKind::List, Some(Shape::List(elem))) => {
          let mut child = node.saturating_add(1);
          while child < raw.after {
            stack.push((child, elem));
            let next = self
              .raw
              .nodes
              .get(child as usize)
              .map_or(raw.after, |n: &RawNode| n.after);
            if next <= child {
              break;
            }
            child = next;
          }
        }
        (RawKind::Set, Some(Shape::Named(def)))
          if self.builder.def_collection(def) == Some(Collection::Set)
            && self.both.binary_search(&def).is_err()
            && self.builder.ty_args(cur_ty).len() == 1
            && node.saturating_add(1) >= raw.after => {}
        (RawKind::Map, Some(Shape::Named(def)))
          if self.builder.def_collection(def) == Some(Collection::Map)
            && self.both.binary_search(&def).is_err()
            && self.builder.ty_args(cur_ty).len() == 2
            && node.saturating_add(1) >= raw.after => {}
        _ => return false,
      }
    }
    true
  }

  /// Coerces an empties-alone open default `tree` against `root_ty` into real `ValueKind::List`,
  /// `ValueKind::Set`, and `ValueKind::Map` rows in pre-order (§4.5:880).
  pub(super) fn make_empties_alone(
    &mut self,
    tree: u32,
    root_ty: TyId,
    mode: Mode,
  ) -> Option<ValueId> {
    if mode.written() {
      self.tree_saw_open_typed = false;
    }
    let raw_tree = self.raw.trees.get(tree as usize).copied()?;
    let source = raw_tree.source;
    let base = self.items.len();
    let mut stack: Vec<EmptyTask> = vec![EmptyTask::Make {
      node: raw_tree.root,
      ty: root_ty,
    }];
    while let Some(task) = stack.pop() {
      match task {
        EmptyTask::Make { node, ty } => {
          let Some(raw) = self.raw.nodes.get(node as usize).copied() else {
            continue;
          };
          let id = self.push(Location::new(source, raw.span), mode, node);
          self.builder.set_value_ty(id, ty);
          let from = self.items.len();
          match (raw.kind, self.builder.ty_shape(ty)) {
            (RawKind::List, Some(Shape::List(elem))) => {
              stack.push(EmptyTask::Close(CloseTask {
                value: id,
                from,
                held: Held::List,
                check: None,
              }));
              let start = stack.len();
              let mut child = node.saturating_add(1);
              while child < raw.after {
                stack.push(EmptyTask::Make {
                  node: child,
                  ty: elem,
                });
                let next = self
                  .raw
                  .nodes
                  .get(child as usize)
                  .map_or(raw.after, |n: &RawNode| n.after);
                if next <= child {
                  break;
                }
                child = next;
              }
              if let Some(added) = stack.get_mut(start..) {
                added.reverse();
              }
            }
            (RawKind::Set, _) => {
              self.builder.set_set(id, &[]);
            }
            (RawKind::Map, _) => {
              self.builder.set_map(id, &[]);
            }
            _ => {}
          }
        }
        EmptyTask::Close(CloseTask {
          value,
          from,
          held,
          check,
        }) => self.close(value, from, held, check),
      }
    }
    let value = self.items.get(base).copied();
    self.items.truncate(base);
    self.idents.truncate(base);
    value
  }

  /// Checks a written default belonging to generic `owner` against D9 and D10 (§4.5:860–881).
  pub(super) fn check_generic_default(&mut self, owner: DefId, tree: u32, ty: TyId, site: Site) {
    if self.refusing || self.refused_tree(tree) {
      return;
    }
    if self.builder.ty_closed(ty) && !self.tree_saw_open_typed {
      return;
    }
    if self.whole_null(tree, Some(ty)) {
      return;
    }
    if self.is_d10_exempt(tree, ty, site.leans()) {
      return;
    }

    let Some(raw_tree) = self.raw.trees.get(tree as usize).copied() else {
      return;
    };
    let Some(root_raw) = self.raw.nodes.get(raw_tree.root as usize).copied() else {
      return;
    };
    let at = Location::new(raw_tree.source, root_raw.span);
    let library = raw_tree.source < self.supplied;

    // Collect every type parameter of `owner` referenced by `ty`, any open typed form in `tree`,
    // and transitively by those parameters' default types.
    let referenced = self.collect_referenced_params(owner, raw_tree, ty);
    if referenced.is_empty() {
      return;
    }

    // D9: every referenced type parameter must declare a default type.
    let missing: Vec<u32> = referenced
      .iter()
      .copied()
      .filter(|&index| {
        self
          .builder
          .type_param(owner, index)
          .is_some_and(|param| param.default.is_none())
      })
      .collect();
    if !missing.is_empty() {
      self.report_parameter_typed_default(owner, at, &missing);
      return;
    }

    // Substitute the referenced parameters' default types to judge the default at the definition.
    let resolved_params = match self.resolve_default_param_tys(owner, &referenced, library) {
      Ok(Some(params)) => params,
      Ok(None) => return,
      Err(stop) => {
        let message = self.stopped(stop, "this default takes");
        self.limit(at, stop, message);
        return;
      }
    };

    let default_ty = match self.substitute_with_default_params(ty, owner, &resolved_params, library)
    {
      Ok(Some(built)) => built,
      Ok(None) => return,
      Err(stop) => {
        let message = self.stopped(stop, "this default takes");
        self.limit(at, stop, message);
        return;
      }
    };
    if !self.builder.ty_closed(default_ty) {
      return;
    }

    let env = if self.raw.has_typed_forms || site.leans() {
      let param_count = self.builder.type_param_count(owner);
      let mut args: Vec<TyId> = Vec::with_capacity(param_count as usize);
      for i in 0..param_count {
        let arg = resolved_params
          .get(i as usize)
          .copied()
          .flatten()
          .unwrap_or_else(|| self.builder.intern_param(owner, i, false));
        args.push(arg);
      }
      let env_ty = self.builder.intern_named(owner, &args, false);
      Some((env_ty, owner))
    } else {
      None
    };

    let env_key = self.count_env(tree, env);
    let key = CountKey {
      tree,
      ty: Some(default_ty),
      env: env_key,
    };

    let prev_checking = self.checking_instantiations;
    self.checking_instantiations = true;
    let verdict = self.count(tree, Some(default_ty), env, !library, true, site.leans());
    self.checking_instantiations = prev_checking;

    match verdict {
      Count::Rows(_) | Count::Poisoned => {
        if self.unfit.contains(&key) {
          self.report_unfit_under_default_type_args(tree, raw_tree, at, default_ty, key, site);
        }
      }
      Count::Past => {
        let max = self.values.max();
        let message = Message {
          text: format!(
            "checking this default under the default type arguments takes more steps than \
             `Limits::max_value_steps`, {max}, admits"
          ),
          help: Cow::Borrowed("raise the limit with `Limits::with_max_value_steps`"),
        };
        self.report_limit(at, Spent::ValueSteps, message);
      }
      Count::PastExpr => {
        self.starved_expr(at, Asker::Literal);
      }
      Count::Unbuilt(limit) => {
        let message = self.stopped(Stop::Built(limit), "this default takes");
        self.limit(at, Stop::Built(limit), message);
      }
      Count::Counting => {}
    }
  }

  /// Iterative D10 exemption predicate (§4.5:866–878): returns `true` iff no literal in `tree`
  /// stands at a type parameter (including through lists, sets, maps, unions, blocks, parentheses,
  /// and custom non-collection scalars per DC25).
  fn is_d10_exempt(&mut self, tree: u32, root_ty: TyId, leans: bool) -> bool {
    let Some(raw_tree) = self.raw.trees.get(tree as usize).copied() else {
      return true;
    };
    let mut stack: Vec<(u32, TyId)> = vec![(raw_tree.root, root_ty)];
    while let Some((node, cur_ty)) = stack.pop() {
      let Some(raw) = self.raw.nodes.get(node as usize).copied() else {
        continue;
      };
      if matches!(raw.kind, RawKind::Refused) {
        continue;
      }
      if self.builder.ty_closed(cur_ty) {
        if self.raw.has_typed_forms && self.subtree_has_open_typed(node, raw.after, raw_tree) {
          return false;
        }
        continue;
      }
      match self.builder.ty_shape(cur_ty) {
        Some(Shape::Unresolved) | None => {}
        Some(Shape::Param(_)) => return false,
        Some(Shape::List(elem)) => match raw.kind {
          RawKind::List => {
            let mut child = node.saturating_add(1);
            while child < raw.after {
              stack.push((child, elem));
              let next = self
                .raw
                .nodes
                .get(child as usize)
                .map_or(raw.after, |n: &RawNode| n.after);
              if next <= child {
                break;
              }
              child = next;
            }
          }
          RawKind::Null => {}
          RawKind::Typed(rt)
            if self
              .resolve_raw_type_silent_base(rt, raw_tree)
              .is_some_and(|head_ty| {
                self.builder.ty_closed(head_ty)
                  && matches!(self.builder.ty_shape(head_ty), Some(Shape::List(_)))
              }) =>
          {
            if self.subtree_has_open_typed(node.saturating_add(1), raw.after, raw_tree) {
              return false;
            }
          }
          _ => {
            // Any non-list, non-null value undergoes lone-value coercion and stands at `elem`.
            stack.push((node, elem));
          }
        },
        Some(Shape::Named(def)) => {
          // A concrete typed form (`Typed` or `TypedObject`) whose head names no type parameter
          // closes what is inside it (§4.5:866), provided no nested open typed form appears
          // inside and the head matches `def` or is a concrete object implementor head for an
          // open interface; compatibility is rechecked at every closed instantiation.
          if let Some(rt) = match raw.kind {
            RawKind::Typed(rt) => Some(rt),
            RawKind::TypedObject(idx) => self
              .raw
              .typed_objects
              .get(idx as usize)
              .map(|obj: &RawTypedObject| obj.ty),
            _ => None,
          } && let Some(head_ty) = self.resolve_raw_type_silent_base(rt, raw_tree)
            && self.builder.ty_closed(head_ty)
            && matches!(
              self.builder.ty_shape(head_ty),
              Some(Shape::Named(head_def))
                if head_def == def
                  || (self.builder.def_kind(def) == Some(DefKind::Interface)
                    && self.builder.def_kind(head_def) == Some(DefKind::Object))
            )
          {
            if self.subtree_has_open_typed(node.saturating_add(1), raw.after, raw_tree) {
              return false;
            }
            continue;
          }
          if let Some(collection) = self.builder.def_collection(def) {
            if self.both.binary_search(&def).is_ok() {
              return false;
            }
            match (collection, raw.kind) {
              (_, RawKind::Null) => {}
              (Collection::Set, RawKind::Set) => {
                let &[elem] = self.builder.ty_args(cur_ty) else {
                  return false;
                };
                let mut child = node.saturating_add(1);
                while child < raw.after {
                  stack.push((child, elem));
                  let next = self
                    .raw
                    .nodes
                    .get(child as usize)
                    .map_or(raw.after, |n: &RawNode| n.after);
                  if next <= child {
                    break;
                  }
                  child = next;
                }
              }
              (Collection::Map, RawKind::Map) => {
                let &[key_ty, val_ty] = self.builder.ty_args(cur_ty) else {
                  return false;
                };
                let mut child = node.saturating_add(1);
                let mut idx: usize = 0;
                while child < raw.after {
                  let entry_ty = if idx.is_multiple_of(2) {
                    key_ty
                  } else {
                    val_ty
                  };
                  stack.push((child, entry_ty));
                  idx += 1;
                  let next = self
                    .raw
                    .nodes
                    .get(child as usize)
                    .map_or(raw.after, |n: &RawNode| n.after);
                  if next <= child {
                    break;
                  }
                  child = next;
                }
              }
              _ => return false,
            }
            continue;
          }
          let is_custom_scalar = self.builder.def_kind(def) == Some(DefKind::Scalar)
            && self.primitive(def).is_none()
            && Some(def) != self.builtins.string
            && Some(def) != self.builtins.id
            && Some(def) != self.builtins.bytes
            && Some(def) != self.builtins.non_zero
            && Some(def) != self.builtins.type_ref;
          if is_custom_scalar {
            // DC25: custom scalar keeps plain literals as written; an open typed form inside it
            // still counts as a literal at a parameter (§4.5:878).
            if self.raw.has_typed_forms && self.subtree_has_open_typed(node, raw.after, raw_tree) {
              return false;
            }
            continue;
          }
          if self.builder.def_kind(def) == Some(DefKind::Union) {
            match self.check_open_union_d10(node, raw, cur_ty, raw_tree, leans) {
              Some(Some((next_node, next_ty))) => {
                stack.push((next_node, next_ty));
                continue;
              }
              Some(None) => continue,
              None => return false,
            }
          }
          // Objects, input objects, interfaces, `NonZero`, enums: only `null` at a
          // nullable type is independent of the type parameters; object literals and open typed
          // forms are not read into (§4.5:878).
          if matches!(raw.kind, RawKind::Null) && !self.builder.ty_non_null(cur_ty) {
            continue;
          }
          return false;
        }
      }
    }
    true
  }

  /// Whether any `RawKind::Typed` or `RawKind::TypedObject` in `start..end` resolves to an open
  /// type.
  pub(super) fn subtree_has_open_typed(&mut self, start: u32, end: u32, tree: RawTree) -> bool {
    for node in start..end {
      let rt = match self.kind(node) {
        RawKind::Typed(rt) => Some(rt),
        RawKind::TypedObject(idx) => self
          .raw
          .typed_objects
          .get(idx as usize)
          .map(|obj: &RawTypedObject| obj.ty),
        _ => None,
      };
      if let Some(rt) = rt
        && self
          .resolve_raw_type_silent_base(rt, tree)
          .is_some_and(|t| !self.builder.ty_closed(t))
      {
        return true;
      }
    }
    false
  }

  /// Collects every type parameter index of `owner` referenced by `root_ty`, any open typed form
  /// inside `raw_tree`, and transitively by those parameters' default types, sorted ascending.
  fn collect_referenced_params(
    &mut self,
    owner: DefId,
    raw_tree: RawTree,
    root_ty: TyId,
  ) -> Vec<u32> {
    let mut found: BTreeSet<u32> = BTreeSet::new();
    let mut ty_stack: Vec<TyId> = vec![root_ty];
    if self.raw.has_typed_forms
      && let Some(root_raw) = self.raw.nodes.get(raw_tree.root as usize).copied()
    {
      for node in raw_tree.root..root_raw.after {
        let rt = match self.kind(node) {
          RawKind::Typed(rt) => Some(rt),
          RawKind::TypedObject(idx) => self
            .raw
            .typed_objects
            .get(idx as usize)
            .map(|obj: &RawTypedObject| obj.ty),
          _ => None,
        };
        if let Some(rt) = rt
          && let Some(t) = self.resolve_raw_type_silent_base(rt, raw_tree)
        {
          ty_stack.push(t);
        }
      }
    }

    let mut seen_tys: BTreeSet<TyId> = BTreeSet::new();
    while let Some(cur) = ty_stack.pop() {
      if !seen_tys.insert(cur) {
        continue;
      }
      match self.builder.ty_shape(cur) {
        Some(Shape::Param(param)) if param.def() == owner => {
          if found.insert(param.index())
            && let Some(written) = self.builder.type_param(owner, param.index())
            && let Some(default_te) = written.default
            && let Some(default_ty) = self.builder.occurrence(default_te).and_then(|occ| occ.ty)
          {
            ty_stack.push(default_ty);
          }
        }
        Some(Shape::List(elem)) => ty_stack.push(elem),
        Some(Shape::Named(_)) => {
          for &arg in self.builder.ty_args(cur) {
            ty_stack.push(arg);
          }
        }
        Some(Shape::Param(_) | Shape::Unresolved) | None => {}
      }
    }

    found.into_iter().collect()
  }

  /// Resolves the closed default `TyId` of every parameter in `referenced` (iteratively resolving
  /// dependencies such as `<A = i32, B = [A]>`). Returns `Ok(None)` silently if any default type
  /// is unresolved or cyclic (already reported by resolution/instantiation).
  fn resolve_default_param_tys(
    &mut self,
    owner: DefId,
    referenced: &[u32],
    library: bool,
  ) -> Result<Option<Vec<Option<TyId>>>, Stop> {
    let param_count = self.builder.type_param_count(owner) as usize;
    let mut raw_defaults: Vec<Option<TyId>> = vec![None; param_count];
    for &index in referenced {
      let Some(param) = self.builder.type_param(owner, index) else {
        return Ok(None);
      };
      let Some(te) = param.default else {
        return Ok(None);
      };
      let Some(ty) = self.builder.occurrence(te).and_then(|occ| occ.ty) else {
        return Ok(None);
      };
      if matches!(self.builder.ty_shape(ty), Some(Shape::Unresolved) | None) {
        return Ok(None);
      }
      raw_defaults[index as usize] = Some(ty);
    }

    let force_first =
      self.builder.def_collection(owner).is_some() && self.both.binary_search(&owner).is_err();
    let mut resolved: Vec<Option<TyId>> = vec![None; param_count];
    let mut remaining = referenced.len();

    for _ in 0..=referenced.len() {
      if remaining == 0 {
        return Ok(Some(resolved));
      }
      let mut progressed = false;
      for &index in referenced {
        if resolved[index as usize].is_some() {
          continue;
        }
        let Some(raw_ty) = raw_defaults[index as usize] else {
          return Ok(None);
        };
        if !self.all_owner_params_ready(raw_ty, owner, &resolved) {
          continue;
        }
        let Some(mut built) =
          self.substitute_with_default_params(raw_ty, owner, &resolved, library)?
        else {
          return Ok(None);
        };
        if index == 0 && force_first {
          built = self.types.derived.non_null_of(self.builder, built);
        }
        resolved[index as usize] = Some(built);
        remaining = remaining.saturating_sub(1);
        progressed = true;
      }
      if !progressed {
        // Cyclic parameter default — instantiation already reported `generic-default`.
        return Ok(None);
      }
    }
    Ok(None)
  }

  /// Whether every `Shape::Param` of `owner` appearing inside `root` already has a resolved entry
  /// in `resolved`.
  fn all_owner_params_ready(&self, root: TyId, owner: DefId, resolved: &[Option<TyId>]) -> bool {
    if self.builder.ty_closed(root) {
      return true;
    }
    let mut stack: Vec<TyId> = vec![root];
    let mut seen: BTreeSet<TyId> = BTreeSet::new();
    while let Some(cur) = stack.pop() {
      if !seen.insert(cur) {
        continue;
      }
      match self.builder.ty_shape(cur) {
        Some(Shape::Param(param)) if param.def() == owner => {
          if resolved
            .get(param.index() as usize)
            .copied()
            .flatten()
            .is_none()
          {
            return false;
          }
        }
        Some(Shape::List(elem)) => stack.push(elem),
        Some(Shape::Named(_)) => stack.extend_from_slice(self.builder.ty_args(cur)),
        Some(Shape::Param(_) | Shape::Unresolved) | None => {}
      }
    }
    true
  }

  /// Iteratively substitutes any `Shape::Param` of `owner` in `root` using `resolved`, respecting
  /// `Limits::max_value_steps` and `Limits::max_generic_depth` and preserving the
  /// nullable-before-non-null interning invariant.
  fn substitute_with_default_params(
    &mut self,
    root: TyId,
    owner: DefId,
    resolved: &[Option<TyId>],
    library: bool,
  ) -> Result<Option<TyId>, Stop> {
    if self.builder.ty_closed(root) {
      return Ok(Some(root));
    }
    let max_depth = self.types.limits().max_generic_depth();
    let mut stack: Vec<SubstTask> = vec![SubstTask::Enter(root)];
    let mut out: Vec<TyId> = Vec::new();

    while let Some(task) = stack.pop() {
      match task {
        SubstTask::Enter(ty) => {
          if self.builder.ty_closed(ty) {
            out.push(ty);
            continue;
          }
          let non_null = self.builder.ty_non_null(ty);
          match self.builder.ty_shape(ty) {
            Some(Shape::Unresolved) | None => return Ok(None),
            Some(Shape::Param(param)) if param.def() == owner => {
              let Some(rep) = resolved.get(param.index() as usize).copied().flatten() else {
                return Ok(None);
              };
              let built = if non_null {
                self.types.derived.non_null_of(self.builder, rep)
              } else {
                rep
              };
              out.push(built);
            }
            Some(Shape::Param(_)) => out.push(ty),
            Some(Shape::List(elem)) => {
              if !library && !self.charge(1) {
                return Err(Stop::Steps);
              }
              stack.push(SubstTask::BuildList { non_null });
              stack.push(SubstTask::Enter(elem));
            }
            Some(Shape::Named(def)) => {
              if !library && !self.charge(1) {
                return Err(Stop::Steps);
              }
              let args: Vec<TyId> = self.builder.ty_args(ty).to_vec();
              stack.push(SubstTask::BuildNamed {
                def,
                non_null,
                len: args.len(),
              });
              for arg in args.into_iter().rev() {
                stack.push(SubstTask::Enter(arg));
              }
            }
          }
        }
        SubstTask::BuildList { non_null } => {
          let Some(elem) = out.pop() else {
            return Ok(None);
          };
          if !library && self.builder.ty_depth(elem).saturating_add(1) > max_depth {
            return Err(Stop::Built(Limit::Depth));
          }
          if non_null {
            let _ = self.builder.intern_list(elem, false);
          }
          out.push(self.builder.intern_list(elem, non_null));
        }
        SubstTask::BuildNamed { def, non_null, len } => {
          let start = out.len().saturating_sub(len);
          let mut args: Vec<TyId> = out.drain(start..).collect();
          if !args.is_empty()
            && self.builder.def_collection(def).is_some()
            && self.both.binary_search(&def).is_err()
          {
            args[0] = self.types.derived.non_null_of(self.builder, args[0]);
          }
          let nullable = if !args.is_empty() {
            self.types.derived.slots.clear();
            self.types.derived.slots.extend_from_slice(&args);
            self
              .types
              .derived
              .instantiation(self.builder, library, def)
              .map_err(Stop::Built)?
          } else {
            self.builder.intern_named(def, &args, false)
          };
          let built = if non_null {
            self.types.derived.non_null_of(self.builder, nullable)
          } else {
            nullable
          };
          out.push(built);
        }
      }
    }

    Ok(out.pop())
  }

  /// Reports `smear::graphqlx::parameter-typed-default` at `at`, labelled at each missing type
  /// parameter in `missing`.
  fn report_parameter_typed_default(&mut self, owner: DefId, at: Location, missing: &[u32]) {
    let kind = DiagnosticKind::ParameterTypedDefault;
    let owner_name = Excerpt(self.builder.def_name(owner));
    let message = if missing.len() == 1
      && let Some(param) = self.builder.type_param(owner, missing[0])
    {
      let param_name = Excerpt(self.builder.spelling(param.name));
      format!(
        "this default depends on type parameter `{param_name}` of `{owner_name}`, which has no \
         default type"
      )
    } else {
      format!("this default depends on type parameters of `{owner_name}` that have no default type")
    };
    let mut report = Diagnostic::builder(kind.code(), at)
      .severity(kind.severity())
      .message(message)
      .primary_label(kind.title());
    for &index in missing {
      if let Some(param) = self.builder.type_param(owner, index)
        && !param.at.is_entire()
      {
        report = report.label(param.at, "this type parameter has no default type");
      }
    }
    report = report.help(
      "give each referenced type parameter a default type (for example `<T = i32>`), or remove \
       the default",
    );
    self.reporter.report(report.build());
  }

  /// Reports that a non-exempt parameter-typed default failed its check under the definition's
  /// default type arguments (§4.5:863).
  fn report_unfit_under_default_type_args(
    &mut self,
    tree: u32,
    raw_tree: RawTree,
    at: Location,
    default_ty: TyId,
    key: CountKey,
    site: Site,
  ) {
    if let Some(hit) = self.defaults.missing_defaults.get(&key).copied() {
      let kind = DiagnosticKind::MissingDefault;
      let def_name = Excerpt(self.builder.def_name(hit.def));
      let message = match hit.field {
        Some(field) => {
          let field_name = self
            .builder
            .member_name(field)
            .map_or(&[][..], |sym| self.builder.spelling(sym));
          format!(
            "under the default type arguments, the omitted field `{}` of `{def_name}` has no \
             default",
            Excerpt(field_name)
          )
        }
        None => format!("under the default type arguments, `{def_name}` has no default"),
      };
      let root_default = hit.root_default.or_else(|| {
        if let Some(&field) = self.defaults.field_default_owners.get(&tree) {
          Some(DefaultNode::FieldDefault {
            field,
            tree,
            ty: default_ty,
            env: key.env,
          })
        } else {
          self
            .defaults
            .def_default_owners
            .get(&tree)
            .map(|&def| DefaultNode::TypeDefault {
              def,
              tree,
              ty: default_ty,
            })
        }
      });
      let help = self.missing_default_help(root_default, hit.field, hit.def, hit.missing_node);
      let mut report = Diagnostic::builder(kind.code(), at)
        .severity(kind.severity())
        .message(message)
        .primary_label(kind.title());
      if let Some(field) = hit.field
        && let Some(declared) = self.builder.member_location(field)
        && !declared.is_entire()
      {
        report = report.label(declared, "this field has no default");
      }
      self.reporter.report(report.help(help).build());
      return;
    }

    let (code, label) = site.refusal();
    let literal = self
      .raw
      .nodes
      .get(raw_tree.root as usize)
      .map_or(&[][..], |raw: &RawNode| {
        self.raw.text(raw_tree.source, raw.span)
      });
    let expected = self.expected_name(Some(default_ty));
    let mut report = Diagnostic::builder(code, at)
      .message(format!(
        "under the default type arguments, the default `{}` does not fit the type `{expected}`",
        Excerpt(literal)
      ))
      .primary_label(label);
    if let Some(help) = self.suffixed_mismatch_help(key) {
      report = report.help(help);
    }
    self.reporter.report(report.build());
  }
}
