//! Definition-level defaults (D3, D5), bare interface defaults (`= Impl`, D4), and typed forms
//! (`T(…)` and `T { … }`, gate S2, DC26, DC36, 2N2).
//!
//! Every traversal over `RawType` subtrees and nested typed forms is iterative (explicit heap
//! stacks only, zero recursion). Plain GraphQL programs never call into this module because
//! `raw.def_defaults` is empty and `raw.has_typed_forms` is false.

use std::{borrow::Cow, collections::BTreeSet, format, string::String, vec, vec::Vec};

use tokora::{SimpleSpan, diagnostic::Location};

use crate::graphqlx::{
  code::DiagnosticKind,
  diagnostic::{Diagnostic, Excerpt},
  id::{DefId, SourceId, Sym, TyId, TypeExprId, ValueId},
  instantiate::{self, BareAliases},
  model::{DefKind, ModelBuilder, Origin, PathRoot, Shape, Steps, Written},
  raw::{RawPath, RawTree, RawType, RawTypeKind, RawTypedObject},
  resolve::{NonZeroAlias, ParamName, Position, Request, Resolved, Root, Segment, Wanted},
  types::Stop,
};

use super::{
  Base, CloseVariantTask, Coercion, Count, Making, Mode, NodeCount, NullForbid, Refused, Site,
  Task, Why,
  defaults::{DefaultNode, MissingDefaultHit},
  unbuilt_count,
};

/// Result of silently probing the head path of a `TypedObject` (`Head { … }`) before deciding
/// whether to materialize a `TypeExprRow` or emit a DC26 non-type refusal.
enum HeadProbe {
  /// The head resolved in `Wanted::Type` (a type, type parameter, `NonZero` alias, or type alias).
  Type,
  /// The head resolved to a `DefKind::Constant` (DC26: site's code, no `TypeExprRow`).
  Constant,
  /// The head resolved to a module (DC26: site's code, no `TypeExprRow`).
  Module,
  /// The head resolved to nothing at all (DC26: resolver reports with extra help).
  Unresolved,
}

/// Iterative post-order step for [`Coercion::resolve_raw_type_silent_base`].
enum SilentRtTask {
  Enter(u32),
  BuildList {
    non_null: bool,
  },
  BuildPath {
    path_row: u32,
    non_null: bool,
    arg_count: usize,
  },
}

impl Coercion<'_, '_, '_> {
  /// Coerces `def`'s own definition-level default (`enum`, `scalar`, `interface`, D3/D5), if one
  /// was lowered in `self.raw.def_defaults`.
  pub(super) fn def_default(&mut self, def: DefId) {
    let Some(&tree) = self.raw.def_defaults.get(&def) else {
      return;
    };
    let param_count = self.builder.type_param_count(def);
    let mut param_tys: Vec<TyId> = Vec::with_capacity(param_count as usize);
    for index in 0..param_count {
      param_tys.push(self.builder.intern_param(def, index, false));
    }
    // Preserve coercion's nullable-before-non-null interning invariant.
    let _nullable = self.builder.intern_named(def, &param_tys, false);
    let def_ty = self.builder.intern_named(def, &param_tys, true);
    if self.builder.def_origin(def) == Some(Origin::BuiltIn) {
      if let Some(id) = self.refuse_builtin_scalar_default(def, tree, def_ty) {
        self.builder.set_def_default(def, id);
      }
      return;
    }
    let prev_default = self.current_default;
    if self.builder.ty_closed(def_ty) {
      self.current_default = Some(DefaultNode::TypeDefault {
        def,
        tree,
        ty: def_ty,
      });
    }
    let val = if !self.refused_tree(tree) && self.is_empties_alone(tree, def_ty) {
      self.make_empties_alone(tree, def_ty, Mode::Written(Site::TypeDefault))
    } else {
      self.value(tree, Some(def_ty), Mode::Written(Site::TypeDefault), None)
    };
    if let Some(value) = val {
      self.builder.set_def_default(def, value);
    }
    self.current_default = prev_default;
    if param_count > 0 {
      self.check_generic_default(def, tree, def_ty, Site::TypeDefault);
    }
    let blocked_scalar = self
      .raw
      .trees
      .get(tree as usize)
      .is_some_and(|raw_tree| self.raw.is_block(raw_tree.root))
      && self.is_kept_scalar_ty(Some(def_ty));
    if !self.whole_null(tree, Some(def_ty)) && !blocked_scalar {
      self.record(tree, Some(def_ty), Site::TypeDefault);
    }
  }

  /// Refuses a default written on a GraphQL built-in scalar replaced by the root package
  /// (`scalar Int = 1`, §4.5:795), emitting `invalid-default-value` with help explaining that
  /// built-in defaults are fixed by D7, and returns one unresolved `ValueRow`.
  fn refuse_builtin_scalar_default(
    &mut self,
    def: DefId,
    tree: u32,
    def_ty: TyId,
  ) -> Option<ValueId> {
    let RawTree { root, source, .. } = self.raw.trees.get(tree as usize).copied()?;
    let raw = self.raw.nodes.get(root as usize).copied()?;
    let at = Location::new(source, raw.span);
    let id = self.builder.push_value(at, true);
    self.builder.set_value_ty(id, def_ty);
    self.path(id, raw.kind);
    let name = Excerpt(self.builder.def_name(def));
    let (code, label) = Site::TypeDefault.refusal();
    self.reporter.report(
      Diagnostic::builder(code, at)
        .message(format!(
          "the built-in scalar `{name}` cannot declare a default value"
        ))
        .primary_label(label)
        .help("a built-in scalar's default is fixed by the language (D7); remove the `= …` default")
        .build(),
    );
    Some(id)
  }

  /// Ensures `self.bare_aliases` is populated from `self.types.bare_aliases` and runs `f` with it,
  /// returning `None` if no `BareAliases` was retained by instantiation.
  fn with_bare_aliases<R>(
    &mut self,
    f: impl FnOnce(&mut Self, &mut BareAliases) -> R,
  ) -> Option<R> {
    let mut bare = self
      .bare_aliases
      .take()
      .or_else(|| self.types.bare_aliases.take())?;
    let out = f(self, &mut bare);
    self.bare_aliases = Some(bare);
    Some(out)
  }

  /// Whether `a` and `b` are the same type ignoring their outermost `!`.
  pub(super) fn same_nullable(&self, a: TyId, b: TyId) -> bool {
    if a == b {
      return true;
    }
    if self.builder.ty_non_null(a) == self.builder.ty_non_null(b) {
      return false;
    }
    match (self.builder.ty_shape(a), self.builder.ty_shape(b)) {
      (Some(Shape::Named(da)), Some(Shape::Named(db))) => {
        da == db && self.builder.ty_args(a) == self.builder.ty_args(b)
      }
      (Some(Shape::List(ea)), Some(Shape::List(eb))) => ea == eb,
      (Some(Shape::Param(pa)), Some(Shape::Param(pb))) => pa == pb,
      _ => false,
    }
  }

  /// Interns the non-null form of `nullable_ty` (which must already be interned nullable).
  pub(super) fn non_null_of_nullable(&mut self, nullable_ty: TyId) -> TyId {
    self.builder.intern_nullness(nullable_ty, true)
  }

  /// Records any closed generic instantiations inside `ty` (or directly named by occurrences in
  /// `start..end`) into `self.written`, matching `Coercion::list_written`.
  fn record_written_range(&mut self, start: u32, end: u32) {
    let mut stack: Vec<TyId> = Vec::new();
    let mut alias_seen: BTreeSet<TyId> = BTreeSet::new();
    for index in start..end {
      let Some(occurrence) = self.builder.occurrence(TypeExprId::new(index)) else {
        continue;
      };
      let Some(ty) = occurrence.ty else {
        continue;
      };
      if occurrence.location.source() < self.supplied {
        continue;
      }
      match occurrence.written {
        Written::Named(def) => {
          if self.builder.ty_closed(ty)
            && self.builder.type_param_count(def) > 0
            && self.is_named(ty, def)
          {
            let nullable = self.nullable(ty, def);
            self.written.insert(nullable);
          }
        }
        Written::Alias(_) => {
          self.record_written_ty_tree(ty, &mut stack, &mut alias_seen);
        }
        Written::Param(_) | Written::List(_) | Written::Unresolved => {}
      }
    }
  }

  /// Records every closed generic instantiation reachable inside `root` into `self.written`.
  fn record_written_ty_tree(
    &mut self,
    root: TyId,
    stack: &mut Vec<TyId>,
    seen: &mut BTreeSet<TyId>,
  ) {
    if !seen.insert(root) {
      return;
    }
    stack.clear();
    stack.push(root);
    while let Some(current) = stack.pop() {
      match self.builder.ty_shape(current) {
        Some(Shape::Named(def)) => {
          if self.builder.type_param_count(def) > 0 {
            if self.builder.ty_closed(current) {
              let nullable = self.nullable(current, def);
              self.written.insert(nullable);
            }
            for &arg in self.builder.ty_args(current) {
              if seen.insert(arg) {
                stack.push(arg);
              }
            }
          }
        }
        Some(Shape::List(element)) => {
          if seen.insert(element) {
            stack.push(element);
          }
        }
        Some(Shape::Param(_) | Shape::Unresolved) | None => {}
      }
    }
  }

  /// Instantiates a bare definition `def` (alias or named type with zero written arguments) at
  /// `at`, reporting any arity, default, bound, or resource error and recording closed generic
  /// instantiations for post-walk checks.
  fn instantiate_bare_in_coerce(&mut self, def: DefId, at: Location) -> Option<TyId> {
    let resolved = self.with_bare_aliases(|this, bare| {
      instantiate::instantiate_bare_def(
        bare,
        this.sources,
        this.types,
        this.builder,
        this.reporter,
        def,
        at,
      )
    })?;
    if let Some(ty) = resolved
      && at.source() >= self.supplied
    {
      let mut stack = Vec::new();
      let mut seen = BTreeSet::new();
      self.record_written_ty_tree(ty, &mut stack, &mut seen);
      if let Some(Shape::Named(target)) = self.builder.ty_shape(ty)
        && self.builder.type_param_count(target) > 0
        && self.builder.ty_closed(ty)
      {
        let nullable = self.nullable(ty, target);
        self.builder.push_instantiation(target, nullable);
        self.bare_instantiations.push((at, target, nullable));
      }
    }
    resolved
  }

  /// Silently resolves `def` with written `args` and `non_null`, reporting nothing.
  pub(super) fn resolve_def_silent_in_coerce(
    &mut self,
    def: DefId,
    args: &[TyId],
    non_null: bool,
  ) -> Option<TyId> {
    let is_alias = self.builder.def_kind(def) == Some(DefKind::Alias);
    if !is_alias && args.is_empty() && self.builder.type_param_count(def) == 0 {
      if non_null {
        let _ = self.builder.intern_named(def, &[], false);
      }
      return Some(self.builder.intern_named(def, &[], non_null));
    }
    self.with_bare_aliases(|this, bare| {
      instantiate::resolve_def_silent(
        bare,
        this.sources,
        this.types,
        this.builder,
        def,
        args,
        non_null,
      )
    })?
  }

  /// Silently resolves the `RawPath` at `path_row` of `tree` with `wanted`.
  pub(super) fn resolve_raw_path_silent(
    &self,
    path_row: u32,
    tree: RawTree,
    wanted: Wanted,
  ) -> Resolved {
    let Some(path) = self.raw.paths.get(path_row as usize).copied() else {
      return Resolved::Unresolved;
    };
    if path.written.is_none() {
      return Resolved::Unresolved;
    }
    let builder: &ModelBuilder = &*self.builder;
    let all = self.raw.path_segments(path);
    let segments: Vec<Segment<'_>> = all
      .iter()
      .map(|&(sym, span): &(Sym, SimpleSpan)| Segment {
        name: builder.spelling(sym),
        at: Location::new(tree.source, span),
      })
      .collect();
    let one: [ParamName<'_>; 1];
    let params: &[ParamName<'_>] = match (path.param, all.first()) {
      (Some(index), Some(&(first, _))) => {
        one = [ParamName {
          spelling: builder.spelling(first),
          index,
        }];
        &one
      }
      _ => &[],
    };
    let request = Request {
      module: tree.module,
      source: SourceId::new(tree.source),
      wanted,
      position: Position::Type,
      params,
    };
    self
      .scopes
      .resolve_segments_silent(builder, &request, path.root, &segments)
  }

  /// Materializes the `RawType` subtree rooted at `root_rt` into `self.builder.type_exprs` in
  /// pre-order, resolves every path (with optional `dc26_root_help` on `root_rt`), types and
  /// judges bounds via `instantiate::type_and_judge_range`, and caches the root `TyId`.
  pub(super) fn materialize_raw_type(
    &mut self,
    root_rt: u32,
    tree: RawTree,
    dc26_root_help: Option<&str>,
  ) -> Option<(TypeExprId, Option<TyId>)> {
    let (te, ty) = self.materialize_raw_type_inner(root_rt, tree, dc26_root_help, true)?;
    Some((te?, ty))
  }

  /// Resolves, types, and judges bounds on `root_rt` through the full instantiation path,
  /// reporting any resolution, arity, alias-cycle, bound, or resource diagnostic and recording
  /// closed generic instantiations, then rewinds the temporary `TypeExprRow`s so no orphan rows
  /// remain in the finished model.
  pub(super) fn judge_raw_type_unretained(
    &mut self,
    root_rt: u32,
    tree: RawTree,
    dc26_root_help: Option<&str>,
  ) -> Option<TyId> {
    self
      .materialize_raw_type_inner(root_rt, tree, dc26_root_help, false)
      .and_then(|(_, ty)| ty)
  }

  fn materialize_raw_type_inner(
    &mut self,
    root_rt: u32,
    tree: RawTree,
    dc26_root_help: Option<&str>,
    keep: bool,
  ) -> Option<(Option<TypeExprId>, Option<TyId>)> {
    let root_raw = self.raw.raw_types.get(root_rt as usize).copied()?;
    let root_after = root_raw.after;
    let mark = (!keep).then(|| self.builder.mark_type_exprs());
    let start = self.builder.type_expr_count();

    // Pass 1: push every `TypeExprRow` in flat pre-order and resolve its path.
    for rt in root_rt..root_after {
      let Some(raw_ty) = self.raw.raw_types.get(rt as usize).copied() else {
        break;
      };
      let te = self
        .builder
        .push_type_expr(Location::new(tree.source, raw_ty.span), raw_ty.non_null);
      debug_assert_eq!(
        te.get(),
        start.saturating_add(rt.saturating_sub(root_rt)),
        "materialized typed-form TypeExprIds follow RawType pre-order 1-to-1"
      );
      if let RawTypeKind::Path(path_row) = raw_ty.kind
        && let Some(path) = self.raw.paths.get(path_row as usize).copied()
      {
        let all = self.raw.path_segments(path);
        let syms: Vec<Sym> = all.iter().map(|&(sym, _)| sym).collect();
        self.builder.set_type_expr_path(
          te,
          path.written.unwrap_or(PathRoot::Relative),
          &syms,
          Location::new(tree.source, raw_ty.path_span),
        );
        if path.written.is_some() {
          let resolved = self.resolve_raw_type_path_report(
            path,
            tree,
            if rt == root_rt { dc26_root_help } else { None },
          );
          match resolved {
            Resolved::Def(def) => {
              if self.builder.def_kind(def) == Some(DefKind::Alias) {
                self.builder.resolve_alias(te, def);
              } else {
                self.builder.resolve_named(te, def);
              }
            }
            Resolved::NonZero(NonZeroAlias {
              non_zero,
              primitive,
            }) => {
              self.builder.resolve_named(te, non_zero);
              self.builder.note_non_zero(te, primitive);
            }
            Resolved::Param(index) => {
              if let Some(owner) = tree.owner {
                self.builder.resolve_param(te, owner, index);
              }
            }
            Resolved::Module(_) | Resolved::Unresolved => {}
          }
        }
      }
    }

    // Pass 2: wire up list elements and type arguments.
    let mut args: Vec<TypeExprId> = Vec::new();
    for rt in root_rt..root_after {
      let Some(raw_ty) = self.raw.raw_types.get(rt as usize).copied() else {
        break;
      };
      let te = TypeExprId::new(start.saturating_add(rt.saturating_sub(root_rt)));
      match raw_ty.kind {
        RawTypeKind::List => {
          let elem_rt = rt.saturating_add(1);
          if elem_rt < raw_ty.after {
            let elem_te = TypeExprId::new(start.saturating_add(elem_rt.saturating_sub(root_rt)));
            self.builder.set_type_expr_list(te, elem_te);
          }
        }
        RawTypeKind::Path(_) => {
          args.clear();
          let mut child = rt.saturating_add(1);
          while child < raw_ty.after {
            let child_te = TypeExprId::new(start.saturating_add(child.saturating_sub(root_rt)));
            args.push(child_te);
            let next = self
              .raw
              .raw_types
              .get(child as usize)
              .map_or(raw_ty.after, |c: &RawType| c.after);
            if next <= child {
              break;
            }
            child = next;
          }
          if !args.is_empty() {
            self.builder.set_type_expr_args(te, &args);
          }
        }
      }
    }

    let end = self.builder.type_expr_count();
    let root_ty = self
      .with_bare_aliases(|this, bare| {
        instantiate::type_and_judge_range(
          bare,
          this.sources,
          this.types,
          this.builder,
          this.reporter,
          start,
          end,
        )
      })
      .flatten();
    self.record_written_range(start, end);
    if !keep {
      self.record_unretained_instantiations(start, end);
    }
    if let Some(mark) = mark {
      self.builder.rewind_type_exprs(mark);
    }
    self.raw_type_tys.insert(root_rt, root_ty);
    if root_ty.is_some_and(|t| !self.builder.ty_closed(t)) {
      self.tree_saw_open_typed = true;
    }
    Some((keep.then(|| TypeExprId::new(start)), root_ty))
  }

  /// Records closed generic instantiations inside a temporary `start..end` `TypeExpr` range into
  /// `self.bare_instantiations` before rewinding the temporary rows, so post-walk instantiation
  /// and derived checks still judge them.
  fn record_unretained_instantiations(&mut self, start: u32, end: u32) {
    let mut stack: Vec<TyId> = Vec::new();
    let mut seen: BTreeSet<TyId> = BTreeSet::new();
    for index in start..end {
      let Some(occurrence) = self.builder.occurrence(TypeExprId::new(index)) else {
        continue;
      };
      let Some(ty) = occurrence.ty else {
        continue;
      };
      let at = occurrence.location;
      if at.source() < self.supplied {
        continue;
      }
      match occurrence.written {
        Written::Named(def) => {
          if self.builder.ty_closed(ty)
            && self.builder.type_param_count(def) > 0
            && self.is_named(ty, def)
          {
            let nullable = self.nullable(ty, def);
            self.bare_instantiations.push((at, def, nullable));
          }
        }
        Written::Alias(_) => {
          stack.clear();
          seen.clear();
          if seen.insert(ty) {
            stack.push(ty);
          }
          while let Some(current) = stack.pop() {
            match self.builder.ty_shape(current) {
              Some(Shape::Named(def)) => {
                if self.builder.type_param_count(def) > 0 {
                  if self.builder.ty_closed(current) {
                    let nullable = self.nullable(current, def);
                    self.bare_instantiations.push((at, def, nullable));
                  }
                  for &arg in self.builder.ty_args(current) {
                    if seen.insert(arg) {
                      stack.push(arg);
                    }
                  }
                }
              }
              Some(Shape::List(element)) => {
                if seen.insert(element) {
                  stack.push(element);
                }
              }
              Some(Shape::Param(_) | Shape::Unresolved) | None => {}
            }
          }
        }
        Written::Param(_) | Written::List(_) | Written::Unresolved => {}
      }
    }
  }

  /// Resolves a `RawPath` in `Wanted::Type` / `Position::Type`, reporting any resolution failure
  /// with optional `extra_help`.
  fn resolve_raw_type_path_report(
    &mut self,
    path: RawPath,
    tree: RawTree,
    extra_help: Option<&str>,
  ) -> Resolved {
    let builder: &ModelBuilder = &*self.builder;
    let all = self.raw.path_segments(path);
    let segments: Vec<Segment<'_>> = all
      .iter()
      .map(|&(sym, span): &(Sym, SimpleSpan)| Segment {
        name: builder.spelling(sym),
        at: Location::new(tree.source, span),
      })
      .collect();
    let one: [ParamName<'_>; 1];
    let params: &[ParamName<'_>] = match (path.param, all.first()) {
      (Some(index), Some(&(first, _))) => {
        one = [ParamName {
          spelling: builder.spelling(first),
          index,
        }];
        &one
      }
      _ => &[],
    };
    let request = Request {
      module: tree.module,
      source: SourceId::new(tree.source),
      wanted: Wanted::Type,
      position: Position::Type,
      params,
    };
    self.scopes.resolve_segments_with_help(
      builder,
      self.reporter,
      &request,
      path.root,
      &segments,
      extra_help,
    )
  }

  /// Reports any resolution, arity, alias-cycle, bound, or resource errors in the `RawType`
  /// subtree `root_rt` without retaining any `TypeExprRow` in the finished model.
  pub(super) fn report_raw_type_errors(&mut self, root_rt: u32, tree: RawTree) {
    let _ = self.judge_raw_type_unretained(root_rt, tree, None);
  }

  /// Silently computes and caches the un-substituted `TyId` of `root_rt` in `self.raw_type_tys`,
  /// using an explicit heap stack (zero recursion) and materializing zero `TypeExprRow`s.
  pub(super) fn resolve_raw_type_silent_base(
    &mut self,
    root_rt: u32,
    tree: RawTree,
  ) -> Option<TyId> {
    if let Some(&cached) = self.raw_type_tys.get(&root_rt) {
      return cached;
    }
    let mut stack: Vec<SilentRtTask> = vec![SilentRtTask::Enter(root_rt)];
    let mut results: Vec<Option<TyId>> = Vec::new();
    while let Some(task) = stack.pop() {
      match task {
        SilentRtTask::Enter(rt) => {
          let Some(raw_ty) = self.raw.raw_types.get(rt as usize).copied() else {
            results.push(None);
            continue;
          };
          match raw_ty.kind {
            RawTypeKind::List => {
              let elem_rt = rt.saturating_add(1);
              if elem_rt < raw_ty.after {
                stack.push(SilentRtTask::BuildList {
                  non_null: raw_ty.non_null,
                });
                stack.push(SilentRtTask::Enter(elem_rt));
              } else {
                results.push(None);
              }
            }
            RawTypeKind::Path(path_row) => {
              let mut children: Vec<u32> = Vec::new();
              let mut child = rt.saturating_add(1);
              while child < raw_ty.after {
                children.push(child);
                let next = self
                  .raw
                  .raw_types
                  .get(child as usize)
                  .map_or(raw_ty.after, |c: &RawType| c.after);
                if next <= child {
                  break;
                }
                child = next;
              }
              stack.push(SilentRtTask::BuildPath {
                path_row,
                non_null: raw_ty.non_null,
                arg_count: children.len(),
              });
              for child in children.into_iter().rev() {
                stack.push(SilentRtTask::Enter(child));
              }
            }
          }
        }
        SilentRtTask::BuildList { non_null } => {
          let elem = results.pop().flatten();
          let built = elem.map(|e| {
            if non_null {
              let _ = self.builder.intern_list(e, false);
            }
            self.builder.intern_list(e, non_null)
          });
          results.push(built);
        }
        SilentRtTask::BuildPath {
          path_row,
          non_null,
          arg_count,
        } => {
          let start = results.len().saturating_sub(arg_count);
          let mut args: Vec<TyId> = Vec::with_capacity(arg_count);
          let mut all_ok = true;
          for item in results.drain(start..) {
            match item {
              Some(ty) => args.push(ty),
              None => all_ok = false,
            }
          }
          if !all_ok {
            results.push(None);
            continue;
          }
          let built = match self.resolve_raw_path_silent(path_row, tree, Wanted::Type) {
            Resolved::Def(def) => self.resolve_def_silent_in_coerce(def, &args, non_null),
            Resolved::NonZero(NonZeroAlias {
              non_zero,
              primitive,
            }) => {
              if args.is_empty() {
                let prim_ty = self.builder.intern_named(primitive, &[], false);
                let _ = self.builder.intern_named(non_zero, &[prim_ty], false);
                Some(self.builder.intern_named(non_zero, &[prim_ty], non_null))
              } else {
                None
              }
            }
            Resolved::Param(index) => {
              if args.is_empty()
                && let Some(owner) = tree.owner
              {
                if non_null {
                  let _ = self.builder.intern_param(owner, index, false);
                }
                Some(self.builder.intern_param(owner, index, non_null))
              } else {
                None
              }
            }
            Resolved::Module(_) | Resolved::Unresolved => None,
          };
          results.push(built);
        }
      }
    }
    let answer = results.pop().flatten();
    self.raw_type_tys.insert(root_rt, answer);
    answer
  }

  /// Silently resolves `root_rt` under `env` (rebuilding open types when `env` matches
  /// `tree.owner`), returning `Err(Stop)` if rebuilding hit a resource limit.
  pub(super) fn resolve_raw_type_silent(
    &mut self,
    root_rt: u32,
    tree: RawTree,
    env: Option<(TyId, DefId)>,
    library: bool,
  ) -> Result<Option<TyId>, Stop> {
    let Some(base_ty) = self.resolve_raw_type_silent_base(root_rt, tree) else {
      return Ok(None);
    };
    if self.builder.ty_closed(base_ty) {
      return Ok(Some(base_ty));
    }
    let Some((env_ty, owner)) = env else {
      return Ok(Some(base_ty));
    };
    if !self.is_named(env_ty, owner) {
      return Ok(Some(base_ty));
    }
    match self.rebuilt(base_ty, env_ty, owner, library)? {
      Some(rebuilt) => Ok(Some(rebuilt)),
      None => Ok(Some(base_ty)),
    }
  }

  /// Probes the root path of a `TypedObject` silently to distinguish a type, a constant, a module,
  /// or an unresolved name for DC26.
  fn probe_typed_object_head(&self, root_rt: u32, tree: RawTree) -> HeadProbe {
    let Some(raw_ty) = self.raw.raw_types.get(root_rt as usize).copied() else {
      return HeadProbe::Unresolved;
    };
    let RawTypeKind::Path(path_row) = raw_ty.kind else {
      return HeadProbe::Type;
    };
    if !matches!(
      self.resolve_raw_path_silent(path_row, tree, Wanted::Type),
      Resolved::Unresolved
    ) {
      return HeadProbe::Type;
    }
    if let Resolved::Def(def) = self.resolve_raw_path_silent(path_row, tree, Wanted::TypeOrConstant)
      && self.builder.def_kind(def) == Some(DefKind::Constant)
    {
      return HeadProbe::Constant;
    }
    if matches!(
      self.resolve_raw_path_silent(path_row, tree, Wanted::Module),
      Resolved::Module(_)
    ) {
      return HeadProbe::Module;
    }
    HeadProbe::Unresolved
  }

  /// Builds the DC26 help message for a `TypedObject` (`Head { … }`) whose head is not a type.
  fn dc26_help(
    &self,
    root_rt: u32,
    tree: RawTree,
    expected_ty: Option<TyId>,
    head_kind: &HeadProbe,
  ) -> String {
    let head_text: &[u8] = self
      .raw
      .raw_types
      .get(root_rt as usize)
      .map_or(&[][..], |rt: &RawType| self.raw.text(tree.source, rt.span));
    let head = Excerpt(head_text);
    match head_kind {
      HeadProbe::Constant => format!(
        "`{head}` is a constant, not a type; a name followed by `{{` is parsed as one typed \
         object — to write two elements in a list, write `const {{ [{head}, {{ … }}] }}`"
      ),
      HeadProbe::Module => format!(
        "`{head}` is a module, not a type; a name followed by `{{` is parsed as one typed object \
         — to write two elements in a list, write `const {{ [{head}, {{ … }}] }}`"
      ),
      HeadProbe::Unresolved | HeadProbe::Type => {
        if let Some(raw_ty) = self.raw.raw_types.get(root_rt as usize).copied()
          && let RawTypeKind::Path(path_row) = raw_ty.kind
          && let Some(path) = self.raw.paths.get(path_row as usize).copied()
          && matches!(path.root, Root::Relative)
          && let &[(sym, _)] = self.raw.path_segments(path)
          && let Some(ty) = expected_ty
          && let Some(Shape::Named(enum_def)) = self.builder.ty_shape(ty)
          && self.builder.def_kind(enum_def) == Some(DefKind::Enum)
          && self.members.contains_key(&(enum_def, sym))
        {
          let enum_name = Excerpt(self.builder.def_name(enum_def));
          return format!(
            "`{head}` is a value of the enum `{enum_name}`; a name followed by `{{` is parsed as \
             one typed object — to write two elements in a list, write \
             `const {{ [{head}, {{ … }}] }}`"
          );
        }
        format!(
          "a name followed by `{{` is parsed as one typed object; to write two elements in a \
           list, write `const {{ [{head}, {{ … }}] }}`"
        )
      }
    }
  }

  /// Checks whether `impl_ty` is an object type implementing closed interface `iface_ty`, returning
  /// `(obj_def, nullable_impl, non_null_impl)` when it does.
  pub(super) fn check_interface_impl(
    &mut self,
    impl_ty: TyId,
    iface_ty: TyId,
  ) -> Option<(DefId, TyId, TyId)> {
    let Some(Shape::Named(obj_def)) = self.builder.ty_shape(impl_ty) else {
      return None;
    };
    if self.builder.def_kind(obj_def) != Some(DefKind::Object) {
      return None;
    }
    let nullable_impl = self.builder.intern_nullness(impl_ty, false);
    let nullable_iface = self.builder.intern_nullness(iface_ty, false);
    let satisfies = self.builder.judge(
      &self.keys,
      nullable_impl,
      nullable_iface,
      &mut Steps::uncounted(),
    );
    if satisfies != Some(true) {
      return None;
    }
    let non_null_impl = self.non_null_of_nullable(nullable_impl);
    Some((obj_def, nullable_impl, non_null_impl))
  }

  /// Handles `RawKind::Path(row)` against a closed interface `iface_ty` in a
  /// default-leaning position (`= Impl`, D4/D5) during `make()`.
  pub(super) fn make_interface_path(
    &mut self,
    id: ValueId,
    making: Making,
    iface_ty: TyId,
    row: u32,
  ) {
    let Making {
      node, tree, mode, ..
    } = making;
    let Some(raw) = self.raw.nodes.get(node as usize).copied() else {
      return;
    };
    let at = Location::new(tree.source, raw.span);
    let library = tree.source < self.supplied;
    self.path(id, raw.kind);
    let Some(path) = self.raw.paths.get(row as usize).copied() else {
      self.refuse(
        Refused {
          node,
          why: Why::Kind,
        },
        tree,
        Some(iface_ty),
        mode,
      );
      return;
    };
    if path.written.is_none() {
      return;
    }
    let resolved = if mode.written() {
      self.named(row, path, tree)
    } else {
      self.resolve_raw_path_silent(row, tree, Wanted::Type)
    };
    let target_def = match resolved {
      Resolved::Def(def) => def,
      Resolved::Unresolved => return,
      Resolved::Param(_) | Resolved::NonZero(_) | Resolved::Module(_) => {
        self.refuse(
          Refused {
            node,
            why: Why::Kind,
          },
          tree,
          Some(iface_ty),
          mode,
        );
        return;
      }
    };
    let impl_ty = if mode.written() {
      self.instantiate_bare_in_coerce(target_def, at)
    } else {
      self.resolve_def_silent_in_coerce(target_def, &[], false)
    };
    let Some(impl_ty) = impl_ty else {
      return;
    };
    let Some((obj_def, nullable_impl, non_null_impl)) =
      self.check_interface_impl(impl_ty, iface_ty)
    else {
      if mode.written() {
        self.report_interface_mismatch(at, impl_ty, iface_ty, mode);
      }
      return;
    };
    if mode.written() {
      match self.node_has_default(DefaultNode::Ty(non_null_impl), !library, library) {
        Ok(true) => {}
        Ok(false) => {
          self.report_missing_default_at_path(at, obj_def, DefaultNode::Ty(non_null_impl));
        }
        Err(stop) => {
          let message = self.stopped(stop, "this default takes");
          self.limit(at, stop, message);
          return;
        }
      }
    }
    self.builder.set_variant(id, nullable_impl, None, None);
  }

  /// Counts and judges `RawKind::Path(row)` against a closed interface `iface_ty`
  /// inside `count_node()`. The caller has already added 1 row for `node` and checked `judged`.
  pub(super) fn count_interface_path(
    &mut self,
    row: u32,
    iface_ty: TyId,
    tree: RawTree,
    charged: bool,
    root_default: Option<DefaultNode>,
  ) -> Result<(), Count> {
    let Some(path) = self.raw.paths.get(row as usize).copied() else {
      self.misfit();
      return Ok(());
    };
    if path.written.is_none() {
      return Ok(());
    }
    let target_def = match self.resolve_raw_path_silent(row, tree, Wanted::Type) {
      Resolved::Def(def) => def,
      Resolved::Unresolved | Resolved::Param(_) | Resolved::NonZero(_) | Resolved::Module(_) => {
        self.misfit();
        return Ok(());
      }
    };
    let Some(impl_ty) = self.resolve_def_silent_in_coerce(target_def, &[], false) else {
      self.misfit();
      return Ok(());
    };
    let Some((obj_def, _, non_null_impl)) = self.check_interface_impl(impl_ty, iface_ty) else {
      self.misfit();
      return Ok(());
    };
    let has = self
      .node_has_default(DefaultNode::Ty(non_null_impl), charged, !charged)
      .map_err(unbuilt_count)?;
    if !has {
      if let Some(frame) = self.frames.last_mut()
        && frame.missing_default.is_none()
      {
        frame.missing_default = Some(MissingDefaultHit {
          def: obj_def,
          field: None,
          missing_node: DefaultNode::Ty(non_null_impl),
          root_default,
        });
      }
      self.misfit();
    }
    Ok(())
  }

  /// Handles `RawKind::Typed(raw_type)` (`T(v)`) during `make()`, BEFORE pushing any `ValueRow`.
  pub(super) fn make_typed(&mut self, making: Making, raw_type: u32) {
    let Making {
      node,
      ty,
      tree,
      mode,
      env,
      typed: outer_typed,
      typed_span,
      null_forbid,
    } = making;
    let Some(raw) = self.raw.nodes.get(node as usize).copied() else {
      return;
    };
    let source = tree.source;
    let span = typed_span.unwrap_or(raw.span);
    let at = Location::new(source, span);
    let library = source < self.supplied;
    let inner = node.saturating_add(1);

    // S5: a direct `const { … }` block at a custom scalar is always refused before typing.
    if self.raw.is_block(node) && self.is_kept_scalar_ty(ty) {
      let id = self.push(at, mode, node);
      if let Some(ty) = ty {
        self.builder.set_value_ty(id, ty);
      }
      if let Some(te) = outer_typed {
        self.builder.set_value_typed(id, te);
      }
      self.refuse(
        Refused {
          node,
          why: Why::BlockForKept,
        },
        tree,
        ty,
        mode,
      );
      return;
    }

    // No expected type, or open expected type: keep as written (`Literal`), no `TypeExprRow`.
    let Some(expected_ty) = ty else {
      let id = self.push(at, mode, node);
      if let Some(te) = outer_typed {
        self.builder.set_value_typed(id, te);
      }
      self.literal(id, node, tree);
      return;
    };
    if !self.builder.ty_closed(expected_ty) {
      let id = self.push(at, mode, node);
      self.builder.set_value_ty(id, expected_ty);
      if let Some(te) = outer_typed {
        self.builder.set_value_typed(id, te);
      }
      self.literal(id, node, tree);
      return;
    }

    // Union target stays interim `unknown-item` until Z5 Part 2 (no `TypeExprRow`).
    if let Some(Shape::Named(def)) = self.builder.ty_shape(expected_ty)
      && self.builder.def_kind(def) == Some(DefKind::Union)
    {
      let id = self.push(at, mode, node);
      self.builder.set_value_ty(id, expected_ty);
      if let Some(te) = outer_typed {
        self.builder.set_value_typed(id, te);
      }
      if mode.written() {
        self.unknown_interim(at);
      }
      return;
    }

    // List target: peek silently first to distinguish `Ints([1, 2])` from lone-value `u8(1)`.
    if let Some(Shape::List(elem)) = self.builder.ty_shape(expected_ty) {
      let peeked = self
        .resolve_raw_type_silent(raw_type, tree, env, library)
        .ok()
        .flatten();
      let matches_list = peeked.is_some_and(|t| self.same_nullable(t, expected_ty));
      if !matches_list {
        let id = self.push(at, mode, node);
        self.builder.set_value_ty(id, expected_ty);
        if let Some(te) = outer_typed {
          self.builder.set_value_typed(id, te);
        }
        let paid = if mode.written() && source >= self.supplied {
          self.charge_rows(1)
        } else {
          Ok(())
        };
        if let Err(budget) = paid {
          self.lone_limit(at, budget);
        } else {
          let from = self.items.len();
          self.stack.push(Task::Close(super::CloseTask {
            value: id,
            from,
            held: super::Held::List,
            check: None,
          }));
          self.stack.push(Task::Make(Making {
            node,
            ty: Some(elem),
            tree,
            mode,
            env,
            typed: None,
            typed_span: None,
            null_forbid: NullForbid::Allow,
          }));
        }
        return;
      }
    }

    // Materialize `RawType` when written and no outer `TypeExprId` already occupies this row.
    let (my_te, resolved_ty) = if mode.written() && outer_typed.is_none() {
      match self.materialize_raw_type(raw_type, tree, None) {
        Some((te, rty)) => (Some(te), rty),
        None => (None, None),
      }
    } else {
      match self.resolve_raw_type_silent(raw_type, tree, env, library) {
        Ok(Some(rty)) => (None, Some(rty)),
        Ok(None) => {
          if mode.written() {
            self.report_raw_type_errors(raw_type, tree);
          }
          (None, None)
        }
        Err(stop) => {
          let id = self.push(at, mode, node);
          self.builder.set_value_ty(id, expected_ty);
          if let Some(te) = outer_typed {
            self.builder.set_value_typed(id, te);
          }
          if mode.written() {
            let message = self.stopped(stop, "this typed value takes");
            self.limit(at, stop, message);
          }
          return;
        }
      }
    };
    let row_te = outer_typed.or(my_te);

    let Some(t_ty) = resolved_ty else {
      let id = self.push(at, mode, node);
      self.builder.set_value_ty(id, expected_ty);
      if let Some(te) = row_te {
        self.builder.set_value_typed(id, te);
      }
      return;
    };

    if !self.builder.ty_closed(t_ty) {
      if mode.written() && outer_typed.is_some() {
        let _ = self.judge_raw_type_unretained(raw_type, tree, None);
      }
      self.tree_saw_open_typed = true;
      let id = self.push(at, mode, node);
      self.builder.set_value_ty(id, expected_ty);
      if let Some(te) = row_te {
        self.builder.set_value_typed(id, te);
      }
      self.literal(id, node, tree);
      return;
    }

    // Case 1: exact ascription (`T == E`, ignoring outermost `!`).
    if self.same_nullable(t_ty, expected_ty) {
      if mode.written() && outer_typed.is_some() {
        let _ = self.judge_raw_type_unretained(raw_type, tree, None);
      }
      let next_forbid =
        if self.builder.ty_non_null(t_ty) && matches!(null_forbid, NullForbid::Allow) {
          NullForbid::NonNull
        } else {
          null_forbid
        };
      self.stack.push(Task::Make(Making {
        node: inner,
        ty: Some(expected_ty),
        tree,
        mode,
        env,
        typed: row_te,
        typed_span: Some(span),
        null_forbid: next_forbid,
      }));
      return;
    }

    // Case 2: interface variant (`Impl(…)` where `I` is a closed interface in a leaning site).
    if mode.leans()
      && let Some(Shape::Named(iface_def)) = self.builder.ty_shape(expected_ty)
      && self.builder.def_kind(iface_def) == Some(DefKind::Interface)
    {
      if let Some((_, nullable_impl, non_null_impl)) = self.check_interface_impl(t_ty, expected_ty)
      {
        let variant_id = self.push(at, mode, node);
        self.builder.set_value_ty(variant_id, expected_ty);
        if let Some(te) = row_te {
          self.builder.set_value_typed(variant_id, te);
        }
        // If `outer_typed` occupied `variant_id`, materialize `my_te` on the inner row if written.
        let inner_te = if outer_typed.is_some() && mode.written() {
          self
            .materialize_raw_type(raw_type, tree, None)
            .map(|(te, _)| te)
        } else {
          None
        };
        let from = self.items.len();
        self.stack.push(Task::CloseVariant(CloseVariantTask {
          variant: variant_id,
          member: nullable_impl,
          from,
        }));
        self.stack.push(Task::Make(Making {
          node: inner,
          ty: Some(non_null_impl),
          tree,
          mode,
          env,
          typed: inner_te,
          typed_span: None,
          null_forbid: NullForbid::Allow,
        }));
        return;
      }
      if mode.written() && outer_typed.is_some() {
        let _ = self.judge_raw_type_unretained(raw_type, tree, None);
      }
      let id = self.push(at, mode, node);
      self.builder.set_value_ty(id, expected_ty);
      if let Some(te) = row_te {
        self.builder.set_value_typed(id, te);
      }
      if mode.written() {
        self.report_interface_mismatch(at, t_ty, expected_ty, mode);
      }
      return;
    }

    // Case 3: type mismatch — typed forms are ascriptions, never conversions (gate S2).
    if mode.written() && outer_typed.is_some() {
      let _ = self.judge_raw_type_unretained(raw_type, tree, None);
    }
    let id = self.push(at, mode, node);
    self.builder.set_value_ty(id, expected_ty);
    if let Some(te) = row_te {
      self.builder.set_value_typed(id, te);
    }
    if mode.written() {
      self.report_ascription_mismatch(at, t_ty, expected_ty, mode);
    }
  }

  /// Handles `RawKind::TypedObject(idx)` (`T { … }`) during `make()`, BEFORE pushing any `ValueRow`.
  pub(super) fn make_typed_object(&mut self, making: Making, idx: u32) {
    let Making {
      node,
      ty,
      tree,
      mode,
      env,
      typed: outer_typed,
      typed_span,
      null_forbid: _,
    } = making;
    let Some(raw) = self.raw.nodes.get(node as usize).copied() else {
      return;
    };
    let Some(RawTypedObject {
      ty: raw_type,
      fields: first,
    }) = self.raw.typed_objects.get(idx as usize).copied()
    else {
      return;
    };
    let source = tree.source;
    let span = typed_span.unwrap_or(raw.span);
    let at = Location::new(source, span);
    let library = source < self.supplied;

    // S5: direct `const { … }` block at a custom scalar is always refused before typing.
    if self.raw.is_block(node) && self.is_kept_scalar_ty(ty) {
      let id = self.push(at, mode, node);
      if let Some(ty) = ty {
        self.builder.set_value_ty(id, ty);
      }
      if let Some(te) = outer_typed {
        self.builder.set_value_typed(id, te);
      }
      self.refuse(
        Refused {
          node,
          why: Why::BlockForKept,
        },
        tree,
        ty,
        mode,
      );
      return;
    }

    // No expected type or open expected type: keep as written (`Literal`), no `TypeExprRow`.
    let Some(expected_ty) = ty else {
      let id = self.push(at, mode, node);
      if let Some(te) = outer_typed {
        self.builder.set_value_typed(id, te);
      }
      self.literal(id, node, tree);
      return;
    };
    if !self.builder.ty_closed(expected_ty) {
      let id = self.push(at, mode, node);
      self.builder.set_value_ty(id, expected_ty);
      if let Some(te) = outer_typed {
        self.builder.set_value_typed(id, te);
      }
      self.literal(id, node, tree);
      return;
    }

    // Union target stays interim `unknown-item` until Z5 Part 2 (no `TypeExprRow`).
    if let Some(Shape::Named(def)) = self.builder.ty_shape(expected_ty)
      && self.builder.def_kind(def) == Some(DefKind::Union)
    {
      let id = self.push(at, mode, node);
      self.builder.set_value_ty(id, expected_ty);
      if let Some(te) = outer_typed {
        self.builder.set_value_typed(id, te);
      }
      if mode.written() {
        self.unknown_interim(at);
      }
      return;
    }

    // List target: wrap non-list typed objects as lone values so `[Point]` / `[Color]` / `[Json]`
    // coerce the typed object against the element type (giving DC26 the expected enum too).
    if let Some(Shape::List(elem)) = self.builder.ty_shape(expected_ty) {
      let peeked = self
        .resolve_raw_type_silent(raw_type, tree, env, library)
        .ok()
        .flatten();
      let matches_list = peeked.is_some_and(|t| self.same_nullable(t, expected_ty));
      if !matches_list {
        let id = self.push(at, mode, node);
        self.builder.set_value_ty(id, expected_ty);
        if let Some(te) = outer_typed {
          self.builder.set_value_typed(id, te);
        }
        let paid = if mode.written() && source >= self.supplied {
          self.charge_rows(1)
        } else {
          Ok(())
        };
        if let Err(budget) = paid {
          self.lone_limit(at, budget);
        } else {
          let from = self.items.len();
          self.stack.push(Task::Close(super::CloseTask {
            value: id,
            from,
            held: super::Held::List,
            check: None,
          }));
          self.stack.push(Task::Make(Making {
            node,
            ty: Some(elem),
            tree,
            mode,
            env,
            typed: None,
            typed_span: None,
            null_forbid: NullForbid::Allow,
          }));
        }
        return;
      }
    }

    // DC26 head probe when written: constants and modules report site's code with no `TypeExprRow`;
    // unresolved heads report via resolver with DC26 help (including enum-value hint).
    if mode.written() {
      let probe = self.probe_typed_object_head(raw_type, tree);
      match probe {
        HeadProbe::Constant | HeadProbe::Module => {
          let id = self.push(at, mode, node);
          self.builder.set_value_ty(id, expected_ty);
          if let Some(te) = outer_typed {
            self.builder.set_value_typed(id, te);
          }
          let help = self.dc26_help(raw_type, tree, Some(expected_ty), &probe);
          let head_text = self
            .raw
            .raw_types
            .get(raw_type as usize)
            .map_or(&[][..], |rt: &RawType| self.raw.text(source, rt.span));
          let kind_word = match probe {
            HeadProbe::Constant => "constant",
            HeadProbe::Module => "module",
            _ => "item",
          };
          if let Mode::Written(site) = mode {
            let (code, label) = site.refusal();
            self.reporter.report(
              Diagnostic::builder(code, at)
                .message(format!(
                  "`{}` names a {kind_word}, not a type, so it cannot head a typed object",
                  Excerpt(head_text)
                ))
                .primary_label(label)
                .help(help)
                .build(),
            );
          }
          return;
        }
        HeadProbe::Unresolved => {
          let help = self.dc26_help(raw_type, tree, Some(expected_ty), &probe);
          let te = if outer_typed.is_none() {
            self
              .materialize_raw_type(raw_type, tree, Some(&help))
              .map(|(te, _)| te)
          } else {
            let _ = self.judge_raw_type_unretained(raw_type, tree, Some(&help));
            outer_typed
          };
          let id = self.push(at, mode, node);
          self.builder.set_value_ty(id, expected_ty);
          if let Some(te) = te {
            self.builder.set_value_typed(id, te);
          }
          return;
        }
        HeadProbe::Type => {}
      }
    }

    // Materialize `RawType` when written and no outer `TypeExprId` already occupies this row.
    let (my_te, resolved_ty) = if mode.written() && outer_typed.is_none() {
      match self.materialize_raw_type(raw_type, tree, None) {
        Some((te, rty)) => (Some(te), rty),
        None => (None, None),
      }
    } else {
      match self.resolve_raw_type_silent(raw_type, tree, env, library) {
        Ok(Some(rty)) => (None, Some(rty)),
        Ok(None) => {
          if mode.written() {
            self.report_raw_type_errors(raw_type, tree);
          }
          (None, None)
        }
        Err(stop) => {
          let id = self.push(at, mode, node);
          self.builder.set_value_ty(id, expected_ty);
          if let Some(te) = outer_typed {
            self.builder.set_value_typed(id, te);
          }
          if mode.written() {
            let message = self.stopped(stop, "this typed object takes");
            self.limit(at, stop, message);
          }
          return;
        }
      }
    };
    let row_te = outer_typed.or(my_te);

    let Some(t_ty) = resolved_ty else {
      let id = self.push(at, mode, node);
      self.builder.set_value_ty(id, expected_ty);
      if let Some(te) = row_te {
        self.builder.set_value_typed(id, te);
      }
      return;
    };

    if !self.builder.ty_closed(t_ty) {
      if mode.written() && outer_typed.is_some() {
        let _ = self.judge_raw_type_unretained(raw_type, tree, None);
      }
      self.tree_saw_open_typed = true;
      let id = self.push(at, mode, node);
      self.builder.set_value_ty(id, expected_ty);
      if let Some(te) = row_te {
        self.builder.set_value_typed(id, te);
      }
      self.literal(id, node, tree);
      return;
    }

    // Case 1: exact ascription (`T == E`, ignoring outermost `!`).
    if self.same_nullable(t_ty, expected_ty) {
      if mode.written() && outer_typed.is_some() {
        let _ = self.judge_raw_type_unretained(raw_type, tree, None);
      }
      let id = self.push(at, mode, node);
      self.builder.set_value_ty(id, expected_ty);
      if let Some(te) = row_te {
        self.builder.set_value_typed(id, te);
      }
      if let Some(Shape::Named(def)) = self.builder.ty_shape(expected_ty) {
        match self.base(def, expected_ty, mode.leans()) {
          Some(Base::Object(obj_def)) => {
            self.object(
              id,
              Making {
                node,
                ty: Some(expected_ty),
                tree,
                mode,
                env,
                typed: None,
                typed_span: None,
                null_forbid: NullForbid::Allow,
              },
              obj_def,
              first,
            );
            return;
          }
          Some(Base::Kept) => {
            if let Some(block_node) = self.kept_block_node(node) {
              self.refuse(
                Refused {
                  node: block_node,
                  why: Why::BlockForKept,
                },
                tree,
                Some(expected_ty),
                mode,
              );
            } else {
              self.literal(id, node, tree);
            }
            return;
          }
          _ => {}
        }
      }
      self.refuse(
        Refused {
          node,
          why: Why::Kind,
        },
        tree,
        Some(expected_ty),
        mode,
      );
      return;
    }

    // Case 2: interface variant (`Impl { … }` where `I` is a closed interface in a leaning site).
    if mode.leans()
      && let Some(Shape::Named(iface_def)) = self.builder.ty_shape(expected_ty)
      && self.builder.def_kind(iface_def) == Some(DefKind::Interface)
    {
      if let Some((obj_def, nullable_impl, non_null_impl)) =
        self.check_interface_impl(t_ty, expected_ty)
      {
        let variant_id = self.push(at, mode, node);
        self.builder.set_value_ty(variant_id, expected_ty);
        if let Some(te) = row_te {
          self.builder.set_value_typed(variant_id, te);
        }
        // Lowering charged 1 node for `Impl { … }`; reserve the extra synthetic inner row in
        // `Mode::Written` when no enclosing `Typed` wrapper already paid for a node (§3.14).
        let paid = if mode.written() && outer_typed.is_none() && source >= self.supplied {
          self.charge_rows(1)
        } else {
          Ok(())
        };
        if let Err(budget) = paid {
          self.variant_limit(at, budget);
          return;
        }
        let inner_te = if outer_typed.is_some() && mode.written() {
          self
            .materialize_raw_type(raw_type, tree, None)
            .map(|(te, _)| te)
        } else {
          None
        };
        let from = self.items.len();
        self.stack.push(Task::CloseVariant(CloseVariantTask {
          variant: variant_id,
          member: nullable_impl,
          from,
        }));
        let inner_id = self.push(Location::new(source, raw.span), mode, node);
        self.builder.set_value_ty(inner_id, non_null_impl);
        if let Some(te) = inner_te {
          self.builder.set_value_typed(inner_id, te);
        }
        self.object(
          inner_id,
          Making {
            node,
            ty: Some(non_null_impl),
            tree,
            mode,
            env,
            typed: None,
            typed_span: None,
            null_forbid: NullForbid::Allow,
          },
          obj_def,
          first,
        );
        return;
      }
      if mode.written() && outer_typed.is_some() {
        let _ = self.judge_raw_type_unretained(raw_type, tree, None);
      }
      let id = self.push(at, mode, node);
      self.builder.set_value_ty(id, expected_ty);
      if let Some(te) = row_te {
        self.builder.set_value_typed(id, te);
      }
      if mode.written() {
        self.report_interface_mismatch(at, t_ty, expected_ty, mode);
      }
      return;
    }

    // Case 3: type mismatch — typed forms are ascriptions, never conversions (gate S2).
    if mode.written() && outer_typed.is_some() {
      let _ = self.judge_raw_type_unretained(raw_type, tree, None);
    }
    let id = self.push(at, mode, node);
    self.builder.set_value_ty(id, expected_ty);
    if let Some(te) = row_te {
      self.builder.set_value_typed(id, te);
    }
    if mode.written() {
      self.report_ascription_mismatch(at, t_ty, expected_ty, mode);
    }
  }

  /// Counts and judges `RawKind::Typed(raw_type)` inside `count_node()` (before adding any rows).
  pub(super) fn count_typed(
    &mut self,
    nc: NodeCount,
    raw_type: u32,
    charged: bool,
    judged: bool,
    leans: bool,
  ) -> Result<(), Count> {
    let NodeCount {
      node,
      ty,
      slot,
      forbid_null,
      ..
    } = nc;
    let Some(frame) = self.frames.last().copied() else {
      return Ok(());
    };
    let Some(tree) = self.raw.trees.get(frame.tree as usize).copied() else {
      return Ok(());
    };
    let inner = node.saturating_add(1);
    let Some(expected_ty) = ty else {
      self.add_rows(1, charged)?;
      return Ok(());
    };
    if !self.builder.ty_closed(expected_ty) {
      self.add_rows(1, charged)?;
      return Ok(());
    }
    if let Some(Shape::Named(def)) = self.builder.ty_shape(expected_ty)
      && self.builder.def_kind(def) == Some(DefKind::Union)
    {
      self.add_rows(1, charged)?;
      if let Some(top) = self.frames.last_mut()
        && top.judged
      {
        top.interim = true;
        top.fits = false;
      }
      return Ok(());
    }
    if let Some(Shape::List(elem)) = self.builder.ty_shape(expected_ty) {
      let peeked = self
        .resolve_raw_type_silent(raw_type, tree, frame.env, !charged)
        .map_err(unbuilt_count)?;
      let matches_list = peeked.is_some_and(|t| self.same_nullable(t, expected_ty));
      if !matches_list {
        self.add_rows(1, charged)?;
        self.counting.push(super::Counted::Node(NodeCount {
          node,
          ty: Some(elem),
          slot: None,
          paid: false,
          forbid_null: false,
        }));
        return Ok(());
      }
    }
    let Some(t_ty) = self
      .resolve_raw_type_silent(raw_type, tree, frame.env, !charged)
      .map_err(unbuilt_count)?
    else {
      self.add_rows(1, charged)?;
      if judged {
        self.misfit();
      }
      return Ok(());
    };
    if self.same_nullable(t_ty, expected_ty) {
      // Exact ascription adds zero wrapper rows; inner emits its own row(s) and inherits any
      // non-null obligation from `t_ty` or an enclosing `@oneOf` / non-null alias.
      self.counting.push(super::Counted::Node(NodeCount {
        node: inner,
        ty: Some(expected_ty),
        slot,
        paid: false,
        forbid_null: forbid_null || self.builder.ty_non_null(t_ty),
      }));
      return Ok(());
    }
    if leans
      && let Some(Shape::Named(iface_def)) = self.builder.ty_shape(expected_ty)
      && self.builder.def_kind(iface_def) == Some(DefKind::Interface)
      && let Some((_, _, non_null_impl)) = self.check_interface_impl(t_ty, expected_ty)
    {
      // Variant row + inner value row(s).
      self.add_rows(1, charged)?;
      self.counting.push(super::Counted::Node(NodeCount {
        node: inner,
        ty: Some(non_null_impl),
        slot: None,
        paid: false,
        forbid_null: false,
      }));
      return Ok(());
    }
    self.add_rows(1, charged)?;
    if judged {
      self.misfit();
    }
    Ok(())
  }

  /// Counts and judges `RawKind::TypedObject(idx)` inside `count_node()` (before adding any rows).
  #[allow(
    clippy::too_many_arguments,
    reason = "count_node helper needs node, typed-object index, expected type, charged, judged, leans, and root default"
  )]
  pub(super) fn count_typed_object(
    &mut self,
    node: u32,
    idx: u32,
    ty: Option<TyId>,
    charged: bool,
    judged: bool,
    leans: bool,
    root_default: Option<DefaultNode>,
  ) -> Result<(), Count> {
    let Some(frame) = self.frames.last().copied() else {
      return Ok(());
    };
    let Some(tree) = self.raw.trees.get(frame.tree as usize).copied() else {
      return Ok(());
    };
    let Some(RawTypedObject {
      ty: raw_type,
      fields: first,
    }) = self.raw.typed_objects.get(idx as usize).copied()
    else {
      self.add_rows(1, charged)?;
      return Ok(());
    };
    let Some(expected_ty) = ty else {
      self.add_rows(1, charged)?;
      return Ok(());
    };
    if !self.builder.ty_closed(expected_ty) {
      self.add_rows(1, charged)?;
      return Ok(());
    }
    if let Some(Shape::Named(def)) = self.builder.ty_shape(expected_ty)
      && self.builder.def_kind(def) == Some(DefKind::Union)
    {
      self.add_rows(1, charged)?;
      if let Some(top) = self.frames.last_mut()
        && top.judged
      {
        top.interim = true;
        top.fits = false;
      }
      return Ok(());
    }
    if let Some(Shape::List(elem)) = self.builder.ty_shape(expected_ty) {
      let peeked = self
        .resolve_raw_type_silent(raw_type, tree, frame.env, !charged)
        .map_err(unbuilt_count)?;
      let matches_list = peeked.is_some_and(|t| self.same_nullable(t, expected_ty));
      if !matches_list {
        self.add_rows(1, charged)?;
        self.counting.push(super::Counted::Node(NodeCount {
          node,
          ty: Some(elem),
          slot: None,
          paid: false,
          forbid_null: false,
        }));
        return Ok(());
      }
    }
    let Some(t_ty) = self
      .resolve_raw_type_silent(raw_type, tree, frame.env, !charged)
      .map_err(unbuilt_count)?
    else {
      self.add_rows(1, charged)?;
      if judged {
        self.misfit();
      }
      return Ok(());
    };
    let pay = judged && charged;
    if self.same_nullable(t_ty, expected_ty) {
      self.add_rows(1, charged)?;
      if let Some(Shape::Named(def)) = self.builder.ty_shape(expected_ty) {
        match self.base(def, expected_ty, leans) {
          Some(Base::Object(obj_def)) => {
            return self.count_object_body(
              node,
              obj_def,
              first,
              Some(expected_ty),
              charged,
              judged,
              pay,
              leans,
              root_default,
            );
          }
          Some(Base::Kept) => {
            if self.kept_block_node(node).is_some() && judged {
              self.misfit();
            }
            return Ok(());
          }
          _ => {}
        }
      }
      if judged {
        self.misfit();
      }
      return Ok(());
    }
    if leans
      && let Some(Shape::Named(iface_def)) = self.builder.ty_shape(expected_ty)
      && self.builder.def_kind(iface_def) == Some(DefKind::Interface)
      && let Some((obj_def, _, non_null_impl)) = self.check_interface_impl(t_ty, expected_ty)
    {
      // Variant row + inner Object row.
      self.add_rows(2, charged)?;
      return self.count_object_body(
        node,
        obj_def,
        first,
        Some(non_null_impl),
        charged,
        judged,
        pay,
        true,
        root_default,
      );
    }
    self.add_rows(1, charged)?;
    if judged {
      self.misfit();
    }
    Ok(())
  }

  /// Reports that typed form type `actual` does not match `expected` (gate S2).
  fn report_ascription_mismatch(&mut self, at: Location, actual: TyId, expected: TyId, mode: Mode) {
    let Mode::Written(site) = mode else {
      return;
    };
    let (code, label) = site.refusal();
    let actual_name = self.expected_name(Some(actual));
    let expected_name = self.expected_name(Some(expected));
    self.reporter.report(
      Diagnostic::builder(code, at)
        .message(format!(
          "a value typed `{actual_name}` does not fit where `{expected_name}` is expected"
        ))
        .primary_label(label)
        .help("a typed form is an ascription, never a conversion")
        .build(),
    );
  }

  /// Reports that `actual` is not an object type implementing interface `iface`.
  fn report_interface_mismatch(&mut self, at: Location, actual: TyId, iface: TyId, mode: Mode) {
    let Mode::Written(site) = mode else {
      return;
    };
    let (code, label) = site.refusal();
    let actual_name = self.expected_name(Some(actual));
    let iface_name = self.expected_name(Some(iface));
    let help: Cow<'static, str> = match self.builder.ty_shape(actual) {
      Some(Shape::Named(def)) if self.builder.def_kind(def) == Some(DefKind::Object) => Cow::Owned(
        format!("only an object type that implements `{iface_name}` fits here"),
      ),
      _ => Cow::Owned(format!(
        "write an object type that implements `{iface_name}`"
      )),
    };
    self.reporter.report(
      Diagnostic::builder(code, at)
        .message(format!("`{actual_name}` does not implement `{iface_name}`"))
        .primary_label(label)
        .help(help)
        .build(),
    );
  }

  /// Closes a `Variant` value row `variant` with `member` and its single inner row pushed at `from`.
  pub(super) fn close_variant(&mut self, variant: ValueId, member: TyId, from: usize) {
    let inner = self.items.get(from).copied();
    self.builder.set_variant(variant, member, None, inner);
    self.items.truncate(from);
    self.idents.truncate(from);
  }

  /// Reports `smear::graphqlx::missing-default` at a bare interface path `= Impl`.
  pub(super) fn report_missing_default_at_path(
    &mut self,
    at: Location,
    obj_def: DefId,
    missing_node: DefaultNode,
  ) {
    let kind = DiagnosticKind::MissingDefault;
    let obj_name = Excerpt(self.builder.def_name(obj_def));
    let message = format!("`{obj_name}` has no default");
    let help = self.missing_default_help_for_path(self.current_default, obj_def, missing_node);
    self.reporter.report(
      Diagnostic::builder(kind.code(), at)
        .severity(kind.severity())
        .message(message)
        .primary_label(kind.title())
        .help(help)
        .build(),
    );
  }
}
