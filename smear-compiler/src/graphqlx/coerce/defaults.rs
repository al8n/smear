//! Defaults (D6 to D8): the least-fixed-point `Ty::has_default()` query, default-leaning object
//! literal checks, and `missing-default` reporting with cycle-chain and growing-definition help.
//!
//! Every traversal here uses explicit heap stacks and queues so deeply nested or chained object
//! definitions never recurse on the call stack.

use std::{
  collections::{BTreeMap, BTreeSet, VecDeque},
  format,
  string::String,
  vec,
  vec::Vec,
};

use tokora::diagnostic::Location;

use crate::graphqlx::{
  code::DiagnosticKind,
  diagnostic::{Diagnostic, Excerpt},
  id::{DefId, MemberId, Sym, TyId, TypeExprId},
  model::{Collection, DefKind, MemberKind, Origin, Shape},
  raw::{RawKind, RawNode, RawTypedObject},
  resolve::{ConstantLookup, Resolved, Wanted},
  types::Stop,
};

use super::{Coercion, Count, CountKey, Fields, ListLevels, unbuilt_count};

/// Maximum number of D8 nodes explored by the diagnostic-only BFS that formats self-cycle chains
/// and growing-definition explanations for `missing-default`.
const MAX_HELP_BFS_NODES: usize = 1024;

/// Maximum number of links printed in a `missing-default` self-cycle chain before truncating.
const MAX_CYCLE_LINKS: usize = 16;

/// One link in a `missing-default` self-cycle chain.
#[derive(Clone, Copy)]
enum CycleLink {
  Field(MemberId),
  Def(DefId),
}

/// One node in D8's conjunction dependency graph.
#[derive(Clone, Copy, PartialEq, Eq, PartialOrd, Ord, Hash)]
pub(super) enum DefaultNode {
  /// Whether the closed type `TyId` has a default (D7 + D8).
  Ty(TyId),
  /// Whether the written output field default `tree` (belonging to `field`), read against closed
  /// type `ty` (under instantiation `env`, if generic) in a default-leaning position, has all of
  /// its D8 needs satisfied.
  FieldDefault {
    field: MemberId,
    tree: u32,
    ty: TyId,
    env: Option<TyId>,
  },
  /// Whether the written definition-level default `tree` (belonging to `def`), read against closed
  /// type `ty`, has all of its D8 needs satisfied.
  TypeDefault { def: DefId, tree: u32, ty: TyId },
}

/// Memoization state of a [`DefaultNode`] in D8's least fixed point.
#[derive(Clone, Copy, PartialEq, Eq)]
enum DefaultState {
  /// Currently on the active DFS stack: meeting it again closes a cycle, so its LFP is `false`.
  Visiting,
  /// Proved to have a default (all dependencies proved `Yes`).
  Yes,
  /// Proved to have no default (a base `false` or a cycle is reachable).
  No,
}

/// One active frame on the iterative D8 evaluation stack.
#[derive(Clone, Copy)]
struct D8Frame {
  node: DefaultNode,
  /// Start index of this frame's pending children in `DefaultsState::children`.
  base: usize,
}

/// Details of the first omitted field or bare implementing type with no default met during a
/// judged count of a default-leaning default, kept beside `Coercion::unfit` so instantiation
/// reports emit `missing-default`.
#[derive(Clone, Copy)]
pub(super) struct MissingDefaultHit {
  /// The object or input object whose omitted field (or own default) has no default.
  pub(super) def: DefId,
  /// The first omitted field (in member order) that has no default, or `None` for a bare `= Impl`.
  pub(super) field: Option<MemberId>,
  /// The D8 node that failed for `field` (or `def`).
  pub(super) missing_node: DefaultNode,
  /// The root `FieldDefault` or `TypeDefault` being checked, for self-cycle chain formatting.
  pub(super) root_default: Option<DefaultNode>,
}

/// D8 fixed-point caches and reusable iterative traversal buffers held by [`Coercion`].
#[derive(Default)]
pub(super) struct DefaultsState {
  /// Memoized LFP states for every non-trivial [`DefaultNode`] visited so far.
  states: BTreeMap<DefaultNode, DefaultState>,
  /// Reusable stack of open D8 DFS frames.
  frames: Vec<D8Frame>,
  /// Reusable stack of pending child nodes for frames on `frames`.
  children: Vec<DefaultNode>,
  /// Maps each output field default's tree index to its owning `MemberId` (empty when the program
  /// writes no output field defaults).
  pub(super) field_default_owners: BTreeMap<u32, MemberId>,
  /// Maps each definition-level default's tree index to its owning `DefId`.
  pub(super) def_default_owners: BTreeMap<u32, DefId>,
  /// First `missing-default` hit recorded for each failing judged count of a default.
  pub(super) missing_defaults: BTreeMap<CountKey, MissingDefaultHit>,
}

impl Coercion<'_, '_, '_> {
  /// Populates `defaults.field_default_owners` and `defaults.def_default_owners` when the program
  /// declares any output field default or definition-level default.
  pub(super) fn list_field_default_owners(&mut self) {
    if self.raw.has_field_defaults {
      for (&member, &tree) in &self.raw.defaults {
        if self.builder.member_kind(member) == Some(MemberKind::Field) {
          self.defaults.field_default_owners.insert(tree, member);
        }
      }
    }
    for (&def, &tree) in &self.raw.def_defaults {
      self.defaults.def_default_owners.insert(tree, def);
    }
  }

  /// Populates `TyRow::has_default` for every type the model holds once coercion, instantiations,
  /// derived checks, and implementation checks have completed. Carries the remaining coercion
  /// budget and propagates any resource-limit stop as a diagnostic instead of swallowing it.
  pub(super) fn populate_has_default(&mut self) {
    let mut index: u32 = 0;
    while index < self.builder.ty_count() {
      let ty = TyId::new(index);
      let library = matches!(
        self.builder.ty_shape(ty),
        Some(Shape::Named(def))
          if self.builder.def_origin(def) == Some(Origin::BuiltIn)
            && self.builder.ty_args(ty).is_empty()
      );
      let has = match self.node_has_default(DefaultNode::Ty(ty), false, library) {
        Ok(has) => has,
        Err(stop) => {
          let at = self.location_for_ty(ty);
          let message = self.stopped(stop, "determining whether this type has a default takes");
          self.limit(at, stop, message);
          false
        }
      };
      self.builder.set_ty_has_default(ty, has);
      index = index.saturating_add(1);
    }
  }

  /// Best diagnostic location for a `resource-limit` met while computing `Ty::has_default` for
  /// `ty`.
  fn location_for_ty(&self, ty: TyId) -> Location {
    let mut fallback: Option<Location> = None;
    for index in 0..self.builder.type_expr_count() {
      let Some(occurrence) = self.builder.occurrence(TypeExprId::new(index)) else {
        continue;
      };
      if occurrence.location.source() < self.supplied || occurrence.location.is_entire() {
        continue;
      }
      let Some(occ_ty) = occurrence.ty else {
        continue;
      };
      if occ_ty == ty {
        return occurrence.location;
      }
      if fallback.is_none() && self.same_nullable(occ_ty, ty) {
        fallback = Some(occurrence.location);
      }
    }
    if let Some(at) = fallback {
      return at;
    }
    if let Some(Shape::Named(def)) = self.builder.ty_shape(ty) {
      let at = self.builder.def_location(def);
      if at.source() >= self.supplied && !at.is_entire() {
        return at;
      }
    }
    Location::entire(self.supplied)
  }

  /// Checks every omitted field of `def` (under `ty`, with written fields `fields`) in a
  /// default-leaning written object literal at `at`, reporting `missing-default` for the first
  /// omitted field that has no default. Returns `false` if a resource limit stopped checking.
  pub(super) fn check_omitted_defaults_written(
    &mut self,
    def: DefId,
    ty: Option<TyId>,
    fields: Fields,
    at: Location,
    library: bool,
  ) -> bool {
    let Some(ty) = ty else {
      return true;
    };
    let is_input = self.builder.def_kind(def) == Some(DefKind::InputObject);
    let env = Some((ty, def));
    let mut distinct: Vec<MemberId> = Vec::new();
    self.distinct_fields_of(def, &mut distinct);
    let set_end = fields.start.saturating_add(fields.len);
    let mut set = fields.start;
    for field in distinct {
      while set < set_end
        && self
          .set_field_at(set)
          .is_some_and(|kept: MemberId| kept < field)
      {
        set = set.saturating_add(1);
      }
      if set < set_end && self.set_field_at(set) == Some(field) {
        continue;
      }
      if !library && !self.charge(1) {
        self.object_starved(at, Stop::Steps);
        return false;
      }
      if is_input && self.raw.defaults.contains_key(&field) {
        // An input field's own default is filled by GraphQL's rule and needs nothing in D8.
        continue;
      }
      let expected = match self.under(field, env, library) {
        Ok(expected) => expected,
        Err(stop) => {
          self.object_starved(at, stop);
          return false;
        }
      };
      let Some(field_ty) = expected.ty else {
        self.report_missing_default_at_literal(at, def, field, None);
        return true;
      };
      let child_node = if !is_input && let Some(&tree) = self.raw.defaults.get(&field) {
        let child_env = self.count_env(tree, env);
        DefaultNode::FieldDefault {
          field,
          tree,
          ty: field_ty,
          env: child_env,
        }
      } else {
        DefaultNode::Ty(field_ty)
      };
      match self.node_has_default(child_node, !library, library) {
        Ok(true) => {}
        Ok(false) => {
          self.report_missing_default_at_literal(at, def, field, Some(child_node));
          return true;
        }
        Err(stop) => {
          self.object_starved(at, stop);
          return false;
        }
      }
    }
    true
  }

  /// Checks every omitted field of `def` (under `ty`, with written fields `fields`) in a judged
  /// count of a default-leaning field default, returning the first [`MissingDefaultHit`] if any
  /// omitted field has no default.
  pub(super) fn check_omitted_defaults_counted(
    &mut self,
    def: DefId,
    ty: Option<TyId>,
    fields: Fields,
    charged: bool,
    root_default: Option<DefaultNode>,
  ) -> Result<Option<MissingDefaultHit>, Count> {
    let Some(ty) = ty else {
      return Ok(None);
    };
    let is_input = self.builder.def_kind(def) == Some(DefKind::InputObject);
    let env = Some((ty, def));
    let mut distinct: Vec<MemberId> = Vec::new();
    self.distinct_fields_of(def, &mut distinct);
    let set_end = fields.start.saturating_add(fields.len);
    let mut set = fields.start;
    for field in distinct {
      while set < set_end
        && self
          .set_field_at(set)
          .is_some_and(|kept: MemberId| kept < field)
      {
        set = set.saturating_add(1);
      }
      if set < set_end && self.set_field_at(set) == Some(field) {
        continue;
      }
      if charged && !self.charge(1) {
        return Err(Count::Past);
      }
      if is_input && self.raw.defaults.contains_key(&field) {
        continue;
      }
      let expected = self.under(field, env, !charged).map_err(unbuilt_count)?;
      let Some(field_ty) = expected.ty else {
        return Ok(Some(MissingDefaultHit {
          def,
          field: Some(field),
          missing_node: DefaultNode::Ty(ty),
          root_default,
        }));
      };
      let child_node = if !is_input && let Some(&tree) = self.raw.defaults.get(&field) {
        let child_env = self.count_env(tree, env);
        DefaultNode::FieldDefault {
          field,
          tree,
          ty: field_ty,
          env: child_env,
        }
      } else {
        DefaultNode::Ty(field_ty)
      };
      let has = self
        .node_has_default(child_node, charged, !charged)
        .map_err(unbuilt_count)?;
      if !has {
        return Ok(Some(MissingDefaultHit {
          def,
          field: Some(field),
          missing_node: child_node,
          root_default,
        }));
      }
    }
    Ok(None)
  }

  /// Reports `smear::graphqlx::missing-default` at an object literal `at`, labelled at the first
  /// omitted `field` of `def` that has no default.
  fn report_missing_default_at_literal(
    &mut self,
    at: Location,
    def: DefId,
    field: MemberId,
    missing_node: Option<DefaultNode>,
  ) {
    let field_name: &[u8] = match self.builder.member_name(field) {
      Some(sym) => self.builder.spelling(sym),
      None => b"",
    };
    let kind = DiagnosticKind::MissingDefault;
    let message = format!(
      "the omitted field `{}` of `{}` has no default",
      Excerpt(field_name),
      Excerpt(self.builder.def_name(def))
    );
    let help = match missing_node {
      Some(node) => self.missing_default_help(self.current_default, Some(field), def, node),
      None => {
        String::from("write the field in this literal, or give the field or its type a default")
      }
    };
    let mut report = Diagnostic::builder(kind.code(), at)
      .severity(kind.severity())
      .message(message)
      .primary_label(kind.title());
    if let Some(declared) = self.builder.member_location(field)
      && !declared.is_entire()
    {
      report = report.label(declared, "this field has no default");
    }
    self.reporter.report(report.help(help).build());
  }

  /// Formats the diagnostic help for a `missing-default` error at `missing_field` (or bare `= Impl`
  /// when `missing_field` is `None`) whose D8 node is `first_missing`: names the cycle chain
  /// link-by-link if `first_missing` reaches `root_default`, names a derived growing definition if
  /// one caused the failure, or gives the standard guidance.
  pub(super) fn missing_default_help(
    &mut self,
    root_default: Option<DefaultNode>,
    missing_field: Option<MemberId>,
    missing_def: DefId,
    first_missing: DefaultNode,
  ) -> String {
    let first_link = match missing_field {
      Some(field) => CycleLink::Field(field),
      None => CycleLink::Def(missing_def),
    };
    if let Some(target) = root_default {
      let root_link = match target {
        DefaultNode::FieldDefault { field, .. } => Some(CycleLink::Field(field)),
        DefaultNode::TypeDefault { def, .. } => Some(CycleLink::Def(def)),
        DefaultNode::Ty(_) => None,
      };
      if let Some(root_link) = root_link {
        if first_missing == target {
          let name = self.format_link(root_link);
          return format!(
            "this default needs itself: `{name}` -> `{name}`; write the field or give it a \
             non-cyclic default"
          );
        }
        if let Some(chain) =
          self.find_self_cycle_chain(root_link, first_link, first_missing, target)
        {
          return format!(
            "this default needs itself: {chain}; write the field or give one of them a non-cyclic \
             default"
          );
        }
      }
    }
    if let Some(growing) = self.find_derived_growing(first_missing) {
      return format!(
        "a derived instantiation of the growing definition `{}` has no default as far as analysis \
         knows; write that instantiation or write the field explicitly",
        Excerpt(self.builder.def_name(growing))
      );
    }
    if missing_field.is_some() {
      String::from("write the field in this literal, or give the field or its type a default")
    } else {
      String::from(
        "give the missing fields defaults, or write a typed object literal with explicit field \
         values",
      )
    }
  }

  /// Formats the diagnostic help for `missing-default` at a bare interface path `= Impl`.
  pub(super) fn missing_default_help_for_path(
    &mut self,
    root_default: Option<DefaultNode>,
    obj_def: DefId,
    first_missing: DefaultNode,
  ) -> String {
    self.missing_default_help(root_default, None, obj_def, first_missing)
  }

  /// Iterative least-fixed-point evaluator for [`DefaultNode`]. Returns `Ok(true)` iff all needs of
  /// `root` are met without encountering any cycle or base-false type; returns `Err(Stop)` without
  /// poisoning memoized states if a rebuild or step limit stops evaluation.
  pub(super) fn node_has_default(
    &mut self,
    root: DefaultNode,
    charged: bool,
    library: bool,
  ) -> Result<bool, Stop> {
    if let Some(fast) = self.fast_node_answer(root) {
      return Ok(fast);
    }
    let mut frames = core::mem::take(&mut self.defaults.frames);
    let mut children = core::mem::take(&mut self.defaults.children);
    frames.clear();
    children.clear();
    let result = self.eval_d8_stack(root, charged, library, &mut frames, &mut children);
    frames.clear();
    children.clear();
    self.defaults.frames = frames;
    self.defaults.children = children;
    result
  }

  /// Runs the iterative D8 DFS using caller-owned reusable `frames` and `children` buffers.
  fn eval_d8_stack(
    &mut self,
    root: DefaultNode,
    charged: bool,
    library: bool,
    frames: &mut Vec<D8Frame>,
    children: &mut Vec<DefaultNode>,
  ) -> Result<bool, Stop> {
    match self.open_d8_frame(root, charged, library, frames, children) {
      Ok(Some(ans)) => return Ok(ans),
      Ok(None) => {}
      Err(stop) => {
        self.abort_d8_frames(frames);
        return Err(stop);
      }
    }
    while let Some(frame) = frames.last().copied() {
      if children.len() <= frame.base {
        frames.pop();
        self.defaults.states.insert(frame.node, DefaultState::Yes);
        if frames.is_empty() {
          return Ok(true);
        }
        continue;
      }
      let Some(child) = children.pop() else {
        break;
      };
      if let Some(fast) = self.fast_node_answer(child) {
        if fast {
          continue;
        }
        self.fail_d8_frames(frames);
        return Ok(false);
      }
      if self.defaults.states.get(&child) == Some(&DefaultState::Visiting) {
        self.fail_d8_frames(frames);
        return Ok(false);
      }
      match self.open_d8_frame(child, charged, library, frames, children) {
        Ok(Some(true)) => continue,
        Ok(Some(false)) => {
          self.fail_d8_frames(frames);
          return Ok(false);
        }
        Ok(None) => {}
        Err(stop) => {
          self.abort_d8_frames(frames);
          return Err(stop);
        }
      }
    }
    Ok(true)
  }

  /// Opens one D8 frame for `node` if it is neither immediate nor already memoized. Returns
  /// `Ok(Some(ans))` if answered immediately, `Ok(None)` if pushed onto `frames`, or `Err(Stop)`
  /// if a limit stopped evaluation (without adding `node` to `frames` or leaving it `Visiting`).
  fn open_d8_frame(
    &mut self,
    node: DefaultNode,
    charged: bool,
    library: bool,
    frames: &mut Vec<D8Frame>,
    children: &mut Vec<DefaultNode>,
  ) -> Result<Option<bool>, Stop> {
    if let Some(fast) = self.fast_node_answer(node) {
      return Ok(Some(fast));
    }
    if self.defaults.states.get(&node) == Some(&DefaultState::Visiting) {
      return Ok(Some(false));
    }
    if charged && !self.charge(1) {
      return Err(Stop::Steps);
    }
    let base = children.len();
    match self.collect_node_children(node, charged, library, children) {
      Ok(true) => {
        if children.len() == base {
          self.defaults.states.insert(node, DefaultState::Yes);
          Ok(Some(true))
        } else {
          self.defaults.states.insert(node, DefaultState::Visiting);
          frames.push(D8Frame { node, base });
          Ok(None)
        }
      }
      Ok(false) => {
        children.truncate(base);
        self.defaults.states.insert(node, DefaultState::No);
        Ok(Some(false))
      }
      Err(stop) => {
        children.truncate(base);
        Err(stop)
      }
    }
  }

  /// Marks every open frame on `frames` as [`DefaultState::No`]. Because D8 is a pure conjunction
  /// graph, a `No` or `Visiting` child falsifies every ancestor on the active DFS stack.
  fn fail_d8_frames(&mut self, frames: &mut Vec<D8Frame>) {
    while let Some(frame) = frames.pop() {
      self.defaults.states.insert(frame.node, DefaultState::No);
    }
  }

  /// Cleans up `Visiting` states on `frames` after a resource-limit `Stop`, without memoizing
  /// either `Yes` or `No`.
  fn abort_d8_frames(&mut self, frames: &mut Vec<D8Frame>) {
    while let Some(frame) = frames.pop() {
      if self.defaults.states.get(&frame.node) == Some(&DefaultState::Visiting) {
        self.defaults.states.remove(&frame.node);
      }
    }
  }

  /// O(1) lookup for already-memoized or immediately-decidable [`DefaultNode`]s.
  fn fast_node_answer(&mut self, node: DefaultNode) -> Option<bool> {
    match self.defaults.states.get(&node).copied() {
      Some(DefaultState::Yes) => return Some(true),
      Some(DefaultState::No) => return Some(false),
      Some(DefaultState::Visiting) | None => {}
    }
    match node {
      DefaultNode::Ty(ty) => self.quick_ty_has_default(ty),
      DefaultNode::FieldDefault { .. } | DefaultNode::TypeDefault { .. } => None,
    }
  }

  /// O(1) D7 check for types whose defaultness is known without inspecting fields or written
  /// defaults. Returns `None` only for closed non-null non-OneOf objects and input objects that are
  /// not derived instantiations of a growing definition.
  fn quick_ty_has_default(&mut self, ty: TyId) -> Option<bool> {
    if !self.builder.ty_closed(ty) {
      return Some(false);
    }
    let shape = self.builder.ty_shape(ty)?;
    match shape {
      Shape::Unresolved | Shape::Param(_) => Some(false),
      Shape::List(_) => Some(true),
      Shape::Named(def) => {
        let kind = self.builder.def_kind(def)?;
        if matches!(
          kind,
          DefKind::Directive | DefKind::Constant | DefKind::Alias
        ) {
          return Some(false);
        }
        if !self.builder.ty_non_null(ty) {
          return Some(true);
        }
        if let Some(collection) = self.builder.def_collection(def) {
          if self.both.binary_search(&def).is_ok() {
            return Some(false);
          }
          return Some(matches!(
            (collection, self.builder.ty_args(ty)),
            (Collection::Set, &[_]) | (Collection::Map, &[_, _])
          ));
        }
        if self.primitive(def).is_some() {
          return Some(true);
        }
        if Some(def) == self.builtins.string || Some(def) == self.builtins.bytes {
          return Some(true);
        }
        if Some(def) == self.builtins.id
          || Some(def) == self.builtins.non_zero
          || Some(def) == self.builtins.type_ref
        {
          return Some(false);
        }
        match kind {
          DefKind::Enum | DefKind::Scalar => Some(self.raw.def_defaults.contains_key(&def)),
          DefKind::Interface | DefKind::Union => {
            if !self.raw.def_defaults.contains_key(&def) || self.is_derived_growing(ty, def) {
              Some(false)
            } else {
              None
            }
          }
          DefKind::InputObject if self.one_of.binary_search(&def).is_ok() => Some(false),
          DefKind::Object | DefKind::InputObject => {
            if self.is_derived_growing(ty, def) {
              return Some(false);
            }
            None
          }
          DefKind::Directive | DefKind::Constant | DefKind::Alias => Some(false),
        }
      }
    }
  }

  /// Whether `ty` (a closed non-null named type of `def`) is a derived instantiation of a growing
  /// generic definition, which D8 does not read and treats as having no default (§4.5).
  fn is_derived_growing(&mut self, ty: TyId, def: DefId) -> bool {
    if self.builder.type_param_count(def) == 0 || !self.builder.def_grows(def) {
      return false;
    }
    let nullable = self.nullable(ty, def);
    !self.written.contains(&nullable)
  }

  /// Collects the direct D8 child dependencies of `node` into `out` (in reverse order so popping
  /// checks fields in declaration order). Returns `Ok(false)` if an immediate failure (e.g., an
  /// unresolved field type) is met.
  fn collect_node_children(
    &mut self,
    node: DefaultNode,
    charged: bool,
    library: bool,
    out: &mut Vec<DefaultNode>,
  ) -> Result<bool, Stop> {
    let start = out.len();
    match node {
      DefaultNode::Ty(ty) => {
        let Some(Shape::Named(def)) = self.builder.ty_shape(ty) else {
          return Ok(false);
        };
        let kind = self.builder.def_kind(def);
        if matches!(kind, Some(DefKind::Interface | DefKind::Union)) {
          let Some(&tree) = self.raw.def_defaults.get(&def) else {
            return Ok(false);
          };
          out.push(DefaultNode::TypeDefault { def, tree, ty });
          return Ok(true);
        }
        let is_input = kind == Some(DefKind::InputObject);
        let env = Some((ty, def));
        let mut distinct: Vec<MemberId> = Vec::new();
        self.distinct_fields_of(def, &mut distinct);
        for field in distinct {
          if charged && !self.charge(1) {
            return Err(Stop::Steps);
          }
          if is_input && self.raw.defaults.contains_key(&field) {
            continue;
          }
          let expected = self.under(field, env, library)?;
          let Some(field_ty) = expected.ty else {
            return Ok(false);
          };
          let child = if !is_input && let Some(&tree) = self.raw.defaults.get(&field) {
            let child_env = self.count_env(tree, env);
            DefaultNode::FieldDefault {
              field,
              tree,
              ty: field_ty,
              env: child_env,
            }
          } else {
            DefaultNode::Ty(field_ty)
          };
          out.push(child);
        }
      }
      DefaultNode::FieldDefault { tree, ty, env, .. } => {
        let tree_env = env.and_then(|env_ty| {
          let owner = self.raw.trees.get(tree as usize).and_then(|t| t.owner)?;
          Some((env_ty, owner))
        });
        if !self.collect_default_tree_children(tree, ty, tree_env, charged, library, out)? {
          return Ok(false);
        }
      }
      DefaultNode::TypeDefault { def, tree, ty } => {
        let tree_env = Some((ty, def));
        if !self.collect_default_tree_children(tree, ty, tree_env, charged, library, out)? {
          return Ok(false);
        }
      }
    }
    // Reverse so stack popping processes children in declaration order.
    if let Some(added) = out.get_mut(start..) {
      added.reverse();
    }
    Ok(true)
  }

  /// Walks the AST of default `tree` against closed `ty` (under `tree_env` for open typed forms)
  /// to collect all direct D8 child dependencies into `out`.
  fn collect_default_tree_children(
    &mut self,
    tree: u32,
    ty: TyId,
    tree_env: Option<(TyId, DefId)>,
    charged: bool,
    library: bool,
    out: &mut Vec<DefaultNode>,
  ) -> Result<bool, Stop> {
    let Some(raw_tree) = self.raw.trees.get(tree as usize).copied() else {
      return Ok(true);
    };
    let mut ast_stack: Vec<(u32, TyId)> = vec![(raw_tree.root, ty)];
    let mut distinct: Vec<MemberId> = Vec::new();
    while let Some((raw_idx, cur_ty)) = ast_stack.pop() {
      if charged && !self.charge(1) {
        return Err(Stop::Steps);
      }
      let Some(raw) = self.raw.nodes.get(raw_idx as usize).copied() else {
        continue;
      };
      if matches!(
        raw.kind,
        RawKind::Refused
          | RawKind::Null
          | RawKind::Boolean(_)
          | RawKind::Char(_)
          | RawKind::Int(_)
          | RawKind::Float(_)
          | RawKind::String
          | RawKind::Bytes
          | RawKind::Id
          | RawKind::Unary(_)
          | RawKind::Binary(_)
      ) {
        continue;
      }
      if !self.builder.ty_closed(cur_ty) {
        continue;
      }
      match raw.kind {
        RawKind::Path(row) => {
          if matches!(
            self.lookup_constant(row, raw_tree),
            ConstantLookup::NotConstant
          ) {
            if let Some(Shape::List(elem)) = self.builder.ty_shape(cur_ty) {
              let ListLevels { element: under, .. } = self.list_levels(elem);
              if !self.is_list(under) {
                ast_stack.push((raw_idx, under));
              }
              continue;
            }
            if let Some(Shape::Named(def)) = self.builder.ty_shape(cur_ty) {
              match self.builder.def_kind(def) {
                Some(DefKind::Interface) => {
                  if let Resolved::Def(target_def) =
                    self.resolve_raw_path_silent(row, raw_tree, Wanted::Type)
                    && let Some(impl_ty) = self.resolve_def_silent_in_coerce(target_def, &[], false)
                    && let Some((_, _, non_null_impl)) = self.check_interface_impl(impl_ty, cur_ty)
                  {
                    out.push(DefaultNode::Ty(non_null_impl));
                  }
                }
                Some(DefKind::Union) => {
                  if let Some((_, target_nn)) = self
                    .resolve_union_for_d8_path(row, cur_ty, raw_tree, tree_env, charged, library)?
                  {
                    out.push(DefaultNode::Ty(target_nn));
                  }
                }
                _ => {}
              }
            }
          }
          continue;
        }
        RawKind::Typed(raw_type) => {
          let inner = raw_idx.saturating_add(1);
          if let Some(Shape::List(elem)) = self.builder.ty_shape(cur_ty) {
            let peeked = self.resolve_raw_type_silent(raw_type, raw_tree, tree_env, library)?;
            if peeked.is_some_and(|t| self.same_nullable(t, cur_ty)) {
              ast_stack.push((inner, cur_ty));
            } else {
              ast_stack.push((raw_idx, elem));
            }
            continue;
          }
          let Some(t_ty) = self.resolve_raw_type_silent(raw_type, raw_tree, tree_env, library)?
          else {
            continue;
          };
          if self.same_nullable(t_ty, cur_ty) {
            ast_stack.push((inner, cur_ty));
          } else if let Some(Shape::Named(def)) = self.builder.ty_shape(cur_ty) {
            match self.builder.def_kind(def) {
              Some(DefKind::Interface) => {
                if let Some((_, _, non_null_impl)) = self.check_interface_impl(t_ty, cur_ty) {
                  ast_stack.push((inner, non_null_impl));
                }
              }
              Some(DefKind::Union) => {
                if let Some(next_ty) =
                  self.resolve_union_for_d8_typed(t_ty, cur_ty, charged, library)?
                {
                  ast_stack.push((inner, next_ty));
                }
              }
              _ => {}
            }
          }
          continue;
        }
        RawKind::TypedObject(idx) => {
          let Some(RawTypedObject {
            ty: raw_type,
            fields: first,
          }) = self.raw.typed_objects.get(idx as usize).copied()
          else {
            continue;
          };
          if let Some(Shape::List(elem)) = self.builder.ty_shape(cur_ty) {
            let peeked = self.resolve_raw_type_silent(raw_type, raw_tree, tree_env, library)?;
            if !peeked.is_some_and(|t| self.same_nullable(t, cur_ty)) {
              ast_stack.push((raw_idx, elem));
              continue;
            }
          }
          let Some(t_ty) = self.resolve_raw_type_silent(raw_type, raw_tree, tree_env, library)?
          else {
            continue;
          };
          let target = if self.same_nullable(t_ty, cur_ty) {
            match self.builder.ty_shape(cur_ty) {
              Some(Shape::Named(def)) => match self.builder.def_kind(def) {
                Some(DefKind::Object | DefKind::InputObject) => Some((def, cur_ty)),
                Some(DefKind::Union) => {
                  self.resolve_union_for_d8_typed_object(raw_idx, t_ty, cur_ty, charged, library)?
                }
                _ => None,
              },
              _ => None,
            }
          } else if let Some(Shape::Named(def)) = self.builder.ty_shape(cur_ty) {
            match self.builder.def_kind(def) {
              Some(DefKind::Interface) => self
                .check_interface_impl(t_ty, cur_ty)
                .map(|(obj_def, _, non_null_impl)| (obj_def, non_null_impl)),
              Some(DefKind::Union) => {
                self.resolve_union_for_d8_typed_object(raw_idx, t_ty, cur_ty, charged, library)?
              }
              _ => None,
            }
          } else {
            None
          };
          if let Some((obj_def, obj_ty)) = target
            && !self.collect_d8_object(
              raw_idx,
              obj_def,
              obj_ty,
              first,
              charged,
              library,
              &mut ast_stack,
              &mut distinct,
              out,
            )?
          {
            return Ok(false);
          }
          continue;
        }
        _ => {}
      }
      match self.builder.ty_shape(cur_ty) {
        Some(Shape::List(elem)) => {
          if matches!(raw.kind, RawKind::List) {
            self.push_d8_raw_children(raw_idx, raw, elem, &mut ast_stack);
          } else {
            let ListLevels { element: under, .. } = self.list_levels(elem);
            if !self.is_list(under) {
              ast_stack.push((raw_idx, under));
            }
          }
        }
        Some(Shape::Named(named_def)) => {
          if let Some(collection) = self.builder.def_collection(named_def) {
            if self.both.binary_search(&named_def).is_ok() {
              continue;
            }
            match (collection, self.builder.ty_args(cur_ty), raw.kind) {
              (Collection::Set, &[elem], RawKind::Set) => {
                self.push_d8_raw_children(raw_idx, raw, elem, &mut ast_stack);
              }
              (Collection::Map, &[key_ty, val_ty], RawKind::Map) => {
                self.push_d8_raw_map_children(raw_idx, raw, key_ty, val_ty, &mut ast_stack);
              }
              _ => {}
            }
            continue;
          }
          let kind = self.builder.def_kind(named_def);
          if kind == Some(DefKind::Union) {
            if let Some(member_ty) = self
              .resolve_union_for_d8_bare(raw_idx, cur_ty, raw_tree, tree_env, charged, library)?
            {
              ast_stack.push((raw_idx, member_ty));
            }
            continue;
          }
          if matches!(kind, Some(DefKind::Object | DefKind::InputObject))
            && let RawKind::Object(first) = raw.kind
            && !self.collect_d8_object(
              raw_idx,
              named_def,
              cur_ty,
              first,
              charged,
              library,
              &mut ast_stack,
              &mut distinct,
              out,
            )?
          {
            return Ok(false);
          }
        }
        Some(Shape::Param(_) | Shape::Unresolved) | None => {}
      }
    }
    Ok(true)
  }

  /// Pushes written-field AST nodes onto `ast_stack` and omitted-field D8 dependencies onto `out`
  /// for an object or typed-object literal `raw_idx` of `named_def` (`obj_ty`).
  #[allow(
    clippy::too_many_arguments,
    reason = "D8 object helper carries node, def, type, fields start, budget flags, and reusable buffers"
  )]
  fn collect_d8_object(
    &mut self,
    raw_idx: u32,
    named_def: DefId,
    obj_ty: TyId,
    first: u32,
    charged: bool,
    library: bool,
    ast_stack: &mut Vec<(u32, TyId)>,
    distinct: &mut Vec<MemberId>,
    out: &mut Vec<DefaultNode>,
  ) -> Result<bool, Stop> {
    let Some(fields) = self.fields_of(raw_idx, named_def, first, charged) else {
      return Err(Stop::Steps);
    };
    let is_input = self.builder.def_kind(named_def) == Some(DefKind::InputObject);
    let one_of = is_input && self.one_of.binary_search(&named_def).is_ok();
    let env = Some((obj_ty, named_def));
    let set_end = fields.start.saturating_add(fields.len);
    for row in (fields.start..set_end).rev() {
      let Some(set) = self.set_fields.get(row as usize).copied() else {
        continue;
      };
      let expected = self.under(set.field, env, library)?;
      if let Some(ft) = expected.ty {
        ast_stack.push((set.node, ft));
      }
    }
    if !one_of {
      distinct.clear();
      self.distinct_fields_of(named_def, distinct);
      let mut set = fields.start;
      for &omitted in distinct.iter() {
        while set < set_end
          && self
            .set_field_at(set)
            .is_some_and(|kept: MemberId| kept < omitted)
        {
          set = set.saturating_add(1);
        }
        if set < set_end && self.set_field_at(set) == Some(omitted) {
          continue;
        }
        if charged && !self.charge(1) {
          return Err(Stop::Steps);
        }
        if is_input && self.raw.defaults.contains_key(&omitted) {
          continue;
        }
        let expected = self.under(omitted, env, library)?;
        let Some(omitted_ty) = expected.ty else {
          return Ok(false);
        };
        let child = if !is_input && let Some(&otree) = self.raw.defaults.get(&omitted) {
          let child_env = self.count_env(otree, env);
          DefaultNode::FieldDefault {
            field: omitted,
            tree: otree,
            ty: omitted_ty,
            env: child_env,
          }
        } else {
          DefaultNode::Ty(omitted_ty)
        };
        out.push(child);
      }
    }
    Ok(true)
  }

  /// Reads `member`'s type under `env` without charging steps or interning new types, reusing
  /// `self.rebuilds` already populated by D8 evaluation.
  fn under_cached(&mut self, member: MemberId, env: Option<(TyId, DefId)>) -> Option<TyId> {
    let unbuilt = self.written_expected(member);
    let (Some(written), Some((env_ty, owner))) = (unbuilt.ty, env) else {
      return unbuilt.ty;
    };
    if self.builder.ty_closed(written) || !self.is_named(env_ty, owner) {
      return Some(written);
    }
    let nullable = self.nullable(env_ty, owner);
    let key = super::RebuildKey {
      written,
      instantiation: nullable,
    };
    self
      .rebuilds
      .get(&key)
      .copied()
      .and_then(|res| res.ok())
      .flatten()
  }

  /// Collects the direct children of `node` together with the field or definition link that
  /// produced each edge, used only when formatting a `missing-default` diagnostic's help message.
  fn collect_labeled_children(
    &mut self,
    node: DefaultNode,
    out: &mut Vec<(CycleLink, DefaultNode)>,
  ) {
    match node {
      DefaultNode::Ty(ty) => {
        let Some(Shape::Named(def)) = self.builder.ty_shape(ty) else {
          return;
        };
        let kind = self.builder.def_kind(def);
        if matches!(kind, Some(DefKind::Interface | DefKind::Union)) {
          if let Some(&tree) = self.raw.def_defaults.get(&def) {
            out.push((
              CycleLink::Def(def),
              DefaultNode::TypeDefault { def, tree, ty },
            ));
          }
          return;
        }
        let is_input = kind == Some(DefKind::InputObject);
        let env = Some((ty, def));
        let mut distinct: Vec<MemberId> = Vec::new();
        self.distinct_fields_of(def, &mut distinct);
        for field in distinct {
          if is_input && self.raw.defaults.contains_key(&field) {
            continue;
          }
          let Some(field_ty) = self.under_cached(field, env) else {
            continue;
          };
          let child = if !is_input && let Some(&tree) = self.raw.defaults.get(&field) {
            let child_env = self.count_env(tree, env);
            DefaultNode::FieldDefault {
              field,
              tree,
              ty: field_ty,
              env: child_env,
            }
          } else {
            DefaultNode::Ty(field_ty)
          };
          out.push((CycleLink::Field(field), child));
        }
      }
      DefaultNode::FieldDefault { tree, ty, env, .. } => {
        let tree_env = env.and_then(|env_ty| {
          let owner = self.raw.trees.get(tree as usize).and_then(|t| t.owner)?;
          Some((env_ty, owner))
        });
        self.collect_labeled_tree_children(tree, ty, tree_env, out);
      }
      DefaultNode::TypeDefault { def, tree, ty } => {
        self.collect_labeled_tree_children(tree, ty, Some((ty, def)), out);
      }
    }
  }

  /// Diagnostic-only AST walk collecting labeled edges for a `FieldDefault` or `TypeDefault`.
  fn collect_labeled_tree_children(
    &mut self,
    tree: u32,
    ty: TyId,
    tree_env: Option<(TyId, DefId)>,
    out: &mut Vec<(CycleLink, DefaultNode)>,
  ) {
    let Some(raw_tree) = self.raw.trees.get(tree as usize).copied() else {
      return;
    };
    let mut ast_stack: Vec<(u32, TyId)> = vec![(raw_tree.root, ty)];
    let mut distinct: Vec<MemberId> = Vec::new();
    while let Some((raw_idx, cur_ty)) = ast_stack.pop() {
      let Some(raw) = self.raw.nodes.get(raw_idx as usize).copied() else {
        continue;
      };
      if matches!(
        raw.kind,
        RawKind::Refused
          | RawKind::Null
          | RawKind::Boolean(_)
          | RawKind::Char(_)
          | RawKind::Int(_)
          | RawKind::Float(_)
          | RawKind::String
          | RawKind::Bytes
          | RawKind::Id
          | RawKind::Unary(_)
          | RawKind::Binary(_)
      ) {
        continue;
      }
      if !self.builder.ty_closed(cur_ty) {
        continue;
      }
      match raw.kind {
        RawKind::Path(row) => {
          if matches!(
            self.lookup_constant(row, raw_tree),
            ConstantLookup::NotConstant
          ) {
            if let Some(Shape::List(elem)) = self.builder.ty_shape(cur_ty) {
              let ListLevels { element: under, .. } = self.list_levels(elem);
              if !self.is_list(under) {
                ast_stack.push((raw_idx, under));
              }
              continue;
            }
            if let Some(Shape::Named(def)) = self.builder.ty_shape(cur_ty) {
              match self.builder.def_kind(def) {
                Some(DefKind::Interface) => {
                  if let Resolved::Def(target_def) =
                    self.resolve_raw_path_silent(row, raw_tree, Wanted::Type)
                    && let Some(impl_ty) = self.resolve_def_silent_in_coerce(target_def, &[], false)
                    && let Some((obj_def, _, non_null_impl)) =
                      self.check_interface_impl(impl_ty, cur_ty)
                  {
                    out.push((CycleLink::Def(obj_def), DefaultNode::Ty(non_null_impl)));
                  }
                }
                Some(DefKind::Union) => {
                  if let Ok(Some((Some(target_def), target_nn))) =
                    self.resolve_union_for_d8_path(row, cur_ty, raw_tree, tree_env, false, true)
                  {
                    out.push((CycleLink::Def(target_def), DefaultNode::Ty(target_nn)));
                  }
                }
                _ => {}
              }
            }
          }
          continue;
        }
        RawKind::Typed(raw_type) => {
          let inner = raw_idx.saturating_add(1);
          let resolved = self
            .resolve_raw_type_silent(raw_type, raw_tree, tree_env, true)
            .ok()
            .flatten();
          if let Some(Shape::List(elem)) = self.builder.ty_shape(cur_ty) {
            if resolved.is_some_and(|t| self.same_nullable(t, cur_ty)) {
              ast_stack.push((inner, cur_ty));
            } else {
              ast_stack.push((raw_idx, elem));
            }
            continue;
          }
          let Some(t_ty) = resolved else {
            continue;
          };
          if self.same_nullable(t_ty, cur_ty) {
            ast_stack.push((inner, cur_ty));
          } else if let Some(Shape::Named(def)) = self.builder.ty_shape(cur_ty) {
            match self.builder.def_kind(def) {
              Some(DefKind::Interface) => {
                if let Some((_, _, non_null_impl)) = self.check_interface_impl(t_ty, cur_ty) {
                  ast_stack.push((inner, non_null_impl));
                }
              }
              Some(DefKind::Union) => {
                if let Ok(Some(next_ty)) =
                  self.resolve_union_for_d8_typed(t_ty, cur_ty, false, true)
                {
                  ast_stack.push((inner, next_ty));
                }
              }
              _ => {}
            }
          }
          continue;
        }
        RawKind::TypedObject(idx) => {
          let Some(RawTypedObject {
            ty: raw_type,
            fields: first,
          }) = self.raw.typed_objects.get(idx as usize).copied()
          else {
            continue;
          };
          let resolved = self
            .resolve_raw_type_silent(raw_type, raw_tree, tree_env, true)
            .ok()
            .flatten();
          if let Some(Shape::List(elem)) = self.builder.ty_shape(cur_ty)
            && !resolved.is_some_and(|t| self.same_nullable(t, cur_ty))
          {
            ast_stack.push((raw_idx, elem));
            continue;
          }
          let Some(t_ty) = resolved else {
            continue;
          };
          let target = if self.same_nullable(t_ty, cur_ty) {
            match self.builder.ty_shape(cur_ty) {
              Some(Shape::Named(def)) => match self.builder.def_kind(def) {
                Some(DefKind::Object | DefKind::InputObject) => Some((def, cur_ty)),
                Some(DefKind::Union) => self
                  .resolve_union_for_d8_typed_object(raw_idx, t_ty, cur_ty, false, true)
                  .ok()
                  .flatten(),
                _ => None,
              },
              _ => None,
            }
          } else if let Some(Shape::Named(def)) = self.builder.ty_shape(cur_ty) {
            match self.builder.def_kind(def) {
              Some(DefKind::Interface) => self
                .check_interface_impl(t_ty, cur_ty)
                .map(|(obj_def, _, non_null_impl)| (obj_def, non_null_impl)),
              Some(DefKind::Union) => self
                .resolve_union_for_d8_typed_object(raw_idx, t_ty, cur_ty, false, true)
                .ok()
                .flatten(),
              _ => None,
            }
          } else {
            None
          };
          if let Some((obj_def, obj_ty)) = target {
            self.collect_labeled_d8_object(
              raw_idx,
              obj_def,
              obj_ty,
              first,
              &mut ast_stack,
              &mut distinct,
              out,
            );
          }
          continue;
        }
        _ => {}
      }
      match self.builder.ty_shape(cur_ty) {
        Some(Shape::List(elem)) => {
          if matches!(raw.kind, RawKind::List) {
            self.push_d8_raw_children(raw_idx, raw, elem, &mut ast_stack);
          } else {
            let ListLevels { element: under, .. } = self.list_levels(elem);
            if !self.is_list(under) {
              ast_stack.push((raw_idx, under));
            }
          }
        }
        Some(Shape::Named(named_def)) => {
          if let Some(collection) = self.builder.def_collection(named_def) {
            if self.both.binary_search(&named_def).is_ok() {
              continue;
            }
            match (collection, self.builder.ty_args(cur_ty), raw.kind) {
              (Collection::Set, &[elem], RawKind::Set) => {
                self.push_d8_raw_children(raw_idx, raw, elem, &mut ast_stack);
              }
              (Collection::Map, &[key_ty, val_ty], RawKind::Map) => {
                self.push_d8_raw_map_children(raw_idx, raw, key_ty, val_ty, &mut ast_stack);
              }
              _ => {}
            }
            continue;
          }
          let kind = self.builder.def_kind(named_def);
          if kind == Some(DefKind::Union) {
            if let Ok(Some(member_ty)) =
              self.resolve_union_for_d8_bare(raw_idx, cur_ty, raw_tree, tree_env, false, true)
            {
              ast_stack.push((raw_idx, member_ty));
            }
            continue;
          }
          if matches!(kind, Some(DefKind::Object | DefKind::InputObject))
            && let RawKind::Object(first) = raw.kind
          {
            self.collect_labeled_d8_object(
              raw_idx,
              named_def,
              cur_ty,
              first,
              &mut ast_stack,
              &mut distinct,
              out,
            );
          }
        }
        Some(Shape::Param(_) | Shape::Unresolved) | None => {}
      }
    }
  }

  /// Diagnostic-only helper pushing written-field nodes and omitted-field labeled edges for an
  /// object or typed-object literal.
  #[allow(
    clippy::too_many_arguments,
    reason = "labeled object helper carries node, def, type, fields start, and reusable buffers"
  )]
  fn collect_labeled_d8_object(
    &mut self,
    raw_idx: u32,
    named_def: DefId,
    obj_ty: TyId,
    first: u32,
    ast_stack: &mut Vec<(u32, TyId)>,
    distinct: &mut Vec<MemberId>,
    out: &mut Vec<(CycleLink, DefaultNode)>,
  ) {
    let Some(fields) = self.fields_of(raw_idx, named_def, first, false) else {
      return;
    };
    let is_input = self.builder.def_kind(named_def) == Some(DefKind::InputObject);
    let one_of = is_input && self.one_of.binary_search(&named_def).is_ok();
    let env = Some((obj_ty, named_def));
    let set_end = fields.start.saturating_add(fields.len);
    for row in (fields.start..set_end).rev() {
      let Some(set) = self.set_fields.get(row as usize).copied() else {
        continue;
      };
      if let Some(ft) = self.under_cached(set.field, env) {
        ast_stack.push((set.node, ft));
      }
    }
    if !one_of {
      distinct.clear();
      self.distinct_fields_of(named_def, distinct);
      let mut set = fields.start;
      for &omitted in distinct.iter() {
        while set < set_end
          && self
            .set_field_at(set)
            .is_some_and(|kept: MemberId| kept < omitted)
        {
          set = set.saturating_add(1);
        }
        if set < set_end && self.set_field_at(set) == Some(omitted) {
          continue;
        }
        if is_input && self.raw.defaults.contains_key(&omitted) {
          continue;
        }
        let Some(omitted_ty) = self.under_cached(omitted, env) else {
          continue;
        };
        let child = if !is_input && let Some(&otree) = self.raw.defaults.get(&omitted) {
          let child_env = self.count_env(otree, env);
          DefaultNode::FieldDefault {
            field: omitted,
            tree: otree,
            ty: omitted_ty,
            env: child_env,
          }
        } else {
          DefaultNode::Ty(omitted_ty)
        };
        out.push((CycleLink::Field(omitted), child));
      }
    }
  }

  /// Diagnostic-only bounded BFS searching for a shortest path from `start` back to `target`,
  /// returning a formatted chain such as `` `A.b` -> `B.a` -> `A.b` `` when one exists.
  fn find_self_cycle_chain(
    &mut self,
    root_link: CycleLink,
    first_link: CycleLink,
    start: DefaultNode,
    target: DefaultNode,
  ) -> Option<String> {
    let mut visited: BTreeSet<DefaultNode> = BTreeSet::new();
    let mut parent: BTreeMap<DefaultNode, (DefaultNode, CycleLink)> = BTreeMap::new();
    let mut queue: VecDeque<DefaultNode> = VecDeque::new();
    visited.insert(start);
    queue.push_back(start);
    let mut edges: Vec<(CycleLink, DefaultNode)> = Vec::new();
    let mut found = false;
    while let Some(cur) = queue.pop_front() {
      if self.quick_ty_has_default_if_ty(cur).is_some() {
        continue;
      }
      edges.clear();
      self.collect_labeled_children(cur, &mut edges);
      for &(via_link, next) in &edges {
        if next == target {
          parent.insert(target, (cur, via_link));
          found = true;
          break;
        }
        if visited.len() < MAX_HELP_BFS_NODES && visited.insert(next) {
          parent.insert(next, (cur, via_link));
          queue.push_back(next);
        }
      }
      if found {
        break;
      }
    }
    if !found {
      return None;
    }
    let mut reversed: Vec<CycleLink> = Vec::new();
    let mut cursor = target;
    while cursor != start {
      let &(prev, via_link) = parent.get(&cursor)?;
      reversed.push(via_link);
      cursor = prev;
    }
    reversed.push(first_link);
    reversed.push(root_link);
    reversed.reverse();
    Some(self.format_link_chain(&reversed))
  }

  /// Diagnostic-only bounded BFS checking whether `start`'s failing dependencies reach a derived
  /// instantiation of a growing generic definition (§4.5).
  fn find_derived_growing(&mut self, start: DefaultNode) -> Option<DefId> {
    let mut visited: BTreeSet<DefaultNode> = BTreeSet::new();
    let mut queue: VecDeque<DefaultNode> = VecDeque::new();
    visited.insert(start);
    queue.push_back(start);
    let mut edges: Vec<(CycleLink, DefaultNode)> = Vec::new();
    while let Some(cur) = queue.pop_front() {
      if let DefaultNode::Ty(ty) = cur
        && self.builder.ty_closed(ty)
        && self.builder.ty_non_null(ty)
        && let Some(Shape::Named(def)) = self.builder.ty_shape(ty)
        && matches!(
          self.builder.def_kind(def),
          Some(DefKind::Object | DefKind::InputObject | DefKind::Interface | DefKind::Union)
        )
        && self.is_derived_growing(ty, def)
      {
        return Some(def);
      }
      if self.quick_ty_has_default_if_ty(cur).is_some() {
        continue;
      }
      edges.clear();
      self.collect_labeled_children(cur, &mut edges);
      for &(_, next) in &edges {
        if self.defaults.states.get(&next) == Some(&DefaultState::Yes) {
          continue;
        }
        if visited.len() < MAX_HELP_BFS_NODES && visited.insert(next) {
          queue.push_back(next);
        }
      }
    }
    None
  }

  /// Wrapper applying [`quick_ty_has_default`](Self::quick_ty_has_default) to `DefaultNode::Ty`.
  fn quick_ty_has_default_if_ty(&mut self, node: DefaultNode) -> Option<bool> {
    match node {
      DefaultNode::Ty(ty) => self.quick_ty_has_default(ty),
      DefaultNode::FieldDefault { .. } | DefaultNode::TypeDefault { .. } => None,
    }
  }

  /// Formats `link` as `Owner.field` or `Def`.
  fn format_link(&self, link: CycleLink) -> String {
    match link {
      CycleLink::Field(field) => {
        let owner = self
          .builder
          .member_owner(field)
          .map_or(&[][..], |def: DefId| self.builder.def_name(def));
        let name = self
          .builder
          .member_name(field)
          .map_or(&[][..], |sym: Sym| self.builder.spelling(sym));
        format!("{}.{}", Excerpt(owner), Excerpt(name))
      }
      CycleLink::Def(def) => format!("{}", Excerpt(self.builder.def_name(def))),
    }
  }

  /// Formats a chain of links as `` `A.b` -> `B.a` -> `A.b` ``, truncating long chains cleanly.
  fn format_link_chain(&self, links: &[CycleLink]) -> String {
    let mut out = String::new();
    let capped = links.len().min(MAX_CYCLE_LINKS);
    for (idx, &link) in links.iter().take(capped).enumerate() {
      if idx > 0 {
        out.push_str(" -> ");
      }
      out.push('`');
      out.push_str(&self.format_link(link));
      out.push('`');
    }
    if links.len() > MAX_CYCLE_LINKS {
      out.push_str(" -> ... -> `");
      if let Some(&last) = links.last() {
        out.push_str(&self.format_link(last));
      }
      out.push('`');
    }
    out
  }

  /// Pushes the direct children of a list or set `RawNode` in reverse order onto `stack`.
  fn push_d8_raw_children(
    &self,
    node: u32,
    raw: RawNode,
    elem_ty: TyId,
    stack: &mut Vec<(u32, TyId)>,
  ) {
    let start = stack.len();
    let mut child = node.saturating_add(1);
    while child < raw.after {
      stack.push((child, elem_ty));
      let next = self
        .raw
        .nodes
        .get(child as usize)
        .map_or(raw.after, |held: &RawNode| held.after);
      if next <= child {
        break;
      }
      child = next;
    }
    if let Some(added) = stack.get_mut(start..) {
      added.reverse();
    }
  }

  /// Pushes the key/value children of a map `RawNode` in reverse order onto `stack`.
  fn push_d8_raw_map_children(
    &self,
    node: u32,
    raw: RawNode,
    key_ty: TyId,
    val_ty: TyId,
    stack: &mut Vec<(u32, TyId)>,
  ) {
    let start = stack.len();
    let mut child = node.saturating_add(1);
    let mut idx: usize = 0;
    while child < raw.after {
      let ty = if idx.is_multiple_of(2) {
        key_ty
      } else {
        val_ty
      };
      stack.push((child, ty));
      idx += 1;
      let next = self
        .raw
        .nodes
        .get(child as usize)
        .map_or(raw.after, |held: &RawNode| held.after);
      if next <= child {
        break;
      }
      child = next;
    }
    if !idx.is_multiple_of(2) {
      let _ = stack.pop();
    }
    if let Some(added) = stack.get_mut(start..) {
      added.reverse();
    }
  }

  /// Appends each direct field of `def` (first of each name, in member order) into `out`.
  fn distinct_fields_of(&self, def: DefId, out: &mut Vec<MemberId>) {
    let members = self.builder.def_members(def);
    let kind = self.builder.def_kind(def);
    let indexed = kind == Some(DefKind::InputObject)
      || (kind == Some(DefKind::Object)
        && (self.raw.has_field_defaults || !self.raw.def_defaults.is_empty()));
    if indexed {
      for field in members {
        if let Some(name) = self.builder.member_name(field)
          && self.members.get(&(def, name)) == Some(&field)
        {
          out.push(field);
        }
      }
      return;
    }
    if members.len() <= 1 {
      for field in members {
        if self.builder.member_name(field).is_some() {
          out.push(field);
        }
      }
      return;
    }
    let mut seen: BTreeSet<Sym> = BTreeSet::new();
    for field in members {
      if let Some(name) = self.builder.member_name(field)
        && seen.insert(name)
      {
        out.push(field);
      }
    }
  }
}
