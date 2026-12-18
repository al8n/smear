//! Defaults (D6 to D8): the least-fixed-point `Ty::has_default()` query, default-leaning object
//! literal checks, `missing-default` reporting with cycle-chain and growing-definition help, and
//! Z4 Part 1's interim `unknown-item` refusal for union- and interface-typed field defaults.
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
  collect::unknown_item,
  diagnostic::{Diagnostic, Excerpt},
  id::{DefId, MemberId, Sym, TyId},
  model::{Collection, DefKind, MemberKind, Shape},
  raw::{RawKind, RawNode},
  types::Stop,
};

use super::{Coercion, Count, CountKey, Fields, ListLevels, unbuilt_count};

/// Maximum number of D8 nodes explored by the diagnostic-only BFS that formats self-cycle chains
/// and growing-definition explanations for `missing-default`.
const MAX_HELP_BFS_NODES: usize = 1024;

/// Maximum number of links printed in a `missing-default` self-cycle chain before truncating.
const MAX_CYCLE_LINKS: usize = 16;

/// One node in D8's conjunction dependency graph.
#[derive(Clone, Copy, PartialEq, Eq, PartialOrd, Ord, Hash)]
pub(super) enum DefaultNode {
  /// Whether the closed type `TyId` has a default (D7 + D8).
  Ty(TyId),
  /// Whether the written output field default `tree` (belonging to `field`), read against closed
  /// type `ty` in a default-leaning position, has all of its D8 needs satisfied.
  FieldDefault {
    field: MemberId,
    tree: u32,
    ty: TyId,
  },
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

/// Details of the first omitted field with no default met during a judged count of a default-leaning
/// field default, kept beside `Coercion::unfit` so instantiation reports emit `missing-default`.
#[derive(Clone, Copy)]
pub(super) struct MissingDefaultHit {
  /// The object or input object whose omitted field has no default.
  pub(super) def: DefId,
  /// The first omitted field (in member order) that has no default.
  pub(super) field: MemberId,
  /// The D8 node that failed for `field`.
  pub(super) missing_node: DefaultNode,
  /// The root `FieldDefault` being checked, for self-cycle chain formatting.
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
  /// First `missing-default` hit recorded for each failing judged count of a field default.
  pub(super) missing_defaults: BTreeMap<CountKey, MissingDefaultHit>,
  /// Judged counts of field defaults that hit an interim union- or interface-typed value.
  pub(super) interim_counts: BTreeSet<CountKey>,
}

impl Coercion<'_, '_, '_> {
  /// Populates `defaults.field_default_owners` when the program declares any output field default.
  pub(super) fn list_field_default_owners(&mut self) {
    if !self.raw.has_field_defaults {
      return;
    }
    for (&member, &tree) in &self.raw.defaults {
      if self.builder.member_kind(member) == Some(MemberKind::Field) {
        self.defaults.field_default_owners.insert(tree, member);
      }
    }
  }

  /// Reports `unknown-item` at `at` once per source (sharing the per-source deduplication set with
  /// collection and lowering).
  pub(super) fn unknown_interim(&mut self, at: Location) {
    if self.raw.reported_unknown.insert(at.source()) {
      unknown_item(self.reporter, at);
    }
  }

  /// Populates `TyRow::has_default` for every type the model holds once coercion, instantiations,
  /// derived checks, and implementation checks have completed.
  pub(super) fn populate_has_default(&mut self) {
    let mut index: u32 = 0;
    while index < self.builder.ty_count() {
      let ty = TyId::new(index);
      let has = self
        .node_has_default(DefaultNode::Ty(ty), false, false)
        .unwrap_or(false);
      self.builder.set_ty_has_default(ty, has);
      index = index.saturating_add(1);
    }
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
        DefaultNode::FieldDefault {
          field,
          tree,
          ty: field_ty,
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
          field,
          missing_node: DefaultNode::Ty(ty),
          root_default,
        }));
      };
      let child_node = if !is_input && let Some(&tree) = self.raw.defaults.get(&field) {
        DefaultNode::FieldDefault {
          field,
          tree,
          ty: field_ty,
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
          field,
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
      Some(node) => self.missing_default_help(self.current_default, field, node),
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

  /// Formats the diagnostic help for a `missing-default` error at `missing_field` whose D8 node is
  /// `first_missing`: names the cycle chain link-by-link if `first_missing` reaches
  /// `root_default`, names a derived growing definition if one caused the failure, or gives the
  /// standard guidance.
  pub(super) fn missing_default_help(
    &mut self,
    root_default: Option<DefaultNode>,
    missing_field: MemberId,
    first_missing: DefaultNode,
  ) -> String {
    if let Some(
      target @ DefaultNode::FieldDefault {
        field: root_field, ..
      },
    ) = root_default
    {
      if first_missing == target {
        let name = self.format_field(root_field);
        return format!(
          "this default needs itself: `{name}` -> `{name}`; write the field or give it a \
           non-cyclic default"
        );
      }
      if let Some(chain) =
        self.find_self_cycle_chain(root_field, missing_field, first_missing, target)
      {
        return format!(
          "this default needs itself: {chain}; write the field or give one of them a non-cyclic \
           default"
        );
      }
    }
    if let Some(growing) = self.find_derived_growing(first_missing) {
      return format!(
        "a derived instantiation of the growing definition `{}` has no default as far as analysis \
         knows; write that instantiation or write the field explicitly",
        Excerpt(self.builder.def_name(growing))
      );
    }
    String::from("write the field in this literal, or give the field or its type a default")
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
      DefaultNode::FieldDefault { .. } => None,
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
          DefKind::Enum | DefKind::Scalar | DefKind::Union | DefKind::Interface => Some(false),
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
        let is_input = self.builder.def_kind(def) == Some(DefKind::InputObject);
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
            DefaultNode::FieldDefault {
              field,
              tree,
              ty: field_ty,
            }
          } else {
            DefaultNode::Ty(field_ty)
          };
          out.push(child);
        }
      }
      DefaultNode::FieldDefault { tree, ty, .. } => {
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
          // Blocks and parentheses were already unwrapped during lowering into the inner node, so
          // a block with no operator reaches its held value directly (2M2). Operators, literals,
          // nulls, refused nodes, and Part 1 paths need nothing in D8.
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
              | RawKind::Path(_)
          ) {
            continue;
          }
          if !self.builder.ty_closed(cur_ty) {
            continue;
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
              if matches!(kind, Some(DefKind::Object | DefKind::InputObject))
                && let RawKind::Object(first) = raw.kind
              {
                let Some(fields) = self.fields_of(raw_idx, named_def, first, charged) else {
                  return Err(Stop::Steps);
                };
                let is_input = kind == Some(DefKind::InputObject);
                let one_of = is_input && self.one_of.binary_search(&named_def).is_ok();
                let env = Some((cur_ty, named_def));
                // Check what each written field needs.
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
                // Check what each omitted field needs (OneOf fills nothing).
                if !one_of {
                  distinct.clear();
                  self.distinct_fields_of(named_def, &mut distinct);
                  let mut set = fields.start;
                  for &omitted in &distinct {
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
                      DefaultNode::FieldDefault {
                        field: omitted,
                        tree: otree,
                        ty: omitted_ty,
                      }
                    } else {
                      DefaultNode::Ty(omitted_ty)
                    };
                    out.push(child);
                  }
                }
              }
            }
            Some(Shape::Param(_) | Shape::Unresolved) | None => {}
          }
        }
      }
    }
    // Reverse so stack popping processes children in declaration order.
    if let Some(added) = out.get_mut(start..) {
      added.reverse();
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

  /// Collects the direct children of `node` together with the field that produced each edge, used
  /// only when formatting a `missing-default` diagnostic's help message.
  fn collect_labeled_children(
    &mut self,
    node: DefaultNode,
    out: &mut Vec<(MemberId, DefaultNode)>,
  ) {
    match node {
      DefaultNode::Ty(ty) => {
        let Some(Shape::Named(def)) = self.builder.ty_shape(ty) else {
          return;
        };
        let is_input = self.builder.def_kind(def) == Some(DefKind::InputObject);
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
            DefaultNode::FieldDefault {
              field,
              tree,
              ty: field_ty,
            }
          } else {
            DefaultNode::Ty(field_ty)
          };
          out.push((field, child));
        }
      }
      DefaultNode::FieldDefault { tree, ty, .. } => {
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
              | RawKind::Path(_)
          ) {
            continue;
          }
          if !self.builder.ty_closed(cur_ty) {
            continue;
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
              if matches!(kind, Some(DefKind::Object | DefKind::InputObject))
                && let RawKind::Object(first) = raw.kind
              {
                let Some(fields) = self.fields_of(raw_idx, named_def, first, false) else {
                  continue;
                };
                let is_input = kind == Some(DefKind::InputObject);
                let one_of = is_input && self.one_of.binary_search(&named_def).is_ok();
                let env = Some((cur_ty, named_def));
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
                  self.distinct_fields_of(named_def, &mut distinct);
                  let mut set = fields.start;
                  for &omitted in &distinct {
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
                      DefaultNode::FieldDefault {
                        field: omitted,
                        tree: otree,
                        ty: omitted_ty,
                      }
                    } else {
                      DefaultNode::Ty(omitted_ty)
                    };
                    out.push((omitted, child));
                  }
                }
              }
            }
            Some(Shape::Param(_) | Shape::Unresolved) | None => {}
          }
        }
      }
    }
  }

  /// Diagnostic-only bounded BFS searching for a shortest path from `start` back to `target`,
  /// returning a formatted chain such as `` `A.b` -> `B.a` -> `A.b` `` when one exists.
  fn find_self_cycle_chain(
    &mut self,
    root_field: MemberId,
    first_field: MemberId,
    start: DefaultNode,
    target: DefaultNode,
  ) -> Option<String> {
    let mut visited: BTreeSet<DefaultNode> = BTreeSet::new();
    let mut parent: BTreeMap<DefaultNode, (DefaultNode, MemberId)> = BTreeMap::new();
    let mut queue: VecDeque<DefaultNode> = VecDeque::new();
    visited.insert(start);
    queue.push_back(start);
    let mut edges: Vec<(MemberId, DefaultNode)> = Vec::new();
    let mut found = false;
    while let Some(cur) = queue.pop_front() {
      if self.quick_ty_has_default_if_ty(cur).is_some() {
        continue;
      }
      edges.clear();
      self.collect_labeled_children(cur, &mut edges);
      for &(via_field, next) in &edges {
        if next == target {
          parent.insert(target, (cur, via_field));
          found = true;
          break;
        }
        if visited.len() < MAX_HELP_BFS_NODES && visited.insert(next) {
          parent.insert(next, (cur, via_field));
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
    let mut reversed: Vec<MemberId> = Vec::new();
    let mut cursor = target;
    while cursor != start {
      let &(prev, via_field) = parent.get(&cursor)?;
      reversed.push(via_field);
      cursor = prev;
    }
    reversed.push(first_field);
    reversed.push(root_field);
    reversed.reverse();
    Some(self.format_field_chain(&reversed))
  }

  /// Diagnostic-only bounded BFS checking whether `start`'s failing dependencies reach a derived
  /// instantiation of a growing generic definition (§4.5).
  fn find_derived_growing(&mut self, start: DefaultNode) -> Option<DefId> {
    let mut visited: BTreeSet<DefaultNode> = BTreeSet::new();
    let mut queue: VecDeque<DefaultNode> = VecDeque::new();
    visited.insert(start);
    queue.push_back(start);
    let mut edges: Vec<(MemberId, DefaultNode)> = Vec::new();
    while let Some(cur) = queue.pop_front() {
      if let DefaultNode::Ty(ty) = cur
        && self.builder.ty_closed(ty)
        && self.builder.ty_non_null(ty)
        && let Some(Shape::Named(def)) = self.builder.ty_shape(ty)
        && matches!(
          self.builder.def_kind(def),
          Some(DefKind::Object | DefKind::InputObject)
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
      DefaultNode::FieldDefault { .. } => None,
    }
  }

  /// Formats `field` as `Owner.field`.
  fn format_field(&self, field: MemberId) -> String {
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

  /// Formats a chain of fields as `` `A.b` -> `B.a` -> `A.b` ``, truncating long chains cleanly.
  fn format_field_chain(&self, fields: &[MemberId]) -> String {
    let mut out = String::new();
    let capped = fields.len().min(MAX_CYCLE_LINKS);
    for (idx, &field) in fields.iter().take(capped).enumerate() {
      if idx > 0 {
        out.push_str(" -> ");
      }
      out.push('`');
      out.push_str(&self.format_field(field));
      out.push('`');
    }
    if fields.len() > MAX_CYCLE_LINKS {
      out.push_str(" -> ... -> `");
      if let Some(&last) = fields.last() {
        out.push_str(&self.format_field(last));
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
      || (kind == Some(DefKind::Object) && self.raw.has_field_defaults);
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
