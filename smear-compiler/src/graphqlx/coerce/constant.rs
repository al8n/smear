//! Constant evaluation, cycle detection, and copy-by-value coercion (§4.4, §6.5, §6.6).
//!
//! Constants are evaluated in a pre-pass before the main value walk whenever the program declares
//! at least one constant (`!raw.constants.is_empty()`). When no constant exists, none of this
//! module runs and plain GraphQL pays zero overhead.
//!
//! # Cycle detection (gate S5)
//!
//! A directed graph over all constants (`0..n`, in ascending `DefId` order) and every omitted
//! input-object field default reachable from them (`n..total`) is built iteratively. Strongly
//! connected components are computed with [`crate::kernel::scc::components`]:
//! - An SCC containing at least one constant has its least node `< n`, which is the constant of
//!   least `DefId` in the cycle. If the SCC has more than one node or a self-edge, `constant-cycle`
//!   is reported once at that constant (labelled along a shortest simple cycle back to it), and
//!   every constant in the SCC is marked [`ConstState::Cyclic`].
//! - Pure-default SCCs (`leader >= n`) are left to coercion's `input-object-default-value-cycle`.
//!
//! # Evaluation and reuse (gate M4)
//!
//! Non-cyclic constants are evaluated silently in deterministic topological post-order into a flat
//! [`ConstVal`] arena. Leaf records (`IntRow`, `FloatRow`, `LiteralRow`, `Text`, `Bytes`) are
//! materialized once and reused both when the main walk writes the constant's own value and by
//! every copy of the constant, so copies add value rows bounded by `Limits::max_values` and zero
//! duplicate magnitudes.

use std::{
  borrow::Cow,
  boxed::Box,
  collections::{BTreeMap, BTreeSet, VecDeque},
  format,
  string::String,
  vec,
  vec::Vec,
};

use tokora::{SimpleSpan, diagnostic::Location};

use crate::graphqlx::{
  code::{DiagnosticKind, schema},
  diagnostic::{Diagnostic, Excerpt, Message},
  id::{DefId, MemberId, SourceId, Sym, TyId, ValueId, dense},
  model::{
    Bytes, Collection, ConstantUse, DefKind, Expr, IntPrimitive, ModelBuilder, ObjectEntry, Shape,
    Text,
  },
  raw::{
    FloatSpelling, FloatSuffixKind, IntSpelling, RawKind, RawNode, RawPath, RawTree, RawTypedObject,
  },
  resolve::{
    AmbiguousConstant, ConstantLookup, ParamName, Position, Request, Resolved, Root, Segment,
    Wanted,
  },
  types::Stop,
};

use super::{
  Base, Budget, Class, Coded, Coercion, Count, CountKey, DefaultedField, EnumAlias, FloatBase,
  Held, ID_RANGE, Ident, Identity, ListLevels, Making, MapTypes, Mode, Next, NullForbid,
  ObjectClass, Range, Refused, SchemaCode, SignedConversion, Why,
  number::{self, ExactFloat},
  range_help, unbuilt_count,
};

/// Maximum number of cycle labels attached to a single `constant-cycle` diagnostic.
const MAX_CYCLE_LABELS: usize = 16;

/// Constant evaluation state and flat value arena, allocated only when the program declares at
/// least one constant.
pub(super) struct Constants {
  /// Constant entries sorted by ascending `DefId`.
  pub(super) entries: Vec<ConstEntry>,
  /// Flat pool of evaluated constant values.
  pub(super) vals: Vec<ConstVal>,
  /// Child `ConstVal` indices for `List` and `Set`.
  items: Vec<u32>,
  /// `(key, value)` `ConstVal` indices for `Map`.
  pairs: Vec<(u32, u32)>,
  /// Object entries for `Object` constant values, in member order.
  fields: Vec<ConstField>,
  /// Cached float rows made when an integer or rounded float constant is used at `f32` or `f64`.
  float_rows: BTreeMap<(u32, bool), u32>,
  /// Cached byte strings made when a string constant is used at `bytes`.
  string_bytes: BTreeMap<u32, Bytes>,
  /// Path rows for which `ambiguous-glob` has already been reported.
  ambiguous_reported: BTreeSet<u32>,
}

/// One constant definition tracked by coercion.
pub(super) struct ConstEntry {
  def: DefId,
  tree: u32,
  ty: Option<TyId>,
  pub(super) state: ConstState,
}

/// Evaluation state of a constant definition.
#[derive(Clone, Copy)]
pub(super) enum ConstState {
  /// Not yet evaluated.
  Pending,
  /// Member of a cyclic constant SCC (`constant-cycle` already reported).
  Cyclic,
  /// Evaluated into `Constants::vals[val]`.
  Ready(u32),
}

/// One evaluated value node inside [`Constants::vals`].
#[derive(Clone, Copy)]
pub(super) struct ConstVal {
  /// Location inside the constant's definition (used as the location of non-root copied rows).
  at: Location,
  pub(super) kind: ConstValKind,
}

/// Payload of an evaluated [`ConstVal`].
#[derive(Clone, Copy)]
pub(super) enum ConstValKind {
  Unresolved,
  Null,
  Bool(bool),
  Char(char),
  Int {
    row: u32,
    negative: bool,
    bits: u64,
    power: bool,
  },
  Float {
    row: u32,
    value: f64,
    single: bool,
  },
  String(Text),
  Bytes(Bytes),
  Enum {
    def: DefId,
    member: MemberId,
  },
  Literal {
    def: DefId,
    row: u32,
  },
  List {
    start: u32,
    len: u32,
  },
  Set {
    start: u32,
    len: u32,
  },
  Map {
    start: u32,
    len: u32,
  },
  Object {
    def: DefId,
    start: u32,
    len: u32,
  },
}

/// One field entry of a [`ConstValKind::Object`].
#[derive(Clone, Copy)]
struct ConstField {
  field: MemberId,
  name: Option<Location>,
  val: u32,
}

/// Edge in the constant/default-fill dependency graph.
#[derive(Clone, Copy)]
struct GraphEdge {
  from: u32,
  to: u32,
  at: Location,
  kind: EdgeKind,
}

/// Why a graph edge exists, for `constant-cycle` labels.
#[derive(Clone, Copy)]
enum EdgeKind {
  /// A direct path reference to constant `DefId`.
  ConstRef(DefId),
  /// An input object literal omitting `field` and filling its default.
  DefaultFill(MemberId),
}

/// A `DefaultFill` node discovered during constant dependency graph construction.
#[derive(Clone, Copy)]
struct DefaultNode {
  key: CountKey,
  owner_const: usize,
  library: bool,
}

/// One pending task while iteratively evaluating a constant into [`Constants::vals`].
#[derive(Clone, Copy)]
enum EvalTask {
  /// Evaluate a raw AST node against `ty` inside `tree`, under `env` (for open typed forms) and
  /// `forbid_null` (for enclosing `@oneOf` or non-null type-alias ascriptions).
  Node {
    node: u32,
    ty: Option<TyId>,
    tree: RawTree,
    env: Option<(TyId, DefId)>,
    forbid_null: bool,
  },
  /// Close a lone-value list wrapper around the top value on the result stack.
  WrapList { at: Location },
  /// Close a `List` / `Set` / `Map` built from results since `from`.
  CloseItems {
    at: Location,
    held: Held,
    from: usize,
  },
  /// Close an `Object` built from results since `from` and entries since `entries`.
  CloseObject {
    at: Location,
    def: DefId,
    from: usize,
    entries: usize,
    valid: bool,
    one_of: bool,
  },
  /// Pop an active `(default_tree, ty)` fill guard after evaluating a default fill.
  LeaveFill(CountKey),
}

/// Planned copy of a constant value against a target type.
struct CopyPlan {
  /// Exact total number of `ValueId` rows this copy will emit (including lone-value list wrappers).
  total_rows: u32,
  /// Number of lone-value list wrapper rows around the constant's root row.
  list_wrappers: u32,
  /// Whether every scalar, structural match, required field, and set/map uniqueness check fits.
  fits: bool,
  /// Identity of the root value (when `list_wrappers == 0` and root is a fitting leaf).
  root_ident: Option<Ident>,
}

/// Error while copying a [`ConstVal`] into a target type.
#[derive(Clone, Copy)]
enum ConstMismatch {
  Null,
  Kind,
  Range(Range),
  Infinite,
  Single,
  Zero,
  InexactInt { int_row: u32, single: bool },
  InexactFloat { value: f64 },
  Collection(Option<Collection>),
  MissingField { def: DefId, field: MemberId },
  DuplicateHeld { held: Held },
}

/// One pending task while iteratively writing a constant copy into `ModelBuilder`.
#[derive(Clone, Copy)]
enum WriteTask {
  /// Write `val_idx` against `ty`, as root (with `Expr::Constant` and `path`) when `root` is true.
  Val { val_idx: u32, ty: TyId, root: bool },
  /// Close a `List` / `Set` / `Map` row from `from` onwards.
  CloseItems {
    value: ValueId,
    from: usize,
    held: Held,
    check_unique: bool,
  },
  /// Close an `Object` row from `from` and `entries` onwards.
  CloseObject {
    object: ValueId,
    from: usize,
    entries: usize,
  },
}

impl Constants {
  /// Looks up a constant entry index by its `DefId`.
  pub(super) fn index_of(&self, def: DefId) -> Option<usize> {
    self
      .entries
      .binary_search_by_key(&def, |entry: &ConstEntry| entry.def)
      .ok()
  }

  /// Appends a [`ConstVal`] and returns its index.
  fn push_val(&mut self, at: Location, kind: ConstValKind) -> u32 {
    let idx = dense(self.vals.len());
    self.vals.push(ConstVal { at, kind });
    idx
  }
}

impl Coercion<'_, '_, '_> {
  /// Tree index of `def` when `def` is a constant.
  pub(super) fn constant_tree(&self, def: DefId) -> Option<u32> {
    let constants = self.constants.as_ref()?;
    let idx = constants.index_of(def)?;
    Some(constants.entries[idx].tree)
  }

  /// Complete type of `def` when `def` is a constant.
  pub(super) fn constant_type(&self, def: DefId) -> Option<TyId> {
    let constants = self.constants.as_ref()?;
    let idx = constants.index_of(def)?;
    constants.entries[idx].ty
  }

  /// Whether `ty` is a closed type whose innermost non-list type can take a value (including
  /// output objects when `leans` is true).
  pub(super) fn takes_value(&self, ty: Option<TyId>, leans: bool) -> bool {
    let Some(mut ty) = ty else {
      return false;
    };
    let builder: &ModelBuilder = &*self.builder;
    if !builder.ty_closed(ty) {
      return false;
    }
    loop {
      match builder.ty_shape(ty) {
        Some(Shape::List(element)) => {
          if element == ty {
            return false;
          }
          ty = element;
        }
        Some(Shape::Named(def)) => return self.base(def, ty, leans).is_some(),
        Some(Shape::Param(_) | Shape::Unresolved) | None => return false,
      }
    }
  }

  /// Silently checks whether the path at `row` of `tree` names a constant in scope (C2).
  pub(super) fn lookup_constant(&self, row: u32, tree: RawTree) -> ConstantLookup {
    if self.constants.is_none() {
      return ConstantLookup::NotConstant;
    }
    let Some(path) = self.raw.paths.get(row as usize).copied() else {
      return ConstantLookup::NotConstant;
    };
    if path.written.is_none() {
      return ConstantLookup::NotConstant;
    }
    let builder: &ModelBuilder = &*self.builder;
    let segments: Vec<Segment<'_>> = self
      .raw
      .path_segments(path)
      .iter()
      .map(|&(sym, span): &(Sym, SimpleSpan)| Segment {
        name: builder.spelling(sym),
        at: Location::new(tree.source, span),
      })
      .collect();
    self
      .scopes
      .resolve_constant_silent(builder, tree.module, path.root, &segments, path.param)
  }

  /// Reports `ambiguous-glob` once for a path row that matched an ambiguous constant glob.
  pub(super) fn report_ambiguous_constant_once(&mut self, row: u32, ambig: AmbiguousConstant) {
    let already = match self.constants.as_mut() {
      Some(constants) => !constants.ambiguous_reported.insert(row),
      None => return,
    };
    if already {
      return;
    }
    let Some(path) = self.raw.paths.get(row as usize).copied() else {
      return;
    };
    let Some(&(sym, _)) = self.raw.path_segments(path).get(ambig.segment()) else {
      return;
    };
    let name = self.builder.spelling(sym);
    self
      .scopes
      .report_ambiguous_constant(self.reporter, name, ambig);
  }

  /// Resolves the whole path at `row` of `tree` in the type/constant namespace (`Wanted::TypeOrConstant`),
  /// sharing `path.failed` with other readings so failures report at most once.
  fn resolve_type_or_constant(&mut self, row: u32, path: RawPath, tree: RawTree) -> Resolved {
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
      wanted: Wanted::TypeOrConstant,
      position: Position::Other,
      params,
    };
    let mut failed = self
      .raw
      .paths
      .get(row as usize)
      .and_then(|kept: &RawPath| kept.failed);
    let resolved = self.scopes.resolve_reading(
      builder,
      self.reporter,
      &request,
      path.root,
      &segments,
      &mut failed,
    );
    if let Some(kept) = self.raw.paths.get_mut(row as usize) {
      kept.failed = failed;
    }
    resolved
  }

  /// For a non-constant qualified or rooted path where a non-enum / non-TypeRef / non-Kept type is
  /// expected (C2 item 2): checks whether the prefix names an enum (so the path is an enum value of
  /// the wrong kind); otherwise resolves the whole path in the type namespace so unresolved paths
  /// and unknown packages are reported once by the resolver.
  ///
  /// Returns `Some(Ok(None))` when the resolver reported an error (caller leaves row unresolved),
  /// or `None` when the path should be refused as `Why::Kind` / `Why::Collection`.
  pub(super) fn check_non_constant_qualified_path(
    &mut self,
    row: u32,
    tree: RawTree,
  ) -> Option<Result<Option<Ident>, Refused>> {
    let path = self.raw.paths.get(row as usize).copied()?;
    path.written?;
    let all = self.raw.path_segments(path);
    if matches!(path.root, Root::Relative) && all.len() == 1 {
      return None;
    }
    if all.len() >= 2 {
      let builder: &ModelBuilder = &*self.builder;
      let prefix_segments: Vec<Segment<'_>> = all[..all.len() - 1]
        .iter()
        .map(|&(sym, span): &(Sym, SimpleSpan)| Segment {
          name: builder.spelling(sym),
          at: Location::new(tree.source, span),
        })
        .collect();
      if let Some(prefix_def) = self.scopes.resolve_prefix_silent(
        builder,
        tree.module,
        path.root,
        &prefix_segments,
        path.param,
      ) {
        match builder.def_kind(prefix_def) {
          Some(DefKind::Enum) => return None,
          Some(DefKind::Alias) => {
            if let EnumAlias::Enum(target) = self.enum_alias(prefix_def, row, path, tree)
              && self.builder.def_kind(target) == Some(DefKind::Enum)
            {
              return None;
            }
          }
          _ => {}
        }
      }
    }
    match self.resolve_type_or_constant(row, path, tree) {
      Resolved::Unresolved => Some(Ok(None)),
      Resolved::Def(_) | Resolved::NonZero(_) | Resolved::Module(_) | Resolved::Param(_) => None,
    }
  }

  /// Checks whether a bare 1-segment relative path resolving to a constant collides with a value of
  /// the enum expected by `ty` (peeling lists for lone-value coercion, C2 item 3).
  pub(super) fn constant_enum_collision(
    &self,
    row: u32,
    ty: TyId,
  ) -> Option<(DefId, MemberId, Sym)> {
    let path = self.raw.paths.get(row as usize).copied()?;
    if !matches!(path.root, Root::Relative) {
      return None;
    }
    let segments = self.raw.path_segments(path);
    if segments.len() != 1 {
      return None;
    }
    let written_sym = segments[0].0;
    let builder: &ModelBuilder = &*self.builder;
    let mut inner = ty;
    loop {
      match builder.ty_shape(inner) {
        Some(Shape::List(element)) => {
          if element == inner {
            return None;
          }
          inner = element;
        }
        Some(Shape::Named(def)) => {
          if builder.def_kind(def) != Some(DefKind::Enum) {
            return None;
          }
          let &member = self.members.get(&(def, written_sym))?;
          return Some((def, member, written_sym));
        }
        _ => return None,
      }
    }
  }

  /// Pre-pass: builds the constant dependency graph (including omitted input-object field defaults),
  /// reports `constant-cycle` once per cyclic constant SCC, and evaluates non-cyclic constants in
  /// topological order into `self.constants`.
  pub(super) fn prepare_constants(&mut self) {
    let mut pairs: Vec<(DefId, u32)> = self.raw.constants.clone();
    pairs.sort_by_key(|&(def, _): &(DefId, u32)| def);
    let n = pairs.len();
    let mut entries: Vec<ConstEntry> = Vec::with_capacity(n);
    for (def, tree) in pairs {
      let ty = self
        .builder
        .def_constant_ty(def)
        .and_then(|id| self.builder.occurrence(id))
        .and_then(|occ| occ.ty);
      entries.push(ConstEntry {
        def,
        tree,
        ty,
        state: ConstState::Pending,
      });
    }
    self.constants = Some(Box::new(Constants {
      entries,
      vals: Vec::new(),
      items: Vec::new(),
      pairs: Vec::new(),
      fields: Vec::new(),
      float_rows: BTreeMap::new(),
      string_bytes: BTreeMap::new(),
      ambiguous_reported: BTreeSet::new(),
    }));

    // Phase A: build dependency graph over constants `0..n` and discovered `DefaultFill` nodes `n..`.
    let mut edges: Vec<GraphEdge> = Vec::new();
    let mut default_nodes: Vec<DefaultNode> = Vec::new();
    let mut default_ids: BTreeMap<CountKey, u32> = BTreeMap::new();
    let mut scan_stack: Vec<(u32, Option<TyId>, RawTree)> = Vec::new();
    let mut aborted: Vec<bool> = vec![false; n];
    let mut seen_targets: BTreeSet<u32> = BTreeSet::new();

    let mut next_node: usize = 0;
    loop {
      let total = n.saturating_add(default_nodes.len());
      if next_node >= total {
        break;
      }
      let from = dense(next_node);
      let is_default = next_node >= n;
      let (tree_id, root_ty, root_env, owner_const, inherited_library) = if !is_default {
        let constants = self.constants.as_ref().expect("constants initialized");
        let entry = &constants.entries[next_node];
        (entry.tree, entry.ty, None, next_node, None)
      } else {
        let node = default_nodes[next_node - n];
        let env = node.key.env.and_then(|env_ty| {
          let owner = self
            .raw
            .trees
            .get(node.key.tree as usize)
            .and_then(|t| t.owner)?;
          Some((env_ty, owner))
        });
        (
          node.key.tree,
          node.key.ty,
          env,
          node.owner_const,
          Some(node.library),
        )
      };
      next_node = next_node.saturating_add(1);

      if aborted[owner_const] {
        continue;
      }
      let Some(tree) = self.raw.trees.get(tree_id as usize).copied() else {
        continue;
      };
      let library = inherited_library.unwrap_or(tree.source < self.supplied);
      let charged = !library;
      let owner_at = self.const_owner_location(owner_const);

      seen_targets.clear();
      scan_stack.clear();
      scan_stack.push((tree.root, root_ty, tree));
      while let Some((node, ty, tree)) = scan_stack.pop() {
        if is_default && charged && !self.charge(1) {
          let message = self.stopped(Stop::Steps, "this constant's value takes");
          self.limit(owner_at, Stop::Steps, message);
          aborted[owner_const] = true;
          break;
        }
        let Some(raw) = self.raw.nodes.get(node as usize).copied() else {
          continue;
        };
        match raw.kind {
          RawKind::Refused => continue,
          RawKind::Typed(raw_type) => {
            if let Some(closed_ty) = ty.filter(|&t| self.builder.ty_closed(t))
              && let Some(Shape::List(elem)) = self.builder.ty_shape(closed_ty)
            {
              let peeked = match self.resolve_raw_type_silent(raw_type, tree, root_env, library) {
                Ok(r) => r,
                Err(stop) => {
                  let message = self.stopped(stop, "this constant's value takes");
                  self.limit(owner_at, stop, message);
                  aborted[owner_const] = true;
                  break;
                }
              };
              if !peeked.is_some_and(|t| self.same_nullable(t, closed_ty)) {
                scan_stack.push((node, Some(elem), tree));
                continue;
              }
            }
            scan_stack.push((node.saturating_add(1), ty, tree));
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
            let closed_ty = ty.filter(|&t| self.builder.ty_closed(t));
            let Some(closed_ty) = closed_ty else {
              self.push_raw_children(node, raw, None, tree, &mut scan_stack);
              continue;
            };
            let peeked = match self.resolve_raw_type_silent(raw_type, tree, root_env, library) {
              Ok(r) => r,
              Err(stop) => {
                let message = self.stopped(stop, "this constant's value takes");
                self.limit(owner_at, stop, message);
                aborted[owner_const] = true;
                break;
              }
            };
            if let Some(Shape::List(elem)) = self.builder.ty_shape(closed_ty)
              && !peeked.is_some_and(|t| self.same_nullable(t, closed_ty))
            {
              scan_stack.push((node, Some(elem), tree));
              continue;
            }
            if peeked.is_some_and(|t| self.same_nullable(t, closed_ty))
              && let Some(Shape::Named(def)) = self.builder.ty_shape(closed_ty)
              && let Some(Base::Object(obj_def)) = self.base(def, closed_ty, false)
            {
              let Some(fields) = self.fields_of(node, obj_def, first, charged) else {
                let message = self.stopped(Stop::Steps, "this constant's value takes");
                self.limit(owner_at, Stop::Steps, message);
                aborted[owner_const] = true;
                break;
              };
              let env = Some((closed_ty, obj_def));
              let mut merge = self.merge(obj_def, fields);
              let mut stopped: Option<Stop> = None;
              while let Some(next) = self.next(&mut merge) {
                match next {
                  Next::Set(set) => match self.under(set.field, env, library) {
                    Ok(expected) => scan_stack.push((set.node, expected.ty, tree)),
                    Err(stop) => {
                      stopped = Some(stop);
                      break;
                    }
                  },
                  Next::Default(DefaultedField {
                    field,
                    tree: default_tree,
                  }) => {
                    if charged && !self.charge(1) {
                      stopped = Some(Stop::Steps);
                      break;
                    }
                    if self.refused_tree(default_tree) {
                      continue;
                    }
                    let expected = match self.under(field, env, library) {
                      Ok(expected) => expected,
                      Err(stop) => {
                        stopped = Some(stop);
                        break;
                      }
                    };
                    let key = CountKey {
                      tree: default_tree,
                      ty: expected.ty,
                      env: self.count_env(default_tree, env),
                    };
                    let to = match default_ids.get(&key).copied() {
                      Some(existing) => existing,
                      None => {
                        let id = dense(n.saturating_add(default_nodes.len()));
                        default_ids.insert(key, id);
                        default_nodes.push(DefaultNode {
                          key,
                          owner_const,
                          library,
                        });
                        id
                      }
                    };
                    if seen_targets.insert(to) {
                      edges.push(GraphEdge {
                        from,
                        to,
                        at: Location::new(tree.source, raw.span),
                        kind: EdgeKind::DefaultFill(field),
                      });
                    }
                  }
                }
              }
              if let Some(stop) = stopped {
                let message = self.stopped(stop, "this constant's value takes");
                self.limit(owner_at, stop, message);
                aborted[owner_const] = true;
                break;
              }
            }
            continue;
          }
          RawKind::Unary(_) | RawKind::Binary(_) => {
            self.push_raw_children(node, raw, None, tree, &mut scan_stack);
            continue;
          }
          RawKind::Path(row) => {
            if let ConstantLookup::Found(target_def) = self.lookup_constant(row, tree)
              && let Some(target_idx) = self.constants.as_ref().and_then(|c| c.index_of(target_def))
            {
              let to = dense(target_idx);
              if seen_targets.insert(to) {
                edges.push(GraphEdge {
                  from,
                  to,
                  at: Location::new(tree.source, raw.span),
                  kind: EdgeKind::ConstRef(target_def),
                });
              }
            }
            continue;
          }
          _ => {}
        }
        // Check if `ty` is closed and value-taking.
        let closed_ty = ty.filter(|&t| self.builder.ty_closed(t));
        match closed_ty {
          None => {
            // Walk children of compound literals even when type is unresolved/open so constant
            // references inside them are still seen by cycle detection.
            if matches!(
              raw.kind,
              RawKind::List | RawKind::Set | RawKind::Map | RawKind::Object(_)
            ) {
              self.push_raw_children(node, raw, None, tree, &mut scan_stack);
            }
          }
          Some(ty) => match self.classify(raw.kind, Some(ty), false) {
            Class::Lone(element) => {
              let ListLevels { element: under, .. } = self.list_levels(element);
              if !self.is_list(under) {
                scan_stack.push((node, Some(under), tree));
              }
            }
            Class::List(element) | Class::Set(element) => {
              self.push_raw_children(node, raw, Some(element), tree, &mut scan_stack);
            }
            Class::Map(types) => {
              self.push_raw_map_children(node, raw, types, tree, &mut scan_stack);
            }
            Class::Object(ObjectClass { def, first }) => {
              let Some(fields) = self.fields_of(node, def, first, charged) else {
                let message = self.stopped(Stop::Steps, "this constant's value takes");
                self.limit(owner_at, Stop::Steps, message);
                aborted[owner_const] = true;
                break;
              };
              let env = Some((ty, def));
              let mut merge = self.merge(def, fields);
              let mut stopped: Option<Stop> = None;
              while let Some(next) = self.next(&mut merge) {
                match next {
                  Next::Set(set) => match self.under(set.field, env, library) {
                    Ok(expected) => scan_stack.push((set.node, expected.ty, tree)),
                    Err(stop) => {
                      stopped = Some(stop);
                      break;
                    }
                  },
                  Next::Default(DefaultedField {
                    field,
                    tree: default_tree,
                  }) => {
                    if charged && !self.charge(1) {
                      stopped = Some(Stop::Steps);
                      break;
                    }
                    if self.refused_tree(default_tree) {
                      continue;
                    }
                    let expected = match self.under(field, env, library) {
                      Ok(expected) => expected,
                      Err(stop) => {
                        stopped = Some(stop);
                        break;
                      }
                    };
                    let key = CountKey {
                      tree: default_tree,
                      ty: expected.ty,
                      env: self.count_env(default_tree, env),
                    };
                    let to = match default_ids.get(&key).copied() {
                      Some(existing) => existing,
                      None => {
                        let id = dense(n.saturating_add(default_nodes.len()));
                        default_ids.insert(key, id);
                        default_nodes.push(DefaultNode {
                          key,
                          owner_const,
                          library,
                        });
                        id
                      }
                    };
                    if seen_targets.insert(to) {
                      edges.push(GraphEdge {
                        from,
                        to,
                        at: Location::new(tree.source, raw.span),
                        kind: EdgeKind::DefaultFill(field),
                      });
                    }
                  }
                }
              }
              if let Some(stop) = stopped {
                let message = self.stopped(stop, "this constant's value takes");
                self.limit(owner_at, stop, message);
                aborted[owner_const] = true;
                break;
              }
            }
            Class::Leaf(Base::Bytes) if matches!(raw.kind, RawKind::List) => {
              // Elements of a `bytes` list may reference integer constants.
              self.push_raw_children(node, raw, None, tree, &mut scan_stack);
            }
            Class::Leaf(Base::Kept) => {
              // Custom scalar non-path literals are kept verbatim and do not evaluate inner paths.
            }
            Class::NoValue
            | Class::Null
            | Class::NotNull
            | Class::Leaf(_)
            | Class::Refused
            | Class::Interim => {}
          },
        }
      }
    }

    let total = n.saturating_add(default_nodes.len());
    // Compress edges by `from` for O(1) adjacency lookup.
    edges.sort_by_key(|e: &GraphEdge| (e.from, e.to));
    let mut offsets: Vec<usize> = vec![0; total.saturating_add(1)];
    for e in &edges {
      offsets[(e.from as usize).saturating_add(1)] += 1;
    }
    for i in 0..total {
      offsets[i + 1] += offsets[i];
    }

    let least = crate::kernel::scc::components(total, |node: usize, out: &mut Vec<u32>| {
      for e in &edges[offsets[node]..offsets[node + 1]] {
        out.push(e.to);
      }
    });

    let mut scc_size: Vec<u32> = vec![0; total];
    for &leader in &least {
      scc_size[leader as usize] = scc_size[leader as usize].saturating_add(1);
    }
    let mut self_edge: Vec<bool> = vec![false; total];
    for e in &edges {
      if e.from == e.to {
        self_edge[e.from as usize] = true;
      }
    }

    // Mark cyclic constant SCCs and report `constant-cycle` once per SCC at its least constant.
    let mut cyclic_node: Vec<bool> = vec![false; total];
    for leader in 0..n {
      if least[leader] as usize != leader {
        continue;
      }
      if scc_size[leader] <= 1 && !self_edge[leader] {
        continue;
      }
      for node in 0..total {
        if least[node] as usize == leader {
          cyclic_node[node] = true;
          if node < n
            && let Some(constants) = self.constants.as_mut()
          {
            constants.entries[node].state = ConstState::Cyclic;
          }
        }
      }
      self.report_constant_cycle(dense(leader), &least, &edges, &offsets);
    }

    // Phase B: deterministic iterative post-order topological sort over all non-cyclic nodes.
    // Visiting `0..n` in ascending `DefId` order ensures every constant dependency (direct or
    // through `DefaultFill`s) is evaluated before its dependents.
    let mut visited: Vec<u8> = vec![0; total]; // 0 = unvisited, 1 = on stack, 2 = done
    let mut dfs: Vec<(usize, usize)> = Vec::new();
    let mut eval_order: Vec<usize> = Vec::with_capacity(n);
    for start in 0..n {
      if cyclic_node[start] || visited[start] != 0 {
        continue;
      }
      visited[start] = 1;
      dfs.push((start, offsets[start]));
      while let Some((node, cursor)) = dfs.last_mut() {
        let node = *node;
        let end = offsets[node + 1];
        if *cursor < end {
          let to = edges[*cursor].to as usize;
          *cursor += 1;
          if !cyclic_node[to] && visited[to] == 0 {
            visited[to] = 1;
            dfs.push((to, offsets[to]));
          }
        } else {
          visited[node] = 2;
          dfs.pop();
          if node < n {
            eval_order.push(node);
          }
        }
      }
    }

    // Evaluate each non-cyclic constant silently into the `ConstVal` arena.
    for idx in eval_order {
      if aborted[idx] {
        let at = self.const_owner_location(idx);
        let val = self
          .constants
          .as_mut()
          .expect("constants")
          .push_val(at, ConstValKind::Unresolved);
        self.constants.as_mut().expect("constants").entries[idx].state = ConstState::Ready(val);
        continue;
      }
      self.eval_constant(idx);
    }
  }

  /// Diagnostic location of constant entry `idx` (root value span, falling back to definition).
  fn const_owner_location(&self, idx: usize) -> Location {
    let Some(constants) = self.constants.as_ref() else {
      return Location::entire(self.supplied);
    };
    let Some(entry) = constants.entries.get(idx) else {
      return Location::entire(self.supplied);
    };
    if let Some(tree) = self.raw.trees.get(entry.tree as usize)
      && let Some(raw) = self.raw.nodes.get(tree.root as usize)
    {
      return Location::new(tree.source, raw.span);
    }
    let at = self.builder.def_location(entry.def);
    if !at.is_entire() {
      at
    } else {
      Location::entire(self.supplied)
    }
  }

  /// Pushes all immediate children of a raw compound node onto `scan_stack`.
  fn push_raw_children(
    &self,
    node: u32,
    raw: RawNode,
    child_ty: Option<TyId>,
    tree: RawTree,
    scan_stack: &mut Vec<(u32, Option<TyId>, RawTree)>,
  ) {
    let mut child = node.saturating_add(1);
    while child < raw.after {
      scan_stack.push((child, child_ty, tree));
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

  /// Pushes key/value children of a raw map node onto `scan_stack`.
  fn push_raw_map_children(
    &self,
    node: u32,
    raw: RawNode,
    types: MapTypes,
    tree: RawTree,
    scan_stack: &mut Vec<(u32, Option<TyId>, RawTree)>,
  ) {
    let mut child = node.saturating_add(1);
    let mut index = 0usize;
    while child < raw.after {
      let ty = if index.is_multiple_of(2) {
        Some(types.key)
      } else {
        Some(types.value)
      };
      scan_stack.push((child, ty, tree));
      let next = self
        .raw
        .nodes
        .get(child as usize)
        .map_or(raw.after, |n: &RawNode| n.after);
      if next <= child {
        break;
      }
      child = next;
      index = index.saturating_add(1);
    }
  }

  /// Reports `constant-cycle` once at the least constant `leader` of a cyclic SCC, labelled along
  /// a shortest simple cycle from `leader` back to `leader`.
  fn report_constant_cycle(
    &mut self,
    leader: u32,
    least: &[u32],
    edges: &[GraphEdge],
    offsets: &[usize],
  ) {
    let Some(def) = self
      .constants
      .as_ref()
      .and_then(|c| c.entries.get(leader as usize))
      .map(|e| e.def)
    else {
      return;
    };
    let at = self.builder.def_location(def);
    let name = Excerpt(self.builder.def_name(def));

    // Iterative BFS within the SCC to find a shortest simple cycle `leader -> ... -> leader`.
    let total = least.len();
    let mut parent: Vec<Option<(u32, usize)>> = vec![None; total];
    let mut queue: VecDeque<u32> = VecDeque::new();
    let mut closing_edge: Option<(u32, usize)> = None;

    let start = offsets[leader as usize];
    let end = offsets[leader as usize + 1];
    for (offset, &e) in edges[start..end].iter().enumerate() {
      let edge_idx = start + offset;
      if least[e.to as usize] != leader {
        continue;
      }
      if e.to == leader {
        closing_edge = Some((leader, edge_idx));
        break;
      }
      if parent[e.to as usize].is_none() {
        parent[e.to as usize] = Some((leader, edge_idx));
        queue.push_back(e.to);
      }
    }

    while closing_edge.is_none() {
      let Some(cur) = queue.pop_front() else {
        break;
      };
      let start = offsets[cur as usize];
      let end = offsets[cur as usize + 1];
      for (offset, &e) in edges[start..end].iter().enumerate() {
        let edge_idx = start + offset;
        if least[e.to as usize] != leader {
          continue;
        }
        if e.to == leader {
          closing_edge = Some((cur, edge_idx));
          break;
        }
        if parent[e.to as usize].is_none() {
          parent[e.to as usize] = Some((cur, edge_idx));
          queue.push_back(e.to);
        }
      }
    }

    let mut cycle_edges: Vec<usize> = Vec::new();
    if let Some((mut cur, last_edge)) = closing_edge {
      cycle_edges.push(last_edge);
      while cur != leader {
        let Some((prev, edge_idx)) = parent[cur as usize] else {
          break;
        };
        cycle_edges.push(edge_idx);
        cur = prev;
      }
      cycle_edges.reverse();
    }

    let kind = DiagnosticKind::ConstantCycle;
    let mut report = Diagnostic::builder(kind.code(), at)
      .severity(kind.severity())
      .message(format!(
        "the constant `{name}` depends on its own value in a cycle"
      ))
      .primary_label(kind.title());

    for &edge_idx in cycle_edges.iter().take(MAX_CYCLE_LABELS) {
      let e = edges[edge_idx];
      if e.at.is_entire() {
        continue;
      }
      let label = match e.kind {
        EdgeKind::ConstRef(target) => format!(
          "references `{}` here",
          Excerpt(self.builder.def_name(target))
        ),
        EdgeKind::DefaultFill(field) => {
          let field_name = self
            .builder
            .member_name(field)
            .map_or(&[][..], |sym| self.builder.spelling(sym));
          format!("omits `{}` here, filling its default", Excerpt(field_name))
        }
      };
      report = report.label(e.at, label);
    }

    self.reporter.report(
      report
        .help("break the cycle so each constant can be evaluated from constants defined without it")
        .build(),
    );
  }

  /// Silently evaluates constant entry `idx` into `self.constants.vals` using an explicit stack.
  fn eval_constant(&mut self, idx: usize) {
    let (tree_id, ty) = {
      let Some(constants) = self.constants.as_ref() else {
        return;
      };
      let entry = &constants.entries[idx];
      if !matches!(entry.state, ConstState::Pending) {
        return;
      }
      (entry.tree, entry.ty)
    };
    let Some(tree) = self.raw.trees.get(tree_id as usize).copied() else {
      let val = self
        .constants
        .as_mut()
        .expect("constants")
        .push_val(Location::entire(0), ConstValKind::Unresolved);
      self.constants.as_mut().expect("constants").entries[idx].state = ConstState::Ready(val);
      return;
    };

    let val = self.eval_tree_to_const_val(tree, ty);
    if let Some(constants) = self.constants.as_mut() {
      constants.entries[idx].state = ConstState::Ready(val);
    }
  }

  /// Evaluates `tree` against `ty` silently into `Constants::vals`, returning the root `ConstVal`
  /// index. Never recurses; bounds expansion by `max_values` and `max_value_steps`.
  fn eval_tree_to_const_val(&mut self, root_tree: RawTree, root_ty: Option<TyId>) -> u32 {
    let max_vals = self.raw.budget.max().max(1);
    let max_steps = self.values.max().max(1);
    let mut vals_made: u32 = 0;
    let mut steps_taken: u32 = 0;

    let mut stack: Vec<EvalTask> = vec![EvalTask::Node {
      node: root_tree.root,
      ty: root_ty,
      tree: root_tree,
      env: None,
      forbid_null: false,
    }];
    let mut results: Vec<(u32, Option<Ident>)> = Vec::new();
    let mut obj_entries: Vec<(MemberId, Option<Location>)> = Vec::new();
    let mut active_fills: BTreeSet<CountKey> = BTreeSet::new();

    while let Some(task) = stack.pop() {
      match task {
        EvalTask::LeaveFill(key) => {
          active_fills.remove(&key);
        }
        EvalTask::WrapList { at } => {
          let Some((inner, _)) = results.pop() else {
            continue;
          };
          let Some(constants) = self.constants.as_mut() else {
            return 0;
          };
          let start = dense(constants.items.len());
          constants.items.push(inner);
          let val = constants.push_val(at, ConstValKind::List { start, len: 1 });
          results.push((val, None));
        }
        EvalTask::CloseItems { at, held, from } => {
          let mut duplicate = false;
          if matches!(held, Held::Set | Held::Map) {
            duplicate = self.eval_has_duplicate(&results[from..], held);
          }
          let Some(constants) = self.constants.as_mut() else {
            return 0;
          };
          let val = if duplicate {
            constants.push_val(at, ConstValKind::Unresolved)
          } else {
            match held {
              Held::List => {
                let start = dense(constants.items.len());
                let len = dense(results.len().saturating_sub(from));
                for &(item, _) in &results[from..] {
                  constants.items.push(item);
                }
                constants.push_val(at, ConstValKind::List { start, len })
              }
              Held::Set => {
                let start = dense(constants.items.len());
                let len = dense(results.len().saturating_sub(from));
                for &(item, _) in &results[from..] {
                  constants.items.push(item);
                }
                constants.push_val(at, ConstValKind::Set { start, len })
              }
              Held::Map => {
                let start = dense(constants.pairs.len());
                let mut slice = &results[from..];
                let mut count: u32 = 0;
                while let [(k, _), (v, _), rest @ ..] = slice {
                  constants.pairs.push((*k, *v));
                  count = count.saturating_add(1);
                  slice = rest;
                }
                constants.push_val(at, ConstValKind::Map { start, len: count })
              }
            }
          };
          results.truncate(from);
          results.push((val, None));
        }
        EvalTask::CloseObject {
          at,
          def,
          from,
          entries,
          valid,
          one_of,
        } => {
          let Some(constants) = self.constants.as_mut() else {
            return 0;
          };
          let one_of_null = one_of
            && results.get(from).is_some_and(|&(val_idx, _)| {
              matches!(
                constants.vals.get(val_idx as usize).map(|v| v.kind),
                Some(ConstValKind::Null | ConstValKind::Unresolved)
              )
            });
          let val = if !valid || one_of_null {
            constants.push_val(at, ConstValKind::Unresolved)
          } else {
            let start = dense(constants.fields.len());
            let open = &obj_entries[entries..];
            let made = &results[from..];
            let count = open.len().min(made.len());
            for (&(field, name), &(val_idx, _)) in open.iter().zip(made.iter()).take(count) {
              constants.fields.push(ConstField {
                field,
                name,
                val: val_idx,
              });
            }
            constants.push_val(
              at,
              ConstValKind::Object {
                def,
                start,
                len: dense(count),
              },
            )
          };
          results.truncate(from);
          obj_entries.truncate(entries);
          results.push((val, None));
        }
        EvalTask::Node {
          node,
          ty,
          tree,
          env,
          forbid_null,
        } => {
          let Some(raw) = self.raw.nodes.get(node as usize).copied() else {
            let val = self
              .constants
              .as_mut()
              .expect("constants")
              .push_val(Location::entire(tree.source), ConstValKind::Unresolved);
            results.push((val, None));
            continue;
          };
          let at = Location::new(tree.source, raw.span);
          steps_taken = steps_taken.saturating_add(1);
          vals_made = vals_made.saturating_add(1);
          if steps_taken > max_steps || vals_made > max_vals {
            let val = self
              .constants
              .as_mut()
              .expect("constants")
              .push_val(at, ConstValKind::Unresolved);
            results.push((val, None));
            continue;
          }

          // A `const { … }` block directly where a custom scalar is expected is always refused
          // (S5), even if it wraps a constant reference.
          if self.raw.is_block(node) && self.is_kept_scalar_ty(ty) {
            let val = self
              .constants
              .as_mut()
              .expect("constants")
              .push_val(at, ConstValKind::Unresolved);
            results.push((val, None));
            continue;
          }

          // Handle typed forms `T(v)` and `T { … }` inside constant values.
          if let RawKind::Typed(raw_type) = raw.kind {
            let Some(closed_ty) = ty.filter(|&t| self.builder.ty_closed(t)) else {
              let val = self
                .constants
                .as_mut()
                .expect("constants")
                .push_val(at, ConstValKind::Unresolved);
              results.push((val, None));
              continue;
            };
            let library = tree.source < self.supplied;
            let resolved = self
              .resolve_raw_type_silent(raw_type, tree, env, library)
              .ok()
              .flatten();
            if let Some(Shape::List(elem)) = self.builder.ty_shape(closed_ty)
              && !resolved.is_some_and(|t| self.same_nullable(t, closed_ty))
            {
              stack.push(EvalTask::WrapList { at });
              stack.push(EvalTask::Node {
                node,
                ty: Some(elem),
                tree,
                env,
                forbid_null: false,
              });
              continue;
            }
            let inner = node.saturating_add(1);
            if let Some(t_ty) = resolved
              && self.same_nullable(t_ty, closed_ty)
            {
              stack.push(EvalTask::Node {
                node: inner,
                ty: Some(closed_ty),
                tree,
                env,
                forbid_null: forbid_null || self.builder.ty_non_null(t_ty),
              });
            } else {
              let val = self
                .constants
                .as_mut()
                .expect("constants")
                .push_val(at, ConstValKind::Unresolved);
              results.push((val, None));
            }
            continue;
          }

          if let RawKind::TypedObject(idx) = raw.kind {
            let Some(RawTypedObject {
              ty: raw_type,
              fields: first,
            }) = self.raw.typed_objects.get(idx as usize).copied()
            else {
              let val = self
                .constants
                .as_mut()
                .expect("constants")
                .push_val(at, ConstValKind::Unresolved);
              results.push((val, None));
              continue;
            };
            let Some(closed_ty) = ty.filter(|&t| self.builder.ty_closed(t)) else {
              let val = self
                .constants
                .as_mut()
                .expect("constants")
                .push_val(at, ConstValKind::Unresolved);
              results.push((val, None));
              continue;
            };
            let library = tree.source < self.supplied;
            let resolved = self
              .resolve_raw_type_silent(raw_type, tree, env, library)
              .ok()
              .flatten();
            if let Some(Shape::List(elem)) = self.builder.ty_shape(closed_ty)
              && !resolved.is_some_and(|t| self.same_nullable(t, closed_ty))
            {
              stack.push(EvalTask::WrapList { at });
              stack.push(EvalTask::Node {
                node,
                ty: Some(elem),
                tree,
                env,
                forbid_null: false,
              });
              continue;
            }
            if let Some(t_ty) = resolved
              && self.same_nullable(t_ty, closed_ty)
              && let Some(Shape::Named(def)) = self.builder.ty_shape(closed_ty)
            {
              match self.base(def, closed_ty, false) {
                Some(Base::Object(obj_def)) => {
                  self.eval_const_object(
                    node,
                    obj_def,
                    first,
                    closed_ty,
                    tree,
                    env,
                    at,
                    &mut stack,
                    &mut results,
                    &mut obj_entries,
                    &mut active_fills,
                  );
                  continue;
                }
                Some(Base::Kept) => {
                  let evaluated =
                    self.eval_leaf_to_const_val(node, tree, Some(closed_ty), Base::Kept, at, env);
                  results.push(evaluated);
                  continue;
                }
                _ => {}
              }
            }
            let val = self
              .constants
              .as_mut()
              .expect("constants")
              .push_val(at, ConstValKind::Unresolved);
            results.push((val, None));
            continue;
          }

          // Check constant reference BEFORE `classify` (so list constants aren't lone-wrapped).
          if let RawKind::Path(row) = raw.kind
            && let Some(closed_ty) = ty.filter(|&t| self.takes_value(Some(t), false))
          {
            match self.lookup_constant(row, tree) {
              ConstantLookup::Found(target_def) => {
                let evaluated = self.eval_const_ref_to_val(at, row, target_def, closed_ty);
                if forbid_null
                  && matches!(
                    self
                      .constants
                      .as_ref()
                      .and_then(|c| c.vals.get(evaluated.0 as usize))
                      .map(|v| v.kind),
                    Some(ConstValKind::Null)
                  )
                {
                  let val = self
                    .constants
                    .as_mut()
                    .expect("constants")
                    .push_val(at, ConstValKind::Unresolved);
                  results.push((val, None));
                } else {
                  results.push(evaluated);
                }
                continue;
              }
              ConstantLookup::Ambiguous(_) => {
                let val = self
                  .constants
                  .as_mut()
                  .expect("constants")
                  .push_val(at, ConstValKind::Unresolved);
                results.push((val, None));
                continue;
              }
              ConstantLookup::NotConstant => {}
            }
          }

          match self.classify(raw.kind, ty, false) {
            Class::NoValue | Class::NotNull | Class::Refused | Class::Interim => {
              let val = self
                .constants
                .as_mut()
                .expect("constants")
                .push_val(at, ConstValKind::Unresolved);
              results.push((val, None));
            }
            Class::Null => {
              let kind = if forbid_null {
                ConstValKind::Unresolved
              } else {
                ConstValKind::Null
              };
              let val = self
                .constants
                .as_mut()
                .expect("constants")
                .push_val(at, kind);
              results.push((val, None));
            }
            Class::Lone(element) => {
              stack.push(EvalTask::WrapList { at });
              stack.push(EvalTask::Node {
                node,
                ty: Some(element),
                tree,
                env,
                forbid_null: false,
              });
            }
            Class::List(element) => {
              let from = results.len();
              stack.push(EvalTask::CloseItems {
                at,
                held: Held::List,
                from,
              });
              self.push_eval_items(
                node,
                raw,
                Held::List,
                MapTypes {
                  key: element,
                  value: element,
                },
                tree,
                env,
                &mut stack,
              );
            }
            Class::Set(element) => {
              let from = results.len();
              stack.push(EvalTask::CloseItems {
                at,
                held: Held::Set,
                from,
              });
              self.push_eval_items(
                node,
                raw,
                Held::Set,
                MapTypes {
                  key: element,
                  value: element,
                },
                tree,
                env,
                &mut stack,
              );
            }
            Class::Map(types) => {
              let from = results.len();
              stack.push(EvalTask::CloseItems {
                at,
                held: Held::Map,
                from,
              });
              self.push_eval_items(node, raw, Held::Map, types, tree, env, &mut stack);
            }
            Class::Object(ObjectClass { def, first }) => {
              let Some(obj_ty) = ty else {
                let val = self
                  .constants
                  .as_mut()
                  .expect("constants")
                  .push_val(at, ConstValKind::Unresolved);
                results.push((val, None));
                continue;
              };
              self.eval_const_object(
                node,
                def,
                first,
                obj_ty,
                tree,
                env,
                at,
                &mut stack,
                &mut results,
                &mut obj_entries,
                &mut active_fills,
              );
            }
            Class::Leaf(base) => {
              let evaluated = self.eval_leaf_to_const_val(node, tree, ty, base, at, env);
              results.push(evaluated);
            }
          }
        }
      }
    }

    results.pop().map_or_else(
      || {
        self
          .constants
          .as_mut()
          .expect("constants")
          .push_val(Location::entire(root_tree.source), ConstValKind::Unresolved)
      },
      |(val, _)| val,
    )
  }

  /// Evaluates an object or typed-object literal inside a constant definition into `EvalTask`s.
  #[allow(
    clippy::too_many_arguments,
    reason = "shared object constant evaluator carries AST location, def, type, and explicit stack buffers"
  )]
  fn eval_const_object(
    &mut self,
    node: u32,
    def: DefId,
    first: u32,
    ty: TyId,
    tree: RawTree,
    tree_env: Option<(TyId, DefId)>,
    at: Location,
    stack: &mut Vec<EvalTask>,
    results: &mut Vec<(u32, Option<Ident>)>,
    obj_entries: &mut Vec<(MemberId, Option<Location>)>,
    active_fills: &mut BTreeSet<CountKey>,
  ) {
    let Some(fields) = self.fields_of(node, def, first, false) else {
      let val = self
        .constants
        .as_mut()
        .expect("constants")
        .push_val(at, ConstValKind::Unresolved);
      results.push((val, None));
      return;
    };
    let env = Some((ty, def));
    let library = tree.source < self.supplied;
    let one_of = self.one_of.binary_search(&def).is_ok();
    let mut valid = fields.written == fields.len;
    if one_of {
      if fields.written != 1 {
        valid = false;
      } else if let Some(first_set) = self.set_fields.get(fields.start as usize).copied()
        && matches!(self.kind(first_set.node), RawKind::Null)
      {
        valid = false;
      }
    }
    if valid {
      match self.object_fits(def, fields, false, env) {
        Ok(fits) => valid = fits,
        Err(_) => valid = false,
      }
    }
    if !valid {
      let val = self
        .constants
        .as_mut()
        .expect("constants")
        .push_val(at, ConstValKind::Unresolved);
      results.push((val, None));
      return;
    }
    let from = results.len();
    let entries_base = obj_entries.len();
    stack.push(EvalTask::CloseObject {
      at,
      def,
      from,
      entries: entries_base,
      valid: true,
      one_of,
    });
    let mut merge = self.merge(def, fields);
    let mut pending: Vec<EvalTask> = Vec::new();
    while let Some(next) = self.next(&mut merge) {
      match next {
        Next::Set(set) => {
          let Ok(expected) = self.under(set.field, env, library) else {
            valid = false;
            break;
          };
          obj_entries.push((set.field, Some(Location::new(tree.source, set.name))));
          pending.push(EvalTask::Node {
            node: set.node,
            ty: expected.ty,
            tree,
            env: tree_env,
            forbid_null: one_of,
          });
        }
        Next::Default(DefaultedField {
          field,
          tree: default_tree_id,
        }) => {
          if self.refused_tree(default_tree_id) {
            continue;
          }
          let Some(default_tree) = self.raw.trees.get(default_tree_id as usize).copied() else {
            continue;
          };
          let Ok(expected) = self.under(field, env, library) else {
            valid = false;
            break;
          };
          let fill_env_key = self.count_env(default_tree_id, env);
          let fill_env = fill_env_key.and_then(|env_ty| {
            let owner = default_tree.owner?;
            Some((env_ty, owner))
          });
          let key = CountKey {
            tree: default_tree_id,
            ty: expected.ty,
            env: fill_env_key,
          };
          if !active_fills.insert(key) {
            continue;
          }
          obj_entries.push((field, None));
          pending.push(EvalTask::LeaveFill(key));
          pending.push(EvalTask::Node {
            node: default_tree.root,
            ty: expected.ty,
            tree: default_tree,
            env: fill_env,
            forbid_null: false,
          });
        }
      }
    }
    if !valid {
      for task in &pending {
        if let EvalTask::LeaveFill(key) = task {
          active_fills.remove(key);
        }
      }
      obj_entries.truncate(entries_base);
      stack.pop();
      let val = self
        .constants
        .as_mut()
        .expect("constants")
        .push_val(at, ConstValKind::Unresolved);
      results.push((val, None));
    } else {
      for task in pending.into_iter().rev() {
        stack.push(task);
      }
    }
  }

  /// Pushes child evaluation tasks for a `List`, `Set`, or `Map` node in reverse order so the
  /// first element evaluates first.
  #[allow(
    clippy::too_many_arguments,
    reason = "collection eval helper carries node, raw, held kind, element types, tree, env, and stack"
  )]
  fn push_eval_items(
    &mut self,
    node: u32,
    raw: RawNode,
    held: Held,
    types: MapTypes,
    tree: RawTree,
    env: Option<(TyId, DefId)>,
    stack: &mut Vec<EvalTask>,
  ) {
    self.children.clear();
    let mut child = node.saturating_add(1);
    while child < raw.after {
      self.children.push(child);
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
    let made = match held {
      Held::Map => self.children.len() - self.children.len() % 2,
      Held::List | Held::Set => self.children.len(),
    };
    for (index, &child) in self.children.iter().enumerate().take(made).rev() {
      let ty = if matches!(held, Held::Map) && index % 2 == 1 {
        types.value
      } else {
        types.key
      };
      stack.push(EvalTask::Node {
        node: child,
        ty: Some(ty),
        tree,
        env,
        forbid_null: false,
      });
    }
  }

  /// Checks whether evaluated set elements or map keys contain a duplicate identity.
  fn eval_has_duplicate(&mut self, slice: &[(u32, Option<Ident>)], held: Held) -> bool {
    let step = match held {
      Held::Map => 2,
      Held::List | Held::Set => 1,
    };
    self.key_bytes.clear();
    let mut ranges: Vec<(usize, usize)> = Vec::new();
    let mut at = 0usize;
    while let Some(&(_, ident)) = slice.get(at) {
      at = at.saturating_add(step);
      let Some(ident) = ident else {
        continue;
      };
      let start = self.key_bytes.len();
      self.render(ident);
      let end = self.key_bytes.len();
      ranges.push((start, end));
    }
    if ranges.len() < 2 {
      return false;
    }
    ranges.sort_by(|&(a0, a1), &(b0, b1)| self.key_bytes[a0..a1].cmp(&self.key_bytes[b0..b1]));
    ranges
      .windows(2)
      .any(|w| self.key_bytes[w[0].0..w[0].1] == self.key_bytes[w[1].0..w[1].1])
  }

  /// Evaluates a single leaf node silently into `Constants::vals`, reusing/caching model leaf rows.
  fn eval_leaf_to_const_val(
    &mut self,
    node: u32,
    tree: RawTree,
    ty: Option<TyId>,
    base: Base,
    at: Location,
    env: Option<(TyId, DefId)>,
  ) -> (u32, Option<Ident>) {
    let source = tree.source;
    let kind = self.kind(node);
    let (val_kind, ident): (ConstValKind, Option<Ident>) = match (base, kind) {
      (Base::Kept, _) if self.raw.in_block(node) => (ConstValKind::Unresolved, None),
      (_, RawKind::Unary(_) | RawKind::Binary(_)) => {
        self.eval_expr_for_const(node, tree, ty, base, env)
      }
      (Base::Kept, _) => {
        let def = match ty.and_then(|t| self.builder.ty_shape(t)) {
          Some(Shape::Named(def)) => def,
          _ => {
            let v = self
              .constants
              .as_mut()
              .expect("constants")
              .push_val(at, ConstValKind::Unresolved);
            return (v, None);
          }
        };
        match self.literal_row(node, tree) {
          Some(row) => (ConstValKind::Literal { def, row }, None),
          None => (ConstValKind::Unresolved, None),
        }
      }
      (Base::Enum(def), RawKind::Path(row)) => {
        // Silent enum check during pre-pass (no diagnostics emitted; main walk reports errors).
        match self.eval_enum_silent(row, def, tree) {
          Some(member) => (
            ConstValKind::Enum { def, member },
            Some(Ident::Member(member)),
          ),
          None => (ConstValKind::Unresolved, None),
        }
      }
      (Base::Bool, RawKind::Boolean(flag)) => (ConstValKind::Bool(flag), Some(Ident::Bool(flag))),
      (Base::Char, RawKind::Char(ch)) => (ConstValKind::Char(ch), Some(Ident::Char(ch))),
      (Base::Char, RawKind::String) if self.types.options().char_from_string() => {
        match self.single_char(node, source) {
          Some(ch) => (ConstValKind::Char(ch), Some(Ident::Char(ch))),
          None => (ConstValKind::Unresolved, None),
        }
      }
      (Base::String | Base::Id, RawKind::String) | (Base::Id, RawKind::Id) => {
        match self.cooked(node, source) {
          Some(text) => (ConstValKind::String(text), Some(Ident::Text(text))),
          None => (ConstValKind::Unresolved, None),
        }
      }
      (Base::Int(range), RawKind::Int(IntSpelling { radix, suffix_len })) => {
        if suffix_len > 0
          && self.int_suffix(node, source, suffix_len)
            != Some(IntPrimitive::new(range.signed, range.width))
        {
          (ConstValKind::Unresolved, None)
        } else {
          match self.int(None, node, tree, radix, range) {
            Ok(SignedConversion {
              negative,
              converted,
            }) => {
              let row = self.int_row(node, tree, negative, converted);
              (
                ConstValKind::Int {
                  row,
                  negative,
                  bits: converted.bits,
                  power: converted.power,
                },
                Some(Ident::IntRow(row)),
              )
            }
            Err(_) => (ConstValKind::Unresolved, None),
          }
        }
      }
      (
        Base::Id,
        RawKind::Int(IntSpelling {
          radix,
          suffix_len: 0,
        }),
      ) => match self.int(None, node, tree, radix, ID_RANGE) {
        Ok(SignedConversion {
          negative,
          converted,
        }) => {
          let row = self.int_row(node, tree, negative, converted);
          (
            ConstValKind::Int {
              row,
              negative,
              bits: converted.bits,
              power: converted.power,
            },
            Some(Ident::DecimalRow(row)),
          )
        }
        Err(_) => (ConstValKind::Unresolved, None),
      },
      (Base::Float(FloatBase { single }), RawKind::Float(FloatSpelling { suffix, .. })) => {
        let suffix_ok = match suffix {
          Some(s) => {
            let expected = if single {
              FloatSuffixKind::F32
            } else {
              FloatSuffixKind::F64
            };
            s == expected
          }
          None => true,
        };
        if !suffix_ok {
          (ConstValKind::Unresolved, None)
        } else {
          self.eval_float_leaf(node, tree, single)
        }
      }
      (Base::Float(FloatBase { single }), RawKind::Int(IntSpelling { suffix_len: 0, .. })) => {
        self.eval_float_leaf(node, tree, single)
      }
      (Base::Bytes, RawKind::String | RawKind::Bytes | RawKind::List) => {
        match self.bytes(node, tree, env) {
          Ok(bytes) => (ConstValKind::Bytes(bytes), Some(Ident::Bytes(bytes))),
          Err(_) => (ConstValKind::Unresolved, None),
        }
      }
      _ => (ConstValKind::Unresolved, None),
    };
    let val = self
      .constants
      .as_mut()
      .expect("constants")
      .push_val(at, val_kind);
    (val, ident)
  }

  /// Helper to evaluate a float/int leaf into a [`ConstValKind::Float`] reusing `float_row`.
  fn eval_float_leaf(
    &mut self,
    node: u32,
    tree: RawTree,
    single: bool,
  ) -> (ConstValKind, Option<Ident>) {
    let Some(read) = self.float_read(node, tree.source) else {
      return (ConstValKind::Unresolved, None);
    };
    if single {
      let Some(narrow) = read.single else {
        return (ConstValKind::Unresolved, None);
      };
      let value = f64::from(narrow);
      let row = self.float_row(node, tree, value, true);
      (
        ConstValKind::Float {
          row,
          value,
          single: true,
        },
        Some(Ident::Float(u64::from((narrow + 0.0).to_bits()))),
      )
    } else {
      let Some(value) = read.value else {
        return (ConstValKind::Unresolved, None);
      };
      let row = self.float_row(node, tree, value, false);
      (
        ConstValKind::Float {
          row,
          value,
          single: false,
        },
        Some(Ident::Float((value + 0.0).to_bits())),
      )
    }
  }

  /// Silently checks whether a path resolves to an enum value of `def` during pre-pass evaluation
  /// (never emitting diagnostics).
  fn eval_enum_silent(&mut self, row: u32, def: DefId, tree: RawTree) -> Option<MemberId> {
    let path = self.raw.paths.get(row as usize).copied()?;
    path.written?;
    let all = self.raw.path_segments(path);
    let (count, last) = match all.last() {
      Some(&(last, _)) => (all.len(), last),
      None => return None,
    };
    if !(matches!(path.root, Root::Relative) && count == 1) {
      if count < 2 {
        return None;
      }
      let builder: &ModelBuilder = &*self.builder;
      let prefix_segments: Vec<Segment<'_>> = all[..count - 1]
        .iter()
        .map(|&(sym, span): &(Sym, SimpleSpan)| Segment {
          name: builder.spelling(sym),
          at: Location::new(tree.source, span),
        })
        .collect();
      let found = self.scopes.resolve_prefix_silent(
        builder,
        tree.module,
        path.root,
        &prefix_segments,
        path.param,
      )?;
      if found != def {
        if builder.def_kind(found) == Some(DefKind::Alias) {
          match self.enum_alias(found, row, path, tree) {
            EnumAlias::Enum(target) if target == def => {}
            _ => return None,
          }
        } else {
          return None;
        }
      }
    }
    self.members.get(&(def, last)).copied()
  }

  /// Evaluates a reference to an already-evaluated constant `target_def` against `ty`, producing a
  /// new [`ConstVal`] in `Constants::vals` (reusing leaf rows!) when it fits or `Unresolved` when
  /// it does not.
  fn eval_const_ref_to_val(
    &mut self,
    at: Location,
    row: u32,
    target_def: DefId,
    ty: TyId,
  ) -> (u32, Option<Ident>) {
    if self.constant_enum_collision(row, ty).is_some() {
      let v = self
        .constants
        .as_mut()
        .expect("constants")
        .push_val(at, ConstValKind::Unresolved);
      return (v, None);
    }
    let src_val = {
      let Some(constants) = self.constants.as_ref() else {
        return (0, None);
      };
      let Some(idx) = constants.index_of(target_def) else {
        return (0, None);
      };
      match constants.entries[idx].state {
        ConstState::Ready(v) => v,
        ConstState::Pending | ConstState::Cyclic => {
          let v = self
            .constants
            .as_mut()
            .expect("constants")
            .push_val(at, ConstValKind::Unresolved);
          return (v, None);
        }
      }
    };
    let src_kind = self.constants.as_ref().expect("constants").vals[src_val as usize].kind;
    if matches!(src_kind, ConstValKind::Unresolved) {
      let v = self
        .constants
        .as_mut()
        .expect("constants")
        .push_val(at, ConstValKind::Unresolved);
      return (v, None);
    }

    // Coerce `src_val` against `ty` iteratively into `Constants::vals`.
    enum CoerceTask {
      Val {
        src: u32,
        ty: TyId,
        use_at: Option<Location>,
      },
      WrapList {
        at: Location,
      },
      CloseItems {
        at: Location,
        held: Held,
        from: usize,
      },
      CloseObject {
        at: Location,
        def: DefId,
        from: usize,
        entries: usize,
      },
    }

    let mut stack: Vec<CoerceTask> = vec![CoerceTask::Val {
      src: src_val,
      ty,
      use_at: Some(at),
    }];
    let mut results: Vec<(u32, Option<Ident>)> = Vec::new();
    let mut obj_entries: Vec<(MemberId, Option<Location>)> = Vec::new();
    let max_vals = self.raw.budget.max().max(1);
    let mut made_count: u32 = 0;

    while let Some(task) = stack.pop() {
      match task {
        CoerceTask::WrapList { at } => {
          let Some((inner, _)) = results.pop() else {
            continue;
          };
          let constants = self.constants.as_mut().expect("constants");
          let start = dense(constants.items.len());
          constants.items.push(inner);
          let v = constants.push_val(at, ConstValKind::List { start, len: 1 });
          results.push((v, None));
        }
        CoerceTask::CloseItems { at, held, from } => {
          let duplicate = matches!(held, Held::Set | Held::Map)
            && self.eval_has_duplicate(&results[from..], held);
          let constants = self.constants.as_mut().expect("constants");
          let v = if duplicate {
            constants.push_val(at, ConstValKind::Unresolved)
          } else {
            match held {
              Held::List => {
                let start = dense(constants.items.len());
                let len = dense(results.len().saturating_sub(from));
                for &(item, _) in &results[from..] {
                  constants.items.push(item);
                }
                constants.push_val(at, ConstValKind::List { start, len })
              }
              Held::Set => {
                let start = dense(constants.items.len());
                let len = dense(results.len().saturating_sub(from));
                for &(item, _) in &results[from..] {
                  constants.items.push(item);
                }
                constants.push_val(at, ConstValKind::Set { start, len })
              }
              Held::Map => {
                let start = dense(constants.pairs.len());
                let mut slice = &results[from..];
                let mut count: u32 = 0;
                while let [(k, _), (val_i, _), rest @ ..] = slice {
                  constants.pairs.push((*k, *val_i));
                  count = count.saturating_add(1);
                  slice = rest;
                }
                constants.push_val(at, ConstValKind::Map { start, len: count })
              }
            }
          };
          results.truncate(from);
          results.push((v, None));
        }
        CoerceTask::CloseObject {
          at,
          def,
          from,
          entries,
        } => {
          let constants = self.constants.as_mut().expect("constants");
          let start = dense(constants.fields.len());
          let open = &obj_entries[entries..];
          let made = &results[from..];
          let count = open.len().min(made.len());
          for (&(field, name), &(val_idx, _)) in open.iter().zip(made.iter()).take(count) {
            constants.fields.push(ConstField {
              field,
              name,
              val: val_idx,
            });
          }
          let v = constants.push_val(
            at,
            ConstValKind::Object {
              def,
              start,
              len: dense(count),
            },
          );
          results.truncate(from);
          obj_entries.truncate(entries);
          results.push((v, None));
        }
        CoerceTask::Val { src, ty, use_at } => {
          let src_val = self.constants.as_ref().expect("constants").vals[src as usize];
          let out_at = use_at.unwrap_or(src_val.at);
          made_count = made_count.saturating_add(1);
          if made_count > max_vals {
            let v = self
              .constants
              .as_mut()
              .expect("constants")
              .push_val(out_at, ConstValKind::Unresolved);
            results.push((v, None));
            continue;
          }
          match src_val.kind {
            ConstValKind::Unresolved => {
              let v = self
                .constants
                .as_mut()
                .expect("constants")
                .push_val(out_at, ConstValKind::Unresolved);
              results.push((v, None));
            }
            ConstValKind::Null => {
              let kind = if self.builder.ty_non_null(ty) {
                ConstValKind::Unresolved
              } else {
                ConstValKind::Null
              };
              let v = self
                .constants
                .as_mut()
                .expect("constants")
                .push_val(out_at, kind);
              results.push((v, None));
            }
            _ => match self.builder.ty_shape(ty) {
              Some(Shape::List(element)) => match src_val.kind {
                ConstValKind::List { start, len } => {
                  let from = results.len();
                  stack.push(CoerceTask::CloseItems {
                    at: out_at,
                    held: Held::List,
                    from,
                  });
                  let items: Vec<u32> = {
                    let c = self.constants.as_ref().expect("constants");
                    c.items[start as usize..start as usize + len as usize].to_vec()
                  };
                  for item in items.into_iter().rev() {
                    stack.push(CoerceTask::Val {
                      src: item,
                      ty: element,
                      use_at: None,
                    });
                  }
                }
                _ => {
                  stack.push(CoerceTask::WrapList { at: out_at });
                  stack.push(CoerceTask::Val {
                    src,
                    ty: element,
                    use_at: Some(out_at),
                  });
                }
              },
              Some(Shape::Named(def)) => match (self.base(def, ty, false), src_val.kind) {
                (Some(Base::Set(element)), ConstValKind::Set { start, len }) => {
                  let from = results.len();
                  stack.push(CoerceTask::CloseItems {
                    at: out_at,
                    held: Held::Set,
                    from,
                  });
                  let items: Vec<u32> = {
                    let c = self.constants.as_ref().expect("constants");
                    c.items[start as usize..start as usize + len as usize].to_vec()
                  };
                  for item in items.into_iter().rev() {
                    stack.push(CoerceTask::Val {
                      src: item,
                      ty: element,
                      use_at: None,
                    });
                  }
                }
                (Some(Base::Map(types)), ConstValKind::Map { start, len }) => {
                  let from = results.len();
                  stack.push(CoerceTask::CloseItems {
                    at: out_at,
                    held: Held::Map,
                    from,
                  });
                  let pairs: Vec<(u32, u32)> = {
                    let c = self.constants.as_ref().expect("constants");
                    c.pairs[start as usize..start as usize + len as usize].to_vec()
                  };
                  for (k, v) in pairs.into_iter().rev() {
                    stack.push(CoerceTask::Val {
                      src: v,
                      ty: types.value,
                      use_at: None,
                    });
                    stack.push(CoerceTask::Val {
                      src: k,
                      ty: types.key,
                      use_at: None,
                    });
                  }
                }
                (
                  Some(Base::Object(expected_def)),
                  ConstValKind::Object {
                    def: src_def,
                    start,
                    len,
                  },
                ) if src_def == expected_def => {
                  let fields: Vec<ConstField> = {
                    let c = self.constants.as_ref().expect("constants");
                    c.fields[start as usize..start as usize + len as usize].to_vec()
                  };
                  let env = Some((ty, expected_def));
                  let library = out_at.source() < self.supplied;
                  let missing =
                    self.const_object_missing_required(expected_def, &fields, env, library);
                  if matches!(missing, Ok(Some(_)) | Err(_)) {
                    let v = self
                      .constants
                      .as_mut()
                      .expect("constants")
                      .push_val(out_at, ConstValKind::Unresolved);
                    results.push((v, None));
                    continue;
                  }
                  let from = results.len();
                  let entries_base = obj_entries.len();
                  let mut child_tasks: Vec<CoerceTask> = Vec::with_capacity(fields.len());
                  let mut ok = true;
                  for f in &fields {
                    let Ok(expected) = self.under(f.field, env, library) else {
                      ok = false;
                      break;
                    };
                    let Some(field_ty) = expected.ty else {
                      ok = false;
                      break;
                    };
                    obj_entries.push((f.field, f.name));
                    child_tasks.push(CoerceTask::Val {
                      src: f.val,
                      ty: field_ty,
                      use_at: None,
                    });
                  }
                  if !ok {
                    obj_entries.truncate(entries_base);
                    let v = self
                      .constants
                      .as_mut()
                      .expect("constants")
                      .push_val(out_at, ConstValKind::Unresolved);
                    results.push((v, None));
                    continue;
                  }
                  stack.push(CoerceTask::CloseObject {
                    at: out_at,
                    def: expected_def,
                    from,
                    entries: entries_base,
                  });
                  for child in child_tasks.into_iter().rev() {
                    stack.push(child);
                  }
                }
                (Some(base), _) => match self.coerce_const_scalar(src, src_val.kind, def, base) {
                  Ok((new_kind, ident)) => {
                    let v = self
                      .constants
                      .as_mut()
                      .expect("constants")
                      .push_val(out_at, new_kind);
                    results.push((v, ident));
                  }
                  Err(_) => {
                    let v = self
                      .constants
                      .as_mut()
                      .expect("constants")
                      .push_val(out_at, ConstValKind::Unresolved);
                    results.push((v, None));
                  }
                },
                (None, _) => {
                  let v = self
                    .constants
                    .as_mut()
                    .expect("constants")
                    .push_val(out_at, ConstValKind::Unresolved);
                  results.push((v, None));
                }
              },
              _ => {
                let v = self
                  .constants
                  .as_mut()
                  .expect("constants")
                  .push_val(out_at, ConstValKind::Unresolved);
                results.push((v, None));
              }
            },
          }
        }
      }
    }

    results.pop().unwrap_or_else(|| {
      let v = self
        .constants
        .as_mut()
        .expect("constants")
        .push_val(at, ConstValKind::Unresolved);
      (v, None)
    })
  }

  /// Checks whether a scalar [`ConstValKind`] (at index `src_idx`) fits `base` (of `expected_def`),
  /// returning the resulting [`ConstValKind`] (reusing `IntRow`/`FloatRow`/`LiteralRow`/`Text`/`Bytes`
  /// wherever possible) and its [`Ident`], or a [`ConstMismatch`].
  fn coerce_const_scalar(
    &mut self,
    src_idx: u32,
    kind: ConstValKind,
    expected_def: DefId,
    base: Base,
  ) -> Result<(ConstValKind, Option<Ident>), ConstMismatch> {
    match (base, kind) {
      (Base::Bool, ConstValKind::Bool(flag)) => {
        Ok((ConstValKind::Bool(flag), Some(Ident::Bool(flag))))
      }
      (Base::Char, ConstValKind::Char(ch)) => Ok((ConstValKind::Char(ch), Some(Ident::Char(ch)))),
      (Base::Char, ConstValKind::String(text)) if self.types.options().char_from_string() => {
        let mut chars = self.builder.kept_text(text).chars();
        match (chars.next(), chars.next()) {
          (Some(ch), None) => Ok((ConstValKind::Char(ch), Some(Ident::Char(ch)))),
          _ => Err(ConstMismatch::Kind),
        }
      }
      (Base::String | Base::Id, ConstValKind::String(text)) => {
        Ok((ConstValKind::String(text), Some(Ident::Text(text))))
      }
      (Base::Bytes, ConstValKind::Bytes(bytes)) => {
        Ok((ConstValKind::Bytes(bytes), Some(Ident::Bytes(bytes))))
      }
      (Base::Bytes, ConstValKind::String(text)) => {
        let bytes = self.cached_string_bytes(src_idx, text);
        Ok((ConstValKind::Bytes(bytes), Some(Ident::Bytes(bytes))))
      }
      (
        Base::Int(range),
        ConstValKind::Int {
          row,
          negative,
          bits,
          power,
        },
      ) => {
        if range.non_zero && bits == 0 {
          return Err(ConstMismatch::Zero);
        }
        if !number::fits(negative, bits, power, range.signed, range.width) {
          return Err(ConstMismatch::Range(range));
        }
        Ok((
          ConstValKind::Int {
            row,
            negative,
            bits,
            power,
          },
          Some(Ident::IntRow(row)),
        ))
      }
      (
        Base::Id,
        ConstValKind::Int {
          row,
          negative,
          bits,
          power,
        },
      ) => {
        if !number::fits(negative, bits, power, ID_RANGE.signed, ID_RANGE.width) {
          return Err(ConstMismatch::Range(ID_RANGE));
        }
        Ok((
          ConstValKind::Int {
            row,
            negative,
            bits,
            power,
          },
          Some(Ident::DecimalRow(row)),
        ))
      }
      (
        Base::Float(FloatBase { single }),
        ConstValKind::Int {
          row: int_row,
          negative,
          ..
        },
      ) => {
        // Ruling 2 (2M4): integer constants at float types stay exact even under
        // `Options::rounded_float_constants`.
        let (exact, text) = {
          let Some((_, mag, text)) = self.builder.int_row(int_row) else {
            return Err(ConstMismatch::Kind);
          };
          (number::exact_int_float(negative, mag, single), text)
        };
        match exact {
          ExactFloat::Exact(value) => {
            let float_row = self.cached_const_float_row(src_idx, single, value, text);
            let ident_bits = if single {
              u64::from(((value as f32) + 0.0).to_bits())
            } else {
              (value + 0.0).to_bits()
            };
            Ok((
              ConstValKind::Float {
                row: float_row,
                value,
                single,
              },
              Some(Ident::Float(ident_bits)),
            ))
          }
          ExactFloat::Inexact => Err(ConstMismatch::InexactInt { int_row, single }),
          ExactFloat::OutOfRange => Err(if single {
            ConstMismatch::Single
          } else {
            ConstMismatch::Infinite
          }),
        }
      }
      (
        Base::Float(FloatBase { single: dst_single }),
        ConstValKind::Float {
          row,
          value,
          single: src_single,
        },
      ) => {
        if !dst_single || src_single {
          let ident_bits = if dst_single {
            u64::from(((value as f32) + 0.0).to_bits())
          } else {
            (value + 0.0).to_bits()
          };
          return Ok((
            ConstValKind::Float {
              row,
              value,
              single: dst_single,
            },
            Some(Ident::Float(ident_bits)),
          ));
        }
        // `f64` constant at `f32`: exact by default, rounded under `Options::rounded_float_constants`.
        let narrow = value as f32;
        if !narrow.is_finite() {
          return Err(ConstMismatch::Single);
        }
        if f64::from(narrow) == value {
          return Ok((
            ConstValKind::Float {
              row,
              value,
              single: true,
            },
            Some(Ident::Float(u64::from((narrow + 0.0).to_bits()))),
          ));
        }
        if self.types.options().rounded_float_constants() {
          let Some((_, text)) = self.builder.float_row(row) else {
            return Err(ConstMismatch::Kind);
          };
          let rounded = f64::from(narrow);
          let rounded_row = self.cached_const_float_row(src_idx, true, rounded, text);
          return Ok((
            ConstValKind::Float {
              row: rounded_row,
              value: rounded,
              single: true,
            },
            Some(Ident::Float(u64::from((narrow + 0.0).to_bits()))),
          ));
        }
        Err(ConstMismatch::InexactFloat { value })
      }
      (Base::Enum(expected), ConstValKind::Enum { def, member }) if def == expected => Ok((
        ConstValKind::Enum { def, member },
        Some(Ident::Member(member)),
      )),
      (Base::Kept, ConstValKind::Literal { def, row }) if def == expected_def => {
        Ok((ConstValKind::Literal { def, row }, None))
      }
      (Base::Set(_), _) => Err(ConstMismatch::Collection(Some(Collection::Set))),
      (Base::Map(_), _) => Err(ConstMismatch::Collection(Some(Collection::Map))),
      (_, ConstValKind::Set { .. } | ConstValKind::Map { .. }) => {
        Err(ConstMismatch::Collection(None))
      }
      _ => Err(ConstMismatch::Kind),
    }
  }

  /// Cached `Bytes` encoding of a cooked `Text` used as a `bytes` constant copy.
  fn cached_string_bytes(&mut self, src_idx: u32, text: Text) -> Bytes {
    if let Some(&bytes) = self
      .constants
      .as_ref()
      .and_then(|c| c.string_bytes.get(&src_idx))
    {
      return bytes;
    }
    let copied: Vec<u8> = self.builder.kept_text(text).as_bytes().to_vec();
    let bytes = self.builder.keep_bytes(&copied);
    if let Some(constants) = self.constants.as_mut() {
      constants.string_bytes.insert(src_idx, bytes);
    }
    bytes
  }

  /// Cached `FloatRow` made when an integer or rounded float constant is used at `f32`/`f64`.
  pub(super) fn cached_const_float_row(
    &mut self,
    src_idx: u32,
    single: bool,
    value: f64,
    text: Text,
  ) -> u32 {
    if let Some(&row) = self
      .constants
      .as_ref()
      .and_then(|c| c.float_rows.get(&(src_idx, single)))
    {
      return row;
    }
    let row = self.builder.push_float(value, text);
    if let Some(constants) = self.constants.as_mut() {
      constants.float_rows.insert((src_idx, single), row);
    }
    row
  }

  /// Checks whether any required field of `def` (under `env`) is omitted from `fields`.
  fn const_object_missing_required(
    &mut self,
    def: DefId,
    fields: &[ConstField],
    env: Option<(TyId, DefId)>,
    library: bool,
  ) -> Result<Option<MemberId>, Stop> {
    let Some(input) = self.input(def) else {
      return Ok(None);
    };
    let start = input.required.start as usize;
    let end = input.required.end as usize;
    let mut set_cursor = 0usize;
    for at in start..end {
      let Some(req) = self.required.get(at).copied() else {
        break;
      };
      while set_cursor < fields.len() && fields[set_cursor].field < req.field {
        set_cursor = set_cursor.saturating_add(1);
      }
      if set_cursor < fields.len() && fields[set_cursor].field == req.field {
        continue;
      }
      if req.may_be_required {
        let expected = self.under(req.field, env, library)?;
        if !expected.non_null {
          continue;
        }
      }
      return Ok(Some(req.field));
    }
    Ok(None)
  }

  /// Iteratively computes the exact row count, lone-value list wrapper depth, fit verdict, and
  /// root identity for copying `root_val` against `ty`.
  fn plan_const_copy(
    &mut self,
    root_val: u32,
    ty: TyId,
    source: u32,
    charged: bool,
    judged: bool,
    leans: bool,
  ) -> Result<CopyPlan, Stop> {
    let library = source < self.supplied;
    let max_rows = if charged { self.values.max() } else { u32::MAX };
    let pay = judged && charged;

    // Determine lone-value list wrapper depth around the constant's root row.
    let root_kind = self.constants.as_ref().expect("constants").vals[root_val as usize].kind;
    let (list_wrappers, inner_ty) = match root_kind {
      ConstValKind::Null | ConstValKind::Unresolved | ConstValKind::List { .. } => (0u32, ty),
      _ => match self.builder.ty_shape(ty) {
        Some(Shape::List(element)) => {
          let ListLevels {
            depth,
            element: under,
          } = self.list_levels(element);
          if self.is_list(under) {
            return Ok(CopyPlan {
              total_rows: depth.saturating_add(2),
              list_wrappers: depth.saturating_add(1),
              fits: false,
              root_ident: None,
            });
          }
          (depth.saturating_add(1), under)
        }
        _ => (0u32, ty),
      },
    };

    enum PlanTask {
      Val {
        val_idx: u32,
        ty: TyId,
        slot: Option<usize>,
        root: bool,
      },
      CheckUnique {
        held: Held,
        from: usize,
      },
    }

    let mut total_rows: u32 = list_wrappers;
    if total_rows > max_rows {
      return Err(Stop::Steps);
    }
    let mut fits = true;
    let mut root_ident: Option<Ident> = None;
    let mut held_idents: Vec<Option<Ident>> = Vec::new();
    let mut stack: Vec<PlanTask> = vec![PlanTask::Val {
      val_idx: root_val,
      ty: inner_ty,
      slot: None,
      root: true,
    }];

    while let Some(task) = stack.pop() {
      match task {
        PlanTask::CheckUnique { held, from } => {
          let slice = &held_idents[from..];
          if judged && self.idents_have_duplicate(slice, held, pay)? {
            fits = false;
          }
          held_idents.truncate(from);
        }
        PlanTask::Val {
          val_idx,
          ty,
          slot,
          root,
        } => {
          if pay && !self.charge(1) {
            return Err(Stop::Steps);
          }
          total_rows = total_rows.checked_add(1).ok_or(Stop::Steps)?;
          if total_rows > max_rows {
            return Err(Stop::Steps);
          }
          let kind = self.constants.as_ref().expect("constants").vals[val_idx as usize].kind;
          match kind {
            ConstValKind::Unresolved => {}
            ConstValKind::Null => {
              if self.builder.ty_non_null(ty) {
                fits = false;
              }
            }
            _ => match self.builder.ty_shape(ty) {
              Some(Shape::List(element)) => match kind {
                ConstValKind::List { start, len } => {
                  let items: Vec<u32> = {
                    let c = self.constants.as_ref().expect("constants");
                    c.items[start as usize..start as usize + len as usize].to_vec()
                  };
                  for item in items.into_iter().rev() {
                    stack.push(PlanTask::Val {
                      val_idx: item,
                      ty: element,
                      slot: None,
                      root: false,
                    });
                  }
                }
                _ => {
                  // Non-root element lone-value list coercion (e.g. `const XS: [i32]` at `[[i32]]`).
                  let ListLevels {
                    depth,
                    element: under,
                  } = self.list_levels(element);
                  total_rows = total_rows.checked_add(depth).ok_or(Stop::Steps)?;
                  if total_rows > max_rows {
                    return Err(Stop::Steps);
                  }
                  if self.is_list(under) {
                    total_rows = total_rows.checked_add(1).ok_or(Stop::Steps)?;
                    if total_rows > max_rows {
                      return Err(Stop::Steps);
                    }
                    fits = false;
                  } else {
                    stack.push(PlanTask::Val {
                      val_idx,
                      ty: under,
                      slot: None,
                      root: false,
                    });
                  }
                }
              },
              Some(Shape::Named(def)) => match (self.base(def, ty, leans), kind) {
                (Some(Base::Set(element)), ConstValKind::Set { start, len }) => {
                  let items: Vec<u32> = {
                    let c = self.constants.as_ref().expect("constants");
                    c.items[start as usize..start as usize + len as usize].to_vec()
                  };
                  let from = held_idents.len();
                  if judged {
                    held_idents.resize(from.saturating_add(items.len()), None);
                    stack.push(PlanTask::CheckUnique {
                      held: Held::Set,
                      from,
                    });
                  }
                  for (i, item) in items.into_iter().enumerate().rev() {
                    stack.push(PlanTask::Val {
                      val_idx: item,
                      ty: element,
                      slot: judged.then_some(from.saturating_add(i)),
                      root: false,
                    });
                  }
                }
                (Some(Base::Map(types)), ConstValKind::Map { start, len }) => {
                  let pairs: Vec<(u32, u32)> = {
                    let c = self.constants.as_ref().expect("constants");
                    c.pairs[start as usize..start as usize + len as usize].to_vec()
                  };
                  let from = held_idents.len();
                  if judged {
                    held_idents.resize(from.saturating_add(pairs.len()), None);
                    stack.push(PlanTask::CheckUnique {
                      held: Held::Map,
                      from,
                    });
                  }
                  for (i, (k, v)) in pairs.into_iter().enumerate().rev() {
                    stack.push(PlanTask::Val {
                      val_idx: v,
                      ty: types.value,
                      slot: None,
                      root: false,
                    });
                    stack.push(PlanTask::Val {
                      val_idx: k,
                      ty: types.key,
                      slot: judged.then_some(from.saturating_add(i)),
                      root: false,
                    });
                  }
                }
                (
                  Some(Base::Object(expected_def)),
                  ConstValKind::Object {
                    def: src_def,
                    start,
                    len,
                  },
                ) if src_def == expected_def => {
                  let fields: Vec<ConstField> = {
                    let c = self.constants.as_ref().expect("constants");
                    c.fields[start as usize..start as usize + len as usize].to_vec()
                  };
                  let env = Some((ty, expected_def));
                  if judged
                    && self
                      .const_object_missing_required(expected_def, &fields, env, library)?
                      .is_some()
                  {
                    fits = false;
                  }
                  let mut planned_fields: Vec<(u32, TyId)> = Vec::with_capacity(fields.len());
                  for f in &fields {
                    let expected = self.under(f.field, env, library)?;
                    if let Some(field_ty) = expected.ty {
                      planned_fields.push((f.val, field_ty));
                    } else {
                      total_rows = total_rows.checked_add(1).ok_or(Stop::Steps)?;
                      if total_rows > max_rows {
                        return Err(Stop::Steps);
                      }
                    }
                  }
                  for (val_idx, field_ty) in planned_fields.into_iter().rev() {
                    stack.push(PlanTask::Val {
                      val_idx,
                      ty: field_ty,
                      slot: None,
                      root: false,
                    });
                  }
                }
                (Some(base), _) => match self.coerce_const_scalar(val_idx, kind, def, base) {
                  Ok((_, ident)) => {
                    if root && list_wrappers == 0 {
                      root_ident = ident;
                    }
                    if let Some(slot) = slot
                      && let Some(entry) = held_idents.get_mut(slot)
                    {
                      *entry = ident;
                    }
                  }
                  Err(_) => fits = false,
                },
                (None, _) => {}
              },
              _ => {}
            },
          }
        }
      }
    }

    Ok(CopyPlan {
      total_rows,
      list_wrappers,
      fits,
      root_ident,
    })
  }

  /// Checks whether `idents` (set elements or map keys) has any duplicate, charging rendering
  /// steps when `pay` is true.
  fn idents_have_duplicate(
    &mut self,
    idents: &[Option<Ident>],
    _held: Held,
    pay: bool,
  ) -> Result<bool, Stop> {
    self.key_bytes.clear();
    let mut ranges: Vec<(usize, usize)> = Vec::new();
    for &ident in idents {
      let Some(ident) = ident else {
        continue;
      };
      if pay {
        let len = self.rendered_len(ident);
        let steps = dense(len.saturating_add(super::RENDERED - 1) / super::RENDERED).max(1);
        if !self.charge(steps) {
          return Err(Stop::Steps);
        }
      }
      let start = self.key_bytes.len();
      self.render(ident);
      let end = self.key_bytes.len();
      ranges.push((start, end));
    }
    if ranges.len() < 2 {
      return Ok(false);
    }
    ranges.sort_by(|&(a0, a1), &(b0, b1)| self.key_bytes[a0..a1].cmp(&self.key_bytes[b0..b1]));
    Ok(
      ranges
        .windows(2)
        .any(|w| self.key_bytes[w[0].0..w[0].1] == self.key_bytes[w[1].0..w[1].1]),
    )
  }

  /// Handles a constant reference during `count_node`.
  #[allow(
    clippy::too_many_arguments,
    reason = "mirrors count_node's own arguments plus the resolved constant and path row"
  )]
  pub(super) fn count_constant_use(
    &mut self,
    row: u32,
    ty: TyId,
    tree: RawTree,
    const_def: DefId,
    slot: Option<u32>,
    charged: bool,
    judged: bool,
    leans: bool,
    forbid_null: bool,
  ) -> Result<(), Count> {
    if self.constant_enum_collision(row, ty).is_some() {
      self.add_rows(1, charged)?;
      if judged {
        self.misfit();
      }
      return Ok(());
    }
    let (root_val, is_null) = {
      let Some(constants) = self.constants.as_ref() else {
        self.add_rows(1, charged)?;
        return Ok(());
      };
      let Some(idx) = constants.index_of(const_def) else {
        self.add_rows(1, charged)?;
        return Ok(());
      };
      match constants.entries[idx].state {
        ConstState::Ready(v) => {
          let kind = constants.vals[v as usize].kind;
          if matches!(kind, ConstValKind::Unresolved) {
            self.add_rows(1, charged)?;
            return Ok(());
          }
          (v, matches!(kind, ConstValKind::Null))
        }
        ConstState::Pending | ConstState::Cyclic => {
          self.add_rows(1, charged)?;
          return Ok(());
        }
      }
    };
    if forbid_null && is_null {
      self.add_rows(1, charged)?;
      if judged {
        self.misfit();
      }
      return Ok(());
    }

    let plan = self
      .plan_const_copy(root_val, ty, tree.source, charged, judged, leans)
      .map_err(unbuilt_count)?;
    self.add_rows(plan.total_rows, charged)?;
    if let Some(slot) = slot
      && let Some(held) = self.held.get_mut(slot as usize)
    {
      *held = plan.root_ident;
    }
    if judged && !plan.fits {
      self.misfit();
    }
    Ok(())
  }

  /// Handles a constant reference during `make`: checks `constant-enum-collision`, charges extra
  /// copied rows in `Mode::Written`, emits all rows iteratively with exact `paid == copied`
  /// accounting, and reports at most one error at the use labelled at the constant's definition.
  pub(super) fn make_constant_use(&mut self, making: Making, row: u32, const_def: DefId) {
    let Making {
      node,
      ty,
      tree,
      mode,
      typed,
      typed_span,
      null_forbid,
      ..
    } = making;
    let Some(ty) = ty else {
      return;
    };
    let Some(raw) = self.raw.nodes.get(node as usize).copied() else {
      return;
    };
    let source = tree.source;
    let use_at = Location::new(source, typed_span.unwrap_or(raw.span));
    let const_expr = Expr::Constant(ConstantUse::new(const_def));
    let mut pending_typed = typed;

    // Step 1: check `constant-enum-collision` BEFORE cyclic/unresolved state (C2).
    if let Some((enum_def, enum_member, written_sym)) = self.constant_enum_collision(row, ty) {
      let id = self.push(use_at, mode, node);
      self.builder.set_value_ty(id, ty);
      if let Some(te) = pending_typed.take() {
        self.builder.set_value_typed(id, te);
      }
      self.path(id, raw.kind);
      self.builder.set_value_expr(id, const_expr);
      if mode.written() {
        self.report_constant_enum_collision(use_at, const_def, enum_def, enum_member, written_sym);
      }
      return;
    }

    // Step 2: check constant state.
    let (root_val, root_is_null) = {
      let Some(constants) = self.constants.as_ref() else {
        return;
      };
      let Some(idx) = constants.index_of(const_def) else {
        return;
      };
      match constants.entries[idx].state {
        ConstState::Ready(v) => {
          let kind = constants.vals[v as usize].kind;
          if matches!(kind, ConstValKind::Unresolved) {
            let id = self.push(use_at, mode, node);
            self.builder.set_value_ty(id, ty);
            if let Some(te) = pending_typed.take() {
              self.builder.set_value_typed(id, te);
            }
            self.path(id, raw.kind);
            self.builder.set_value_expr(id, const_expr);
            return;
          }
          (v, matches!(kind, ConstValKind::Null))
        }
        ConstState::Pending | ConstState::Cyclic => {
          let id = self.push(use_at, mode, node);
          self.builder.set_value_ty(id, ty);
          if let Some(te) = pending_typed.take() {
            self.builder.set_value_typed(id, te);
          }
          self.path(id, raw.kind);
          self.builder.set_value_expr(id, const_expr);
          return;
        }
      }
    };
    if root_is_null {
      match null_forbid {
        NullForbid::Allow => {}
        NullForbid::NonNull => {
          let id = self.push(use_at, mode, node);
          self.builder.set_value_ty(id, ty);
          if let Some(te) = pending_typed.take() {
            self.builder.set_value_typed(id, te);
          }
          self.path(id, raw.kind);
          self.builder.set_value_expr(id, const_expr);
          self.refuse(
            Refused {
              node,
              why: Why::Null,
            },
            tree,
            Some(ty),
            mode,
          );
          return;
        }
        NullForbid::OneOf(def) => {
          let id = self.push(use_at, mode, node);
          self.builder.set_value_ty(id, ty);
          if let Some(te) = pending_typed.take() {
            self.builder.set_value_typed(id, te);
          }
          self.path(id, raw.kind);
          self.builder.set_value_expr(id, const_expr);
          self.refuse(
            Refused {
              node,
              why: Why::OneOfNull(def),
            },
            tree,
            Some(ty),
            mode,
          );
          return;
        }
      }
    }

    // Step 3: plan the copy so we know exact `total_rows` and `list_wrappers` before charging.
    let plan = match self.plan_const_copy(root_val, ty, source, false, false, mode.leans()) {
      Ok(plan) => plan,
      Err(stop) => {
        let id = self.push(use_at, mode, node);
        self.builder.set_value_ty(id, ty);
        if let Some(te) = pending_typed.take() {
          self.builder.set_value_typed(id, te);
        }
        self.path(id, raw.kind);
        self.builder.set_value_expr(id, const_expr);
        if mode.written() {
          let msg = self.stopped(stop, "this constant's value takes");
          self.limit(use_at, stop, msg);
        }
        return;
      }
    };

    // Step 4: in `Mode::Written`, charge extra rows beyond the 1 written path node.
    if mode.written() {
      let extra = plan.total_rows.saturating_sub(1);
      if extra > 0
        && source >= self.supplied
        && let Err(budget) = self.charge_rows(extra)
      {
        let id = self.push(use_at, mode, node);
        self.builder.set_value_ty(id, ty);
        if let Some(te) = pending_typed.take() {
          self.builder.set_value_typed(id, te);
        }
        self.path(id, raw.kind);
        self.builder.set_value_expr(id, const_expr);
        self.report_const_copy_limit(use_at, budget);
        return;
      }
      let non_written = extra.saturating_sub(plan.list_wrappers);
      self.paid = self.paid.saturating_add(u64::from(non_written));
    }

    // Step 5: emit lone-value list wrappers (if any), then the constant's root and children.
    let library = source < self.supplied;
    let mut write_stack: Vec<WriteTask> = Vec::new();
    let mut current_ty = ty;
    for _ in 0..plan.list_wrappers {
      let wrapper_id = self.push(use_at, mode, node);
      self.builder.set_value_ty(wrapper_id, current_ty);
      if let Some(te) = pending_typed.take() {
        self.builder.set_value_typed(wrapper_id, te);
      }
      let from = self.items.len();
      write_stack.push(WriteTask::CloseItems {
        value: wrapper_id,
        from,
        held: Held::List,
        check_unique: false,
      });
      if let Some(Shape::List(element)) = self.builder.ty_shape(current_ty) {
        current_ty = element;
      }
    }

    let mut reported_error = false;
    write_stack.push(WriteTask::Val {
      val_idx: root_val,
      ty: current_ty,
      root: true,
    });

    while let Some(task) = write_stack.pop() {
      match task {
        WriteTask::CloseItems {
          value,
          from,
          held,
          check_unique,
        } => {
          if check_unique && mode.written() && !reported_error {
            let slice_idents: Vec<Option<Ident>> = self.idents[from..]
              .iter()
              .step_by(if matches!(held, Held::Map) { 2 } else { 1 })
              .map(|id: &Identity| id.ident)
              .collect();
            if self
              .idents_have_duplicate(&slice_idents, held, false)
              .unwrap_or(false)
            {
              reported_error = true;
              self.report_const_mismatch(
                use_at,
                node,
                source,
                const_def,
                Some(ty),
                mode,
                ConstMismatch::DuplicateHeld { held },
              );
            }
          }
          self.close(value, from, held, None);
        }
        WriteTask::CloseObject {
          object,
          from,
          entries,
        } => {
          self.close_object(object, from, entries);
        }
        WriteTask::Val {
          val_idx,
          ty: cur_ty,
          root,
        } => {
          let cval = self.constants.as_ref().expect("constants").vals[val_idx as usize];
          let row_mode = if root { mode } else { Mode::Copied };
          let row_at = if root { use_at } else { cval.at };
          let id = self.push(row_at, row_mode, node);
          self.builder.set_value_ty(id, cur_ty);
          if root {
            if let Some(te) = pending_typed.take() {
              self.builder.set_value_typed(id, te);
            }
            self.path(id, raw.kind);
            self.builder.set_value_expr(id, const_expr);
          }

          match cval.kind {
            ConstValKind::Unresolved => {}
            ConstValKind::Null => {
              if self.builder.ty_non_null(cur_ty) {
                if mode.written() && !reported_error {
                  reported_error = true;
                  self.report_const_mismatch(
                    use_at,
                    node,
                    source,
                    const_def,
                    Some(cur_ty),
                    mode,
                    ConstMismatch::Null,
                  );
                }
              } else {
                self.builder.set_null(id);
              }
            }
            _ => match self.builder.ty_shape(cur_ty) {
              Some(Shape::List(element)) => match cval.kind {
                ConstValKind::List { start, len } => {
                  let from = self.items.len();
                  write_stack.push(WriteTask::CloseItems {
                    value: id,
                    from,
                    held: Held::List,
                    check_unique: false,
                  });
                  let items: Vec<u32> = {
                    let c = self.constants.as_ref().expect("constants");
                    c.items[start as usize..start as usize + len as usize].to_vec()
                  };
                  for item in items.into_iter().rev() {
                    write_stack.push(WriteTask::Val {
                      val_idx: item,
                      ty: element,
                      root: false,
                    });
                  }
                }
                _ => {
                  // Non-root lone-value list wrapper (e.g. `[i32]` constant copied to `[[i32]]`).
                  let from = self.items.len();
                  write_stack.push(WriteTask::CloseItems {
                    value: id,
                    from,
                    held: Held::List,
                    check_unique: false,
                  });
                  write_stack.push(WriteTask::Val {
                    val_idx,
                    ty: element,
                    root: false,
                  });
                }
              },
              Some(Shape::Named(def)) => match (self.base(def, cur_ty, mode.leans()), cval.kind) {
                (Some(Base::Set(element)), ConstValKind::Set { start, len }) => {
                  let from = self.items.len();
                  write_stack.push(WriteTask::CloseItems {
                    value: id,
                    from,
                    held: Held::Set,
                    check_unique: true,
                  });
                  let items: Vec<u32> = {
                    let c = self.constants.as_ref().expect("constants");
                    c.items[start as usize..start as usize + len as usize].to_vec()
                  };
                  for item in items.into_iter().rev() {
                    write_stack.push(WriteTask::Val {
                      val_idx: item,
                      ty: element,
                      root: false,
                    });
                  }
                }
                (Some(Base::Map(types)), ConstValKind::Map { start, len }) => {
                  let from = self.items.len();
                  write_stack.push(WriteTask::CloseItems {
                    value: id,
                    from,
                    held: Held::Map,
                    check_unique: true,
                  });
                  let pairs: Vec<(u32, u32)> = {
                    let c = self.constants.as_ref().expect("constants");
                    c.pairs[start as usize..start as usize + len as usize].to_vec()
                  };
                  for (k, v) in pairs.into_iter().rev() {
                    write_stack.push(WriteTask::Val {
                      val_idx: v,
                      ty: types.value,
                      root: false,
                    });
                    write_stack.push(WriteTask::Val {
                      val_idx: k,
                      ty: types.key,
                      root: false,
                    });
                  }
                }
                (
                  Some(Base::Object(expected_def)),
                  ConstValKind::Object {
                    def: src_def,
                    start,
                    len,
                  },
                ) if src_def == expected_def => {
                  let fields: Vec<ConstField> = {
                    let c = self.constants.as_ref().expect("constants");
                    c.fields[start as usize..start as usize + len as usize].to_vec()
                  };
                  let env = Some((cur_ty, expected_def));
                  if mode.written()
                    && !reported_error
                    && let Ok(Some(missing)) =
                      self.const_object_missing_required(expected_def, &fields, env, library)
                  {
                    reported_error = true;
                    self.report_const_mismatch(
                      use_at,
                      node,
                      source,
                      const_def,
                      Some(cur_ty),
                      mode,
                      ConstMismatch::MissingField {
                        def: expected_def,
                        field: missing,
                      },
                    );
                  }
                  let from = self.items.len();
                  let entries = self.entries.len();
                  write_stack.push(WriteTask::CloseObject {
                    object: id,
                    from,
                    entries,
                  });
                  let mut pending_fields: Vec<WriteTask> = Vec::with_capacity(fields.len());
                  for f in &fields {
                    self.entries.push(ObjectEntry {
                      field: f.field,
                      name: f.name,
                      value: ValueId::new(0),
                    });
                    let field_ty = self.under(f.field, env, library).ok().and_then(|e| e.ty);
                    if let Some(field_ty) = field_ty {
                      pending_fields.push(WriteTask::Val {
                        val_idx: f.val,
                        ty: field_ty,
                        root: false,
                      });
                    } else {
                      // Matches `plan_const_copy`'s fallback 1 unresolved row.
                      let child_at =
                        self.constants.as_ref().expect("constants").vals[f.val as usize].at;
                      let _ = self.push(child_at, Mode::Copied, node);
                    }
                  }
                  for child in pending_fields.into_iter().rev() {
                    write_stack.push(child);
                  }
                }
                (Some(base), _) => match self.coerce_const_scalar(val_idx, cval.kind, def, base) {
                  Ok((coerced, ident)) => {
                    self.give_const_scalar(id, coerced);
                    if let Some(last) = self.idents.last_mut() {
                      last.ident = ident;
                    }
                  }
                  Err(mismatch) => {
                    if mode.written() && !reported_error {
                      reported_error = true;
                      self.report_const_mismatch(
                        use_at,
                        node,
                        source,
                        const_def,
                        Some(cur_ty),
                        mode,
                        mismatch,
                      );
                    }
                  }
                },
                (None, _) => {}
              },
              _ => {}
            },
          }
        }
      }
    }
  }

  /// Writes a scalar [`ConstValKind`] onto `ModelBuilder` value row `id`, reusing leaf rows.
  fn give_const_scalar(&mut self, id: ValueId, kind: ConstValKind) {
    match kind {
      ConstValKind::Bool(flag) => self.builder.set_bool(id, flag),
      ConstValKind::Char(ch) => self.builder.set_char(id, ch),
      ConstValKind::Int { row, .. } => self.builder.give_int(id, row),
      ConstValKind::Float { row, .. } => self.builder.give_float(id, row),
      ConstValKind::String(text) => self.builder.give_string(id, text),
      ConstValKind::Bytes(bytes) => self.builder.give_bytes(id, bytes),
      ConstValKind::Enum { def, member } => self.builder.set_enum(id, def, member),
      ConstValKind::Literal { row, .. } => self.builder.give_literal(id, row),
      ConstValKind::Null => self.builder.set_null(id),
      ConstValKind::Unresolved
      | ConstValKind::List { .. }
      | ConstValKind::Set { .. }
      | ConstValKind::Map { .. }
      | ConstValKind::Object { .. } => {}
    }
  }

  /// Reports `constant-enum-collision` at the use, labelled at both the constant definition and
  /// the colliding enum value.
  fn report_constant_enum_collision(
    &mut self,
    use_at: Location,
    const_def: DefId,
    enum_def: DefId,
    enum_member: MemberId,
    written_sym: Sym,
  ) {
    let kind = DiagnosticKind::ConstantEnumCollision;
    let written = Excerpt(self.builder.spelling(written_sym));
    let const_name = Excerpt(self.builder.def_name(const_def));
    let enum_name = Excerpt(self.builder.def_name(enum_def));
    let mut report = Diagnostic::builder(kind.code(), use_at)
      .severity(kind.severity())
      .message(format!(
        "`{written}` names both the constant `{const_name}` and a value of the enum `{enum_name}`"
      ))
      .primary_label(kind.title());
    let const_loc = self.builder.def_location(const_def);
    if !const_loc.is_entire() {
      report = report.label(const_loc, "constant defined here");
    }
    if let Some(member_loc) = self.builder.member_location(enum_member)
      && !member_loc.is_entire()
    {
      report = report.label(member_loc, "enum value declared here");
    }
    self.reporter.report(
      report
        .help(format!(
          "write `{enum_name}::{written}` for the enum value, or rename the constant with `use … as`"
        ))
        .build(),
    );
  }

  /// Reports a constant copy hitting `Limits::max_values` or `Limits::max_value_steps`.
  fn report_const_copy_limit(&mut self, at: Location, budget: Budget) {
    let message = match budget {
      Budget::Steps => Message {
        text: format!(
          "copying this constant's value passes `Limits::max_value_steps`, {}, the steps the \
           analysis may take to complete values",
          self.values.max()
        ),
        help: Cow::Borrowed("raise the limit with `Limits::with_max_value_steps`"),
      },
      Budget::Values => Message {
        text: format!(
          "copying this constant's value passes `Limits::max_values`, {}, the values the analysis \
           may read and make",
          self.raw.budget.max()
        ),
        help: Cow::Borrowed("raise the limit with `Limits::with_max_values`"),
      },
    };
    self.report_limit(at, budget.spent(), message);
  }

  /// Reports a mismatch when a constant's value does not fit the expected type at a use (DC16),
  /// located at `use_at` and labelled at the constant's definition.
  #[allow(
    clippy::too_many_arguments,
    reason = "diagnostic needs use site, node, source, constant def, expected type, mode, and mismatch"
  )]
  fn report_const_mismatch(
    &mut self,
    use_at: Location,
    node: u32,
    source: u32,
    const_def: DefId,
    ty: Option<TyId>,
    mode: Mode,
    mismatch: ConstMismatch,
  ) {
    let Mode::Written(site) = mode else {
      return;
    };
    let literal = match self.raw.nodes.get(node as usize).copied() {
      Some(raw) => Excerpt(self.raw.text(source, raw.span)),
      None => Excerpt(self.builder.def_name(const_def)),
    };
    let expected_name: &[u8] = match ty.and_then(|t| self.builder.ty_shape(t)) {
      Some(Shape::Named(def)) => self.builder.def_name(def),
      _ => b"",
    };
    let expected_name = Excerpt(expected_name);
    let width = Coded::Kind(DiagnosticKind::WidthOverflow);

    let (coded, message, help): (Coded, String, Option<String>) = match mismatch {
      ConstMismatch::Null => (
        Coded::Site,
        format!("the constant `{literal}` is `null`, where a non-null value is expected"),
        None,
      ),
      ConstMismatch::Kind => (
        Coded::Site,
        format!("the value of `{literal}` does not fit `{expected_name}`"),
        None,
      ),
      ConstMismatch::Range(range) => (
        if range.signed && range.width == 32 {
          Coded::Site
        } else {
          width
        },
        format!("the value of `{literal}` is out of the range of `{expected_name}`"),
        Some(range_help(range)),
      ),
      ConstMismatch::Infinite => (
        Coded::Site,
        format!(
          "the value of `{literal}` is not finite as a 64-bit float, which `{expected_name}` is"
        ),
        None,
      ),
      ConstMismatch::Single => (
        width,
        format!(
          "the value of `{literal}` is out of the range of `{expected_name}`, a 32-bit float"
        ),
        Some(String::from(
          "a 32-bit float holds the values below 2^128 - 2^103 in magnitude; one of that \
           magnitude or more rounds to infinity",
        )),
      ),
      ConstMismatch::Zero => (
        Coded::Kind(DiagnosticKind::NonZeroZero),
        format!("the value of `{literal}` is zero, and `{expected_name}` is never zero"),
        None,
      ),
      ConstMismatch::InexactInt { int_row, single } => {
        let exact = self
          .builder
          .int_row(int_row)
          .map_or("", |(_, _, text)| self.builder.kept_text(text));
        let float_kind = if single { "f32" } else { "f64" };
        (
          Coded::Site,
          format!(
            "the integer value of `{literal}` cannot be represented exactly as `{expected_name}`"
          ),
          Some(format!(
            "the exact integer value `{}` loses precision in `{float_kind}`",
            Excerpt(exact.as_bytes())
          )),
        )
      }
      ConstMismatch::InexactFloat { value } => (
        Coded::Site,
        format!(
          "the float value of `{literal}` cannot be represented exactly as `{expected_name}`"
        ),
        Some(format!(
          "the exact value is `{value}`; enable `Options::rounded_float_constants` to round float \
           constants to `f32`"
        )),
      ),
      ConstMismatch::Collection(expected) => {
        let message = match expected {
          Some(Collection::Set) => {
            format!("the value of `{literal}` is no set, and `{expected_name}` takes a set value")
          }
          Some(Collection::Map) => {
            format!("the value of `{literal}` is no map, and `{expected_name}` takes a map value")
          }
          None => {
            format!("the value of `{literal}` is a collection, and `{expected_name}` is none")
          }
        };
        (
          Coded::Kind(DiagnosticKind::CollectionLiteral),
          message,
          None,
        )
      }
      ConstMismatch::MissingField { def, field } => {
        let field_name = self
          .builder
          .member_name(field)
          .map_or(&[][..], |sym| self.builder.spelling(sym));
        (
          Coded::Schema(SchemaCode {
            code: schema::MISSING_REQUIRED_INPUT_OBJECT_FIELD,
            label: "missing required input object field",
          }),
          format!(
            "the value of `{literal}` omits the required field `{}` of `{}`",
            Excerpt(field_name),
            Excerpt(self.builder.def_name(def))
          ),
          None,
        )
      }
      ConstMismatch::DuplicateHeld { held } => {
        let what = match held {
          Held::Map => "two keys of the map",
          Held::List | Held::Set => "two elements of the set",
        };
        (
          Coded::Kind(DiagnosticKind::CollectionLiteral),
          format!("{what} in `{literal}` become equal at `{expected_name}`"),
          Some(String::from(
            "a set holds each element once, and a map each key once",
          )),
        )
      }
    };

    let mut report = match coded {
      Coded::Kind(kind) => Diagnostic::builder(kind.code(), use_at)
        .severity(kind.severity())
        .primary_label(kind.title()),
      Coded::Site => {
        let (code, label) = site.refusal();
        Diagnostic::builder(code, use_at).primary_label(label)
      }
      Coded::Schema(SchemaCode { code, label }) => {
        Diagnostic::builder(code, use_at).primary_label(label)
      }
    }
    .message(message);
    let const_loc = self.builder.def_location(const_def);
    if !const_loc.is_entire() {
      report = report.label(const_loc, "constant defined here");
    }
    if let Some(help) = help {
      report = report.help(help);
    }
    self.reporter.report(report.build());
  }

  /// Resolves an integer constant referenced inside a `bytes` list (`[B, 1]`).
  pub(super) fn const_byte(
    &mut self,
    child: u32,
    row: u32,
    tree: RawTree,
  ) -> Result<Option<u8>, Refused> {
    match self.lookup_constant(row, tree) {
      ConstantLookup::Found(const_def) => {
        let Some(constants) = self.constants.as_ref() else {
          return Ok(None);
        };
        let Some(idx) = constants.index_of(const_def) else {
          return Ok(None);
        };
        match constants.entries[idx].state {
          ConstState::Ready(v) => match constants.vals[v as usize].kind {
            ConstValKind::Unresolved => Ok(None),
            ConstValKind::Int {
              row: int_row,
              negative,
              bits,
              power,
            } => {
              if !number::fits(negative, bits, power, false, 8) {
                return Err(Refused {
                  node: child,
                  why: Why::ByteRange,
                });
              }
              let byte = self
                .builder
                .int_row(int_row)
                .and_then(|(_, mag, _)| mag.first().copied())
                .unwrap_or(0);
              Ok(Some(byte))
            }
            _ => Err(Refused {
              node: child,
              why: Why::Byte,
            }),
          },
          ConstState::Pending | ConstState::Cyclic => Ok(None),
        }
      }
      ConstantLookup::Ambiguous(ambig) => {
        self.report_ambiguous_constant_once(row, ambig);
        Ok(None)
      }
      ConstantLookup::NotConstant => {
        if let Some(Ok(None)) = self.check_non_constant_qualified_path(row, tree) {
          return Ok(None);
        }
        Err(Refused {
          node: child,
          why: Why::Byte,
        })
      }
    }
  }
}
