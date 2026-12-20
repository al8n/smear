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
  types::{Limit, Stop},
};

use super::{
  Base, Budget, Class, Coded, Coercion, Count, CountKey, DefaultedField, EnumAlias, FloatBase,
  Held, ID_RANGE, Ident, Identity, ListLevels, Making, MapTypes, Mode, Next, NullForbid,
  ObjectClass, Range, Refused, SchemaCode, SignedConversion, Site, Why,
  expr::ConstExprOutcome,
  number::{self, ExactFloat},
  range_help, unbuilt_count,
  union::{
    ConstEvalUnionTarget, ConstPlanKey, ConstUnionMatch, ConstUnionPick, FlatMember, TypedTarget,
    UnionObjectMatch,
  },
};

/// Sentinel `ConstVal` index pushed when an `EvalTask::Fill` detects a pure default cycle and
/// skips evaluating that omitted field's default.
const SKIPPED_FILL: u32 = u32::MAX;

/// Maximum number of cycle labels attached to a single `constant-cycle` diagnostic.
const MAX_CYCLE_LABELS: usize = 16;

/// Canonical source record key for [`Constants::float_rows`] so aliases and structural copies
/// sharing an integer or float row reuse one materialized `FloatRow`.
#[derive(Clone, Copy, PartialEq, Eq, PartialOrd, Ord)]
pub(super) enum FloatRowSrc {
  IntRow(u32),
  FloatRow(u32),
}

/// Canonical nullable type key for O(1) same-type sharing and coerced subtree caching.
#[derive(Clone, Copy, PartialEq, Eq, PartialOrd, Ord)]
pub(super) enum NullableTy {
  Named(TyId),
  List(TyId),
  Other(TyId),
}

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
  /// Cached coerced constant subtrees keyed by `(src_val_idx, canonical_nullable_dst_ty)`.
  coerced: BTreeMap<(u32, NullableTy), (u32, Option<Ident>)>,
  /// Cached float rows made when an integer or rounded float constant is used at `f32` or `f64`,
  /// keyed by the canonical source row and target precision.
  float_rows: BTreeMap<(FloatRowSrc, bool), u32>,
  /// Cached byte strings made when a string constant is used at `bytes`, keyed by canonical `Text`.
  string_bytes: BTreeMap<Text, Bytes>,
  /// Path rows for which `ambiguous-glob` has already been reported.
  ambiguous_reported: BTreeSet<u32>,
}

/// One constant definition tracked by coercion.
pub(super) struct ConstEntry {
  def: DefId,
  tree: u32,
  pub(super) ty: Option<TyId>,
  pub(super) state: ConstState,
}

/// Evaluation state of a constant definition.
#[derive(Clone, Copy)]
pub(super) enum ConstState {
  /// Not yet evaluated.
  Pending,
  /// Member of a cyclic constant SCC (`constant-cycle` already reported).
  Cyclic,
  /// Pre-evaluation hit a resource limit (`resource-limit` already reported).
  LimitExceeded,
  /// Evaluated into `Constants::vals[val]`.
  Ready(u32),
}

/// One evaluated value node inside [`Constants::vals`].
#[derive(Clone, Copy)]
pub(super) struct ConstVal {
  /// Location inside the constant's definition (used as the location of non-root copied rows).
  at: Location,
  /// Canonical nullable type this `ConstVal` was evaluated at.
  pub(super) ty: Option<NullableTy>,
  /// Exact total `ValueId` rows this subtree emits at its evaluated type (saturating at `u32::MAX`).
  rows: u32,
  /// True iff no `Unresolved` node or skipped default appears anywhere in this subtree.
  complete: bool,
  /// Root identity when this `ConstVal` is a leaf with an identity.
  ident: Option<Ident>,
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
    /// Canonical nullable closed `TyId` of the custom scalar (including generic arguments).
    ty: TyId,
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
  Variant {
    member: TyId,
    index: u32,
    inner: u32,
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
  /// Location of the constant that first caused this default node to be queued.
  owner_at: Location,
  /// Whether scanning this default node charges user `max_value_steps`.
  charged: bool,
}

/// Why pre-evaluation of a constant stopped early due to a resource limit.
#[derive(Clone, Copy)]
enum ConstEvalStop {
  Steps,
  Values,
  Built(Limit),
  /// A `resource-limit` diagnostic was already reported (e.g. expression or decimal limit, or a
  /// referenced dependency already hit a limit).
  AlreadyReported,
}

/// Why [`Coercion::plan_const_copy`] stopped early due to a resource limit.
#[derive(Clone, Copy)]
pub(super) enum PlanStop {
  Budget(Budget),
  Built(Limit),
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
  /// Enter a default fill: checks `active_fills` at evaluation time (not when scheduled by an
  /// enclosing object) and brackets the default subtree with [`EvalTask::LeaveFill`].
  Fill {
    key: CountKey,
    node: u32,
    ty: Option<TyId>,
    tree: RawTree,
    env: Option<(TyId, DefId)>,
  },
  /// Close a lone-value list wrapper around the top value on the result stack.
  WrapList {
    at: Location,
    ty: Option<NullableTy>,
  },
  /// Close a union `Variant` wrapper around the top value on the result stack.
  WrapVariant {
    at: Location,
    ty: Option<NullableTy>,
    member: TyId,
    index: u32,
  },
  /// Close a `List` / `Set` / `Map` built from results since `from`.
  CloseItems {
    at: Location,
    ty: Option<NullableTy>,
    held: Held,
    from: usize,
  },
  /// Close an `Object` built from results since `from` and entries since `entries`.
  CloseObject {
    at: Location,
    ty: Option<NullableTy>,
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
#[derive(Clone, Copy)]
pub(super) struct CopyPlan {
  /// Exact total number of `ValueId` rows this copy will emit (including lone-value list wrappers).
  pub(super) total_rows: u32,
  /// Number of lone-value list wrapper rows around the constant's root row.
  pub(super) list_wrappers: u32,
  /// Whether every scalar, structural match, required field, and set/map uniqueness check fits.
  pub(super) fits: bool,
  /// Identity of the root value (when `list_wrappers == 0` and root is a fitting leaf).
  pub(super) root_ident: Option<Ident>,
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
  /// Close a union `Variant` row from `from`.
  CloseVariant {
    variant: ValueId,
    member: TyId,
    index: u32,
    from: usize,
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
  fn push_val(
    &mut self,
    at: Location,
    ty: Option<NullableTy>,
    rows: u32,
    complete: bool,
    ident: Option<Ident>,
    kind: ConstValKind,
  ) -> u32 {
    let idx = dense(self.vals.len());
    self.vals.push(ConstVal {
      at,
      ty,
      rows,
      complete,
      ident,
      kind,
    });
    idx
  }
}

/// Reusable generation-stamped BFS scratch for reporting all constant cycles in `O(V + E)` total.
struct CycleBfs {
  mark: Vec<u32>,
  parent: Vec<(u32, usize)>,
  queue: VecDeque<u32>,
  epoch: u32,
}

impl CycleBfs {
  fn new(total: usize) -> Self {
    Self {
      mark: vec![0; total],
      parent: vec![(0, 0); total],
      queue: VecDeque::new(),
      epoch: 0,
    }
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
  /// output objects when `leans` is true, and input unions / leaning unions).
  pub(super) fn takes_value(
    &mut self,
    ty: Option<TyId>,
    leans: bool,
    charged: bool,
    library: bool,
  ) -> Result<bool, Stop> {
    let Some(mut ty) = ty else {
      return Ok(false);
    };
    if !self.builder.ty_closed(ty) {
      return Ok(false);
    }
    loop {
      match self.builder.ty_shape(ty) {
        Some(Shape::List(element)) => {
          if element == ty {
            return Ok(false);
          }
          ty = element;
        }
        Some(Shape::Named(def)) => {
          if self.base(def, ty, leans).is_some() {
            return Ok(true);
          }
          return self.union_takes_value(ty, leans, charged, library);
        }
        Some(Shape::Param(_) | Shape::Unresolved) | None => return Ok(false),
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
  /// the enum expected by `ty` (peeling lists for lone-value coercion and flattening unions, C2
  /// item 3 & §7.3 RN6).
  pub(super) fn constant_enum_collision(
    &mut self,
    row: u32,
    ty: TyId,
    charged: bool,
    library: bool,
  ) -> Result<Option<(DefId, MemberId, Sym)>, Stop> {
    let Some(path) = self.raw.paths.get(row as usize).copied() else {
      return Ok(None);
    };
    if !matches!(path.root, Root::Relative) {
      return Ok(None);
    }
    let segments = self.raw.path_segments(path);
    if segments.len() != 1 {
      return Ok(None);
    }
    let written_sym = segments[0].0;
    let mut inner = ty;
    loop {
      match self.builder.ty_shape(inner) {
        Some(Shape::List(element)) => {
          if element == inner {
            return Ok(None);
          }
          inner = element;
        }
        Some(Shape::Named(def)) => {
          if self.builder.def_kind(def) == Some(DefKind::Enum) {
            return Ok(
              self
                .members
                .get(&(def, written_sym))
                .copied()
                .map(|member| (def, member, written_sym)),
            );
          }
          if self.builder.def_kind(def) == Some(DefKind::Union)
            && self.builder.ty_closed(inner)
            && let Some(flat_idx) = self.flat_union(inner, charged, library)?
          {
            let leaf_len = self.unions.flattened[flat_idx].leaves.len();
            for i in 0..leaf_len {
              if charged && !self.charge(1) {
                return Err(Stop::Steps);
              }
              let leaf_ty = self.unions.flattened[flat_idx].leaves[i].ty;
              if let Some(Shape::Named(enum_def)) = self.builder.ty_shape(leaf_ty)
                && self.builder.def_kind(enum_def) == Some(DefKind::Enum)
                && let Some(&member) = self.members.get(&(enum_def, written_sym))
              {
                return Ok(Some((enum_def, member, written_sym)));
              }
            }
          }
          return Ok(None);
        }
        _ => return Ok(None),
      }
    }
  }

  /// Canonical nullable type key for `ty` (strips only the outermost non-null marker).
  fn nullable_ty(&mut self, ty: TyId) -> NullableTy {
    match self.builder.ty_shape(ty) {
      Some(Shape::Named(def)) => NullableTy::Named(self.nullable(ty, def)),
      Some(Shape::List(elem)) => NullableTy::List(elem),
      _ => NullableTy::Other(ty),
    }
  }

  /// Appends one [`ConstVal`] into `Constants::vals`, enforcing the analysis-wide `max_values`
  /// ceiling when `charged`.
  #[allow(
    clippy::too_many_arguments,
    reason = "records the full metadata of one ConstVal alongside the budget flag"
  )]
  fn try_push_const_val(
    &mut self,
    at: Location,
    ty: Option<NullableTy>,
    rows: u32,
    complete: bool,
    ident: Option<Ident>,
    kind: ConstValKind,
    charged: bool,
  ) -> Result<u32, ConstEvalStop> {
    let max_vals = self.raw.budget.max().max(1) as usize;
    let constants = self.constants.as_mut().expect("constants");
    if charged && constants.vals.len() >= max_vals {
      return Err(ConstEvalStop::Values);
    }
    Ok(constants.push_val(at, ty, rows, complete, ident, kind))
  }

  /// Whether `node` in `tree` evaluates to `null` (literal `null`, `const { null }`, or a direct
  /// or chained constant whose value is `null`, excluding `constant-enum-collision` sites where C2
  /// governs).
  pub(super) fn is_null_value(&mut self, node: u32, ty: Option<TyId>, tree: RawTree) -> bool {
    match self.kind(node) {
      RawKind::Null => true,
      RawKind::Path(row) if self.constants.is_some() => {
        if let Some(expected_ty) = ty {
          let library = tree.source < self.supplied;
          match self.constant_enum_collision(row, expected_ty, !library, library) {
            Ok(Some(_)) | Err(_) => return false,
            Ok(None) => {}
          }
        }
        let ConstantLookup::Found(const_def) = self.lookup_constant(row, tree) else {
          return false;
        };
        let Some(constants) = self.constants.as_ref() else {
          return false;
        };
        let Some(idx) = constants.index_of(const_def) else {
          return false;
        };
        matches!(
          constants.entries[idx].state,
          ConstState::Ready(v) if matches!(constants.vals[v as usize].kind, ConstValKind::Null)
        )
      }
      _ => false,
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
      coerced: BTreeMap::new(),
      float_rows: BTreeMap::new(),
      string_bytes: BTreeMap::new(),
      ambiguous_reported: BTreeSet::new(),
    }));

    // Phase A: build dependency graph over constants `0..n` and discovered `DefaultFill` nodes `n..`.
    // Every node read, object field lookup, and omitted default edge charges `max_value_steps`
    // (§5.5); exhausting the budget stops cleanly without evaluating an incomplete graph.
    let mut edges: Vec<GraphEdge> = Vec::new();
    let mut default_nodes: Vec<DefaultNode> = Vec::new();
    let mut default_ids: BTreeMap<CountKey, u32> = BTreeMap::new();
    let mut scan_stack: Vec<(u32, Option<TyId>, RawTree)> = Vec::new();
    let mut seen_targets: BTreeSet<u32> = BTreeSet::new();
    let mut graph_stop: Option<(Location, Stop)> = None;

    let mut next_node: usize = 0;
    'graph: loop {
      let total = n.saturating_add(default_nodes.len());
      if next_node >= total {
        break;
      }
      let from = dense(next_node);
      let (tree_id, root_ty, root_env, owner_at, node_charged) = if next_node < n {
        let (def, tree_id, ty) = {
          let constants = self.constants.as_ref().expect("constants initialized");
          let entry = &constants.entries[next_node];
          (entry.def, entry.tree, entry.ty)
        };
        let at = self.builder.def_location(def);
        let src_charged = self
          .raw
          .trees
          .get(tree_id as usize)
          .is_some_and(|t| t.source >= self.supplied);
        (tree_id, ty, None, at, src_charged)
      } else {
        let d = default_nodes[next_node - n];
        let env = d.key.env.and_then(|env_ty| {
          let owner = self
            .raw
            .trees
            .get(d.key.tree as usize)
            .and_then(|t| t.owner)?;
          Some((env_ty, owner))
        });
        (d.key.tree, d.key.ty, env, d.owner_at, d.charged)
      };
      next_node = next_node.saturating_add(1);

      let Some(tree) = self.raw.trees.get(tree_id as usize).copied() else {
        continue;
      };
      let charged = node_charged || tree.source >= self.supplied;
      let library = !charged;
      seen_targets.clear();
      scan_stack.clear();
      scan_stack.push((tree.root, root_ty, tree));
      while let Some((node, ty, tree)) = scan_stack.pop() {
        if charged && !self.charge(1) {
          graph_stop = Some((owner_at, Stop::Steps));
          break 'graph;
        }
        let Some(raw) = self.raw.nodes.get(node as usize).copied() else {
          continue;
        };
        match raw.kind {
          RawKind::Refused => continue,
          RawKind::Typed(raw_type) => {
            if let Some(closed_ty) = ty.filter(|&t| self.builder.ty_closed(t)) {
              if let Some(Shape::List(elem)) = self.builder.ty_shape(closed_ty) {
                let peeked = match self.resolve_raw_type_silent(raw_type, tree, root_env, library) {
                  Ok(r) => r,
                  Err(stop) => {
                    graph_stop = Some((owner_at, stop));
                    break 'graph;
                  }
                };
                if !peeked.is_some_and(|t| self.same_nullable(t, closed_ty)) {
                  scan_stack.push((node, Some(elem), tree));
                  continue;
                }
              } else if let Some(Shape::Named(u_def)) = self.builder.ty_shape(closed_ty)
                && self.builder.def_kind(u_def) == Some(DefKind::Union)
              {
                let peeked = match self.resolve_raw_type_silent(raw_type, tree, root_env, library) {
                  Ok(r) => r,
                  Err(stop) => {
                    graph_stop = Some((owner_at, stop));
                    break 'graph;
                  }
                };
                if let Some(t_ty) = peeked {
                  let target_ty = if self.same_nullable(t_ty, closed_ty) {
                    closed_ty
                  } else {
                    let nullable = self.builder.intern_nullness(t_ty, false);
                    self.non_null_of_nullable(nullable)
                  };
                  scan_stack.push((node.saturating_add(1), Some(target_ty), tree));
                  continue;
                }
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
                graph_stop = Some((owner_at, stop));
                break 'graph;
              }
            };
            if let Some(Shape::List(elem)) = self.builder.ty_shape(closed_ty)
              && !peeked.is_some_and(|t| self.same_nullable(t, closed_ty))
            {
              scan_stack.push((node, Some(elem), tree));
              continue;
            }
            let target_obj: Option<(DefId, TyId)> = if peeked
              .is_some_and(|t| self.same_nullable(t, closed_ty))
              && let Some(Shape::Named(def)) = self.builder.ty_shape(closed_ty)
              && let Some(Base::Object(obj_def)) = self.base(def, closed_ty, false)
            {
              Some((obj_def, closed_ty))
            } else if let Some(t_ty) = peeked
              && let Some(Shape::Named(u_def)) = self.builder.ty_shape(closed_ty)
              && self.builder.def_kind(u_def) == Some(DefKind::Union)
            {
              let flat_idx = match self.flat_union(closed_ty, charged, library) {
                Ok(idx) => idx,
                Err(stop) => {
                  graph_stop = Some((owner_at, stop));
                  break 'graph;
                }
              };
              if let Some(flat_idx) = flat_idx {
                let target =
                  match self.match_typed_against_union(t_ty, closed_ty, flat_idx, false, charged) {
                    Ok(t) => t,
                    Err(stop) => {
                      graph_stop = Some((owner_at, stop));
                      break 'graph;
                    }
                  };
                match target {
                  TypedTarget::Leaf(leaf) => match self.builder.ty_shape(leaf.ty) {
                    Some(Shape::Named(obj_def))
                      if self.builder.def_kind(obj_def) == Some(DefKind::InputObject) =>
                    {
                      Some((obj_def, self.non_null_of_nullable(leaf.ty)))
                    }
                    _ => None,
                  },
                  TypedTarget::ExactSelf => match self.match_object_against_union(
                    closed_ty,
                    self.kept_block_node(node).is_some(),
                    false,
                    charged,
                    library,
                  ) {
                    Ok(UnionObjectMatch::Object {
                      obj_def, obj_ty, ..
                    }) => Some((obj_def, obj_ty)),
                    Ok(_) => None,
                    Err(stop) => {
                      graph_stop = Some((owner_at, stop));
                      break 'graph;
                    }
                  },
                  TypedTarget::SubUnion(sub) => match self.match_object_against_union(
                    sub.ty,
                    self.kept_block_node(node).is_some(),
                    false,
                    charged,
                    library,
                  ) {
                    Ok(UnionObjectMatch::Object {
                      obj_def, obj_ty, ..
                    }) => Some((obj_def, obj_ty)),
                    Ok(_) => None,
                    Err(stop) => {
                      graph_stop = Some((owner_at, stop));
                      break 'graph;
                    }
                  },
                  _ => None,
                }
              } else {
                None
              }
            } else {
              None
            };
            if let Some((obj_def, obj_ty)) = target_obj {
              let Some(fields) = self.fields_of(node, obj_def, first, charged) else {
                graph_stop = Some((owner_at, Stop::Steps));
                break 'graph;
              };
              let env = Some((obj_ty, obj_def));
              let mut merge = self.merge(obj_def, fields);
              while let Some(next) = self.next(&mut merge) {
                if charged && !self.charge(1) {
                  graph_stop = Some((owner_at, Stop::Steps));
                  break 'graph;
                }
                match next {
                  Next::Set(set) => match self.under(set.field, env, library) {
                    Ok(expected) => scan_stack.push((set.node, expected.ty, tree)),
                    Err(stop) => {
                      graph_stop = Some((owner_at, stop));
                      break 'graph;
                    }
                  },
                  Next::Default(DefaultedField {
                    field,
                    tree: default_tree,
                  }) => {
                    if self.refused_tree(default_tree) {
                      continue;
                    }
                    let expected = match self.under(field, env, library) {
                      Ok(expected) => expected,
                      Err(stop) => {
                        graph_stop = Some((owner_at, stop));
                        break 'graph;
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
                          owner_at,
                          charged,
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
            } else {
              self.push_raw_children(node, raw, None, tree, &mut scan_stack);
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
          Some(ty) if matches!(self.builder.ty_shape(ty), Some(Shape::Named(u)) if self.builder.def_kind(u) == Some(DefKind::Union)) =>
          {
            if let RawKind::Object(first) = raw.kind {
              let matched = match self.match_object_against_union(
                ty,
                self.kept_block_node(node).is_some(),
                false,
                charged,
                library,
              ) {
                Ok(m) => m,
                Err(stop) => {
                  graph_stop = Some((owner_at, stop));
                  break 'graph;
                }
              };
              if let UnionObjectMatch::Object {
                obj_def, obj_ty, ..
              } = matched
              {
                let Some(fields) = self.fields_of(node, obj_def, first, charged) else {
                  graph_stop = Some((owner_at, Stop::Steps));
                  break 'graph;
                };
                let env = Some((obj_ty, obj_def));
                let mut merge = self.merge(obj_def, fields);
                while let Some(next) = self.next(&mut merge) {
                  if charged && !self.charge(1) {
                    graph_stop = Some((owner_at, Stop::Steps));
                    break 'graph;
                  }
                  match next {
                    Next::Set(set) => match self.under(set.field, env, library) {
                      Ok(expected) => scan_stack.push((set.node, expected.ty, tree)),
                      Err(stop) => {
                        graph_stop = Some((owner_at, stop));
                        break 'graph;
                      }
                    },
                    Next::Default(DefaultedField {
                      field,
                      tree: default_tree,
                    }) => {
                      if self.refused_tree(default_tree) {
                        continue;
                      }
                      let expected = match self.under(field, env, library) {
                        Ok(expected) => expected,
                        Err(stop) => {
                          graph_stop = Some((owner_at, stop));
                          break 'graph;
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
                            owner_at,
                            charged,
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
                continue;
              }
            }
            if matches!(raw.kind, RawKind::List | RawKind::Set | RawKind::Map) {
              let flat_idx = match self.flat_union(ty, charged, library) {
                Ok(idx) => idx,
                Err(stop) => {
                  graph_stop = Some((owner_at, stop));
                  break 'graph;
                }
              };
              if let Some(flat_idx) = flat_idx {
                let candidates =
                  match self.aggregate_candidate_leaves(flat_idx, raw.kind, false, charged) {
                    Ok(c) => c,
                    Err(stop) => {
                      graph_stop = Some((owner_at, stop));
                      break 'graph;
                    }
                  };
                let selected = if candidates.len() == 1 {
                  Some(candidates[0])
                } else if candidates.len() > 1 {
                  let mut matched: Vec<FlatMember> = Vec::new();
                  for &leaf in &candidates {
                    let leaf_nn = self.non_null_of_nullable(leaf.ty);
                    match self
                      .node_fits_member(node, leaf_nn, tree, root_env, false, false, charged)
                    {
                      Ok(true) => matched.push(leaf),
                      Ok(false) => {}
                      Err(stop) => {
                        graph_stop = Some((owner_at, stop));
                        break 'graph;
                      }
                    }
                  }
                  if matched.is_empty() {
                    for &leaf in &candidates {
                      let leaf_nn = self.non_null_of_nullable(leaf.ty);
                      match self
                        .node_fits_member(node, leaf_nn, tree, root_env, false, true, charged)
                      {
                        Ok(true) => matched.push(leaf),
                        Ok(false) => {}
                        Err(stop) => {
                          graph_stop = Some((owner_at, stop));
                          break 'graph;
                        }
                      }
                    }
                  }
                  (matched.len() == 1).then(|| matched[0])
                } else {
                  None
                };
                if let Some(leaf) = selected {
                  let leaf_nn = self.non_null_of_nullable(leaf.ty);
                  match self.builder.ty_shape(leaf_nn) {
                    Some(Shape::List(elem)) => {
                      self.push_raw_children(node, raw, Some(elem), tree, &mut scan_stack);
                      continue;
                    }
                    Some(Shape::Named(d)) => match self.base(d, leaf_nn, false) {
                      Some(Base::Set(elem)) => {
                        self.push_raw_children(node, raw, Some(elem), tree, &mut scan_stack);
                        continue;
                      }
                      Some(Base::Map(types)) => {
                        self.push_raw_map_children(node, raw, types, tree, &mut scan_stack);
                        continue;
                      }
                      _ => {}
                    },
                    _ => {}
                  }
                }
              }
            }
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
                graph_stop = Some((owner_at, Stop::Steps));
                break 'graph;
              };
              let env = Some((ty, def));
              let mut merge = self.merge(def, fields);
              while let Some(next) = self.next(&mut merge) {
                if charged && !self.charge(1) {
                  graph_stop = Some((owner_at, Stop::Steps));
                  break 'graph;
                }
                match next {
                  Next::Set(set) => match self.under(set.field, env, library) {
                    Ok(expected) => scan_stack.push((set.node, expected.ty, tree)),
                    Err(stop) => {
                      graph_stop = Some((owner_at, stop));
                      break 'graph;
                    }
                  },
                  Next::Default(DefaultedField {
                    field,
                    tree: default_tree,
                  }) => {
                    if self.refused_tree(default_tree) {
                      continue;
                    }
                    let expected = match self.under(field, env, library) {
                      Ok(expected) => expected,
                      Err(stop) => {
                        graph_stop = Some((owner_at, stop));
                        break 'graph;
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
                          owner_at,
                          charged,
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
            }
            Class::Leaf(Base::Bytes) if matches!(raw.kind, RawKind::List) => {
              // Elements of a `bytes` list may reference integer constants.
              self.push_raw_children(node, raw, None, tree, &mut scan_stack);
            }
            Class::Leaf(Base::Kept) => {
              // Custom scalar non-path literals are kept verbatim and do not evaluate inner paths.
            }
            Class::NoValue | Class::Null | Class::NotNull | Class::Leaf(_) | Class::Refused => {}
          },
        }
      }
    }

    if let Some((at, stop)) = graph_stop {
      self.report_const_prepass_stop(at, stop);
      if let Some(constants) = self.constants.as_mut() {
        for entry in &mut constants.entries {
          entry.state = ConstState::LimitExceeded;
        }
      }
      return;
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

    // Mark all cyclic constant SCCs in one O(V) pass.
    let mut cyclic_leader: Vec<bool> = vec![false; n];
    let mut has_multi_node_cycle = false;
    for leader in 0..n {
      if least[leader] as usize == leader && (scc_size[leader] > 1 || self_edge[leader]) {
        cyclic_leader[leader] = true;
        if !self_edge[leader] {
          has_multi_node_cycle = true;
        }
      }
    }
    let mut cyclic_node: Vec<bool> = vec![false; total];
    for node in 0..total {
      let leader = least[node] as usize;
      if leader < n && cyclic_leader[leader] {
        cyclic_node[node] = true;
        if node < n
          && let Some(constants) = self.constants.as_mut()
        {
          constants.entries[node].state = ConstState::Cyclic;
        }
      }
    }

    // Report `constant-cycle` once per cyclic SCC at its least constant in O(V + E) total.
    let mut bfs = has_multi_node_cycle.then(|| CycleBfs::new(total));
    for leader in 0..n {
      if !cyclic_leader[leader] {
        continue;
      }
      self.report_constant_cycle(
        dense(leader),
        self_edge[leader],
        &least,
        &edges,
        &offsets,
        bfs.as_mut(),
      );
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
      self.eval_constant(idx);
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
    has_self_edge: bool,
    least: &[u32],
    edges: &[GraphEdge],
    offsets: &[usize],
    bfs: Option<&mut CycleBfs>,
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

    let mut cycle_edges: Vec<usize> = Vec::new();
    if has_self_edge {
      let start = offsets[leader as usize];
      let end = offsets[leader as usize + 1];
      if let Some(offset) = edges[start..end].iter().position(|e| e.to == leader) {
        cycle_edges.push(start + offset);
      }
    } else if let Some(bfs) = bfs {
      // Generation-stamped iterative BFS within this SCC (disjoint across leaders => O(V + E)
      // total across the whole graph).
      bfs.epoch = bfs.epoch.saturating_add(1);
      let epoch = bfs.epoch;
      bfs.queue.clear();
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
        if bfs.mark[e.to as usize] != epoch {
          bfs.mark[e.to as usize] = epoch;
          bfs.parent[e.to as usize] = (leader, edge_idx);
          bfs.queue.push_back(e.to);
        }
      }

      while closing_edge.is_none() {
        let Some(cur) = bfs.queue.pop_front() else {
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
          if bfs.mark[e.to as usize] != epoch {
            bfs.mark[e.to as usize] = epoch;
            bfs.parent[e.to as usize] = (cur, edge_idx);
            bfs.queue.push_back(e.to);
          }
        }
      }

      if let Some((mut cur, last_edge)) = closing_edge {
        cycle_edges.push(last_edge);
        while cur != leader {
          let (prev, edge_idx) = bfs.parent[cur as usize];
          cycle_edges.push(edge_idx);
          cur = prev;
        }
        cycle_edges.reverse();
      }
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
  /// Budget exhaustion reports `resource-limit` and marks the entry [`ConstState::LimitExceeded`]
  /// so no partially evaluated constant is ever treated as ready.
  fn eval_constant(&mut self, idx: usize) {
    let (def, tree_id, ty) = {
      let Some(constants) = self.constants.as_ref() else {
        return;
      };
      let entry = &constants.entries[idx];
      if !matches!(entry.state, ConstState::Pending) {
        return;
      }
      (entry.def, entry.tree, entry.ty)
    };
    let owner_at = self.builder.def_location(def);
    let Some(tree) = self.raw.trees.get(tree_id as usize).copied() else {
      let val = self.constants.as_mut().expect("constants").push_val(
        Location::entire(0),
        None,
        1,
        false,
        None,
        ConstValKind::Unresolved,
      );
      self.constants.as_mut().expect("constants").entries[idx].state = ConstState::Ready(val);
      return;
    };

    let charged = tree.source >= self.supplied;
    match self.eval_tree_to_const_val(tree, ty, charged) {
      Ok(val) => {
        if let Some(constants) = self.constants.as_mut() {
          constants.entries[idx].state = ConstState::Ready(val);
        }
      }
      Err(stop) => {
        match stop {
          ConstEvalStop::Steps => self.report_const_prepass_stop(owner_at, Stop::Steps),
          ConstEvalStop::Values => self.report_const_copy_limit(owner_at, Budget::Values),
          ConstEvalStop::Built(limit) => {
            self.report_const_prepass_stop(owner_at, Stop::Built(limit));
          }
          ConstEvalStop::AlreadyReported => {}
        }
        if let Some(constants) = self.constants.as_mut() {
          constants.entries[idx].state = ConstState::LimitExceeded;
        }
      }
    }
  }

  /// Reports a `resource-limit` encountered while reading or pre-evaluating a constant.
  fn report_const_prepass_stop(&mut self, at: Location, stop: Stop) {
    let message = match stop {
      Stop::Steps => Message {
        text: format!(
          "evaluating this constant passes `Limits::max_value_steps`, {}, the steps the analysis \
           may take to complete values",
          self.values.max()
        ),
        help: Cow::Borrowed("raise the limit with `Limits::with_max_value_steps`"),
      },
      Stop::Built(_) => self.stopped(stop, "this constant's value takes"),
    };
    self.limit(at, stop, message);
  }

  /// Evaluates `tree` against `ty` silently into `Constants::vals`, returning the root `ConstVal`
  /// index. Never recurses; charges the analysis-wide `max_value_steps` and `max_values` budgets.
  fn eval_tree_to_const_val(
    &mut self,
    root_tree: RawTree,
    root_ty: Option<TyId>,
    charged: bool,
  ) -> Result<u32, ConstEvalStop> {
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
        EvalTask::Fill {
          key,
          node,
          ty,
          tree,
          env,
        } => {
          // Bracket exactly this one default subtree in `active_fills`: sibling fields and outer
          // objects are not masked, and purely recursive defaults stop on their first cycle.
          if !active_fills.insert(key) {
            results.push((SKIPPED_FILL, None));
            continue;
          }
          stack.push(EvalTask::LeaveFill(key));
          stack.push(EvalTask::Node {
            node,
            ty,
            tree,
            env,
            forbid_null: false,
          });
        }
        EvalTask::WrapList { at, ty } => {
          let Some((inner, _)) = results.pop() else {
            continue;
          };
          let (inner_rows, inner_complete) = {
            let constants = self.constants.as_ref().expect("constants");
            let c = constants.vals[inner as usize];
            (c.rows, c.complete)
          };
          let start = {
            let constants = self.constants.as_mut().expect("constants");
            let start = dense(constants.items.len());
            constants.items.push(inner);
            start
          };
          let val = self.try_push_const_val(
            at,
            ty,
            inner_rows.saturating_add(1),
            inner_complete,
            None,
            ConstValKind::List { start, len: 1 },
            charged,
          )?;
          results.push((val, None));
        }
        EvalTask::WrapVariant {
          at,
          ty,
          member,
          index,
        } => {
          let Some((inner, _)) = results.pop() else {
            continue;
          };
          let (inner_unresolved, inner_rows, inner_complete) = {
            let constants = self.constants.as_ref().expect("constants");
            let c = constants.vals[inner as usize];
            (
              matches!(c.kind, ConstValKind::Unresolved),
              c.rows,
              c.complete,
            )
          };
          let val = if inner_unresolved {
            self.try_push_const_val(at, ty, 1, false, None, ConstValKind::Unresolved, charged)?
          } else {
            self.try_push_const_val(
              at,
              ty,
              inner_rows.saturating_add(1),
              inner_complete,
              None,
              ConstValKind::Variant {
                member,
                index,
                inner,
              },
              charged,
            )?
          };
          results.push((val, None));
        }
        EvalTask::CloseItems { at, ty, held, from } => {
          let duplicate = if matches!(held, Held::Set | Held::Map) {
            let step = match held {
              Held::Map => 2,
              Held::List | Held::Set => 1,
            };
            let idents: Vec<Option<Ident>> = results[from..].iter().map(|&(_, id)| id).collect();
            self
              .check_idents_duplicate(&idents, step, charged)
              .map_err(|stop| match stop {
                Stop::Steps => ConstEvalStop::Steps,
                Stop::Built(limit) => ConstEvalStop::Built(limit),
              })?
          } else {
            false
          };
          let val = if duplicate {
            self.try_push_const_val(at, ty, 1, false, None, ConstValKind::Unresolved, charged)?
          } else {
            let mut total_rows: u32 = 1;
            let mut complete = true;
            {
              let constants = self.constants.as_ref().expect("constants");
              for &(item, _) in &results[from..] {
                let c = constants.vals[item as usize];
                total_rows = total_rows.saturating_add(c.rows);
                complete &= c.complete;
              }
            }
            let kind = match held {
              Held::List => {
                let constants = self.constants.as_mut().expect("constants");
                let start = dense(constants.items.len());
                let len = dense(results.len().saturating_sub(from));
                for &(item, _) in &results[from..] {
                  constants.items.push(item);
                }
                ConstValKind::List { start, len }
              }
              Held::Set => {
                let constants = self.constants.as_mut().expect("constants");
                let start = dense(constants.items.len());
                let len = dense(results.len().saturating_sub(from));
                for &(item, _) in &results[from..] {
                  constants.items.push(item);
                }
                ConstValKind::Set { start, len }
              }
              Held::Map => {
                let constants = self.constants.as_mut().expect("constants");
                let start = dense(constants.pairs.len());
                let mut slice = &results[from..];
                let mut count: u32 = 0;
                while let [(k, _), (v, _), rest @ ..] = slice {
                  constants.pairs.push((*k, *v));
                  count = count.saturating_add(1);
                  slice = rest;
                }
                ConstValKind::Map { start, len: count }
              }
            };
            self.try_push_const_val(at, ty, total_rows, complete, None, kind, charged)?
          };
          results.truncate(from);
          results.push((val, None));
        }
        EvalTask::CloseObject {
          at,
          ty,
          def,
          from,
          entries,
          valid,
          one_of,
        } => {
          let one_of_null = one_of
            && results.get(from).is_some_and(|&(val_idx, _)| {
              val_idx != SKIPPED_FILL
                && self.constants.as_ref().is_some_and(|constants| {
                  matches!(
                    constants.vals.get(val_idx as usize).map(|v| v.kind),
                    Some(ConstValKind::Null | ConstValKind::Unresolved)
                  )
                })
            });
          let val = if !valid || one_of_null {
            self.try_push_const_val(at, ty, 1, false, None, ConstValKind::Unresolved, charged)?
          } else {
            let mut total_rows: u32 = 1;
            let mut complete = true;
            let mut kept_count: u32 = 0;
            let start = {
              let constants = self.constants.as_mut().expect("constants");
              let start = dense(constants.fields.len());
              let open = &obj_entries[entries..];
              let made = &results[from..];
              let count = open.len().min(made.len());
              for (&(field, name), &(val_idx, _)) in open.iter().zip(made.iter()).take(count) {
                if val_idx == SKIPPED_FILL {
                  complete = false;
                  continue;
                }
                let c = constants.vals[val_idx as usize];
                total_rows = total_rows.saturating_add(c.rows);
                complete &= c.complete;
                constants.fields.push(ConstField {
                  field,
                  name,
                  val: val_idx,
                });
                kept_count = kept_count.saturating_add(1);
              }
              start
            };
            self.try_push_const_val(
              at,
              ty,
              total_rows,
              complete,
              None,
              ConstValKind::Object {
                def,
                start,
                len: kept_count,
              },
              charged,
            )?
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
            let val = self.try_push_const_val(
              Location::entire(tree.source),
              None,
              1,
              false,
              None,
              ConstValKind::Unresolved,
              charged,
            )?;
            results.push((val, None));
            continue;
          };
          let at = Location::new(tree.source, raw.span);
          if charged && !self.charge(1) {
            return Err(ConstEvalStop::Steps);
          }
          let ty_key = ty.map(|t| self.nullable_ty(t));

          // A `const { … }` block directly where a custom scalar is expected is always refused
          // (S5), even if it wraps a constant reference.
          if self.raw.is_block(node) && self.is_kept_scalar_ty(ty) {
            let val = self.try_push_const_val(
              at,
              ty_key,
              1,
              false,
              None,
              ConstValKind::Unresolved,
              charged,
            )?;
            results.push((val, None));
            continue;
          }

          // Handle closed union target inside constant evaluation (U3).
          if let Some(union_ty) = ty
            && self.builder.ty_closed(union_ty)
            && let Some(Shape::Named(u_def)) = self.builder.ty_shape(union_ty)
            && self.builder.def_kind(u_def) == Some(DefKind::Union)
          {
            let takes = self
              .union_takes_value(union_ty, false, charged, !charged)
              .map_err(|stop| match stop {
                Stop::Steps => ConstEvalStop::Steps,
                Stop::Built(limit) => ConstEvalStop::Built(limit),
              })?;
            if matches!(raw.kind, RawKind::Refused) || !takes {
              let val = self.try_push_const_val(
                at,
                ty_key,
                1,
                false,
                None,
                ConstValKind::Unresolved,
                charged,
              )?;
              results.push((val, None));
              continue;
            }
            if matches!(raw.kind, RawKind::Null) {
              let (kind, complete) = if forbid_null || self.builder.ty_non_null(union_ty) {
                (ConstValKind::Unresolved, false)
              } else {
                (ConstValKind::Null, true)
              };
              let val = self.try_push_const_val(at, ty_key, 1, complete, None, kind, charged)?;
              results.push((val, None));
              continue;
            }
            let picked = self
              .pick_union_member_for_const_eval(node, union_ty, tree, env, charged)
              .map_err(|stop| match stop {
                PlanStop::Budget(Budget::Steps) => ConstEvalStop::Steps,
                PlanStop::Budget(Budget::Values) => ConstEvalStop::Values,
                PlanStop::Built(limit) => ConstEvalStop::Built(limit),
              })?;
            if let Some(picked) = picked {
              let exact_self = picked.steps.is_empty();
              let mut step_union_ty = union_ty;
              for step in picked.steps {
                let step_key = Some(self.nullable_ty(step_union_ty));
                stack.push(EvalTask::WrapVariant {
                  at,
                  ty: step_key,
                  member: step.member_ty,
                  index: step.index,
                });
                step_union_ty = step.member_ty;
              }
              match picked.target {
                ConstEvalUnionTarget::TypedObject {
                  def: obj_def,
                  first,
                } => {
                  let obj_key = Some(self.nullable_ty(picked.target_ty));
                  self.eval_const_object(
                    node,
                    obj_def,
                    first,
                    Some(picked.target_ty),
                    obj_key,
                    tree,
                    env,
                    at,
                    charged,
                    &mut stack,
                    &mut results,
                    &mut obj_entries,
                  )?;
                }
                ConstEvalUnionTarget::KeptLiteral => {
                  let leaf_key = Some(self.nullable_ty(picked.target_ty));
                  let evaluated = self.eval_leaf_to_const_val(
                    node,
                    tree,
                    Some(picked.target_ty),
                    leaf_key,
                    Base::Kept,
                    at,
                    env,
                    charged,
                  )?;
                  results.push(evaluated);
                }
                ConstEvalUnionTarget::TypedInner {
                  node: inner_node,
                  forbid_null: inner_forbid_null,
                } => {
                  stack.push(EvalTask::Node {
                    node: inner_node,
                    ty: Some(picked.target_ty),
                    tree,
                    env,
                    forbid_null: if exact_self {
                      forbid_null || inner_forbid_null
                    } else {
                      inner_forbid_null
                    },
                  });
                }
                ConstEvalUnionTarget::Node => {
                  if let RawKind::Path(row) = raw.kind
                    && let ConstantLookup::Found(target_def) = self.lookup_constant(row, tree)
                  {
                    let evaluated =
                      self.eval_const_ref_to_val(at, row, target_def, picked.target_ty, charged)?;
                    if exact_self
                      && forbid_null
                      && matches!(
                        self
                          .constants
                          .as_ref()
                          .and_then(|c| c.vals.get(evaluated.0 as usize))
                          .map(|v| v.kind),
                        Some(ConstValKind::Null)
                      )
                    {
                      let val = self.try_push_const_val(
                        at,
                        ty_key,
                        1,
                        false,
                        None,
                        ConstValKind::Unresolved,
                        charged,
                      )?;
                      results.push((val, None));
                    } else {
                      results.push(evaluated);
                    }
                  } else {
                    stack.push(EvalTask::Node {
                      node,
                      ty: Some(picked.target_ty),
                      tree,
                      env,
                      forbid_null: exact_self && forbid_null,
                    });
                  }
                }
              }
            } else {
              let val = self.try_push_const_val(
                at,
                ty_key,
                1,
                false,
                None,
                ConstValKind::Unresolved,
                charged,
              )?;
              results.push((val, None));
            }
            continue;
          }

          // Handle typed forms `T(v)` and `T { … }` inside constant values.
          if let RawKind::Typed(raw_type) = raw.kind {
            let Some(closed_ty) = ty.filter(|&t| self.builder.ty_closed(t)) else {
              let val = self.try_push_const_val(
                at,
                ty_key,
                1,
                false,
                None,
                ConstValKind::Unresolved,
                charged,
              )?;
              results.push((val, None));
              continue;
            };
            let resolved = match self.resolve_raw_type_silent(raw_type, tree, env, !charged) {
              Ok(r) => r,
              Err(Stop::Steps) => return Err(ConstEvalStop::Steps),
              Err(Stop::Built(limit)) => return Err(ConstEvalStop::Built(limit)),
            };
            if let Some(Shape::List(elem)) = self.builder.ty_shape(closed_ty)
              && !resolved.is_some_and(|t| self.same_nullable(t, closed_ty))
            {
              stack.push(EvalTask::WrapList { at, ty: ty_key });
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
              let val = self.try_push_const_val(
                at,
                ty_key,
                1,
                false,
                None,
                ConstValKind::Unresolved,
                charged,
              )?;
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
              let val = self.try_push_const_val(
                at,
                ty_key,
                1,
                false,
                None,
                ConstValKind::Unresolved,
                charged,
              )?;
              results.push((val, None));
              continue;
            };
            let Some(closed_ty) = ty.filter(|&t| self.builder.ty_closed(t)) else {
              let val = self.try_push_const_val(
                at,
                ty_key,
                1,
                false,
                None,
                ConstValKind::Unresolved,
                charged,
              )?;
              results.push((val, None));
              continue;
            };
            let resolved = match self.resolve_raw_type_silent(raw_type, tree, env, !charged) {
              Ok(r) => r,
              Err(Stop::Steps) => return Err(ConstEvalStop::Steps),
              Err(Stop::Built(limit)) => return Err(ConstEvalStop::Built(limit)),
            };
            if let Some(Shape::List(elem)) = self.builder.ty_shape(closed_ty)
              && !resolved.is_some_and(|t| self.same_nullable(t, closed_ty))
            {
              stack.push(EvalTask::WrapList { at, ty: ty_key });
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
                    Some(closed_ty),
                    ty_key,
                    tree,
                    env,
                    at,
                    charged,
                    &mut stack,
                    &mut results,
                    &mut obj_entries,
                  )?;
                  continue;
                }
                Some(Base::Kept) => {
                  let evaluated = self.eval_leaf_to_const_val(
                    node,
                    tree,
                    Some(closed_ty),
                    ty_key,
                    Base::Kept,
                    at,
                    env,
                    charged,
                  )?;
                  results.push(evaluated);
                  continue;
                }
                _ => {}
              }
            }
            let val = self.try_push_const_val(
              at,
              ty_key,
              1,
              false,
              None,
              ConstValKind::Unresolved,
              charged,
            )?;
            results.push((val, None));
            continue;
          }

          // Check constant reference BEFORE `classify` (so list constants aren't lone-wrapped).
          if let RawKind::Path(row) = raw.kind
            && let Some(closed_ty) = ty
            && self
              .takes_value(Some(closed_ty), false, charged, !charged)
              .map_err(|stop| match stop {
                Stop::Steps => ConstEvalStop::Steps,
                Stop::Built(limit) => ConstEvalStop::Built(limit),
              })?
          {
            match self.lookup_constant(row, tree) {
              ConstantLookup::Found(target_def) => {
                let evaluated =
                  self.eval_const_ref_to_val(at, row, target_def, closed_ty, charged)?;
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
                  let val = self.try_push_const_val(
                    at,
                    ty_key,
                    1,
                    false,
                    None,
                    ConstValKind::Unresolved,
                    charged,
                  )?;
                  results.push((val, None));
                } else {
                  results.push(evaluated);
                }
                continue;
              }
              ConstantLookup::Ambiguous(_) => {
                let val = self.try_push_const_val(
                  at,
                  ty_key,
                  1,
                  false,
                  None,
                  ConstValKind::Unresolved,
                  charged,
                )?;
                results.push((val, None));
                continue;
              }
              ConstantLookup::NotConstant => {}
            }
          }

          match self.classify(raw.kind, ty, false) {
            Class::NoValue | Class::NotNull | Class::Refused => {
              let val = self.try_push_const_val(
                at,
                ty_key,
                1,
                false,
                None,
                ConstValKind::Unresolved,
                charged,
              )?;
              results.push((val, None));
            }
            Class::Null => {
              let (kind, complete) = if forbid_null {
                (ConstValKind::Unresolved, false)
              } else {
                (ConstValKind::Null, true)
              };
              let val = self.try_push_const_val(at, ty_key, 1, complete, None, kind, charged)?;
              results.push((val, None));
            }
            Class::Lone(element) => {
              stack.push(EvalTask::WrapList { at, ty: ty_key });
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
                ty: ty_key,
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
                ty: ty_key,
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
                ty: ty_key,
                held: Held::Map,
                from,
              });
              self.push_eval_items(node, raw, Held::Map, types, tree, env, &mut stack);
            }
            Class::Object(ObjectClass { def, first }) => {
              self.eval_const_object(
                node,
                def,
                first,
                ty,
                ty_key,
                tree,
                env,
                at,
                charged,
                &mut stack,
                &mut results,
                &mut obj_entries,
              )?;
            }
            Class::Leaf(base) => {
              let evaluated =
                self.eval_leaf_to_const_val(node, tree, ty, ty_key, base, at, env, charged)?;
              results.push(evaluated);
            }
          }
        }
      }
    }

    match results.pop() {
      Some((val, _)) => Ok(val),
      None => self.try_push_const_val(
        Location::entire(root_tree.source),
        None,
        1,
        false,
        None,
        ConstValKind::Unresolved,
        charged,
      ),
    }
  }

  /// Evaluates an object or typed-object literal inside a constant definition into `EvalTask`s.
  #[allow(
    clippy::too_many_arguments,
    reason = "shared object constant evaluator carries AST location, def, type, budget flag, and explicit stack buffers"
  )]
  fn eval_const_object(
    &mut self,
    node: u32,
    def: DefId,
    first: u32,
    ty: Option<TyId>,
    ty_key: Option<NullableTy>,
    tree: RawTree,
    tree_env: Option<(TyId, DefId)>,
    at: Location,
    charged: bool,
    stack: &mut Vec<EvalTask>,
    results: &mut Vec<(u32, Option<Ident>)>,
    obj_entries: &mut Vec<(MemberId, Option<Location>)>,
  ) -> Result<(), ConstEvalStop> {
    let Some(fields) = self.fields_of(node, def, first, charged) else {
      return Err(ConstEvalStop::Steps);
    };
    let env = ty.map(|t| (t, def));
    let library = !charged;
    let one_of = self.one_of.binary_search(&def).is_ok();
    // Validate unknown fields, OneOf count/null (including null constants), and required
    // fields silently.
    let mut valid = fields.written == fields.len;
    if one_of {
      if fields.written != 1 {
        valid = false;
      } else if let Some(first_set) = self.set_fields.get(fields.start as usize).copied() {
        let is_null = match self.kind(first_set.node) {
          RawKind::Null => true,
          RawKind::Typed(_) => match self.under(first_set.field, env, library) {
            Ok(expected) => expected.ty.is_some_and(|field_ty| {
              self.node_evaluates_to_null(first_set.node, field_ty, tree, tree_env)
            }),
            Err(Stop::Steps) => return Err(ConstEvalStop::Steps),
            Err(Stop::Built(limit)) => return Err(ConstEvalStop::Built(limit)),
          },
          RawKind::Path(_) if self.constants.is_some() => {
            match self.under(first_set.field, env, library) {
              Ok(expected) => {
                self.is_null_value(first_set.node, expected.ty, tree)
                  || expected.ty.is_some_and(|field_ty| {
                    self.node_evaluates_to_null(first_set.node, field_ty, tree, tree_env)
                  })
              }
              Err(Stop::Steps) => return Err(ConstEvalStop::Steps),
              Err(Stop::Built(limit)) => return Err(ConstEvalStop::Built(limit)),
            }
          }
          _ => false,
        };
        if is_null {
          valid = false;
        }
      }
    }
    if valid {
      match self.object_fits(def, fields, charged, env, Some(tree), tree_env) {
        Ok(fits) => valid = fits,
        Err(Count::Past) => return Err(ConstEvalStop::Steps),
        Err(Count::Unbuilt(limit)) => return Err(ConstEvalStop::Built(limit)),
        Err(Count::PastExpr) => return Err(ConstEvalStop::AlreadyReported),
        Err(Count::Counting | Count::Rows(_) | Count::Poisoned) => valid = false,
      }
    }
    if !valid {
      let val = self.try_push_const_val(
        at,
        ty_key,
        1,
        false,
        None,
        ConstValKind::Unresolved,
        charged,
      )?;
      results.push((val, None));
      return Ok(());
    }
    let from = results.len();
    let entries_base = obj_entries.len();
    stack.push(EvalTask::CloseObject {
      at,
      ty: ty_key,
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
          let expected = match self.under(set.field, env, library) {
            Ok(expected) => expected,
            Err(Stop::Steps) => return Err(ConstEvalStop::Steps),
            Err(Stop::Built(limit)) => return Err(ConstEvalStop::Built(limit)),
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
          let expected = match self.under(field, env, library) {
            Ok(expected) => expected,
            Err(Stop::Steps) => return Err(ConstEvalStop::Steps),
            Err(Stop::Built(limit)) => return Err(ConstEvalStop::Built(limit)),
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
          obj_entries.push((field, None));
          pending.push(EvalTask::Fill {
            key,
            node: default_tree.root,
            ty: expected.ty,
            tree: default_tree,
            env: fill_env,
          });
        }
      }
    }
    for task in pending.into_iter().rev() {
      stack.push(task);
    }
    Ok(())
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

  /// Evaluates a single leaf node silently into `Constants::vals`, reusing/caching model leaf rows.
  /// Propagates resource-limit errors as [`ConstEvalStop`] rather than silently substituting
  /// `Unresolved`.
  #[allow(
    clippy::too_many_arguments,
    reason = "leaf evaluation needs raw node, tree, expected type, nullable key, base, location, and budget flag"
  )]
  fn eval_leaf_to_const_val(
    &mut self,
    node: u32,
    tree: RawTree,
    ty: Option<TyId>,
    ty_key: Option<NullableTy>,
    base: Base,
    at: Location,
    env: Option<(TyId, DefId)>,
    charged: bool,
  ) -> Result<(u32, Option<Ident>), ConstEvalStop> {
    let source = tree.source;
    let kind = self.kind(node);
    let (val_kind, ident): (ConstValKind, Option<Ident>) = match (base, kind) {
      (Base::Kept, _) if self.kept_block_node(node).is_some() => (ConstValKind::Unresolved, None),
      (_, RawKind::Unary(_) | RawKind::Binary(_)) => {
        match self.eval_expr_for_const(node, tree, ty, base, env) {
          ConstExprOutcome::Value(k, id) => (k, id),
          ConstExprOutcome::Failed => (ConstValKind::Unresolved, None),
          ConstExprOutcome::LimitHit(fail_idx) => {
            self.report_expr_fail(fail_idx, tree, ty, Mode::Written(Site::Constant));
            return Err(ConstEvalStop::AlreadyReported);
          }
        }
      }
      (Base::Kept, _) => {
        let Some(closed_ty) = ty.filter(|&t| self.builder.ty_closed(t)) else {
          let v = self.try_push_const_val(
            at,
            ty_key,
            1,
            false,
            None,
            ConstValKind::Unresolved,
            charged,
          )?;
          return Ok((v, None));
        };
        let Some(Shape::Named(def)) = self.builder.ty_shape(closed_ty) else {
          let v = self.try_push_const_val(
            at,
            ty_key,
            1,
            false,
            None,
            ConstValKind::Unresolved,
            charged,
          )?;
          return Ok((v, None));
        };
        let canonical_ty = self.nullable(closed_ty, def);
        match self.literal_row(node, tree) {
          Some(row) => (
            ConstValKind::Literal {
              ty: canonical_ty,
              row,
            },
            None,
          ),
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
            Err(
              refused @ Refused {
                why: Why::Costly(_),
                ..
              },
            ) => {
              self.refuse(refused, tree, ty, Mode::Written(Site::Constant));
              return Err(ConstEvalStop::AlreadyReported);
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
        Err(
          refused @ Refused {
            why: Why::Costly(_),
            ..
          },
        ) => {
          self.refuse(refused, tree, ty, Mode::Written(Site::Constant));
          return Err(ConstEvalStop::AlreadyReported);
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
          Err(
            refused @ Refused {
              why: Why::Costly(_),
              ..
            },
          ) => {
            self.refuse(refused, tree, ty, Mode::Written(Site::Constant));
            return Err(ConstEvalStop::AlreadyReported);
          }
          Err(Refused {
            why: Why::Unbuilt(Stop::Steps),
            ..
          }) => return Err(ConstEvalStop::Steps),
          Err(Refused {
            why: Why::Unbuilt(Stop::Built(limit)),
            ..
          }) => return Err(ConstEvalStop::Built(limit)),
          Err(Refused {
            why: Why::ExprFailed(fail_idx),
            ..
          }) if self.is_expr_limit(fail_idx)
            || self.is_expr_value_limit(fail_idx)
            || self.expr_unbuilt_limit(fail_idx).is_some() =>
          {
            self.report_expr_fail(fail_idx, tree, ty, Mode::Written(Site::Constant));
            return Err(ConstEvalStop::AlreadyReported);
          }
          Err(_) => (ConstValKind::Unresolved, None),
        }
      }
      _ => (ConstValKind::Unresolved, None),
    };
    let complete = !matches!(val_kind, ConstValKind::Unresolved);
    let val = self.try_push_const_val(at, ty_key, 1, complete, ident, val_kind, charged)?;
    Ok((val, ident))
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

  /// Evaluates a reference to an already-evaluated constant `target_def` against `ty`, sharing
  /// immutable same-type subtrees in O(1) and caching cross-type coercions while charging the
  /// analysis-wide `max_value_steps` and `max_values` budgets.
  fn eval_const_ref_to_val(
    &mut self,
    at: Location,
    row: u32,
    target_def: DefId,
    ty: TyId,
    charged: bool,
  ) -> Result<(u32, Option<Ident>), ConstEvalStop> {
    let dst_key = self.nullable_ty(ty);
    let collision = self
      .constant_enum_collision(row, ty, charged, !charged)
      .map_err(|stop| match stop {
        Stop::Steps => ConstEvalStop::Steps,
        Stop::Built(limit) => ConstEvalStop::Built(limit),
      })?;
    if collision.is_some() {
      let v = self.try_push_const_val(
        at,
        Some(dst_key),
        1,
        false,
        None,
        ConstValKind::Unresolved,
        charged,
      )?;
      return Ok((v, None));
    }
    let src_val = {
      let Some(constants) = self.constants.as_ref() else {
        return Ok((0, None));
      };
      let Some(idx) = constants.index_of(target_def) else {
        return Ok((0, None));
      };
      match constants.entries[idx].state {
        ConstState::Ready(v) => v,
        ConstState::LimitExceeded => return Err(ConstEvalStop::AlreadyReported),
        ConstState::Pending | ConstState::Cyclic => {
          let v = self.try_push_const_val(
            at,
            Some(dst_key),
            1,
            false,
            None,
            ConstValKind::Unresolved,
            charged,
          )?;
          return Ok((v, None));
        }
      }
    };
    let src_cval = self.constants.as_ref().expect("constants").vals[src_val as usize];
    if matches!(src_cval.kind, ConstValKind::Unresolved) {
      let v = self.try_push_const_val(
        at,
        Some(dst_key),
        1,
        false,
        None,
        ConstValKind::Unresolved,
        charged,
      )?;
      return Ok((v, None));
    }

    // Handle `Null` before `constants.coerced` so a non-null rejection (`i32` null -> `i64!`)
    // never poisons the nullable coercion cache entry `(src_val, i64)`.
    if matches!(src_cval.kind, ConstValKind::Null) {
      let (kind, complete) = if self.builder.ty_non_null(ty) {
        (ConstValKind::Unresolved, false)
      } else {
        (ConstValKind::Null, true)
      };
      let v = self.try_push_const_val(at, Some(dst_key), 1, complete, None, kind, charged)?;
      return Ok((v, None));
    }

    // O(1) immutable sharing when the constant's canonical nullable type already matches `ty`.
    if src_cval.ty == Some(dst_key) {
      let v = self.try_push_const_val(
        at,
        Some(dst_key),
        src_cval.rows,
        src_cval.complete,
        src_cval.ident,
        src_cval.kind,
        charged,
      )?;
      return Ok((v, src_cval.ident));
    }

    // O(1) cache lookup for repeated cross-type coercions of the same constant subtree.
    if let Some(&(cached_idx, cached_ident)) = self
      .constants
      .as_ref()
      .and_then(|c| c.coerced.get(&(src_val, dst_key)))
    {
      let cached = self.constants.as_ref().expect("constants").vals[cached_idx as usize];
      let v = self.try_push_const_val(
        at,
        Some(dst_key),
        cached.rows,
        cached.complete,
        cached.ident,
        cached.kind,
        charged,
      )?;
      return Ok((v, cached_ident));
    }

    // Coerce `src_val` against `ty` iteratively into `Constants::vals`, sharing matching child
    // subtrees in O(1) and charging the analysis-wide budgets on every coerced node.
    enum CoerceTask {
      Val {
        src: u32,
        ty: TyId,
        use_at: Option<Location>,
      },
      WrapList {
        at: Location,
        ty: NullableTy,
      },
      WrapVariant {
        at: Location,
        ty: NullableTy,
        member: TyId,
        index: u32,
      },
      CloseItems {
        at: Location,
        ty: NullableTy,
        held: Held,
        from: usize,
      },
      CloseObject {
        at: Location,
        ty: NullableTy,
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

    while let Some(task) = stack.pop() {
      match task {
        CoerceTask::WrapList { at, ty } => {
          let Some((inner, _)) = results.pop() else {
            continue;
          };
          let (inner_rows, inner_complete) = {
            let constants = self.constants.as_ref().expect("constants");
            let c = constants.vals[inner as usize];
            (c.rows, c.complete)
          };
          let start = {
            let constants = self.constants.as_mut().expect("constants");
            let start = dense(constants.items.len());
            constants.items.push(inner);
            start
          };
          let v = self.try_push_const_val(
            at,
            Some(ty),
            inner_rows.saturating_add(1),
            inner_complete,
            None,
            ConstValKind::List { start, len: 1 },
            charged,
          )?;
          results.push((v, None));
        }
        CoerceTask::WrapVariant {
          at,
          ty,
          member,
          index,
        } => {
          let Some((inner, _)) = results.pop() else {
            continue;
          };
          let (inner_unresolved, inner_rows, inner_complete) = {
            let constants = self.constants.as_ref().expect("constants");
            let c = constants.vals[inner as usize];
            (
              matches!(c.kind, ConstValKind::Unresolved),
              c.rows,
              c.complete,
            )
          };
          let v = if inner_unresolved {
            self.try_push_const_val(
              at,
              Some(ty),
              1,
              false,
              None,
              ConstValKind::Unresolved,
              charged,
            )?
          } else {
            self.try_push_const_val(
              at,
              Some(ty),
              inner_rows.saturating_add(1),
              inner_complete,
              None,
              ConstValKind::Variant {
                member,
                index,
                inner,
              },
              charged,
            )?
          };
          results.push((v, None));
        }
        CoerceTask::CloseItems { at, ty, held, from } => {
          let duplicate = if matches!(held, Held::Set | Held::Map) {
            let step = match held {
              Held::Map => 2,
              Held::List | Held::Set => 1,
            };
            let idents: Vec<Option<Ident>> = results[from..].iter().map(|&(_, id)| id).collect();
            self
              .check_idents_duplicate(&idents, step, charged)
              .map_err(|stop| match stop {
                Stop::Steps => ConstEvalStop::Steps,
                Stop::Built(limit) => ConstEvalStop::Built(limit),
              })?
          } else {
            false
          };
          let v = if duplicate {
            self.try_push_const_val(
              at,
              Some(ty),
              1,
              false,
              None,
              ConstValKind::Unresolved,
              charged,
            )?
          } else {
            let mut total_rows: u32 = 1;
            let mut complete = true;
            {
              let constants = self.constants.as_ref().expect("constants");
              for &(item, _) in &results[from..] {
                let c = constants.vals[item as usize];
                total_rows = total_rows.saturating_add(c.rows);
                complete &= c.complete;
              }
            }
            let kind = match held {
              Held::List => {
                let constants = self.constants.as_mut().expect("constants");
                let start = dense(constants.items.len());
                let len = dense(results.len().saturating_sub(from));
                for &(item, _) in &results[from..] {
                  constants.items.push(item);
                }
                ConstValKind::List { start, len }
              }
              Held::Set => {
                let constants = self.constants.as_mut().expect("constants");
                let start = dense(constants.items.len());
                let len = dense(results.len().saturating_sub(from));
                for &(item, _) in &results[from..] {
                  constants.items.push(item);
                }
                ConstValKind::Set { start, len }
              }
              Held::Map => {
                let constants = self.constants.as_mut().expect("constants");
                let start = dense(constants.pairs.len());
                let mut slice = &results[from..];
                let mut count: u32 = 0;
                while let [(k, _), (val_i, _), rest @ ..] = slice {
                  constants.pairs.push((*k, *val_i));
                  count = count.saturating_add(1);
                  slice = rest;
                }
                ConstValKind::Map { start, len: count }
              }
            };
            self.try_push_const_val(at, Some(ty), total_rows, complete, None, kind, charged)?
          };
          results.truncate(from);
          results.push((v, None));
        }
        CoerceTask::CloseObject {
          at,
          ty,
          def,
          from,
          entries,
        } => {
          let mut total_rows: u32 = 1;
          let mut complete = true;
          let (start, count) = {
            let constants = self.constants.as_mut().expect("constants");
            let start = dense(constants.fields.len());
            let open = &obj_entries[entries..];
            let made = &results[from..];
            let count = open.len().min(made.len());
            for (&(field, name), &(val_idx, _)) in open.iter().zip(made.iter()).take(count) {
              let c = constants.vals[val_idx as usize];
              total_rows = total_rows.saturating_add(c.rows);
              complete &= c.complete;
              constants.fields.push(ConstField {
                field,
                name,
                val: val_idx,
              });
            }
            (start, count)
          };
          let v = self.try_push_const_val(
            at,
            Some(ty),
            total_rows,
            complete,
            None,
            ConstValKind::Object {
              def,
              start,
              len: dense(count),
            },
            charged,
          )?;
          results.truncate(from);
          obj_entries.truncate(entries);
          results.push((v, None));
        }
        CoerceTask::Val { src, ty, use_at } => {
          let cur_cval = self.constants.as_ref().expect("constants").vals[src as usize];
          let out_at = use_at.unwrap_or(cur_cval.at);
          let cur_key = self.nullable_ty(ty);
          if charged && !self.charge(1) {
            return Err(ConstEvalStop::Steps);
          }
          // Share matching child subtrees in O(1) without duplicating their elements.
          if use_at.is_none()
            && cur_cval.ty == Some(cur_key)
            && !(matches!(cur_cval.kind, ConstValKind::Null) && self.builder.ty_non_null(ty))
          {
            results.push((src, cur_cval.ident));
            continue;
          }
          match cur_cval.kind {
            ConstValKind::Unresolved => {
              let v = self.try_push_const_val(
                out_at,
                Some(cur_key),
                1,
                false,
                None,
                ConstValKind::Unresolved,
                charged,
              )?;
              results.push((v, None));
            }
            ConstValKind::Null => {
              let (kind, complete) = if self.builder.ty_non_null(ty) {
                (ConstValKind::Unresolved, false)
              } else {
                (ConstValKind::Null, true)
              };
              let v =
                self.try_push_const_val(out_at, Some(cur_key), 1, complete, None, kind, charged)?;
              results.push((v, None));
            }
            _ => match self.builder.ty_shape(ty) {
              Some(Shape::List(element)) => match cur_cval.kind {
                ConstValKind::List { start, len } => {
                  let from = results.len();
                  stack.push(CoerceTask::CloseItems {
                    at: out_at,
                    ty: cur_key,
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
                  stack.push(CoerceTask::WrapList {
                    at: out_at,
                    ty: cur_key,
                  });
                  stack.push(CoerceTask::Val {
                    src,
                    ty: element,
                    use_at: Some(out_at),
                  });
                }
              },
              Some(Shape::Named(def)) => match (self.base(def, ty, false), cur_cval.kind) {
                (Some(Base::Set(element)), ConstValKind::Set { start, len }) => {
                  let from = results.len();
                  stack.push(CoerceTask::CloseItems {
                    at: out_at,
                    ty: cur_key,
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
                    ty: cur_key,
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
                  let library = !charged;
                  match self.const_object_missing_required(expected_def, &fields, env, library) {
                    Ok(Some(_)) => {
                      let v = self.try_push_const_val(
                        out_at,
                        Some(cur_key),
                        1,
                        false,
                        None,
                        ConstValKind::Unresolved,
                        charged,
                      )?;
                      results.push((v, None));
                      continue;
                    }
                    Err(Stop::Steps) => return Err(ConstEvalStop::Steps),
                    Err(Stop::Built(limit)) => return Err(ConstEvalStop::Built(limit)),
                    Ok(None) => {}
                  }
                  let from = results.len();
                  let entries_base = obj_entries.len();
                  let mut child_tasks: Vec<CoerceTask> = Vec::with_capacity(fields.len());
                  let mut ok = true;
                  for f in &fields {
                    let expected = match self.under(f.field, env, library) {
                      Ok(expected) => expected,
                      Err(Stop::Steps) => return Err(ConstEvalStop::Steps),
                      Err(Stop::Built(limit)) => return Err(ConstEvalStop::Built(limit)),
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
                    let v = self.try_push_const_val(
                      out_at,
                      Some(cur_key),
                      1,
                      false,
                      None,
                      ConstValKind::Unresolved,
                      charged,
                    )?;
                    results.push((v, None));
                    continue;
                  }
                  stack.push(CoerceTask::CloseObject {
                    at: out_at,
                    ty: cur_key,
                    def: expected_def,
                    from,
                    entries: entries_base,
                  });
                  for child in child_tasks.into_iter().rev() {
                    stack.push(child);
                  }
                }
                (Some(base), _) => {
                  match self.coerce_const_scalar(cur_cval.kind, ty, def, base, true, true) {
                    Ok((new_kind, ident)) => {
                      let v = self.try_push_const_val(
                        out_at,
                        Some(cur_key),
                        1,
                        true,
                        ident,
                        new_kind,
                        charged,
                      )?;
                      results.push((v, ident));
                    }
                    Err(_) => {
                      let v = self.try_push_const_val(
                        out_at,
                        Some(cur_key),
                        1,
                        false,
                        None,
                        ConstValKind::Unresolved,
                        charged,
                      )?;
                      results.push((v, None));
                    }
                  }
                }
                (None, _) if self.builder.def_kind(def) == Some(DefKind::Union) => {
                  let matched = self
                    .match_const_val_to_union(src, ty, out_at.source(), charged, false)
                    .map_err(|stop| match stop {
                      PlanStop::Budget(Budget::Steps) => ConstEvalStop::Steps,
                      PlanStop::Budget(Budget::Values) => ConstEvalStop::Values,
                      PlanStop::Built(limit) => ConstEvalStop::Built(limit),
                    })?;
                  match matched {
                    ConstUnionMatch::AlreadyVariant {
                      member,
                      index,
                      inner,
                    } => {
                      let nn = self.non_null_of_nullable(member);
                      stack.push(CoerceTask::WrapVariant {
                        at: out_at,
                        ty: cur_key,
                        member,
                        index,
                      });
                      stack.push(CoerceTask::Val {
                        src: inner,
                        ty: nn,
                        use_at: None,
                      });
                    }
                    ConstUnionMatch::Wrapped { steps, member_ty } => {
                      let nn = self.non_null_of_nullable(member_ty);
                      let mut step_union_ty = ty;
                      for step in steps {
                        let step_key = self.nullable_ty(step_union_ty);
                        stack.push(CoerceTask::WrapVariant {
                          at: out_at,
                          ty: step_key,
                          member: step.member_ty,
                          index: step.index,
                        });
                        step_union_ty = step.member_ty;
                      }
                      stack.push(CoerceTask::Val {
                        src,
                        ty: nn,
                        use_at: None,
                      });
                    }
                    ConstUnionMatch::Ambiguous | ConstUnionMatch::NoMatch => {
                      let v = self.try_push_const_val(
                        out_at,
                        Some(cur_key),
                        1,
                        false,
                        None,
                        ConstValKind::Unresolved,
                        charged,
                      )?;
                      results.push((v, None));
                    }
                  }
                }
                (None, _) => {
                  let v = self.try_push_const_val(
                    out_at,
                    Some(cur_key),
                    1,
                    false,
                    None,
                    ConstValKind::Unresolved,
                    charged,
                  )?;
                  results.push((v, None));
                }
              },
              _ => {
                let v = self.try_push_const_val(
                  out_at,
                  Some(cur_key),
                  1,
                  false,
                  None,
                  ConstValKind::Unresolved,
                  charged,
                )?;
                results.push((v, None));
              }
            },
          }
        }
      }
    }

    let out = match results.pop() {
      Some(pair) => pair,
      None => {
        let v = self.try_push_const_val(
          at,
          Some(dst_key),
          1,
          false,
          None,
          ConstValKind::Unresolved,
          charged,
        )?;
        (v, None)
      }
    };
    if let Some(constants) = self.constants.as_mut() {
      constants.coerced.insert((src_val, dst_key), out);
    }
    Ok(out)
  }

  /// Checks whether a scalar [`ConstValKind`] fits `base` (at `expected_ty` of `expected_def`),
  /// returning the resulting [`ConstValKind`] and its [`Ident`], or a [`ConstMismatch`].
  /// When `materialize` is `false` (used during planning and generic judgment), allocates zero
  /// entries in `model.magnitudes` and `model.floats`.
  fn coerce_const_scalar(
    &mut self,
    kind: ConstValKind,
    expected_ty: TyId,
    expected_def: DefId,
    base: Base,
    allow_char_from_string: bool,
    materialize: bool,
  ) -> Result<(ConstValKind, Option<Ident>), ConstMismatch> {
    match (base, kind) {
      (Base::Bool, ConstValKind::Bool(flag)) => {
        Ok((ConstValKind::Bool(flag), Some(Ident::Bool(flag))))
      }
      (Base::Char, ConstValKind::Char(ch)) => Ok((ConstValKind::Char(ch), Some(Ident::Char(ch)))),
      (Base::Char, ConstValKind::String(text))
        if allow_char_from_string && self.types.options().char_from_string() =>
      {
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
        if materialize {
          let bytes = self.cached_string_bytes(text);
          Ok((ConstValKind::Bytes(bytes), Some(Ident::Bytes(bytes))))
        } else {
          // A string's UTF-8 bytes are canonically identical to `Ident::Text(text)`, so planning
          // and generic judgment need not append anything to `model.magnitudes`.
          Ok((ConstValKind::String(text), Some(Ident::Text(text))))
        }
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
            let float_row = if materialize {
              self.cached_const_float_row(FloatRowSrc::IntRow(int_row), single, value, text)
            } else {
              0
            };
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
          let rounded = f64::from(narrow);
          let rounded_row = if materialize {
            let Some((_, text)) = self.builder.float_row(row) else {
              return Err(ConstMismatch::Kind);
            };
            self.cached_const_float_row(FloatRowSrc::FloatRow(row), true, rounded, text)
          } else {
            0
          };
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
      (base @ (Base::Kept | Base::Set(_) | Base::Map(_)), ConstValKind::Literal { ty, row })
        if matches!(base, Base::Kept) || self.as_written.binary_search(&expected_def).is_ok() =>
      {
        let expected_canonical = self.nullable(expected_ty, expected_def);
        if ty == expected_canonical {
          Ok((ConstValKind::Literal { ty, row }, None))
        } else {
          Err(ConstMismatch::Kind)
        }
      }
      (Base::Set(_), _) => Err(ConstMismatch::Collection(Some(Collection::Set))),
      (Base::Map(_), _) => Err(ConstMismatch::Collection(Some(Collection::Map))),
      (_, ConstValKind::Set { .. } | ConstValKind::Map { .. }) => {
        Err(ConstMismatch::Collection(None))
      }
      _ => Err(ConstMismatch::Kind),
    }
  }

  /// Cached `Bytes` encoding of a cooked `Text` used as a `bytes` constant copy, keyed by the
  /// canonical `Text` run so aliases and structural copies share one payload in `model.magnitudes`.
  fn cached_string_bytes(&mut self, text: Text) -> Bytes {
    if let Some(&bytes) = self
      .constants
      .as_ref()
      .and_then(|c| c.string_bytes.get(&text))
    {
      return bytes;
    }
    let copied: Vec<u8> = self.builder.kept_text(text).as_bytes().to_vec();
    let bytes = self.builder.keep_bytes(&copied);
    if let Some(constants) = self.constants.as_mut() {
      constants.string_bytes.insert(text, bytes);
    }
    bytes
  }

  /// Cached `FloatRow` made when an integer or rounded float constant is used at `f32`/`f64`,
  /// keyed by the canonical source row so aliases and structural copies share one `FloatRow`.
  pub(super) fn cached_const_float_row(
    &mut self,
    src: FloatRowSrc,
    single: bool,
    value: f64,
    text: Text,
  ) -> u32 {
    if let Some(&row) = self
      .constants
      .as_ref()
      .and_then(|c| c.float_rows.get(&(src, single)))
    {
      return row;
    }
    let row = self.builder.push_float(value, text);
    if let Some(constants) = self.constants.as_mut() {
      constants.float_rows.insert((src, single), row);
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
  /// root identity for copying `root_val` against `ty`, enforcing `row_limit` and charging
  /// `max_value_steps` during cross-type traversals when `pay_steps` is true.
  #[allow(
    clippy::too_many_arguments,
    reason = "planner takes root value, target type, source, budget cap, step-charging flag, and judge flag"
  )]
  fn plan_const_copy(
    &mut self,
    root_val: u32,
    ty: TyId,
    source: u32,
    row_limit: Option<(u32, u32)>,
    pay_steps: bool,
    judged: bool,
    leans: bool,
  ) -> Result<CopyPlan, PlanStop> {
    self.plan_const_copy_with_mode(
      root_val, ty, source, row_limit, pay_steps, judged, leans, false,
    )
  }

  /// Plans copying evaluated constant `root_val` against `ty` iteratively (zero recursion),
  /// running nested union trials on the explicit frame stack, enforcing `row_limit` and charging
  /// `max_value_steps` when `pay_steps` is true, and memoizing union member picks and subplans on
  /// [`UnionState`](super::union::UnionState). When `in_union` is true, disables lone-value list
  /// wrapping (U1) and `char_from_string` (2N11).
  #[allow(
    clippy::too_many_arguments,
    reason = "plan_const_copy_with_mode needs root_val, ty, source, budget cap, step flag, judged, leans, and in_union flags"
  )]
  pub(super) fn plan_const_copy_with_mode(
    &mut self,
    root_val: u32,
    ty: TyId,
    source: u32,
    row_limit: Option<(u32, u32)>,
    pay_steps: bool,
    judged: bool,
    leans: bool,
    in_union: bool,
  ) -> Result<CopyPlan, PlanStop> {
    let library = source < self.supplied;
    let check_limit = |total: u32| -> Result<(), PlanStop> {
      if let Some((steps_lim, vals_lim)) = row_limit {
        if total > steps_lim {
          return Err(PlanStop::Budget(Budget::Steps));
        }
        if total > vals_lim {
          return Err(PlanStop::Budget(Budget::Values));
        }
      }
      Ok(())
    };

    // O(1) fast path: when `root_val` was already evaluated completely at the exact same canonical
    // nullable type (and is not `Null`, whose outermost non-nullness may differ), its row count,
    // fit verdict, and root identity are already known without traversing its subtree.
    let dst_key = self.nullable_ty(ty);
    let root_cval = self.constants.as_ref().expect("constants").vals[root_val as usize];
    if root_cval.ty == Some(dst_key)
      && root_cval.complete
      && !matches!(root_cval.kind, ConstValKind::Null)
    {
      check_limit(root_cval.rows)?;
      return Ok(CopyPlan {
        total_rows: root_cval.rows,
        list_wrappers: 0,
        fits: true,
        root_ident: root_cval.ident,
      });
    }

    let root_key = ConstPlanKey {
      val_idx: root_val,
      ty,
      leans,
      in_union,
      judged,
    };
    if let Some(&cached) = self.unions.const_copy_plans.get(&root_key).or_else(|| {
      (!judged).then_some(())?;
      self.unions.const_copy_plans.get(&ConstPlanKey {
        judged: true,
        ..root_key
      })
    }) {
      check_limit(cached.total_rows)?;
      return Ok(cached);
    }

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

    struct SubtreeFrame {
      key: ConstPlanKey,
      cache_result: bool,
      in_union: bool,
      judged: bool,
      list_wrappers: u32,
      total_rows: u32,
      fits: bool,
      root_ident: Option<Ident>,
      held_idents: Vec<Option<Ident>>,
      tasks: Vec<PlanTask>,
    }

    struct UnionTrialFrame {
      val_idx: u32,
      kind: ConstValKind,
      union_nullable: TyId,
      flat_idx: usize,
      next_leaf: usize,
      exact: Vec<(FlatMember, u32)>,
      coerced: Vec<(FlatMember, u32)>,
    }

    enum PlanFrame {
      Subtree(SubtreeFrame),
      UnionTrial(UnionTrialFrame),
    }

    enum StartSubtree {
      Frame(SubtreeFrame),
      Done(CopyPlan),
    }

    let start_subtree = |this: &mut Self,
                         val_idx: u32,
                         target_ty: TyId,
                         sub_in_union: bool,
                         sub_judged: bool,
                         cache_result: bool|
     -> Result<StartSubtree, PlanStop> {
      let cur_key = this.nullable_ty(target_ty);
      let cur_cval = this.constants.as_ref().expect("constants").vals[val_idx as usize];
      if cur_cval.ty == Some(cur_key)
        && cur_cval.complete
        && !matches!(cur_cval.kind, ConstValKind::Null)
      {
        check_limit(cur_cval.rows)?;
        return Ok(StartSubtree::Done(CopyPlan {
          total_rows: cur_cval.rows,
          list_wrappers: 0,
          fits: true,
          root_ident: cur_cval.ident,
        }));
      }
      let key = ConstPlanKey {
        val_idx,
        ty: target_ty,
        leans,
        in_union: sub_in_union,
        judged: sub_judged,
      };
      if let Some(&cached) = this.unions.const_copy_plans.get(&key).or_else(|| {
        (!sub_judged).then_some(())?;
        this.unions.const_copy_plans.get(&ConstPlanKey {
          judged: true,
          ..key
        })
      }) {
        check_limit(cached.total_rows)?;
        return Ok(StartSubtree::Done(cached));
      }
      let root_kind = cur_cval.kind;
      let (list_wrappers, inner_ty) = if sub_in_union {
        (0u32, target_ty)
      } else {
        match root_kind {
          ConstValKind::Null | ConstValKind::Unresolved | ConstValKind::List { .. } => {
            (0u32, target_ty)
          }
          _ => match this.builder.ty_shape(target_ty) {
            Some(Shape::List(element)) => {
              let ListLevels {
                depth,
                element: under,
              } = this.list_levels(element);
              if this.is_list(under) {
                let plan = CopyPlan {
                  total_rows: depth.saturating_add(2),
                  list_wrappers: depth.saturating_add(1),
                  fits: false,
                  root_ident: None,
                };
                check_limit(plan.total_rows)?;
                if cache_result {
                  this.unions.const_copy_plans.insert(key, plan);
                }
                return Ok(StartSubtree::Done(plan));
              }
              (depth.saturating_add(1), under)
            }
            _ => (0u32, target_ty),
          },
        }
      };
      check_limit(list_wrappers)?;
      Ok(StartSubtree::Frame(SubtreeFrame {
        key,
        cache_result,
        in_union: sub_in_union,
        judged: sub_judged,
        list_wrappers,
        total_rows: list_wrappers,
        fits: true,
        root_ident: None,
        held_idents: Vec::new(),
        tasks: vec![PlanTask::Val {
          val_idx,
          ty: inner_ty,
          slot: None,
          root: true,
        }],
      }))
    };

    let root_cache = in_union
      || matches!(
        self.builder.ty_shape(ty),
        Some(Shape::Named(d)) if self.builder.def_kind(d) == Some(DefKind::Union)
      );
    let first_frame = match start_subtree(self, root_val, ty, in_union, judged, root_cache)? {
      StartSubtree::Done(plan) => return Ok(plan),
      StartSubtree::Frame(frame) => frame,
    };

    let mut frames: Vec<PlanFrame> = vec![PlanFrame::Subtree(first_frame)];

    loop {
      let is_trial = matches!(frames.last(), Some(PlanFrame::UnionTrial(_)));
      if is_trial {
        let (val_idx, kind, flat_idx, next_leaf, leaf_len) = match frames.last() {
          Some(PlanFrame::UnionTrial(t)) => (
            t.val_idx,
            t.kind,
            t.flat_idx,
            t.next_leaf,
            self.unions.flattened[t.flat_idx].leaves.len(),
          ),
          _ => unreachable!(),
        };
        if next_leaf < leaf_len {
          if pay_steps && !self.charge(1) {
            return Err(PlanStop::Budget(Budget::Steps));
          }
          let leaf = self.unions.flattened[flat_idx].leaves[next_leaf];
          if let Some(PlanFrame::UnionTrial(t)) = frames.last_mut() {
            t.next_leaf = next_leaf.saturating_add(1);
          }
          let leaf_nn = self.non_null_of_nullable(leaf.ty);
          match start_subtree(self, val_idx, leaf_nn, true, true, true)? {
            StartSubtree::Done(plan) => {
              if plan.fits {
                let exact_match = self.const_val_exact_fits_leaf(kind, leaf_nn, leans);
                if let Some(PlanFrame::UnionTrial(t)) = frames.last_mut() {
                  if exact_match {
                    t.exact.push((leaf, plan.total_rows));
                  } else {
                    t.coerced.push((leaf, plan.total_rows));
                  }
                }
              }
            }
            StartSubtree::Frame(sub) => {
              frames.push(PlanFrame::Subtree(sub));
            }
          }
          continue;
        }
        let Some(PlanFrame::UnionTrial(trial)) = frames.pop() else {
          unreachable!();
        };
        let chosen = if !trial.exact.is_empty() {
          trial.exact
        } else {
          trial.coerced
        };
        let (pick, extra_rows, ok) = match chosen.len() {
          1 => {
            let (leaf, leaf_rows) = chosen[0];
            let extra = leaf
              .path_len
              .saturating_sub(1)
              .checked_add(leaf_rows)
              .ok_or(PlanStop::Budget(Budget::Steps))?;
            (
              ConstUnionPick::Wrapped {
                flat_idx: trial.flat_idx,
                member: leaf,
              },
              extra,
              true,
            )
          }
          0 => (ConstUnionPick::NoMatch, 0, false),
          _ => (ConstUnionPick::Ambiguous, 0, false),
        };
        self
          .unions
          .const_union_picks
          .insert((trial.val_idx, trial.union_nullable, leans), pick);
        if let Some(PlanFrame::Subtree(parent)) = frames.last_mut() {
          parent.total_rows = parent
            .total_rows
            .checked_add(extra_rows)
            .ok_or(PlanStop::Budget(Budget::Steps))?;
          check_limit(parent.total_rows)?;
          if !ok {
            parent.fits = false;
          }
        }
        continue;
      }

      let next_task = match frames.last_mut() {
        Some(PlanFrame::Subtree(sub)) => sub.tasks.pop(),
        _ => break,
      };
      let Some(task) = next_task else {
        let Some(PlanFrame::Subtree(sub)) = frames.pop() else {
          unreachable!();
        };
        let plan = CopyPlan {
          total_rows: sub.total_rows,
          list_wrappers: sub.list_wrappers,
          fits: sub.fits,
          root_ident: sub.root_ident,
        };
        if sub.cache_result {
          self.unions.const_copy_plans.insert(sub.key, plan);
        }
        match frames.last_mut() {
          None => return Ok(plan),
          Some(PlanFrame::UnionTrial(trial)) => {
            let leaf = self.unions.flattened[trial.flat_idx].leaves[trial.next_leaf - 1];
            let leaf_nn = self.non_null_of_nullable(leaf.ty);
            if plan.fits {
              if self.const_val_exact_fits_leaf(trial.kind, leaf_nn, leans) {
                trial.exact.push((leaf, plan.total_rows));
              } else {
                trial.coerced.push((leaf, plan.total_rows));
              }
            }
          }
          Some(PlanFrame::Subtree(_)) => {}
        }
        continue;
      };

      let (sub_in_union, sub_judged) = match frames.last() {
        Some(PlanFrame::Subtree(sub)) => (sub.in_union, sub.judged),
        _ => unreachable!(),
      };

      match task {
        PlanTask::CheckUnique { held, from } => {
          let idents: Vec<Option<Ident>> = match frames.last_mut() {
            Some(PlanFrame::Subtree(sub)) => sub.held_idents.split_off(from),
            _ => unreachable!(),
          };
          if sub_judged
            && self
              .idents_have_duplicate(&idents, held, pay_steps)
              .map_err(|stop| match stop {
                Stop::Steps => PlanStop::Budget(Budget::Steps),
                Stop::Built(limit) => PlanStop::Built(limit),
              })?
            && let Some(PlanFrame::Subtree(sub)) = frames.last_mut()
          {
            sub.fits = false;
          }
        }
        PlanTask::Val {
          val_idx,
          ty,
          slot,
          root,
        } => {
          if pay_steps && !self.charge(1) {
            return Err(PlanStop::Budget(Budget::Steps));
          }
          let cur_cval = self.constants.as_ref().expect("constants").vals[val_idx as usize];
          let cur_key = self.nullable_ty(ty);
          // O(1) child subtree shortcut when a nested child already matches its target type.
          if cur_cval.ty == Some(cur_key)
            && cur_cval.complete
            && !matches!(cur_cval.kind, ConstValKind::Null)
          {
            let Some(PlanFrame::Subtree(sub)) = frames.last_mut() else {
              unreachable!();
            };
            sub.total_rows = sub
              .total_rows
              .checked_add(cur_cval.rows)
              .ok_or(PlanStop::Budget(Budget::Steps))?;
            check_limit(sub.total_rows)?;
            if root && sub.list_wrappers == 0 {
              sub.root_ident = cur_cval.ident;
            }
            if let Some(slot) = slot
              && let Some(entry) = sub.held_idents.get_mut(slot)
            {
              *entry = cur_cval.ident;
            }
            continue;
          }
          let cur_rows = {
            let Some(PlanFrame::Subtree(sub)) = frames.last_mut() else {
              unreachable!();
            };
            sub.total_rows = sub
              .total_rows
              .checked_add(1)
              .ok_or(PlanStop::Budget(Budget::Steps))?;
            check_limit(sub.total_rows)?;
            sub.total_rows
          };
          let kind = cur_cval.kind;
          match kind {
            ConstValKind::Unresolved => {}
            ConstValKind::Null => {
              if self.builder.ty_non_null(ty)
                && let Some(PlanFrame::Subtree(sub)) = frames.last_mut()
              {
                sub.fits = false;
              }
            }
            _ => match self.builder.ty_shape(ty) {
              Some(Shape::List(element)) => match kind {
                ConstValKind::List { start, len } => {
                  check_limit(cur_rows.saturating_add(len))?;
                  let items: Vec<u32> = {
                    let c = self.constants.as_ref().expect("constants");
                    c.items[start as usize..start as usize + len as usize].to_vec()
                  };
                  if let Some(PlanFrame::Subtree(sub)) = frames.last_mut() {
                    for item in items.into_iter().rev() {
                      sub.tasks.push(PlanTask::Val {
                        val_idx: item,
                        ty: element,
                        slot: None,
                        root: false,
                      });
                    }
                  }
                }
                _ if sub_in_union => {
                  if let Some(PlanFrame::Subtree(sub)) = frames.last_mut() {
                    sub.fits = false;
                  }
                }
                _ => {
                  let ListLevels {
                    depth,
                    element: under,
                  } = self.list_levels(element);
                  let is_list_under = self.is_list(under);
                  let Some(PlanFrame::Subtree(sub)) = frames.last_mut() else {
                    unreachable!();
                  };
                  sub.total_rows = sub
                    .total_rows
                    .checked_add(depth)
                    .ok_or(PlanStop::Budget(Budget::Steps))?;
                  check_limit(sub.total_rows)?;
                  if is_list_under {
                    sub.total_rows = sub
                      .total_rows
                      .checked_add(1)
                      .ok_or(PlanStop::Budget(Budget::Steps))?;
                    check_limit(sub.total_rows)?;
                    sub.fits = false;
                  } else {
                    sub.tasks.push(PlanTask::Val {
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
                  check_limit(cur_rows.saturating_add(len))?;
                  let items: Vec<u32> = {
                    let c = self.constants.as_ref().expect("constants");
                    c.items[start as usize..start as usize + len as usize].to_vec()
                  };
                  if let Some(PlanFrame::Subtree(sub)) = frames.last_mut() {
                    let from = sub.held_idents.len();
                    if sub_judged {
                      sub
                        .held_idents
                        .resize(from.saturating_add(items.len()), None);
                      sub.tasks.push(PlanTask::CheckUnique {
                        held: Held::Set,
                        from,
                      });
                    }
                    for (i, item) in items.into_iter().enumerate().rev() {
                      sub.tasks.push(PlanTask::Val {
                        val_idx: item,
                        ty: element,
                        slot: sub_judged.then_some(from.saturating_add(i)),
                        root: false,
                      });
                    }
                  }
                }
                (Some(Base::Map(types)), ConstValKind::Map { start, len }) => {
                  check_limit(cur_rows.saturating_add(len.saturating_mul(2)))?;
                  let pairs: Vec<(u32, u32)> = {
                    let c = self.constants.as_ref().expect("constants");
                    c.pairs[start as usize..start as usize + len as usize].to_vec()
                  };
                  if let Some(PlanFrame::Subtree(sub)) = frames.last_mut() {
                    let from = sub.held_idents.len();
                    if sub_judged {
                      sub
                        .held_idents
                        .resize(from.saturating_add(pairs.len()), None);
                      sub.tasks.push(PlanTask::CheckUnique {
                        held: Held::Map,
                        from,
                      });
                    }
                    for (i, (k, v)) in pairs.into_iter().enumerate().rev() {
                      sub.tasks.push(PlanTask::Val {
                        val_idx: v,
                        ty: types.value,
                        slot: None,
                        root: false,
                      });
                      sub.tasks.push(PlanTask::Val {
                        val_idx: k,
                        ty: types.key,
                        slot: sub_judged.then_some(from.saturating_add(i)),
                        root: false,
                      });
                    }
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
                  check_limit(cur_rows.saturating_add(len))?;
                  let fields: Vec<ConstField> = {
                    let c = self.constants.as_ref().expect("constants");
                    c.fields[start as usize..start as usize + len as usize].to_vec()
                  };
                  let env = Some((ty, expected_def));
                  if sub_judged
                    && self
                      .const_object_missing_required(expected_def, &fields, env, library)
                      .map_err(|stop| match stop {
                        Stop::Steps => PlanStop::Budget(Budget::Steps),
                        Stop::Built(limit) => PlanStop::Built(limit),
                      })?
                      .is_some()
                    && let Some(PlanFrame::Subtree(sub)) = frames.last_mut()
                  {
                    sub.fits = false;
                  }
                  let mut planned_fields: Vec<(u32, TyId)> = Vec::with_capacity(fields.len());
                  let mut extra_unresolved: u32 = 0;
                  for f in &fields {
                    let expected =
                      self
                        .under(f.field, env, library)
                        .map_err(|stop| match stop {
                          Stop::Steps => PlanStop::Budget(Budget::Steps),
                          Stop::Built(limit) => PlanStop::Built(limit),
                        })?;
                    if let Some(field_ty) = expected.ty {
                      planned_fields.push((f.val, field_ty));
                    } else {
                      extra_unresolved = extra_unresolved
                        .checked_add(1)
                        .ok_or(PlanStop::Budget(Budget::Steps))?;
                    }
                  }
                  if let Some(PlanFrame::Subtree(sub)) = frames.last_mut() {
                    sub.total_rows = sub
                      .total_rows
                      .checked_add(extra_unresolved)
                      .ok_or(PlanStop::Budget(Budget::Steps))?;
                    check_limit(sub.total_rows)?;
                    for (child_val, field_ty) in planned_fields.into_iter().rev() {
                      sub.tasks.push(PlanTask::Val {
                        val_idx: child_val,
                        ty: field_ty,
                        slot: None,
                        root: false,
                      });
                    }
                  }
                }
                (Some(base), _) => {
                  match self.coerce_const_scalar(kind, ty, def, base, !sub_in_union, false) {
                    Ok((_, ident)) => {
                      if let Some(PlanFrame::Subtree(sub)) = frames.last_mut() {
                        if root && sub.list_wrappers == 0 {
                          sub.root_ident = ident;
                        }
                        if let Some(slot) = slot
                          && let Some(entry) = sub.held_idents.get_mut(slot)
                        {
                          *entry = ident;
                        }
                      }
                    }
                    Err(_) => {
                      if let Some(PlanFrame::Subtree(sub)) = frames.last_mut() {
                        sub.fits = false;
                      }
                    }
                  }
                }
                (None, _) if self.builder.def_kind(def) == Some(DefKind::Union) => {
                  let union_nullable = self.nullable(ty, def);
                  if let Some(pick) = self
                    .unions
                    .const_union_picks
                    .get(&(val_idx, union_nullable, leans))
                    .copied()
                  {
                    match pick {
                      ConstUnionPick::AlreadyVariant { member, inner, .. } => {
                        let nn = self.non_null_of_nullable(member);
                        if let Some(PlanFrame::Subtree(sub)) = frames.last_mut() {
                          sub.tasks.push(PlanTask::Val {
                            val_idx: inner,
                            ty: nn,
                            slot: None,
                            root: false,
                          });
                        }
                      }
                      ConstUnionPick::Wrapped { member, .. } => {
                        let extra_variants = member.path_len.saturating_sub(1);
                        let nn = self.non_null_of_nullable(member.ty);
                        let cached_leaf = self
                          .unions
                          .const_copy_plans
                          .get(&ConstPlanKey {
                            val_idx,
                            ty: nn,
                            leans,
                            in_union: true,
                            judged: true,
                          })
                          .copied();
                        let Some(PlanFrame::Subtree(sub)) = frames.last_mut() else {
                          unreachable!();
                        };
                        sub.total_rows = sub
                          .total_rows
                          .checked_add(extra_variants)
                          .ok_or(PlanStop::Budget(Budget::Steps))?;
                        check_limit(sub.total_rows)?;
                        if let Some(cached) = cached_leaf {
                          sub.total_rows = sub
                            .total_rows
                            .checked_add(cached.total_rows)
                            .ok_or(PlanStop::Budget(Budget::Steps))?;
                          check_limit(sub.total_rows)?;
                          if sub_judged && !cached.fits {
                            sub.fits = false;
                          }
                        } else {
                          sub.tasks.push(PlanTask::Val {
                            val_idx,
                            ty: nn,
                            slot: None,
                            root: false,
                          });
                        }
                      }
                      ConstUnionPick::Ambiguous | ConstUnionPick::NoMatch => {
                        if let Some(PlanFrame::Subtree(sub)) = frames.last_mut() {
                          sub.fits = false;
                        }
                      }
                    }
                    continue;
                  }

                  let Some(flat_idx) =
                    self
                      .flat_union(ty, pay_steps, library)
                      .map_err(|stop| match stop {
                        Stop::Steps => PlanStop::Budget(Budget::Steps),
                        Stop::Built(limit) => PlanStop::Built(limit),
                      })?
                  else {
                    if let Some(PlanFrame::Subtree(sub)) = frames.last_mut() {
                      sub.fits = false;
                    }
                    continue;
                  };

                  if let ConstValKind::Variant {
                    member,
                    index,
                    inner,
                  } = kind
                  {
                    let pick = self
                      .match_const_variant_to_union(
                        ty, flat_idx, member, index, inner, pay_steps, library,
                      )
                      .map_err(|stop| match stop {
                        Stop::Steps => PlanStop::Budget(Budget::Steps),
                        Stop::Built(limit) => PlanStop::Built(limit),
                      })?;
                    self
                      .unions
                      .const_union_picks
                      .insert((val_idx, union_nullable, leans), pick);
                    match pick {
                      ConstUnionPick::AlreadyVariant { member, inner, .. } => {
                        let nn = self.non_null_of_nullable(member);
                        if let Some(PlanFrame::Subtree(sub)) = frames.last_mut() {
                          sub.tasks.push(PlanTask::Val {
                            val_idx: inner,
                            ty: nn,
                            slot: None,
                            root: false,
                          });
                        }
                      }
                      ConstUnionPick::Wrapped { member, .. } => {
                        let extra_variants = member.path_len.saturating_sub(1);
                        let nn = self.non_null_of_nullable(member.ty);
                        let Some(PlanFrame::Subtree(sub)) = frames.last_mut() else {
                          unreachable!();
                        };
                        sub.total_rows = sub
                          .total_rows
                          .checked_add(extra_variants)
                          .ok_or(PlanStop::Budget(Budget::Steps))?;
                        check_limit(sub.total_rows)?;
                        sub.tasks.push(PlanTask::Val {
                          val_idx,
                          ty: nn,
                          slot: None,
                          root: false,
                        });
                      }
                      ConstUnionPick::Ambiguous | ConstUnionPick::NoMatch => {
                        if let Some(PlanFrame::Subtree(sub)) = frames.last_mut() {
                          sub.fits = false;
                        }
                      }
                    }
                  } else {
                    frames.push(PlanFrame::UnionTrial(UnionTrialFrame {
                      val_idx,
                      kind,
                      union_nullable,
                      flat_idx,
                      next_leaf: 0,
                      exact: Vec::new(),
                      coerced: Vec::new(),
                    }));
                  }
                }
                (None, _) => {}
              },
              _ => {}
            },
          }
        }
      }
    }

    Ok(CopyPlan {
      total_rows: 0,
      list_wrappers: 0,
      fits: false,
      root_ident: None,
    })
  }

  /// Checks whether `idents` (set elements or map keys) has any duplicate without copying large
  /// payloads into `key_bytes`, charging step budgets when `pay` is true.
  fn idents_have_duplicate(
    &mut self,
    idents: &[Option<Ident>],
    _held: Held,
    pay: bool,
  ) -> Result<bool, Stop> {
    self.check_idents_duplicate(idents, 1, pay)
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
    if self
      .constant_enum_collision(row, ty, charged, !charged)
      .map_err(unbuilt_count)?
      .is_some()
    {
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
        ConstState::Pending | ConstState::Cyclic | ConstState::LimitExceeded => {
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

    let row_limit = charged.then(|| (self.values.max(), u32::MAX));
    let plan = self
      .plan_const_copy(
        root_val,
        ty,
        tree.source,
        row_limit,
        judged && charged,
        judged,
        leans,
      )
      .map_err(|stop| match stop {
        PlanStop::Budget(_) => Count::Past,
        PlanStop::Built(limit) => unbuilt_count(Stop::Built(limit)),
      })?;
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
    self.make_constant_use_inner(making, row, const_def, false);
  }

  /// Same as [`make_constant_use`](Self::make_constant_use), called after U3 has already chosen a
  /// union member (`in_union = true`, disabling lone-value list coercion and `char_from_string`).
  pub(super) fn make_constant_use_in_union(&mut self, making: Making, row: u32, const_def: DefId) {
    self.make_constant_use_inner(making, row, const_def, true);
  }

  fn make_constant_use_inner(
    &mut self,
    making: Making,
    row: u32,
    const_def: DefId,
    in_union: bool,
  ) {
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
    if !in_union {
      let library = source < self.supplied;
      match self.constant_enum_collision(row, ty, mode.written() && !library, library) {
        Ok(Some((enum_def, enum_member, written_sym))) => {
          let id = self.push(use_at, mode, node);
          self.builder.set_value_ty(id, ty);
          if let Some(te) = pending_typed.take() {
            self.builder.set_value_typed(id, te);
          }
          self.path(id, raw.kind);
          self.builder.set_value_expr(id, const_expr);
          if mode.written() {
            self.report_constant_enum_collision(
              use_at,
              const_def,
              enum_def,
              enum_member,
              written_sym,
            );
          }
          return;
        }
        Ok(None) => {}
        Err(stop) => {
          let id = self.push(use_at, mode, node);
          self.builder.set_value_ty(id, ty);
          if let Some(te) = pending_typed.take() {
            self.builder.set_value_typed(id, te);
          }
          self.path(id, raw.kind);
          self.builder.set_value_expr(id, const_expr);
          if mode.written() {
            let msg = self.stopped(stop, "checking this union value takes");
            self.limit(use_at, stop, msg);
          }
          return;
        }
      }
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
        ConstState::Pending | ConstState::Cyclic | ConstState::LimitExceeded => {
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

    // Step 3: plan the copy against remaining analysis-wide budgets before expanding children.
    let enforce_written_budget = mode.written() && source >= self.supplied;
    let row_limit = enforce_written_budget.then(|| {
      (
        self.values.left().saturating_add(1),
        self.raw.budget.left().saturating_add(1),
      )
    });
    let plan = match self.plan_const_copy_with_mode(
      root_val,
      ty,
      source,
      row_limit,
      enforce_written_budget,
      false,
      mode.leans(),
      in_union,
    ) {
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
          match stop {
            PlanStop::Budget(budget) => self.report_const_copy_limit(use_at, budget),
            PlanStop::Built(limit) => {
              let stop = Stop::Built(limit);
              let msg = self.stopped(stop, "this constant's value takes");
              self.limit(use_at, stop, msg);
            }
          }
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
            match self.idents_have_duplicate(&slice_idents, held, source >= self.supplied) {
              Ok(true) => {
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
              Ok(false) => {}
              Err(Stop::Steps) => {
                reported_error = true;
                self.report_const_copy_limit(use_at, Budget::Steps);
              }
              Err(stop @ Stop::Built(_)) => {
                reported_error = true;
                let msg = self.stopped(stop, "this constant's value takes");
                self.limit(use_at, stop, msg);
              }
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
        WriteTask::CloseVariant {
          variant,
          member,
          index,
          from,
        } => {
          self.close_variant(variant, member, Some(index), from);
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
                _ if in_union => {
                  if mode.written() && !reported_error {
                    reported_error = true;
                    self.report_const_mismatch(
                      use_at,
                      node,
                      source,
                      const_def,
                      Some(cur_ty),
                      mode,
                      ConstMismatch::Kind,
                    );
                  }
                }
                _ => {
                  // Non-root lone-value list wrappers matching `plan_const_copy`'s `list_levels`.
                  let ListLevels {
                    depth,
                    element: under,
                  } = self.list_levels(element);
                  let from = self.items.len();
                  write_stack.push(WriteTask::CloseItems {
                    value: id,
                    from,
                    held: Held::List,
                    check_unique: false,
                  });
                  let mut wrap_ty = element;
                  for _ in 0..depth {
                    let w_id = self.push(row_at, Mode::Copied, node);
                    self.builder.set_value_ty(w_id, wrap_ty);
                    let w_from = self.items.len();
                    write_stack.push(WriteTask::CloseItems {
                      value: w_id,
                      from: w_from,
                      held: Held::List,
                      check_unique: false,
                    });
                    if let Some(Shape::List(next_elem)) = self.builder.ty_shape(wrap_ty) {
                      wrap_ty = next_elem;
                    }
                  }
                  if self.is_list(under) {
                    let leaf_id = self.push(row_at, Mode::Copied, node);
                    self.builder.set_value_ty(leaf_id, under);
                    if mode.written() && !reported_error {
                      reported_error = true;
                      self.report_const_mismatch(
                        use_at,
                        node,
                        source,
                        const_def,
                        Some(under),
                        mode,
                        ConstMismatch::Kind,
                      );
                    }
                  } else {
                    write_stack.push(WriteTask::Val {
                      val_idx,
                      ty: under,
                      root: false,
                    });
                  }
                }
              },
              Some(Shape::Named(def)) => match (self.base(def, cur_ty, mode.leans()), cval.kind) {
                (Some(Base::Set(element)), ConstValKind::Set { start, len }) => {
                  let from = self.items.len();
                  let check_unique = !(cval.complete && cval.ty == Some(self.nullable_ty(cur_ty)));
                  write_stack.push(WriteTask::CloseItems {
                    value: id,
                    from,
                    held: Held::Set,
                    check_unique,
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
                  let check_unique = !(cval.complete && cval.ty == Some(self.nullable_ty(cur_ty)));
                  write_stack.push(WriteTask::CloseItems {
                    value: id,
                    from,
                    held: Held::Map,
                    check_unique,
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
                (Some(base), _) => {
                  match self.coerce_const_scalar(cval.kind, cur_ty, def, base, !in_union, true) {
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
                  }
                }
                (None, _) if self.builder.def_kind(def) == Some(DefKind::Union) => {
                  match self.match_const_val_to_union(val_idx, cur_ty, source, false, mode.leans())
                  {
                    Ok(ConstUnionMatch::AlreadyVariant {
                      member,
                      index,
                      inner,
                    }) => {
                      let from = self.items.len();
                      let nn = self.non_null_of_nullable(member);
                      write_stack.push(WriteTask::CloseVariant {
                        variant: id,
                        member,
                        index,
                        from,
                      });
                      write_stack.push(WriteTask::Val {
                        val_idx: inner,
                        ty: nn,
                        root: false,
                      });
                    }
                    Ok(ConstUnionMatch::Wrapped { steps, member_ty }) => {
                      if let Some((&first_step, rest)) = steps.split_first() {
                        let from = self.items.len();
                        write_stack.push(WriteTask::CloseVariant {
                          variant: id,
                          member: first_step.member_ty,
                          index: first_step.index,
                          from,
                        });
                        let mut next_ty = self.non_null_of_nullable(first_step.member_ty);
                        for &step in rest {
                          let vid = self.push(cval.at, Mode::Copied, node);
                          self.builder.set_value_ty(vid, next_ty);
                          let vfrom = self.items.len();
                          write_stack.push(WriteTask::CloseVariant {
                            variant: vid,
                            member: step.member_ty,
                            index: step.index,
                            from: vfrom,
                          });
                          next_ty = self.non_null_of_nullable(step.member_ty);
                        }
                        let nn = self.non_null_of_nullable(member_ty);
                        write_stack.push(WriteTask::Val {
                          val_idx,
                          ty: nn,
                          root: false,
                        });
                      }
                    }
                    Ok(ConstUnionMatch::Ambiguous | ConstUnionMatch::NoMatch) | Err(_) => {
                      if mode.written() && !reported_error {
                        reported_error = true;
                        self.report_const_mismatch(
                          use_at,
                          node,
                          source,
                          const_def,
                          Some(cur_ty),
                          mode,
                          ConstMismatch::Kind,
                        );
                      }
                    }
                  }
                }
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
      | ConstValKind::Object { .. }
      | ConstValKind::Variant { .. } => {}
    }
  }

  /// Reports `constant-enum-collision` at the use, labelled at both the constant definition and
  /// the colliding enum value.
  pub(super) fn report_constant_enum_collision(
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
  pub(super) fn report_const_copy_limit(&mut self, at: Location, budget: Budget) {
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
          ConstState::Pending | ConstState::Cyclic | ConstState::LimitExceeded => Ok(None),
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
