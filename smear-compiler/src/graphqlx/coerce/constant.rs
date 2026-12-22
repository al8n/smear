//! Constants: their values, the cycles they are on, and what a use of one makes.
//!
//! A constant is what a default is: something the count opens, counts and keeps. Before the walk,
//! when the program declares a constant, each is counted in turn, in `DefId` order, in a frame of
//! its own. A node that names a constant with no value yet opens that constant's frame, and is put
//! back, to be counted again when the frame closes. So a constant's tree is read by two walks
//! alone, the count and `make`, and both act on what `classify` answers; a debug build compares
//! what the two made. A program that declares no constant runs nothing of this.
//!
//! # Its value
//!
//! Each frame makes the value of its root in one arena, [`Constants::vals`], node by node as a copy
//! of the node is made, a default's as well as a constant's. What does not fit is one unresolved
//! value. Where a constant's own list or object is refused as a whole, for a required field left
//! out, a field that is not declared or an element held twice, it is one unresolved value: the
//! error is the definition's, reported where it is written, and a use says nothing more. A default
//! keeps its shape, as its copy does. A field whose default would need a copy of itself is absent.
//!
//! # A cycle
//!
//! What a constant needs is what its frame reads: each constant a path in it names, whether its
//! value is taken or only asked whether it is `null`, and each default it leaves out. The frames of
//! constants and defaults are numbered as they are opened, and a read of one still open, on the
//! stack or done, lowers the least number its reader reaches. A frame that reaches none lower than
//! its own, when it is done, closes its component, everything opened since: this is Tarjan's
//! algorithm on the frames. A component with a constant in it and a read back is a cycle: each of
//! its constants has no value, `constant-cycle` is reported once, at the least of them, labelled
//! along a shortest way back to it, and what was kept for its defaults is dropped, to be made again
//! when next asked, by when each constant they name is final. A cycle of defaults alone is the
//! count's to report, as anywhere else.
//!
//! # A limit
//!
//! What stops a count stops the nearest constant's frame, and those above it; what was done stays,
//! and the frame under it goes on. A stopped constant has no value, and a use of it says nothing.
//! Its own rows are made by the walk, which says most limits where they are met; one that says none
//! is reported at the constant's name.
//!
//! # A use
//!
//! A use at the constant's own type, but for the outer `!`, is its value, for nothing. At another
//! type the value is read once for each type, part by part, in a frame of its own, and that reading
//! is kept: the value it comes to, how many rows it is, and the first part that does not fit. Every
//! use at that type is the kept reading's, whoever asks. The rows of a use are then written from the
//! value, and the writer decides nothing.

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

#[cfg(debug_assertions)]
use crate::graphqlx::model::{Model, ValueKind};
use crate::graphqlx::{
  code::{DiagnosticKind, schema},
  diagnostic::{Diagnostic, Excerpt, Message},
  id::{DefId, MemberId, PoolRange, SourceId, Sym, TyId, ValueId, dense},
  model::{Bytes, Collection, ConstantUse, DefKind, Expr, ModelBuilder, ObjectEntry, Shape, Text},
  raw::{RawKind, RawNode, RawPath, RawTree},
  resolve::{
    AmbiguousConstant, ConstantLookup, ParamName, Position, Request, Resolved, Root, Segment,
    Wanted,
  },
  types::Stop,
};

use super::{
  AtUse, Base, Budget, Class, CloseCount, CloseObjectTask, CloseTask, Coded, CoerceStop, Coercion,
  Collision, Count, CountKey, Counted, EnumAlias, FillCount, FloatBase, Frame, FrameKey, GivenRun,
  Held, HeldCount, HeldSlot, ID_RANGE, Ident, ListLevels, Making, Mode, Names, NamesCount,
  NodeCount, PartCount, Range, Refused, Scalar, SchemaCode, Site, Task, ValueRead, Why, WriteValue,
  number::{self, ExactFloat},
  range_help, unbuilt_count,
};

/// The order of a frame that has none: one of a constant's value, which reads what is final, and
/// any frame once the constants are evaluated, when nothing is open.
const UNORDERED: u32 = u32::MAX;

/// Maximum number of cycle labels attached to a single `constant-cycle` diagnostic.
const MAX_CYCLE_LABELS: usize = 16;

/// Canonical source record key for [`Constants::float_rows`] so aliases and structural copies
/// sharing an integer or float row reuse one materialized `FloatRow`.
#[derive(Clone, Copy, PartialEq, Eq, PartialOrd, Ord)]
pub(super) enum FloatRowSrc {
  IntRow(u32),
  FloatRow(u32),
}

/// A type but for its outer `!`, as a key: two types that differ in it alone have one.
#[derive(Clone, Copy, PartialEq, Eq, PartialOrd, Ord)]
enum NullableTy {
  Named(TyId),
  List(TyId),
  Other(TyId),
}

/// The constants of the program, with their values, allocated only when it declares one.
pub(super) struct Constants {
  /// Each constant, in `DefId` order.
  entries: Vec<ConstEntry>,
  /// The values made: each one's children stand together in it.
  vals: Vec<ConstVal>,
  /// The fields of the objects among them, one run for each, in member order.
  fields: Vec<ConstField>,
  /// Each value read at another type than its own, by the two.
  reads: BTreeMap<ReadKey, KeptRead>,
  /// Cached float rows made when an integer or rounded float constant is used at `f32` or `f64`,
  /// keyed by the canonical source row and target precision.
  float_rows: BTreeMap<(FloatRowSrc, bool), u32>,
  /// Cached byte strings made when a string constant is used at `bytes`, keyed by canonical `Text`.
  string_bytes: BTreeMap<Text, Bytes>,
  /// Path rows for which `ambiguous-glob` has already been reported.
  ambiguous_reported: BTreeSet<u32>,
  /// Whether the constants are being evaluated: what follows is used then alone, and cleared.
  running: bool,
  /// The value made with each default's count.
  defaults: BTreeMap<CountKey, u32>,
  /// What is open, in the order it was opened: each default or constant whose component is not
  /// closed. Its place is its order.
  opened: Vec<Opened>,
  /// The order of each default that is open.
  open: BTreeMap<CountKey, u32>,
  /// The reads of what is open, for the labels of a cycle.
  log: Vec<OpenRead>,
}

/// A constant.
#[derive(Clone, Copy)]
pub(super) struct ConstEntry {
  def: DefId,
  /// The tree of its value.
  pub(super) tree: u32,
  /// The type it declares.
  ty: Option<TyId>,
  /// Its value, in [`Constants::vals`], once its frame is opened.
  val: u32,
  state: ConstState,
  /// Its order, while its component is not closed. It is kept apart from the state, since one that
  /// a limit stopped may still be open.
  open: Option<u32>,
}

/// What is known of a constant.
#[derive(Clone, Copy)]
enum ConstState {
  /// Nothing yet: it was not read.
  Pending,
  /// Its component is not closed.
  Open,
  /// It has its value.
  Ready,
  /// It is on a cycle, which was reported.
  Cyclic,
  /// This limit stopped it.
  Stopped(CoerceStop),
}

/// A value a constant holds, or a default it leaves out.
#[derive(Clone, Copy)]
pub(super) struct ConstVal {
  /// Where it is written: a use's location for what a constant's name gives.
  at: Location,
  /// The type it is made against, with its `!`.
  ty: Option<TyId>,
  /// How many rows a use of it makes, `u32::MAX` standing for that many or more. An operator's
  /// application is one, where a copy of the literal has one for each operand too.
  rows: u32,
  /// Its identity, when it is a leaf that has one.
  ident: Option<Ident>,
  kind: ConstValKind,
}

impl ConstVal {
  /// A value reserved, for what is counted later to be made in.
  const RESERVED: Self = Self {
    at: Location::entire(0),
    ty: None,
    rows: 1,
    ident: None,
    kind: ConstValKind::Unresolved,
  };
}

/// What a value is. A list's, a set's and a map's children stand together in [`Constants::vals`],
/// a map's in pairs, each key and then its value.
#[derive(Clone, Copy)]
pub(super) enum ConstValKind {
  Unresolved,
  Null,
  Scalar(Scalar),
  List(PoolRange),
  Set(PoolRange),
  Map(PoolRange),
  /// An input object's, and its run of [`Constants::fields`].
  Object {
    def: DefId,
    fields: PoolRange,
  },
}

/// One field of an object value.
#[derive(Clone, Copy)]
pub(super) struct ConstField {
  pub(super) field: MemberId,
  /// Where its name is written, for one a literal sets.
  pub(super) name: Option<Location>,
  /// Its value: `None` for a field left absent, whose default needs a copy of itself.
  pub(super) val: Option<u32>,
}

/// What a value read at a type is kept by: the value, and the type but for its outer `!`.
#[derive(Clone, Copy, PartialEq, Eq, PartialOrd, Ord)]
struct ReadKey {
  val: u32,
  ty: NullableTy,
}

/// What a constant's value comes to at a type.
#[derive(Clone, Copy)]
pub(super) struct KeptRead {
  /// How many rows a use there makes, or what stopped the reading.
  pub(super) count: Count,
  /// The value there: `None` when it was stopped, and for a use that is one unresolved row whatever
  /// the value holds.
  val: Option<u32>,
  /// How many levels of list the value stands for a lone value under.
  levels: u32,
  /// The first part that does not fit, with the type it was read against.
  unfit: Option<(ConstMismatch, TyId)>,
}

/// A default or a constant whose component is not closed.
#[derive(Clone, Copy)]
struct Opened {
  key: FrameKey,
  /// The least order it reaches, at first its own.
  least: u32,
  /// How long the log was before the read that opened it.
  log: u32,
  /// The order of the nearest constant's frame at it or under it.
  constant: u32,
}

/// A read of something open: the one that opened it, or a later one.
#[derive(Clone, Copy)]
struct OpenRead {
  from: u32,
  to: u32,
  read: ReadAt,
}

/// Where something is read, and how: a label of a cycle.
#[derive(Clone, Copy)]
pub(super) struct ReadAt {
  at: Location,
  kind: EdgeKind,
}

/// How a constant, or a default, needs another.
#[derive(Clone, Copy)]
enum EdgeKind {
  /// A path names this constant.
  ConstRef(DefId),
  /// An object literal leaves this field out, and its default fills it.
  DefaultFill(MemberId),
}

/// What a read of a constant met.
#[derive(Clone, Copy)]
enum Met {
  /// The constant of this entry, with no value yet.
  Pending(u32),
  /// One that is open: the read is an edge.
  Open,
  /// One that is final.
  Final,
}

/// Why a part of a constant's value does not fit the type it is read at.
#[derive(Clone, Copy)]
pub(super) enum ConstMismatch {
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

impl Constants {
  /// The place of the constant `def` in [`entries`](Self::entries).
  fn index_of(&self, def: DefId) -> Option<u32> {
    self
      .entries
      .binary_search_by_key(&def, |entry: &ConstEntry| entry.def)
      .ok()
      .map(dense)
  }

  /// The constant of the entry `entry`, to change.
  fn entry_mut(&mut self, entry: u32) -> Option<&mut ConstEntry> {
    self.entries.get_mut(entry as usize)
  }

  /// Reserves a value, to be made later: its place.
  fn reserve(&mut self) -> u32 {
    let place = dense(self.vals.len());
    self.vals.push(ConstVal::RESERVED);
    place
  }
}

impl Coercion<'_, '_, '_> {
  // ---- The constants, and what is known of each -------------------------------------------------

  /// Gives each constant its value, or marks it on a cycle or stopped, before the walk makes any
  /// row.
  pub(super) fn evaluate_constants(&mut self) {
    // The built-in library declares no constant.
    self.metered = true;
    let mut trees: Vec<(DefId, u32)> = self.raw.constants.clone();
    trees.sort_by_key(|&(def, _): &(DefId, u32)| def);
    let entries: Vec<ConstEntry> = trees
      .into_iter()
      .map(|(def, tree): (DefId, u32)| ConstEntry {
        def,
        tree,
        ty: self
          .builder
          .def_constant_ty(def)
          .and_then(|id| self.builder.occurrence(id))
          .and_then(|occurrence| occurrence.ty),
        val: u32::MAX,
        state: ConstState::Pending,
        open: None,
      })
      .collect();
    let count = dense(entries.len());
    self.constants = Some(Box::new(Constants {
      entries,
      vals: Vec::new(),
      fields: Vec::new(),
      reads: BTreeMap::new(),
      float_rows: BTreeMap::new(),
      string_bytes: BTreeMap::new(),
      ambiguous_reported: BTreeSet::new(),
      running: true,
      defaults: BTreeMap::new(),
      opened: Vec::new(),
      open: BTreeMap::new(),
      log: Vec::new(),
    }));
    for entry in 0..count {
      // One counted already, by a constant that names it, is kept.
      let _ = self.count(FrameKey::Constant(entry), true);
    }
    if let Some(constants) = self.constants.as_mut() {
      debug_assert!(
        constants.opened.is_empty() && constants.open.is_empty() && constants.log.is_empty(),
        "every component closes with the count that opened it"
      );
      constants.running = false;
      constants.defaults = BTreeMap::new();
      constants.opened = Vec::new();
      constants.open = BTreeMap::new();
      constants.log = Vec::new();
    }
  }

  /// Makes the rows of `def`'s value, when `def` is a constant, where it is written. A limit that
  /// stopped its value and that making them did not say is said at its name.
  pub(super) fn constant(&mut self, def: DefId) {
    let Some(ConstEntry {
      tree, ty, state, ..
    }) = self.constant_of(def)
    else {
      return;
    };
    let limits = self.limits_said;
    #[cfg(debug_assertions)]
    let errors = self.reporter.errors();
    let Some(value) = self.value(tree, ty, Mode::Written(Site::Constant)) else {
      return;
    };
    self.builder.set_constant_value(def, value);
    if let ConstState::Stopped(stop) = state
      && self.limits_said == limits
    {
      self.report_stopped(def, stop);
    }
    #[cfg(debug_assertions)]
    if let ConstState::Ready = state
      && self.limits_said == limits
      && self.reporter.errors() == errors
    {
      self.assert_made(def, value);
    }
  }

  /// Whether the constants are being evaluated.
  pub(super) fn evaluating(&self) -> bool {
    self
      .constants
      .as_ref()
      .is_some_and(|constants| constants.running)
  }

  /// The constant of the entry `entry`.
  pub(super) fn constant_entry(&self, entry: u32) -> Option<ConstEntry> {
    self
      .constants
      .as_ref()?
      .entries
      .get(entry as usize)
      .copied()
  }

  /// The entry of the constant `def`.
  fn constant_of(&self, def: DefId) -> Option<ConstEntry> {
    self.constant_entry(self.constants.as_ref()?.index_of(def)?)
  }

  /// The value at `val`.
  fn const_value(&self, val: u32) -> Option<ConstVal> {
    self.constants.as_ref()?.vals.get(val as usize).copied()
  }

  /// What `constant` is, when it has a value that is not unresolved.
  pub(super) fn known_value(&self, constant: DefId) -> Option<ConstValKind> {
    let entry = self.constant_of(constant)?;
    if !matches!(entry.state, ConstState::Ready) {
      return None;
    }
    match self.const_value(entry.val)?.kind {
      ConstValKind::Unresolved => None,
      kind => Some(kind),
    }
  }

  /// Whether the value of `constant` is known, and is `null`.
  pub(super) fn constant_is_null(&self, constant: DefId) -> bool {
    matches!(self.known_value(constant), Some(ConstValKind::Null))
  }

  // ---- Names -------------------------------------------------------------------------------------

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

  /// The constant `node` of `tree` is a path to, when it is one.
  pub(super) fn constant_at(&self, node: u32, tree: RawTree) -> Option<DefId> {
    let RawKind::Path(row) = self.kind(node) else {
      return None;
    };
    match self.lookup_constant(row, tree) {
      ConstantLookup::Found(constant) => Some(constant),
      ConstantLookup::Ambiguous(_) | ConstantLookup::NotConstant => None,
    }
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

  /// Resolves an integer constant referenced inside a `bytes` list (`[B, 1]`).
  pub(super) fn const_byte(
    &mut self,
    child: u32,
    row: u32,
    tree: RawTree,
  ) -> Result<Option<u8>, Refused> {
    match self.lookup_constant(row, tree) {
      ConstantLookup::Found(const_def) => {
        match self.known_value(const_def) {
          // One that has no value, on a cycle, stopped or still open, said why elsewhere.
          None => Ok(None),
          Some(ConstValKind::Scalar(Scalar::Int {
            row: int_row,
            negative,
            bits,
            power,
          })) => {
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
          Some(_) => Err(Refused {
            node: child,
            why: Why::Byte,
          }),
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

  // ---- Its frame --------------------------------------------------------------------------------

  /// The count kept for the constant of `entry`: `None` before it is read.
  pub(super) fn constant_count(&self, entry: u32) -> Option<Count> {
    let ConstEntry { val, state, .. } = self.constant_entry(entry)?;
    match state {
      ConstState::Pending => None,
      ConstState::Stopped(stop) => Some(stop.count()),
      ConstState::Open | ConstState::Ready | ConstState::Cyclic => Some(Count::Rows(
        self
          .const_value(val)
          .map_or(1, |value: ConstVal| value.rows),
      )),
    }
  }

  /// Opens the constant of `entry`, whose order is `order`, its value to be made in `out`: its tree
  /// and the type it declares.
  pub(super) fn open_constant(
    &mut self,
    entry: u32,
    order: u32,
    out: u32,
  ) -> (Option<u32>, Option<TyId>) {
    let Some(entry) = self
      .constants
      .as_mut()
      .and_then(|constants| constants.entry_mut(entry))
    else {
      return (None, None);
    };
    entry.state = ConstState::Open;
    entry.open = Some(order);
    entry.val = out;
    (Some(entry.tree), entry.ty)
  }

  /// Keeps `count` as what the frame of the constant of `entry` came to: its state is told when its
  /// component closes, but for a limit that stopped it.
  pub(super) fn keep_constant(&mut self, entry: u32, count: Count) {
    let stop = match count {
      Count::Past => CoerceStop::ValueSteps,
      Count::PastExpr => CoerceStop::ExpressionSteps,
      Count::Unbuilt(limit) => CoerceStop::Built(limit),
      Count::Rows(_) | Count::Poisoned | Count::Counting => return,
    };
    if let Some(entry) = self
      .constants
      .as_mut()
      .and_then(|constants| constants.entry_mut(entry))
    {
      entry.state = ConstState::Stopped(stop);
    }
  }

  /// Keeps `out` as the value made with the count of the default `key`.
  pub(super) fn keep_default(&mut self, key: CountKey, out: u32) {
    if let Some(constants) = self.constants.as_mut() {
      constants.defaults.insert(key, out);
    }
  }

  // ---- What is open, and its components ---------------------------------------------------------

  /// Gives what `key` names its order among what is open, `read` being the read that opens it, from
  /// the frame on top: [`UNORDERED`] for a value, and where no constant is being evaluated.
  pub(super) fn open_order(&mut self, key: FrameKey, read: Option<ReadAt>) -> u32 {
    let under = self.frames.last().map(|frame: &Frame| frame.opened);
    let Some(constants) = self.constants.as_mut() else {
      return UNORDERED;
    };
    if !constants.running || matches!(key, FrameKey::Value(_)) {
      return UNORDERED;
    }
    let order = dense(constants.opened.len());
    let log = dense(constants.log.len());
    if let (Some(from), Some(read)) = (under, read) {
      constants.log.push(OpenRead {
        from,
        to: order,
        read,
      });
    }
    let constant = match key {
      FrameKey::Constant(_) => order,
      FrameKey::Default(_) | FrameKey::Value(_) => under
        .and_then(|under: u32| constants.opened.get(under as usize))
        .map_or(order, |under: &Opened| under.constant),
    };
    if let FrameKey::Default(key) = key {
      constants.open.insert(key, order);
    }
    constants.opened.push(Opened {
      key,
      least: order,
      log,
      constant,
    });
    order
  }

  /// Notes that the frame on top reads what is open at `order`: it reaches as low.
  fn edge(&mut self, order: u32, read: ReadAt) {
    let Some(from) = self.frames.last().map(|frame: &Frame| frame.opened) else {
      return;
    };
    let Some(constants) = self.constants.as_mut() else {
      return;
    };
    if let Some(reader) = constants.opened.get_mut(from as usize) {
      reader.least = reader.least.min(order);
      constants.log.push(OpenRead {
        from,
        to: order,
        read,
      });
    }
  }

  /// Closes the component of what `frame`, just closed, filled, when it reaches nothing opened
  /// before it; else hands what it reaches to the frame under it, and it stays open. Answers
  /// whether what is kept for it stands: a default of a cycle that holds a constant is dropped, to
  /// be counted again when next asked, by when each constant it reaches is final.
  pub(super) fn close_order(&mut self, frame: &Frame) -> bool {
    let order = frame.opened;
    let under = self.frames.last().map(|frame: &Frame| frame.opened);
    let Some(constants) = self.constants.as_mut() else {
      return true;
    };
    let Some(&Opened { least, log, .. }) = constants.opened.get(order as usize) else {
      return true;
    };
    if least < order {
      if let Some(under) = under.and_then(|under: u32| constants.opened.get_mut(under as usize)) {
        under.least = under.least.min(least);
      }
      return true;
    }
    let members: Vec<FrameKey> = constants
      .opened
      .drain(order as usize..)
      .map(|opened: Opened| opened.key)
      .collect();
    // The read that opened it goes too, from a frame outside: an order is used again.
    let reads: Vec<OpenRead> = constants
      .log
      .drain(log as usize..)
      .filter(|read: &OpenRead| read.from >= order)
      .collect();
    let cycle = members.len() > 1
      || reads
        .iter()
        .any(|read: &OpenRead| read.from == order && read.to == order);
    let mut first: Option<u32> = None;
    for &member in &members {
      self.types.tick();
      match member {
        FrameKey::Default(key) => {
          constants.open.remove(&key);
        }
        FrameKey::Constant(entry) => {
          first = Some(first.map_or(entry, |first: u32| first.min(entry)));
          if let Some(entry) = constants.entry_mut(entry) {
            debug_assert!(
              entry.open.is_some()
                && matches!(entry.state, ConstState::Open | ConstState::Stopped(_)),
              "a constant of a component is open until it closes"
            );
            entry.open = None;
            if let ConstState::Open = entry.state {
              entry.state = if cycle {
                ConstState::Cyclic
              } else {
                ConstState::Ready
              };
            }
          }
        }
        FrameKey::Value(_) => {}
      }
    }
    let (true, Some(first)) = (cycle, first) else {
      return true;
    };
    self.report_constant_cycle(first, order, &members, reads);
    for &member in &members {
      if let FrameKey::Default(key) = member
        && matches!(
          self.counts.get(&key),
          Some(Count::Rows(_) | Count::Poisoned | Count::Counting)
        )
      {
        self.counts.remove(&key);
        self.unfit.remove(&key);
        self.mismatches.remove(&key);
        self.beneath.remove(&key);
        if let Some(constants) = self.constants.as_mut() {
          constants.defaults.remove(&key);
        }
      }
    }
    match frame.key {
      FrameKey::Default(key) => self.counts.contains_key(&key),
      FrameKey::Constant(_) | FrameKey::Value(_) => true,
    }
  }

  /// Reports `constant-cycle` at the constant of the entry `first`, the least of a component,
  /// `members` in the order they were opened from `order` on, whose reads are `reads`: labelled
  /// along a shortest way from it back to it.
  fn report_constant_cycle(
    &mut self,
    first: u32,
    order: u32,
    members: &[FrameKey],
    mut reads: Vec<OpenRead>,
  ) {
    let Some(ConstEntry { def, .. }) = self.constant_entry(first) else {
      return;
    };
    let Some(start) = members
      .iter()
      .position(|&member: &FrameKey| member == FrameKey::Constant(first))
    else {
      return;
    };
    // Each member's reads, one run each, in the order they were made.
    reads.sort_by_key(|read: &OpenRead| read.from);
    let place = |order_of: u32| (order_of.saturating_sub(order)) as usize;
    let mut runs: Vec<PoolRange> = vec![PoolRange { start: 0, end: 0 }; members.len()];
    for (at, read) in reads.iter().enumerate() {
      self.types.tick();
      if let Some(run) = runs.get_mut(place(read.from)) {
        if run.end == 0 {
          run.start = dense(at);
        }
        run.end = dense(at).saturating_add(1);
      }
    }
    // The read each member was first reached by, breadth first.
    let mut reached: Vec<Option<usize>> = vec![None; members.len()];
    let mut queue: VecDeque<usize> = VecDeque::from([start]);
    let mut last: Option<usize> = None;
    'walk: while let Some(member) = queue.pop_front() {
      let run = runs
        .get(member)
        .copied()
        .unwrap_or(PoolRange { start: 0, end: 0 });
      for at in run.start as usize..run.end as usize {
        self.types.tick();
        let Some(to) = reads.get(at).map(|read: &OpenRead| place(read.to)) else {
          break;
        };
        if to == start {
          last = Some(at);
          break 'walk;
        }
        if let Some(by) = reached.get_mut(to)
          && by.is_none()
        {
          *by = Some(at);
          queue.push_back(to);
        }
      }
    }
    let mut way: Vec<ReadAt> = Vec::new();
    while let Some(read) = last.and_then(|at: usize| reads.get(at)) {
      way.push(read.read);
      let from = place(read.from);
      last = if from == start {
        None
      } else {
        reached.get(from).copied().flatten()
      };
    }

    let at = self.builder.def_location(def);
    let name = Excerpt(self.builder.def_name(def));
    let kind = DiagnosticKind::ConstantCycle;
    let mut report = Diagnostic::builder(kind.code(), at)
      .severity(kind.severity())
      .message(format!(
        "the constant `{name}` depends on its own value in a cycle"
      ))
      .primary_label(kind.title());
    for &ReadAt { at, kind } in way.iter().rev().take(MAX_CYCLE_LABELS) {
      if at.is_entire() {
        continue;
      }
      let label = match kind {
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
      report = report.label(at, label);
    }
    self.reporter.report(
      report
        .help("break the cycle so each constant can be evaluated from constants defined without it")
        .build(),
    );
  }

  // ---- What the count reads ---------------------------------------------------------------------

  /// Reads `constant`, which a path at `at` names, from the frame on top: one that is open is an
  /// edge of it, asked before its state, since a stopped one may still be open.
  fn meet(&mut self, constant: DefId, at: Location) -> Met {
    let Some(place) = self
      .constants
      .as_ref()
      .and_then(|constants| constants.index_of(constant))
    else {
      return Met::Final;
    };
    let Some(ConstEntry { state, open, .. }) = self.constant_entry(place) else {
      return Met::Final;
    };
    if let Some(order) = open {
      self.edge(
        order,
        ReadAt {
          at,
          kind: EdgeKind::ConstRef(constant),
        },
      );
      return Met::Open;
    }
    match state {
      ConstState::Pending => Met::Pending(place),
      ConstState::Open | ConstState::Ready | ConstState::Cyclic | ConstState::Stopped(_) => {
        Met::Final
      }
    }
  }

  /// Opens the frame of the constant of `entry`, `constant`, which a path at `at` names.
  fn open_named(&mut self, entry: u32, constant: DefId, at: Location) {
    self.open(
      FrameKey::Constant(entry),
      true,
      false,
      Some(ReadAt {
        at,
        kind: EdgeKind::ConstRef(constant),
      }),
    );
  }

  /// Puts back the node of `count`, whose step is paid, to be counted again.
  fn put_back(&mut self, count: NodeCount) {
    self.counting.push(Counted::Node(NodeCount {
      paid: true,
      ..count
    }));
  }

  /// Whether `constant`, named at `at` by the node of `count` and asked whether it is `null`, has
  /// no value yet: its frame is opened, and the node put back.
  pub(super) fn opened_first(&mut self, count: NodeCount, constant: DefId, at: Location) -> bool {
    match self.meet(constant, at) {
      Met::Pending(entry) => {
        self.put_back(count);
        self.open_named(entry, constant, at);
        true
      }
      Met::Open | Met::Final => false,
    }
  }

  /// Whether the constants named under `node`, of the class `class`, are to be read before it: the
  /// evaluator reads an expression, and `leaf` a `bytes` list, in one go. One whose reading is kept
  /// needs none: each was final then.
  pub(super) fn reads_names(&self, node: u32, class: Class) -> bool {
    match class {
      Class::Expr(base) => self.expr_unread(node, base),
      Class::Leaf(Base::Bytes) => {
        matches!(self.kind(node), RawKind::List) && !self.byte_strings.contains_key(&node)
      }
      Class::Leaf(_)
      | Class::NoValue
      | Class::Null
      | Class::NotNull
      | Class::List(_)
      | Class::Lone(_)
      | Class::Object(_)
      | Class::Set(_)
      | Class::Map(_)
      | Class::Constant(_)
      | Class::Ambiguous(_)
      | Class::Unfit(_)
      | Class::Refused => false,
    }
  }

  /// Goes through the raw nodes `names` says for the constants their paths name, whether or not
  /// what reads the node over them reaches each: opens the first with no value yet, to go on from
  /// it after; and marks the node, next on the count's stack, when one is open.
  pub(super) fn count_names(&mut self, names: NamesCount) {
    let Some(tree) = self.counted_tree() else {
      return;
    };
    let NamesCount { next, after } = names;
    for node in next..after {
      self.types.tick();
      let Some(constant) = self.constant_at(node, tree) else {
        continue;
      };
      let at = self
        .raw
        .nodes
        .get(node as usize)
        .map_or(Location::entire(tree.source), |raw: &RawNode| {
          Location::new(tree.source, raw.span)
        });
      match self.meet(constant, at) {
        Met::Pending(entry) => {
          self
            .counting
            .push(Counted::Names(NamesCount { next: node, after }));
          self.open_named(entry, constant, at);
          return;
        }
        Met::Open => {
          if let Some(Counted::Node(over)) = self.counting.last_mut() {
            over.names = Names::Open;
          }
        }
        Met::Final => {}
      }
    }
  }

  /// The read that `fill`, a default the object literal on top leaves out, is, while constants are
  /// evaluated.
  pub(super) fn fill_read(&self, fill: FillCount) -> Option<ReadAt> {
    let field = self.const_field(fill.out?)?.field;
    let source = self.counted_tree()?.source;
    let literal = self.raw.nodes.get(fill.literal as usize)?;
    Some(ReadAt {
      at: Location::new(source, literal.span),
      kind: EdgeKind::DefaultFill(field),
    })
  }

  /// Notes that `fill` reads the default `key`, when it is open, and answers whether the read is
  /// cut there: the default is still being counted, and a constant's frame stands between. A copy of
  /// it does not hold a copy of itself: the constant needs its own value, and the component says
  /// so. Nothing is counted, poisoned or reported.
  pub(super) fn cut_by_constant(&mut self, fill: FillCount, key: CountKey) -> bool {
    let Some(order) = self
      .constants
      .as_ref()
      .and_then(|constants| constants.open.get(&key).copied())
    else {
      return false;
    };
    if let Some(read) = self.fill_read(fill) {
      self.edge(order, read);
    }
    let constant = self
      .frames
      .last()
      .zip(self.constants.as_ref())
      .and_then(|(frame, constants)| constants.opened.get(frame.opened as usize))
      .map_or(0, |top: &Opened| top.constant);
    matches!(self.counts.get(&key), Some(Count::Counting)) && order < constant
  }

  /// Gives the field that `fill` leaves out the value of the default `key`, where one is made.
  pub(super) fn take_value(&mut self, fill: FillCount, key: CountKey) {
    if let Some(place) = fill.out
      && let Some(constants) = self.constants.as_mut()
    {
      let made = constants.defaults.get(&key).copied();
      if let Some(field) = constants.fields.get_mut(place as usize) {
        field.val = made;
      }
    }
  }

  /// Counts a use of `constant`, which the node of `count` names at `at`: its rows are those of the
  /// constant's value at the type expected there, and so are its identity and whether it fits. A
  /// constant with no value yet, and a value not read at that type yet, open a frame, and the node
  /// is put back. One that is open, on a cycle or stopped is one unresolved row, and nothing more
  /// is said.
  pub(super) fn count_constant_use(
    &mut self,
    count: NodeCount,
    constant: DefId,
    at: Location,
  ) -> Result<(), Count> {
    let NodeCount { ty, slot, out, .. } = count;
    let Some(ty) = ty else {
      return Ok(());
    };
    let open = match self.meet(constant, at) {
      Met::Pending(entry) => {
        self.put_back(count);
        self.open_named(entry, constant, at);
        return Ok(());
      }
      Met::Open => true,
      Met::Final => false,
    };
    let entry = self
      .constant_of(constant)
      .filter(|entry: &ConstEntry| !open && matches!(entry.state, ConstState::Ready));
    let Some(ConstEntry { val, .. }) = entry else {
      self.add_rows(1)?;
      self.put(out, at, Some(ty), None, ConstValKind::Unresolved);
      self.hold(
        slot,
        HeldSlot {
          ident: None,
          given: true,
          open,
        },
      );
      return Ok(());
    };
    let Some(KeptRead {
      count: rows,
      val,
      levels: _,
      unfit,
    }) = self.kept_read(ValueRead { val, ty })
    else {
      self.put_back(count);
      self.open(FrameKey::Value(ValueRead { val, ty }), true, false, None);
      return Ok(());
    };
    let Count::Rows(rows) = rows else {
      return Err(rows);
    };
    // As many rows as cannot be told are more than any budget pays for; a constant's own are held
    // to none.
    if rows == u32::MAX && !self.in_constant() {
      return Err(Count::Past);
    }
    self.add_rows(rows)?;
    if unfit.is_some() {
      self.misfit();
    }
    let value = val.and_then(|val: u32| self.const_value(val));
    self.hold(
      slot,
      HeldSlot {
        ident: value.and_then(|value: ConstVal| value.ident),
        given: true,
        open: false,
      },
    );
    self.share(out, at, ty, value);
    Ok(())
  }

  // ---- The arena --------------------------------------------------------------------------------

  /// Reserves a value, to be made later: its place.
  pub(super) fn reserve(&mut self) -> u32 {
    self
      .constants
      .as_mut()
      .map_or(0, |constants| constants.reserve())
  }

  /// How many values there are.
  pub(super) fn value_count(&self) -> u32 {
    self
      .constants
      .as_ref()
      .map_or(0, |constants| dense(constants.vals.len()))
  }

  /// How many fields the object values have.
  pub(super) fn field_count(&self) -> u32 {
    self
      .constants
      .as_ref()
      .map_or(0, |constants| dense(constants.fields.len()))
  }

  /// Appends `field` to the fields of the object values: its place.
  pub(super) fn push_field(&mut self, field: ConstField) -> u32 {
    let place = self.field_count();
    if let Some(constants) = self.constants.as_mut() {
      constants.fields.push(field);
    }
    place
  }

  /// The field at `place` of the object values' fields.
  pub(super) fn const_field(&self, place: u32) -> Option<ConstField> {
    self.constants.as_ref()?.fields.get(place as usize).copied()
  }

  /// Makes the value `out`, when there is one, `kind`, one row, of the type `ty`, written at `at`,
  /// with the identity `ident`.
  pub(super) fn put(
    &mut self,
    out: Option<u32>,
    at: Location,
    ty: Option<TyId>,
    ident: Option<Ident>,
    kind: ConstValKind,
  ) {
    if let Some(out) = out
      && let Some(value) = self
        .constants
        .as_mut()
        .and_then(|constants| constants.vals.get_mut(out as usize))
    {
      *value = ConstVal {
        at,
        ty,
        rows: 1,
        ident,
        kind,
      };
    }
  }

  /// Makes the value `out`, when there is one, a share of `value`, read at `ty` where `at` is: the
  /// root is made again, and what is under it stands as it is. `None` is one unresolved value.
  fn share(&mut self, out: Option<u32>, at: Location, ty: TyId, value: Option<ConstVal>) {
    let Some(ConstVal {
      rows, ident, kind, ..
    }) = value
    else {
      self.put(out, at, Some(ty), None, ConstValKind::Unresolved);
      return;
    };
    self.put(out, at, Some(ty), ident, kind);
    if let Some(out) = out
      && let Some(value) = self
        .constants
        .as_mut()
        .and_then(|constants| constants.vals.get_mut(out as usize))
    {
      value.rows = rows;
    }
  }

  /// Schedules the closing of the value `out`, a list, a set, a map or an object, when there is
  /// one, under what it holds, which is scheduled over it; `refused` when it is one unresolved value
  /// whatever it holds. Answers where it stands on the count's stack, for
  /// [`give_children`](Self::give_children).
  pub(super) fn open_value(&mut self, out: Option<u32>, refused: bool) -> Option<usize> {
    let out = out?;
    let place = self.counting.len();
    self.counting.push(Counted::Close(CloseCount {
      out,
      kind: ConstValKind::Unresolved,
      refused,
    }));
    Some(place)
  }

  /// Gives the value whose closing stands at `close` on the count's stack its kind.
  pub(super) fn give_children(&mut self, close: Option<usize>, kind: ConstValKind) {
    if let Some(close) = close
      && let Some(Counted::Close(close)) = self.counting.get_mut(close)
    {
      close.kind = kind;
    }
  }

  /// Closes a value, all it holds being made: its kind, and as many rows as a use of it makes.
  pub(super) fn close_value(&mut self, close: CloseCount) {
    let CloseCount { out, kind, refused } = close;
    let Some(constants) = self.constants.as_mut() else {
      return;
    };
    let (kind, rows) = if refused {
      (ConstValKind::Unresolved, 1)
    } else {
      let rows_of = |vals: &[ConstVal], val: u32| {
        vals
          .get(val as usize)
          .map_or(1, |value: &ConstVal| value.rows)
      };
      let mut rows: u32 = 1;
      match kind {
        ConstValKind::List(PoolRange { start, end })
        | ConstValKind::Set(PoolRange { start, end })
        | ConstValKind::Map(PoolRange { start, end }) => {
          for val in start..end {
            self.types.tick();
            rows = rows.saturating_add(rows_of(&constants.vals, val));
          }
        }
        ConstValKind::Object {
          fields: PoolRange { start, end },
          ..
        } => {
          for place in start..end {
            self.types.tick();
            if let Some(val) = constants
              .fields
              .get(place as usize)
              .and_then(|field: &ConstField| field.val)
            {
              rows = rows.saturating_add(rows_of(&constants.vals, val));
            }
          }
        }
        ConstValKind::Unresolved | ConstValKind::Null | ConstValKind::Scalar(_) => {}
      }
      (kind, rows)
    };
    if let Some(value) = constants.vals.get_mut(out as usize) {
      value.kind = kind;
      value.rows = rows;
    }
  }

  /// Makes the `levels` lists a lone value stands for, the first in `out`, against `ty`, a list
  /// type, at `at`, each a step and a value holding the next: the value under them, reserved.
  pub(super) fn make_levels(
    &mut self,
    out: u32,
    at: Location,
    ty: TyId,
    levels: u32,
  ) -> Result<u32, Count> {
    if !self.charge(levels) {
      return Err(Count::Past);
    }
    let mut out = out;
    let mut ty = Some(ty);
    for _ in 0..levels {
      self.types.tick();
      let under = self.reserve();
      self.put(Some(out), at, ty, None, ConstValKind::Unresolved);
      let close = self.open_value(Some(out), false);
      self.give_children(
        close,
        ConstValKind::List(PoolRange {
          start: under,
          end: under.saturating_add(1),
        }),
      );
      ty = ty.and_then(|ty: TyId| self.element(ty));
      out = under;
    }
    Ok(out)
  }

  /// The element of the list type `ty`.
  fn element(&self, ty: TyId) -> Option<TyId> {
    match self.builder.ty_shape(ty) {
      Some(Shape::List(element)) => Some(element),
      _ => None,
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

  /// Evaluates a reference to an already-evaluated constant `target_def` against `ty`, sharing
  /// immutable same-type subtrees in O(1) and caching cross-type coercions while charging the
  /// analysis-wide `max_value_steps` and `max_values` budgets.
  fn eval_const_ref_to_val(
    &mut self,
    at: Location,
    target_def: DefId,
    ty: TyId,
    charged: bool,
  ) -> Result<(u32, Option<Ident>), ConstEvalStop> {
    let dst_key = self.nullable_ty(ty);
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
              Some(Shape::Named(def)) => match (self.base(def, ty), cur_cval.kind) {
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
                  match self.const_object_missing_required(expected_def, &fields, env) {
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
                    let expected = match self.under(f.field, env) {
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
                  match self.coerce_const_scalar(cur_cval.kind, ty, def, base, true) {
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
    materialize: bool,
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
        let expected = self.under(req.field, env)?;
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
  fn plan_const_copy(
    &mut self,
    root_val: u32,
    ty: TyId,
    row_limit: Option<(u32, u32)>,
    pay_steps: bool,
    judged: bool,
  ) -> Result<CopyPlan, PlanStop> {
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

    // Determine lone-value list wrapper depth around the constant's root row.
    let root_kind = root_cval.kind;
    let (list_wrappers, inner_ty) = match root_kind {
      ConstValKind::Null | ConstValKind::Unresolved | ConstValKind::List { .. } => (0u32, ty),
      _ => match self.builder.ty_shape(ty) {
        Some(Shape::List(element)) => {
          let ListLevels {
            depth,
            element: under,
          } = self.list_levels(element);
          if self.is_list(under) {
            let total = depth.saturating_add(2);
            check_limit(total)?;
            return Ok(CopyPlan {
              total_rows: total,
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
    check_limit(total_rows)?;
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
          if judged
            && self
              .idents_have_duplicate(slice, held, pay_steps)
              .map_err(|stop| match stop {
                Stop::Steps => PlanStop::Budget(Budget::Steps),
                Stop::Built(limit) => PlanStop::Built(limit),
              })?
          {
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
            total_rows = total_rows
              .checked_add(cur_cval.rows)
              .ok_or(PlanStop::Budget(Budget::Steps))?;
            check_limit(total_rows)?;
            if root && list_wrappers == 0 {
              root_ident = cur_cval.ident;
            }
            if let Some(slot) = slot
              && let Some(entry) = held_idents.get_mut(slot)
            {
              *entry = cur_cval.ident;
            }
            continue;
          }
          total_rows = total_rows
            .checked_add(1)
            .ok_or(PlanStop::Budget(Budget::Steps))?;
          check_limit(total_rows)?;
          let kind = cur_cval.kind;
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
                  check_limit(total_rows.saturating_add(len))?;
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
                  total_rows = total_rows
                    .checked_add(depth)
                    .ok_or(PlanStop::Budget(Budget::Steps))?;
                  check_limit(total_rows)?;
                  if self.is_list(under) {
                    total_rows = total_rows
                      .checked_add(1)
                      .ok_or(PlanStop::Budget(Budget::Steps))?;
                    check_limit(total_rows)?;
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
              Some(Shape::Named(def)) => match (self.base(def, ty), kind) {
                (Some(Base::Set(element)), ConstValKind::Set { start, len }) => {
                  check_limit(total_rows.saturating_add(len))?;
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
                  check_limit(total_rows.saturating_add(len.saturating_mul(2)))?;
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
                  check_limit(total_rows.saturating_add(len))?;
                  let fields: Vec<ConstField> = {
                    let c = self.constants.as_ref().expect("constants");
                    c.fields[start as usize..start as usize + len as usize].to_vec()
                  };
                  let env = Some((ty, expected_def));
                  if judged
                    && self
                      .const_object_missing_required(expected_def, &fields, env)
                      .map_err(|stop| match stop {
                        Stop::Steps => PlanStop::Budget(Budget::Steps),
                        Stop::Built(limit) => PlanStop::Built(limit),
                      })?
                      .is_some()
                  {
                    fits = false;
                  }
                  let mut planned_fields: Vec<(u32, TyId)> = Vec::with_capacity(fields.len());
                  for f in &fields {
                    let expected = self.under(f.field, env).map_err(|stop| match stop {
                      Stop::Steps => PlanStop::Budget(Budget::Steps),
                      Stop::Built(limit) => PlanStop::Built(limit),
                    })?;
                    if let Some(field_ty) = expected.ty {
                      planned_fields.push((f.val, field_ty));
                    } else {
                      total_rows = total_rows
                        .checked_add(1)
                        .ok_or(PlanStop::Budget(Budget::Steps))?;
                      check_limit(total_rows)?;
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
                (Some(base), _) => match self.coerce_const_scalar(kind, ty, def, base, false) {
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

  /// Handles a constant reference during `make`: charges extra copied rows in `Mode::Written`,
  /// emits all rows iteratively with exact `paid == copied` accounting, and reports at most one
  /// error at the use labelled at the constant's definition.
  pub(super) fn make_constant_use(&mut self, making: Making, constant: DefId) {
    let Making {
      node,
      ty,
      tree,
      mode,
      ..
    } = making;
    let Some(ty) = ty else {
      return;
    };
    let Some(raw) = self.raw.nodes.get(node as usize).copied() else {
      return;
    };
    let source = tree.source;
    let use_at = Location::new(source, raw.span);
    let const_expr = Expr::Constant(ConstantUse::new(constant));

    // Step 1: check constant state.
    let root_val = {
      let Some(constants) = self.constants.as_ref() else {
        return;
      };
      let Some(idx) = constants.index_of(constant) else {
        return;
      };
      match constants.entries[idx].state {
        ConstState::Ready(v) => {
          if matches!(constants.vals[v as usize].kind, ConstValKind::Unresolved) {
            let id = self.push(use_at, mode, node);
            self.builder.set_value_ty(id, ty);
            self.path(id, raw.kind);
            self.builder.set_value_expr(id, const_expr);
            return;
          }
          v
        }
        ConstState::Pending | ConstState::Cyclic | ConstState::LimitExceeded => {
          let id = self.push(use_at, mode, node);
          self.builder.set_value_ty(id, ty);
          self.path(id, raw.kind);
          self.builder.set_value_expr(id, const_expr);
          return;
        }
      }
    };

    // Step 2: plan the copy against remaining analysis-wide budgets before expanding children.
    let enforce_written_budget = mode.written() && source >= self.supplied;
    let row_limit = enforce_written_budget.then(|| {
      (
        self.values.left().saturating_add(1),
        self.raw.budget.left().saturating_add(1),
      )
    });
    let plan = match self.plan_const_copy(root_val, ty, row_limit, enforce_written_budget, false) {
      Ok(plan) => plan,
      Err(stop) => {
        let id = self.push(use_at, mode, node);
        self.builder.set_value_ty(id, ty);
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

    // Step 3: in `Mode::Written`, charge extra rows beyond the 1 written path node.
    if mode.written() {
      let extra = plan.total_rows.saturating_sub(1);
      if extra > 0
        && source >= self.supplied
        && let Err(budget) = self.charge_rows(extra)
      {
        let id = self.push(use_at, mode, node);
        self.builder.set_value_ty(id, ty);
        self.path(id, raw.kind);
        self.builder.set_value_expr(id, const_expr);
        self.report_const_copy_limit(use_at, budget);
        return;
      }
      let non_written = extra.saturating_sub(plan.list_wrappers);
      self.paid = self.paid.saturating_add(u64::from(non_written));
    }

    // Step 4: emit lone-value list wrappers (if any), then the constant's root and children.
    let mut write_stack: Vec<WriteTask> = Vec::new();
    let mut current_ty = ty;
    for _ in 0..plan.list_wrappers {
      let wrapper_id = self.push(use_at, mode, node);
      self.builder.set_value_ty(wrapper_id, current_ty);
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
                  constant,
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
                    constant,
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
                        constant,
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
              Some(Shape::Named(def)) => match (self.base(def, cur_ty), cval.kind) {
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
                      self.const_object_missing_required(expected_def, &fields, env)
                  {
                    reported_error = true;
                    self.report_const_mismatch(
                      use_at,
                      node,
                      source,
                      constant,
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
                    let field_ty = self.under(f.field, env).ok().and_then(|e| e.ty);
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
                  match self.coerce_const_scalar(cval.kind, cur_ty, def, base, true) {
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
                          constant,
                          Some(cur_ty),
                          mode,
                          mismatch,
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
      | ConstValKind::Object { .. } => {}
    }
  }

  // ---- What is reported -------------------------------------------------------------------------

  /// Reports, at the name of the constant `def`, that `stop` stopped its value.
  fn report_stopped(&mut self, def: DefId, stop: CoerceStop) {
    let at = self.builder.def_location(def);
    let message = match stop {
      CoerceStop::ValueSteps => Message {
        text: format!(
          "evaluating this constant passes `Limits::max_value_steps`, {}, the steps the analysis \
           may take to complete values",
          self.values.max()
        ),
        help: Cow::Borrowed("raise the limit with `Limits::with_max_value_steps`"),
      },
      CoerceStop::ExpressionSteps => Message {
        text: format!(
          "evaluating this constant passes `Limits::max_expression_steps`, {}, the steps \
           evaluating constant expressions may take",
          self.expr_steps.max()
        ),
        help: Cow::Borrowed("raise the limit with `Limits::with_max_expression_steps`"),
      },
      CoerceStop::Built(limit) => self.stopped(Stop::Built(limit), "this constant's value takes"),
    };
    self.coerce_limit(at, stop, message);
  }

  /// Reports `constant-enum-collision` at the use, labelled at both the constant definition and
  /// the colliding enum value.
  pub(super) fn report_collision(&mut self, at: Location, collision: Collision) {
    let Collision {
      constant,
      of,
      member,
    } = collision;
    let kind = DiagnosticKind::ConstantEnumCollision;
    // The name written, the constant's in scope, is the member's.
    let written: &[u8] = match self.builder.member_name(member) {
      Some(sym) => self.builder.spelling(sym),
      None => b"",
    };
    let written = Excerpt(written);
    let const_name = Excerpt(self.builder.def_name(constant));
    let enum_name = Excerpt(self.builder.def_name(of));
    let mut report = Diagnostic::builder(kind.code(), at)
      .severity(kind.severity())
      .message(format!(
        "`{written}` names both the constant `{const_name}` and a value of the enum `{enum_name}`"
      ))
      .primary_label(kind.title());
    let const_loc = self.builder.def_location(constant);
    if !const_loc.is_entire() {
      report = report.label(const_loc, "constant defined here");
    }
    if let Some(member_loc) = self.builder.member_location(member)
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
}

/// Why a value of the kind `kind`, no scalar and of another shape than `base`, does not fit it.
fn shape_mismatch(base: Base, kind: ConstValKind) -> ConstMismatch {
  match (base, kind) {
    (Base::Set(_), _) => ConstMismatch::Collection(Some(Collection::Set)),
    (Base::Map(_), _) => ConstMismatch::Collection(Some(Collection::Map)),
    (_, ConstValKind::Set(_) | ConstValKind::Map(_)) => ConstMismatch::Collection(None),
    _ => ConstMismatch::Kind,
  }
}

/// Whether `scalar` and a row of the kind `kind` are of one kind, and one value where the kind says
/// it whole.
#[cfg(debug_assertions)]
fn same_scalar(scalar: Scalar, kind: ValueKind<'_>) -> bool {
  match (scalar, kind) {
    (Scalar::Bool(a), ValueKind::Bool(b)) => a == b,
    (Scalar::Char(a), ValueKind::Char(b)) => a == b,
    (Scalar::Enum { def, member }, ValueKind::Enum(row)) => {
      def == row.def() && member == row.value()
    }
    (Scalar::Type(a), ValueKind::Type(b)) => a == b,
    (Scalar::Int { .. }, ValueKind::Int(_))
    | (Scalar::Float { .. }, ValueKind::Float(_))
    | (Scalar::String(_), ValueKind::String(_))
    | (Scalar::Bytes(_), ValueKind::Bytes(_))
    | (Scalar::Literal(_), ValueKind::Literal(_)) => true,
    _ => false,
  }
}
