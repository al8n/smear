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
//! What a stopped frame had still to read is let go unread. So where a type without end stops a
//! constant that is also on a cycle, whether `constant-cycle` is reported beside `resource-limit`
//! can turn on the order of an input object's fields: on whether the read that closes the cycle
//! came before the stop or after it.
//!
//! # A use
//!
//! A use at the constant's own type, but for the outer `!`, is its value, for nothing. At another
//! type the value is read once for each type, part by part, in a frame of its own, and that reading
//! is kept: the value it comes to, how many rows it is, and the first part that does not fit. Every
//! use at that type is the kept reading's, whoever asks. The rows of a use are then written from
//! the value, and the writer decides nothing.
//!
//! # A union
//!
//! A value of a union holds the value of one of its members, and the member. What is read against a
//! union, wherever it stands in the value, is a reading of its own, kept by the value and the
//! union: a value nested thirty-six deep is read once at each level. The root of that frame asks,
//! in order, whether the value is of the union itself; whether it is of a member, or of a union
//! among them; whether it is of another union, whose value is then taken off and what it holds
//! asked from the first; and else the kept reading of the value at each member, one by one, each a
//! step. One that fits is the choice, more are a tie, and none does not fit. This is the only place
//! that tells a constant's value from its members: a literal that holds a constant's name asks the
//! same kept reading.
//!
//! Inside a union no lone value stands for a list, so a reading that made one of its value is of no
//! member. A part that ties in its own union still fits the member that holds it, and the tie is
//! reported at the use. A part refused where it was written leaves the member unknown: the use is
//! one unresolved row, and nothing more is said.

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
  types::{
    Stop,
    unions::{FlatMember, FlatPlace, FlatStep},
  },
};

use super::{
  AtUse, Base, Budget, Class, CloseCount, CloseObjectTask, CloseTask, CloseVariantTask, Coded,
  CoerceStop, Coercion, Collision, Count, Counted, EnumAlias, FillCount, FloatBase, Frame,
  FrameKey, GivenRun, Held, HeldCount, HeldSlot, ID_RANGE, Ident, ListLevels, Making, MemberIdent,
  Mode, Names, NamesCount, NodeCount, NodeRead, ObjEnv, PartCount, Range, Refused, Scalar,
  SchemaCode, Site, Slot, Task, ValueRead, Why, WriteValue,
  choice::{Fitting, Tie},
  number::{self, ExactFloat},
  range_help,
  reading::{Reading, TreeRead},
  unbuilt_count,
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
  defaults: BTreeMap<Reading, u32>,
  /// What is open, in the order it was opened: each default or constant whose component is not
  /// closed. Its place is its order.
  opened: Vec<Opened>,
  /// The order of each default that is open.
  open: BTreeMap<Reading, u32>,
  /// The reads of what is open, for the labels of a cycle.
  log: Vec<OpenRead>,
}

/// A constant.
#[derive(Clone, Copy)]
pub(super) struct ConstEntry {
  def: DefId,
  /// Its value, against the type it declares.
  pub(super) reading: Reading,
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
  /// Its identity, when it is a leaf that has one, or a value of a union that holds one.
  ident: Option<MemberIdent>,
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
    /// Whether this object was coerced for another instantiation and converted to its read type.
    converted: bool,
  },
  /// A union's: the member it is of, and the value under it.
  Variant {
    /// The member, nullable.
    member: TyId,
    /// Its place among the union's, as it writes them.
    index: u32,
    /// The value.
    val: u32,
  },
}

/// What is known of a constant that a path names, before it is read anywhere.
#[derive(Clone, Copy)]
pub(super) struct NamedConstant {
  /// The type it declares.
  pub(super) ty: Option<TyId>,
  /// Its value, when it has one.
  pub(super) val: Option<u32>,
  /// Whether that is a value of a union.
  pub(super) variant: bool,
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
  /// How many rows are made over the constant's own root: the levels of list it stands for a lone
  /// value under, and the ways down unions to the members it is of.
  levels: u32,
  /// The first part that does not fit, with the type it was read against.
  pub(super) unfit: Option<(ConstMismatch, TyId)>,
  /// The first part that is of more than one member of its own union.
  tie: Option<Tie>,
  /// Whether a part of the value stood for a list: its root, or one under a list, a set or a map.
  /// Asked where a union's member is read alone: outside one a lone value stands for a list.
  pub(super) lone: bool,
  /// Whether a part of it is not known, what is wrong with it said elsewhere.
  pub(super) silent: bool,
  /// Whether the value, any value of a union that had to come off taken off, is of the type itself,
  /// of a member of it, or of a union among them.
  pub(super) exact: bool,
}

/// The members of a union that a constant's value is asked about: [`Counted::Members`]'s payload.
#[derive(Clone, Copy)]
pub(super) struct MembersCount {
  /// The value, read against the union: the root of its frame.
  part: PartCount,
  /// The place of the member asked next.
  next: u32,
  /// The members that fit so far.
  fitting: Fitting,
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
  InexactInt {
    int_row: u32,
    single: bool,
  },
  InexactFloat {
    value: f64,
  },
  Collection(Option<Collection>),
  MissingField {
    def: DefId,
    field: MemberId,
  },
  DuplicateHeld {
    held: Held,
  },
  /// It fits no member of the union.
  NoMember,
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
      .map(|(def, tree): (DefId, u32)| {
        let ty = self
          .builder
          .def_constant_ty(def)
          .and_then(|id| self.builder.occurrence(id))
          .and_then(|occurrence| occurrence.ty);
        ConstEntry {
          def,
          reading: self.written_reading(tree, ty),
          val: u32::MAX,
          state: ConstState::Pending,
          open: None,
        }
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
    let Some(ConstEntry { reading, state, .. }) = self.constant_of(def) else {
      return;
    };
    let limits = self.limits_said;
    #[cfg(debug_assertions)]
    let errors = self.reporter.errors();
    let Some(value) = self.value(reading, Mode::Written(Site::Constant), false) else {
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

  /// What `constant` is, when it has a value that is not unresolved: for a value of a union, what
  /// it holds, since a value of a union is a value of its member.
  pub(super) fn known_value(&self, constant: DefId) -> Option<ConstValKind> {
    let entry = self.constant_of(constant)?;
    if !matches!(entry.state, ConstState::Ready) {
      return None;
    }
    let mut kind = self.const_value(entry.val)?.kind;
    while let ConstValKind::Variant { val, .. } = kind {
      kind = self.const_value(val)?.kind;
    }
    match kind {
      ConstValKind::Unresolved => None,
      kind => Some(kind),
    }
  }

  /// What is known of `constant`, a constant a path names.
  pub(super) fn named_constant(&self, constant: DefId) -> Option<NamedConstant> {
    let ConstEntry {
      reading,
      val,
      state,
      open,
      ..
    } = self.constant_of(constant)?;
    debug_assert!(
      open.is_none() && !matches!(state, ConstState::Pending),
      "each constant under a node is final before a member is chosen for it"
    );
    let value = match state {
      ConstState::Ready => self.const_value(val),
      ConstState::Pending | ConstState::Open | ConstState::Cyclic | ConstState::Stopped(_) => None,
    };
    Some(NamedConstant {
      ty: reading.ty(),
      val: value.map(|_: ConstVal| val),
      variant: value
        .is_some_and(|value: ConstVal| matches!(value.kind, ConstValKind::Variant { .. })),
    })
  }

  /// Whether the value of `constant` is known, and is `null`.
  pub(super) fn constant_is_null(&self, constant: DefId) -> bool {
    matches!(self.known_value(constant), Some(ConstValKind::Null))
  }

  // ---- Names ------------------------------------------------------------------------------------

  /// Silently checks whether the path at `row` of `tree` names a constant in scope.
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

  /// Resolves the whole path at `row` of `tree` in the type/constant namespace
  /// (`Wanted::TypeOrConstant`), sharing `path.failed` with other readings so failures report at
  /// most once.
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
  /// expected: checks whether the prefix names an enum (so the path is an enum value of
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

  /// Opens the constant of `entry`, whose order is `order`, its value to be made in `out`: its
  /// reading.
  pub(super) fn open_constant(&mut self, entry: u32, order: u32, out: u32) -> Option<Reading> {
    let entry = self
      .constants
      .as_mut()
      .and_then(|constants| constants.entry_mut(entry))?;
    entry.state = ConstState::Open;
    entry.open = Some(order);
    entry.val = out;
    Some(entry.reading)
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
  pub(super) fn keep_default(&mut self, key: Reading, out: u32) {
    if let Some(constants) = self.constants.as_mut() {
      constants.defaults.insert(key, out);
    }
  }

  // ---- What is open, and its components ---------------------------------------------------------

  /// Gives what `key` names its order among what is open, `read` being the read that opens it, from
  /// the frame on top: [`UNORDERED`] for a value and for a choice, which read what is final, and
  /// where no constant is being evaluated.
  pub(super) fn open_order(&mut self, key: FrameKey, read: Option<ReadAt>) -> u32 {
    let under = self.frames.last().map(|frame: &Frame| frame.opened);
    let Some(constants) = self.constants.as_mut() else {
      return UNORDERED;
    };
    if !constants.running || matches!(key, FrameKey::Value(_) | FrameKey::Choice(_)) {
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
      FrameKey::Default(_) | FrameKey::Value(_) | FrameKey::Choice(_) => under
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

  /// Notes that the frame on top reads what is open at `order`: it reaches as low, whether or not
  /// `read`, the label a cycle would give the read, is known.
  fn edge(&mut self, order: u32, read: Option<ReadAt>) {
    let Some(from) = self.frames.last().map(|frame: &Frame| frame.opened) else {
      return;
    };
    let Some(constants) = self.constants.as_mut() else {
      return;
    };
    if let Some(reader) = constants.opened.get_mut(from as usize) {
      reader.least = reader.least.min(order);
      if let Some(read) = read {
        constants.log.push(OpenRead {
          from,
          to: order,
          read,
        });
      }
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
        FrameKey::Value(_) | FrameKey::Choice(_) => {}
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
      FrameKey::Constant(_) | FrameKey::Value(_) | FrameKey::Choice(_) => true,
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
        Some(ReadAt {
          at,
          kind: EdgeKind::ConstRef(constant),
        }),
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
      Some(ReadAt {
        at,
        kind: EdgeKind::ConstRef(constant),
      }),
    );
  }

  /// Puts back the node of `count`, whose step is paid, to be counted again.
  pub(super) fn put_back(&mut self, count: NodeCount) {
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
  /// needs none: each was final then. Those under a node that a union takes are read before it is
  /// classified, and not asked for here.
  pub(super) fn reads_names(&self, node: u32, class: Class, read: TreeRead) -> bool {
    match class {
      Class::Expr(base) => self.expr_unread(node, base, read),
      Class::Leaf(Base::Bytes) => {
        matches!(self.kind(node), RawKind::List)
          && !self.byte_strings.contains_key(&NodeRead {
            node,
            env: self.env_at(node, read),
          })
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
      | Class::Refused
      | Class::Ascribed(_)
      | Class::Variant(_)
      | Class::Waits(_)
      | Class::Stopped(_) => false,
    }
  }

  /// Goes through the raw nodes `names` says for the constants their paths name, whether or not
  /// what reads the node over them reaches each: opens the first with no value yet, to go on from
  /// it after; and marks the node, next on the count's stack, when one is open.
  pub(super) fn count_names(&mut self, names: NamesCount) {
    let Some(tree) = self
      .counted_read()
      .and_then(|read: TreeRead| self.raw_tree(read))
    else {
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
    let source = self.raw_tree(self.counted_read()?)?.source;
    let literal = self.raw.nodes.get(fill.literal as usize)?;
    Some(ReadAt {
      at: Location::new(source, literal.span),
      kind: EdgeKind::DefaultFill(field),
    })
  }

  /// Notes that `fill` reads the default `key`, when it is open, and answers whether the read is
  /// cut there: the default is still being counted, and a constant's frame stands between. A copy
  /// of it does not hold a copy of itself: the constant needs its own value, and the component says
  /// so. Nothing is counted, poisoned or reported.
  pub(super) fn cut_by_constant(&mut self, fill: FillCount, key: Reading) -> bool {
    let Some(order) = self
      .constants
      .as_ref()
      .and_then(|constants| constants.open.get(&key).copied())
    else {
      return false;
    };
    let read = self.fill_read(fill);
    self.edge(order, read);
    let constant = self
      .frames
      .last()
      .zip(self.constants.as_ref())
      .and_then(|(frame, constants)| constants.opened.get(frame.opened as usize))
      .map_or(0, |top: &Opened| top.constant);
    matches!(self.counts.get(&key), Some(Count::Counting)) && order < constant
  }

  /// Gives the field that `fill` leaves out the value of the default `key`, where one is made.
  pub(super) fn take_value(&mut self, fill: FillCount, key: Reading) {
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
      unfit,
      tie,
      ..
    }) = self.kept_read(ValueRead { val, ty })
    else {
      self.put_back(count);
      self.open(FrameKey::Value(ValueRead { val, ty }), true, None);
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
    } else if let Some(tie) = tie {
      self.misfit();
      if let Some(tree) = self.tree_of(count.node) {
        self.record_tie(count.node, tree, tie);
      }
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
        ident: ident.map(MemberIdent::of),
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
    self.put(out, at, Some(ty), None, kind);
    if let Some(out) = out
      && let Some(value) = self
        .constants
        .as_mut()
        .and_then(|constants| constants.vals.get_mut(out as usize))
    {
      value.rows = rows;
      value.ident = ident;
    }
  }

  /// Schedules the closing of the value `out`, a list, a set, a map, an object or a union's, when there is
  /// one, under what it holds, which is scheduled over it; `refused` when it is one unresolved
  /// value whatever it holds. Answers where it stands on the count's stack, for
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
    let mut ident: Option<MemberIdent> = None;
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
        ConstValKind::Variant { member, val, .. } => {
          rows = rows.saturating_add(rows_of(&constants.vals, val));
          // It is told apart by what it holds, and by its member.
          ident = constants
            .vals
            .get(val as usize)
            .and_then(|held: &ConstVal| held.ident)
            .map(|held: MemberIdent| held.within(member));
        }
        ConstValKind::Unresolved | ConstValKind::Null | ConstValKind::Scalar(_) => {}
      }
      (kind, rows)
    };
    if let Some(value) = constants.vals.get_mut(out as usize) {
      value.kind = kind;
      value.rows = rows;
      value.ident = ident;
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

  /// Makes the values of a union, the first in `out`, down the way whose last step is `last`,
  /// against `ty`, at `at`, each a step and a value holding the next: the value under them,
  /// reserved. `out` itself where there is no step.
  pub(super) fn make_way(
    &mut self,
    out: u32,
    at: Location,
    ty: TyId,
    last: Option<u32>,
  ) -> Result<u32, Count> {
    let Some(last) = last else {
      return Ok(out);
    };
    if !self.charge(self.types.flat_steps(last)) {
      return Err(Count::Past);
    }
    let mut out = out;
    let mut ty = ty;
    for FlatStep {
      ty: member, index, ..
    } in self.types.flat_way(last)
    {
      self.types.tick();
      let under = self.reserve();
      self.put(Some(out), at, Some(ty), None, ConstValKind::Unresolved);
      let close = self.open_value(Some(out), false);
      self.give_children(
        close,
        ConstValKind::Variant {
          member,
          index,
          val: under,
        },
      );
      ty = self.builder.intern_nullness(member, true);
      out = under;
    }
    self.put(Some(out), at, Some(ty), None, ConstValKind::Unresolved);
    Ok(out)
  }

  /// The element of the list type `ty`.
  fn element(&self, ty: TyId) -> Option<TyId> {
    match self.builder.ty_shape(ty) {
      Some(Shape::List(element)) => Some(element),
      _ => None,
    }
  }

  // ---- A value at another type ------------------------------------------------------------------

  /// What `read` comes to, when it is known: at the value's own type but for the outer `!`, the
  /// value; for one unresolved, and for a `null`, what it is at any type; else what was kept of a
  /// reading at that type.
  pub(super) fn kept_read(&mut self, read: ValueRead) -> Option<KeptRead> {
    self.types.tick();
    let ValueRead { val, ty } = read;
    let value = self.const_value(val)?;
    let one = |val: Option<u32>, unfit: Option<(ConstMismatch, TyId)>| KeptRead {
      count: Count::Rows(value.rows),
      val,
      levels: 0,
      unfit,
      tie: None,
      lone: false,
      silent: false,
      exact: val.is_some(),
    };
    if self.says_nothing(value) {
      return Some(KeptRead {
        silent: true,
        ..one(None, None)
      });
    }
    match value.kind {
      ConstValKind::Null if self.builder.ty_non_null(ty) => {
        Some(one(None, Some((ConstMismatch::Null, ty))))
      }
      ConstValKind::Null => Some(one(Some(val), None)),
      _ => {
        let at = self.nullable_ty(ty);
        if self.is_of(value, at) {
          return Some(one(Some(val), None));
        }
        self
          .constants
          .as_ref()?
          .reads
          .get(&ReadKey { val, ty: at })
          .copied()
      }
    }
  }

  /// Whether a use of `value` is one unresolved row at any type, with nothing said: it is
  /// unresolved, or a literal kept as it is written where no value is taken, whose type is another
  /// rule's to refuse. No union keeps one, so one of a union's type, under any lists, was written
  /// where the union takes no value.
  fn says_nothing(&mut self, value: ConstVal) -> bool {
    match value.kind {
      ConstValKind::Unresolved => true,
      ConstValKind::Scalar(Scalar::Literal(_)) => {
        let union = value
          .ty
          .map(|ty: TyId| self.under_lists(ty))
          .is_some_and(|ty: TyId| self.is_union(ty));
        union || !matches!(self.takes_value(value.ty, false), Ok(true))
      }
      _ => false,
    }
  }

  /// Whether `value` is of the type `ty`, but for the outer `!`.
  fn is_of(&mut self, value: ConstVal, ty: NullableTy) -> bool {
    value
      .ty
      .is_some_and(|own: TyId| self.nullable_ty(own) == ty)
  }

  /// Opens `read`, a value at another type, to be made in `out`.
  pub(super) fn open_read(&mut self, read: ValueRead, out: u32) {
    let key = self.read_key(read);
    if let Some(constants) = self.constants.as_mut() {
      constants.reads.insert(
        key,
        KeptRead {
          count: Count::Counting,
          val: Some(out),
          levels: 0,
          unfit: None,
          tie: None,
          lone: false,
          silent: false,
          exact: false,
        },
      );
    }
  }

  /// Keeps what the frame of `read` came to: its value's rows, or `count` when it was stopped.
  pub(super) fn keep_read(&mut self, read: ValueRead, count: Count) {
    let key = self.read_key(read);
    let Some(constants) = self.constants.as_mut() else {
      return;
    };
    let Some(kept) = constants.reads.get_mut(&key) else {
      return;
    };
    match count {
      Count::Past | Count::PastExpr | Count::Unbuilt(_) => {
        kept.count = count;
        kept.val = None;
        kept.unfit = None;
        kept.tie = None;
      }
      Count::Rows(_) | Count::Poisoned | Count::Counting => {
        if let Some(val) = kept.val
          && let Some(value) = constants.vals.get(val as usize)
        {
          kept.count = Count::Rows(value.rows);
        }
      }
    }
  }

  /// What `read` is kept by.
  fn read_key(&mut self, read: ValueRead) -> ReadKey {
    let ValueRead { val, ty } = read;
    ReadKey {
      val,
      ty: self.nullable_ty(ty),
    }
  }

  /// The reading of a value on top of the count, to change what is kept of it.
  fn top_read(&mut self) -> Option<&mut KeptRead> {
    let FrameKey::Value(read) = self.frames.last()?.key else {
      return None;
    };
    let key = self.read_key(read);
    self.constants.as_mut()?.reads.get_mut(&key)
  }

  /// Notes that a part of the value read on top does not fit `ty`, as `mismatch` says: the first is
  /// kept.
  pub(super) fn unfit_read(&mut self, mismatch: ConstMismatch, ty: TyId) {
    if let Some(kept) = self.top_read()
      && kept.unfit.is_none()
    {
      kept.unfit = Some((mismatch, ty));
    }
  }

  /// Notes that a part of the value read on top is not known.
  fn silent_read(&mut self) {
    if let Some(kept) = self.top_read() {
      kept.silent = true;
    }
  }

  /// Whether `part` is the root of the frame on top, or what it holds once the unions over it were
  /// taken off.
  fn is_root(&self, part: PartCount) -> bool {
    self
      .frames
      .last()
      .is_some_and(|frame: &Frame| frame.out == Some(part.out))
  }

  /// Reads `part`, a part of a constant's value, against a type: makes its value there, and
  /// schedules its own parts, or fails with the reading's verdict.
  pub(super) fn count_part(&mut self, part: PartCount) -> Result<(), Count> {
    let PartCount {
      val,
      ty,
      slot,
      out,
      paid,
      leans,
      at_root,
    } = part;
    if !paid && !self.charge(1) {
      return Err(Count::Past);
    }
    let Some(value) = self.const_value(val) else {
      return Ok(());
    };
    self.put(
      Some(out),
      value.at,
      Some(ty),
      None,
      ConstValKind::Unresolved,
    );
    if self.says_nothing(value) {
      self.silent_read();
      return Ok(());
    }
    if let ConstValKind::Null = value.kind {
      if self.builder.ty_non_null(ty) {
        self.unfit_read(ConstMismatch::Null, ty);
      } else {
        self.put(Some(out), value.at, Some(ty), None, ConstValKind::Null);
      }
      return Ok(());
    }
    let own = self.nullable_ty(ty);
    if self.is_of(value, own) {
      if self.is_root(part)
        && let Some(kept) = self.top_read()
      {
        kept.exact = true;
      }
      self.share(Some(out), value.at, ty, Some(value));
      self.hold(
        slot,
        HeldSlot {
          ident: value.ident,
          given: true,
          open: false,
        },
      );
      return Ok(());
    }
    if self.is_union(ty) {
      return self.count_member(part, value);
    }
    if let ConstValKind::Variant { val, .. } = value.kind
      && !self.stands_alone(value, ty)?
    {
      // A value of a union is a value of its member, so what it holds is read in its place.
      self.counting.push(Counted::Part(PartCount {
        val,
        paid: false,
        ..part
      }));
      return Ok(());
    }
    match self.builder.ty_shape(ty) {
      Some(Shape::List(element)) => {
        if let ConstValKind::List(items) = value.kind {
          return self.count_parts(part, items, element, element, Held::List);
        }
        let ListLevels {
          depth,
          element: under,
        } = self.list_levels(element);
        if self.is_list(under) {
          // A list type whose element was not interned before it, which interning never makes.
          self.unfit_read(ConstMismatch::Kind, under);
          return Ok(());
        }
        let levels = depth.saturating_add(1);
        if let Some(kept) = self.top_read() {
          if at_root {
            kept.levels = kept.levels.saturating_add(levels);
          }
          kept.lone |= leans;
        }
        let inner = self.make_levels(out, value.at, ty, levels)?;
        self.counting.push(Counted::Part(PartCount {
          val,
          ty: under,
          slot: None,
          out: inner,
          paid: true,
          leans,
          at_root,
        }));
        Ok(())
      }
      Some(Shape::Named(def)) => {
        let Some(base) = self.base(def, ty, leans).map_err(unbuilt_count)? else {
          self.silent_read();
          return Ok(());
        };
        match (base, value.kind) {
          // No constant is of an interface: it leans on nothing.
          (Base::Interface, _) => {
            self.unfit_read(ConstMismatch::Kind, ty);
            Ok(())
          }
          (Base::Set(element), ConstValKind::Set(items)) => {
            self.count_parts(part, items, element, element, Held::Set)
          }
          (Base::Map(types), ConstValKind::Map(items)) => {
            self.count_parts(part, items, types.key, types.value, Held::Map)
          }
          (Base::Object(expected), ConstValKind::Object { def, fields, .. }) if def == expected => {
            self.count_fields(part, def, fields)
          }
          (_, ConstValKind::Scalar(scalar)) => {
            let materialize = !self.checking_instantiations;
            match self.coerce_const_scalar(scalar, def, base, materialize) {
              Ok((scalar, ident)) => {
                self.put(
                  Some(out),
                  value.at,
                  Some(ty),
                  ident,
                  ConstValKind::Scalar(scalar),
                );
                self.hold(
                  slot,
                  HeldSlot {
                    ident: ident.map(MemberIdent::of),
                    given: true,
                    open: false,
                  },
                );
              }
              Err(mismatch) => self.unfit_read(mismatch, ty),
            }
            Ok(())
          }
          (_, kind) => {
            self.unfit_read(shape_mismatch(base, kind), ty);
            Ok(())
          }
        }
      }
      Some(Shape::Param(_) | Shape::Unresolved) | None => {
        self.silent_read();
        Ok(())
      }
    }
  }

  /// Whether `value`, a value of a union read against `ty`, a list type, stands for a list there as
  /// it is: it is of what the lists hold, or of a member of that. Else what it holds is read, which
  /// may be a list.
  fn stands_alone(&mut self, value: ConstVal, ty: TyId) -> Result<bool, Count> {
    let under = self.under_lists(ty);
    let Some(own) = value.ty.filter(|_: &TyId| under != ty) else {
      return Ok(false);
    };
    if self.same_type(own, under) {
      return Ok(true);
    }
    if !self.is_union(under) {
      return Ok(false);
    }
    let own = self.builder.intern_nullness(own, false);
    let union = self.builder.intern_nullness(under, false);
    let flat = self.flat(union).map_err(unbuilt_count)?;
    Ok(self.types.flat_place(flat, own).is_some())
  }

  /// Reads `part`, whose value is `value`, not of the type it is read against, a union: at the root
  /// of a frame its member is found, and anywhere else what the value's own reading there came to
  /// is taken, its frame opened first when it was not read yet.
  fn count_member(&mut self, part: PartCount, value: ConstVal) -> Result<(), Count> {
    let PartCount {
      val, ty, out, slot, ..
    } = part;
    if !self.is_root(part) {
      let read = ValueRead { val, ty };
      let Some(kept) = self.kept_read(read) else {
        self
          .counting
          .push(Counted::Part(PartCount { paid: true, ..part }));
        self.open(FrameKey::Value(read), true, None);
        return Ok(());
      };
      return self.take_read(part, kept);
    }
    let union = self.builder.intern_nullness(ty, false);
    if self
      .union_base(union, part.leans)
      .map_err(unbuilt_count)?
      .is_none()
    {
      self.silent_read();
      return Ok(());
    }
    let flat = self.flat(union).map_err(unbuilt_count)?;
    let own = value
      .ty
      .map(|own: TyId| self.builder.intern_nullness(own, false));
    let place = own.and_then(|own: TyId| self.types.flat_place(flat, own));
    let member = match place {
      Some(FlatPlace::Member(at)) => self.types.flat_members(flat).get(at as usize).copied(),
      Some(FlatPlace::Union(at)) => self.types.flat_unions(flat).get(at as usize).copied(),
      None => None,
    };
    if let Some(FlatMember { ty: member, way }) = member {
      if let Some(kept) = self.top_read() {
        kept.exact = true;
      }
      return self.of_member(part, value.at, member, way, Some(value));
    }
    if let ConstValKind::Variant { val, .. } = value.kind {
      // One of another union is what it holds, asked from the first.
      self.counting.push(Counted::Part(PartCount {
        val,
        paid: false,
        ..part
      }));
      return Ok(());
    }
    debug_assert!(
      slot.is_none() && self.const_value(out).is_some(),
      "the root of a reading is no element, and its value is reserved"
    );
    self.counting.push(Counted::Members(MembersCount {
      part,
      next: 0,
      fitting: Fitting::None,
    }));
    Ok(())
  }

  /// Makes `part`, a part of the value on top that is no root, what `kept`, its own reading against
  /// a union, came to: its value, its rows, its identity, and what does not fit, ties or is not
  /// known in it.
  fn take_read(&mut self, part: PartCount, kept: KeptRead) -> Result<(), Count> {
    let KeptRead {
      count,
      val,
      levels,
      unfit,
      tie,
      silent,
      ..
    } = kept;
    if let Count::Past | Count::PastExpr | Count::Unbuilt(_) = count {
      return Err(count);
    }
    let at = self
      .const_value(part.val)
      .map_or(Location::entire(0), |value: ConstVal| value.at);
    let value = val.and_then(|val: u32| self.const_value(val));
    self.share(Some(part.out), at, part.ty, value);
    self.hold(
      part.slot,
      HeldSlot {
        ident: value.and_then(|value: ConstVal| value.ident),
        given: true,
        open: false,
      },
    );
    if let Some((mismatch, ty)) = unfit {
      self.unfit_read(mismatch, ty);
    }
    if let Some(top) = self.top_read() {
      top.tie = top.tie.or(tie);
      top.silent |= silent;
      if part.at_root {
        top.levels = top.levels.saturating_add(levels);
      }
    }
    Ok(())
  }

  /// Makes `part`, the root of the frame on top, a value of the member `member`, nullable, of its
  /// union, whose last step is `way`: a value for each step down to it, at `at`, and `value` under
  /// them.
  fn of_member(
    &mut self,
    part: PartCount,
    at: Location,
    member: TyId,
    way: u32,
    value: Option<ConstVal>,
  ) -> Result<(), Count> {
    let steps = self.types.flat_steps(way);
    if let Some(kept) = self.top_read() {
      kept.levels = kept.levels.saturating_add(steps);
    }
    let inner = self.make_way(part.out, at, part.ty, Some(way))?;
    let held = self.builder.intern_nullness(member, true);
    self.share(Some(inner), at, held, value);
    Ok(())
  }

  /// Asks what the value of `members` came to at the next member of its union, whose frame it opens
  /// when it was not read there yet, and goes on; or, when each was asked, makes it a value of the
  /// one it fits.
  pub(super) fn count_members(&mut self, members: MembersCount) -> Result<(), Count> {
    let MembersCount {
      part,
      next,
      fitting,
    } = members;
    let PartCount { val, ty, .. } = part;
    let Some(value) = self.const_value(val) else {
      return Ok(());
    };
    let Some(FlatMember { ty: member, .. }) = self.member_at(ty, next).map_err(unbuilt_count)?
    else {
      return self.end_members(part, value, fitting);
    };
    if !self.charge(1) {
      return Err(Count::Past);
    }
    let read = ValueRead {
      val,
      ty: self.builder.intern_nullness(member, true),
    };
    let Some(KeptRead {
      count,
      unfit,
      lone,
      silent,
      ..
    }) = self.kept_read(read)
    else {
      self.counting.push(Counted::Members(members));
      self.open(FrameKey::Value(read), true, None);
      return Ok(());
    };
    if let Count::Past | Count::PastExpr | Count::Unbuilt(_) = count {
      return Err(count);
    }
    if silent {
      // Each member would take what is not known.
      self.silent_read();
      return Ok(());
    }
    let fitting = if unfit.is_none() && !lone {
      self.choices.also(fitting, next)
    } else {
      fitting
    };
    self.counting.push(Counted::Members(MembersCount {
      part,
      next: next.saturating_add(1),
      fitting,
    }));
    Ok(())
  }

  /// Makes `part`, whose value is `value`, a value of the one member that `fitting` holds, as it
  /// was read there; more than one is a tie, and none does not fit.
  fn end_members(
    &mut self,
    part: PartCount,
    value: ConstVal,
    fitting: Fitting,
  ) -> Result<(), Count> {
    let PartCount { val, ty, .. } = part;
    let first = match fitting {
      Fitting::None => {
        self.unfit_read(ConstMismatch::NoMember, ty);
        return Ok(());
      }
      Fitting::More { first, .. } => {
        if let Some(kept) = self.top_read() {
          kept.tie = kept.tie.or(Some(Tie {
            union: ty,
            first,
            exact: false,
          }));
        }
        return Ok(());
      }
      Fitting::One(first) => first,
    };
    let Some(place) = self.choices.tied_at(first) else {
      return Ok(());
    };
    let Some(FlatMember { ty: member, way }) = self.member_at(ty, place).map_err(unbuilt_count)?
    else {
      return Ok(());
    };
    let read = ValueRead {
      val,
      ty: self.builder.intern_nullness(member, true),
    };
    let kept = self.kept_read(read);
    if let Some(KeptRead { tie: Some(tie), .. }) = kept
      && let Some(top) = self.top_read()
    {
      top.tie = top.tie.or(Some(tie));
    }
    let made = kept
      .and_then(|kept: KeptRead| kept.val)
      .and_then(|val: u32| self.const_value(val));
    self.of_member(part, value.at, member, way, made)
  }

  /// Schedules the parts `items` of `part`, a list's, a set's or a map's as `held` says, those at
  /// even places against `even` and those at odd places against `odd`, paid all at once before one
  /// is looked at; and a set's elements, or a map's keys, to be searched for one held twice.
  fn count_parts(
    &mut self,
    part: PartCount,
    items: PoolRange,
    even: TyId,
    odd: TyId,
    held: Held,
  ) -> Result<(), Count> {
    let len = items.end.saturating_sub(items.start);
    if !self.charge(len) {
      return Err(Count::Past);
    }
    let first = self.value_count();
    for _ in 0..len {
      self.types.tick();
      self.reserve();
    }
    let range = PoolRange {
      start: first,
      end: first.saturating_add(len),
    };
    let kind = match held {
      Held::List => ConstValKind::List(range),
      Held::Set => ConstValKind::Set(range),
      Held::Map => ConstValKind::Map(range),
    };
    let close = self.open_value(Some(part.out), false);
    self.give_children(close, kind);
    let slots = dense(self.held.len());
    let searched = !matches!(held, Held::List);
    if searched {
      self.counting.push(Counted::Held(HeldCount {
        start: slots,
        held,
        key: None,
      }));
      self
        .held
        .resize(self.held.len() + len as usize, HeldSlot::default());
    }
    // The last is pushed first, so that the first is read first, and the first that does not fit is
    // the first in order.
    for place in (0..len).rev() {
      self.counting.push(Counted::Part(PartCount {
        val: items.start.saturating_add(place),
        ty: if place % 2 == 1 { odd } else { even },
        slot: searched.then_some(Slot::of(slots.saturating_add(place))),
        out: first.saturating_add(place),
        paid: true,
        leans: part.leans,
        at_root: false,
      }));
    }
    Ok(())
  }

  /// Schedules the fields `fields` of `part`, a value of the input object `def`, each against its
  /// type under the arguments the object is read at, unless one that is required there is left out:
  /// it is then one unresolved value. A field that is absent stays absent.
  fn count_fields(&mut self, part: PartCount, def: DefId, fields: PoolRange) -> Result<(), Count> {
    let env = Some(ObjEnv { ty: part.ty, def });
    let mut left = self.left_out_by(def, GivenRun::Value(fields));
    if let Some(field) = self.next_left_out(&mut left, env).map_err(unbuilt_count)? {
      self.unfit_read(ConstMismatch::MissingField { def, field }, part.ty);
      return Ok(());
    }
    if !self.charge(fields.end.saturating_sub(fields.start)) {
      return Err(Count::Past);
    }
    let close = self.open_value(Some(part.out), false);
    let start = self.field_count();
    let parts = self.counting.len();
    for place in fields.start..fields.end {
      self.types.tick();
      let Some(held) = self.const_field(place) else {
        break;
      };
      let ty = self.under(held.field, env).map_err(unbuilt_count)?.ty;
      let value = held.val.map(|val: u32| {
        let out = self.reserve();
        let at = self
          .const_value(val)
          .map_or(Location::entire(0), |value: ConstVal| value.at);
        self.put(Some(out), at, ty, None, ConstValKind::Unresolved);
        if let Some(ty) = ty {
          self.counting.push(Counted::Part(PartCount {
            val,
            ty,
            slot: None,
            out,
            paid: true,
            leans: false,
            at_root: false,
          }));
        }
        out
      });
      self.push_field(ConstField { val: value, ..held });
    }
    // The first is read first, for the first that does not fit.
    if let Some(parts) = self.counting.get_mut(parts..) {
      parts.reverse();
    }
    let fields = PoolRange {
      start,
      end: self.field_count(),
    };
    self.give_children(
      close,
      ConstValKind::Object {
        def,
        fields,
        converted: true,
      },
    );
    Ok(())
  }

  /// Canonical nullable type key for `ty` (strips only the outermost non-null marker).
  fn nullable_ty(&mut self, ty: TyId) -> NullableTy {
    match self.builder.ty_shape(ty) {
      Some(Shape::Named(def)) => NullableTy::Named(self.nullable(ty, def)),
      Some(Shape::List(elem)) => NullableTy::List(elem),
      _ => NullableTy::Other(ty),
    }
  }

  /// What `kind`, a scalar of a constant's value, is where `base`, of the definition
  /// `expected_def`, is expected, of another type than its own, with its identity; or why it does
  /// not fit. When `materialize` is `false`, in a check that comes after the walk, no row is made
  /// of it, and nothing is kept in the model.
  fn coerce_const_scalar(
    &mut self,
    kind: Scalar,
    expected_def: DefId,
    base: Base,
    materialize: bool,
  ) -> Result<(Scalar, Option<Ident>), ConstMismatch> {
    match (base, kind) {
      (Base::Bool, Scalar::Bool(flag)) => Ok((Scalar::Bool(flag), Some(Ident::Bool(flag)))),
      (Base::Char, Scalar::Char(ch)) => Ok((Scalar::Char(ch), Some(Ident::Char(ch)))),
      (Base::Char, Scalar::String(text)) if self.types.options().char_from_string() => {
        let mut chars = self.builder.kept_text(text).chars();
        match (chars.next(), chars.next()) {
          (Some(ch), None) => Ok((Scalar::Char(ch), Some(Ident::Char(ch)))),
          _ => Err(ConstMismatch::Kind),
        }
      }
      (Base::String | Base::Id, Scalar::String(text)) => {
        Ok((Scalar::String(text), Some(Ident::Text(text))))
      }
      (Base::Bytes, Scalar::Bytes(bytes)) => Ok((Scalar::Bytes(bytes), Some(Ident::Bytes(bytes)))),
      (Base::Bytes, Scalar::String(text)) => {
        if materialize {
          let bytes = self.cached_string_bytes(text);
          Ok((Scalar::Bytes(bytes), Some(Ident::Bytes(bytes))))
        } else {
          // A string's UTF-8 bytes are canonically identical to `Ident::Text(text)`, so planning
          // and generic judgment need not append anything to `model.magnitudes`.
          Ok((Scalar::String(text), Some(Ident::Text(text))))
        }
      }
      (
        Base::Int(range),
        Scalar::Int {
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
          Scalar::Int {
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
        Scalar::Int {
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
          Scalar::Int {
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
        Scalar::Int {
          row: int_row,
          negative,
          ..
        },
      ) => {
        // Integer constants at float types stay exact even under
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
              Scalar::Float {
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
        Scalar::Float {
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
            Scalar::Float {
              row,
              value,
              single: dst_single,
            },
            Some(Ident::Float(ident_bits)),
          ));
        }
        // `f64` constant at `f32`: exact by default, rounded under
        // `Options::rounded_float_constants`.
        let narrow = value as f32;
        if !narrow.is_finite() {
          return Err(ConstMismatch::Single);
        }
        if f64::from(narrow) == value {
          return Ok((
            Scalar::Float {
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
            Scalar::Float {
              row: rounded_row,
              value: rounded,
              single: true,
            },
            Some(Ident::Float(u64::from((narrow + 0.0).to_bits()))),
          ));
        }
        Err(ConstMismatch::InexactFloat { value })
      }
      (Base::Enum(expected), Scalar::Enum { def, member }) if def == expected => {
        Ok((Scalar::Enum { def, member }, Some(Ident::Member(member))))
      }
      // An extern collection kept as written holds a literal, as its own constant does; one of
      // another type is another literal.
      (Base::Set(_) | Base::Map(_), Scalar::Literal(_))
        if self.as_written.binary_search(&expected_def).is_ok() =>
      {
        Err(ConstMismatch::Kind)
      }
      (Base::Set(_), _) => Err(ConstMismatch::Collection(Some(Collection::Set))),
      (Base::Map(_), _) => Err(ConstMismatch::Collection(Some(Collection::Map))),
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

  // ---- The rows of a use ------------------------------------------------------------------------

  /// Makes the rows of a use of `constant`, which `making`'s node names: those of its value at the
  /// type expected there, as the count kept them. Where it is written, the rows but the one the
  /// name is are charged, all or none, as steps and as values, and what does not fit is reported
  /// once, labelled at the constant. A constant with no value is one unresolved row, and nothing
  /// more is said: its cycle, or its limit, is reported at it.
  pub(super) fn make_constant_use(&mut self, making: Making, constant: DefId) {
    let Making {
      node,
      ty,
      read,
      mode,
      ..
    } = making;
    let (Some(ty), Some(tree)) = (ty, self.raw_tree(read)) else {
      return;
    };
    let at = self.form_at(making, tree);
    let ready = self
      .constant_of(constant)
      .filter(|entry: &ConstEntry| matches!(entry.state, ConstState::Ready));
    let Some(ConstEntry { val, .. }) = ready else {
      self.unresolved_use(making, constant, at);
      return;
    };
    let read = ValueRead { val, ty };
    let mut kept = self.kept_read(read);
    if kept.is_none() {
      debug_assert!(
        mode.written(),
        "a copy makes what its count read: the constant's value was read at its type"
      );
      self.count(FrameKey::Value(read), true);
      kept = self.kept_read(read);
    }
    let Some(KeptRead {
      count,
      val,
      levels,
      unfit,
      tie,
      ..
    }) = kept
    else {
      self.unresolved_use(making, constant, at);
      return;
    };
    let rows = match count {
      Count::Rows(rows) if rows != u32::MAX => rows,
      // As many rows as cannot be told are more than any budget pays for.
      Count::Rows(_) | Count::Past | Count::PastExpr | Count::Poisoned | Count::Counting => {
        self.unresolved_use(making, constant, at);
        if mode.written() {
          self.report_const_copy_limit(at, Budget::Steps);
        }
        return;
      }
      Count::Unbuilt(limit) => {
        self.unresolved_use(making, constant, at);
        if mode.written() {
          let stop = Stop::Built(limit);
          let message = self.stopped(stop, "this constant's value takes");
          self.limit(at, stop, message);
        }
        return;
      }
    };
    if mode.written() {
      if let Err(budget) = self.charge_rows(rows.saturating_sub(1)) {
        self.unresolved_use(making, constant, at);
        self.report_const_copy_limit(at, budget);
        return;
      }
      if let Some((mismatch, ty)) = unfit {
        self.report_const_mismatch(at, node, tree.source, constant, Some(ty), mode, mismatch);
      } else if let Some(tie) = tie {
        self.report_tie(at, node, tree, tie);
      }
    }
    let Some(val) = val else {
      self.unresolved_use(making, constant, at);
      return;
    };
    if mode.written() {
      // Its levels of list, its ways down unions and its root are written rows, at the use; the rest
      // are copied.
      let copied = rows.saturating_sub(1).saturating_sub(levels);
      self.paid = self.paid.saturating_add(u64::from(copied));
    }
    self.stack.push(Task::Value(WriteValue {
      val,
      ty: Some(ty),
      node,
      at_use: Some(AtUse {
        constant,
        levels,
        mode,
        at,
        typed: self.form_type(making, false),
      }),
    }));
  }

  /// Makes the one unresolved row of a use of `constant`, at `at`, which `making`'s node names.
  fn unresolved_use(&mut self, making: Making, constant: DefId, at: Location) {
    let id = self.push(at, making.mode, making.node);
    if let Some(ty) = making.ty {
      self.builder.set_value_ty(id, ty);
    }
    if let Some(typed) = self.form_type(making, false) {
      self.builder.set_value_typed(id, typed);
    }
    self.name_use(id, making.node, constant);
  }

  /// Gives `id`, a row of a use of `constant`, the path `node` writes and the constant it names.
  fn name_use(&mut self, id: ValueId, node: u32, constant: DefId) {
    self.path(id, self.kind(node));
    self
      .builder
      .set_value_expr(id, Expr::Constant(ConstantUse::new(constant)));
  }

  /// Writes the row of `write`'s value, and schedules what it holds: at a use, the levels of list,
  /// the ways down unions and the constant's root, in the use's mode; the rest copied, located where the constant, or
  /// the default, writes it. It decides nothing: the count did.
  pub(super) fn write_value(&mut self, write: WriteValue) {
    let WriteValue {
      val,
      ty,
      node,
      at_use,
    } = write;
    let Some(value) = self.const_value(val) else {
      return;
    };
    let (at, mode) = at_use.map_or((value.at, Mode::Copied), |used: AtUse| (used.at, used.mode));
    let id = self.push(at, mode, node);
    if let Some(ty) = ty {
      self.builder.set_value_ty(id, ty);
    }
    if let Some(typed) = at_use.and_then(|used: AtUse| used.typed) {
      self.builder.set_value_typed(id, typed);
    }
    if let Some(last) = self.idents.last_mut() {
      last.ident = value.ident;
    }
    if let Some(AtUse {
      constant,
      levels: 0,
      ..
    }) = at_use
    {
      self.name_use(id, node, constant);
    }
    match value.kind {
      ConstValKind::Unresolved => {}
      ConstValKind::Null => self.builder.set_null(id),
      ConstValKind::Scalar(scalar) => self.give(id, scalar),
      ConstValKind::List(items) => {
        // Under a level is the next, or the root: at the use still, one level less.
        let under = at_use
          .filter(|used: &AtUse| used.levels > 0)
          .map(|used: AtUse| AtUse {
            levels: used.levels.saturating_sub(1),
            typed: None,
            ..used
          });
        let element = under.and(ty).and_then(|ty: TyId| self.element(ty));
        self.write_items(id, node, items, Held::List, under, element);
      }
      ConstValKind::Set(items) => self.write_items(id, node, items, Held::Set, None, None),
      ConstValKind::Map(items) => self.write_items(id, node, items, Held::Map, None, None),
      ConstValKind::Object {
        fields, converted, ..
      } => self.write_fields(id, node, fields, converted),
      ConstValKind::Variant { member, index, val } => {
        // As under a level of list, the next, or the root, is at the use still.
        let at_use = at_use
          .filter(|used: &AtUse| used.levels > 0)
          .map(|used: AtUse| AtUse {
            levels: used.levels.saturating_sub(1),
            typed: None,
            ..used
          });
        self.stack.push(Task::CloseVariant(CloseVariantTask {
          value: id,
          member,
          index: Some(index),
          from: self.items.len(),
        }));
        let ty = self.const_value(val).and_then(|held: ConstVal| held.ty);
        self.stack.push(Task::Value(WriteValue {
          val,
          ty,
          node,
          at_use,
        }));
      }
    }
  }

  /// Schedules the closing of `id`, a list, a set or a map as `held` says, and over it the writing
  /// of the values `items` it holds, the first first: one under a level of list at the use with the
  /// type `element`, as `under` says, and any other with its own.
  fn write_items(
    &mut self,
    id: ValueId,
    node: u32,
    items: PoolRange,
    held: Held,
    under: Option<AtUse>,
    element: Option<TyId>,
  ) {
    self.stack.push(Task::Close(CloseTask {
      value: id,
      from: self.items.len(),
      held,
      check: None,
    }));
    for val in (items.start..items.end).rev() {
      let own = self.const_value(val).and_then(|value: ConstVal| value.ty);
      self.stack.push(Task::Value(WriteValue {
        val,
        ty: if under.is_some() { element } else { own },
        node,
        at_use: under,
      }));
    }
  }

  /// Schedules the closing of `id`, an input object, and over it the writing of the fields `fields`
  /// it holds, the first first, each with its entry opened; one that is absent has none.
  fn write_fields(&mut self, id: ValueId, node: u32, fields: PoolRange, converted: bool) {
    self.stack.push(Task::CloseObject(CloseObjectTask {
      object: id,
      from: self.items.len(),
      entries: self.entries.len(),
      converted,
    }));
    let tasks = self.stack.len();
    for place in fields.start..fields.end {
      let Some(ConstField {
        field,
        name,
        val: Some(val),
      }) = self.const_field(place)
      else {
        continue;
      };
      self
        .entries
        .push(ObjectEntry::new(field, name, ValueId::new(0)));
      let ty = self.const_value(val).and_then(|value: ConstVal| value.ty);
      self.stack.push(Task::Value(WriteValue {
        val,
        ty,
        node,
        at_use: None,
      }));
    }
    if let Some(tasks) = self.stack.get_mut(tasks..) {
      tasks.reverse();
    }
  }

  /// Asserts that the rows made of the constant `def`'s value, `id` the first, are its value: by
  /// kind, type and fields. An operator's operands are rows, and are not compared.
  #[cfg(debug_assertions)]
  fn assert_made(&self, def: DefId, id: ValueId) {
    let Some(root) = self.constant_of(def).map(|entry: ConstEntry| entry.val) else {
      return;
    };
    let model: &Model = self.builder.so_far();
    let mut left: Vec<(u32, ValueId)> = vec![(root, id)];
    while let Some((val, id)) = left.pop() {
      let Some(value) = self.const_value(val) else {
        continue;
      };
      let row = model.value(id);
      debug_assert!(
        value.ty.is_none_or(|ty: TyId| row.ty() == ty),
        "a constant's value and its row are of one type"
      );
      let same = match (value.kind, row.kind()) {
        (ConstValKind::Unresolved, ValueKind::Unresolved)
        | (ConstValKind::Null, ValueKind::Null) => true,
        (ConstValKind::Scalar(scalar), kind) => same_scalar(scalar, kind),
        (ConstValKind::List(items), ValueKind::List(rows))
        | (ConstValKind::Set(items), ValueKind::Set(rows)) => {
          left.extend((items.start..items.end).zip(rows.iter().copied()));
          items.end.saturating_sub(items.start) as usize == rows.len()
        }
        (ConstValKind::Map(items), ValueKind::Map(rows)) => {
          let rows: Vec<ValueId> = rows
            .iter()
            .flat_map(|&(key, value): &(ValueId, ValueId)| [key, value])
            .collect();
          left.extend((items.start..items.end).zip(rows.iter().copied()));
          items.end.saturating_sub(items.start) as usize == rows.len()
        }
        (ConstValKind::Object { fields, .. }, ValueKind::Object(rows)) => {
          let held: Vec<(MemberId, u32)> = (fields.start..fields.end)
            .filter_map(|place: u32| {
              let held = self.const_field(place)?;
              Some((held.field, held.val?))
            })
            .collect();
          left.extend(
            held
              .iter()
              .zip(rows)
              .map(|(&(_, val), row): (&(MemberId, u32), &ObjectEntry)| (val, row.value())),
          );
          held.len() == rows.len()
            && held
              .iter()
              .zip(rows)
              .all(|(&(field, _), row): (&(MemberId, u32), &ObjectEntry)| field == row.field())
        }
        (ConstValKind::Variant { member, index, val }, ValueKind::Variant(row)) => {
          left.extend(row.value().map(|held: ValueId| (val, held)));
          row.member() == member && row.index() == Some(index) && row.value().is_some()
        }
        _ => false,
      };
      debug_assert!(same, "a constant's value and its row are one");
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

  /// Reports a mismatch when a constant's value does not fit the expected type at a use,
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
      ConstMismatch::NoMember => {
        let message = format!(
          "the value of `{literal}` is a value of no member of `{}`",
          self.expected_name(ty)
        );
        let help = ty.map(|ty: TyId| self.no_member_help(ty));
        (Coded::Site, message, help)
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
