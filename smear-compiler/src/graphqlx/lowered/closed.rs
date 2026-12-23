//! The closed types of one lowering, each kept once as a row, and the budget that making them
//! spends.
//!
//! A row is a definition or "list", and its arguments: each another row, and whether its `!` tells
//! two types apart. An argument for a parameter that [`Shows`] says does not show loses its `!`
//! when the row is made, so two types are one row exactly when GraphQL does not tell them apart.
//!
//! A row's arguments are made before it, so its number is above those of its parts: what is read
//! off the parts of a type is found for every row in one loop upwards.

use core::fmt;
use std::{collections::BTreeMap, vec, vec::Vec};

use crate::graphqlx::{
  id::{DefId, PoolRange, TyId, dense},
  model::{Model, NamedTy, TyKind, TypeParamRef},
  types::{Counter, TyCursor},
};

use super::shows::Shows;

/// How many definitions and lists a [`ClosedType`] writes before it is cut short.
const WRITTEN: u32 = 64;

/// A closed type, by its row.
#[derive(Debug, Clone, Copy, PartialEq, Eq, PartialOrd, Ord)]
pub(super) struct RowId(u32);

/// What a row is of.
#[derive(Debug, Clone, Copy, PartialEq, Eq, PartialOrd, Ord)]
pub(super) enum Head {
  /// A definition: a row has an argument for each of its type parameters.
  Def(DefId),
  /// A list, whose element is the one argument.
  List,
}

/// An argument of a row.
#[derive(Debug, Clone, Copy, PartialEq, Eq, PartialOrd, Ord)]
pub(super) struct Arg {
  /// Its type.
  pub(super) ty: RowId,
  /// Whether it has a `!` that tells two types apart.
  pub(super) non_null: bool,
}

/// A part of what the rows are found by: a row's head, and then each of its arguments.
#[derive(Clone, Copy, PartialEq, Eq, PartialOrd, Ord)]
enum Part {
  /// The head.
  Head(Head),
  /// An argument.
  Arg(Arg),
}

/// One row.
#[derive(Clone, Copy)]
struct Row {
  /// What it is of.
  head: Head,
  /// Its arguments, a run of `Rows::args`.
  args: PoolRange,
}

/// The rows of one lowering.
#[derive(Default)]
pub(super) struct Rows {
  /// The rows, each after those it is made of.
  rows: Vec<Row>,
  /// Every row's arguments, a run for each.
  args: Vec<Arg>,
  /// Each row, by its parts.
  by_parts: BTreeMap<Vec<Part>, RowId>,
}

impl Rows {
  /// What `row` is of.
  pub(super) fn head(&self, row: RowId) -> Head {
    self.row(row).head
  }

  /// The definition that `row` is of, when it is no list.
  pub(super) fn def(&self, row: RowId) -> Option<DefId> {
    match self.head(row) {
      Head::Def(def) => Some(def),
      Head::List => None,
    }
  }

  /// The arguments of `row`, in order; a list's element.
  pub(super) fn args(&self, row: RowId) -> &[Arg] {
    let PoolRange { start, end } = self.row(row).args;
    &self.args[start as usize..end as usize]
  }

  /// The record of `row`. A row is told only by the rows that made it, so it is one of them.
  fn row(&self, row: RowId) -> Row {
    self.rows[row.0 as usize]
  }

  /// The row whose parts are `parts`, its head first: made when there is none.
  fn intern(&mut self, head: Head, parts: &[Part]) -> RowId {
    if let Some(&row) = self.by_parts.get(parts) {
      return row;
    }
    let start = dense(self.args.len());
    self.args.extend(parts.iter().filter_map(|part: &Part| {
      if let Part::Arg(arg) = *part {
        Some(arg)
      } else {
        None
      }
    }));
    let row = RowId(dense(self.rows.len()));
    self.rows.push(Row {
      head,
      args: PoolRange {
        start,
        end: dense(self.args.len()),
      },
    });
    self.by_parts.insert(parts.to_vec(), row);
    row
  }
}

/// The budget was passed: what was being made is not made, and the walk stops.
#[derive(Debug, Clone, Copy)]
pub(super) struct Passed;

/// A type of the model as it stands at one place: its row, and its own `!`.
#[derive(Clone, Copy)]
struct Held {
  /// The row.
  row: RowId,
  /// Whether it is non-null there.
  non_null: bool,
}

/// What makes the rows of one lowering out of the model's types.
pub(super) struct Closer<'a> {
  /// The model.
  model: &'a Model,
  /// Which arguments' `!` tells two types apart.
  shows: Shows,
  /// The rows made.
  rows: Rows,
  /// What the lowering may still spend.
  budget: Counter,
  /// What each closed type is, for the whole lowering.
  closed: BTreeMap<TyId, Held>,
  /// What each open type is under the arguments of `under`.
  open: BTreeMap<TyId, Held>,
  /// The row whose arguments `open` was read with.
  under: Option<RowId>,
  /// While one type is made: the types it is made of that wait for their parts.
  frames: Vec<TyCursor>,
  /// While one row is made: its parts.
  parts: Vec<Part>,
}

impl<'a> Closer<'a> {
  /// One for the types of `model`, that of an analysis that is ok, which spends `max` at most.
  pub(super) fn new(model: &'a Model, max: u32) -> Self {
    Self {
      model,
      shows: Shows::of(model),
      rows: Rows::default(),
      budget: Counter::new(max),
      closed: BTreeMap::new(),
      open: BTreeMap::new(),
      under: None,
      frames: Vec::new(),
      parts: Vec::new(),
    }
  }

  /// The rows made so far.
  pub(super) const fn rows(&self) -> &Rows {
    &self.rows
  }

  /// The rows made, when no more are.
  pub(super) fn into_rows(self) -> Rows {
    self.rows
  }

  /// The most it may spend.
  pub(super) const fn max(&self) -> u32 {
    self.budget.max()
  }

  /// Spends `rows`.
  pub(super) fn charge(&mut self, rows: u32) -> Result<(), Passed> {
    if self.budget.charge(rows) {
      Ok(())
    } else {
      Err(Passed)
    }
  }

  /// The row of `def`, which has no type parameter.
  pub(super) fn plain(&mut self, def: DefId) -> Result<RowId, Passed> {
    self.begin(Head::Def(def));
    self.make(Head::Def(def))
  }

  /// The row of `ty`, with the arguments of `under` for the type parameters it names: `under` is a
  /// row of the definition they belong to.
  ///
  /// Each type is put together once, however often it stands in `ty`; a closed one once for the
  /// whole lowering, and an open one once for as long as `under` stays. It costs one of the budget
  /// for each, and one for each of its arguments, whether its row is new or not.
  pub(super) fn close(&mut self, ty: TyId, under: Option<RowId>) -> Result<RowId, Passed> {
    if self.under != under {
      self.open.clear();
      self.under = under;
    }
    if let Some(held) = self.find(ty) {
      return Ok(held.row);
    }
    let model: &'a Model = self.model;
    self.frames.clear();
    self.frames.push(TyCursor { ty, next: 0 });
    loop {
      let Some(frame) = self.frames.last_mut() else {
        // The last one done was `ty` itself.
        return Ok(self.known(ty).row);
      };
      let ty = frame.ty;
      let part = match model.ty(ty).kind() {
        TyKind::Named(NamedTy { args, .. }) => args.get(frame.next as usize).copied(),
        TyKind::List(element) => (frame.next == 0).then_some(element),
        TyKind::Param(_) | TyKind::Unresolved => None,
      };
      if let Some(part) = part {
        frame.next = frame.next.saturating_add(1);
        if self.find(part).is_none() {
          self.frames.push(TyCursor { ty: part, next: 0 });
        }
        continue;
      }
      self.frames.pop();
      let held = self.put_together(ty)?;
      if model.ty(ty).is_closed() {
        self.closed.insert(ty, held);
      } else {
        self.open.insert(ty, held);
      }
    }
  }

  /// What `ty` is, when it was put together already.
  fn find(&self, ty: TyId) -> Option<Held> {
    self.closed.get(&ty).or_else(|| self.open.get(&ty)).copied()
  }

  /// What `ty` is, which was put together before.
  fn known(&self, ty: TyId) -> Held {
    self
      .find(ty)
      .expect("a type's parts are put together before it")
  }

  /// What `ty` is, whose parts are known.
  ///
  /// # Panics
  ///
  /// On a type that did not resolve, and on a type parameter with no argument: an analysis that is
  /// ok has neither, and to pass over one would leave a type out in silence.
  fn put_together(&mut self, ty: TyId) -> Result<Held, Passed> {
    let model: &'a Model = self.model;
    let view = model.ty(ty);
    let row = match view.kind() {
      TyKind::Param(TypeParamRef { def, index }) => {
        let argument = self
          .under
          .filter(|under: &RowId| self.rows.def(*under) == Some(def))
          .and_then(|under: RowId| self.rows.args(under).get(index as usize).copied())
          .expect("a type parameter stands in its own definition, under an argument for it");
        return Ok(Held {
          row: argument.ty,
          non_null: argument.non_null || view.non_null(),
        });
      }
      TyKind::List(element) => {
        let Held { row, non_null } = self.known(element);
        self.begin(Head::List);
        self.parts.push(Part::Arg(Arg { ty: row, non_null }));
        self.make(Head::List)?
      }
      TyKind::Named(NamedTy { def, args }) => {
        self.begin(Head::Def(def));
        for (index, &argument) in (0..).zip(args) {
          let Held { row, non_null } = self.known(argument);
          self.parts.push(Part::Arg(Arg {
            ty: row,
            non_null: non_null && self.shows.shows(def, index),
          }));
        }
        self.make(Head::Def(def))?
      }
      TyKind::Unresolved => panic!("an analysis that is ok holds no unresolved type"),
    };
    Ok(Held {
      row,
      non_null: view.non_null(),
    })
  }

  /// Begins the parts of a row of `head`, to which its arguments are added.
  fn begin(&mut self, head: Head) {
    self.parts.clear();
    self.parts.push(Part::Head(head));
  }

  /// The row of `head` whose parts were added since it was begun, one paid for each.
  fn make(&mut self, head: Head) -> Result<RowId, Passed> {
    self.charge(dense(self.parts.len()))?;
    Ok(self.rows.intern(head, &self.parts))
  }
}

/// A type with no type parameter in it. A lowering makes types that the program writes nowhere, so
/// the model has no [`TyId`] for each. Two that GraphQL does not tell apart are one and equal, when
/// they are of one lowering.
///
/// It is written as GraphQLx writes it, `Page<User>`: a `!` where it tells two types apart, and a
/// very large one cut short.
#[derive(Clone, Copy)]
pub struct ClosedType<'l> {
  /// The model that holds its definitions.
  model: &'l Model,
  /// The lowering's rows.
  rows: &'l Rows,
  /// Its row.
  row: RowId,
}

impl<'l> ClosedType<'l> {
  /// The type of `row`, one of `rows`, over `model`.
  pub(super) const fn new(model: &'l Model, rows: &'l Rows, row: RowId) -> Self {
    Self { model, rows, row }
  }

  /// The definition; `None` for a list.
  #[inline]
  pub fn def(&self) -> Option<DefId> {
    self.rows.def(self.row)
  }

  /// Its arguments in order, or a list's element alone.
  #[inline]
  pub fn args(&self) -> impl ExactSizeIterator<Item = ClosedArg<'l>> + use<'l> {
    let Self { model, rows, row } = *self;
    rows.args(row).iter().map(move |arg: &Arg| ClosedArg {
      ty: Self::new(model, rows, arg.ty),
      non_null: arg.non_null,
    })
  }
}

impl PartialEq for ClosedType<'_> {
  fn eq(&self, other: &Self) -> bool {
    core::ptr::eq(self.rows, other.rows) && self.row == other.row
  }
}

impl Eq for ClosedType<'_> {}

/// What is still to write of a type.
#[derive(Clone, Copy)]
enum Piece {
  /// A type.
  Type(RowId),
  /// What stands around one.
  Text(&'static str),
}

impl fmt::Display for ClosedType<'_> {
  fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
    // A type is a graph whose written form may be exponentially larger, so what is written of it is
    // counted.
    let mut left = WRITTEN;
    let mut pieces: Vec<Piece> = vec![Piece::Type(self.row)];
    while let Some(piece) = pieces.pop() {
      let row = match piece {
        Piece::Text(text) => {
          f.write_str(text)?;
          continue;
        }
        Piece::Type(row) => row,
      };
      if left == 0 {
        return f.write_str("…");
      }
      left -= 1;
      let args = self.rows.args(row);
      match self.rows.head(row) {
        Head::List => {
          f.write_str("[")?;
          pieces.push(Piece::Text("]"));
        }
        Head::Def(def) => {
          f.write_str(self.model.def(def).name())?;
          if !args.is_empty() {
            f.write_str("<")?;
            pieces.push(Piece::Text(">"));
          }
        }
      }
      // The last first, since the last piece is written next.
      for (index, arg) in args.iter().enumerate().rev() {
        if arg.non_null {
          pieces.push(Piece::Text("!"));
        }
        pieces.push(Piece::Type(arg.ty));
        if index != 0 {
          pieces.push(Piece::Text(", "));
        }
      }
    }
    Ok(())
  }
}

impl fmt::Debug for ClosedType<'_> {
  fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
    f.debug_tuple("ClosedType")
      .field(&format_args!("{self}"))
      .finish()
  }
}

/// A type argument, or a list's element.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub struct ClosedArg<'l> {
  /// Its type.
  ty: ClosedType<'l>,
  /// Whether it has a `!` that tells two types apart.
  non_null: bool,
}

impl<'l> ClosedArg<'l> {
  /// Its type.
  #[inline]
  pub const fn ty(&self) -> ClosedType<'l> {
    self.ty
  }

  /// Whether it has a `!`, and that `!` tells two types apart: `Page<User!>` and `Page<User>` are
  /// one type when `Page` reads its parameter as `T!` alone, and then this is `false` for both.
  #[inline]
  pub const fn non_null(&self) -> bool {
    self.non_null
  }
}
