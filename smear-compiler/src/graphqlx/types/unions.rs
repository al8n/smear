//! What each union of a model is: whether it contains itself, which of its type parameters stand as
//! members of it, and which positions its members refuse. Each fact is found once, after
//! instantiation, by [`UnionFacts::of`], and kept on the model, where every phase and rule after it
//! reads it.
//!
//! # A member of any type
//!
//! A union's member is a type of any kind. A member that is a union is no member of its own: its
//! members are the outer union's, and so on down, the union's *flattened* members. A type parameter
//! that stands as a member is flattened where the union is given an argument for it: with
//! `union Relay<T> = T`, the flattened members of `Relay<Inner>` are `Inner`'s.
//!
//! So two questions are asked of a union's type parameter. It *stands* when what it is given is a
//! flattened member, which a list or a collection never passes on: `[T]` is one member, a list. It
//! is *held* when a value of the union holds one of what it is given, a flattened member or what
//! one holds under lists and collections. `union Json = [Json] | i32` holds itself and does not
//! stand in itself, so it is a union like another; `union Loop = Relay<Loop>` contains itself.
//!
//! # The four steps
//!
//! 1. The members: of each union, those its own package writes, in the definition or in an
//!    extension of its own, whose type resolved. What another package adds is the orphan rule's to
//!    refuse, and counts for nothing here.
//! 2. The slots: which type parameters stand, and which are held. A slot is reached through another
//!    union's slot, which may be found later, so each run is a worklist: an argument given to a
//!    slot not reached yet waits for it.
//! 3. The cycles: the components of one graph, whose nodes are the unions and the union types met
//!    where a member stands. A union leads to its members' types, and a type of a union to the
//!    union and to each argument whose slot stands. Over the same edges, breadth first by unions
//!    from the least union of each component, the member the cycle comes back by.
//! 4. The sides: which positions the flattened members refuse. What an object, an interface or an
//!    input object refuses spreads from it to every type and union that holds it.
//!
//! Each type is read once in each step, however many members share it, so the whole is linear in
//! the unions' members and the types they reach, with a logarithm for each lookup. Nothing
//! recurses, and nothing reads a name, which a model still being written does not answer.
//!
//! # Flattening
//!
//! What one union flattens to, [`Types::flat`] finds when it is asked, and keeps: the members, each
//! type once, the way to each, and each type two of the union's own members both give. A type's
//! members are read under its arguments, which derives types, so it costs steps, which the phase
//! that asks pays from its own budget.
//!
//! A value of a union is a value of one of those members, and may name one of a hundred thousand in
//! a few bytes. So what tells which is made with the flattening, and paid by its steps: where each
//! type stands ([`Types::flat_place`]), and which members are interfaces
//! ([`Types::flat_interfaces`]). Where an enum's value stands ([`Types::flat_enum`]) is made when
//! it is first asked. No reader goes through the members to find one.

use std::{
  collections::{BTreeMap, BTreeSet, btree_map::Entry},
  vec,
  vec::Vec,
};

use crate::{
  graphqlx::{
    DefId, DefKind, MemberId, Model, NamedTy, SourceMap, Sym, TyId, TyKind, TypeExprId,
    TypeParamRef,
    id::{PoolRange, dense},
    model::{ModelBuilder, Shape},
    positions::{Class, run},
  },
  kernel::scc,
};

use super::{Counter, Limit, Stop, Types};

/// What each union of a model is, found once: after instantiation, when every occurrence has its
/// type.
///
/// Each answer for a definition with no row, one that is no union or one of a model whose facts
/// were never found, is that of a union with no member: no cycle, nothing stands and nothing is
/// refused.
#[derive(Debug, Clone, Default, PartialEq)]
pub(crate) struct UnionFacts {
  /// The unions, in id order.
  rows: Vec<Row>,
  /// Every union's own members, a run for each row.
  members: Vec<OwnMember>,
  /// What each of `members` refuses, among what names no type parameter.
  sides: Vec<Sides>,
  /// Every union's type parameters, a run for each row.
  slots: Vec<Slot>,
}

/// One union's facts.
#[derive(Debug, Clone, Copy, PartialEq)]
struct Row {
  /// The union.
  def: DefId,
  /// Its own members, a run of `UnionFacts::members`.
  members: PoolRange,
  /// Its type parameters, a run of `UnionFacts::slots`.
  slots: PoolRange,
  /// The least union of the group through which it contains itself.
  cycle: Option<DefId>,
  /// How its group comes back to that union, when one of its own members closes the cycle.
  closes: Option<Closing>,
  /// What its flattened members refuse, whatever its arguments.
  refuses: Sides,
  /// What those of them that name no type parameter refuse.
  written: Sides,
}

/// What a union does with one of its type parameters.
#[derive(Debug, Clone, Copy, Default, PartialEq)]
struct Slot {
  /// Whether what it is given is a flattened member.
  stands: bool,
  /// Whether a value of the union holds one of what it is given.
  holds: bool,
}

/// A member of a union that the union's own package writes and whose type resolved.
#[derive(Debug, Clone, Copy, PartialEq)]
pub(crate) struct OwnMember {
  /// The member's occurrence.
  pub(crate) occurrence: TypeExprId,
  /// Its place among `Def::union_members()`.
  pub(crate) index: u32,
}

/// What some member of a union cannot stand in.
#[derive(Debug, Clone, Copy, Default, PartialEq, Eq)]
pub(crate) struct Sides {
  /// One fits no input position: an object or an interface, under lists and collections.
  pub(crate) no_input: bool,
  /// One fits no output position: an input object, under them.
  pub(crate) no_output: bool,
}

impl Sides {
  /// What a type of a definition of `kind`, which is no collection and no union, refuses.
  pub(crate) const fn of(kind: DefKind) -> Self {
    Self {
      no_input: matches!(kind, DefKind::Object | DefKind::Interface),
      no_output: matches!(kind, DefKind::InputObject),
    }
  }

  /// Whether `class` is one of what is refused.
  pub(crate) const fn refuses(self, class: Class) -> bool {
    match class {
      Class::Input => self.no_input,
      Class::Output => self.no_output,
    }
  }

  /// What either refuses.
  const fn with(self, other: Self) -> Self {
    Self {
      no_input: self.no_input || other.no_input,
      no_output: self.no_output || other.no_output,
    }
  }

  /// Whether nothing is refused.
  const fn is_none(self) -> bool {
    !self.no_input && !self.no_output
  }
}

/// How a group of unions comes back to its least one.
#[derive(Debug, Clone, Copy, PartialEq)]
pub(crate) struct Closing {
  /// The member the cycle comes back by.
  pub(crate) member: TypeExprId,
  /// The member it leaves the least union by; `None` when it is that same one.
  pub(crate) leaves: Option<TypeExprId>,
}

impl UnionFacts {
  /// Those of `model`, whose files `sources` holds. Nothing is read when it has no union.
  pub(crate) fn of(model: &Model, sources: &SourceMap) -> Self {
    Build::run(model, sources).facts
  }

  /// The members of `def` its own package writes, its extensions' among them, in order.
  pub(crate) fn members(&self, def: DefId) -> &[OwnMember] {
    self.row(def).map_or(&[], |row: &Row| self.members_of(row))
  }

  /// The least union of the group through which `def` contains itself; `None` when it does not.
  /// Such a union is refused, and never flattened.
  pub(crate) fn cycle(&self, def: DefId) -> Option<DefId> {
    self.row(def)?.cycle
  }

  /// The member of `def` that closes its group's cycle, when `def` owns it, and the member the
  /// cycle leaves the least union by.
  pub(crate) fn closes(&self, def: DefId) -> Option<Closing> {
    self.row(def)?.closes
  }

  /// Whether some union has a type parameter.
  pub(crate) const fn any_generic(&self) -> bool {
    !self.slots.is_empty()
  }

  /// Whether what the type parameter `index` of `def` is given is a flattened member of it.
  pub(crate) fn stands(&self, def: DefId, index: u32) -> bool {
    self.slot(def, index).is_some_and(|slot: Slot| slot.stands)
  }

  /// Whether a value of `def` holds one of what that parameter is given: a flattened member of it,
  /// or what one holds under lists and collections.
  pub(crate) fn holds(&self, def: DefId, index: u32) -> bool {
    self.slot(def, index).is_some_and(|slot: Slot| slot.holds)
  }

  /// What the flattened members of `def` refuse, whatever its arguments.
  pub(crate) fn refuses(&self, def: DefId) -> Sides {
    self
      .row(def)
      .map_or(Sides::default(), |row: &Row| row.refuses)
  }

  /// What the flattened members of `def` that name no type parameter refuse.
  #[allow(
    dead_code,
    reason = "read where a union's own default is judged, which none has a meaning for yet"
  )]
  pub(crate) fn written_sides(&self, def: DefId) -> Sides {
    self
      .row(def)
      .map_or(Sides::default(), |row: &Row| row.written)
  }

  /// What the member at this place of `def` refuses, among what names no type parameter.
  pub(crate) fn member_sides(&self, def: DefId, index: u32) -> Sides {
    let Some(row) = self.row(def) else {
      return Sides::default();
    };
    let Ok(at) = self
      .members_of(row)
      .binary_search_by_key(&index, |member: &OwnMember| member.index)
    else {
      return Sides::default();
    };
    self
      .sides
      .get((row.members.start as usize).saturating_add(at))
      .copied()
      .unwrap_or_default()
  }

  /// The place of `def`'s row, when it is a union.
  fn row_index(&self, def: DefId) -> Option<usize> {
    self
      .rows
      .binary_search_by_key(&def, |row: &Row| row.def)
      .ok()
  }

  /// `def`'s row, when it is a union.
  fn row(&self, def: DefId) -> Option<&Row> {
    self.rows.get(self.row_index(def)?)
  }

  /// The members of the union of `row`.
  fn members_of(&self, row: &Row) -> &[OwnMember] {
    self
      .members
      .get(row.members.start as usize..row.members.end as usize)
      .unwrap_or_default()
  }

  /// The place among the slots of the type parameter `index` of `def`, when `def` is a union that
  /// has it.
  fn slot_index(&self, def: DefId, index: u32) -> Option<usize> {
    let run = self.row(def)?.slots;
    let at = run.start.checked_add(index)?;
    (at < run.end).then_some(at as usize)
  }

  /// What `def` does with its type parameter `index`, when it is a union that has it.
  fn slot(&self, def: DefId, index: u32) -> Option<Slot> {
    self.slots.get(self.slot_index(def, index)?).copied()
  }
}

/// What a flattening was asked for.
#[derive(Clone, Copy, PartialEq, Eq, PartialOrd, Ord)]
pub(crate) enum Flattened {
  /// A union's definition, by its members as written.
  Def(DefId),
  /// A union type, open or closed, without its `!`.
  Ty(TyId),
}

/// The flattened members of a union, as runs of what [`Types`] keeps.
#[derive(Clone, Copy)]
pub(crate) struct Flat {
  /// Its members, of [`Flats::members`].
  members: PoolRange,
  /// The unions passed on the way to them, of [`Flats::unions`].
  unions: PoolRange,
  /// What two of its own members both give, of [`Flats::repeats`].
  repeats: PoolRange,
  /// Where each type of the two stands, by the type, of [`Flats::places`].
  places: PoolRange,
  /// The members that are interfaces, of [`Flats::interfaces`].
  interfaces: PoolRange,
  /// Whether it has a member, and none of them is a union.
  whole: bool,
}

/// Where a type stands in a flattened union.
#[derive(Clone, Copy)]
pub(crate) enum FlatPlace {
  /// Among its members, at this place.
  Member(u32),
  /// Among the unions passed on the way to them, at this place.
  Union(u32),
}

/// A type, and where it stands in a flattened union.
#[derive(Clone, Copy)]
struct Placed {
  /// The type, without its `!`.
  ty: TyId,
  /// Where it stands.
  place: FlatPlace,
}

/// An enum's value, by its name, among the members of a flattened union.
#[derive(Clone, Copy)]
struct Named {
  /// The value's name.
  name: Sym,
  /// The enum.
  of: DefId,
  /// The value.
  value: MemberId,
}

/// One of them, or a union passed on the way.
#[derive(Clone, Copy)]
pub(crate) struct FlatMember {
  /// Its type, without its `!`. A union only when it cannot be flattened: on a cycle, or empty.
  pub(crate) ty: TyId,
  /// The last step of the way to it.
  pub(crate) way: u32,
}

/// One step of a way: the member taken at one level.
#[derive(Clone, Copy)]
pub(crate) struct FlatStep {
  /// The step before it; `None` in the union asked about.
  pub(crate) before: Option<u32>,
  /// The member's type there, without its `!`.
  pub(crate) ty: TyId,
  /// Its place among that union's `Def::union_members()`.
  pub(crate) index: u32,
  /// How many steps the way to it is, itself the last.
  pub(crate) number: u32,
}

/// A type that two members of the union asked about both give.
#[derive(Clone, Copy)]
pub(crate) struct Repeat {
  /// The type.
  pub(crate) ty: TyId,
  /// The place, among the union's `Def::union_members()`, of the member that gives it first.
  pub(crate) first: u32,
  /// The place of the later one.
  pub(crate) later: u32,
}

/// The unions [`Types`] flattened, each once.
#[derive(Default)]
pub(crate) struct Flats {
  /// Each asked for, with what it flattened to, or the limit on building types that stopped it.
  kept: BTreeMap<Flattened, Result<Flat, Limit>>,
  /// The members of each, a run for each.
  members: Vec<FlatMember>,
  /// The unions each passed, a run for each.
  unions: Vec<FlatMember>,
  /// The repeats of each, a run for each.
  repeats: Vec<Repeat>,
  /// The steps of every way, each after the step before it.
  steps: Vec<FlatStep>,
  /// Where each type of each stands, a run for each in the types' order.
  places: Vec<Placed>,
  /// The members of each that are interfaces, a run for each.
  interfaces: Vec<FlatMember>,
  /// The values of the enums among the members of each asked for one, a run for each in the names'
  /// order, each name once.
  values: Vec<Named>,
  /// Each such run, by where the members it was made of start.
  named: BTreeMap<u32, PoolRange>,
}

/// How long each of [`Flats`]' pools is.
#[derive(Clone, Copy)]
struct Ends {
  members: usize,
  unions: usize,
  repeats: usize,
  steps: usize,
}

impl Flats {
  /// How long each pool is.
  const fn ends(&self) -> Ends {
    Ends {
      members: self.members.len(),
      unions: self.unions.len(),
      repeats: self.repeats.len(),
      steps: self.steps.len(),
    }
  }

  /// What was pushed since the pools were as long as `start`, with where each type of it stands:
  /// `builder` says which are interfaces, and which unions.
  fn since(&mut self, builder: &ModelBuilder, start: Ends) -> Flat {
    let run = |start: usize, end: usize| PoolRange {
      start: dense(start),
      end: dense(end),
    };
    let end = self.ends();
    let members = run(start.members, end.members);
    let unions = run(start.unions, end.unions);
    let kind = |member: &FlatMember| match builder.ty_shape(member.ty) {
      Some(Shape::Named(def)) => builder.def_kind(def),
      Some(_) | None => None,
    };
    let own = pooled(&self.members, members);
    let whole = !own.is_empty()
      && !own
        .iter()
        .any(|member: &FlatMember| kind(member) == Some(DefKind::Union));
    let interfaces = self.interfaces.len();
    self.interfaces.extend(
      own
        .iter()
        .filter(|&member: &&FlatMember| kind(member) == Some(DefKind::Interface)),
    );
    let places = self.places.len();
    self.places.extend(
      own
        .iter()
        .zip(0..)
        .map(|(member, at): (&FlatMember, u32)| Placed {
          ty: member.ty,
          place: FlatPlace::Member(at),
        }),
    );
    self
      .places
      .extend(pooled(&self.unions, unions).iter().zip(0..).map(
        |(union, at): (&FlatMember, u32)| Placed {
          ty: union.ty,
          place: FlatPlace::Union(at),
        },
      ));
    // Each type is met once, so no two are of one.
    if let Some(made) = self.places.get_mut(places..) {
      made.sort_unstable_by_key(|placed: &Placed| placed.ty);
    }
    Flat {
      members,
      unions,
      repeats: run(start.repeats, end.repeats),
      places: run(places, self.places.len()),
      interfaces: run(interfaces, self.interfaces.len()),
      whole,
    }
  }

  /// Takes back what was pushed since then.
  fn truncate(&mut self, start: Ends) {
    self.members.truncate(start.members);
    self.unions.truncate(start.unions);
    self.repeats.truncate(start.repeats);
    self.steps.truncate(start.steps);
  }
}

/// A union being flattened: which of its own members to look at next.
#[derive(Clone, Copy)]
struct Level {
  /// The union.
  def: DefId,
  /// Its type, whose arguments its members are read under; `None` for a definition, whose members
  /// are read as they are written.
  ty: Option<TyId>,
  /// The next of its own members.
  next: usize,
  /// The step that led to it; `None` for the union asked about.
  before: Option<u32>,
  /// The place of the member of the union asked about it lies under; its own members' are each
  /// theirs.
  under: Option<u32>,
}

impl Types {
  /// The flattened members of `of`: made once, a step of `steps` for each member looked at, and
  /// kept. A limit on building types that stopped it is kept too. A budget that could not pay is
  /// the asker's own, and is not kept: the next asker pays from its own.
  ///
  /// A union on a cycle, and one with no member, flatten to nothing, and repeat nothing.
  pub(crate) fn flat(
    &mut self,
    builder: &mut ModelBuilder,
    steps: &mut Counter,
    of: Flattened,
  ) -> Result<Flat, Stop> {
    if let Some(kept) = self.flats.kept.get(&of).copied() {
      return kept.map_err(Stop::Built);
    }
    let start = self.flats.ends();
    match self.flatten(builder, steps, of) {
      Ok(()) => {
        let flat = self.flats.since(builder, start);
        self.flats.kept.insert(of, Ok(flat));
        Ok(flat)
      }
      Err(stop) => {
        self.flats.truncate(start);
        if let Stop::Built(limit) = stop {
          self.flats.kept.insert(of, Err(limit));
        }
        Err(stop)
      }
    }
  }

  /// The members of `flat`, each type once, in the order the unions write them.
  pub(crate) fn flat_members(&self, flat: Flat) -> &[FlatMember] {
    pooled(&self.flats.members, flat.members)
  }

  /// The unions passed on the way to them, each type once, in the order they are met.
  pub(crate) fn flat_unions(&self, flat: Flat) -> &[FlatMember] {
    pooled(&self.flats.unions, flat.unions)
  }

  /// Each type two members of the union asked about give, at each later member that gives it, those
  /// of one later member together, in order.
  pub(crate) fn flat_repeats(&self, flat: Flat) -> &[Repeat] {
    pooled(&self.flats.repeats, flat.repeats)
  }

  /// Where `ty`, nullable, stands among the members of `flat` and the unions passed on the way.
  pub(crate) fn flat_place(&self, flat: Flat, ty: TyId) -> Option<FlatPlace> {
    let places = pooled(&self.flats.places, flat.places);
    let at = places
      .binary_search_by_key(&ty, |placed: &Placed| placed.ty)
      .ok()?;
    places.get(at).map(|placed: &Placed| placed.place)
  }

  /// The members of `flat` that are interfaces, in order.
  pub(crate) fn flat_interfaces(&self, flat: Flat) -> &[FlatMember] {
    pooled(&self.flats.interfaces, flat.interfaces)
  }

  /// Whether `flat` has a member, and none of them is a union: one stays among them only when it is
  /// on a cycle, or empty.
  pub(crate) const fn flat_whole(&self, flat: Flat) -> bool {
    flat.whole
  }

  /// The first enum among the members of `flat` that has a value named `name`, and that value: the
  /// values are entered the first time one is asked for, a step of `steps` for each, and kept. A
  /// budget that could not pay for them keeps nothing.
  pub(crate) fn flat_enum(
    &mut self,
    builder: &ModelBuilder,
    steps: &mut Counter,
    flat: Flat,
    name: Sym,
  ) -> Result<Option<(DefId, MemberId)>, Stop> {
    // One with no member shares where its members start with the next made, and has no enum.
    if flat.members.start == flat.members.end {
      return Ok(None);
    }
    let run = match self.flats.named.get(&flat.members.start) {
      Some(&run) => run,
      None => {
        let start = self.flats.values.len();
        for member in pooled(&self.flats.members, flat.members) {
          let Some(Shape::Named(of)) = builder.ty_shape(member.ty) else {
            continue;
          };
          if builder.def_kind(of) != Some(DefKind::Enum) {
            continue;
          }
          for value in builder.def_members(of) {
            if !steps.charge(1) {
              self.flats.values.truncate(start);
              return Err(Stop::Steps);
            }
            if let Some(name) = builder.member_name(value) {
              self.flats.values.push(Named { name, of, value });
            }
          }
        }
        let mut made = self.flats.values.split_off(start);
        // A stable sort: the first enum that has a name stays before the others that do.
        made.sort_by_key(|named: &Named| named.name);
        made.dedup_by_key(|named: &mut Named| named.name);
        self.flats.values.append(&mut made);
        let run = PoolRange {
          start: dense(start),
          end: dense(self.flats.values.len()),
        };
        self.flats.named.insert(flat.members.start, run);
        run
      }
    };
    let values = pooled(&self.flats.values, run);
    Ok(
      values
        .binary_search_by_key(&name, |named: &Named| named.name)
        .ok()
        .and_then(|at: usize| values.get(at))
        .map(|named: &Named| (named.of, named.value)),
    )
  }

  /// How many steps the way whose last is `way` has.
  pub(crate) fn flat_steps(&self, way: u32) -> u32 {
    self
      .flats
      .steps
      .get(way as usize)
      .map_or(0, |step: &FlatStep| step.number)
  }

  /// The steps to `way`, the outermost first.
  pub(crate) fn flat_way(&self, way: u32) -> Vec<FlatStep> {
    let mut steps: Vec<FlatStep> = Vec::new();
    let mut at = Some(way);
    while let Some(step) = at.and_then(|at: u32| self.flats.steps.get(at as usize)) {
      steps.push(*step);
      at = step.before;
    }
    steps.reverse();
    steps
  }

  /// Pushes what `of` flattens to: its own members in order, one that is a union replaced by its
  /// own, under its arguments, each union type once.
  ///
  /// Two members are one when their types are, the `!` of each included; one that differs from an
  /// earlier by its `!` alone is no second member, and repeats nothing: a non-null member is
  /// refused as it is. A type met again under one member of the union asked about is that member's
  /// own to repeat. What ends it is that no union it enters contains itself: each member it steps
  /// into is a union nearer the end of the way, or one an argument, a smaller type, writes.
  fn flatten(
    &mut self,
    builder: &mut ModelBuilder,
    steps: &mut Counter,
    of: Flattened,
  ) -> Result<(), Stop> {
    let (def, ty) = match of {
      Flattened::Def(def) => (def, None),
      Flattened::Ty(ty) => match builder.ty_shape(ty) {
        Some(Shape::Named(def)) => (def, Some(ty)),
        Some(_) | None => return Ok(()),
      },
    };
    if builder.so_far().unions().cycle(def).is_some() {
      return Ok(());
    }
    // The member each type was met under first, by the type as the member has it; and the types
    // met, without their `!`.
    let mut first: BTreeMap<TyId, u32> = BTreeMap::new();
    let mut met: BTreeSet<TyId> = BTreeSet::new();
    let mut levels: Vec<Level> = vec![Level {
      def,
      ty,
      next: 0,
      before: None,
      under: None,
    }];
    while let Some(level) = levels.last_mut() {
      let model = builder.so_far();
      let Some(&member) = model.unions().members(level.def).get(level.next) else {
        levels.pop();
        continue;
      };
      level.next = level.next.saturating_add(1);
      let level = *level;
      if !steps.charge(1) {
        return Err(Stop::Steps);
      }
      let written = model.type_expr(member.occurrence).ty();
      let made = match level.ty {
        Some(named) if !builder.ty_closed(written) => {
          // The built-in library declares no union, so nothing made here is its own.
          let rebuilt = self
            .derived
            .rebuild(builder, steps, false, written, named, level.def)?;
          let Some(rebuilt) = rebuilt else {
            continue;
          };
          rebuilt
        }
        Some(_) | None => written,
      };
      let under = level.under.unwrap_or(member.index);
      match first.entry(made) {
        Entry::Occupied(earlier) => {
          if *earlier.get() != under {
            self.flats.repeats.push(Repeat {
              ty: made,
              first: *earlier.get(),
              later: under,
            });
          }
          continue;
        }
        Entry::Vacant(slot) => {
          slot.insert(under);
        }
      }
      let ty = builder.intern_nullness(made, false);
      if !met.insert(ty) {
        continue;
      }
      let way = dense(self.flats.steps.len());
      let before = level.before.map_or(0, |step: u32| self.flat_steps(step));
      self.flats.steps.push(FlatStep {
        before: level.before,
        ty,
        index: member.index,
        number: before.saturating_add(1),
      });
      let flat = FlatMember { ty, way };
      let facts = builder.so_far().unions();
      match builder.ty_shape(ty) {
        Some(Shape::Named(def)) if facts.cycle(def).is_none() && !facts.members(def).is_empty() => {
          self.flats.unions.push(flat);
          levels.push(Level {
            def,
            ty: Some(ty),
            next: 0,
            before: Some(way),
            under: Some(under),
          });
        }
        Some(_) | None => self.flats.members.push(flat),
      }
    }
    Ok(())
  }
}

/// The run `run` of `pool`.
fn pooled<T>(pool: &[T], run: PoolRange) -> &[T] {
  pool
    .get(run.start as usize..run.end as usize)
    .unwrap_or_default()
}

/// How much work [`UnionFacts::of`] did, which its tests hold linear: counted in those alone.
#[derive(Default)]
struct Ticks {
  /// The steps taken.
  #[cfg(test)]
  taken: u64,
}

impl Ticks {
  /// One more step.
  fn tick(&mut self) {
    #[cfg(test)]
    {
      self.taken = self.taken.saturating_add(1);
    }
  }
}

/// An edge of one of the graphs, ordered by the node it leaves.
#[derive(Clone, Copy, PartialEq, Eq, PartialOrd, Ord)]
struct Edge {
  /// The node it leaves.
  from: u32,
  /// The node it enters.
  to: u32,
}

/// The edges of `edges`, sorted, that leave `node`.
fn out_of(edges: &[Edge], node: u32) -> &[Edge] {
  run(edges, node, |edge: &Edge| edge.from)
}

/// What a node is given of what is refused under it.
#[derive(Clone, Copy)]
struct Given {
  /// The node.
  node: u32,
  /// What it is given.
  sides: Sides,
}

/// The nodes of one graph: the unions first, by their rows, then each type, in the order it was
/// met. `tys` is the worklist of them too: a step that reads it in order meets each type once.
struct Nodes {
  /// How many unions there are.
  unions: u32,
  /// Each type's node.
  by_ty: BTreeMap<TyId, u32>,
  /// The types, by their nodes.
  tys: Vec<TyId>,
}

impl Nodes {
  /// The nodes of `unions` unions, and of no type yet.
  const fn of(unions: u32) -> Self {
    Self {
      unions,
      by_ty: BTreeMap::new(),
      tys: Vec::new(),
    }
  }

  /// The node of `ty`, made when it is met first.
  fn node(&mut self, ty: TyId) -> u32 {
    let next = self.count();
    match self.by_ty.entry(ty) {
      Entry::Occupied(met) => *met.get(),
      Entry::Vacant(slot) => {
        self.tys.push(ty);
        *slot.insert(next)
      }
    }
  }

  /// The type at `at` among those met, with its node.
  fn met(&self, at: usize) -> Option<(u32, TyId)> {
    let ty = *self.tys.get(at)?;
    Some((self.unions.saturating_add(dense(at)), ty))
  }

  /// How many nodes there are.
  fn count(&self) -> u32 {
    self.unions.saturating_add(dense(self.tys.len()))
  }
}

/// The facts of one model, being found.
struct Build<'a> {
  /// The model.
  model: &'a Model,
  /// What is found so far.
  facts: UnionFacts,
  /// The work done so far.
  ticks: Ticks,
}

impl<'a> Build<'a> {
  /// Finds the facts of `model`, whose files `sources` holds, step by step: each reads what those
  /// before it found.
  fn run(model: &'a Model, sources: &SourceMap) -> Self {
    let mut build = Self {
      model,
      facts: UnionFacts::default(),
      ticks: Ticks::default(),
    };
    build.members(sources);
    if build.facts.members.is_empty() {
      return build;
    }
    if build.facts.any_generic() {
      let stands = build.slots(false);
      let holds = build.slots(true);
      for (slot, (stands, holds)) in build
        .facts
        .slots
        .iter_mut()
        .zip(stands.into_iter().zip(holds))
      {
        *slot = Slot { stands, holds };
      }
    }
    build.cycles();
    build.sides();
    build
  }

  /// A row for each union, with its own members and its type parameters.
  fn members(&mut self, sources: &SourceMap) {
    let model: &'a Model = self.model;
    for def in model.defs() {
      let definition = model.def(def);
      if definition.kind() != DefKind::Union {
        continue;
      }
      let start = dense(self.facts.members.len());
      let first_slot = dense(self.facts.slots.len());
      if let Some(own) = sources.written_by(definition.location()) {
        for (index, &occurrence) in definition.union_members().iter().enumerate() {
          self.ticks.tick();
          let written = model.type_expr(occurrence);
          if sources.written_by(written.location()) == Some(own)
            && !matches!(model.ty(written.ty()).kind(), TyKind::Unresolved)
          {
            self.facts.members.push(OwnMember {
              occurrence,
              index: dense(index),
            });
          }
        }
      }
      // Their count alone: a parameter reads its name, which a model still being written does not
      // answer.
      let slots = self
        .facts
        .slots
        .len()
        .saturating_add(definition.type_params().len());
      self.facts.slots.resize(slots, Slot::default());
      self.facts.rows.push(Row {
        def,
        members: PoolRange {
          start,
          end: dense(self.facts.members.len()),
        },
        slots: PoolRange {
          start: first_slot,
          end: dense(slots),
        },
        cycle: None,
        closes: None,
        refuses: Sides::default(),
        written: Sides::default(),
      });
    }
  }

  /// The type of `member`.
  fn ty_of(&self, member: OwnMember) -> TyId {
    self.model.type_expr(member.occurrence).ty()
  }

  /// Whether `ty` is a type of a union.
  fn is_union(&self, ty: TyId) -> bool {
    matches!(
      self.model.ty(ty).kind(),
      TyKind::Named(NamedTy { def, .. }) if self.facts.row_index(def).is_some()
    )
  }

  /// For each slot, whether it stands, or, when `held`, whether it is held: whether a union's
  /// members lead to it, from an instantiation of a union to each argument whose slot is reached,
  /// and, when `held`, from a list to its element and from a collection to its arguments.
  fn slots(&mut self, held: bool) -> Vec<bool> {
    let model: &'a Model = self.model;
    let mut found: Vec<bool> = vec![false; self.facts.slots.len()];
    // The arguments given to each slot not reached yet.
    let mut waiting: Vec<Vec<TyId>> = vec![Vec::new(); self.facts.slots.len()];
    let mut read: BTreeSet<TyId> = BTreeSet::new();
    let mut stack: Vec<TyId> = self
      .facts
      .members
      .iter()
      .map(|member: &OwnMember| self.ty_of(*member))
      .collect();
    while let Some(ty) = stack.pop() {
      self.ticks.tick();
      let view = model.ty(ty);
      // A closed type leads to no parameter.
      if view.is_closed() || !read.insert(ty) {
        continue;
      }
      match view.kind() {
        TyKind::Param(TypeParamRef { def, index }) => {
          let Some(at) = self.facts.slot_index(def, index) else {
            continue;
          };
          if let (Some(reached), Some(given)) = (found.get_mut(at), waiting.get_mut(at)) {
            *reached = true;
            stack.append(given);
          }
        }
        TyKind::List(element) => {
          if held {
            stack.push(element);
          }
        }
        TyKind::Named(NamedTy { def, args }) => {
          if model.def(def).collection().is_some() {
            if held {
              stack.extend_from_slice(args);
            }
            continue;
          }
          for (index, &argument) in args.iter().enumerate() {
            self.ticks.tick();
            // A definition that is no union has no slot, and leads to none.
            let Some(at) = self.facts.slot_index(def, dense(index)) else {
              break;
            };
            if found.get(at).copied().unwrap_or(false) {
              stack.push(argument);
            } else if let Some(given) = waiting.get_mut(at) {
              given.push(argument);
            }
          }
        }
        TyKind::Unresolved => {}
      }
    }
    found
  }

  /// Which unions contain themselves, each group told by its least one, and the member that closes
  /// each group's cycle.
  fn cycles(&mut self) {
    let model: &'a Model = self.model;
    let unions = dense(self.facts.rows.len());
    let mut nodes = Nodes::of(unions);
    // Made by the node they leave, in order, so they are sorted as they are made.
    let mut edges: Vec<Edge> = Vec::new();
    for (row, at) in self.facts.rows.iter().zip(0..) {
      for &member in self.facts.members_of(row) {
        self.ticks.tick();
        let ty = self.ty_of(member);
        if self.is_union(ty) {
          edges.push(Edge {
            from: at,
            to: nodes.node(ty),
          });
        }
      }
    }
    if edges.is_empty() {
      return;
    }
    let mut at: usize = 0;
    while let Some((from, ty)) = nodes.met(at) {
      at = at.saturating_add(1);
      self.ticks.tick();
      let TyKind::Named(NamedTy { def, args }) = model.ty(ty).kind() else {
        continue;
      };
      let Some(row) = self.facts.row_index(def) else {
        continue;
      };
      edges.push(Edge {
        from,
        to: dense(row),
      });
      for (index, &argument) in args.iter().enumerate() {
        self.ticks.tick();
        if self.facts.stands(def, dense(index)) && self.is_union(argument) {
          edges.push(Edge {
            from,
            to: nodes.node(argument),
          });
        }
      }
    }
    let ticks = &mut self.ticks;
    let least = scc::components(
      nodes.count() as usize,
      |node: usize, successors: &mut Vec<u32>| {
        for edge in out_of(&edges, dense(node)) {
          ticks.tick();
          successors.push(edge.to);
        }
      },
    );
    let mut sizes: Vec<u32> = vec![0; least.len()];
    for &name in &least {
      if let Some(size) = sizes.get_mut(name as usize) {
        *size = size.saturating_add(1);
      }
    }
    // A union that contains itself shares its component with the type it does so through; and no
    // component is of types alone, so its least node is a union.
    let least_of = |at: usize| -> Option<u32> {
      let name = *least.get(at)?;
      (*sizes.get(name as usize)? > 1).then_some(name)
    };
    let mut closed: Vec<(usize, Closing)> = Vec::new();
    let mut read: Vec<bool> = vec![false; least.len()];
    let mut leaves: Vec<Option<TypeExprId>> = vec![None; self.facts.rows.len()];
    for root in 0..unions {
      if least_of(root as usize) == Some(root)
        && let Some(closing) = self.closing(root, &nodes, &edges, &least, &mut read, &mut leaves)
      {
        closed.push(closing);
      }
    }
    let names: Vec<Option<DefId>> = (0..self.facts.rows.len())
      .map(|at: usize| {
        self
          .facts
          .rows
          .get(least_of(at)? as usize)
          .map(|row: &Row| row.def)
      })
      .collect();
    for (row, name) in self.facts.rows.iter_mut().zip(names) {
      row.cycle = name;
    }
    for (at, closing) in closed {
      if let Some(row) = self.facts.rows.get_mut(at) {
        row.closes = Some(closing);
      }
    }
  }

  /// How the group of `root`, its least union, comes back to it, with the row of the union whose
  /// member that is: breadth first by unions, the members of each in order, over the edges `edges`
  /// between nodes of the component `least` names after `root`. The union nearest to `root` closes
  /// it, `root` itself before any other.
  ///
  /// `read` marks each node read, in this group or in one before it: a type two members share is
  /// read for the first alone, which queued every union it leads to. `leaves` keeps, for each union
  /// queued, the member of `root` the way to it begins with.
  fn closing(
    &mut self,
    root: u32,
    nodes: &Nodes,
    edges: &[Edge],
    least: &[u32],
    read: &mut [bool],
    leaves: &mut [Option<TypeExprId>],
  ) -> Option<(usize, Closing)> {
    let mut queue: Vec<u32> = vec![root];
    let mut next: usize = 0;
    let mut stack: Vec<u32> = Vec::new();
    while let Some(&current) = queue.get(next) {
      next = next.saturating_add(1);
      let row = self.facts.rows.get(current as usize)?;
      for &member in self.facts.members_of(row) {
        self.ticks.tick();
        let left = if current == root {
          Some(member.occurrence)
        } else {
          leaves.get(current as usize).copied().flatten()
        };
        if let Some(&node) = nodes.by_ty.get(&self.ty_of(member)) {
          stack.push(node);
        }
        while let Some(node) = stack.pop() {
          self.ticks.tick();
          if node == root {
            let closing = Closing {
              member: member.occurrence,
              leaves: if current == root { None } else { left },
            };
            return Some((current as usize, closing));
          }
          if least.get(node as usize) != Some(&root) {
            continue;
          }
          let Some(seen) = read.get_mut(node as usize) else {
            continue;
          };
          if core::mem::replace(seen, true) {
            continue;
          }
          if let Some(kept) = leaves.get_mut(node as usize) {
            // A union.
            *kept = left;
            queue.push(node);
          } else {
            let to = out_of(edges, node);
            stack.extend(to.iter().rev().map(|edge: &Edge| edge.to));
          }
        }
      }
    }
    None
  }

  /// What the flattened members of each union refuse, and what each of its own members does.
  ///
  /// Whatever its arguments, a union refuses what it holds: each object, interface and input object
  /// its members lead to, open or closed, through lists, collections, unions and the arguments a
  /// union holds. As written, it refuses what those of its flattened members that name no type
  /// parameter do: a closed type gives all it refuses; an open instantiation of a union gives what
  /// the union refuses as written, and what each argument that stands gives; and any other open
  /// type gives nothing, whatever closed type it holds, since what it is turns on an argument.
  ///
  /// A union that contains itself is never flattened, and gives nothing.
  fn sides(&mut self) {
    let model: &'a Model = self.model;
    let unions = dense(self.facts.rows.len());
    let mut nodes = Nodes::of(unions);
    let mut members: Vec<Edge> = Vec::with_capacity(self.facts.members.len());
    for (row, at) in self.facts.rows.iter().zip(0..) {
      for &member in self.facts.members_of(row) {
        self.ticks.tick();
        let node = nodes.node(self.ty_of(member));
        if row.cycle.is_none() {
          members.push(Edge { from: node, to: at });
        }
      }
    }
    let mut edges = members.clone();
    let mut seeds: Vec<Given> = Vec::new();
    let mut written = members;
    let mut at: usize = 0;
    while let Some((node, ty)) = nodes.met(at) {
      at = at.saturating_add(1);
      self.ticks.tick();
      match model.ty(ty).kind() {
        TyKind::List(element) => edges.push(Edge {
          from: nodes.node(element),
          to: node,
        }),
        TyKind::Named(NamedTy { def, args }) => {
          let definition = model.def(def);
          if definition.collection().is_some() {
            for &argument in args {
              self.ticks.tick();
              edges.push(Edge {
                from: nodes.node(argument),
                to: node,
              });
            }
            continue;
          }
          let Some(row) = self.facts.row_index(def) else {
            let sides = Sides::of(definition.kind());
            if !sides.is_none() {
              seeds.push(Given { node, sides });
            }
            continue;
          };
          if self.facts.cycle(def).is_some() {
            continue;
          }
          let open = !model.ty(ty).is_closed();
          let from_union = Edge {
            from: dense(row),
            to: node,
          };
          edges.push(from_union);
          if open {
            written.push(from_union);
          }
          for (index, &argument) in args.iter().enumerate() {
            self.ticks.tick();
            // What stands is held.
            if !self.facts.holds(def, dense(index)) {
              continue;
            }
            let from_argument = Edge {
              from: nodes.node(argument),
              to: node,
            };
            edges.push(from_argument);
            if open && self.facts.stands(def, dense(index)) {
              written.push(from_argument);
            }
          }
        }
        TyKind::Param(_) | TyKind::Unresolved => {}
      }
    }
    let count = nodes.count() as usize;
    let refuses = self.spread(edges, seeds, count);
    let mut closed: Vec<Given> = Vec::new();
    let mut at: usize = 0;
    while let Some((node, ty)) = nodes.met(at) {
      at = at.saturating_add(1);
      self.ticks.tick();
      let sides = refuses.get(node as usize).copied().unwrap_or_default();
      if !sides.is_none() && model.ty(ty).is_closed() {
        closed.push(Given { node, sides });
      }
    }
    let written = self.spread(written, closed, count);
    self.facts.sides = self
      .facts
      .members
      .iter()
      .map(|member: &OwnMember| {
        nodes
          .by_ty
          .get(&self.ty_of(*member))
          .and_then(|node: &u32| written.get(*node as usize))
          .copied()
          .unwrap_or_default()
      })
      .collect();
    for (row, (refuses, written)) in self
      .facts
      .rows
      .iter_mut()
      .zip(refuses.into_iter().zip(written))
    {
      row.refuses = refuses;
      row.written = written;
    }
  }

  /// What each of `nodes` nodes refuses once each of `seeds` spread along `edges`, from a part to
  /// what holds it: a node gains each side once.
  fn spread(&mut self, mut edges: Vec<Edge>, seeds: Vec<Given>, nodes: usize) -> Vec<Sides> {
    edges.sort_unstable();
    let mut found: Vec<Sides> = vec![Sides::default(); nodes];
    let mut queue = seeds;
    while let Some(Given { node, sides }) = queue.pop() {
      self.ticks.tick();
      let Some(kept) = found.get_mut(node as usize) else {
        continue;
      };
      let gained = kept.with(sides);
      if gained == *kept {
        continue;
      }
      *kept = gained;
      for edge in out_of(&edges, node) {
        self.ticks.tick();
        queue.push(Given {
          node: edge.to,
          sides: gained,
        });
      }
    }
    found
  }
}

#[cfg(test)]
mod tests;
