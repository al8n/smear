//! Which types have a default, and what an object literal that leaves fields out needs of them.
//!
//! An output field's default leans on types' defaults: an object literal in it may leave out a
//! field whose default is its own, or else its type's. This module says which types have one, in
//! one place: `has_default` answers for a type, for a definition's closed fields and for a written
//! default, and `needs` says what each of them needs. It is a least fixed point: a need is met when
//! everything it needs is, and one that leads back to itself is not. Every need is a conjunction,
//! so one that is not met settles each that waits for it.
//!
//! What a written default needs is read from what is written and not from whether it fits: a value
//! that does not fit is reported once, where it is written, and nothing that leans on it is refused
//! again. It is one fold over [`Class`], with no arm for the rest, so a form added to the language
//! says here what it needs.
//!
//! What a node of a union needs turns on the member chosen for it, which a frame of the count finds.
//! A question makes no choice itself, since the count asks it too: it goes on past each node that
//! waits for one, answers that it waits, and names them all, and whoever asked has them made and
//! asks again. An object literal's fields are met only once its member is known, so it is asked at
//! most once more for each level of literals under a union.
//!
//! A question is asked once every type an occurrence writes is known, and so no answer turns on the
//! order of a program: a written literal that leaves something out is queued by the walk and judged
//! when it ends, a value read at an instantiation is counted later still, and each type's own
//! answer is written last of all, after the check of what implements an interface has built its
//! types.
//!
//! A definition that grows derives instantiations without end. One that no occurrence writes is not
//! read: it has no default, and neither has a field of it whose type is read under its arguments.
//!
//! What a definition writes closed is answered once for the definition, whatever its
//! instantiations, and costs no step. A step is paid for each field an object literal leaves out,
//! each time the literal is read, whatever type it is read against: no byte of the source pays for
//! what it does not write. So is one for each field read under type arguments, and for each node of
//! a default read against another type than its own. A limit that stops an answer keeps none.

use std::{
  borrow::Cow,
  collections::{BTreeMap, BTreeSet},
  format,
  string::String,
  vec,
  vec::Vec,
};

use tokora::diagnostic::Location;

use crate::graphqlx::{
  code::DiagnosticKind,
  diagnostic::{Diagnostic, Excerpt, Message},
  id::{DefId, MemberId, PoolRange, Sym, TyId, TypeExprId, dense},
  model::{Collection, DefKind, ModelBuilder, Occurrence, Origin, Shape},
  raw::{RawNode, RawTree},
  types::{Stop, closure::DERIVES},
};

use super::{
  Coercion, Fields, Frame, FrameKey, ListLevels, MapTypes, ObjEnv, SetField,
  classify::{Ascribed, At, Class, Forbid, ObjectClass, Under, Variant},
  reading::Reading,
};

/// How many fields and nodes a search for the help of one report looks at.
const MAX_NEEDS: u32 = 1024;

/// How many links a chain in the help of a report names.
const MAX_LINKS: usize = 16;

/// What a default leans on.
#[derive(Clone, Copy, PartialEq, Eq, PartialOrd, Ord)]
enum Need {
  /// The default of this closed type, an instantiation of a generic definition, an interface or a
  /// union.
  Ty(TyId),
  /// The defaults of the fields of this definition that name no type parameter, by their types or
  /// in a head of their own defaults: one answer for every instantiation of it, and the whole
  /// answer for a definition of no type parameter.
  Closed(DefId),
  /// What the written default of this reading leaves to types' defaults.
  Written(Reading),
}

/// What is known of a need. One a limit stopped is not kept.
#[derive(Clone, Copy, PartialEq, Eq)]
enum Answer {
  /// It is being answered: a need of it that leads back here is not met.
  Open,
  /// What it needs turns on a union's member that is not chosen yet, and nothing it was seen to
  /// need is not met. It is kept for the question being asked alone, so that a need met twice in it
  /// is read once.
  Waits,
  /// Everything it needs has a default.
  Met,
  /// Something it needs has none.
  Unmet,
}

/// What a need is needed for: a link of a chain in the help of a report.
#[derive(Clone, Copy)]
enum Link {
  /// This field.
  Field(MemberId),
  /// This definition: its own default, or the default of its type, which a bare path names.
  Def(DefId),
}

/// A thing a need needs, with what it is needed for, when a chain names that.
#[derive(Clone, Copy)]
struct Needed {
  /// What is needed.
  need: Need,
  /// What it is needed for.
  link: Option<Link>,
}

/// Whether a need is met.
#[derive(Clone, Copy, PartialEq, Eq)]
enum Told {
  /// It is.
  Met,
  /// It is not.
  Unmet,
  /// Not known: it turns on the choices in `Choices::awaited`, which are to be made first.
  Wait,
}

/// What a value leaves to types' defaults.
#[derive(Clone, Copy)]
pub(super) enum Leaves {
  /// Nothing that has none.
  Nothing,
  /// This, which has none.
  Missing(Missing),
  /// Not known: it turns on the choices in `Choices::awaited`, which are to be made first.
  Wait,
}

/// What reading the needs of one says at once.
#[derive(Clone, Copy)]
enum Known {
  /// Nothing: it is met when each need given is.
  Nothing,
  /// It is not met: something it needs has no default, and is the last need given when it is a
  /// type. So it says too where no more may be looked at, which only a search's sink says.
  Unmet,
  /// Not all it needs is known: a node of it waits for the choice of a union's member. What was
  /// given stands all the same, and one that is not met answers for it.
  Wait,
}

/// What a type says of its default at once.
#[derive(Clone, Copy)]
enum Given {
  /// It has one.
  Met,
  /// It has none.
  Unmet,
  /// Its fields say.
  Ask(Need),
}

/// What a field left out needs.
#[derive(Clone, Copy)]
enum FieldNeed {
  /// Nothing: it has a default.
  Nothing,
  /// It has none: the type that has none, when the field has one.
  Unmet(Option<Need>),
  /// This.
  Need(Need),
}

/// A default that a value leans on and that there is none of: of the first field an object literal
/// leaves out that has none, or of a type that a bare path names.
#[derive(Clone, Copy)]
pub(super) struct Missing {
  /// The literal's definition, or the type's.
  def: DefId,
  /// The field: `None` for a type a path names.
  field: Option<MemberId>,
  /// What it needs, that is not met; `None` for a field with no type.
  need: Option<Need>,
}

impl Missing {
  /// The first link of a chain that leads on from it.
  fn link(self) -> Link {
    self.field.map_or(Link::Def(self.def), Link::Field)
  }
}

/// A [`Missing`] that a count met.
#[derive(Clone, Copy)]
struct CountedMissing {
  /// The object literal, or the path.
  node: u32,
  /// What it leans on.
  missing: Missing,
}

/// A written value that leans on a default, to be judged when the walk ends.
#[derive(Clone, Copy)]
pub(super) enum Leaning {
  /// An object literal that leaves something out.
  Object(LeaningObject),
  /// A path that names a type for its own default.
  Own(LeaningPath),
}

/// A path that names a type for its own default: [`Leaning::Own`]'s payload.
#[derive(Clone, Copy)]
pub(super) struct LeaningPath {
  /// The path.
  pub(super) node: u32,
  /// The type, non-null.
  pub(super) member: TyId,
}

/// An object literal that leaves something out: [`Leaning::Object`]'s payload.
#[derive(Clone, Copy)]
pub(super) struct LeaningObject {
  /// The literal.
  pub(super) node: u32,
  /// The definition it is made against.
  pub(super) def: DefId,
  /// Its type.
  pub(super) ty: TyId,
  /// The fields it sets.
  pub(super) fields: Fields,
}

/// The fields a literal leaves out, being passed.
#[derive(Clone, Copy)]
struct Omitted {
  /// The definition.
  def: DefId,
  /// The next of its members, and the end of them.
  members: PoolRange,
  /// What the literal sets from there on, a run of [`Coercion::set_fields`].
  set: PoolRange,
}

/// A node of a written default, and the type it is read against.
#[derive(Clone, Copy)]
struct Against {
  /// The node.
  node: u32,
  /// The type.
  ty: Option<TyId>,
  /// Whether its head was read already.
  headed: bool,
}

impl Against {
  /// `node` against `ty`, its head to be read.
  const fn of(node: u32, ty: Option<TyId>) -> Self {
    Self {
      node,
      ty,
      headed: false,
    }
  }
}

/// A need being answered.
#[derive(Clone, Copy)]
struct Answering {
  /// The need.
  need: Need,
  /// Whether it, or a need of it answered already, waits for a choice.
  waits: bool,
  /// Where its own needs start among those pending.
  base: usize,
}

/// Where [`Coercion::needs`] gives what it finds.
#[derive(Default)]
struct Sink {
  /// What was given.
  needs: Vec<Needed>,
  /// How much more may be looked at for it; `None` for as much as there is.
  left: Option<u32>,
}

impl Sink {
  /// Whether one field more, or one node, may be looked at: counted as it is looked at, whether or
  /// not it needs anything.
  fn look(&mut self) -> bool {
    let Some(left) = &mut self.left else {
      return true;
    };
    let Some(rest) = left.checked_sub(1) else {
      return false;
    };
    *left = rest;
    true
  }

  /// Takes `needed`.
  fn give(&mut self, needed: Needed) {
    self.needs.push(needed);
  }
}

/// A use whose type arguments give a default its type.
#[derive(Clone, Copy)]
struct UsedAt {
  /// Where what derives the instantiation is written, when the use derives it.
  derives: Option<Location>,
}

/// A need a search read, and how it came to it.
#[derive(Clone, Copy)]
struct Reached {
  /// The need.
  need: Need,
  /// What it is needed for.
  link: Option<Link>,
  /// Where what needs it is among those reached.
  from: Option<usize>,
}

/// What a search found.
struct Found {
  /// The need it looked for.
  need: Need,
  /// What is on the way to it, the default missing first.
  links: Vec<Link>,
}

/// What coercion keeps of defaults.
#[derive(Default)]
pub(super) struct Defaults {
  /// Each need asked for so far.
  answers: BTreeMap<Need, Answer>,
  /// The needs among them that wait for a choice, which the question being asked lets go when it
  /// ends.
  waiting: Vec<Need>,
  /// The needs being answered, each needed by the one before it.
  answering: Vec<Answering>,
  /// What they need that is still to be asked.
  pending: Sink,
  /// The fields of generic definitions that each instantiation asks about, one run for each
  /// definition read.
  open_fields: Vec<MemberId>,
  /// Each such run, by its definition.
  open: BTreeMap<DefId, PoolRange>,
  /// What each default that leans on types' defaults is written for, an output field or a
  /// definition, by its tree.
  owners: BTreeMap<u32, Link>,
  /// The written values that lean on a default, in the walk's order.
  leaning: Vec<Leaning>,
  /// The first value of each count that leans on a default there is none of.
  missing: BTreeMap<Reading, CountedMissing>,
}

/// Marks the need on top of `answering` as one that waits for a choice.
fn wait_on(answering: &mut [Answering]) {
  if let Some(top) = answering.last_mut() {
    top.waits = true;
  }
}

impl Coercion<'_, '_, '_> {
  // ---- Which types have a default ---------------------------------------------------------------

  /// Whether `need` is met, on an explicit stack: kept once it is known. A limit that stops it
  /// keeps nothing of what was open, so that no type has no default because a budget ended.
  ///
  /// It makes no choice of a union's member, since the count asks it. It goes on past a node that
  /// waits for one: one need that is not met answers the question whatever the others say, and else
  /// every choice it met is asked for at once. Whoever asks lets go of what waited, with
  /// [`settle_waits`](Self::settle_waits), once the whole question is asked.
  fn has_default(&mut self, need: Need) -> Result<Told, Stop> {
    match self.defaults.answers.get(&need) {
      Some(Answer::Met) => return Ok(Told::Met),
      Some(Answer::Unmet | Answer::Open) => return Ok(Told::Unmet),
      Some(Answer::Waits) => return Ok(Told::Wait),
      None => {}
    }
    let mut answering = core::mem::take(&mut self.defaults.answering);
    let mut pending = core::mem::take(&mut self.defaults.pending);
    answering.clear();
    pending.needs.clear();
    let answered = self.answer(need, &mut answering, &mut pending);
    // What is left open is settled by what ended it: not met, or not known. Nothing is left where
    // all was read.
    for &Answering { need, .. } in &answering {
      if answered.is_ok() {
        self.defaults.answers.insert(need, Answer::Unmet);
      } else {
        self.defaults.answers.remove(&need);
      }
    }
    self.defaults.answering = answering;
    self.defaults.pending = pending;
    answered
  }

  /// Lets go of the needs that wait for a choice, when the question that met them ends: what they
  /// need is known once the choice is made. The choices themselves are let go too, unless the
  /// answer `waits` for them: one that was answered without them is not asked for.
  fn settle_waits(&mut self, waits: bool) {
    if !waits {
      self.choices.awaited.clear();
    }
    for need in core::mem::take(&mut self.defaults.waiting) {
      if self.defaults.answers.get(&need) == Some(&Answer::Waits) {
        self.defaults.answers.remove(&need);
      }
    }
  }

  /// Answers `need` and each need it waits for, leaving in `answering` those still open when one is
  /// not met, or a limit stops it: every need is a conjunction, so what is not met settles each
  /// that waits for it.
  fn answer(
    &mut self,
    need: Need,
    answering: &mut Vec<Answering>,
    pending: &mut Sink,
  ) -> Result<Told, Stop> {
    let mut told = Told::Met;
    let mut next = Some(need);
    loop {
      self.types.tick();
      if let Some(need) = next.take() {
        self.defaults.answers.insert(need, Answer::Open);
        let base = pending.needs.len();
        answering.push(Answering {
          need,
          waits: false,
          base,
        });
        match self.needs(need, pending)? {
          Known::Unmet => return Ok(Told::Unmet),
          Known::Nothing => {}
          Known::Wait => wait_on(answering),
        }
      }
      let Some(&Answering { need, waits, base }) = answering.last() else {
        return Ok(told);
      };
      if pending.needs.len() <= base {
        answering.pop();
        if waits {
          self.defaults.answers.insert(need, Answer::Waits);
          self.defaults.waiting.push(need);
          wait_on(answering);
          told = Told::Wait;
        } else {
          self.defaults.answers.insert(need, Answer::Met);
        }
        continue;
      }
      let Some(Needed { need, .. }) = pending.needs.pop() else {
        continue;
      };
      match self.defaults.answers.get(&need) {
        Some(Answer::Met) => {}
        Some(Answer::Waits) => wait_on(answering),
        Some(Answer::Open | Answer::Unmet) => return Ok(Told::Unmet),
        None => next = Some(need),
      }
    }
  }

  /// Gives `sink` each thing `need` needs, with the field it is needed for, and says what is known
  /// at once.
  fn needs(&mut self, need: Need, sink: &mut Sink) -> Result<Known, Stop> {
    match need {
      Need::Ty(ty) => {
        let Some(Shape::Named(def)) = self.builder.ty_shape(ty) else {
          return Ok(Known::Unmet);
        };
        if matches!(
          self.builder.def_kind(def),
          Some(DefKind::Interface | DefKind::Union)
        ) {
          return self.declared_needs(def, ty, sink);
        }
        sink.give(Needed {
          need: Need::Closed(def),
          link: None,
        });
        let PoolRange { start, end } = self.open_fields(def);
        for at in start..end {
          self.types.tick();
          let Some(&field) = self.defaults.open_fields.get(at as usize) else {
            break;
          };
          if !sink.look() {
            return Ok(Known::Unmet);
          }
          if !self.charge(1) {
            return Err(Stop::Steps);
          }
          if let Known::Unmet = self.give_field(def, Some(ty), field, sink)? {
            return Ok(Known::Unmet);
          }
        }
        Ok(Known::Nothing)
      }
      Need::Closed(def) => {
        for field in self.builder.def_members(def) {
          self.types.tick();
          if !sink.look() {
            return Ok(Known::Unmet);
          }
          // One that names a type parameter is each instantiation's to ask.
          if self.names_param(field) {
            continue;
          }
          if let Known::Unmet = self.give_field(def, None, field, sink)? {
            return Ok(Known::Unmet);
          }
        }
        Ok(Known::Nothing)
      }
      Need::Written(key) => self.written_needs(key, sink),
    }
  }

  /// Gives `sink` what `ty`, a non-null type of `def`, an interface or a union, needs: what the
  /// default it declares does, read under the type's arguments, a step for a generic one.
  fn declared_needs(&mut self, def: DefId, ty: TyId, sink: &mut Sink) -> Result<Known, Stop> {
    let Some(&tree) = self.raw.def_defaults.get(&def) else {
      return Ok(Known::Unmet);
    };
    if !sink.look() {
      return Ok(Known::Unmet);
    }
    if self.builder.type_param_count(def) > 0 && !self.charge(1) {
      return Err(Stop::Steps);
    }
    let reading = self.reading(tree, Some(ty), Some(ty));
    sink.give(Needed {
      need: Need::Written(reading),
      link: Some(Link::Def(def)),
    });
    Ok(Known::Nothing)
  }

  /// Gives `sink` what `field` of `def` needs, its type read under `of`'s arguments.
  fn give_field(
    &mut self,
    def: DefId,
    of: Option<TyId>,
    field: MemberId,
    sink: &mut Sink,
  ) -> Result<Known, Stop> {
    let (need, known) = match self.field_need(def, of, field)? {
      FieldNeed::Nothing => return Ok(Known::Nothing),
      FieldNeed::Unmet(need) => (need, Known::Unmet),
      FieldNeed::Need(need) => (Some(need), Known::Nothing),
    };
    if let Some(need) = need {
      sink.give(Needed {
        need,
        link: Some(Link::Field(field)),
      });
    }
    Ok(known)
  }

  /// What `field` of `def` needs where nothing sets it, its type read under the arguments of `of`,
  /// an instantiation of `def`, when it names a type parameter: its own default, or else its type's.
  /// An input field's own default needs nothing, since GraphQL's rule fills it. Nor does a field with
  /// no type, or whose type did not resolve: what is wrong with it was said at its type, and nothing
  /// that leans on it is refused again.
  fn field_need(
    &mut self,
    def: DefId,
    of: Option<TyId>,
    field: MemberId,
  ) -> Result<FieldNeed, Stop> {
    let default = self.raw.defaults.get(&field).copied();
    if default.is_some() && self.builder.def_kind(def) == Some(DefKind::InputObject) {
      return Ok(FieldNeed::Nothing);
    }
    let Some(mut ty) = self.member_type(field) else {
      return Ok(FieldNeed::Nothing);
    };
    if matches!(self.builder.ty_shape(ty), Some(Shape::Unresolved) | None) {
      return Ok(FieldNeed::Nothing);
    }
    // What is read under the arguments of an instantiation that is not read has no default: a type
    // that names a type parameter, or a default a head of which does.
    if self.names_param(field)
      && let Some(of) = of
      && self.derived_growing(of, def)
    {
      return Ok(FieldNeed::Unmet(Some(Need::Ty(of))));
    }
    if !self.builder.ty_closed(ty) {
      let Some(of) = of else {
        return Ok(FieldNeed::Unmet(None));
      };
      let Some(under) = self.under(field, Some(ObjEnv { ty: of, def }))?.ty else {
        return Ok(FieldNeed::Unmet(None));
      };
      ty = under;
    }
    if let Some(tree) = default {
      let reading = self.reading(tree, Some(ty), of);
      return Ok(FieldNeed::Need(Need::Written(reading)));
    }
    Ok(match self.given(ty) {
      Given::Met => FieldNeed::Nothing,
      Given::Unmet => FieldNeed::Unmet(Some(Need::Ty(ty))),
      Given::Ask(need) => FieldNeed::Need(need),
    })
  }

  /// What `ty` says of its default at once: `null` for a nullable type, an empty one for a
  /// collection, and what the fields say for an object type and an input object. An enum and a
  /// custom scalar have one when they declare it, and an interface and a union when what they
  /// declare has what it needs. A union that contains itself has none, and is refused as it is.
  fn given(&self, ty: TyId) -> Given {
    let builder: &ModelBuilder = &*self.builder;
    if !builder.ty_closed(ty) {
      return Given::Unmet;
    }
    let def = match builder.ty_shape(ty) {
      Some(Shape::Named(def)) => def,
      Some(Shape::List(_)) => return Given::Met,
      Some(Shape::Param(_) | Shape::Unresolved) | None => return Given::Unmet,
    };
    let kind = match builder.def_kind(def) {
      // No value is of one.
      Some(DefKind::Directive | DefKind::Constant | DefKind::Alias) | None => return Given::Unmet,
      Some(kind) => kind,
    };
    if !builder.ty_non_null(ty) {
      return Given::Met;
    }
    let met = |met: bool| if met { Given::Met } else { Given::Unmet };
    match kind {
      DefKind::Object | DefKind::InputObject => {
        if self.one_of.binary_search(&def).is_ok() || self.derived_growing(ty, def) {
          Given::Unmet
        } else if builder.type_param_count(def) == 0 {
          Given::Ask(Need::Closed(def))
        } else {
          Given::Ask(Need::Ty(ty))
        }
      }
      DefKind::Scalar => {
        if let Some(collection) = builder.def_collection(def) {
          let takes = matches!(
            (collection, builder.ty_args(ty)),
            (Collection::Set, &[_]) | (Collection::Map, &[_, _])
          );
          return met(takes && self.both.binary_search(&def).is_err());
        }
        let builtins = self.builtins;
        met(
          self.primitive(def).is_some()
            || Some(def) == builtins.string
            || Some(def) == builtins.bytes
            // A built-in's is the language's, whatever a definition that replaces it writes.
            || (self.raw.def_defaults.contains_key(&def)
              && builder.def_origin(def) != Some(Origin::BuiltIn)),
        )
      }
      DefKind::Enum => met(self.raw.def_defaults.contains_key(&def)),
      DefKind::Interface | DefKind::Union => {
        if self.raw.def_defaults.contains_key(&def)
          && !self.derived_growing(ty, def)
          && builder.so_far().unions().cycle(def).is_none()
        {
          Given::Ask(Need::Ty(ty))
        } else {
          Given::Unmet
        }
      }
      DefKind::Directive | DefKind::Constant | DefKind::Alias => Given::Unmet,
    }
  }

  /// Whether `ty`, a type of `def`, is an instantiation of a definition that grows that no
  /// occurrence a supplied package writes has: one that is not read, since what it derives has no
  /// end.
  fn derived_growing(&self, ty: TyId, def: DefId) -> bool {
    let builder: &ModelBuilder = &*self.builder;
    if !builder.def_grows(def) || builder.type_param_count(def) == 0 {
      return false;
    }
    debug_assert!(
      self.written_whole,
      "every type that is written is known before a definition that grows is asked about"
    );
    let nullable = if builder.ty_non_null(ty) {
      self
        .nullables
        .get(&ty)
        .copied()
        .or_else(|| builder.find_named(def, builder.ty_args(ty), false))
        .unwrap_or(ty)
    } else {
      ty
    };
    !self.written.contains(&nullable)
  }

  /// Whether `field` is another at each instantiation of its definition: the type it is written
  /// with names a type parameter, or a head of its own default does, or a path that may name a
  /// type.
  fn names_param(&self, field: MemberId) -> bool {
    self
      .member_type(field)
      .is_some_and(|ty: TyId| !self.builder.ty_closed(ty))
      || self
        .raw
        .defaults
        .get(&field)
        .is_some_and(|&tree: &u32| self.names_parameter_in(tree))
  }

  /// The fields of `def` that each of its instantiations asks about, a run of
  /// [`Defaults::open_fields`], found once: those that name a type parameter, but an input field
  /// with a default of its own, which needs nothing under any type arguments and costs a type no
  /// step.
  fn open_fields(&mut self, def: DefId) -> PoolRange {
    if let Some(&run) = self.defaults.open.get(&def) {
      return run;
    }
    let input = self.builder.def_kind(def) == Some(DefKind::InputObject);
    let start = dense(self.defaults.open_fields.len());
    for field in self.builder.def_members(def) {
      self.types.tick();
      let own = input && self.raw.defaults.contains_key(&field);
      if !own && self.names_param(field) {
        self.defaults.open_fields.push(field);
      }
    }
    let run = PoolRange {
      start,
      end: dense(self.defaults.open_fields.len()),
    };
    self.defaults.open.insert(def, run);
    run
  }

  // ---- What a written default leaves to types' defaults -----------------------------------------

  /// Gives `sink` what the default `key` reads needs: each field an object literal of it leaves
  /// out, at any depth. What a leaf, a constant or a node that does not fit is needs nothing. A
  /// node whose member of a union is not chosen yet is passed: the choice is awaited, and what the
  /// rest needs is given all the same.
  fn written_needs(&mut self, key: Reading, sink: &mut Sink) -> Result<Known, Stop> {
    let read = key.read();
    let Some(tree) = self.raw_tree(read) else {
      return Ok(Known::Nothing);
    };
    // Read as it is written, its own bytes paid.
    let paid = self.owned_reading(key.tree()) != Some(key);
    let mut known = Known::Nothing;
    let mut stack: Vec<Against> = vec![Against::of(tree.root, key.ty())];
    while let Some(Against { node, ty, headed }) = stack.pop() {
      self.types.tick();
      if !sink.look() {
        return Ok(Known::Unmet);
      }
      if paid && !self.charge(1) {
        return Err(Stop::Steps);
      }
      match self.classify(At {
        node,
        read,
        ty,
        forbid: Forbid::Nothing,
        headed,
        trial: false,
        opens: false,
      }) {
        Class::Waits(choice) => {
          self.choices.awaited.insert(choice);
          known = Known::Wait;
        }
        Class::Object(object) => {
          if let Known::Unmet = self.object_needs(node, object, ty, key, sink, &mut stack)? {
            return Ok(Known::Unmet);
          }
        }
        Class::Variant(Variant { member, under, .. }) => {
          let held = self.builder.intern_nullness(member, true);
          match under {
            Under::Own => {
              let def = match self.builder.ty_shape(member) {
                Some(Shape::Named(def)) => def,
                _ => return Ok(Known::Unmet),
              };
              let (need, known) = match self.given(held) {
                Given::Met => continue,
                Given::Unmet => (Need::Ty(held), Known::Unmet),
                Given::Ask(need) => (need, Known::Nothing),
              };
              sink.give(Needed {
                need,
                link: Some(Link::Def(def)),
              });
              if let Known::Unmet = known {
                return Ok(Known::Unmet);
              }
            }
            Under::Value(inner) => stack.push(Against::of(inner, Some(held))),
            Under::Same => stack.push(Against {
              node,
              ty: Some(held),
              headed: true,
            }),
            Under::Fields(object) => {
              if let Known::Unmet =
                self.object_needs(node, object, Some(held), key, sink, &mut stack)?
              {
                return Ok(Known::Unmet);
              }
            }
          }
        }
        Class::Ascribed(Ascribed { inner, .. }) => stack.push(Against::of(inner, ty)),
        Class::Stopped(stop) => return Err(stop),
        Class::List(element) | Class::Set(element) => {
          let types = MapTypes {
            key: element,
            value: element,
          };
          self.push_items(node, types, &mut stack);
        }
        Class::Map(types) => self.push_items(node, types, &mut stack),
        Class::Lone(element) => {
          let ListLevels { element: under, .. } = self.list_levels(element);
          if !self.is_list(under) {
            stack.push(Against::of(node, Some(under)));
          }
        }
        Class::Leaf(_)
        | Class::Expr(_)
        | Class::Constant(_)
        | Class::Null
        | Class::NotNull
        | Class::NoValue
        | Class::Ambiguous(_)
        | Class::Refused
        | Class::Unfit(_) => {}
      }
    }
    Ok(known)
  }

  /// Gives `sink` what the object literal `node` of the default `key`, made against `object` and of
  /// the type `ty`, needs: each field it leaves out; and pushes each it writes on `stack`.
  fn object_needs(
    &mut self,
    node: u32,
    object: ObjectClass,
    ty: Option<TyId>,
    key: Reading,
    sink: &mut Sink,
    stack: &mut Vec<Against>,
  ) -> Result<Known, Stop> {
    let ObjectClass { def, first } = object;
    let fields = if self.owned_reading(key.tree()) == Some(key) {
      self.fields_unpaid(node, def, first)
    } else {
      self.fields_of(node, def, first)
    }
    .ok_or(Stop::Steps)?;
    // A OneOf input object's field left out is absent.
    if self.one_of.binary_search(&def).is_err() {
      let mut omitted = self.omitted(def, fields);
      while let Some(field) = self.next_omitted(&mut omitted)? {
        if !sink.look() {
          return Ok(Known::Unmet);
        }
        if let Known::Unmet = self.give_field(def, ty, field, sink)? {
          return Ok(Known::Unmet);
        }
      }
    }
    let env = ty.map(|ty: TyId| ObjEnv { ty, def });
    for at in fields.start..fields.start.saturating_add(fields.len) {
      self.types.tick();
      let Some(set) = self.set_fields.get(at as usize).copied() else {
        break;
      };
      stack.push(Against::of(set.node, self.under(set.field, env)?.ty));
    }
    Ok(Known::Nothing)
  }

  /// Pushes each node the list, the set or the map `node` holds, those at even places against
  /// `types.key` and those at odd places against `types.value`: for a list or a set, both are the
  /// element's.
  fn push_items(&mut self, node: u32, types: MapTypes, stack: &mut Vec<Against>) {
    let after = self
      .raw
      .nodes
      .get(node as usize)
      .map_or(node, |raw: &RawNode| raw.after);
    let mut child = node.saturating_add(1);
    let mut odd = false;
    while child < after {
      self.types.tick();
      stack.push(Against::of(
        child,
        Some(if odd { types.value } else { types.key }),
      ));
      odd = !odd;
      let next = self
        .raw
        .nodes
        .get(child as usize)
        .map_or(after, |held: &RawNode| held.after);
      if next <= child {
        break;
      }
      child = next;
    }
  }

  /// The default of an output field, or of a definition, whose tree is `tree`, as it is read where
  /// it is written.
  fn owned_reading(&mut self, tree: u32) -> Option<Reading> {
    match *self.defaults.owners.get(&tree)? {
      Link::Field(field) => {
        let ty = self.member_type(field);
        Some(self.written_reading(tree, ty))
      }
      Link::Def(def) => Some(self.definition_reading(def, tree)),
    }
  }

  /// The fields of `def` that a literal that sets `fields` leaves out, to be passed.
  fn omitted(&self, def: DefId, fields: Fields) -> Omitted {
    let members = self.builder.def_members(def);
    Omitted {
      def,
      members: PoolRange {
        start: members.start(),
        end: members.end(),
      },
      set: PoolRange {
        start: fields.start,
        end: fields.start.saturating_add(fields.len),
      },
    }
  }

  /// The next field that `omitted`'s literal leaves out, in member order: one it sets no value for,
  /// and the first of its name, since no literal can set a later one. Each member the literal sets
  /// no value for is a step as it is passed, paid here alone.
  fn next_omitted(&mut self, omitted: &mut Omitted) -> Result<Option<MemberId>, Stop> {
    while omitted.members.start < omitted.members.end {
      self.types.tick();
      let field = MemberId::new(omitted.members.start);
      omitted.members.start = omitted.members.start.saturating_add(1);
      // What the literal sets is in member order too.
      let mut set = self.next_set(omitted.set);
      while set.is_some_and(|set: MemberId| set < field) {
        self.types.tick();
        omitted.set.start = omitted.set.start.saturating_add(1);
        set = self.next_set(omitted.set);
      }
      if set == Some(field) {
        continue;
      }
      if !self.charge(1) {
        return Err(Stop::Steps);
      }
      let first = self
        .builder
        .member_name(field)
        .and_then(|name: Sym| self.members.get(&(omitted.def, name)));
      if first == Some(&field) {
        return Ok(Some(field));
      }
    }
    Ok(None)
  }

  /// The first field `run`, a run of [`Coercion::set_fields`], sets.
  fn next_set(&self, run: PoolRange) -> Option<MemberId> {
    if run.start >= run.end {
      return None;
    }
    self
      .set_fields
      .get(run.start as usize)
      .map(|set: &SetField| set.field)
  }

  /// The first field, in member order, that a literal of `def` made against `ty`, setting `fields`,
  /// leaves out and that has no default. While a field before it waits for a choice it may be the
  /// first, so the choices are asked for, and what comes after is looked at for more of them.
  pub(super) fn first_missing(
    &mut self,
    def: DefId,
    ty: TyId,
    fields: Fields,
  ) -> Result<Leaves, Stop> {
    let left = self.find_missing(def, ty, fields);
    self.settle_waits(matches!(left, Ok(Leaves::Wait)));
    left
  }

  /// What [`first_missing`](Self::first_missing) answers.
  fn find_missing(&mut self, def: DefId, ty: TyId, fields: Fields) -> Result<Leaves, Stop> {
    let mut left = Leaves::Nothing;
    let mut omitted = self.omitted(def, fields);
    while let Some(field) = self.next_omitted(&mut omitted)? {
      let need = match self.field_need(def, Some(ty), field)? {
        FieldNeed::Nothing => continue,
        FieldNeed::Unmet(need) => need,
        FieldNeed::Need(need) => match self.has_default(need)? {
          Told::Met => continue,
          Told::Wait => {
            left = Leaves::Wait;
            continue;
          }
          Told::Unmet => Some(need),
        },
      };
      if let Leaves::Nothing = left {
        return Ok(Leaves::Missing(Missing {
          def,
          field: Some(field),
          need,
        }));
      }
    }
    Ok(left)
  }

  /// What `member`, a non-null type that a bare path names for its own default, needs, when it has
  /// none.
  pub(super) fn missing_own(&mut self, member: TyId) -> Result<Leaves, Stop> {
    let need = match self.given(member) {
      Given::Met => return Ok(Leaves::Nothing),
      Given::Unmet => Need::Ty(member),
      Given::Ask(need) => {
        let told = self.has_default(need);
        self.settle_waits(matches!(told, Ok(Told::Wait)));
        match told? {
          Told::Met => return Ok(Leaves::Nothing),
          Told::Wait => return Ok(Leaves::Wait),
          Told::Unmet => need,
        }
      }
    };
    let Some(Shape::Named(def)) = self.builder.ty_shape(member) else {
      return Ok(Leaves::Nothing);
    };
    Ok(Leaves::Missing(Missing {
      def,
      field: None,
      need: Some(need),
    }))
  }

  /// Keeps beside the default counted on top that its node `node` leans on `missing`: the first
  /// node of the default is kept.
  pub(super) fn count_missing(&mut self, node: u32, missing: Missing) {
    let Some(FrameKey::Default(key)) = self.frames.last().map(|frame: &Frame| frame.key) else {
      return;
    };
    let counted = CountedMissing { node, missing };
    let kept = self.defaults.missing.entry(key).or_insert(counted);
    if node < kept.node {
      *kept = counted;
    }
  }

  // ---- When the walk has ended ------------------------------------------------------------------

  /// Lists the output field, or the definition, of each default that leans on types' defaults, by
  /// its tree.
  pub(super) fn list_owners(&mut self) {
    if !self.raw.leans {
      return;
    }
    for (&member, &tree) in &self.raw.defaults {
      if self
        .raw
        .trees
        .get(tree as usize)
        .is_some_and(|tree: &RawTree| tree.leans)
      {
        self.defaults.owners.insert(tree, Link::Field(member));
      }
    }
    for (&def, &tree) in &self.raw.def_defaults {
      self.defaults.owners.insert(tree, Link::Def(def));
    }
  }

  /// Queues `leaning`, a written value: an object literal only when it leaves out a field of its
  /// definition.
  pub(super) fn lean(&mut self, leaning: Leaning) {
    let LeaningObject { def, fields, .. } = match leaning {
      Leaning::Object(object) => object,
      Leaning::Own(_) => {
        self.defaults.leaning.push(leaning);
        return;
      }
    };
    let Fields { start, len, .. } = fields;
    let run: &[SetField] = self
      .set_fields
      .get(start as usize..start.saturating_add(len) as usize)
      .unwrap_or(&[]);
    // One set twice is one, and what is set is in member order.
    let set = run
      .chunk_by(|a: &SetField, b: &SetField| a.field == b.field)
      .count();
    if dense(set) < self.builder.def_members(def).len() {
      self.defaults.leaning.push(leaning);
    }
  }

  /// Judges each written value queued: a literal that leaves out a field with no default, and a
  /// path that names a type with none, are `missing-default`, once each, there, the literal's
  /// labelled at the first such field.
  pub(super) fn judge_leaning(&mut self) {
    for leaning in core::mem::take(&mut self.defaults.leaning) {
      let (Leaning::Object(LeaningObject { node, .. }) | Leaning::Own(LeaningPath { node, .. })) =
        leaning;
      // Each tree's nodes follow the tree's before it.
      let after = self
        .raw
        .trees
        .partition_point(|tree: &RawTree| tree.root <= node);
      let Some(index) = after.checked_sub(1) else {
        continue;
      };
      let (Some(tree), Some(raw)) = (
        self.raw.trees.get(index).copied(),
        self.raw.nodes.get(node as usize).copied(),
      ) else {
        continue;
      };
      let at = Location::new(tree.source, raw.span);
      let missing = loop {
        let left = match leaning {
          Leaning::Object(LeaningObject {
            def, ty, fields, ..
          }) => self.first_missing(def, ty, fields),
          Leaning::Own(LeaningPath { member, .. }) => self.missing_own(member),
        };
        // It ends: each choice it waits for is made and kept, one a limit stopped too, and is not
        // waited for again, and the default holds so many nodes and no more.
        match left {
          Ok(Leaves::Wait) => self.make_awaited(),
          left => break left,
        }
      };
      match missing {
        Ok(Leaves::Nothing | Leaves::Wait) => {}
        Ok(Leaves::Missing(missing)) => {
          let message = format!("this value {}", self.missing_text(missing));
          if let Some(reading) = self.owned_reading(dense(index)) {
            self.report_missing(at, message, reading, missing, None);
          }
        }
        Err(stop) => self.object_starved(at, stop),
      }
    }
  }

  /// Writes whether each type of the model has a default, those the service builds as it answers
  /// among them: the last thing asked. A limit is reported once, at the first occurrence of the
  /// type it stopped, or at its definition's name; from there on nothing more is asked, and a type
  /// not answered says it has none. A path it is the first to read as a type is asked in silence,
  /// and lists nothing: nobody would judge what it makes.
  pub(super) fn mark_defaults(&mut self) {
    debug_assert!(
      self.paths.settled,
      "what paths make is settled before the last pass"
    );
    let mut stopped = false;
    let mut index: u32 = 0;
    while index < self.builder.ty_count() {
      self.types.tick();
      let ty = TyId::new(index);
      let has = match self.given(ty) {
        Given::Met => true,
        Given::Unmet => false,
        Given::Ask(need) if stopped => self.defaults.answers.get(&need) == Some(&Answer::Met),
        Given::Ask(need) => match self.answered(need) {
          Ok(met) => met,
          Err(stop) => {
            stopped = true;
            self.report_unanswered(ty, stop);
            false
          }
        },
      };
      self.builder.set_ty_has_default(ty, has);
      index = index.saturating_add(1);
    }
  }

  /// Whether `need` is met, each choice of a union's member it turns on made as it is met. It ends:
  /// a choice that is waited for is made and kept, one a limit stopped too, and is not waited for
  /// again, and what a need reads holds so many nodes and no more.
  fn answered(&mut self, need: Need) -> Result<bool, Stop> {
    loop {
      let told = self.has_default(need);
      self.settle_waits(matches!(told, Ok(Told::Wait)));
      match told? {
        Told::Met => return Ok(true),
        Told::Unmet => return Ok(false),
        Told::Wait => self.make_awaited(),
      }
    }
  }

  /// Whether `node` stands in a definition's own default, which ends its item: a name followed by
  /// `{` there would begin the next.
  pub(super) fn ends_item(&self, node: u32) -> bool {
    let after = self
      .raw
      .trees
      .partition_point(|tree: &RawTree| tree.root <= node);
    after
      .checked_sub(1)
      .and_then(|tree: usize| self.defaults.owners.get(&dense(tree)))
      .is_some_and(|owner: &Link| matches!(owner, Link::Def(_)))
  }

  // ---- What is reported -------------------------------------------------------------------------

  /// Reports that `stop` kept whether `ty` has a default from being known, at the first occurrence
  /// a supplied package writes of it, or else at its definition's name.
  fn report_unanswered(&mut self, ty: TyId, stop: Stop) {
    let builder: &ModelBuilder = &*self.builder;
    let written = (0..builder.type_expr_count())
      .filter_map(|index: u32| builder.occurrence(TypeExprId::new(index)))
      .find(|occurrence: &Occurrence<'_>| {
        occurrence.ty == Some(ty) && occurrence.location.source() >= self.supplied
      })
      .map(|occurrence: Occurrence<'_>| occurrence.location);
    let at = written
      .or_else(|| match builder.ty_shape(ty) {
        Some(Shape::Named(def)) => Some(builder.def_location(def)),
        _ => None,
      })
      .filter(|at: &Location| at.source() >= self.supplied)
      .unwrap_or_else(|| Location::entire(self.supplied));
    let message = match stop {
      Stop::Steps => Message {
        text: format!(
          "whether `{}` has a default could not be told within `Limits::max_value_steps`, {}, the \
           steps the analysis may take to complete values",
          self.expected_name(Some(ty)),
          self.values.max()
        ),
        help: Cow::Borrowed(
          "raise the limit with `Limits::with_max_value_steps`, or instantiate fewer types",
        ),
      },
      Stop::Built(_) => self.stopped(stop, "a field of this type takes"),
    };
    self.limit(at, stop, message);
  }

  /// What a report says a value does that leans on `missing`.
  fn missing_text(&self, missing: Missing) -> String {
    let of = Excerpt(self.builder.def_name(missing.def));
    let Some(field) = missing.field else {
      return format!("is the default of `{of}`, which has none");
    };
    let name: &[u8] = match self.builder.member_name(field) {
      Some(sym) => self.builder.spelling(sym),
      None => b"",
    };
    format!(
      "leaves out `{}` of `{of}`, which has no default",
      Excerpt(name)
    )
  }

  /// Reports, at `at`, that the default `key` reads does not fit the type a use's type arguments
  /// give it when that is because a literal of it leaves out a field with no default: `said` begins
  /// the report, and `derives` is where what derives the instantiation is. Answers whether it was.
  pub(super) fn report_counted_missing(
    &mut self,
    at: Location,
    said: &str,
    key: Reading,
    derives: Option<Location>,
  ) -> bool {
    let Some(&CountedMissing { missing, .. }) = self.defaults.missing.get(&key) else {
      return false;
    };
    let Some(RawTree { root, source, .. }) = self.raw_tree(key.read()) else {
      return false;
    };
    let Some(root) = self.raw.nodes.get(root as usize).copied() else {
      return false;
    };
    let message = format!(
      "{said} under which `{}`, a value it holds, {}",
      Excerpt(self.raw.text(source, root.span)),
      self.missing_text(missing)
    );
    self.report_missing(at, message, key, missing, Some(UsedAt { derives }));
    true
  }

  /// Reports, at `at`, the default that `key` reads as its own definition does, that it does not
  /// fit there when that is because it leans on a default there is none of: `said` begins the
  /// report. Answers whether it was.
  pub(super) fn report_own_missing(&mut self, at: Location, said: &str, key: Reading) -> bool {
    let Some(&CountedMissing { missing, .. }) = self.defaults.missing.get(&key) else {
      return false;
    };
    let message = format!("{said} {}", self.missing_text(missing));
    self.report_missing(at, message, key, missing, None);
    true
  }

  /// Reports `missing-default` at `at`, saying `message`, labelled at the field `missing` that a
  /// literal of the default `key` reads leaves out, and, at a use whose type arguments give the
  /// default its type, at what derives the instantiation, when something does, and at the default.
  fn report_missing(
    &mut self,
    at: Location,
    message: String,
    key: Reading,
    missing: Missing,
    used: Option<UsedAt>,
  ) {
    let help = self.missing_help(key, missing);
    let kind = DiagnosticKind::MissingDefault;
    let mut report = Diagnostic::builder(kind.code(), at)
      .severity(kind.severity())
      .message(message)
      .primary_label(kind.title());
    if let Some(UsedAt { derives }) = used {
      if let Some(derives) = derives {
        report = report.label(derives, DERIVES);
      }
      report = report.label(self.root_location(key.tree()), "this value");
    }
    if let Some(declared) = missing
      .field
      .and_then(|field: MemberId| self.builder.member_location(field))
      && !declared.is_entire()
    {
      report = report.label(declared, "this field has no default");
    }
    self.reporter.report(report.help(help).build());
  }

  /// Why `missing`, which the default `key` reads leaves out, has no default, and how to mend it:
  /// the fields that lead from it back to the default itself; or that it needs an instantiation
  /// that is not read, a definition that grows deriving it.
  fn missing_help(&mut self, key: Reading, missing: Missing) -> String {
    let this = Need::Written(key);
    if let Some(&owner) = self.defaults.owners.get(&key.tree())
      && let Some(Found { links, .. }) = self.search(missing, |_: &Self, need: Need| need == this)
    {
      return format!(
        "this default needs itself: {}; write the field, or give one of them a default that does \
         not lead back",
        self.chain(owner, &links)
      );
    }
    let growing = self.search(missing, |coercion: &Self, need: Need| {
      coercion.growing_def(need).is_some()
    });
    if let Some(def) = growing.and_then(|found: Found| self.growing_def(found.need)) {
      return format!(
        "the type arguments of the growing definition `{}` nest without end, so an instantiation of \
         it that no type writes is not read, and has no default: write that type somewhere, or \
         write the value",
        Excerpt(self.builder.def_name(def))
      );
    }
    String::from(if missing.field.is_some() {
      "write the field in this literal, or give the field or its type a default"
    } else {
      "write the fields that have no default, as `Impl { … }` does, or give each of them one"
    })
  }

  /// The definition that grows whose instantiation `need` is, when that is one that is not read.
  fn growing_def(&self, need: Need) -> Option<DefId> {
    let Need::Ty(ty) = need else {
      return None;
    };
    match self.builder.ty_shape(ty) {
      Some(Shape::Named(def)) if self.derived_growing(ty, def) => Some(def),
      _ => None,
    }
  }

  /// The nearest need that `wanted` answers for among what `missing` needs, and the fields on the
  /// way: it reads at most [`MAX_NEEDS`] needs, for one report alone, and charges nothing. What the
  /// service has not answered is not read further, so that nothing is built for a report.
  fn search(&mut self, missing: Missing, wanted: impl Fn(&Self, Need) -> bool) -> Option<Found> {
    let need = missing.need?;
    let mut reached: Vec<Reached> = vec![Reached {
      need,
      link: Some(missing.link()),
      from: None,
    }];
    let mut seen: BTreeSet<Need> = BTreeSet::from([need]);
    let mut sink = Sink {
      needs: Vec::new(),
      left: Some(MAX_NEEDS),
    };
    let metered = core::mem::replace(&mut self.metered, false);
    let mut found: Option<usize> = None;
    let mut at: usize = 0;
    while let Some(&Reached { need, .. }) = reached.get(at) {
      if wanted(&*self, need) {
        found = Some(at);
        break;
      }
      if self.defaults.answers.get(&need) == Some(&Answer::Unmet) {
        sink.needs.clear();
        // Whatever it knows at once, and wherever a limit once stopped it, what it gave stands. No
        // choice is made for a report.
        let _ = self.needs(need, &mut sink);
        self.choices.awaited.clear();
        for &Needed { need, link } in &sink.needs {
          if seen.insert(need) {
            reached.push(Reached {
              need,
              link,
              from: Some(at),
            });
          }
        }
      }
      at = at.saturating_add(1);
    }
    self.metered = metered;
    let mut links: Vec<Link> = Vec::new();
    let mut from = found;
    while let Some(way) = from.and_then(|at: usize| reached.get(at)) {
      links.extend(way.link);
      from = way.from;
    }
    links.reverse();
    let &Reached { need, .. } = reached.get(found?)?;
    Some(Found { need, links })
  }

  /// `owner`, then `links`, as a chain: the first [`MAX_LINKS`] of them, and the last.
  fn chain(&self, owner: Link, links: &[Link]) -> String {
    let mut chain = format!("`{}`", self.link_text(owner));
    for &link in links.iter().take(MAX_LINKS) {
      chain.push_str(&format!(" -> `{}`", self.link_text(link)));
    }
    if links.len() > MAX_LINKS
      && let Some(&last) = links.last()
    {
      chain.push_str(&format!(" -> … -> `{}`", self.link_text(last)));
    }
    chain
  }

  /// What a chain writes of `link`.
  fn link_text(&self, link: Link) -> String {
    match link {
      Link::Field(field) => self.field_text(field),
      Link::Def(def) => format!("{}", Excerpt(self.builder.def_name(def))),
    }
  }

  /// `field` with its definition's name before it.
  fn field_text(&self, field: MemberId) -> String {
    let owner: &[u8] = match self.builder.member_owner(field) {
      Some(def) => self.builder.def_name(def),
      None => b"",
    };
    let name: &[u8] = match self.builder.member_name(field) {
      Some(sym) => self.builder.spelling(sym),
      None => b"",
    };
    format!("{}.{}", Excerpt(owner), Excerpt(name))
  }
}
