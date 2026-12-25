//! Which member of a union a value is of.
//!
//! A typed form says its member, and so does a path that names one where a tree leans on types'
//! defaults: `classify` answers those. For any other node the members of the flattened union are
//! tried, in two steps:
//!
//! 1. the members the node fits exactly: a literal's own type, a list, a set or a map literal
//!    element by element, an object literal each object, an operator's application by its operands,
//!    and a constant by its type;
//! 2. when there is none, those it fits by coercion: an integer for a float, a string for an `id`,
//!    any literal for a custom scalar, and a constant for a member its value fits.
//!
//! One member at a step is the choice. More than one is a tie, and none at either does not fit. So
//! ten members that fit by coercion never weigh against one that fits exactly, and a tie at the
//! first step is a tie, whatever the second would say. A number's range chooses no member, and
//! neither do an object's fields, which are not read.
//!
//! # A choice is a frame of the count
//!
//! What a list's element fits may turn on another choice, and on what a constant's value comes to
//! at another type. So a choice is made as a constant's value is: in a frame of its own, on the
//! count's stack, which puts an entry back and opens the frame it waits for. Nothing recurses, and
//! nothing is chosen while a constant under the node is not final: the count goes through the names
//! first. It is kept by the node, the union, and what the heads under the node are read under, and
//! the count, the copy, the constants' values, the needs of a default and the reports all read that
//! one answer.
//!
//! One entry stays at the frame's base, [`TryCount`], with what the step has found. A literal that
//! holds nodes is read by a cursor over it, [`ChildrenCount`], one child at a time, and the first
//! child that does not fit cuts the stack back to the base: a list of a thousand elements against a
//! thousand lists, none of which takes the first element, reads a thousand children, and not a
//! million. Each member tried is a step, and each child read, whoever asks.
//!
//! # What ends one early
//!
//! What was reported under the node, or will be, ends it with nothing said, and a limit ends it as
//! the limit does. So do operands of two types, which fit no member of any union. A constant's name
//! may not choose a member by accident: where it is also a value of an enum that a member's element
//! expects, and every other child fits that member, the name is refused, and nothing is chosen.
//!
//! A child that ties inside its own union still fits the member that holds it: the outer choice is
//! made, and the tie is reported at the child, where the mend is written.

use std::{
  collections::{BTreeMap, BTreeSet},
  format,
  string::String,
  vec,
  vec::Vec,
};

use tokora::diagnostic::Location;

use crate::graphqlx::{
  code::DiagnosticKind,
  diagnostic::{Diagnostic, Excerpt},
  id::{DefId, MemberId, Sym, TyId, dense},
  instantiate::Door,
  model::{BinaryOp, DefKind, IntPrimitive, Primitive, Shape, UnaryOp},
  positions::{self, Fits},
  raw::{
    FloatSpelling, FloatSuffixKind, IntSpelling, RawBinary, RawKind, RawNode, RawPath, RawTree,
    RawUnary,
  },
  resolve::{ConstantLookup, Resolved, Root},
  types::{
    Stop,
    unions::{Flat, FlatMember, Flattened},
  },
};

use super::{
  Base, Coercion, Collision, Count, Counted, FloatBase, Forbid, Frame, FrameKey, MapTypes,
  NodeRead, Scalar, ValueRead, Why,
  classify::{At, Class, Stand, Under, Variant},
  constant::{ConstValKind, KeptRead, NamedConstant},
  expr::{ExprTarget, OperandHead},
  forms::NamedType,
  reading::TreeRead,
  unbuilt_count,
};

/// How many of a union's members a report names.
const MAX_HELP_MEMBERS: usize = 8;

/// What a choice is of, and what it is kept by.
#[derive(Clone, Copy, PartialEq, Eq, PartialOrd, Ord)]
pub(super) struct ChoiceKey {
  /// The node.
  node: u32,
  /// The union, nullable.
  ty: TyId,
  /// The node's tree, and what the heads under the node are read under.
  read: TreeRead,
}

impl ChoiceKey {
  /// The tree the node is of, and what the heads under the node are read under.
  pub(super) const fn read(self) -> TreeRead {
    self.read
  }
}

/// The member of a union that a node is of.
#[derive(Clone, Copy)]
pub(super) enum Choice {
  /// The member at this place of the union's flattened members.
  Member {
    /// The place.
    at: u32,
    /// Whether the node fits it exactly.
    exact: bool,
  },
  /// More than one at the step that decided.
  Tie {
    /// The first of them, of `Choices::tied`.
    first: u32,
    /// Whether the node fits them exactly.
    exact: bool,
  },
  /// None.
  No,
  /// None, for operands of two types.
  Disagree(Disagree),
  /// None, for a constant's name that is also a value of an enum a member's reading expects.
  Collides(Collides),
  /// Not known: something under the node was reported, or will be.
  Silent,
  /// This limit stopped it.
  Stopped(Stop),
}

/// An operand that says its type, by a suffix or by the type written before it.
#[derive(Clone, Copy)]
pub(super) struct TypedOperand {
  /// Its node.
  node: u32,
  /// Its type, nullable.
  ty: TyId,
}

/// The operands of one expression that say two types.
#[derive(Clone, Copy)]
pub(super) struct Disagree {
  /// The first that says one.
  first: TypedOperand,
  /// The first that says another.
  second: TypedOperand,
}

/// A constant's name, under a node, that is also an enum's value there.
#[derive(Clone, Copy)]
pub(super) struct Collides {
  /// The name's node.
  pub(super) node: u32,
  /// What it names.
  pub(super) collision: Collision,
}

/// A value more than one member of a union takes: [`Why::Tie`]'s payload.
#[derive(Clone, Copy)]
pub(super) struct Tie {
  /// The union.
  pub(super) union: TyId,
  /// The first of the members, of `Choices::tied`.
  pub(super) first: u32,
  /// Whether it fits them exactly.
  pub(super) exact: bool,
}

/// The bare name of a member of a union that is also a value of an enum among its members:
/// [`Why::NameTie`]'s payload.
#[derive(Clone, Copy)]
pub(super) struct NameTie {
  /// The union.
  pub(super) union: TyId,
  /// The member, nullable.
  pub(super) member: TyId,
  /// The enum.
  pub(super) of: DefId,
  /// The name.
  pub(super) name: Sym,
}

/// A member that a value fits, and the next that it does.
#[derive(Clone, Copy)]
struct Tied {
  /// The member's place among the union's flattened members.
  at: u32,
  /// The next, of `Choices::tied`.
  next: Option<u32>,
}

/// The members that fit, as places in `Choices::tied`.
#[derive(Clone, Copy)]
pub(super) enum Fitting {
  /// None so far.
  None,
  /// One.
  One(u32),
  /// More than one: the first, and the last found.
  More {
    /// The first.
    first: u32,
    /// The last.
    last: u32,
  },
}

/// The step of a choice being made: the entry at its frame's base.
#[derive(Clone, Copy)]
pub(super) struct TryCount {
  /// Whether a member is asked whether the node fits it exactly.
  exact: bool,
  /// The place of the member being read.
  member: u32,
  /// Whether what the node holds was pushed over it, to be read against that member.
  begun: bool,
  /// The members that fit so far.
  fitting: Fitting,
  /// The first name under the node that collides against that member.
  collides: Option<Collides>,
}

impl TryCount {
  /// The first entry of a step, the exact one when `exact`.
  pub(super) const fn of(exact: bool) -> Self {
    Self {
      exact,
      member: 0,
      begun: false,
      fitting: Fitting::None,
      collides: None,
    }
  }

  /// The next member of the step, `fitting` those that fit so far.
  const fn past(self, fitting: Fitting) -> Self {
    Self {
      member: self.member.saturating_add(1),
      begun: false,
      fitting,
      collides: None,
      ..self
    }
  }
}

/// What a literal holds, being read against a member that is only tried.
#[derive(Clone, Copy)]
pub(super) struct ChildrenCount {
  /// The next child, and the first node past them.
  next: u32,
  after: u32,
  /// What a child at an even place is read against, and one at an odd place.
  types: MapTypes,
  /// Whether they stand in pairs, a map's keys and values.
  pairs: bool,
  /// Whether the next is at an odd place.
  odd: bool,
  /// Whether each is asked whether it fits exactly.
  exact: bool,
  /// Whether the next one's step was paid: it was put back, for a frame it waited for.
  paid: bool,
}

/// What a node comes to against a member that is only tried, or against the type it gives a child.
#[derive(Clone, Copy)]
enum Fit {
  /// It fits.
  Fits,
  /// It does not.
  Misses,
  /// It does when each of these does.
  Under(ChildrenCount),
  /// It is a constant's name that is also a value of the enum expected.
  Collides(Collides),
  /// The whole choice ends as this.
  Ends(Choice),
  /// It turns on this frame, which is not made yet.
  Opens(FrameKey),
}

impl Fit {
  /// [`Fits`](Self::Fits) when `fits`.
  const fn when(fits: bool) -> Self {
    if fits { Self::Fits } else { Self::Misses }
  }
}

/// What an operator gives, when no operand says its type.
#[derive(Clone, Copy, PartialEq, Eq)]
enum Category {
  /// An integer.
  Int,
  /// A float.
  Float,
  /// A boolean.
  Bool,
}

/// What the operands of an expression say of its type.
#[derive(Clone, Copy)]
enum Scan {
  /// This type, nullable, which one of them says.
  Of(TyId),
  /// A type of this category.
  Like(Category),
  /// Two types.
  Disagree(Disagree),
  /// None: no type takes them all.
  Nothing,
  /// Not known: what an operand is was reported, or will be.
  Silent,
}

/// What coercion keeps of the members it chose.
#[derive(Default)]
pub(super) struct Choices {
  /// Which types take a value where one is written: the rules' own judge, over the model so far.
  fits: Fits,
  /// Each choice made.
  kept: BTreeMap<ChoiceKey, Choice>,
  /// The members that fit, linked in order for each choice: another choice may be made between two
  /// members of one.
  tied: Vec<Tied>,
  /// Where each object type asked about stands in a union by an interface among its members, by the
  /// union and the type, both nullable.
  pub(super) stands: BTreeMap<(TyId, TyId), Stand>,
  /// What the operands of each expression say.
  scans: BTreeMap<NodeRead, Scan>,
  /// The enum that what stands before each enum value's name names, by the path's row, or the limit
  /// that kept it from being told: asked in silence, and so kept apart from what is asked aloud.
  prefixes: BTreeMap<u32, Result<Option<DefId>, Stop>>,
  /// The choices that a question about defaults met and that were not made yet.
  pub(super) awaited: BTreeSet<ChoiceKey>,
}

impl Choices {
  /// How many choices were made.
  pub(super) fn made(&self) -> usize {
    self.kept.len()
  }

  /// `fitting` and the member at the place `at`, which fits too.
  pub(super) fn also(&mut self, fitting: Fitting, at: u32) -> Fitting {
    let place = dense(self.tied.len());
    self.tied.push(Tied { at, next: None });
    let (first, last) = match fitting {
      Fitting::None => return Fitting::One(place),
      Fitting::One(one) => (one, one),
      Fitting::More { first, last } => (first, last),
    };
    if let Some(last) = self.tied.get_mut(last as usize) {
      last.next = Some(place);
    }
    Fitting::More { first, last: place }
  }

  /// The place among the union's members of the one at `tied`.
  pub(super) fn tied_at(&self, tied: u32) -> Option<u32> {
    self.tied.get(tied as usize).map(|tied: &Tied| tied.at)
  }
}

impl Coercion<'_, '_, '_> {
  // ---- A union's members ------------------------------------------------------------------------

  /// What the closed union type `ty` takes, in a tree that leans on types' defaults when `leans`: a
  /// value of one of its members, or nothing, where one of them fits no input position or where its
  /// flattening is not whole. A rule refuses each of those where it is written.
  pub(super) fn union_base(&mut self, ty: TyId, leans: bool) -> Result<Option<Base>, Stop> {
    let union = self.builder.intern_nullness(ty, false);
    if !leans
      && !self
        .choices
        .fits
        .fits(self.builder.so_far(), union, positions::Class::Input)
    {
      return Ok(None);
    }
    let flat = self.flat(union)?;
    Ok(self.types.flat_whole(flat).then_some(Base::Union))
  }

  /// The flattened members of the union `ty`, nullable.
  pub(super) fn flat(&mut self, ty: TyId) -> Result<Flat, Stop> {
    self.types.tick();
    self
      .types
      .flat(self.builder, &mut self.values, Flattened::Ty(ty))
  }

  /// The member at the place `at` of the union `ty`.
  pub(super) fn member_at(&mut self, ty: TyId, at: u32) -> Result<Option<FlatMember>, Stop> {
    let union = self.builder.intern_nullness(ty, false);
    let flat = self.flat(union)?;
    Ok(self.types.flat_members(flat).get(at as usize).copied())
  }

  /// The first enum among the members of the union `ty` that has a value named `name`, and that
  /// value.
  pub(super) fn enum_in(&mut self, ty: TyId, name: Sym) -> Result<Option<(DefId, MemberId)>, Stop> {
    let union = self.builder.intern_nullness(ty, false);
    let flat = self.flat(union)?;
    self
      .types
      .flat_enum(&*self.builder, &mut self.values, flat, name)
  }

  // ---- What is kept -----------------------------------------------------------------------------

  /// What the choice of a member of the union `ty` for `node`, as `read` reads it, is kept by.
  pub(super) fn choice_key(&mut self, node: u32, ty: TyId, read: TreeRead) -> ChoiceKey {
    ChoiceKey {
      node,
      ty: self.builder.intern_nullness(ty, false),
      read: self.read_at(node, read),
    }
  }

  /// The choice kept by `key`, when it was made.
  pub(super) fn kept_choice(&mut self, key: ChoiceKey) -> Option<Choice> {
    self.types.tick();
    self.choices.kept.get(&key).copied()
  }

  /// The count kept for `key`: a choice makes no row, and one a limit stopped stops its asker.
  pub(super) fn choice_count(&self, key: ChoiceKey) -> Option<Count> {
    self.choices.kept.get(&key).map(|choice: &Choice| {
      if let &Choice::Stopped(stop) = choice {
        unbuilt_count(stop)
      } else {
        Count::Rows(0)
      }
    })
  }

  /// Keeps `count` as what the frame of the choice `key` came to: what it chose was kept as it was
  /// told, and a limit that stopped it is kept here.
  pub(super) fn keep_choice(&mut self, key: ChoiceKey, count: Count) {
    let stop = match count {
      Count::Rows(_) | Count::Poisoned | Count::Counting => return,
      Count::Unbuilt(limit) => Stop::Built(limit),
      Count::Past | Count::PastExpr => {
        debug_assert!(
          !matches!(count, Count::PastExpr),
          "no expression is evaluated to choose a member"
        );
        Stop::Steps
      }
    };
    self.choices.kept.insert(key, Choice::Stopped(stop));
  }

  /// Makes each choice that the question about defaults just asked met and that was not made.
  /// Asked outside a count alone. One of them may make another: a question that reads one default
  /// against two types awaits a node, and a node it holds. Each is kept from then on, whatever it
  /// comes to: whoever asks the question again until it waits for none goes on for that alone.
  pub(super) fn make_awaited(&mut self) {
    for key in core::mem::take(&mut self.choices.awaited) {
      if self.choices.kept.contains_key(&key) {
        continue;
      }
      self.count(FrameKey::Choice(key), false);
      debug_assert!(
        self.choices.kept.contains_key(&key),
        "the frame of a choice keeps what it comes to, or the limit that stopped it"
      );
    }
  }

  // ---- The frame of a choice --------------------------------------------------------------------

  /// The choice whose frame is on top.
  fn choosing(&self) -> Option<ChoiceKey> {
    match self.frames.last()?.key {
      FrameKey::Choice(key) => Some(key),
      FrameKey::Default(_) | FrameKey::Constant(_) | FrameKey::Value(_) => None,
    }
  }

  /// Where the entries of the frame on top start: the entry there is the step being made.
  fn trying(&self) -> usize {
    self
      .frames
      .last()
      .map_or(self.counting.len(), |frame: &Frame| frame.base)
  }

  /// Ends the choice on top as `choice`: what it had still to read is let go.
  fn settle(&mut self, key: ChoiceKey, choice: Choice) {
    self.choices.kept.insert(key, choice);
    let base = self.trying();
    self.counting.truncate(base);
  }

  /// Reads the next member of the step `tried`, or ends the member read, or the step.
  pub(super) fn count_try(&mut self, tried: TryCount) -> Result<(), Count> {
    let Some(key) = self.choosing() else {
      return Ok(());
    };
    if tried.begun {
      // Each child fits, but for a name that collides.
      if let Some(collides) = tried.collides {
        self.settle(key, Choice::Collides(collides));
      } else {
        self.member_fits(tried);
      }
      return Ok(());
    }
    let flat = self.flat(key.ty).map_err(unbuilt_count)?;
    let member = self
      .types
      .flat_members(flat)
      .get(tried.member as usize)
      .copied();
    let Some(FlatMember { ty, .. }) = member else {
      self.end_step(key, tried);
      return Ok(());
    };
    if !self.charge(1) {
      return Err(Count::Past);
    }
    let at = At {
      node: key.node,
      read: key.read,
      ty: Some(self.builder.intern_nullness(ty, true)),
      forbid: Forbid::Nothing,
      headed: true,
      trial: true,
      opens: false,
    };
    match self.fit(at, tried.exact)? {
      Fit::Fits => self.member_fits(tried),
      Fit::Misses => self.counting.push(Counted::Try(tried.past(tried.fitting))),
      Fit::Under(children) => {
        self.counting.push(Counted::Try(TryCount {
          begun: true,
          ..tried
        }));
        self.counting.push(Counted::Children(children));
      }
      Fit::Collides(collides) => self.settle(key, Choice::Collides(collides)),
      Fit::Ends(choice) => self.settle(key, choice),
      Fit::Opens(frame) => {
        self.counting.push(Counted::Try(tried));
        self.open(frame, true, None);
      }
    }
    Ok(())
  }

  /// The member that `tried` reads fits: the next is read.
  fn member_fits(&mut self, tried: TryCount) {
    let fitting = self.choices.also(tried.fitting, tried.member);
    self.counting.push(Counted::Try(tried.past(fitting)));
  }

  /// Ends the step `tried`, all of whose members were read: the choice is made when one fits, and
  /// when none does at the last.
  fn end_step(&mut self, key: ChoiceKey, tried: TryCount) {
    let TryCount { exact, fitting, .. } = tried;
    let choice = match fitting {
      Fitting::None if exact => {
        self.counting.push(Counted::Try(TryCount::of(false)));
        return;
      }
      Fitting::None => Choice::No,
      Fitting::One(first) => match self.choices.tied_at(first) {
        Some(at) => Choice::Member { at, exact },
        None => Choice::No,
      },
      Fitting::More { first, .. } => Choice::Tie { first, exact },
    };
    self.settle(key, choice);
  }

  /// Reads the next of `children` against its type. The first that does not fit rules the member
  /// out, with what is left of them.
  pub(super) fn count_children(&mut self, children: ChildrenCount) -> Result<(), Count> {
    let Some(key) = self.choosing() else {
      return Ok(());
    };
    let ChildrenCount {
      next: node,
      after,
      types,
      pairs,
      odd,
      exact,
      paid,
    } = children;
    // The member's own entry is under it, and is read next.
    if node >= after {
      return Ok(());
    }
    if !paid && !self.charge(1) {
      return Err(Count::Past);
    }
    let next = self
      .raw
      .nodes
      .get(node as usize)
      .map_or(after, |raw: &RawNode| raw.after)
      .max(node.saturating_add(1));
    if pairs && !odd && next >= after {
      // A last key with no value is dropped.
      return Ok(());
    }
    let rest = Counted::Children(ChildrenCount {
      next,
      odd: !odd,
      paid: false,
      ..children
    });
    let at = At {
      node,
      read: key.read,
      ty: Some(if odd { types.value } else { types.key }),
      forbid: Forbid::Nothing,
      headed: false,
      trial: true,
      opens: false,
    };
    match self.fit(at, exact)? {
      Fit::Fits => self.counting.push(rest),
      Fit::Under(under) => {
        self.counting.push(rest);
        self.counting.push(Counted::Children(under));
      }
      Fit::Collides(collides) => {
        let base = self.trying();
        if let Some(Counted::Try(tried)) = self.counting.get_mut(base)
          && tried.collides.is_none()
        {
          tried.collides = Some(collides);
        }
        self.counting.push(rest);
      }
      Fit::Misses => {
        let base = self.trying();
        self.counting.truncate(base.saturating_add(1));
        if let Some(Counted::Try(tried)) = self.counting.last_mut() {
          *tried = tried.past(tried.fitting);
        }
      }
      Fit::Ends(choice) => self.settle(key, choice),
      Fit::Opens(frame) => {
        self.counting.push(Counted::Children(ChildrenCount {
          paid: true,
          ..children
        }));
        self.open(frame, true, None);
      }
    }
    Ok(())
  }

  // ---- What fits --------------------------------------------------------------------------------

  /// What the node of `at` comes to against its type, exactly when `exact`, told by what
  /// [`classify`](Self::classify) says of it.
  fn fit(&mut self, at: At, exact: bool) -> Result<Fit, Count> {
    let At {
      node,
      read,
      ty,
      headed,
      ..
    } = at;
    // Lowering reported a root it does not know.
    if self.unknown_root(node) {
      return Ok(Fit::Ends(Choice::Silent));
    }
    let typed = !headed && self.head_of(node).is_some();
    Ok(match self.classify(at) {
      Class::Null | Class::Object(_) | Class::Ascribed(_) => Fit::Fits,
      Class::NotNull | Class::NoValue | Class::Lone(_) => Fit::Misses,
      Class::List(element) | Class::Set(element) => {
        let types = MapTypes {
          key: element,
          value: element,
        };
        Fit::Under(self.cursor_over(node, types, false, exact))
      }
      Class::Map(types) => Fit::Under(self.cursor_over(node, types, true, exact)),
      Class::Leaf(base) => match self.raw_tree(read) {
        Some(tree) => Fit::when(
          self
            .fits_leaf(node, tree, base, exact)
            .map_err(unbuilt_count)?,
        ),
        None => Fit::Misses,
      },
      Class::Expr(base) => self
        .fits_expr(node, read, ty, base)
        .map_err(unbuilt_count)?,
      Class::Variant(Variant {
        under: Under::Same, ..
      }) if !typed => {
        // The step of the node's own choice, which the class does not say.
        let chosen = ty.map(|ty: TyId| self.choice_key(node, ty, read));
        match chosen.and_then(|key: ChoiceKey| self.kept_choice(key)) {
          Some(Choice::Member { exact: own, .. }) => Fit::when(own || !exact),
          _ => Fit::Fits,
        }
      }
      Class::Variant(_) => Fit::Fits,
      Class::Waits(key) => Fit::Opens(FrameKey::Choice(key)),
      Class::Constant(constant) => self.fits_constant(ty, constant, exact)?,
      Class::Ambiguous(ambiguous) => {
        // Nobody else reads the node where nothing is chosen.
        self.report_ambiguous_constant_once(ambiguous.row, ambiguous.constant);
        Fit::Ends(Choice::Silent)
      }
      Class::Refused => Fit::Ends(Choice::Silent),
      Class::Stopped(stop) => return Err(unbuilt_count(stop)),
      Class::Unfit(why) => match why {
        Why::Tie(Tie { exact: own, .. }) => Fit::when(typed || own || !exact),
        Why::NameTie(_) => Fit::Fits,
        Why::Disagree(disagree) => Fit::Ends(Choice::Disagree(disagree)),
        Why::Collides(collides) => Fit::Ends(Choice::Collides(collides)),
        Why::Collision(collision) => Fit::Collides(Collides { node, collision }),
        // The resolver says it where it is written.
        Why::Nameless(_) => Fit::Ends(Choice::Silent),
        _ => Fit::Misses,
      },
    })
  }

  /// The cursor over what the literal `node` holds, each child against its type of `types`, a map's
  /// in `pairs`.
  fn cursor_over(&self, node: u32, types: MapTypes, pairs: bool, exact: bool) -> ChildrenCount {
    ChildrenCount {
      next: node.saturating_add(1),
      after: self
        .raw
        .nodes
        .get(node as usize)
        .map_or(node, |raw: &RawNode| raw.after),
      types,
      pairs,
      odd: false,
      exact,
      paid: false,
    }
  }

  /// What a use of `constant` comes to against `ty`. Exactly it is of its own type, whatever its
  /// value; but where that is a union's, the type is that of what the value holds, which its
  /// reading at `ty` says. By coercion it fits when its value does, and as no lone value stands for
  /// a list inside a union, one that would does not. One whose value was refused, is on a cycle or
  /// was stopped is known by its type alone.
  fn fits_constant(
    &mut self,
    ty: Option<TyId>,
    constant: DefId,
    exact: bool,
  ) -> Result<Fit, Count> {
    let (Some(ty), Some(named)) = (ty, self.named_constant(constant)) else {
      return Ok(Fit::Ends(Choice::Silent));
    };
    let NamedConstant {
      ty: own,
      val,
      variant,
    } = named;
    let says = match own {
      Some(own) if self.is_union(ty) => {
        let own = self.builder.intern_nullness(own, false);
        let union = self.builder.intern_nullness(ty, false);
        let flat = self.flat(union).map_err(unbuilt_count)?;
        own == union || self.types.flat_place(flat, own).is_some()
      }
      Some(own) => self.same_type(own, ty),
      None => false,
    };
    let val = match val {
      Some(val) if variant || !exact => val,
      _ if exact => return Ok(Fit::when(says)),
      _ => return Ok(Fit::Ends(Choice::Silent)),
    };
    let read = ValueRead { val, ty };
    let Some(KeptRead {
      count,
      unfit,
      lone,
      silent,
      exact: held,
      ..
    }) = self.kept_read(read)
    else {
      return Ok(Fit::Opens(FrameKey::Value(read)));
    };
    if let Count::Past | Count::PastExpr | Count::Unbuilt(_) = count {
      return Err(count);
    }
    Ok(match (exact, silent) {
      (true, true) => Fit::when(says),
      (true, false) => Fit::when(held),
      (false, true) => Fit::Ends(Choice::Silent),
      (false, false) => Fit::when(unfit.is_none() && !lone),
    })
  }

  /// Whether the leaf `node` of `tree` is one a member that takes `base` takes: exactly, or by
  /// coercion too when not `exact`. The one table of the leaves a member takes.
  ///
  /// It asks the kind of a literal, and never its value: a number out of a member's range fits it,
  /// and is refused where the value is made. What stands before an enum value's name is asked in
  /// silence, and one that names no member enum fits none.
  fn fits_leaf(&mut self, node: u32, tree: RawTree, base: Base, exact: bool) -> Result<bool, Stop> {
    Ok(match (base, self.kind(node)) {
      (Base::Bool, RawKind::Boolean(_))
      | (Base::Char, RawKind::Char(_))
      | (Base::String, RawKind::String)
      | (Base::Bytes, RawKind::Bytes)
      | (Base::Id, RawKind::Id) => true,
      (Base::Int(range), RawKind::Int(IntSpelling { suffix_len, .. })) => {
        suffix_len == 0
          || (!range.non_zero
            && self.int_suffix(node, tree.source, suffix_len)
              == Some(IntPrimitive::new(range.signed, range.width)))
      }
      (Base::Float(FloatBase { single }), RawKind::Float(FloatSpelling { suffix, .. })) => {
        suffix.is_none_or(|suffix: FloatSuffixKind| single == (suffix == FloatSuffixKind::F32))
      }
      (Base::Enum(of), RawKind::Path(row)) => self.names_value(row, of, tree)?,
      (Base::Float(_), RawKind::Int(IntSpelling { suffix_len: 0, .. }))
      | (Base::Id, RawKind::Int(IntSpelling { suffix_len: 0, .. }) | RawKind::String)
      | (Base::Bytes, RawKind::String) => !exact,
      // A custom scalar keeps any literal, but none written in a block.
      (Base::Kept, _) => {
        let after = self
          .raw
          .nodes
          .get(node as usize)
          .map_or(node, |raw: &RawNode| raw.after);
        !exact && !self.raw.in_block(node) && self.raw.first_block_in(node, after).is_none()
      }
      _ => false,
    })
  }

  /// Whether the path at `row` of `tree` names a value of the enum `of`: its bare name, or behind a
  /// path that names `of`.
  fn names_value(&mut self, row: u32, of: DefId, tree: RawTree) -> Result<bool, Stop> {
    let Some(path) = self.raw.paths.get(row as usize).copied() else {
      return Ok(false);
    };
    let segments = self.raw.path_segments(path);
    let Some(&(name, _)) = segments.last() else {
      return Ok(false);
    };
    let bare = matches!(path.root, Root::Relative) && segments.len() == 1;
    if !self.members.contains_key(&(of, name)) {
      return Ok(false);
    }
    Ok(bare || self.enum_before(row, path, tree)? == Some(of))
  }

  /// The enum that the segments but the last of `path`, the path at `row` of `tree`, name, asked in
  /// silence the first time and kept: itself, or through an alias.
  fn enum_before(&mut self, row: u32, path: RawPath, tree: RawTree) -> Result<Option<DefId>, Stop> {
    if let Some(&kept) = self.choices.prefixes.get(&row) {
      return kept;
    }
    let found = match self.prefix_in_silence(path, tree) {
      Resolved::Def(def) => match self.builder.def_kind(def) {
        Some(DefKind::Enum) => Ok(Some(def)),
        Some(DefKind::Alias) => {
          let at = self.path_at(path, tree);
          self
            .bare_type(def, at, Door::Silent)
            .map(|ty: Option<TyId>| {
              ty.and_then(|ty: TyId| match self.builder.ty_shape(ty) {
                Some(Shape::Named(of)) if self.builder.def_kind(of) == Some(DefKind::Enum) => {
                  Some(of)
                }
                _ => None,
              })
            })
        }
        _ => Ok(None),
      },
      Resolved::Unresolved | Resolved::NonZero(_) | Resolved::Module(_) | Resolved::Param(_) => {
        Ok(None)
      }
    };
    self.choices.prefixes.insert(row, found);
    found
  }

  // ---- An operator's application ----------------------------------------------------------------

  /// What the expression `node`, as `read` reads it, comes to against `ty`, which takes `base`: it
  /// fits by its operands alone, exactly, and by coercion no more.
  fn fits_expr(
    &mut self,
    node: u32,
    read: TreeRead,
    ty: Option<TyId>,
    base: Base,
  ) -> Result<Fit, Stop> {
    Ok(match self.scan(node, read)? {
      Scan::Of(own) => Fit::when(ty.is_some_and(|ty: TyId| self.same_type(own, ty))),
      Scan::Like(category) => Fit::when(matches!(
        (category, base),
        (Category::Int, Base::Int(_))
          | (Category::Float, Base::Float(_))
          | (Category::Bool, Base::Bool)
      )),
      Scan::Disagree(disagree) => Fit::Ends(Choice::Disagree(disagree)),
      Scan::Nothing => Fit::Misses,
      Scan::Silent => Fit::Ends(Choice::Silent),
    })
  }

  /// What the operands of the expression `node`, as `read` reads it, say of its type: scanned the
  /// first time it is asked, and kept for every member that asks.
  fn scan(&mut self, node: u32, read: TreeRead) -> Result<Scan, Stop> {
    let key = NodeRead {
      node,
      env: self.env_at(node, read),
    };
    if let Some(&kept) = self.choices.scans.get(&key) {
      return Ok(kept);
    }
    let scan = self.scan_expr(node, read)?;
    self.choices.scans.insert(key, scan);
    Ok(scan)
  }

  /// What [`scan`](Self::scan) answers, the first time: each operand is read, from the left, a step
  /// each, but for what a shift shifts by, which is a `u32` of its own. A constant is an operand by
  /// its value, and says no type.
  fn scan_expr(&mut self, root: u32, read: TreeRead) -> Result<Scan, Stop> {
    let Some(tree) = self.raw_tree(read) else {
      return Ok(Scan::Silent);
    };
    let mut first: Option<TypedOperand> = None;
    let (mut int, mut float, mut boolean) = (false, false, false);
    // What an operator asks: a number, or an integer.
    let (mut number, mut integer) = (false, false);
    // Whether an operand is of no category, and whether one is not known.
    let (mut other, mut unknown) = (false, false);
    let mut stack: Vec<u32> = vec![root];
    while let Some(node) = stack.pop() {
      self.types.tick();
      if !self.charge(1) {
        return Err(Stop::Steps);
      }
      let Some(raw) = self.raw.nodes.get(node as usize).copied() else {
        return Ok(Scan::Silent);
      };
      let operand = node.saturating_add(1);
      let typed = match raw.kind {
        RawKind::Unary(row) => {
          let op = self
            .raw
            .unaries
            .get(row as usize)
            .map(|unary: &RawUnary| unary.op);
          number |= matches!(op, Some(UnaryOp::Neg));
          stack.push(operand);
          None
        }
        RawKind::Binary(row) => {
          let right = self
            .raw
            .nodes
            .get(operand as usize)
            .map_or(raw.after, |left: &RawNode| left.after);
          let op = self
            .raw
            .binaries
            .get(row as usize)
            .map(|binary: &RawBinary| binary.op);
          let shift = matches!(op, Some(BinaryOp::Shl | BinaryOp::Shr));
          match op {
            Some(BinaryOp::Add | BinaryOp::Sub | BinaryOp::Mul | BinaryOp::Div | BinaryOp::Rem) => {
              number = true;
            }
            Some(
              BinaryOp::Shl | BinaryOp::Shr | BinaryOp::BitAnd | BinaryOp::BitOr | BinaryOp::BitXor,
            )
            | None => integer = true,
          }
          if !shift && right < raw.after {
            stack.push(right);
          }
          stack.push(operand);
          None
        }
        RawKind::Int(IntSpelling { suffix_len: 0, .. }) => {
          int = true;
          None
        }
        RawKind::Float(FloatSpelling { suffix: None, .. }) => {
          float = true;
          None
        }
        RawKind::Boolean(_) => {
          boolean = true;
          None
        }
        RawKind::Int(_) | RawKind::Float(_) => {
          match self
            .literal_suffix(node, tree.source)
            .and_then(|primitive: Primitive| self.primitive_ty(primitive))
          {
            Some(ty) => Some(ty),
            // The platform has no such width, which lowering reported.
            None => {
              unknown = true;
              None
            }
          }
        }
        RawKind::Typed(head) => match self.operand_head(head, read) {
          OperandHead::Type(ty) => {
            let ty = self.builder.intern_nullness(ty, false);
            let base = self.named_base(ty, false)?;
            if base.and_then(ExprTarget::from_base).is_some() {
              Some(ty)
            } else {
              other = true;
              None
            }
          }
          OperandHead::NoType => {
            other = true;
            None
          }
          OperandHead::Said => {
            unknown = true;
            None
          }
          OperandHead::Stopped(stop) => return Err(stop),
        },
        RawKind::Path(_) if self.unknown_root(node) => {
          unknown = true;
          None
        }
        RawKind::Path(row) => {
          match self.lookup_constant(row, tree) {
            ConstantLookup::Found(constant) => match self.known_value(constant) {
              Some(ConstValKind::Scalar(Scalar::Int { .. })) => int = true,
              Some(ConstValKind::Scalar(Scalar::Float { .. })) => float = true,
              Some(ConstValKind::Scalar(Scalar::Bool(_))) => boolean = true,
              Some(_) => other = true,
              None => unknown = true,
            },
            ConstantLookup::Ambiguous(ambiguous) => {
              self.report_ambiguous_constant_once(row, ambiguous);
              return Ok(Scan::Silent);
            }
            ConstantLookup::NotConstant => other = true,
          }
          None
        }
        RawKind::Refused => {
          unknown = true;
          None
        }
        _ => {
          other = true;
          None
        }
      };
      let Some(ty) = typed else {
        continue;
      };
      let operand = TypedOperand { node, ty };
      match first {
        None => first = Some(operand),
        Some(one) if one.ty != ty => {
          return Ok(Scan::Disagree(Disagree {
            first: one,
            second: operand,
          }));
        }
        Some(_) => {}
      }
    }
    if let Some(TypedOperand { ty, .. }) = first {
      return Ok(Scan::Of(ty));
    }
    let known = int || float || boolean;
    Ok(if other {
      Scan::Nothing
    } else if unknown && !known {
      Scan::Silent
    } else if boolean {
      if int || float || number || integer {
        Scan::Nothing
      } else {
        Scan::Like(Category::Bool)
      }
    } else if float {
      if integer || (int && !self.types.options().integer_operands_in_floats()) {
        Scan::Nothing
      } else {
        Scan::Like(Category::Float)
      }
    } else if int {
      Scan::Like(Category::Int)
    } else {
      Scan::Nothing
    })
  }

  /// The type of `primitive`, nullable, when `core` materialised it.
  fn primitive_ty(&mut self, primitive: Primitive) -> Option<TyId> {
    let &(_, def) = self
      .primitives
      .iter()
      .find(|&&(found, _): &&(Primitive, DefId)| found == primitive)?;
    Some(self.builder.intern_named(def, &[], false))
  }

  // ---- What is said -----------------------------------------------------------------------------

  /// The first of the members of the union `ty` that fit, in order from `first` on, as many as a
  /// report names, and whether there are more.
  fn tied_types(&mut self, ty: TyId, first: u32) -> (Vec<TyId>, bool) {
    let union = self.builder.intern_nullness(ty, false);
    let mut types: Vec<TyId> = Vec::new();
    let Ok(flat) = self.flat(union) else {
      return (types, false);
    };
    let members = self.types.flat_members(flat);
    let mut next = Some(first);
    while let Some(&Tied { at, next: then }) =
      next.and_then(|at: u32| self.choices.tied.get(at as usize))
    {
      if types.len() == MAX_HELP_MEMBERS {
        return (types, true);
      }
      if let Some(member) = members.get(at as usize) {
        types.push(member.ty);
      }
      next = then;
    }
    (types, false)
  }

  /// The first members of the union `ty`, as a report names them.
  fn members_text(&mut self, ty: TyId) -> String {
    let union = self.builder.intern_nullness(ty, false);
    let Ok(flat) = self.flat(union) else {
      return String::new();
    };
    let members = self.types.flat_members(flat);
    let more = members.len() > MAX_HELP_MEMBERS;
    let types: Vec<TyId> = members
      .iter()
      .take(MAX_HELP_MEMBERS)
      .map(|member: &FlatMember| member.ty)
      .collect();
    self.types_text(&types, more)
  }

  /// `types`, each quoted, and an ellipsis when there are `more`.
  fn types_text(&self, types: &[TyId], more: bool) -> String {
    let mut text = String::new();
    for (index, &ty) in types.iter().enumerate() {
      if index > 0 {
        text.push_str(", ");
      }
      text.push_str(&format!("`{}`", self.expected_name(Some(ty))));
    }
    if more {
      text.push_str(", …");
    }
    text
  }

  /// The help of a value that is none of the members of the union `ty`.
  pub(super) fn no_member_help(&mut self, ty: TyId) -> String {
    let members = self.members_text(ty);
    format!(
      "a value of `{}` is one of its members: {members}",
      self.expected_name(Some(ty))
    )
  }

  /// The help of `node`, one of `tree`'s, that is a value of no member of the union `ty`: its
  /// members; or, for the path of one written where a tree leans on no type's default, where a
  /// member's name may stand alone.
  pub(super) fn unmatched_help(&mut self, node: u32, tree: RawTree, ty: TyId) -> String {
    if let RawKind::Path(row) = self.kind(node)
      && !tree.leans
      && let Ok(Some(NamedType { ty: written, .. })) = self.silent_type(row, tree)
      && let Ok(Stand::At(_)) = self.stands_in(written, ty)
    {
      let name = self.expected_name(Some(written));
      return format!(
        "a member's name stands alone, for its own default, only in the default of an output field \
         or of a definition: write `{name}(…)` or `{name} {{ … }}` here"
      );
    }
    self.no_member_help(ty)
  }

  /// Reports, at `at`, that `node`, one of `tree`'s, is a value of more than one member of a union,
  /// as `tie` says.
  pub(super) fn report_tie(&mut self, at: Location, node: u32, tree: RawTree, tie: Tie) {
    let Tie { union, first, .. } = tie;
    let (types, more) = self.tied_types(union, first);
    let message = format!(
      "this value is one of more than one member of `{}`: {}",
      self.expected_name(Some(union)),
      self.types_text(&types, more)
    );
    let help = self.tie_help(node, tree, &types);
    self.ambiguous(at, message, help);
  }

  /// Reports, at `at`, that `node`, the bare name `tie` says, is both a member's and an enum value's.
  pub(super) fn report_name_tie(&mut self, at: Location, node: u32, tie: NameTie) {
    let NameTie {
      union,
      member,
      of,
      name,
    } = tie;
    let message = format!(
      "`{}` names the member `{}` of `{}`, and a value of its member enum `{}`",
      Excerpt(self.builder.spelling(name)),
      self.expected_name(Some(member)),
      self.expected_name(Some(union)),
      Excerpt(self.builder.def_name(of))
    );
    let help = self.name_tie_help(node, tie);
    self.ambiguous(at, message, help);
  }

  /// How to say which `node`, the bare name `tie` says, is meant for: the member, or the enum's
  /// value.
  pub(super) fn name_tie_help(&self, node: u32, tie: NameTie) -> String {
    let NameTie {
      member, of, name, ..
    } = tie;
    let member = self.expected_name(Some(member));
    format!(
      "write `{}::{}` for the enum's value, or {} for a value of `{member}`",
      Excerpt(self.builder.def_name(of)),
      Excerpt(self.builder.spelling(name)),
      self.typed_text(node, &format!("{member} {{ … }}"))
    )
  }

  /// Reports `ambiguous-union-value` at `at`, saying `message` and `help`.
  fn ambiguous(&mut self, at: Location, message: String, help: String) {
    let kind = DiagnosticKind::AmbiguousUnionValue;
    self.reporter.report(
      Diagnostic::builder(kind.code(), at)
        .severity(kind.severity())
        .message(message)
        .primary_label(kind.title())
        .help(help)
        .build(),
    );
  }

  /// `form`, a typed form that may take the place of `node`, as a help quotes it: in a block where
  /// a definition's own default ends the item, since a name followed by `{` would begin the next.
  fn typed_text(&self, node: u32, form: &str) -> String {
    if self.ends_item(node) && !self.raw.in_block(node) {
      format!("`const {{ {form} }}`")
    } else {
      format!("`{form}`")
    }
  }

  /// How to say which of `types`, the first members of a union that `node`, one of `tree`'s, is a
  /// value of, it is.
  fn tie_help(&self, node: u32, tree: RawTree, types: &[TyId]) -> String {
    let Some(&first) = types.first() else {
      return String::from("write the member's type before the value");
    };
    let name = self.expected_name(Some(first));
    let def_of = |ty: TyId| match self.builder.ty_shape(ty) {
      Some(Shape::Named(def)) => Some(def),
      _ => None,
    };
    let kind_of = |ty: TyId| def_of(ty).and_then(|def: DefId| self.builder.def_kind(def));
    if self.constant_at(node, tree).is_some() {
      return format!(
        "declare the constant with a member's own type, such as `{name}`, or write the value here \
         with the member's type before it"
      );
    }
    let block = self.raw.in_block(node);
    let kind = self.kind(node);
    let written = |ty: Option<DefId>| types.iter().any(|&tied: &TyId| def_of(tied) == ty);
    let form = |inner: &str| self.typed_text(node, &format!("{name}({inner})"));
    let value = Excerpt(self.literal_written(node, tree.source));
    // What may stand after a number, or after an operand of an expression.
    let suffix = types.iter().copied().find_map(|ty: TyId| {
      let primitive = def_of(ty).and_then(|def: DefId| self.primitive(def))?;
      let takes = match (kind, primitive) {
        (RawKind::Int(_), Primitive::Int(_))
        | (RawKind::Float(_), Primitive::F32 | Primitive::F64) => true,
        (RawKind::Unary(_) | RawKind::Binary(_), primitive) => {
          !matches!(primitive, Primitive::Bool | Primitive::Char)
        }
        _ => false,
      };
      takes.then(|| self.expected_name(Some(ty)))
    });
    if let Some(suffix) = suffix {
      return match kind {
        RawKind::Int(_) | RawKind::Float(_) => format!(
          "write the number's type after it, `{value}{suffix}`, or a member's type before it, such \
           as {}",
          form("…")
        ),
        _ => format!(
          "write the type of an operand after it, `{suffix}` among them, or a member's type before \
           the value, such as {}",
          form("…")
        ),
      };
    }
    match kind {
      RawKind::Path(_)
        if types
          .iter()
          .all(|&ty: &TyId| kind_of(ty) == Some(DefKind::Enum)) =>
      {
        format!("write the enum before its value, such as `{name}::{value}`")
      }
      RawKind::Object(_) | RawKind::TypedObject(_) => format!(
        "write the member's type before the object, such as {}",
        self.typed_text(node, &format!("{name} {{ … }}"))
      ),
      RawKind::List
        if types
          .iter()
          .all(|&ty: &TyId| matches!(self.builder.ty_shape(ty), Some(Shape::List(_)))) =>
      {
        format!(
          "give the list's type a name, such as `type Items = {name}`, and write it before the \
           list, as {} does",
          self.typed_text(node, "Items([…])")
        )
      }
      RawKind::String
        if (self.builtins.id.is_some() && written(self.builtins.id))
          || (self.builtins.bytes.is_some() && written(self.builtins.bytes)) =>
      {
        String::from(if block {
          "write `i\"…\"` for an `id`, or `b\"…\"` for `bytes`"
        } else {
          "write the member's type before the string, `ID(\"…\")` or `bytes(\"…\")`; in a block, \
           `i\"…\"` and `b\"…\"` are one of each"
        })
      }
      _ if block
        && types
          .iter()
          .all(|&ty: &TyId| kind_of(ty) == Some(DefKind::Scalar)) =>
      {
        format!(
          "write a member's type before the value, such as {}; a custom scalar takes no literal in \
           a block, and is named there by a constant of its type",
          form("…")
        )
      }
      _ => format!(
        "write a member's type before the value, such as {}",
        form("…")
      ),
    }
  }

  /// The help of a value that a use's type arguments make one of more than one member of a union:
  /// `node`, one of `tree`'s, as `tie` says.
  pub(super) fn tied_help(&mut self, node: u32, tree: RawTree, tie: Tie) -> String {
    let Tie { union, first, .. } = tie;
    let (types, more) = self.tied_types(union, first);
    format!(
      "it is a value of more than one member of `{}`, {}: {}",
      self.expected_name(Some(union)),
      self.types_text(&types, more),
      self.tie_help(node, tree, &types)
    )
  }

  /// Reports the second of two operands of one expression of the source `source` that say
  /// two types, labelled at the first.
  pub(super) fn report_disagree(&mut self, source: u32, disagree: Disagree) {
    let Disagree { first, second } = disagree;
    let place = |operand: TypedOperand| {
      self
        .raw
        .nodes
        .get(operand.node as usize)
        .map_or(Location::entire(source), |raw: &RawNode| {
          Location::new(source, raw.span)
        })
    };
    let (one, at) = (place(first), place(second));
    let first = self.expected_name(Some(first.ty));
    let second = self.expected_name(Some(second.ty));
    let kind = DiagnosticKind::InvalidOperand;
    self.reporter.report(
      Diagnostic::builder(kind.code(), at)
        .severity(kind.severity())
        .message(format!(
          "this operand is of the type `{second}`, and another of the same expression of `{first}`"
        ))
        .primary_label(kind.title())
        .label(one, format!("this operand is of the type `{first}`"))
        .help("the operands of one expression are of one type: write the same for both")
        .build(),
    );
  }
}
