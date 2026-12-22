//! The type services: what deriving a type needs, and the budgets the phases after lowering spend
//! on types, owned by one value for the whole analysis.
//!
//! The instantiation phase types every occurrence with them, fills what a use leaves out and judges
//! every written instantiation's bounds; each phase after it borrows the same value. So a type any
//! of them derives is completed as an occurrence's type is, its depth checked against
//! `Limits::max_generic_depth` and its instantiation counted toward `Limits::max_instantiations`,
//! a count kept for the whole analysis; a type's non-null form is made once; and what a budget has
//! spent stays spent. The built-in library's types are neither checked nor counted.
//!
//! Each budget counts one thing: `Limits::max_substitutions` the filling of the type arguments a
//! use leaves out, and `Limits::max_bound_steps` the judging of bounds. The rebuild, which puts an
//! instantiation's arguments in place of its definition's type parameters in a type that names
//! them, charges the budget its caller passes, so each phase pays for its rebuilds from its own.
//!
//! Which generic definitions grow is one fact, found once, after instantiation, by [`grow`], which
//! marks each on the model: the `growth` graph, the one `UnboundedInstantiation` builds, but over
//! the types that values write too, whose occurrences the finished model keeps for the values it
//! holds alone. Every phase after instantiation reads the mark, and `Def::grows` answers it.
//!
//! What a union is, whether it contains itself and what its members refuse, is found once too,
//! right after, by [`relate`], which keeps it on the model as [`UnionFacts`]. What one flattens to
//! is found when a phase asks, by `Types::flat`, which that phase's budget pays for, and is kept
//! here.
//!
//! What each written instantiation derives through the definitions that do not grow is the
//! `closure`, which coercion builds once its walk has ended, paying for its rebuilds from
//! `Limits::max_value_steps`, and keeps here for the implementation check, which judges the same
//! derived instantiations and reports them at the same written occurrences. What the occurrences of
//! type aliases make, which coercion lists before its walk, is kept here for it too.
//!
//! Every phase that shares these services says a `resource-limit` once for each written occurrence
//! and kind of limit, whichever phase or path meets it there first, as `say_limit` keeps them: each
//! phase's step budget is a kind of its own, `Limits::max_values` another, and a limit on types,
//! which every phase shares, one kind across the phases.
//!
//! They also carry the analysis's limits and options for the phases after lowering, which read
//! them through `Types::limits` and `Types::options` and keep no copy of their own.

use std::{
  collections::{BTreeMap, BTreeSet},
  vec::Vec,
};

use tokora::{SimpleSpan, diagnostic::Location};

use crate::graphqlx::{
  id::{DefId, TyId},
  limits::Limits,
  model::{ModelBuilder, Shape, TypeParamRef},
  options::Options,
  positions::{Expansions, PathType, PathUse},
  raw::RawValues,
  rules::Meanings,
  source::SourceMap,
};

use unions::{Flats, UnionFacts};

pub(crate) mod closure;
pub(crate) mod growth;
pub(crate) mod unions;

/// Marks each definition of `builder` that grows, once instantiation has typed every occurrence
/// and completed every application: one of its type parameters reaches itself, through the
/// positions a copy of an instantiation needs, with a type argument that wraps what it was given.
/// The graph is read off the model as instantiation left it, which holds everything it reads; off
/// `values`, which tells the types that each definition's values write; and off `sources` and
/// `meanings`, which tell the contributions and the applications the orphan rule refuses, which
/// grow nothing: the model's built-ins answer nothing until it is finished.
///
/// A graph too large to number in a `u32`, which only a model of tens of gigabytes holds, marks
/// nothing: what a derived instantiation costs is then bounded by the limits alone, as it is
/// everywhere.
pub(crate) fn grow(
  builder: &mut ModelBuilder,
  sources: &SourceMap,
  meanings: Meanings,
  values: &RawValues<'_>,
) {
  let Ok(grown) = growth::grown(builder.so_far(), sources, meanings, Some(values), false) else {
    return;
  };
  for def in grown.defs {
    builder.set_grows(def);
  }
}

/// Finds what each union of `builder` is, whose files `sources` holds, once instantiation has typed
/// every occurrence, and keeps it on the model: [`UnionFacts`], which every phase and rule after it
/// reads.
pub(crate) fn relate(builder: &mut ModelBuilder, sources: &SourceMap) {
  let facts = UnionFacts::of(builder.so_far(), sources);
  builder.set_unions(facts);
}

/// A type being walked, with the index of the next of its children to look at: a walk's stack
/// holds them, in the type services and in the positions.
#[derive(Clone, Copy)]
pub(crate) struct TyCursor {
  /// The type.
  pub(crate) ty: TyId,
  /// The index of the next of its arguments, or of its element, to look at.
  pub(crate) next: u32,
}

/// A budget of steps: the most it may spend, and what it has spent.
pub(crate) struct Counter {
  max: u32,
  spent: u32,
}

impl Counter {
  /// A budget of `max` steps, none of them spent.
  pub(crate) const fn new(max: u32) -> Self {
    Self { max, spent: 0 }
  }

  /// Spends `steps`, all of them or none: `false`, with nothing spent, when the budget cannot pay
  /// them.
  pub(crate) fn charge(&mut self, steps: u32) -> bool {
    match self.spent.checked_add(steps) {
      Some(spent) if spent <= self.max => {
        self.spent = spent;
        true
      }
      _ => false,
    }
  }

  /// Spends `steps` that a routine counted out of what the budget had left, which are never more
  /// than that.
  pub(crate) fn take(&mut self, steps: u32) {
    debug_assert!(
      steps <= self.left(),
      "a routine takes no more steps than the budget has left"
    );
    self.spent = self.spent.saturating_add(steps);
  }

  /// How many steps the budget has left.
  pub(crate) const fn left(&self) -> u32 {
    self.max.saturating_sub(self.spent)
  }

  /// The most the budget may spend.
  pub(crate) const fn max(&self) -> u32 {
    self.max
  }

  /// How many steps the budget has spent.
  #[cfg(feature = "test-support")]
  pub(crate) const fn spent(&self) -> u32 {
    self.spent
  }
}

/// The limit a type passed, which its report names.
#[derive(Clone, Copy, PartialEq, Eq, PartialOrd, Ord)]
pub(crate) enum Limit {
  /// `Limits::max_generic_depth`.
  Depth,
  /// `Limits::max_instantiations`.
  Instantiations,
  /// `Limits::max_substitutions`.
  Substitutions,
}

/// What stopped a rebuild, or the judging that asked for one.
#[derive(Clone, Copy)]
pub(crate) enum Stop {
  /// The budget it charges.
  Steps,
  /// A type it would derive passes this limit.
  Built(Limit),
}

impl Stop {
  /// The kind of `resource-limit` this stop is, met by a phase whose steps are `steps`.
  pub(crate) const fn spent(self, steps: Spent) -> Spent {
    match self {
      Self::Steps => steps,
      Self::Built(limit) => Spent::Built(limit),
    }
  }
}

/// A kind of `resource-limit`: the step budget of the phase that ran out of it, each phase's its
/// own, `Limits::max_values`, or a limit on the types a phase builds or derives, which every phase
/// shares.
#[derive(Clone, Copy, PartialEq, Eq, PartialOrd, Ord)]
pub(crate) enum Spent {
  /// `Limits::max_bound_steps`, the judging of bounds.
  Bounds,
  /// `Limits::max_value_steps`, the steps coercion spends on values.
  ValueSteps,
  /// `Limits::max_values`, what coercion's lists and copies find left of it. Lowering, which runs
  /// before these services, says its own once at each written value it refuses; coercion says this
  /// kind at an application's path, an object literal or a lone value it makes, and makes a value
  /// lowering refused one unresolved value and says nothing of it: the two never meet at one place.
  Values,
  /// `Limits::max_expression_steps`, the steps coercion spends evaluating operators.
  ExpressionSteps,
  /// `Limits::max_implementation_steps`, the implementation check's.
  Implementation,
  /// A limit on the types a phase builds or derives.
  Built(Limit),
}

/// Where a rebuild reads a definition's type arguments from.
#[derive(Clone, Copy)]
enum RebuildArgs<'a> {
  /// The arguments of an instantiation interned in the model.
  Ty(TyId),
  /// A slice of complete type arguments (a type alias's).
  Slice(&'a [TyId]),
}

/// The type services, and the budgets they spend: one for the whole analysis, borrowed by each
/// phase after lowering in turn.
pub(crate) struct Types {
  /// The analysis's limits.
  limits: Limits,
  /// The analysis's options, which coercion reads.
  options: Options,
  /// `Limits::max_substitutions`: the filling of the type arguments a use leaves out.
  pub(crate) substitutions: Counter,
  /// `Limits::max_bound_steps`: the judging of bounds.
  pub(crate) bound_steps: Counter,
  /// The routines that derive a type, and what they keep.
  pub(crate) derived: Derived,
  /// What each written instantiation derives: built by coercion, read by the implementation check.
  pub(crate) closure: closure::Closure,
  /// The unions flattened, each once, whichever phase asked first.
  flats: Flats,
  /// What the occurrences of type aliases make: listed by coercion, taken by the implementation
  /// check.
  pub(crate) expansions: Expansions,
  /// The instantiations that bare paths make where they stand for an interface's value or a union's:
  /// written there, though no occurrence of the table is.
  pub(crate) path_types: Vec<PathType>,
  /// Those paths.
  pub(crate) path_uses: Vec<PathUse>,
  /// Saved instantiation and bound-checking caches for a definition that a value names with no type
  /// argument; `None` when the program declares no alias and no value leans on types' defaults.
  pub(crate) bare_aliases: Option<crate::graphqlx::instantiate::BareAliases>,
  /// Each `resource-limit` reported, by where it is and its kind: one is said for each written
  /// occurrence and kind, whichever phase meets it there first, and whichever path, a written type,
  /// its bounds, a value, a copy, the closure or a comparison.
  said: BTreeSet<(Spot, Spent)>,
  /// How many turns the loops that read values under a type have made, as [`tick`](Self::tick)
  /// counts them.
  #[cfg(feature = "test-support")]
  pub(crate) work: u64,
  /// What coercion spent of its budgets.
  #[cfg(feature = "test-support")]
  pub(crate) spent: super::test_support::Spent,
}

/// Where a report is written: its source, and where its span starts and ends.
type Spot = (u32, usize, usize);

/// The spot of `at`; `None` for a whole source, which is no written occurrence, and whose reports
/// are each said.
fn spot(at: Location) -> Option<Spot> {
  at.span()
    .map(|span: SimpleSpan| (at.source(), span.start(), span.end()))
}

impl Types {
  /// The services of an analysis run within `limits` and under `options`, with nothing spent and
  /// nothing derived.
  pub(crate) fn new(limits: Limits, options: Options) -> Self {
    Self {
      limits,
      options,
      substitutions: Counter::new(limits.max_substitutions()),
      bound_steps: Counter::new(limits.max_bound_steps()),
      closure: closure::Closure::default(),
      flats: Flats::default(),
      expansions: Expansions::default(),
      path_types: Vec::new(),
      path_uses: Vec::new(),
      bare_aliases: None,
      said: BTreeSet::new(),
      #[cfg(feature = "test-support")]
      work: 0,
      #[cfg(feature = "test-support")]
      spent: super::test_support::Spent::default(),
      derived: Derived {
        max_depth: limits.max_generic_depth(),
        max_instantiations: limits.max_instantiations(),
        counted: 0,
        non_null: BTreeMap::new(),
        unresolved: None,
        slots: Vec::new(),
        rebuilt: BTreeMap::new(),
        frames: Vec::new(),
      },
    }
  }

  /// Counts one turn of a loop that reads values under a type: what a test holds to a multiple of
  /// what a program writes, since a budget says what was paid for and not what was done. Nothing in
  /// a build that ships.
  #[inline]
  pub(crate) fn tick(&mut self) {
    #[cfg(feature = "test-support")]
    {
      self.work = self.work.saturating_add(1);
    }
  }

  /// The analysis's limits.
  pub(crate) const fn limits(&self) -> &Limits {
    &self.limits
  }

  /// The analysis's options, which coercion reads.
  pub(crate) const fn options(&self) -> &Options {
    &self.options
  }

  /// Whether a `resource-limit` of the kind `spent` is still to be said at `at`, which this marks
  /// said: one for each written occurrence and kind, and each at a whole source.
  pub(crate) fn say_limit(&mut self, at: Location, spent: Spent) -> bool {
    spot(at).is_none_or(|written: Spot| self.said.insert((written, spent)))
  }

  /// Whether a `resource-limit` of the kind `spent` was said at `at`.
  pub(crate) fn limit_said(&self, at: Location, spent: Spent) -> bool {
    spot(at).is_some_and(|written: Spot| self.said.contains(&(written, spent)))
  }
}

/// The routines that derive a type, and what they keep from one type to the next.
pub(crate) struct Derived {
  /// `Limits::max_generic_depth`.
  max_depth: u32,
  /// `Limits::max_instantiations`.
  max_instantiations: u32,
  /// The instantiations of generic definitions interned outside the built-in library.
  counted: u32,
  /// Each type's non-null form, once made: every non-null occurrence, non-null parameter read from
  /// a slot, collection key and rebuilt non-null node asks through it, so a type's arguments are
  /// read once for it.
  non_null: BTreeMap<TyId, TyId>,
  /// The one unresolved type, once interned.
  unresolved: Option<TyId>,
  /// The slots of the type being completed, which `instantiation` reads: one buffer for every
  /// type.
  pub(crate) slots: Vec<TyId>,
  /// While one type is rebuilt: each open node of it rebuilt, with what it became. Keyed by the
  /// node, which the rebuild looks up for each child it meets; cleared for each type.
  rebuilt: BTreeMap<TyId, TyId>,
  /// While one type is rebuilt: the nodes being rebuilt, each with its next child to look at.
  frames: Vec<TyCursor>,
}

impl Derived {
  /// The nullable named type of `def` with the slots `slots` holds, one level deeper than its
  /// deepest slot: one interned already, or one more instantiation, counted, when the limits admit
  /// it. When `library`, for the built-in library, it is neither checked nor counted.
  pub(crate) fn instantiation(
    &mut self,
    builder: &mut ModelBuilder,
    library: bool,
    def: DefId,
  ) -> Result<TyId, Limit> {
    let mut depth: u32 = 0;
    for slot in &self.slots {
      depth = depth.max(builder.ty_depth(*slot).saturating_add(1));
    }
    if !library && depth > self.max_depth {
      return Err(Limit::Depth);
    }
    if let Some(found) = builder.find_named(def, &self.slots, false) {
      return Ok(found);
    }
    if !library {
      if self.counted >= self.max_instantiations {
        return Err(Limit::Instantiations);
      }
      self.counted = self.counted.saturating_add(1);
    }
    Ok(builder.intern_named(def, &self.slots, false))
  }

  /// `ty`'s non-null form, made the first time it is asked for and remembered.
  pub(crate) fn non_null_of(&mut self, builder: &mut ModelBuilder, ty: TyId) -> TyId {
    if let Some(&made) = self.non_null.get(&ty) {
      return made;
    }
    let made = builder.intern_nullness(ty, true);
    self.non_null.insert(ty, made);
    made
  }

  /// The one unresolved type, interned the first time it is needed.
  pub(crate) fn unresolved(&mut self, builder: &mut ModelBuilder) -> TyId {
    if let Some(ty) = self.unresolved {
      return ty;
    }
    let ty = builder.intern_unresolved();
    self.unresolved = Some(ty);
    ty
  }

  /// The one unresolved type, when it is interned already: what holds it is unresolved too.
  pub(crate) const fn interned_unresolved(&self) -> Option<TyId> {
    self.unresolved
  }

  /// `open`, a type that names type parameters of `def`, with the arguments of `ty`, an
  /// instantiation of `def`, in place of them, each as it is: interned, a node's arguments or
  /// element before it, each distinct node of `open` once, completed as an occurrence's type is.
  /// `steps` pays one step for the root, and one for each argument or element of a node rebuilt,
  /// as it is looked at; `library` says that the type is the built-in library's.
  ///
  /// `Err` when `steps`, or a limit on what it derives, stopped it; `Ok(None)` for a type parameter
  /// of another definition, and for a node that cannot be rebuilt.
  pub(crate) fn rebuild(
    &mut self,
    builder: &mut ModelBuilder,
    steps: &mut Counter,
    library: bool,
    open: TyId,
    ty: TyId,
    def: DefId,
  ) -> Result<Option<TyId>, Stop> {
    self.rebuild_under(builder, steps, library, open, RebuildArgs::Ty(ty), def)
  }

  /// Like [`rebuild`](Self::rebuild), with `args` in place of `def`'s type parameters directly:
  /// used when judging a type alias's bounds, whose expansion is no named type of the alias.
  pub(crate) fn rebuild_with_args(
    &mut self,
    builder: &mut ModelBuilder,
    steps: &mut Counter,
    library: bool,
    open: TyId,
    args: &[TyId],
    def: DefId,
  ) -> Result<Option<TyId>, Stop> {
    self.rebuild_under(builder, steps, library, open, RebuildArgs::Slice(args), def)
  }

  fn rebuild_under(
    &mut self,
    builder: &mut ModelBuilder,
    steps: &mut Counter,
    library: bool,
    open: TyId,
    args: RebuildArgs<'_>,
    def: DefId,
  ) -> Result<Option<TyId>, Stop> {
    self.rebuilt.clear();
    self.frames.clear();
    if !steps.charge(1) {
      return Err(Stop::Steps);
    }
    self.frames.push(TyCursor { ty: open, next: 0 });
    while let Some(&TyCursor { ty: node, next }) = self.frames.last() {
      let child = match builder.ty_shape(node) {
        Some(Shape::Named(_)) => builder.ty_args(node).get(next as usize).copied(),
        Some(Shape::List(element)) => (next == 0).then_some(element),
        Some(Shape::Param(_) | Shape::Unresolved) | None => None,
      };
      if let Some(child) = child {
        if let Some(frame) = self.frames.last_mut() {
          frame.next = next.saturating_add(1);
        }
        // Looked at, whether it is closed, rebuilt already or still to do.
        if !steps.charge(1) {
          return Err(Stop::Steps);
        }
        if !builder.ty_closed(child) && !self.rebuilt.contains_key(&child) {
          self.frames.push(TyCursor { ty: child, next: 0 });
        }
        continue;
      }
      self.frames.pop();
      let Some(made) = self.rebuilt_node(builder, library, node, args, def)? else {
        return Ok(None);
      };
      if self.frames.is_empty() {
        return Ok(Some(made));
      }
      self.rebuilt.insert(node, made);
    }
    Ok(None)
  }

  /// What `node`, an open node of a type that names `def`'s type parameters, whose arguments or
  /// element `rebuilt` holds already, becomes with `args` in place of them.
  fn rebuilt_node(
    &mut self,
    builder: &mut ModelBuilder,
    library: bool,
    node: TyId,
    args: RebuildArgs<'_>,
    def: DefId,
  ) -> Result<Option<TyId>, Stop> {
    let non_null = builder.ty_non_null(node);
    match builder.ty_shape(node) {
      // The argument for the parameter, as it is, its `!` included; written `T!`, its non-null
      // form, which a collection's key, already non-null, is.
      Some(Shape::Param(TypeParamRef { def: owner, index })) => {
        debug_assert!(
          owner == def,
          "a type is rebuilt under the arguments of the definition whose parameters it names"
        );
        if owner != def {
          return Ok(None);
        }
        let argument = match args {
          RebuildArgs::Ty(ty) => builder.ty_args(ty).get(index as usize).copied(),
          RebuildArgs::Slice(slice) => slice.get(index as usize).copied(),
        };
        let Some(argument) = argument else {
          return Ok(None);
        };
        Ok(Some(if non_null {
          self.non_null_of(builder, argument)
        } else {
          argument
        }))
      }
      Some(Shape::List(element)) => {
        let element = if builder.ty_closed(element) {
          element
        } else {
          match self.rebuilt.get(&element) {
            Some(&made) => made,
            None => return Ok(None),
          }
        };
        let depth = builder.ty_depth(element).saturating_add(1);
        if !library && depth > self.max_depth {
          return Err(Stop::Built(Limit::Depth));
        }
        Ok(Some(builder.intern_list(element, non_null)))
      }
      // Completed as an occurrence's type is from its slots, and recorded as no instantiation:
      // the program does not write it.
      Some(Shape::Named(named)) => {
        self.slots.clear();
        let args: &[TyId] = builder.ty_args(node);
        for &arg in args {
          let slot = if builder.ty_closed(arg) {
            arg
          } else {
            match self.rebuilt.get(&arg) {
              Some(&made) => made,
              None => return Ok(None),
            }
          };
          self.slots.push(slot);
        }
        let nullable = self
          .instantiation(builder, library, named)
          .map_err(Stop::Built)?;
        Ok(Some(if non_null {
          self.non_null_of(builder, nullable)
        } else {
          nullable
        }))
      }
      Some(Shape::Unresolved) | None => Ok(None),
    }
  }
}
