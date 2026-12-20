//! Implementation: the phase after binding, which checks what each definition says it is with its
//! `implements` entries, and a union with its members.
//!
//! It reads no document, writes no row of the model and no text, and interns no name: it reads
//! the rows the phases before it wrote, through the builder, interns the types it reads under type
//! arguments through the rebuild alone, and reports.
//!
//! # What a definition is, here
//!
//! What its own package writes: the package that wrote the definition. An `implements` entry and a
//! union member are read when that package wrote them, in the definition or in one of its own
//! extensions, wherever the file. What another package writes into a definition is the orphan
//! rule's mistake, and is passed by here, for the definition checked and for every interface the
//! check reads. An entry or a member whose type is the unresolved type is passed by everywhere:
//! the resolver reported it.
//!
//! # What is checked
//!
//! Each definition, in id order. An `implements` entry of a type an earlier entry of the
//! definition has is `smear::schema::duplicate-implements-interface`, at it, with a label at the
//! first of that type, and so is every later one: `implements I & I & I` is two. A union's member of
//! a type an earlier member has is `smear::schema::duplicate-union-member`, likewise. Two entries
//! are told apart by their types, so `Cmp<Int>` and `Cmp<String>` are two, and an unresolved one is
//! compared with nothing.
//!
//! Then its roots, each entry, in order, whose type is a named type of an interface that is not
//! the definition itself, and of a marker when the definition is no object and no interface, the
//! first of its type: `implements I & I` checks `I` once. What an entry names besides is another
//! rule's: an object or a type parameter, refused by the rules on `implements` entries; a
//! non-marker on a scalar, an enum, an input object or a union, `marker-misuse`'s; the definition
//! itself, the rule on interfaces that implement themselves.
//!
//! For each root, every interface the root's interface implements must be one of the definition's
//! own entries too, compared as a type: the interface's own entries, each with the root's type
//! arguments in place of the interface's type parameters. One that is not is
//! `smear::schema::missing-transitive-interface`, at the root's entry, with a label at the entry
//! that implements it, and what it implements is owed in turn: its definition's entries are read
//! under its arguments, once for each definition the check of one definition reaches. So
//! `D <- C <- B <- A`, each implementing its parent alone, is three reports, as in the schema
//! builder, and a ring of definitions that grows its arguments ends at once. An interface the
//! definition is found to miss is reported once, through whichever root reaches it first; one that
//! is the definition itself is the self-implementing rule's, and passed by; and a definition that
//! is no object and no interface owes the markers alone. With `interface Ord<X> implements
//! Comparable<X>`, `type Lazy implements Ord<Lazy>` must write `Comparable<Lazy>` too.
//!
//! Then, when the definition is an object or an interface and the root's interface no marker,
//! whose fields are `marker-misuse`'s, each field the interface's own package writes, in order, a
//! field written twice checked twice:
//!
//! - the definition declares a field of its name, the first of its own fields of that name, or it
//!   is `smear::schema::missing-interface-field`, at the root's entry, labelled at the interface's
//!   field;
//! - that field's type is a subtype of the interface's field's type under the root's arguments,
//!   as the `subtype` module says, covariant through lists, non-null and type arguments, or it is
//!   `smear::schema::invalid-interface-field-type`, at the field's name;
//! - a deprecated field implements a deprecated one, told by what its applications resolved to,
//!   `core`'s `@deprecated` or the root package's own that replaces it, or it is
//!   `smear::schema::interface-field-not-deprecated`, at the field's name, labelled at the
//!   interface's;
//! - each argument of the interface's field, in order, is taken by the first of the field's
//!   arguments of its name, or it is `smear::schema::missing-interface-field-argument`, at the
//!   field's name, labelled at the interface's argument; with exactly the interface's argument's
//!   type under the root's arguments, its `!` included, or it is
//!   `smear::schema::invalid-interface-field-argument-type`, at the argument's name;
//! - and each argument of the field the interface's field does not declare is not required, or it
//!   is `smear::schema::unexpected-required-argument`, at its name, labelled at the interface's
//!   field. Required is written non-null with no default, as GraphQL reads it: an argument typed
//!   by the definition's own type parameter, bare and written nullable, with no default, is not,
//!   here, and each instantiation the program writes is judged for what it makes of it, as the
//!   section on what an instantiation makes required says.
//!
//! Each is judged whatever the others found, in the schema builder's order. A generic definition is
//! judged once, where it is written: a type parameter is a subtype of itself and of its bounds
//! alone.
//!
//! # Duplicates under type arguments
//!
//! Last, every type occurrence, in id order, of a definition that is listed: whose own entries,
//! or, for a union, own members, include a type that names its type parameters, so that an
//! instantiation can make two of them one type. Its distinct written entries, each the first of
//! its type, are read under the occurrence's type's arguments, and so are its distinct members:
//! two that meet there are `smear::schema::duplicate-implements-interface`, or
//! `smear::schema::duplicate-union-member`, at the occurrence, labelled at the two, at most one of
//! each for an occurrence. `Either<User, User>` of `union Either<A, B> = A | B` is one. An open
//! occurrence is judged too: `Pair<X, X>` inside a definition of `X` has two entries of one type
//! whatever `X` stands for. A written duplicate was reported where it is written, and is not
//! again. Each type is judged once, its two nullnesses sharing one verdict, and a verdict a limit
//! stopped is `resource-limit` at each occurrence of it, but where the same kind of limit was said
//! already, at an entry a definition's check stopped at for that limit among them.
//!
//! # What an instantiation makes required
//!
//! With those occurrences, each occurrence of a definition one of whose fields adds such an
//! argument: one whose type gives the argument's type parameter a non-null type makes the
//! argument required, and is `smear::schema::unexpected-required-argument` at the occurrence,
//! labelled at the argument and at the interface's field, at most once for an occurrence.
//! `Page<Int!>` of `type Page<T> implements Paged { items(after: T): [Int] }` is one, and so is
//! `Page` of `type Page<T = Int!>`, whose default makes it so. Each type is judged once, a step
//! for each such argument it looks at, and one a limit stopped is `resource-limit` at each
//! occurrence of it.
//!
//! # Derived instantiations
//!
//! Last, each instantiation the closure coercion built derives from a written one, through the
//! definitions that do not grow, is judged for both, by the same verdicts, as the `derived` module
//! says: `Outer<Int!>` of `type Outer<U> { p: Page<U> }` derives a `Page<Int!>` that no occurrence
//! writes, which makes `after` required, and `unexpected-required-argument` is at `Outer<Int!>`,
//! labelled at `Page<U>`, the type that derives it. Each occurrence of a written instantiation, and
//! each application, whose own verdict holds reports the first derived instantiation that fails. A
//! derived instantiation of a definition that grows is not judged, nor what only it derives.
//!
//! Every `resource-limit` is said once for each written occurrence and kind of limit, whichever
//! phase or path meets it there first, as the type services keep them: this check's steps are a
//! kind of their own, and a limit on types one kind with coercion's, so a type coercion could not
//! build at an occurrence, which it said, is not said there again by any of this check's paths.
//!
//! # What it costs, and what bounds it
//!
//! A definition's own entries and members are written, and each is read once: one scan of the
//! shared kernel, or one sort when the list is wide, finds the duplicates and the roots. Every
//! other step is paid from `Limits::max_implementation_steps`, a budget of its own, since the
//! check is needed on every accepted program and costs it the square of a definition's entries:
//! each entry looked at of an interface the check reads, whoever wrote it; each field of an
//! interface looked at, and each argument of it or of the field that implements it; each pair of
//! types the relation looks at, one answered before included,
//! and each entry, bound and member it looks at to answer one; each distinct written entry and
//! member a verdict reads; each argument a field adds that a written or a derived instantiation's
//! type is read for, once for each type; and each node of a type rebuilt under an entry's
//! arguments, a rebuild remembered by the type and the arguments' named type costing nothing
//! more. A listed
//! definition's own entries and members are read once, when an occurrence first asks about it,
//! and a verdict looked up costs nothing. On a program the check accepts, each root costs its interface's entries
//! and its fields, and no more. The definition's own fields are indexed by name once, at its first
//! root whose fields are compared, each field's arguments once for the phase, and whether a field
//! is deprecated is read once. What a rebuild derives is checked against `Limits::max_generic_depth` and
//! counted toward `Limits::max_instantiations`; nothing draws on `Limits::max_substitutions` or
//! `Limits::max_bound_steps`. A check a limit stops is `resource-limit` once, at the root it was
//! checking, naming the limit, and nothing more is said of that definition.
//!
//! No step recurses: the interfaces still to read are an explicit stack. Each table is keyed by
//! ids, and the walk reads definitions and entries in id order, so no id and no diagnostic depends
//! on the order of the files or the dependencies.

use std::{
  collections::{BTreeMap, BTreeSet},
  format,
  string::String,
  vec,
  vec::Vec,
};

use crate::kernel::duplicates::Duplicates;
use tokora::diagnostic::Location;

use super::{
  builtin::{CORE, DIRECTIVE},
  code::{DiagnosticKind, schema},
  declare::Declarations,
  diagnostic::{Diagnostic, DiagnosticBuilder, Excerpt, Reporter},
  id::{ApplicationId, DefId, MemberId, PackageId, PoolRange, Sym, TyId, TypeExprId, dense},
  instantiate::{binding, own_package},
  model::{
    Applied, DefKind, ModelBuilder, Occurrence, Resolution, Shape, TypeParamRef, Written,
    WrittenParam,
  },
  source::SourceMap,
  types::{Counter, Limit, Spent, Stop, Types},
};

use subtype::{Alternative, Answer, Frame, TyPair};

mod derived;
mod subtype;

/// Checks what each definition `builder` holds says it is, whose declarations are `declarations`
/// and whose sources `sources` numbers, with the type services of `types`, reporting into
/// `reporter`: that no two of its `implements` entries, nor of a union's members, are one type, as
/// written or under the type arguments of an instantiation the program writes or derives; that it
/// implements what the interfaces it implements implement; and that an object or an interface
/// declares their fields, with their arguments. The closure of derived instantiations is read from
/// `types`, where coercion left it, and dropped.
pub(crate) fn implement(
  declarations: &Declarations<'_, '_>,
  sources: &SourceMap,
  types: &mut Types,
  builder: &mut ModelBuilder,
  reporter: &mut Reporter,
) {
  let count = builder.def_count();
  let mut owners: Vec<Option<PackageId>> = Vec::with_capacity(count as usize);
  for index in 0..count {
    owners.push(own_package(declarations, DefId::new(index)));
  }
  // `core`'s `@deprecated`, by its definition: a root package's own replaces it and keeps its id.
  let deprecated = binding(declarations, builder, CORE, DIRECTIVE, b"deprecated");
  let steps = Counter::new(types.limits().max_implementation_steps());
  let mut implementing = Implementing {
    builder,
    reporter,
    types,
    sources,
    owners,
    deprecated,
    steps,
    rebuilds: BTreeMap::new(),
    deprecations: BTreeMap::new(),
    argument_runs: BTreeMap::new(),
    argument_names: Vec::new(),
    pairs: BTreeMap::new(),
    frames: Vec::new(),
    alternatives: Vec::new(),
    all_pairs: Vec::new(),
    entries: Vec::new(),
    members: Vec::new(),
    twice: Vec::new(),
    roots: Vec::new(),
    rooted: BTreeSet::new(),
    declared: Vec::new(),
    reached: BTreeSet::new(),
    expanded: BTreeSet::new(),
    frontier: Vec::new(),
    fields: Vec::new(),
    indexed: false,
    listings: BTreeMap::new(),
    distinct: Vec::new(),
    under: Vec::new(),
    verdicts: BTreeMap::new(),
    latent: Vec::new(),
    made: BTreeMap::new(),
    alias_occur: BTreeMap::new(),
    alias_stack: Vec::new(),
    cyclic_unions: None,
  };
  implementing.definitions();
  implementing.occurrences();
  implementing.derived();
}

/// One of a definition's lists of types.
#[derive(Clone, Copy)]
enum List {
  /// Its `implements` entries.
  Implements,
  /// A union's members.
  Members,
}

/// A root of the definition being checked: an entry of its own that names an interface it is
/// checked against.
#[derive(Clone, Copy)]
struct Root {
  /// The definition being checked.
  def: DefId,
  /// The entry.
  entry: TypeExprId,
  /// Where the entry is written.
  at: Location,
  /// The entry's type, a named type of `interface`.
  ty: TyId,
  /// The interface.
  interface: DefId,
}

/// A listed definition's distinct written entries and members, each list a run of `distinct`.
#[derive(Clone, Copy)]
struct Listed {
  entries: PoolRange,
  members: PoolRange,
}

/// What comparing an instantiation's entries and members under its arguments came to.
#[derive(Clone, Copy)]
enum Verdict {
  /// The first two entries, and the first two members, that are one type there, each the earlier
  /// first: none when no two are.
  Compared(Comparison),
  /// A limit stopped it before it was known.
  Stopped(Stop),
}

/// What the comparison found: [`Verdict::Compared`]'s payload.
#[derive(Clone, Copy)]
struct Comparison {
  /// The first two entries that are one type there.
  entries: Option<Twin>,
  /// The first two members that are one type there.
  members: Option<Twin>,
}

/// Two items of a list that are one type under an instantiation's arguments.
#[derive(Clone, Copy)]
struct Twin {
  /// The earlier of the two.
  earlier: TypeExprId,
  /// The later.
  later: TypeExprId,
}

/// An argument of a definition's field, beside those of the interface's field it implements, that
/// is typed by the definition's own type parameter, written nullable, with no default: not
/// required as written, and required in each instantiation that gives the parameter a non-null
/// type.
#[derive(Clone, Copy)]
struct Latent {
  /// The definition.
  def: DefId,
  /// The index of its type parameter that types the argument.
  index: u32,
  /// The argument.
  argument: MemberId,
  /// The interface's field, which does not declare it.
  field: MemberId,
  /// The interface.
  interface: DefId,
}

/// What an instantiation makes required of the arguments its definition's fields add beside their
/// interfaces' fields'.
#[derive(Clone, Copy)]
enum Made {
  /// None of them.
  Nothing,
  /// The first it makes required: its index among the latent arguments.
  Required(u32),
  /// A limit stopped it before it was known.
  Stopped(Stop),
}

/// A type rebuilt under a named type's arguments: the type, and the named type.
#[derive(Clone, Copy, PartialEq, Eq, PartialOrd, Ord)]
struct UnderKey {
  /// The type rebuilt.
  ty: TyId,
  /// The named type whose arguments it is rebuilt under.
  named: TyId,
}

/// An item of a list that has the type of an earlier one.
#[derive(Clone, Copy)]
struct Duplicate {
  /// The later item.
  later: TypeExprId,
  /// The first item of the type.
  first: TypeExprId,
  /// The type they share.
  ty: TyId,
}

/// Memoized occurrence findings for a type alias expansion tree, keeping required-argument,
/// duplicate-`implements`, and duplicate-union-member channels independent so one does not mask
/// another.
#[derive(Clone, Copy, Default)]
struct AliasOccur {
  /// First latent required-argument finding in pre-order.
  required: Option<AliasRequired>,
  /// First duplicate `implements` finding in pre-order.
  entries: Option<AliasListed>,
  /// First duplicate union-member finding in pre-order.
  members: Option<AliasListed>,
}

impl AliasOccur {
  /// Whether all independent occurrence channels already carry a finding.
  const fn is_full(self) -> bool {
    self.required.is_some() && self.entries.is_some() && self.members.is_some()
  }

  /// Fills any still-empty channel of `self` from `other`.
  fn merge(&mut self, other: Self) {
    if self.required.is_none() {
      self.required = other.required;
    }
    if self.entries.is_none() {
      self.entries = other.entries;
    }
    if self.members.is_none() {
      self.members = other.members;
    }
  }
}

/// Latent required-argument finding inside an expanded type alias.
#[derive(Clone, Copy)]
enum AliasRequired {
  /// A latent required argument on an instantiation in the tree.
  Required(u32),
  /// A limit stopped checking latent required arguments on `def`.
  Stopped(DefId, Stop),
}

/// Duplicate-list finding inside an expanded type alias.
#[derive(Clone, Copy)]
enum AliasListed {
  /// Duplicate `implements` entries or union members under an instantiation of `def`.
  Meeting(DefId, Twin),
  /// A limit stopped comparing entries or members on `def`.
  Uncompared(DefId, Stop),
}

/// One frame of the iterative post-order alias occurrence walk.
#[derive(Clone, Copy)]
struct AliasOccurFrame {
  ty: TyId,
  next: u32,
  acc: AliasOccur,
}

/// What the phase keeps from one definition to the next, beside the type services, whose rebuild
/// it pays for from its own budget.
struct Implementing<'p> {
  builder: &'p mut ModelBuilder,
  reporter: &'p mut Reporter,
  types: &'p mut Types,
  sources: &'p SourceMap,
  /// Each definition's own package, by `DefId`: the package that wrote it.
  owners: Vec<Option<PackageId>>,
  /// `core`'s `@deprecated`, which a member that applies it is deprecated by.
  deprecated: Option<DefId>,
  /// `Limits::max_implementation_steps`: every step of the phase.
  steps: Counter,
  /// Each type rebuilt under a named type's arguments, by the two, with what it became, what
  /// stopped it included: a second asks nothing.
  rebuilds: BTreeMap<UnderKey, Result<Option<TyId>, Stop>>,
  /// Whether each field compared applies `@deprecated`, by the field: read once.
  deprecations: BTreeMap<MemberId, bool>,
  /// The arguments of each field compared, by the field: its run of `argument_names`, built once.
  argument_runs: BTreeMap<MemberId, PoolRange>,
  /// Each field's arguments, a run for each field, by name and then id, so that the first of a
  /// name is the one found.
  argument_names: Vec<(Sym, MemberId)>,
  /// Each pair of types the relation answered, by the pair, or marked open while its frame is on
  /// the stack.
  pairs: BTreeMap<TyPair, Answer>,
  /// The relation's frames, one for each pair being answered.
  frames: Vec<Frame>,
  /// The alternatives of the frames on the stack, each frame's a run.
  alternatives: Vec<Alternative>,
  /// Pair slices held by [`Alternative::All`] frames on the stack (empty when no union-to-union
  /// subtyping question is open).
  all_pairs: Vec<TyPair>,
  /// The definition being checked's own entries whose types resolved, in order, each with its
  /// type.
  entries: Vec<(TypeExprId, TyId)>,
  /// The union being checked's own members whose types resolved, in order, each with its type.
  members: Vec<(TypeExprId, TyId)>,
  /// The written duplicates of the list being checked: each later item, the first of its type,
  /// and the type.
  twice: Vec<Duplicate>,
  /// The definition being checked's roots, in order.
  roots: Vec<Root>,
  /// The types of its roots, each once.
  rooted: BTreeSet<TyId>,
  /// The types of its own entries that resolved, sorted, each once.
  declared: Vec<TyId>,
  /// The interface types it was found to miss, each reported once.
  reached: BTreeSet<TyId>,
  /// The interface definitions whose entries its check has read.
  expanded: BTreeSet<DefId>,
  /// The interface types whose entries its check has still to read.
  frontier: Vec<TyId>,
  /// Its own fields, by name and then id, so that the first of a name is the one found.
  fields: Vec<(Sym, MemberId)>,
  /// Whether `fields` holds them: built at its first root whose fields are compared.
  indexed: bool,
  /// Each definition an occurrence asked about, by the definition: listed when one of its own
  /// entries or members names its type parameters, `None` otherwise.
  listings: BTreeMap<DefId, Option<Listed>>,
  /// The listed definitions' distinct written entries and members, each with its type, a run for
  /// each list.
  distinct: Vec<(TypeExprId, TyId)>,
  /// One run of `distinct` under an instantiation's arguments, while it is compared.
  under: Vec<(TypeExprId, TyId)>,
  /// Each type an occurrence of a listed definition has, and the nullable form of each written
  /// non-null, by the type, with its verdict.
  verdicts: BTreeMap<TyId, Verdict>,
  /// The arguments the definitions' fields add beside their interfaces' fields', typed by the
  /// definition's own type parameter written nullable, with no default, in the order the
  /// definitions are checked: each definition's are one run.
  latent: Vec<Latent>,
  /// Each type an occurrence of a definition with latent arguments has, with what it makes
  /// required.
  made: BTreeMap<TyId, Made>,
  /// Memoized occurrence verdicts for expanded alias `TyId` trees.
  alias_occur: BTreeMap<TyId, AliasOccur>,
  /// Scratch frame stack for iterative alias expansion traversal.
  alias_stack: Vec<AliasOccurFrame>,
  /// Unions lying on a membership cycle (computed lazily when a union holds a union member; never
  /// flattened).
  cyclic_unions: Option<BTreeSet<DefId>>,
}

impl Implementing<'_> {
  /// Checks every definition, in id order. One no package wrote, which no analysis holds, is
  /// passed by.
  fn definitions(&mut self) {
    for index in 0..self.builder.def_count() {
      let def = DefId::new(index);
      let Some(own) = self.owner(def) else {
        continue;
      };
      let Some(kind) = self.builder.def_kind(def) else {
        continue;
      };
      if kind == DefKind::Union {
        own_items(
          self.builder,
          self.sources,
          def,
          own,
          List::Members,
          &mut self.members,
        );
        self.written_duplicates(def, List::Members);
      }
      own_items(
        self.builder,
        self.sources,
        def,
        own,
        List::Implements,
        &mut self.entries,
      );
      self.written_duplicates(def, List::Implements);
      self.check(def, kind);
    }
  }

  /// The package that wrote `def`.
  fn owner(&self, def: DefId) -> Option<PackageId> {
    self.owners.get(def.get() as usize).copied().flatten()
  }

  /// Reports each item of `def`'s list `list`, as gathered, whose type an earlier item has: at
  /// it, with a label at the first of that type. For union members, non-cyclic union members are
  /// flattened before checking duplicates.
  fn written_duplicates(&mut self, def: DefId, list: List) {
    self.twice.clear();
    if matches!(list, List::Members) && self.has_union_member(&self.members) {
      let written: Vec<(TypeExprId, TyId)> = self.members.clone();
      let mut flattened = Vec::new();
      for &(origin, ty) in &written {
        if let Err(stop) = self.flatten_union_member(origin, ty, &mut flattened) {
          let at = self
            .located(origin)
            .unwrap_or_else(|| self.builder.def_location(def));
          let owner = Excerpt(self.builder.def_name(def));
          self.report_limit(at, &format!("the union `{owner}`'s members"), stop);
          return;
        }
      }
      let mut seen: Duplicates<TyId> = Duplicates::over(flattened.len(), |at: usize| {
        flattened
          .get(at)
          .map_or(TyId::new(0), |&(_, ty): &(TypeExprId, TyId)| ty)
      });
      let mut last_reported: Option<TypeExprId> = None;
      for (position, &(later, ty)) in flattened.iter().enumerate() {
        if last_reported == Some(later) {
          continue;
        }
        if let Some(earlier) = seen.first(position, ty)
          && let Some(&(first, _)) = flattened.get(earlier)
          && first != later
        {
          last_reported = Some(later);
          self.twice.push(Duplicate { later, first, ty });
        }
      }
      for index in 0..self.twice.len() {
        let Some(&Duplicate { later, first, ty }) = self.twice.get(index) else {
          break;
        };
        self.report_written(def, list, later, first, ty);
      }
      return;
    }
    let items: &[(TypeExprId, TyId)] = match list {
      List::Implements => &self.entries,
      List::Members => &self.members,
    };
    let mut seen: Duplicates<TyId> = Duplicates::over(items.len(), |at: usize| {
      items
        .get(at)
        .map_or(TyId::new(0), |&(_, ty): &(TypeExprId, TyId)| ty)
    });
    for (position, &(later, ty)) in items.iter().enumerate() {
      if let Some(earlier) = seen.first(position, ty)
        && let Some(&(first, _)) = items.get(earlier)
      {
        self.twice.push(Duplicate { later, first, ty });
      }
    }
    for index in 0..self.twice.len() {
      let Some(&Duplicate { later, first, ty }) = self.twice.get(index) else {
        break;
      };
      self.report_written(def, list, later, first, ty);
    }
  }

  /// Whether any item in `items` has a `DefKind::Union` named type.
  fn has_union_member(&self, items: &[(TypeExprId, TyId)]) -> bool {
    items.iter().any(|&(_, ty)| {
      matches!(
        self.builder.ty_shape(ty),
        Some(Shape::Named(u)) if self.builder.def_kind(u) == Some(DefKind::Union)
      )
    })
  }

  /// Whether union `def` lies on a membership cycle (including cycles relayed through generic
  /// union type parameters), computed lazily once per analysis.
  fn is_cyclic_union(&mut self, def: DefId) -> bool {
    let cyclic = self
      .cyclic_unions
      .get_or_insert_with(|| cyclic_unions_of(self.builder));
    cyclic.contains(&def)
  }

  /// Iteratively flattens `ty` (attributed to written occurrence `origin`) into `out`, expanding
  /// non-cyclic union members under their type arguments while charging `self.steps`. Cyclic,
  /// already-expanded, and empty unions are stopped cleanly without exponential DAG blowup.
  fn flatten_union_member(
    &mut self,
    origin: TypeExprId,
    ty: TyId,
    out: &mut Vec<(TypeExprId, TyId)>,
  ) -> Result<(), Stop> {
    let is_union = matches!(
      self.builder.ty_shape(ty),
      Some(Shape::Named(u)) if self.builder.def_kind(u) == Some(DefKind::Union)
    );
    if !is_union {
      out.push((origin, ty));
      return Ok(());
    }
    let mut stack: Vec<TyId> = vec![ty];
    let mut seen_unions: BTreeSet<TyId> = BTreeSet::new();
    let mut member_tys: Vec<TyId> = Vec::new();
    while let Some(cur) = stack.pop() {
      if let Some(Shape::Named(u)) = self.builder.ty_shape(cur)
        && self.builder.def_kind(u) == Some(DefKind::Union)
        && !self.is_cyclic_union(u)
      {
        if !seen_unions.insert(cur) {
          continue;
        }
        let Some(own) = self.owner(u) else {
          out.push((origin, cur));
          continue;
        };
        member_tys.clear();
        for &entry in self.builder.def_union_members(u) {
          let Some(occurrence) = self.builder.occurrence(entry) else {
            continue;
          };
          if self.sources.written_by(occurrence.location) != Some(own) {
            continue;
          }
          let Some(m_ty) = occurrence.ty else {
            continue;
          };
          if matches!(self.builder.ty_shape(m_ty), Some(Shape::Unresolved) | None) {
            continue;
          }
          member_tys.push(m_ty);
        }
        if member_tys.is_empty() {
          out.push((origin, cur));
          continue;
        }
        let raw_members: Vec<TyId> = member_tys.clone();
        for m_ty in raw_members.into_iter().rev() {
          if !self.steps.charge(1) {
            return Err(Stop::Steps);
          }
          if let Some(rebuilt) = self.rebuilt(m_ty, cur, u)? {
            stack.push(rebuilt);
          }
        }
      } else {
        out.push((origin, cur));
      }
    }
    Ok(())
  }

  /// Checks `def`, of the kind `kind`, whose own entries are gathered, against each of its roots in
  /// turn, until a limit stops one.
  fn check(&mut self, def: DefId, kind: DefKind) {
    // An object or an interface implements interfaces; any other kind markers alone.
    let wide = matches!(kind, DefKind::Object | DefKind::Interface);
    self.roots(def, wide);
    if self.roots.is_empty() {
      return;
    }
    self.declared.clear();
    self
      .declared
      .extend(self.entries.iter().map(|&(_, ty): &(TypeExprId, TyId)| ty));
    self.declared.sort_unstable();
    self.declared.dedup();
    self.reached.clear();
    self.expanded.clear();
    self.indexed = false;
    for index in 0..self.roots.len() {
      let Some(&root) = self.roots.get(index) else {
        break;
      };
      if let Err(stop) = self.root(root, wide) {
        self.report_stopped(root, stop);
        return;
      }
    }
  }

  /// Checks the definition `root` is a root of against it, `wide` when the definition is an object
  /// or an interface: what the root's interface implements, and then, when the definition is an
  /// object or an interface and the interface no marker, the interface's fields.
  fn root(&mut self, root: Root, wide: bool) -> Result<(), Stop> {
    self.transitive(root, wide)?;
    if wide && !self.builder.def_marker(root.interface) {
      self.fields(root)?;
    }
    Ok(())
  }

  /// Gathers the roots of `def`, `wide` when it is an object or an interface: each of its own
  /// entries, in order, that names an interface other than `def`, a marker unless `wide`, the
  /// first of its type.
  fn roots(&mut self, def: DefId, wide: bool) {
    self.roots.clear();
    self.rooted.clear();
    for index in 0..self.entries.len() {
      let Some(&(entry, ty)) = self.entries.get(index) else {
        break;
      };
      let Some(Shape::Named(interface)) = self.builder.ty_shape(ty) else {
        continue;
      };
      if interface == def
        || self.builder.ty_non_null(ty)
        || self.builder.def_kind(interface) != Some(DefKind::Interface)
        || (!wide && !self.builder.def_marker(interface))
      {
        continue;
      }
      let Some(at) = self.located(entry) else {
        continue;
      };
      if self.rooted.insert(ty) {
        self.roots.push(Root {
          def,
          entry,
          at,
          ty,
          interface,
        });
      }
    }
  }

  /// Checks that the definition `root` is a root of implements what its interface implements,
  /// `wide` when the definition is an object or an interface: each interface reached, through the
  /// root's interface and through each one found missing, under the arguments that reach it, is
  /// one of the definition's own entries, or is reported.
  fn transitive(&mut self, root: Root, wide: bool) -> Result<(), Stop> {
    self.frontier.clear();
    self.expanded.insert(root.interface);
    self.frontier.push(root.ty);
    while let Some(current) = self.frontier.pop() {
      let Some(Shape::Named(holder)) = self.builder.ty_shape(current) else {
        continue;
      };
      let own = self.owner(holder);
      let count = self.builder.def_implements(holder).len();
      for at in 0..count {
        // Each entry looked at is a step, whoever wrote it.
        if !self.steps.charge(1) {
          return Err(Stop::Steps);
        }
        let Some(&entry) = self.builder.def_implements(holder).get(at) else {
          break;
        };
        let Some((location, written)) = self
          .builder
          .occurrence(entry)
          .map(|occurrence: Occurrence<'_>| (occurrence.location, occurrence.ty))
        else {
          continue;
        };
        if own.is_none() || self.sources.written_by(location) != own {
          continue;
        }
        let Some(written) = written else {
          continue;
        };
        let Some(needed) = self.rebuilt(written, current, holder)? else {
          continue;
        };
        let Some(Shape::Named(interface)) = self.builder.ty_shape(needed) else {
          continue;
        };
        if interface == root.def
          || self.builder.ty_non_null(needed)
          || self.builder.def_kind(interface) != Some(DefKind::Interface)
          || (!wide && !self.builder.def_marker(interface))
          || self.reached.contains(&needed)
          || self.declared.binary_search(&needed).is_ok()
        {
          continue;
        }
        self.report_missing(root, location, needed);
        self.reached.insert(needed);
        // What a missing interface implements is owed too, read once for each definition.
        if self.expanded.insert(interface) {
          self.frontier.push(needed);
        }
      }
    }
    Ok(())
  }

  /// Checks that the definition `root` is a root of declares each field of the root's interface its
  /// own package writes: found by name, the first of the definition's own fields of that name; of
  /// a type that is a subtype of the interface's under the root's arguments; and deprecated only
  /// where the interface's is. Each field of the interface looked at is a step, whoever wrote it,
  /// and a field written twice in the interface is checked twice.
  fn fields(&mut self, root: Root) -> Result<(), Stop> {
    if !self.indexed {
      self.index_fields(root.def);
    }
    let own = self.owner(root.interface);
    for field in self.builder.def_members(root.interface) {
      if !self.steps.charge(1) {
        return Err(Stop::Steps);
      }
      let (Some(name), Some(declared)) = (
        self.builder.member_name(field),
        self.builder.member_location(field),
      ) else {
        continue;
      };
      if own.is_none() || self.sources.written_by(declared) != own {
        continue;
      }
      let Some(implementing) = self.field_named(name) else {
        self.report_missing_field(root, field, declared);
        continue;
      };
      // The interface's field's type under the root's arguments: one that cannot be rebuilt there
      // is left to whoever refused those arguments, and the field is judged no further.
      let wanted = match self.member_type(field) {
        Some(open) => match self.rebuilt(open, root.ty, root.interface)? {
          Some(wanted) => Some(wanted),
          None => continue,
        },
        None => None,
      };
      if let (Some(written), Some(wanted)) = (self.member_type(implementing), wanted)
        && !self.subtype(written, wanted)?
      {
        self.report_field_type(root, field, implementing);
      }
      if self.is_deprecated(implementing) && !self.is_deprecated(field) {
        self.report_not_deprecated(root, field, implementing);
      }
      self.arguments(root, field, implementing)?;
    }
    Ok(())
  }

  /// Checks the arguments of `implementing`, the field of the definition `root` is a root of,
  /// against those of `field`, the interface's field it implements: each of `field`'s, in order, is
  /// taken, the first of `implementing`'s of its name, with exactly its type under the root's
  /// arguments; and each of `implementing`'s that `field` does not declare is not required. Each
  /// argument looked at is a step, on either side.
  fn arguments(&mut self, root: Root, field: MemberId, implementing: MemberId) -> Result<(), Stop> {
    let declared = self.argument_run(field);
    let taken = self.argument_run(implementing);
    for argument in self.builder.member_arguments(field) {
      if !self.steps.charge(1) {
        return Err(Stop::Steps);
      }
      let Some(name) = self.builder.member_name(argument) else {
        continue;
      };
      let Some(written) = self.argument_named(taken, name) else {
        self.report_missing_argument(root, argument, implementing);
        continue;
      };
      let wanted = match self.member_type(argument) {
        Some(open) => self.rebuilt(open, root.ty, root.interface)?,
        None => None,
      };
      // Either type unresolved is the resolver's to report.
      let (Some(wanted), Some(has)) = (wanted, self.member_type(written)) else {
        continue;
      };
      if self.unresolved(wanted) || self.unresolved(has) {
        continue;
      }
      if has != wanted {
        self.report_argument_type(root, implementing, argument, written);
      }
    }
    for argument in self.builder.member_arguments(implementing) {
      if !self.steps.charge(1) {
        return Err(Stop::Steps);
      }
      let Some(name) = self.builder.member_name(argument) else {
        continue;
      };
      if self.argument_named(declared, name).is_some() {
        continue;
      }
      if self.required(argument) {
        self.report_unexpected(root, field, argument);
      } else if let Some(index) = self.latent_parameter(root.def, argument) {
        // Not required here, and required wherever an instantiation gives `index` a non-null
        // type: each written one is judged with the occurrences.
        self.latent.push(Latent {
          def: root.def,
          index,
          argument,
          field,
          interface: root.interface,
        });
      }
    }
    Ok(())
  }

  /// The index of `def`'s type parameter that types `argument`, bare and written nullable, when
  /// the argument has no default: an argument an instantiation's non-null argument makes
  /// required.
  fn latent_parameter(&self, def: DefId, argument: MemberId) -> Option<u32> {
    if self.builder.member_default(argument).is_some() {
      return None;
    }
    let written = self.builder.member_ty(argument)?;
    let occurrence = self.builder.occurrence(written)?;
    let ty = occurrence.ty?;
    if occurrence.non_null || self.builder.ty_non_null(ty) {
      return None;
    }
    match self.builder.ty_shape(ty)? {
      Shape::Param(TypeParamRef { def: owner, index }) if owner == def => Some(index),
      _ => None,
    }
  }

  /// The run of `argument_names` that indexes the arguments of `field` by name: built the first
  /// time it is asked for, and kept.
  fn argument_run(&mut self, field: MemberId) -> PoolRange {
    if let Some(&run) = self.argument_runs.get(&field) {
      return run;
    }
    let start = self.argument_names.len();
    for argument in self.builder.member_arguments(field) {
      if let Some(name) = self.builder.member_name(argument) {
        self.argument_names.push((name, argument));
      }
    }
    if let Some(run) = self.argument_names.get_mut(start..) {
      run.sort_unstable();
    }
    let run = PoolRange {
      start: dense(start),
      end: dense(self.argument_names.len()),
    };
    self.argument_runs.insert(field, run);
    run
  }

  /// The first argument named `name` of the run `run` of `argument_names`.
  fn argument_named(&self, run: PoolRange, name: Sym) -> Option<MemberId> {
    let arguments = self
      .argument_names
      .get(run.start as usize..run.end as usize)?;
    let at = arguments.partition_point(|&(written, _): &(Sym, MemberId)| written < name);
    match arguments.get(at) {
      Some(&(written, argument)) if written == name => Some(argument),
      _ => None,
    }
  }

  /// Whether `argument` is required: written non-null, its `!` as written, with no default, a
  /// default refused included. A bare type parameter is not, whatever its argument is.
  fn required(&self, argument: MemberId) -> bool {
    let non_null = self
      .builder
      .member_ty(argument)
      .and_then(|written: TypeExprId| self.builder.occurrence(written))
      .is_some_and(|occurrence: Occurrence<'_>| {
        occurrence.non_null
          || occurrence
            .ty
            .is_some_and(|ty: TyId| self.builder.ty_non_null(ty))
      });
    non_null && self.builder.member_default(argument).is_none()
  }

  /// Whether `ty` is the unresolved type.
  fn unresolved(&self, ty: TyId) -> bool {
    matches!(self.builder.ty_shape(ty), Some(Shape::Unresolved) | None)
  }

  /// Indexes the fields of `def` its own package writes, by name and then id.
  fn index_fields(&mut self, def: DefId) {
    self.fields.clear();
    let own = self.owner(def);
    for member in self.builder.def_members(def) {
      let (Some(name), Some(at)) = (
        self.builder.member_name(member),
        self.builder.member_location(member),
      ) else {
        continue;
      };
      if own.is_some() && self.sources.written_by(at) == own {
        self.fields.push((name, member));
      }
    }
    self.fields.sort_unstable();
    self.indexed = true;
  }

  /// The first of the definition being checked's own fields named `name`.
  fn field_named(&self, name: Sym) -> Option<MemberId> {
    let at = self
      .fields
      .partition_point(|&(written, _): &(Sym, MemberId)| written < name);
    match self.fields.get(at) {
      Some(&(written, member)) if written == name => Some(member),
      _ => None,
    }
  }

  /// Whether `member` applies `core`'s `@deprecated`, told by the definition its applications
  /// resolved to and never by a spelling: read once, and kept.
  fn is_deprecated(&mut self, member: MemberId) -> bool {
    let Some(wanted) = self.deprecated else {
      return false;
    };
    if let Some(&known) = self.deprecations.get(&member) {
      return known;
    }
    let builder: &ModelBuilder = &*self.builder;
    let found = builder
      .member_applications(member)
      .iter()
      .any(|application: &ApplicationId| {
        matches!(
          builder.applied(*application),
          Some(Applied { directive: Resolution::Resolved(directive), .. }) if directive == wanted
        )
      });
    self.deprecations.insert(member, found);
    found
  }

  /// The type `member`'s occurrence has.
  fn member_type(&self, member: MemberId) -> Option<TyId> {
    let written = self.builder.member_ty(member)?;
    self.builder.occurrence(written)?.ty
  }

  /// Where `member`'s type is written.
  fn type_location(&self, member: MemberId) -> Option<Location> {
    let written = self.builder.member_ty(member)?;
    self.located(written)
  }

  /// The name `member` is written with.
  fn member_spelling(&self, member: MemberId) -> &[u8] {
    match self.builder.member_name(member) {
      Some(name) => self.builder.spelling(name),
      None => &[],
    }
  }

  /// `open`, a type written in `def` that may name its type parameters, under `ty`, a named type
  /// of `def`: itself when it names none; otherwise rebuilt with `ty`'s arguments in their place,
  /// the first time it is asked, its nodes paid from the phase's budget, and remembered by the two,
  /// what stopped it included. `None` when it cannot be rebuilt there.
  fn rebuilt(&mut self, open: TyId, ty: TyId, def: DefId) -> Result<Option<TyId>, Stop> {
    if self.builder.ty_closed(open) {
      return Ok(Some(open));
    }
    let key = UnderKey {
      ty: open,
      named: ty,
    };
    if let Some(&made) = self.rebuilds.get(&key) {
      return made;
    }
    // The built-in library writes no `implements` entry, no union and no interface with a field,
    // so nothing rebuilt here is its own: every type it derives is checked and counted.
    let made = self
      .types
      .derived
      .rebuild(self.builder, &mut self.steps, false, open, ty, def);
    self.rebuilds.insert(key, made);
    made
  }

  /// Compares the entries and members of every instantiation the program writes of a listed
  /// definition under its arguments, every type occurrence in id order: one verdict for each type,
  /// both nullnesses sharing it, made the first time it is asked and kept.
  fn occurrences(&mut self) {
    for index in 0..self.builder.type_expr_count() {
      self.occurrence(TypeExprId::new(index));
    }
  }

  /// Compares, when `id` is an occurrence of a listed definition whose type is that definition's,
  /// its entries and its members under that type's arguments, and reports at it: two entries, or
  /// two members, of one type, at most one report of each; or a stop, unless the occurrence is an
  /// entry a definition's check stopped at, which reported it.
  fn occurrence(&mut self, id: TypeExprId) {
    let Some((written, ty, at)) = self
      .builder
      .occurrence(id)
      .map(|occurrence: Occurrence<'_>| (occurrence.written, occurrence.ty, occurrence.location))
    else {
      return;
    };
    let Some(ty) = ty else {
      return;
    };
    match written {
      Written::Named(def) => {
        if !matches!(self.builder.ty_shape(ty), Some(Shape::Named(named)) if named == def) {
          return;
        }
        self.check_occurrence_ty(at, ty, def);
      }
      Written::Alias(_) => {
        let occur = self.alias_occur_verdict(ty);
        if let Some(required) = occur.required {
          match required {
            AliasRequired::Required(index) => self.report_made_required(at, index),
            AliasRequired::Stopped(def, stop) => {
              let subject = format!(
                "the arguments `{}`'s fields require under the type arguments it is instantiated \
                 with here",
                Excerpt(self.builder.def_name(def))
              );
              self.report_limit(at, &subject, stop);
            }
          }
        }
        if let Some(entry) = occur.entries {
          match entry {
            AliasListed::Meeting(def, Twin { earlier, later }) => {
              self.report_meeting(at, def, List::Implements, earlier, later);
            }
            AliasListed::Uncompared(def, stop) => self.report_uncompared(at, def, stop),
          }
        }
        if let Some(member) = occur.members {
          match member {
            AliasListed::Meeting(def, Twin { earlier, later }) => {
              self.report_meeting(at, def, List::Members, earlier, later);
            }
            AliasListed::Uncompared(def, stop) => self.report_uncompared(at, def, stop),
          }
        }
      }
      Written::Param(_) | Written::List(_) | Written::Unresolved => {}
    }
  }

  /// Checks one generic instantiation `ty` of `def` without reporting, populating required-argument
  /// and duplicate-list channels independently for memoization across alias occurrences.
  fn single_occur_verdict(&mut self, ty: TyId, def: DefId) -> AliasOccur {
    let mut occur = AliasOccur::default();
    let from = self
      .latent
      .partition_point(|latent: &Latent| latent.def < def);
    let to = self
      .latent
      .partition_point(|latent: &Latent| latent.def <= def);
    if from < to {
      let made = match self.made.get(&ty).copied() {
        Some(known) => known,
        None => {
          let found = self.make(ty, from, to);
          self.made.insert(ty, found);
          found
        }
      };
      match made {
        Made::Nothing => {}
        Made::Required(index) => occur.required = Some(AliasRequired::Required(index)),
        Made::Stopped(stop) => occur.required = Some(AliasRequired::Stopped(def, stop)),
      }
    }
    if let Some(listed) = self.listed(def) {
      match self.verdict(ty, def, listed) {
        Verdict::Compared(Comparison { entries, members }) => {
          if let Some(twin) = entries {
            occur.entries = Some(AliasListed::Meeting(def, twin));
          }
          if let Some(twin) = members {
            occur.members = Some(AliasListed::Meeting(def, twin));
          }
        }
        Verdict::Stopped(stop) => {
          if listed.entries.start < listed.entries.end {
            occur.entries = Some(AliasListed::Uncompared(def, stop));
          } else {
            occur.members = Some(AliasListed::Uncompared(def, stop));
          }
        }
      }
    }
    occur
  }

  /// Evaluates `ty`'s own occurrence channels and reports whether children still need traversal.
  fn own_alias_occur(&mut self, ty: TyId) -> (AliasOccur, bool) {
    match self.builder.ty_shape(ty) {
      Some(Shape::Named(def)) => {
        let own = if self.builder.type_param_count(def) > 0 {
          self.single_occur_verdict(ty, def)
        } else {
          AliasOccur::default()
        };
        let has_children = !own.is_full() && !self.builder.ty_args(ty).is_empty();
        (own, has_children)
      }
      Some(Shape::List(_)) => (AliasOccur::default(), true),
      Some(Shape::Param(_) | Shape::Unresolved) | None => (AliasOccur::default(), false),
    }
  }

  /// Memoized iterative post-order DAG walk combining occurrence findings under an expanded alias
  /// type `root`, caching every visited `TyId` so shared DAGs and repeated alias uses are checked
  /// once.
  fn alias_occur_verdict(&mut self, root: TyId) -> AliasOccur {
    if let Some(&cached) = self.alias_occur.get(&root) {
      return cached;
    }
    let (own, has_children) = self.own_alias_occur(root);
    if !has_children {
      self.alias_occur.insert(root, own);
      return own;
    }
    self.alias_stack.clear();
    self.alias_stack.push(AliasOccurFrame {
      ty: root,
      next: 0,
      acc: own,
    });
    while let Some(frame) = self.alias_stack.last().copied() {
      let child = if frame.acc.is_full() {
        None
      } else {
        match self.builder.ty_shape(frame.ty) {
          Some(Shape::Named(_)) => self
            .builder
            .ty_args(frame.ty)
            .get(frame.next as usize)
            .copied(),
          Some(Shape::List(element)) => (frame.next == 0).then_some(element),
          _ => None,
        }
      };
      let Some(child) = child else {
        self.alias_occur.insert(frame.ty, frame.acc);
        self.alias_stack.pop();
        continue;
      };
      match self.alias_occur.get(&child).copied() {
        Some(child_occur) => {
          if let Some(top) = self.alias_stack.last_mut() {
            top.acc.merge(child_occur);
            top.next = frame.next.saturating_add(1);
          }
        }
        None => {
          let (child_own, child_has_children) = self.own_alias_occur(child);
          if !child_has_children {
            self.alias_occur.insert(child, child_own);
          } else {
            self.alias_stack.push(AliasOccurFrame {
              ty: child,
              next: 0,
              acc: child_own,
            });
          }
        }
      }
    }
    self.alias_occur.get(&root).copied().unwrap_or_default()
  }

  /// Checks `ty`, an instantiation of `def` reached at `at`, for latent required arguments and
  /// duplicate `implements` entries or union members.
  fn check_occurrence_ty(&mut self, at: Location, ty: TyId, def: DefId) {
    self.required_by(at, ty, def);
    let Some(listed) = self.listed(def) else {
      return;
    };
    match self.verdict(ty, def, listed) {
      Verdict::Compared(Comparison { entries, members }) => {
        if let Some(Twin {
          earlier: first,
          later,
        }) = entries
        {
          self.report_meeting(at, def, List::Implements, first, later);
        }
        if let Some(Twin {
          earlier: first,
          later,
        }) = members
        {
          self.report_meeting(at, def, List::Members, first, later);
        }
      }
      // Said once for each kind at the entry, whichever check of it stopped there first.
      Verdict::Stopped(stop) => self.report_uncompared(at, def, stop),
    }
  }

  /// Reports, at `at`, an occurrence of `ty`, an instantiation of `def`, the first argument a field
  /// of `def` adds beside its interface's field's that `ty` makes required, or the stop that left it
  /// unknown: what `made` keeps for the type, made the first time it is asked.
  fn required_by(&mut self, at: Location, ty: TyId, def: DefId) {
    // The run of `def`'s latent arguments: most definitions have none, and are passed by at once.
    let from = self
      .latent
      .partition_point(|latent: &Latent| latent.def < def);
    let to = self
      .latent
      .partition_point(|latent: &Latent| latent.def <= def);
    if from == to {
      return;
    }
    let made = match self.made.get(&ty) {
      Some(&known) => known,
      None => {
        let found = self.make(ty, from, to);
        self.made.insert(ty, found);
        found
      }
    };
    match made {
      Made::Nothing => {}
      Made::Required(index) => self.report_made_required(at, index),
      Made::Stopped(stop) => {
        let subject = format!(
          "the arguments `{}`'s fields require under the type arguments it is instantiated with \
           here",
          Excerpt(self.builder.def_name(def))
        );
        self.report_limit(at, &subject, stop);
      }
    }
  }

  /// What `ty`, an instantiation of the definition whose latent arguments are those from `from` to
  /// `to`, makes required: the first of them whose type parameter it gives a non-null type, each
  /// looked at a step.
  fn make(&mut self, ty: TyId, from: usize, to: usize) -> Made {
    let run = self.latent.get(from..to).unwrap_or(&[]);
    let args = self.builder.ty_args(ty);
    for (offset, latent) in run.iter().enumerate() {
      if !self.steps.charge(1) {
        return Made::Stopped(Stop::Steps);
      }
      if args
        .get(latent.index as usize)
        .is_some_and(|argument: &TyId| self.builder.ty_non_null(*argument))
      {
        return Made::Required(dense(from.saturating_add(offset)));
      }
    }
    Made::Nothing
  }

  /// Reports, at `at`, an occurrence of an instantiation, that it makes the latent argument at
  /// `index` required: labelled at the argument and at the interface's field that does not declare
  /// it.
  fn report_made_required(&mut self, at: Location, index: u32) {
    let Some(&Latent {
      def,
      argument,
      field,
      interface,
      ..
    }) = self.latent.get(index as usize)
    else {
      return;
    };
    let (Some(written), Some(declared)) = (
      self.builder.member_location(argument),
      self.builder.member_location(field),
    ) else {
      return;
    };
    let owner = Excerpt(self.builder.def_name(def));
    let interface = Excerpt(self.builder.def_name(interface));
    let named = Excerpt(self.member_spelling(field));
    let name = Excerpt(self.member_spelling(argument));
    let report = Diagnostic::builder(schema::UNEXPECTED_REQUIRED_ARGUMENT, at)
      .message(format!(
        "under the type arguments given here, `{owner}`'s field `{named}` requires the argument \
         `{name}`, which `{interface}`'s field `{named}` does not declare"
      ))
      .primary_label("unexpected required argument")
      .label(written, "required under these type arguments")
      .help(
        "make the argument nullable, give it a default, or declare it on the interface's field",
      );
    self
      .reporter
      .report(labelled(report, declared, "the interface's field").build());
  }

  /// Whether `def` is listed, and its distinct written entries and members if it is: read the
  /// first time it is asked, and kept.
  fn listed(&mut self, def: DefId) -> Option<Listed> {
    if let Some(&known) = self.listings.get(&def) {
      return known;
    }
    let found = self.list(def);
    self.listings.insert(def, found);
    found
  }

  /// `def`'s distinct written entries and members, those its own package writes whose types
  /// resolved, each the first of its type, when one of them names `def`'s type parameters: an
  /// instantiation can make two of them one type then, and no two written apart otherwise.
  fn list(&mut self, def: DefId) -> Option<Listed> {
    let own = self.owner(def)?;
    own_items(
      self.builder,
      self.sources,
      def,
      own,
      List::Implements,
      &mut self.entries,
    );
    if self.builder.def_kind(def) == Some(DefKind::Union) {
      own_items(
        self.builder,
        self.sources,
        def,
        own,
        List::Members,
        &mut self.members,
      );
    } else {
      self.members.clear();
    }
    let builder: &ModelBuilder = &*self.builder;
    let open = self
      .entries
      .iter()
      .chain(self.members.iter())
      .any(|&(_, ty): &(TypeExprId, TyId)| !builder.ty_closed(ty));
    if !open {
      return None;
    }
    let entries = self.push_distinct(List::Implements);
    let members = self.push_distinct(List::Members);
    Some(Listed { entries, members })
  }

  /// Appends to `distinct` the items of the list `list`, as gathered, each the first of its type:
  /// a written duplicate is reported where it is written, and not again. Answers their run.
  fn push_distinct(&mut self, list: List) -> PoolRange {
    let start = dense(self.distinct.len());
    let items: &[(TypeExprId, TyId)] = match list {
      List::Implements => &self.entries,
      List::Members => &self.members,
    };
    let mut seen: Duplicates<TyId> = Duplicates::over(items.len(), |at: usize| {
      items
        .get(at)
        .map_or(TyId::new(0), |&(_, ty): &(TypeExprId, TyId)| ty)
    });
    for (position, &(item, ty)) in items.iter().enumerate() {
      if seen.first(position, ty).is_none() {
        self.distinct.push((item, ty));
      }
    }
    PoolRange {
      start,
      end: dense(self.distinct.len()),
    }
  }

  /// The verdict of `ty`, a named type of the listed definition `def`: kept once made, by the type
  /// and by its nullable form, which a non-null type's arguments find once, interning nothing.
  fn verdict(&mut self, ty: TyId, def: DefId, listed: Listed) -> Verdict {
    if let Some(&known) = self.verdicts.get(&ty) {
      return known;
    }
    // A named type's nullable form is interned before its non-null one, so it is found.
    let nullable = if self.builder.ty_non_null(ty) {
      let builder: &ModelBuilder = &*self.builder;
      builder
        .find_named(def, builder.ty_args(ty), false)
        .unwrap_or(ty)
    } else {
      ty
    };
    let verdict = match self.verdicts.get(&nullable).copied() {
      Some(known) => known,
      None => {
        let made = match self.meeting(nullable, def, listed.entries, List::Implements) {
          Err(stop) => Verdict::Stopped(stop),
          Ok(entries) => match self.meeting(nullable, def, listed.members, List::Members) {
            Err(stop) => Verdict::Stopped(stop),
            Ok(members) => Verdict::Compared(Comparison { entries, members }),
          },
        };
        self.verdicts.insert(nullable, made);
        made
      }
    };
    self.verdicts.insert(ty, verdict);
    verdict
  }

  /// The first two of the run `run` of `distinct`, each under the arguments of `ty`, a named type
  /// of `def`, that are one type, the earlier first: each item a step, and its rebuild the
  /// phase's. For union members, non-cyclic union members are flattened before comparison. One
  /// that cannot be rebuilt there is compared with nothing.
  fn meeting(
    &mut self,
    ty: TyId,
    def: DefId,
    run: PoolRange,
    list: List,
  ) -> Result<Option<Twin>, Stop> {
    self.under.clear();
    for at in run.start..run.end {
      if !self.steps.charge(1) {
        return Err(Stop::Steps);
      }
      let Some(&(item, written)) = self.distinct.get(at as usize) else {
        break;
      };
      if let Some(made) = self.rebuilt(written, ty, def)? {
        self.under.push((item, made));
      }
    }
    if matches!(list, List::Members) && self.has_union_member(&self.under) {
      let rebuilt_items: Vec<(TypeExprId, TyId)> = self.under.clone();
      let mut flattened = Vec::new();
      for &(item, made) in &rebuilt_items {
        self.flatten_union_member(item, made, &mut flattened)?;
      }
      let mut seen: Duplicates<TyId> = Duplicates::over(flattened.len(), |at: usize| {
        flattened
          .get(at)
          .map_or(TyId::new(0), |&(_, made): &(TypeExprId, TyId)| made)
      });
      for (position, &(later, made)) in flattened.iter().enumerate() {
        if let Some(earlier) = seen.first(position, made)
          && let Some(&(first, _)) = flattened.get(earlier)
          && first != later
        {
          return Ok(Some(Twin {
            earlier: first,
            later,
          }));
        }
      }
      return Ok(None);
    }
    let items: &[(TypeExprId, TyId)] = &self.under;
    let mut seen: Duplicates<TyId> = Duplicates::over(items.len(), |at: usize| {
      items
        .get(at)
        .map_or(TyId::new(0), |&(_, made): &(TypeExprId, TyId)| made)
    });
    for (position, &(later, made)) in items.iter().enumerate() {
      if let Some(earlier) = seen.first(position, made)
        && let Some(&(first, _)) = items.get(earlier)
      {
        return Ok(Some(Twin {
          earlier: first,
          later,
        }));
      }
    }
    Ok(None)
  }

  /// Reports `later`, an item of `def`'s list `list` of the type `ty`, which `first`, an earlier
  /// one, has.
  fn report_written(
    &mut self,
    def: DefId,
    list: List,
    later: TypeExprId,
    first: TypeExprId,
    ty: TyId,
  ) {
    let (Some(at), Some(earlier)) = (self.located(later), self.located(first)) else {
      return;
    };
    let owner = Excerpt(self.builder.def_name(def));
    let named = format_type_name(self.builder, ty);
    let (code, message, title, label) = match list {
      List::Implements => (
        schema::DUPLICATE_IMPLEMENTS_INTERFACE,
        format!("`{owner}` implements `{named}` twice"),
        "duplicate interface",
        "first implemented here",
      ),
      List::Members => (
        schema::DUPLICATE_UNION_MEMBER,
        format!("the union `{owner}` has `{named}` as a member twice"),
        "duplicate union member",
        "first a member here",
      ),
    };
    let report = Diagnostic::builder(code, at)
      .message(message)
      .primary_label(title)
      .help("remove the later one");
    self
      .reporter
      .report(labelled(report, earlier, label).build());
  }

  /// Reports that the definition `root` is a root of does not implement `needed`, an interface
  /// type the entry written at `from` implements: at the root's entry, labelled at `from`.
  fn report_missing(&mut self, root: Root, from: Location, needed: TyId) {
    let owner = Excerpt(self.builder.def_name(root.def));
    let through = Excerpt(self.builder.def_name(root.interface));
    let missing = Excerpt(type_name(self.builder, needed));
    let report = Diagnostic::builder(schema::MISSING_TRANSITIVE_INTERFACE, root.at)
      .message(format!(
        "`{owner}` implements `{through}`, which implements `{missing}`, so `{owner}` must \
         implement `{missing}` too"
      ))
      .primary_label("missing transitive interface")
      .help(
        "add it to this definition's `implements` entries, with the type arguments the labelled \
         entry gives it",
      );
    self.reporter.report(
      labelled(
        report,
        from,
        "implemented here, by an interface it implements",
      )
      .build(),
    );
  }

  /// Reports that the definition `root` is a root of declares no field named as `field`, a field
  /// of the root's interface whose name is written at `declared`: at the root's entry, labelled
  /// there.
  fn report_missing_field(&mut self, root: Root, field: MemberId, declared: Location) {
    let owner = Excerpt(self.builder.def_name(root.def));
    let interface = Excerpt(self.builder.def_name(root.interface));
    let name = Excerpt(self.member_spelling(field));
    let report = Diagnostic::builder(schema::MISSING_INTERFACE_FIELD, root.at)
      .message(format!(
        "`{owner}` implements `{interface}`, which declares the field `{name}`, and `{owner}` \
         declares no field `{name}`"
      ))
      .primary_label("missing interface field")
      .help("declare the field on this definition, with a type the interface's field accepts");
    self
      .reporter
      .report(labelled(report, declared, "the interface's field").build());
  }

  /// Reports that the type of `implementing`, the field of the definition `root` is a root of, is
  /// no subtype of the type `field`, the root's interface's field, declares under the root's
  /// arguments: at its name, labelled at both types and, when the root's entry writes type
  /// arguments, at the entry.
  fn report_field_type(&mut self, root: Root, field: MemberId, implementing: MemberId) {
    let Some(at) = self.builder.member_location(implementing) else {
      return;
    };
    let owner = Excerpt(self.builder.def_name(root.def));
    let interface = Excerpt(self.builder.def_name(root.interface));
    let name = Excerpt(self.member_spelling(implementing));
    let mut report = Diagnostic::builder(schema::INVALID_INTERFACE_FIELD_TYPE, at)
      .message(format!(
        "the type of `{owner}`'s field `{name}` is no subtype of the type `{interface}` declares \
         for it"
      ))
      .primary_label("invalid interface field type")
      .help(
        "give the field the type the interface declares, its non-null form, or a subtype of it",
      );
    if let Some(written) = self.type_location(implementing) {
      report = labelled(report, written, "this type");
    }
    if let Some(declared) = self.type_location(field) {
      report = labelled(report, declared, "the type the interface declares");
    }
    if self.writes_arguments(root.entry) {
      report = labelled(report, root.at, "under these type arguments");
    }
    self.reporter.report(report.build());
  }

  /// Reports that `implementing`, the field of the definition `root` is a root of, is deprecated,
  /// and `field`, the root's interface's field it implements, is not: at its name, labelled at the
  /// interface's field.
  fn report_not_deprecated(&mut self, root: Root, field: MemberId, implementing: MemberId) {
    let (Some(at), Some(declared)) = (
      self.builder.member_location(implementing),
      self.builder.member_location(field),
    ) else {
      return;
    };
    let owner = Excerpt(self.builder.def_name(root.def));
    let interface = Excerpt(self.builder.def_name(root.interface));
    let name = Excerpt(self.member_spelling(implementing));
    let report = Diagnostic::builder(schema::INTERFACE_FIELD_NOT_DEPRECATED, at)
      .message(format!(
        "`{owner}`'s field `{name}` is deprecated, and `{interface}`'s field `{name}`, which it \
         implements, is not"
      ))
      .primary_label("interface field not deprecated")
      .help("deprecate the interface's field too, or remove the deprecation here");
    self
      .reporter
      .report(labelled(report, declared, "the interface's field, not deprecated").build());
  }

  /// Reports that `implementing`, the field of the definition `root` is a root of, takes no
  /// argument named as `argument`, an argument of the interface's field it implements: at the
  /// field's name, labelled at the interface's argument.
  fn report_missing_argument(&mut self, root: Root, argument: MemberId, implementing: MemberId) {
    let (Some(at), Some(declared)) = (
      self.builder.member_location(implementing),
      self.builder.member_location(argument),
    ) else {
      return;
    };
    let owner = Excerpt(self.builder.def_name(root.def));
    let interface = Excerpt(self.builder.def_name(root.interface));
    let field = Excerpt(self.member_spelling(implementing));
    let name = Excerpt(self.member_spelling(argument));
    let report = Diagnostic::builder(schema::MISSING_INTERFACE_FIELD_ARGUMENT, at)
      .message(format!(
        "`{interface}`'s field `{field}` takes the argument `{name}`, and `{owner}`'s field \
         `{field}` does not"
      ))
      .primary_label("missing interface field argument")
      .help("add the argument to this field, with the type the interface's field gives it");
    self
      .reporter
      .report(labelled(report, declared, "the interface's argument").build());
  }

  /// Reports that `written`, an argument of `implementing`, the field of the definition `root` is
  /// a root of, is not of exactly the type `argument`, the interface's field's argument of its
  /// name, has under the root's arguments: at its name, labelled at both types and, when the
  /// root's entry writes type arguments, at the entry.
  fn report_argument_type(
    &mut self,
    root: Root,
    implementing: MemberId,
    argument: MemberId,
    written: MemberId,
  ) {
    let Some(at) = self.builder.member_location(written) else {
      return;
    };
    let owner = Excerpt(self.builder.def_name(root.def));
    let interface = Excerpt(self.builder.def_name(root.interface));
    let field = Excerpt(self.member_spelling(implementing));
    let name = Excerpt(self.member_spelling(written));
    let mut report = Diagnostic::builder(schema::INVALID_INTERFACE_FIELD_ARGUMENT_TYPE, at)
      .message(format!(
        "the argument `{name}` of `{owner}`'s field `{field}` must have exactly the type \
         `{interface}` declares for it"
      ))
      .primary_label("invalid interface field argument type")
      .help("an argument's type is the interface's exactly, its `!` included");
    if let Some(has) = self.type_location(written) {
      report = labelled(report, has, "this type");
    }
    if let Some(declared) = self.type_location(argument) {
      report = labelled(report, declared, "the type the interface declares");
    }
    if self.writes_arguments(root.entry) {
      report = labelled(report, root.at, "under these type arguments");
    }
    self.reporter.report(report.build());
  }

  /// Reports that `argument`, an argument of the field of the definition `root` is a root of that
  /// implements `field`, the interface's field, is required, and `field` declares none of its
  /// name: at its name, labelled at the interface's field.
  fn report_unexpected(&mut self, root: Root, field: MemberId, argument: MemberId) {
    let (Some(at), Some(declared)) = (
      self.builder.member_location(argument),
      self.builder.member_location(field),
    ) else {
      return;
    };
    let owner = Excerpt(self.builder.def_name(root.def));
    let interface = Excerpt(self.builder.def_name(root.interface));
    let named = Excerpt(self.member_spelling(field));
    let name = Excerpt(self.member_spelling(argument));
    let report = Diagnostic::builder(schema::UNEXPECTED_REQUIRED_ARGUMENT, at)
      .message(format!(
        "`{owner}`'s field `{named}` requires the argument `{name}`, which `{interface}`'s field \
         `{named}` does not declare"
      ))
      .primary_label("unexpected required argument")
      .help(
        "make the argument nullable, give it a default, or declare it on the interface's field",
      );
    self
      .reporter
      .report(labelled(report, declared, "the interface's field").build());
  }

  /// Whether the type occurrence `id` writes type arguments.
  fn writes_arguments(&self, id: TypeExprId) -> bool {
    self
      .builder
      .occurrence(id)
      .is_some_and(|occurrence: Occurrence<'_>| !occurrence.args.is_empty())
  }

  /// Reports, at the root `root`, that `stop` stopped the check of its definition there.
  fn report_stopped(&mut self, root: Root, stop: Stop) {
    let subject = format!(
      "`{}`'s implementation of `{}`",
      Excerpt(self.builder.def_name(root.def)),
      Excerpt(self.builder.def_name(root.interface))
    );
    self.report_limit(root.at, &subject, stop);
  }

  /// Reports, at the occurrence written at `at` of an instantiation of `def`, that `stop` stopped
  /// comparing its entries and members.
  fn report_uncompared(&mut self, at: Location, def: DefId, stop: Stop) {
    let subject = format!(
      "the entries and members `{}` holds under the type arguments it is instantiated with here",
      Excerpt(self.builder.def_name(def))
    );
    self.report_limit(at, &subject, stop);
  }

  /// Reports, at the occurrence written at `at` of an instantiation of `def`, that `first` and
  /// `later`, two items of `def`'s list `list`, are one type under its arguments.
  fn report_meeting(
    &mut self,
    at: Location,
    def: DefId,
    list: List,
    first: TypeExprId,
    later: TypeExprId,
  ) {
    let (Some(first_at), Some(later_at)) = (self.located(first), self.located(later)) else {
      return;
    };
    let named = Excerpt(self.builder.def_name(def));
    let (code, message, title, labels) = match list {
      List::Implements => (
        schema::DUPLICATE_IMPLEMENTS_INTERFACE,
        format!(
          "`{named}` is instantiated here with type arguments under which two of its `implements` \
           entries are one interface type"
        ),
        "duplicate interface",
        ("this entry", "the same interface type here"),
      ),
      List::Members => (
        schema::DUPLICATE_UNION_MEMBER,
        format!(
          "`{named}` is instantiated here with type arguments under which two of its members are \
           one type"
        ),
        "duplicate union member",
        ("this member", "the same type here"),
      ),
    };
    let report = Diagnostic::builder(code, at)
      .message(message)
      .primary_label(title)
      .help("instantiate it with type arguments under which they stay distinct");
    let report = labelled(labelled(report, first_at, labels.0), later_at, labels.1);
    self.reporter.report(report.build());
  }

  /// Reports `resource-limit` at `at`, where `stop` stopped the check of `subject`, naming the
  /// limit: one message for each way to stop.
  fn report_limit(&mut self, at: Location, subject: &str, stop: Stop) {
    // Once for each place and kind of limit, whichever phase or path met it there first: this
    // phase's steps are a kind of their own, a limit on types one kind across the phases.
    if !self.types.say_limit(at, stop.spent(Spent::Implementation)) {
      return;
    }
    let limits = self.types.limits();
    let (message, help): (String, &'static str) = match stop {
      Stop::Steps => (
        format!(
          "{subject} could not be checked within `Limits::max_implementation_steps`, {}, the \
           steps checking implementations may take",
          self.steps.max()
        ),
        "raise the bound with `Limits::with_max_implementation_steps`",
      ),
      Stop::Built(Limit::Depth) => (
        format!(
          "{subject} could not be checked: a type it reads under its type arguments nests deeper \
           than `Limits::max_generic_depth`, {}, admits",
          limits.max_generic_depth()
        ),
        "raise the bound with `Limits::with_max_generic_depth`, or nest types less deeply",
      ),
      Stop::Built(Limit::Instantiations) => (
        format!(
          "{subject} could not be checked: a type it reads under its type arguments is one more \
           instantiation of a generic definition than `Limits::max_instantiations`, {}, admits",
          limits.max_instantiations()
        ),
        "raise the bound with `Limits::with_max_instantiations`, or instantiate fewer types",
      ),
      // The match's arm alone: `instantiation()` refuses a type for its depth or for the count of
      // instantiations, and never for this limit, which counts filling and which checking an
      // implementation never draws on. No program reaches it.
      Stop::Built(Limit::Substitutions) => (
        format!(
          "{subject} could not be checked within `Limits::max_substitutions`, {}",
          limits.max_substitutions()
        ),
        "raise the bound with `Limits::with_max_substitutions`",
      ),
    };
    let kind = DiagnosticKind::ResourceLimit;
    self.reporter.report(
      Diagnostic::builder(kind.code(), at)
        .severity(kind.severity())
        .message(message)
        .primary_label(kind.title())
        .help(help)
        .build(),
    );
  }

  /// Where the type occurrence `id` is written.
  fn located(&self, id: TypeExprId) -> Option<Location> {
    self
      .builder
      .occurrence(id)
      .map(|occurrence: Occurrence<'_>| occurrence.location)
  }
}

/// Gathers into `into` the items of `def`'s list `list` that `own`, its own package, wrote and
/// whose types resolved, in order, each with its type, `sources` telling who wrote each.
fn own_items(
  builder: &ModelBuilder,
  sources: &SourceMap,
  def: DefId,
  own: PackageId,
  list: List,
  into: &mut Vec<(TypeExprId, TyId)>,
) {
  into.clear();
  let items: &[TypeExprId] = match list {
    List::Implements => builder.def_implements(def),
    List::Members => builder.def_union_members(def),
  };
  for &item in items {
    let Some(occurrence) = builder.occurrence(item) else {
      continue;
    };
    if sources.written_by(occurrence.location) != Some(own) {
      continue;
    }
    let Some(ty) = occurrence.ty else {
      continue;
    };
    if matches!(builder.ty_shape(ty), Some(Shape::Unresolved) | None) {
      continue;
    }
    into.push((item, ty));
  }
}

/// The name an entry or a member of the type `ty` is written with: its definition's, its type
/// parameter's, or its list form bounded at 8 wrappers.
fn format_type_name(builder: &ModelBuilder, ty: TyId) -> String {
  if !matches!(builder.ty_shape(ty), Some(Shape::List(_))) {
    return format!("{}", Excerpt(type_name(builder, ty)));
  }
  let mut out = String::new();
  let mut non_nulls: Vec<bool> = Vec::new();
  let mut cur = ty;
  let mut depth = 0usize;
  while let Some(Shape::List(elem)) = builder.ty_shape(cur) {
    if depth >= 8 {
      out.push('…');
      break;
    }
    out.push('[');
    non_nulls.push(builder.ty_non_null(elem));
    cur = elem;
    depth += 1;
  }
  if depth < 8 {
    let inner = Excerpt(type_name(builder, cur));
    let _ = core::fmt::Write::write_fmt(&mut out, format_args!("{inner}"));
  }
  for nn in non_nulls.into_iter().rev() {
    if nn {
      out.push('!');
    }
    out.push(']');
  }
  out
}

/// The name an entry or a member of the type `ty` is written with: its definition's, or its type
/// parameter's.
fn type_name(builder: &ModelBuilder, ty: TyId) -> &[u8] {
  match builder.ty_shape(ty) {
    Some(Shape::Named(def)) => builder.def_name(def),
    Some(Shape::Param(TypeParamRef { def, index })) => match builder.type_param(def, index) {
      Some(WrittenParam { name, .. }) => builder.spelling(name),
      None => &[],
    },
    Some(Shape::List(_) | Shape::Unresolved) | None => &[],
  }
}

/// `report` with a label saying `text` at `at`, unless `at` is a whole source, which no label
/// points at.
fn labelled(report: DiagnosticBuilder, at: Location, text: &'static str) -> DiagnosticBuilder {
  if at.is_entire() {
    report
  } else {
    report.label(at, text)
  }
}

/// Computes the set of union definitions lying on a membership cycle (directly or relayed through
/// generic union type parameters), shared by `implement` and `coerce`.
pub(super) fn cyclic_unions_of(builder: &ModelBuilder) -> BTreeSet<DefId> {
  let count = builder.def_count();
  let mut unions: Vec<DefId> = Vec::new();
  for index in 0..count {
    let id = DefId::new(index);
    if builder.def_kind(id) == Some(DefKind::Union) {
      unions.push(id);
    }
  }
  if unions.is_empty() {
    return BTreeSet::new();
  }
  let mut relay_slots: BTreeSet<(DefId, u32)> = BTreeSet::new();
  if unions
    .iter()
    .any(|&u: &DefId| builder.type_param_count(u) > 0)
  {
    let mut stack: Vec<TyId> = Vec::new();
    let mut seen: BTreeSet<TyId> = BTreeSet::new();
    loop {
      let mut changed = false;
      for &u_def in &unions {
        if builder.type_param_count(u_def) == 0 {
          continue;
        }
        for &member in builder.def_union_members(u_def) {
          let Some(ty) = builder
            .occurrence(member)
            .and_then(|occ: Occurrence<'_>| occ.ty)
          else {
            continue;
          };
          stack.clear();
          seen.clear();
          stack.push(ty);
          while let Some(cur) = stack.pop() {
            if !seen.insert(cur) {
              continue;
            }
            match builder.ty_shape(cur) {
              Some(Shape::Param(TypeParamRef { def: owner, index })) if owner == u_def => {
                if relay_slots.insert((u_def, index)) {
                  changed = true;
                }
              }
              Some(Shape::Named(target)) if unions.binary_search(&target).is_ok() => {
                for (k, &arg) in builder.ty_args(cur).iter().enumerate() {
                  if relay_slots.contains(&(target, dense(k))) {
                    stack.push(arg);
                  }
                }
              }
              _ => {}
            }
          }
        }
      }
      if !changed {
        break;
      }
    }
  }

  let on = crate::kernel::scc::on_cycle(
    unions.len(),
    unions.len(),
    |index: usize, reaches: &mut Vec<u32>| {
      let u = unions[index];
      for &member in builder.def_union_members(u) {
        let Some(ty) = builder
          .occurrence(member)
          .and_then(|occ: Occurrence<'_>| occ.ty)
        else {
          continue;
        };
        if relay_slots.is_empty() {
          if let Some(Shape::Named(target)) = builder.ty_shape(ty)
            && let Ok(ti) = unions.binary_search(&target)
          {
            reaches.push(dense(ti));
          }
          continue;
        }
        let mut stack: Vec<TyId> = vec![ty];
        let mut seen: BTreeSet<TyId> = BTreeSet::new();
        while let Some(cur) = stack.pop() {
          if !seen.insert(cur) {
            continue;
          }
          if let Some(Shape::Named(target)) = builder.ty_shape(cur)
            && let Ok(ti) = unions.binary_search(&target)
          {
            reaches.push(dense(ti));
            for (k, &arg) in builder.ty_args(cur).iter().enumerate() {
              if relay_slots.contains(&(target, dense(k))) {
                stack.push(arg);
              }
            }
          }
        }
      }
    },
  );
  let mut set = BTreeSet::new();
  for (index, &u) in unions.iter().enumerate() {
    if on.get(index).copied().unwrap_or(false) {
      set.insert(u);
    }
  }
  set
}
