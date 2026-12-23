//! Which types a schema's roots reach.
//!
//! A node is a closed type and the side it stands on, entered once. The nodes are taken in the
//! order they were entered, and each leads to the types of its positions, under its arguments:
//!
//! - an object and an interface to the types of their fields, to those of the fields' arguments on
//!   the input side, and to each interface they declare;
//! - an input object to the types of its fields;
//! - a union to its flattened members;
//! - a list, a set, a map and a `NonZero` to what they hold.
//!
//! An enum and any other scalar lead nowhere: the argument of `Ref<User>` is a name for the scalar,
//! and no value of it holds a `User`.
//!
//! # Interfaces
//!
//! An interface that the type of a position names brings each object that declares it and has no
//! type parameter, since a value there may be any of them. One that stands in `implements` entries
//! alone brings none. A generic object is never brought: it could stand for any number of types, so
//! an instantiation of it is reached where one is written on the way. A union that has an interface
//! for a member holds every object of the schema that declares it, those instantiations too, so the
//! objects of each interface are noted as they are reached.
//!
//! # What is not judged
//!
//! The analysis judges a generic definition at each instantiation that the program writes, and at
//! each one that these derive through definitions that do not grow. A reached instantiation of a
//! definition that [`Def::grows`](crate::graphqlx::Def::grows) answers for is therefore refused
//! unless [`Model::instantiations`] lists it.
//!
//! # Why it ends
//!
//! It is what bounds the walk too. No node is entered twice, so a walk without end would enter
//! types without end; and since a program has finitely many definitions, and writes finitely many
//! types, it would do so by a way on which the arguments of some type parameter are wrapped again
//! and again. That parameter's definition grows, and only finitely many of its instantiations are
//! listed: the way ends at the first that is not. A model whose graph of growth is too large to
//! build says that nothing grows, and there the budget ends the walk.

use std::{
  collections::{BTreeMap, BTreeSet},
  format,
  string::ToString,
  vec::Vec,
};

use tokora::diagnostic::Location;

use crate::graphqlx::{
  analysis::Analysis,
  code::DiagnosticKind,
  diagnostic::{Diagnostics, Excerpt},
  id::{DefId, IdRange, MemberId, PoolRange, TyId, TypeExprId, dense},
  model::{
    Collection, Def, DefKind, Member, MemberKind, Model, NamedTy, Origin, Root, RootOperation,
    TyKind,
  },
};

use super::{
  Side,
  closed::{Arg, ClosedType, Closer, Head, Passed, RowId},
  reports::Reports,
};

/// A type to start from beside the schema's roots.
#[derive(Clone, Copy)]
pub(super) struct Further {
  /// The type, a closed one.
  pub(super) ty: TyId,
  /// Where it is written.
  pub(super) at: Location,
}

/// How a node was entered first.
#[derive(Clone, Copy)]
pub(super) struct Lead {
  /// The occurrence that led there, or the definition where no occurrence did.
  pub(super) at: Location,
  /// The definition in which that occurrence stands; `None` for a root.
  within: Option<DefId>,
}

/// A closed type on one side.
#[derive(Clone, Copy)]
pub(super) struct Node {
  /// The type.
  pub(super) ty: RowId,
  /// The side.
  pub(super) side: Side,
  /// How it was entered first.
  pub(super) lead: Lead,
  /// Whether the type of a position names it, and not only `implements` entries.
  named: bool,
}

/// A member of a flattened union: a member of it or of a union among its members, however often its
/// type comes.
#[derive(Clone, Copy)]
pub(super) struct FlatMember {
  /// Its type, which is no union. An interface stands for the objects of the schema that declare
  /// it, which are known when the walk has ended.
  pub(super) ty: RowId,
  /// The union that writes it: the one flattened, or one of its members.
  pub(super) union: RowId,
  /// Its occurrence there.
  pub(super) at: TypeExprId,
  /// The way to it, a run of [`Reached::ways`]: its place among the members of the union
  /// flattened, or that of the union through which it comes, and so on down.
  pub(super) way: PoolRange,
}

/// An entry of a map: one for every map of one key and one value.
#[derive(Clone, Copy, PartialEq, Eq, PartialOrd, Ord)]
pub(super) struct MapEntry {
  /// The key, which is never null.
  pub(super) key: RowId,
  /// The value.
  pub(super) value: Arg,
  /// The side.
  pub(super) side: Side,
}

/// The type of a field, an argument or an input field as it stands in one closed type.
#[derive(Clone, Copy)]
pub(super) struct Use {
  /// The type.
  pub(super) ty: RowId,
  /// Whether it is non-null there.
  pub(super) non_null: bool,
}

/// The closed type that has a member, and the member.
#[derive(Clone, Copy, PartialEq, Eq, PartialOrd, Ord)]
pub(super) struct Held {
  /// The type.
  pub(super) ty: RowId,
  /// The member.
  pub(super) member: MemberId,
}

/// An interface that a reached type declares.
#[derive(Clone, Copy)]
pub(super) struct Declared {
  /// The interface.
  pub(super) interface: RowId,
  /// The first `implements` entry that declares it.
  pub(super) at: TypeExprId,
}

/// The root of one operation.
#[derive(Clone, Copy)]
pub(super) struct RootType {
  /// The type.
  pub(super) ty: RowId,
  /// Where the schema says so, or where its definition is when its name alone does.
  pub(super) at: Location,
}

/// What a walk found.
pub(super) struct Reached<'a> {
  /// The closed types it made, the reached ones among them, and what is left of the budget.
  pub(super) closer: Closer<'a>,
  /// The nodes, in the order they were entered.
  pub(super) nodes: Vec<Node>,
  /// Whether each field, argument and input field of a reached type is left out.
  pub(super) asked: BTreeMap<MemberId, bool>,
  /// The reached objects that declare each interface, generic ones among them.
  pub(super) implementing: BTreeMap<RowId, BTreeSet<RowId>>,
  /// The members of each reached union, as [`FlatMember`] has them.
  pub(super) flat: BTreeMap<RowId, Vec<FlatMember>>,
  /// The ways to the members of the unions, a run for each.
  pub(super) ways: Vec<u32>,
  /// The members that a reached union needs a wrapper for in a result, by the union that writes
  /// them, each with its type.
  pub(super) wrapped: BTreeMap<RowId, BTreeMap<TypeExprId, RowId>>,
  /// The entries of the reached maps, each with where a map of it was reached first.
  pub(super) entries: BTreeMap<MapEntry, Location>,
  /// The type of each member that was followed, in each closed type that has it.
  pub(super) uses: BTreeMap<Held, Use>,
  /// The interfaces that each reached object and interface declares, in the order of its
  /// entries, each once and no marker.
  pub(super) implements: BTreeMap<RowId, Vec<Declared>>,
  /// The roots, by operation: query, mutation and subscription.
  pub(super) roots: [Option<RootType>; 3],
  /// The arguments and input fields that are left out though some type has them as non-null and
  /// with no default.
  pub(super) required: Vec<MemberId>,
}

/// What a node is entered by: a type is one node on each side.
#[derive(Clone, Copy, PartialEq, Eq, PartialOrd, Ord)]
struct Key {
  /// The type.
  ty: RowId,
  /// The side.
  side: Side,
}

/// What is still to do.
#[derive(Clone, Copy)]
enum Step {
  /// To follow the positions of the node of this number.
  Visit(usize),
  /// To enter the objects that declare the interface of the node of this number.
  Bring(usize),
}

/// An `implements` entry of an object that has no type parameter.
#[derive(Clone, Copy)]
struct Entry {
  /// The object.
  object: DefId,
  /// The entry.
  at: TypeExprId,
}

/// An object that declares an interface.
#[derive(Clone, Copy)]
struct Declarer {
  /// The object.
  object: RowId,
  /// The entry that declares it.
  entry: Entry,
}

/// A union being flattened: which of its members to look at next.
#[derive(Clone, Copy)]
struct Level {
  /// The union.
  union: RowId,
  /// Its definition.
  def: DefId,
  /// The next of its members.
  next: usize,
}

/// The walk over one analysis.
struct Walk<'a, 'l, F> {
  /// The model.
  model: &'a Model,
  /// Which fields, arguments and input fields are no part of the schema.
  leaves_out: &'l F,
  /// What makes the types it meets.
  closer: Closer<'a>,
  /// The occurrence being followed, where a passed budget is reported.
  at: Location,
  /// The nodes entered.
  nodes: Vec<Node>,
  /// The place of each among them.
  by_key: BTreeMap<Key, usize>,
  /// What there was and is to do, each node visited once and brought to once at most.
  steps: Vec<Step>,
  /// The entries that name an interface's definition, by that definition, each in the model's
  /// order: taken out when its first instantiation asks.
  entries: BTreeMap<DefId, Vec<Entry>>,
  /// The objects that declare each interface among those taken out, in the model's order.
  declarers: BTreeMap<RowId, Vec<Declarer>>,
  /// The instantiations that the program writes of each definition that grows and was met.
  written: BTreeMap<DefId, BTreeSet<RowId>>,
  /// What `leaves_out` answered of each member, asked once.
  asked: BTreeMap<MemberId, bool>,
  /// The objects entered that declare each interface.
  implementing: BTreeMap<RowId, BTreeSet<RowId>>,
  /// The members of each union flattened.
  flat: BTreeMap<RowId, Vec<FlatMember>>,
  /// The ways to those members.
  ways: Vec<u32>,
  /// The wrappers met.
  wrapped: BTreeMap<RowId, BTreeMap<TypeExprId, RowId>>,
  /// The entries of maps met.
  map_entries: BTreeMap<MapEntry, Location>,
  /// The type of each member followed.
  uses: BTreeMap<Held, Use>,
  /// The interfaces declared.
  implements: BTreeMap<RowId, Vec<Declared>>,
  /// The roots.
  roots: [Option<RootType>; 3],
  /// What is left out and cannot be.
  required: Vec<MemberId>,
  /// The reports.
  reports: Reports,
}

/// Walks what the schema of `analysis`, which is ok, and `further` reach, but for the fields,
/// arguments and input fields that `leaves_out` answers `true` for, within a budget of `max` rows.
/// It answers what it found and the reports so far, to which more may be added; `Err` with them
/// when the budget was passed.
pub(super) fn walk<'a, F: Fn(Member<'_>) -> bool>(
  analysis: &'a Analysis,
  leaves_out: &F,
  further: &[Further],
  max: u32,
) -> Result<(Reached<'a>, Reports), Diagnostics> {
  let model = analysis.model();
  let mut walk = Walk {
    model,
    leaves_out,
    closer: Closer::new(model, max),
    at: Location::entire(0),
    nodes: Vec::new(),
    by_key: BTreeMap::new(),
    steps: Vec::new(),
    entries: entries(model),
    declarers: BTreeMap::new(),
    written: BTreeMap::new(),
    asked: BTreeMap::new(),
    implementing: BTreeMap::new(),
    flat: BTreeMap::new(),
    ways: Vec::new(),
    wrapped: BTreeMap::new(),
    map_entries: BTreeMap::new(),
    uses: BTreeMap::new(),
    implements: BTreeMap::new(),
    roots: [None; 3],
    required: Vec::new(),
    reports: Reports::new(analysis.ceiling()),
  };
  let passed = walk.run(further).is_err();
  if passed {
    walk.reports.passed(walk.at, walk.closer.max());
  }
  let Walk {
    closer,
    nodes,
    asked,
    implementing,
    flat,
    ways,
    wrapped,
    map_entries,
    uses,
    implements,
    roots,
    required,
    reports,
    ..
  } = walk;
  if passed {
    return Err(reports.into_list());
  }
  let reached = Reached {
    closer,
    nodes,
    asked,
    implementing,
    flat,
    ways,
    wrapped,
    entries: map_entries,
    uses,
    implements,
    roots,
    required,
  };
  Ok((reached, reports))
}

/// The `implements` entries of each object of `model` that has no type parameter, by the definition
/// each names, in the model's order: one pass over the definitions.
fn entries(model: &Model) -> BTreeMap<DefId, Vec<Entry>> {
  let mut found: BTreeMap<DefId, Vec<Entry>> = BTreeMap::new();
  for object in model.defs() {
    let of = model.def(object);
    if of.kind() != DefKind::Object || of.type_params().len() != 0 {
      continue;
    }
    for &at in of.implements() {
      if let TyKind::Named(NamedTy { def, .. }) = model.ty(model.type_expr(at).ty()).kind() {
        found.entry(def).or_default().push(Entry { object, at });
      }
    }
  }
  found
}

impl<'a, F: Fn(Member<'_>) -> bool> Walk<'a, '_, F> {
  /// Enters the roots, and does what there is to do until nothing is left.
  fn run(&mut self, further: &[Further]) -> Result<(), Passed> {
    let schema = self.model.schema();
    for (place, operation) in [
      RootOperation::Query,
      RootOperation::Mutation,
      RootOperation::Subscription,
    ]
    .into_iter()
    .enumerate()
    {
      self.roots[place] = match schema.root(operation) {
        Some(Root::Written(at)) => {
          let ty = self.follow(at, None, Side::Output, true)?;
          Some(RootType { ty, at: self.at })
        }
        Some(Root::Presumed(def)) => self.presumed(def)?,
        None => None,
      };
    }
    for &Further { ty, at } in further {
      self.at = at;
      let ty = self.closer.close(ty, None)?;
      let side = self.closer.side_of(ty);
      self.enter(ty, side, Lead { at, within: None }, true);
    }
    let mut next: usize = 0;
    while let Some(&step) = self.steps.get(next) {
      next = next.saturating_add(1);
      match step {
        Step::Visit(at) => self.visit(self.nodes[at])?,
        Step::Bring(at) => self.bring(self.nodes[at])?,
      }
    }
    Ok(())
  }

  /// Enters the root `def`, which the schema presumes by its name. One with type parameters is
  /// refused: nothing writes their arguments.
  fn presumed(&mut self, def: DefId) -> Result<Option<RootType>, Passed> {
    let of = self.model.def(def);
    let at = of.location();
    self.at = at;
    if of.type_params().len() != 0 {
      if let Some(report) = self.reports.start(DiagnosticKind::GenericArity, at) {
        let name = Excerpt(of.name().as_bytes());
        self.reports.keep(
          report
            .message(format!(
              "`{name}` is a root operation type by its name, which gives its type parameters \
               nothing"
            ))
            .help(
              "write the instantiation that is the root in a `schema` definition, or take the type \
               parameters away",
            ),
        );
      }
      return Ok(None);
    }
    let ty = self.closer.plain(def)?;
    self.enter(ty, Side::Output, Lead { at, within: None }, true);
    Ok(Some(RootType { ty, at }))
  }

  /// Enters the type that the occurrence `at` writes in a position of `within`, or in none for a
  /// root, under the arguments of `within`, and answers it. `named` says that a value stands there.
  fn follow(
    &mut self,
    at: TypeExprId,
    within: Option<RowId>,
    side: Side,
    named: bool,
  ) -> Result<RowId, Passed> {
    let occurrence = self.model.type_expr(at);
    self.at = occurrence.location();
    let ty = self.closer.close(occurrence.ty(), within)?;
    let lead = Lead {
      at: self.at,
      within: within.and_then(|within: RowId| self.closer.rows().def(within)),
    };
    self.enter(ty, side, lead, named);
    Ok(ty)
  }

  /// Enters the node of `ty` on `side`, when it is new, and says that a position names it when
  /// `named`. An introspection type, a marker, and what is no type at all, such as the directive of
  /// an application's type, are no part of a schema and have no node.
  fn enter(&mut self, ty: RowId, side: Side, lead: Lead, named: bool) {
    let model: &'a Model = self.model;
    let def = self.closer.rows().def(ty).map(|def: DefId| model.def(def));
    if let Some(def) = def
      && (def.origin() == Origin::Compat
        || def.is_marker()
        || matches!(
          def.kind(),
          DefKind::Directive | DefKind::Constant | DefKind::Alias
        ))
    {
      return;
    }
    let next = self.nodes.len();
    let at = *self.by_key.entry(Key { ty, side }).or_insert(next);
    if at == next {
      self.nodes.push(Node {
        ty,
        side,
        lead,
        named: false,
      });
      self.steps.push(Step::Visit(at));
    }
    // An interface that was entered by an `implements` entry may be named later: what it brings is
    // brought then.
    if named
      && !core::mem::replace(&mut self.nodes[at].named, true)
      && def.is_some_and(|def: Def<'_>| def.kind() == DefKind::Interface)
    {
      self.steps.push(Step::Bring(at));
    }
  }

  /// Follows every position of `node`.
  fn visit(&mut self, node: Node) -> Result<(), Passed> {
    let Node { ty, side, lead, .. } = node;
    self.at = lead.at;
    self.closer.charge(1)?;
    let Head::Def(def) = self.closer.rows().head(ty) else {
      self.hold(node);
      return Ok(());
    };
    let of = self.model.def(def);
    match of.kind() {
      DefKind::Object | DefKind::Interface => {
        if self.judged(ty, def, lead)? {
          self.fields(ty, of)?;
          self.declared(ty, of)?;
        }
      }
      DefKind::InputObject => {
        if self.judged(ty, def, lead)? {
          self.positions(of.input_fields(), ty, Side::Input)?;
        }
      }
      DefKind::Union => {
        if self.judged(ty, def, lead)? {
          self.union(ty, side)?;
        }
      }
      DefKind::Scalar => match of.collection() {
        Some(Collection::Map) => {
          self.map_entry(node);
          self.hold(node);
        }
        Some(Collection::Set) => self.hold(node),
        None if def == self.model.builtins().non_zero() => self.hold(node),
        // Nothing of it is followed, and it is a type of the schema like another.
        None => {
          self.judged(ty, def, lead)?;
        }
      },
      DefKind::Enum | DefKind::Directive | DefKind::Constant | DefKind::Alias => {}
    }
    Ok(())
  }

  /// Enters what `node`, a list or a scalar that holds values of its arguments, holds. There are as
  /// many as were paid for when its row was made.
  fn hold(&mut self, node: Node) {
    let held: Vec<Arg> = self.closer.rows().args(node.ty).to_vec();
    for arg in held {
      self.enter(arg.ty, node.side, node.lead, true);
    }
  }

  /// Notes the entry of the map `node`.
  fn map_entry(&mut self, node: Node) {
    if let Some(entry) = MapEntry::of(self.model, self.closer.rows(), node.ty, node.side) {
      self.map_entries.entry(entry).or_insert(node.lead.at);
    }
  }

  /// Follows the fields of `of`, an object or an interface, under `ty`, and their arguments.
  fn fields(&mut self, ty: RowId, of: Def<'a>) -> Result<(), Passed> {
    let model: &'a Model = self.model;
    for field in of.fields() {
      if self.position(field, ty, Side::Output)? {
        self.positions(model.member(field).arguments(), ty, Side::Input)?;
      }
    }
    Ok(())
  }

  /// Follows each of `members`, under `ty`.
  fn positions(&mut self, members: IdRange<MemberId>, ty: RowId, side: Side) -> Result<(), Passed> {
    for member in members {
      self.position(member, ty, side)?;
    }
    Ok(())
  }

  /// Follows the type of the member `id`, under `ty`, unless it is left out: whether it was
  /// followed.
  fn position(&mut self, id: MemberId, ty: RowId, side: Side) -> Result<bool, Passed> {
    let member = self.model.member(id);
    self.at = member.location();
    self.closer.charge(1)?;
    let model: &'a Model = self.model;
    let leaves_out = self.leaves_out;
    let written = member
      .ty()
      .map(|at: TypeExprId| (at, model.type_expr(at).ty()));
    if *self.asked.entry(id).or_insert_with(|| leaves_out(member)) {
      // It is asked under each type that has the member, since an argument may bring the `!`.
      if matches!(member.kind(), MemberKind::Argument | MemberKind::InputField)
        && member.default().is_none()
        && written.is_some_and(|(_, written): (_, TyId)| self.closer.non_null(written, Some(ty)))
      {
        self.required.push(id);
      }
      return Ok(false);
    }
    if let Some((at, written)) = written {
      let followed = self.follow(at, Some(ty), side, true)?;
      let non_null = self.closer.non_null(written, Some(ty));
      self.uses.insert(
        Held { ty, member: id },
        Use {
          ty: followed,
          non_null,
        },
      );
    }
    Ok(true)
  }

  /// Enters each interface that `of`, an object or an interface, declares under `ty`, and notes an
  /// object under it.
  fn declared(&mut self, ty: RowId, of: Def<'a>) -> Result<(), Passed> {
    let mut met: BTreeSet<RowId> = BTreeSet::new();
    for &entry in of.implements() {
      self.at = self.model.type_expr(entry).location();
      self.closer.charge(1)?;
      let interface = self.follow(entry, Some(ty), Side::Output, false)?;
      if of.kind() == DefKind::Object {
        self.implementing.entry(interface).or_default().insert(ty);
      }
      let marker = self
        .closer
        .rows()
        .def(interface)
        .is_some_and(|def: DefId| self.model.def(def).is_marker());
      if !marker && met.insert(interface) {
        self.implements.entry(ty).or_default().push(Declared {
          interface,
          at: entry,
        });
      }
    }
    Ok(())
  }

  /// Enters each object that declares the interface of `node`.
  fn bring(&mut self, node: Node) -> Result<(), Passed> {
    self.at = node.lead.at;
    self.closer.charge(1)?;
    for Declarer { object, entry } in self.declaring(node.ty)? {
      self.closer.charge(1)?;
      let lead = Lead {
        at: self.model.type_expr(entry.at).location(),
        within: Some(entry.object),
      };
      self.enter(object, Side::Output, lead, false);
    }
    Ok(())
  }

  /// The objects with no type parameter that declare the very interface `interface`, in the model's
  /// order. The entries that name its definition are looked at when its first instantiation asks,
  /// each once.
  fn declaring(&mut self, interface: RowId) -> Result<Vec<Declarer>, Passed> {
    let entries = self
      .closer
      .rows()
      .def(interface)
      .and_then(|def: DefId| self.entries.remove(&def));
    for entry in entries.unwrap_or_default() {
      self.closer.charge(1)?;
      let declared = self
        .closer
        .close(self.model.type_expr(entry.at).ty(), None)?;
      let object = self.closer.plain(entry.object)?;
      let declarers = self.declarers.entry(declared).or_default();
      // An object's entries stand together, and two of them may be one interface here.
      if declarers
        .last()
        .is_none_or(|last: &Declarer| last.object != object)
      {
        declarers.push(Declarer { object, entry });
      }
    }
    Ok(self.declarers.get(&interface).cloned().unwrap_or_default())
  }

  /// Enters the members of the union `ty`: for an interface, each object that declares it, since
  /// GraphQL's unions hold objects alone.
  ///
  /// Two members may be one type in GraphQL, though the analysis tells them apart. In a result they
  /// are one, and in an input they are refused, since a value would not say which of them it is.
  fn union(&mut self, ty: RowId, side: Side) -> Result<(), Passed> {
    let mut met: BTreeMap<RowId, TypeExprId> = BTreeMap::new();
    for FlatMember {
      ty: member,
      union,
      at,
      ..
    } in self.flatten(ty)?
    {
      let lead = Lead {
        at: self.model.type_expr(at).location(),
        within: self.closer.rows().def(union),
      };
      self.at = lead.at;
      let kind = self.kind(member);
      if kind == Some(DefKind::Interface) {
        for Declarer { object, .. } in self.declaring(member)? {
          self.closer.charge(1)?;
          self.enter(object, side, lead, true);
        }
        continue;
      }
      if let Some(&first) = met.get(&member) {
        if side == Side::Input {
          self.report_twin(ty, member, lead.at, first);
        }
        continue;
      }
      met.insert(member, at);
      if side == Side::Output && kind != Some(DefKind::Object) {
        self.wrapped.entry(union).or_default().insert(at, member);
      }
      self.enter(member, side, lead, true);
    }
    Ok(())
  }

  /// The members of the union `union`, in order, found once. One that is a union stands for its own
  /// members, in its place, and one that comes twice is not entered again.
  ///
  /// A union that is no member of itself leads to finitely many, which the analysis has seen to.
  fn flatten(&mut self, union: RowId) -> Result<Vec<FlatMember>, Passed> {
    if let Some(found) = self.flat.get(&union) {
      return Ok(found.clone());
    }
    let model: &'a Model = self.model;
    let mut found: Vec<FlatMember> = Vec::new();
    let mut entered: BTreeSet<RowId> = BTreeSet::from([union]);
    let mut levels: Vec<Level> = Vec::new();
    levels.extend(self.level(union));
    while let Some(level) = levels.last_mut() {
      let Level { union, def, next } = *level;
      let Some(&at) = model.def(def).union_members().get(next) else {
        levels.pop();
        continue;
      };
      level.next = next.saturating_add(1);
      let occurrence = model.type_expr(at);
      self.at = occurrence.location();
      self.closer.charge(1)?;
      let ty = self.closer.close(occurrence.ty(), Some(union))?;
      if self.kind(ty) != Some(DefKind::Union) {
        // The way is as long as the unions are deep, and is paid for as it is written.
        self.closer.charge(dense(levels.len()).saturating_sub(1))?;
        let start = dense(self.ways.len());
        self.ways.extend(
          levels
            .iter()
            .map(|level: &Level| dense(level.next).saturating_sub(1)),
        );
        let way = PoolRange {
          start,
          end: dense(self.ways.len()),
        };
        found.push(FlatMember { ty, union, at, way });
        continue;
      }
      let lead = Lead {
        at: self.at,
        within: Some(def),
      };
      if entered.insert(ty)
        && let Some(level) = self.level(ty)
        && self.judged(ty, level.def, lead)?
      {
        levels.push(level);
      }
    }
    self.flat.insert(union, found.clone());
    Ok(found)
  }

  /// The members of `union`, from the first on.
  fn level(&self, union: RowId) -> Option<Level> {
    let def = self.closer.rows().def(union)?;
    Some(Level {
      union,
      def,
      next: 0,
    })
  }

  /// The kind of the definition of `ty`; `None` for a list.
  fn kind(&self, ty: RowId) -> Option<DefKind> {
    let def = self.closer.rows().def(ty)?;
    Some(self.model.def(def).kind())
  }

  /// Whether the analysis judged `ty`, a type of `def` that `lead` led to: whether `def` does not
  /// grow, or the program writes `ty`. Reports it when it did not.
  ///
  /// It is asked of rows, so a written `Box<User>` serves `Box<User!>` where the two are one type.
  fn judged(&mut self, ty: RowId, def: DefId, lead: Lead) -> Result<bool, Passed> {
    let model: &'a Model = self.model;
    if !model.def(def).grows() {
      return Ok(true);
    }
    let written = match self.written.get(&def) {
      Some(written) => written.contains(&ty),
      None => {
        let mut written: BTreeSet<RowId> = BTreeSet::new();
        for &instantiation in model.instantiations(def) {
          self.closer.charge(1)?;
          written.insert(self.closer.close(instantiation, None)?);
        }
        let contains = written.contains(&ty);
        self.written.insert(def, written);
        contains
      }
    };
    if !written {
      self.report_unwritten(ty, def, lead);
    }
    Ok(written)
  }

  /// Reports `ty`, an instantiation of `def`, which grows, that `lead` led to and that is
  /// written nowhere.
  fn report_unwritten(&mut self, ty: RowId, def: DefId, lead: Lead) {
    let kind = DiagnosticKind::UnboundedInstantiation;
    let Some(report) = self.reports.start(kind, lead.at) else {
      return;
    };
    let text = ClosedType::new(self.model, self.closer.rows(), ty).to_string();
    let written = Excerpt(text.as_bytes());
    let name = Excerpt(self.model.def(def).name().as_bytes());
    let mut help = format!(
      "only an instantiation that the program writes is judged and lowered: write `{written}` \
       itself once, as in `type {name}Alias = {written}`; one that an alias only holds, under a \
       list or in an argument, is not written by it"
    );
    if lead.within == Some(def) {
      help
        .push_str("; it leads to a larger one in turn, so leave the member out, or end the growth");
    }
    self.reports.keep(
      report
        .message(format!(
          "the instantiation `{written}` of a definition that grows is written nowhere"
        ))
        .primary_label("this derives it")
        .help(help),
    );
  }

  /// Reports that the member at `at` of the union `union`, which an input holds, is `member`, as
  /// the one at `first` is.
  fn report_twin(&mut self, union: RowId, member: RowId, at: Location, first: TypeExprId) {
    let Some(report) = self.reports.start(DiagnosticKind::LoweredNameCollision, at) else {
      return;
    };
    let rows = self.closer.rows();
    let member = ClosedType::new(self.model, rows, member).to_string();
    let union = ClosedType::new(self.model, rows, union).to_string();
    let (member, union) = (Excerpt(member.as_bytes()), Excerpt(union.as_bytes()));
    self.reports.keep(
      report
        .message(format!(
          "`{member}` is a member of `{union}` twice in GraphQL, where an input could not say \
           which of the two it is"
        ))
        .label(
          self.model.type_expr(first).location(),
          "the other member is here",
        )
        .help("keep one of the two: they differ by a `!` that GraphQL does not tell apart"),
    );
  }
}
