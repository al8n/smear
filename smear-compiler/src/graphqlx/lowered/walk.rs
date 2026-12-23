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
//! an instantiation of it is reached where one is written on the way.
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
  vec,
  vec::Vec,
};

use tokora::{SimpleSpan, diagnostic::Location};

use crate::graphqlx::{
  analysis::Analysis,
  code::DiagnosticKind,
  diagnostic::{Collector, Diagnostic, Diagnostics, Excerpt},
  id::{DefId, IdRange, MemberId, PoolRange, TyId, TypeExprId, dense},
  model::{Collection, Def, DefKind, Member, Model, NamedTy, Origin, Root, RootOperation, TyKind},
  types::unions::Sides,
};

use super::{
  Side,
  closed::{Arg, ClosedType, Closer, Head, Passed, RowId, Rows},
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

/// A member of a flattened union.
#[derive(Clone, Copy)]
pub(super) struct FlatMember {
  /// Its type, which is no union and no interface.
  pub(super) ty: RowId,
  /// The union that writes it: the one flattened, or one of its members.
  pub(super) union: RowId,
  /// Its occurrence there, which for an object may be that of an interface it declares.
  pub(super) at: TypeExprId,
}

/// The object that holds a member of a union that is no object itself.
#[derive(Clone, Copy, PartialEq, Eq, PartialOrd, Ord)]
pub(super) struct Wrapped {
  /// The union that writes the member.
  pub(super) union: RowId,
  /// The member.
  pub(super) at: TypeExprId,
  /// The member's type.
  pub(super) ty: RowId,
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

/// What a walk found.
pub(super) struct Reached {
  /// Every closed type it made, the reached ones among them.
  pub(super) rows: Rows,
  /// The nodes, in the order they were entered.
  pub(super) nodes: Vec<Node>,
  /// The members of the reached unions, a run for each.
  pub(super) members: Vec<FlatMember>,
  /// Each reached union's run of `members`.
  pub(super) flat: BTreeMap<RowId, PoolRange>,
  /// The wrappers that the reached unions need in a result.
  pub(super) wrapped: BTreeSet<Wrapped>,
  /// The entries of the reached maps, each with where a map of it was reached first.
  pub(super) entries: BTreeMap<MapEntry, Location>,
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

/// Where a report stands and what it says, by which one is said once.
#[derive(Clone, Copy, PartialEq, Eq, PartialOrd, Ord)]
struct Said {
  /// Its source.
  source: u32,
  /// Where its span starts.
  start: usize,
  /// Where its span ends.
  end: usize,
  /// Its code.
  kind: DiagnosticKind,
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
  /// The members of the unions flattened, a run for each.
  members: Vec<FlatMember>,
  /// Each one's run.
  flat: BTreeMap<RowId, PoolRange>,
  /// The wrappers met.
  wrapped: BTreeSet<Wrapped>,
  /// The entries of maps met.
  map_entries: BTreeMap<MapEntry, Location>,
  /// The reports.
  reports: Collector,
  /// Which were said.
  said: BTreeSet<Said>,
}

/// Walks what the schema of `analysis`, which is ok, and `further` reach, but for the fields,
/// arguments and input fields that `leaves_out` answers `true` for, within a budget of `max` rows.
/// `Err` with what was refused.
pub(super) fn walk<F: Fn(Member<'_>) -> bool>(
  analysis: &Analysis,
  leaves_out: &F,
  further: &[Further],
  max: u32,
) -> Result<Reached, Diagnostics> {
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
    members: Vec::new(),
    flat: BTreeMap::new(),
    wrapped: BTreeSet::new(),
    map_entries: BTreeMap::new(),
    reports: Collector::new(analysis.ceiling()),
    said: BTreeSet::new(),
  };
  if let Err(Passed) = walk.run(further) {
    walk.report_passed();
  }
  let Walk {
    closer,
    nodes,
    members,
    flat,
    wrapped,
    map_entries,
    reports,
    ..
  } = walk;
  let reports = reports.finish();
  if reports.has_errors() {
    return Err(reports);
  }
  Ok(Reached {
    rows: closer.into_rows(),
    nodes,
    members,
    flat,
    wrapped,
    entries: map_entries,
  })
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
    for operation in [
      RootOperation::Query,
      RootOperation::Mutation,
      RootOperation::Subscription,
    ] {
      match schema.root(operation) {
        Some(Root::Written(at)) => self.follow(at, None, Side::Output, true)?,
        Some(Root::Presumed(def)) => self.presumed(def)?,
        None => {}
      }
    }
    for &Further { ty, at } in further {
      self.at = at;
      let ty = self.closer.close(ty, None)?;
      self.enter(ty, self.side_of(ty), Lead { at, within: None }, true);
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
  fn presumed(&mut self, def: DefId) -> Result<(), Passed> {
    let of = self.model.def(def);
    let at = of.location();
    self.at = at;
    if of.type_params().len() != 0 {
      let name = Excerpt(of.name().as_bytes());
      let kind = DiagnosticKind::GenericArity;
      let report = Diagnostic::builder(kind.code(), at)
        .severity(kind.severity())
        .message(format!(
          "`{name}` is a root operation type by its name, which gives its type parameters nothing"
        ))
        .primary_label(kind.title())
        .help(
          "write the instantiation that is the root in a `schema` definition, or take the type \
           parameters away",
        )
        .build();
      self.report(at, kind, report);
      return Ok(());
    }
    let ty = self.closer.plain(def)?;
    self.enter(ty, Side::Output, Lead { at, within: None }, true);
    Ok(())
  }

  /// Enters the type that the occurrence `at` writes in a position of `within`, or in none for a
  /// root, under the arguments of `within`. `named` says that a value stands there.
  fn follow(
    &mut self,
    at: TypeExprId,
    within: Option<RowId>,
    side: Side,
    named: bool,
  ) -> Result<(), Passed> {
    let occurrence = self.model.type_expr(at);
    self.at = occurrence.location();
    let ty = self.closer.close(occurrence.ty(), within)?;
    let lead = Lead {
      at: self.at,
      within: within.and_then(|within: RowId| self.closer.rows().def(within)),
    };
    self.enter(ty, side, lead, named);
    Ok(())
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
    if let &[key, value] = self.closer.rows().args(node.ty) {
      let entry = MapEntry {
        key: key.ty,
        value,
        side: node.side,
      };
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

  /// Follows the type of `member`, under `ty`, unless it is left out: whether it was followed.
  fn position(&mut self, member: MemberId, ty: RowId, side: Side) -> Result<bool, Passed> {
    let member = self.model.member(member);
    self.at = member.location();
    self.closer.charge(1)?;
    if (self.leaves_out)(member) {
      return Ok(false);
    }
    if let Some(at) = member.ty() {
      self.follow(at, Some(ty), side, true)?;
    }
    Ok(true)
  }

  /// Enters each interface that `of`, an object or an interface, declares under `ty`.
  fn declared(&mut self, ty: RowId, of: Def<'a>) -> Result<(), Passed> {
    for &entry in of.implements() {
      self.at = self.model.type_expr(entry).location();
      self.closer.charge(1)?;
      self.follow(entry, Some(ty), Side::Output, false)?;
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

  /// Enters the members of the union `ty`, and in a result notes the wrapper of each that is no
  /// object.
  fn union(&mut self, ty: RowId, side: Side) -> Result<(), Passed> {
    let members = self.flatten(ty)?;
    for at in members.start..members.end {
      let FlatMember { ty, union, at } = self.members[at as usize];
      let lead = Lead {
        at: self.model.type_expr(at).location(),
        within: self.closer.rows().def(union),
      };
      if side == Side::Output && self.kind(ty) != Some(DefKind::Object) {
        self.wrapped.insert(Wrapped { union, at, ty });
      }
      self.enter(ty, side, lead, true);
    }
    Ok(())
  }

  /// The members of the union `union`, in order, found once. One that is a union stands for its own
  /// members, in its place, and one that is an interface for the objects that declare it. An object
  /// that comes twice is kept at its first place, and a union that comes twice is not entered
  /// again.
  ///
  /// A union that is no member of itself leads to finitely many, which the analysis has seen to.
  fn flatten(&mut self, union: RowId) -> Result<PoolRange, Passed> {
    if let Some(&found) = self.flat.get(&union) {
      return Ok(found);
    }
    let model: &'a Model = self.model;
    let start = dense(self.members.len());
    let mut entered: BTreeSet<RowId> = BTreeSet::from([union]);
    let mut objects: BTreeSet<RowId> = BTreeSet::new();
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
      match self.kind(ty) {
        Some(DefKind::Union) => {
          if entered.insert(ty)
            && let Some(level) = self.level(ty)
            && self.judged(
              ty,
              level.def,
              Lead {
                at: self.at,
                within: Some(def),
              },
            )?
          {
            levels.push(level);
          }
        }
        Some(DefKind::Interface) => {
          for Declarer { object, .. } in self.declaring(ty)? {
            self.closer.charge(1)?;
            if objects.insert(object) {
              self.members.push(FlatMember {
                ty: object,
                union,
                at,
              });
            }
          }
        }
        Some(DefKind::Object) => {
          if objects.insert(ty) {
            self.members.push(FlatMember { ty, union, at });
          }
        }
        Some(_) | None => self.members.push(FlatMember { ty, union, at }),
      }
    }
    let found = PoolRange {
      start,
      end: dense(self.members.len()),
    };
    self.flat.insert(union, found);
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

  /// The side that `ty` stands on where nothing says it: the input side when only an input can hold
  /// it, for what lies in it under lists, collections and unions, and else the output side.
  ///
  /// What a union holds is the analysis's to say, for all its instantiations at once, so this reads
  /// the parts of `ty` alone and follows no member.
  fn side_of(&self, ty: RowId) -> Side {
    let model: &'a Model = self.model;
    let (rows, unions) = (self.closer.rows(), model.unions());
    let mut met: BTreeSet<RowId> = BTreeSet::new();
    let mut pending: Vec<RowId> = vec![ty];
    while let Some(ty) = pending.pop() {
      if !met.insert(ty) {
        continue;
      }
      let held = rows.args(ty).iter().map(|arg: &Arg| arg.ty);
      let Head::Def(def) = rows.head(ty) else {
        pending.extend(held);
        continue;
      };
      let of = model.def(def);
      let sides = if of.kind() == DefKind::Union {
        pending.extend(
          (0..)
            .zip(held)
            .filter(|&(index, _): &(u32, RowId)| unions.holds(def, index))
            .map(|(_, ty): (u32, RowId)| ty),
        );
        unions.refuses(def)
      } else if of.collection().is_some() {
        pending.extend(held);
        Sides::default()
      } else {
        Sides::of(of.kind())
      };
      // The analysis has refused a union of both.
      if sides.no_output {
        return Side::Input;
      }
      if sides.no_input {
        return Side::Output;
      }
    }
    Side::Output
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
    let text = ClosedType::new(self.model, self.closer.rows(), ty).to_string();
    let written = Excerpt(text.as_bytes());
    let name = Excerpt(self.model.def(def).name().as_bytes());
    let mut help = format!(
      "only an instantiation that the program writes is judged and lowered: write `{written}` \
       once, as in `type {name}Alias = {written}`"
    );
    if lead.within == Some(def) {
      help
        .push_str("; it leads to a larger one in turn, so leave the member out, or end the growth");
    }
    let kind = DiagnosticKind::UnboundedInstantiation;
    let report = Diagnostic::builder(kind.code(), lead.at)
      .severity(kind.severity())
      .message(format!(
        "the instantiation `{written}` of a definition that grows is written nowhere"
      ))
      .primary_label("this derives it")
      .help(help)
      .build();
    self.report(lead.at, kind, report);
  }

  /// Reports that the budget is passed, at the occurrence being followed.
  fn report_passed(&mut self) {
    let kind = DiagnosticKind::ResourceLimit;
    let report = Diagnostic::builder(kind.code(), self.at)
      .severity(kind.severity())
      .message(format!(
        "the lowering makes more rows than `Lowering::with_max_rows`, {}, admits",
        self.closer.max()
      ))
      .primary_label(kind.title())
      .help(
        "raise the bound with `Lowering::with_max_rows`, or leave members out with \
         `Lowering::without`",
      )
      .build();
    self.report(self.at, kind, report);
  }

  /// Keeps `report`, of `kind` and at `at`, unless one of its code was said there: many
  /// instantiations may repeat one mistake.
  fn report(&mut self, at: Location, kind: DiagnosticKind, report: Diagnostic) {
    let new = at.span().is_none_or(|span: SimpleSpan| {
      self.said.insert(Said {
        source: at.source(),
        start: span.start(),
        end: span.end(),
        kind,
      })
    });
    if new {
      self.reports.report(report);
    }
  }
}
