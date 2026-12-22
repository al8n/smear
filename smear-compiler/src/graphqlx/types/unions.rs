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

use std::{
  collections::{BTreeMap, BTreeSet, btree_map::Entry},
  vec,
  vec::Vec,
};

use crate::{
  graphqlx::{
    DefId, DefKind, Model, NamedTy, SourceMap, TyId, TyKind, TypeExprId, TypeParamRef,
    id::{PoolRange, dense},
    positions::{Class, run},
  },
  kernel::scc,
};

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
  /// Its own members, a run of [`UnionFacts::members`].
  members: PoolRange,
  /// Its type parameters, a run of [`UnionFacts::slots`].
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
    reason = "read by the choice of a member for a value, which no value of a union has yet"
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
