//! What a value can reach: which input objects a value of a type can hold, through which
//! arguments, fields and union members, over every package together, and so whether it can hold a `TypeRef`.
//!
//! `core`'s `TypeRef` names a definition, and only a directive's arguments may hold one: an input
//! object one of whose fields is, under lists alone, a `TypeRef` may be reached from directives'
//! arguments and from nothing an operation writes. [`Reach`] answers, for a type, the field of type
//! `TypeRef` a value of it can hold, through lists, collections' arguments, unions and input
//! objects, each of their arguments that a value of it holds ([`Positions::holds`]), which an input
//! object's fields and a union's members alone say: a directive applied to one, and that directive's arguments, are metadata,
//! which no value holds. A scalar that is no collection hides its arguments, which no value of it
//! holds. A `TypeRef` itself, or a list of it, answers nothing: where it stands is judged where it
//! is written.
//!
//! # The graph
//!
//! Its nodes are every input object and every union of the model, every package's, and each
//! interned type they reach, each `TyId` once. An input object leads to the complete type of each
//! of its fields, every contribution's, in member order; a union to each of its members' types; a
//! list to its element; a collection to each argument; a named type of an input object or a union
//! to that definition, and to each argument a value of it holds. Nothing leads out of any other
//! type. A union that has `TypeRef` for a member is refused where the member is written, and is no
//! seed. The input objects one of whose fields
//! is, under lists alone, `TypeRef` are the seeds, each with the first such field in member order;
//! a breadth-first walk back along the edges from them taints every node that reaches one, with
//! the field of the node it was reached from. What is kept is each definition tainted, with its
//! field; the graph is dropped.
//!
//! # Why the whole program
//!
//! An input object of one package may be reached from a field argument of another: a dependency
//! may hold `input Binding { type: TypeRef! }` and take it in a directive's argument alone, which
//! is metadata, and the root package write `f(b: ^::geo::Binding)`, which an operation sets. A
//! pass over one package at a time would judge the dependency alone and find nothing; this graph
//! holds every input object and union of every package. The tier phase's graph is another: this one follows
//! what a value can hold, and a tier counts a type argument a value cannot hold.
//!
//! # What it costs
//!
//! [`Reach::of`] looks once at each input object's fields and each union's members; enters each type in the closure of
//! their complete types once, reading its arguments once; and walks the reversed edges once. A
//! query is answered once for each type asked, with an explicit stack, each type under it once,
//! and kept, with the definition the type names under its lists, a list's made in one step from its
//! element's: a report that names it reads that kept answer, and walks no list. Every table is
//! keyed by the model's ids, in ordered maps and sorted lists, with a logarithm for each lookup.
//! Nothing recurses.

use std::{collections::BTreeMap, vec::Vec};

use crate::graphqlx::{
  DefId, DefKind, MemberId, Model, NamedTy, TyId, TyKind, id::dense, positions::Positions,
};

/// Which input objects and unions can hold a `TypeRef`, each with the field it can reach first, and
/// the answer for each type asked.
///
/// A rule keeps one for its walk and makes it in `begin`: what it holds is keyed by the model's
/// ids. [`Analysis::type_ref_holders`](crate::graphqlx::Analysis::type_ref_holders) makes one for
/// each call, and answers its input objects and unions.
#[derive(Default)]
pub(crate) struct Reach {
  /// Each input object and union a value of which can hold a `TypeRef`, with the field of that type
  /// the walk found first.
  tainted: BTreeMap<DefId, MemberId>,
  /// Each type asked about, with its answer.
  asked: BTreeMap<TyId, Answer>,
  /// The types still to answer, each with whether its children were pushed above it.
  stack: Vec<Visit>,
}

/// A type still to answer: [`Reach`]'s stack holds them.
#[derive(Clone, Copy)]
struct Visit {
  /// The type.
  ty: TyId,
  /// Whether its children were pushed above it.
  expanded: bool,
}

/// What [`Reach`] answers for a type, made once from its children's answers.
#[derive(Clone, Copy, Default)]
struct Answer {
  /// The input field of type `TypeRef` a value of it can hold, the first the walk found.
  field: Option<MemberId>,
  /// The definition it names under its lists, when it names one: what a report names.
  named: Option<DefId>,
}

impl Reach {
  /// What can reach a `TypeRef` in `model`, every package's input objects and unions together,
  /// `positions` saying which arguments of one a value of it holds.
  pub(crate) fn of(model: &Model, positions: &Positions) -> Self {
    let type_ref = model.builtins().type_ref();
    let containers: Vec<DefId> = model
      .defs()
      .into_iter()
      .filter(|def: &DefId| is_container(model.def(*def).kind()))
      .collect();
    if containers.is_empty() {
      return Self::default();
    }
    // The nodes: the input objects and the unions first, then each type they reach.
    let mut types: BTreeMap<TyId, u32> = BTreeMap::new();
    let mut edges: Vec<(u32, u32)> = Vec::new();
    let mut seeds: Vec<(u32, MemberId)> = Vec::new();
    let mut stack: Vec<TyId> = Vec::new();
    let mut type_ref_lists: BTreeMap<TyId, bool> = BTreeMap::new();
    let mut peel_trail: Vec<TyId> = Vec::new();
    let first = dense(containers.len());
    let node_of = |types: &mut BTreeMap<TyId, u32>, stack: &mut Vec<TyId>, ty: TyId| -> u32 {
      if let Some(node) = types.get(&ty) {
        return *node;
      }
      let node = first.saturating_add(dense(types.len()));
      types.insert(ty, node);
      stack.push(ty);
      node
    };
    for (index, &container) in containers.iter().enumerate() {
      let node = dense(index);
      let definition = model.def(container);
      for &member in definition.union_members() {
        let to = node_of(&mut types, &mut stack, model.type_expr(member).ty());
        edges.push((node, to));
      }
      let mut seeded = false;
      for field in definition.input_fields() {
        let Some(occurrence) = model.member(field).ty() else {
          continue;
        };
        let ty = model.type_expr(occurrence).ty();
        if !seeded && holds_type_ref(model, ty, type_ref, &mut type_ref_lists, &mut peel_trail) {
          seeds.push((node, field));
          seeded = true;
        }
        let to = node_of(&mut types, &mut stack, ty);
        edges.push((node, to));
      }
    }
    while let Some(ty) = stack.pop() {
      let Some(&from) = types.get(&ty) else {
        continue;
      };
      match model.ty(ty).kind() {
        TyKind::List(element) => {
          let to = node_of(&mut types, &mut stack, element);
          edges.push((from, to));
        }
        TyKind::Named(NamedTy { def, args }) => {
          let definition = model.def(def);
          if definition.collection().is_some() {
            for arg in args {
              let to = node_of(&mut types, &mut stack, *arg);
              edges.push((from, to));
            }
          } else if is_container(definition.kind()) {
            if let Ok(index) = containers.binary_search(&def) {
              edges.push((from, dense(index)));
            }
            for (index, arg) in args.iter().enumerate() {
              if positions.holds(def, dense(index)) {
                let to = node_of(&mut types, &mut stack, *arg);
                edges.push((from, to));
              }
            }
          }
        }
        TyKind::Param(_) | TyKind::Unresolved => {}
      }
    }
    // The edges reversed, by their target, and the walk back from the seeds.
    let count = (first as usize).saturating_add(types.len());
    let mut reversed: Vec<(u32, u32)> = edges
      .iter()
      .map(|&(from, to): &(u32, u32)| (to, from))
      .collect();
    reversed.sort_unstable();
    let mut witness: Vec<Option<MemberId>> = Vec::with_capacity(count);
    witness.resize(count, None);
    let mut queue: Vec<u32> = Vec::new();
    let mut at = 0usize;
    for &(node, field) in &seeds {
      if let Some(slot) = witness.get_mut(node as usize) {
        *slot = Some(field);
        queue.push(node);
      }
    }
    while let Some(&node) = queue.get(at) {
      at = at.saturating_add(1);
      let Some(field) = witness.get(node as usize).copied().flatten() else {
        continue;
      };
      let from = reversed.partition_point(|&(to, _): &(u32, u32)| to < node);
      let to = reversed.partition_point(|&(to, _): &(u32, u32)| to <= node);
      for &(_, source) in reversed.get(from..to).unwrap_or(&[]) {
        if let Some(slot) = witness.get_mut(source as usize)
          && slot.is_none()
        {
          *slot = Some(field);
          queue.push(source);
        }
      }
    }
    let mut tainted: BTreeMap<DefId, MemberId> = BTreeMap::new();
    for (index, &container) in containers.iter().enumerate() {
      if let Some(field) = witness.get(index).copied().flatten() {
        tainted.insert(container, field);
      }
    }
    Self {
      tainted,
      asked: BTreeMap::new(),
      stack: Vec::new(),
    }
  }

  /// Each input object and each union a value of which can hold a `TypeRef`, in id order, with the
  /// field of that type the walk found first.
  pub(crate) fn holders(&self) -> Vec<(DefId, MemberId)> {
    self
      .tainted
      .iter()
      .map(|(&def, &field): (&DefId, &MemberId)| (def, field))
      .collect()
  }

  /// The input field of type `TypeRef` a value of `ty`, of `model`, can hold, through lists,
  /// collections' arguments, unions and input objects, each of their arguments that a value of it
  /// holds by `positions`, the first one the walk found; `None` when it can hold none. A `TypeRef`
  /// itself, and a list of it, answer `None`.
  pub(crate) fn type_ref(
    &mut self,
    model: &Model,
    positions: &Positions,
    ty: TyId,
  ) -> Option<MemberId> {
    self.answer(model, positions, ty).field
  }

  /// The definition `ty`, of `model`, names under its lists, when it names one: kept with what a
  /// value of it can reach, so a report that names it after [`type_ref`](Self::type_ref) answered
  /// the type reads one kept answer, and walks none of its lists.
  pub(crate) fn named(&mut self, model: &Model, positions: &Positions, ty: TyId) -> Option<DefId> {
    self.answer(model, positions, ty).named
  }

  /// What `ty`, of `model`, answers, `positions` saying which arguments of an input object or a
  /// union a value of it holds: made once for the walk, with an explicit stack, each type under it that is not
  /// answered yet before it, and kept.
  fn answer(&mut self, model: &Model, positions: &Positions, ty: TyId) -> Answer {
    if let Some(answer) = self.asked.get(&ty) {
      return *answer;
    }
    self.stack.clear();
    self.stack.push(Visit {
      ty,
      expanded: false,
    });
    while let Some(Visit {
      ty: next,
      expanded: pushed,
    }) = self.stack.pop()
    {
      if self.asked.contains_key(&next) {
        continue;
      }
      let answer = match model.ty(next).kind() {
        TyKind::List(element) => {
          if !pushed {
            self.stack.push(Visit {
              ty: next,
              expanded: true,
            });
            self.stack.push(Visit {
              ty: element,
              expanded: false,
            });
            continue;
          }
          // A list holds what its element holds, and names what its element names.
          self.asked.get(&element).copied().unwrap_or_default()
        }
        TyKind::Named(NamedTy { def, args }) => {
          let definition = model.def(def);
          let container = is_container(definition.kind());
          let field = if container && let Some(field) = self.tainted.get(&def) {
            Some(*field)
          } else if definition.collection().is_some() || container {
            // What a value of it holds: each argument of a collection, and each argument of an
            // input object or a union that a value of it holds.
            let held = |index: usize| -> bool { !container || positions.holds(def, dense(index)) };
            if !pushed {
              self.stack.push(Visit {
                ty: next,
                expanded: true,
              });
              for (index, arg) in args.iter().enumerate().rev() {
                if held(index) {
                  self.stack.push(Visit {
                    ty: *arg,
                    expanded: false,
                  });
                }
              }
              continue;
            }
            args
              .iter()
              .enumerate()
              .filter(|&(index, _): &(usize, &TyId)| held(index))
              .find_map(|(_, arg): (usize, &TyId)| {
                self.asked.get(arg).and_then(|answer: &Answer| answer.field)
              })
          } else {
            None
          };
          Answer {
            field,
            named: Some(def),
          }
        }
        TyKind::Param(_) | TyKind::Unresolved => Answer::default(),
      };
      self.asked.insert(next, answer);
    }
    self.asked.get(&ty).copied().unwrap_or_default()
  }
}

/// Whether a value of a definition of `kind` holds what the definition's own types say: an input
/// object's fields, or a union's members.
const fn is_container(kind: DefKind) -> bool {
  matches!(kind, DefKind::InputObject | DefKind::Union)
}

/// Whether `ty`, of `model`, is, under lists alone, `type_ref`, memoizing every visited list
/// suffix in `cache` so shared list chains are walked once.
fn holds_type_ref(
  model: &Model,
  ty: TyId,
  type_ref: DefId,
  cache: &mut BTreeMap<TyId, bool>,
  trail: &mut Vec<TyId>,
) -> bool {
  trail.clear();
  let mut cur = ty;
  let answer = loop {
    if let Some(&known) = cache.get(&cur) {
      break known;
    }
    match model.ty(cur).kind() {
      TyKind::List(element) => {
        trail.push(cur);
        cur = element;
      }
      TyKind::Named(NamedTy { def, .. }) => break def == type_ref,
      TyKind::Param(_) | TyKind::Unresolved => break false,
    }
  };
  for &visited in trail.iter() {
    cache.insert(visited, answer);
  }
  answer
}
