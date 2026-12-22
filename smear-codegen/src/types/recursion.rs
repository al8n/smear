//! Stage 8: iterative recursion-cycle detection and boxing (design §5.3).
//!
//! Nodes are emitted structs (objects and input objects) and `@oneOf` value enums. Edges follow
//! every definition held by value (`RustType::holds`), walked iteratively in `DefId` order and
//! member order. A back edge reaching a node currently on the explicit stack marks its field or
//! variant, which is then wrapped in `Box<…>` (inside the `Option<…>` or the `Presence<…>` of a
//! nullable struct field).

use std::{
  collections::{BTreeMap, BTreeSet},
  rc::Rc,
};

use smear_compiler::graphqlx::{Cx, DefId, Diagnostic, MemberId};

use crate::{
  CodegenOptions, DiagnosticKind, RustType,
  facts::Facts,
  names::Names,
  rust_type::Lower,
  tree::{Heap, Tree},
  types::{render::Render, views, wrap},
  walk::{Disposition, Kind},
};

/// Three-color state for iterative DFS over recursion-graph nodes.
#[derive(Clone, Copy, PartialEq, Eq)]
enum State {
  Unvisited,
  OnStack,
  Done,
}

/// The fields and `@oneOf` variants marked for recursion boxing by Stage 8.
pub(crate) struct Boxes {
  marked: BTreeSet<MemberId>,
}

impl Boxes {
  /// An empty box set, used while Stage 7 runs before Stage 8.
  pub(crate) const fn empty() -> Self {
    Self {
      marked: BTreeSet::new(),
    }
  }

  /// Stage 8: finds every back edge in the recursion graph iteratively, marks its field or
  /// variant, and wraps that entry in `field_types` with `Box<…>` (updating its views, shape and
  /// lowering).
  pub(crate) fn build(
    cx: &mut Cx<'_>,
    dispositions: &[Disposition],
    facts: &Facts,
    tree: &Tree,
    names: &Names,
    options: &CodegenOptions,
    field_types: &mut BTreeMap<MemberId, RustType>,
  ) -> Self {
    let model = cx.model();
    let def_count = model.defs().len() as usize;

    type Adjacency = Vec<Option<Vec<(MemberId, Vec<DefId>)>>>;
    // Adjacency list indexed by `DefId::get()`: `Some` iff the definition is a recursion node.
    let mut adj: Adjacency = vec![None; def_count];
    for id in model.defs() {
      let kind = match dispositions.get(id.get() as usize).copied() {
        Some(Disposition::Emit(kind @ (Kind::Object | Kind::InputObject { .. }))) => kind,
        _ => continue,
      };
      let def = model.def(id);
      let edges = kind
        .members(def)
        .into_iter()
        .map(|member_id| {
          #[cfg(test)]
          crate::steps::tick();
          let targets = field_types
            .get(&member_id)
            .map(|rt| rt.holds().to_vec())
            .unwrap_or_default();
          (member_id, targets)
        })
        .collect();
      adj[id.get() as usize] = Some(edges);
    }

    let mut state = vec![State::Unvisited; def_count];
    let mut marked = BTreeSet::new();
    let mut stack: Vec<(usize, usize, usize)> = Vec::new();

    for id in model.defs() {
      let root = id.get() as usize;
      if adj[root].is_none() || state[root] != State::Unvisited {
        continue;
      }
      state[root] = State::OnStack;
      stack.push((root, 0, 0));

      while !stack.is_empty() {
        let mut next_push: Option<usize> = None;
        {
          let (node, member_idx, edge_idx) = stack.last_mut().expect("non-empty DFS stack");
          let node_edges = adj[*node].as_deref().unwrap_or(&[]);
          while *member_idx < node_edges.len() {
            #[cfg(test)]
            crate::steps::tick();
            let (member_id, targets) = &node_edges[*member_idx];
            if *edge_idx < targets.len() {
              let target = targets[*edge_idx].get() as usize;
              *edge_idx += 1;
              if adj.get(target).and_then(Option::as_ref).is_none() {
                continue;
              }
              match state[target] {
                State::OnStack => {
                  // Back edge: box this field or variant, breaking all cycles through it.
                  marked.insert(*member_id);
                  *member_idx += 1;
                  *edge_idx = 0;
                }
                State::Unvisited => {
                  next_push = Some(target);
                  break;
                }
                State::Done => {}
              }
            } else {
              *member_idx += 1;
              *edge_idx = 0;
            }
          }
        }

        if let Some(target) = next_push {
          state[target] = State::OnStack;
          stack.push((target, 0, 0));
        } else {
          let finished = stack.pop().expect("non-empty DFS stack").0;
          state[finished] = State::Done;
        }
      }
    }

    // Wrap each marked field or variant in `Box<…>` (inside `Option<…>` or `Presence<…>` when
    // nullable).
    for &member_id in &marked {
      #[cfg(test)]
      crate::steps::tick();
      if tree.heap(Heap::Box).is_none() {
        let kind = DiagnosticKind::Unsupported;
        cx.report(
          Diagnostic::builder(kind.code(), model.member(member_id).location())
            .severity(kind.severity())
            .message("this tree's tier has no `Box` path to break a recursive cycle")
            .build(),
        );
        field_types.remove(&member_id);
        continue;
      }
      let Some(rt) = field_types.get_mut(&member_id) else {
        continue;
      };
      // A hook's own type holds no definition, so it is never marked: the recipe is the base's.
      let lower = Rc::clone(rt.lower());
      let new_lower = match lower.as_ref() {
        Lower::Option(inner) => wrap::wrap_option(Lower::Box(Rc::clone(inner))),
        Lower::Presence(inner) => wrap::wrap_presence(Lower::Box(Rc::clone(inner))),
        _ => Lower::Box(Rc::clone(&lower)),
      };
      let render = Render {
        model,
        tree,
        names,
        options,
        from: Some(model.def(model.member(member_id).owner()).module()),
        qualified: None,
      };
      let Some(new_ty) = render.ty(&new_lower) else {
        continue;
      };
      let Some((shape, role_views, copy, default)) =
        views::classify(&render, facts, options, &new_ty, &new_lower)
      else {
        continue;
      };
      *rt = RustType::from_base(
        new_ty,
        shape,
        role_views,
        copy,
        default,
        Vec::new(),
        new_lower,
      );
    }

    Self { marked }
  }

  /// Whether `member` was marked for recursion boxing by Stage 8.
  #[cfg_attr(
    not(test),
    expect(
      dead_code,
      reason = "tests and later parts query whether a field was boxed"
    )
  )]
  #[inline]
  pub(crate) fn boxed(&self, member: MemberId) -> bool {
    self.marked.contains(&member)
  }
}

#[cfg(test)]
mod tests;
