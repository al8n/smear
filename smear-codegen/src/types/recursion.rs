//! Stage 8: iterative recursion-cycle detection and boxing (design §5.3).
//!
//! Nodes are emitted structs (objects and input objects), `@oneOf` value enums, and the open enums: the
//! value enums of interfaces, and unions. An open enum holds its implementors or its members by value
//! and is never boxed, so a cycle through one is cut at each field that holds, by value, an open enum
//! that can hold the field's owner again. A cycle of open enums alone has no such field, and is
//! refused. The rest is a walk of the structs alone.
//!
//! Its edges follow every definition held by value (`RustType::holds`), walked iteratively in `DefId` order and
//! member order. A back edge reaching a node currently on the explicit stack marks its field or
//! variant, which is then wrapped in `Box<…>` (inside the `Option<…>` or the `Presence<…>` of a
//! nullable struct field).

use std::{
  collections::{BTreeMap, BTreeSet},
  rc::Rc,
};

use smear_compiler::graphqlx::{Cx, DefId, Diagnostic, MemberId, Model, TypeExprId, TypeExprKind};

use crate::{
  CodegenOptions, DiagnosticKind, RustType,
  facts::Facts,
  graph,
  interfaces::Interfaces,
  names::Names,
  outline::Outline,
  rust_type::Lower,
  tree::{Heap, Tree},
  types::{render::Render, views, wrap},
  walk::{Disposition, Kind},
};

/// What a node of the by-value graph holds.
enum Node {
  /// A struct's fields or a `@oneOf` enum's variants: each may be boxed.
  Boxable(Vec<(MemberId, Vec<DefId>)>),
  /// An open enum: what its implementors or its members hold, none of them boxed.
  Open(Vec<DefId>),
}

impl Node {
  /// Each definition it holds by value.
  fn targets(&self) -> Vec<DefId> {
    match self {
      Self::Boxable(members) => members
        .iter()
        .flat_map(|(_, targets)| targets.iter().copied())
        .collect(),
      Self::Open(held) => held.clone(),
    }
  }
}

/// Each member that holds, by value, an open enum that can hold the member's owner
/// again: one in the owner's own component.
fn through_open_enums(nodes: &[Option<Node>]) -> BTreeSet<MemberId> {
  let ids: Vec<DefId> = (0..nodes.len() as u32)
    .map(DefId::new)
    .filter(|id| nodes[id.get() as usize].is_some())
    .collect();
  let is_open = |id: DefId| matches!(nodes[id.get() as usize], Some(Node::Open(_)));
  if !ids.iter().any(|&id| is_open(id)) {
    return BTreeSet::new();
  }
  let edges: Vec<Vec<DefId>> = nodes
    .iter()
    .map(|node| {
      let targets = node.as_ref().map(Node::targets).unwrap_or_default();
      targets
        .into_iter()
        .filter(|target| nodes[target.get() as usize].is_some())
        .collect()
    })
    .collect();
  let component = graph::components(nodes.len(), &ids, &edges);
  let mut marked = BTreeSet::new();
  for (own, node) in component.iter().zip(nodes) {
    let Some(Node::Boxable(members)) = node else {
      continue;
    };
    for (member, targets) in members {
      if targets
        .iter()
        .any(|&target| is_open(target) && component[target.get() as usize] == *own)
      {
        marked.insert(*member);
      }
    }
  }
  marked
}

/// Reports each group of open enums that hold themselves by value with no field between, once, at the
/// first member of its first union that closes it.
fn refuse_open_cycles(
  cx: &mut Cx<'_>,
  nodes: &[Option<Node>],
  union_types: &BTreeMap<TypeExprId, RustType>,
) {
  let model = cx.model();
  let mut ids: Vec<DefId> = Vec::new();
  let mut edges: Vec<Vec<DefId>> = vec![Vec::new(); nodes.len()];
  for id in model.defs() {
    if let Some(Node::Open(held)) = &nodes[id.get() as usize] {
      let open = |def: &DefId| matches!(nodes[def.get() as usize], Some(Node::Open(_)));
      edges[id.get() as usize] = held.iter().copied().filter(open).collect();
      ids.push(id);
    }
  }
  let component = graph::components(nodes.len(), &ids, &edges);
  let mut told = BTreeSet::new();
  for id in ids {
    let own = component[id.get() as usize];
    // An edge within a group closes a cycle; one enum alone has such an edge only to itself.
    let closes = |member: &&TypeExprId| {
      let held = union_types.get(*member).map_or(&[][..], RustType::holds);
      held.iter().any(|def| component[def.get() as usize] == own)
    };
    if told.contains(&own) {
      continue;
    }
    let Some(&member) = model.def(id).union_members().iter().find(closes) else {
      continue;
    };
    told.insert(own);
    let written = model.type_expr(member);
    let passes = match written.kind() {
      TypeExprKind::Named(named) if !named.args().is_empty() => format!(
        "mark the field of `{}` that holds its parameter `@heap`, ",
        model.def(named.def()).name()
      ),
      _ => String::new(),
    };
    let kind = DiagnosticKind::Unsupported;
    cx.report(
      Diagnostic::builder(kind.code(), written.location())
        .severity(kind.severity())
        .message(format!(
          "union `{}` holds itself by value through `{}`",
          model.def(id).name(),
          spelled(model, member)
        ))
        .help(format!(
          "hold it in a list, {passes}or put an object with no type parameter between them"
        ))
        .build(),
    );
  }
}

/// `ty` as the schema writes it, but for a path before a name.
fn spelled(model: &Model, ty: TypeExprId) -> String {
  let written = model.type_expr(ty);
  let mut out = match written.kind() {
    TypeExprKind::List(element) => format!("[{}]", spelled(model, element)),
    _ => {
      let path = written.path();
      let last = path.and_then(|path| path.segments().last().copied());
      last
        .map(|name| String::from(model.name(name)))
        .unwrap_or_default()
    }
  };
  let args: Vec<String> = written
    .written_args()
    .iter()
    .map(|&arg| spelled(model, arg))
    .collect();
  if !args.is_empty() {
    out.push_str(&format!("<{}>", args.join(", ")));
  }
  if written.non_null() {
    out.push('!');
  }
  out
}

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
  #[allow(
    clippy::too_many_arguments,
    reason = "it reads the tables apart, before they are whole"
  )]
  pub(crate) fn build(
    cx: &mut Cx<'_>,
    outline: &Outline,
    interfaces: &Interfaces,
    facts: &Facts,
    tree: &Tree,
    names: &Names,
    options: &CodegenOptions,
    field_types: &mut BTreeMap<MemberId, RustType>,
    union_types: &BTreeMap<TypeExprId, RustType>,
  ) -> Self {
    let model = cx.model();
    let def_count = model.defs().len() as usize;

    // By `DefId::get()`: `Some` iff the definition is a node.
    let mut nodes: Vec<Option<Node>> = (0..def_count).map(|_| None).collect();
    for id in model.defs() {
      if interfaces.has_value(id) {
        let implementors = interfaces.implementors(id);
        let held = implementors.iter().map(|&(object, _)| object).collect();
        nodes[id.get() as usize] = Some(Node::Open(held));
      }
      if outline.disposition(id) == Disposition::Emit(Kind::Union) {
        let members = model.def(id).union_members().iter();
        let held = members.filter_map(|member| {
          #[cfg(test)]
          crate::steps::tick();
          union_types.get(member)
        });
        let held = held.flat_map(|ty| ty.holds().iter().copied()).collect();
        nodes[id.get() as usize] = Some(Node::Open(held));
      }
      let Disposition::Emit(Kind::Object | Kind::InputObject { .. }) = outline.disposition(id)
      else {
        continue;
      };
      let members = outline
        .members(id)
        .iter()
        .map(|&member_id| {
          #[cfg(test)]
          crate::steps::tick();
          let targets = field_types
            .get(&member_id)
            .map(|rt| rt.holds().to_vec())
            .unwrap_or_default();
          (member_id, targets)
        })
        .collect();
      nodes[id.get() as usize] = Some(Node::Boxable(members));
    }

    refuse_open_cycles(cx, &nodes, union_types);
    let mut marked = through_open_enums(&nodes);
    // The walk of the structs alone: a marked member holds nothing by value any more.
    type Adjacency = Vec<Option<Vec<(MemberId, Vec<DefId>)>>>;
    let adj: Adjacency = nodes
      .into_iter()
      .map(|node| match node? {
        Node::Boxable(mut members) => {
          members.retain(|(member, _)| !marked.contains(member));
          Some(members)
        }
        Node::Open(_) => None,
      })
      .collect();

    let mut state = vec![State::Unvisited; def_count];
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
