//! Stage 6: the four least fixed points over generic definitions:
//!
//! 1. **bounded** (`T: ::vitrina::Nullness<…Scope>`): parameters whose non-null projection `T::NonNull`
//!    the item reads directly or passes to another bounded parameter;
//! 2. **held by value**: parameters a generic struct or value enum holds without indirection,
//!    which Stage 8's recursion graph follows through generic instantiations;
//! 3. **B-tree-keyed**: parameters that reach a `BTreeMap` key or `BTreeSet` member, which Stage 9
//!    uses to derive `PartialOrd`/`Ord` on enums passed through them;
//! 4. **asking for a null**: parameters a `Presence` field stands around, which need a nullable
//!    argument.
//!
//! And before them, for the definitions whose items others name, how each reads its parameters: only
//! as `T!`, or both ways.

use std::collections::{BTreeMap, BTreeSet, btree_map::Entry};

use proc_macro2::{Span, TokenStream, TokenTree};
use quote::{ToTokens, quote};
use smear_compiler::graphqlx::{Def, DefId, Diagnostic, MemberId, Model, TyId, TyKind, TypeExprId};
use syn::{
  Attribute, GenericParam, Generics as SynGenerics, Ident, Path, Type, TypeParam, TypeParamBound,
  ext::IdentExt, parse_quote,
};

use crate::{
  DiagnosticKind, GenCx,
  base::RustAttrs,
  facts::Facts,
  fragment::LIMIT,
  kinds::camel_allow_attr,
  names::{Names, is_camel_case},
  outline::{Outline, package_of},
  types::{Reader, Routes, Seen, position_repr, render::Render, size::Sizes},
  walk::{Disposition, Kind},
};

/// Stage 6's four least fixed points over generic definitions.
pub(crate) struct Generics {
  /// Sorted bounded parameter indices per generic definition.
  bounded: BTreeMap<DefId, Vec<u32>>,
  /// `(def, param_index)` pairs held by value (no `Box`/`Vec`/collection indirection).
  held_by_value: BTreeSet<(DefId, u32)>,
  /// `(def, param_index)` pairs reaching a `BTreeMap` key or `BTreeSet` member.
  btree_keyed: BTreeSet<(DefId, u32)>,
  /// The parameters that key a `HashMap` or `HashSet`, and those that key a B-tree one, of what
  /// this run writes and of the items elsewhere it names: what serde's impls bound. Read only when
  /// the output derives serde's traits.
  serde_hashed: BTreeSet<(DefId, u32)>,
  serde_ordered: BTreeSet<(DefId, u32)>,
  /// The parameters that need a nullable argument, each with the field that asks for one.
  asks_null: BTreeMap<(DefId, u32), MemberId>,
  /// The parameters that stand for their argument's non-null form: their definition reads them, and
  /// never as they stand.
  plain: BTreeSet<(DefId, u32)>,
  /// Those that their definition reads both ways.
  both: BTreeSet<(DefId, u32)>,
}

/// A generic definition whose positions a fixed point reads.
#[derive(Clone, Copy)]
struct Node<'n> {
  def: DefId,
  /// Whether its item is a value enum, whose variants hold no null: a `@oneOf`'s or a union's.
  value_enum: bool,
  /// The members it reads: its item's, or the schema's.
  members: &'n [MemberId],
  /// A union's members, which are types.
  union: &'n [TypeExprId],
  /// Which parameters' defaults its item emits.
  emitted: &'n [bool],
  /// What its positions hold in place of an item, as whoever wrote it saw it.
  routes: Seen<'n>,
}

impl Node<'_> {
  /// The type each member is mapped by, with the member, which a union's has none of: none for one
  /// with an `@repr` of its own.
  fn member_types(&self, model: &Model) -> impl Iterator<Item = (Option<MemberId>, TyId)> {
    let members = self.members.iter().filter_map(move |&id| {
      #[cfg(test)]
      crate::steps::tick();
      let member = model.member(id);
      if position_repr(model, member).is_some() {
        return None;
      }
      Some((Some(id), model.type_expr(member.ty()?).ty()))
    });
    let union = self.union.iter().map(move |&member| {
      #[cfg(test)]
      crate::steps::tick();
      (None, model.type_expr(member).ty())
    });
    members.chain(union)
  }

  /// The type of each default its item emits, with its parameter's index. An emitted default is
  /// part of the item's signature.
  fn default_types(&self, model: &Model) -> impl Iterator<Item = (u32, TyId)> {
    model
      .def(self.def)
      .type_params()
      .zip(self.emitted)
      .filter(|&(_, &emitted)| emitted)
      .filter_map(move |(param, _)| Some((param.index(), model.type_expr(param.default()?).ty())))
  }
}

/// Which of the definitions, by id, `nodes` are.
fn mask(model: &Model, nodes: &[Node<'_>]) -> Vec<bool> {
  let mut mask = vec![false; model.defs().len() as usize];
  for node in nodes {
    mask[node.def.get() as usize] = true;
  }
  mask
}

/// What the runs that wrote them say of the generic items this run finds: it walks none of them.
#[derive(Default)]
struct Recorded {
  defs: Vec<DefId>,
  plain: BTreeSet<(DefId, u32)>,
  /// Those that carry the bound of the tree that wrote them, which no argument of this one meets.
  both: BTreeSet<(DefId, u32)>,
  held: BTreeSet<(DefId, u32)>,
  asks_null: BTreeMap<(DefId, u32), MemberId>,
}

impl Recorded {
  /// Reads the items that `outline` finds.
  fn read(outline: &Outline) -> Self {
    let mut out = Self::default();
    for item in outline.all_found() {
      out.defs.push(item.id());
      for (index, form) in (0..).zip(item.params()) {
        #[cfg(test)]
        crate::steps::tick();
        let param = (item.id(), index);
        if form.plain {
          out.plain.insert(param);
        }
        if form.bounded {
          out.both.insert(param);
        }
        if form.held {
          out.held.insert(param);
        }
        if let Some(field) = form.asks_null {
          out.asks_null.insert(param, field);
        }
      }
    }
    out
  }
}

impl Generics {
  /// Stage 6: computes `bounded` as a least fixed point over the generic definitions this run
  /// writes; `held_by_value` and `asks_null` over those and the ones held elsewhere, which are read
  /// from their schema alone; and `btree_keyed` over the whole program's.
  pub(crate) fn build(
    model: &Model,
    outline: &Outline,
    rust_attrs: &RustAttrs,
    routes: &Routes,
    facts: &Facts,
    sizes: &Sizes,
    serde: bool,
  ) -> Self {
    // Whether a generic struct or value enum is a value enum, by its disposition.
    let value_enum = |disposition: Disposition| match disposition {
      Disposition::Emit(Kind::Object) | Disposition::Extern(Kind::Object) => Some(false),
      Disposition::Emit(Kind::InputObject { one_of })
      | Disposition::Extern(Kind::InputObject { one_of }) => Some(one_of),
      Disposition::Emit(Kind::Union) | Disposition::Extern(Kind::Union) => Some(true),
      _ => None,
    };
    // The defaults each generic definition's item emits.
    let emitted: BTreeMap<DefId, Vec<bool>> = model
      .defs()
      .into_iter()
      .filter(|&id| {
        value_enum(outline.in_program(id)).is_some() && model.def(id).type_params().next().is_some()
      })
      .map(|id| (id, emitted_default_flags(model, model.def(id), sizes)))
      .collect();
    let recorded = Recorded::read(outline);
    // The node of `def` as `by` reads it, by its disposition there: `None` for one with no item, and
    // for one whose record is read instead. Only the run reads what the plan leaves out, and an item
    // elsewhere is read from its schema alone.
    let node = |def: DefId, by: Reader| {
      if by != Reader::Program && outline.found(def).is_some() {
        return None;
      }
      let (disposition, members) = match by {
        Reader::Run => (outline.disposition(def), outline.members(def)),
        Reader::Program | Reader::Shipped => (outline.in_program(def), outline.schema_members(def)),
      };
      let elsewhere = matches!(disposition, Disposition::Extern(_));
      Some(Node {
        def,
        value_enum: value_enum(disposition)?,
        members,
        union: model.def(def).union_members(),
        emitted: &emitted[&def],
        routes: routes.seen_by(if elsewhere { Reader::Shipped } else { by }),
      })
    };
    let named: Vec<Node<'_>> = emitted
      .keys()
      .filter_map(|&def| node(def, Reader::Run))
      .collect();
    let written: Vec<Node<'_>> = named
      .iter()
      .filter(|node| matches!(outline.disposition(node.def), Disposition::Emit(_)))
      .copied()
      .collect();
    let program: Vec<Node<'_>> = emitted
      .keys()
      .filter_map(|&def| node(def, Reader::Program))
      .collect();
    // What others read of a stated package's items, they read from its schema alone, so its own run
    // reads the same. Any other item's table is read from what this run writes.
    let shared: Vec<Node<'_>> = emitted
      .keys()
      .filter_map(|&def| {
        let package = package_of(model, model.def(def));
        if outline.stated(package).is_some() {
          node(def, Reader::Shipped)
        } else if outline.hands_non_null(package) {
          node(def, Reader::Run)
        } else {
          None
        }
      })
      .collect();
    let Forms { plain, both } = forms(model, rust_attrs, &shared, &recorded);

    Self {
      bounded: bounded(model, rust_attrs, &written, &plain),
      held_by_value: held_by_value(model, facts, &named, &recorded),
      btree_keyed: keyed(model, sizes, &program, |routes, def| routes.is_btree(def)),
      serde_hashed: if serde {
        keyed(model, sizes, &named, |routes, def| routes.is_hash(def))
      } else {
        BTreeSet::new()
      },
      serde_ordered: if serde {
        keyed(model, sizes, &named, |routes, def| routes.is_btree(def))
      } else {
        BTreeSet::new()
      },
      asks_null: asks_null(model, rust_attrs, &named, &recorded),
      plain,
      both,
    }
  }

  /// The sorted indices of `def`'s type parameters that carry `vitrina::Nullness<Scope>`.
  #[inline]
  pub(crate) fn bounded(&self, def: DefId) -> &[u32] {
    self.bounded.get(&def).map_or(&[], Vec::as_slice)
  }

  /// Whether parameter `index` of `def` keys a hashed map or set that serde's impls fill.
  #[inline]
  pub(crate) fn is_hash_keyed(&self, def: DefId, index: u32) -> bool {
    self.serde_hashed.contains(&(def, index))
  }

  /// Whether parameter `index` of `def` keys a B-tree map or set that serde's impls fill.
  #[inline]
  pub(crate) fn is_ord_keyed(&self, def: DefId, index: u32) -> bool {
    self.serde_ordered.contains(&(def, index))
  }

  /// Whether parameter `index` of `def` is bounded by `vitrina::Nullness<Scope>`.
  #[inline]
  pub(crate) fn is_bounded(&self, def: DefId, index: u32) -> bool {
    self.bounded(def).binary_search(&index).is_ok()
  }

  /// Whether parameter `index` of `def` stands for its argument's non-null form, so that `T` is the
  /// schema's `T!`.
  #[inline]
  pub(crate) fn is_plain(&self, def: DefId, index: u32) -> bool {
    self.plain.contains(&(def, index))
  }

  /// Whether `def`, whose item others name, reads its parameter `index` both as it stands and as
  /// `T!`.
  #[inline]
  pub(crate) fn is_read_both_ways(&self, def: DefId, index: u32) -> bool {
    self.both.contains(&(def, index))
  }

  /// Whether parameter `index` of `def` is held by value without indirection (design §5.3).
  #[inline]
  pub(crate) fn held_by_value(&self, def: DefId, index: u32) -> bool {
    self.held_by_value.contains(&(def, index))
  }

  /// Whether parameter `index` of `def` reaches a `BTreeMap` key or `BTreeSet` member.
  #[inline]
  pub(crate) fn is_btree_keyed(&self, def: DefId, index: u32) -> bool {
    self.btree_keyed.contains(&(def, index))
  }

  /// Every `(def, param_index)` pair reaching a `BTreeMap` key or `BTreeSet` member.
  #[inline]
  pub(crate) fn btree_keyed_entries(&self) -> &BTreeSet<(DefId, u32)> {
    &self.btree_keyed
  }

  /// The field that makes parameter `index` of `def` need a nullable argument: a `Presence` around
  /// the parameter written bare, in `def` or in an item `def` passes the parameter to.
  #[inline]
  pub(crate) fn asks_null(&self, def: DefId, index: u32) -> Option<MemberId> {
    self.asks_null.get(&(def, index)).copied()
  }
}

/// Whether a `Presence` stands around `member`, a field: a union's member has none.
fn presence(rust_attrs: &RustAttrs, member: Option<MemberId>) -> bool {
  member.is_some_and(|member| rust_attrs.presence(member))
}

/// One type parameter written somewhere in a definition's positions.
struct Occurrence {
  param: (DefId, u32),
  /// The argument it is of its definition, when it is a whole argument, and not in a list. A
  /// parameter's default stands where its argument does.
  at: Option<(DefId, u32)>,
  /// Whether it is read as `T!` whatever it is an argument of.
  non_null: bool,
}

/// Parameters by how their definitions read them, as [`forms`] finds them.
struct Forms {
  /// Read only as `T!`.
  plain: BTreeSet<(DefId, u32)>,
  /// Read both as `T!` and as they stand.
  both: BTreeSet<(DefId, u32)>,
}

/// How the definitions of `nodes` read their parameters.
///
/// Two least fixed points, the second over the first: in one pass, two definitions that name each
/// other would have two answers.
fn forms(model: &Model, rust_attrs: &RustAttrs, nodes: &[Node<'_>], recorded: &Recorded) -> Forms {
  let mut occurrences: Vec<Occurrence> = Vec::new();
  // In a member's own Rust strings `T` is the argument as it stands, and `T::NonNull` its
  // projection, which the parameter has only under its bound.
  let mut stands: BTreeSet<(DefId, u32)> = recorded.both.clone();
  for node in nodes {
    let def = model.def(node.def);
    for &member in node.members {
      let repr = position_repr(model, model.member(member))
        // A string past the limit is no type, and one that does not parse names nothing.
        .filter(|(text, _)| text.len() <= LIMIT)
        .and_then(|(text, _)| text.parse::<TokenStream>().ok());
      let default = rust_attrs.default(member).map(ToTokens::to_token_stream);
      for tokens in repr.into_iter().chain(default) {
        stands.extend(named_params(def, tokens).map(|index| (node.def, index)));
      }
    }

    // A `Presence` holds the null itself, and a value enum's variant holds none, so a bare `T` that
    // is the whole type of either is read as `T!`.
    let members = node
      .member_types(model)
      .map(|(member, ty)| (ty, None, node.value_enum || presence(rust_attrs, member)));
    let defaults = node
      .default_types(model)
      .map(|(index, ty)| (ty, Some((node.def, index)), false));
    let mut stack: Vec<_> = members.chain(defaults).collect();
    while let Some((ty, at, forced)) = stack.pop() {
      #[cfg(test)]
      crate::steps::tick();
      let ty = model.ty(ty);
      match ty.kind() {
        TyKind::Param(param) if param.def() == node.def => occurrences.push(Occurrence {
          param: (node.def, param.index()),
          at,
          non_null: forced || ty.non_null(),
        }),
        TyKind::List(element) => stack.push((element, None, false)),
        // A route that replaces the definition takes its arguments as its item does.
        TyKind::Named(named) => stack.extend(
          named
            .args()
            .iter()
            .enumerate()
            .map(|(index, &arg)| (arg, Some((named.def(), index as u32)), false)),
        ),
        _ => {}
      }
    }
  }

  // Read as `T!`: written so, or passed on, bare, where it is read so.
  let mut found: BTreeSet<(DefId, u32)> = recorded.plain.union(&recorded.both).copied().collect();
  let mut rev: BTreeMap<(DefId, u32), Vec<(DefId, u32)>> = BTreeMap::new();
  for one in &occurrences {
    if one.non_null {
      found.insert(one.param);
    } else if let Some(at) = one.at {
      rev.entry(at).or_default().push(one.param);
    }
  }
  let mut worklist: Vec<(DefId, u32)> = found.iter().copied().collect();
  propagate_param_facts(&mut found, &mut worklist, &rev);

  // Read as it stands: bare where nothing reads it as `T!`; or passed on, either way, where it is
  // read as it stands too. There the item keeps its bound, which only a parameter that has it meets.
  let mut rev: BTreeMap<(DefId, u32), Vec<(DefId, u32)>> = BTreeMap::new();
  for one in &occurrences {
    match one.at.filter(|at| found.contains(at)) {
      Some(at) => rev.entry(at).or_default().push(one.param),
      None if !one.non_null => {
        stands.insert(one.param);
      }
      None => {}
    }
  }
  let mut worklist: Vec<(DefId, u32)> = stands.iter().copied().collect();
  propagate_param_facts(&mut stands, &mut worklist, &rev);

  Forms {
    both: found.intersection(&stands).copied().collect(),
    plain: found.difference(&stands).copied().collect(),
  }
}

/// The type parameters of `def` that `tokens` name: each whose name is an identifier of theirs, raw
/// or not.
fn named_params(def: Def<'_>, tokens: TokenStream) -> impl Iterator<Item = u32> {
  let mut names: BTreeSet<String> = BTreeSet::new();
  let mut stack = vec![tokens];
  while let Some(tokens) = stack.pop() {
    for tree in tokens {
      match tree {
        TokenTree::Group(group) => stack.push(group.stream()),
        TokenTree::Ident(ident) => {
          names.insert(ident.unraw().to_string());
        }
        TokenTree::Punct(_) | TokenTree::Literal(_) => {}
      }
    }
  }
  def
    .type_params()
    .filter(move |param| names.contains(param.name()))
    .map(|param| param.index())
}

/// 1. The bounded parameters, in O(V + E) via a reverse-dependency worklist (design §5.4).
fn bounded(
  model: &Model,
  rust_attrs: &RustAttrs,
  written: &[Node<'_>],
  plain: &BTreeSet<(DefId, u32)>,
) -> BTreeMap<DefId, Vec<u32>> {
  let is_written = mask(model, written);
  let mut facts: BTreeSet<(DefId, u32)> = BTreeSet::new();
  let mut rev: BTreeMap<(DefId, u32), Vec<(DefId, u32)>> = BTreeMap::new();
  let mut worklist: Vec<(DefId, u32)> = Vec::new();
  for node in written {
    // A `Presence` holds the null itself, so a bare `T` inside one is read as `T!`.
    let members = node
      .member_types(model)
      .map(|(member, ty)| (ty, node.value_enum || presence(rust_attrs, member)));
    // Any `P!` or bounded occurrence in an emitted default also bounds `P`.
    let defaults = node
      .default_types(model)
      .map(|(index, ty)| (ty, plain.contains(&(node.def, index))));
    for (ty, forced) in members.chain(defaults) {
      seed_bounded(
        model,
        node.routes,
        &is_written,
        plain,
        node.def,
        ty,
        forced,
        &mut facts,
        &mut worklist,
        &mut rev,
      );
    }
  }
  propagate_param_facts(&mut facts, &mut worklist, &rev);

  let mut bounded: BTreeMap<DefId, Vec<u32>> = BTreeMap::new();
  for (def, index) in facts {
    bounded.entry(def).or_default().push(index);
  }
  bounded
}

/// 2. The parameters held by value, in O(V + E) via a waiter queue (design §5.3).
fn held_by_value(
  model: &Model,
  facts: &Facts,
  nodes: &[Node<'_>],
  recorded: &Recorded,
) -> BTreeSet<(DefId, u32)> {
  let mut is_node = mask(model, nodes);
  for def in &recorded.defs {
    is_node[def.get() as usize] = true;
  }
  let mut held = recorded.held.clone();
  let mut waiters: BTreeMap<(DefId, u32), Vec<(Node<'_>, TyId)>> = BTreeMap::new();
  let mut walk: Vec<(Node<'_>, TyId)> = Vec::new();
  for node in nodes {
    walk.extend(
      node
        .member_types(model)
        .filter(|&(member, _)| {
          member.is_none_or(|member| !crate::types::wrap::has_heap(model, model.member(member)))
        })
        .map(|(_, ty)| (*node, ty)),
    );
  }
  while let Some((node, ty_id)) = walk.pop() {
    #[cfg(test)]
    crate::steps::tick();
    let (owner, routes) = (node.def, node.routes);
    match model.ty(ty_id).kind() {
      TyKind::Param(param) if param.def() == owner => {
        let fact = (owner, param.index());
        if held.insert(fact)
          && let Some(waiting) = waiters.remove(&fact)
        {
          walk.extend(waiting);
        }
      }
      TyKind::Named(named) => {
        let target = named.def();
        if routes.is_routed(target) {
          if routes.holds_args_by_value(model, facts, target) {
            walk.extend(named.args().iter().map(|&arg| (node, arg)));
          }
          continue;
        }
        if routes.is_builtin_collection(target) || !is_node[target.get() as usize] {
          continue;
        }
        for (idx, &arg) in named.args().iter().enumerate() {
          let key = (target, idx as u32);
          if held.contains(&key) {
            walk.push((node, arg));
          } else {
            waiters.entry(key).or_default().push((node, arg));
          }
        }
      }
      // Lists (`Vec`) and unresolved types hold no parameter by value.
      _ => {}
    }
  }
  held
}

/// 3. The parameters that key a collection `keys` answers for, a B-tree's or a hashed one's, in
///    O(V + E) via a reverse-dependency worklist (design §7.4, CG6).
///
/// It walks positions that no run writes, such as a member's that every plan leaves out: a type
/// past the ceiling is passed over.
fn keyed(
  model: &Model,
  sizes: &Sizes,
  nodes: &[Node<'_>],
  keys: fn(Seen<'_>, DefId) -> bool,
) -> BTreeSet<(DefId, u32)> {
  let is_node = mask(model, nodes);
  let mut keyed: BTreeSet<(DefId, u32)> = BTreeSet::new();
  let mut rev: BTreeMap<(DefId, u32), Vec<(DefId, u32)>> = BTreeMap::new();
  let mut worklist: Vec<(DefId, u32)> = Vec::new();
  for node in nodes {
    let members = node.member_types(model).map(|(_, ty)| ty);
    let defaults = node.default_types(model).map(|(_, ty)| ty);
    for ty in members.chain(defaults) {
      if sizes.fits(model, ty) {
        seed_keyed(
          model,
          node.routes,
          &is_node,
          node.def,
          ty,
          keys,
          &mut keyed,
          &mut worklist,
          &mut rev,
        );
      }
    }
  }
  propagate_param_facts(&mut keyed, &mut worklist, &rev);
  keyed
}

/// 4. The parameters that need a nullable argument, each with the field that asks for one, in
///    O(V + E) via a reverse-dependency worklist. A schema with no such field costs one look at each
///    member.
fn asks_null(
  model: &Model,
  rust_attrs: &RustAttrs,
  nodes: &[Node<'_>],
  recorded: &Recorded,
) -> BTreeMap<(DefId, u32), MemberId> {
  let mut is_node = mask(model, nodes);
  for def in &recorded.defs {
    is_node[def.get() as usize] = true;
  }
  // The parameter of `owner` that `ty` is, written bare.
  let bare = |owner: DefId, ty: TyId| {
    let ty = model.ty(ty);
    match ty.kind() {
      TyKind::Param(param) if param.def() == owner && !ty.non_null() => Some(param.index()),
      _ => None,
    }
  };

  let mut asked = recorded.asks_null.clone();
  let mut worklist: Vec<(DefId, u32)> = asked.keys().copied().collect();
  for node in nodes {
    for (member, ty) in node.member_types(model) {
      if let Some(member) = member
        && rust_attrs.presence(member)
        && let Some(index) = bare(node.def, ty)
        && let Entry::Vacant(entry) = asked.entry((node.def, index))
      {
        entry.insert(member);
        worklist.push((node.def, index));
      }
    }
  }
  if worklist.is_empty() {
    return asked;
  }

  // Each parameter that is passed bare, by the parameter it is passed to.
  let mut passed: BTreeMap<(DefId, u32), Vec<(DefId, u32)>> = BTreeMap::new();
  for node in nodes {
    let (owner, routes) = (node.def, node.routes);
    let members = node.member_types(model).map(|(_, ty)| ty);
    let defaults = node.default_types(model).map(|(_, ty)| ty);
    let mut stack: Vec<TyId> = members.chain(defaults).collect();
    while let Some(ty) = stack.pop() {
      #[cfg(test)]
      crate::steps::tick();
      match model.ty(ty).kind() {
        TyKind::List(element) => stack.push(element),
        TyKind::Named(named) => {
          let target = named.def();
          if routes.is_routed(target) {
            if routes.is_generic_routed(target) {
              stack.extend(named.args().iter().copied());
            }
            continue;
          }
          let generic = is_node[target.get() as usize];
          for (index, &arg) in named.args().iter().enumerate() {
            if generic && let Some(own) = bare(owner, arg) {
              passed
                .entry((target, index as u32))
                .or_default()
                .push((owner, own));
            }
            stack.push(arg);
          }
        }
        _ => {}
      }
    }
  }
  while let Some(parameter) = worklist.pop() {
    #[cfg(test)]
    crate::steps::tick();
    let field = asked[&parameter];
    for &passes in passed.get(&parameter).into_iter().flatten() {
      if let Entry::Vacant(entry) = asked.entry(passes) {
        entry.insert(field);
        worklist.push(passes);
      }
    }
  }
  asked
}

/// Propagates parameter-slot facts backwards along reverse-dependency edges in O(V + E).
fn propagate_param_facts(
  facts: &mut BTreeSet<(DefId, u32)>,
  worklist: &mut Vec<(DefId, u32)>,
  rev: &BTreeMap<(DefId, u32), Vec<(DefId, u32)>>,
) {
  while let Some(fact) = worklist.pop() {
    #[cfg(test)]
    crate::steps::tick();
    if let Some(dependents) = rev.get(&fact) {
      for &dep in dependents {
        if facts.insert(dep) {
          worklist.push(dep);
        }
      }
    }
  }
}

/// Seeds direct Rule 1 `bounded` facts and records Rule 2 reverse-dependency edges in one pass
/// (design §5.4). Replaced generic definitions (`routes.is_routed`) never pass their own schema
/// bounds to callers; their mapped type arguments are still traversed.
///
/// A parameter in `plain` is the non-null type already, and is never bounded; an argument for one is
/// read as `T!`.
#[allow(
  clippy::too_many_arguments,
  reason = "single-pass worklist seeder passes the read-only model/tables alongside three outputs"
)]
fn seed_bounded(
  model: &Model,
  routes: Seen<'_>,
  is_node: &[bool],
  plain: &BTreeSet<(DefId, u32)>,
  owner: DefId,
  root_ty: TyId,
  force_non_null: bool,
  bounded: &mut BTreeSet<(DefId, u32)>,
  worklist: &mut Vec<(DefId, u32)>,
  rev: &mut BTreeMap<(DefId, u32), Vec<(DefId, u32)>>,
) {
  let mut stack = vec![(root_ty, force_non_null)];
  while let Some((ty_id, forced)) = stack.pop() {
    #[cfg(test)]
    crate::steps::tick();
    let ty = model.ty(ty_id);
    match ty.kind() {
      TyKind::Param(param) if param.def() == owner => {
        let fact = (owner, param.index());
        if (forced || ty.non_null()) && !plain.contains(&fact) && bounded.insert(fact) {
          worklist.push(fact);
        }
      }
      TyKind::List(elem) => stack.push((elem, false)),
      TyKind::Named(named) => {
        let target = named.def();
        if routes.is_routed(target) {
          if routes.is_generic_routed(target) {
            for (idx, &arg_ty_id) in named.args().iter().enumerate() {
              stack.push((arg_ty_id, plain.contains(&(target, idx as u32))));
            }
          }
          continue;
        }
        let target_is_generic = is_node[target.get() as usize];
        for (idx, &arg_ty_id) in named.args().iter().enumerate() {
          // Rule 2: passing `P` or `P!` to a bounded parameter of unrouted `target` bounds `P`.
          if target_is_generic
            && let TyKind::Param(param) = model.ty(arg_ty_id).kind()
            && param.def() == owner
            && !plain.contains(&(owner, param.index()))
          {
            rev
              .entry((target, idx as u32))
              .or_default()
              .push((owner, param.index()));
          }
          // Recurse into every argument (note: collection keys/members are already `non_null()`
          // in `NamedTy::args()`, so Rule 1 naturally fires on them here).
          stack.push((arg_ty_id, plain.contains(&(target, idx as u32))));
        }
      }
      _ => {}
    }
  }
}

/// Seeds direct key facts and records reverse-dependency edges in one pass (design §7.4, CG6).
/// Replaced generic definitions (`routes.is_routed`) are judged by their effective storage (`keys`),
/// never by their replaced schema body.
#[allow(
  clippy::too_many_arguments,
  reason = "single-pass worklist seeder passes the read-only model/tables alongside three outputs"
)]
fn seed_keyed(
  model: &Model,
  routes: Seen<'_>,
  is_node: &[bool],
  owner: DefId,
  root_ty: TyId,
  keys: fn(Seen<'_>, DefId) -> bool,
  keyed: &mut BTreeSet<(DefId, u32)>,
  worklist: &mut Vec<(DefId, u32)>,
  rev: &mut BTreeMap<(DefId, u32), Vec<(DefId, u32)>>,
) {
  let mut stack = vec![root_ty];
  while let Some(ty_id) = stack.pop() {
    #[cfg(test)]
    crate::steps::tick();
    match model.ty(ty_id).kind() {
      TyKind::List(elem) => stack.push(elem),
      TyKind::Named(named) => {
        let target = named.def();
        if routes.is_routed(target) {
          if routes.is_generic_routed(target) {
            if keys(routes, target)
              && let Some(&first_arg) = named.args().first()
              && let TyKind::Param(param) = model.ty(first_arg).kind()
              && param.def() == owner
            {
              let fact = (owner, param.index());
              if keyed.insert(fact) {
                worklist.push(fact);
              }
            }
            for &arg_ty_id in named.args() {
              stack.push(arg_ty_id);
            }
          }
          continue;
        }
        if keys(routes, target)
          && let Some(&first_arg) = named.args().first()
          && let TyKind::Param(param) = model.ty(first_arg).kind()
          && param.def() == owner
        {
          let fact = (owner, param.index());
          if keyed.insert(fact) {
            worklist.push(fact);
          }
        }
        let target_is_generic = is_node[target.get() as usize];
        for (idx, &arg_ty_id) in named.args().iter().enumerate() {
          if target_is_generic
            && let TyKind::Param(param) = model.ty(arg_ty_id).kind()
            && param.def() == owner
          {
            rev
              .entry((target, idx as u32))
              .or_default()
              .push((owner, param.index()));
          }
          stack.push(arg_ty_id);
        }
      }
      _ => {}
    }
  }
}

/// Computes, for each type parameter of `def`, whether its default may be emitted in Rust as part
/// of a trailing suffix (design §5.4, CG4): a parameter keeps its default iff it has one, that
/// default names no parameter of `def` at or after its own index, and every later parameter keeps
/// its default too. A default past the ceiling, which no run writes, is not emitted.
pub(crate) fn emitted_default_flags(model: &Model, def: Def<'_>, sizes: &Sizes) -> Vec<bool> {
  let params: Vec<_> = def.type_params().collect();
  let mut flags = vec![false; params.len()];
  let mut suffix_open = true;
  for i in (0..params.len()).rev() {
    #[cfg(test)]
    crate::steps::tick();
    if !suffix_open {
      continue;
    }
    let Some(default_expr) = params[i].default() else {
      suffix_open = false;
      continue;
    };
    let ty_id = model.type_expr(default_expr).ty();
    if !sizes.fits(model, ty_id) || mentions_param_from(model, def.id(), ty_id, i as u32) {
      suffix_open = false;
    } else {
      flags[i] = true;
    }
  }
  flags
}

/// Whether `root_ty` references any parameter `(owner, idx)` with `idx >= min_index`.
fn mentions_param_from(model: &Model, owner: DefId, root_ty: TyId, min_index: u32) -> bool {
  let mut stack = vec![root_ty];
  while let Some(ty_id) = stack.pop() {
    #[cfg(test)]
    crate::steps::tick();
    match model.ty(ty_id).kind() {
      TyKind::Param(param) if param.def() == owner && param.index() >= min_index => return true,
      TyKind::List(elem) => stack.push(elem),
      TyKind::Named(named) => stack.extend(named.args().iter().copied()),
      _ => {}
    }
  }
  false
}

/// Checks `def.bounds()` (`where T: …`): drops `core`'s `MapKey` silently and reports every other
/// bound as `smear::codegen::unsupported` in Part 1 (design §5.4, T5).
pub(crate) fn check_bounds(cx: &mut GenCx<'_, '_>, def: Def<'_>) {
  let model = cx.model();
  let map_key = model.builtins().map_key();
  for bound in def.bounds() {
    let expr = model.type_expr(bound.interface());
    match model.ty(expr.ty()).kind() {
      TyKind::Unresolved => {
        cx.report_unresolved(expr.location(), "this bound did not resolve");
      }
      TyKind::Named(named) if named.def() == map_key => {
        // `MapKey` is dropped: Rust collections carry their own key bounds where used.
      }
      _ => {
        let kind = DiagnosticKind::Unsupported;
        cx.report(
          Diagnostic::builder(kind.code(), bound.location())
            .severity(kind.severity())
            .message("a type parameter bound is not generated by this release")
            .build(),
        );
      }
    }
  }
}

/// The type parameters of a definition's item, as an impl for it writes them.
pub(crate) struct ImplParams {
  /// Each with its bound.
  declared: Vec<TokenStream>,
  names: Vec<Ident>,
  camel_allow: bool,
}

/// `def`'s, where `nullness` is the trait that bounds one; `None` when one has no name, which was
/// reported.
pub(crate) fn impl_params(
  names: &Names,
  generics: &Generics,
  def: Def<'_>,
  nullness: &Path,
) -> Option<ImplParams> {
  let mut params = ImplParams {
    declared: Vec::new(),
    names: Vec::new(),
    camel_allow: false,
  };
  for param in def.type_params() {
    let ident = names.type_param(def.id(), param.index())?.clone();
    params.camel_allow |= !is_camel_case(&ident.unraw().to_string());
    params
      .declared
      .push(if generics.is_bounded(def.id(), param.index()) {
        quote!(#ident: #nullness)
      } else {
        quote!(#ident)
      });
    params.names.push(ident);
  }
  Some(params)
}

impl ImplParams {
  /// `<T: …, U>`, or nothing for no parameter.
  pub(crate) fn declared(&self) -> Option<TokenStream> {
    let declared = &self.declared;
    (!declared.is_empty()).then(|| quote!(<#(#declared),*>))
  }

  /// `path` applied to them.
  pub(crate) fn applied(&self, path: &Path) -> TokenStream {
    let names = &self.names;
    if names.is_empty() {
      quote!(#path)
    } else {
      quote!(#path<#(#names),*>)
    }
  }

  /// `#[allow(non_camel_case_types)]`, when a name asks for it.
  pub(crate) fn camel_allow(&self) -> Option<Attribute> {
    self.camel_allow.then(camel_allow_attr)
  }
}

/// Builds the `syn::Generics` for a generic item `def`, with `vitrina::Nullness<Scope>` bounds on
/// bounded parameters and trailing defaults per CG4.
pub(crate) fn build_generics(cx: &GenCx<'_, '_>, def: Def<'_>) -> SynGenerics {
  let params_list: Vec<_> = def.type_params().collect();
  if params_list.is_empty() {
    return SynGenerics::default();
  }

  let emit_flags = emitted_default_flags(cx.model(), def, cx.tables().sizes());
  let scope_path = cx.scope_path();
  let vitrina_path = cx.options().vitrina();
  let nullness: Path = parse_quote!(#vitrina_path::Nullness<#scope_path>);
  let render = Render {
    qualified: Some(&nullness),
    ..cx.render()
  };

  let mut generics = SynGenerics {
    lt_token: Some(Default::default()),
    params: Default::default(),
    gt_token: Some(Default::default()),
    where_clause: None,
  };

  for (param, &emit_default) in params_list.iter().zip(emit_flags.iter()) {
    #[cfg(test)]
    crate::steps::tick();
    let Some(ident) = cx.tables().names().type_param(def.id(), param.index()) else {
      continue;
    };
    let mut bounds: syn::punctuated::Punctuated<TypeParamBound, syn::Token![+]> =
      Default::default();
    if cx.tables().generics().is_bounded(def.id(), param.index()) {
      bounds.push(parse_quote!(#nullness));
    }
    let default = if emit_default {
      cx.tables()
        .param_default(def.id(), param.index())
        .and_then(|rt| {
          // A hook's own type stays as the hook wrote it.
          if rt.is_opaque() {
            Some(rt.ty().clone())
          } else {
            render.ty(rt.lower())
          }
        })
    } else {
      None
    };
    let tp = TypeParam {
      attrs: Vec::new(),
      ident: ident.clone(),
      colon_token: if bounds.is_empty() {
        None
      } else {
        Some(Default::default())
      },
      bounds,
      default: default.map(|ty| (Default::default(), ty)),
    };
    generics.params.push(GenericParam::Type(tp));
  }

  generics
}

/// Builds the `__phantom` marker field for a generic struct (design §5.4, T2):
/// `__phantom: ::core::marker::PhantomData<fn() -> (T, …, T::NonNull, …)>`, with every family
/// skipped and `Init::Value(::core::marker::PhantomData)`.
pub(crate) fn build_phantom_field(
  cx: &GenCx<'_, '_>,
  def: Def<'_>,
) -> Option<vitrina_codegen::FieldModel> {
  let mut elems: Vec<Type> = Vec::new();
  for param in def.type_params() {
    let ident = cx.tables().names().type_param(def.id(), param.index())?;
    elems.push(parse_quote!(#ident));
  }
  if elems.is_empty() {
    return None;
  }
  for &idx in cx.bounded(def.id()) {
    let ident = cx.tables().names().type_param(def.id(), idx)?;
    elems.push(parse_quote!(#ident::NonNull));
  }
  let tuple_ty: Type = if elems.len() == 1 {
    let only = &elems[0];
    parse_quote!((#only,))
  } else {
    parse_quote!((#(#elems),*))
  };
  let phantom_ty: Type = parse_quote!(::core::marker::PhantomData<fn() -> #tuple_ty>);

  let field = vitrina_codegen::FieldModel::new(
    vitrina_codegen::FieldIdent::Named(Ident::new("__phantom", Span::call_site())),
    phantom_ty,
  )
  .with_families(vitrina_codegen::Families::new().with_skip_all(true))
  .with_ctor_role(
    vitrina_codegen::CtorRole::new().with_init(vitrina_codegen::Init::Value(parse_quote!(
      ::core::marker::PhantomData
    ))),
  );
  Some(field)
}

#[cfg(test)]
mod tests;
