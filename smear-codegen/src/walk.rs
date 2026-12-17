//! What the generator makes of each definition: design §4's table, read once for the whole model.

use std::collections::{BTreeMap, BTreeSet};

use smear_compiler::graphqlx::{Def, DefId, DefKind, Model, Origin, TyId, TyKind};

/// What design §4's table makes of one definition.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub(crate) enum Disposition {
  /// Skipped in silence: a definition of `core`, `alloc` or `std`, even one a supplied package
  /// extends, which a position maps instead; or one of GraphQL's introspection meta-types.
  Skip,
  /// Left out, so that no hook is called for it, `extra_items` included.
  LeftOut(LeftOut),
  /// A scalar or a directive definition: it has no item of its own, and `extra_items` is called.
  NoItem,
  /// Refused as `smear::codegen::unsupported`; `extra_items` is called all the same.
  Unsupported(Refusal),
  /// Emitted through its kind's hook, then `extra_items`.
  Emit(Kind),
}

/// Why a definition is left out.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub(crate) enum LeftOut {
  /// Compile-time metadata: only metadata reaches it, so nothing emitted names it. In silence.
  Metadata,
  /// It can hold a `TypeRef` value, which has no Rust value. With a `smear::codegen::left-out`
  /// warning.
  TypeRef,
}

/// Why a definition of a kind the base emits is refused.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub(crate) enum Refusal {
  /// It declares a type parameter: a generic item needs vitrina's projection, which this release
  /// does not write.
  Generic,
  /// It comes from an origin this release does not know.
  Origin,
}

/// The hook a definition is emitted through.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub(crate) enum Kind {
  /// `Generator::object`.
  Object,
  /// `Generator::input_object`.
  InputObject,
  /// `Generator::enumeration`.
  Enum,
  /// `Generator::interface`, a marker's included.
  Interface,
  /// `Generator::union`.
  Union,
  /// `Generator::other`: a kind this release does not know.
  Other,
}

/// Each definition's disposition, by id.
pub(crate) fn dispositions(model: &Model) -> Vec<Disposition> {
  let holders = typeref_holders(model);
  model
    .defs()
    .into_iter()
    .map(|id| disposition(model.def(id), &holders))
    .collect()
}

/// What design §4's table makes of `def`, its rows read in order; `holders` are the input objects
/// that can hold a `TypeRef` value.
fn disposition(def: Def<'_>, holders: &BTreeSet<DefId>) -> Disposition {
  match def.origin() {
    // A definition of `core`, `alloc` or `std`, even when a supplied package extends it: a
    // position maps it.
    Origin::BuiltIn => return Disposition::Skip,
    // One of GraphQL's introspection meta-types.
    Origin::Compat => return Disposition::Skip,
    Origin::User => {}
    _ => return Disposition::Unsupported(Refusal::Origin),
  }
  if def.is_metadata() {
    return Disposition::LeftOut(LeftOut::Metadata);
  }
  let kind = match def.kind() {
    DefKind::Scalar | DefKind::Directive => return Disposition::NoItem,
    DefKind::Object => Kind::Object,
    DefKind::InputObject => Kind::InputObject,
    DefKind::Enum => Kind::Enum,
    DefKind::Interface => Kind::Interface,
    DefKind::Union => Kind::Union,
    _ => return Disposition::Emit(Kind::Other),
  };
  if holders.contains(&def.id()) {
    return Disposition::LeftOut(LeftOut::TypeRef);
  }
  if def.type_params().next().is_some() {
    return Disposition::Unsupported(Refusal::Generic);
  }
  Disposition::Emit(kind)
}

/// A node of the `TypeRef` reach: an input object, or a type.
#[derive(Clone, Copy, PartialEq, Eq, PartialOrd, Ord)]
enum Node {
  Def(DefId),
  Ty(TyId),
}

/// The input objects that can hold a `TypeRef` value: through an input field's type, a list's
/// element, a type argument, or another input object that can, at any depth.
///
/// Each type is read once, however many positions share it, and the reach runs on explicit
/// stacks, so neither the work nor the call stack grows with how deeply the types nest.
fn typeref_holders(model: &Model) -> BTreeSet<DefId> {
  let type_ref = model.builtins().type_ref();
  // Each node, with the nodes that can hold a `TypeRef` value once it can.
  let mut holders_of: BTreeMap<Node, Vec<Node>> = BTreeMap::new();
  let mut types: Vec<TyId> = Vec::new();
  for id in model.defs() {
    let def = model.def(id);
    if def.kind() != DefKind::InputObject {
      continue;
    }
    for field in def.input_fields() {
      if let Some(written) = model.member(field).ty() {
        let ty = model.type_expr(written).ty();
        holders_of
          .entry(Node::Ty(ty))
          .or_default()
          .push(Node::Def(id));
        types.push(ty);
      }
    }
  }

  let mut read: BTreeSet<TyId> = BTreeSet::new();
  let mut found: Vec<Node> = Vec::new();
  while let Some(ty) = types.pop() {
    if !read.insert(ty) {
      continue;
    }
    match model.ty(ty).kind() {
      TyKind::Named(named) => {
        if named.def() == type_ref {
          found.push(Node::Ty(ty));
        }
        holders_of
          .entry(Node::Def(named.def()))
          .or_default()
          .push(Node::Ty(ty));
        for &argument in named.args() {
          holders_of
            .entry(Node::Ty(argument))
            .or_default()
            .push(Node::Ty(ty));
          types.push(argument);
        }
      }
      TyKind::List(element) => {
        holders_of
          .entry(Node::Ty(element))
          .or_default()
          .push(Node::Ty(ty));
        types.push(element);
      }
      // A type parameter, which a type argument fills where it is instantiated, and the
      // unresolved type, which holds nothing.
      _ => {}
    }
  }

  let mut holds: BTreeSet<Node> = BTreeSet::new();
  while let Some(node) = found.pop() {
    if holds.insert(node)
      && let Some(next) = holders_of.get(&node)
    {
      found.extend(next.iter().copied());
    }
  }
  holds
    .into_iter()
    .filter_map(|node| match node {
      Node::Def(def) => Some(def),
      Node::Ty(_) => None,
    })
    .collect()
}

#[cfg(test)]
mod tests;
