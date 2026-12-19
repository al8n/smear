//! What the generator makes of each definition: design §4's table, read once for the whole model.
//!
//! Which input objects can hold a `TypeRef` value is smear's answer,
//! [`Analysis::type_ref_holders`](smear_compiler::graphqlx::Analysis::type_ref_holders), the graph
//! `typeref-misuse` reads: the generator does not follow the types with rules of its own.

use smear_compiler::graphqlx::{Def, DefId, DefKind, MemberId, Model, Origin};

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

/// Each definition's disposition, by id; `holders` are the input objects that can hold a `TypeRef`
/// value, in id order, as `Analysis::type_ref_holders` answers them.
pub(crate) fn dispositions(model: &Model, holders: &[(DefId, MemberId)]) -> Vec<Disposition> {
  model
    .defs()
    .into_iter()
    .map(|id| disposition(model.def(id), holders))
    .collect()
}

/// What design §4's table makes of `def`, its rows read in order; `holders` are the input objects
/// that can hold a `TypeRef` value, in id order.
fn disposition(def: Def<'_>, holders: &[(DefId, MemberId)]) -> Disposition {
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
  if holders
    .binary_search_by_key(&def.id(), |&(holder, _)| holder)
    .is_ok()
  {
    return Disposition::LeftOut(LeftOut::TypeRef);
  }
  if kind == Kind::Enum && def.type_params().next().is_some() {
    return Disposition::Unsupported(Refusal::Generic);
  }
  Disposition::Emit(kind)
}

#[cfg(test)]
mod tests;
