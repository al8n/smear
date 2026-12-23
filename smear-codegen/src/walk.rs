//! What the generator makes of each definition: design §4's table, read once for the whole model.
//!
//! Which input objects and unions can hold a `TypeRef` value is smear's answer,
//! [`Analysis::type_ref_holders`](smear_compiler::graphqlx::Analysis::type_ref_holders), the graph
//! `typeref-misuse` reads: the generator does not follow the types with rules of its own.

use smear_compiler::graphqlx::{Def, DefId, DefKind, IdRange, MemberId, Model, Origin, SourceMap};

use crate::base;

/// What design §4's table makes of one definition.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub(crate) enum Disposition {
  /// Skipped in silence: a definition of `core`, `alloc` or `std`, even one a supplied package
  /// extends, which a position maps instead; or one of GraphQL's introspection meta-types.
  Skip,
  /// Left out, so that no hook is called for it: `extra_items` alone, for one that the plan skips.
  LeftOut(LeftOut),
  /// A scalar or a directive definition: it has no item of its own, and `extra_items` is called.
  NoItem,
  /// Refused as `smear::codegen::unsupported`; `extra_items` is called all the same.
  Unsupported(Refusal),
  /// Emitted through its kind's hook, then `extra_items`.
  Emit(Kind),
  /// Held elsewhere, since its package is stated: named at its place there, and not written.
  Extern(Kind),
}

/// Why a definition is left out.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub(crate) enum LeftOut {
  /// Compile-time metadata: only metadata reaches it, so nothing emitted names it. In silence.
  Metadata,
  /// It can hold a `TypeRef` value, which has no Rust value. With a `smear::codegen::left-out`
  /// warning.
  TypeRef,
  /// The run's plan gives it no item. In silence.
  Planned,
}

/// Why a definition of a kind the base emits is refused.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub(crate) enum Refusal {
  /// It comes from an origin this release does not know.
  Origin,
}

/// The hook a definition is emitted through.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub(crate) enum Kind {
  /// `Generator::object`.
  Object,
  /// `Generator::input_object`.
  InputObject {
    /// Whether its own package marks it `@oneOf`: it is a value enum, and no struct.
    one_of: bool,
  },
  /// `Generator::enumeration`.
  Enum,
  /// `Generator::interface`, a marker's included.
  Interface,
  /// `Generator::union`.
  Union,
  /// `Generator::constant`.
  Constant,
  /// `Generator::alias`.
  Alias,
  /// `Generator::other`: a kind this release does not know.
  Other,
}

impl Kind {
  /// The members a definition of this kind declares: an input object's fields, an enum's values,
  /// and otherwise the fields.
  #[allow(
    clippy::disallowed_methods,
    reason = "the outline's listing, which every other reader asks, is made of this"
  )]
  pub(crate) fn members(self, def: Def<'_>) -> IdRange<MemberId> {
    match self {
      Self::InputObject { .. } => def.input_fields(),
      Self::Enum => def.enum_values(),
      Self::Object | Self::Interface | Self::Union | Self::Constant | Self::Alias | Self::Other => {
        def.fields()
      }
    }
  }
}

/// Each definition's disposition, by id; `holders` are the input objects and unions that can hold a
/// `TypeRef` value, in id order, as `Analysis::type_ref_holders` answers them.
pub(crate) fn dispositions(
  model: &Model,
  sources: &SourceMap,
  holders: &[(DefId, MemberId)],
) -> Vec<Disposition> {
  model
    .defs()
    .into_iter()
    .map(|id| disposition(model, sources, model.def(id), holders))
    .collect()
}

/// What design §4's table makes of `def`, its rows read in order; `holders` are the input objects and unions
/// that can hold a `TypeRef` value, in id order.
fn disposition(
  model: &Model,
  sources: &SourceMap,
  def: Def<'_>,
  holders: &[(DefId, MemberId)],
) -> Disposition {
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
    DefKind::InputObject => Kind::InputObject {
      one_of: base::is_one_of(model, sources, def),
    },
    DefKind::Enum => Kind::Enum,
    DefKind::Interface => Kind::Interface,
    DefKind::Union => Kind::Union,
    DefKind::Constant => Kind::Constant,
    DefKind::Alias => Kind::Alias,
    _ => return Disposition::Emit(Kind::Other),
  };
  if holders
    .binary_search_by_key(&def.id(), |&(holder, _)| holder)
    .is_ok()
  {
    return Disposition::LeftOut(LeftOut::TypeRef);
  }
  Disposition::Emit(kind)
}

#[cfg(test)]
mod tests;
