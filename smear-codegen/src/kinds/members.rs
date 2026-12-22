//! What a literal asks of the members it names, read once for each member of an emitted definition.

use std::collections::BTreeSet;

use smear_compiler::graphqlx::{MemberId, Model};

use crate::{
  base::RustAttrs,
  kinds::{ctor::is_bare_param, is_deprecated},
  walk::Disposition,
};

/// Facts of the members of the emitted definitions, each of which costs a walk of the directives
/// applied to the member.
pub(crate) struct Members {
  bare: BTreeSet<MemberId>,
  deprecated: BTreeSet<MemberId>,
}

impl Members {
  /// Reads the members of each definition `dispositions` emit.
  pub(crate) fn build(model: &Model, dispositions: &[Disposition], rust_attrs: &RustAttrs) -> Self {
    let mut members = Self {
      bare: BTreeSet::new(),
      deprecated: BTreeSet::new(),
    };
    for id in model.defs() {
      let Some(Disposition::Emit(kind)) = dispositions.get(id.get() as usize).copied() else {
        continue;
      };
      for member in kind.members(model.def(id)) {
        if is_bare_param(model, member) && !rust_attrs.presence(member) {
          members.bare.insert(member);
        }
        if is_deprecated(model, model.member(member)) {
          members.deprecated.insert(member);
        }
      }
    }
    members
  }

  /// Whether `member`'s type is a type parameter written bare, `T`, with no `Presence` around it.
  pub(crate) fn is_bare_param(&self, member: MemberId) -> bool {
    self.bare.contains(&member)
  }

  /// Whether `member` is `@deprecated`.
  pub(crate) fn is_deprecated(&self, member: MemberId) -> bool {
    self.deprecated.contains(&member)
  }
}
