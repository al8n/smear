//! What a run decided before its first name was given: which definitions get an item, and which
//! members each item has. Every stage reads it, and none changes it.

use std::collections::{BTreeMap, BTreeSet};

use smear_compiler::graphqlx::{
  Cx, Def, DefId, Diagnostic, Member, MemberId, MemberKind, Model, PackageKind,
};

use crate::{
  DiagnosticKind, Plan,
  held::Spelling,
  tree,
  walk::{Disposition, LeftOut},
};

/// Where the item of a definition is.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
#[non_exhaustive]
pub enum Place {
  /// This run writes it.
  Here,
  /// Its package is stated: its item is held elsewhere, in another crate as a rule.
  OtherCrate,
  /// It has none: the plan skips it, or its kind has none, as a scalar.
  Nowhere,
}

/// What a run decided, complete before the first name is given.
pub(crate) struct Outline {
  /// Each definition's disposition in this run, by id.
  run: Vec<Disposition>,
  /// The same with no plan.
  program: Vec<Disposition>,
  /// Every member the schema gives each definition with an item, by the definition's id.
  schema: Vec<Vec<MemberId>>,
  /// The members of each item the plan leaves one out of.
  kept: BTreeMap<DefId, Vec<MemberId>>,
}

impl Outline {
  /// Settles what `plan` says over `program`, each definition's disposition with no plan, and
  /// reports what it may not say. The plan was made from the model `cx` reads.
  pub(crate) fn settle(
    cx: &mut Cx<'_>,
    program: Vec<Disposition>,
    plan: Option<&Plan<'_>>,
  ) -> Self {
    let model = cx.model();
    let schema: Vec<Vec<MemberId>> = model
      .defs()
      .into_iter()
      .zip(&program)
      .map(|(id, disposition)| match disposition {
        Disposition::Emit(kind) => kind
          .members(model.def(id))
          .into_iter()
          .inspect(|_| {
            #[cfg(test)]
            crate::steps::tick();
          })
          .collect(),
        _ => Vec::new(),
      })
      .collect();

    let mut run = program.clone();
    let mut kept = BTreeMap::new();
    if let Some(plan) = plan {
      for &def in plan.skipped() {
        let slot = &mut run[def.get() as usize];
        if matches!(slot, Disposition::Emit(_) | Disposition::NoItem) {
          *slot = Disposition::LeftOut(LeftOut::Planned);
        }
      }
      let mut owners = BTreeSet::new();
      for &id in plan.left_out() {
        let member = model.member(id);
        if !matches!(run[member.owner().get() as usize], Disposition::Emit(_)) {
          continue;
        }
        if member.kind() == MemberKind::Field {
          owners.insert(member.owner());
        } else {
          cx.report(not_left_out(model, member));
        }
      }
      for owner in owners {
        let members = schema[owner.get() as usize]
          .iter()
          .copied()
          .filter(|member| !plan.left_out().contains(member))
          .collect();
        kept.insert(owner, members);
      }
    }

    let outline = Self {
      run,
      program,
      schema,
      kept,
    };
    for (&id, held) in plan.into_iter().flat_map(Plan::held) {
      let def = model.def(id);
      if matches!(held.spelling(), Spelling::Beside(_)) && !outline.has_module(model, def) {
        cx.report(no_module(def));
      }
    }
    outline
  }

  /// Whether this tree has a module for the module `def` stands in: smear's own packages have none.
  pub(crate) fn has_module(&self, model: &Model, def: Def<'_>) -> bool {
    let package = model.module(def.module()).package();
    model.package(package).kind() != PackageKind::BuiltIn
  }

  /// `def`'s disposition in this run.
  pub(crate) fn disposition(&self, def: DefId) -> Disposition {
    // The dispositions are built for every definition of the model the walk reads.
    self.run[def.get() as usize]
  }

  /// The same with no plan: for what the whole program decides, and no one run.
  pub(crate) fn in_program(&self, def: DefId) -> Disposition {
    self.program[def.get() as usize]
  }

  /// The members `def`'s item has, in id order: those the plan does not leave out.
  pub(crate) fn members(&self, def: DefId) -> &[MemberId] {
    match self.kept.get(&def) {
      Some(kept) => kept,
      None => self.schema_members(def),
    }
  }

  /// Every member the schema gives `def`, in id order; none for a definition that has no item in
  /// any run.
  pub(crate) fn schema_members(&self, def: DefId) -> &[MemberId] {
    &self.schema[def.get() as usize]
  }

  /// Where `def`'s item is.
  pub(crate) fn place(&self, def: DefId) -> Place {
    match self.disposition(def) {
      Disposition::Emit(_) => Place::Here,
      _ => Place::Nowhere,
    }
  }
}

/// The report of a plan that was made from another analysis than the one that holds `model`.
pub(crate) fn foreign_plan(model: &Model) -> Diagnostic {
  let kind = DiagnosticKind::ModelError;
  Diagnostic::builder(
    kind.code(),
    tree::package_source(model, model.root_package()),
  )
  .severity(kind.severity())
  .message("this run's plan was made from another analysis, whose ids mean nothing here")
  .help("analyze once, and give every run that analysis")
  .build()
}

/// The report of a plan that holds `def` beside its item, in a module this tree does not have.
fn no_module(def: Def<'_>) -> Diagnostic {
  let kind = DiagnosticKind::ModelError;
  let name = def.name();
  Diagnostic::builder(kind.code(), def.location())
    .severity(kind.severity())
    .message(format!(
      "this run's plan holds `{name}` as a type beside it, and this tree has no module for `{name}`"
    ))
    .help("hold it as a type with a path of its own, with `HeldType::new`")
    .build()
}

/// The report of a plan that leaves `member` out, which a request or a value may name.
fn not_left_out(model: &Model, member: Member<'_>) -> Diagnostic {
  let owner = model.def(member.owner()).name();
  let place = member.parent().map_or_else(
    || owner.to_owned(),
    |field| format!("{owner}.{}", model.member(field).name()),
  );
  let lost = if member.kind() == MemberKind::EnumValue {
    "that value of the schema would have no Rust value"
  } else {
    "what a request writes there would have no place"
  };
  let kind = DiagnosticKind::ModelError;
  Diagnostic::builder(kind.code(), member.location())
    .severity(kind.severity())
    .message(format!(
      "`{}` is left out of `{place}`, and {lost}",
      member.name()
    ))
    .help("only a field of an object or an interface can be left out")
    .build()
}

#[cfg(test)]
mod tests;
