//! Whether an item that another run wrote fits this one: both would give it one shape.

use std::collections::BTreeSet;

use smear_compiler::graphqlx::{
  Cx, Def, DefId, DefKind, Diagnostic, MemberId, MemberKind, Model, Resolution, TyKind, ValueKind,
};
use syn::Type;
use tokora::diagnostic::Location;

use crate::{
  CodegenOptions, DiagnosticKind, MemberState, Plan,
  facts::canonical,
  held::Spelling,
  options::{DeriveKind, reparse},
  outline::{Outline, package_of},
  types::routed_by,
  walk::{Disposition, Kind},
  written::{Record, WrittenDef, derive_name, named_by, named_in},
};

/// What a found item is held against.
pub(crate) struct Finder<'f> {
  pub(crate) options: &'f CodegenOptions,
  pub(crate) outline: &'f Outline,
  pub(crate) plan: &'f Plan<'f>,
  /// The definitions that the schema maps, for every run alike.
  pub(crate) mapped: BTreeSet<DefId>,
}

impl Finder<'_> {
  /// Reports where `def`, which the plan finds in the run of `record`, is not what this run would make
  /// of it, or lacks what this run asks of it: its members, what those hold, the traits this run's
  /// items derive, and the impl of an interface whose trait this run writes.
  pub(crate) fn check(&self, cx: &mut Cx<'_>, record: &Record, def: Def<'_>) {
    let model = cx.model();
    let Some(found) = record.def(def.id()) else {
      return;
    };
    let mut named = BTreeSet::new();
    for member in found.members() {
      let id = member.id();
      let there = member.state() != MemberState::LeftOut;
      let left_out = self.plan.left_out().contains(&id);
      // An input's field and an enum's value cannot be left out, which is reported apart.
      let field = model.member(id).kind() == MemberKind::Field;
      let differs = if field { there == left_out } else { !there };
      if differs {
        cx.report(other_members(model, def, found, id, there));
      }
      if there {
        named.extend(named_by(model, id));
      }
    }
    for &member in def.union_members() {
      named.extend(named_in(model, model.type_expr(member).ty()));
    }
    for other in named {
      #[cfg(test)]
      crate::steps::tick();
      if !self.is_same(model, record, other) {
        cx.report(other_type(def, found, model.def(other)));
      }
    }
    self.check_derives(cx, found, def);
    self.check_impls(cx, found, def);
  }

  /// Whether a position that names `def` holds one Rust type in the run of `record` and in this one.
  fn is_same(&self, model: &Model, record: &Record, def: DefId) -> bool {
    let there = record
      .held(def)
      .map(|text| canonical(&reparse::<Type>(text)));
    let here = match self.plan.held().get(&def).map(|held| held.spelling()) {
      // It stands in this tree's own module, and so is no type of another tree.
      Some(Spelling::Beside(_)) => return false,
      Some(Spelling::Type(ty)) => Some(canonical(ty)),
      None => None,
    };
    if there.is_some() || here.is_some() {
      return there == here;
    }
    if self.mapped.contains(&def) {
      return true;
    }
    let there = record.def(def);
    if let Some(found) = self.outline.found(def) {
      return there.is_some_and(|there| there.spelled() == found.spelled());
    }
    match self.outline.disposition(def) {
      Disposition::Emit(_) => false,
      // The names below the package's path are the schema's, and so one in both runs.
      Disposition::Extern(_) => {
        let def = model.def(def);
        let below = model.module(def.module()).path().len() + 1;
        let stated = self.outline.stated(package_of(model, def));
        there.zip(stated).is_some_and(|(there, stated)| {
          let path = there.path();
          let above = path.segments.len().saturating_sub(below);
          let theirs = path.segments.iter().take(above).map(|one| &one.ident);
          path.leading_colon.is_some() == stated.leading_colon.is_some()
            && theirs.eq(stated.segments.iter().map(|one| &one.ident))
        })
      }
      _ => there.is_none(),
    }
  }

  /// Reports each trait that this run's structs or value enums derive, by its options, and that the
  /// found item does not: what holds the item could not derive it.
  fn check_derives(&self, cx: &mut Cx<'_>, found: &WrittenDef, def: Def<'_>) {
    let options = self.options;
    let paths = options
      .derives_of(DeriveKind::Struct)
      .into_iter()
      .chain(options.derives_of(DeriveKind::ValueEnum));
    let wanted: BTreeSet<String> = paths.filter_map(|path| derive_name(&path)).collect();
    for derive in wanted {
      if found.derives(&derive) == Some(false) {
        let (name, path) = (def.name(), found.spelled());
        cx.report(refusal(
          def.location(),
          format!(
            "`{name}` is found at `{path}`, which does not derive `{derive}`, and the items of this \
             run do"
          ),
          format!(
            "derive `{derive}` in the run that writes `{name}`; or, when the impl is written by hand, \
             hold `{name}` by its path with `HeldType::new`"
          ),
        ));
      }
    }
  }

  /// Reports, once, that an impl of a trait which this run writes cannot stand for the found item: it
  /// would read the fields of another tree's struct. A marker's reads none, and stands.
  fn check_impls(&self, cx: &mut Cx<'_>, found: &WrittenDef, def: Def<'_>) {
    let model = cx.model();
    let here = def.implements().iter().find_map(|&entry| {
      let entry = model.type_expr(entry);
      let TyKind::Named(named) = model.ty(entry.ty()).kind() else {
        return None;
      };
      let interface = model.def(named.def());
      let written = self.outline.disposition(interface.id()) == Disposition::Emit(Kind::Interface);
      (written && !interface.is_marker()).then(|| (entry.location(), interface.name()))
    });
    if let Some((at, interface)) = here {
      let name = def.name();
      cx.report(refusal(
        at,
        format!(
          "`{name}` is found at `{}`, and an impl of this tree's `{interface}` cannot read its fields",
          found.spelled()
        ),
        format!("skip `{interface}` in this run's plan, or let this run write its own `{name}`"),
      ));
    }
  }
}

/// The definitions that the schema's `@repr(for:, lang: "rust")` map, for every run alike.
pub(crate) fn mapped(model: &Model) -> BTreeSet<DefId> {
  let repr = Resolution::Resolved(model.builtins().repr());
  let applications = model.schema().applications().iter();
  applications
    .map(|&id| model.application(id))
    .filter(|application| application.directive() == repr)
    .filter_map(|application| {
      let (mut rust, mut target) = (false, None);
      for argument in application.arguments() {
        let name = model.member(argument.argument()).name();
        match (name, model.value(argument.value()).kind()) {
          ("lang", ValueKind::String(lang)) => rust = lang == "rust",
          ("for", ValueKind::Type(def)) => target = Some(def),
          _ => {}
        }
      }
      target
        .filter(|_| rust)
        .and_then(|def| routed_by(model, def).ok())
    })
    .collect()
}

/// A `model-error` at `at`.
pub(crate) fn refusal(
  at: Location,
  message: impl Into<String>,
  help: impl Into<String>,
) -> Diagnostic {
  let kind = DiagnosticKind::ModelError;
  Diagnostic::builder(kind.code(), at)
    .severity(kind.severity())
    .message(message.into())
    .help(help.into())
    .build()
}

/// The report of `member`, which `def`'s item has, when `there`, and this run leaves out, or the
/// reverse.
fn other_members(
  model: &Model,
  def: Def<'_>,
  found: &WrittenDef,
  member: MemberId,
  there: bool,
) -> Diagnostic {
  let (name, member) = (def.name(), model.member(member));
  let own = format!("let this run write its own `{name}`");
  let (has, here, help) = if there {
    (
      "has",
      "leaves it out",
      format!("keep it here too, or {own}"),
    )
  } else if member.kind() == MemberKind::Field {
    (
      "does not have",
      "does not leave it out",
      format!("leave it out here too, or {own}"),
    )
  } else {
    ("does not have", "cannot leave it out", own)
  };
  refusal(
    member.location(),
    format!(
      "`{name}`, found at `{}`, {has} `{}`, and this run's plan {here}",
      found.spelled(),
      member.name()
    ),
    help,
  )
}

/// The report of `def`'s item, which holds `other` by another type than this run would.
fn other_type(def: Def<'_>, found: &WrittenDef, other: Def<'_>) -> Diagnostic {
  let (name, named) = (def.name(), other.name());
  // An interface is found in no other tree.
  let find = if other.kind() == DefKind::Interface {
    "hold"
  } else {
    "find or hold"
  };
  refusal(
    def.location(),
    format!(
      "`{name}` is found at `{}`, and `{named}`, which it names, is not the same in this run: the two \
       runs give `{name}` two shapes",
      found.spelled()
    ),
    format!("{find} `{named}` as that run did, or let this run write its own `{name}`"),
  )
}
