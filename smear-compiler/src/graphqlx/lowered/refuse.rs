//! What the lowering refuses of itself: what GraphQL has no words for, and what it cannot write
//! yet.

use std::{borrow::Cow, collections::BTreeMap, format, string::String};

use tokora::diagnostic::Location;

use crate::{
  graphqlx::{
    code::DiagnosticKind,
    diagnostic::Excerpt,
    id::{DefId, MemberId},
    model::{Collection, DefKind, MemberKind, Model},
  },
  schema::MAX_WRAPPERS,
};

use super::{
  Side,
  closed::{Head, RowId, Rows},
  reports::Reports,
  walk::{Declared, Held, Reached, Use},
};

/// The help of a type that has too many lists and `!`s.
const TOO_DEEP: &str = "wrap a part of it in a type";

/// Reports into `reports` what of `reached`, the walk over `model`, GraphQL cannot say.
pub(super) fn check(model: &Model, reached: &Reached<'_>, reports: &mut Reports) {
  let checks = Checks {
    model,
    rows: reached.closer.rows(),
  };
  checks.depths(reached, reports);
  checks.required(reached, reports);
  checks.shown(reached, reports);
  checks.types(reached, reports);
  checks.later(reached, reports);
}

/// What the checks read.
struct Checks<'a> {
  /// The model.
  model: &'a Model,
  /// The closed types.
  rows: &'a Rows,
}

/// Reports `message` at `at`.
fn refuse(
  reports: &mut Reports,
  at: Location,
  message: Cow<'static, str>,
  help: Option<&'static str>,
  other: Option<Location>,
) {
  let Some(mut report) = reports.start(DiagnosticKind::UnsupportedInGraphql, at) else {
    return;
  };
  report = report.message(message);
  if let Some(help) = help {
    report = report.help(help);
  }
  if let Some(other) = other {
    report = report.label(other, "the interface shows it here");
  }
  reports.keep(report);
}

impl Checks<'_> {
  /// The lists and `!`s that `ty` has in GraphQL, with a `!` of its own when `non_null`: counted
  /// until they are more than a type may have.
  fn wrappers(&self, mut ty: RowId, mut non_null: bool) -> u32 {
    let mut count: u32 = 0;
    loop {
      match self.rows.head(ty) {
        Head::Def(def) if def == self.model.builtins().non_zero() => {
          let Some(arg) = self.rows.args(ty).first() else {
            return count;
          };
          ty = arg.ty;
        }
        Head::List => {
          count += u32::from(non_null) + 1;
          let Some(arg) = self.rows.args(ty).first() else {
            return count;
          };
          (ty, non_null) = (arg.ty, arg.non_null);
        }
        Head::Def(def) => match self.model.def(def).collection() {
          Some(Collection::Set) => {
            count += u32::from(non_null) + 1;
            let Some(arg) = self.rows.args(ty).first() else {
              return count;
            };
            (ty, non_null) = (arg.ty, true);
          }
          // A list of its entries, each of them with a `!`.
          Some(Collection::Map) => return count + u32::from(non_null) + 2,
          None => return count + u32::from(non_null),
        },
      }
      if count > MAX_WRAPPERS {
        return count;
      }
    }
  }

  /// Reports a type at `at` that has too many lists and `!`s.
  fn depth(&self, ty: RowId, non_null: bool, at: Location, reports: &mut Reports) {
    if self.wrappers(ty, non_null) > MAX_WRAPPERS {
      let message = format!(
        "a type of GraphQL has at most {MAX_WRAPPERS} lists and `!`s around its name, and this \
         has more"
      );
      refuse(reports, at, message.into(), Some(TOO_DEEP), None);
    }
  }

  /// Every type that is written: of the members, of a union's wrappers and of a map's values.
  fn depths(&self, reached: &Reached<'_>, reports: &mut Reports) {
    for (held, used) in &reached.uses {
      if let Some(written) = self.model.member(held.member).ty() {
        let at = self.model.type_expr(written).location();
        self.depth(used.ty, used.non_null, at, reports);
      }
    }
    for members in reached.wrapped.values() {
      for (&member, &value) in members {
        let at = self.model.type_expr(member).location();
        self.depth(value, true, at, reports);
      }
    }
    for (entry, &at) in &reached.entries {
      self.depth(entry.value.ty, entry.value.non_null, at, reports);
    }
  }

  /// `owner.member`, quoted as a report quotes what the program spells.
  fn member_name(&self, member: MemberId) -> String {
    let member = self.model.member(member);
    let owner = self.model.def(member.owner()).name();
    format!(
      "{}.{}",
      Excerpt(owner.as_bytes()),
      Excerpt(member.name().as_bytes())
    )
  }

  /// An argument or input field that is left out and that a client would have to give.
  fn required(&self, reached: &Reached<'_>, reports: &mut Reports) {
    for &member in &reached.required {
      let message = format!(
        "`{}` is left out, is non-null and has no default: no client can give it",
        self.member_name(member)
      );
      refuse(
        reports,
        self.model.member(member).location(),
        message.into(),
        Some("give it a default: no client can give it"),
        None,
      );
    }
  }

  /// A field that is left out of a type though an interface that it declares shows it.
  fn shown(&self, reached: &Reached<'_>, reports: &mut Reports) {
    for (&ty, declared) in &reached.implements {
      let Some(def) = self.rows.def(ty) else {
        continue;
      };
      let left_out: BTreeMap<&str, MemberId> = self
        .model
        .def(def)
        .fields()
        .into_iter()
        .filter(|field: &MemberId| reached.asked.get(field) == Some(&true))
        .map(|field: MemberId| (self.model.member(field).name(), field))
        .collect();
      if left_out.is_empty() {
        continue;
      }
      for &Declared { interface, .. } in declared {
        let Some(interface) = self.rows.def(interface) else {
          continue;
        };
        for field in self.model.def(interface).fields() {
          if reached.asked.get(&field) != Some(&false) {
            continue;
          }
          let Some(&mine) = left_out.get(self.model.member(field).name()) else {
            continue;
          };
          let message = format!(
            "`{}` is left out, and the interface `{}` shows it",
            self.member_name(mine),
            Excerpt(self.model.def(interface).name().as_bytes())
          );
          refuse(
            reports,
            self.model.member(mine).location(),
            message.into(),
            Some("leave it out of the interface too"),
            Some(self.model.member(field).location()),
          );
        }
      }
    }
  }

  /// A reached type that GraphQL has nothing for.
  fn types(&self, reached: &Reached<'_>, reports: &mut Reports) {
    let type_ref = self.model.builtins().type_ref();
    for node in &reached.nodes {
      if self.rows.def(node.ty) == Some(type_ref) {
        refuse(
          reports,
          node.lead.at,
          "a `TypeRef`, the name of a definition, is no type of GraphQL".into(),
          None,
          None,
        );
      }
    }
  }

  /// What is not lowered yet: the default of an argument or an input field, and a union or a map
  /// that an input holds.
  fn later(&self, reached: &Reached<'_>, reports: &mut Reports) {
    for (&Held { member, .. }, &Use { ty, .. }) in &reached.uses {
      let of = self.model.member(member);
      if !matches!(of.kind(), MemberKind::Argument | MemberKind::InputField) {
        continue;
      }
      if let Some(default) = of.default() {
        refuse(
          reports,
          self.model.value(default).location(),
          "the default of an argument or an input field is not lowered yet".into(),
          None,
          None,
        );
      }
      if let Some(written) = of.ty() {
        let at = self.model.type_expr(written).location();
        self.on_input(ty, at, reports);
      }
    }
    // An added type stands at no member.
    for node in &reached.nodes {
      if node.side == Side::Input && node.lead.within().is_none() {
        self.on_input(node.ty, node.lead.at, reports);
      }
    }
  }

  /// Reports `ty`, which an input holds at `at`, when it is a union or a map, or a list of one.
  fn on_input(&self, mut ty: RowId, at: Location, reports: &mut Reports) {
    loop {
      let Head::Def(def) = self.rows.head(ty) else {
        let Some(arg) = self.rows.args(ty).first() else {
          return;
        };
        ty = arg.ty;
        continue;
      };
      let message = match self.collection_or_union(def) {
        Some(Input::Map) => "a map that an input holds is not lowered yet",
        Some(Input::Union) => "a union that an input holds is not lowered yet",
        Some(Input::Through) => {
          let Some(arg) = self.rows.args(ty).first() else {
            return;
          };
          ty = arg.ty;
          continue;
        }
        None => return,
      };
      refuse(reports, at, message.into(), None, None);
      return;
    }
  }

  /// What `def` is where an input holds it, when that matters.
  fn collection_or_union(&self, def: DefId) -> Option<Input> {
    if def == self.model.builtins().non_zero() {
      return Some(Input::Through);
    }
    let of = self.model.def(def);
    match of.collection() {
      Some(Collection::Map) => Some(Input::Map),
      Some(Collection::Set) => Some(Input::Through),
      None => (of.kind() == DefKind::Union).then_some(Input::Union),
    }
  }
}

/// What a definition is where an input holds it.
enum Input {
  /// A map.
  Map,
  /// A union.
  Union,
  /// What holds the values of its one argument.
  Through,
}
