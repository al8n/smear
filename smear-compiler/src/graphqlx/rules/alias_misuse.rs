//! A type alias cannot be extended.
//!
//! `extend type Alias …` (and every other `extend <kind> Alias …`) is refused at the extension's
//! target path under `smear::graphqlx::alias-misuse`, with a help that names the definition the
//! alias expands to when it expands to one. Extending through an alias would hide whose definition
//! the orphan rule judges.
//!
//! The rule reads the public model and `Model::has_aliases`.

use std::{format, string::String};

use crate::graphqlx::{
  Cx, DefId, DefKind, Diagnostic, DiagnosticKind, NamedTy, TyKind, Visitor, diagnostic::Excerpt,
};

/// Reports each extension whose target is a type alias.
///
/// It reads a type alias's contributions in the `enter_def` hook and skips any extension whose
/// `has_errors()` is set: a phase already refused something in it.
///
/// It costs one look at each contribution of each type alias the walk enters, and keeps nothing
/// between two walks. Its messages quote names as excerpts, so each is bounded whatever the names'
/// lengths.
#[derive(Default)]
pub(super) struct AliasMisuse;

impl Visitor for AliasMisuse {
  fn enter_def(&mut self, cx: &mut Cx<'_>, def: DefId) {
    let model = cx.model();
    if !model.has_aliases() {
      return;
    }
    let definition = model.def(def);
    if definition.kind() != DefKind::Alias {
      return;
    }
    let kind = DiagnosticKind::AliasMisuse;
    let name = Excerpt(definition.name().as_bytes());
    let expanded: Option<DefId> = definition.aliased().and_then(|aliased| {
      match model.ty(model.type_expr(aliased).ty()).kind() {
        TyKind::Named(NamedTy { def: target, .. }) => Some(target),
        TyKind::List(_) | TyKind::Param(_) | TyKind::Unresolved => None,
      }
    });
    let help: String = match expanded {
      Some(target) => format!(
        "a type alias cannot be extended: extend `{}` instead",
        Excerpt(model.def(target).name().as_bytes())
      ),
      None => {
        String::from("a type alias cannot be extended: extend the target definition directly")
      }
    };
    for part in definition.contributions() {
      if !part.is_extension() || part.has_errors() {
        continue;
      }
      let mut report = Diagnostic::builder(kind.code(), part.location())
        .severity(kind.severity())
        .message(format!("the type alias `{name}` cannot be extended"))
        .primary_label(kind.title())
        .help(help.clone());
      if !definition.location().is_entire() {
        report = report.label(definition.location(), "the type alias is defined here");
      }
      cx.report(report.build());
    }
  }
}
