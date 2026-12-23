//! Name collisions in one Rust namespace (design §6.2).
//!
//! Every collision key is the identifier's unraw spelling (`r#foo` and `foo` are one name).
//! GraphQL and GraphQLx names are ASCII by their grammar, so schema-derived identifiers are already
//! in Unicode normalization form C.

use std::collections::BTreeMap;

use smear_compiler::graphqlx::{Cx, Diagnostic};
use syn::{Ident, ext::IdentExt};
use tokora::diagnostic::Location;

use crate::{DiagnosticKind, safe_ident::SafeIdent};

/// Help text for a collision a `@rust(name:)` escape resolves.
pub(crate) const HELP_ESCAPE: &str =
  "set a distinct Rust name with `@rust(name: \"…\")`, or rename one of them in the schema";

/// Help text for a module or package collision, which renaming resolves (or `@rust(name:)` on a
/// colliding definition).
pub(crate) const HELP_MODULE: &str = "rename one of them in the schema, or set a distinct Rust \
                                      name with `@rust(name: \"…\")` on a conflicting definition";

/// Help text for a collision of a type alias, which renaming alone resolves.
pub(crate) const HELP_ALIAS: &str = "rename one of them in the schema: an alias takes no directive";

/// Help text for a type parameter collision, which renaming the parameter resolves (design §6.2).
pub(crate) const HELP_PARAM: &str = "rename the type parameter in the schema";

/// What already holds a spelling in one Rust scope.
enum Owner {
  /// The tree's root scope marker (`CodegenOptions::with_scope`).
  ScopeMarker,
  /// The synthetic `__phantom` marker field on a generic struct (design §5.4).
  PhantomMarker,
  /// A schema package, module, definition, field, variant or type parameter.
  Schema { what: String, at: Location },
}

/// One Rust namespace's claimed spellings, keyed by unraw identifier text.
#[derive(Default)]
pub(crate) struct Scope {
  entries: BTreeMap<String, Owner>,
}

impl Scope {
  /// An empty scope.
  pub(crate) fn new() -> Self {
    Self::default()
  }

  /// Reserves the tree's root scope marker (`CodegenOptions::scope`), whose collision with a
  /// package module is `smear::codegen::model-error` rather than `name-collision`: the scope
  /// marker is renamed through `CodegenOptions::with_scope`, not `@rust(name: …)`.
  pub(crate) fn reserve_scope_marker(&mut self, scope: &Ident) {
    self
      .entries
      .insert(scope.unraw().to_string(), Owner::ScopeMarker);
  }

  /// Reserves the generated `__phantom` field name on generic structs so a `@rust(name: "__phantom")`
  /// or `@rust(name: "r#__phantom")` override is reported at its schema location.
  pub(crate) fn reserve_phantom_marker(&mut self) {
    self
      .entries
      .insert(String::from("__phantom"), Owner::PhantomMarker);
  }

  /// Reserves an already-accepted schema item or field name so a later type parameter with the
  /// same unraw spelling reports `smear::codegen::name-collision` at the parameter (design §6.2).
  pub(crate) fn reserve_schema(&mut self, name: &SafeIdent, what: String, at: Location) {
    self
      .entries
      .entry(name.ident().unraw().to_string())
      .or_insert(Owner::Schema { what, at });
  }

  /// Claims `name` for `what` at `at`. Reports and returns `false` when the scope already holds
  /// `name`'s unraw spelling.
  pub(crate) fn claim(
    &mut self,
    cx: &mut Cx<'_>,
    name: &SafeIdent,
    what: String,
    at: Location,
    help: &'static str,
  ) -> bool {
    let key = name.ident().unraw().to_string();
    match self.entries.get(&key) {
      Some(Owner::ScopeMarker) => {
        let kind = DiagnosticKind::ModelError;
        cx.report(
          Diagnostic::builder(kind.code(), at)
            .severity(kind.severity())
            .message(format!(
              "`{}` is spelled `{}` in Rust, which the scope marker is spelled in the same scope \
               already",
              name.original(),
              name.ident()
            ))
            .help(
              "rename the scope marker with `CodegenOptions::with_scope`, or rename the package in \
               the schema",
            )
            .build(),
        );
        false
      }
      Some(Owner::PhantomMarker) => {
        let kind = DiagnosticKind::NameCollision;
        cx.report(
          Diagnostic::builder(kind.code(), at)
            .severity(kind.severity())
            .message(format!(
              "`{}` is spelled `{}` in Rust, which collides with the generated `__phantom` marker \
               field on generic structs",
              name.original(),
              name.ident()
            ))
            .help(help)
            .build(),
        );
        false
      }
      Some(Owner::Schema {
        what: earlier_what,
        at: earlier_at,
      }) => {
        let kind = DiagnosticKind::NameCollision;
        cx.report(
          Diagnostic::builder(kind.code(), at)
            .severity(kind.severity())
            .message(format!(
              "`{}` is spelled `{}` in Rust, which collides with {earlier_what} in the same scope",
              name.original(),
              name.ident()
            ))
            .label(
              *earlier_at,
              format!("{earlier_what} is spelled `{}` here", name.ident()),
            )
            .help(help)
            .build(),
        );
        false
      }
      None => {
        self.entries.insert(key, Owner::Schema { what, at });
        true
      }
    }
  }
}

/// Reports a schema name that becomes no Rust identifier as `smear::codegen::name-collision`.
pub(crate) fn no_identifier(
  cx: &mut Cx<'_>,
  original: &str,
  what: &str,
  at: Location,
  help: &'static str,
) {
  let kind = DiagnosticKind::NameCollision;
  cx.report(
    Diagnostic::builder(kind.code(), at)
      .severity(kind.severity())
      .message(format!("{what} `{original}` becomes no Rust identifier"))
      .help(help)
      .build(),
  );
}

#[cfg(test)]
mod tests;
