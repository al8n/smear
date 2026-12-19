//! What each GraphQL/GraphQLx definition kind emits (design §7).

use smear_compiler::graphqlx::{Member, Model, Resolution, ValueKind};
use syn::{Attribute, Path, ext::IdentExt, parse_quote};

pub(crate) mod enumeration;
pub(crate) mod families;

/// Builds `#[deprecated(note = …)]` or `#[deprecated]` for a member carrying `@deprecated`, or
/// `None` when it does not (design §7.10).
pub(crate) fn deprecated_attr(model: &Model, member: Member<'_>) -> Option<Attribute> {
  let deprecated = model.builtins().deprecated();
  for &app_id in member.applications() {
    let app = model.application(app_id);
    if app.directive() != Resolution::Resolved(deprecated) {
      continue;
    }
    let note = app.arguments().iter().find_map(|arg| {
      if model.member(arg.argument()).name() != "reason" {
        return None;
      }
      match model.value(arg.value()).kind() {
        ValueKind::String(text) => Some(text),
        _ => None,
      }
    });
    return Some(match note {
      Some(reason) => parse_quote!(#[deprecated(note = #reason)]),
      None => parse_quote!(#[deprecated]),
    });
  }
  None
}

/// Whether `member` carries GraphQL's `@deprecated` directive.
#[cfg_attr(
  not(test),
  expect(dead_code, reason = "C4 checks deprecated members when lowering")
)]
pub(crate) fn is_deprecated(model: &Model, member: Member<'_>) -> bool {
  let deprecated = model.builtins().deprecated();
  member
    .applications()
    .iter()
    .any(|&app_id| model.application(app_id).directive() == Resolution::Resolved(deprecated))
}

/// Appends each path in `extra` to `base` unless `base` already holds a derive with the same last
/// path segment (compared unraw).
pub(crate) fn merge_derives(mut base: Vec<Path>, extra: &[Path]) -> Vec<Path> {
  for path in extra {
    let Some(last) = path.segments.last() else {
      continue;
    };
    let wanted = last.ident.unraw().to_string();
    let present = base.iter().any(|existing| {
      existing
        .segments
        .last()
        .is_some_and(|seg| seg.ident.unraw() == wanted)
    });
    if !present {
      base.push(path.clone());
    }
  }
  base
}

/// `#[allow(non_camel_case_types)]`, attached to items whose schema name (or type parameter name)
/// triggers rustc's lint (design §6.1, §10.2).
pub(crate) fn camel_allow_attr() -> Attribute {
  parse_quote!(#[allow(non_camel_case_types)])
}
