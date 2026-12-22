//! Mirror of vitrina's generated method names (design §6.3, plan §1 row 19).
//!
//! Computes the exact method name vitrina emits for each field family, table row, and variant
//! family so Stage 10 can claim names deterministically and skip any colliding family before
//! building a model.

use heck::ToSnakeCase;
use syn::{Ident, ext::IdentExt};
use vitrina_codegen::{Family, MapRow, SetRow, VecKey};

use crate::Shape;

/// Rust's strict and reserved keywords, plus `gen` (edition 2024), matching vitrina-codegen's
/// `emit/names.rs`. A generated method whose raw name is one of these takes a trailing `_`.
const KEYWORDS: &[&str] = &[
  "abstract", "as", "async", "await", "become", "box", "break", "const", "continue", "crate", "do",
  "dyn", "else", "enum", "extern", "false", "final", "fn", "for", "gen", "if", "impl", "in", "let",
  "loop", "macro", "match", "mod", "move", "mut", "override", "priv", "pub", "ref", "return",
  "self", "Self", "static", "struct", "super", "trait", "true", "try", "type", "typeof", "unsafe",
  "unsized", "use", "virtual", "where", "while", "yield",
];

/// Returns `raw` with a trailing `_` if `raw` is a Rust keyword (including `gen`).
pub(crate) fn method_name(raw: &str) -> String {
  if KEYWORDS.contains(&raw) {
    format!("{raw}_")
  } else {
    raw.to_owned()
  }
}

/// The stem vitrina uses for a named struct field: its identifier with any leading `r#` stripped.
pub(crate) fn field_stem(ident: &Ident) -> String {
  ident.unraw().to_string()
}

/// The stem vitrina uses for an enum variant: its unraw identifier in snake_case.
pub(crate) fn variant_stem(ident: &Ident) -> String {
  ident.unraw().to_string().to_snake_case()
}

/// The method name vitrina emits for `family` on a field with unraw `stem` and optional unraw
/// `singular`, or `None` when the row does not exist without a singular.
pub(crate) fn field_method_name(
  stem: &str,
  family: Family,
  singular: Option<&str>,
) -> Option<String> {
  let raw = match family {
    Family::Get => stem.to_owned(),
    Family::Mut => format!("{stem}_mut"),
    Family::Ref => format!("{stem}_ref"),
    Family::RefMut => format!("{stem}_ref_mut"),
    Family::Into => format!("into_{stem}"),
    Family::Set => format!("set_{stem}"),
    Family::With => format!("with_{stem}"),
    Family::Clear => format!("clear_{stem}"),
    Family::Update => format!("update_{stem}"),
    Family::MaybeSet => format!("maybe_set_{stem}"),
    Family::MaybeWith => format!("maybe_with_{stem}"),
    Family::Without => format!("without_{stem}"),
    Family::Take => format!("take_{stem}"),
    Family::Toggle => format!("toggle_{stem}"),
    Family::SetIf => format!("set_{stem}_if"),
    Family::WithIf => format!("with_{stem}_if"),
    Family::Vec(key) => key.method_name(stem, singular)?,
    Family::Map(row) => row.method_name(stem, singular)?,
    Family::Members(row) => row.method_name(stem, singular)?,
    _ => return None,
  };
  Some(method_name(&raw))
}

/// Every `(Family, method_name)` a field with `stem`, `shape` and `singular` admits when every
/// family for that shape is on, in design §6.3's order (`Family::WORDS`, then the shape's table).
#[cfg_attr(
  not(test),
  expect(
    dead_code,
    reason = "tests verify the full shape mirror against vitrina-codegen"
  )
)]
pub(crate) fn names(stem: &str, shape: &Shape, singular: Option<&Ident>) -> Vec<(Family, String)> {
  let singular_str = singular.map(|ident| ident.unraw().to_string());
  let mut out = Vec::new();

  for family in Family::WORDS {
    let admitted = match family {
      Family::MaybeSet | Family::MaybeWith => {
        matches!(shape, Shape::Option { .. } | Shape::Presence { .. })
      }
      Family::Toggle | Family::SetIf | Family::WithIf => matches!(shape, Shape::Bool),
      _ => true,
    };
    if admitted && let Some(name) = field_method_name(stem, family, singular_str.as_deref()) {
      out.push((family, name));
    }
  }

  match shape {
    Shape::Vec { .. } => {
      for key in VecKey::ALL {
        let family = Family::Vec(key);
        if let Some(name) = field_method_name(stem, family, singular_str.as_deref()) {
          out.push((family, name));
        }
      }
    }
    Shape::Map { .. } => {
      for &row in MapRow::ALL {
        let family = Family::Map(row);
        if let Some(name) = field_method_name(stem, family, singular_str.as_deref()) {
          out.push((family, name));
        }
      }
    }
    Shape::Set { .. } => {
      for &row in SetRow::ALL {
        let family = Family::Members(row);
        if let Some(name) = field_method_name(stem, family, singular_str.as_deref()) {
          out.push((family, name));
        }
      }
    }
    Shape::Plain | Shape::Bool | Shape::Option { .. } | Shape::Presence { .. } => {}
  }

  out
}

/// The name vitrina gives the function that answers the default of the field of unraw `stem`.
pub(crate) fn default_fn_name(stem: &str) -> String {
  format!("default_{stem}")
}

/// The name vitrina gives the constant of the default of the field of unraw `stem`.
pub(crate) fn default_const_name(stem: &str) -> String {
  format!("DEFAULT_{}", stem.to_ascii_uppercase())
}

/// The `is_<stem>` predicate name for a variant with snake_case `stem`.
pub(crate) fn variant_is_name(stem: &str) -> String {
  method_name(&format!("is_{stem}"))
}

/// The three method names emitted for `VariantFamily::Unwrap`: owned, `_ref`, and `_mut`.
pub(crate) fn variant_unwrap_names(stem: &str) -> [String; 3] {
  let owned = method_name(&format!("unwrap_{stem}"));
  let ref_name = method_name(&format!("{owned}_ref"));
  let mut_name = method_name(&format!("{owned}_mut"));
  [owned, ref_name, mut_name]
}

/// The three method names emitted for `VariantFamily::TryUnwrap`: owned, `_ref`, and `_mut`.
pub(crate) fn variant_try_unwrap_names(stem: &str) -> [String; 3] {
  let owned = method_name(&format!("try_unwrap_{stem}"));
  let ref_name = method_name(&format!("{owned}_ref"));
  let mut_name = method_name(&format!("{owned}_mut"));
  [owned, ref_name, mut_name]
}

#[cfg(test)]
mod tests;
