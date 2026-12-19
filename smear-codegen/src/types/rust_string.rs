//! Parsing Rust type strings written in `@repr` and `@extern` (design §5.1, CG7).
//!
//! Every string crosses [`crate::fragment::parse`], under its 256-byte limit and Rust 2024 bare
//! `gen` check.

use smear_compiler::graphqlx::Diagnostic;
use syn::{Path, Type};
use tokora::diagnostic::Location;

use crate::{
  DiagnosticKind, facts,
  fragment::{self, Refused},
};

/// A parsed Rust type string from `@repr` or `@extern`.
#[derive(Clone, Debug, PartialEq, Eq)]
pub(crate) enum RustString {
  /// A complete Rust type (non-generic definition or position `@repr`).
  Type(Type),
  /// A bare Rust path without type arguments (generic scalar `@extern` or `@repr(for:)`).
  Path(Path),
}

/// Parses `text` as a Rust `syn::Type` (when `!generic`) or bare `syn::Path` (when `generic`),
/// enforcing CG7 (no outer `Option`) and reporting refusals as `smear::codegen::invalid-rust-type`
/// at `at`.
pub(crate) fn parse_type_string(
  text: &str,
  at: Location,
  generic: bool,
) -> Result<RustString, Box<Diagnostic>> {
  if generic {
    let path = fragment::parse::<Path>(text)
      .map_err(|refused| invalid(at, refused_message(refused, text, "a bare Rust path")))?;
    if !path.segments.iter().all(|seg| seg.arguments.is_none()) {
      return Err(invalid(
        at,
        format!(
          "a generic definition's Rust type must be a bare path without type arguments: `{}`",
          excerpt(text)
        ),
      ));
    }
    if facts::is_option_path(&path) {
      return Err(invalid(
        at,
        format!(
          "a Rust type string may not name `Option` as its outer path (`{}`): nullness belongs to \
           the schema",
          excerpt(text)
        ),
      ));
    }
    Ok(RustString::Path(path))
  } else {
    let ty = fragment::parse::<Type>(text)
      .map_err(|refused| invalid(at, refused_message(refused, text, "a Rust type")))?;
    if facts::is_option_type(&ty) {
      return Err(invalid(
        at,
        format!(
          "a Rust type string may not have `Option` as its outer path (`{}`): nullness belongs to \
           the schema",
          excerpt(text)
        ),
      ));
    }
    Ok(RustString::Type(ty))
  }
}

/// Builds a boxed `invalid-rust-type` diagnostic at `at`.
fn invalid(at: Location, message: String) -> Box<Diagnostic> {
  let kind = DiagnosticKind::InvalidRustType;
  Box::new(
    Diagnostic::builder(kind.code(), at)
      .severity(kind.severity())
      .message(message)
      .build(),
  )
}

/// Formats a [`Refused`] error from [`fragment::parse`].
fn refused_message(refused: Refused, text: &str, what: &str) -> String {
  match refused {
    Refused::TooLong(length) => format!(
      "Rust type string holds {length} bytes, past the {} a Rust fragment may hold: write a type \
       alias in Rust and name that path instead",
      fragment::LIMIT
    ),
    Refused::Syntax(error) => {
      format!(
        "Rust type string is not {what}: `{}` ({error})",
        excerpt(text)
      )
    }
    Refused::Keyword(bare) => format!(
      "Rust type string is not {what} in Rust 2024, the output's edition: `{}` names `{}`, a \
       keyword there: {}",
      excerpt(text),
      bare.word(),
      bare.advice()
    ),
  }
}

/// First 64 chars of `text` so messages stay bounded.
fn excerpt(text: &str) -> String {
  let mut chars = text.chars();
  let head: String = chars.by_ref().take(64).collect();
  if chars.next().is_some() {
    format!("{head}…")
  } else {
    head
  }
}

#[cfg(test)]
mod tests;
