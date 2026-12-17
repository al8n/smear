//! The waivable class: the codes of smear's catalogue whose waiver smear-codegen honours.
//!
//! Deny by default. A waiver is honoured only for a code whose refusal keeps in the model what it
//! refuses, so that the generator's own rules still see it: each such shape the generator has no
//! rule for is then `smear::codegen::unsupported` or `smear::codegen::unresolved`, never a file
//! that leaves it out in silence. Every other code's waiver is ignored, and `analysis-not-ok`'s
//! help says so. That covers the `smear::syntax` family, `unknown-item`, `invalid-directory-name`
//! and `resource-limit`, each of which removes content from the model, and every code a later smear
//! adds, until a person classifies it.
//!
//! A code joins the class only with a test of what the model keeps for it, and the golden
//! `tests/golden/waivers.txt` lists every code of the catalogue with its class, so a code smear adds
//! fails that test until it is classified.
//!
//! `undefined-type` is denied: name resolution drops a whole where-predicate whose left side names
//! nothing, as in `scalar Token<T> where Missing: MapKey`, and keeps no occurrence of it, so the
//! model does not show what the code refused.

use smear_compiler::graphqlx::{DiagnosticKind, schema};
use tokora::diagnostic::Code;

/// The codes whose waiver is honoured, each with what the model keeps for it and the test that
/// pins that.
pub(crate) const WAIVABLE: &[Code] = &[
  // Keeps everything: no content is refused. A library analyzed as the root package has no query
  // root. Pinned by `a_library_without_a_query_root_generates_once_the_code_is_waived`.
  schema::MISSING_QUERY_ROOT_OPERATION_TYPE,
  // Keeps the union and its members, a member that is no object type included. Pinned by
  // `a_waived_non_object_union_member_reaches_a_report_not_a_panic`.
  schema::UNION_MEMBER_NOT_OBJECT,
  // Keeps the enum and its type parameters. Pinned by `a_waived_generic_enum_is_unsupported`.
  DiagnosticKind::GenericEnum.code(),
  // Keeps the field, written non-null. Pinned by
  // `a_waived_non_null_one_of_field_is_unsupported`.
  schema::ONE_OF_FIELD_NOT_NULLABLE,
  // Keeps the default, as `ValueKind::Unresolved`. Pinned by
  // `a_waived_invalid_default_value_is_unresolved`.
  schema::INVALID_DEFAULT_VALUE,
];

/// Whether a waiver of `code` is honoured: whether `code` is in the waivable class.
pub(crate) fn waivable(code: Code) -> bool {
  WAIVABLE.contains(&code)
}

#[cfg(test)]
mod tests;
