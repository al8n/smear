use std::{fmt::Write as _, path::PathBuf};

use smear_compiler::graphqlx::{DiagnosticKind, schema};
use tokora::diagnostic::Code;

use super::{WAIVABLE, waivable};

// The helper is shared by every golden test of this crate, and this one uses `check` alone.
#[allow(dead_code)]
#[path = "../../tests/support/golden.rs"]
mod golden;

/// Every code of smear's catalogue: `DiagnosticKind::ALL` in its order, then `schema::ALL`.
fn catalogue() -> impl Iterator<Item = Code> {
  DiagnosticKind::ALL
    .iter()
    .map(DiagnosticKind::code)
    .chain(schema::ALL.iter().copied())
}

/// The lines the golden pins: `<code> waivable` or `<code> denied`, one per code of the catalogue.
fn classification() -> String {
  let mut out = String::new();
  for code in catalogue() {
    let class = if waivable(code) { "waivable" } else { "denied" };
    let _ = writeln!(out, "{} {class}", code.as_str());
  }
  out
}

#[test]
fn the_classification_lists_every_code_smear_reports() {
  // A code smear adds is denied until a person classifies it: the golden then lacks its line, and
  // this test fails until the golden is blessed again.
  let golden_path = PathBuf::from(env!("CARGO_MANIFEST_DIR"))
    .join("tests")
    .join("golden")
    .join("waivers.txt");
  if let Err(report) = golden::check(&golden_path, &classification()) {
    panic!("{report}");
  }
}

#[test]
fn every_waivable_code_is_in_smears_catalogue() {
  for code in WAIVABLE {
    assert!(
      catalogue().any(|known| known == *code),
      "`{code}` is waivable and smear reports no such code"
    );
  }
}

#[test]
fn the_class_is_the_six() {
  assert_eq!(
    WAIVABLE,
    [
      schema::MISSING_QUERY_ROOT_OPERATION_TYPE,
      schema::UNION_MEMBER_NOT_OBJECT,
      schema::UNDEFINED_TYPE,
      DiagnosticKind::GenericEnum.code(),
      schema::ONE_OF_FIELD_NOT_NULLABLE,
      schema::INVALID_DEFAULT_VALUE,
    ]
  );
  for code in catalogue() {
    assert_eq!(waivable(code), WAIVABLE.contains(&code), "`{code}`");
  }
  // Denied by default: a code outside the catalogue is no member either.
  assert!(!waivable(Code::new("smear::syntax::unexpected-token")));
}
