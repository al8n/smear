//! A pin on the spelling of smear-codegen's diagnostic codes, as `smear/tests/diagnostic_codes.rs`
//! is for smear's own.
//!
//! `tests/golden/codes.txt` is derived from `DiagnosticKind::ALL`, one line per variant:
//! `<Variant> <code> <error|warning>`. A variant added without a code does not compile, so what the
//! compiler cannot notice, and every consumer feels, is a code being renamed or a severity moving.
//! That is what this file refuses.
//!
//! Bless it with `UPDATE_GOLDEN=1`, read the diff, and run again without the variable: an update
//! run writes the file and still fails.

use std::{fmt::Write as _, path::PathBuf};

use smear_codegen::DiagnosticKind;

// The helper is shared by every golden test of this crate, and this one uses `check` alone.
#[allow(dead_code)]
#[path = "support/golden.rs"]
mod golden;

/// The committed golden: every variant of [`DiagnosticKind::ALL`], in declaration order.
fn golden_path() -> PathBuf {
  PathBuf::from(env!("CARGO_MANIFEST_DIR"))
    .join("tests")
    .join("golden")
    .join("codes.txt")
}

/// The lines the golden pins.
fn produced() -> String {
  let mut out = String::new();
  for kind in DiagnosticKind::ALL {
    let _ = writeln!(
      out,
      "{kind:?} {} {}",
      kind.code().as_str(),
      kind.severity().as_str()
    );
  }
  out
}

#[test]
fn codes_match_the_golden() {
  if let Err(report) = golden::check(&golden_path(), &produced()) {
    panic!("{report}");
  }
}
