use std::collections::BTreeSet;

use tokora::diagnostic::Severity;

use super::DiagnosticKind;

const FAMILY: &str = "smear::codegen::";

#[test]
fn every_code_is_in_the_codegen_family() {
  for kind in DiagnosticKind::ALL {
    let code = kind.code();
    let rule = code
      .as_str()
      .strip_prefix(FAMILY)
      .unwrap_or_else(|| panic!("{kind:?}'s code `{code}` is not in the `{FAMILY}` family"));
    // `[a-z]+(-[a-z]+)*`: lowercase words joined by single hyphens.
    assert!(!rule.is_empty(), "{kind:?}'s code names no rule");
    for word in rule.split('-') {
      assert!(
        !word.is_empty() && word.bytes().all(|byte| byte.is_ascii_lowercase()),
        "{kind:?}'s rule `{rule}` is not lowercase words joined by hyphens"
      );
    }
  }
}

#[test]
fn codes_are_unique() {
  let codes: BTreeSet<&str> = DiagnosticKind::ALL
    .iter()
    .map(|kind| kind.code().as_str())
    .collect();
  assert_eq!(codes.len(), DiagnosticKind::ALL.len());
}

#[test]
fn three_codes_are_warnings() {
  let warnings: Vec<DiagnosticKind> = DiagnosticKind::ALL
    .iter()
    .copied()
    .filter(|kind| matches!(kind.severity(), Severity::Warning))
    .collect();
  assert_eq!(
    warnings,
    [
      DiagnosticKind::MethodDropped,
      DiagnosticKind::LeftOut,
      DiagnosticKind::GetterLeftOut,
    ]
  );
  for kind in DiagnosticKind::ALL {
    if !warnings.contains(kind) {
      assert!(
        matches!(kind.severity(), Severity::Error),
        "{kind:?} is neither a warning nor an error"
      );
    }
  }
}

#[test]
fn all_lists_every_variant_once() {
  assert_eq!(DiagnosticKind::ALL.len(), 14);
  let distinct: BTreeSet<DiagnosticKind> = DiagnosticKind::ALL.iter().copied().collect();
  assert_eq!(distinct.len(), 14);
  // Declaration order, which the derived `Ord` follows.
  assert!(DiagnosticKind::ALL.windows(2).all(|pair| pair[0] < pair[1]));
}
