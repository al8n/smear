use std::{fmt::Write as _, path::PathBuf};

use smear_compiler::graphqlx::{
  Analysis, Cx, DiagnosticKind, Namespace, Packages, TyKind, TypeExprId, TypeExprKind, ValueId,
  ValueKind, Visitor, schema, visit,
};
use tokora::diagnostic::{Code, Diagnose};

use super::{WAIVABLE, waivable};
use crate::test_support::analyze;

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
fn the_class_is_the_four() {
  assert_eq!(
    WAIVABLE,
    [
      schema::MISSING_QUERY_ROOT_OPERATION_TYPE,
      schema::UNION_MEMBER_NOT_OBJECT,
      DiagnosticKind::GenericEnum.code(),
      schema::ONE_OF_FIELD_NOT_NULLABLE,
    ]
  );
  for code in catalogue() {
    assert_eq!(waivable(code), WAIVABLE.contains(&code), "`{code}`");
  }
  // Denied by default: a code outside the catalogue is no member either.
  assert!(!waivable(Code::new("smear::syntax::unexpected-token")));
}

/// The unresolved shapes a walk of what the supplied packages wrote reaches: the type occurrences
/// that did not resolve or have the unresolved type, and the unresolved values.
#[derive(Default)]
struct Unresolved {
  types: usize,
  values: usize,
}

impl Visitor for Unresolved {
  fn type_expr(&mut self, cx: &mut Cx<'_>, ty: TypeExprId) {
    let model = cx.model();
    let occurrence = model.type_expr(ty);
    if matches!(occurrence.kind(), TypeExprKind::Unresolved)
      || matches!(model.ty(occurrence.ty()).kind(), TyKind::Unresolved)
    {
      self.types += 1;
    }
  }

  fn value(&mut self, cx: &mut Cx<'_>, value: ValueId) {
    if matches!(cx.model().value(value).kind(), ValueKind::Unresolved) {
      self.values += 1;
    }
  }
}

/// What `analysis` holds unresolved, as a walk over the supplied packages reaches it.
fn unresolved(analysis: &Analysis) -> (usize, usize) {
  let mut found = Unresolved::default();
  let _ = visit(analysis, Packages::Supplied, &mut found);
  (found.types, found.values)
}

/// The codes `analysis` reports, in its list's order.
fn codes(analysis: &Analysis) -> Vec<Code> {
  analysis.diagnostics().iter().map(Diagnose::code).collect()
}

#[test]
fn undefined_type_can_drop_a_bound_and_keep_no_occurrence_of_it() {
  // Why `undefined-type` is denied: the where-predicate whose left side names nothing is dropped
  // whole, so the scalar keeps no bound and the model no unresolved occurrence, and a walk of the
  // model finds nothing refused. Once smear keeps an occurrence for it, or reports it under a code
  // of its own, this test fails, and the code may be classified again.
  let analysis = analyze(&[(
    "schema.graphqlx",
    "type Query { ok: Int }\nscalar Token<T> where Missing: MapKey\n",
  )]);
  assert_eq!(codes(&analysis), [schema::UNDEFINED_TYPE]);
  let model = analysis.model();
  let token = model
    .lookup(Namespace::Type, "^::app::Token")
    .expect("`Token` is defined");
  assert!(model.def(token).bounds().is_empty(), "the bound is kept");
  assert_eq!(unresolved(&analysis), (0, 0));
}

#[test]
fn invalid_default_value_at_an_instantiation_keeps_no_unresolved_value() {
  // Why `invalid-default-value` is denied: judged at `Range<String>`, the default `10` does not fit,
  // and is reported at the occurrence, in the directive's argument. The default stays its
  // definition's `Literal`, so the model holds no unresolved value; and the error marks the
  // directive's contribution, where every rule then says nothing, its second argument `r` included.
  let analysis = analyze(&[(
    "schema.graphqlx",
    "type Query { ok: Int }\ninput Range<T = Int> { max: T = 10 }\n\
     directive @d(r: Range<String>, r: Int) on OBJECT\n",
  )]);
  assert_eq!(codes(&analysis), [schema::INVALID_DEFAULT_VALUE]);
  assert_eq!(unresolved(&analysis), (0, 0));
}
