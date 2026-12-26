//! Evidence tests for findings #1, #2, #4 and #5 in `smear-parser`.

#[cfg(all(feature = "std", feature = "graphql", feature = "rowan_0_17"))]
#[test]
fn switch_1_graphql_recovery_retains_definitions_after_lexer_error() {
  use smear_parser::graphql::{kinds::SyntaxKind, lossless::parse_document};

  let parsed = parse_document("scalar A @d(type? B");
  let root = parsed.syntax();
  let has_scalar = root
    .descendants()
    .any(|node| node.kind() == SyntaxKind::ScalarTypeDefinition);
  let has_object = root
    .descendants()
    .any(|node| node.kind() == SyntaxKind::ObjectTypeDefinition);
  let spans: Vec<core::ops::Range<usize>> = parsed.diagnostics().iter().map(|d| d.span()).collect();
  eprintln!(
    "EVIDENCE switch#1: scalar_def={has_scalar}, object_def={has_object}, diag_spans={spans:?}; expected both ScalarTypeDefinition and ObjectTypeDefinition retained (16..17 before 18..19)"
  );
  assert!(
    has_scalar && has_object,
    "switch#1: recovery lost definition nodes after lexer error (scalar_def={has_scalar}, object_def={has_object}, diag_spans={spans:?})"
  );
}

#[cfg(all(feature = "std", feature = "graphqlx"))]
#[test]
fn switch_2_public_ast_unlink_does_not_leave_panicking_state() {
  use smear_parser::graphqlx::{
    ast::{Nestable, TypeSystemItem},
    syntactic,
  };

  let mut item = syntactic::parse(
    syntactic::definition::type_system_item,
    "mod M { scalar S }",
  )
  .expect("valid mod item");

  drop(item.unlink());

  let mut slice_empty = false;
  let outcome = std::panic::catch_unwind(std::panic::AssertUnwindSafe(|| {
    if let TypeSystemItem::Mod(module) = item {
      slice_empty = module.items().is_empty();
      let _ = module.into_items().into_vec();
    }
  }));
  let (panicked, panic_msg) = match outcome {
    Ok(()) => (false, String::from("none")),
    Err(payload) => {
      let msg = payload
        .downcast_ref::<&str>()
        .copied()
        .map(String::from)
        .or_else(|| payload.downcast_ref::<String>().cloned())
        .unwrap_or_else(|| String::from("<non-string panic>"));
      (true, msg)
    }
  };
  eprintln!(
    "EVIDENCE switch#2: unlink() left items().is_empty()={slice_empty}, into_vec() panicked={panicked} ({panic_msg}); expected safe public API not to panic"
  );
  assert!(
    !panicked,
    "switch#2: public Nestable::unlink() + into_vec() panicked: {panic_msg}"
  );
}

#[cfg(all(feature = "std", feature = "graphqlx"))]
#[test]
fn switch_4_graphqlx_where_lookahead_reports_first_lexical_error() {
  use smear_parser::graphqlx::syntactic;
  use tokora::{SimpleSpan, diagnostic::Diagnose};

  let doc = syntactic::parse(syntactic::document, "union U=A where T:B X?");
  let (doc_code, doc_span) = match &doc {
    Ok(_) => (None, None),
    Err(errors) => match errors.first() {
      Some(err) => (Some(err.code().as_str().to_owned()), err.primary().span()),
      None => (None, None),
    },
  };

  let clause = syntactic::parse(syntactic::generic::where_clause, "where T:B X?");
  let clause_ok = clause.is_ok();
  eprintln!(
    "EVIDENCE switch#4: document err=({doc_code:?}, {doc_span:?}), where_clause ok={clause_ok}; expected document smear::syntax::unknown-character at 21..22 and where_clause Err"
  );
  assert!(
    doc_code.as_deref() == Some("smear::syntax::unknown-character")
      && doc_span == Some(SimpleSpan::new(21, 22))
      && !clause_ok,
    "switch#4: where lookahead skipped lexical error: document=({doc_code:?}, {doc_span:?}), where_clause_ok={clause_ok}"
  );
}

#[cfg(all(feature = "std", feature = "graphql", feature = "rowan_0_17"))]
#[test]
fn switch_5_failed_lossless_recovery_exhausts_durable_budget() {
  use smear_lexer::limits::LosslessLimits;
  use smear_parser::graphql::{kinds::SyntaxKind, lossless::parse_document_with_limits};
  use tokora::emitter::Severity;

  let limits = LosslessLimits::default().with_max_produce_events(1);
  let parsed = parse_document_with_limits("!", limits);
  let diags: Vec<(core::ops::Range<usize>, Severity, Option<usize>)> = parsed
    .diagnostics()
    .iter()
    .map(|d| (d.span(), d.severity(), d.skipped_tokens()))
    .collect();
  let has_budget_err = parsed
    .diagnostics()
    .iter()
    .any(|d| d.span() == (0..0) && d.severity() == Severity::Error);
  let root = parsed.syntax();
  let has_gap = root
    .descendants()
    .any(|node| node.kind() == SyntaxKind::Gap);
  let has_error_node = root
    .descendants()
    .any(|node| node.kind() == SyntaxKind::Error);
  eprintln!(
    "EVIDENCE switch#5: budget_err_0_0={has_budget_err}, has_gap={has_gap}, has_error_node={has_error_node}, diags={diags:?}; expected budget error at 0..0 and Gap node"
  );
  assert!(
    has_budget_err && has_gap,
    "switch#5: failed lossless recovery did not exhaust durable budget: budget_err_0_0={has_budget_err}, has_gap={has_gap}, has_error_node={has_error_node}, diags={diags:?}"
  );
}
