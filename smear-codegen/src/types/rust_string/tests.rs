use smear_compiler::graphqlx::schema;
use tokora::diagnostic::{Diagnose, Location};

use super::{RustString, parse_type_string};
use crate::{
  CodegenOptions, DiagnosticKind,
  test_support::{analyze, begin},
};

fn waive_query_root() -> CodegenOptions {
  CodegenOptions::new().with_waived([schema::MISSING_QUERY_ROOT_OPERATION_TYPE])
}

#[test]
fn a_string_that_does_not_parse_is_invalid_rust_type() {
  let at = Location::entire(0);
  let err = parse_type_string("not a::type!", at, false).expect_err("invalid type");
  assert_eq!(err.code(), DiagnosticKind::InvalidRustType.code());
  assert_eq!(err.primary(), at);

  // Bare `gen` is refused in Rust 2024 through `fragment::parse`.
  let err = parse_type_string("gen::Thing", at, false).expect_err("bare gen");
  assert_eq!(err.code(), DiagnosticKind::InvalidRustType.code());

  // At a schema `@extern`, the diagnostic stands at the `type` argument.
  let text = "scalar Bad @extern(lang: \"rust\", type: \"not a::type!\")\n";
  let analysis = analyze(&[("schema.graphqlx", text)]);
  let (_, reported) = begin(&analysis, &waive_query_root());
  let invalid: Vec<_> = reported
    .iter()
    .filter(|d| d.code() == DiagnosticKind::InvalidRustType.code())
    .collect();
  assert_eq!(invalid.len(), 1, "{reported:#?}");
  let type_arg = text.find("type:").expect("type arg");
  assert_eq!(
    invalid[0].primary().span().map(|s| s.start()),
    Some(type_arg),
    "{invalid:#?}"
  );
}

#[test]
fn an_outer_option_is_invalid_rust_type_at_any_route() {
  let at = Location::entire(0);
  for bad in [
    "Option<u64>",
    "core::option::Option<u64>",
    "::std::option::Option<u64>",
    "r#Option<u64>",
    "(Option<u64>)",
  ] {
    let err = parse_type_string(bad, at, false).expect_err(bad);
    assert_eq!(err.code(), DiagnosticKind::InvalidRustType.code(), "{bad}");
  }
  // An `Option` inside a wrapper or from another crate is allowed.
  assert!(matches!(
    parse_type_string("Vec<Option<u64>>", at, false),
    Ok(RustString::Type(_))
  ));
  assert!(matches!(
    parse_type_string("my_crate::Option<u64>", at, false),
    Ok(RustString::Type(_))
  ));

  // Through all three schema routes: `@extern`, position `@repr`, and schema `@repr(for:)`.
  for (label, schema_text) in [
    (
      "extern",
      "scalar Bad @extern(lang: \"rust\", type: \"Option<u64>\")\n",
    ),
    (
      "position @repr",
      "type Query { a: Int @repr(lang: \"rust\", type: \"core::option::Option<u64>\") }\n",
    ),
    (
      "schema @repr(for:)",
      "scalar Money\n\
       schema @repr(for: Money, lang: \"rust\", type: \"::std::option::Option<u64>\") { query: Query }\n\
       type Query { m: Money }\n",
    ),
  ] {
    let analysis = analyze(&[("schema.graphqlx", schema_text)]);
    let (_, reported) = begin(&analysis, &waive_query_root());
    let invalid: Vec<_> = reported
      .iter()
      .filter(|d| d.code() == DiagnosticKind::InvalidRustType.code())
      .collect();
    assert_eq!(invalid.len(), 1, "{label}: {reported:#?}");
  }
}

#[test]
fn a_generic_scalars_string_is_a_bare_path() {
  let at = Location::entire(0);
  assert!(matches!(
    parse_type_string("indexmap::IndexMap", at, true),
    Ok(RustString::Path(_))
  ));
  let err = parse_type_string("indexmap::IndexMap<K, V>", at, true)
    .expect_err("generic path may not carry type arguments");
  assert_eq!(err.code(), DiagnosticKind::InvalidRustType.code());

  let err = parse_type_string("core::option::Option", at, true)
    .expect_err("generic path may not be Option");
  assert_eq!(err.code(), DiagnosticKind::InvalidRustType.code());
}
