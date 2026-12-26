//! Unit tests for GraphQLx lowering internals.

use std::{format, string::String, vec::Vec};

use smear_lexer::limits::{MAX_NESTING_DEPTH, SyntacticLimits};
use smear_parser::graphqlx::Syntactic;
use tokora::diagnostic::Diagnose;

use super::{
  Lowering, MAX_TEXT_BYTES, Side,
  names::Position,
  text::{self, Work},
  values,
  walk::{Held, Use},
};
use crate::graphqlx::{
  Analysis, DiagnosticKind, Diagnostics, Layout, Limits, Options, Package, SourceFile, Tier,
  analyze, analyze_with,
};

/// Analyzes `text` as the root package's one file, asserting that it is ok.
fn analyzed(text: &str) -> Analysis {
  let root: Package<&str> = Package::new("app", Layout::Flat, Tier::Std)
    .with_files([SourceFile::new("schema.graphqlx", text)]);
  let analysis = analyze(&root, &[], &Limits::new(), &Options::new());
  assert!(analysis.is_ok(), "{text}: {:?}", analysis.diagnostics());
  analysis
}

/// Lowers `text` and returns the lowered SDL together with its search counts.
fn lowered_work(text: &str) -> (String, Work) {
  let analysis = analyzed(text);
  let (lowered, work) = Lowering::new()
    .lower_counted(&analysis)
    .unwrap_or_else(|refused: Diagnostics| panic!("{text}: {refused:?}"));
  (String::from(lowered.sdl()), work)
}

/// A schema where `In<T>` and `Sc<T>` each carry `apps` applications of `@a` before `@oneOf` or
/// `@specifiedBy`, and are reached at `2^depth` distinct type arguments without growth.
fn repeated_applications_schema(depth: usize, apps: usize) -> String {
  let mut text = String::from(
    "directive @a repeatable on INPUT_OBJECT | SCALAR\n\
     input L<T> { x: T }\n\
     input R<T> { x: T }\n",
  );
  let repeated = " @a".repeat(apps);
  text.push_str(&format!("input In<T>{repeated} @oneOf {{ v: T }}\n"));
  text.push_str(&format!(
    "scalar Sc<T>{repeated} @specifiedBy(url: \"https://example.com\")\n"
  ));
  for level in 0..depth {
    let next = level + 1;
    text.push_str(&format!(
      "input A{level}<T> {{ l: A{next}<L<T>> r: A{next}<R<T>> }}\n"
    ));
  }
  text.push_str(&format!(
    "input A{depth}<T> {{ i: In<T> s: Sc<T> }}\n\
     type Query {{ f(a: A0<Int>): Int }}\n"
  ));
  text
}

/// A schema where `Opts<U>` declares `count` fields and an open default sets every one of them
/// in scrambled order.
fn input_object_literal_schema(count: usize) -> String {
  let mut fields = String::new();
  let mut entries = String::new();
  // Walk a coprime stride so field names are not already sorted when indexed.
  let stride = 7;
  assert!(count.is_power_of_two());
  for step in 0..count {
    let index = (step * stride) % count;
    fields.push_str(&format!(" f{index:04}: U"));
    if step != 0 {
      entries.push_str(", ");
    }
    entries.push_str(&format!("f{index:04}: 1"));
  }
  format!(
    "input Opts<U> {{{fields} }}\n\
     input R<T = Int> {{ v: Opts<T> = {{ {entries} }} }}\n\
     type Query {{ q(r: R<Int>): Int }}\n"
  )
}

/// A schema where `E` declares `count` values and an open default names the last value `count`
/// times.
fn enum_literal_schema(count: usize) -> String {
  let mut values = String::new();
  let stride = 7;
  assert!(count.is_power_of_two());
  let mut last = String::new();
  for step in 0..count {
    let index = (step * stride) % count;
    let name = format!("V{index:04}");
    values.push(' ');
    values.push_str(&name);
    if step + 1 == count {
      last = name;
    }
  }
  let items: Vec<&str> = core::iter::repeat_n(last.as_str(), count).collect();
  format!(
    "enum E {{{values} }}\n\
     input R<T = E> {{ v: [T] = [{}] }}\n\
     type Query {{ q(r: R<E>): Int }}\n",
    items.join(", ")
  )
}

/// Searching `@oneOf` and `@specifiedBy` is memoized per definition rather than repeated for each
/// instantiation.
#[test]
fn directive_application_lookup_is_linear() {
  let (small_sdl, small) = lowered_work(&repeated_applications_schema(3, 32));
  let (large_sdl, large) = lowered_work(&repeated_applications_schema(6, 128));
  assert!(small_sdl.contains("@oneOf"));
  assert!(small_sdl.contains("@specifiedBy(url: \"https://example.com\")"));
  assert!(large_sdl.contains("@oneOf"));
  assert!(large_sdl.contains("@specifiedBy(url: \"https://example.com\")"));
  assert_eq!(small.applications, 2 * (32 + 1));
  assert_eq!(large.applications, 2 * (128 + 1));
}

/// Looking up fields of an input object literal under a type parameter scales sub-quadratically.
#[test]
fn open_input_object_field_lookup_is_not_quadratic() {
  let (small_n, large_n) = (32usize, 512usize);
  let (small_sdl, small) = lowered_work(&input_object_literal_schema(small_n));
  let (large_sdl, large) = lowered_work(&input_object_literal_schema(large_n));
  assert!(small_sdl.contains("f0000: 1"));
  assert!(large_sdl.contains("f0511: 1"));
  assert!(small.member_comparisons > 0);
  // A quadratic scan performs n*(n+1)/2 = 131,328 comparisons at n=512 (~248x the n=32 count).
  let quadratic = (large_n as u64) * (large_n as u64 + 1) / 2;
  assert!(
    large.member_comparisons < quadratic / 3,
    "comparisons at n={large_n}: {} (quadratic: {quadratic})",
    large.member_comparisons
  );
  assert!(
    large.member_comparisons < small.member_comparisons * 80,
    "small={}, large={}",
    small.member_comparisons,
    large.member_comparisons
  );
}

/// Looking up enum values in a literal under a type parameter scales sub-quadratically.
#[test]
fn open_enum_value_lookup_is_not_quadratic() {
  let (small_n, large_n) = (32usize, 512usize);
  let (small_sdl, small) = lowered_work(&enum_literal_schema(small_n));
  let (large_sdl, large) = lowered_work(&enum_literal_schema(large_n));
  assert!(small_sdl.contains("v: [E] = ["));
  assert!(large_sdl.contains("v: [E] = ["));
  assert!(small.member_comparisons > 0);
  // A quadratic scan performs n*n = 262,144 comparisons at n=512 (256x the n=32 count).
  let quadratic = (large_n as u64) * (large_n as u64);
  assert!(
    large.member_comparisons < quadratic / 3,
    "comparisons at n={large_n}: {} (quadratic: {quadratic})",
    large.member_comparisons
  );
  assert!(
    large.member_comparisons < small.member_comparisons * 80,
    "small={}, large={}",
    small.member_comparisons,
    large.member_comparisons
  );
}

/// An unreported `Untold` default fails closed with `unsupported-in-graphql` and truncates the
/// partial default text, for both closed and open defaults.
#[test]
fn untold_default_arm_fails_closed() {
  for (source, closed) in [
    ("type Query { f(a: Int = 1): Int }", true),
    (
      "input R<T = Int> { v: T = 1 } type Query { f(r: R<Int>): Int }",
      false,
    ),
  ] {
    let analysis = analyzed(source);
    let lowered = Lowering::new().build_named(&analysis).expect("named");
    let (&held, _) = lowered
      .named
      .uses
      .iter()
      .find(|&(held, _): &(&Held, &Use)| analysis.model().member(held.member).default().is_some())
      .expect("one defaulted member");
    let reports =
      values::settle_untold_for_test(&lowered, held.member, held.ty, closed, analysis.ceiling())
        .expect_err("unreported untold fails closed");
    assert_eq!(reports.len(), 1, "{source}");
    assert_eq!(
      reports.iter().next().expect("one report").code(),
      DiagnosticKind::UnsupportedInGraphql.code(),
      "{source}"
    );
  }
}

/// A member whose lowered type entry is absent fails closed with `unsupported-in-graphql`.
#[test]
fn missing_member_type_arm_fails_closed() {
  let analysis = analyzed("type Query { x: Int }");
  let mut lowered = Lowering::new().build_named(&analysis).expect("named");
  lowered.named.uses.clear();
  let reports = text::write(
    &lowered,
    MAX_TEXT_BYTES,
    MAX_NESTING_DEPTH,
    analysis.ceiling(),
  )
  .err()
  .expect("missing member type fails closed");
  assert_eq!(reports.len(), 1);
  assert_eq!(
    reports.iter().next().expect("one report").code(),
    DiagnosticKind::UnsupportedInGraphql.code()
  );
}

/// A type with no lowered GraphQL name fails closed with `unsupported-in-graphql`.
#[test]
fn missing_type_name_arm_fails_closed() {
  let analysis = analyzed("type Query { x: Int }");
  let mut lowered = Lowering::new().build_named(&analysis).expect("named");
  let used = *lowered.named.uses.values().next().expect("one field use");
  lowered.named.called.remove(&Position {
    ty: used.ty,
    side: Side::Output,
  });
  let reports = text::write(
    &lowered,
    MAX_TEXT_BYTES,
    MAX_NESTING_DEPTH,
    analysis.ceiling(),
  )
  .err()
  .expect("missing type name fails closed");
  assert_eq!(reports.len(), 1);
  assert_eq!(
    reports.iter().next().expect("one report").code(),
    DiagnosticKind::UnsupportedInGraphql.code()
  );
}

/// A rootless lowering with no root-named type and no schema description omits the `schema` block
/// and writes a parseable type-system document.
#[test]
fn rootless_lowering_without_root_names_omits_schema_block() {
  let analysis = analyzed("type User { id: ID! } type Root { u: User } schema { query: Root }");
  let mut lowered = Lowering::new().build_named(&analysis).expect("named");
  lowered.named.roots = [None; 3];
  let written = text::write(
    &lowered,
    MAX_TEXT_BYTES,
    MAX_NESTING_DEPTH,
    analysis.ceiling(),
  )
  .expect("rootless lowering without root-named types writes valid SDL");
  assert!(!written.sdl.contains("schema {"));
  assert!(written.sdl.contains("type User {"));
  assert!(written.sdl.contains("type Root {"));
  #[cfg(feature = "graphql")]
  {
    lowered.sdl = written.sdl;
    lowered.marks = written.marks;
    let reports = lowered
      .schema()
      .expect_err("GraphQL rejects a schema with no query root");
    assert_eq!(
      reports.iter().next().expect("one report").code(),
      crate::graphqlx::schema::MISSING_QUERY_ROOT_OPERATION_TYPE
    );
  }
}

/// A rootless lowering that reaches a type named `Query`, `Mutation` or `Subscription`, or carries
/// a schema description, refuses instead of writing an invalid empty `schema { }` block or
/// silently promoting a type to a root.
#[test]
fn rootless_lowering_refuses_empty_schema_block() {
  for source in [
    "mod m { type Query { x: Int } } type Root { q: ~::m::Query } schema { query: Root }",
    "\"App schema\" schema { query: Root } type Root { x: Int }",
  ] {
    let analysis = analyzed(source);
    let mut lowered = Lowering::new().build_named(&analysis).expect("named");
    lowered.named.roots = [None; 3];
    let reports = text::write(
      &lowered,
      MAX_TEXT_BYTES,
      MAX_NESTING_DEPTH,
      analysis.ceiling(),
    )
    .err()
    .expect("rootless schema block must fail closed");
    assert_eq!(reports.len(), 1, "{source}");
    assert_eq!(
      reports.iter().next().expect("one report").code(),
      DiagnosticKind::UnsupportedInGraphql.code(),
      "{source}"
    );
  }
}

/// Re-parsing a default literal honors `Lowering::with_max_nesting_depth`, and a literal deeper
/// than the configured ceiling is refused at its source with a resource-limit diagnostic naming
/// `with_max_nesting_depth`.
#[test]
fn literal_default_honors_max_nesting_depth() {
  let deep = format!("{}1{}", "[".repeat(26), "]".repeat(26));
  let parser = Syntactic::with_limits(SyntacticLimits::with_max_nesting_depth(32));
  for source in [
    format!("scalar Day input R<T = Day> {{ v: T = {deep} }} type Query {{ f(r: R<Day>): Int }}"),
    format!("scalar Day type Query {{ f(a: Day = {deep}): Int }}"),
  ] {
    let root: Package<&str> = Package::new("app", Layout::Flat, Tier::Std)
      .with_files([SourceFile::new("schema.graphqlx", source.as_str())]);
    let (analysis, _) = analyze_with(&parser, &root, &[], &Limits::new(), &Options::new());
    assert!(analysis.is_ok(), "{source}: {:?}", analysis.diagnostics());

    let reports = Lowering::new()
      .lower(&analysis)
      .expect_err("default nesting ceiling refuses deeper literal");
    assert_eq!(reports.len(), 1, "{source}");
    let report = reports.iter().next().expect("one report");
    assert_eq!(
      report.code(),
      DiagnosticKind::ResourceLimit.code(),
      "{source}"
    );
    let span = report.primary().span().expect("default has a span");
    assert_eq!(&source[span.start()..span.end()], deep.as_str(), "{source}");
    let message = format!("{report}");
    assert!(
      message.contains("with_max_nesting_depth"),
      "{source}: {message}"
    );
    assert!(
      report
        .help()
        .is_some_and(|help: &str| help.contains("with_max_nesting_depth")),
      "{source}: {:?}",
      report.help()
    );

    let lowered = Lowering::new()
      .with_max_nesting_depth(32)
      .lower(&analysis)
      .unwrap_or_else(|refused: Diagnostics| panic!("{source}: {refused:?}"));
    assert!(lowered.sdl().contains(deep.as_str()), "{source}");
  }

  // Lowering the ceiling below the parser default also refuses shallower defaults at their source.
  let source = "input R<T = Int> { v: [[T]] = [[1]] } type Query { f(r: R<Int>): Int }";
  let analysis = analyzed(source);
  let reports = Lowering::new()
    .with_max_nesting_depth(2)
    .lower(&analysis)
    .expect_err("nesting ceiling of 2 refuses `[[1]]`");
  assert_eq!(reports.len(), 1);
  let report = reports.iter().next().expect("one report");
  assert_eq!(report.code(), DiagnosticKind::ResourceLimit.code());
  let span = report.primary().span().expect("default has a span");
  assert_eq!(&source[span.start()..span.end()], "[[1]]");
  assert!(format!("{report}").contains("with_max_nesting_depth"));

  let lowered = Lowering::new()
    .with_max_nesting_depth(3)
    .lower(&analysis)
    .expect("nesting ceiling of 3 admits `[[1]]`");
  assert!(lowered.sdl().contains("v: [[Int]] = [[1]]"));
}

/// Repeated converted objects referencing a shared custom-scalar literal parse that literal once
/// per shared literal table row rather than once per emitted copy.
#[test]
fn converted_object_caches_shared_custom_scalar_literals() {
  let pad = " ".repeat(16 * 1024);
  let copies: Vec<&str> = core::iter::repeat_n("SEED", 64).collect();
  let source = format!(
    "scalar Json\n\
     input Cell<T = f32> {{\n\
       x: T = 16777217.0\n\
       raw: Json = [{pad}1{pad}]\n\
       tag: Int\n\
     }}\n\
     const SEED: Cell<f32> = {{ tag: 1 }}\n\
     type Query {{\n\
       many(items: [Cell<f64>!] = [{}]): Int\n\
     }}\n",
    copies.join(", ")
  );
  let (sdl, work) = lowered_work(&source);
  assert_eq!(work.literal_parses, 1, "{work:?}");
  let expected_entry = "{x: 16777216.0, raw: [1], tag: 1}";
  assert_eq!(sdl.matches(expected_entry).count(), 64, "{sdl}");

  // A shared unspellable custom-scalar literal is also refused cleanly across converted uses.
  let bad = "\
scalar Json
input Cell<T = f32> {
  x: T = 16777217.0
  raw: Json = 1_000
  tag: Int
}
const SEED: Cell<f32> = { tag: 1 }
type Query {
  first(a: Cell<f64> = SEED): Int
  second(b: Cell<f64> = SEED): Int
}
";
  let bad_analysis = analyzed(bad);
  let reports = Lowering::new()
    .lower(&bad_analysis)
    .expect_err("GraphQLx underscore integer literal is refused for custom scalar");
  assert!(reports.has_errors());
  assert_eq!(
    reports.iter().next().expect("one report").code(),
    DiagnosticKind::UnsupportedInGraphql.code()
  );

  // Tight `max_text_bytes` rejects a literal whose rendered form cannot fit in the output budget.
  let tight_analysis = analyzed(&source);
  let tight_reports = Lowering::new()
    .with_max_text_bytes(64)
    .lower(&tight_analysis)
    .expect_err("tight max_text_bytes refuses full schema");
  assert_eq!(
    tight_reports.iter().next().expect("one report").code(),
    DiagnosticKind::ResourceLimit.code()
  );
}
