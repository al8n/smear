//! Unit tests for GraphQLx lowering internals.

use std::{format, string::String, vec::Vec};

use super::{Lowering, text::Work};
use crate::graphqlx::{
  Analysis, Diagnostics, Layout, Limits, Options, Package, SourceFile, Tier, analyze,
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
