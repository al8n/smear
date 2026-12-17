//! A number with a suffix, a `char` literal, a typed form, a `const { … }` block, a field's default,
//! a definition's, and a union member that is a list or written with `!`, before the analyzer gives
//! each its meaning: lowering reports each as an item of a kind it does not know, once for a file
//! and at the form. A value form it lowers as one refused node, of which coercion says nothing, and
//! a default or such a member it lowers not at all. A typed form and a block are each one node
//! whatever they hold. A custom scalar keeps a list with one inside it whole, and the list's
//! refused node is never read.
#![cfg(all(any(feature = "std", feature = "alloc"), feature = "analysis"))]

use smear::{
  analysis::graphqlx::{
    Analysis, Diagnostic, Layout, Limits, Options, Package, PackageId, SourceFile, SourceId, Tier,
    analyze,
  },
  diagnostic::{Diagnose, Location},
  lexer::tokora::SimpleSpan,
};

/// The code lowering reports an item of a kind it does not know with.
const UNKNOWN_ITEM: &str = "smear::graphqlx::unknown-item";

/// The code of a program with no query root, which none of these programs declares.
const NO_QUERY_ROOT: &str = "smear::schema::missing-query-root-operation-type";

/// The analysis of `text` as the one file `schema.graphqlx` of the `Flat` root package `app`.
fn analyze_text(text: &str) -> Analysis {
  let root: Package<&str> = Package::new("app", Layout::Flat, Tier::Std)
    .with_files([SourceFile::new("schema.graphqlx", text)]);
  analyze(&root, &[], &Limits::new(), &Options::new())
}

/// The root package's one file, `schema.graphqlx`.
fn schema_file(analysis: &Analysis) -> SourceId {
  let sources = analysis.sources();
  analysis
    .model()
    .package(PackageId::new(3))
    .sources()
    .into_iter()
    .find(|id: &SourceId| sources.source(*id).path() == "schema.graphqlx")
    .expect("the root package's file")
}

/// Where `literal`, written right after the first `before`, is in `text`, the file `source`.
fn after(source: SourceId, text: &str, before: &str, literal: &str) -> Location {
  let written = format!("{before}{literal}");
  let start = text
    .find(written.as_str())
    .unwrap_or_else(|| panic!("`{written}` is not written"))
    + before.len();
  Location::new(source.get(), SimpleSpan::new(start, start + literal.len()))
}

/// Each diagnostic's code and primary location, in the list's order, but for the missing query
/// root.
fn found(analysis: &Analysis) -> Vec<(&'static str, Location)> {
  analysis
    .diagnostics()
    .iter()
    .filter(|diagnostic: &&Diagnostic| diagnostic.code().as_str() != NO_QUERY_ROOT)
    .map(|diagnostic: &Diagnostic| (diagnostic.code().as_str(), diagnostic.primary()))
    .collect()
}

/// One `unknown-item` at the number, and nothing else: an arm that reported and still lowered
/// the number would add `invalid-default-value` from coercion.
#[test]
fn a_suffixed_number_is_an_unknown_item_and_nothing_more() {
  for (text, before, literal) in [
    ("input I { n: u8 = 1u8 }\n", "n: u8 = ", "1u8"),
    ("input F { x: f32 = 1.5f32 }\n", "x: f32 = ", "1.5f32"),
  ] {
    let analysis = analyze_text(text);
    let schema = schema_file(&analysis);
    assert_eq!(
      found(&analysis),
      [(UNKNOWN_ITEM, after(schema, text, before, literal))],
      "{text:?}"
    );
    assert!(!analysis.is_ok(), "{text:?}: a reported number is an error");
  }
}

/// Two suffixed numbers in one file are one report, at the first, and the second reaches no
/// coercion that could report it.
#[test]
fn the_report_is_once_for_a_file() {
  let text = "input I {\n  a: u8 = 1u8\n  b: f32 = 2.5f32\n}\n";
  let analysis = analyze_text(text);
  let schema = schema_file(&analysis);
  assert_eq!(
    found(&analysis),
    [(UNKNOWN_ITEM, after(schema, text, "a: u8 = ", "1u8"))]
  );
}

/// A suffixed number inside a list is still one node, so the count lowering charged holds and
/// nothing panics. A custom scalar keeps the list whole, and its refused node is never read.
#[test]
fn a_nested_suffixed_number_keeps_the_count() {
  for (text, before, literal) in [
    ("input L { xs: [u8] = [1, 2u8, 3] }\n", "[1, ", "2u8"),
    (
      "scalar Json\ninput J { s: Json = [1, 2u8] }\n",
      "[1, ",
      "2u8",
    ),
  ] {
    let analysis = analyze_text(text);
    let schema = schema_file(&analysis);
    assert_eq!(
      found(&analysis),
      [(UNKNOWN_ITEM, after(schema, text, before, literal))],
      "{text:?}"
    );
  }
}

/// A suffixed number inside a `bytes` list is reported once, by lowering. The list's reading meets
/// the refused element without asking what it is, and says nothing of it, where the default is
/// written and where an instantiation judges it: the value is left unresolved, and no
/// `invalid-default-value` joins the report. An element that is no byte keeps its report.
#[test]
fn a_suffixed_byte_is_reported_once() {
  for (text, before) in [
    ("input I { data: bytes = [1u8] }\n", "data: bytes = ["),
    (
      "type Query {\n  f(b: Box<bytes>): Int\n}\ninput Box<T> {\n  v: T = [1u8]\n}\n",
      "v: T = [",
    ),
  ] {
    let analysis = analyze_text(text);
    let schema = schema_file(&analysis);
    assert_eq!(
      found(&analysis),
      [(UNKNOWN_ITEM, after(schema, text, before, "1u8"))],
      "{text:?}"
    );
  }

  let text = "input I { data: bytes = [1u8, \"a\"] }\n";
  let analysis = analyze_text(text);
  let schema = schema_file(&analysis);
  assert_eq!(
    found(&analysis),
    [
      (UNKNOWN_ITEM, after(schema, text, "[", "1u8")),
      (
        "smear::schema::invalid-default-value",
        after(schema, text, "1u8, ", "\"a\"")
      ),
    ]
  );
}

/// One `unknown-item` at the `char` literal, and nothing else: an arm that reported and still
/// lowered the literal would add `invalid-default-value` from coercion.
#[test]
fn a_char_literal_is_an_unknown_item_and_nothing_more() {
  let text = "input I { c: u8 = 'a' }\n";
  let analysis = analyze_text(text);
  let schema = schema_file(&analysis);
  assert_eq!(
    found(&analysis),
    [(UNKNOWN_ITEM, after(schema, text, "c: u8 = ", "'a'"))]
  );
  assert!(!analysis.is_ok(), "a reported literal is an error");
}

/// A list of `char` literals is one node for each, so the count lowering charged holds and nothing
/// panics. A custom scalar keeps the list whole, and its refused nodes are never read.
#[test]
fn a_list_of_char_literals_keeps_the_count() {
  for text in [
    "input L { cs: [u8] = ['a', 'b'] }\n",
    "scalar Json\ninput J { s: Json = ['a', 'b'] }\n",
  ] {
    let analysis = analyze_text(text);
    let schema = schema_file(&analysis);
    assert_eq!(
      found(&analysis),
      [(UNKNOWN_ITEM, after(schema, text, "[", "'a'"))],
      "{text:?}"
    );
  }
}

/// A `char` literal and a suffixed number in one file are one report, at the first.
#[test]
fn a_char_and_a_suffixed_number_are_one_report() {
  let text = "input I {\n  a: u8 = 'a'\n  b: u8 = 1u8\n}\n";
  let analysis = analyze_text(text);
  let schema = schema_file(&analysis);
  assert_eq!(
    found(&analysis),
    [(UNKNOWN_ITEM, after(schema, text, "a: u8 = ", "'a'"))]
  );
}

/// A typed object is one `unknown-item` at the whole form, and nothing else: neither its type, a
/// declared input object, nor its fields are read, so no `invalid-default-value` follows it.
#[test]
fn a_typed_object_is_an_unknown_item_and_nothing_more() {
  let text = "input P { x: u8 }\ninput I { p: P = P { x: 1 } }\n";
  let analysis = analyze_text(text);
  let schema = schema_file(&analysis);
  assert_eq!(
    found(&analysis),
    [(UNKNOWN_ITEM, after(schema, text, "p: P = ", "P { x: 1 }"))]
  );
  assert!(!analysis.is_ok(), "a reported form is an error");
}

/// A typed value is one `unknown-item` at the whole form, and nothing else.
#[test]
fn a_typed_value_is_an_unknown_item_and_nothing_more() {
  let text = "input I { u: u8 = u8(1) }\n";
  let analysis = analyze_text(text);
  let schema = schema_file(&analysis);
  assert_eq!(
    found(&analysis),
    [(UNKNOWN_ITEM, after(schema, text, "u: u8 = ", "u8(1)"))]
  );
  assert!(!analysis.is_ok(), "a reported form is an error");
}

/// A typed form in a list is one node, whatever it holds, so the count lowering charged holds and
/// nothing panics. A custom scalar keeps the list whole, and its refused node is never read.
#[test]
fn a_typed_form_in_a_list_keeps_the_count() {
  for text in [
    "input L { xs: [u8] = [1, u8(2), 3] }\n",
    "scalar Json\ninput J { s: Json = [1, u8([2, 3]), 4] }\n",
  ] {
    let analysis = analyze_text(text);
    let schema = schema_file(&analysis);
    let form = if text.contains("u8([2, 3])") {
      "u8([2, 3])"
    } else {
      "u8(2)"
    };
    assert_eq!(
      found(&analysis),
      [(UNKNOWN_ITEM, after(schema, text, "1, ", form))],
      "{text:?}"
    );
  }
}

/// A typed form and a `char` literal in one file are one report, at the first.
#[test]
fn a_typed_form_and_a_char_are_one_report() {
  let text = "input I {\n  a: u8 = u8(1)\n  b: u8 = 'a'\n}\n";
  let analysis = analyze_text(text);
  let schema = schema_file(&analysis);
  assert_eq!(
    found(&analysis),
    [(UNKNOWN_ITEM, after(schema, text, "a: u8 = ", "u8(1)"))]
  );
}

/// A block is one `unknown-item` at the whole block, whatever its expression holds, an operator or
/// none, and nothing else: lowering enters no block, so nothing it holds is read.
#[test]
fn a_block_is_an_unknown_item_and_nothing_more() {
  for (text, block) in [
    ("input I { n: u8 = const { 1 } }\n", "const { 1 }"),
    ("input I { n: u8 = const { 1 + 2 } }\n", "const { 1 + 2 }"),
    ("input I { n: u8 = const { -1 } }\n", "const { -1 }"),
    (
      "input I { b: bytes = const { b\"x\" } }\n",
      "const { b\"x\" }",
    ),
  ] {
    let analysis = analyze_text(text);
    let schema = schema_file(&analysis);
    assert_eq!(
      found(&analysis),
      [(UNKNOWN_ITEM, after(schema, text, " = ", block))],
      "{text:?}"
    );
    assert!(!analysis.is_ok(), "{text:?}: a reported block is an error");
  }
}

/// A block in a list is one node, whatever its expression holds, so the count lowering charged
/// holds.
#[test]
fn a_block_in_a_list_keeps_the_count() {
  let text = "input L { xs: [u8] = [1, const { 2 * 3 }, 3] }\n";
  let analysis = analyze_text(text);
  let schema = schema_file(&analysis);
  assert_eq!(
    found(&analysis),
    [(UNKNOWN_ITEM, after(schema, text, "1, ", "const { 2 * 3 }"))]
  );
}

/// A block and a `char` literal in one file are one report, at the first.
#[test]
fn a_block_and_a_char_are_one_report() {
  let text = "input I {\n  a: u8 = const { 1 + 2 }\n  b: u8 = 'a'\n}\n";
  let analysis = analyze_text(text);
  let schema = schema_file(&analysis);
  assert_eq!(
    found(&analysis),
    [(
      UNKNOWN_ITEM,
      after(schema, text, "a: u8 = ", "const { 1 + 2 }")
    )]
  );
}

/// A field's default is one `unknown-item` at the default, from its `=` to its value's end, and
/// nothing else, and a second one in the file adds no report.
#[test]
fn a_fields_default_is_an_unknown_item_and_nothing_more() {
  for text in [
    "type T { f: Int = 1 }\n",
    "type T { f: Int = 1 g: Int = 2 }\n",
  ] {
    let analysis = analyze_text(text);
    let schema = schema_file(&analysis);
    assert_eq!(
      found(&analysis),
      [(
        UNKNOWN_ITEM,
        Location::new(schema.get(), SimpleSpan::new(16, 19))
      )],
      "{text:?}"
    );
    assert!(
      !analysis.is_ok(),
      "{text:?}: a reported default is an error"
    );
  }
}

/// The default a scalar, an enum, an interface or a union writes at its end is one `unknown-item`
/// at the default, from its `=` to its value's end, and nothing else.
#[test]
fn a_definitions_default_is_an_unknown_item_and_nothing_more() {
  for (text, at) in [
    ("scalar S = 0\n", (9, 12)),
    ("enum E { A B } = A\n", (15, 18)),
    (
      "interface I { a: Int } = A\ntype A implements I { a: Int }\n",
      (23, 26),
    ),
    (
      "union U = A | B = A\ntype A { a: Int }\ntype B { b: Int }\n",
      (16, 19),
    ),
  ] {
    let analysis = analyze_text(text);
    let schema = schema_file(&analysis);
    assert_eq!(
      found(&analysis),
      [(
        UNKNOWN_ITEM,
        Location::new(schema.get(), SimpleSpan::new(at.0, at.1))
      )],
      "{text:?}"
    );
    assert!(
      !analysis.is_ok(),
      "{text:?}: a reported default is an error"
    );
  }
}

/// A union member that is a list, or that is written with `!`, is one `unknown-item` at the member,
/// and the first of several is the file's one report. A path member beside it is lowered as one is
/// today.
#[test]
fn a_list_or_non_null_union_member_is_an_unknown_item() {
  const TYPES: &str = "type A { a: Int }\ntype B { b: Int }\n";
  for (members, at) in [
    ("union U = [A] | B\n", (10, 13)),
    ("union U = A! | B\n", (10, 12)),
    ("union U = [A] | B!\n", (10, 13)),
  ] {
    let text = format!("{members}{TYPES}");
    let analysis = analyze_text(&text);
    let schema = schema_file(&analysis);
    assert_eq!(
      found(&analysis),
      [(
        UNKNOWN_ITEM,
        Location::new(schema.get(), SimpleSpan::new(at.0, at.1))
      )],
      "{text:?}"
    );
    assert!(!analysis.is_ok(), "{text:?}: a reported member is an error");
  }
}

/// A constant and a type alias are one `unknown-item` each, at the item, from the collect walk,
/// which declares nothing of either. The walk finds every other form with no meaning yet too, so a
/// file holding one and then a constant has its one report at the form, the first: a field's
/// default, or a suffixed number.
#[test]
fn a_constant_or_an_alias_is_an_unknown_item() {
  for (text, at) in [
    ("const KB: u32 = 1024\n", (0, 20)),
    ("\"doc\" const X: i32 = 1\n", (0, 22)),
    ("mod m { const X: i32 = 1 }\n", (8, 24)),
    ("type Ids = [id!]\n", (0, 16)),
    ("type T { f: Int = 1 }\nconst X: i32 = 1\n", (16, 19)),
    ("input I { n: u8 = 1u8 }\nconst X: i32 = 1\n", (18, 21)),
  ] {
    let analysis = analyze_text(text);
    let schema = schema_file(&analysis);
    assert_eq!(
      found(&analysis),
      [(
        UNKNOWN_ITEM,
        Location::new(schema.get(), SimpleSpan::new(at.0, at.1))
      )],
      "{text:?}"
    );
    assert!(!analysis.is_ok(), "{text:?}: a reported item is an error");
  }
}

/// A form with no meaning yet that lowering never reaches is reported all the same, once, where
/// it is written: inside an extension whose type is not found, beside the extension's own refusal,
/// and inside a schema definition that gives the schema nothing, a second one. The collect walk
/// reports it, from what the width pass found as it read the item.
#[test]
fn a_form_lowering_never_reaches_is_still_reported() {
  for (text, at) in [
    ("extend type Missing { f: Int = 1 }\n", (29, 32)),
    ("extend interface Missing { f: Int = 1 }\n", (34, 37)),
    ("extend union Missing = [A]\n", (23, 26)),
    ("extend input Missing { a: u8 = 1u8 }\n", (31, 34)),
    ("extend type Missing { f(a: u8 = 'c'): Int }\n", (32, 35)),
    (
      "type Q { a: Int }\nschema { query: Q }\nschema @d(x: 1u8) { query: Q }\n",
      (51, 54),
    ),
  ] {
    let analysis = analyze_text(text);
    let schema = schema_file(&analysis);
    let unknown: Vec<Location> = found(&analysis)
      .into_iter()
      .filter(|(code, _)| *code == UNKNOWN_ITEM)
      .map(|(_, location)| location)
      .collect();
    assert_eq!(
      unknown,
      [Location::new(schema.get(), SimpleSpan::new(at.0, at.1))],
      "{text}"
    );
    assert!(!analysis.is_ok(), "{text}");
  }
}

/// The two parser layers lower a suffixed number, a `char` literal, a typed form and a block
/// alike: the same codes at the same places.
#[cfg(all(feature = "rowan_0_17", feature = "std"))]
#[test]
fn both_layers_agree() {
  use smear::{analysis::graphqlx::analyze_with, parser::graphqlx::Lossless};

  for text in [
    "input I { n: u8 = 1u8 }\n",
    "input I {\n  a: u8 = 1u8\n  b: f32 = 2.5f32\n}\n",
    "input L { xs: [u8] = [1, 2u8, 3] }\n",
    "input I { data: bytes = [1u8] }\n",
    "input I { c: u8 = 'a' }\n",
    "input L { cs: [u8] = ['a', 'b'] }\n",
    "input I {\n  a: u8 = 'a'\n  b: u8 = 1u8\n}\n",
    "input P { x: u8 }\ninput I { p: P = P { x: 1 } }\n",
    "input I { u: u8 = u8(1) }\n",
    "input L { xs: [u8] = [1, u8(2), 3] }\n",
    "input I {\n  a: u8 = u8(1)\n  b: u8 = 'a'\n}\n",
    "input I { n: u8 = const { 1 } }\n",
    "input I { n: u8 = const { 1 + 2 } }\n",
    "input I { n: u8 = const { -1 } }\n",
    "input I { b: bytes = const { b\"x\" } }\n",
    "input L { xs: [u8] = [1, const { 2 * 3 }, 3] }\n",
    "input I {\n  a: u8 = const { 1 + 2 }\n  b: u8 = 'a'\n}\n",
    "type T { f: Int = 1 }\n",
    "type T { f: Int = 1 g: Int = 2 }\n",
    "scalar S = 0\n",
    "enum E { A B } = A\n",
    "interface I { a: Int } = A\ntype A implements I { a: Int }\n",
    "union U = A | B = A\ntype A { a: Int }\ntype B { b: Int }\n",
    "union U = [A] | B\ntype A { a: Int }\ntype B { b: Int }\n",
    "union U = A! | B\ntype A { a: Int }\ntype B { b: Int }\n",
    "union U = [A] | B!\ntype A { a: Int }\ntype B { b: Int }\n",
    "const KB: u32 = 1024\n",
    "\"doc\" const X: i32 = 1\n",
    "mod m { const X: i32 = 1 }\n",
    "type Ids = [id!]\n",
    "type T { f: Int = 1 }\nconst X: i32 = 1\n",
    "input I { n: u8 = 1u8 }\nconst X: i32 = 1\n",
    "extend type Missing { f: Int = 1 }\n",
    "extend interface Missing { f: Int = 1 }\n",
    "extend union Missing = [A]\n",
    "extend input Missing { a: u8 = 1u8 }\n",
    "extend type Missing { f(a: u8 = 'c'): Int }\n",
    "type Q { a: Int }\nschema { query: Q }\nschema @d(x: 1u8) { query: Q }\n",
  ] {
    let syntactic = analyze_text(text);
    let root: Package<&str> = Package::new("app", Layout::Flat, Tier::Std)
      .with_files([SourceFile::new("schema.graphqlx", text)]);
    let (lossless, _trees) = analyze_with(
      &Lossless::new(),
      &root,
      &[],
      &Limits::new(),
      &Options::new(),
    );
    assert_eq!(found(&lossless), found(&syntactic), "{text:?}");
  }
}
