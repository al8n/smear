//! A union's own default and union-typed values before Z5 Part 2 gives union values their full
//! meaning: lowering (for union definition defaults) and coercion (for union-typed values, incl.
//! input-union defaults, directive arguments, and constants per RN3) report each as an item of a
//! kind it does not know, once for a file and at the form.
#![cfg(all(any(feature = "std", feature = "alloc"), feature = "analysis"))]

use smear::{
  analysis::graphqlx::{
    Analysis, Diagnostic, Layout, Limits, Options, Package, PackageId, SourceFile, SourceId, Tier,
    analyze,
  },
  diagnostic::{Diagnose, Location},
  lexer::tokora::SimpleSpan,
};

/// The code lowering or coercion reports an item of a kind it does not know yet with.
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

/// A union-typed field default or typed form against a union (interim until Z5) is one
/// `unknown-item` at its value, once per file, and leaves the value unresolved.
#[test]
fn a_union_field_default_or_typed_form_is_an_unknown_item() {
  for (text, before, literal) in [
    (
      "type A { a: Int }\nunion U = A\ntype T { u: U = A }\n",
      "u: U = ",
      "A",
    ),
    (
      "type A { a: Int }\nunion U = A\ntype T { u: U = A v: U = null }\n",
      "u: U = ",
      "A",
    ),
    (
      "type A { a: Int }\nunion U = A\ntype T { u: U = A { a: 1 } }\n",
      "u: U = ",
      "A { a: 1 }",
    ),
    (
      "type A { a: Int }\nunion U = A\ntype T { u: U = A({ a: 1 }) }\n",
      "u: U = ",
      "A({ a: 1 })",
    ),
    (
      "union In = Int | String\ntype T { f(a: In = 1): Int }\n",
      "a: In = ",
      "1",
    ),
    (
      "union In = Int | String\ninput Box { x: In = 1 }\n",
      "x: In = ",
      "1",
    ),
    (
      "union In = Int | String\ndirective @d(x: In) on OBJECT\ntype T @d(x: 1) { ok: Int }\n",
      "@d(x: ",
      "1",
    ),
    (
      "union In = Int | String\nconst C: In = 1\n",
      "const C: In = ",
      "1",
    ),
  ] {
    let analysis = analyze_text(text);
    let schema = schema_file(&analysis);
    assert_eq!(
      found(&analysis),
      [(UNKNOWN_ITEM, after(schema, text, before, literal))],
      "{text:?}"
    );
    assert!(
      !analysis.is_ok(),
      "{text:?}: a reported default is an error"
    );
  }
}

/// The default a union writes at its end is one `unknown-item` at the default, from its `=` to its
/// value's end, and nothing else (interim until Z5).
#[test]
fn a_unions_default_is_an_unknown_item_and_nothing_more() {
  for (text, at) in [
    (
      "union U = A | B = A\ntype A { a: Int }\ntype B { b: Int }\n",
      (16, 19),
    ),
    (
      "union U = A | B = const { A {} }\ntype A { a: Int }\ntype B { b: Int }\n",
      (16, 32),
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

/// The two parser layers agree on every remaining union interim form: the same codes at the same
/// places.
#[cfg(all(feature = "rowan_0_17", feature = "std"))]
#[test]
fn both_layers_agree() {
  use smear::{analysis::graphqlx::analyze_with, parser::graphqlx::Lossless};

  for text in [
    "type A { a: Int }\nunion U = A\ntype T { u: U = A }\n",
    "type A { a: Int }\nunion U = A\ntype T { u: U = A { a: 1 } }\n",
    "type A { a: Int }\nunion U = A\ntype T { u: U = A({ a: 1 }) }\n",
    "union U = A | B = A\ntype A { a: Int }\ntype B { b: Int }\n",
    "union U = A | B = const { A {} }\ntype A { a: Int }\ntype B { b: Int }\n",
    "union In = Int | String\ntype T { f(a: In = 1): Int }\n",
    "union In = Int | String\nconst C: In = 1\n",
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
