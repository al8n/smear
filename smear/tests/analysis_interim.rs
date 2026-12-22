//! A union's own default, before the analyzer gives it its meaning: it is an item of a kind it does
//! not know, said once for a file and at the form, and lowering lowers nothing of it.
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

/// The default a union writes at its end is one `unknown-item` at the default, from its `=` to its
/// value's end, and nothing else.
#[test]
fn a_unions_default_is_an_unknown_item_and_nothing_more() {
  let text = "union U = A | B = A\ntype A { a: Int }\ntype B { b: Int }\n";
  let analysis = analyze_text(text);
  let schema = schema_file(&analysis);
  assert_eq!(
    found(&analysis),
    [(
      UNKNOWN_ITEM,
      Location::new(schema.get(), SimpleSpan::new(16, 19))
    )]
  );
  assert!(!analysis.is_ok(), "a reported default is an error");
}

/// The two parser layers lower a typed form and a default alike: the same codes at the same places.
#[cfg(all(feature = "rowan_0_17", feature = "std"))]
#[test]
fn both_layers_agree() {
  use smear::{analysis::graphqlx::analyze_with, parser::graphqlx::Lossless};

  for text in [
    "input I {\n  a: u8 = u8(1)\n  b: u8 = u8(2)\n}\n",
    "input I { data: bytes = [u8(1)] }\n",
    "input P { x: u8 }\ninput I { p: P = P { x: 1 } }\n",
    "input I { u: u8 = u8(1) }\n",
    "input L { xs: [u8] = [1, u8(2), 3] }\n",
    "type T { f: Int = u8(1) }\n",
    "type T { f: Int = u8(1) g: Int = u8(2) }\n",
    "scalar S = 0\n",
    "enum E { A B } = A\n",
    "interface I { a: Int } = A\ntype A implements I { a: Int }\n",
    "union U = A | B = A\ntype A { a: Int }\ntype B { b: Int }\n",
    "extend type Missing { f: Int = u8(1) }\n",
    "extend interface Missing { f: Int = u8(1) }\n",
    "extend input Missing { a: u8 = u8(1) }\n",
    "type Q { a: Int }\nschema { query: Q }\nschema @d(x: u8(1)) { query: Q }\n",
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
