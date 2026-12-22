//! A union's own default, a value of a union, and a union member that is a list or written with
//! `!`, before the analyzer gives each its meaning: each is an item of a kind it does not know,
//! said once for a file and at the form. Lowering says it of a default and of such a member, of
//! which it lowers nothing, and coercion of a value, which is one unresolved row.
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

/// The default a union writes at its end is one `unknown-item` at the default, from its `=` to its
/// value's end, and nothing else; and with a member before it that has no meaning either, the first
/// of the two alone is said.
#[test]
fn a_unions_default_is_an_unknown_item_and_nothing_more() {
  const TYPES: &str = "type A { a: Int }\ntype B { b: Int }\n";
  for (union, at) in [
    ("union U = A | B = A\n", (16, 19)),
    ("union U = [A] | B = B\n", (10, 13)),
  ] {
    let text = format!("{union}{TYPES}");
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

/// A form with no meaning yet that lowering never reaches is reported all the same, once, where it
/// is written: inside an extension whose type is not found, beside the extension's own refusal. The
/// collect walk reports it, from what the width pass found as it read the item.
#[test]
fn a_form_lowering_never_reaches_is_still_reported() {
  let text = "extend union Missing = [A]\n";
  let analysis = analyze_text(text);
  let schema = schema_file(&analysis);
  let unknown: Vec<Location> = found(&analysis)
    .into_iter()
    .filter(|(code, _)| *code == UNKNOWN_ITEM)
    .map(|(_, location)| location)
    .collect();
  assert_eq!(
    unknown,
    [Location::new(schema.get(), SimpleSpan::new(23, 26))],
    "{text}"
  );
  assert!(!analysis.is_ok(), "{text}");
}

/// A union's value has no meaning yet whatever is written for one, `null` among them: one
/// `unknown-item` at the value, once a file.
#[test]
fn a_unions_value_is_an_unknown_item() {
  for value in ["A", "null", "A { a: 1 }", "A({ a: 1 })"] {
    let text = format!("type A {{ a: Int }}\nunion U = A\ntype T {{ u: U = {value}  v: U = 1 }}\n");
    let analysis = analyze_text(&text);
    let schema = schema_file(&analysis);
    let place = after(schema, &text, "u: U = ", value);
    assert_eq!(found(&analysis), [(UNKNOWN_ITEM, place)], "{text}");
  }
}

/// The two parser layers lower a typed form, a default, and a list or non-null union member alike:
/// the same codes at the same places.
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
    "union U = [A] | B\ntype A { a: Int }\ntype B { b: Int }\n",
    "union U = A! | B\ntype A { a: Int }\ntype B { b: Int }\n",
    "union U = [A] | B!\ntype A { a: Int }\ntype B { b: Int }\n",
    "extend type Missing { f: Int = u8(1) }\n",
    "extend interface Missing { f: Int = u8(1) }\n",
    "extend union Missing = [A]\n",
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
