//! Each form of the language that the analyzer once gave no meaning is an item like any other: none
//! is reported as an item of a kind the analyzer does not know, which a newer parser alone makes.
#![cfg(all(any(feature = "std", feature = "alloc"), feature = "analysis"))]

use smear::{
  analysis::graphqlx::{
    Analysis, Diagnostic, Layout, Limits, Options, Package, SourceFile, Tier, analyze,
  },
  diagnostic::Diagnose,
};

/// The code of a program with no query root, which none of these programs declares.
const NO_QUERY_ROOT: &str = "smear::schema::missing-query-root-operation-type";

/// A program for each form: a value of a union, by each way to write one and in each place one
/// stands; a union's own default; a typed value; and a definition's own default.
const FORMS: &[&str] = &[
  "type A { a: Int }\nunion U = A\ntype T { u: U = A  v: U = null }\n",
  "type A { a: Int }\nunion U = A\ntype T { u: U = A { a: 1 } }\n",
  "type A { a: Int }\nunion U = A\ntype T { u: U = A({ a: 1 }) }\n",
  "union In = Int | String\ntype T { f(a: In = 1): Int }\n",
  "union In = Int | String\ninput Box { x: In = 1 }\n",
  "union In = Int | String\ndirective @d(x: In) on OBJECT\ntype T @d(x: 1) { ok: Int }\n",
  "union In = Int | String\nconst C: In = 1\n",
  "union U = A | B = A\ntype A { a: Int }\ntype B { b: Int }\n",
  "union U = A | B = const { A {} }\ntype A { a: Int }\ntype B { b: Int }\n",
  "union U = [Int] | Int = 1\n",
  "input I {\n  a: u8 = u8(1)\n  b: u8 = u8(2)\n}\n",
  "input I { data: bytes = [u8(1)] }\n",
  "input P { x: u8 }\ninput I { p: P = P { x: 1 } }\n",
  "enum E { A B } = A\n",
  "interface I { a: Int } = A\ntype A implements I { a: Int }\n",
  "scalar S = 0\n",
];

/// The analysis of `text` as the one file `schema.graphqlx` of the `Flat` root package `app`.
fn analyze_text(text: &str) -> Analysis {
  let root: Package<&str> = Package::new("app", Layout::Flat, Tier::Std)
    .with_files([SourceFile::new("schema.graphqlx", text)]);
  analyze(&root, &[], &Limits::new(), &Options::new())
}

/// The code of each diagnostic but the missing query root.
fn codes(analysis: &Analysis) -> Vec<&'static str> {
  analysis
    .diagnostics()
    .iter()
    .map(|diagnostic: &Diagnostic| diagnostic.code().as_str())
    .filter(|&code: &&str| code != NO_QUERY_ROOT)
    .collect()
}

#[test]
fn no_form_is_unknown() {
  for text in FORMS {
    assert_eq!(codes(&analyze_text(text)), Vec::<&str>::new(), "{text:?}");
  }
}

/// The two parser layers give each form the same meaning.
#[cfg(all(feature = "rowan_0_17", feature = "std"))]
#[test]
fn both_layers_agree() {
  use smear::{analysis::graphqlx::analyze_with, parser::graphqlx::Lossless};

  for &text in FORMS {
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
    assert_eq!(lossless, syntactic, "{text:?}");
  }
}
