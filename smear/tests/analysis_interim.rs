//! Every Z language addition has landed as of Z5 Part 2: none of the formerly-interim union
//! defaults, typed forms against unions, or input-union values reports `unknown-item` anymore.
#![cfg(all(any(feature = "std", feature = "alloc"), feature = "analysis"))]

use smear::{
  analysis::graphqlx::{
    Analysis, Diagnostic, Layout, Limits, Options, Package, SourceFile, Tier, analyze,
  },
  diagnostic::Diagnose,
};

/// The code of a program with no query root, which none of these minimal fixtures declares.
const NO_QUERY_ROOT: &str = "smear::schema::missing-query-root-operation-type";

/// The analysis of `text` as the one file `schema.graphqlx` of the `Flat` root package `app`.
fn analyze_text(text: &str) -> Analysis {
  let root: Package<&str> = Package::new("app", Layout::Flat, Tier::Std)
    .with_files([SourceFile::new("schema.graphqlx", text)]);
  analyze(&root, &[], &Limits::new(), &Options::new())
}

/// Every diagnostic code reported besides the missing query root.
fn codes(analysis: &Analysis) -> Vec<&'static str> {
  analysis
    .diagnostics()
    .iter()
    .map(|diagnostic: &Diagnostic| diagnostic.code().as_str())
    .filter(|&code| code != NO_QUERY_ROOT)
    .collect()
}

/// All formerly-interim Z5 union fixtures now analyze cleanly with zero `unknown-item` diagnostics.
#[test]
fn zero_remaining_z_interim_unknown_items() {
  for text in [
    "type A { a: Int }\nunion U = A\ntype T { u: U = A }\n",
    "type A { a: Int }\nunion U = A\ntype T { u: U = A v: U = null }\n",
    "type A { a: Int }\nunion U = A\ntype T { u: U = A { a: 1 } }\n",
    "type A { a: Int }\nunion U = A\ntype T { u: U = A({ a: 1 }) }\n",
    "union In = Int | String\ntype T { f(a: In = 1): Int }\n",
    "union In = Int | String\ninput Box { x: In = 1 }\n",
    "union In = Int | String\ndirective @d(x: In) on OBJECT\ntype T @d(x: 1) { ok: Int }\n",
    "union In = Int | String\nconst C: In = 1\n",
    "union U = A | B = A\ntype A { a: Int }\ntype B { b: Int }\n",
    "union U = A | B = const { A {} }\ntype A { a: Int }\ntype B { b: Int }\n",
  ] {
    let analysis = analyze_text(text);
    assert_eq!(codes(&analysis), Vec::<&str>::new(), "{text:?}");
  }
}

/// Both parser layers agree on every formerly-interim union form.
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
    assert_eq!(lossless, syntactic, "{text:?}");
  }
}
