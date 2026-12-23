//! The names of what an input holds, read off the walk and the naming: a union and a map there are
//! refused before a text is written, and these are what the text will call them.

use std::{format, string::String, vec::Vec};

use super::{names, walk};
use crate::graphqlx::{
  Analysis, Diagnostics, Layout, Limits, Options, Package, SourceFile, Tier, analyze,
};

/// An analysis of `text`, the root package's one file, which is ok.
fn analyzed(text: &str) -> Analysis {
  let root: Package<&str> = Package::new("app", Layout::Flat, Tier::Std)
    .with_files([SourceFile::new("schema.graphqlx", text)]);
  let analysis = analyze(&root, &[], &Limits::new(), &Options::new());
  assert!(analysis.is_ok(), "{text}: {:?}", analysis.diagnostics());
  analysis
}

/// The names of the types that `text` has, in order.
fn types(text: &str) -> String {
  let analysis = analyzed(text);
  let model = analysis.model();
  let (reached, _) = walk::walk(&analysis, &super::nothing, &[], super::MAX_ROWS)
    .unwrap_or_else(|refused: Diagnostics| panic!("{text}: {refused:?}"));
  let named = names::name(model, reached, analysis.ceiling())
    .unwrap_or_else(|refused: Diagnostics| panic!("{text}: {refused:?}"));
  let names: Vec<&str> = named
    .types
    .iter()
    .map(|ty: &names::Type<'_>| &*ty.name)
    .collect();
  names.join(" ")
}

#[test]
fn a_union_of_an_input_has_its_own_name() {
  let id = "union Id = i32 | string";
  assert_eq!(
    types(&format!("{id} type Query {{ f(id: Id): Id }}")),
    "Id IdInt IdString IdInput Query"
  );
  // What no result holds has its own name.
  assert_eq!(
    types(&format!("{id} type Query {{ f(id: Id): Int }}")),
    "IdInput Query"
  );
  assert_eq!(
    types("input ByName { n: String } union Find = Int | ByName type Query { f(x: Find): Int }"),
    "ByName Find Query"
  );
}

#[test]
fn a_map_of_an_input_has_entries_of_its_own() {
  assert_eq!(
    types("type Query { f(m: HashMap<string, i32>): HashMap<string, i32> }"),
    "Query StringIntEntry StringIntEntryInput"
  );
  assert_eq!(
    types(
      "union Id = i32 | Key type Key = u64\n\
       type Query { m: HashMap<string, u16!> f(id: Id, k: HashMap<string, u16!>): Id }"
    ),
    "Id IdInt IdKey IdInput Query StringU16NonNullEntry StringU16NonNullEntryInput U64"
  );
}
