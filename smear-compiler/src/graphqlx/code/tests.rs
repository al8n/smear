//! How many codes the crate's README says there are.

use std::format;

use super::{DiagnosticKind, schema};

/// The sentence of the README that counts the codes says how many the two lists hold.
#[test]
fn the_readme_counts_the_codes() {
  let readme = include_str!("../../../README.md");
  for sentence in [
    format!(
      "lists the {} codes of the analyzer's own family",
      DiagnosticKind::ALL.len()
    ),
    format!(
      "`graphqlx::schema::ALL` the {} of GraphQL's",
      schema::ALL.len()
    ),
  ] {
    assert!(readme.contains(&sentence), "the README says: {sentence}");
  }
}
