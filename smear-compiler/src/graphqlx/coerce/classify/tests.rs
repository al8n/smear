//! Which functions of coercion read what a node is written as.
//!
//! What a node becomes against a type is `classify`'s to decide, and the walks that act on it ask
//! nothing else of the node's syntactic kind. These tests hold the sources to that: a function that
//! names `RawKind::` outside `classify.rs` is one that reads a leaf, or one of the few that go
//! through a literal without deciding what it is.

use std::vec::Vec;

/// The sources of coercion but `classify.rs`, each with the functions that may name `RawKind::`.
const SOURCES: &[(&str, &str, &[&str])] = &[
  (
    "coerce.rs",
    include_str!("../../coerce.rs"),
    &[
      "judge_leaf",
      "reported_by_lowering",
      "unknown_root",
      "refused_tree",
      "refused_everywhere",
      "leaf",
      "decode_bytes_into_scratch",
      "byte_within",
      "kind",
      "literal_row",
      "kept_row",
      "path",
      "cooked",
      "digits",
      "literal_suffix",
      "float_read",
      "refuse",
    ],
  ),
  (
    "choice.rs",
    include_str!("../choice.rs"),
    &["fits_leaf", "scan_expr", "unmatched_help", "tie_help"],
  ),
  (
    "constant.rs",
    include_str!("../constant.rs"),
    &["constant_at", "reads_names"],
  ),
  (
    "expr.rs",
    include_str!("../expr.rs"),
    &[
      "pay_again",
      "eval_expr_loop",
      "eval_leaf_operand",
      "write_expr_rows",
      "report_expr_fail_val",
      "operator_span_and_str",
    ],
  ),
  ("defaults.rs", include_str!("../defaults.rs"), &[]),
  (
    "reading.rs",
    include_str!("../reading.rs"),
    &["path_argument", "head_of"],
  ),
  (
    "forms.rs",
    include_str!("../forms.rs"),
    &["end_written", "mark_bare", "typed_within"],
  ),
  // Where a default under a type parameter stands is told from what is written, against a type
  // that is still open: `classify` keeps such a node as written.
  (
    "generic_defaults.rs",
    include_str!("../generic_defaults.rs"),
    &[
      "stand",
      "stand_under",
      "cell",
      "union_cell",
      "plain_cell",
      "closed_head",
      "names_object",
    ],
  ),
  ("derived.rs", include_str!("../derived.rs"), &[]),
  ("number.rs", include_str!("../number.rs"), &[]),
  ("spelling.rs", include_str!("../spelling.rs"), &[]),
];

/// `line` without its comment.
fn code(line: &str) -> &str {
  line
    .split_once("//")
    .map_or(line, |(code, _): (&str, &str)| code)
}

/// The name of the function `line` declares, when it declares one.
fn declared(line: &str) -> Option<&str> {
  let (before, after) = line.split_once("fn ")?;
  let modifiers = before
    .split_whitespace()
    .all(|word: &str| word == "const" || word.starts_with("pub"));
  let name = after
    .split(|c: char| !(c.is_alphanumeric() || c == '_'))
    .next()?;
  (modifiers && !name.is_empty()).then_some(name)
}

#[test]
fn what_a_node_is_written_as_is_read_by_leaf_readers_alone() {
  for &(file, source, readers) in SOURCES {
    let mut within = "";
    let mut found: Vec<&str> = Vec::new();
    for line in source.lines().map(code) {
      if let Some(name) = declared(line) {
        within = name;
      }
      if line.contains("RawKind::") && !found.contains(&within) {
        found.push(within);
      }
    }
    for name in &found {
      assert!(
        readers.contains(name),
        "`{name}` of `{file}` reads a raw kind: `classify` decides what a node is"
      );
    }
    for name in readers {
      assert!(
        found.contains(name),
        "`{name}` of `{file}` reads no raw kind any more: take it off the list"
      );
    }
  }
}

#[test]
fn no_function_is_told_who_pays() {
  for &(file, source, _) in SOURCES {
    for line in source.lines().map(code) {
      assert!(
        !line.contains("charged: bool") && !line.contains("library: bool"),
        "`{file}`: `Coercion::metered` says who pays, and no argument: {line}"
      );
    }
  }
}
