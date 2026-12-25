//! Where a refusal lies, frozen: its span and its text, and that no limit was met by it.
//!
//! The renders are those of a Logos lexer over the whole `SyntacticToken` grammar.

use std::string::String;

use crate::{graphql::syntactic::SyntacticLexer, steps::Steps};

/// Every item: is it a refusal, its span, its text, and behind a refusal whether the state is within
/// its limits. Panics if nothing is refused.
fn render_error_path<'a>(mut lex: Steps<'a, SyntacticLexer<'a, str>>, src: &str) -> String {
  use std::fmt::Write as _;
  let mut out = String::new();
  let mut saw_error = false;
  let mut idx = 0usize;
  while let Some(item) = lex.lex() {
    let is_err = item.is_err();
    saw_error |= is_err;
    let _ = writeln!(
      out,
      "#{idx} is_err={is_err} span={:?} slice={:?}",
      lex.span(),
      lex.slice()
    );
    if is_err {
      let _ = writeln!(out, "#{idx} check={:?}", lex.state().check());
    }
    idx += 1;
  }
  assert!(saw_error, "expected at least one error for {src:?}");
  out
}

#[test]
fn a_refusal_covers_what_it_refuses() {
  // One input for each way of a refusal: a string literal that is not closed or holds a bad escape,
  // a block string that is not closed, a number the quick scan does not take, a character that
  // begins no token, and `..`.
  const CASES: &[(&str, &str)] = &[
    (
      r#""unterminated"#,
      "#0 is_err=true span=SimpleSpan { start: 0, end: 13 } slice=\"\\\"unterminated\"\n#0 check=Ok(())\n",
    ),
    (
      r#""a\qb""#,
      "#0 is_err=true span=SimpleSpan { start: 0, end: 6 } slice=\"\\\"a\\\\qb\\\"\"\n#0 check=Ok(())\n",
    ),
    (
      r#""""oops"#,
      "#0 is_err=true span=SimpleSpan { start: 0, end: 7 } slice=\"\\\"\\\"\\\"oops\"\n#0 check=Ok(())\n",
    ),
    (
      "007",
      "#0 is_err=true span=SimpleSpan { start: 0, end: 3 } slice=\"007\"\n#0 check=Ok(())\n",
    ),
    (
      "1e",
      "#0 is_err=true span=SimpleSpan { start: 0, end: 2 } slice=\"1e\"\n#0 check=Ok(())\n",
    ),
    (
      "?",
      "#0 is_err=true span=SimpleSpan { start: 0, end: 1 } slice=\"?\"\n#0 check=Ok(())\n",
    ),
    (
      "..x",
      "#0 is_err=true span=SimpleSpan { start: 0, end: 2 } slice=\"..\"\n#0 check=Ok(())\n\
       #1 is_err=false span=SimpleSpan { start: 2, end: 3 } slice=\"x\"\n",
    ),
  ];

  for (src, expected) in CASES {
    let lexer = Steps::<SyntacticLexer<'_>>::new(src);
    assert_eq!(
      &render_error_path(lexer, src),
      expected,
      "mismatch for {src:?}"
    );
  }
}
