use std::vec::Vec;

use tokora::SimpleSpan;

use crate::{
  LitInlineStr,
  graphql::syntactic::{SyntacticLexer, SyntacticToken},
  steps::Steps,
};

fn lex_all(src: &[u8]) -> Vec<SyntacticToken<&[u8]>> {
  let mut lexer = Steps::<SyntacticLexer<'_, [u8]>>::new(src);
  let mut out = Vec::new();
  while let Some(tok) = lexer.lex() {
    out.push(tok.unwrap());
  }
  out
}

#[test]
fn plain_inline_string() {
  let toks = lex_all(b"\"hello\"");
  assert_eq!(toks.len(), 1);
  assert!(matches!(
    &toks[0],
    SyntacticToken::LitInlineStr(LitInlineStr::Plain(s)) if s.as_bytes() == b"\"hello\""
  ));
}

#[test]
fn empty_inline_string() {
  let toks = lex_all(b"\"\"");
  assert_eq!(toks.len(), 1);
  assert!(matches!(
    &toks[0],
    SyntacticToken::LitInlineStr(LitInlineStr::Plain(s)) if s.as_bytes() == b"\"\""
  ));
}

#[test]
fn escaped_inline_string() {
  let toks = lex_all(b"\"hello\\nworld\"");
  assert_eq!(toks.len(), 1);
  assert!(matches!(
    &toks[0],
    SyntacticToken::LitInlineStr(LitInlineStr::Complex(_))
  ));
}

#[test]
fn inline_string_in_query() {
  let toks = lex_all(b"{ search(q: \"foo\") { id } }");
  let strings: Vec<_> = toks
    .iter()
    .filter(|t| matches!(t, SyntacticToken::LitInlineStr(_)))
    .collect();
  assert_eq!(strings.len(), 1);
  assert!(matches!(
    strings[0],
    SyntacticToken::LitInlineStr(LitInlineStr::Plain(s)) if s.as_bytes() == b"\"foo\""
  ));
}

#[test]
fn lone_quote_at_eof_is_error() {
  let mut lexer = Steps::<SyntacticLexer<'_, [u8]>>::new(b"\"");
  let tok = lexer.lex().unwrap();
  assert!(tok.is_err());
  assert_eq!(lexer.span(), SimpleSpan::new(0, 1));
}

#[test]
fn a_refused_literal_is_an_item_of_its_own() {
  let src = b"hello \"unterminated";
  let mut lexer = Steps::<SyntacticLexer<'_, [u8]>>::new(src);

  let first = lexer.lex().unwrap();
  assert!(first.is_ok());
  assert_eq!(lexer.span(), SimpleSpan::new(0, 5));

  // The opening `"` is at byte 6, and the refusal goes on to the end of the input.
  let second = lexer.lex().unwrap();
  assert!(second.is_err());
  assert_eq!(lexer.span(), SimpleSpan::new(6, src.len()));
  assert_eq!(lexer.slice(), &src[6..]);
}
