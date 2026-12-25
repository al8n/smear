//! The items of a few texts, frozen: each token or refusal with its span and its text, and the span
//! at the end, which is empty and behind whatever ends the source.
//!
//! The renders are those of a Logos lexer over the whole `SyntacticToken<S>` grammar, over a text and
//! over its bytes.

use std::{format, string::String};

use crate::{graphql::syntactic::SyntacticLexer, limits::SyntacticLimits, steps::Steps};
use tokora::Halt;

/// Every item, its span and its text, and what stands there when no item comes any more.
macro_rules! render_full {
  ($lexer:expr) => {{
    let mut lex = $lexer;
    let mut out = String::new();
    let mut idx = 0usize;
    loop {
      let item = lex.lex();
      out.push_str(&format!(
        "#{idx} lex={:?} span={:?} slice={:?}\n",
        item,
        lex.span(),
        lex.slice()
      ));
      if item.is_none() {
        break;
      }
      idx += 1;
    }
    out
  }};
}

/// Inputs spanning every dispatch path — fast-path identifiers and
/// punctuation, delegated numbers/strings/block strings, comments, a leading
/// BOM, trailing trivia, whitespace-only, empty, and each malformed shape —
/// paired with their frozen `<str>`- and `<[u8]>`-sourced renders.
const INPUTS: &[(&str, &str, &str)] = &[
  (
    "{ user(id: 4) { name, ...Frag @skip(if: true) } }",
    r#"#0 lex=Some(Ok(LBrace)) span=SimpleSpan { start: 0, end: 1 } slice="{"
#1 lex=Some(Ok(Identifier("user"))) span=SimpleSpan { start: 2, end: 6 } slice="user"
#2 lex=Some(Ok(LParen)) span=SimpleSpan { start: 6, end: 7 } slice="("
#3 lex=Some(Ok(Identifier("id"))) span=SimpleSpan { start: 7, end: 9 } slice="id"
#4 lex=Some(Ok(Colon)) span=SimpleSpan { start: 9, end: 10 } slice=":"
#5 lex=Some(Ok(LitInt("4"))) span=SimpleSpan { start: 11, end: 12 } slice="4"
#6 lex=Some(Ok(RParen)) span=SimpleSpan { start: 12, end: 13 } slice=")"
#7 lex=Some(Ok(LBrace)) span=SimpleSpan { start: 14, end: 15 } slice="{"
#8 lex=Some(Ok(Identifier("name"))) span=SimpleSpan { start: 16, end: 20 } slice="name"
#9 lex=Some(Ok(Spread)) span=SimpleSpan { start: 22, end: 25 } slice="..."
#10 lex=Some(Ok(Identifier("Frag"))) span=SimpleSpan { start: 25, end: 29 } slice="Frag"
#11 lex=Some(Ok(At)) span=SimpleSpan { start: 30, end: 31 } slice="@"
#12 lex=Some(Ok(Identifier("skip"))) span=SimpleSpan { start: 31, end: 35 } slice="skip"
#13 lex=Some(Ok(LParen)) span=SimpleSpan { start: 35, end: 36 } slice="("
#14 lex=Some(Ok(Identifier("if"))) span=SimpleSpan { start: 36, end: 38 } slice="if"
#15 lex=Some(Ok(Colon)) span=SimpleSpan { start: 38, end: 39 } slice=":"
#16 lex=Some(Ok(Identifier("true"))) span=SimpleSpan { start: 40, end: 44 } slice="true"
#17 lex=Some(Ok(RParen)) span=SimpleSpan { start: 44, end: 45 } slice=")"
#18 lex=Some(Ok(RBrace)) span=SimpleSpan { start: 46, end: 47 } slice="}"
#19 lex=Some(Ok(RBrace)) span=SimpleSpan { start: 48, end: 49 } slice="}"
#20 lex=None span=SimpleSpan { start: 49, end: 49 } slice=""
"#,
    r#"#0 lex=Some(Ok(LBrace)) span=SimpleSpan { start: 0, end: 1 } slice=[123]
#1 lex=Some(Ok(Identifier([117, 115, 101, 114]))) span=SimpleSpan { start: 2, end: 6 } slice=[117, 115, 101, 114]
#2 lex=Some(Ok(LParen)) span=SimpleSpan { start: 6, end: 7 } slice=[40]
#3 lex=Some(Ok(Identifier([105, 100]))) span=SimpleSpan { start: 7, end: 9 } slice=[105, 100]
#4 lex=Some(Ok(Colon)) span=SimpleSpan { start: 9, end: 10 } slice=[58]
#5 lex=Some(Ok(LitInt([52]))) span=SimpleSpan { start: 11, end: 12 } slice=[52]
#6 lex=Some(Ok(RParen)) span=SimpleSpan { start: 12, end: 13 } slice=[41]
#7 lex=Some(Ok(LBrace)) span=SimpleSpan { start: 14, end: 15 } slice=[123]
#8 lex=Some(Ok(Identifier([110, 97, 109, 101]))) span=SimpleSpan { start: 16, end: 20 } slice=[110, 97, 109, 101]
#9 lex=Some(Ok(Spread)) span=SimpleSpan { start: 22, end: 25 } slice=[46, 46, 46]
#10 lex=Some(Ok(Identifier([70, 114, 97, 103]))) span=SimpleSpan { start: 25, end: 29 } slice=[70, 114, 97, 103]
#11 lex=Some(Ok(At)) span=SimpleSpan { start: 30, end: 31 } slice=[64]
#12 lex=Some(Ok(Identifier([115, 107, 105, 112]))) span=SimpleSpan { start: 31, end: 35 } slice=[115, 107, 105, 112]
#13 lex=Some(Ok(LParen)) span=SimpleSpan { start: 35, end: 36 } slice=[40]
#14 lex=Some(Ok(Identifier([105, 102]))) span=SimpleSpan { start: 36, end: 38 } slice=[105, 102]
#15 lex=Some(Ok(Colon)) span=SimpleSpan { start: 38, end: 39 } slice=[58]
#16 lex=Some(Ok(Identifier([116, 114, 117, 101]))) span=SimpleSpan { start: 40, end: 44 } slice=[116, 114, 117, 101]
#17 lex=Some(Ok(RParen)) span=SimpleSpan { start: 44, end: 45 } slice=[41]
#18 lex=Some(Ok(RBrace)) span=SimpleSpan { start: 46, end: 47 } slice=[125]
#19 lex=Some(Ok(RBrace)) span=SimpleSpan { start: 48, end: 49 } slice=[125]
#20 lex=None span=SimpleSpan { start: 49, end: 49 } slice=[]
"#,
  ),
  (
    "\"\"\"desc\"\"\" type Query { id: ID! name: String }",
    r#"#0 lex=Some(Ok(LitBlockStr(Plain(LitPlainStr { source: "\"\"\"desc\"\"\"" })))) span=SimpleSpan { start: 0, end: 10 } slice="\"\"\"desc\"\"\""
#1 lex=Some(Ok(Identifier("type"))) span=SimpleSpan { start: 11, end: 15 } slice="type"
#2 lex=Some(Ok(Identifier("Query"))) span=SimpleSpan { start: 16, end: 21 } slice="Query"
#3 lex=Some(Ok(LBrace)) span=SimpleSpan { start: 22, end: 23 } slice="{"
#4 lex=Some(Ok(Identifier("id"))) span=SimpleSpan { start: 24, end: 26 } slice="id"
#5 lex=Some(Ok(Colon)) span=SimpleSpan { start: 26, end: 27 } slice=":"
#6 lex=Some(Ok(Identifier("ID"))) span=SimpleSpan { start: 28, end: 30 } slice="ID"
#7 lex=Some(Ok(Bang)) span=SimpleSpan { start: 30, end: 31 } slice="!"
#8 lex=Some(Ok(Identifier("name"))) span=SimpleSpan { start: 32, end: 36 } slice="name"
#9 lex=Some(Ok(Colon)) span=SimpleSpan { start: 36, end: 37 } slice=":"
#10 lex=Some(Ok(Identifier("String"))) span=SimpleSpan { start: 38, end: 44 } slice="String"
#11 lex=Some(Ok(RBrace)) span=SimpleSpan { start: 45, end: 46 } slice="}"
#12 lex=None span=SimpleSpan { start: 46, end: 46 } slice=""
"#,
    r#"#0 lex=Some(Ok(LitBlockStr(Plain(LitPlainStr { source: [34, 34, 34, 100, 101, 115, 99, 34, 34, 34] })))) span=SimpleSpan { start: 0, end: 10 } slice=[34, 34, 34, 100, 101, 115, 99, 34, 34, 34]
#1 lex=Some(Ok(Identifier([116, 121, 112, 101]))) span=SimpleSpan { start: 11, end: 15 } slice=[116, 121, 112, 101]
#2 lex=Some(Ok(Identifier([81, 117, 101, 114, 121]))) span=SimpleSpan { start: 16, end: 21 } slice=[81, 117, 101, 114, 121]
#3 lex=Some(Ok(LBrace)) span=SimpleSpan { start: 22, end: 23 } slice=[123]
#4 lex=Some(Ok(Identifier([105, 100]))) span=SimpleSpan { start: 24, end: 26 } slice=[105, 100]
#5 lex=Some(Ok(Colon)) span=SimpleSpan { start: 26, end: 27 } slice=[58]
#6 lex=Some(Ok(Identifier([73, 68]))) span=SimpleSpan { start: 28, end: 30 } slice=[73, 68]
#7 lex=Some(Ok(Bang)) span=SimpleSpan { start: 30, end: 31 } slice=[33]
#8 lex=Some(Ok(Identifier([110, 97, 109, 101]))) span=SimpleSpan { start: 32, end: 36 } slice=[110, 97, 109, 101]
#9 lex=Some(Ok(Colon)) span=SimpleSpan { start: 36, end: 37 } slice=[58]
#10 lex=Some(Ok(Identifier([83, 116, 114, 105, 110, 103]))) span=SimpleSpan { start: 38, end: 44 } slice=[83, 116, 114, 105, 110, 103]
#11 lex=Some(Ok(RBrace)) span=SimpleSpan { start: 45, end: 46 } slice=[125]
#12 lex=None span=SimpleSpan { start: 46, end: 46 } slice=[]
"#,
  ),
  (
    "foo , \t\r\n  ",
    r#"#0 lex=Some(Ok(Identifier("foo"))) span=SimpleSpan { start: 0, end: 3 } slice="foo"
#1 lex=None span=SimpleSpan { start: 11, end: 11 } slice=""
"#,
    r#"#0 lex=Some(Ok(Identifier([102, 111, 111]))) span=SimpleSpan { start: 0, end: 3 } slice=[102, 111, 111]
#1 lex=None span=SimpleSpan { start: 11, end: 11 } slice=[]
"#,
  ),
  (
    "foo # trailing comment",
    r#"#0 lex=Some(Ok(Identifier("foo"))) span=SimpleSpan { start: 0, end: 3 } slice="foo"
#1 lex=None span=SimpleSpan { start: 22, end: 22 } slice=""
"#,
    r#"#0 lex=Some(Ok(Identifier([102, 111, 111]))) span=SimpleSpan { start: 0, end: 3 } slice=[102, 111, 111]
#1 lex=None span=SimpleSpan { start: 22, end: 22 } slice=[]
"#,
  ),
  (
    "\u{feff}foo",
    r#"#0 lex=Some(Ok(Identifier("foo"))) span=SimpleSpan { start: 3, end: 6 } slice="foo"
#1 lex=None span=SimpleSpan { start: 6, end: 6 } slice=""
"#,
    r#"#0 lex=Some(Ok(Identifier([102, 111, 111]))) span=SimpleSpan { start: 3, end: 6 } slice=[102, 111, 111]
#1 lex=None span=SimpleSpan { start: 6, end: 6 } slice=[]
"#,
  ),
  (
    "  \t\n , ",
    "#0 lex=None span=SimpleSpan { start: 7, end: 7 } slice=\"\"\n",
    "#0 lex=None span=SimpleSpan { start: 7, end: 7 } slice=[]\n",
  ),
  (
    "",
    "#0 lex=None span=SimpleSpan { start: 0, end: 0 } slice=\"\"\n",
    "#0 lex=None span=SimpleSpan { start: 0, end: 0 } slice=[]\n",
  ),
  (
    "\"unterminated",
    r#"#0 lex=Some(Err(LexerErrors([LexerError { span: SimpleSpan { start: 0, end: 13 }, data: String(StringErrors([Unterminated(UnexpectedEnd { offset: 0, name: Some("string value"), hint: Quote, expected: None, terminal: false, _lang: PhantomData<()> })])) }]))) span=SimpleSpan { start: 0, end: 13 } slice="\"unterminated"
#1 lex=None span=SimpleSpan { start: 13, end: 13 } slice=""
"#,
    r#"#0 lex=Some(Err(LexerErrors([LexerError { span: SimpleSpan { start: 0, end: 13 }, data: String(StringErrors([Unterminated(UnexpectedEnd { offset: 0, name: Some("string value"), hint: Quote, expected: None, terminal: false, _lang: PhantomData<()> })])) }]))) span=SimpleSpan { start: 0, end: 13 } slice=[34, 117, 110, 116, 101, 114, 109, 105, 110, 97, 116, 101, 100]
#1 lex=None span=SimpleSpan { start: 13, end: 13 } slice=[]
"#,
  ),
  (
    "007",
    r#"#0 lex=Some(Err(LexerErrors([LexerError { span: SimpleSpan { start: 0, end: 3 }, data: Int(LeadingZeros(Range(SimpleSpan { start: 0, end: 2 }))) }]))) span=SimpleSpan { start: 0, end: 3 } slice="007"
#1 lex=None span=SimpleSpan { start: 3, end: 3 } slice=""
"#,
    r#"#0 lex=Some(Err(LexerErrors([LexerError { span: SimpleSpan { start: 0, end: 3 }, data: Int(LeadingZeros(Range(SimpleSpan { start: 0, end: 2 }))) }]))) span=SimpleSpan { start: 0, end: 3 } slice=[48, 48, 55]
#1 lex=None span=SimpleSpan { start: 3, end: 3 } slice=[]
"#,
  ),
  (
    "1e",
    r#"#0 lex=Some(Err(LexerErrors([LexerError { span: SimpleSpan { start: 0, end: 2 }, data: Float(UnexpectedEnd(UnexpectedEnd { offset: 0, name: Some("float"), hint: Exponent(SignOrDigit), expected: None, terminal: false, _lang: PhantomData<()> })) }]))) span=SimpleSpan { start: 0, end: 2 } slice="1e"
#1 lex=None span=SimpleSpan { start: 2, end: 2 } slice=""
"#,
    r#"#0 lex=Some(Err(LexerErrors([LexerError { span: SimpleSpan { start: 0, end: 2 }, data: Float(UnexpectedEnd(UnexpectedEnd { offset: 0, name: Some("float"), hint: Exponent(SignOrDigit), expected: None, terminal: false, _lang: PhantomData<()> })) }]))) span=SimpleSpan { start: 0, end: 2 } slice=[49, 101]
#1 lex=None span=SimpleSpan { start: 2, end: 2 } slice=[]
"#,
  ),
  (
    "foo ? bar",
    r#"#0 lex=Some(Ok(Identifier("foo"))) span=SimpleSpan { start: 0, end: 3 } slice="foo"
#1 lex=Some(Err(LexerErrors([LexerError { span: SimpleSpan { start: 4, end: 5 }, data: UnknownLexeme(Char(PositionedChar { char: '?', position: 4 })) }]))) span=SimpleSpan { start: 4, end: 5 } slice="?"
#2 lex=Some(Ok(Identifier("bar"))) span=SimpleSpan { start: 6, end: 9 } slice="bar"
#3 lex=None span=SimpleSpan { start: 9, end: 9 } slice=""
"#,
    r#"#0 lex=Some(Ok(Identifier([102, 111, 111]))) span=SimpleSpan { start: 0, end: 3 } slice=[102, 111, 111]
#1 lex=Some(Err(LexerErrors([LexerError { span: SimpleSpan { start: 4, end: 5 }, data: UnknownLexeme(Char(PositionedChar { char: 63, position: 4 })) }]))) span=SimpleSpan { start: 4, end: 5 } slice=[63]
#2 lex=Some(Ok(Identifier([98, 97, 114]))) span=SimpleSpan { start: 6, end: 9 } slice=[98, 97, 114]
#3 lex=None span=SimpleSpan { start: 9, end: 9 } slice=[]
"#,
  ),
];

#[test]
fn the_items_of_a_text() {
  for (src, expected, _) in INPUTS {
    assert_eq!(
      &render_full!(Steps::<SyntacticLexer<'_>>::new(src)),
      expected,
      "mismatch for {src:?}"
    );
  }
}

#[test]
fn the_items_of_its_bytes() {
  for (src, _, expected) in INPUTS {
    assert_eq!(
      &render_full!(Steps::<SyntacticLexer<'_, [u8]>>::new(src.as_bytes())),
      expected,
      "mismatch for {src:?}"
    );
  }
}

/// The bracket past the ceiling is refused where it stands, and nothing comes behind it.
#[test]
fn a_bracket_past_the_ceiling_ends_the_items() {
  let src = "((((x))))";
  let expected = r#"#0 lex=Some(Ok(LParen)) span=SimpleSpan { start: 0, end: 1 } slice="("
#1 lex=Some(Ok(LParen)) span=SimpleSpan { start: 1, end: 2 } slice="("
#2 lex=Some(Ok(LParen)) span=SimpleSpan { start: 2, end: 3 } slice="("
#3 lex=Some(Err(LexerErrors([LexerError { span: SimpleSpan { start: 3, end: 4 }, data: State(RecursionLimitExceeded(RecursionLimiter { max: 3, current: 4 })) }]))) span=SimpleSpan { start: 3, end: 4 } slice="("
#4 lex=None span=SimpleSpan { start: 3, end: 4 } slice="("
"#;
  let state = SyntacticLimits::with_max_nesting_depth(3);
  assert_eq!(
    render_full!(Steps::<SyntacticLexer<'_>>::with_state(src, state)),
    expected
  );

  let mut lexer = Steps::<SyntacticLexer<'_>>::with_state(src, state);
  while lexer.lex().is_some() {}
  assert_eq!(lexer.halt(), Some(&Halt::lexer(3)));
}
