//! The items of a few texts, frozen: each token or refusal with its span and its text, and the span
//! at the end, which is empty and behind whatever ends the source.
//!
//! The renders are those of a Logos lexer over the whole `SyntacticToken<S>` grammar, over a text and
//! over its bytes.

use std::{format, string::String};

use crate::{
  graphqlx::syntactic::{SyntacticLexer, SyntacticState},
  limits::SyntacticLimits,
  steps::Steps,
};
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
/// punctuation (including the GraphQLx-only `::`/`=>`/`<>`), delegated
/// numbers/strings/block strings, comments, a leading BOM, trailing trivia,
/// whitespace-only, empty, and each malformed shape — paired with their
/// frozen `<str>`- and `<[u8]>`-sourced renders.
const INPUTS: &[(&str, &str, &str)] = &[
  (
    "a::b<K => V>(x: 1, y: \"s\") { z }",
    r#"#0 lex=Some(Ok(Identifier("a"))) span=SimpleSpan { start: 0, end: 1 } slice="a"
#1 lex=Some(Ok(PathSeparator)) span=SimpleSpan { start: 1, end: 3 } slice="::"
#2 lex=Some(Ok(Identifier("b"))) span=SimpleSpan { start: 3, end: 4 } slice="b"
#3 lex=Some(Ok(LAngle)) span=SimpleSpan { start: 4, end: 5 } slice="<"
#4 lex=Some(Ok(Identifier("K"))) span=SimpleSpan { start: 5, end: 6 } slice="K"
#5 lex=Some(Ok(FatArrow)) span=SimpleSpan { start: 7, end: 9 } slice="=>"
#6 lex=Some(Ok(Identifier("V"))) span=SimpleSpan { start: 10, end: 11 } slice="V"
#7 lex=Some(Ok(RAngle)) span=SimpleSpan { start: 11, end: 12 } slice=">"
#8 lex=Some(Ok(LParen)) span=SimpleSpan { start: 12, end: 13 } slice="("
#9 lex=Some(Ok(Identifier("x"))) span=SimpleSpan { start: 13, end: 14 } slice="x"
#10 lex=Some(Ok(Colon)) span=SimpleSpan { start: 14, end: 15 } slice=":"
#11 lex=Some(Ok(LitInt(Decimal("1")))) span=SimpleSpan { start: 16, end: 17 } slice="1"
#12 lex=Some(Ok(Identifier("y"))) span=SimpleSpan { start: 19, end: 20 } slice="y"
#13 lex=Some(Ok(Colon)) span=SimpleSpan { start: 20, end: 21 } slice=":"
#14 lex=Some(Ok(LitInlineStr(Plain(LitPlainStr { source: "\"s\"" })))) span=SimpleSpan { start: 22, end: 25 } slice="\"s\""
#15 lex=Some(Ok(RParen)) span=SimpleSpan { start: 25, end: 26 } slice=")"
#16 lex=Some(Ok(LBrace)) span=SimpleSpan { start: 27, end: 28 } slice="{"
#17 lex=Some(Ok(Identifier("z"))) span=SimpleSpan { start: 29, end: 30 } slice="z"
#18 lex=Some(Ok(RBrace)) span=SimpleSpan { start: 31, end: 32 } slice="}"
#19 lex=None span=SimpleSpan { start: 32, end: 32 } slice=""
"#,
    r#"#0 lex=Some(Ok(Identifier([97]))) span=SimpleSpan { start: 0, end: 1 } slice=[97]
#1 lex=Some(Ok(PathSeparator)) span=SimpleSpan { start: 1, end: 3 } slice=[58, 58]
#2 lex=Some(Ok(Identifier([98]))) span=SimpleSpan { start: 3, end: 4 } slice=[98]
#3 lex=Some(Ok(LAngle)) span=SimpleSpan { start: 4, end: 5 } slice=[60]
#4 lex=Some(Ok(Identifier([75]))) span=SimpleSpan { start: 5, end: 6 } slice=[75]
#5 lex=Some(Ok(FatArrow)) span=SimpleSpan { start: 7, end: 9 } slice=[61, 62]
#6 lex=Some(Ok(Identifier([86]))) span=SimpleSpan { start: 10, end: 11 } slice=[86]
#7 lex=Some(Ok(RAngle)) span=SimpleSpan { start: 11, end: 12 } slice=[62]
#8 lex=Some(Ok(LParen)) span=SimpleSpan { start: 12, end: 13 } slice=[40]
#9 lex=Some(Ok(Identifier([120]))) span=SimpleSpan { start: 13, end: 14 } slice=[120]
#10 lex=Some(Ok(Colon)) span=SimpleSpan { start: 14, end: 15 } slice=[58]
#11 lex=Some(Ok(LitInt(Decimal([49])))) span=SimpleSpan { start: 16, end: 17 } slice=[49]
#12 lex=Some(Ok(Identifier([121]))) span=SimpleSpan { start: 19, end: 20 } slice=[121]
#13 lex=Some(Ok(Colon)) span=SimpleSpan { start: 20, end: 21 } slice=[58]
#14 lex=Some(Ok(LitInlineStr(Plain(LitPlainStr { source: [34, 115, 34] })))) span=SimpleSpan { start: 22, end: 25 } slice=[34, 115, 34]
#15 lex=Some(Ok(RParen)) span=SimpleSpan { start: 25, end: 26 } slice=[41]
#16 lex=Some(Ok(LBrace)) span=SimpleSpan { start: 27, end: 28 } slice=[123]
#17 lex=Some(Ok(Identifier([122]))) span=SimpleSpan { start: 29, end: 30 } slice=[122]
#18 lex=Some(Ok(RBrace)) span=SimpleSpan { start: 31, end: 32 } slice=[125]
#19 lex=None span=SimpleSpan { start: 32, end: 32 } slice=[]
"#,
  ),
  (
    "\"\"\"doc\"\"\" type T { f(a: Int = -1): [U!]! }",
    r#"#0 lex=Some(Ok(LitBlockStr(Plain(LitPlainStr { source: "\"\"\"doc\"\"\"" })))) span=SimpleSpan { start: 0, end: 9 } slice="\"\"\"doc\"\"\""
#1 lex=Some(Ok(Identifier("type"))) span=SimpleSpan { start: 10, end: 14 } slice="type"
#2 lex=Some(Ok(Identifier("T"))) span=SimpleSpan { start: 15, end: 16 } slice="T"
#3 lex=Some(Ok(LBrace)) span=SimpleSpan { start: 17, end: 18 } slice="{"
#4 lex=Some(Ok(Identifier("f"))) span=SimpleSpan { start: 19, end: 20 } slice="f"
#5 lex=Some(Ok(LParen)) span=SimpleSpan { start: 20, end: 21 } slice="("
#6 lex=Some(Ok(Identifier("a"))) span=SimpleSpan { start: 21, end: 22 } slice="a"
#7 lex=Some(Ok(Colon)) span=SimpleSpan { start: 22, end: 23 } slice=":"
#8 lex=Some(Ok(Identifier("Int"))) span=SimpleSpan { start: 24, end: 27 } slice="Int"
#9 lex=Some(Ok(Equal)) span=SimpleSpan { start: 28, end: 29 } slice="="
#10 lex=Some(Ok(LitInt(Decimal("-1")))) span=SimpleSpan { start: 30, end: 32 } slice="-1"
#11 lex=Some(Ok(RParen)) span=SimpleSpan { start: 32, end: 33 } slice=")"
#12 lex=Some(Ok(Colon)) span=SimpleSpan { start: 33, end: 34 } slice=":"
#13 lex=Some(Ok(LBracket)) span=SimpleSpan { start: 35, end: 36 } slice="["
#14 lex=Some(Ok(Identifier("U"))) span=SimpleSpan { start: 36, end: 37 } slice="U"
#15 lex=Some(Ok(Bang)) span=SimpleSpan { start: 37, end: 38 } slice="!"
#16 lex=Some(Ok(RBracket)) span=SimpleSpan { start: 38, end: 39 } slice="]"
#17 lex=Some(Ok(Bang)) span=SimpleSpan { start: 39, end: 40 } slice="!"
#18 lex=Some(Ok(RBrace)) span=SimpleSpan { start: 41, end: 42 } slice="}"
#19 lex=None span=SimpleSpan { start: 42, end: 42 } slice=""
"#,
    r#"#0 lex=Some(Ok(LitBlockStr(Plain(LitPlainStr { source: [34, 34, 34, 100, 111, 99, 34, 34, 34] })))) span=SimpleSpan { start: 0, end: 9 } slice=[34, 34, 34, 100, 111, 99, 34, 34, 34]
#1 lex=Some(Ok(Identifier([116, 121, 112, 101]))) span=SimpleSpan { start: 10, end: 14 } slice=[116, 121, 112, 101]
#2 lex=Some(Ok(Identifier([84]))) span=SimpleSpan { start: 15, end: 16 } slice=[84]
#3 lex=Some(Ok(LBrace)) span=SimpleSpan { start: 17, end: 18 } slice=[123]
#4 lex=Some(Ok(Identifier([102]))) span=SimpleSpan { start: 19, end: 20 } slice=[102]
#5 lex=Some(Ok(LParen)) span=SimpleSpan { start: 20, end: 21 } slice=[40]
#6 lex=Some(Ok(Identifier([97]))) span=SimpleSpan { start: 21, end: 22 } slice=[97]
#7 lex=Some(Ok(Colon)) span=SimpleSpan { start: 22, end: 23 } slice=[58]
#8 lex=Some(Ok(Identifier([73, 110, 116]))) span=SimpleSpan { start: 24, end: 27 } slice=[73, 110, 116]
#9 lex=Some(Ok(Equal)) span=SimpleSpan { start: 28, end: 29 } slice=[61]
#10 lex=Some(Ok(LitInt(Decimal([45, 49])))) span=SimpleSpan { start: 30, end: 32 } slice=[45, 49]
#11 lex=Some(Ok(RParen)) span=SimpleSpan { start: 32, end: 33 } slice=[41]
#12 lex=Some(Ok(Colon)) span=SimpleSpan { start: 33, end: 34 } slice=[58]
#13 lex=Some(Ok(LBracket)) span=SimpleSpan { start: 35, end: 36 } slice=[91]
#14 lex=Some(Ok(Identifier([85]))) span=SimpleSpan { start: 36, end: 37 } slice=[85]
#15 lex=Some(Ok(Bang)) span=SimpleSpan { start: 37, end: 38 } slice=[33]
#16 lex=Some(Ok(RBracket)) span=SimpleSpan { start: 38, end: 39 } slice=[93]
#17 lex=Some(Ok(Bang)) span=SimpleSpan { start: 39, end: 40 } slice=[33]
#18 lex=Some(Ok(RBrace)) span=SimpleSpan { start: 41, end: 42 } slice=[125]
#19 lex=None span=SimpleSpan { start: 42, end: 42 } slice=[]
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
    "0xZZ",
    r#"#0 lex=Some(Err(LexerErrors([LexerError { span: SimpleSpan { start: 0, end: 4 }, data: Hex(UnexpectedSuffix(Range(SimpleSpan { start: 2, end: 4 }))) }]))) span=SimpleSpan { start: 0, end: 4 } slice="0xZZ"
#1 lex=None span=SimpleSpan { start: 4, end: 4 } slice=""
"#,
    r#"#0 lex=Some(Err(LexerErrors([LexerError { span: SimpleSpan { start: 0, end: 4 }, data: Hex(UnexpectedSuffix(Range(SimpleSpan { start: 2, end: 4 }))) }]))) span=SimpleSpan { start: 0, end: 4 } slice=[48, 120, 90, 90]
#1 lex=None span=SimpleSpan { start: 4, end: 4 } slice=[]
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
  let state = SyntacticState::new(SyntacticLimits::with_max_nesting_depth(3));
  assert_eq!(
    render_full!(Steps::<SyntacticLexer<'_>>::with_state(src, state)),
    expected
  );

  let mut lexer = Steps::<SyntacticLexer<'_>>::with_state(src, state);
  while lexer.lex().is_some() {}
  assert_eq!(lexer.halt(), Some(&Halt::lexer(3)));
}
