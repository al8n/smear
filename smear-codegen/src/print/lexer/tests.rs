use proc_macro2::{Delimiter, Spacing, TokenStream, TokenTree};

use super::{Flat, doc_literal, flatten, lex};

/// The flat tokens of `text` as rustc reads them, without their offsets.
fn flat(text: &str) -> Option<Vec<Flat>> {
  lex(text).map(|tokens| tokens.into_iter().map(|(flat, _)| flat).collect())
}

/// The tokens proc-macro2 lexes `text` to.
fn lexed(text: &str) -> TokenStream {
  text
    .parse()
    .unwrap_or_else(|error| panic!("`{text}`: {error}"))
}

#[test]
fn what_rustc_accepts_passes_the_gate() {
  for text in [
    "r#\"a \"quoted\" b\"#",
    "r##\"x\"#y\"##",
    "br#\"z\"#",
    "cr\"w\"",
    "b\"x\\n\" b'\\'' c\"x\" r\"C:\\\"",
    "/* a /* nested */ b */ x",
    "/** an outer block doc */ x",
    "fn f<'a>(x: &'a u8) -> char { 'outer: loop { break 'outer 'a'; } }",
    "'\\'' '\\u{7f}' b'\\x7f' '\"'",
    "#![allow(dead_code)] #[doc = \"x\"] pub struct S;",
    "1e10 1.5e-3f64 0b1010 0o17 0xff 1_000 2.0 \"s\"suffix 'r#a",
    "x.0.1",
    "#",
    "# #",
    include_str!("../../../tests/golden/empty.rs"),
  ] {
    assert!(lex(text).is_some(), "{text:?}");
  }
}

#[test]
fn each_rule_refuses_its_text() {
  // Each of `rustc_parse`'s lexer's refusals the gate mirrors, by the error rustc reports.
  let refused = [
    ("unterminated double quote string", "\"abc"),
    ("unterminated character literal", "'\\nx"),
    ("unterminated byte constant", "b'\\nx"),
    ("unterminated double quote byte string", "b\"abc"),
    ("unterminated C string", "c\"abc"),
    ("unterminated block comment", "/* open"),
    ("unterminated block doc comment", "/** open"),
    ("invalid raw string", "r#\"abc\""),
    ("invalid raw string, fewer closing hashes", "r##\"x\"#"),
    ("invalid raw byte string", "br#\"abc\""),
    ("invalid raw C string", "cr#\"abc\""),
    ("no valid digits", "0x"),
    ("no valid digits, binary", "0b"),
    ("invalid digit, binary", "0b102"),
    ("invalid digit, octal", "0o78"),
    ("empty exponent", "1e"),
    ("empty exponent, signed", "1e+"),
    ("empty exponent, float", "2.5E-"),
    ("binary float", "0b1.0"),
    ("hexadecimal float", "0x1.5"),
    ("raw tab in a character", "'\t'"),
    ("raw line feed in a character", "'\n'"),
    ("raw tab in a byte", "b'\t'"),
    ("raw line feed in a byte", "b'\n'"),
    ("unescaped quote", "'''"),
    ("more than one character", "'ab'"),
    ("unknown escape", "\"\\q\""),
    ("out of range escape", "\"\\u{110000}\""),
    ("non-ASCII in a byte string", "b\"é\""),
    ("nul in a C string", "c\"\\0\""),
    ("underscore suffix", "\"x\"_"),
    ("underscore suffix on a character", "'a'_"),
    ("unknown prefix", "foo\"bar\""),
    ("unknown prefix before a character", "foo'x'"),
    ("forced keyword prefix", "k#fn"),
    ("unknown prefix before a hash", "name#arg"),
    ("unknown prefix in a lifetime", "'a#b"),
    ("guarded string", "#\"x\"#"),
    ("reserved multihash", "##"),
    ("reserved multihash, longer", "###"),
    ("guarded string, two hashes", "##\"x\"##"),
    ("identifiers cannot contain emoji", "a\u{1F642}"),
    ("unknown token start", "\u{20AC}"),
    ("unknown token start, backslash", "\\"),
    ("unknown token start, no-break space", "a\u{A0}b"),
    ("cannot be a raw identifier, self", "r#self"),
    ("cannot be a raw identifier, Self", "r#Self"),
    ("cannot be a raw identifier, super", "r#super"),
    ("cannot be a raw identifier, crate", "r#crate"),
    ("cannot be a raw identifier, underscore", "r#_"),
    ("lifetimes cannot start with a number", "'1a"),
    ("cannot be a raw lifetime", "'r#self"),
    ("cannot be a raw lifetime, underscore", "'r#_"),
    ("a raw lifetime a quote follows", "'r#a'x'"),
  ];
  let accepted: Vec<&str> = refused
    .iter()
    .filter(|(_, text)| lex(text).is_some())
    .map(|(rule, _)| *rule)
    .collect();
  assert!(accepted.is_empty(), "accepted: {accepted:#?}");
}

#[test]
fn a_mark_is_joint_only_before_a_mark() {
  use Flat::{Ident, Lifetime, Punct};
  assert_eq!(
    flat("&'a x"),
    Some(vec![
      Punct('&', false),
      Lifetime("'a".into()),
      Ident("x".into())
    ])
  );
  assert_eq!(
    flat("& 'a"),
    Some(vec![Punct('&', false), Lifetime("'a".into())])
  );
  // A comment stands between them as whitespace does, and a literal is no mark.
  assert_eq!(
    flat(">/* */> >>='x'"),
    Some(vec![
      Punct('>', false),
      Punct('>', false),
      Punct('>', true),
      Punct('>', true),
      Punct('=', false),
      Flat::Literal("'x'".into()),
    ])
  );
  // proc-macro2's flattening reads the same, a mark it holds `Joint` before a lifetime, a literal
  // or an identifier read as the `Alone` rustc hands a macro.
  for text in [
    "&'a x",
    "& 'a",
    "a >> = b",
    "x::<u8>",
    "&'a T",
    "='x'",
    "&'r#a T",
    "&&'a T",
    "m!(&'a T)",
  ] {
    assert_eq!(Some(flatten(&lexed(text))), flat(text), "{text}");
  }
  // A mark before another mark stays exact: `&&` is `Joint`, `& &` is not.
  assert_eq!(
    flat("&&'a"),
    Some(vec![
      Punct('&', true),
      Punct('&', false),
      Lifetime("'a".into())
    ])
  );
  assert_eq!(
    flatten(&lexed("& &")),
    vec![Punct('&', false), Punct('&', false)]
  );
  assert_eq!(
    flatten(&lexed("&&")),
    vec![Punct('&', true), Punct('&', false)]
  );
  // `quote!` writes `&'a` `Alone` already.
  assert_eq!(
    flatten(&quote::quote!(&'a T)),
    vec![Punct('&', false), Lifetime("'a".into()), Ident("T".into())]
  );
  // A mark held `Joint` before a delimiter is `Alone` as well.
  assert_eq!(
    flatten(&lexed("(&)")),
    vec![
      Flat::Open(Delimiter::Parenthesis),
      Punct('&', false),
      Flat::Close(Delimiter::Parenthesis)
    ]
  );
  // The groups' delimiters are tokens of their own.
  assert_eq!(
    flat("(a)"),
    Some(vec![
      Flat::Open(Delimiter::Parenthesis),
      Ident("a".into()),
      Flat::Close(Delimiter::Parenthesis)
    ])
  );
  assert_eq!(flatten(&lexed("[{(a)}]")), flat("[{(a)}]").unwrap());
}

#[test]
fn a_doc_comment_is_the_attribute_rustc_hands_a_macro() {
  use Flat::{Close, Ident, Literal, Open, Punct};
  let attribute = |inner: bool, literal: &str| {
    let mut tokens = vec![Punct('#', false)];
    if inner {
      tokens.push(Punct('!', false));
    }
    tokens.extend([
      Open(Delimiter::Bracket),
      Ident("doc".into()),
      Punct('=', false),
      Literal(literal.into()),
      Close(Delimiter::Bracket),
    ]);
    tokens
  };
  // Every character escaped by `char::escape_debug`, the quote among them.
  assert_eq!(
    flat("/// it's \"x\"\n"),
    Some(attribute(false, "\" it\\'s \\\"x\\\"\""))
  );
  assert_eq!(flat("//! inner\n"), Some(attribute(true, "\" inner\"")));
  assert_eq!(flat("/** block */"), Some(attribute(false, "\" block \"")));
  // `////` and `/***` are no doc comments.
  assert_eq!(flat("//// x\n/*** y */"), Some(Vec::new()));
  // The mark before a doc comment is no mark's neighbour.
  assert_eq!(flat("+/// x\n").unwrap()[0], Punct('+', false));

  // smear-codegen's own doc literal is what rustc hands back for its doc comment.
  assert_eq!(doc_literal(" it's").to_string(), "\" it\\'s\"");
  let literal = doc_literal(" it's");
  assert_eq!(
    flatten(&quote::quote!(#[doc = #literal])),
    flat("/// it's\n").unwrap()
  );
}

#[test]
fn the_last_mark_of_a_stream_is_alone() {
  use Flat::{Ident, Punct};
  let mark = |c, spacing| TokenTree::Punct(proc_macro2::Punct::new(c, spacing));
  let tokens = |trees: Vec<TokenTree>| trees.into_iter().collect::<TokenStream>();
  let name = || TokenTree::Ident(proc_macro2::Ident::new("A", proc_macro2::Span::call_site()));

  // Codex's reproduction: an ident, then a mark held `Joint` that nothing follows.
  assert_eq!(
    flatten(&tokens(vec![name(), mark(';', Spacing::Joint)])),
    [Ident("A".into()), Punct(';', false)]
  );
  // A `Joint` mark before another mark stays exact, and only the last mark is read `Alone`.
  assert_eq!(
    flatten(&tokens(vec![
      mark('=', Spacing::Joint),
      mark('>', Spacing::Joint)
    ])),
    [Punct('=', true), Punct('>', false)]
  );
  // A stream of one mark.
  assert_eq!(
    flatten(&tokens(vec![mark('#', Spacing::Joint)])),
    [Punct('#', false)]
  );
}
