use quote::ToTokens;
use syn::{Item, parse_quote};

use super::{INDENT, item, lexer, pretty, printable};

/// The item `text` spells: a string, so that no formatter of this file changes its punctuation.
fn parsed(text: &str) -> Item {
  syn::parse_str(text).unwrap_or_else(|error| panic!("`{text}`: {error}"))
}

/// `one`'s published text at `depth`, its tokens the ones syn writes of it.
fn published(one: &Item, depth: usize) -> Option<String> {
  item(one, &one.to_token_stream(), depth)
}

/// `one`'s tokens written by `Display`, on one line indented for `depth`.
fn written(one: &Item, depth: usize) -> String {
  format!("{}{}\n", INDENT.repeat(depth), one.to_token_stream())
}

#[test]
fn a_faithful_item_is_printed_at_its_depth() {
  let unit: Item = parse_quote!(
    pub struct Unit;
  );
  assert_eq!(published(&unit, 0).as_deref(), Some("pub struct Unit;\n"));
  assert_eq!(
    published(&unit, 2).as_deref(),
    Some("        pub struct Unit;\n")
  );

  let pair = parsed("pub struct Pair { pub a: u8, }");
  assert_eq!(
    published(&pair, 1).as_deref(),
    Some("    pub struct Pair {\n        pub a: u8,\n    }\n")
  );
}

#[test]
fn a_literals_lines_are_not_indented() {
  // The literal's second line is the literal's own: indenting it would change its value.
  let text = parsed("pub const TEXT: &str = \"one\ntwo\";");
  assert_eq!(
    published(&text, 2).as_deref(),
    Some("        pub const TEXT: &str = \"one\ntwo\";\n")
  );
}

#[test]
fn an_item_that_holds_verbatim_is_written_from_its_tokens() {
  // syn keeps a grouped import, and an unsafe binder type deep in an item, as tokens, which
  // prettyplease may not print.
  for one in [
    parsed("use {::core::fmt, ::core::mem};"),
    parsed("pub type T = Vec<unsafe<'a> &'a u8>;"),
  ] {
    assert!(!printable(&one));
    assert_eq!(published(&one, 1), Some(written(&one, 1)));
  }
}

#[test]
fn an_item_with_a_macro_is_written_from_its_tokens() {
  // prettyplease reads a macro by its name, which may be another's: `dbg!(1,)` and `dbg!(1)` are
  // two rules of a `dbg` of the schema's own, and a `dbg` that takes any tokens makes
  // `dbg!({const trait T {}})` valid while prettyplease's `dbg` would read it as an expression and
  // panic. An item that invokes a macro of any kind never reaches prettyplease.
  for text in [
    "macro_rules! m { x }",
    "std::thread_local! { pub static K: u32 = 1 }",
    "const X: u8 = dbg!(1,);",
    "const Y: () = dbg!({const trait T {}});",
    "const Z: u8 = mine!(1, 2);",
    "fn f() { m!(); }",
    "type T = m!();",
    "fn g() { let m!() = 1; }",
  ] {
    let one = parsed(text);
    assert!(!printable(&one), "{text}");
    assert_eq!(published(&one, 0), Some(written(&one, 0)), "{text}");
  }
}

#[test]
fn an_attribute_outside_the_typed_built_ins_is_written_from_its_tokens() {
  // prettyplease prints `# "x"` among an opaque attribute's tokens as `#"x"`, a guarded string Rust
  // 2024 refuses even under a false `cfg_attr`, and `name #arg` as `name#arg`, a reserved prefix.
  // proc-macro2's `Display` keeps apart the tokens that are not joint.
  for (text, apart) in [
    (
      "#[cfg_attr(any(), dummy(# \"x\"))] pub struct S;",
      "# \"x\"",
    ),
    (
      "#[cfg_attr(any(), dummy(name #arg))] pub struct S;",
      "name # arg",
    ),
    ("#[custom((1,))] pub struct S;", "(1 ,)"),
    ("#[rustfmt::skip] pub struct S;", "rustfmt :: skip"),
    ("#[tokio::main] async fn main() {}", "tokio :: main"),
  ] {
    let one = parsed(text);
    assert!(!printable(&one), "{text}");
    let text = published(&one, 0).expect("a published text");
    assert_eq!(text, written(&one, 0));
    assert!(text.contains(apart), "{text}");
    assert!(lexer::lex(&text).is_some(), "{text}");
  }
}

#[test]
fn what_prettyplease_changes_is_a_difference() {
  // Every item is published as rustc reads what was emitted, so a derive reads the tokens it was
  // given, its own name's shadowing whatever: each of these is written from its tokens, since
  // prettyplease's text lexes otherwise.
  for text in [
    // Codex's case: `.0 .0` printed as `.0.0`, which lexes as a float literal.
    "#[derive(Check)] struct T([u8; ((1usize,),).0 .0]);",
    // A `Debug` a hook imports as another derive: prettyplease's field comma.
    "#[derive(Debug)] struct S { x: u8 }",
    "impl S { fn f(&self,) -> u8 { 1 } }",
    "fn g(x: u8) -> u8 { match x { 0 => 1, _ => 2 } }",
    "#[derive(Debug, Clone,)] pub struct T;",
    "pub type V = Vec::<u8>;",
  ] {
    let one = parsed(text);
    assert_eq!(published(&one, 0), Some(written(&one, 0)), "{text}");
  }
  // An item that holds the punctuation prettyplease writes keeps its formatting.
  assert_eq!(
    published(&parsed("#[derive(Debug)] struct S { x: u8, }"), 0).as_deref(),
    Some("#[derive(Debug)]\nstruct S {\n    x: u8,\n}\n")
  );
}

/// The tokens `text` lexes to.
fn lexed(text: &str) -> proc_macro2::TokenStream {
  text
    .parse()
    .unwrap_or_else(|error| panic!("`{text}`: {error}"))
}

/// `one`'s published text at `depth`, its tokens lexed from `text`.
fn published_as_lexed(one: &Item, text: &str, depth: usize) -> Option<String> {
  item(one, &lexed(text), depth)
}

#[test]
fn prettyplease_spacing_is_repaired() {
  // syn writes each single punctuation mark `Alone`, and prettyplease writes `Vec<u8>,`, `x?;`,
  // `::<` and `Vec<Vec<u8>>` against the mark that follows: a space after each such mark, and the
  // text keeps prettyplease's layout. `&'a` and `<'a>` need none: a mark before a lifetime is
  // `Alone` for rustc, and the text reads so.
  let all = parsed(
    "pub fn f<'a>(x: &'a u8, v: Vec<u8>, w: Vec<Vec<u8>>) -> Option<u8> { g()?; h::<u8>(x); None }",
  );
  assert_eq!(
    published(&all, 0).as_deref(),
    Some(concat!(
      "pub fn f<'a>(x: &'a u8, v: Vec<u8> , w: Vec<Vec<u8> >) -> Option<u8> {\n",
      "    g()? ;\n",
      "    h:: <u8>(x);\n",
      "    None\n",
      "}\n",
    ))
  );

  // The same item lexed from prettyplease's text holds those marks `Joint`: nothing to repair.
  let text = pretty(&all, 0).expect("prettyplease prints it");
  assert_eq!(published_as_lexed(&all, &text, 0), Some(text));

  for (text, repaired) in [
    (
      "pub struct P {\n    pub b: &'static str,\n}\n",
      "pub struct P {\n    pub b: &'static str,\n}\n",
    ),
    (
      "pub struct Q<'a> {\n    pub b: Vec<Vec<&'a u8>>,\n}\n",
      "pub struct Q<'a> {\n    pub b: Vec<Vec< &'a u8> > ,\n}\n",
    ),
    (
      "pub fn f(a: bool, b: bool) -> bool {\n    a && b || !a\n}\n",
      "pub fn f(a: bool, b: bool) -> bool {\n    a && b || !a\n}\n",
    ),
    (
      "pub type U = Vec<<u8 as Tr>::A>;\n",
      "pub type U = Vec< <u8 as Tr> ::A> ;\n",
    ),
  ] {
    let one = parsed(text);
    assert_eq!(pretty(&one, 0).as_deref(), Some(text));
    assert_eq!(published(&one, 0).as_deref(), Some(repaired), "{text}");
  }
}

#[test]
fn a_derive_reads_the_spacing_the_hook_wrote() {
  // Codex's case: a derive can tell `>` `Joint` from `>` `Alone`. syn holds the two closing marks
  // apart, prettyplease writes them together, and the text published holds them apart.
  let one = parsed("#[derive(Probe)] struct S(Option<Option<u8> >);");
  let text = published(&one, 0).expect("a published text");
  assert!(text.contains("Option<Option<u8> >"), "{text}");
  assert!(text.starts_with("#[derive(Probe)]\nstruct S("), "{text}");

  // Emitted `Joint`, they are published together.
  let joint = "#[derive(Probe)] struct S(Option<Option<u8>>);";
  let text = published_as_lexed(&parsed(joint), joint, 0).expect("a published text");
  assert!(text.contains("Option<Option<u8>>"), "{text}");
}

#[test]
fn a_mark_before_a_lifetime_is_alone_as_rustc_hands_it() {
  use lexer::Flat::{Ident, Lifetime, Literal, Punct};
  // Codex's reproduction: `syn::parse_str` keeps proc-macro2's `Joint` `&` in the macro's tokens,
  // where rustc hands a macro `Alone`. The item publishes, and its text reads `&` `Alone`.
  for (text, tail) in [
    ("m!(&'a T);", vec![Lifetime("'a".into()), Ident("T".into())]),
    (
      "m!(&'r#a T);",
      vec![Lifetime("'r#a".into()), Ident("T".into())],
    ),
    ("m!(='x');", vec![Literal("'x'".into())]),
  ] {
    let one = parsed(text);
    let published = published(&one, 0).unwrap_or_else(|| panic!("`{text}` is refused"));
    let flat: Vec<_> = lexer::lex(&published)
      .expect("a lexed text")
      .into_iter()
      .map(|(flat, _)| flat)
      .collect();
    let mark = flat
      .iter()
      .position(|flat| matches!(flat, Punct('&' | '=', _)))
      .expect("a mark");
    assert_eq!(
      flat[mark],
      Punct(if text.contains('&') { '&' } else { '=' }, false)
    );
    assert_eq!(flat[mark + 1..mark + 1 + tail.len()], tail[..], "{text}");
  }

  // An item `quote!` built holds `&` `Alone` already, and is unchanged.
  let one: Item = parse_quote!(
    fn f<'a>(x: &'a u8) -> &'a u8 {
      x
    }
  );
  let text = published(&one, 0).expect("a published text");
  assert!(text.contains("&'a u8"), "{text}");

  // A mark before a mark stays exact: `&&` held `Joint` is published `Joint`, and `& &` is not.
  for text in ["m!(&&x);", "m!(& &x);"] {
    let published = published(&parsed(text), 0).unwrap_or_else(|| panic!("`{text}` is refused"));
    assert_eq!(
      published.contains("&&"),
      text.contains("&&"),
      "{text}: {published}"
    );
  }
}

#[test]
fn a_joint_pair_the_text_separates_falls_back() {
  // Lexed from `=-1`, the `=` is `Joint`, and prettyplease writes `= -1`: no space is removed, so
  // the item is written from its tokens, which keep the pair together.
  let text = "pub const A: i8 =-1;";
  let one = parsed(text);
  assert_eq!(pretty(&one, 0).as_deref(), Some("pub const A: i8 = -1;\n"));
  let published = published_as_lexed(&one, text, 0).expect("a published text");
  assert_eq!(published, format!("{}\n", lexed(text)));
  assert!(published.contains("=-"), "{published}");
}

#[test]
fn what_rustc_refuses_is_no_source() {
  // Codex's cases, each emitted as tokens proc-macro2 lexes and `Display` writes back, and each
  // refused by rustc's lexer: Rust 2024's reserved `##`; a raw tab and a raw line feed in a
  // character and a byte literal; an exponent with no digits; and proc-macro2's synthetic error
  // literal, which rustc reads as an empty group.
  for text in [
    "m!(##);",
    "m!('\t');",
    "m!('\n');",
    "m!(b'\t');",
    "m!(b'\n');",
    "const S: &str = stringify!(1e);",
    "m!((/*ERROR*/));",
  ] {
    let one = parsed(text);
    assert_eq!(published(&one, 0), None, "{text:?}");
  }
  // proc-macro2 reads the synthetic error literal as a literal.
  let error = lexed("(/*ERROR*/)").into_iter().next().expect("a token");
  assert!(
    matches!(
      &error,
      proc_macro2::TokenTree::Literal(literal) if literal.to_string() == "(/*ERROR*/)"
    ),
    "{error:?}"
  );
  // Hashes apart are kept, as are a raw string's.
  for text in ["m!(# #);", "m!(r#\"x\"#);"] {
    let one = parsed(text);
    assert_eq!(published(&one, 0), Some(written(&one, 0)), "{text}");
  }
}

#[test]
fn a_negative_number_is_published() {
  // `quote!` interpolates a negative number as one literal, `-1i32`, which no text lexes back as
  // one token. proc-macro2 splits it into a `-` and a literal as it joins a stream, so no item
  // holds it, and the item publishes.
  let minus = -1i32;
  let tokens = quote::quote!(pub const M: i32 = #minus;);
  assert_eq!(tokens.to_string(), "pub const M : i32 = - 1i32 ;");
  let kept = Item::Verbatim(tokens);
  assert_eq!(published(&kept, 0), Some(written(&kept, 0)));
}

#[test]
fn a_doc_comment_prints_from_the_literal_rustc_hands_back() {
  // rustc hands a procedural macro `/// text` as `#[doc = "…"]`, each character escaped by
  // `char::escape_debug`: prettyplease's doc comment publishes only an attribute of that literal.
  // `quote!` carries `/// …` as a raw string, and proc-macro2 leaves a `'` unescaped: each is
  // written from its tokens.
  let quoted: Item = parse_quote!(
    /// A unit, "quoted".
    pub struct Unit;
  );
  assert_eq!(published(&quoted, 0), Some(written(&quoted, 0)));
  assert_eq!(
    published(&parsed("#[doc = \" A unit.\"] pub struct Unit;"), 1).as_deref(),
    Some("    /// A unit.\n    pub struct Unit;\n")
  );
  let apostrophe = parsed("#[doc = \" A unit's.\"] pub struct Unit;");
  assert_eq!(published(&apostrophe, 0), Some(written(&apostrophe, 0)));

  // smear-codegen's own doc literal prints.
  let literal = lexer::doc_literal(" A unit's.");
  let own: Item = parse_quote!(
    #[doc = #literal]
    pub struct Unit;
  );
  assert_eq!(
    published(&own, 0).as_deref(),
    Some("/// A unit's.\npub struct Unit;\n")
  );
}

#[test]
fn a_doc_attribute_that_holds_a_control_stays_escaped() {
  // Codex's case: rustc refuses a bidi control written out in a comment, and reads a carriage
  // return away: prettyplease's `///` would write each out, so the attribute keeps its escapes.
  for text in [
    "#[doc = \"safe\\u{202e}unsafe\"] pub struct Item;",
    "#[doc = \"isolate \\u{2066}x\\u{2069}\"] pub struct Item;",
    "#[doc = \"one\\r\\ntwo\"] pub struct Item;",
  ] {
    let one = parsed(text);
    let text = published(&one, 0).expect("a published text");
    assert_eq!(text, written(&one, 0));
    assert!(
      text.contains("#[doc =") || text.contains("# [doc ="),
      "{text}"
    );
  }
}

#[test]
fn a_joint_slash_before_a_star_is_no_source() {
  // Codex's case: a `/` joint to what follows, before `*`, which `Display` writes as `/*`, the
  // start of a comment that rustc refuses or that swallows the macro's input.
  let slash = quote::quote!(/=).into_iter().next().expect("a slash");
  let probe: Item = parse_quote!(
    probe!(#slash *);
  );
  assert!(published(&probe, 0).is_none());
}

#[test]
fn prettyplease_on_an_opaque_attribute_is_refused_by_rustc() {
  // What prettyplease prints of an opaque attribute's `# "x"` and `name #arg`, which the boundary
  // never lets it print: a guarded string and a reserved prefix.
  let opaque = parsed("#[cfg_attr(any(), dummy(# \"x\", name #arg))] pub struct S;");
  let file = syn::File {
    shebang: None,
    frontmatter: None,
    attrs: Vec::new(),
    items: vec![opaque],
  };
  assert!(lexer::lex(&prettyplease::unparse(&file)).is_none());
}

#[test]
fn an_allowlisted_items_text_passes_rustcs_lexer() {
  // Each typed built-in among the attributes, and literals and lifetimes that hold `#`, `"` and `'`
  // themselves: whichever printer publishes each, its text passes rustc's lexer.
  for text in [
    "#[doc = \"a # \\\"b\\\" ## c\"] pub struct D;",
    "#[doc(alias = \"q#\")] pub struct A;",
    "#[derive(Debug, Clone)] #[repr(C, align(8))] pub struct R { a: u8 }",
    "#[cfg(all(feature = \"a\", not(feature = \"b\")))] pub struct F;",
    "#[allow(clippy::pedantic)] #[warn(missing_docs)] #[deny(unsafe_code)] #[forbid(unused)] \
     pub struct L;",
    "#[expect(dead_code, reason = \"x # y\")] #[deprecated(since = \"1\", note = \"z#\")] \
     pub struct E;",
    "#[must_use = \"use it\"] #[inline(always)] pub fn m() -> u8 { 1 }",
    "#[non_exhaustive] pub enum N { A }",
    "pub const S: &str = \"#\\\"\";",
    "pub const R: &str = r#\"x\"#;",
    "pub const B: &[u8] = br##\"y\"##;",
    "pub const C: char = '#';",
    "pub fn f<'a>(x: &'a u8) -> &'a u8 { 'outer: loop { break 'outer x; } }",
  ] {
    let one = parsed(text);
    assert!(printable(&one), "{text}");
    assert!(pretty(&one, 0).is_some(), "{text}");
    let printed = published(&one, 0).expect("a published text");
    assert!(lexer::lex(&printed).is_some(), "{printed}");
  }
}

#[test]
fn a_published_file_passes_rustcs_lexer() {
  // The golden, a whole file as smear-codegen publishes it, no shebang before it.
  let golden = include_str!("../../tests/golden/empty.rs");
  assert!(!golden.starts_with("#!"));
  assert!(lexer::lex(golden).is_some());
}

#[test]
fn a_joint_mark_ending_an_items_stream_is_published() {
  use proc_macro2::{Punct, Spacing, TokenTree};
  // Codex's reproduction: a hook's `Item::Verbatim` of `struct A` and a `;` held `Joint` that
  // nothing follows, where rustc hands a macro `Alone` and the published text reads `Alone`.
  let mut tokens = quote::quote!(struct A);
  tokens.extend([TokenTree::Punct(Punct::new(';', Spacing::Joint))]);
  let one = Item::Verbatim(tokens.clone());
  let text = item(&one, &tokens, 0).expect("the item is published");
  assert_eq!(text, "struct A ;\n");
  let flat: Vec<_> = lexer::lex(&text)
    .expect("a lexed text")
    .into_iter()
    .map(|(flat, _)| flat)
    .collect();
  assert_eq!(flat.last(), Some(&lexer::Flat::Punct(';', false)));

  // A `Joint` mark before another mark is still exact: `=` `Joint` before `>` is not `= >`.
  let mut tokens = quote::quote!(struct A);
  tokens.extend([
    TokenTree::Punct(Punct::new('=', Spacing::Joint)),
    TokenTree::Punct(Punct::new('>', Spacing::Alone)),
  ]);
  let text = item(&Item::Verbatim(tokens.clone()), &tokens, 0).expect("published");
  assert_eq!(text, "struct A =>\n");
}

#[test]
fn an_ascii_identifier_never_reaches_the_nfc_check() {
  use super::{CHECKED, Unspellable, unspellable};
  let checked = || CHECKED.with(std::cell::Cell::get);
  let tokens = |text: &str| -> proc_macro2::TokenStream { text.parse().expect("tokens") };

  let before = checked();
  assert!(unspellable(&tokens("struct A<'a> { r#type: &'a B_2 }")).is_none());
  assert_eq!(
    checked(),
    before,
    "an ASCII name is NFC, and is not checked"
  );

  // A name with a character outside ASCII is checked: in NFC it is kept, and not, it is refused.
  assert!(unspellable(&tokens("struct caf\u{e9};")).is_none());
  assert_eq!(checked(), before + 1);
  assert!(matches!(
    unspellable(&tokens("m!(r#cafe\u{301});")),
    Some(Unspellable::NotNfc(name)) if name == "r#cafe\u{301}"
  ));
  assert!(matches!(
    unspellable(&tokens("m!('cafe\u{301});")),
    Some(Unspellable::NotNfc(_))
  ));
  assert_eq!(checked(), before + 3);
}
