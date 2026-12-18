use quote::ToTokens;
use syn::{Item, parse_quote};

use super::{INDENT, item, lexically_sound, pretty, printable, publishes};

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
    assert!(lexically_sound(&text), "{text}");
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

#[test]
fn an_item_rustc_reads_alike_prints_through_prettyplease() {
  // syn writes each single punctuation mark `Alone`, and prettyplease writes `&'a`, `<'a>`,
  // `Vec<u8>,`, `x?;`, `::<` and `Vec<Vec<u8>>` against the mark that follows, which proc-macro2
  // lexes back `Joint`. rustc reads both as the same tokens: it glues none of them but `>>`, which
  // its parser splits as a generic's brackets.
  let all = parsed(
    "pub fn f<'a>(x: &'a u8, v: Vec<u8>, w: Vec<Vec<u8>>) -> Option<u8> { g()?; h::<u8>(x); None }",
  );
  let printed = pretty(&all, 0).expect("prettyplease prints it");
  for spelling in [
    "&'a",
    "<'a>",
    "Vec<u8>,",
    "g()?;",
    "h::<u8>",
    "Vec<Vec<u8>>",
  ] {
    assert!(printed.contains(spelling), "{printed}");
  }
  assert_eq!(published(&all, 0), Some(printed));

  for text in [
    "pub struct P {\n    pub b: &'static str,\n}\n",
    "pub struct Q<'a> {\n    pub b: Vec<Vec<&'a u8>>,\n}\n",
    "pub fn f(a: bool, b: bool) -> bool {\n    a && b || !a\n}\n",
    "pub fn g(a: u8, b: u32) -> u8 {\n    a >> b\n}\n",
  ] {
    let one = parsed(text);
    assert_eq!(pretty(&one, 0).as_deref(), Some(text));
    assert_eq!(published(&one, 0).as_deref(), Some(text));
    // Tokens lexed from that text, `Joint` where it writes marks together, read alike.
    assert_eq!(item(&one, &lexed(text), 0).as_deref(), Some(text));
  }
}

#[test]
fn a_glued_token_against_its_split_spelling_is_a_difference() {
  // A token rustc glues and the marks it glues from, held apart, are other tokens, each way round:
  // an item emitted with one is never published as the other.
  for (glued, apart) in [
    ("&&", "& &"),
    ("::", ": :"),
    ("..=", ".. ="),
    ("->", "- >"),
    ("=>", "= >"),
    ("==", "= ="),
    ("!=", "! ="),
    ("<=", "< ="),
    ("||", "| |"),
    ("+=", "+ ="),
    ("<<=", "<< ="),
  ] {
    let (glued, apart) = (format!("a {glued} b"), format!("a {apart} b"));
    assert!(publishes(&glued, &lexed(&glued)), "{glued}");
    assert!(publishes(&apart, &lexed(&apart)), "{apart}");
    assert!(
      !publishes(&apart, &lexed(&glued)),
      "{glued} printed as {apart}"
    );
    assert!(
      !publishes(&glued, &lexed(&apart)),
      "{apart} printed as {glued}"
    );
  }

  // syn holds a reference to a reference, and an empty closure's bars, as marks apart, which
  // prettyplease writes together: each item is written from its tokens.
  for text in [
    "pub const X: &&u8 = &&1;",
    "pub fn f() -> impl Fn() -> u8 { || 1 }",
  ] {
    let one = parsed(text);
    assert_eq!(published(&one, 0), Some(written(&one, 0)), "{text}");
  }
}

#[test]
fn a_nested_generic_is_glued_and_a_shift_apart_reads_alike() {
  // rustc glues `>>`, `>=`, `>>=` and `<<`, and its parser splits each as a generic's brackets: a
  // nested generic prettyplease writes glued is published as it prints it.
  for text in [
    "pub type T = Vec<Vec<u8>>;\n",
    "pub type U = Vec<<u8 as Tr>::A>;\n",
    "pub fn f() -> Vec<Vec<u8>> {\n    g::<Vec<Vec<u8>>>()\n}\n",
  ] {
    let one = parsed(text);
    assert_eq!(pretty(&one, 0).as_deref(), Some(text));
    assert_eq!(published(&one, 0).as_deref(), Some(text), "{text}");
  }

  // The other way round, a shift printed apart reads as the shift: no printer writes it so, and
  // rustc refuses it (`print::SPLIT`'s `compile_fail` example), as syn does.
  for (glued, apart) in [
    ("a >> b", "a > > b"),
    ("a >= b", "a > = b"),
    ("a >>= b", "a > > = b"),
    ("a << b", "a < < b"),
  ] {
    assert!(
      publishes(apart, &lexed(glued)),
      "{glued} printed as {apart}"
    );
    assert!(syn::parse_str::<syn::Expr>(glued).is_ok(), "{glued}");
    assert!(syn::parse_str::<syn::Expr>(apart).is_err(), "{apart}");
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
fn a_doc_comment_is_printed_only_from_an_escaped_literal() {
  // `quote!` carries `/// …` as a raw string, which prettyplease's `///` reads back as an escaped
  // one: another literal, so the item is written from its tokens. smear-codegen's own docs are
  // escaped literals, which print.
  let quoted: Item = parse_quote!(
    /// A unit, "quoted".
    pub struct Unit;
  );
  assert_eq!(published(&quoted, 0), Some(written(&quoted, 0)));
  assert_eq!(
    published(&parsed("#[doc = \" A unit.\"] pub struct Unit;"), 1).as_deref(),
    Some("    /// A unit.\n    pub struct Unit;\n")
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
fn the_lexical_scan_refuses_what_rust_2024_reads_otherwise() {
  for text in [
    "#\"x\"",
    "##\"x\"##",
    "k#x",
    "name#arg",
    "foo\"bar\"",
    "foo'bar'",
    "a\u{202e}b",
    "\"a\u{2069}b\"",
    "// a \u{202a} b\n",
    "a\rb",
    "a\r\nb",
    // What no printer writes, which the scan does not read past: unterminated, and a raw identifier
    // with two `#`.
    "\"open",
    "r#\"open\"",
    "b\"open",
    "'\\'",
    "/* open",
    "r##x",
    // A character literal's escaped quote does not close it: `x'` after it is a reserved prefix.
    "'\\''x'",
  ] {
    assert!(!lexically_sound(text), "{text:?}");
  }
  for text in [
    "r#\"x\"#",
    "br##\"y\"##",
    "cr#\"z\"#",
    "r#gen",
    "b'x'",
    "b\"x\"",
    "c\"x\"",
    "'a: loop { break 'a; }",
    "fn f<'a>(x: &'a u8) {}",
    "'#'",
    "\"#\\\"\"",
    "/// a #\"b\" name#c\n",
    "/* a #\"b\" /* nested */ */",
    "1u8 + 2.0f32",
    "\"a\\u{202e}b\"",
    // A raw string has no escapes: its backslash ends nothing, and what follows is read.
    "r\"C:\\\" + x",
    "br\"\\\"",
    // An escaped quote in a character literal, and a lifetime after one.
    "'\\'' 'a",
    "b'\\'' x",
    "'\\u{7f}'",
    "'r#a: loop {}",
  ] {
    assert!(lexically_sound(text), "{text:?}");
  }
  // A raw string's backslash escapes nothing: the guarded string after it is found.
  assert!(!lexically_sound("r\"C:\\\" #\""));

  // The scan finds what prettyplease prints of an opaque attribute's `# "x"`, which the boundary
  // never lets it print.
  let opaque = parsed("#[cfg_attr(any(), dummy(# \"x\", name #arg))] pub struct S;");
  let file = syn::File {
    shebang: None,
    frontmatter: None,
    attrs: Vec::new(),
    items: vec![opaque],
  };
  assert!(!lexically_sound(&prettyplease::unparse(&file)));
}

#[test]
fn an_allowlisted_items_text_is_lexically_sound() {
  // Each typed built-in among the attributes, and literals and lifetimes that hold `#`, `"` and `'`
  // themselves: whichever printer publishes each, its text passes the scan.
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
    assert!(lexically_sound(&printed), "{printed}");
  }
}

#[test]
fn codegens_own_items_are_printed() {
  // The goldens hold smear-codegen's own items as it publishes them: prettyplease's text, which
  // lexes back to their tokens exactly.
  for golden in [include_str!("../../tests/golden/empty.rs")] {
    let file = syn::parse_file(golden).expect("a golden parses");
    for one in &file.items {
      assert_eq!(
        published(one, 0),
        pretty(one, 0),
        "{}",
        one.to_token_stream()
      );
    }
  }
}
