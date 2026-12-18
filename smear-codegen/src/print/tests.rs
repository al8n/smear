use quote::ToTokens;
use syn::{Item, parse_quote};

use super::{item, printable, round_trips_exactly};

/// The item `text` spells: a string, so that no formatter of this file changes its punctuation.
fn parsed(text: &str) -> Item {
  syn::parse_str(text).unwrap_or_else(|error| panic!("`{text}`: {error}"))
}

/// `one`'s tokens, written on one line, as the boundary writes an item it does not print.
fn written(one: &Item) -> String {
  format!("{}\n", one.to_token_stream())
}

#[test]
fn a_faithful_item_is_printed_at_its_depth() {
  let unit: Item = parse_quote!(
    pub struct Unit;
  );
  assert_eq!(item(&unit, 0), "pub struct Unit;\n");
  assert_eq!(item(&unit, 2), "        pub struct Unit;\n");

  let pair: Item = parse_quote!(
    pub struct Pair {
      pub a: u8,
    }
  );
  assert_eq!(
    item(&pair, 1),
    "    pub struct Pair {\n        pub a: u8,\n    }\n"
  );
}

#[test]
fn a_literals_lines_are_not_indented() {
  // The literal's second line is the literal's own: indenting it would change its value.
  let text: Item = syn::parse_str("pub const TEXT: &str = \"one\ntwo\";").expect("an item");
  assert_eq!(
    item(&text, 2),
    "        pub const TEXT: &str = \"one\ntwo\";\n"
  );
}

#[test]
fn an_item_that_holds_verbatim_is_kept_as_written() {
  // prettyplease prints this grouped import through its `verbatim` feature; the boundary keeps it
  // as written all the same, since syn holds it as tokens.
  let grouped: Item = parse_quote!(
    use {::core::fmt, ::core::mem};
  );
  assert!(matches!(grouped, Item::Verbatim(_)));
  assert_eq!(
    item(&grouped, 1),
    format!("    {}\n", grouped.to_token_stream())
  );

  // A `Verbatim` node deep in an item keeps the whole item as written.
  let aliased: Item = parse_quote!(
    pub type T = Vec<unsafe<'a> &'a u8>;
  );
  assert_eq!(
    item(&aliased, 0),
    format!("{}\n", aliased.to_token_stream())
  );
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
    assert_eq!(item(&one, 0), written(&one), "{text}");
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
    let printed = item(&one, 0);
    assert_eq!(printed, written(&one), "{text}");
    assert!(printed.contains(apart), "{printed}");
    assert!(reserved(&printed).is_empty(), "{printed}");
  }
}

#[test]
fn a_documented_item_prettyplease_prints_is_printed() {
  // `quote!` carries `/// …` as a raw string, which the text prettyplease prints reads back as an
  // escaped one: one value, so the item is printed, its doc comment with it.
  let documented: Item = parse_quote!(
    /// A unit, "quoted".
    pub struct Unit;
  );
  assert_eq!(
    item(&documented, 1),
    "    /// A unit, \"quoted\".\n    pub struct Unit;\n"
  );
}

#[test]
fn punctuation_prettyplease_lays_out_is_no_difference() {
  // A trailing comma prettyplease adds where it breaks a list over lines, or drops where it does
  // not, and a comma it adds after a match arm: each item is printed, not written.
  for text in [
    "pub struct S { pub a: u8 }",
    "impl S { fn f(&self,) -> (u8,) { (1,) } }",
    "fn g(x: u8) -> u8 { match x { 0 => 1, _ => 2 } }",
    "#[derive(Debug, Clone)] pub struct T { a: u8 }",
  ] {
    let one = parsed(text);
    assert_ne!(item(&one, 0), written(&one), "{text}");
  }
  assert_eq!(
    item(&parsed("pub struct S { pub a: u8 }"), 0),
    "pub struct S {\n    pub a: u8,\n}\n"
  );
  assert_eq!(
    item(&parsed("impl S { fn f(&self,) -> (u8,) { (1,) } }"), 0),
    "impl S {\n    fn f(&self) -> (u8,) {\n        (1,)\n    }\n}\n"
  );

  // An attribute's tokens are compared exactly, typed or not: prettyplease drops this comma.
  let derived = parsed("#[derive(Debug, Clone,)] pub struct T;");
  assert_eq!(item(&derived, 0), written(&derived));
}

#[test]
fn an_item_a_derive_can_read_round_trips_exactly() {
  // A derive outside std's built-ins sees the whole item, its punctuation included: prettyplease's
  // field comma would change what it reads, so the item is written as it is.
  for text in [
    "#[derive(PunctAware)] pub struct S { value: u8 }",
    "#[derive(Debug, my::Debug)] pub struct S { value: u8 }",
    "#[derive(Debug, serde::Serialize)] pub struct S { value: u8 }",
  ] {
    let one = parsed(text);
    assert_eq!(item(&one, 0), written(&one), "{text}");
  }
  // One that holds the punctuation prettyplease writes round-trips exactly, and is printed.
  let exact = parsed("#[derive(PunctAware)] pub struct S { value: u8, }");
  assert_eq!(
    item(&exact, 0),
    "#[derive(PunctAware)]\npub struct S {\n    value: u8,\n}\n"
  );
  // std's derives read the item's shape alone, written bare or through `core` or `std`.
  for text in [
    "#[derive(Debug, Clone, Copy, PartialEq, Eq, PartialOrd, Ord, Hash, Default)] \
     pub struct S { value: u8 }",
    "#[derive(::core::fmt::Debug, std::clone::Clone)] pub struct S { value: u8 }",
  ] {
    let one = parsed(text);
    assert_ne!(item(&one, 0), written(&one), "{text}");
  }
}

/// The guarded strings and the reserved prefixes of Rust 2024 in `text`, outside its literals and
/// comments: `#` or `##` right before `"`, and an identifier right before `#`, `"` or `'` that
/// begins no literal and no raw identifier.
fn reserved(text: &str) -> Vec<String> {
  let chars: Vec<char> = text.chars().collect();
  let mut found = Vec::new();
  let mut at = 0;
  // The end of the string literal whose opening `"` is at `quote`, or of a raw one with `hashes`.
  let string_end = |quote: usize, hashes: usize| -> usize {
    let mut at = quote + 1;
    while at < chars.len() {
      if hashes == 0 && chars[at] == '\\' {
        at += 2;
        continue;
      }
      if chars[at] == '"'
        && chars[at + 1..]
          .iter()
          .take(hashes)
          .filter(|&&c| c == '#')
          .count()
          == hashes
      {
        return at + 1 + hashes;
      }
      at += 1;
    }
    at
  };
  while at < chars.len() {
    let c = chars[at];
    if c == '/' && chars.get(at + 1) == Some(&'/') {
      while at < chars.len() && chars[at] != '\n' {
        at += 1;
      }
    } else if c == '/' && chars.get(at + 1) == Some(&'*') {
      at += 2;
      while at + 1 < chars.len() && !(chars[at] == '*' && chars[at + 1] == '/') {
        at += 1;
      }
      at += 2;
    } else if c == '"' {
      at = string_end(at, 0);
    } else if c == '\'' {
      // A character literal, or a lifetime's quote.
      if chars.get(at + 1) == Some(&'\\') {
        at += 2;
        while at < chars.len() && chars[at] != '\'' {
          at += 1;
        }
        at += 1;
      } else if chars.get(at + 2) == Some(&'\'') {
        at += 3;
      } else {
        at += 1;
      }
    } else if c == '#' {
      let mut end = at;
      while chars.get(end) == Some(&'#') {
        end += 1;
      }
      if chars.get(end) == Some(&'"') {
        found.push(chars[at..=end].iter().collect());
      }
      at = end;
    } else if c.is_alphabetic() || c == '_' {
      let start = at;
      while at < chars.len() && (chars[at].is_alphanumeric() || chars[at] == '_') {
        at += 1;
      }
      let word: String = chars[start..at].iter().collect();
      let next = chars.get(at).copied();
      let mut hashes = 0;
      while chars.get(at + hashes) == Some(&'#') {
        hashes += 1;
      }
      match (word.as_str(), next) {
        ("r" | "br" | "cr", Some('#' | '"')) if chars.get(at + hashes) == Some(&'"') => {
          at = string_end(at + hashes, hashes);
        }
        ("r", Some('#')) => at += 1,
        ("b" | "c", Some('"')) => at = string_end(at, 0),
        ("b", Some('\'')) => {}
        (_, Some('#' | '"' | '\'')) => found.push(format!("{word}{}", next.unwrap_or(' '))),
        _ => {}
      }
    } else if c.is_ascii_digit() {
      while at < chars.len()
        && (chars[at].is_alphanumeric() || chars[at] == '_' || chars[at] == '.')
      {
        at += 1;
      }
    } else {
      at += 1;
    }
  }
  found
}

#[test]
fn an_allowlisted_items_text_holds_no_guarded_string_and_no_reserved_prefix() {
  // The scanner finds what prettyplease prints of an opaque attribute's `# "x"`, which the
  // boundary never lets it print.
  let opaque = parsed("#[cfg_attr(any(), dummy(# \"x\", name #arg))] pub struct S;");
  let file = syn::File {
    shebang: None,
    frontmatter: None,
    attrs: Vec::new(),
    items: vec![opaque],
  };
  assert_eq!(reserved(&prettyplease::unparse(&file)), ["#\"", "name#"]);

  // Each typed built-in among the attributes, and literals and lifetimes that hold `#`, `"` and `'`
  // themselves: printed, and none of either in the text.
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
    let printed = item(&one, 0);
    assert_ne!(printed, written(&one), "{text}");
    assert!(
      reserved(&printed).is_empty(),
      "{printed}: {:?}",
      reserved(&printed)
    );
  }
}

#[test]
fn codegens_own_items_round_trip_exactly() {
  // The goldens hold smear-codegen's own items as it prints them: each is prettyplease's text,
  // token for token.
  for golden in [include_str!("../../tests/golden/empty.rs")] {
    let file = syn::parse_file(golden).expect("a golden parses");
    for one in &file.items {
      assert!(round_trips_exactly(one), "{}", one.to_token_stream());
    }
  }
}

#[test]
fn a_turbofish_is_no_difference_only_where_the_grammar_drops_it() {
  // In a type, a bound and a qualified path's trait, prettyplease writes no `::` before generic
  // arguments; the item is printed all the same. In an expression the `::` stays as written.
  for (text, printed) in [
    ("pub type T = Vec::<u8>;", "pub type T = Vec<u8>;\n"),
    (
      "pub fn f<I: Iterator::<Item = u8>>(_: I) {}",
      "pub fn f<I: Iterator<Item = u8>>(_: I) {}\n",
    ),
    (
      "pub const X: u8 = <u8 as Into::<u8>>::into(1);",
      "pub const X: u8 = <u8 as Into<u8>>::into(1);\n",
    ),
    (
      "pub const V: Vec<u8> = Vec::<u8>::new();",
      "pub const V: Vec<u8> = Vec::<u8>::new();\n",
    ),
  ] {
    assert_eq!(item(&parsed(text), 0), printed, "{text}");
  }
}

#[test]
fn an_expressions_turbofish_is_compared() {
  // In an expression the `::` before generic arguments tells a call from a comparison, so the
  // comparison keeps it; in a type it means nothing, and is set aside.
  let unlaid = super::unlaid(&parsed("pub const V: u8 = f::<u8>(1);")).to_string();
  assert!(unlaid.contains("f :: < u8 >"), "{unlaid}");
  let unlaid = super::unlaid(&parsed("pub type T = Vec::<u8>;")).to_string();
  assert!(unlaid.contains("Vec < u8 >"), "{unlaid}");
}
