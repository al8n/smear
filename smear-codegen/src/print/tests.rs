use quote::ToTokens;
use syn::{Item, parse_quote};

use super::item;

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
fn an_item_prettyplease_cannot_print_is_kept_as_written() {
  // A panic, caught.
  let rules: Item = parse_quote!(
    macro_rules! m { x }
  );
  assert_eq!(item(&rules, 0), format!("{}\n", rules.to_token_stream()));

  // A text that parses back to other tokens.
  let local: Item = parse_quote!(std::thread_local! { pub static K: u32 = 1 });
  let printed = item(&local, 0);
  assert!(printed.contains("static K"), "{printed}");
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
  // not; a comma it adds after a match arm; and one it drops from an attribute's tokens. Each item
  // is printed, and not kept as written.
  let items: [Item; 4] = [
    parse_quote!(
      pub struct S {
        pub a: u8,
      }
    ),
    parse_quote!(
      impl S {
        fn f(&self,) -> (u8,) {
          (1,)
        }
      }
    ),
    parse_quote!(
      fn g(x: u8) -> u8 {
        match x {
          0 => 1,
          _ => 2,
        }
      }
    ),
    parse_quote!(
      #[derive(Debug, Clone)]
      pub struct T;
    ),
  ];
  for one in &items {
    assert_ne!(
      item(one, 0),
      format!("{}\n", one.to_token_stream()),
      "{}",
      one.to_token_stream()
    );
  }
  assert_eq!(item(&items[0], 0), "pub struct S {\n    pub a: u8,\n}\n");
  assert_eq!(
    item(&items[1], 0),
    "impl S {\n    fn f(&self) -> (u8,) {\n        (1,)\n    }\n}\n"
  );
}

#[test]
fn a_macros_and_an_attributes_tokens_are_compared_exactly() {
  // prettyplease reads `dbg!` by its name and drops the trailing comma of a short call, which a
  // `dbg` of the schema's own may read otherwise: `(1,)` and `(1)` are two of its rules. The item
  // is kept as written.
  let call: Item = parse_quote!(
    const X: u8 = dbg!(1,);
  );
  assert_eq!(item(&call, 0), format!("{}\n", call.to_token_stream()));

  // An attribute's tokens, a comma that closes a nested group among them, likewise.
  let attributed: Item = parse_quote!(
    #[custom((1,))]
    pub struct S;
  );
  assert_eq!(
    item(&attributed, 0),
    format!("{}\n", attributed.to_token_stream())
  );

  // A macro's tokens prettyplease prints as they are, printed.
  let unchanged: Item = parse_quote!(
    const Y: u8 = mine!(1, 2);
  );
  assert_eq!(item(&unchanged, 0), "const Y: u8 = mine!(1, 2);\n");
}

#[test]
fn a_turbofish_is_no_difference_only_where_the_grammar_drops_it() {
  // In a type, a bound and a qualified path's trait, prettyplease writes no `::` before generic
  // arguments; the item is printed all the same. In an expression the `::` stays as written.
  let typed: Item = parse_quote!(
    pub type T = Vec<u8>;
  );
  assert_eq!(item(&typed, 0), "pub type T = Vec<u8>;\n");
  let bound: Item = parse_quote!(
    pub fn f<I: Iterator<Item = u8>>(_: I) {}
  );
  assert_eq!(
    item(&bound, 0),
    "pub fn f<I: Iterator<Item = u8>>(_: I) {}\n"
  );
  let qualified: Item = parse_quote!(
    pub const X: u8 = <u8 as Into<u8>>::into(1);
  );
  assert_eq!(
    item(&qualified, 0),
    "pub const X: u8 = <u8 as Into<u8>>::into(1);\n"
  );
  let expression: Item = parse_quote!(
    pub const V: Vec<u8> = Vec::<u8>::new();
  );
  assert_eq!(
    item(&expression, 0),
    "pub const V: Vec<u8> = Vec::<u8>::new();\n"
  );
}

#[test]
fn an_expressions_turbofish_is_compared() {
  // In an expression the `::` before generic arguments tells a call from a comparison, so the
  // comparison keeps it; in a type it means nothing, and is set aside.
  let call: Item = parse_quote!(
    pub const V: u8 = f::<u8>(1);
  );
  let unlaid = super::unlaid(&call).to_string();
  assert!(unlaid.contains("f :: < u8 >"), "{unlaid}");
  let typed: Item = parse_quote!(
    pub type T = Vec<u8>;
  );
  let unlaid = super::unlaid(&typed).to_string();
  assert!(unlaid.contains("Vec < u8 >"), "{unlaid}");
}
