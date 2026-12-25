use proc_macro2::Delimiter;

use super::{DEEPEST, INDENT, write};
use crate::print::{
  lexer::{self, Flat},
  publishes,
};

/// Items by their tokens, a space between any two but two joint marks, and the text each is laid
/// out as at the root.
const CASES: &[(&str, &str)] = &[
  (
    "# [custom (# \"x\" , name # arg)] struct S ;",
    concat!("#[custom(# \"x\", name # arg)]\n", "struct S;\n",),
  ),
  ("const X : u8 = 1 . max (2) ;", "const X: u8 = 1 .max(2);\n"),
  ("const Y : T = x . 0 . 0 ;", "const Y: T = x.0 .0;\n"),
  (
    "macro_rules ! m { ($a : expr ,) => { $a } ; () => { } }",
    concat!(
      "macro_rules! m {\n",
      "    ($a: expr,) => { $a };\n",
      "    () => {}\n",
      "}\n",
    ),
  ),
  ("type A = [u8 ; 4] ;", "type A = [u8; 4];\n"),
  ("type B = (u8 ,) ;", "type B = (u8,);\n"),
  (
    "type C < 'a > = (& 'a [u8] , & 'a mut (u8 ,)) ;",
    "type C<'a> = (&'a [u8], &'a mut (u8,));\n",
  ),
  (
    "fn f < 'a > (x : & 'a u8 , v : Vec < Vec < u8 > >) -> Option < u8 > { g () ? ; if ! a && b || - c < 1 { h :: < u8 > (x) ; } None }",
    concat!(
      "fn f<'a>(x: &'a u8, v: Vec<Vec<u8> >) -> Option<u8> {\n",
      "    g()? ;\n",
      "    if !a && b || -c<1 {\n",
      "        h:: <u8>(x);\n",
      "    }\n",
      "    None\n",
      "}\n",
    ),
  ),
  (
    "impl < T : ? Sized > ! Send for S < T > { }",
    "impl<T: ?Sized> !Send for S<T> {}\n",
  ),
  (
    "pub (crate) const A : i8 =- 1 ;",
    "pub(crate) const A: i8 =-1;\n",
  ),
  (
    "fn g () { let f = move | v : u8 | v + 1 ; f (Self { a : 1 , b : * p }) }",
    concat!(
      "fn g() {\n",
      "    let f = move | v: u8 | v + 1;\n",
      "    f(Self { a: 1, b: *p })\n",
      "}\n",
    ),
  ),
  (
    "use { :: core :: fmt , :: core :: mem } ;",
    "use { ::core::fmt, ::core::mem };\n",
  ),
  (
    "# [doc = \" a \\\" b\"] # [doc = \" it's\"] pub struct D ;",
    concat!("/// a \" b\n", "#[doc = \" it's\"]\n", "pub struct D;\n",),
  ),
  (
    "impl T for S where A : B , C : D , { type V < 'a > = & 'a Self where Self : 'a ; }",
    concat!(
      "impl T for S where A: B, C: D, {\n",
      "    type V<'a> = &'a Self where Self: 'a;\n",
      "}\n",
    ),
  ),
  (
    "impl Trait for Aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa where Aaaaaaaaaaaaaaaaaaaaaaaaaaa : Bbbbbbbbbbbbbb , C : D , { fn f (& self) ; }",
    concat!(
      "impl Trait for Aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa\n",
      "where\n",
      "    Aaaaaaaaaaaaaaaaaaaaaaaaaaa: Bbbbbbbbbbbbbb,\n",
      "    C: D,\n",
      "{\n",
      "    fn f(&self);\n",
      "}\n",
    ),
  ),
  (
    "fn w (& self ,) -> Aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa where Aaaaaaaaaaaaaaaaaaaaaaaaaaa : Bbbbbbbbbbbbbbbbbbbb < X , Y > , C : D { }",
    concat!(
      "fn w(\n",
      "    &self,\n",
      ") -> Aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa\n",
      "where\n",
      "    Aaaaaaaaaaaaaaaaaaaaaaaaaaa: Bbbbbbbbbbbbbbbbbbbb<X, Y> ,\n",
      "    C: D {}\n",
    ),
  ),
];

/// The tokens `text` lexes to.
fn tokens(text: &str) -> Vec<Flat> {
  lexer::lex(text)
    .unwrap_or_else(|| panic!("`{text}` does not lex"))
    .into_iter()
    .map(|(flat, _)| flat)
    .collect()
}

#[test]
fn each_case_is_laid_out_and_publishes() {
  for (item, laid_out) in CASES {
    let tokens = tokens(item);
    let text = write(&tokens, 0);
    assert_eq!(text, *laid_out, "{item}");
    assert!(publishes(&text, &tokens), "{text}");
  }
}

#[test]
fn an_item_is_indented_for_its_depth() {
  let tokens = tokens("fn f () { g () ; }");
  assert_eq!(
    write(&tokens, 2),
    "        fn f() {\n            g();\n        }\n"
  );
}

#[test]
fn a_group_past_the_deepest_is_one_line() {
  const NESTED: usize = 256;
  let tokens = tokens(&format!(
    "const N : () = {}x{} ;",
    "(".repeat(NESTED),
    ")".repeat(NESTED)
  ));
  let mut expected = String::from("const N: () = (\n");
  for level in 1..DEEPEST {
    expected.push_str(&format!("{}(\n", INDENT.repeat(level)));
  }
  let rest = NESTED - DEEPEST;
  expected.push_str(&format!(
    "{}{}x{}\n",
    INDENT.repeat(DEEPEST),
    "(".repeat(rest),
    ")".repeat(rest)
  ));
  for level in (1..DEEPEST).rev() {
    expected.push_str(&format!("{})\n", INDENT.repeat(level)));
  }
  expected.push_str(");\n");
  let text = write(&tokens, 0);
  assert_eq!(text, expected);
  assert!(publishes(&text, &tokens), "{text}");
}

#[test]
fn a_doc_attribute_is_a_comment_only_where_the_comment_lexes_back_to_it() {
  let doc = |literal: String| {
    let tokens = [
      Flat::Punct('#', false),
      Flat::Open(Delimiter::Bracket),
      Flat::Ident(String::from("doc")),
      Flat::Punct('=', false),
      Flat::Literal(literal),
      Flat::Close(Delimiter::Bracket),
      Flat::Ident(String::from("struct")),
      Flat::Ident(String::from("D")),
      Flat::Punct(';', false),
    ];
    let text = write(&tokens, 0);
    assert!(publishes(&text, &tokens), "{text}");
    text
  };
  // Each text as rustc spells a doc comment's: an apostrophe, a quote, a backslash and a tab among
  // them, and no text.
  for text in [
    "",
    " A unit's.",
    " a \"b\" \\ c",
    " a\tb",
    " caf\u{e9}",
    "!x",
  ] {
    assert_eq!(
      doc(lexer::doc_text(text)),
      format!("///{text}\nstruct D;\n")
    );
  }
  // A line feed, a control rustc refuses in a comment, and a fourth `/`.
  for text in [" a\nb", " a\r", " a\u{202e}b", "/ a"] {
    let literal = lexer::doc_text(text);
    assert_eq!(
      doc(literal.clone()),
      format!("#[doc = {literal}]\nstruct D;\n")
    );
  }
  // Literals rustc spells otherwise.
  for literal in ["\" it's\"", "r\" raw\"", "\" \\u{61}\""] {
    assert_eq!(
      doc(String::from(literal)),
      format!("#[doc = {literal}]\nstruct D;\n")
    );
  }
}
