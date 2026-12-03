//! The canonical form, checked against what graphql-js's `print` writes for the same literals.
//!
//! # Where the expectations come from
//!
//! graphql-js's `printer` and `printString`: `[a, b]`, `{a: 1}`, and the escape table that writes
//! `\b` `\t` `\n` `\f` `\r` `\"` `\\` short and every other C0 and C1 control as an upper-case
//! `\u00XX`. Every backslash a GraphQL spelling below needs is written `\u{5c}`, so that no escape
//! is read by Rust before the decoder reads it.
//!
//! The literal a default is kept as is checked here too, against the same print: its text, its
//! nodes and the measure that sizes them.

use std::{borrow::Cow, format, string::String, vec, vec::Vec};

use smear_parser::{
  graphql::{
    ast::{
      ConstInputValue, ConstList, InputObjectTypeDefinition, Nested, TypeDefinition,
      TypeSystemDefinition, TypeSystemDefinitionOrExtension, TypeSystemDocument,
    },
    error::ErrorData,
  },
  lexer::SyntaxErrorKind,
};
use tokora::{Parse as _, Parser, SimpleSpan};

use super::{
  super::{
    GraphQL, GraphqlErrors, GraphqlLexer, MAX_CONST_VALUE_DEPTH, MAX_TEXT_BYTES,
    type_system_document,
  },
  Measure, Unprinted, canonical, escape, literal, literal_fits,
};
use crate::schema::{ConstKind, DefaultNode, DefaultValue, Range32};

/// The default of `input I { f: T = <literal> }`, printed, after checking the measure agrees.
fn printed(literal: &str) -> String {
  let sdl = format!("input I {{ f: T = {literal} }}");
  let document = Parser::with_parser::<
    GraphqlLexer<'_, str>,
    TypeSystemDocument<&str>,
    GraphqlErrors<&str>,
    _,
    GraphQL,
  >(type_system_document)
  .parse_str(&sdl)
  .unwrap_or_else(|errors| panic!("`{sdl}` parses: {errors:?}"));
  let default = default_of(document.definitions()).expect("the document declares a default");

  let mut measure = Measure::default();
  canonical(default, &mut measure).expect("the literal prints");
  let mut out = String::new();
  canonical(default, &mut out).expect("the literal prints");
  assert_eq!(
    measure.bytes,
    out.len(),
    "the measure of `{literal}` is not what was written"
  );
  out
}

/// The one input field's default, out of a document holding one input object.
fn default_of<S>(
  definitions: &[TypeSystemDefinitionOrExtension<S>],
) -> Option<&ConstInputValue<S>> {
  let [TypeSystemDefinitionOrExtension::Definition(described)] = definitions else {
    return None;
  };
  let TypeSystemDefinition::Type(TypeDefinition::InputObject(input)) = described.node() else {
    return None;
  };
  input_default(input)
}

fn input_default<S>(input: &InputObjectTypeDefinition<S>) -> Option<&ConstInputValue<S>> {
  let [field] = input.fields_definition()?.input_value_definitions() else {
    return None;
  };
  Some(field.default_value()?.value())
}

#[test]
fn a_leaf_prints_as_written() {
  for (literal, expected) in [
    ("null", "null"),
    ("true", "true"),
    ("false", "false"),
    ("10", "10"),
    ("-3", "-3"),
    ("0", "0"),
    // A float keeps its lexeme: graphql-js would coerce `1.0` to `1` first, and this prints the
    // literal rather than a coerced value.
    ("1.0", "1.0"),
    ("1.5e3", "1.5e3"),
    ("-0.25E-2", "-0.25E-2"),
    ("ENUM_MEMBER", "ENUM_MEMBER"),
  ] {
    assert_eq!(printed(literal), expected, "`{literal}`");
  }
}

#[test]
fn a_string_prints_quoted_with_its_escapes_normalised() {
  for (literal, expected) in [
    ("\"plain\"", "\"plain\""),
    ("\"\"", "\"\""),
    // The short forms graphql-js writes, whatever escape the source used.
    (
      "\"\u{5c}b\u{5c}f\u{5c}n\u{5c}r\u{5c}t\"",
      "\"\\b\\f\\n\\r\\t\"",
    ),
    ("\"a\u{5c}\"b\u{5c}\u{5c}c\"", "\"a\\\"b\\\\c\""),
    // `/` is left alone, so `\/` prints as the character it names.
    ("\"a\u{5c}/b\"", "\"a/b\""),
    // A fixed-width or braced escape of an ordinary character prints the character.
    ("\"\u{5c}u0041\u{5c}u{e9}\"", "\"A\u{e9}\""),
    ("\"\u{5c}uD83D\u{5c}uDE00\"", "\"\u{1f600}\""),
    // The controls graphql-js spells as `\u00XX`, upper case, and the first character it does not.
    (
      "\"\u{5c}u0001\u{5c}u001F\u{5c}u007f\u{5c}u0080\u{5c}u009F\u{5c}u00A0\"",
      "\"\\u0001\\u001F\\u007F\\u0080\\u009F\u{a0}\"",
    ),
  ] {
    assert_eq!(printed(literal), expected, "`{literal}`");
  }
}

/// A block string prints as the quoted string its value is, which is what graphql-js prints too.
#[test]
fn a_block_string_prints_as_a_quoted_one() {
  assert_eq!(
    printed("\"\"\"\n    line one\n      \"quoted\"\n    \"\"\""),
    "\"line one\\n  \\\"quoted\\\"\""
  );
  assert_eq!(printed("\"\"\"\"\"\""), "\"\"");
  assert_eq!(
    printed("\"\"\"a \u{5c}\"\"\" b\"\"\""),
    "\"a \\\"\\\"\\\" b\""
  );
}

#[test]
fn a_container_prints_in_print_form() {
  for (literal, expected) in [
    ("[]", "[]"),
    ("[1,2 , 3]", "[1, 2, 3]"),
    ("[[1], [], [\"a\"]]", "[[1], [], [\"a\"]]"),
    ("{}", "{}"),
    ("{a:1,b:{c:[true, null]}}", "{a: 1, b: {c: [true, null]}}"),
    ("[{x: RED}, {y: \"\u{5c}n\"}]", "[{x: RED}, {y: \"\\n\"}]"),
  ] {
    assert_eq!(printed(literal), expected, "`{literal}`");
  }
}

/// Printing a printed value gives it back: the form is a fixed point, which is what lets the
/// introspection door hand a server's `defaultValue` to the builder and get the same text out.
#[test]
fn printing_is_idempotent() {
  for literal in [
    "{a:1,b:{c:[true, null]}}",
    "\"\"\"\n  x\n  y\n\"\"\"",
    "\"\u{5c}u0001 \u{5c}t \u{5c}/ \u{5c}u{1F600}\"",
    "[ENUM, -1.5e3, \"\"]",
  ] {
    let once = printed(literal);
    assert_eq!(printed(&once), once, "`{literal}` printed as `{once}`");
  }
}

/// `escape` between two quotes is `printString`, character for character.
#[test]
fn escaping_is_print_string() {
  fn quote(text: &str, out: &mut String) {
    out.push('"');
    escape(text, out);
    out.push('"');
  }

  let mut out = String::new();
  quote("a\"b\\c\u{1}\u{7f}\u{9f}\u{a0}/\u{1f600}\n", &mut out);
  assert_eq!(
    out,
    "\"a\\\"b\\\\c\\u0001\\u007F\\u009F\u{a0}/\u{1f600}\\n\""
  );

  let mut out = String::new();
  quote("", &mut out);
  assert_eq!(out, "\"\"");
}

/// `depth` lists, each the one item of the one around it, the innermost empty.
fn nested(depth: usize) -> ConstInputValue<&'static str> {
  let span = SimpleSpan::const_new(0, 0);
  let mut value = ConstInputValue::List(ConstList::new(span, Nested::new(vec![])));
  for _ in 1..depth {
    value = ConstInputValue::List(ConstList::new(span, Nested::new(vec![value])));
  }
  value
}

/// The walk stops where `const_value` stops, and prints nothing past it.
#[test]
fn a_literal_past_the_ceiling_has_no_canonical_text() {
  let mut out = String::new();
  canonical(&nested(MAX_CONST_VALUE_DEPTH), &mut out).expect("the ceiling itself prints");
  assert_eq!(out.len(), 2 * MAX_CONST_VALUE_DEPTH);
  assert!(out.starts_with("[[") && out.ends_with("]]"));

  let mut measure = Measure::default();
  assert!(matches!(
    canonical(&nested(MAX_CONST_VALUE_DEPTH + 1), &mut measure),
    Err(Unprinted::TooDeep)
  ));
}

/// A string that is no text never reaches the printer from a parse: the byte lexer refuses the
/// literal (smear#246), so the document does not parse and there is no default to print.
///
/// `Unprinted::Unreadable` stays, as the text arena's admission rule rather than a reading the
/// parse leaves open.
#[test]
fn a_string_that_is_not_utf8_does_not_parse() {
  let sdl: &[u8] = b"input I { f: T = [\"ok\", \"\xff\"] }";
  let Err(errors) = Parser::with_parser::<
    GraphqlLexer<'_, [u8]>,
    TypeSystemDocument<&[u8]>,
    GraphqlErrors<&[u8]>,
    _,
    GraphQL,
  >(type_system_document)
  .parse(sdl) else {
    panic!("the byte lexer refuses a string literal that is not UTF-8");
  };

  let literal = SimpleSpan::new(24, 27);
  assert_eq!(&sdl[literal.start()..literal.end()], b"\"\xff\"");
  assert!(
    errors.iter().any(|error| error.span() == literal
      && matches!(
        error.data(),
        ErrorData::Lexical(SyntaxErrorKind::InvalidUtf8)
      )),
    "the refusal is the lexer's, at the literal that is not text: {errors:?}"
  );
}

// ---------------------------------------------------------------------------------------------
// the literal a default is kept as
// ---------------------------------------------------------------------------------------------

/// The default of `input I { f: T = <written> }`, kept as its literal, after checking that the
/// literal's canonical text is the printed one and that the measure sized it exactly.
fn kept(written: &str) -> DefaultValue {
  let sdl = format!("input I {{ f: T = {written} }}");
  let document = Parser::with_parser::<
    GraphqlLexer<'_, str>,
    TypeSystemDocument<&str>,
    GraphqlErrors<&str>,
    _,
    GraphQL,
  >(type_system_document)
  .parse_str(&sdl)
  .unwrap_or_else(|errors| panic!("`{sdl}` parses: {errors:?}"));
  let default = default_of(document.definitions()).expect("the document declares a default");

  let mut measure = Measure::default();
  canonical(default, &mut measure).expect("the literal prints");
  let tree = literal(default, &measure).expect("the literal is kept");
  assert_eq!(
    tree.nodes.len() + 1,
    measure.nodes,
    "`{written}`: one node per value the measure counted, the root inline"
  );
  assert_eq!(
    tree.text.len(),
    measure.bytes + measure.values,
    "`{written}`: the text the measure sized"
  );
  assert_eq!(
    &tree.text[..measure.bytes],
    printed(written),
    "`{written}`: the canonical text is the arena's"
  );
  tree
}

/// A node and everything under it: `Kind(text)` for a scalar, `Kind(children)` for a list or an
/// object, and an object's children prefixed with their names.
fn render(node: DefaultNode<'_>) -> String {
  let name = node
    .name()
    .map_or_else(String::new, |name| format!("{name}: "));
  match node.kind() {
    ConstKind::List | ConstKind::Object => {
      let children: Vec<String> = node.children().map(render).collect();
      format!("{name}{:?}({})", node.kind(), children.join(", "))
    }
    kind => format!("{name}{kind:?}({:?})", node.text()),
  }
}

/// A default is kept as its literal: one node per value, each scalar's text, and each object
/// field's name on its value, in the order the default wrote them.
#[test]
fn a_default_is_kept_as_its_literal() {
  for (written, expected) in [
    ("null", r#"Null("null")"#),
    ("true", r#"Boolean("true")"#),
    ("false", r#"Boolean("false")"#),
    ("-3", r#"Int("-3")"#),
    // A float keeps its lexeme, as the canonical text does.
    ("1.0", r#"Float("1.0")"#),
    ("-0.25E-2", r#"Float("-0.25E-2")"#),
    ("RED", r#"Enum("RED")"#),
    ("[]", "List()"),
    ("{}", "Object()"),
    ("[1, [2], []]", r#"List(Int("1"), List(Int("2")), List())"#),
    (
      "{b:{c:[true, null]}, a:1}",
      r#"Object(b: Object(c: List(Boolean("true"), Null("null"))), a: Int("1"))"#,
    ),
  ] {
    assert_eq!(render(kept(written).root()), expected, "`{written}`");
  }
}

/// A list's or an object's text is its canonical text, whatever spacing the default used, and only
/// an object's children carry a name.
#[test]
fn a_container_s_text_is_its_canonical_text() {
  let tree = kept("{ a : [ 1 , \"x\" ] , b : { } }");
  let root = tree.root();
  assert_eq!(root.text(), "{a: [1, \"x\"], b: {}}");
  assert_eq!(root.name(), None, "the root is no field's value");

  let mut fields = root.children();
  assert_eq!(fields.len(), 2);
  let a = fields.next().expect("a");
  assert_eq!((a.name(), a.text()), (Some("a"), "[1, \"x\"]"));
  let b = fields.next().expect("b");
  assert_eq!((b.name(), b.text()), (Some("b"), "{}"));
  assert!(fields.next().is_none());

  let items: Vec<(Option<&str>, &str)> = a
    .children()
    .map(|item| (item.name(), item.text()))
    .collect();
  assert_eq!(
    items,
    [(None, "1"), (None, "x")],
    "a list's items are no field's values"
  );
}

/// A string's node holds its value, decoded once at build, where every other node holds its
/// canonical spelling: the values follow the canonical text, which spells the same strings quoted
/// and escaped.
#[test]
fn a_string_node_holds_its_value() {
  for (written, value) in [
    ("\"plain\"", "plain"),
    ("\"\"", ""),
    (
      "\"a\u{5c}nb\u{5c}t\u{5c}\"c\u{5c}u0041\u{5c}/\"",
      "a\nb\t\"cA/",
    ),
    ("\"\u{5c}uD83D\u{5c}uDE00\"", "\u{1f600}"),
    // A block string is its `BlockStringValue`: the common indentation and the blank first and
    // last lines are gone.
    (
      "\"\"\"\n    line one\n      \"quoted\"\n    \"\"\"",
      "line one\n  \"quoted\"",
    ),
  ] {
    let tree = kept(written);
    assert_eq!(tree.root().kind(), ConstKind::String, "`{written}`");
    assert_eq!(tree.root().text(), value, "`{written}`");
  }

  let tree = kept("{a: [\"x\u{5c}ny\", \"z\"]}");
  let values: Vec<&str> = tree
    .root()
    .children()
    .flat_map(|field| field.children())
    .map(|item| item.text())
    .collect();
  assert_eq!(values, ["x\ny", "z"]);
  assert_eq!(
    &*tree.text, "{a: [\"x\\ny\", \"z\"]}x\nyz",
    "the canonical text, then each string's value in print order"
  );
}

/// The table is flat: the root inline, each list's or object's children one run of the table
/// after it, and every node of the table the child of exactly one container, so a walk over the
/// children only moves forward and reaches each node once.
#[test]
fn every_node_is_one_container_s_child() {
  let tree = kept("[[1, 2], {a: [3], b: {}}, 4, []]");
  let mut parents = vec![0usize; tree.nodes.len()];
  let mut claim = |children: Range32| {
    assert!(children.end() as usize <= tree.nodes.len());
    for parent in &mut parents[children.start() as usize..children.end() as usize] {
      *parent += 1;
    }
  };
  claim(tree.children);
  for (index, node) in tree.nodes.iter().enumerate() {
    if !node.children.is_empty() {
      assert!(
        node.children.start() as usize > index,
        "node {index}'s children come after it"
      );
    }
    claim(node.children);
  }
  assert!(parents.iter().all(|&count| count == 1), "{parents:?}");
}

/// `null`, `true`, `false`, `[]` and `{}` keep a static text and no node table, so the commonest
/// defaults, six of the seven built-in ones among them, allocate nothing; every other scalar keeps
/// one allocation, its text, and no table; a list or an object with anything in it keeps a table.
#[test]
fn a_scalar_default_keeps_no_table_and_a_fixed_one_no_allocation() {
  for written in ["null", "true", "false", "[]", "{}"] {
    let tree = kept(written);
    assert!(
      matches!(tree.text, Cow::Borrowed(_)),
      "`{written}` keeps a static text"
    );
    assert!(tree.nodes.is_empty(), "`{written}` keeps no table");
  }
  for written in ["-3", "1.5e3", "RED", "\"plain\"", "\"a\u{5c}nb\""] {
    let tree = kept(written);
    assert!(
      matches!(tree.text, Cow::Owned(_)),
      "`{written}` keeps its own text"
    );
    assert!(tree.nodes.is_empty(), "`{written}` keeps no table");
  }
  for written in ["[1]", "{a: null}"] {
    assert_eq!(kept(written).nodes.len(), 1, "`{written}`");
  }
}

/// A literal at the depth ceiling is kept, one node a level, by a walk with no native frame per
/// level.
#[test]
fn a_literal_at_the_ceiling_is_kept_one_node_a_level() {
  let deep = nested(MAX_CONST_VALUE_DEPTH);
  let mut measure = Measure::default();
  canonical(&deep, &mut measure).expect("the ceiling itself prints");
  let tree = literal(&deep, &measure).expect("and is kept");
  assert_eq!(tree.nodes.len() + 1, MAX_CONST_VALUE_DEPTH);

  let mut node = tree.root();
  let mut levels = 1;
  while let Some(item) = node.children().next() {
    node = item;
    levels += 1;
  }
  assert_eq!(levels, MAX_CONST_VALUE_DEPTH);
  assert_eq!(node.text(), "[]");
}

/// A measure is refused when the literal's text would be longer than the ceiling, or than one
/// allocation can hold on this target, or when its node table would be: before anything is
/// reserved.
#[test]
fn a_literal_that_does_not_fit_is_refused_by_its_measure() {
  let fits = |bytes, nodes, values| {
    literal_fits(
      &Measure {
        bytes,
        nodes,
        values,
      },
      MAX_TEXT_BYTES,
    )
  };
  // The text ceiling binds where one allocation can hold more than a `u32` addresses, and one
  // allocation binds where it stops sooner: at `isize::MAX`, on a 32-bit target.
  let bound = (MAX_TEXT_BYTES as usize).min(isize::MAX as usize);
  assert!(fits(bound, 1, 0), "exactly at the bound");
  assert!(!fits(bound, 1, 1), "one byte past it");
  assert!(!fits(usize::MAX, 1, 1), "a length past what `usize` holds");
  assert!(
    !fits(1, usize::MAX / 2, 0),
    "a node table past what one allocation holds"
  );

  // A string default of a little over 1 GiB: its canonical text and its value are each well
  // inside the ceiling, and together inside it too, but past what one allocation holds on a 32-bit
  // target, where that stops at `isize::MAX`.
  let half = (1 << 30) + 1;
  assert_eq!(fits(half + 2, 1, half), cfg!(target_pointer_width = "64"));
}

/// A literal handed a measure that is not its own is not kept, on every path: the ranges it would
/// hold are where the measure says, not where the print put the text.
#[test]
fn a_literal_its_measure_does_not_describe_is_not_kept() {
  for value in [nested(1), nested(2)] {
    let mut measure = Measure::default();
    canonical(&value, &mut measure).expect("it prints");
    assert!(
      literal(&value, &measure).is_some(),
      "the control: its own measure keeps it"
    );
    let short = Measure {
      bytes: measure.bytes - 1,
      nodes: measure.nodes,
      values: measure.values,
    };
    assert!(
      literal(&value, &short).is_none(),
      "a measure shorter than the canonical text, at depth {}",
      measure.nodes
    );
  }
}
