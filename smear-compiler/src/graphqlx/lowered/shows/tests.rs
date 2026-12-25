//! Which type parameters show the `!` of their arguments.

use std::{format, string::String, vec::Vec};

use super::Shows;
use crate::graphqlx::{
  Layout, Limits, Namespace, Options, Package, SourceFile, Tier, TypeParam, analyze,
};

/// Whether each type parameter of the definition `name` of `text`, the root package's one file
/// beside a query root, shows.
fn shown(text: &str, name: &str) -> Vec<bool> {
  let text = format!("type Query {{ ok: Int }}\n{text}");
  let root: Package<&str> = Package::new("app", Layout::Flat, Tier::Std)
    .with_files([SourceFile::new("schema.graphqlx", text.as_str())]);
  let analysis = analyze(&root, &[], &Limits::new(), &Options::new());
  assert!(analysis.is_ok(), "{text}: {:?}", analysis.diagnostics());
  let model = analysis.model();
  let def = model
    .lookup(Namespace::Type, format!("^::app::{name}"))
    .unwrap_or_else(|| panic!("`{name}` is not declared"));
  let shows = Shows::of(model);
  model
    .def(def)
    .type_params()
    .map(|param: TypeParam<'_>| shows.shows(def, param.index()))
    .collect()
}

/// A parameter that a definition reads itself shows where it stands without its `!`, and where
/// nothing reads it.
#[test]
fn a_parameter_shows_where_it_stands_bare() {
  for (text, name, expected) in [
    ("type Page<T> { items: [T!]! }", "Page", &[false][..]),
    ("type Box<T> { v: T }", "Box", &[true]),
    ("type Many<T> { v: [T]! }", "Many", &[true]),
    ("type Both<T> { v: T w: T! }", "Both", &[true]),
    ("type Asked<T> { f(x: T): Int }", "Asked", &[true]),
    ("type Asked<T> { f(x: T!): Int }", "Asked", &[false]),
    ("input In<T> { x: T! }", "In", &[false]),
    ("type Marker<T> { x: Int }", "Marker", &[true]),
    ("type Pair<A, B> { a: A b: B! }", "Pair", &[true, false]),
    ("scalar Ref<T>", "Ref", &[true]),
    ("scalar Bag<T> @set", "Bag", &[false]),
    ("scalar Dict<K, V> @map", "Dict", &[false, true]),
  ] {
    assert_eq!(shown(text, name), expected, "{text}");
  }
}

/// A bare parameter handed on is read, and shows, as what it is handed to is and does. One handed
/// on with its `!` is read, and does not show for it.
#[test]
fn a_parameter_handed_on_is_what_it_is_handed_to() {
  let page = "type Page<T> { items: [T!]! }";
  let boxed = "type Box<T> { v: T }";
  let dict = "scalar Dict<K, V> @map";
  for (text, name, expected) in [
    (
      format!("{page} type Outer<T> {{ p: Page<T> }}"),
      "Outer",
      &[false][..],
    ),
    (
      format!("{page} type Outer<T> {{ p: Page<[T]> }}"),
      "Outer",
      &[true],
    ),
    (
      format!("{boxed} type Outer<T> {{ p: [Box<T>] }}"),
      "Outer",
      &[true],
    ),
    (
      format!("{boxed} type Outer<T> {{ p: Box<T!> }}"),
      "Outer",
      &[false],
    ),
    (
      format!("{boxed} {page} type Outer<T> {{ p: Page<Box<T>> }}"),
      "Outer",
      &[true],
    ),
    (
      format!("{dict} type Outer<T> where T: MapKey {{ p: Dict<T, Int> }}"),
      "Outer",
      &[false],
    ),
    (
      format!("{dict} type Outer<T> {{ p: Dict<Int, T> }}"),
      "Outer",
      &[true],
    ),
    (
      String::from("interface Edge<T> { n: T! } type Outer<T> implements Edge<T> { n: T! }"),
      "Outer",
      &[false],
    ),
    (
      String::from("interface Slot<T> { n: T } type Outer<T> implements Slot<T> { n: T! }"),
      "Outer",
      &[true],
    ),
  ] {
    assert_eq!(shown(&text, name), expected, "{text}");
  }
}

/// What a cycle of definitions hands around is decided for all of it at once.
#[test]
fn a_cycle_is_read_as_a_whole() {
  let turn = "type A<T> { b: B<T> } type B<T>";
  for (text, name, expected) in [
    // Nothing on the way reads it.
    (
      String::from("type Loop<T> { next: Loop<T> }"),
      "Loop",
      &[true][..],
    ),
    (format!("{turn} {{ a: A<T> v: T! }}"), "A", &[false]),
    (format!("{turn} {{ a: A<T> v: T! }}"), "B", &[false]),
    (format!("{turn} {{ a: A<T> v: T }}"), "A", &[true]),
    (format!("{turn} {{ a: A<T> v: T }}"), "B", &[true]),
    (
      String::from("type Swap<X, Y> { s: Swap<Y, X> x: X! y: Y! }"),
      "Swap",
      &[false, false],
    ),
    (
      String::from("type Swap<X, Y> { s: Swap<Y, X> x: X y: Y! }"),
      "Swap",
      &[true, true],
    ),
  ] {
    assert_eq!(shown(&text, name), expected, "{text}");
  }
}

/// A union's member is never null, so one that is a parameter does not show, nor does a parameter
/// handed on to it alone. One that a list holds does.
#[test]
fn a_member_of_a_union_does_not_show() {
  let either = "union Either<A, B> = A | B";
  for (text, name, expected) in [
    (String::from(either), "Either", &[false, false][..]),
    (
      format!("{either} type Outer<T> {{ e: Either<T, Int> }}"),
      "Outer",
      &[false],
    ),
    (
      format!("{either} type Outer<T> {{ e: Either<[T], Int> }}"),
      "Outer",
      &[true],
    ),
    (String::from("union Many<T> = [T!] | Int"), "Many", &[false]),
    (String::from("union Many<T> = [T] | Int"), "Many", &[true]),
  ] {
    assert_eq!(shown(&text, name), expected, "{text}");
  }
}
