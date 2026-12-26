use core::{any::TypeId, fmt::Debug};
use std::{borrow::ToOwned, boxed::Box, format, string::String, vec, vec::Vec};

use super::{Arguments, Fields, Input, Made, Member, Shape, Written};
use crate::{
  Failure, Holds, Kind, Output, Type, Utf8Bytes, enumeration, input, testing::in_both_kinds,
};

#[derive(Clone, Copy, Debug, PartialEq)]
enum Order {
  Newest,
  Oldest,
}

enumeration!(Order = "Order" { Newest = "NEWEST", Oldest = "OLDEST" });

#[derive(Debug)]
#[allow(dead_code, reason = "its `Debug` reads it")]
struct Range {
  from: Option<i32>,
  to: i32,
  within: Option<Box<Range>>,
}

input!(Range = "Range" { from: "from", to: "to", within: "within" });

fn text<K: Kind>(text: &'static str) -> Written<K> {
  Written::Text(text.into())
}

fn list<K: Kind>(items: impl IntoIterator<Item = Written<K>>) -> Written<K> {
  Written::List(items.into_iter().collect())
}

fn wrote<K: Kind>(fields: impl IntoIterator<Item = (&'static str, Written<K>)>) -> Fields<K> {
  let fields = fields.into_iter();
  fields
    .map(|(name, written)| (name.into(), written))
    .collect()
}

/// What `written` is read as, or what its client is told.
fn read<T: Input<K> + Debug, K: Kind>(written: Written<K>) -> String {
  match T::read(&written) {
    Ok(value) => format!("{value:?}"),
    Err(failure) => failure.message().to_owned(),
  }
}

fn a_leaf_is_read_by_what_was_written<K: Kind>() {
  assert_eq!(read::<bool, K>(Written::Bool(true)), "true");
  assert_eq!(
    read::<bool, K>(Written::Int(1)),
    "expected a Boolean, found 1"
  );
  assert_eq!(read::<i32, K>(Written::Int(-2_147_483_648)), "-2147483648");
  assert_eq!(
    read::<i32, K>(Written::Int(2_147_483_648)),
    "expected an Int, found 2147483648"
  );
  assert_eq!(
    read::<i32, K>(Written::Float(1.0)),
    "expected an Int, found 1.0"
  );
  // Every `Int` is a `Float`.
  assert_eq!(read::<f64, K>(Written::Int(2)), "2.0");
  assert_eq!(read::<f64, K>(Written::Float(2.5)), "2.5");
  assert_eq!(
    read::<f64, K>(Written::Bool(true)),
    "expected a Float, found true"
  );
  assert_eq!(read::<Utf8Bytes, K>(text("tea")), r#""tea""#);
  assert_eq!(read::<String, K>(text("tea")), r#""tea""#);
  // An enum's value is no text, whatever it looks like.
  assert_eq!(
    read::<String, K>(Written::Enum("NEWEST".into())),
    "expected a String, found NEWEST"
  );
}

fn a_null_is_read_where_it_may_stand<K: Kind>() {
  assert_eq!(read::<Option<i32>, K>(Written::Null), "None");
  assert_eq!(read::<Option<i32>, K>(Written::Int(3)), "Some(3)");
  assert_eq!(
    read::<Option<i32>, K>(text("x")),
    "expected an Int, found a String"
  );
  assert_eq!(read::<i32, K>(Written::Null), "expected an Int, found null");
  assert_eq!(read::<Box<Option<Box<i32>>>, K>(Written::Int(3)), "Some(3)");
}

fn a_list_says_which_item_is_wrong<K: Kind>() {
  let numbers = |third| list([Written::Int(1), Written::Int(2), third]);
  assert_eq!(read::<Vec<i32>, K>(numbers(Written::Int(3))), "[1, 2, 3]");
  assert_eq!(
    read::<Vec<i32>, K>(numbers(Written::Null)),
    "`2`: expected an Int, found null"
  );
  assert_eq!(
    read::<Vec<Option<i32>>, K>(numbers(Written::Null)),
    "[Some(1), Some(2), None]"
  );
  assert_eq!(
    read::<Vec<Vec<i32>>, K>(list([numbers(text("x"))])),
    "`0`: `2`: expected an Int, found a String"
  );
  assert_eq!(read::<Vec<i32>, K>(list([])), "[]");
  // Whoever reads a request makes a list of a single value, where the schema has it so.
  assert_eq!(
    read::<Vec<i32>, K>(Written::Int(1)),
    "expected a list, found 1"
  );
}

fn an_object_says_where_it_is_wrong<K: Kind>() {
  let range = |within| Written::Object(wrote([("to", Written::Int(4)), ("within", within)]));
  assert_eq!(
    read::<Range, K>(range(Written::Null)),
    "Range { from: None, to: 4, within: None }"
  );
  let inner = Written::Object(wrote([("to", text("x"))]));
  assert_eq!(
    read::<Range, K>(range(inner)),
    "`within`: `to`: expected an Int, found a String"
  );
  assert_eq!(
    read::<Range, K>(range(list([]))),
    "`within`: expected an object, found a list"
  );
  assert_eq!(
    read::<Range, K>(Written::Object(wrote([]))),
    "`to`: expected an Int, found null"
  );
}

fn an_enum_goes_both_ways<K: Kind>() {
  assert_eq!(read::<Order, K>(Written::Enum("OLDEST".into())), "Oldest");
  assert_eq!(
    read::<Order, K>(Written::Enum("RANDOM".into())),
    "expected a value of `Order`, found RANDOM"
  );
  assert_eq!(
    read::<Order, K>(text("OLDEST")),
    "expected a value of `Order`, found a String"
  );
  assert_eq!(
    format!("{:?}", Output::<K>::into_value(Order::Newest)),
    r#"Enum("NEWEST")"#
  );
  assert_eq!(<Order as Input<K>>::describe().to_string(), "Order!");
  assert_eq!(
    <Order as Output<K>>::describe(),
    <Order as Input<K>>::describe()
  );
}

fn an_enum_in_a_list_is_seen_in_its_place<K: Holds<Vec<Order>>>() {
  let value = Output::<K>::into_value(vec![Order::Oldest, Order::Newest]);
  assert_eq!(
    format!("{value:?}"),
    r#"List([Enum("OLDEST"), Enum("NEWEST")])"#
  );
}

/// The handle of a file, as a server makes one of an upload.
#[derive(Clone, Copy, Debug, PartialEq)]
struct Upload(u8);

impl<K: Kind> Input<K> for Upload {
  fn describe() -> Type {
    Type::Named("Upload")
  }

  fn read(written: &Written<K>) -> Result<Self, Failure> {
    let upload = match written {
      Written::Own(own) => own.get().copied(),
      _ => None,
    };
    upload.ok_or_else(|| written.mismatch("a file"))
  }
}

fn what_a_transport_made_is_read_as_that<K: Holds<Upload> + Holds<u8>>() {
  let upload = Written::<K>::own(Upload(7));
  assert_eq!(format!("{upload:?}"), "Own(Own { .. })");
  // A clone is the same one.
  assert_eq!(read::<Upload, K>(upload.clone()), "Upload(7)");
  assert_eq!(
    read::<Upload, K>(Written::own(7_u8)),
    "expected a file, found something else"
  );
  assert_eq!(
    read::<Vec<Upload>, K>(list([upload, text("x")])),
    "`1`: expected a file, found a String"
  );
}

/// The members of an object, as a schema writes them.
fn members<K: Kind>(shape: &Shape<K>) -> Vec<String> {
  let Made::Object(members) = &shape.made else {
    panic!("no object: {}", shape.name);
  };
  let line = |member: &Member<K>| format!("{}: {}", member.name, member.ty);
  members.iter().map(line).collect()
}

fn a_shape_can_hold_itself<K: Kind>() {
  let shape = <Range as Input<K>>::shape();
  assert!(shape.name.ends_with("Range"), "{}", shape.name);
  assert_eq!(members(&shape), ["from: Int", "to: Int!", "within: Range"]);
  let Made::Object(within) = shape.made else {
    unreachable!()
  };
  assert_eq!(
    members(&(within[2].shape)()),
    ["from: Int", "to: Int!", "within: Range"]
  );
}

fn a_shape_is_that_of_what_is_inside<K: Kind>() {
  let Made::Enum(values) = <Option<Vec<Box<Order>>> as Input<K>>::shape().made else {
    panic!("an enum");
  };
  assert_eq!(values, ["NEWEST", "OLDEST"]);
  let shape = <Vec<i32> as Input<K>>::shape();
  assert_eq!(shape.of, TypeId::of::<i32>());
  assert!(matches!(shape.made, Made::Leaf));
  assert!((shape.reads)(&Written::Int(1)).is_ok() && (shape.reads)(&text("x")).is_err());
}

fn a_name_that_nothing_takes_is_refused<K: Kind>() {
  let told = |fields: Fields<K>| {
    let refused = fields.only(&["first", "after"]);
    refused.err().map(|failure| failure.message().to_owned())
  };
  let one = || Written::Int(1);
  assert_eq!(told(wrote([])), None);
  assert_eq!(
    told(wrote([("after", Written::Null), ("first", one())])),
    None
  );
  let unknown = Some("unknown name `frist`".to_owned());
  assert_eq!(told(wrote([("first", one()), ("frist", one())])), unknown);
  let twice = Some("`first` is written twice".to_owned());
  assert_eq!(
    told(wrote([
      ("first", one()),
      ("after", one()),
      ("first", one())
    ])),
    twice
  );
  // What the macros write asks it, at any depth. A field without arguments takes no name.
  let range = |fields: Vec<_>| Written::Object(wrote(fields));
  let inner = range(vec![("to", one()), ("frm", one())]);
  assert_eq!(read::<Range, K>(inner.clone()), "unknown name `frm`");
  let outer = range(vec![("to", one()), ("within", inner)]);
  assert_eq!(read::<Range, K>(outer), "`within`: unknown name `frm`");
  let refused = <() as Arguments<K>>::read(&wrote([("first", one())])).unwrap_err();
  assert_eq!(refused.message(), "unknown name `first`");
}

fn what_was_written_is_walked_in_its_order<K: Kind>() {
  let fields = wrote::<K>([("to", Written::Int(4)), ("from", Written::Null)]);
  let mut walk = fields.iter();
  assert_eq!(walk.len(), 2);
  assert!(matches!(walk.next(), Some(("to", Written::Int(4)))));
  assert!(matches!(walk.next(), Some(("from", Written::Null))));
  assert!(walk.next().is_none());
}

fn a_field_without_arguments_has_none<K: Kind>() {
  assert!(<() as Arguments<K>>::describe().is_empty());
  assert_eq!(<() as Arguments<K>>::read(&wrote([])).unwrap(), ());
}

const _: () = {
  assert!(super::__has_unique_names(&[]));
  assert!(super::__has_unique_names(&["a"]));
  assert!(super::__has_unique_names(&["a", "b", "ab", "ba", ""]));
  assert!(!super::__has_unique_names(&["a", "a"]));
  assert!(!super::__has_unique_names(&["a", "b", "a"]));
  assert!(!super::__has_unique_names(&["a", "b", "c", "b"]));
  assert!(!super::__has_unique_names(&["", ""]));
};

#[test]
fn unique_name_check_matches_exact_text() {
  assert!(super::__has_unique_names(&[]));
  assert!(super::__has_unique_names(&["a"]));
  assert!(super::__has_unique_names(&["a", "b", "ab", "ba", ""]));
  assert!(!super::__has_unique_names(&["a", "a"]));
  assert!(!super::__has_unique_names(&["a", "b", "a"]));
  assert!(!super::__has_unique_names(&["a", "b", "c", "b"]));
  assert!(!super::__has_unique_names(&["", ""]));
}

in_both_kinds! {
  a_leaf_is_read_by_what_was_written,
  a_null_is_read_where_it_may_stand,
  a_list_says_which_item_is_wrong,
  an_object_says_where_it_is_wrong,
  an_enum_goes_both_ways,
  an_enum_in_a_list_is_seen_in_its_place,
  what_a_transport_made_is_read_as_that,
  a_shape_can_hold_itself,
  a_shape_is_that_of_what_is_inside,
  a_name_that_nothing_takes_is_refused,
  what_was_written_is_walked_in_its_order,
  a_field_without_arguments_has_none,
}
