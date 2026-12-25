use std::{
  collections::{BTreeMap, HashMap},
  num::NonZero,
};

use packvec::Utf8Bytes;
use smear_codegen_fixture::{
  Inline,
  routes::routes::{Buf, Forms, Node, Opts, Page, Query, String as SchemaString, u8 as SchemaU8},
};

#[test]
fn each_form_of_a_route_names_the_type_it_was_written_for() {
  let forms = Forms::new(
    vec![1, 2],
    BTreeMap::from([(String::from("a"), NonZero::<u8>::MIN)]),
    String::from("text"),
    3,
    String::from("label"),
    vec![4],
  );
  let position: &[u8] = forms.position();
  assert_eq!(position, &[1, 2]);
  assert_eq!(forms.nested().len(), 1);
  let schema: &str = forms.schema();
  assert_eq!(schema, "text");
  let octet: u8 = forms.octet();
  assert_eq!(octet, 3);
  assert_eq!(forms.label(), "label");
  let bag: &[u8] = forms.bag();
  assert_eq!(bag, &[4]);

  let opts = Opts::new();
  assert_eq!(opts.name(), "x");
}

#[test]
fn a_parameter_named_as_a_primitive_is_the_parameter() {
  let buf: Buf<&str> = Buf::new(vec!["a"]);
  let payload: &Vec<&str> = buf.payload();
  assert_eq!(payload.as_slice(), &["a"]);
}

#[test]
fn a_cycle_through_an_inline_route_is_boxed() {
  let leaf = Node::new(1);
  let node = Node::new(2).with_next(Box::new(Inline(leaf)));
  assert_eq!(node.next().expect("a node").0.id(), 1);
}

#[test]
fn maps_of_two_and_three_arguments_share_one_identity_impl() {
  let query = Query::new(
    SchemaU8::new(1),
    SchemaString::new(2),
    Page::new(HashMap::from([(Utf8Bytes::from_static("k"), Some(1))])),
    Page::new(HashMap::from([(Utf8Bytes::from_static("k"), 1)])),
  );
  assert_eq!(query.byte().n(), 1);
  assert_eq!(query.word().n(), 2);
  assert_eq!(query.two().first().len(), 1);
  assert_eq!(query.three().first().len(), 1);
}
