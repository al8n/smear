use std::sync::Arc;

use ::fulmar::proto::h1::Item;
use graphql_proto::json::DEFAULT_MAX_DEPTH;

use super::decode;
use crate::{
  RequestHead,
  fulmar::respond::H1,
  http::decode::NotWellFormed,
  request::{Decoded, Variables},
};

fn head() -> Arc<RequestHead> {
  let mut h1 = H1::new();
  let mut items = h1.handle(b"GET / HTTP/1.1\r\nHost: x\r\n\r\n");
  let Some(Item::Head { view, .. }) = items.next().unwrap() else {
    panic!("no head");
  };
  Arc::new(RequestHead::keep(&view))
}

fn read(target: &str) -> Result<Decoded, NotWellFormed> {
  decode(target, DEFAULT_MAX_DEPTH, head())
}

#[test]
fn a_space_has_two_spellings() {
  for target in [
    "/graphql?query=%7B%20hello%20%7D",
    "/graphql?query=%7b+hello+%7d",
    "?query=%7B+hello+%7D&x=1&&y",
    "/graphql?%71uery=%7B+hello+%7D",
  ] {
    assert_eq!(read(target).unwrap().query, "{ hello }", "{target}");
  }
}

#[test]
fn an_empty_optional_parameter_is_absent() {
  let decoded = read("/graphql?query=q&variables=&operationName=&extensions=").unwrap();
  assert_eq!(decoded.operation_name, None);
  assert!(matches!(decoded.variables(), Variables::Absent));
}

#[test]
fn a_null_optional_parameter_is_absent() {
  let decoded = read("/graphql?query=q&variables=null&extensions=null").unwrap();
  assert!(matches!(decoded.variables(), Variables::Absent));
}

#[test]
fn a_name_may_be_null() {
  let decoded = read("/graphql?query=q&operationName=null").unwrap();
  assert_eq!(decoded.operation_name.as_deref(), Some("null"));
}

#[test]
fn variables_are_an_object_of_their_own() {
  let decoded = read("/graphql?query=q&variables=%7B%22n%22%3A3%7D").unwrap();
  assert!(matches!(decoded.variables(), Variables::Json(_)));
}

#[test]
fn what_is_no_request_is_refused() {
  for target in [
    "/graphql",
    "/graphql?x=1",
    "/graphql?query=a&query=b",
    "/graphql?query=a&variables=&variables=",
    "/graphql?query=%00",
    "/graphql?query=%FF",
    "/graphql?query=%7",
    "/graphql?query=%zz",
    "/graphql?query=q&variables=1",
    "/graphql?query=q&variables=%7B",
    "/graphql?query=q&extensions=%5B%5D",
  ] {
    assert!(read(target).is_err(), "{target}");
  }
}
