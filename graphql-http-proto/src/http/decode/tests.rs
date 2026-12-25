use std::sync::Arc;

use ::fulmar::proto::h1::Item;
use graphql_proto::json::DEFAULT_MAX_DEPTH;

use super::{NotWellFormed, form, json};
use crate::{
  ExchangeId, RequestHead,
  fulmar::respond::H1,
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

fn decode(body: impl AsRef<[u8]>) -> Result<Decoded, NotWellFormed> {
  json(body.as_ref().to_vec(), DEFAULT_MAX_DEPTH, head())
}

#[test]
fn a_request_is_read_whole() {
  let decoded = decode(
    r#"{"query":"{ hello }","operationName":"Q","variables":{"n":1},"extensions":{},"id":7}"#,
  )
  .unwrap();
  assert_eq!(decoded.query, "{ hello }");
  assert_eq!(decoded.operation_name.as_deref(), Some("Q"));
  assert!(matches!(decoded.variables(), Variables::Json(_)));
  assert!(decoded.uploads.is_empty());
}

#[test]
fn null_is_absent() {
  for body in [
    r#"{"query":"{ hello }"}"#,
    r#"{"query":"{ hello }","operationName":null,"variables":null,"extensions":null}"#,
  ] {
    let decoded = decode(body).unwrap();
    assert_eq!(decoded.operation_name, None);
    assert!(matches!(decoded.variables(), Variables::Absent));
  }
}

#[test]
fn what_is_no_request_is_refused() {
  let deep = format!(
    r#"{{"query":"q","x":{}{}}}"#,
    "[".repeat(64),
    "]".repeat(64)
  );
  let bodies: [&[u8]; 14] = [
    b"",
    b"{",
    b"[]",
    b"{}",
    b"{\"query\":null}",
    b"{\"query\":1}",
    b"{\"query\":\"q\",\"variables\":[]}",
    b"{\"query\":\"q\",\"operationName\":1}",
    b"{\"query\":\"q\",\"extensions\":1}",
    b"{\"query\":\"\xff\"}",
    b"{\"query\":\"q\",\"query\":\"q\"}",
    b"{\"query\":\"q\"} {}",
    b"\"query\"",
    deep.as_bytes(),
  ];
  for body in bodies {
    let refused = decode(body);
    assert!(refused.is_err(), "{:?}", String::from_utf8_lossy(body));
  }
}

const OPERATIONS: &str = r#"{"query":"q","variables":{"f":null}}"#;

fn exchange() -> ExchangeId {
  let mut h1 = H1::new();
  let mut items = h1.handle(b"GET / HTTP/1.1\r\nHost: x\r\n\r\n");
  let Some(Item::Head { exchange, .. }) = items.next().unwrap() else {
    panic!("no head");
  };
  exchange
}

/// The request of a form with these two parts, of which 64 files may be mapped.
fn mapped(operations: impl AsRef<[u8]>, map: impl AsRef<[u8]>) -> Result<Decoded, NotWellFormed> {
  let operations = operations.as_ref().to_vec();
  let form = form(
    operations,
    map.as_ref(),
    head(),
    exchange(),
    64,
    DEFAULT_MAX_DEPTH,
  );
  form.map(|(decoded, _)| decoded)
}

/// A map of `count` files without a path.
fn keys(count: usize) -> String {
  let keys: Vec<String> = (0..count).map(|key| format!("\"{key}\":[]")).collect();
  format!("{{{}}}", keys.join(","))
}

#[test]
fn every_map_that_is_not_one() {
  let many = keys(65);
  let maps: [&[u8]; 10] = [
    b"[]",
    b"true",
    b"null",
    b"\"\"",
    br#"{"0":"variables.f"}"#,
    br#"{"0":[1]}"#,
    b"{ x }",
    br#"{"0":[],"0":[]}"#,
    b"{\"\xff\":[]}",
    many.as_bytes(),
  ];
  for map in maps {
    let refused = mapped(OPERATIONS, map);
    assert!(refused.is_err(), "{:?}", String::from_utf8_lossy(map));
  }
  assert!(mapped(OPERATIONS, keys(64)).is_ok());

  let map = r#"{"0":["variables.f"]}"#;
  assert!(mapped(OPERATIONS, map).is_ok());
  for operations in [r#"{"query":"q"}"#, r#"{"query":"q","variables":null}"#] {
    assert!(mapped(operations, map).is_err(), "{operations}");
  }
}

#[test]
fn a_map_without_a_path_maps_nothing() {
  for map in ["{}", r#"{"0":[]}"#] {
    let decoded = mapped(OPERATIONS, map).unwrap();
    assert!(matches!(decoded.variables(), Variables::Json(_)));
    assert!(decoded.uploads.is_empty());
  }
}

#[test]
fn an_upload_is_numbered_by_file_and_then_by_path() {
  let operations = r#"{"query":"q","variables":{"a":null,"b":null,"c":null}}"#;
  let map = r#"{"x":["variables.c","variables.a"],"y":["variables.b"]}"#;
  let decoded = mapped(operations, map).unwrap();
  assert!(matches!(decoded.variables(), Variables::Mapped(_)));
  let places = (0..3).map(|number| {
    let upload = decoded.uploads.get(number).unwrap();
    (upload.part().file(), upload.path())
  });
  assert_eq!(places.collect::<Vec<_>>(), [(0, 0), (0, 1), (1, 0)]);
}

#[test]
fn every_operations_that_is_not_one() {
  let batch = format!("[{OPERATIONS}]");
  let texts: [&[u8]; 5] = [
    batch.as_bytes(),
    b"null",
    b"true",
    b"{ x }",
    b"{\"\xff\":1}",
  ];
  for text in texts {
    let refused = mapped(text, "{}");
    assert!(refused.is_err(), "{:?}", String::from_utf8_lossy(text));
  }
}
