use std::sync::Arc;

use ::fulmar::proto::h1::Item;
use graphql_proto::json::DEFAULT_MAX_DEPTH;

use super::{NotWellFormed, json};
use crate::{
  RequestHead,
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
