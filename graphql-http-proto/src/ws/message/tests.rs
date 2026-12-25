use std::sync::Arc;

use ::fulmar::proto::h1::Item;
use graphql_proto::json::DEFAULT_MAX_DEPTH;

use super::{ClientMessage, payload, read};
use crate::{RequestHead, fulmar::respond::H1, request::Variables};

fn head() -> Arc<RequestHead> {
  let mut h1 = H1::new();
  let mut items = h1.handle(b"GET /graphql HTTP/1.1\r\nHost: x\r\n\r\n");
  let Some(Item::Head { view, .. }) = items.next().unwrap() else {
    panic!("no head");
  };
  Arc::new(RequestHead::keep(&view))
}

/// What `text` is read as, by its name.
fn kind(text: &str) -> Option<&'static str> {
  Some(match read(text, DEFAULT_MAX_DEPTH, &head()).ok()? {
    ClientMessage::Init(_) => "init",
    ClientMessage::Ping(_) => "ping",
    ClientMessage::Pong => "pong",
    ClientMessage::Subscribe { .. } => "subscribe",
    ClientMessage::Complete { .. } => "complete",
  })
}

#[test]
fn these_carry_an_object_or_nothing() {
  for (name, read_as) in [
    ("connection_init", "init"),
    ("ping", "ping"),
    ("pong", "pong"),
  ] {
    for rest in [
      "",
      r#","payload":null"#,
      r#","payload":{"a":1}"#,
      r#","x":1"#,
    ] {
      let text = format!(r#"{{"type":"{name}"{rest}}}"#);
      assert_eq!(kind(&text), Some(read_as), "{text}");
    }
    for value in ["1", "true", r#""a""#, "[]"] {
      let text = format!(r#"{{"type":"{name}","payload":{value}}}"#);
      assert_eq!(kind(&text), None, "{text}");
    }
  }
}

#[test]
fn a_subscribe_names_its_id_and_its_query() {
  let subscribe = |id: &str, payload: &str| {
    kind(&format!(
      r#"{{"id":{id},"type":"subscribe","payload":{payload}}}"#
    ))
  };
  for payload in [
    r#"{"query":""}"#,
    r#"{"query":"a","operationName":null,"variables":null,"extensions":null}"#,
    r#"{"query":"a","operationName":"b","variables":{},"extensions":{},"c":1}"#,
  ] {
    assert_eq!(subscribe(r#""1""#, payload), Some("subscribe"), "{payload}");
  }
  for payload in [
    "null",
    "[]",
    "{}",
    r#"{"query":null}"#,
    r#"{"query":1}"#,
    r#"{"query":"a","operationName":1}"#,
    r#"{"query":"a","variables":[]}"#,
    r#"{"query":"a","extensions":"b"}"#,
  ] {
    assert_eq!(subscribe(r#""1""#, payload), None, "{payload}");
  }
  for id in [r#""""#, "1", "null"] {
    assert_eq!(subscribe(id, r#"{"query":"a"}"#), None, "{id}");
  }
  assert_eq!(
    kind(r#"{"type":"subscribe","payload":{"query":"a"}}"#),
    None
  );
  assert_eq!(kind(r#"{"id":"1","type":"subscribe"}"#), None);
}

#[test]
fn a_subscribe_keeps_what_it_asks_for() {
  let text = r#"{"id":"7","type":"subscribe","payload":{"variables":{"n":1},"query":"q","operationName":"o"}}"#;
  let Ok(ClientMessage::Subscribe { id, request }) = read(text, DEFAULT_MAX_DEPTH, &head()) else {
    panic!("it is a subscribe");
  };
  assert_eq!(&*id, "7");
  assert_eq!(&request.query[..], b"q");
  assert_eq!(request.operation_name.as_deref(), Some("o"));
  assert!(matches!(request.variables(), Variables::Json(_)));
}

#[test]
fn a_complete_names_an_id() {
  assert_eq!(kind(r#"{"type":"complete","id":"1"}"#), Some("complete"));
  for text in [
    r#"{"type":"complete"}"#,
    r#"{"type":"complete","id":""}"#,
    r#"{"type":"complete","id":1}"#,
  ] {
    assert_eq!(kind(text), None, "{text}");
  }
}

#[test]
fn an_id_has_at_most_256_octets() {
  // An `é` is two octets.
  for (id, is_read) in [
    ("x".repeat(256), true),
    ("x".repeat(257), false),
    ("é".repeat(128), true),
    ("é".repeat(129), false),
  ] {
    let subscribe = format!(r#"{{"id":"{id}","type":"subscribe","payload":{{"query":"a"}}}}"#);
    let complete = format!(r#"{{"id":"{id}","type":"complete"}}"#);
    let octets = id.len();
    assert_eq!(kind(&subscribe), is_read.then_some("subscribe"), "{octets}");
    assert_eq!(kind(&complete), is_read.then_some("complete"), "{octets}");
  }
}

#[test]
fn anything_else_is_invalid() {
  for text in [
    "",
    "a",
    "[]",
    "{}",
    r#"{"type":1}"#,
    r#"{"type":"next","id":"1","payload":{}}"#,
    r#"{"type":"error","id":"1","payload":[]}"#,
    r#"{"type":"connection_ack"}"#,
    r#"{"type":"Ping"}"#,
    r#"{"type":"ping","type":"ping"}"#,
  ] {
    assert_eq!(kind(text), None, "{text}");
  }
  let head = head();
  assert!(read(r#"{"type":"ping","payload":{}}"#, 2, &head).is_ok());
  assert!(read(r#"{"type":"ping","payload":{}}"#, 1, &head).is_err());
}

#[test]
fn a_ping_without_a_payload_has_none() {
  for (rest, carries) in [
    ("", false),
    (r#","payload":null"#, false),
    (r#","payload":{}"#, true),
  ] {
    let text = format!(r#"{{"type":"ping"{rest}}}"#);
    let Ok(ClientMessage::Ping(tape)) = read(&text, DEFAULT_MAX_DEPTH, &head()) else {
      panic!("{text} is a ping");
    };
    assert_eq!(payload(&tape).is_some(), carries, "{text}");
  }
}
