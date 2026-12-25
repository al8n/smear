use ::fulmar::proto::h1::Item;

use super::{Media, negotiate};
use crate::{RequestHead, ResponseMedia, fulmar::respond::H1};

/// What a request with these `Accept` lines is answered in, when none would be answered in JSON.
fn picked(lines: &[&str]) -> Option<Media> {
  let mut request = String::from("GET /graphql HTTP/1.1\r\nHost: x\r\n");
  for line in lines {
    request.push_str(&format!("Accept: {line}\r\n"));
  }
  request.push_str("\r\n");
  let mut h1 = H1::new();
  let mut items = h1.handle(request.as_bytes());
  let Some(Item::Head { view, .. }) = items.next().unwrap() else {
    panic!("no head");
  };
  negotiate(&RequestHead::keep(&view), ResponseMedia::Json)
}

const JSON: Option<Media> = Some(Media::Json(ResponseMedia::Json));
const GRAPHQL: Option<Media> = Some(Media::Json(ResponseMedia::GraphqlResponseJson));

#[test]
fn json_is_picked() {
  assert_eq!(picked(&[]), JSON, "no field");
  for accept in [
    "",
    "*/*",
    "application/*",
    "application/json, application/graphql-response+json",
    "application/json, application/graphql-response+json, application/json",
    "*/*, application/graphql-response+json",
    "@, application/json",
    "application/json; charset=utf-8",
    "application/json; charset=UTF8",
    "application/graphql-response+json; charset=utf8, application/json",
  ] {
    assert_eq!(picked(&[accept]), JSON, "{accept:?}");
  }
}

#[test]
fn graphql_response_json_is_picked() {
  for accept in [
    "application/graphql-response+json, application/json",
    "application/graphql-response+json, */*",
    "application/json;q=0, */*",
    "application/*;q=0.5, application/json;q=0.3",
    "application/graphql-response+json, application/json;q=0.9",
    "Application/GraphQL-Response+JSON; charset=\"utf-8\"",
  ] {
    assert_eq!(picked(&[accept]), GRAPHQL, "{accept:?}");
  }
}

#[test]
fn nothing_is_picked() {
  for accept in [
    "@",
    "text/html",
    "application/json;q=0",
    "application/json; charset=latin1",
  ] {
    assert_eq!(picked(&[accept]), None, "{accept:?}");
  }
}

#[test]
fn a_position_counts_across_the_lines() {
  assert_eq!(
    picked(&["application/graphql-response+json", "application/json"]),
    GRAPHQL
  );
  assert_eq!(
    picked(&["application/json", "application/graphql-response+json"]),
    JSON
  );
}

#[test]
fn a_request_that_names_nothing_gets_what_the_options_say() {
  let mut h1 = H1::new();
  let mut items = h1.handle(b"GET / HTTP/1.1\r\nHost: x\r\n\r\n");
  let Some(Item::Head { view, .. }) = items.next().unwrap() else {
    panic!("no head");
  };
  let head = RequestHead::keep(&view);
  assert_eq!(
    negotiate(&head, ResponseMedia::GraphqlResponseJson),
    GRAPHQL
  );
}

#[test]
fn a_stream_is_picked_by_its_name() {
  let loose = Some(Media::EventStream { exact: false });
  for accept in [
    "text/event-stream, application/json",
    "application/json, text/event-stream",
    "text/event-stream, text/html",
    "text/event-stream;q=0.5, application/json;q=0.5",
    "text/event-stream; charset=utf-8",
    "text/event-stream, */*",
  ] {
    assert_eq!(picked(&[accept]), loose, "{accept:?}");
  }
  let exact = Some(Media::EventStream { exact: true });
  for accept in ["text/event-stream", " Text/Event-Stream "] {
    assert_eq!(picked(&[accept]), exact, "{accept:?}");
  }
  for accept in [
    "text/event-stream;q=0.5, application/json",
    "text/event-stream;q=0, */*",
    "text/event-stream; charset=latin1, application/json",
    "text/*, */*;q=0.1",
  ] {
    assert_eq!(picked(&[accept]), JSON, "{accept:?}");
  }
  for accept in ["text/event-stream;q=0", "text/*"] {
    assert_eq!(picked(&[accept]), None, "{accept:?}");
  }
}
