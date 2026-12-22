//! The requests and the replies the rows are written in.

use graphql_http_proto::{Event, Options, TransportState};

use crate::harness::{Harness, Seen, check};

/// The `Date` the harness's clock starts at.
const DATE: &str = "Date: Tue, 14 Nov 2023 22:13:20 GMT";

pub const NO_BODY: &str = "Content-Length: 0";
pub const VARY: &str = "Vary: Origin, Accept";
pub const VARY_DOWNLOAD: &str = "Vary: Origin";
pub const CLOSE: &str = "Connection: close";
pub const JSON: &str = "Content-Type: application/json";
/// The types of a reply's body.
pub const J: &str = "Content-Type: application/json; charset=utf-8";
pub const G: &str = "Content-Type: application/graphql-response+json; charset=utf-8";
/// What asks for a reply in the second.
pub const ACCEPT_G: &str = "Accept: application/graphql-response+json";
/// [`J`] in the reply to a GET, which no cache may keep.
pub const GET_J: &str = "Cache-Control: no-store\r\nContent-Type: application/json; charset=utf-8";
/// A request for `{ slow }`, which waits for its value.
pub const SLOW: &str = "GET /graphql?query=%7B%20slow%20%7D";
pub const ACCEPT: &str =
  "Accept: application/graphql-response+json; charset=utf-8, application/json; charset=utf-8";

/// `HTTP/1.1 {status}`, the `Date` of the harness's clock, `fields` in order, the empty line and
/// `body`.
pub fn reply(status: &str, fields: &[&str], body: &str) -> String {
  let mut all = vec![DATE];
  all.extend(fields);
  undated(status, &all, body)
}

/// [`reply`], for a clock that no `Date` can state.
pub fn undated(status: &str, fields: &[&str], body: &str) -> String {
  let mut out = format!("HTTP/1.1 {status}\r\n");
  for field in fields {
    out.push_str(field);
    out.push_str("\r\n");
  }
  out.push_str("\r\n");
  out.push_str(body);
  out
}

pub fn not_found() -> String {
  reply("404 Not Found", &[NO_BODY], "")
}

pub fn unsupported() -> String {
  reply("415 Unsupported Media Type", &[NO_BODY, VARY], "")
}

pub fn unsupported_and_closed() -> String {
  reply("415 Unsupported Media Type", &[NO_BODY, VARY, CLOSE], "")
}

/// [`reply`] with a JSON body, whose type is `media` and whose length is stated.
pub fn json(status: &str, media: &str, body: &str) -> String {
  let length = format!("Content-Length: {}", body.len());
  reply(status, &[media, &length, VARY], body)
}

/// The answer to `{ hello }`.
pub fn hello(media: &str) -> String {
  json("200 OK", media, r#"{"data":{"hello":"world"}}"#)
}

/// `{line} HTTP/1.1`, `Host: x`, `fields` in order and the empty line.
pub fn request(line: &str, fields: &[&str]) -> String {
  let mut out = format!("{line} HTTP/1.1\r\nHost: x\r\n");
  for field in fields {
    out.push_str(field);
    out.push_str("\r\n");
  }
  out.push_str("\r\n");
  out
}

/// The 101 to an upgrade that offers graphql-transport-ws.
pub const SWITCHED: &str = "HTTP/1.1 101 Switching Protocols\r\nUpgrade: websocket\r\n\
                            Connection: Upgrade\r\n\
                            Sec-WebSocket-Accept: s3pPLMBiTxaQ9kYGzzhZRbK+xOo=\r\n\
                            Sec-WebSocket-Protocol: graphql-transport-ws\r\n\r\n";
pub const OFFER: &str = "Sec-WebSocket-Protocol: graphql-transport-ws";

/// A request for a WebSocket with the key of RFC 6455 §1.3, and `fields`.
pub fn upgrade_with(fields: &[&str]) -> String {
  let mut all = vec![
    "Upgrade: websocket",
    "Sec-WebSocket-Key: dGhlIHNhbXBsZSBub25jZQ==",
    "Sec-WebSocket-Version: 13",
  ];
  all.extend(fields);
  request("GET /graphql", &all)
}

/// An upgrade that offers graphql-transport-ws.
pub fn upgrade() -> String {
  upgrade_with(&["Connection: Upgrade", OFFER])
}

/// The head of a POST of `length` octets of JSON that asks for a reply in `G`, then `fields`.
pub fn post_head(length: usize, fields: &[&str]) -> String {
  let length = format!("Content-Length: {length}");
  let mut all = vec![JSON, ACCEPT_G, &length];
  all.extend(fields);
  request("POST /graphql", &all)
}

/// A POST of the JSON text `body`.
pub fn post(body: &str) -> String {
  post_head(body.len(), &[]) + body
}

/// The JSON text that asks for `query`, which needs no escape.
pub fn asks_for(query: &str) -> String {
  format!(r#"{{"query":"{query}"}}"#)
}

/// A POST of `{ hello }`.
pub fn post_hello() -> String {
  post(&asks_for("{ hello }"))
}

/// Checks that `output` is one reply with `status` and `media` whose body has one error and no
/// result, and hands out that body.
pub fn one_error(output: &str, status: &str, media: &str) -> String {
  let (_, body) = output.split_once("\r\n\r\n").expect("a reply has a head");
  assert_eq!(output, json(status, media, body));
  assert!(body.starts_with(r#"{"errors":[{"message":""#), "{body}");
  assert_eq!(body.matches(r#""message":"#).count(), 1, "{body}");
  assert!(!body.contains(r#""data""#), "{body}");
  body.to_owned()
}

/// The status of each exchange that is done.
pub fn statuses(harness: &Harness) -> Vec<u16> {
  harness
    .events()
    .iter()
    .filter_map(|event| match event {
      Event::ExchangeDone { status, .. } => Some(*status),
      _ => None,
    })
    .collect()
}

/// Feeds `octets` to a new connection, and asks for `expected` and then for `level`.
pub fn answers(
  options: impl Fn() -> Options,
  octets: impl AsRef<[u8]>,
  expected: &str,
  level: TransportState,
) {
  check(
    options,
    |harness| {
      harness.feed(octets.as_ref());
      assert_eq!(harness.transport(), level, "the level after {expected:?}");
    },
    expected,
  );
}

/// Feeds `octets` to a new connection, which writes nothing and asks who sent them.
pub fn is_admitted(options: impl Fn() -> Options, octets: impl AsRef<[u8]>) {
  check(
    options,
    |harness| {
      harness.feed(octets.as_ref());
      assert_eq!(harness.transport(), TransportState::Open);
      assert!(matches!(harness.actions(), [Seen::Authenticate { .. }]));
    },
    "",
  );
}
