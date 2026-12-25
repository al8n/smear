//! The requests and the replies the rows are written in.

use graphql_http_proto::{Options, TransportState};

use crate::harness::{Event, Harness, Seen, check};

/// The `Date` the harness's clock starts at.
const DATE: &str = "Date: Tue, 14 Nov 2023 22:13:20 GMT";

pub const NO_BODY: &str = "Content-Length: 0";
pub const VARY: &str = "Vary: Origin, Accept";
pub const VARY_DOWNLOAD: &str = "Vary: Origin";
pub const CLOSE: &str = "Connection: close";
/// [`J`] in the reply to a GET, which no cache may keep.
pub const GET_J: &str = "Cache-Control: no-store\r\nContent-Type: application/json; charset=utf-8";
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

