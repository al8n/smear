//! The loop over a socket in memory, under a clock that moves when nothing else can.

mod accept;
mod adapter;
pub(crate) mod app;
mod downloads;
mod ends;
pub(crate) mod forms;
mod headers;
pub(crate) mod office;
mod pace;
pub(crate) mod pipe;
mod rig;
pub(crate) mod schema;
mod serve;
pub(crate) mod site;
mod uploads;

use core::time::Duration;

use tokio::time::advance;

/// What `office` calls this crate, which `tests/driver.rs` builds too.
use crate as reactor;

/// A POST of `query`, which needs no escape.
pub(crate) fn post(query: &str) -> String {
  post_with(query, "")
}

/// The same, with `fields`, each of which ends its line.
pub(crate) fn post_with(query: &str, fields: &str) -> String {
  let body = format!(r#"{{"query":"{query}"}}"#);
  let length = body.len();
  format!(
    "POST /graphql HTTP/1.1\r\nHost: x\r\nContent-Type: application/json\r\n{fields}\
     Content-Length: {length}\r\n\r\n{body}"
  )
}

/// The clock moves by `ms`, and nothing is polled.
async fn pass_by(ms: u64) {
  advance(Duration::from_millis(ms)).await;
}

/// Two fields that run one after the other.
const TWO: &str = "mutation { a: write(v: 1) b: write(v: 2) }";
const MANY_USERS: &str = "{ users(n: 100000) { id } }";
