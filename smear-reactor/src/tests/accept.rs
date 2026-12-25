//! The loop that accepts.

use core::num::NonZeroU32;
use std::io;

use super::{
  office::Told,
  post,
  site::{Client, Site, pass},
};
use crate::Options;

/// The number of `EMFILE`: the process has no descriptor left.
const NO_DESCRIPTOR: i32 = 24;

fn no_descriptor() -> io::Error {
  io::Error::from_raw_os_error(NO_DESCRIPTOR)
}

/// The next client, which has asked for `hello`.
fn next(site: &Site) -> Client {
  let client = site.enter();
  client.send(&post("{ hello }"));
  client
}

#[tokio::test(start_paused = true)]
async fn an_accept_error_does_not_end_serve() {
  let site = Site::open(Options::new());
  site.fail(io::ErrorKind::ConnectionAborted.into());
  site.fail(no_descriptor());
  let client = next(&site);
  pass(998).await;
  assert_eq!(client.text(), "");
  pass(4).await;
  assert!(client.text().starts_with("HTTP/1.1 200 OK\r\n"));
  let told = site.office.book().told.clone();
  let expected = [
    Told::AcceptFailed(None),
    Told::AcceptFailed(Some(NO_DESCRIPTOR)),
  ];
  assert_eq!(told[..2], expected);

  let mut site = Site::open(Options::new());
  site.fail(no_descriptor());
  pass(10).await;
  site.shut_down(10_000);
  pass(1).await;
  assert!(site.is_over());
}

#[tokio::test(start_paused = true)]
async fn a_socket_that_cannot_be_prepared_costs_itself() {
  let site = Site::open(Options::new().with_max_connections(NonZeroU32::MIN));
  let unsound = site.enter_unsound();
  let client = next(&site);
  pass(1).await;
  assert!(unsound.is_dropped());
  assert!(client.text().starts_with("HTTP/1.1 200 OK\r\n"));
  let failed = |told: &Told| matches!(told, Told::AcceptFailed(_));
  assert_eq!(site.office.told(failed), 1);
}

#[tokio::test(start_paused = true)]
async fn a_panic_in_an_event_does_not_end_serve() {
  let one = NonZeroU32::MIN;
  let options = Options::new()
    .with_max_connections(one)
    .with_max_refusing(one);
  let site = Site::open(options);
  site.office.book().panics_at = Some(|told| !matches!(told, Told::Notice(..)));
  let first = next(&site);
  let refused = next(&site);
  let closed = next(&site);
  site.fail(no_descriptor());
  pass(5).await;
  assert!(refused.text().starts_with("HTTP/1.1 503 "));
  assert!(closed.is_dropped());
  assert_eq!(closed.text(), "");
  // The end of a connection is told in a drop.
  first.pipe().reset();
  pass(2_000).await;
  let client = next(&site);
  pass(5).await;
  assert!(client.text().starts_with("HTTP/1.1 200 OK\r\n"));
  assert!(!site.is_over());
}
