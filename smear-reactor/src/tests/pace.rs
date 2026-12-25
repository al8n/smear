//! The deadlines of a connection, as the loop keeps them.

use graphql_http_proto::Options;

use super::{pipe::Flush, post, rig::Rig};

/// The connection is over at `ms` and not before.
async fn assert_over_at(rig: &mut Rig, ms: u64) {
  assert!(!rig.run(ms - 1).await, "it is over before {ms} ms");
  // A timer can be late by the runtime's own step.
  assert!(rig.run(2).await, "it is not over at {ms} ms");
}

#[tokio::test(start_paused = true)]
async fn the_idle_deadline() {
  let mut rig = Rig::new(Options::new());
  assert_over_at(&mut rig, 60_000).await;
  assert!(rig.pipe().received.is_empty());
}

#[tokio::test(start_paused = true)]
async fn a_deadline_that_moves_is_followed() {
  let mut rig = Rig::new(Options::new());
  assert!(!rig.run(5_000).await);
  rig.pipe().send("POST /graphql HTTP/1.1\r\nHo");
  assert_over_at(&mut rig, 10_000).await;
}

#[tokio::test(start_paused = true)]
async fn a_wire_that_is_not_ready_is_not_read() {
  let mut rig = Rig::new(Options::new());
  let second = core::time::Duration::from_secs(1);
  rig.pipe().ready_at = Some(tokio::time::Instant::now() + second);
  rig.pipe().send(&post("{ hello }"));
  assert!(!rig.run(999).await);
  assert_eq!(rig.pipe().reads, 0);
  assert_eq!(rig.pipe().writes, 0);
  assert!(!rig.run(10).await);
  assert!(rig.pipe().text().starts_with("HTTP/1.1 200 OK\r\n"));

  let mut rig = Rig::new(Options::new());
  rig.pipe().never_ready = true;
  rig.pipe().send(&post("{ hello }"));
  assert_over_at(&mut rig, 60_000).await;
  assert_eq!(rig.pipe().reads, 0);
}

#[tokio::test(start_paused = true)]
async fn written_means_flushed() {
  let mut rig = Rig::new(Options::new());
  rig.pipe().flush = Flush::Never;
  rig.pipe().send(&post("{ hello }"));
  assert_over_at(&mut rig, 30_000).await;
  assert!(!rig.pipe().received.is_empty());
}

/// A connection over a limit, which has 2 s for each step.
fn refused() -> Rig {
  let resolved = crate::Options::new().resolve().unwrap();
  Rig::refusing(resolved.refusing)
}

#[tokio::test(start_paused = true)]
async fn the_refusing_options_wait_two_seconds() {
  // Nothing is sent.
  assert_over_at(&mut refused(), 2_000).await;

  // A head that never ends.
  let mut rig = refused();
  rig.pipe().send("POST /graphql HTTP/1.1\r\nHo");
  assert_over_at(&mut rig, 2_000).await;

  // An answer that nobody reads.
  let mut rig = refused();
  rig.pipe().room = 0;
  rig.pipe().send(&post("{ hello }"));
  assert_over_at(&mut rig, 2_000).await;

  // One that is read by one octet in each second.
  let mut rig = refused();
  rig.pipe().room = 1;
  rig.pipe().send(&post("{ hello }"));
  assert!(!rig.run(1_000).await);
  rig.pipe().room = 2;
  rig.pipe().wake();
  assert_over_at(&mut rig, 1_000).await;

  // A body that never ends behind the answer.
  let mut rig = refused();
  let head = "POST /graphql HTTP/1.1\r\nHost: x\r\nContent-Length: 100\r\n\r\nhello";
  rig.pipe().send(head);
  assert_over_at(&mut rig, 2_000).await;
  assert!(rig.pipe().text().starts_with("HTTP/1.1 503 "));
}
