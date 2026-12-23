//! What is served, and in which order.

use core::num::NonZeroU32;

use agnostic_lite::{RuntimeLite, tokio::TokioRuntime};
use graphql_http_proto::{Connection, EndReason, Options};
use tokio::{
  io::{AsyncReadExt as _, AsyncWriteExt as _},
  net::{TcpListener, TcpStream},
};

use super::{
  MANY_USERS, TWO,
  app::Script,
  pass_by,
  pipe::Flush,
  post, post_with,
  rig::{Rig, RigOf},
  schema::{TestApp, TestValue, schemas},
};
use crate::{
  ServerApp,
  clock::Clock,
  conn::{Conn, host::Host},
  shutdown,
  wire::Wire,
};

const HELLO: &str = r#"{"data":{"hello":"world"}}"#;

fn assert_answered(rig: &Rig, body: &str) {
  let text = rig.pipe().text();
  assert!(text.starts_with("HTTP/1.1 200 OK\r\n"), "{text}");
  assert!(text.ends_with(body), "{text}");
}

#[tokio::test(start_paused = true)]
async fn a_request_is_answered() {
  let mut rig = Rig::new(Options::new());
  rig.pipe().send(&post("{ hello }"));
  assert!(!rig.run(5_000).await);
  assert_answered(&rig, HELLO);
}

#[tokio::test]
async fn a_socket_is_served() {
  let listener = TcpListener::bind("127.0.0.1:0").await.unwrap();
  let address = listener.local_addr().unwrap();
  let client = async {
    let mut socket = TcpStream::connect(address).await.unwrap();
    let request = post_with("{ hello }", "Connection: close\r\n");
    socket.write_all(request.as_bytes()).await.unwrap();
    let mut text = String::new();
    socket.read_to_string(&mut text).await.unwrap();
    text
  };
  let server = async {
    let (socket, _) = listener.accept().await.unwrap();
    let clock = Clock::<TokioRuntime>::new();
    let machine = Connection::new(Options::new().into(), schemas(), clock.now());
    let (_trigger, shutdown) = shutdown();
    let wire = agnostic_net::tokio::TcpStream::from(socket);
    let (script, _) = Script::new();
    Conn::new(machine, script, wire, clock, shutdown)
      .serve(())
      .await;
  };
  let (text, ()) = tokio::join!(client, server);
  assert!(text.ends_with(HELLO), "{text}");
}

#[tokio::test(start_paused = true)]
async fn one_poll_does_a_bounded_amount() {
  let mut rig = Rig::new(Options::new());
  rig.pipe().send(&post(MANY_USERS));
  assert!(!rig.poll());
  let fields = rig.desk().fields;
  assert!((1..=128).contains(&fields), "{fields} fields");
  rig.woken();
  assert!(!rig.poll());
  assert!(rig.desk().fields <= fields + 128);
  assert!(
    rig.woken() > 0,
    "it stopped at its budget, and nothing wakes it"
  );
  assert!(!rig.run(5_000).await);
  assert_answered(&rig, r#"{"id":99999}]}}"#);
}

/// A connection that has begun to resolve a hundred thousand fields.
fn busy() -> Rig {
  let mut rig = Rig::new(Options::new());
  rig.pipe().send(&post(MANY_USERS));
  rig.poll_to(1);
  rig
}

#[tokio::test(start_paused = true)]
async fn sources_are_polled_while_work_remains() {
  let mut rig = busy();
  let fields = rig.desk().fields;
  rig.desk().revoke(0);
  // The answer closes the connection, which can be over by then.
  rig.poll();
  assert_eq!(rig.desk().fields, fields);
  let text = rig.pipe().text();
  assert!(text.starts_with("HTTP/1.1 403 Forbidden\r\n"), "{text}");
}

#[tokio::test(start_paused = true)]
async fn a_deadline_comes_while_work_remains() {
  let mut rig = busy();
  rig.shut_down(1);
  assert!(!rig.poll());
  pass_by(2).await;
  assert!(rig.poll());
  assert_eq!(rig.desk().ended, [EndReason::Closed]);
}

#[tokio::test(start_paused = true)]
async fn what_arrived_is_read_before_the_deadline() {
  for with_revocation in [false, true] {
    let mut rig = Rig::new(Options::new());
    rig.pipe().send(&post("{ hello }"));
    assert!(!rig.run(1).await);
    rig.pipe().received.clear();
    rig.pipe().send(&post("{ hello }"));
    pass_by(60_001).await;
    if with_revocation {
      rig.desk().revoke(0);
    }
    assert!(!rig.poll());
    assert!(!rig.run(1).await);
    assert_answered(&rig, HELLO);
  }

  let mut rig = Rig::new(Options::new());
  assert!(!rig.poll());
  pass_by(60_001).await;
  assert!(rig.poll());
  assert!(rig.pipe().received.is_empty());
}

#[tokio::test(start_paused = true)]
async fn a_write_that_can_go_is_tried_before_the_deadline() {
  let mut rig = Rig::new(Options::new());
  let room = tokio::time::Instant::now() + core::time::Duration::from_millis(29_000);
  rig.pipe().full_until = Some(room);
  let first = post("{ users(n: 5000) { id } }");
  rig.pipe().send(&(first + &post(MANY_USERS)));
  // The first has 5,001 fields.
  rig.poll_to(5_002);
  pass_by(30_001).await;
  assert!(!rig.poll());
  assert!(!rig.pipe().is_dropped);
  assert!(rig.pipe().received.len() > 30_720);
}

#[tokio::test(start_paused = true)]
async fn what_a_pass_queues_is_written() {
  let mut rig = Rig::new(Options::new());
  rig.pipe().send(&post("{ users(n: 200) { id } }"));
  assert!(!rig.run(5_000).await);
  assert_answered(&rig, r#"{"id":199}]}}"#);
}

#[tokio::test(start_paused = true)]
async fn sleeps_only_when_everything_waits() {
  let mut rig = Rig::new(Options::new());
  rig.pipe().wakes_then_waits = true;
  rig.pipe().send(&post("{ hello }"));
  assert!(!rig.run(5_000).await);
  assert_answered(&rig, HELLO);
}

#[tokio::test(start_paused = true)]
async fn an_idle_connection_does_not_wake_itself() {
  let mut rig = Rig::new(Options::new());
  rig.pipe().flush = Flush::Wakes;
  assert!(!rig.poll());
  assert_eq!(rig.woken(), 0);
  assert_eq!(rig.pipe().flushes, 0);
  assert_eq!(rig.desk().passes, 1);
}

#[tokio::test(start_paused = true)]
async fn no_read_without_a_buffer() {
  let small = NonZeroU32::new(16_384).unwrap();
  let mut rig = Rig::new(Options::new().with_input_buffer_max(small));
  rig.desk().admits = false;
  // White space in front of the last brace.
  let query = post("{ hello }");
  let padded = query.replacen("\"}", &format!("\"{}}}", " ".repeat(60_000)), 1);
  let length = padded.len() - padded.find("\r\n\r\n").unwrap() - 4;
  let stated = query.len() - query.find("\r\n\r\n").unwrap() - 4;
  let padded = padded.replacen(
    &format!("Content-Length: {stated}"),
    &format!("Content-Length: {length}"),
    1,
  );
  rig.pipe().send(&padded);
  assert!(!rig.run(10).await);
  assert!(rig.pipe().unread() > 0);
  let reads = rig.pipe().reads;
  rig.pipe().wake();
  assert!(!rig.run(10).await);
  assert_eq!(rig.pipe().reads, reads);
  rig.desk().admit();
  assert!(!rig.run(10).await);
  assert_answered(&rig, HELLO);
}

#[tokio::test(start_paused = true)]
async fn the_end_of_input_is_told_once() {
  let mut rig = Rig::new(Options::new());
  rig.pipe().send(&post("{ slow }"));
  rig.pipe().half_close();
  assert!(!rig.run(10).await);
  let done = TestValue::Text("done".to_owned());
  rig.desk().answer("slow", done);
  assert!(rig.run(10).await);
  assert_answered(&rig, r#"{"data":{"slow":"done"}}"#);
  assert_eq!(rig.pipe().ends, 1);
}

#[tokio::test(start_paused = true)]
async fn a_long_response_in_pieces() {
  let mut rig = RigOf::<16_384>::new(Options::new());
  rig.pipe().send(&post("{ users(n: 9000) { id } }"));
  assert!(!rig.run(5_000).await);
  let pipe = rig.pipe();
  let total = pipe.received.len();
  assert!(total > 90_000, "{total} octets");
  assert_eq!(pipe.writes, total.div_ceil(16_384));
  assert_eq!(pipe.flushes, pipe.writes);
  assert!(pipe.text().ends_with(r#"{"id":8999}]}}"#));
}

#[tokio::test(start_paused = true)]
async fn a_subscription_is_served() {
  let mut rig = Rig::new(Options::new());
  let accept = "Accept: text/event-stream\r\n";
  rig
    .pipe()
    .send(&post_with("subscription { ticks }", accept));
  assert!(!rig.run(10).await);
  rig.desk().open_source();
  assert!(!rig.run(10).await);
  rig.desk().give(7);
  assert!(!rig.run(10).await);
  rig.desk().end_source();
  assert!(!rig.run(10).await);
  let text = rig.pipe().text();
  assert!(text.contains(r#"data: {"data":{"ticks":7}}"#), "{text}");
  assert!(text.contains("event: complete\n"), "{text}");
  assert_eq!(rig.desk().ended, [EndReason::Complete]);
}

#[tokio::test(start_paused = true)]
async fn a_dropped_trigger_is_no_shutdown() {
  let mut rig = Rig::new(Options::new());
  rig.trigger = None;
  assert!(!rig.run(10).await);
  rig.pipe().send(&post("{ hello }"));
  assert!(!rig.run(10).await);
  assert_answered(&rig, HELLO);
}

#[tokio::test(start_paused = true)]
async fn draining_finishes_what_runs() {
  let mut rig = Rig::new(Options::new());
  rig.pipe().send(&post("{ slow }"));
  assert!(!rig.run(10).await);
  rig.shut_down(10_000);
  assert!(!rig.run(10).await);
  rig
    .desk()
    .answer("slow", TestValue::Text("done".to_owned()));
  assert!(rig.run(10).await);
  assert_answered(&rig, r#"{"data":{"slow":"done"}}"#);
  let pipe = rig.pipe();
  assert!(pipe.text().contains("\r\nConnection: close\r\n"));
  assert!(pipe.is_closed && pipe.is_dropped);
}

#[tokio::test(start_paused = true)]
async fn a_mutation_is_answered_after_a_reset() {
  let mut rig = Rig::new(Options::new());
  rig.pipe().send(&post(TWO));
  assert!(!rig.run(10).await);
  assert!(rig.desk().is_waiting("a"));
  rig.pipe().read_fails = true;
  assert!(!rig.poll());
  assert!(rig.pipe().is_dropped);
  assert_eq!(rig.pipe().closes, 0);
  assert!(!rig.run(10_000).await);
  rig.desk().answer("a", TestValue::Int(1));
  assert!(!rig.run(10).await);
  assert!(rig.desk().is_waiting("b"));
  rig.desk().answer("b", TestValue::Int(2));
  assert!(rig.poll());
  assert_eq!(rig.desk().ended, [EndReason::Complete]);
  assert!(rig.pipe().received.is_empty());
}

#[test]
fn the_connection_is_send() {
  fn send<T: Send>(_: T) {}
  // For every application, and not for the one of the tests alone.
  fn check<A: ServerApp, H: Host<A> + Send, W: Wire, R: RuntimeLite>(conn: Conn<A, H, W, R>) {
    send(conn.serve(()));
  }
  let _ = check::<TestApp, Script, super::pipe::Near<1>, TokioRuntime>;
}
