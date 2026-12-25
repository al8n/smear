//! How a connection ends.

use graphql_http_proto::{EndReason, Options};

use super::{
  TWO,
  pipe::{Flush, Pipe},
  post, post_with,
  rig::Rig,
  schema::TestValue,
};

/// A connection with an answer that its client has no room for, and an operation that runs.
async fn blocked() -> Rig {
  let mut rig = Rig::new(Options::new());
  rig.pipe().room = 0;
  let nope = "GET /nope HTTP/1.1\r\nHost: x\r\n\r\n";
  rig.pipe().send(&(nope.to_owned() + &post("{ slow }")));
  assert!(!rig.run(10).await);
  assert!(rig.desk().is_waiting("slow"));
  rig
}

/// The connection is reset by what `quirk` does to its socket.
async fn assert_resets(quirk: impl FnOnce(&mut Pipe)) {
  let mut rig = blocked().await;
  quirk(&mut rig.pipe());
  assert!(rig.poll(), "it is not over in the poll that met the error");
  let pipe = rig.pipe();
  assert!(pipe.is_dropped);
  assert_eq!(pipe.closes, 0);
  drop(pipe);
  assert_eq!(rig.desk().ended, [EndReason::Reset]);
}

#[tokio::test(start_paused = true)]
async fn a_read_error_resets() {
  assert_resets(|pipe| pipe.read_fails = true).await;
}

#[tokio::test(start_paused = true)]
async fn a_write_error_resets() {
  assert_resets(|pipe| pipe.write_fails = true).await;
}

#[tokio::test(start_paused = true)]
async fn a_write_of_nothing_resets() {
  assert_resets(|pipe| pipe.takes_nothing = true).await;
}

#[tokio::test(start_paused = true)]
async fn a_failed_flush_resets() {
  assert_resets(|pipe| {
    pipe.room = usize::MAX;
    pipe.flush = Flush::Fails;
  })
  .await;
}

#[tokio::test(start_paused = true)]
async fn a_host_that_breaks_off_resets() {
  let mut rig = blocked().await;
  rig.desk().break_off();
  assert!(rig.poll());
  assert!(rig.pipe().is_dropped);
  assert_eq!(rig.desk().ended, [EndReason::Reset]);
}

/// A connection whose client is gone, and whose mutation runs.
async fn abandoned() -> Rig {
  let mut rig = Rig::new(Options::new());
  rig.pipe().send(&post(TWO));
  assert!(!rig.run(1).await);
  rig.pipe().read_fails = true;
  assert!(!rig.poll());
  assert!(rig.pipe().is_dropped);
  rig
}

#[tokio::test(start_paused = true)]
async fn a_mutation_nobody_answers_ends_by_its_deadline() {
  let mut rig = abandoned().await;
  let passes = rig.desk().passes;
  assert!(!rig.run(29_999).await);
  // One when the task began to run here, and one when the time of this was up.
  assert!(rig.desk().passes <= passes + 2, "it did not sleep");
  assert!(rig.desk().ended.is_empty());
  assert!(rig.run(2).await, "nothing woke it at its deadline");
  assert_eq!(rig.desk().ended, [EndReason::Reset]);

  let mut rig = abandoned().await;
  assert!(!rig.run(10_000).await);
  rig.shut_down(1_000);
  assert!(!rig.run(999).await);
  assert!(rig.run(2).await);
  assert_eq!(rig.desk().ended, [EndReason::Closed]);
}

#[tokio::test(start_paused = true)]
async fn lingering_half_closes_and_reads_on() {
  let mut rig = Rig::new(Options::new());
  rig.pipe().send(
    "POST /graphql HTTP/1.1\r\nHost: x\r\nContent-Type: text/plain\r\n\
     Transfer-Encoding: chunked\r\n\r\n5\r\nhello\r\n",
  );
  assert!(!rig.run(10).await);
  let text = rig.pipe().text();
  assert!(text.starts_with("HTTP/1.1 415 "), "{text}");
  assert!(rig.pipe().is_closed);
  rig.pipe().send("5\r\nhello\r\n");
  assert!(!rig.run(10).await);
  assert_eq!(rig.pipe().unread(), 0);
  rig.pipe().half_close();
  assert!(rig.run(10).await);
  assert_eq!(rig.pipe().closes, 1);
  assert!(!rig.pipe().is_reset);
}

#[tokio::test(start_paused = true)]
async fn a_close_is_bounded() {
  let mut rig = Rig::new(Options::new());
  rig.pipe().close_never_ends = true;
  let request = post_with("{ hello }", "Connection: close\r\n");
  rig.pipe().send(&request);
  assert!(!rig.run(4_999).await);
  assert!(rig.pipe().closes > 0);
  assert!(rig.run(2).await);
  assert!(rig.pipe().is_dropped);
}

#[tokio::test(start_paused = true)]
async fn an_answer_behind_the_end_of_input() {
  let mut rig = Rig::new(Options::new());
  rig.pipe().send(&post(TWO));
  rig.pipe().half_close();
  assert!(!rig.run(10).await);
  rig.desk().answer("a", TestValue::Int(1));
  assert!(!rig.run(10).await);
  rig.desk().answer("b", TestValue::Int(2));
  assert!(rig.run(10).await);
  let text = rig.pipe().text();
  assert!(text.ends_with(r#"{"data":{"a":1,"b":2}}"#), "{text}");
}
