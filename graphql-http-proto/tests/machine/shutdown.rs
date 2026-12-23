//! A server that shuts down, and a transport that fails.

use graphql_http_proto::{DropReason, EndReason, Options, StaleKind, TransportState};

use crate::{
  app::{Class, TestValue},
  harness::{Event, Harness, check, who},
  reply::{CLOSE, G, SLOW, VARY, asks_for, post, post_head, post_hello, reply, request},
};

/// A reply with the JSON `body`, behind which the connection closes.
fn last(body: &str) -> String {
  let length = format!("Content-Length: {}", body.len());
  reply("200 OK", &[G, &length, VARY, CLOSE], body)
}

fn hello_last() -> String {
  last(r#"{"data":{"hello":"world"}}"#)
}

fn slow_last() -> String {
  last(r#"{"data":{"slow":"done"}}"#)
}

fn slow() -> String {
  post(&asks_for("{ slow }"))
}

fn done() -> TestValue {
  TestValue::Text("done".to_owned())
}

/// Why each operation ended.
fn reasons(harness: &Harness) -> Vec<EndReason> {
  harness.ended().iter().map(|(_, reason)| *reason).collect()
}

#[test]
fn an_idle_connection_closes_at_once() {
  check(
    Options::new,
    |harness| {
      harness.shutdown(10_000);
      assert_eq!(harness.transport(), TransportState::CloseAfterFlush);
    },
    "",
  );
}

#[test]
fn a_request_in_flight_is_answered() {
  check(
    Options::new,
    |harness| {
      harness.feed(slow().as_bytes());
      harness.authenticate(who(Class::Operator));
      harness.shutdown(10_000);
      assert_eq!(harness.transport(), TransportState::Draining);
      harness.answer("slow", done());
      assert_eq!(harness.transport(), TransportState::CloseAfterFlush);
    },
    &slow_last(),
  );
}

#[test]
fn content_still_arriving_at_a_shutdown_is_answered() {
  let body = asks_for("{ hello }");
  let (half, rest) = body.split_at(10);
  check(
    Options::new,
    |harness| {
      harness.feed(post_head(body.len(), &[]).as_bytes());
      harness.authenticate(who(Class::Operator));
      harness.feed(half.as_bytes());
      harness.shutdown(10_000);
      harness.feed(rest.as_bytes());
    },
    &hello_last(),
  );
}

#[test]
fn a_question_open_at_a_shutdown_is_answered() {
  check(
    Options::new,
    |harness| {
      harness.feed(post_hello().as_bytes());
      harness.shutdown(10_000);
      harness.authenticate(who(Class::Operator));
    },
    &hello_last(),
  );
}

#[test]
fn the_grace_ends_everything() {
  for query in ["{ slow }", "mutation { write(v: 1) }"] {
    check(
      Options::new,
      |harness| {
        harness.feed(post(&asks_for(query)).as_bytes());
        harness.authenticate(who(Class::Operator));
        harness.shutdown(10_000);
        harness.advance(9_999);
        assert_eq!(harness.transport(), TransportState::Draining);
        harness.advance(1);
        assert_eq!(harness.transport(), TransportState::Closed);
        assert_eq!(reasons(harness), [EndReason::Closed]);
        assert!(harness.finished());
      },
      "",
    );
  }
}

#[test]
fn a_request_behind_is_not_read() {
  check(
    Options::new,
    |harness| {
      harness.feed(slow().repeat(2).as_bytes());
      harness.authenticate(who(Class::Operator));
      harness.shutdown(10_000);
      harness.answer("slow", done());
      assert_eq!(harness.tickets().len(), 1);
    },
    &slow_last(),
  );
}

#[test]
fn a_second_shutdown_only_shortens() {
  let closing = |graces: &[u64]| {
    let mut harness = Harness::new(Options::new());
    harness.feed(slow().as_bytes());
    harness.authenticate(who(Class::Operator));
    for &grace in graces {
      harness.shutdown(grace);
    }
    harness
  };
  for (graces, end) in [
    (&[10_000, 20_000][..], 10_000),
    (&[10_000, 20_000, 1_000][..], 1_000),
  ] {
    let mut harness = closing(graces);
    harness.advance(end - 1);
    assert_eq!(harness.transport(), TransportState::Draining, "{graces:?}");
    harness.advance(1);
    assert_eq!(harness.transport(), TransportState::Closed, "{graces:?}");
  }
}

#[test]
fn no_grace_is_now() {
  check(
    Options::new,
    |harness| {
      harness.feed(slow().as_bytes());
      harness.authenticate(who(Class::Operator));
      harness.shutdown(0);
      assert_eq!(harness.transport(), TransportState::Closed);
      assert_eq!(reasons(harness), [EndReason::Closed]);
    },
    "",
  );
}

/// Nothing is owed and nothing runs.
fn assert_over(harness: &mut Harness) {
  assert_eq!(harness.transport(), TransportState::Closed);
  assert_eq!(harness.queued(), 0);
  let next = harness.call(|connection, _| connection.poll_timeout());
  assert_eq!(next, None);
  assert!(harness.finished());
}

#[test]
fn a_reset_ends_everything() {
  let dropped = Event::OpDropped {
    reason: DropReason::Closed,
  };

  // An operation that runs.
  let mut harness = Harness::new(Options::new());
  harness.feed(request(SLOW, &[]).as_bytes());
  harness.authenticate(who(Class::Operator));
  harness.reset();
  assert_over(&mut harness);
  assert_eq!(reasons(&harness), [EndReason::Reset]);
  assert_eq!(harness.raised(dropped), 0);

  // One that is ready, and has not opened.
  let mut harness = Harness::new(Options::new());
  harness.feed(request(SLOW, &[]).as_bytes());
  let ticket = harness.last_ticket();
  harness.call(|connection, now| {
    connection.handle_authenticated(now, ticket, who(Class::Operator));
  });
  harness.reset();
  assert_over(&mut harness);
  assert!(reasons(&harness).is_empty());
  assert_eq!(harness.raised(dropped), 1);
  assert_eq!(harness.begun(), 0);

  // A question that is open.
  let mut harness = Harness::new(Options::new());
  harness.feed(request(SLOW, &[]).as_bytes());
  harness.reset();
  assert_over(&mut harness);
  assert!(harness.events().is_empty());
  harness.authenticate(who(Class::Operator));
  let stale = Event::Stale {
    what: StaleKind::Ticket,
  };
  assert_eq!(harness.events(), [stale]);
  assert_eq!(harness.begun(), 0);
}
