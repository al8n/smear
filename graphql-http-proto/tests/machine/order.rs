//! Requests and answers in their order.

use core::num::NonZeroU32;

use graphql_http_proto::{EndReason, Event, Options, StaleKind, TransportState};
use graphql_proto::session::{FieldError, SourceEnd};

use crate::{
  app::{Class, TestValue},
  harness::{Ack, Harness, Seen, assert_output, check, every_split, who},
  reply::{
    CLOSE, G, GET_J, NO_BODY, SLOW, VARY, asks_for, hello, json, not_found, post, post_head,
    post_hello, reply, request, statuses,
  },
};

const SLOW_BODY: &str = r#"{"data":{"slow":"done"}}"#;

fn done() -> TestValue {
  TestValue::Text("done".to_owned())
}

/// The answer to `{ slow }` once it is `done`, behind which the connection closes.
fn slow_and_closed(media: &str) -> String {
  let length = format!("Content-Length: {}", SLOW_BODY.len());
  reply("200 OK", &[media, &length, VARY, CLOSE], SLOW_BODY)
}

#[test]
fn two_requests_read_their_own_head() {
  let body = asks_for("{ tag }");
  let tagged = |tag: &str| post_head(body.len(), &[&format!("X-Tag: {tag}")]) + &body;
  check(
    Options::new,
    |harness| {
      harness.feed([tagged("a"), tagged("b")].concat().as_bytes());
      harness.authenticate(who(Class::Operator));
      harness.authenticate(who(Class::Operator));
    },
    &[
      json("200 OK", G, r#"{"data":{"tag":"a"}}"#),
      json("200 OK", G, r#"{"data":{"tag":"b"}}"#),
    ]
    .concat(),
  );
}

#[test]
fn answers_in_any_order_give_the_same_octets() {
  for order in [["a", "b"], ["b", "a"]] {
    check(
      Options::new,
      |harness| {
        harness.feed(post(&asks_for("{ a: slow b: slow }")).as_bytes());
        harness.authenticate(who(Class::Operator));
        for key in order {
          harness.answer(key, TestValue::Text(key.to_owned()));
        }
      },
      &json("200 OK", G, r#"{"data":{"a":"a","b":"b"}}"#),
    );
  }
}

#[test]
fn pipelined_requests_answer_in_order() {
  check(
    Options::new,
    |harness| {
      harness.feed(post(&asks_for("{ slow }")).repeat(2).as_bytes());
      for asked in 1..=2 {
        assert_eq!(harness.tickets().len(), asked);
        harness.authenticate(who(Class::Operator));
        assert_eq!(harness.tickets().len(), asked);
        harness.answer("slow", done());
      }
    },
    &json("200 OK", G, SLOW_BODY).repeat(2),
  );
}

#[test]
fn a_half_close_behind_two_requests_serves_both() {
  check(
    Options::new,
    |harness| {
      harness.feed(post(&asks_for("{ slow }")).repeat(2).as_bytes());
      harness.eof();
      for _ in 0..2 {
        harness.authenticate(who(Class::Operator));
        harness.answer("slow", done());
      }
      assert_eq!(harness.transport(), TransportState::CloseAfterFlush);
    },
    &[json("200 OK", G, SLOW_BODY), slow_and_closed(G)].concat(),
  );
}

#[test]
fn a_half_close_behind_a_gets_content_serves_what_follows() {
  let slow = request(SLOW, &["Content-Length: 5"]) + "hello";
  let script = |harness: &mut Harness, input: &str| {
    harness.feed(input.as_bytes());
    harness.authenticate(who(Class::Operator));
    harness.eof();
    assert_eq!(harness.transport(), TransportState::Open);
    harness.answer("slow", done());
    assert_eq!(harness.transport(), TransportState::CloseAfterFlush);
  };
  check(
    Options::new,
    |harness| script(harness, &(slow.clone() + &request("GET /nope", &[]))),
    &[
      json("200 OK", GET_J, SLOW_BODY),
      reply("404 Not Found", &[NO_BODY, CLOSE], ""),
    ]
    .concat(),
  );
  check(
    Options::new,
    |harness| script(harness, &slow),
    &slow_and_closed(GET_J),
  );
}

#[test]
fn an_operation_waits_for_room() {
  let body = asks_for("{ hello }");
  let options = Options::new().with_transmit_high_water(NonZeroU32::MIN);
  let mut harness = Harness::new(options);
  harness.set_ack(Ack::Hold);
  harness.feed(post_head(body.len(), &["Expect: 100-continue"]).as_bytes());
  harness.authenticate(who(Class::Operator));
  assert_eq!(harness.queued(), "HTTP/1.1 100 \r\n\r\n".len());
  harness.feed(body.as_bytes());
  assert_eq!(harness.begun(), 0);

  let queued = harness.queued();
  let wants_poll = harness.call(|connection, now| {
    connection.handle_transmitted(now, queued);
    connection.wants_poll()
  });
  assert!(wants_poll);
  harness.set_ack(Ack::Whole);
  harness.tick();
  assert_eq!(harness.begun(), 1);
  assert_output(&harness, &hello(G), "once there is room");
}

#[test]
fn every_split_gives_the_same_octets_and_actions() {
  let input = post_hello();
  every_split(input.as_bytes(), 2, |cuts| {
    let mut harness = Harness::new(Options::new());
    harness.feed_split(input.as_bytes(), cuts);
    harness.authenticate(who(Class::Operator));
    assert_output(&harness, &hello(G), &format!("cut at {cuts:?}"));
    assert!(matches!(
      harness.actions(),
      [
        Seen::Authenticate { .. },
        Seen::OpEnded {
          reason: EndReason::Complete,
          ..
        },
      ]
    ));
    assert_eq!(statuses(&harness), [200]);
  });
}

#[test]
fn a_late_answer_is_stale() {
  let mut harness = Harness::new(Options::new());
  harness.feed(request(SLOW, &[]).as_bytes());
  harness.authenticate(who(Class::Operator));
  let token = harness.waiting("slow");
  harness.call(|connection, now| connection.handle_resolved(now, token, done()));
  harness.tick();
  assert_eq!(harness.take_output(), json("200 OK", GET_J, SLOW_BODY));

  let (op, reason) = harness.ended()[0];
  assert_eq!((op, reason), (token.op(), EndReason::Complete));
  let events = harness.events().len();
  let actions = harness.actions().len();
  harness.call(|connection, now| connection.handle_resolved(now, token, done()));
  harness.call(|connection, now| {
    connection.handle_field_error(now, token, FieldError::new("late"));
  });
  harness.call(|connection, now| connection.handle_source_opened(now, op, Ok(())));
  harness.call(|connection, now| connection.handle_source_event(now, op, done()));
  harness.call(|connection, now| connection.handle_source_ended(now, op, SourceEnd::Complete));
  harness.tick();
  let stale = Event::Stale {
    what: StaleKind::Operation,
  };
  assert_eq!(harness.events()[events..], [stale; 5]);
  assert_eq!(harness.actions().len(), actions);
  assert_output(&harness, "", "after five late answers");

  // The connection still serves.
  harness.feed(request("GET /nope", &[]).as_bytes());
  assert_eq!(harness.take_output(), not_found());
}
