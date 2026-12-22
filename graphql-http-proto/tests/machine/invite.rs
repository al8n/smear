//! A client that asks before it sends its content.

use graphql_http_proto::{Challenge, Denial, Options, TransportState};

use crate::{
  app::{Class, TestValue},
  harness::{Ack, Harness, check, who},
  reply::{
    CLOSE, G, GET_J, NO_BODY, SLOW, VARY, asks_for, hello, post_head, reply, request, statuses,
  },
};

const EXPECT: &str = "Expect: 100-continue";
const CONTINUE: &str = "HTTP/1.1 100 \r\n\r\n";

#[test]
fn the_content_is_invited() {
  let body = asks_for("{ hello }");
  let head = post_head(body.len(), &[EXPECT]);
  check(
    Options::new,
    |harness| {
      harness.feed(head.as_bytes());
      harness.authenticate(who(Class::Operator));
      harness.feed(body.as_bytes());
    },
    &(CONTINUE.to_owned() + &hello(G)),
  );

  let challenge = "WWW-Authenticate: Bearer";
  check(
    Options::new,
    |harness| {
      harness.feed(head.as_bytes());
      let denial = Denial::Unauthenticated(Challenge::new(b"Bearer").unwrap());
      harness.authenticate(Err(denial));
      assert_eq!(harness.transport(), TransportState::Lingering);
    },
    &reply("401 Unauthorized", &[challenge, NO_BODY, VARY, CLOSE], ""),
  );

  // HTTP/1.0 has no interim response.
  let old = head.replacen("HTTP/1.1", "HTTP/1.0", 1);
  check(
    Options::new,
    |harness| {
      harness.feed(old.as_bytes());
      harness.authenticate(who(Class::Operator));
      harness.feed(body.as_bytes());
      assert_eq!(harness.transport(), TransportState::CloseAfterFlush);
    },
    &reply(
      "200 OK",
      &[G, "Content-Length: 26", VARY, CLOSE],
      r#"{"data":{"hello":"world"}}"#,
    ),
  );
}

#[test]
fn a_get_is_not_invited() {
  let body = r#"{"data":{"slow":"done"}}"#;
  let length = format!("Content-Length: {}", body.len());
  check(
    Options::new,
    |harness| {
      harness.feed(request(SLOW, &["Content-Length: 5", EXPECT]).as_bytes());
      harness.authenticate(who(Class::Operator));
      harness.advance(100_000);
      assert_eq!(harness.transport(), TransportState::Open);
      harness.answer("slow", TestValue::Text("done".to_owned()));
      assert_eq!(harness.transport(), TransportState::Lingering);
    },
    &reply("200 OK", &[GET_J, &length, VARY, CLOSE], body),
  );
}

#[test]
fn the_clock_for_the_content_starts_when_the_invitation_is_out() {
  let mut harness = Harness::new(Options::new());
  harness.set_ack(Ack::Hold);
  harness.feed(post_head(21, &[EXPECT]).as_bytes());
  harness.authenticate(who(Class::Operator));
  harness.advance(20_000);
  assert_eq!(harness.transport(), TransportState::Open);
  harness.ack(CONTINUE.len());
  harness.advance(29_999);
  assert_eq!(harness.transport(), TransportState::Open);
  assert!(statuses(&harness).is_empty());
  harness.advance(1);
  assert_eq!(statuses(&harness), [408]);
}

#[test]
fn content_that_stops_is_408() {
  check(
    Options::new,
    |harness| {
      harness.feed(post_head(21, &[]).as_bytes());
      harness.authenticate(who(Class::Operator));
      harness.feed(b"{\"query\":\"");
      harness.advance(29_999);
      assert_eq!(harness.transport(), TransportState::Open);
      harness.advance(1);
      assert_eq!(harness.transport(), TransportState::Lingering);
      assert_eq!(harness.begun(), 0);
    },
    &reply("408 Request Timeout", &[NO_BODY, VARY, CLOSE], ""),
  );
}
