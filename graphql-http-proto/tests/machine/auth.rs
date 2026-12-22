//! Who sent a request.

use graphql_http_proto::{Challenge, Denial, Event, Expiry, Options, StaleKind, TransportState};

use crate::{
  app::{Class, TestValue},
  harness::{Ack, Harness, assert_output, check, who, who_until},
  reply::{
    CLOSE, G, NO_BODY, VARY, asks_for, hello, json, one_error, post, post_head, post_hello, reply,
    request, statuses,
  },
};

const CHALLENGE: &str = "WWW-Authenticate: Bearer error=\"invalid_token\"";

const STALE: Event = Event::Stale {
  what: StaleKind::Ticket,
};

fn challenge() -> Challenge {
  Challenge::new(b"Bearer error=\"invalid_token\"").unwrap()
}

#[test]
fn denials() {
  let rows: [(Denial, &str, &[&str]); 4] = [
    (
      Denial::Unauthenticated(challenge()),
      "401 Unauthorized",
      &[CHALLENGE, NO_BODY, VARY],
    ),
    (Denial::Forbidden, "403 Forbidden", &[NO_BODY, VARY]),
    (
      Denial::Quota {
        retry_after: Some(30),
      },
      "429 Too Many Requests",
      &["Retry-After: 30", NO_BODY, VARY],
    ),
    (
      Denial::Quota { retry_after: None },
      "429 Too Many Requests",
      &[NO_BODY, VARY],
    ),
  ];
  for (denial, status, fields) in rows {
    check(
      Options::new,
      |harness| {
        harness.feed(post_hello().as_bytes());
        harness.authenticate(Err(denial.clone()));
        assert_eq!(harness.transport(), TransportState::Open);
        assert_eq!(harness.begun(), 0);
      },
      &reply(status, fields, ""),
    );
  }
}

#[test]
fn a_denial_with_much_to_come_closes() {
  check(
    || Options::new().with_discard_max(10),
    |harness| {
      harness.feed(post_head(21, &[]).as_bytes());
      harness.authenticate(Err(Denial::Unauthenticated(challenge())));
      assert_eq!(harness.transport(), TransportState::Lingering);
    },
    &reply("401 Unauthorized", &[CHALLENGE, NO_BODY, VARY, CLOSE], ""),
  );
}

#[test]
fn an_answer_that_has_expired_is_a_denial() {
  check(
    Options::new,
    |harness| {
      harness.feed(post_hello().as_bytes());
      let expiry = Expiry {
        unix: 1_700_000_000,
        challenge: challenge(),
      };
      harness.authenticate(who_until(Class::Operator, Some(expiry)));
      assert_eq!(harness.begun(), 0);
    },
    &reply("401 Unauthorized", &[CHALLENGE, NO_BODY, VARY], ""),
  );
}

#[test]
fn each_request_asks_again() {
  let mutation = post(&asks_for("mutation { write }"));
  let mut harness = Harness::new(Options::new());
  harness.feed(mutation.repeat(2).as_bytes());

  harness.authenticate(who(Class::Operator));
  harness.answer("write", TestValue::Int(1));
  assert_eq!(
    harness.take_output(),
    json("200 OK", G, r#"{"data":{"write":1}}"#)
  );

  harness.authenticate(who(Class::Agent));
  let output = harness.take_output();
  assert!(
    output.starts_with("HTTP/1.1 400 Bad Request\r\n"),
    "{output}"
  );
  one_error(&output, "400 Bad Request", G);
  assert_eq!(harness.begun(), 1);
}

#[test]
fn an_answer_to_another_question_is_stale() {
  let mut other = Harness::new(Options::new());
  other.feed(post_hello().as_bytes());

  let mut harness = Harness::new(Options::new());
  harness.feed(post_hello().repeat(2).as_bytes());
  harness.authenticate(who(Class::Operator));
  assert_eq!(harness.take_output(), hello(G));

  let first = harness.tickets()[0];
  for ticket in [first, other.tickets()[0]] {
    harness.authenticate_ticket(ticket, who(Class::Operator));
    assert_eq!(harness.events().last(), Some(&STALE));
    assert_output(&harness, "", "a stale answer");
  }
  assert_eq!(
    harness
      .events()
      .iter()
      .filter(|&&event| event == STALE)
      .count(),
    2
  );
  harness.authenticate(who(Class::Operator));
  assert_eq!(harness.take_output(), hello(G));
}

#[test]
fn an_answer_after_the_end_is_stale() {
  let mut harness = Harness::new(Options::new());
  harness.set_ack(Ack::Hold);
  let input = request("GET /nope", &[]) + &post_hello();
  harness.feed(input.as_bytes());
  harness.advance(30_000);
  assert_eq!(harness.transport(), TransportState::Closed);
  harness.authenticate(who(Class::Operator));
  assert_eq!(harness.events().last(), Some(&STALE));
  assert_eq!(harness.begun(), 0);
  assert_eq!(statuses(&harness), [404]);
}

#[test]
fn a_body_waits_for_the_answer() {
  let body = format!(
    r#"{{"query":"{{ hello }}","padding":"{}"}}"#,
    "a".repeat(200 * 1024)
  );
  check(
    Options::new,
    |harness| {
      harness.feed(post(&body).as_bytes());
      assert!(!harness.read_buffer_open());
      harness.advance(1_000_000);
      assert_eq!(harness.transport(), TransportState::Open);
      assert_output(harness, "", "before the answer");
      harness.authenticate(who(Class::Operator));
    },
    &hello(G),
  );
}
