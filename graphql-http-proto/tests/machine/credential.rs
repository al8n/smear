//! A principal that is withdrawn, or whose credential expires.

use core::time::Duration;

use graphql_http_proto::{
  Challenge, DropReason, EndReason, Expiry, Options, StaleKind, TransportState, UploadError,
};

use crate::{
  app::{Class, TestValue},
  downloads, forms,
  harness::{Ack, DownloadScript, Event, Harness, Reads, Who, check, who, who_until},
  reply::{
    CLOSE, G, NO_BODY, SLOW, VARY, VARY_DOWNLOAD, asks_for, hello, json, post, post_head,
    post_hello, reply, request, statuses,
  },
};

/// The wall clock when a harness starts.
const START: i64 = 1_700_000_000;
const REASON: &str = "withdrawn";
const REVOKED: Event = Event::Revoked { reason: REASON };
const STALE: Event = Event::Stale {
  what: StaleKind::Ticket,
};
const MUTATION: &str = "mutation { write(v: 1) }";

/// The operator, whose credential expires at `unix`.
fn until(unix: i64) -> Who {
  let challenge = Challenge::new(b"Bearer error=\"invalid_token\"").unwrap();
  who_until(Class::Operator, Some(Expiry::new(unix, challenge)))
}

/// The answer to a request whose principal was withdrawn.
fn forbidden() -> String {
  reply("403 Forbidden", &[NO_BODY, VARY, CLOSE], "")
}

/// The answer to a request whose principal expired.
fn expired() -> String {
  let challenge = "WWW-Authenticate: Bearer error=\"invalid_token\"";
  reply("401 Unauthorized", &[challenge, NO_BODY, VARY, CLOSE], "")
}

fn written() -> String {
  json("200 OK", G, r#"{"data":{"write":1}}"#)
}

/// Why each operation ended.
fn reasons(harness: &Harness) -> Vec<EndReason> {
  harness.ended().iter().map(|(_, reason)| *reason).collect()
}

fn dropped(reason: DropReason) -> Event {
  Event::OpDropped { reason }
}

/// Withdraws the principal that the last question was about.
fn revoke(harness: &mut Harness) {
  let ticket = harness.last_ticket();
  harness.revoke(ticket, REASON);
}

#[test]
fn a_revocation_before_the_result_is_403() {
  check(
    Options::new,
    |harness| {
      harness.feed(post_head(21, &[]).as_bytes());
      harness.authenticate(who(Class::Operator));
      harness.feed(b"{\"query\":\"");
      revoke(harness);
      assert_eq!(harness.transport(), TransportState::Lingering);
      assert_eq!(harness.raised(REVOKED), 1);
    },
    &forbidden(),
  );
  check(
    Options::new,
    |harness| {
      harness.feed(request(SLOW, &[]).as_bytes());
      harness.authenticate(who(Class::Operator));
      revoke(harness);
      assert_eq!(harness.transport(), TransportState::CloseAfterFlush);
      assert_eq!(reasons(harness), [EndReason::Revoked]);
      assert_eq!(harness.raised(REVOKED), 1);
    },
    &forbidden(),
  );
}

#[test]
fn a_revocation_answers_an_open_question() {
  check(
    Options::new,
    |harness| {
      harness.feed(post_hello().as_bytes());
      revoke(harness);
      assert_eq!(harness.transport(), TransportState::Open);
      assert_eq!(statuses(harness), [403]);
      assert_eq!(harness.raised(REVOKED), 1);

      harness.authenticate(who(Class::Operator));
      assert_eq!(harness.raised(STALE), 1);
      assert_eq!(statuses(harness), [403]);
      assert_eq!(harness.begun(), 0);

      harness.feed(post_hello().as_bytes());
      harness.authenticate(who(Class::Operator));
    },
    &[reply("403 Forbidden", &[NO_BODY, VARY], ""), hello(G)].concat(),
  );
}

#[test]
fn a_spent_question_is_revoked_once() {
  check(
    Options::new,
    |harness| {
      harness.feed(post_hello().as_bytes());
      revoke(harness);
      assert_eq!(harness.raised(STALE), 0);
      revoke(harness);
      assert_eq!(harness.raised(STALE), 1);
      assert_eq!(harness.raised(REVOKED), 1);
    },
    &reply("403 Forbidden", &[NO_BODY, VARY], ""),
  );
}

#[test]
fn another_ticket_leaves_the_question_open() {
  let mut other = Harness::new(Options::new());
  other.feed(post_hello().as_bytes());
  let foreign = other.last_ticket();
  check(
    Options::new,
    |harness| {
      harness.feed(post_hello().repeat(2).as_bytes());
      harness.authenticate(who(Class::Operator));
      for ticket in [harness.tickets()[0], foreign] {
        harness.revoke(ticket, REASON);
        assert_eq!(statuses(harness), [200]);
      }
      assert_eq!(harness.raised(STALE), 2);
      assert_eq!(harness.raised(REVOKED), 0);
      harness.authenticate(who(Class::Operator));
    },
    &hello(G).repeat(2),
  );
}

#[test]
fn a_revoked_question_owes_no_100() {
  check(
    Options::new,
    |harness| {
      harness.feed(post_head(21, &["Expect: 100-continue"]).as_bytes());
      revoke(harness);
      assert_eq!(harness.transport(), TransportState::Lingering);
      assert_eq!(harness.raised(REVOKED), 1);
    },
    &forbidden(),
  );
}

#[test]
fn a_revoked_question_drops_what_waited() {
  let body = format!(
    r#"{{"query":"{{ hello }}","padding":"{}"}}"#,
    "a".repeat(200 * 1024)
  );
  check(
    Options::new,
    |harness| {
      harness.feed(post(&body).as_bytes());
      assert!(!harness.read_buffer_open());
      revoke(harness);
      assert_eq!(harness.transport(), TransportState::Open);
      assert!(harness.read_buffer_open());
      // The answer to the spent question comes, and names nothing.
      harness.authenticate(who(Class::Operator));
      harness.feed(post_hello().as_bytes());
      harness.authenticate(who(Class::Operator));
    },
    &[reply("403 Forbidden", &[NO_BODY, VARY], ""), hello(G)].concat(),
  );
}

#[test]
fn a_revocation_at_a_shutdown() {
  check(
    Options::new,
    |harness| {
      harness.feed(post_hello().as_bytes());
      harness.shutdown(10_000);
      revoke(harness);
      assert_eq!(harness.transport(), TransportState::Lingering);
    },
    &forbidden(),
  );
}

#[test]
fn an_expiry_is_401_with_its_challenge() {
  check(
    Options::new,
    |harness| {
      harness.feed(request(SLOW, &[]).as_bytes());
      harness.authenticate(until(START + 5));
      harness.advance(4_999);
      assert_eq!(harness.transport(), TransportState::Open);
      harness.advance(1);
      assert_eq!(reasons(harness), [EndReason::Expired]);
    },
    &expired(),
  );
  // The wall clock alone reaches it, and the call that sees that is a poll.
  check(
    Options::new,
    |harness| {
      harness.feed(request(SLOW, &[]).as_bytes());
      harness.authenticate(until(START + 5));
      harness.set_unix(START + 5);
      harness.advance(0);
      assert_eq!(reasons(harness), [EndReason::Expired]);
    },
    &expired().replace("22:13:20", "22:13:25"),
  );
}

#[test]
fn an_expiry_during_the_content_is_401() {
  let body = asks_for("{ hello }");
  let (half, rest) = body.split_at(10);
  check(
    Options::new,
    |harness| {
      harness.feed(post_head(body.len(), &[]).as_bytes());
      harness.authenticate(until(START + 5));
      harness.feed(half.as_bytes());
      harness.advance(5_000);
      assert_eq!(harness.raised(dropped(DropReason::Expired)), 0);
    },
    &expired(),
  );
  check(
    Options::new,
    |harness| {
      harness.feed(post_head(body.len(), &[]).as_bytes());
      harness.authenticate(until(START + 5));
      harness.feed(half.as_bytes());
      harness.sleep(5_000);
      harness.feed(rest.as_bytes());
      assert_eq!(harness.raised(dropped(DropReason::Expired)), 1);
      assert_eq!(harness.begun(), 0);
    },
    &expired(),
  );
}

#[test]
fn a_wall_clock_set_back_extends_nothing() {
  check(
    Options::new,
    |harness| {
      harness.feed(request(SLOW, &[]).as_bytes());
      harness.authenticate(until(START + 5));
      harness.set_unix(START - 1_000);
      harness.advance(4_999);
      assert_eq!(harness.transport(), TransportState::Open);
      // The reply states the clock's own time.
      harness.set_unix(START);
      harness.advance(1);
    },
    &expired(),
  );
}

#[test]
fn a_mutation_that_has_begun_outlives_its_expiry() {
  check(
    Options::new,
    |harness| {
      harness.feed(post(&asks_for(MUTATION)).as_bytes());
      harness.authenticate(until(START + 5));
      harness.advance(60_000);
      harness.answer("write", TestValue::Int(1));
      assert_eq!(harness.transport(), TransportState::Open);
      assert_eq!(reasons(harness), [EndReason::Complete]);
    },
    &written(),
  );
}

#[test]
fn it_has_thirty_seconds_after_a_revocation() {
  let mutation = post(&asks_for(MUTATION));
  check(
    Options::new,
    |harness| {
      harness.feed(mutation.as_bytes());
      harness.authenticate(who(Class::Operator));
      revoke(harness);
      harness.advance(29_999);
      harness.answer("write", TestValue::Int(1));
      assert_eq!(harness.transport(), TransportState::Open);
      harness.feed(post_hello().as_bytes());
      assert_eq!(harness.tickets().len(), 2);
    },
    &written(),
  );
  check(
    Options::new,
    |harness| {
      harness.feed(mutation.as_bytes());
      harness.authenticate(who(Class::Operator));
      revoke(harness);
      harness.advance(29_999);
      assert_eq!(harness.transport(), TransportState::Open);
      harness.advance(1);
      assert_eq!(reasons(harness), [EndReason::Revoked]);
    },
    &forbidden(),
  );
}

#[test]
fn a_revocation_after_an_expiry_starts_the_bound() {
  check(
    Options::new,
    |harness| {
      harness.feed(post(&asks_for(MUTATION)).as_bytes());
      harness.authenticate(until(START + 5));
      harness.advance(10_000);
      revoke(harness);
      harness.advance(29_999);
      assert_eq!(harness.transport(), TransportState::Open);
      harness.advance(1);
      assert_eq!(reasons(harness), [EndReason::Revoked]);
    },
    &forbidden(),
  );
}

#[test]
fn a_second_revocation_does_not_extend_it() {
  check(
    Options::new,
    |harness| {
      harness.feed(post(&asks_for(MUTATION)).as_bytes());
      harness.authenticate(who(Class::Operator));
      revoke(harness);
      harness.advance(20_000);
      revoke(harness);
      harness.advance(9_999);
      assert_eq!(harness.transport(), TransportState::Open);
      harness.advance(1);
      assert_eq!(statuses(harness), [403]);
    },
    &forbidden(),
  );
}

#[test]
fn no_bound_is_now() {
  check(
    || Options::new().with_drain_timeout(Duration::ZERO),
    |harness| {
      harness.feed(post(&asks_for(MUTATION)).as_bytes());
      harness.authenticate(who(Class::Operator));
      revoke(harness);
      assert_eq!(reasons(harness), [EndReason::Revoked]);
    },
    &forbidden(),
  );
}

#[test]
fn the_ticket_of_an_earlier_request_is_stale() {
  check(
    Options::new,
    |harness| {
      harness.feed((post_hello() + &post(&asks_for("{ slow }"))).as_bytes());
      harness.authenticate(who(Class::Operator));
      let first = harness.tickets()[0];
      harness.authenticate(who(Class::Operator));
      harness.revoke(first, REASON);
      assert_eq!(harness.raised(STALE), 1);
      assert_eq!(harness.raised(REVOKED), 0);
      harness.answer("slow", TestValue::Text("done".to_owned()));
    },
    &[hello(G), json("200 OK", G, r#"{"data":{"slow":"done"}}"#)].concat(),
  );
}

#[test]
fn nothing_opens_after_a_revocation() {
  check(
    Options::new,
    |harness| {
      harness.feed(post_hello().as_bytes());
      let ticket = harness.last_ticket();
      harness.call(|connection, now| {
        connection.handle_authenticated(now, ticket, who(Class::Operator));
      });
      harness.call(|connection, now| connection.handle_revoke(now, ticket, REASON));
      harness.tick();
      assert_eq!(harness.begun(), 0);
      assert_eq!(harness.raised(dropped(DropReason::Revoked)), 1);
    },
    &forbidden(),
  );
}

#[test]
fn nothing_opens_at_an_expiry() {
  check(
    Options::new,
    |harness| {
      harness.feed(post_hello().as_bytes());
      let ticket = harness.last_ticket();
      harness.call(|connection, now| {
        connection.handle_authenticated(now, ticket, until(START + 5));
      });
      harness.sleep(5_000);
      // Nothing is sent, so the first call of this turn is a poll.
      harness.feed(b"");
      assert_eq!(harness.begun(), 0);
      assert_eq!(harness.raised(dropped(DropReason::Expired)), 1);
    },
    &expired(),
  );
}

#[test]
fn an_expiry_the_clock_cannot_reach() {
  let mut harness = Harness::new(Options::new());
  harness.set_unix(-1);
  harness.feed(post_hello().as_bytes());
  harness.authenticate(until(i64::MAX));
  assert_eq!(statuses(&harness), [200]);
  let output = harness.take_output();
  assert!(
    output.ends_with(r#"{"data":{"hello":"world"}}"#),
    "{output}"
  );
}

