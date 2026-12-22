//! Clients that are too slow, and clients that are slow enough.

use core::time::Duration;

use graphql_http_proto::{Event, LimitKind, Options, TransportState};

use crate::{
  app::Class,
  harness::{Ack, Harness, assert_output, check, who},
  reply::{
    CLOSE, G, NO_BODY, VARY, asks_for, hello, json, post, post_head, reply, request, statuses,
    unsupported,
  },
};

const REQUEST_RATE: Event = Event::LimitHit {
  limit: LimitKind::RequestRate,
};
const RESPONSE_RATE: Event = Event::LimitHit {
  limit: LimitKind::ResponseRate,
};

fn timed_out() -> String {
  reply("408 Request Timeout", &[NO_BODY, VARY, CLOSE], "")
}

#[test]
fn slow_content_is_408() {
  check(
    Options::new,
    |harness| {
      harness.feed(post_head(100_000, &[]).as_bytes());
      harness.authenticate(who(Class::Operator));
      for _ in 0..29 {
        harness.feed(&[b' '; 512]);
        harness.advance(1_000);
      }
      harness.feed(&[b' '; 512]);
      harness.advance(999);
      assert_eq!(harness.transport(), TransportState::Open);
      harness.advance(1);
      assert_eq!(harness.transport(), TransportState::Lingering);
      assert_eq!(harness.raised(REQUEST_RATE), 1);
    },
    &timed_out(),
  );
}

#[test]
fn content_at_the_rate_goes_on() {
  let mut body = asks_for("{ hello }").into_bytes();
  body.resize(90 * 2_048 + 1, b' ');
  check(
    Options::new,
    |harness| {
      harness.feed(post_head(body.len(), &[]).as_bytes());
      harness.authenticate(who(Class::Operator));
      for octets in body.as_chunks::<2_048>().0 {
        harness.feed(octets);
        harness.advance(1_000);
      }
      harness.feed(b" ");
      assert_eq!(harness.transport(), TransportState::Open);
      assert_eq!(harness.raised(REQUEST_RATE), 0);
    },
    &hello(G),
  );
}

#[test]
fn content_that_stops_is_answered_once() {
  check(
    Options::new,
    |harness| {
      harness.feed(post_head(21, &[]).as_bytes());
      harness.authenticate(who(Class::Operator));
      harness.feed(b"{\"query\":\"");
      harness.advance(30_000);
      assert_eq!(harness.transport(), TransportState::Lingering);
      assert_eq!(statuses(harness), [408]);
      assert_eq!(harness.raised(REQUEST_RATE), 0);
    },
    &timed_out(),
  );
}

#[test]
fn a_rest_that_drips_is_cut() {
  let fields = ["Content-Type: text/plain", "Content-Length: 100"];
  let head = request("POST /graphql", &fields);
  check(
    Options::new,
    |harness| {
      harness.feed(head.as_bytes());
      for _ in 0..2 {
        harness.advance(10_000);
        harness.feed(b"a");
      }
      harness.advance(9_999);
      assert_eq!(harness.transport(), TransportState::Open);
      harness.advance(1);
      assert_eq!(harness.transport(), TransportState::Closed);
      assert_eq!(harness.raised(REQUEST_RATE), 1);
    },
    &unsupported(),
  );
}

/// A new connection that has the answer to `{ big(n: 200000) }` for a client at `bytes_per_sec`.
fn read_at(bytes_per_sec: u32) -> Harness {
  let mut harness = Harness::new(Options::new());
  harness.set_ack(Ack::Paced { bytes_per_sec });
  harness.feed(post(&asks_for("{ big(n: 200000) }")).as_bytes());
  harness.authenticate(who(Class::Operator));
  harness
}

#[test]
fn a_slow_reader_is_closed() {
  let mut harness = read_at(512);
  harness.advance(29_999);
  assert_eq!(harness.transport(), TransportState::Open);
  harness.advance(1);
  assert_eq!(harness.transport(), TransportState::Closed);
  assert_eq!(harness.queued(), 0);
  assert_eq!(harness.raised(RESPONSE_RATE), 1);
}

#[test]
fn a_reader_at_the_rate_is_served() {
  let mut harness = read_at(2_048);
  harness.advance(100_000);
  assert_eq!(harness.transport(), TransportState::Open);
  assert_eq!(harness.raised(RESPONSE_RATE), 0);
  let body = format!(r#"{{"data":{{"big":"{}"}}}}"#, "x".repeat(200_000));
  assert_output(&harness, &json("200 OK", G, &body), "the whole reply");
}

#[test]
fn a_wait_of_the_machines_own_is_not_measured() {
  check(
    Options::new,
    |harness| {
      harness.feed(post_head(21, &[]).as_bytes());
      harness.feed(b"{\"query\":\"");
      harness.advance(100_000);
      assert_eq!(harness.transport(), TransportState::Open);
      assert!(harness.events().is_empty());
    },
    "",
  );
}

#[test]
fn a_zero_window_measures_nothing() {
  check(
    || Options::new().with_rate_window(Duration::ZERO),
    |harness| {
      harness.feed(post_head(21, &[]).as_bytes());
      harness.authenticate(who(Class::Operator));
      for _ in 0..10 {
        harness.feed(b" ");
        harness.advance(20_000);
      }
      assert_eq!(harness.transport(), TransportState::Open);
      assert!(harness.events().is_empty());
    },
    "",
  );
}
