//! How long the connection waits for its client.

use core::time::Duration;

use graphql_http_proto::{Event, Options, TransportState};

use crate::{
  harness::{Ack, Harness, assert_output, check},
  reply::{not_found, request, unsupported, unsupported_and_closed},
};

/// The first half of `GET /nope`, and what completes it.
const HALF: &[u8] = b"GET /nope HTTP/1.1\r\n";
const REST: &[u8] = b"Host: x\r\n\r\n";

/// A request that is refused over its type, with 100 octets of content to come.
fn counted() -> String {
  request(
    "POST /graphql",
    &["Content-Type: text/plain", "Content-Length: 100"],
  )
}

/// Options that measure no rate, so that a row tests the one timer it names.
fn no_rates() -> Options {
  Options::new().with_rate_window(Duration::ZERO)
}

/// The connection is still at `level` after `ms` less one, and is closed after `ms`.
fn closes_after(harness: &mut Harness, ms: u64, level: TransportState) {
  harness.advance(ms - 1);
  assert_eq!(harness.transport(), level, "at {} ms", ms - 1);
  harness.advance(1);
  assert_eq!(harness.transport(), TransportState::Closed, "at {ms} ms");
}

#[test]
fn a_head_has_ten_seconds_in_all() {
  check(
    Options::new,
    |harness| {
      harness.feed(HALF);
      harness.feed(b"X: ");
      for _ in 0..9 {
        harness.advance(1_000);
        harness.feed(b"a");
      }
      closes_after(harness, 1_000, TransportState::Open);
    },
    "",
  );
}

#[test]
fn each_head_has_ten_seconds_of_its_own() {
  check(
    Options::new,
    |harness| {
      harness.feed(HALF);
      harness.advance(9_000);
      harness.feed(&[REST, HALF].concat());
      closes_after(harness, 10_000, TransportState::Open);
    },
    &not_found(),
  );
}

#[test]
fn a_late_loop_does_not_cut_a_head_that_arrived() {
  check(
    Options::new,
    |harness| {
      harness.feed(HALF);
      harness.sleep(10_500);
      harness.feed(REST);
      assert_eq!(harness.transport(), TransportState::Open);
    },
    &not_found(),
  );
  check(
    Options::new,
    |harness| {
      harness.feed(HALF);
      harness.sleep(10_500);
      harness.tick();
      assert_eq!(harness.transport(), TransportState::Closed);
    },
    "",
  );
}

#[test]
fn a_late_loop_does_not_time_out_what_arrived() {
  check(
    Options::new,
    |harness| {
      harness.sleep(60_001);
      harness.feed(request("GET /nope", &[]).as_bytes());
      assert_eq!(harness.transport(), TransportState::Open);
    },
    &not_found(),
  );
  check(
    Options::new,
    |harness| {
      harness.sleep(60_001);
      harness.tick();
      assert_eq!(harness.transport(), TransportState::Closed);
    },
    "",
  );
}

#[test]
fn an_idle_connection_closes() {
  let mut harness = Harness::new(Options::new());
  closes_after(&mut harness, 60_000, TransportState::Open);

  // The time after an answer starts when the answer is written, not when it is queued.
  let mut harness = Harness::new(Options::new());
  harness.set_ack(Ack::Hold);
  harness.feed(request("GET /nope", &[]).as_bytes());
  harness.advance(10_000);
  harness.ack(harness.queued());
  closes_after(&mut harness, 60_000, TransportState::Open);
  assert_output(&harness, &not_found(), "after an answer");
}

#[test]
fn a_rest_that_stops_closes() {
  check(
    no_rates,
    |harness| {
      harness.feed(counted().as_bytes());
      harness.advance(20_000);
      harness.feed(&[b'a'; 50]);
      closes_after(harness, 30_000, TransportState::Open);
    },
    &unsupported(),
  );
}

#[test]
fn a_write_that_stalls_closes() {
  let stalled = |options: Options| {
    let mut harness = Harness::new(options);
    harness.set_ack(Ack::Hold);
    harness.feed(request("GET /nope", &[]).as_bytes());
    harness
  };
  let mut harness = stalled(Options::new());
  closes_after(&mut harness, 30_000, TransportState::Open);
  assert_eq!(harness.queued(), 0);

  let mut harness = stalled(no_rates());
  harness.advance(29_999);
  harness.ack(1);
  closes_after(&mut harness, 30_000, TransportState::Open);
}

#[test]
fn a_write_that_ends_behind_a_cut_is_no_mistake() {
  let mut harness = Harness::new(Options::new());
  harness.set_ack(Ack::Hold);
  harness.feed(request("GET /nope", &[]).as_bytes());
  // The driver has written this and waits for its flush. What it reads meanwhile is told first, and
  // that call finds the write's time over.
  let under_way = harness.queued();
  harness.sleep(30_000);
  harness.feed(HALF);
  assert_eq!(harness.transport(), TransportState::Closed);
  harness.call(|connection, now| connection.handle_transmitted(now, under_way));
  harness.tick();
  let mut events = harness.events().iter();
  assert!(!events.any(|event| matches!(event, Event::Stale { .. })));
  assert!(harness.finished());
}

#[test]
fn zero_is_no_limit() {
  const LONG: u64 = 1_000_000_000;
  let waits: [(&str, Options, &[u8], Ack); 4] = [
    (
      "header",
      no_rates().with_header_timeout(Duration::ZERO),
      HALF,
      Ack::Whole,
    ),
    (
      "idle",
      no_rates().with_idle_timeout(Duration::ZERO),
      b"",
      Ack::Whole,
    ),
    (
      "body idle",
      no_rates().with_body_idle_timeout(Duration::ZERO),
      &counted().into_bytes(),
      Ack::Whole,
    ),
    (
      "write stall",
      no_rates().with_write_stall_timeout(Duration::ZERO),
      &request("GET /nope", &[]).into_bytes(),
      Ack::Hold,
    ),
  ];
  for (name, options, sent, ack) in waits {
    let mut harness = Harness::new(options);
    harness.set_ack(ack);
    harness.feed(sent);
    let queued = harness.queued();
    harness.advance(LONG);
    assert_eq!(harness.transport(), TransportState::Open, "{name}");
    assert_eq!(harness.queued(), queued, "{name}");
  }

  // This one reads the other way: it does not linger.
  check(
    || Options::new().with_linger_timeout(Duration::ZERO),
    |harness| {
      let fields = ["Content-Type: text/plain", "Transfer-Encoding: chunked"];
      harness.feed(request("POST /graphql", &fields).as_bytes());
      assert_eq!(harness.transport(), TransportState::CloseAfterFlush);
    },
    &unsupported_and_closed(),
  );
}
