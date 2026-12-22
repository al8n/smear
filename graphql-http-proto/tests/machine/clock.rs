//! Clocks that are wrong.

use graphql_http_proto::{Event, Options, TransportState};

use crate::{
  harness::{Harness, check},
  reply::{NO_BODY, request, undated},
};

/// How often `wanted` was raised.
fn count(harness: &Harness, wanted: Event) -> usize {
  let events = harness.events().iter();
  events.filter(|&&event| event == wanted).count()
}

#[test]
fn a_clock_no_date_can_state() {
  check(
    Options::new,
    |harness| {
      harness.set_unix(i64::MAX);
      harness.feed(request("GET /nope", &[]).as_bytes());
      harness.feed(request("GET /nope", &[]).as_bytes());
      assert_eq!(count(harness, Event::ClockUnreasonable), 1);
    },
    &undated("404 Not Found", &[NO_BODY], "").repeat(2),
  );
}

#[test]
fn both_clocks_can_be_wrong_at_once() {
  let mut harness = Harness::new(Options::new());
  harness.sleep(1_000);
  harness.tick();
  assert!(harness.events().is_empty());

  harness.rewind(500);
  harness.set_unix(i64::MAX);
  harness.tick();
  let faults = [Event::ClockWentBackwards, Event::ClockUnreasonable];
  assert_eq!(harness.events(), faults);
  harness.tick();
  assert_eq!(harness.events(), faults);
}

#[test]
fn a_rewound_clock_moves_no_deadline() {
  let mut harness = Harness::new(Options::new());
  harness.feed(b"GET /nope HTTP/1.1\r\n");
  harness.sleep(5_000);
  harness.tick();
  harness.rewind(3_000);
  harness.tick();
  assert_eq!(count(&harness, Event::ClockWentBackwards), 1);
  harness.advance(7_999);
  assert_eq!(harness.transport(), TransportState::Open);
  harness.advance(1);
  assert_eq!(harness.transport(), TransportState::Closed);
}
