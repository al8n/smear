//! What becomes of the rest of a request that was answered early, and of the connection.

use core::num::NonZeroU32;

use graphql_http_proto::{Options, TransportState};

use crate::{
  harness::{Ack, Harness, assert_output, check},
  reply::{
    CLOSE, NO_BODY, answers, not_found, reply, request, statuses, unsupported,
    unsupported_and_closed,
  },
};

const TEXT: &str = "Content-Type: text/plain";

/// A POST that is refused over its type, with its content framed by `framing`.
fn refused(framing: &[&str]) -> String {
  let mut fields = vec![TEXT];
  fields.extend(framing);
  request("POST /graphql", &fields)
}

fn chunked() -> String {
  refused(&["Transfer-Encoding: chunked"])
}

fn not_found_and_closed() -> String {
  reply("404 Not Found", &[NO_BODY, CLOSE], "")
}

/// Options under which one queued reply is over the high-water mark.
fn one_reply() -> Options {
  Options::new().with_transmit_high_water(NonZeroU32::MIN)
}

#[test]
fn a_counted_rest_is_dropped() {
  let input = [
    refused(&["Content-Length: 100"]),
    "a".repeat(100),
    request("GET /nope", &[]),
  ]
  .concat();
  answers(
    Options::new,
    input,
    &[unsupported(), not_found()].concat(),
    TransportState::Open,
  );
}

#[test]
fn a_kept_rest_that_never_comes() {
  check(
    Options::new,
    |harness| {
      harness.feed(refused(&["Content-Length: 100"]).as_bytes());
      harness.feed(&[b'a'; 50]);
      assert_eq!(harness.transport(), TransportState::Open);
      harness.eof();
      assert_eq!(harness.transport(), TransportState::CloseAfterFlush);
      assert_eq!(statuses(harness), [415]);
    },
    &unsupported(),
  );
}

#[test]
fn a_rest_over_the_discard_limit_closes() {
  answers(
    Options::new,
    refused(&["Content-Length: 1048577"]),
    &unsupported_and_closed(),
    TransportState::Lingering,
  );
}

#[test]
fn a_chunked_rest_closes_and_lingers() {
  check(
    Options::new,
    |harness| {
      harness.feed(chunked().as_bytes());
      assert_eq!(harness.transport(), TransportState::Lingering);
      harness.eof();
      assert_eq!(harness.transport(), TransportState::CloseAfterFlush);
    },
    &unsupported_and_closed(),
  );
  check(
    Options::new,
    |harness| {
      harness.feed(chunked().as_bytes());
      harness.advance(4_999);
      assert_eq!(harness.transport(), TransportState::Lingering);
      harness.advance(1);
      assert_eq!(harness.transport(), TransportState::Closed);
    },
    &unsupported_and_closed(),
  );
}

#[test]
fn lingering_reads_whatever_was_buffered() {
  // The smallest input buffer that is honoured, filled by one read.
  let full = 16_384;
  let options = Options::new().with_input_buffer_max(NonZeroU32::new(full).unwrap());
  let mut input = chunked().into_bytes();
  input.resize(usize::try_from(full).unwrap(), b'a');

  let mut harness = Harness::new(options);
  harness.feed(&input);
  assert_eq!(harness.transport(), TransportState::Lingering);
  assert!(harness.read_buffer_open());
  assert_output(&harness, &unsupported_and_closed(), "a full buffer");
}

#[test]
fn an_owed_100_closes() {
  answers(
    Options::new,
    refused(&["Content-Length: 5", "Expect: 100-continue"]),
    &unsupported_and_closed(),
    TransportState::Lingering,
  );
}

#[test]
fn http_1_0_closes() {
  answers(
    Options::new,
    "GET /nope HTTP/1.0\r\nHost: x\r\n\r\n",
    &not_found_and_closed(),
    TransportState::CloseAfterFlush,
  );
}

#[test]
fn a_request_that_asks_to_close_is_the_last() {
  answers(
    Options::new,
    [
      request("GET /nope", &["Connection: close"]),
      request("GET /nope", &[]),
    ]
    .concat(),
    &not_found_and_closed(),
    TransportState::CloseAfterFlush,
  );
}

#[test]
fn a_body_over_the_connections_ceiling_closes() {
  answers(
    || Options::new().with_max_body_bytes(10),
    request("POST /nope", &["Content-Length: 11"]),
    &not_found_and_closed(),
    TransportState::Lingering,
  );
}

#[test]
fn a_half_close_serves_every_request_sent() {
  let mut harness = Harness::new(one_reply());
  harness.set_ack(Ack::Hold);
  harness.feed(request("GET /nope", &[]).repeat(3).as_bytes());
  harness.eof();
  for _ in 0..3 {
    harness.ack(harness.queued());
  }
  assert_eq!(harness.queued(), 0);
  assert_output(
    &harness,
    &[not_found(), not_found(), not_found_and_closed()].concat(),
    "three requests, then the end",
  );
  assert_eq!(harness.transport(), TransportState::CloseAfterFlush);
}

#[test]
fn a_refusal_survives_a_half_close() {
  let mut harness = Harness::new(Options::new());
  harness.set_ack(Ack::Hold);
  harness.feed(chunked().as_bytes());
  harness.eof();
  assert_eq!(harness.transport(), TransportState::CloseAfterFlush);
  harness.ack(harness.queued());
  assert_eq!(harness.transport(), TransportState::CloseAfterFlush);
  assert_output(&harness, &unsupported_and_closed(), "after the end");
}

#[test]
fn a_flood_stays_under_the_mark() {
  const REQUESTS: usize = 1_000;
  let one = not_found();
  let mut harness = Harness::new(one_reply());
  harness.set_ack(Ack::Hold);
  harness.feed(request("GET /nope", &[]).repeat(REQUESTS).as_bytes());
  for n in 0..REQUESTS {
    assert_eq!(harness.queued(), one.len(), "reply {n}");
    harness.ack(one.len());
  }
  assert_eq!(harness.queued(), 0);
  assert_output(&harness, &one.repeat(REQUESTS), "a thousand requests");
}

#[test]
fn no_buffer_is_offered_after_the_end() {
  for sent in ["", "GET /nope HTTP/1.1\r\nHo"] {
    check(
      Options::new,
      |harness| {
        harness.feed(sent.as_bytes());
        harness.eof();
        assert!(!harness.read_buffer_open(), "{sent:?}");
        assert_eq!(harness.transport(), TransportState::CloseAfterFlush);
      },
      "",
    );
  }
}
