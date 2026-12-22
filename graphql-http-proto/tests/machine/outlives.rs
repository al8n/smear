//! What runs on although its client is gone, or may be.

use core::{num::NonZeroU32, time::Duration};

use graphql_http_proto::{
  Challenge, DropReason, EndReason, Event, Expiry, LimitKind, Options, StaleKind, TransportState,
};

use crate::{
  app::{Class, TestValue},
  downloads,
  harness::{Ack, Frame, Harness, closes, subscribe, who, who_until, ws_frame, ws_text},
  reply::{CLOSE, G, JSON, NO_BODY, VARY, asks_for, post, post_hello, reply, request, statuses},
};

const WRITE: &str = "mutation { write(v: 1) }";
/// Its second field is asked for once the first has its value.
const TWO: &str = "mutation { a: write(v: 1) b: write(v: 2) }";
const READ: &str = "{ slow }";
const TICKS: &str = "subscription { ticks }";
const DROPPED: Event = Event::OpDropped {
  reason: DropReason::Closed,
};
const REVOKED: Event = Event::Revoked {
  reason: "withdrawn",
};
const STALE_TICKET: Event = Event::Stale {
  what: StaleKind::Ticket,
};

/// Options under which a quiet socket is sent no ping.
fn quiet() -> Options {
  Options::new().with_ws_keepalive(None)
}

/// A connection on which `query` waits for its value.
fn waiting(options: Options, query: &str) -> Harness {
  let mut harness = Harness::new(options);
  harness.feed(post(&asks_for(query)).as_bytes());
  harness.authenticate(who(Class::Operator));
  assert_eq!(harness.asked(), 1);
  harness
}

/// A socket on which two mutations and a subscription run.
fn busy() -> Harness {
  let mut harness = Harness::acked(quiet());
  harness.subscribe("m", TWO);
  harness.subscribe("n", WRITE);
  harness.subscribe("s", TICKS);
  assert_eq!(harness.asked(), 2);
  assert!(harness.ws_frames().is_empty());
  harness
}

/// The field that waits longest under the response key `field` gets a value.
fn answer(harness: &mut Harness, field: &str) {
  let value = match field {
    "slow" => TestValue::Text("done".to_owned()),
    _ => TestValue::Int(1),
  };
  harness.answer(field, value);
}

fn revoke(harness: &mut Harness) {
  let ticket = harness.last_ticket();
  harness.revoke(ticket, "withdrawn");
}

fn reasons(harness: &Harness) -> Vec<EndReason> {
  harness.ended().iter().map(|(_, reason)| *reason).collect()
}

/// The transport is over, and something still runs.
fn assert_outlives(harness: &Harness) {
  assert_eq!(harness.transport(), TransportState::Closed);
  assert_eq!(harness.queued(), 0);
  assert!(reasons(harness).is_empty());
  assert!(!harness.finished());
}

/// The connection is over, its operations ended for `expected`, and no answer came too late.
fn assert_over(harness: &Harness, expected: &[EndReason]) {
  assert_eq!(reasons(harness), expected);
  assert!(harness.finished());
  assert_eq!(harness.next_timeout(), None);
  let mut events = harness.events().iter();
  assert!(!events.any(|event| matches!(event, Event::Stale { .. })));
}

/// The answer to a request whose operation had its time.
fn unanswered() -> String {
  reply("500 Internal Server Error", &[NO_BODY, VARY, CLOSE], "")
}

fn forbidden() -> String {
  reply("403 Forbidden", &[NO_BODY, VARY, CLOSE], "")
}

/// The answer `body`, behind which the connection closes.
fn last(body: &str) -> String {
  let length = format!("Content-Length: {}", body.len());
  reply("200 OK", &[G, &length, VARY, CLOSE], body)
}

#[test]
fn a_begun_mutation_outlives_a_reset() {
  let mut harness = waiting(Options::new(), TWO);
  harness.reset();
  assert_outlives(&harness);
  assert!(!harness.read_buffer_open());
  let token = harness.waiting("a");
  let wants_poll = harness.call(|connection, now| {
    connection.handle_resolved(now, token, TestValue::Int(1));
    connection.wants_poll()
  });
  assert!(wants_poll, "the second field is not asked for");
  harness.tick();
  assert_eq!(harness.asked(), 1);
  answer(&mut harness, "b");
  assert_over(&harness, &[EndReason::Complete]);
  assert!(harness.output().is_empty());
  assert!(statuses(&harness).is_empty());
}

#[test]
fn what_has_not_begun_does_not() {
  let mut harness = waiting(Options::new(), READ);
  harness.reset();
  assert_over(&harness, &[EndReason::Reset]);

  // A mutation that is ready, and has not opened.
  let mut harness = Harness::new(Options::new());
  harness.feed(post(&asks_for(WRITE)).as_bytes());
  let ticket = harness.last_ticket();
  harness.call(|connection, now| {
    connection.handle_authenticated(now, ticket, who(Class::Operator));
  });
  harness.reset();
  assert_over(&harness, &[]);
  assert_eq!(harness.raised(DROPPED), 1);
  assert_eq!(harness.begun(), 0);

  // The same on a socket, behind a subscription that runs.
  let mut harness = Harness::acked(quiet());
  harness.subscribe("s", TICKS);
  let begun = harness.begun();
  let message = ws_text(&subscribe("m", WRITE));
  harness.call(|connection, now| {
    let buffer = connection.read_buffer().expect("there is room");
    buffer[..message.len()].copy_from_slice(&message);
    connection.handle_read(now, message.len());
  });
  harness.reset();
  assert_over(&harness, &[EndReason::Reset]);
  assert_eq!(harness.raised(DROPPED), 1);
  assert_eq!(harness.begun(), begun);
}

#[test]
fn nor_has_one_that_comes_with_its_clients_close() {
  let close = ws_frame(true, 8, &1_000_u16.to_be_bytes());
  let mut harness = Harness::acked(quiet());
  harness.feed(&[ws_text(&subscribe("m", WRITE)), close.clone()].concat());
  assert_eq!(harness.begun(), 0);
  assert_over(&harness, &[]);

  // Read before the Close is, it is opened.
  let mut harness = Harness::acked(quiet());
  harness.subscribe("m", WRITE);
  harness.feed(&close);
  assert_eq!(harness.begun(), 1);
  assert!(!harness.finished());
  answer(&mut harness, "write");
  assert_over(&harness, &[EndReason::Complete]);
}

#[test]
fn a_download_does_not() {
  let input = request("GET /files/a", &[]);
  let script = [Ok(downloads::file_of(1_000_000))];
  let options = downloads::options();
  let mut harness = downloads::serve(options, Ack::Hold, input.as_bytes(), &[], &script);
  harness.ack(1_000);
  assert_eq!(downloads::closes(&harness), 0);
  let finished = harness.call(|connection, now| {
    connection.handle_reset(now);
    connection.is_finished()
  });
  assert!(finished);
  harness.tick();
  assert_eq!(harness.transport(), TransportState::Closed);
  assert_eq!(downloads::closes(&harness), 1);
  assert_eq!(statuses(&harness), [200]);
  assert_over(&harness, &[]);
}

#[test]
fn it_has_thirty_seconds_after_its_client() {
  let mut harness = waiting(Options::new(), WRITE);
  harness.reset();
  harness.advance(29_999);
  assert_outlives(&harness);
  harness.advance(1);
  assert_over(&harness, &[EndReason::Reset]);

  let mut harness = waiting(Options::new().with_drain_timeout(Duration::ZERO), WRITE);
  let finished = harness.call(|connection, now| {
    connection.handle_reset(now);
    connection.is_finished()
  });
  assert!(finished);
  harness.tick();
  assert_over(&harness, &[EndReason::Reset]);

  // At 0 the clock could still say when that is.
  let mut harness = Harness::new(Options::new().with_drain_timeout(Duration::MAX));
  harness.advance(1);
  harness.feed(post(&asks_for(WRITE)).as_bytes());
  harness.authenticate(who(Class::Operator));
  harness.reset();
  assert_eq!(harness.next_timeout(), None);
  harness.advance(1_000_000_000);
  assert_outlives(&harness);
  answer(&mut harness, "write");
  assert_over(&harness, &[EndReason::Complete]);
}

#[test]
fn a_client_that_does_not_read() {
  let mut behind = Harness::new(Options::new());
  behind.set_ack(Ack::Hold);
  behind.feed(request("GET /nope", &[]).as_bytes());
  behind.feed(post(&asks_for(WRITE)).as_bytes());
  behind.authenticate(who(Class::Operator));

  let body = asks_for(WRITE);
  let length = format!("Content-Length: {}", body.len());
  let fields = [JSON, &length, "Accept: text/event-stream"];
  let mut streams = Harness::new(Options::new());
  streams.set_ack(Ack::Hold);
  streams.feed((request("POST /graphql", &fields) + &body).as_bytes());
  streams.authenticate(who(Class::Operator));

  for mut harness in [behind, streams] {
    assert_eq!(harness.asked(), 1);
    assert!(harness.queued() > 0);
    harness.advance(30_000);
    assert_outlives(&harness);
    harness.advance(29_999);
    assert_outlives(&harness);
    harness.advance(1);
    assert_over(&harness, &[EndReason::Closed]);
  }
}

/// One way in which a socket ends early.
struct Ending {
  /// What the client does.
  act: fn(&mut Harness),
  /// The code of the Close that is written, if there is one.
  code: Option<u16>,
  /// What the subscription ends as.
  why: EndReason,
  /// Whether the transport waits for the client behind it.
  waits: bool,
}

/// A mistake of the client's, over which this side closes with `code`.
const fn mistake(act: fn(&mut Harness), code: u16) -> Ending {
  Ending {
    act,
    code: Some(code),
    why: EndReason::Closed,
    waits: true,
  }
}

#[test]
fn each_end_of_a_socket_spares_it() {
  for ending in [
    Ending {
      act: |harness| harness.feed(&ws_frame(true, 8, &1_000_u16.to_be_bytes())),
      code: Some(1_000),
      why: EndReason::Closed,
      waits: false,
    },
    Ending {
      act: Harness::eof,
      code: None,
      why: EndReason::Closed,
      waits: false,
    },
    Ending {
      act: Harness::reset,
      code: None,
      why: EndReason::Reset,
      waits: false,
    },
    mistake(|harness| harness.subscribe("m", WRITE), 4_409),
    mistake(|harness| harness.send("{"), 4_400),
    mistake(
      |harness| harness.send(r#"{"type":"connection_init"}"#),
      4_429,
    ),
    // It is not masked.
    mistake(|harness| harness.feed(&[0x81, 0x02, b'{', b'}']), 1_002),
  ] {
    let mut harness = busy();
    (ending.act)(&mut harness);
    let codes: Vec<Option<u16>> = harness
      .ws_frames()
      .iter()
      .map(|frame| match frame {
        Frame::Close(code, _) => Some(*code),
        _ => None,
      })
      .collect();
    let code = ending.code;
    assert_eq!(codes, Vec::from_iter(code.map(Some)));
    assert_eq!(reasons(&harness), [ending.why], "{code:?}");
    for field in ["a", "b", "write"] {
      assert!(!harness.finished(), "{code:?}");
      answer(&mut harness, field);
    }
    assert_eq!(harness.finished(), !ending.waits, "{code:?}");
    if ending.waits {
      harness.advance(5_000);
      assert_eq!(harness.transport(), TransportState::Closed, "{code:?}");
    }
    assert!(harness.ws_frames().is_empty(), "{code:?}");
    let complete = EndReason::Complete;
    assert_over(&harness, &[ending.why, complete, complete]);
  }
}

#[test]
fn the_time_runs_from_the_mistake() {
  let mut harness = busy();
  harness.send("{");
  assert_eq!(harness.ws_frames(), [closes(4_400)]);
  harness.advance(4_999);
  assert_eq!(harness.transport(), TransportState::Open);
  harness.advance(1);
  assert_eq!(harness.transport(), TransportState::Closed);
  harness.advance(24_999);
  assert_eq!(reasons(&harness), [EndReason::Closed]);
  assert!(!harness.finished());
  harness.advance(1);
  assert_over(&harness, &[EndReason::Closed; 3]);
}

#[test]
fn the_grace_ends_what_outlives() {
  let mut harness = waiting(Options::new(), WRITE);
  harness.reset();
  harness.shutdown(1_000);
  harness.advance(999);
  assert_outlives(&harness);
  harness.advance(1);
  assert_over(&harness, &[EndReason::Closed]);

  let mut harness = waiting(Options::new(), WRITE);
  harness.reset();
  let finished = harness.call(|connection, now| {
    connection.shutdown(now, Duration::ZERO);
    connection.is_finished()
  });
  assert!(finished);
  harness.tick();
  assert_over(&harness, &[EndReason::Closed]);

  let mut harness = waiting(Options::new(), WRITE);
  harness.shutdown(10_000);
  harness.advance(1_000);
  harness.reset();
  harness.advance(8_999);
  assert_outlives(&harness);
  harness.advance(1);
  assert_over(&harness, &[EndReason::Closed]);
}

/// Each operation that waits for a value, the field it waits for and its whole result.
const WAITING: [(&str, &str, &str); 2] = [
  (WRITE, "write", r#"{"data":{"write":1}}"#),
  (READ, "slow", r#"{"data":{"slow":"done"}}"#),
];

#[test]
fn a_half_closed_client_is_still_answered() {
  for (query, field, result) in WAITING {
    let mut harness = waiting(Options::new(), query);
    harness.eof();
    harness.advance(29_999);
    answer(&mut harness, field);
    assert_eq!(harness.take_output(), last(result));
    assert_eq!(harness.transport(), TransportState::CloseAfterFlush);
    assert_over(&harness, &[EndReason::Complete]);
  }
}

#[test]
fn a_half_closed_client_has_thirty_seconds() {
  for (query, ..) in WAITING {
    let mut harness = waiting(Options::new(), query);
    harness.eof();
    harness.advance(29_999);
    assert!(harness.output().is_empty());
    assert!(reasons(&harness).is_empty());
    harness.advance(1);
    assert_eq!(harness.take_output(), unanswered());
    assert_over(&harness, &[EndReason::Cancelled]);

    // The request behind it is answered too.
    let mut harness = waiting(Options::new(), query);
    harness.feed(post_hello().as_bytes());
    harness.eof();
    harness.advance(30_000);
    let kept = reply("500 Internal Server Error", &[NO_BODY, VARY], "");
    assert_eq!(harness.take_output(), kept);
    assert_eq!(harness.questions(), 1);
    harness.authenticate(who(Class::Operator));
    assert_eq!(harness.take_output(), last(r#"{"data":{"hello":"world"}}"#));
    assert_over(&harness, &[EndReason::Cancelled, EndReason::Complete]);
  }
}

#[test]
fn an_operation_that_begins_behind_the_end() {
  for (query, ..) in WAITING {
    let mut harness = Harness::new(Options::new());
    harness.feed(post(&asks_for(query)).as_bytes());
    harness.eof();
    harness.advance(10_000);
    harness.authenticate(who(Class::Operator));
    harness.advance(29_999);
    assert!(harness.output().is_empty());
    harness.advance(1);
    assert_eq!(harness.take_output(), unanswered());
    assert_over(&harness, &[EndReason::Cancelled]);
  }
}

#[test]
fn the_two_times_are_apart() {
  // How long a mutation has whose client is gone says nothing of one that may still read.
  let strict = || Options::new().with_drain_timeout(Duration::ZERO);
  let mut harness = waiting(strict(), WRITE);
  harness.eof();
  answer(&mut harness, "write");
  assert_eq!(harness.take_output(), last(r#"{"data":{"write":1}}"#));
  assert_over(&harness, &[EndReason::Complete]);

  for (query, ..) in WAITING {
    let options = Options::new().with_abandoned_timeout(Duration::ZERO);
    let mut harness = waiting(options, query);
    harness.eof();
    assert_eq!(harness.take_output(), unanswered());
    assert_over(&harness, &[EndReason::Cancelled]);
  }

  // The time that was given first stands when the transport fails too, and so does its reason.
  let mut harness = waiting(strict(), WRITE);
  harness.eof();
  harness.advance(10_000);
  harness.reset();
  harness.advance(19_999);
  assert_outlives(&harness);
  harness.advance(1);
  assert_over(&harness, &[EndReason::Cancelled]);
}

#[test]
fn a_revocation_behind_the_end() {
  let mut after = waiting(Options::new(), WRITE);
  after.eof();
  after.advance(10_000);
  revoke(&mut after);

  let mut before = waiting(Options::new(), WRITE);
  revoke(&mut before);
  before.advance(10_000);
  before.eof();

  for mut harness in [after, before] {
    assert_eq!(harness.raised(REVOKED), 1);
    harness.advance(19_999);
    assert!(harness.output().is_empty());
    harness.advance(1);
    assert_eq!(harness.take_output(), forbidden());
    assert_over(&harness, &[EndReason::Revoked]);
  }

  // A query has a time, and is not spared for it.
  let mut harness = waiting(Options::new(), READ);
  harness.eof();
  harness.advance(10_000);
  revoke(&mut harness);
  assert_eq!(harness.take_output(), forbidden());
  assert_over(&harness, &[EndReason::Revoked]);
}

#[test]
fn an_expiry_behind_the_end() {
  let expiry = Expiry {
    unix: 1_700_000_005,
    challenge: Challenge::new(b"Bearer").unwrap(),
  };
  let mut harness = Harness::new(Options::new());
  harness.feed(post(&asks_for(READ)).as_bytes());
  harness.authenticate(who_until(Class::Operator, Some(expiry)));
  harness.eof();
  harness.advance(4_999);
  assert!(harness.output().is_empty());
  harness.advance(1);
  let fields = ["WWW-Authenticate: Bearer", NO_BODY, VARY, CLOSE];
  let expired = reply("401 Unauthorized", &fields, "");
  assert_eq!(harness.take_output(), expired);
  assert_over(&harness, &[EndReason::Expired]);
}

#[test]
fn nobody_hears_it() {
  let nineteen = NonZeroU32::new(19).unwrap();
  let mut harness = waiting(Options::new().with_response_bytes_max(nineteen), WRITE);
  harness.reset();
  answer(&mut harness, "write");
  assert_over(&harness, &[EndReason::Complete]);
  let hit = Event::LimitHit {
    limit: LimitKind::ResponseBytes,
  };
  assert_eq!(harness.raised(hit), 0);
}

#[test]
fn a_revocation_names_nobody_then() {
  let mut harness = waiting(Options::new(), WRITE);
  harness.reset();
  harness.advance(10_000);
  revoke(&mut harness);
  assert_eq!(harness.raised(STALE_TICKET), 1);
  assert_eq!(harness.raised(REVOKED), 0);
  harness.advance(19_999);
  assert_outlives(&harness);
  harness.advance(1);
  assert_eq!(reasons(&harness), [EndReason::Reset]);
  assert!(harness.finished());
  assert_eq!(harness.next_timeout(), None);
}

#[test]
fn a_silent_mutation_outlives_too() {
  let mut harness = Harness::acked(quiet());
  harness.subscribe("m", TWO);
  harness.complete("m");
  harness.eof();
  for field in ["a", "b"] {
    assert!(!harness.finished());
    answer(&mut harness, field);
  }
  assert!(harness.ws_frames().is_empty());
  assert_over(&harness, &[EndReason::Complete]);
}
