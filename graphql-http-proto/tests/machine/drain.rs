//! What a WebSocket finishes before it closes.

use core::{num::NonZeroU32, time::Duration};

use graphql_http_proto::{
  Challenge, DropReason, EndReason, Event, Expiry, LimitKind, Options, StaleKind, Transmit,
  TransportState,
};

use crate::{
  app::{Class, TestValue},
  harness::{
    Ack, Frame, Harness, Who, closes, done, failed, next, subscribe, tick, who, who_until,
    ws_frame, ws_text,
  },
  reply::{post_hello, upgrade},
};

const WRITE: &str = "mutation { write(v: 1) }";
const TICKS: &str = "subscription { ticks }";
const PING: &str = r#"{"type":"ping"}"#;
const CUT: &str = "operation cut: credential revoked or expired";
const STALE_TICKET: Event = Event::Stale {
  what: StaleKind::Ticket,
};

/// Options under which a quiet socket is sent no ping.
fn quiet() -> Options {
  Options::new().with_ws_keepalive(None)
}

/// The same, with a mark of one octet.
fn narrow() -> Options {
  quiet().with_transmit_high_water(NonZeroU32::MIN)
}

/// A socket on which the mutation `m` has begun.
fn mutating(options: Options) -> Harness {
  let mut harness = Harness::acked(options);
  harness.subscribe("m", WRITE);
  assert_eq!(harness.asked(), 1);
  harness
}

/// The same, under a credential that expires after 5 s.
fn mutating_until() -> Harness {
  let mut harness = Harness::acked_as(quiet(), expiring());
  harness.subscribe("m", WRITE);
  assert_eq!(harness.asked(), 1);
  harness
}

fn expiring() -> Who {
  let expiry = Expiry {
    unix: 1_700_000_005,
    challenge: Challenge::new(b"Bearer").unwrap(),
  };
  who_until(Class::Operator, Some(expiry))
}

fn revoke(harness: &mut Harness) {
  let ticket = harness.last_ticket();
  harness.revoke(ticket, "withdrawn");
}

/// The mutation that has waited longest gets its value.
fn answer(harness: &mut Harness) {
  harness.answer("write", TestValue::Int(1));
}

fn result() -> Frame {
  next("m", r#"{"data":{"write":1}}"#)
}

fn pong() -> Frame {
  Frame::Text(r#"{"type":"pong"}"#.to_owned())
}

fn reasons(harness: &Harness) -> Vec<EndReason> {
  harness.ended().iter().map(|(_, reason)| *reason).collect()
}

/// The codes of every close that was reported.
fn closed(harness: &Harness) -> Vec<u16> {
  let events = harness.events().iter();
  events
    .filter_map(|event| match event {
      Event::WsClosed { code } => Some(*code),
      _ => None,
    })
    .collect()
}

fn dropped(harness: &Harness, reason: DropReason) -> usize {
  harness.raised(Event::OpDropped { reason })
}

fn release(harness: &mut Harness) {
  harness.set_ack(Ack::Whole);
  harness.tick();
}

#[test]
fn without_a_mutation_nothing_is_waited_for() {
  let running = || {
    let mut harness = Harness::acked_as(narrow(), expiring());
    harness.subscribe("s", TICKS);
    harness.set_ack(Ack::Hold);
    let op = harness.asked_sources()[0];
    harness.give(op, TestValue::Int(1));
    harness
  };
  let mut revoked = running();
  let ticket = revoked.last_ticket();
  revoked.call(|connection, now| connection.handle_revoke(now, ticket, "withdrawn"));
  let mut expired = running();
  expired.set_unix(1_700_000_005);
  expired.call(|connection, now| connection.handle_timeout(now));
  let mut shut_down = running();
  shut_down.call(|connection, now| connection.shutdown(now, Duration::from_secs(10)));
  for (mut harness, code, reason) in [
    (revoked, 4_403, EndReason::Revoked),
    (expired, 4_403, EndReason::Expired),
    (shut_down, 1_001, EndReason::Closed),
  ] {
    assert_eq!(harness.unwritten(), [tick("s", 1), closes(code)]);
    harness.tick();
    assert_eq!(reasons(&harness), [reason]);
  }
}

#[test]
fn a_begun_mutation_is_finished() {
  let mut harness = Harness::acked(narrow());
  harness.subscribe("m", WRITE);
  harness.subscribe("s", TICKS);
  harness.set_ack(Ack::Hold);
  let mut input = ws_text(&subscribe("r", TICKS));
  input.extend(ws_text(PING));
  harness.feed(&input);
  assert_eq!(harness.begun(), 2);

  revoke(&mut harness);
  assert_eq!(reasons(&harness), [EndReason::Revoked]);
  assert_eq!(dropped(&harness, DropReason::Revoked), 1);
  assert_eq!(harness.transport(), TransportState::Draining);
  release(&mut harness);
  assert_eq!(harness.ws_frames(), [pong()]);
  answer(&mut harness);
  assert_eq!(harness.ws_frames(), [result(), done("m"), closes(4_403)]);
  assert_eq!(reasons(&harness), [EndReason::Revoked, EndReason::Complete]);
}

#[test]
fn the_close_waits_for_the_last_octet() {
  let mut harness = mutating(quiet());
  harness.set_ack(Ack::Hold);
  revoke(&mut harness);
  answer(&mut harness);
  harness.ack(harness.queued() - 1);
  assert_eq!(harness.queued(), 1);
  assert!(closed(&harness).is_empty());
  let close = 4 + "Forbidden".len();
  let closes = harness.call(|connection, now| {
    connection.handle_transmitted(now, 1);
    matches!(connection.transmit(), Transmit::Bytes(octets) if octets.len() == close)
  });
  assert!(closes);
}

#[test]
fn a_drain_that_starts_after_the_result() {
  let mut harness = mutating(quiet());
  harness.set_ack(Ack::Hold);
  answer(&mut harness);
  assert_eq!(reasons(&harness), [EndReason::Complete]);
  revoke(&mut harness);
  assert!(closed(&harness).is_empty());
  assert_eq!(harness.unwritten(), [result(), done("m")]);
  release(&mut harness);
  assert_eq!(harness.ws_frames(), [result(), done("m"), closes(4_403)]);
}

#[test]
fn a_drain_that_starts_over_the_mark() {
  let mut harness = mutating(narrow());
  harness.set_ack(Ack::Hold);
  harness.send(PING);
  revoke(&mut harness);
  answer(&mut harness);
  assert_eq!(harness.unwritten(), [pong()]);
  release(&mut harness);
  assert_eq!(
    harness.ws_frames(),
    [pong(), result(), done("m"), closes(4_403)]
  );
}

#[test]
fn the_bound() {
  let mut harness = mutating(quiet());
  revoke(&mut harness);
  harness.advance(29_999);
  assert!(harness.ws_frames().is_empty());
  harness.advance(1);
  assert_eq!(harness.ws_frames(), [failed("m", CUT), closes(4_403)]);
  assert_eq!(reasons(&harness), [EndReason::Revoked]);
  harness.advance(5_000);
  assert_eq!(harness.transport(), TransportState::Closed);
  assert_eq!(closed(&harness), [4_403]);
}

#[test]
fn the_bound_after_an_expiry() {
  let mut harness = mutating_until();
  harness.advance(34_999);
  assert!(harness.ws_frames().is_empty());
  assert!(harness.ended().is_empty());
  harness.advance(1);
  assert_eq!(harness.ws_frames(), [failed("m", CUT), closes(4_403)]);
  assert_eq!(reasons(&harness), [EndReason::Expired]);
}

#[test]
fn the_bound_does_not_wait_for_room() {
  // Shorter than the time a client has to read something.
  let options = narrow().with_drain_timeout(Duration::from_secs(10));
  let mut harness = mutating(options);
  harness.set_ack(Ack::Hold);
  harness.send(PING);
  revoke(&mut harness);
  harness.advance(9_999);
  assert_eq!(harness.unwritten(), [pong()]);
  harness.advance(1);
  assert_eq!(harness.unwritten(), [pong(), closes(4_403)]);
}

#[test]
fn no_bound_on_a_socket_is_now() {
  let mut harness = mutating(quiet().with_drain_timeout(Duration::ZERO));
  revoke(&mut harness);
  assert_eq!(harness.ws_frames(), [failed("m", CUT), closes(4_403)]);
  assert_eq!(reasons(&harness), [EndReason::Revoked]);
}

#[test]
fn a_second_revocation_changes_nothing() {
  let mut twice = mutating(quiet());
  revoke(&mut twice);
  twice.advance(20_000);
  revoke(&mut twice);
  twice.advance(9_999);
  let mut then_expired = mutating_until();
  revoke(&mut then_expired);
  then_expired.advance(29_999);
  for mut harness in [twice, then_expired] {
    assert!(harness.ws_frames().is_empty());
    harness.advance(1);
    assert_eq!(harness.ws_frames(), [failed("m", CUT), closes(4_403)]);
    assert_eq!(reasons(&harness), [EndReason::Revoked]);
  }
}

#[test]
fn nothing_starts_while_it_drains() {
  let draining = || {
    let mut harness = mutating(quiet());
    revoke(&mut harness);
    harness
  };
  let mut harness = draining();
  harness.subscribe("n", "{ hello }");
  assert!(harness.ws_frames().is_empty());
  assert_eq!(dropped(&harness, DropReason::Draining), 1);
  assert_eq!(harness.begun(), 1);
  harness.send(PING);
  assert_eq!(harness.ws_frames(), [pong()]);
  harness.subscribe("m", "{ hello }");
  let duplicate = Frame::Close(4_409, "Subscriber for m already exists".to_owned());
  assert_eq!(harness.ws_frames(), [duplicate]);

  let mut harness = draining();
  harness.send(r#"{"type":"connection_init"}"#);
  assert_eq!(harness.ws_frames(), [closes(4_429)]);
}

#[test]
fn a_ping_without_end_does_not_extend_it() {
  let mut harness = mutating(quiet());
  revoke(&mut harness);
  // 2 KiB in each second.
  let pings = ws_text(PING).repeat(98);
  for _ in 0..29 {
    harness.feed(&pings);
    harness.advance(1_000);
  }
  harness.feed(&pings);
  assert_eq!(harness.ws_frames(), vec![pong(); 98 * 30]);
  harness.advance(1_000);
  assert_eq!(harness.ws_frames(), [failed("m", CUT), closes(4_403)]);
}

#[test]
fn an_expiry_drains_too() {
  let mut by_deadline = mutating_until();
  by_deadline.advance(5_000);
  let mut by_wall_clock = mutating_until();
  by_wall_clock.set_unix(1_700_000_005);
  by_wall_clock.tick();
  for mut harness in [by_deadline, by_wall_clock] {
    assert_eq!(harness.transport(), TransportState::Draining);
    assert!(harness.ended().is_empty());
    answer(&mut harness);
    assert_eq!(harness.ws_frames(), [result(), done("m"), closes(4_403)]);
    assert_eq!(reasons(&harness), [EndReason::Complete]);
  }
}

#[test]
fn a_shutdown_lets_it_finish() {
  let mut harness = mutating(quiet());
  harness.shutdown(10_000);
  answer(&mut harness);
  assert_eq!(harness.ws_frames(), [result(), done("m"), closes(1_001)]);

  let mut harness = mutating(quiet());
  harness.shutdown(10_000);
  harness.advance(9_999);
  assert_eq!(harness.transport(), TransportState::Draining);
  harness.advance(1);
  assert_eq!(harness.transport(), TransportState::Closed);
  assert_eq!(reasons(&harness), [EndReason::Closed]);
  assert!(harness.ws_frames().is_empty());
}

#[test]
fn a_revocation_during_a_shutdown() {
  let revoked = || {
    let mut harness = mutating(quiet());
    harness.shutdown(60_000);
    harness.advance(1_000);
    revoke(&mut harness);
    assert!(closed(&harness).is_empty());
    harness
  };
  let mut harness = revoked();
  answer(&mut harness);
  assert_eq!(harness.ws_frames(), [result(), done("m"), closes(4_403)]);

  let mut harness = revoked();
  harness.advance(29_999);
  assert!(harness.ws_frames().is_empty());
  harness.advance(1);
  assert_eq!(harness.ws_frames(), [failed("m", CUT), closes(4_403)]);
  assert_eq!(reasons(&harness), [EndReason::Revoked]);
}

#[test]
fn an_expiry_during_a_shutdown() {
  let shut_down = |grace| {
    let mut harness = mutating_until();
    harness.shutdown(grace);
    harness
  };
  for (at, code) in [(4_000, 1_001), (20_000, 4_403)] {
    let mut harness = shut_down(60_000);
    harness.advance(at);
    assert!(closed(&harness).is_empty());
    answer(&mut harness);
    assert_eq!(harness.ws_frames(), [result(), done("m"), closes(code)]);
    assert_eq!(closed(&harness), [code]);
  }

  // Its time runs from the expiry, which either clock can tell.
  let mut by_deadline = shut_down(60_000);
  by_deadline.advance(5_000);
  let mut by_wall_clock = shut_down(60_000);
  by_wall_clock.advance(1_000);
  by_wall_clock.set_unix(1_700_000_005);
  by_wall_clock.tick();
  for mut harness in [by_deadline, by_wall_clock] {
    harness.advance(29_999);
    assert!(harness.ws_frames().is_empty());
    assert!(harness.ended().is_empty());
    harness.advance(1);
    assert_eq!(harness.ws_frames(), [failed("m", CUT), closes(4_403)]);
    assert_eq!(reasons(&harness), [EndReason::Expired]);
  }

  let mut harness = shut_down(10_000);
  harness.advance(9_999);
  assert_eq!(harness.transport(), TransportState::Draining);
  harness.advance(1);
  assert_eq!(harness.transport(), TransportState::Closed);
  assert_eq!(reasons(&harness), [EndReason::Closed]);
  assert!(harness.ws_frames().is_empty());
}

/// How a client leaves, what it is told and reported with, and the reason its end is said with
/// when the drain it left has none.
struct Leaving {
  act: fn(&mut Harness),
  told: Vec<Frame>,
  code: u16,
  left_as: EndReason,
}

/// A drain: how a connection gets into it, its own reason, and how long after the client left its
/// end is said.
struct Drain {
  draining: fn() -> Harness,
  reason: Option<EndReason>,
  left: u64,
}

#[test]
fn a_client_that_leaves_a_drain() {
  let revoked = || {
    let mut harness = mutating(quiet());
    revoke(&mut harness);
    harness
  };
  let expired = || {
    let mut harness = mutating_until();
    harness.advance(5_000);
    harness
  };
  let shut_down = || {
    let mut harness = mutating(quiet());
    harness.shutdown(60_000);
    harness
  };
  // A revocation and an expiry have a reason of their own and keep it. A shutdown has none while
  // its grace runs, so its end is said as the client left. The grace gives no time of its own, so
  // there the time runs from where the client left.
  let drains = [
    Drain {
      draining: revoked,
      reason: Some(EndReason::Revoked),
      left: 20_000,
    },
    Drain {
      draining: expired,
      reason: Some(EndReason::Expired),
      left: 20_000,
    },
    Drain {
      draining: shut_down,
      reason: None,
      left: 30_000,
    },
  ];
  for Drain {
    draining,
    reason,
    left,
  } in drains
  {
    for leaving in [
      Leaving {
        act: Harness::eof,
        told: Vec::new(),
        code: 1_006,
        left_as: EndReason::Closed,
      },
      Leaving {
        act: |harness| harness.feed(&ws_frame(true, 8, &1_000_u16.to_be_bytes())),
        told: vec![Frame::Close(1_000, String::new())],
        code: 1_000,
        left_as: EndReason::Closed,
      },
      Leaving {
        act: Harness::reset,
        told: Vec::new(),
        code: 1_006,
        left_as: EndReason::Reset,
      },
    ] {
      let reason = reason.unwrap_or(leaving.left_as);
      let mut harness = draining();
      harness.advance(10_000);
      (leaving.act)(&mut harness);
      assert_eq!(harness.ws_frames(), leaving.told);
      assert_eq!(closed(&harness), [leaving.code]);
      harness.advance(left - 1);
      assert!(harness.ended().is_empty(), "{reason:?}");
      assert!(!harness.finished());
      harness.advance(1);
      assert_eq!(reasons(&harness), [reason]);
      assert!(harness.finished());
      assert!(harness.ws_frames().is_empty());
    }
  }
}

#[test]
fn the_ticket_still_names_it() {
  let mut harness = Harness::new(quiet());
  harness.feed(post_hello().as_bytes());
  harness.authenticate(who(Class::Operator));
  let earlier = harness.last_ticket();
  harness.feed(upgrade().as_bytes());
  harness.send(r#"{"type":"connection_init"}"#);
  harness.authenticate(who(Class::Operator));
  harness.subscribe("m", WRITE);
  revoke(&mut harness);
  harness.take_output_octets();

  let events = harness.events().len();
  revoke(&mut harness);
  assert_eq!(harness.events().len(), events);
  harness.revoke(earlier, "withdrawn");
  assert_eq!(harness.raised(STALE_TICKET), 1);
  assert_eq!(harness.events().len(), events + 1);
  assert!(harness.ws_frames().is_empty());
}

#[test]
fn a_completed_mutation_runs_on() {
  let mut harness = mutating(quiet());
  harness.complete("m");
  assert!(harness.ended().is_empty());
  answer(&mut harness);
  assert!(harness.ws_frames().is_empty());
  assert_eq!(reasons(&harness), [EndReason::Complete]);

  let nineteen = NonZeroU32::new(19).unwrap();
  let mut harness = mutating(quiet().with_response_bytes_max(nineteen));
  harness.complete("m");
  answer(&mut harness);
  assert!(harness.ws_frames().is_empty());
  assert_eq!(reasons(&harness), [EndReason::Failed]);
  let hit = Event::LimitHit {
    limit: LimitKind::ResponseBytes,
  };
  assert_eq!(harness.raised(hit), 1);
}

#[test]
fn its_id_is_free_at_once() {
  let again = || {
    let mut harness = mutating(quiet());
    harness.complete("m");
    harness.subscribe("m", WRITE);
    assert_eq!(harness.begun(), 2);
    harness
  };
  let mut harness = again();
  answer(&mut harness);
  assert!(harness.ws_frames().is_empty());
  answer(&mut harness);
  assert_eq!(harness.ws_frames(), [result(), done("m")]);
  assert_eq!(harness.transport(), TransportState::Open);

  // The id names the second one now.
  let mut harness = again();
  harness.complete("m");
  answer(&mut harness);
  answer(&mut harness);
  assert!(harness.ws_frames().is_empty());
  assert_eq!(reasons(&harness), [EndReason::Complete; 2]);
  assert_eq!(harness.transport(), TransportState::Open);
}

#[test]
fn a_silent_mutation_holds_the_drain() {
  let silent = || {
    let mut harness = mutating(quiet());
    harness.complete("m");
    revoke(&mut harness);
    assert!(closed(&harness).is_empty());
    harness
  };
  let mut harness = silent();
  answer(&mut harness);
  assert_eq!(harness.ws_frames(), [closes(4_403)]);
  assert_eq!(reasons(&harness), [EndReason::Complete]);

  let mut harness = silent();
  harness.advance(30_000);
  assert_eq!(harness.ws_frames(), [closes(4_403)]);
  assert_eq!(reasons(&harness), [EndReason::Revoked]);
}

#[test]
fn a_mutation_is_completed_while_it_drains() {
  let mut harness = mutating(quiet());
  revoke(&mut harness);
  harness.complete("m");
  harness.subscribe("m", WRITE);
  assert_eq!(dropped(&harness, DropReason::Draining), 1);
  answer(&mut harness);
  assert_eq!(harness.ws_frames(), [closes(4_403)]);
}
