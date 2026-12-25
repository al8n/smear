//! How a WebSocket ends.

use core::{num::NonZeroU32, time::Duration};

use graphql_http_proto::{
  Challenge, DropReason, EndReason, Expiry, Options, StaleKind, TransportState,
};

use crate::{
  app::{Class, TestValue},
  harness::{
    Ack, Event, Frame, Harness, closes, subscribe, tick, who, who_until, ws_frame, ws_text,
  },
  reply::{post_hello, upgrade},
};

const TICKS: &str = "subscription { ticks }";
const PING: &str = r#"{"type":"ping"}"#;

/// A socket on which a subscription runs.
fn running(options: Options) -> Harness {
  let mut harness = Harness::acked(options);
  harness.subscribe("1", TICKS);
  assert_eq!(harness.begun(), 1);
  harness
}

/// Options with a mark of one octet.
fn narrow() -> Options {
  Options::new().with_transmit_high_water(NonZeroU32::MIN)
}

/// The client reads nothing, one operation runs, and another waits behind a pong to open.
fn running_and_ready() -> Harness {
  let mut harness = running(narrow());
  harness.set_ack(Ack::Hold);
  let mut input = ws_text(&subscribe("2", TICKS));
  input.extend(ws_text(PING));
  harness.feed(&input);
  assert_eq!(harness.begun(), 1);
  harness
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

fn revoke(harness: &mut Harness) {
  let ticket = harness.last_ticket();
  harness.revoke(ticket, "withdrawn");
}

#[test]
fn the_client_closes() {
  let closes: [(&[u8], u16); 2] = [(&1_000_u16.to_be_bytes(), 1_000), (&[], 1_005)];
  for (payload, code) in closes {
    let mut harness = running(Options::new());
    harness.feed(&ws_frame(true, 8, payload));
    assert_eq!(harness.ws_frames(), [Frame::Close(1_000, String::new())]);
    assert_eq!(closed(&harness), [code]);
    assert_eq!(reasons(&harness), [EndReason::Closed]);
    assert_eq!(harness.transport(), TransportState::CloseAfterFlush);
  }
}

#[test]
fn the_client_leaves_a_socket() {
  let mut harness = running(Options::new());
  harness.eof();
  assert!(harness.ws_frames().is_empty());
  assert_eq!(closed(&harness), [1_006]);
  assert_eq!(reasons(&harness), [EndReason::Closed]);
  assert_eq!(harness.transport(), TransportState::CloseAfterFlush);
}

/// A `ping` of `length` octets.
fn long_ping(length: usize) -> Vec<u8> {
  ws_text(&format!("{PING:length$}"))
}

#[test]
fn the_client_breaks_the_protocol() {
  let options = || Options::new().with_ws_max_message(NonZeroU32::new(100).unwrap());
  for (octets, code) in [
    (vec![0x81, 0x02, b'{', b'}'], 1_002),
    (ws_frame(true, 1, &[0xff]), 1_007),
    (long_ping(101), 1_009),
  ] {
    let mut harness = Harness::acked(options());
    harness.feed(&octets);
    let frames = harness.ws_frames();
    assert!(
      matches!(frames[..], [Frame::Close(sent, _)] if sent == code),
      "{frames:?}"
    );
    assert_eq!(closed(&harness), [code]);
    assert_eq!(harness.transport(), TransportState::Lingering);
    harness.advance(4_999);
    assert_eq!(harness.transport(), TransportState::Lingering);
    harness.advance(1);
    assert_eq!(harness.transport(), TransportState::Closed);
  }
  let mut harness = Harness::acked(options());
  harness.feed(&long_ping(100));
  assert_eq!(
    harness.ws_frames(),
    [Frame::Text(r#"{"type":"pong"}"#.to_owned())]
  );
}

#[test]
fn our_close_is_not_answered() {
  let mut harness = Harness::acked(Options::new());
  harness.send("{");
  assert_eq!(harness.ws_frames(), [closes(4_400)]);
  harness.advance(4_999);
  assert_eq!(harness.transport(), TransportState::Open);
  harness.advance(1);
  assert_eq!(harness.transport(), TransportState::Closed);
  assert_eq!(closed(&harness), [4_400]);

  let mut harness = Harness::acked(Options::new().with_ws_close_timeout(Duration::ZERO));
  harness.send("{");
  assert_eq!(harness.ws_frames(), [closes(4_400)]);
  assert_eq!(harness.transport(), TransportState::CloseAfterFlush);
}

#[test]
fn our_close_is_answered() {
  let mut harness = Harness::acked(Options::new());
  harness.send("{");
  harness.feed(&ws_frame(true, 8, &4_400_u16.to_be_bytes()));
  assert_eq!(harness.ws_frames(), [closes(4_400)]);
  assert_eq!(closed(&harness), [4_400]);
  assert_eq!(harness.transport(), TransportState::CloseAfterFlush);
}

#[test]
fn input_after_our_close() {
  let mut harness = Harness::acked(Options::new());
  harness.send("{");
  harness.take_output_octets();
  harness.subscribe("1", TICKS);
  harness.feed(&ws_frame(true, 9, b"x"));
  assert_eq!(harness.ws_frames(), [Frame::Pong(b"x".to_vec())]);
  assert_eq!(harness.begun(), 0);
  assert_eq!(closed(&harness), [4_400]);
}

#[test]
fn a_pong_follows_our_close_and_not_the_clients() {
  let mut harness = Harness::acked(Options::new());
  harness.shutdown(10_000);
  harness.feed(&ws_frame(true, 9, b"before"));
  assert_eq!(
    harness.ws_frames(),
    [closes(1_001), Frame::Pong(b"before".to_vec())]
  );
  assert_eq!(harness.transport(), TransportState::Draining);

  let mut rest = ws_frame(true, 8, &1_001_u16.to_be_bytes());
  rest.extend(ws_frame(true, 9, b"after"));
  harness.feed(&rest);
  assert!(harness.ws_frames().is_empty());
  assert_eq!(harness.transport(), TransportState::CloseAfterFlush);
  assert!(!harness.read_buffer_open());
  assert!(harness.finished());
  assert_eq!(closed(&harness), [1_001]);
}

#[test]
fn a_socket_that_reads_nothing() {
  let mut held = Harness::acked(Options::new());
  held.set_ack(Ack::Hold);
  held.send(PING);
  let mut paced = Harness::acked(Options::new());
  paced.set_ack(Ack::Paced { bytes_per_sec: 512 });
  paced.subscribe("1", "{ big(n: 200000) }");
  for mut harness in [held, paced] {
    harness.advance(29_999);
    assert_eq!(harness.transport(), TransportState::Open);
    harness.advance(1);
    assert_eq!(harness.transport(), TransportState::Closed);
    assert_eq!(closed(&harness), [1_006]);
  }
}

#[test]
fn a_quiet_socket_is_pinged() {
  let mut harness = Harness::acked(Options::new());
  harness.advance(29_999);
  assert!(harness.ws_frames().is_empty());
  harness.advance(1);
  assert_eq!(harness.ws_frames(), [Frame::Ping(Vec::new())]);

  let options = Options::new().with_ws_keepalive(Some(Duration::ZERO));
  let mut harness = Harness::acked(options);
  harness.advance(1_000_000);
  assert!(harness.ws_frames().is_empty());
  assert_eq!(harness.next_timeout(), None);
}

#[test]
fn the_principal_goes() {
  let mut harness = running(Options::new());
  revoke(&mut harness);
  assert_eq!(harness.ws_frames(), [closes(4_403)]);
  assert_eq!(closed(&harness), [4_403]);
  assert_eq!(reasons(&harness), [EndReason::Revoked]);

  // What waits to open goes too.
  let mut harness = running_and_ready();
  revoke(&mut harness);
  assert_eq!(reasons(&harness), [EndReason::Revoked]);
  assert_eq!(dropped(&harness, DropReason::Revoked), 1);

  // An earlier ticket of the same connection is not the socket's.
  let mut harness = Harness::new(Options::new());
  harness.feed(post_hello().as_bytes());
  harness.authenticate(who(Class::Operator));
  let earlier = harness.last_ticket();
  harness.feed(upgrade().as_bytes());
  harness.send(r#"{"type":"connection_init"}"#);
  harness.authenticate(who(Class::Operator));
  harness.take_output_octets();
  harness.revoke(earlier, "withdrawn");
  let stale = Event::Stale {
    what: StaleKind::Ticket,
  };
  assert_eq!(harness.raised(stale), 1);
  assert!(harness.ws_frames().is_empty());

  // The Close does not wait for the mark.
  let mut harness = running(narrow());
  harness.set_ack(Ack::Hold);
  let op = harness.asked_sources()[0];
  harness.give(op, TestValue::Int(1));
  let ticket = harness.last_ticket();
  harness.call(|connection, now| connection.handle_revoke(now, ticket, "withdrawn"));
  assert_eq!(harness.unwritten(), [tick("1", 1), closes(4_403)]);
}

#[test]
fn an_expiry_closes_a_socket() {
  let until = || {
    let expiry = Expiry::new(1_700_000_005, Challenge::new(b"Bearer").unwrap());
    let answer = who_until(Class::Operator, Some(expiry));
    let mut harness = Harness::acked_as(Options::new(), answer);
    harness.subscribe("1", TICKS);
    harness
  };
  let mut by_deadline = until();
  by_deadline.advance(4_999);
  assert!(by_deadline.ended().is_empty());
  by_deadline.advance(1);
  let mut by_wall_clock = until();
  by_wall_clock.set_unix(1_700_000_005);
  by_wall_clock.tick();
  for mut harness in [by_deadline, by_wall_clock] {
    assert_eq!(harness.ws_frames(), [closes(4_403)]);
    assert_eq!(reasons(&harness), [EndReason::Expired]);
  }
}

#[test]
fn a_shutdown_closes_a_socket() {
  let mut harness = running(Options::new());
  harness.shutdown(10_000);
  assert_eq!(harness.ws_frames(), [closes(1_001)]);
  assert_eq!(harness.transport(), TransportState::Draining);
  assert_eq!(reasons(&harness), [EndReason::Closed]);
  harness.advance(4_999);
  assert_eq!(harness.transport(), TransportState::Draining);
  harness.advance(1);
  assert_eq!(harness.transport(), TransportState::Closed);
  assert_eq!(closed(&harness), [1_001]);
}

#[test]
fn a_reset_ends_a_socket() {
  let mut harness = running_and_ready();
  harness.reset();
  assert_eq!(reasons(&harness), [EndReason::Reset]);
  assert_eq!(dropped(&harness, DropReason::Closed), 1);
  assert_eq!(harness.queued(), 0);
  assert_eq!(closed(&harness), [1_006]);
  assert_eq!(harness.transport(), TransportState::Closed);
}
