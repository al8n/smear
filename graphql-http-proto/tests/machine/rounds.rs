//! The machine hands on the end of each round, and never one of an operation that is gone.

use core::num::NonZeroU32;

use graphql_http_proto::{EndReason, Options, TransportState};
use graphql_proto::session::OpId;

use crate::{
  app::{Class, TestHandler, TestValue},
  harness::{Ack, Harness, Seen, done, subscribe, tick, who, ws_text},
  reply::{asks_for, post},
};

const TICKS: &str = "subscription { ticks }";
/// Its second field is asked for once the first has its value.
const TWO: &str = "mutation { a: write(v: 1) b: write(v: 2) }";

/// A socket with a mark of one octet, whose client reads nothing until the row says so.
fn held() -> Harness {
  let options = Options::new().with_transmit_high_water(NonZeroU32::MIN);
  let mut harness = Harness::acked(options);
  harness.set_ack(Ack::Hold);
  harness
}

/// Every operation whose round ended, in the order seen.
fn rounds(harness: &Harness) -> Vec<OpId> {
  harness
    .actions()
    .iter()
    .filter_map(|seen| match seen {
      Seen::RoundOver { op } => Some(*op),
      _ => None,
    })
    .collect()
}

#[test]
fn a_round_ends_over_http() {
  let mut harness = Harness::new(Options::new());
  harness.feed(post(&asks_for("{ slow }")).as_bytes());
  harness.authenticate(who(Class::Operator));
  let ticket = harness.last_ticket();
  let op = harness.waiting("slow").op();
  assert_eq!(
    harness.actions(),
    [Seen::Authenticate { ticket }, Seen::RoundOver { op }]
  );
}

#[test]
fn each_operation_of_a_socket_ends_its_own() {
  let mut harness = Harness::acked(Options::new());
  let mut input = ws_text(&subscribe("1", "{ slow }"));
  input.extend(ws_text(&subscribe("2", "{ slow }")));
  harness.feed(&input);
  let first = harness.waiting("slow").op();
  let second = harness.waiting("slow").op();
  assert_ne!(first, second);
  let ticket = harness.last_ticket();
  assert_eq!(
    harness.actions(),
    [
      Seen::Init { ticket },
      Seen::RoundOver { op: first },
      Seen::RoundOver { op: second },
    ]
  );
}

#[test]
fn a_result_that_waits_for_its_client_asks_for_nothing() {
  let mut harness = held();
  let mut input = ws_text(&subscribe("1", TICKS));
  input.extend(ws_text(&subscribe("2", "{ slow }")));
  harness.feed(&input);
  let ticks_op = harness.asked_sources()[0];
  let over = rounds(&harness);
  assert_eq!(over.len(), 1);
  let slow_op = over[0];

  harness.give(ticks_op, TestValue::Int(1));
  assert!(harness.queued() > 0);

  harness.fail("slow", "boom");
  assert!(harness.ended().is_empty());

  let (wants_poll, lent, action) = harness.call(|connection, now| {
    let wants = connection.wants_poll();
    let lent = connection.poll_resolve(now, &mut TestHandler::default(), 32);
    (wants, lent, connection.poll_action())
  });
  assert!(!wants_poll);
  assert_eq!(lent, 0);
  assert!(action.is_none());

  harness.set_ack(Ack::Whole);
  harness.tick();
  let frames = harness.ws_frames();
  assert_eq!(frames.len(), 3);
  assert_eq!(frames[0], tick("1", 1));
  assert_eq!(frames[2], done("2"));
  assert_eq!(harness.ended(), [(slow_op, EndReason::Complete)]);
}

#[test]
fn a_mutation_that_outlives_its_client_hears_of_its_rounds() {
  let mut harness = Harness::new(Options::new());
  harness.feed(post(&asks_for(TWO)).as_bytes());
  harness.authenticate(who(Class::Operator));
  assert_eq!(harness.asked(), 1);
  let over = rounds(&harness);
  assert_eq!(over.len(), 1);
  let op = over[0];

  harness.reset();
  assert_eq!(harness.transport(), TransportState::Closed);
  assert!(!harness.finished());

  harness.answer("a", TestValue::Int(1));
  assert_eq!(harness.transport(), TransportState::Closed);
  assert_eq!(harness.asked(), 1);
  assert_eq!(rounds(&harness), [op, op]);

  harness.answer("b", TestValue::Int(2));
  assert_eq!(harness.ended(), [(op, EndReason::Complete)]);
  assert!(harness.finished());
}

#[test]
fn the_end_of_a_round_does_not_outlive_its_operation() {
  let mut harness = Harness::new(Options::new());
  harness.feed(post(&asks_for("{ slow }")).as_bytes());
  let ticket = harness.last_ticket();
  let mut handler = TestHandler::default();
  let (lent, actions) = harness.call(|connection, now| {
    connection.handle_authenticated(now, ticket, who(Class::Operator));
    let lent = connection.poll_resolve(now, &mut handler, 32);
    connection.handle_reset(now);
    let mut actions = Vec::new();
    while let Some(action) = connection.poll_action() {
      actions.push(Seen::from(&action));
    }
    (lent, actions)
  });
  assert_eq!(lent, 1);
  assert_eq!(handler.waiting.len(), 1);
  let op = handler.waiting[0].token.op();
  assert_eq!(
    actions,
    [Seen::OpEnded {
      op,
      reason: EndReason::Reset,
    }]
  );
}
