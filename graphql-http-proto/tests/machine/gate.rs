//! What the client sent goes before what the server has to say.

use core::num::NonZeroU32;

use graphql_http_proto::{Action, DropReason, EndReason, Options};

use crate::{
  app::{SourceStep, TestValue},
  harness::{
    Ack, Event, Frame, Harness, Seen, done, every_split, next, subscribe, tick, ticks, ws_frame,
    ws_text,
  },
};

const TICKS: &str = "subscription { ticks }";
const PING: &str = r#"{"type":"ping"}"#;
const COMPLETED: Event = Event::OpDropped {
  reason: DropReason::Completed,
};

fn pong() -> Frame {
  Frame::Text(r#"{"type":"pong"}"#.to_owned())
}

/// A socket with a mark of one octet, whose client reads nothing until the row says so.
fn held() -> Harness {
  let options = Options::new().with_transmit_high_water(NonZeroU32::MIN);
  let mut harness = Harness::acked(options);
  harness.set_ack(Ack::Hold);
  harness
}

/// The client reads all there is from here on.
fn release(harness: &mut Harness) {
  harness.set_ack(Ack::Whole);
  harness.tick();
}

#[test]
fn a_complete_goes_first() {
  let mut harness = held();
  harness.subscribe("1", TICKS);
  let op = harness.asked_sources()[0];
  harness.send(PING);
  harness.give(op, TestValue::Int(1));
  harness.complete("1");
  assert!(harness.ended().is_empty());
  let queued = harness.queued();
  let action = harness.call(|connection, now| {
    connection.handle_transmitted(now, queued);
    connection.poll_action()
  });
  let action = action.as_ref().map(Seen::from);
  assert_eq!(
    action,
    Some(Seen::OpEnded {
      op,
      reason: EndReason::Cancelled
    })
  );
  release(&mut harness);
  assert!(harness.ws_frames().is_empty());
}

#[test]
fn subscribe_and_complete_in_one_feed() {
  let mut harness = Harness::acked(Options::new());
  let mut input = ws_text(&subscribe("1", TICKS));
  input.extend(ws_text(r#"{"id":"1","type":"complete"}"#));
  harness.feed(&input);
  assert_eq!(harness.begun(), 0);
  assert_eq!(harness.raised(COMPLETED), 1);
  assert!(harness.ended().is_empty());
  harness.subscribe("1", TICKS);
  assert_eq!(harness.begun(), 1);
  assert!(harness.ws_frames().is_empty());
}

#[test]
fn a_complete_drops_what_waits_to_open() {
  let mut harness = held();
  let mut input = ws_text(&subscribe("1", TICKS));
  input.extend(ws_text(PING));
  harness.feed(&input);
  assert_eq!(harness.begun(), 0);
  harness.complete("1");
  assert_eq!(harness.raised(COMPLETED), 0);
  release(&mut harness);
  assert_eq!(harness.begun(), 0);
  assert_eq!(harness.raised(COMPLETED), 1);
  assert_eq!(harness.ws_frames(), [pong()]);

  harness.source("ticks", ticks(&[1]).chain([SourceStep::End]));
  harness.subscribe("1", TICKS);
  assert_eq!(harness.begun(), 1);
  assert_eq!(harness.ws_frames(), [tick("1", 1), done("1")]);
}

#[test]
fn operations_open_one_at_a_time() {
  let mut harness = held();
  let mut input = Vec::new();
  for id in 0..32 {
    let query = "query ($n: Int!) { big(n: $n) }";
    input.extend(ws_text(&format!(
      r#"{{"id":"{id}","type":"subscribe","payload":{{"query":"{query}","variables":{{"n":null}}}}}}"#
    )));
  }
  harness.feed(&input);
  for begun in 1..=32 {
    assert_eq!(harness.begun(), begun);
    // All of one refusal is one item, in one run or in more.
    while harness.begun() == begun && harness.queued() > 0 {
      harness.ack(harness.queued());
    }
  }
  assert_eq!(harness.begun(), 32);
  let frames = harness.ws_frames();
  assert_eq!(frames.len(), 64);
  for (id, frames) in frames.chunks(2).enumerate() {
    let id = id.to_string();
    let Frame::Text(refused) = &frames[0] else {
      panic!("{frames:?}");
    };
    let begins = format!(r#"{{"id":"{id}","type":"next","payload":{{"errors":["#);
    assert!(refused.starts_with(&begins), "{refused}");
    assert_eq!(frames[1], done(&id));
  }
}

#[test]
fn pings_do_not_fill_memory() {
  let mut harness = Harness::acked(Options::new());
  harness.set_ack(Ack::Hold);
  for ping in [ws_text(PING), ws_frame(true, 9, b"")] {
    for feed in ping.repeat(100_000).chunks(16_384) {
      harness.feed(feed);
    }
    assert!(!harness.read_buffer_open());
    let held = harness.queued();
    let pong = 2 + PING.len();
    assert!(held <= 262_144 + pong + 2_413, "{held}");
  }
  release(&mut harness);
  let frames = harness.ws_frames();
  let answers = frames.iter().filter(|frame| **frame == pong()).count();
  assert_eq!(answers, 100_000);
  let mut others = frames.iter().filter(|frame| **frame != pong());
  assert!(others.all(|frame| *frame == Frame::Pong(Vec::new())));
}

#[test]
fn the_messages_that_wait_are_bounded() {
  let mut harness = held();
  let ping = ws_text(PING);
  let count = 16_384 / ping.len();
  // `assert_invariants` counts what waits, behind each call.
  harness.feed(&ping.repeat(count));
  assert_eq!(harness.queued(), 2 + PING.len());
  release(&mut harness);
  assert_eq!(harness.ws_frames().len(), count);
}

#[test]
fn a_fragmented_message_is_one() {
  let text = subscribe("1", "{ hello }");
  let (first, rest) = text.split_at(20);
  let (second, third) = rest.split_at(20);
  let input = [
    ws_frame(false, 1, first.as_bytes()),
    ws_frame(false, 0, second.as_bytes()),
    ws_frame(true, 9, b"x"),
    ws_frame(true, 0, third.as_bytes()),
  ]
  .concat();
  let expected = [
    Frame::Pong(b"x".to_vec()),
    next("1", r#"{"data":{"hello":"world"}}"#),
    done("1"),
  ];
  every_split(&input, 6, |cuts| {
    let mut harness = Harness::acked(Options::new());
    harness.feed_split(&input, cuts);
    assert_eq!(harness.ws_frames(), expected, "cut at {cuts:?}");
  });
}

#[test]
fn pieces_change_no_operations_order() {
  let of = |frames: &[Frame], id: &str| -> Vec<Frame> {
    let begins = format!(r#"{{"id":"{id}","#);
    let mine =
      |frame: &&Frame| matches!(frame, Frame::Text(text) if text.starts_with(begins.as_str()));
    frames.iter().filter(mine).cloned().collect()
  };
  let pieces = (0..8).map(|seed| Ack::Pieces { seed });
  for ack in [Ack::Whole].into_iter().chain(pieces) {
    let mut harness = Harness::acked(Options::new());
    harness.set_ack(ack);
    harness.source("ticks", ticks(&[1, 2, 3]).chain([SourceStep::End]));
    harness.source("ticks", ticks(&[4, 5]).chain([SourceStep::End]));
    let mut input = ws_text(&subscribe("a", TICKS));
    input.extend(ws_text(&subscribe("b", TICKS)));
    harness.feed(&input);
    let frames = harness.ws_frames();
    let a = [tick("a", 1), tick("a", 2), tick("a", 3), done("a")];
    assert_eq!(of(&frames, "a"), a, "{ack:?}");
    assert_eq!(
      of(&frames, "b"),
      [tick("b", 4), tick("b", 5), done("b")],
      "{ack:?}"
    );
    assert_eq!(frames.len(), 7, "{ack:?}");
  }
}

#[test]
fn a_demand_waits_for_room_on_a_socket() {
  let mut harness = held();
  let mut input = ws_text(&subscribe("1", TICKS));
  input.extend(ws_text(&subscribe("2", TICKS)));
  harness.feed(&input);
  let ops = harness.asked_sources();
  assert_eq!(ops.len(), 2);
  harness.give(ops[0], TestValue::Int(1));
  let queued = harness.queued();
  assert!(queued > 1);
  let demanded = harness.call(|connection, now| {
    let before = connection.poll_action().is_none();
    connection.handle_transmitted(now, queued);
    let action = connection.poll_action();
    before && matches!(action, Some(Action::SourceDemand { op }) if op == ops[0])
  });
  assert!(demanded);
}
