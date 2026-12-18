use core::num::NonZeroU32;

use ::fulmar::proto::h1::{Connection, General, Item, Server};

use super::{Advance, AdvanceError, Splice, Transmit, TxQueue};
use crate::ids::ExchangeId;

fn exchange_id() -> ExchangeId {
  let mut connection = Connection::<Server, General>::new();
  let mut items = connection.handle(b"GET / HTTP/1.1\r\nHost: h\r\n\r\n");
  match items.next().unwrap() {
    Some(Item::Head { exchange, .. }) => exchange,
    other => panic!("expected request head, got {other:?}"),
  }
}

#[test]
fn a_partial_report_leaves_the_rest_of_the_run_at_the_head() {
  let mut tx = TxQueue::new(NonZeroU32::new(262_144).unwrap());
  tx.push_run(b"hello world");
  assert_eq!(tx.bytes(), 11);
  assert_eq!(tx.head(), Transmit::Bytes(b"hello world"));

  tx.advance(Advance::Bytes(6)).unwrap();
  assert_eq!(tx.bytes(), 5);
  assert_eq!(tx.head(), Transmit::Bytes(b"world"));

  tx.advance(Advance::Bytes(5)).unwrap();
  assert_eq!(tx.bytes(), 0);
  assert_eq!(tx.head(), Transmit::Empty);
  assert!(tx.is_empty());
}

#[test]
fn a_partial_splice_report_advances_its_offset() {
  let mut tx = TxQueue::new(NonZeroU32::new(262_144).unwrap());
  let exchange = exchange_id();

  tx.push_splice(Splice {
    exchange,
    offset: 100,
    n: 50,
  });
  // Spliced payload is not in memory and does not count toward queued bytes (§5.5).
  assert_eq!(tx.bytes(), 0);
  assert_eq!(
    tx.head(),
    Transmit::Splice(Splice {
      exchange,
      offset: 100,
      n: 50,
    })
  );

  tx.advance(Advance::Splice(20)).unwrap();
  assert_eq!(
    tx.head(),
    Transmit::Splice(Splice {
      exchange,
      offset: 120,
      n: 30,
    })
  );

  tx.advance(Advance::Splice(30)).unwrap();
  assert_eq!(tx.head(), Transmit::Empty);
  assert!(tx.is_empty());
}

#[test]
fn production_stops_above_high_water_admitting_one() {
  let high_water = NonZeroU32::new(262_144).unwrap();
  let mut tx = TxQueue::new(high_water);

  // Fill to exactly 262 144 bytes queued: still at high-water, so one more item is admitted.
  let exact = vec![b'a'; 262_144];
  tx.push_run(&exact);
  assert_eq!(tx.bytes(), 262_144);
  assert!(
    tx.under_high_water(),
    "at 262 144 bytes queued, one more item must be admitted"
  );

  // Admit that one item; now strictly above high-water, so the next waits.
  tx.push_run(b"!");
  assert_eq!(tx.bytes(), 262_145);
  assert!(
    !tx.under_high_water(),
    "above 262 144 bytes queued, production must stop"
  );

  // Spliced payload does not change the high-water accounting.
  tx.push_splice(Splice {
    exchange: exchange_id(),
    offset: 0,
    n: 4_194_304,
  });
  assert_eq!(tx.bytes(), 262_145);

  // Draining 1 byte brings queued bytes back to 262 144 and re-opens production.
  tx.advance(Advance::Bytes(1)).unwrap();
  assert_eq!(tx.bytes(), 262_144);
  assert!(tx.under_high_water());
}

#[test]
fn segments_preserve_fifo_order_and_reject_contract_violations() {
  let mut tx = TxQueue::new(NonZeroU32::new(1_024).unwrap());
  let exchange = exchange_id();

  assert_eq!(tx.advance(Advance::Bytes(1)), Err(AdvanceError::Empty));
  assert_eq!(tx.advance(Advance::Splice(1)), Err(AdvanceError::Empty));

  // Empty runs and zero-length splices are no-ops.
  tx.push_run(b"");
  tx.push_splice(Splice {
    exchange,
    offset: 0,
    n: 0,
  });
  assert_eq!(tx.head(), Transmit::Empty);

  // Prefix -> Splice -> Suffix stays in order.
  tx.push_run(b"5\r\n");
  tx.push_splice(Splice {
    exchange,
    offset: 10,
    n: 5,
  });
  tx.push_run(b"\r\n");

  assert_eq!(
    tx.advance(Advance::Splice(1)),
    Err(AdvanceError::WrongSegment)
  );
  assert_eq!(
    tx.advance(Advance::Bytes(4)),
    Err(AdvanceError::OverAdvance)
  );
  tx.advance(Advance::Bytes(3)).unwrap();

  assert_eq!(
    tx.advance(Advance::Bytes(1)),
    Err(AdvanceError::WrongSegment)
  );
  assert_eq!(
    tx.advance(Advance::Splice(6)),
    Err(AdvanceError::OverAdvance)
  );
  tx.advance(Advance::Splice(5)).unwrap();

  assert_eq!(tx.head(), Transmit::Bytes(b"\r\n"));
  tx.advance(Advance::Bytes(2)).unwrap();
  assert_eq!(tx.head(), Transmit::Empty);
}

#[test]
fn dropped_reservation_rolls_back_without_queuing_bytes() {
  let mut tx = TxQueue::new(NonZeroU32::new(1_024).unwrap());
  {
    let mut run = tx.reserve_run(16).unwrap();
    run.as_mut_slice().fill(0x55);
  }
  assert_eq!(tx.bytes(), 0);
  assert_eq!(tx.head(), Transmit::Empty);

  tx.push_run(b"head");
  {
    let mut run = tx.reserve_run(16).unwrap();
    run.as_mut_slice().fill(0x66);
  }
  assert_eq!(tx.bytes(), 4);
  assert_eq!(tx.head(), Transmit::Bytes(b"head"));
}

#[test]
fn oversized_reservation_returns_none_without_mutating_queue() {
  let mut tx = TxQueue::new(NonZeroU32::new(1_024).unwrap());
  assert!(tx.reserve_run(usize::MAX).is_none());
  assert!(tx.reserve_run(isize::MAX as usize).is_none());
  assert!(tx.is_empty());
  assert_eq!(tx.bytes(), 0);

  tx.push_run(b"keep");
  assert!(tx.reserve_run(usize::MAX).is_none());
  assert!(tx.reserve_run(isize::MAX as usize).is_none());
  assert_eq!(tx.bytes(), 4);
  assert_eq!(tx.head(), Transmit::Bytes(b"keep"));
}
