use core::num::NonZeroU32;

use ::fulmar::proto::h1::{Connection, General, Item, Server};

use super::{Advance, AdvanceError, Segment, Splice, SpliceEndOverflow, Transmit, TxQueue};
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
  })
  .unwrap();
  // Spliced payload is not in memory and does not count toward queued bytes.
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
fn a_splice_that_ends_past_u64_is_refused() {
  let mut tx = TxQueue::new(NonZeroU32::new(262_144).unwrap());
  let exchange = exchange_id();
  let offset = u64::MAX - 5;

  assert_eq!(
    tx.push_splice(Splice {
      exchange,
      offset,
      n: 6,
    }),
    Err(SpliceEndOverflow)
  );
  assert!(tx.is_empty());

  // The last splice that fits drains to the end.
  tx.push_splice(Splice {
    exchange,
    offset,
    n: 5,
  })
  .unwrap();
  tx.advance(Advance::Splice(2)).unwrap();
  tx.advance(Advance::Splice(3)).unwrap();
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
  })
  .unwrap();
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
  })
  .unwrap();
  assert_eq!(tx.head(), Transmit::Empty);

  // Prefix -> Splice -> Suffix stays in order.
  tx.push_run(b"5\r\n");
  tx.push_splice(Splice {
    exchange,
    offset: 10,
    n: 5,
  })
  .unwrap();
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
fn room_behind_a_run_takes_the_next_append_without_growing() {
  let tail_capacity = |tx: &TxQueue| match tx.segments.back() {
    Some(Segment::Bytes { buf, .. }) => buf.capacity(),
    _ => panic!("expected a byte run at the tail"),
  };

  // Once into an empty queue, and once behind a chunk line already queued.
  for prefix in [&b""[..], b"1000\r\n"] {
    let mut tx = TxQueue::new(NonZeroU32::new(262_144).unwrap());
    tx.push_run(prefix);
    tx.push_run_with_room(&[b'a'; 4_096], 2);
    let capacity = tail_capacity(&tx);
    tx.push_run(b"\r\n");
    assert_eq!(tail_capacity(&tx), capacity);
    assert_eq!(tx.segments.len(), 1);
    assert_eq!(tx.bytes(), prefix.len() + 4_098);
  }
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

#[test]
fn partially_drained_run_without_tail_spare_starts_fresh_segment() {
  let mut tx = TxQueue::new(NonZeroU32::new(262_144).unwrap());
  let initial = vec![b'A'; 262_144];
  tx.push_run(&initial);

  let initial_ptr = match tx.head() {
    Transmit::Bytes(s) => s.as_ptr() as usize,
    other => panic!("expected head byte run, got {other:?}"),
  };

  // Drain 1 byte so the head run is partially consumed with zero contiguous tail spare.
  tx.advance(Advance::Bytes(1)).unwrap();
  let mut appended = Vec::new();

  // Repeatedly append via both `push_run` and `reserve_run` while draining 1 byte per step:
  // the partially drained head run must stay in place without shifting, and FIFO order plus
  // byte accounting must hold across segments.
  for i in 0..128u8 {
    let expected_ptr = initial_ptr + 1 + usize::from(i);
    tx.push_run(&[i]);
    appended.push(i);

    let mut run = tx.reserve_run(33).unwrap();
    run.as_mut_slice().fill(i.wrapping_add(1));
    run.commit(33);
    appended.extend(core::iter::repeat_n(i.wrapping_add(1), 33));

    match tx.head() {
      Transmit::Bytes(s) => {
        assert_eq!(
          s.as_ptr() as usize,
          expected_ptr,
          "appending after partial drain must not shift or reallocate the head run"
        );
      }
      other => panic!("expected head byte run, got {other:?}"),
    }

    tx.advance(Advance::Bytes(1)).unwrap();
  }

  let remaining_initial = 262_144 - 1 - 128;
  assert_eq!(tx.bytes(), remaining_initial + appended.len());

  // Drain the rest of the initial run, then verify all appended bytes arrive in exact FIFO order.
  match tx.head() {
    Transmit::Bytes(s) => {
      assert_eq!(s.len(), remaining_initial);
      assert!(s.iter().all(|&b| b == b'A'));
    }
    other => panic!("expected remaining initial run, got {other:?}"),
  }
  tx.advance(Advance::Bytes(remaining_initial)).unwrap();

  let mut drained = Vec::new();
  while let Transmit::Bytes(chunk) = tx.head() {
    let len = chunk.len();
    drained.extend_from_slice(chunk);
    tx.advance(Advance::Bytes(len)).unwrap();
  }
  assert_eq!(drained, appended);
  assert_eq!(tx.bytes(), 0);
  assert_eq!(tx.head(), Transmit::Empty);
  assert!(tx.is_empty());

  // Reproduce the partial-spare reservation case: 32 spare tail bytes + 1 consumed prefix byte
  // satisfies a 32-byte write in place, while a 33-byte reservation starts a fresh segment
  // (including clean rollback if dropped uncommitted) without shifting the head run.
  {
    let mut run = tx.reserve_run(64).unwrap();
    run.as_mut_slice()[..32].fill(b'X');
    run.commit(32);
  }
  let spare_head_ptr = match tx.head() {
    Transmit::Bytes(s) => s.as_ptr() as usize,
    other => panic!("expected head byte run, got {other:?}"),
  };
  tx.advance(Advance::Bytes(1)).unwrap();
  let after_one_ptr = spare_head_ptr + 1;

  // Dropped 33-byte reservation starts a fresh segment and rolls it back cleanly.
  {
    let mut run = tx.reserve_run(33).unwrap();
    run.as_mut_slice().fill(b'Z');
  }
  assert_eq!(tx.bytes(), 31);
  match tx.head() {
    Transmit::Bytes(s) => {
      assert_eq!(s.as_ptr() as usize, after_one_ptr);
      assert_eq!(s.len(), 31);
    }
    other => panic!("expected untouched head byte run, got {other:?}"),
  }

  // Committed 33-byte reservation goes into a fresh segment without shifting the head run.
  {
    let mut run = tx.reserve_run(33).unwrap();
    run.as_mut_slice().fill(b'Y');
    run.commit(33);
  }
  assert_eq!(tx.bytes(), 64);
  match tx.head() {
    Transmit::Bytes(s) => {
      assert_eq!(s.as_ptr() as usize, after_one_ptr);
      assert_eq!(s.len(), 31);
      assert!(s.iter().all(|&b| b == b'X'));
    }
    other => panic!("expected head byte run of 31 'X' bytes, got {other:?}"),
  }
  tx.advance(Advance::Bytes(31)).unwrap();
  assert_eq!(tx.head(), Transmit::Bytes(&[b'Y'; 33]));
  tx.advance(Advance::Bytes(33)).unwrap();
  assert_eq!(tx.head(), Transmit::Empty);
  assert!(tx.is_empty());
}

#[test]
fn the_counters_count_octets_queued_and_written() {
  let mut tx = TxQueue::new(NonZeroU32::new(1).unwrap());
  assert_eq!((tx.queued(), tx.written()), (0, 0));

  tx.push_run(b"hello");
  assert_eq!((tx.queued(), tx.written()), (5, 0));

  // A reservation counts what it commits, and one that is dropped counts nothing.
  drop(tx.reserve_run(64).unwrap());
  assert_eq!((tx.queued(), tx.written()), (5, 0));
  tx.reserve_run(64).unwrap().commit(3);
  assert_eq!((tx.queued(), tx.written()), (8, 0));

  tx.advance(Advance::Bytes(6)).unwrap();
  assert_eq!((tx.queued(), tx.written()), (8, 6));
  assert_eq!(
    tx.advance(Advance::Bytes(3)),
    Err(AdvanceError::OverAdvance)
  );
  assert_eq!((tx.queued(), tx.written()), (8, 6));
  tx.advance(Advance::Bytes(2)).unwrap();

  // Spliced octets are in neither.
  tx.push_splice(Splice {
    exchange: exchange_id(),
    offset: 0,
    n: 100,
  })
  .unwrap();
  tx.advance(Advance::Splice(100)).unwrap();
  assert_eq!((tx.queued(), tx.written()), (8, 8));

  // What is dropped unwritten stays unwritten.
  tx.push_run(b"gone");
  tx.clear();
  assert!(tx.is_empty());
  assert_eq!(tx.bytes(), 0);
  assert_eq!((tx.queued(), tx.written()), (12, 8));
}

#[test]
fn what_is_left_to_write_prints_no_octets() {
  let bytes = Transmit::Bytes(b"secret");
  assert_eq!(format!("{bytes:?}"), "Bytes { len: 6 }");
  assert!(!bytes.is_empty());

  let splice = Transmit::Splice(Splice {
    exchange: exchange_id(),
    offset: 4,
    n: 2,
  });
  assert!(format!("{splice:?}").starts_with("Splice(Splice { "));
  assert!(!splice.is_empty());

  assert_eq!(format!("{:?}", Transmit::Empty), "Empty");
  assert!(Transmit::Empty.is_empty());
}

#[test]
fn every_octet_moves_and_a_spliced_one_was_never_queued() {
  let mut tx = TxQueue::new(NonZeroU32::MIN);
  tx.push_run(b"abc");
  tx.push_splice(Splice {
    exchange: exchange_id(),
    offset: 0,
    n: 10,
  })
  .unwrap();
  assert_eq!(tx.advance(Advance::Bytes(2)), Ok(false));
  assert_eq!(tx.advance(Advance::Bytes(1)), Ok(true));
  assert_eq!(tx.advance(Advance::Splice(9)), Ok(false));
  assert_eq!((tx.queued(), tx.written(), tx.moved()), (3, 3, 12));
  assert_eq!(tx.advance(Advance::Splice(1)), Ok(true));
  assert_eq!((tx.queued(), tx.written(), tx.moved()), (3, 3, 13));
}
