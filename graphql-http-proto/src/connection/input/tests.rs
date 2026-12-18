use core::num::NonZeroU32;

use super::{InputBuffer, InputError};

fn write_bytes(input: &mut InputBuffer, data: &[u8]) {
  let mut offset = 0;
  while offset < data.len() {
    let dst = input.read_buffer().expect("expected spare input space");
    let take = dst.len().min(data.len() - offset);
    dst[..take].copy_from_slice(&data[offset..offset + take]);
    input.commit_read(take).unwrap();
    offset += take;
  }
}

#[test]
fn compaction_is_lazy() {
  let max = NonZeroU32::new(65_536).unwrap();
  let mut input = InputBuffer::new(max);

  let payload: Vec<u8> = (0..2_048u32).map(|i| (i % 251) as u8).collect();
  write_bytes(&mut input, &payload);

  let start_ptr = input.buffered().as_ptr() as usize;
  let mut moves = 0usize;
  let mut expected_ptr = start_ptr;

  // 1 000 small consumptions must advance lazily without moving the backlog (gate 26).
  for (i, &expected_byte) in payload.iter().enumerate().skip(1).take(1_000) {
    input.consume(1).unwrap();
    let ptr = input.buffered().as_ptr() as usize;
    if ptr != expected_ptr + 1 {
      moves += 1;
    }
    expected_ptr = ptr;
    assert_eq!(input.len(), 2_048 - i);
    assert_eq!(input.buffered()[0], expected_byte);
  }
  assert_eq!(
    moves, 0,
    "1 000 small consumptions moved the backlog {moves} times instead of advancing lazily"
  );

  // Even after exhausting the tail of the 64 KiB allocation, reclaiming space moves at most once
  // per reserve and keeps capacity within `input_buffer_max`.
  let remaining_to_end = 65_536 - 2_048;
  let filler = vec![0xABu8; remaining_to_end];
  write_bytes(&mut input, &filler);
  assert_eq!(input.len(), 64_536);

  // Consume enough to free half the buffer, then request spare space: one in-place reclamation.
  input.consume(40_000).unwrap();
  let before_reclaim = input.buffered().as_ptr() as usize;
  let spare = input.read_buffer().expect("space must be reclaimable");
  assert!(!spare.is_empty());
  assert!(
    input.capacity() <= 65_536,
    "capacity {} exceeded input_buffer_max",
    input.capacity()
  );
  // Backlog was reclaimed back toward the start of the buffer in a single move.
  assert!(input.buffered().as_ptr() as usize <= before_reclaim);
}

#[test]
fn full_buffer_refill_defers_until_amortized_reclaim() {
  let max = NonZeroU32::new(128).unwrap();
  let mut input = InputBuffer::new(max);

  let data: Vec<u8> = (0..128u8).collect();
  write_bytes(&mut input, &data);
  assert_eq!(input.len(), 128);
  assert!(input.read_buffer().is_none());

  // Consuming 1 byte from a full buffer must NOT copy the 127-byte backlog on every byte;
  // `read_buffer` defers refilling until at least half the buffer is reclaimable.
  input.consume(1).unwrap();
  let ptr_after_one = input.buffered().as_ptr();
  assert!(input.read_buffer().is_none());
  assert_eq!(input.buffered().as_ptr(), ptr_after_one);

  // Explicit `compact()` makes those bytes available when a caller cannot make progress without
  // more bytes, while keeping capacity within `input_buffer_max`.
  input.compact();
  let spare = input.read_buffer().expect("explicit compact frees 1 byte");
  assert_eq!(spare.len(), 1);
  spare[0] = 0xEE;
  input.commit_read(1).unwrap();
  assert_eq!(input.len(), 128);
  assert!(input.capacity() <= 128);
  assert_eq!(&input.buffered()[..127], &data[1..]);
  assert_eq!(input.buffered()[127], 0xEE);

  // Consuming half the buffer (64 bytes) lets `read_buffer` reclaim in place automatically.
  input.consume(64).unwrap();
  let spare = input
    .read_buffer()
    .expect("half-consumed buffer reclaims in place");
  assert_eq!(spare.len(), 64);
  assert!(input.capacity() <= 128);
}

#[test]
fn short_reads_and_repeated_polls_keep_initialized_spare_space() {
  let mut input = InputBuffer::new(NonZeroU32::new(64).unwrap());

  // Plant a non-zero marker in the unconsumed spare tail beyond the committed byte.
  let first = input.read_buffer().unwrap();
  assert_eq!(first.len(), 64);
  first[0] = b'A';
  first[1] = 0xA5;
  first[2] = 0x5A;
  // Repeated poll without committing must not re-zero the spare tail.
  let polled = input.read_buffer().unwrap();
  assert_eq!(polled[1], 0xA5);
  assert_eq!(polled[2], 0x5A);

  // Committing 1 byte and consuming 1 byte must leave the remaining spare tail untouched.
  input.commit_read(1).unwrap();
  assert_eq!(input.buffered(), b"A");
  input.consume(1).unwrap();

  let next = input.read_buffer().unwrap();
  assert_eq!(next.len(), 63);
  assert_eq!(
    next[0], 0xA5,
    "short read/consume must not re-zero already initialized spare space"
  );
  assert_eq!(next[1], 0x5A);
}

#[test]
fn out_of_bounds_commit_and_consume_are_refused() {
  let mut input = InputBuffer::new(NonZeroU32::new(32).unwrap());
  assert_eq!(input.commit_read(1), Err(InputError::ReadOverflow));
  assert_eq!(input.consume(1), Err(InputError::ConsumeOverflow));

  let offered = input.read_buffer().unwrap().len();
  assert_eq!(
    input.commit_read(offered + 1),
    Err(InputError::ReadOverflow)
  );
  assert_eq!(input.len(), 0);

  let buf = input.read_buffer().unwrap();
  buf[..4].copy_from_slice(b"ping");
  input.commit_read(4).unwrap();
  // Calling `commit_read` again without a new `read_buffer()` offer is refused.
  assert_eq!(input.commit_read(1), Err(InputError::ReadOverflow));
  assert_eq!(input.buffered(), b"ping");
  assert_eq!(input.consume(5), Err(InputError::ConsumeOverflow));
  input.consume(4).unwrap();
  assert!(input.is_empty());
}
