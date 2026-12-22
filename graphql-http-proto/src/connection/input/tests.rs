use core::num::NonZeroU32;

use super::{InputBuffer, InputError};

fn buffer(max: u32) -> InputBuffer {
  InputBuffer::new(NonZeroU32::new(max).unwrap())
}

/// The byte at `position` of the test stream.
fn stream_byte(position: usize) -> u8 {
  (position % 251) as u8
}

/// Drives an [`InputBuffer`] with a known byte stream, checks every byte that comes out, and counts
/// the unread bytes that `read_buffer` moved, whether by compaction or by reallocation.
struct Stream {
  input: InputBuffer,
  written: usize,
  read: usize,
  moved: usize,
}

impl Stream {
  fn new(max: u32) -> Self {
    Self {
      input: buffer(max),
      written: 0,
      read: 0,
      moved: 0,
    }
  }

  /// Offers the buffer to a socket holding `available` bytes. Returns how many it took, or `None`
  /// when the buffer offered no space.
  fn fill(&mut self, starved: bool, available: usize) -> Option<usize> {
    let before = self.input.buffered().as_ptr() as usize;
    let written = self.written;
    let has_room = self.input.has_room(starved);
    let take = self.input.read_buffer(starved).map(|spare| {
      assert!(!spare.is_empty(), "an offer must hold at least one byte");
      let take = spare.len().min(available);
      for (i, slot) in spare.iter_mut().take(take).enumerate() {
        *slot = stream_byte(written + i);
      }
      take
    });
    assert_eq!(has_room, take.is_some());
    if self.input.buffered().as_ptr() as usize != before {
      self.moved += self.input.len();
    }
    assert!(
      self.input.capacity() <= self.input.max(),
      "capacity {} exceeded the maximum {}",
      self.input.capacity(),
      self.input.max()
    );
    if let Some(take) = take {
      self.input.commit_read(take).unwrap();
      self.written += take;
    }
    take
  }

  /// Fills until `n` more bytes are buffered.
  fn fill_all(&mut self, n: usize) {
    let mut left = n;
    while left > 0 {
      left -= self.fill(true, left).expect("expected spare input space");
    }
  }

  fn consume(&mut self, n: usize) {
    for (i, &byte) in self.input.buffered()[..n].iter().enumerate() {
      assert_eq!(byte, stream_byte(self.read + i), "at offset {i}");
    }
    self.input.consume(n).unwrap();
    self.read += n;
    assert_eq!(self.input.len(), self.written - self.read);
  }
}

#[test]
fn a_starved_buffer_with_room_always_offers_it() {
  // One burst holds request A, 7 000 bytes, and the first 9 384 bytes of request B, whose head is
  // 12 000 bytes. Once A is consumed, only more of B can release anything.
  let mut stream = Stream::new(16_384);
  stream.fill_all(16_384);
  stream.consume(7_000);

  assert_eq!(
    stream.fill(false, 1),
    None,
    "a caller with bytes to work on is deferred at full capacity"
  );
  assert_eq!(stream.fill(true, 2_616), Some(2_616));
  assert_eq!(stream.input.len(), 12_000);
  stream.consume(12_000);
  assert!(stream.input.is_empty());
}

#[test]
fn a_full_buffer_offers_nothing() {
  let mut stream = Stream::new(16_384);
  stream.fill_all(16_384);
  assert_eq!(stream.fill(true, 1), None);
  assert_eq!(stream.fill(false, 1), None);

  stream.consume(1);
  assert_eq!(stream.fill(true, 2), Some(1));
  assert_eq!(stream.fill(true, 1), None);
}

#[test]
fn small_consumptions_move_no_more_than_they_consume() {
  let mut stream = Stream::new(65_536);
  stream.fill_all(65_536);
  stream.moved = 0;

  let consumed = 200_000;
  let mut refills = 0;
  for _ in 0..consumed {
    stream.consume(1);
    if stream.fill(false, usize::MAX).is_some() {
      refills += 1;
    }
  }
  assert!(refills > 0, "the buffer never reopened");
  assert!(
    stream.moved <= consumed,
    "{consumed} one-byte consumptions moved {} bytes",
    stream.moved
  );
}

#[test]
fn a_starved_unit_read_one_byte_at_a_time_is_moved_once() {
  let mut stream = Stream::new(16_384);
  stream.fill_all(16_384);
  stream.consume(7_000);
  stream.moved = 0;

  for _ in 0..7_000 {
    assert_eq!(stream.fill(true, 1), Some(1));
  }
  assert_eq!(stream.fill(true, 1), None, "the buffer is full");
  assert_eq!(stream.moved, 9_384);
  stream.consume(16_384);
}

#[test]
fn the_first_read_allocates_little() {
  let mut stream = Stream::new(1_048_576);
  assert_eq!(stream.input.capacity(), 0);
  stream.fill_all(300);
  assert_eq!(stream.input.capacity(), 16_384);

  let mut small = Stream::new(100);
  assert_eq!(small.fill(true, usize::MAX), Some(100));
  assert_eq!(small.input.capacity(), 100);
}

#[test]
fn a_mixed_run_grows_to_the_maximum_and_no_further() {
  const MAX: usize = 200_000;
  let mut stream = Stream::new(200_000);
  let mut state = 0x2545_F491_u32;
  let mut next = |bound: usize| {
    state = state.wrapping_mul(1_664_525).wrapping_add(1_013_904_223);
    (state >> 8) as usize % bound
  };
  let mut full = 0;

  for step in 0..4_096_usize {
    // 128 steps that mostly read, then 128 that mostly consume.
    let (read, consume) = if (step / 128).is_multiple_of(2) {
      (8_192, 2_048)
    } else {
      (2_048, 8_192)
    };
    let starved = step.is_multiple_of(3);
    let room = stream.input.len() < MAX;
    let took = stream.fill(starved, next(read) + 1);
    if starved {
      assert_eq!(took.is_some(), room, "at step {step}");
    }
    if stream.input.len() == MAX {
      full += 1;
      assert_eq!(stream.fill(true, 1), None);
    }
    let n = next(consume).min(stream.input.len());
    stream.consume(n);
  }

  assert!(full > 0, "the run never filled the buffer");
  assert_eq!(stream.input.capacity(), MAX);
}

#[test]
fn spare_space_is_offered_again_without_zeroing() {
  let mut input = buffer(64);
  let first = input.read_buffer(false).unwrap();
  assert_eq!(first.len(), 64);
  first[..3].copy_from_slice(&[b'A', 0xA5, 0x5A]);
  assert_eq!(input.read_buffer(false).unwrap()[..3], [b'A', 0xA5, 0x5A]);

  input.commit_read(1).unwrap();
  assert_eq!(input.buffered(), b"A");
  assert_eq!(input.read_buffer(false).unwrap()[..2], [0xA5, 0x5A]);

  // An emptied buffer offers all of its space from the front.
  input.consume(1).unwrap();
  let next = input.read_buffer(false).unwrap();
  assert_eq!(next.len(), 64);
  assert_eq!(next[1..3], [0xA5, 0x5A]);
}

#[test]
fn clear_drops_the_backlog_and_keeps_the_allocation() {
  let mut stream = Stream::new(16_384);
  stream.fill_all(16_384);
  stream.consume(1);
  stream.input.clear();
  assert!(stream.input.is_empty());
  assert_eq!(stream.input.capacity(), 16_384);
  assert_eq!(stream.input.read_buffer(false).unwrap().len(), 16_384);
}

#[test]
fn out_of_bounds_commit_and_consume_are_refused() {
  let mut input = buffer(32);
  assert_eq!(input.commit_read(1), Err(InputError::ReadOverflow));
  assert_eq!(input.consume(1), Err(InputError::ConsumeOverflow));

  let offered = input.read_buffer(false).unwrap().len();
  assert_eq!(
    input.commit_read(offered + 1),
    Err(InputError::ReadOverflow)
  );
  assert_eq!(input.len(), 0);

  let buf = input.read_buffer(false).unwrap();
  buf[..4].copy_from_slice(b"ping");
  input.commit_read(4).unwrap();
  // Calling `commit_read` again without a new `read_buffer()` offer is refused.
  assert_eq!(input.commit_read(1), Err(InputError::ReadOverflow));
  assert_eq!(input.buffered(), b"ping");
  assert_eq!(input.consume(5), Err(InputError::ConsumeOverflow));
  input.consume(4).unwrap();
  assert!(input.is_empty());
}

#[test]
fn the_front_is_changed_in_place() {
  let mut input = buffer(64);
  let spare = input.read_buffer(true).unwrap();
  spare[..5].copy_from_slice(b"abcde");
  input.commit_read(5).unwrap();
  input.consume(1).unwrap();
  input.front_mut(2).copy_from_slice(b"BC");
  assert_eq!(input.buffered(), b"BCde");
  assert_eq!(input.front_mut(9).len(), 4);
  input.consume(4).unwrap();
  assert!(input.front_mut(9).is_empty());
}
