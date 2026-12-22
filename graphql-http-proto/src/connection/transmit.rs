//! Outbound transmit queue of byte runs and splice points.

use core::fmt;
#[cfg(all(any(feature = "std", feature = "alloc"), target_has_atomic = "ptr"))]
use core::{alloc::Layout, num::NonZeroU32};
#[cfg(all(any(feature = "std", feature = "alloc"), target_has_atomic = "ptr"))]
use std::collections::VecDeque;

#[cfg(all(any(feature = "std", feature = "alloc"), target_has_atomic = "ptr"))]
use bytes_1::{Buf, BytesMut};

use crate::ids::ExchangeId;

/// Upper bound on any single byte-run allocation so `BytesMut::with_capacity` and `Vec`'s 2x
/// growth never exceed `isize::MAX` and panic with capacity overflow.
#[cfg(all(any(feature = "std", feature = "alloc"), target_has_atomic = "ptr"))]
#[allow(dead_code, reason = "used by TxQueue, which no connection owns yet")]
const MAX_ALLOC_BYTES: usize = (isize::MAX as usize) >> 1;

#[cfg(all(any(feature = "std", feature = "alloc"), target_has_atomic = "ptr"))]
#[allow(dead_code, reason = "used by TxQueue, which no connection owns yet")]
fn layout_fits(len: usize) -> bool {
  len <= MAX_ALLOC_BYTES && Layout::array::<u8>(len).is_ok()
}

/// A splice segment at the head of the transmit queue: `n` payload octets of `exchange`'s
/// representation starting at `offset`.
#[derive(Clone, Copy, PartialEq, Eq, Debug)]
pub struct Splice {
  /// The exchange whose download representation is being spliced.
  pub exchange: ExchangeId,
  /// Byte offset into the representation where the remaining octets begin.
  pub offset: u64,
  /// Number of payload octets remaining in this splice segment.
  pub n: u64,
}

/// What remains of the head segment of the transmit queue.
///
/// `Debug` prints the length of a byte run and never its octets, which are response bodies.
#[derive(Clone, Copy, PartialEq, Eq)]
pub enum Transmit<'a> {
  /// Unsent bytes of the head byte run.
  Bytes(&'a [u8]),
  /// Unsent payload octets of the head splice point, with `offset` advanced and `n` shrunk by
  /// prior `handle_spliced` reports.
  Splice(Splice),
  /// The transmit queue is empty.
  Empty,
}

impl Transmit<'_> {
  /// Whether there is nothing to write.
  #[inline]
  pub const fn is_empty(&self) -> bool {
    matches!(self, Self::Empty)
  }
}

impl fmt::Debug for Transmit<'_> {
  fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
    match self {
      Self::Bytes(bytes) => f.debug_struct("Bytes").field("len", &bytes.len()).finish(),
      Self::Splice(splice) => f.debug_tuple("Splice").field(splice).finish(),
      Self::Empty => f.write_str("Empty"),
    }
  }
}

/// Driver acknowledgement for the head segment of [`TxQueue`].
#[cfg(all(any(feature = "std", feature = "alloc"), target_has_atomic = "ptr"))]
#[derive(Clone, Copy, PartialEq, Eq, Debug)]
#[allow(dead_code, reason = "nothing reports progress to the queue yet")]
pub(crate) enum Advance {
  /// `n` bytes of the head byte run were written to the socket.
  Bytes(usize),
  /// `n` payload octets of the head splice point were written to the socket.
  Splice(u64),
}

/// Refusal returned when a driver progress report violates the transmit queue's state.
#[cfg(all(any(feature = "std", feature = "alloc"), target_has_atomic = "ptr"))]
#[derive(Clone, Copy, PartialEq, Eq, Debug)]
#[allow(dead_code, reason = "nothing checks this yet")]
pub(crate) enum AdvanceError {
  /// The queue has no head segment to advance.
  Empty,
  /// The report kind (`Bytes` vs `Splice`) did not match the head segment.
  WrongSegment,
  /// The report exceeded the remaining bytes/octets of the head segment.
  OverAdvance,
  /// Advancing a splice point's offset would overflow `u64`.
  OffsetOverflow,
}

/// Refusal of a splice whose last octet lies past `u64::MAX`, so no report could ever finish it.
#[cfg(all(any(feature = "std", feature = "alloc"), target_has_atomic = "ptr"))]
#[derive(Clone, Copy, PartialEq, Eq, Debug)]
#[allow(dead_code, reason = "nothing checks this yet")]
pub(crate) struct SpliceEndOverflow;

#[cfg(all(any(feature = "std", feature = "alloc"), target_has_atomic = "ptr"))]
#[allow(dead_code, reason = "stored in TxQueue, which no connection owns yet")]
enum Segment {
  Bytes {
    buf: BytesMut,
    /// Conservative upper bound on the consumed prefix retained by `buf` after `Buf::advance`,
    /// used to verify total underlying allocation size before growing `buf`.
    consumed: usize,
  },
  Splice(Splice),
}

/// FIFO transmit queue holding in-memory byte runs and zero-copy splice points.
///
/// Spliced payload is not held in memory and does not count toward [`bytes`](Self::bytes) or
/// [`under_high_water`](Self::under_high_water).
#[cfg(all(any(feature = "std", feature = "alloc"), target_has_atomic = "ptr"))]
#[allow(dead_code, reason = "no connection owns the queue yet")]
pub(crate) struct TxQueue {
  segments: VecDeque<Segment>,
  bytes: usize,
  high_water: usize,
  /// Octets ever queued, spliced ones aside.
  queued: u64,
  /// Octets ever reported written, spliced ones aside.
  written: u64,
}

/// `n` as the counters count. No target this crate builds for has a `usize` past `u64`.
#[cfg(all(any(feature = "std", feature = "alloc"), target_has_atomic = "ptr"))]
fn octets(n: usize) -> u64 {
  u64::try_from(n).unwrap_or(u64::MAX)
}

/// Writable reservation at the tail byte run of a [`TxQueue`].
///
/// Dropping without calling [`commit`](Self::commit) rolls the tail byte run back to its previous
/// length so a refused or retried encode queues nothing.
#[cfg(all(any(feature = "std", feature = "alloc"), target_has_atomic = "ptr"))]
#[allow(dead_code, reason = "used by fulmar/respond.rs")]
pub(crate) struct RunReservation<'a> {
  queue: &'a mut TxQueue,
  start: usize,
  pushed_new: bool,
  committed: bool,
}

#[cfg(all(any(feature = "std", feature = "alloc"), target_has_atomic = "ptr"))]
#[allow(dead_code, reason = "used by fulmar/respond.rs")]
impl RunReservation<'_> {
  /// The reserved writable slice at the tail of the byte run.
  pub(crate) fn as_mut_slice(&mut self) -> &mut [u8] {
    match self.queue.segments.back_mut() {
      Some(Segment::Bytes { buf, .. }) => buf.get_mut(self.start..).unwrap_or(&mut []),
      _ => &mut [],
    }
  }

  /// Commits the first `written` bytes of the reservation into the transmit queue.
  pub(crate) fn commit(mut self, written: usize) {
    self.committed = true;
    if let Some(Segment::Bytes { buf, .. }) = self.queue.segments.back_mut() {
      let max_written = buf.len().saturating_sub(self.start);
      let written = written.min(max_written);
      let final_len = self.start.saturating_add(written);
      buf.truncate(final_len);
      self.queue.count_queued(written);
      if self.pushed_new && final_len == 0 {
        let _ = self.queue.segments.pop_back();
      }
    }
  }
}

#[cfg(all(any(feature = "std", feature = "alloc"), target_has_atomic = "ptr"))]
impl Drop for RunReservation<'_> {
  fn drop(&mut self) {
    if !self.committed {
      if let Some(Segment::Bytes { buf, .. }) = self.queue.segments.back_mut() {
        buf.truncate(self.start);
      }
      if self.pushed_new && self.start == 0 {
        let _ = self.queue.segments.pop_back();
      }
    }
  }
}

#[cfg(all(any(feature = "std", feature = "alloc"), target_has_atomic = "ptr"))]
#[allow(
  dead_code,
  reason = "used by fulmar/respond.rs; no connection drives the queue yet"
)]
impl TxQueue {
  /// Creates an empty transmit queue with the configured high-water mark in bytes.
  pub(crate) fn new(high_water: NonZeroU32) -> Self {
    Self {
      segments: VecDeque::new(),
      bytes: 0,
      high_water: usize::try_from(high_water.get()).unwrap_or(usize::MAX),
      queued: 0,
      written: 0,
    }
  }

  /// Counts `n` octets that joined the queue.
  fn count_queued(&mut self, n: usize) {
    self.bytes = self.bytes.saturating_add(n);
    self.queued = self.queued.saturating_add(octets(n));
  }

  /// Whether `add` bytes can be appended to the tail byte run without triggering an in-place shift
  /// on a partially drained run (in older `bytes 1.x` releases) or exceeding a representable
  /// allocation layout.
  fn can_coalesce_tail(&self, add: usize) -> bool {
    let Some(Segment::Bytes { buf, consumed }) = self.segments.back() else {
      return false;
    };
    let tail_spare = buf.capacity().saturating_sub(buf.len());
    if *consumed > 0 && tail_spare < add {
      return false;
    }
    consumed
      .checked_add(buf.len())
      .and_then(|used| used.checked_add(add))
      .is_some_and(layout_fits)
  }

  /// Appends `data` to the tail byte run, or pushes a new byte run when the queue is empty, ends
  /// with a splice point, ends with a partially drained run lacking contiguous tail space, or
  /// extending the tail run would exceed a representable layout. Empty slices are ignored.
  pub(crate) fn push_run(&mut self, data: &[u8]) {
    self.push_run_with_room(data, 0);
  }

  /// Appends `data` as [`push_run`](Self::push_run) does, and leaves capacity for `room` more bytes
  /// behind it, so that a short append which follows does not double a large run.
  pub(crate) fn push_run_with_room(&mut self, data: &[u8], room: usize) {
    if data.is_empty() {
      return;
    }
    for chunk in data.chunks(MAX_ALLOC_BYTES) {
      let capacity = chunk.len().saturating_add(room).min(MAX_ALLOC_BYTES);
      if self.can_coalesce_tail(capacity)
        && let Some(Segment::Bytes { buf, .. }) = self.segments.back_mut()
      {
        buf.reserve(capacity);
        buf.extend_from_slice(chunk);
      } else {
        let mut buf = BytesMut::with_capacity(capacity);
        buf.extend_from_slice(chunk);
        self.segments.push_back(Segment::Bytes { buf, consumed: 0 });
      }
      self.count_queued(chunk.len());
    }
  }

  /// Reserves `min_bytes` of writable tail space in the tail byte run (or a fresh byte run when
  /// the tail run is partially drained without contiguous tail space, or extending it would exceed
  /// a representable allocation layout).
  ///
  /// Returns `None` without mutating queue state if `min_bytes` cannot fit a safe heap allocation
  /// layout.
  pub(crate) fn reserve_run(&mut self, min_bytes: usize) -> Option<RunReservation<'_>> {
    if !layout_fits(min_bytes) {
      return None;
    }
    let pushed_new = !self.can_coalesce_tail(min_bytes);
    if pushed_new {
      self.segments.push_back(Segment::Bytes {
        buf: BytesMut::with_capacity(min_bytes),
        consumed: 0,
      });
    }
    let Some(Segment::Bytes { buf, .. }) = self.segments.back_mut() else {
      return None;
    };
    let start = buf.len();
    let Some(new_len) = start.checked_add(min_bytes) else {
      if pushed_new {
        let _ = self.segments.pop_back();
      }
      return None;
    };
    buf.resize(new_len, 0);
    Some(RunReservation {
      queue: self,
      start,
      pushed_new,
      committed: false,
    })
  }

  /// Appends a splice point. Zero-length splices are ignored; spliced payload does not add to
  /// [`bytes`](Self::bytes).
  ///
  /// A splice whose `offset + n` overflows `u64` is refused and queues nothing.
  pub(crate) fn push_splice(&mut self, splice: Splice) -> Result<(), SpliceEndOverflow> {
    if splice.offset.checked_add(splice.n).is_none() {
      return Err(SpliceEndOverflow);
    }
    if splice.n > 0 {
      self.segments.push_back(Segment::Splice(splice));
    }
    Ok(())
  }

  /// Returns what remains of the head segment.
  pub(crate) fn head(&self) -> Transmit<'_> {
    match self.segments.front() {
      Some(Segment::Bytes { buf, .. }) => Transmit::Bytes(buf.as_ref()),
      Some(Segment::Splice(splice)) => Transmit::Splice(*splice),
      None => Transmit::Empty,
    }
  }

  /// Advances the head segment by the reported progress, popping it once drained.
  ///
  /// For a partial splice report of `n` octets, advances the splice's `offset` by `n` and shrinks
  /// its `n` by as much.
  pub(crate) fn advance(&mut self, progress: Advance) -> Result<(), AdvanceError> {
    match (self.segments.front_mut(), progress) {
      (None, _) => Err(AdvanceError::Empty),
      (Some(Segment::Bytes { buf, consumed }), Advance::Bytes(n)) => {
        if n > buf.len() {
          return Err(AdvanceError::OverAdvance);
        }
        buf.advance(n);
        *consumed = consumed.saturating_add(n);
        self.bytes = self.bytes.saturating_sub(n);
        self.written = self.written.saturating_add(octets(n));
        if buf.is_empty() {
          let _ = self.segments.pop_front();
        }
        Ok(())
      }
      (Some(Segment::Splice(splice)), Advance::Splice(n)) => {
        let Some(remaining) = splice.n.checked_sub(n) else {
          return Err(AdvanceError::OverAdvance);
        };
        let Some(next_offset) = splice.offset.checked_add(n) else {
          return Err(AdvanceError::OffsetOverflow);
        };
        splice.offset = next_offset;
        splice.n = remaining;
        if splice.n == 0 {
          let _ = self.segments.pop_front();
        }
        Ok(())
      }
      (Some(Segment::Bytes { .. }), Advance::Splice(_))
      | (Some(Segment::Splice(_)), Advance::Bytes(_)) => Err(AdvanceError::WrongSegment),
    }
  }

  /// Drops everything queued. What was dropped never counts as written.
  pub(crate) fn clear(&mut self) {
    self.segments.clear();
    self.bytes = 0;
  }

  /// Octets ever queued, spliced ones aside. What a caller has queued so far is all written once
  /// [`written`](Self::written) reaches the value this has now.
  #[inline]
  pub(crate) const fn queued(&self) -> u64 {
    self.queued
  }

  /// Octets ever reported written, spliced ones aside.
  #[inline]
  pub(crate) const fn written(&self) -> u64 {
    self.written
  }

  /// Total queued in-memory bytes (excluding spliced payload).
  #[inline]
  pub(crate) const fn bytes(&self) -> usize {
    self.bytes
  }

  /// Whether production may admit one more item: stops strictly above `transmit_high_water`,
  /// admitting one item at or below high-water.
  #[inline]
  pub(crate) const fn under_high_water(&self) -> bool {
    self.bytes <= self.high_water
  }

  /// Whether no byte runs or splice points are queued.
  #[inline]
  pub(crate) fn is_empty(&self) -> bool {
    self.segments.is_empty()
  }
}

#[cfg(all(test, feature = "std"))]
mod tests;
