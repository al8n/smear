//! Bounded connection input buffer with lazy compaction (§5.5, gate 26).

use core::num::NonZeroU32;

use bytes_1::{Buf, BytesMut};

/// Initial allocation ceiling for a newly used input buffer (64 KiB, matching the default
/// `input_buffer_max`, while avoiding an eager multi-megabyte allocation if a caller configures a
/// much larger ceiling).
#[allow(
  dead_code,
  reason = "used by InputBuffer, owned by Connection in PR 8b"
)]
const INITIAL_ALLOC_CAP: usize = 65_536;

/// An error from an out-of-bounds read commit or consumption on [`InputBuffer`].
#[derive(Clone, Copy, PartialEq, Eq, Debug)]
#[allow(dead_code, reason = "checked by Connection in PR 8b")]
pub(crate) enum InputError {
  /// The driver reported more bytes read than `read_buffer()` offered.
  ReadOverflow,
  /// The machine tried to consume more bytes than are currently buffered.
  ConsumeOverflow,
}

/// Bounded input buffer (`<= input_buffer_max`) whose consumptions advance lazily via
/// [`Buf::advance`] without moving the unread backlog on every call (gate 26, §5.5).
#[allow(dead_code, reason = "owned by Connection in PR 8b")]
pub(crate) struct InputBuffer {
  /// `buf[..filled]` holds unread bytes; any bytes in `buf[filled..]` are temporary initialized
  /// spare space offered by [`read_buffer`](Self::read_buffer) and truncated back to `filled`
  /// before the next read or consumption.
  buf: BytesMut,
  filled: usize,
  max: usize,
}

#[allow(dead_code, reason = "driven by Connection in PR 8b")]
impl InputBuffer {
  /// Creates an empty input buffer bounded at `max` bytes.
  pub(crate) fn new(max: NonZeroU32) -> Self {
    Self {
      buf: BytesMut::new(),
      filled: 0,
      max: usize::try_from(max.get()).unwrap_or(usize::MAX),
    }
  }

  /// Returns a writable slice for the driver to read into, or `None` when the buffer is full.
  ///
  /// Reclaims consumed front space lazily only when tail spare capacity runs out, keeping
  /// capacity bounded at or below `input_buffer_max` (gate 26, §5.5).
  pub(crate) fn read_buffer(&mut self) -> Option<&mut [u8]> {
    self.buf.truncate(self.filled);
    let free = self.max.saturating_sub(self.filled);
    if free == 0 {
      return None;
    }

    let mut tail_spare = self.buf.capacity().saturating_sub(self.filled);
    if tail_spare == 0 {
      self.reclaim_or_grow(free);
      tail_spare = self.buf.capacity().saturating_sub(self.filled);
    }

    let offer = free.min(tail_spare);
    if offer == 0 {
      return None;
    }
    let new_len = self.filled.checked_add(offer)?;
    // `new_len <= self.buf.capacity()`, so `resize` initializes only the offered spare tail and
    // never triggers an unbounded reallocation.
    self.buf.resize(new_len, 0);
    self.buf.get_mut(self.filled..new_len)
  }

  /// Commits `n` newly read bytes from the slice most recently returned by
  /// [`read_buffer`](Self::read_buffer).
  pub(crate) fn commit_read(&mut self, n: usize) -> Result<(), InputError> {
    let offered = self.buf.len().saturating_sub(self.filled);
    if n > offered {
      return Err(InputError::ReadOverflow);
    }
    let Some(new_filled) = self.filled.checked_add(n) else {
      return Err(InputError::ReadOverflow);
    };
    self.filled = new_filled;
    self.buf.truncate(self.filled);
    Ok(())
  }

  /// Unread bytes currently held in the buffer.
  #[inline]
  pub(crate) fn buffered(&self) -> &[u8] {
    self.buf.get(..self.filled).unwrap_or(&[])
  }

  /// Drops `n` consumed bytes from the front lazily with [`Buf::advance`] (gate 26).
  pub(crate) fn consume(&mut self, n: usize) -> Result<(), InputError> {
    self.buf.truncate(self.filled);
    let Some(new_filled) = self.filled.checked_sub(n) else {
      return Err(InputError::ConsumeOverflow);
    };
    self.buf.advance(n);
    self.filled = new_filled;
    Ok(())
  }

  /// Number of unread bytes currently buffered.
  #[inline]
  pub(crate) const fn len(&self) -> usize {
    self.filled
  }

  /// Whether no unread bytes are buffered.
  #[inline]
  pub(crate) const fn is_empty(&self) -> bool {
    self.filled == 0
  }

  /// Maximum unread bytes permitted (`input_buffer_max`).
  #[inline]
  pub(crate) const fn max(&self) -> usize {
    self.max
  }

  /// Drops all unread bytes while keeping the allocation for reuse.
  pub(crate) fn clear(&mut self) {
    self.buf.clear();
    self.filled = 0;
  }

  fn reclaim_or_grow(&mut self, free: usize) {
    let target_cap = if self.max <= INITIAL_ALLOC_CAP {
      self.max
    } else if self.buf.capacity() == 0 {
      INITIAL_ALLOC_CAP
    } else {
      self
        .buf
        .capacity()
        .saturating_mul(2)
        .max(self.filled.saturating_add(1))
        .min(self.max)
    };

    if self.buf.capacity() == 0 {
      self.buf = BytesMut::with_capacity(target_cap);
      return;
    }

    // First ask `BytesMut` to reclaim consumed prefix space in place without allocating.
    // `try_reclaim` succeeds whenever `offset >= filled` and the underlying allocation holds
    // `filled + want` bytes.
    let want = target_cap.saturating_sub(self.filled).min(free);
    if want > 0 && self.buf.try_reclaim(want) {
      return;
    }

    // When `0 < offset < filled`, `BytesMut::reserve` would double the underlying allocation past
    // `input_buffer_max` instead of shifting in place. Compact into a buffer sized at `target_cap`
    // (`<= max`) so capacity never exceeds `input_buffer_max`.
    let mut next = BytesMut::with_capacity(target_cap);
    next.extend_from_slice(self.buffered());
    self.buf = next;
  }

  #[cfg(test)]
  pub(crate) fn capacity(&self) -> usize {
    self.buf.capacity()
  }
}

#[cfg(all(test, feature = "std"))]
mod tests;
