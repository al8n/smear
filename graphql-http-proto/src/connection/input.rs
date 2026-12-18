//! Bounded connection input buffer with lazy, amortized compaction (§5.5, gate 26).

use core::{alloc::Layout, num::NonZeroU32};

use bytes_1::{Buf, BytesMut};

/// Initial allocation ceiling for a newly used input buffer (64 KiB, matching the default
/// `input_buffer_max`, while avoiding an eager multi-megabyte allocation if a caller configures a
/// much larger ceiling).
#[allow(
  dead_code,
  reason = "used by InputBuffer, owned by Connection in PR 8b"
)]
const INITIAL_ALLOC_CAP: usize = 65_536;

/// Upper bound on any single heap buffer allocation so neither `with_capacity` nor `Vec`'s 2x
/// amortized growth can ever exceed `isize::MAX` and panic with capacity overflow.
#[allow(
  dead_code,
  reason = "used by InputBuffer, owned by Connection in PR 8b"
)]
const MAX_ALLOC_BYTES: usize = (isize::MAX as usize) >> 1;

#[allow(
  dead_code,
  reason = "used by InputBuffer, owned by Connection in PR 8b"
)]
fn layout_fits(len: usize) -> bool {
  len <= MAX_ALLOC_BYTES && Layout::array::<u8>(len).is_ok()
}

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
///
/// Initialized spare tail space in `buf[filled..]` is retained across short reads, repeated
/// `read_buffer` polls, and consumptions so spare capacity is never repeatedly zeroed. When tail
/// space runs out at full capacity, reclamation is amortized: `read_buffer` reclaims in place via
/// `BytesMut::reserve` (available in all `bytes 1.x` releases) once at least half the buffer has
/// been consumed (`consumed >= filled`), and otherwise defers refilling until more backlog is
/// consumed or [`compact`](Self::compact) is called explicitly.
#[allow(dead_code, reason = "owned by Connection in PR 8b")]
pub(crate) struct InputBuffer {
  /// Backing storage: `buf[..filled]` holds unread valid bytes; `buf[filled..]` holds already
  /// initialized spare tail bytes.
  buf: BytesMut,
  /// Unread valid bytes at the front of `buf` (`filled <= buf.len()`).
  filled: usize,
  /// Bytes exposed by the most recent [`read_buffer`](Self::read_buffer) call and not yet
  /// committed or invalidated.
  offered: usize,
  /// Prefix bytes dropped via [`Buf::advance`] since the last allocation or reclamation.
  /// Invariant: `consumed + buf.len() == alloc_cap <= max <= MAX_ALLOC_BYTES`.
  consumed: usize,
  /// Capacity of the current backing allocation (`0` before the first read, `<= max`).
  alloc_cap: usize,
  /// Effective maximum unread bytes (`min(input_buffer_max, MAX_ALLOC_BYTES)`).
  max: usize,
}

#[allow(dead_code, reason = "driven by Connection in PR 8b")]
impl InputBuffer {
  /// Creates an empty input buffer bounded at `max` bytes (capped to a representable layout).
  pub(crate) fn new(max: NonZeroU32) -> Self {
    let max = usize::try_from(max.get())
      .unwrap_or(MAX_ALLOC_BYTES)
      .min(MAX_ALLOC_BYTES);
    Self {
      buf: BytesMut::new(),
      filled: 0,
      offered: 0,
      consumed: 0,
      alloc_cap: 0,
      max,
    }
  }

  /// Returns a writable slice for the driver to read into, or `None` when the buffer is full or
  /// defers refilling until enough consumed prefix is reclaimable in amortized O(1) time.
  ///
  /// Retains already-initialized spare space across short reads and repeated polls without
  /// re-zeroing it, and keeps capacity bounded at or below `input_buffer_max` (gate 26, §5.5).
  pub(crate) fn read_buffer(&mut self) -> Option<&mut [u8]> {
    let free = self.max.saturating_sub(self.filled);
    if free == 0 {
      self.offered = 0;
      return None;
    }

    let mut tail_spare = self.buf.len().saturating_sub(self.filled);
    if tail_spare == 0 {
      if !self.reclaim_or_grow() {
        self.offered = 0;
        return None;
      }
      tail_spare = self.buf.len().saturating_sub(self.filled);
    }

    let offer = free.min(tail_spare);
    if offer == 0 {
      self.offered = 0;
      return None;
    }
    let end = self.filled.checked_add(offer)?;
    self.offered = offer;
    self.buf.get_mut(self.filled..end)
  }

  /// Commits `n` newly read bytes from the slice most recently returned by
  /// [`read_buffer`](Self::read_buffer), retaining the remaining initialized spare tail.
  pub(crate) fn commit_read(&mut self, n: usize) -> Result<(), InputError> {
    if n > self.offered {
      return Err(InputError::ReadOverflow);
    }
    let Some(new_filled) = self.filled.checked_add(n) else {
      return Err(InputError::ReadOverflow);
    };
    self.filled = new_filled;
    self.offered = 0;
    Ok(())
  }

  /// Unread bytes currently held in the buffer.
  #[inline]
  pub(crate) fn buffered(&self) -> &[u8] {
    self.buf.get(..self.filled).unwrap_or(&[])
  }

  /// Drops `n` consumed bytes from the front lazily with [`Buf::advance`] (gate 26), retaining
  /// initialized spare tail space.
  pub(crate) fn consume(&mut self, n: usize) -> Result<(), InputError> {
    let Some(new_filled) = self.filled.checked_sub(n) else {
      return Err(InputError::ConsumeOverflow);
    };
    self.buf.advance(n);
    self.filled = new_filled;
    self.consumed = self.consumed.saturating_add(n);
    self.offered = 0;
    Ok(())
  }

  /// Explicitly compacts consumed prefix space when a caller cannot make progress on the current
  /// buffered bytes and `read_buffer` deferred reclamation while `0 < consumed < filled`.
  ///
  /// Preserves the configured `input_buffer_max` capacity ceiling and never panics on layout
  /// overflow.
  pub(crate) fn compact(&mut self) {
    self.offered = 0;
    if self.consumed == 0 || self.alloc_cap == 0 {
      return;
    }
    if self.consumed >= self.filled {
      let _ = self.reclaim_in_place();
      return;
    }
    if !layout_fits(self.alloc_cap) {
      return;
    }
    let mut next = BytesMut::with_capacity(self.alloc_cap);
    next.extend_from_slice(self.buffered());
    next.resize(self.alloc_cap, 0);
    self.buf = next;
    self.consumed = 0;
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

  /// Maximum unread bytes permitted (`input_buffer_max`, capped to a representable layout).
  #[inline]
  pub(crate) const fn max(&self) -> usize {
    self.max
  }

  /// Drops all unread bytes while keeping the allocation and initialized spare tail for reuse.
  pub(crate) fn clear(&mut self) {
    self.offered = 0;
    self.buf.advance(self.filled);
    self.consumed = self.consumed.saturating_add(self.filled);
    self.filled = 0;
  }

  /// Attempts amortized reclamation or bounded growth when tail spare space has reached zero.
  /// Returns `true` when writable tail space was made available.
  fn reclaim_or_grow(&mut self) -> bool {
    // First read: allocate up to `min(max, INITIAL_ALLOC_CAP)` and zero it once.
    if self.alloc_cap == 0 {
      let cap = self.max.min(INITIAL_ALLOC_CAP);
      if cap == 0 || !layout_fits(cap) {
        return false;
      }
      let mut buf = BytesMut::with_capacity(cap);
      buf.resize(cap, 0);
      self.buf = buf;
      self.alloc_cap = cap;
      self.consumed = 0;
      return true;
    }

    // Amortized in-place reclaim: when at least half of the current allocation has been consumed
    // (`consumed >= filled`, including `filled == 0`), `BytesMut::reserve(consumed)` shifts the
    // unread prefix back to offset 0 in place without allocating on every `bytes 1.x` release.
    if self.consumed > 0 && self.consumed >= self.filled {
      return self.reclaim_in_place();
    }

    // Custom `max > INITIAL_ALLOC_CAP`: grow geometrically up to `max` (capped at
    // `MAX_ALLOC_BYTES` so layout arithmetic never overflows).
    if self.alloc_cap < self.max {
      let next_cap = self
        .alloc_cap
        .saturating_mul(2)
        .max(self.filled.saturating_add(1))
        .min(self.max);
      if next_cap <= self.alloc_cap || !layout_fits(next_cap) {
        return false;
      }
      let mut next = BytesMut::with_capacity(next_cap);
      next.extend_from_slice(self.buffered());
      next.resize(next_cap, 0);
      self.buf = next;
      self.alloc_cap = next_cap;
      self.consumed = 0;
      return true;
    }

    // At full `max` capacity with `0 < consumed < filled`: defer refilling so small consumptions
    // cannot trigger O(n) backlog copies on every byte.
    false
  }

  fn reclaim_in_place(&mut self) -> bool {
    let reclaim = self.consumed;
    if reclaim == 0 || reclaim < self.filled || !layout_fits(self.alloc_cap) {
      return false;
    }
    let rem = self.buf.capacity().saturating_sub(self.filled);
    let Some(additional) = rem.checked_add(reclaim) else {
      return false;
    };
    if !self.filled.checked_add(additional).is_some_and(layout_fits) {
      return false;
    }
    self.buf.truncate(self.filled);
    // `additional > rem` forces `BytesMut::reserve` into its in-place reclaim path, where
    // `rem + off >= additional` and `off >= self.filled` shift the unread prefix back to offset 0
    // without allocating on every `bytes 1.x` release.
    self.buf.reserve(additional);
    self.buf.resize(self.alloc_cap, 0);
    self.consumed = 0;
    true
  }

  #[cfg(test)]
  pub(crate) fn capacity(&self) -> usize {
    self.buf.capacity()
  }
}

#[cfg(all(test, feature = "std"))]
mod tests;
