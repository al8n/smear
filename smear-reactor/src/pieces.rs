//! Octets that wait to be used.

use std::collections::VecDeque;

use bytes_1::{Bytes, BytesMut};

/// A piece shorter than this is copied behind the one before it.
const SMALL: usize = 4_096;

/// Octets that wait to be used, in order.
///
/// The machine bounds how many octets wait, and not how many pieces: a client that sends one octet
/// at a time would make an allocation of each. So a small piece joins the ones around it, and the
/// number of buffers is bounded by the octets.
#[derive(Default)]
pub(crate) struct Pieces {
  whole: VecDeque<Bytes>,
  /// Small pieces, behind all of `whole`.
  joined: BytesMut,
  octets: u64,
}

impl Pieces {
  pub(crate) fn push(&mut self, data: Bytes) {
    let is_alone = self.octets == 0;
    self.octets = self.octets.saturating_add(octets(data.len()));
    // One that nothing waits in front of may be used before the next comes, and is not copied.
    if is_alone || data.len() >= SMALL {
      self.seal();
      self.whole.push_back(data);
      return;
    }
    if self.joined.is_empty() {
      self.joined.reserve(SMALL.saturating_mul(2));
    }
    self.joined.extend_from_slice(&data);
    // It never grows: it had room for this much and one small piece more.
    if self.joined.len() >= SMALL {
      self.seal();
    }
  }

  /// The next octets, as many as stand together.
  pub(crate) fn pop(&mut self) -> Option<Bytes> {
    if self.whole.is_empty() {
      self.seal();
    }
    let piece = self.whole.pop_front()?;
    self.octets = self.octets.saturating_sub(octets(piece.len()));
    Some(piece)
  }

  /// How many octets wait.
  pub(crate) const fn len(&self) -> u64 {
    self.octets
  }

  /// Puts what was joined behind the rest.
  fn seal(&mut self) {
    if !self.joined.is_empty() {
      self.whole.push_back(self.joined.split().freeze());
    }
  }

  /// How many buffers they are in.
  #[cfg(test)]
  pub(crate) fn buffers(&self) -> usize {
    self.whole.len() + usize::from(!self.joined.is_empty())
  }
}

/// A length as a count of octets.
pub(crate) fn octets(len: usize) -> u64 {
  u64::try_from(len).unwrap_or(u64::MAX)
}

#[cfg(test)]
mod tests;
