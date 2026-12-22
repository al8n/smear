//! How much of the disk is taken, and by whom.

use std::{
  boxed::Box,
  collections::HashMap,
  sync::{Mutex, MutexGuard, PoisonError},
};

/// The octets of every spooled file of a server: in total, and for each principal's share. They are
/// taken before they are written, so the disk never has more than was granted.
///
/// A share's key is the application's, and may be a secret. It is said nowhere.
pub(crate) struct Ledger {
  total_max: u64,
  share_max: u64,
  taken: Mutex<Taken>,
}

#[derive(Default)]
struct Taken {
  total: u64,
  /// One that has nothing is not in it.
  shares: HashMap<Box<[u8]>, u64>,
}

impl Ledger {
  pub(super) fn new(total_max: u64, share_max: u64) -> Self {
    Self {
      total_max,
      share_max,
      taken: Mutex::default(),
    }
  }

  /// Takes `octets` for the share `key`, all or none. Answers whether there was room.
  #[must_use]
  pub(super) fn take(&self, key: &[u8], octets: u64) -> bool {
    let mut taken = self.lock();
    let of_share = taken.shares.get(key).copied().unwrap_or(0);
    let total = taken.total.checked_add(octets);
    let share = of_share.checked_add(octets);
    let (Some(total), Some(share)) = (
      total.filter(|total| *total <= self.total_max),
      share.filter(|share| *share <= self.share_max),
    ) else {
      return false;
    };
    taken.total = total;
    if let Some(of_share) = taken.shares.get_mut(key) {
      *of_share = share;
    } else {
      taken.shares.insert(Box::from(key), share);
    }
    true
  }

  /// Gives back `octets` that were taken for the share `key`.
  pub(super) fn give(&self, key: &[u8], octets: u64) {
    let mut taken = self.lock();
    taken.total = taken.total.saturating_sub(octets);
    let Some(of_share) = taken.shares.get_mut(key) else {
      return;
    };
    *of_share = of_share.saturating_sub(octets);
    if *of_share == 0 {
      taken.shares.remove(key);
    }
  }

  /// Nothing under the lock can panic half-way.
  fn lock(&self) -> MutexGuard<'_, Taken> {
    self.taken.lock().unwrap_or_else(PoisonError::into_inner)
  }

  /// The octets in total, and how many shares have any.
  #[cfg(test)]
  pub(crate) fn taken(&self) -> (u64, usize) {
    let taken = self.lock();
    (taken.total, taken.shares.len())
  }
}

#[cfg(test)]
mod tests;
