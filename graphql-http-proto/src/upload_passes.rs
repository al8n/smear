//! Who may read an upload.

use std::collections::BTreeSet;

use crate::{UploadError, UploadId};

/// Which uploads of one operation have been taken by a reader.
///
/// An upload's octets come once, so its first reader is its only one. The driver keeps one of these
/// for each operation that has uploads, for as long as the operation runs, and asks it whenever a
/// resolver wants to read one.
#[derive(Debug, Default)]
pub struct UploadPasses {
  taken: BTreeSet<UploadId>,
}

impl UploadPasses {
  /// The passes of an operation, none of them taken.
  pub const fn new() -> Self {
    Self {
      taken: BTreeSet::new(),
    }
  }

  /// Takes the one read pass of `upload`.
  ///
  /// # Errors
  ///
  /// [`UploadError::Taken`] when a reader has taken it before.
  pub fn attach(&mut self, upload: UploadId) -> Result<(), UploadError> {
    if self.taken.insert(upload) {
      Ok(())
    } else {
      Err(UploadError::Taken)
    }
  }

  /// Whether a reader has taken `upload`.
  pub fn holds(&self, upload: UploadId) -> bool {
    self.taken.contains(&upload)
  }
}

#[cfg(all(test, feature = "std"))]
mod tests;
