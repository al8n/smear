//! The nodes that this dialect's productions open, and how often each was opened: see
//! [`crate::lossless::coverage`].

pub(crate) use crate::lossless::coverage::{node, node_at, node_at_if};

#[cfg(feature = "lossless-coverage")]
pub use bound::{hits, hits_of, reset};

/// The counts of this dialect's kinds.
#[cfg(feature = "lossless-coverage")]
mod bound {
  use crate::{graphqlx::kinds::SyntaxKind as K, lossless::coverage};

  /// Clears this dialect's lane on the calling thread. Call it at the start of a measurement.
  pub fn reset() {
    coverage::reset::<K>();
  }

  /// This dialect's lane on the calling thread, indexed by raw kind.
  pub fn hits() -> std::vec::Vec<u32> {
    coverage::hits::<K>()
  }

  /// How often a node of `kind` was opened in this dialect's lane since the last [`reset`].
  pub fn hits_of(kind: K) -> u32 {
    coverage::hits_of::<K>(kind)
  }
}
