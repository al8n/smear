//! Single construction seam for every fulmar protocol machine the server embeds.
//!
//! When fulmar's constructors accept a scanning tier, this struct gains that one field and no
//! other module changes.

use ::fulmar::proto::h1;

use crate::{fulmar::respond::H1, options::Options};

/// Every fulmar protocol machine the server uses is built here.
#[allow(dead_code, reason = "no connection owns this yet")]
pub(crate) struct Protos {
  h1: h1::Limits,
}

#[allow(dead_code, reason = "nothing constructs this yet")]
impl Protos {
  /// Captures protocol limits from `options`.
  pub(crate) fn new(options: &Options) -> Self {
    let h1 = H1::default_limits()
      .with_max_body_bytes(options.max_body_bytes())
      .with_max_chunk_framing_bytes(options.max_chunk_framing_bytes());
    Self { h1 }
  }

  /// Builds an HTTP/1.1 server connection configured with the captured limits.
  pub(crate) fn h1(&self) -> H1 {
    H1::with_limits(self.h1)
  }
}

#[cfg(all(test, feature = "std"))]
mod tests;
