//! Identities the machine hands to the driver and takes back, each stale once its exchange is done.

/// The id of one HTTP exchange, minted by `h1-proto` from a per-connection counter.
pub use ::fulmar::proto::h1::ExchangeId;

/// One mapped part of a multipart request: the exchange it arrived in and its index in the request's
/// `map`. The driver names the part's spool after it.
#[derive(Clone, Copy, PartialEq, Eq, PartialOrd, Ord, Hash, Debug)]
pub struct PartId {
  exchange: ExchangeId,
  file: u16,
}

impl PartId {
  /// The machine mints these as it reads a request's `map`; the application only receives them.
  #[allow(
    dead_code,
    reason = "minted by the multipart pump, which a later task adds"
  )]
  #[inline]
  pub(crate) const fn new(exchange: ExchangeId, file: u16) -> Self {
    Self { exchange, file }
  }

  /// The exchange this part arrived in.
  #[inline]
  pub const fn exchange(self) -> ExchangeId {
    self.exchange
  }

  /// The part's index in the request's `map`.
  #[inline]
  pub const fn file(self) -> u16 {
    self.file
  }
}

/// One upload value: a mapped part and the index of the path under it that the part fills. It
/// grants one read pass, which the first reader to attach takes.
#[derive(Clone, Copy, PartialEq, Eq, PartialOrd, Ord, Hash, Debug)]
pub struct UploadId {
  part: PartId,
  path: u16,
}

impl UploadId {
  /// The machine mints these as it reads a request's `map`; the application only receives them.
  #[allow(
    dead_code,
    reason = "minted by the multipart pump, which a later task adds"
  )]
  #[inline]
  pub(crate) const fn new(part: PartId, path: u16) -> Self {
    Self { part, path }
  }

  /// The part this upload reads.
  #[inline]
  pub const fn part(self) -> PartId {
    self.part
  }

  /// The index of this path under the part's file in `map`.
  #[inline]
  pub const fn path(self) -> u16 {
    self.path
  }
}

#[cfg(all(test, feature = "std"))]
mod tests;
