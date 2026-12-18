//! Connection-level buffers, transmit queue, timers and clock (§5.5, §5.6, §6.3).

#[cfg(all(any(feature = "std", feature = "alloc"), target_has_atomic = "ptr"))]
pub(crate) mod input;
pub(crate) mod timers;
pub(crate) mod transmit;

pub use transmit::{Splice, Transmit};

/// The transport's close level, polled by the driver after every call (§6.3).
#[derive(Clone, Copy, PartialEq, Eq, Hash, Debug)]
pub enum TransportState {
  /// The transport is open for reading and writing.
  Open,
  /// A graceful shutdown or revocation drain is underway.
  Draining,
  /// Write out the transmit queue, half-close the write side, keep reading and discarding
  /// until peer EOF or `linger_timeout` turns the transport [`Closed`](Self::Closed).
  Lingering,
  /// Write out the transmit queue, then close the transport cleanly.
  CloseAfterFlush,
  /// The connection is finished; close the transport without writing further bytes.
  Closed,
  /// A close-delimited body ended mid-stream; drop the transport abortively (TCP reset, and under
  /// TLS without `close_notify`) so the client does not read a truncated body as complete.
  Abort,
}
