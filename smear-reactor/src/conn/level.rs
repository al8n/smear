//! What the level of a transport asks of its wire.

use graphql_http_proto::TransportState;

/// Where the write side of a wire is.
#[derive(Clone, Copy, PartialEq, Eq, Debug)]
pub(super) struct Side {
  /// Everything the machine queued was written and flushed.
  pub(super) is_drained: bool,
  /// This side's half was closed.
  pub(super) is_closed: bool,
}

/// What the loop does with its wire.
#[derive(Clone, Copy, PartialEq, Eq, Debug)]
pub(super) enum Step {
  /// Nothing: it goes on.
  Go,
  /// Close this side's half, and read on.
  HalfClose,
  /// Close it, for a while at most, and drop the wire.
  Close,
  /// Try once to close it, and drop the wire.
  CloseNow,
  /// Drop the wire.
  Drop,
  /// Drop the wire so that its client sees a reset.
  Reset,
}

/// What `level` asks of a wire whose write side is at `side`.
pub(super) const fn step(level: TransportState, side: Side) -> Step {
  match (level, side.is_drained, side.is_closed) {
    (TransportState::Open | TransportState::Draining, _, _) => Step::Go,
    (TransportState::Lingering, true, false) => Step::HalfClose,
    (TransportState::Lingering, _, _) => Step::Go,
    (TransportState::CloseAfterFlush, false, _) => Step::Go,
    (TransportState::CloseAfterFlush, true, false) => Step::Close,
    (TransportState::CloseAfterFlush, true, true) => Step::Drop,
    (TransportState::Closed, _, _) => Step::CloseNow,
    (TransportState::Abort, _, _) => Step::Reset,
  }
}

#[cfg(test)]
mod tests;
