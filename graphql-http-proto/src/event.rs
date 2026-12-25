//! Observability notices emitted by the machine.

use crate::ExchangeId;

/// Which configured resource or protocol limit tripped [`Event::LimitHit`].
///
/// Variants are added as each subsystem enforces its limits.
#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
#[non_exhaustive]
pub enum LimitKind {
  /// The content of a request is larger than its route takes.
  RequestBody,
  /// The framing of a chunked request spends more octets than `max_chunk_framing_bytes`.
  ChunkFraming,
  /// The result of an operation is longer than `response_bytes_max`.
  ResponseBytes,
  /// A WebSocket has as many operations at once as its principal's class allows.
  Operations,
  /// The client sent its content slower than `min_request_rate` over one `rate_window`.
  RequestRate,
  /// The client read slower than `min_response_rate` over one `rate_window`.
  ResponseRate,
  /// A multipart form has more than one part for a file of its `map`. The first is read, and the
  /// others are dropped.
  DuplicatePart,
  /// A file is larger than `bytes_per_upload`.
  UploadBytes,
}

/// Which kind of stale identifier or contract violation raised [`Event::Stale`].
///
/// Variants are added as each subsystem handles its identifiers.
#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
#[non_exhaustive]
pub enum StaleKind {
  /// A driver call violated the machine's state contract (panics under `assert-contracts`). One that
  /// reported octets of the transport has cut the connection too.
  Contract,
  /// An answer names a question that is not open: it was answered, or its exchange has ended.
  Ticket,
  /// An answer names an operation that no longer runs.
  Operation,
  /// An answer names a download that is over.
  Download,
  /// A reader's report names an upload whose request is over.
  Upload,
  /// A driver's report names a spool that was discarded.
  Spool,
}

/// Why a reserved or prepared operation was dropped before reaching `Handler::begin`.
///
/// Variants are added as each subsystem drops unopened operations.
#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
#[non_exhaustive]
pub enum DropReason {
  /// The principal it would have run under was revoked.
  Revoked,
  /// The credential of the principal it would have run under expired.
  Expired,
  /// Its request was refused: the document was too long, had a syntax error, or was not valid
  /// against the schema of its principal's class.
  Refused,
  /// Its exchange or its connection ended first.
  Closed,
  /// Its client completed it over its WebSocket first.
  Completed,
  /// Its WebSocket was about to close, and started nothing new. It is reported for a `subscribe`
  /// that was not read, and its client is not answered.
  Draining,
}

/// One observability notice emitted by the machine and drained through `Connection::poll_event`.
///
/// Events are notices only; required driver side effects are emitted through `Action`.
///
/// Another may come, and each may come to say more. So a `match` on one has a last arm, and a
/// pattern of one ends in `..`.
#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
#[non_exhaustive]
pub enum Event {
  /// An HTTP exchange finished with HTTP status code `status`.
  ///
  /// For an event stream that is when it ends, by its last event or early. An exchange that is cut
  /// after its response has begun has none: a timer ran out, or the client broke the protocol in
  /// the content of its request.
  #[non_exhaustive]
  ExchangeDone {
    /// The completed HTTP exchange.
    exchange: ExchangeId,
    /// The HTTP status code written for the exchange.
    status: u16,
  },
  /// What the application opened for a download cannot be sent, and the client got a `500 Internal
  /// Server Error`.
  #[non_exhaustive]
  DownloadRefused {
    /// The exchange that asked for it.
    exchange: ExchangeId,
    /// What is wrong with it.
    why: &'static str,
  },
  /// A WebSocket phase closed with close code `code`.
  #[non_exhaustive]
  WsClosed {
    /// The WebSocket close code.
    code: u16,
  },
  /// A configured resource or protocol limit was hit.
  #[non_exhaustive]
  LimitHit {
    /// Which limit tripped.
    limit: LimitKind,
  },
  /// A stale identifier or driver-contract violation was observed and ignored.
  #[non_exhaustive]
  Stale {
    /// Which kind of stale identifier or contract violation occurred.
    what: StaleKind,
  },
  /// The monotonic clock moved backwards relative to an earlier `Now::mono` and was clamped.
  ClockWentBackwards,
  /// The wall clock `Now::unix` fell outside the representable range for HTTP dates.
  ClockUnreasonable,
  /// A reserved or prepared operation was dropped before reaching `Handler::begin`.
  #[non_exhaustive]
  OpDropped {
    /// Why the unopened operation was dropped.
    reason: DropReason,
  },
  /// A principal was revoked through `handle_revoke`.
  ///
  /// The `reason` is for local observability only and is never written on the wire.
  #[non_exhaustive]
  Revoked {
    /// The static reason string passed to `handle_revoke`.
    reason: &'static str,
  },
}

#[cfg(all(test, feature = "std"))]
mod tests;
