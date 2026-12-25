//! Whether a connection carries another request after an answer.

use crate::http::exchange::Content;

/// What is known of a connection and its exchange when the answer is written.
#[derive(Clone, Copy, PartialEq, Eq, Debug)]
pub(crate) struct Standing {
  /// Neither side has begun to close.
  pub(crate) open: bool,
  /// The request is HTTP/1.1, and its answer does not ask to close.
  pub(crate) persists: bool,
  /// The client's side has ended, and nothing it sent is left to read.
  pub(crate) ended: bool,
  pub(crate) content: Content,
  /// The request was read to its end.
  pub(crate) received: bool,
  /// The request asked for a 100 (Continue) and was not sent one.
  pub(crate) awaits_continue: bool,
  /// Octets of the content that were read.
  pub(crate) delivered: u64,
  /// The most octets of content h1-proto reads for this request.
  pub(crate) limit: u64,
  /// The most octets of content that are read only to be dropped.
  pub(crate) discard_max: u64,
}

/// Whether the connection carries another request after the answer. If it does, what is left of
/// this one's content is read and dropped. If not, the answer states `close`.
pub(crate) fn keeps(standing: &Standing) -> bool {
  if !standing.open || !standing.persists || standing.ended {
    return false;
  }
  match standing.content {
    Content::None => true,
    _ if standing.received => true,
    // The client may send the content after this answer or not, and it does not say which
    // (RFC 9110 §10.1.1). So the next octets are either content or a request.
    _ if standing.awaits_continue => false,
    // Nothing bounds what is left.
    Content::Chunked => false,
    Content::Counted(declared) => {
      declared.get() <= standing.limit
        && declared.get().saturating_sub(standing.delivered) <= standing.discard_max
    }
  }
}

#[cfg(all(test, feature = "std"))]
mod tests;
