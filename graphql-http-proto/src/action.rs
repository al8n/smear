//! Side-effect actions the machine hands to the driver, together with their payload types.

use core::fmt;
#[cfg(all(any(feature = "std", feature = "alloc"), target_has_atomic = "ptr"))]
use core::num::NonZeroU32;
#[cfg(all(any(feature = "std", feature = "alloc"), target_has_atomic = "ptr"))]
use std::{boxed::Box, sync::Arc, vec::Vec};

#[cfg(all(any(feature = "std", feature = "alloc"), target_has_atomic = "ptr"))]
use bytes_1::Bytes;
#[cfg(all(any(feature = "std", feature = "alloc"), target_has_atomic = "ptr"))]
use graphql_proto::{
  json::{Tape, Value},
  session::{OpId, ResolveToken},
};

#[cfg(all(any(feature = "std", feature = "alloc"), target_has_atomic = "ptr"))]
use crate::{App, ExchangeId, PartId, RequestHead, Ticket, UploadId};

/// Why a GraphQL operation ended, carried by `Action::OpEnded`.
#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
#[non_exhaustive]
pub enum EndReason {
  /// The operation completed normally, whether or not its client was still there to hear it.
  Complete,
  /// The client cancelled the operation.
  Cancelled,
  /// The connection or transport phase closed before the operation finished.
  Closed,
  /// The authenticated principal was revoked.
  Revoked,
  /// The authenticated principal's credential expired.
  Expired,
  /// The transport failed and `handle_reset` tore down the connection.
  Reset,
  /// The operation ran, and its result was not delivered: it is longer than `response_bytes_max`,
  /// or it cannot be written.
  Failed,
}

/// Failure terminating a multipart upload reader.
#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
#[non_exhaustive]
pub enum UploadError {
  /// The multipart body or part head violated the framing or disposition grammar.
  Malformed,
  /// The upload exceeded `bytes_per_upload` or the multipart request body cap.
  TooLarge,
  /// A mapped file part never arrived before the multipart stream ended cleanly.
  Missing,
  /// The body ended prematurely, timed out, or the connection reset before the upload finished.
  Truncated,
  /// The part declared an unsupported `Content-Transfer-Encoding`.
  Encoded,
  /// The part carried a nested `multipart/mixed` content type under a mapped upload key.
  Nested,
  /// The driver's spool refused a write because a request, principal, or total spool quota filled.
  SpoolFull,
  /// The driver's spool failed for a reason other than quota exhaustion.
  Spool,
  /// Another resolver already attached and took this upload's single read pass.
  Taken,
}

impl fmt::Display for UploadError {
  fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
    f.write_str(match self {
      Self::Malformed => "multipart upload is malformed",
      Self::TooLarge => "multipart upload exceeded its size limit",
      Self::Missing => "mapped multipart upload part was not present",
      Self::Truncated => "multipart upload stream was truncated before completion",
      Self::Encoded => "multipart upload used an unsupported Content-Transfer-Encoding",
      Self::Nested => "multipart upload contained a nested multipart/mixed part",
      Self::SpoolFull => "upload spool quota was exhausted",
      Self::Spool => "upload spool I/O failed",
      Self::Taken => "upload read pass was already taken by another reader",
    })
  }
}

impl core::error::Error for UploadError {}

/// Failure reported by the driver's upload spool via `handle_spool_failed`.
#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
#[non_exhaustive]
pub enum SpoolError {
  /// The request, principal, or server-wide spool quota was exhausted.
  Full,
  /// Spool creation or writing failed for a reason other than quota exhaustion.
  Failed,
}

impl fmt::Display for SpoolError {
  fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
    f.write_str(match self {
      Self::Full => "upload spool quota is full",
      Self::Failed => "upload spool operation failed",
    })
  }
}

impl core::error::Error for SpoolError {}

/// Failure reported by the application when opening or reading a download representation.
#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
#[non_exhaustive]
pub enum DownloadError {
  /// The requested download target does not exist; answered `404 Not Found`.
  NotFound,
  /// The authenticated principal is not allowed to read the target; answered `403 Forbidden`.
  Forbidden,
  /// Opening or reading the download failed unexpectedly; answered `500 Internal Server Error`.
  Failed,
}

impl fmt::Display for DownloadError {
  fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
    f.write_str(match self {
      Self::NotFound => "download target was not found",
      Self::Forbidden => "access to download target is forbidden",
      Self::Failed => "download source failed",
    })
  }
}

impl core::error::Error for DownloadError {}

/// HTTP method of a download request carried by `Action::OpenDownload`.
#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
pub enum DownloadMethod {
  /// HTTP `GET`.
  Get,
  /// HTTP `HEAD`.
  Head,
}

/// How a download representation delivers its payload bytes.
///
/// [`pull`](Self::pull) and [`splice`](Self::splice) make one.
#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
#[non_exhaustive]
pub enum Body {
  /// Bytes are pulled incrementally by the machine through `Action::ReadDownload`.
  #[non_exhaustive]
  Pull {
    /// Total octet length of the representation, if known ahead of time.
    length: Option<u64>,
  },
  /// Bytes are spliced directly from the driver's source; splice length is always known.
  #[non_exhaustive]
  Splice {
    /// Exact total octet length of the representation.
    length: u64,
  },
}

impl Body {
  /// Octets that the machine asks for piece by piece: `length` of them, or `None` where that is not
  /// known.
  pub const fn pull(length: Option<u64>) -> Self {
    Self::Pull { length }
  }

  /// Exactly `length` octets, which the driver puts into the transport itself.
  pub const fn splice(length: u64) -> Self {
    Self::Splice { length }
  }
}

/// The `graphql-transport-ws` `connection_init` message, owning its parsed JSON tape so the
/// application can inspect the optional `"payload"` member without retaining the input buffer.
///
/// `Debug` never prints payload contents, which commonly carry authentication credentials.
#[cfg(all(any(feature = "std", feature = "alloc"), target_has_atomic = "ptr"))]
#[derive(Clone)]
pub struct InitPayload {
  tape: Tape,
}

#[cfg(all(any(feature = "std", feature = "alloc"), target_has_atomic = "ptr"))]
impl InitPayload {
  /// Wraps the parsed JSON tape of a `connection_init` message.
  #[inline]
  pub(crate) const fn new(tape: Tape) -> Self {
    Self { tape }
  }

  /// Returns the `connection_init` message's `"payload"` member, if present.
  pub fn get(&self) -> Option<Value<'_>> {
    let Value::Object(mut members) = self.tape.root() else {
      return None;
    };
    members
      .find(|(name, _)| *name == "payload")
      .map(|(_, value)| value)
  }
}

#[cfg(all(any(feature = "std", feature = "alloc"), target_has_atomic = "ptr"))]
impl fmt::Debug for InitPayload {
  fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
    f.debug_struct("InitPayload")
      .field("present", &self.get().is_some())
      .finish_non_exhaustive()
  }
}

/// Transport-specific authentication inputs carried by [`Action::Authenticate`].
///
/// Another way to authenticate may come, so a `match` on this has a last arm, for an input that the
/// application does not know. **That arm refuses**, with the [`Denial`](crate::Denial) of a missing
/// credential. An application that admits anonymous clients refuses it too: this client did show
/// something, and nobody has looked at it. Each of the two may come to say more, so a pattern of
/// one ends in `..`.
///
/// `Debug` never prints raw `credential` bytes or `InitPayload` contents.
#[cfg(all(any(feature = "std", feature = "alloc"), target_has_atomic = "ptr"))]
#[derive(Clone)]
#[non_exhaustive]
pub enum AuthInput {
  /// Authentication input for an HTTP exchange.
  #[non_exhaustive]
  Http {
    /// The `Authorization` field value as sent, OWS-trimmed, after `http-semantics` accepted it;
    /// `None` when the field was absent.
    credential: Option<Box<[u8]>>,
    /// The exchange's kept request head.
    head: Arc<RequestHead>,
  },
  /// Authentication input for a `graphql-transport-ws` `connection_init` message.
  #[non_exhaustive]
  WsInit {
    /// The upgrade request's `Authorization` field value as sent, OWS-trimmed; `None` when absent.
    credential: Option<Box<[u8]>>,
    /// The upgrade request's kept head.
    head: Arc<RequestHead>,
    /// The `connection_init` message carrying its optional `"payload"` member.
    payload: InitPayload,
  },
}

#[cfg(all(any(feature = "std", feature = "alloc"), target_has_atomic = "ptr"))]
impl fmt::Debug for AuthInput {
  fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
    match self {
      Self::Http { credential, head } => f
        .debug_struct("Http")
        .field("credential", &credential.as_ref().map(|_| "<redacted>"))
        .field("head", head)
        .finish(),
      Self::WsInit {
        credential,
        head,
        payload,
      } => f
        .debug_struct("WsInit")
        .field("credential", &credential.as_ref().map(|_| "<redacted>"))
        .field("head", head)
        .field("payload", payload)
        .finish(),
    }
  }
}

/// What the part of an upload states as its `Content-Type`, untrusted.
///
/// Cloning is cheap: the clones share one buffer.
#[cfg(all(any(feature = "std", feature = "alloc"), target_has_atomic = "ptr"))]
#[derive(Debug, Clone, PartialEq, Eq, Hash)]
pub enum UploadContentType {
  /// The part carried no `Content-Type` header.
  Absent,
  /// The part stated a media type (RFC 2045 §5.1). It is spelled again: `type/subtype`, and then
  /// `; name=value` for each parameter, whose value stands as it was sent. Comments and white space
  /// between those are gone.
  Readable(Bytes),
  /// The part stated something that is no media type. These are the octets as sent.
  Unreadable(Bytes),
}

/// Download representation metadata returned by the application in answer to
/// [`Action::OpenDownload`].
///
/// It describes one open file, and the octets come out of that same one. So the application opens
/// the file first, and reads its length, its time and its tag from what it opened. A file can be
/// replaced under its name at any moment, and nobody can tell that the octets of one were sent
/// under the tag of another.
///
/// One that cannot be stated is answered `500 Internal Server Error` and released, and
/// [`Event::DownloadRefused`](crate::Event::DownloadRefused) says what is wrong with it.
///
/// # Examples
///
/// ```
/// use graphql_http_proto::{Body, Representation};
///
/// let report = Representation::new("text/csv; charset=utf-8", Body::splice(4_096))
///   .with_etag(r#""v1""#)
///   .with_header("Content-Disposition", "attachment")
///   .with_seekable(true);
/// assert_eq!(report.body, Body::splice(4_096));
/// ```
#[cfg(all(any(feature = "std", feature = "alloc"), target_has_atomic = "ptr"))]
#[derive(Debug, Clone, PartialEq, Eq)]
#[non_exhaustive]
pub struct Representation {
  /// The `Content-Type`, which is a field value and not empty.
  pub content_type: Box<[u8]>,
  /// The `ETag` as written: `"x"`, or `W/"x"` for a weak one.
  ///
  /// A client resumes an interrupted download only with a strong one. The time alone does not do,
  /// since a file can change twice in one second.
  pub etag: Option<Box<[u8]>>,
  /// The `Last-Modified`, in seconds since the Unix epoch. One that has not come yet is stated as
  /// now, and one that no HTTP date can say is left out.
  pub last_modified_unix: Option<i64>,
  /// Other fields of the response, each a token and a field value.
  ///
  /// None may have a name that the machine writes itself: the framing, `Connection` and its kin,
  /// `Date`, `Allow`, `Content-Type`, `ETag`, `Last-Modified`, `Content-Range`, `Accept-Ranges`,
  /// and all that begin with `Access-Control-`. `Host` and `Expect`, which only a request has, are
  /// refused too. A `Vary` is joined to the machine's own. A file that was encoded states its
  /// `Content-Encoding` here.
  pub extra_headers: Vec<(Box<str>, Box<[u8]>)>,
  /// Whether the payload is pulled through [`Action::ReadDownload`] or spliced by the driver.
  pub body: Body,
  /// Whether reads can start at an octet offset other than 0 (enabling `Range` / `206` and
  /// `Accept-Ranges: bytes` when length is known).
  pub seekable: bool,
}

#[cfg(all(any(feature = "std", feature = "alloc"), target_has_atomic = "ptr"))]
impl Representation {
  /// `body`, of the media type `content_type`. It states nothing else, and is read from its first
  /// octet on.
  pub fn new(content_type: impl AsRef<[u8]>, body: Body) -> Self {
    Self {
      content_type: Box::from(content_type.as_ref()),
      etag: None,
      last_modified_unix: None,
      extra_headers: Vec::new(),
      body,
      seekable: false,
    }
  }

  /// The same, with the tag `etag`, written as [`etag`](Self::etag) has it.
  #[must_use]
  pub fn with_etag(mut self, etag: impl AsRef<[u8]>) -> Self {
    self.etag = Some(Box::from(etag.as_ref()));
    self
  }

  /// The same, last modified `unix` seconds after the Unix epoch.
  #[must_use]
  pub fn with_last_modified_unix(mut self, unix: i64) -> Self {
    self.last_modified_unix = Some(unix);
    self
  }

  /// The same, with the header `name: value` behind those that it has. Not every name can be one of
  /// the [`extra_headers`](Self::extra_headers).
  #[must_use]
  pub fn with_header(mut self, name: &str, value: impl AsRef<[u8]>) -> Self {
    let header = (Box::from(name), Box::from(value.as_ref()));
    self.extra_headers.push(header);
    self
  }

  /// The same, and whether its reads can start at any octet, as [`seekable`](Self::seekable) says.
  #[must_use]
  pub fn with_seekable(mut self, seekable: bool) -> Self {
    self.seekable = seekable;
    self
  }
}

/// One side effect the machine asks the driver to perform.
///
/// `Debug` redacts credentials, query strings, principal details, and raw upload byte payloads so
/// actions can be logged safely without requiring `A` or `A::Principal` to implement `Debug`.
#[cfg(all(any(feature = "std", feature = "alloc"), target_has_atomic = "ptr"))]
#[non_exhaustive]
pub enum Action<A: App> {
  /// Authenticate an HTTP exchange or WebSocket `connection_init`.
  Authenticate {
    /// Per-connection ticket matching the eventual `handle_authenticated` call.
    ticket: Ticket,
    /// Transport-specific authentication inputs.
    input: AuthInput,
  },
  /// Cancel an in-flight asynchronous field resolver whose result is no longer needed.
  Abandon {
    /// The session token identifying the abandoned field request.
    token: ResolveToken,
  },
  /// The operation has lent all that it can: no field is ready, or as many are out as
  /// [`max_in_flight`](graphql_proto::Limits::max_in_flight) allows. It lends again when one of
  /// them is answered, or, in a subscription, with its next event.
  ///
  /// It is for a driver that gathers fields, to answer many of them by one call: what it has
  /// gathered of this operation can go out now. That was so when this was queued. So such a driver
  /// takes the actions before its next [`poll_resolve`](crate::Connection::poll_resolve). Where it
  /// has put more than one answer in since it last took them, it takes all of them before it sends
  /// anything: an [`Abandon`](Self::Abandon) of a later answer stands behind this.
  ///
  /// It stands behind each `Abandon` of its own call. It can come when nothing is left of what was
  /// gathered, or for a subscription's earlier event if actions were not taken before the next
  /// event arrived. It never comes for an operation whose fields were all answered at once, nor for
  /// one that has [ended](Self::OpEnded).
  RoundOver {
    /// The operation that has lent all that it can.
    op: OpId,
  },
  /// Pull one more event from an open subscription's source event stream.
  SourceDemand {
    /// The subscription operation requesting its next event.
    op: OpId,
  },
  /// Notify the driver that an operation ended and every task tagged with `op` may be cancelled.
  OpEnded {
    /// The ended operation's identity.
    op: OpId,
    /// Why the operation ended.
    reason: EndReason,
  },
  /// Deliver a multipart upload's part-head metadata once before its first [`Action::UploadData`],
  /// [`Action::UploadReplay`], or [`Action::UploadEnd`].
  ///
  /// Emitted once per [`UploadId`] whose part head was read; omitted for an upload whose part
  /// never arrived, or whose operation was refused.
  UploadStart {
    /// The upload value receiving its part metadata.
    upload: UploadId,
    /// Decoded `filename`, if present (untrusted). One buffer for each part: the uploads of a part
    /// that is mapped to several paths share it.
    filename: Option<Bytes>,
    /// What the part states as its `Content-Type`.
    content_type: UploadContentType,
  },
  /// Deliver live upload bytes within the reader's granted credit.
  UploadData {
    /// The upload value receiving bytes.
    upload: UploadId,
    /// The next contiguous slice of body bytes.
    data: Bytes,
  },
  /// End an upload stream cleanly (`Ok(())`) or with an [`UploadError`].
  UploadEnd {
    /// The upload value whose stream ended.
    upload: UploadId,
    /// `Ok(())` on clean EOF or the terminating error.
    result: Result<(), UploadError>,
  },
  /// Serve `upload` the octets `[offset, offset + len)` of its part, from the part's spool.
  ///
  /// It is the last thing said of the upload. Its reader still reports when it is done, with
  /// [`handle_upload_released`](crate::Connection::handle_upload_released), and the spool is kept
  /// until then.
  UploadReplay {
    /// The upload value to serve from the spool.
    upload: UploadId,
    /// The first octet to serve, counted from the part's first octet.
    offset: u64,
    /// How many octets to serve.
    len: u64,
  },
  /// Open a spool for `part`, charged against `principal`'s spool share.
  SpoolOpen {
    /// The mapped multipart part being spooled.
    part: PartId,
    /// The authenticated principal whose spool share is charged.
    principal: A::Principal,
  },
  /// Write `data` to `part`'s spool.
  SpoolWrite {
    /// The part whose spool receives `data`.
    part: PartId,
    /// Where `data` begins, counted from the part's first octet. The writes of one part follow each
    /// other without a gap. The first need not be at 0: a reader may have taken the octets before
    /// it.
    offset: u64,
    /// The octets to write.
    data: Bytes,
  },
  /// Mark `part`'s spool complete.
  SpoolFinish {
    /// The part whose spool finished.
    part: PartId,
    /// How many octets were given to the spool. It is a count, and not a place in the part.
    len: u64,
  },
  /// Discard `part`'s spool and release its share (emitted for every [`Action::SpoolOpen`]).
  SpoolDiscard {
    /// The part whose spool is discarded.
    part: PartId,
  },
  /// Open a download representation for `exchange`.
  OpenDownload {
    /// The HTTP exchange requesting the download.
    exchange: ExchangeId,
    /// The raw path-and-query after the configured download prefix, never percent-decoded.
    target: Box<str>,
    /// Whether the HTTP request method was `GET` or `HEAD`.
    method: DownloadMethod,
    /// The authenticated principal for this exchange.
    principal: A::Principal,
    /// The exchange's kept request head.
    head: Arc<RequestHead>,
  },
  /// Pull up to `max` octets starting at `offset` from an open pulled download representation.
  ReadDownload {
    /// The HTTP exchange pulling bytes.
    exchange: ExchangeId,
    /// Starting octet offset within the representation.
    offset: u64,
    /// Maximum number of octets to read.
    max: NonZeroU32,
  },
  /// Release the open download representation for `exchange`.
  CloseDownload {
    /// The HTTP exchange whose download representation is released.
    exchange: ExchangeId,
  },
}

#[cfg(all(any(feature = "std", feature = "alloc"), target_has_atomic = "ptr"))]
impl<A: App> fmt::Debug for Action<A> {
  fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
    match self {
      Self::Authenticate { ticket, input } => f
        .debug_struct("Authenticate")
        .field("ticket", ticket)
        .field("input", input)
        .finish(),
      Self::Abandon { token } => f.debug_struct("Abandon").field("token", token).finish(),
      Self::RoundOver { op } => f.debug_struct("RoundOver").field("op", op).finish(),
      Self::SourceDemand { op } => f.debug_struct("SourceDemand").field("op", op).finish(),
      Self::OpEnded { op, reason } => f
        .debug_struct("OpEnded")
        .field("op", op)
        .field("reason", reason)
        .finish(),
      Self::UploadStart {
        upload,
        filename,
        content_type,
      } => f
        .debug_struct("UploadStart")
        .field("upload", upload)
        .field("filename_len", &filename.as_ref().map(|bytes| bytes.len()))
        .field("content_type", content_type)
        .finish(),
      Self::UploadData { upload, data } => f
        .debug_struct("UploadData")
        .field("upload", upload)
        .field("len", &data.len())
        .finish(),
      Self::UploadEnd { upload, result } => f
        .debug_struct("UploadEnd")
        .field("upload", upload)
        .field("result", result)
        .finish(),
      Self::UploadReplay {
        upload,
        offset,
        len,
      } => f
        .debug_struct("UploadReplay")
        .field("upload", upload)
        .field("offset", offset)
        .field("len", len)
        .finish(),
      Self::SpoolOpen { part, principal: _ } => f
        .debug_struct("SpoolOpen")
        .field("part", part)
        .field("principal", &"<principal>")
        .finish(),
      Self::SpoolWrite { part, offset, data } => f
        .debug_struct("SpoolWrite")
        .field("part", part)
        .field("offset", offset)
        .field("len", &data.len())
        .finish(),
      Self::SpoolFinish { part, len } => f
        .debug_struct("SpoolFinish")
        .field("part", part)
        .field("len", len)
        .finish(),
      Self::SpoolDiscard { part } => f.debug_struct("SpoolDiscard").field("part", part).finish(),
      Self::OpenDownload {
        exchange,
        target,
        method,
        principal: _,
        head,
      } => {
        let path = target.split_once('?').map_or(&**target, |(p, _)| p);
        f.debug_struct("OpenDownload")
          .field("exchange", exchange)
          .field("target_path", &path)
          .field("method", method)
          .field("principal", &"<principal>")
          .field("head", head)
          .finish()
      }
      Self::ReadDownload {
        exchange,
        offset,
        max,
      } => f
        .debug_struct("ReadDownload")
        .field("exchange", exchange)
        .field("offset", offset)
        .field("max", max)
        .finish(),
      Self::CloseDownload { exchange } => f
        .debug_struct("CloseDownload")
        .field("exchange", exchange)
        .finish(),
    }
  }
}

#[cfg(all(test, feature = "std"))]
mod tests;
