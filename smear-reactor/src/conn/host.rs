//! What the loop of a connection asks of the application's half.

use core::{
  num::NonZeroU32,
  task::{Context, Poll},
};

use bytes_1::Bytes;
use graphql_http_proto::{
  Action, App, Authorized, Connection, Denial, DownloadError, Event, ExchangeId, Handler, Now,
  PartId, Representation, Splice, SpoolError, Ticket, UploadId,
};
use graphql_proto::session::{FieldError, OpId, ResolveToken, SourceEnd};

/// The application's half, as the loop needs it.
pub(crate) trait Host<A: App>: Handler<A> {
  /// Does, or begins, what the machine asks for.
  fn act(&mut self, action: Action<A>);

  /// Takes a notice.
  fn event(&mut self, event: Event);

  /// The next answer for the machine.
  ///
  /// The loop asks this before it calls [`act`](Self::act) and lends fields. An answer that comes
  /// of those has to wake the task, as one from another task does.
  fn poll_done(&mut self, cx: &mut Context<'_>) -> Poll<Done<A>>;

  /// Octets from the head of `splice`: at least one, and at most `splice.n`.
  fn poll_splice(
    &mut self,
    cx: &mut Context<'_>,
    splice: Splice,
  ) -> Poll<Result<&[u8], SpliceError>>;
}

/// Why a splice gives no octet.
#[derive(Clone, Copy, PartialEq, Eq, Debug)]
pub(crate) enum SpliceError {
  /// The file failed, or is shorter than it claimed.
  Source,
  /// This host splices nothing.
  Unsupported,
}

/// One thing that happened outside, for the machine.
pub(crate) enum Done<A: App> {
  /// The application said who sent a request. The ticket is the one its question carried.
  Authenticated {
    ticket: Ticket,
    answer: Result<Authorized<A::Principal>, Denial>,
  },
  /// It withdrew the principal it had answered that ticket with.
  Revoked {
    ticket: Ticket,
    reason: &'static str,
  },
  /// A field that was deferred has its value, or its error.
  Resolved {
    token: ResolveToken,
    answer: Result<A::Value, FieldError<A::Value>>,
  },
  /// A subscription's source that was deferred has opened, or not.
  SourceOpened {
    op: OpId,
    answer: Result<(), FieldError<A::Value>>,
  },
  /// A subscription's source gave an event.
  SourceEvent { op: OpId, value: A::Value },
  /// A subscription's source has ended.
  SourceEnded { op: OpId, end: SourceEnd<A::Value> },
  /// The application opened what a client wants to download, or did not.
  DownloadOpened {
    exchange: ExchangeId,
    answer: Result<Representation, DownloadError>,
  },
  /// The application has read more of a download. No octet is its end.
  Pulled {
    exchange: ExchangeId,
    answer: Result<Bytes, DownloadError>,
  },
  /// These many octets more of a file are stored, and can be read.
  SpoolWritten { part: PartId, octets: u64 },
  /// A file could not be stored.
  SpoolFailed { part: PartId, error: SpoolError },
  /// The reader of an upload wants more octets.
  UploadDemand {
    upload: UploadId,
    credit: NonZeroU32,
  },
  /// The reader of an upload is done with it.
  UploadReleased { upload: UploadId },
  /// The connection cannot go on: it is reset.
  Broken,
}

/// Tells the machine what was `done`. Answers whether the connection can go on.
pub(crate) fn answer<A: App>(machine: &mut Connection<A>, now: Now, done: Done<A>) -> bool {
  match done {
    Done::Authenticated { ticket, answer } => machine.handle_authenticated(now, ticket, answer),
    Done::Revoked { ticket, reason } => machine.handle_revoke(now, ticket, reason),
    Done::Resolved {
      token,
      answer: Ok(value),
    } => machine.handle_resolved(now, token, value),
    Done::Resolved {
      token,
      answer: Err(error),
    } => machine.handle_field_error(now, token, error),
    Done::SourceOpened { op, answer } => machine.handle_source_opened(now, op, answer),
    Done::SourceEvent { op, value } => machine.handle_source_event(now, op, value),
    Done::SourceEnded { op, end } => machine.handle_source_ended(now, op, end),
    Done::DownloadOpened { exchange, answer } => {
      machine.handle_download_opened(now, exchange, answer);
    }
    Done::Pulled {
      exchange,
      answer: Ok(octets),
    } if !octets.is_empty() => machine.handle_download_data(now, exchange, octets),
    Done::Pulled { exchange, answer } => {
      machine.handle_download_ended(now, exchange, answer.map(|_| ()));
    }
    Done::SpoolWritten { part, octets } => machine.handle_spool_written(now, part, octets),
    Done::SpoolFailed { part, error } => machine.handle_spool_failed(now, part, error),
    Done::UploadDemand { upload, credit } => machine.handle_upload_demand(now, upload, credit),
    Done::UploadReleased { upload } => machine.handle_upload_released(now, upload),
    Done::Broken => return false,
  }
  true
}
