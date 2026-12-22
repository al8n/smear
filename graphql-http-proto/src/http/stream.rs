//! The answer as server-sent events: GraphQL over SSE, one request and one stream.
//!
//! Each result is one `next`, and `complete` follows the last one and nothing else. So a client can
//! tell a stream that was cut from one that is finished.

use ::fulmar::proto::h1;

use crate::{
  App, Connection, EndReason, Event, LimitKind,
  connection::transmit::TxQueue,
  fulmar::respond::{self, H1, Plan, RespondError},
  http::{
    Http,
    encode::{RESPONSE_TOO_LARGE, RESPONSE_UNWRITABLE, Written, message},
    op::Offer,
    status::{self, Field, Head, Status},
  },
};

/// A comment, which a client ignores. It follows the head at once, since some browsers report a
/// stream as open only when the first octet of its body arrives.
const COMMENT: &[u8] = b":\n\n";
const NEXT: &[u8] = b"event: next\ndata: ";
const END: &[u8] = b"\n\n";
const COMPLETE: &[u8] = b"event: complete\ndata:\n\n";

/// Queues `result` as one event. It has no line break of its own: JSON escapes those in its
/// strings, and the writer puts none between them.
fn next(h1: &mut H1, result: &[u8], tx: &mut TxQueue) -> Result<(), RespondError> {
  respond::body(h1, &[NEXT, result, END], tx)
}

/// Queues the end of a stream that is finished.
fn complete(h1: &mut H1, tx: &mut TxQueue) -> Result<(), RespondError> {
  respond::body(h1, &[COMPLETE], tx)?;
  respond::finish(h1, tx)
}

impl<A: App> Connection<A> {
  /// Whether the request in flight is answered by a stream that has begun and has not ended.
  pub(crate) fn is_streaming(&self) -> bool {
    self
      .phase
      .exchange()
      .is_some_and(|exchange| exchange.streams)
  }

  /// Begins the stream of the operation that has just opened.
  pub(crate) fn open_stream(&mut self) {
    self.begin_stream(|_, _| Ok(()));
  }

  /// Answers a request that is refused by a whole stream, whose one event holds `errors`. An
  /// operation it still has ends as `why`.
  pub(crate) fn stream_errors(&mut self, errors: &[u8], why: EndReason) {
    self.leave(why);
    let written = self.begin_stream(|h1, tx| {
      next(h1, errors, tx)?;
      complete(h1, tx)
    });
    if written {
      let stays = self.stays(false);
      self.stream_ended(stays);
    }
  }

  /// Queues the head, the comment and what `write` writes behind them, as one item.
  fn begin_stream(
    &mut self,
    write: impl FnOnce(&mut H1, &mut TxQueue) -> Result<(), RespondError>,
  ) -> bool {
    let stays = self.stays(false);
    let written = self.queue(|connection| {
      let Some(Http {
        h1,
        exchange: Some(exchange),
        ..
      }) = connection.phase.http_mut()
      else {
        return Ok(());
      };
      let head = Head {
        status: Status::OK,
        own: &[Field {
          name: "Cache-Control",
          value: b"no-cache",
        }],
        content_type: Some(b"text/event-stream; charset=utf-8"),
        length: None,
        // An HTTP/1.0 client knows no chunks (RFC 9112 §6.1).
        plan: if matches!(exchange.version, h1::Version::Http11) {
          Plan::Chunked
        } else {
          Plan::CloseDelimited
        },
      };
      let unix = connection.clock.unix();
      status::write_head(h1, &exchange.reply, &head, !stays, unix, &mut connection.tx)?;
      respond::body(h1, &[COMMENT], &mut connection.tx)?;
      write(h1, &mut connection.tx)
    });
    if let (true, Some(exchange)) = (written, self.phase.exchange_mut()) {
      exchange.answered = true;
      exchange.streams = true;
    }
    written
  }

  /// Queues what `write` writes into the stream, as one item.
  fn write_stream(
    &mut self,
    write: impl FnOnce(&mut H1, &mut TxQueue) -> Result<(), RespondError>,
  ) -> bool {
    self.queue(|connection| match connection.phase.http_mut() {
      Some(http) => write(&mut http.h1, &mut connection.tx),
      None => Ok(()),
    })
  }

  /// Writes one output of the stream's operation, whose result is in the scratch.
  pub(crate) fn stream(&mut self, output: Offer) {
    let result = self.scratch.take();
    match output {
      Offer::Next(Written::Whole) => {
        self.write_stream(|h1, tx| next(h1, &result, tx));
      }
      Offer::Complete => self.finish_stream(None, EndReason::Complete),
      Offer::Failed {
        written: Written::Whole,
        opened: false,
      } => self.finish_stream(Some(&result), EndReason::Failed),
      // The client has had a stream, and this is not how one finishes.
      Offer::Failed { opened: true, .. } => self.end_stream(EndReason::Failed),
      Offer::Next(Written::TooLarge)
      | Offer::Failed {
        written: Written::TooLarge,
        opened: false,
      } => {
        self.events.push_back(Event::LimitHit {
          limit: LimitKind::ResponseBytes,
        });
        self.finish_stream(Some(&message(RESPONSE_TOO_LARGE)), EndReason::Failed);
      }
      Offer::Next(Written::Unwritable)
      | Offer::Failed {
        written: Written::Unwritable,
        opened: false,
      } => self.finish_stream(Some(&message(RESPONSE_UNWRITABLE)), EndReason::Failed),
    }
    self.scratch.put_back(result);
  }

  /// Finishes the stream: `last` as one more event, if there is one, and `complete`. Its operation
  /// ends as `why`.
  fn finish_stream(&mut self, last: Option<&[u8]>, why: EndReason) {
    self.leave(why);
    let written = self.write_stream(|h1, tx| {
      if let Some(last) = last {
        next(h1, last, tx)?;
      }
      complete(h1, tx)
    });
    if written {
      let stays = self.stays(false);
      self.stream_ended(stays);
    }
  }

  /// Ends a stream that is not finished, for any reason but its operation's own. It writes no
  /// `complete`, and its operation ends as `why`.
  ///
  /// The head can no longer say that the connection closes. So it closes unannounced.
  pub(crate) fn end_stream(&mut self, why: EndReason) {
    self.leave(why);
    if let Some(http) = self.phase.http_mut() {
      http.close();
    }
    if self.write_stream(respond::finish) {
      self.stream_ended(false);
    }
  }

  /// Ends the exchange of a stream whose last octet is queued, and goes on to the next one where
  /// the connection `stays`.
  fn stream_ended(&mut self, stays: bool) {
    let Some(exchange) = self.phase.exchange_mut() else {
      return;
    };
    exchange.streams = false;
    self.events.push_back(Event::ExchangeDone {
      exchange: exchange.id,
      status: Status::OK.code(),
    });
    // The content of a request that is answered by a stream can still be arriving.
    self.drop_content();
    self.follow(stays);
  }

  /// Ends the operation in flight that nobody waits for, or gives it a time where its client may
  /// be there.
  ///
  /// | the request in flight | the client's side has ended | a shutdown has begun |
  /// |---|---|---|
  /// | runs a mutation that has begun | it has `abandoned_timeout` | it goes on |
  /// | streams | the stream ends | the stream ends |
  /// | runs anything else | it has `abandoned_timeout` | it goes on |
  /// | runs nothing: a question, a download | it goes on | it goes on |
  ///
  /// A request of which nothing more is read counts as one whose client's side has ended, though
  /// the client may have been there a moment ago. The buffer fills then, and the driver stops
  /// reading. So the end of the client's side is never reported, and nothing is written that a
  /// client who left would answer with a reset.
  ///
  /// Asked in every settle, and not where those two are reported. An operation can open after
  /// either, since the application had not said by then who sent the request.
  pub(crate) fn end_unwanted(&mut self) {
    let Some(exchange) = self.phase.exchange() else {
      return;
    };
    let goes_on = !exchange.streams || exchange.mutation().is_some();
    let runs = exchange.run().is_some();
    let has_ended = self.eof || exchange.stopped;
    if goes_on {
      if has_ended && runs {
        self.spare_exchange(EndReason::Cancelled);
      }
    } else if has_ended {
      self.end_stream(EndReason::Cancelled);
    } else if self.is_draining() {
      self.end_stream(EndReason::Closed);
    }
  }

  /// Says something on a stream that has been quiet, so that nothing between the two ends takes the
  /// connection for a dead one.
  pub(crate) fn keep_stream_alive(&mut self) {
    self.write_stream(|h1, tx| respond::body(h1, &[COMMENT], tx));
  }
}
