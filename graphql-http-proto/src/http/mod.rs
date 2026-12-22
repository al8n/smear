//! The HTTP phase: reads requests one item at a time, and answers each before the next.

pub(crate) mod date;
mod decide;
mod exchange;
mod negotiate;
mod origin;
mod rest;
mod route;
mod status;

use std::sync::Arc;

use ::fulmar::proto::h1;

use crate::{
  App, Connection, Event, ExchangeId, RequestHead, TransportState,
  fulmar::respond::H1,
  http::{
    decide::decide,
    exchange::{Content, Exchange, expectations},
    rest::{Standing, keeps},
    status::{Reply, Status},
  },
};

/// Why the inbound side is at rest. One value answers whether a buffer is offered, which of the
/// client's timers run, and what must be true of the wait.
#[derive(Clone, Copy, PartialEq, Eq, Debug)]
pub(crate) enum Rest {
  /// It needs octets the client has not sent.
  Starved,
  /// It waits for something of this side's.
  Held(Hold),
  /// It will never read another request.
  Over,
}

/// What holds the inbound side.
#[derive(Clone, Copy, PartialEq, Eq, Debug)]
pub(crate) enum Hold {
  /// Room under the high-water mark, for the answer the next head will have.
  Mark,
  /// The exchange's body side, which takes no more for now.
  Body,
  /// The answer to a request that was read whole.
  Answer,
}

/// The HTTP phase of a connection.
pub(crate) struct Http {
  h1: H1,
  /// The exchange whose request or answer is not finished.
  pub(crate) exchange: Option<Exchange>,
  rest: Rest,
  /// Heads ever taken.
  heads: u64,
}

impl Http {
  pub(crate) const fn new(h1: H1) -> Self {
    Self {
      h1,
      exchange: None,
      rest: Rest::Starved,
      heads: 0,
    }
  }

  /// Why the inbound side is at rest, as of the last time it was moved.
  pub(crate) const fn rest(&self) -> Rest {
    self.rest
  }

  /// How many heads were taken so far.
  pub(crate) const fn heads(&self) -> u64 {
    self.heads
  }

  /// Reads no more, and forgets the exchange.
  pub(crate) fn end(&mut self) {
    self.exchange = None;
    self.rest = Rest::Over;
  }
}

/// What one pull from h1-proto gave, with nothing in it borrowed from the input buffer.
enum Pulled {
  /// The head of the next request.
  Head {
    exchange: ExchangeId,
    head: Arc<RequestHead>,
    version: h1::Version,
  },
  /// The end of the request in flight.
  Complete,
  /// An item nothing is done with.
  Other,
  /// No item comes of what is buffered.
  Nothing,
  Failed(h1::Error),
}

impl Pulled {
  fn of(item: h1::Item<'_>) -> Self {
    match item {
      h1::Item::Head {
        exchange,
        view,
        line: h1::StartLine::Request(line),
        ..
      } => Self::Head {
        exchange,
        head: Arc::new(RequestHead::keep(&view)),
        version: line.version,
      },
      h1::Item::ExchangeComplete { .. } => Self::Complete,
      // Content is read only once its request was answered, and then dropped. An expectation is
      // read from the head.
      _ => Self::Other,
    }
  }
}

impl<A: App> Connection<A> {
  /// Reads all that can be read of what is buffered, and answers it, until something is missing.
  pub(crate) fn pump(&mut self) {
    while matches!(
      self.transport(),
      TransportState::Open | TransportState::Draining
    ) {
      if let Some(hold) = self.held() {
        self.stop(Rest::Held(hold));
        return;
      }
      match self.pull() {
        Pulled::Head {
          exchange,
          head,
          version,
        } => self.begin(exchange, head, version),
        Pulled::Complete => self.received(),
        Pulled::Other => {}
        Pulled::Nothing => {
          if let Some(rest) = self.exhausted() {
            self.stop(rest);
            return;
          }
        }
        Pulled::Failed(error) => self.failed(&error),
      }
    }
  }

  /// What keeps the next item from being pulled. Each request has an answer, so its head waits for
  /// room to queue one; what follows the head of a request does not.
  fn held(&self) -> Option<Hold> {
    match &self.http.exchange {
      None => (!self.tx.under_high_water()).then_some(Hold::Mark),
      Some(exchange) => (!exchange.pulls()).then_some(Hold::Body),
    }
  }

  /// Offers h1-proto all that is buffered, takes one item, and drops the octets it covers.
  fn pull(&mut self) -> Pulled {
    let mut items = self.http.h1.handle(self.input.buffered());
    let pulled = match items.next() {
      Ok(Some(item)) => Pulled::of(item),
      Ok(None) => Pulled::Nothing,
      Err(error) => Pulled::Failed(error),
    };
    let consumed = items.consumed();
    match self.input.consume(consumed) {
      Ok(()) => pulled,
      Err(_) => Pulled::Failed(h1::Error::InvalidState(
        "more octets were consumed than were offered",
      )),
    }
  }

  /// The inbound side stops for `rest`.
  fn stop(&mut self, rest: Rest) {
    self.http.rest = rest;
    #[cfg(feature = "assert-contracts")]
    self
      .records
      .stopped(matches!(rest, Rest::Starved).then_some(self.input.len()));
  }

  /// Why nothing came of what is buffered, or `None` when there is more to ask.
  fn exhausted(&mut self) -> Option<Rest> {
    if self.http.h1.wants_read() {
      if !self.eof {
        return Some(Rest::Starved);
      }
      // h1-proto hears of the end of input here and nowhere earlier. From then on it reads as
      // ending, and an answer would state `close` although a whole request waits behind it. Only
      // the next pull can say that a request was cut short.
      let told = self.http.h1.handle_eof().is_ok();
      self.sound(told);
      return None;
    }
    if self.http.exchange.is_some() {
      return Some(Rest::Held(Hold::Answer));
    }
    self.raise(TransportState::CloseAfterFlush);
    Some(Rest::Over)
  }

  /// Answers the request whose head was read.
  fn begin(&mut self, id: ExchangeId, head: Arc<RequestHead>, version: h1::Version) {
    self.http.heads = self.http.heads.saturating_add(1);
    let content = Content::of(&head);
    self.http.exchange = Some(Exchange::new(id, Arc::clone(&head), version, content));
    let options = Arc::clone(&self.options);
    let decision = decide(&head, content, &options, self.schemas.is_none());
    self.events.extend(decision.event);
    self.answer(&decision.reply);
  }

  /// Gives the exchange in flight its one final response.
  fn answer(&mut self, reply: &Reply<'_>) {
    let Some(exchange) = &self.http.exchange else {
      self.sound(false);
      return;
    };
    let id = exchange.id();
    let stays = keeps(&self.standing(exchange, reply.close));
    let written = self.queue(|connection| {
      let unix = connection.clock.unix();
      status::write(
        &mut connection.http.h1,
        reply,
        !stays,
        unix,
        &mut connection.tx,
      )
    });
    if !written {
      return;
    }
    if let Some(exchange) = &mut self.http.exchange {
      exchange.set_answered();
    }
    self.events.push_back(Event::ExchangeDone {
      exchange: id,
      status: reply.status.code(),
    });
    self.follow(stays);
  }

  /// What decides whether the connection carries another request after `exchange`.
  fn standing(&self, exchange: &Exchange, asks_to_close: bool) -> Standing {
    let progress = self.http.h1.body_progress();
    Standing {
      open: matches!(self.transport(), TransportState::Open)
        && matches!(self.http.h1.transport(), h1::Transport::Live),
      persists: matches!(exchange.version(), h1::Version::Http11) && !asks_to_close,
      ended: self.eof && self.input.is_empty(),
      content: exchange.content(),
      received: exchange.is_received(),
      awaits_continue: expectations(exchange.head()).expects_continue(),
      delivered: progress.map_or(0, |progress| progress.received),
      limit: progress.map_or(0, |progress| progress.limit),
      discard_max: self.options.discard_max(),
    }
  }

  /// What comes after the last octet of a final response, when the connection carries another
  /// request (`stays`) and when it does not.
  fn follow(&mut self, stays: bool) {
    let Some(exchange) = &self.http.exchange else {
      return;
    };
    if stays {
      if exchange.is_received() {
        self.http.exchange = None;
      }
      return;
    }
    let lingers =
      exchange.has_more_to_come() && !self.eof && !self.options.linger_timeout().is_zero();
    self.http.end();
    if lingers {
      // What is buffered will never be read, and a full buffer would leave no room to drain the
      // rest into.
      self.input.clear();
      self.raise(TransportState::Lingering);
    } else {
      self.raise(TransportState::CloseAfterFlush);
    }
  }

  /// The request in flight was read to its end.
  fn received(&mut self) {
    let Some(exchange) = &mut self.http.exchange else {
      return;
    };
    exchange.set_received();
    if exchange.is_answered() {
      self.http.exchange = None;
    }
  }

  /// Ends the connection over what h1-proto refused to read.
  fn failed(&mut self, error: &h1::Error) {
    // A refused body cannot come here: it is never kept once its request was answered. Every other
    // error is a call made in the wrong state.
    let h1::Error::Protocol(violation) = error else {
      self.sound(false);
      return;
    };
    let status = Status::from(violation.suggested_status());
    if self.http.h1.is_awaiting_send() {
      let written = self.queue(|connection| {
        let unix = connection.clock.unix();
        status::write_violation(&mut connection.http.h1, status, unix, &mut connection.tx)
      });
      if !written {
        return;
      }
    }
    if let Some(exchange) = &self.http.exchange
      && !exchange.is_answered()
    {
      self.events.push_back(Event::ExchangeDone {
        exchange: exchange.id(),
        status: status.code(),
      });
    }
    self.http.end();
    self.raise(TransportState::CloseAfterFlush);
  }
}
