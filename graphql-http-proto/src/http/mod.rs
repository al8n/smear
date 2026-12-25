//! The HTTP phase: reads requests one item at a time, and answers each before the next.

pub(crate) mod date;
mod origin;
mod rest;
mod route;
use ::fulmar::proto::h1;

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
pub(crate) struct Http<A: App> {
  pub(crate) h1: H1,
  /// The exchange whose request or answer is not finished.
  pub(crate) exchange: Option<Exchange<A>>,
  pub(crate) rest: Rest,
  /// Heads ever taken.
  pub(crate) heads: u64,
  /// The last response is a file whose end is the end of the connection, since nobody knows its
  /// length and its client knows no chunks. Nothing sets this back: no other response follows.
  pub(crate) until_close: bool,
}

  pub(crate) const fn new(h1: H1) -> Self {
    Self {
      h1,
      exchange: None,
      rest: Rest::Starved,
      heads: 0,
      until_close: false,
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
  fn end(&mut self) {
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
  /// The client asks whether to send the content.
  Expectation,
  /// The end of the request in flight.
  Complete,
  /// Something of the form that the content is.
  Form(Step),
  /// An item that is dealt with.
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
      h1::Item::ExpectContinue { .. } => Self::Expectation,
      h1::Item::ExchangeComplete { .. } => Self::Complete,
      // A trailer field says nothing here, and an expectation that cannot be met was read from the
      // head.
      _ => Self::Other,
    }
  }
}

/// Something stands behind a chunk in what its item covers. A form reads the chunk out of the input
/// and finds it by that end, so it would read other octets.
const MISPLACED: h1::Error = h1::Error::InvalidState("an item covers octets behind its chunk");

/// Whether `chunk`, which stands in `covered`, is the last of it.
fn is_last_of(covered: &[u8], chunk: &[u8]) -> bool {
  covered.as_ptr_range().end == chunk.as_ptr_range().end
}

/// Whether h1-proto took the end of input and had nothing to say for it. An item there would be the
/// end of a request, and nobody would read it.
const fn took_the_end(told: &Result<Option<h1::Item<'_>>, h1::Error>) -> bool {
  matches!(told, Ok(None))
}

impl<A: App> Connection<A> {
  /// Reads all that can be read of what is buffered, and answers it, until something is missing.
  pub(crate) fn pump(&mut self) {
    while self.is_reading() && self.phase.http().is_some() {
      self.mind_readers();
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
        Pulled::Expectation => self.invite(),
        Pulled::Complete => self.received(),
        Pulled::Form(step) => self.form_read(step),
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
    match self.phase.exchange() {
      None => (!self.tx.under_high_water()).then_some(Hold::Mark),
      Some(exchange) => (!exchange.pulls()).then_some(Hold::Body),
    }
  }

  /// Offers h1-proto all that is buffered, takes one item, and drops the octets it covers. Content
  /// goes to the exchange from here, since it is borrowed from the buffer.
  ///
  /// A form's content stays in the buffer, and the form reads it before h1-proto is asked again. It
  /// drops what it has taken alone, so whatever stops it finds the rest where it was.
  fn pull(&mut self) -> Pulled {
    match self.read_tail() {
      Some(Ok(step)) => return Pulled::Form(step),
      Some(Err(_)) => return Pulled::Failed(OVERRUN),
      None => {}
    }
    let Some(Http { h1, exchange, .. }) = self.phase.http_mut() else {
      return Pulled::Nothing;
    };
    let buffered = self.input.buffered();
    let mut items = h1.handle(buffered);
    let mut left = 0;
    let pulled = match items.next() {
      Ok(Some(h1::Item::BodyChunk { data, .. })) => {
        if let Some(exchange) = exchange {
          left = exchange.take_content(data);
        }
        let covered = buffered.get(..items.consumed()).unwrap_or(buffered);
        if left == 0 || is_last_of(covered, data) {
          Pulled::Other
        } else {
          Pulled::Failed(MISPLACED)
        }
      }
      Ok(Some(item)) => Pulled::of(item),
      Ok(None) => Pulled::Nothing,
      Err(error) => Pulled::Failed(error),
    };
    let consumed = items.consumed().saturating_sub(left);
    match self.input.consume(consumed) {
      Ok(()) => pulled,
      Err(_) => Pulled::Failed(OVERRUN),
    }
  }

  /// The inbound side stops for `rest`.
  fn stop(&mut self, rest: Rest) {
    if let Some(http) = self.phase.http_mut() {
      http.rest = rest;
    }
    #[cfg(feature = "assert-contracts")]
    self
      .records
      .stopped(matches!(rest, Rest::Starved).then_some(self.input.len()));
  }

  /// Why nothing came of what is buffered, or `None` when there is more to ask.
  fn exhausted(&mut self) -> Option<Rest> {
    let Some(http) = self.phase.http_mut() else {
      return Some(Rest::Over);
    };
    if http.h1.wants_read() {
      if !self.eof {
        return Some(Rest::Starved);
      }
      // h1-proto hears of the end of input here and nowhere earlier. From then on it reads as
      // ending, and an answer would state `close` although a whole request waits behind it. Only
      // the next pull can say that a request was cut short.
      let told = http.h1.handle_eof();
      self.sound(took_the_end(&told));
      return None;
    }
    if http.exchange.is_some() {
      return Some(Rest::Held(Hold::Answer));
    }
    self.raise(TransportState::CloseAfterFlush);
    Some(Rest::Over)
  }

  /// Answers the request whose head was read, or asks the application who sent it.
  fn begin(&mut self, id: ExchangeId, head: Arc<RequestHead>, version: h1::Version) {
    let decision = decide(
      &head,
      version,
      Content::of(&head),
      &self.options,
      self.schemas.is_none(),
    );
    let asks = decision
      .verdict
      .unwrap_or(Asks::Graphql(Media::Json(ResponseMedia::Json)));
    if let Some(http) = self.phase.http_mut() {
      http.heads = http.heads.saturating_add(1);
      http.exchange = Some(Exchange::new(id, head, version, decision.reply, asks));
    }
    match decision.verdict {
      Ok(Asks::Graphql(_) | Asks::Form(_) | Asks::Download(_)) => self.ask(),
      Ok(Asks::WebSocket { speaks }) => {
        // The switch waits for the end of the request, which is the next item. It has no content.
        if let Some(exchange) = self.phase.exchange_mut() {
          exchange.stage = Stage::Upgrading { speaks };
          exchange.body = BodySide::Dropped;
        }
      }
      Err(refused) => {
        self.events.extend(refused.event);
        self.answer(&refused.answer(), EndReason::Closed);
      }
    }
  }

  /// Gives the exchange in flight its one final response. An operation it still has ends as `why`.
  pub(crate) fn answer(&mut self, answer: &Answer<'_>, why: EndReason) {
    self.leave(why);
    let Some(exchange) = self.phase.exchange_mut() else {
      self.sound(false);
      return;
    };
    let id = exchange.id;
    let stays = self.stays(answer.close);
    if !self.drop_content() {
      return;
    }
    let written = self.queue(|connection| {
      let Some(Http {
        h1,
        exchange: Some(exchange),
        ..
      }) = connection.phase.http_mut()
      else {
        return Ok(());
      };
      let unix = connection.clock.unix();
      status::write(
        h1,
        &exchange.reply,
        answer,
        !stays,
        unix,
        &mut connection.tx,
      )
    });
    if !written {
      return;
    }
    if let Some(exchange) = self.phase.exchange_mut() {
      exchange.answered = true;
    }
    self.events.push_back(Event::ExchangeDone {
      exchange: id,
      status: answer.status.code(),
    });
    self.follow(stays);
  }

  /// What comes after the last octet of a final response, when the connection carries another
  /// request (`stays`) and when it does not.
  pub(crate) fn follow(&mut self, stays: bool) {
    let Some(exchange) = self.phase.exchange() else {
      return;
    };
    if stays {
      if exchange.received {
        self.forget_exchange();
      }
      return;
    }
    let lingers =
      exchange.has_more_to_come() && !self.eof && !self.options.linger_timeout().is_zero();
    self.end_http();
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
    let Some(exchange) = self.phase.exchange_mut() else {
      return;
    };
    exchange.received = true;
    if exchange.is_through() {
      self.forget_exchange();
      return;
    }
    if let Stage::Upgrading { speaks } = exchange.stage {
      self.upgrade(speaks);
      return;
    }
    if exchange.form().is_some() {
      self.form_ended();
      return;
    }
    if !matches!(exchange.body, BodySide::Json(_)) {
      return;
    }
    if let BodySide::Json(body) = core::mem::replace(&mut exchange.body, BodySide::Held) {
      let head = Arc::clone(&exchange.head);
      let request = decode::json(body, self.json_depth(), head);
      self.prepare(request);
    }
  }

  /// Ends the connection over what h1-proto refused to read. An operation may run by now.
  fn failed(&mut self, error: &h1::Error) {
    match error {
      h1::Error::Protocol(violation) => self.violated(Status::from(violation.suggested_status())),
      h1::Error::Refused(refusal) => self.outgrown(refusal),
      // Every other error is a call made in the wrong state.
      _ => {
        self.sound(false);
      }
    }
  }

#[cfg(all(test, feature = "std"))]
mod tests;
