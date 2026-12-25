//! The HTTP phase: reads requests one item at a time, and answers each before the next.

pub(crate) mod credential;
pub(crate) mod date;
pub(crate) mod decide;
pub(crate) mod decode;
pub(crate) mod download;
pub(crate) mod encode;
pub(crate) mod exchange;
pub(crate) mod negotiate;
pub(crate) mod op;
mod origin;
mod query;
mod rest;
mod route;
pub(crate) mod status;
mod stream;
pub(crate) mod upload;

use std::{
  boxed::Box,
  string::{String, ToString},
  sync::Arc,
};

use ::fulmar::proto::h1;

use crate::{
  App, AuthInput, Connection, Denial, EndReason, Event, ExchangeId, LimitKind, RequestHead,
  ResponseMedia, StaleKind, TransportState, UploadError,
  binding::{Authenticated, Pending, bind},
  fulmar::respond::{self, Fields, H1},
  http::{
    decide::{Asks, decide},
    exchange::{BodySide, Content, Exchange, Stage},
    negotiate::Media,
    rest::{Standing, keeps},
    status::{Answer, Field, Outcome, Status},
    upload::Step,
  },
  response_headers::{Limits, Slot},
  ws::{close::Code, socket::State},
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

impl<A: App> Http<A> {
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

  /// Whether a cut would leave the client with a part of a file that it takes for all of it: the
  /// file ends with the connection, and either has not ended or was `written` out in part alone.
  pub(crate) const fn would_pass_for_whole(&self, written: bool) -> bool {
    self.until_close && (self.exchange.is_some() || !written)
  }

  /// Begins no other exchange. One in flight goes on to its answer.
  pub(crate) fn close(&mut self) {
    self.h1.close();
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

/// Somebody took octets that are not there, which only a defect of this crate or of a parser does.
const OVERRUN: h1::Error = h1::Error::InvalidState("more octets were consumed than were offered");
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

  /// Asks the application who sent the request in flight. Until it answers, none of the content is
  /// taken from the input buffer.
  fn ask(&mut self) {
    let Some(exchange) = self.phase.exchange_mut() else {
      return;
    };
    let head = Arc::clone(&exchange.head);
    let credential = head.header("Authorization").map(Box::from);
    // The connection's own ceiling is the largest of any route. A chunked body states no length,
    // so this is what bounds it. A GET's content is not read.
    let limit = match exchange.asks {
      Asks::Form(_) => Some(self.options.upload_total_max()),
      _ => (head.method() == "POST").then(|| self.options.plain_body_max()),
    };
    let input = AuthInput::Http { credential, head };
    let pending = self.ops.authenticate(input, &mut self.actions);
    exchange.stage = Stage::Asked { pending };
    if let (Some(limit), Some(http)) = (limit, self.phase.http_mut()) {
      let mut items = http.h1.handle(self.input.buffered());
      let narrowed = items.limit_body(limit).is_ok();
      self.sound(narrowed);
    }
  }

  /// The question that is open, taken out of its exchange or its socket.
  pub(crate) fn take_question(&mut self) -> Option<Pending> {
    if let Some(socket) = self.phase.socket_mut() {
      return socket.take_question();
    }
    let exchange = self.phase.exchange_mut()?;
    match exchange.take_stage() {
      Stage::Asked { pending } => Some(pending),
      other => {
        exchange.stage = other;
        None
      }
    }
  }

  /// Takes an answer that is not for the open question, if there is one, which stays open.
  pub(crate) fn stale_answer(&mut self, open: Option<Pending>) {
    if let Some(pending) = open {
      if let Some(socket) = self.phase.socket_mut() {
        socket.state = State::Authenticating { pending };
      } else if let Some(exchange) = self.phase.exchange_mut() {
        exchange.stage = Stage::Asked { pending };
      }
    }
    self.events.push_back(Event::Stale {
      what: StaleKind::Ticket,
    });
  }

  /// Answers a request that the application did not authenticate. `close` when its credential ended
  /// after it was first accepted. A socket is closed, whatever the denial is.
  pub(crate) fn deny(&mut self, denial: &Denial, why: EndReason, close: bool) {
    if self.phase.socket().is_some() {
      self.close(Code::FORBIDDEN, why);
      return;
    }
    let seconds = match denial {
      Denial::Quota {
        retry_after: Some(seconds),
      } => seconds.to_string(),
      _ => String::new(),
    };
    let (status, field) = match denial {
      Denial::Unauthenticated(challenge) => (
        Status::UNAUTHORIZED,
        Some(Field {
          name: "WWW-Authenticate",
          value: challenge.as_bytes(),
        }),
      ),
      Denial::Forbidden => (Status::FORBIDDEN, None),
      Denial::Quota {
        retry_after: Some(_),
      } => (
        Status::TOO_MANY_REQUESTS,
        Some(Field {
          name: "Retry-After",
          value: seconds.as_bytes(),
        }),
      ),
      Denial::Quota { retry_after: None } => (Status::TOO_MANY_REQUESTS, None),
    };
    let answer = Answer {
      status,
      field,
      added: &[],
      no_store: false,
      body: None,
      close,
    };
    self.answer(&answer, why);
  }

  /// Reads the request in flight, or runs the socket, under the principal the application answered.
  pub(crate) fn authorize(&mut self, who: Authenticated<A::Principal>) {
    // A socket has no exchange, and an event stream has its head before a field is resolved.
    let exchange = self.phase.exchange();
    let limits = exchange
      .filter(|exchange| matches!(exchange.asks.media(), Media::Json(_)))
      .map(|_| Limits::of(&self.options));
    // A connection without classes refuses every request at its head, and asks nothing.
    let bound = self
      .schemas
      .as_ref()
      .and_then(|schemas| bind::<A>(schemas, who, Slot::new(limits)).ok());
    if self.phase.socket().is_some() {
      match bound {
        Some(bound) => self.accept_socket(bound),
        None => self.close(Code::INTERNAL, EndReason::Failed),
      }
      return;
    }
    let Some(bound) = bound else {
      self.deliver(Outcome::Unanswerable, &[], EndReason::Failed);
      return;
    };
    let Some(exchange) = self.phase.exchange_mut() else {
      return;
    };
    if let Asks::Download(method) = exchange.asks {
      self.open_download(bound, method);
      return;
    }
    exchange.stage = Stage::Reading { bound };
    if matches!(exchange.asks, Asks::Form(_)) {
      self.read_form();
      return;
    }
    if exchange.head.method() == "POST" {
      exchange.read_content();
      return;
    }
    // A GET's content has no meaning (RFC 9110 §9.3.1). It is read and dropped, unless the client
    // still waits to be asked for it, which it never is.
    if !matches!(exchange.content, Content::None) && !exchange.awaits_continue {
      exchange.body = BodySide::Dropped;
    }
    let head = Arc::clone(&exchange.head);
    let target = head.path_and_query().unwrap_or_default();
    let request = query::decode(target, self.json_depth(), Arc::clone(&head));
    self.prepare(request);
  }

  /// How deep the JSON of a request may nest.
  pub(crate) fn json_depth(&self) -> usize {
    usize::try_from(self.options.json_max_depth().get()).unwrap_or(usize::MAX)
  }

  /// Invites the content of a request that is read, and of no other: the next octets of a request
  /// that was answered from its head may not be content.
  fn invite(&mut self) {
    if !matches!(
      self.phase.exchange(),
      Some(Exchange {
        stage: Stage::Reading { .. },
        ..
      })
    ) {
      return;
    }
    let invited = self.queue(|connection| {
      let Some(http) = connection.phase.http_mut() else {
        return Ok(());
      };
      respond::interim(&mut http.h1, 100, &Fields(&[]), &mut connection.tx)
    });
    if let (true, Some(exchange)) = (invited, self.phase.exchange_mut()) {
      exchange.awaits_continue = false;
      exchange.invited_at = self.tx.queued();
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

  /// Whether the connection carries another request after the one in flight, whose answer
  /// `asks_to_close` or does not.
  pub(crate) fn stays(&self, asks_to_close: bool) -> bool {
    let Some(Http {
      h1,
      exchange: Some(exchange),
      ..
    }) = self.phase.http()
    else {
      return false;
    };
    let progress = h1.body_progress();
    // What a form has not read is still to come, although h1-proto has counted it. Otherwise how
    // the octets arrived would decide this.
    let tail = exchange.tail();
    let unread = u64::try_from(tail).unwrap_or(u64::MAX);
    keeps(&Standing {
      open: matches!(self.transport(), TransportState::Open)
        && matches!(h1.transport(), h1::Transport::Live),
      persists: matches!(exchange.version, h1::Version::Http11)
        && !asks_to_close
        && !exchange.stopped,
      ended: self.eof && self.input.len() <= tail,
      content: exchange.content,
      received: exchange.received,
      awaits_continue: exchange.awaits_continue,
      delivered: progress.map_or(0, |progress| progress.received.saturating_sub(unread)),
      limit: progress.map_or(0, |progress| progress.limit),
      discard_max: self.options.discard_max(),
    })
  }

  /// Ends a wait for the client's content that lasted too long.
  pub(crate) fn time_out(&mut self) {
    match self.phase.exchange() {
      Some(exchange) if exchange.runs_a_form() => self.stop_reading(UploadError::Truncated),
      Some(exchange) if !exchange.answered => {
        self.answer(&Answer::last(Status::REQUEST_TIMEOUT), EndReason::Closed);
      }
      _ => self.cut(),
    }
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

  /// Makes room for the next exchange: this one was read, and answered.
  fn forget_exchange(&mut self) {
    if let Some(http) = self.phase.http_mut() {
      http.exchange = None;
    }
  }

  /// Reads no other request, and forgets the exchange.
  pub(crate) fn end_http(&mut self) {
    if let Some(http) = self.phase.http_mut() {
      http.end();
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

  /// The client broke the protocol. It is told so with `status` unless its request was answered, or
  /// was cut short by the end of input.
  ///
  /// A mutation that has begun outlives the request, whose status says nothing of it.
  fn violated(&mut self, status: Status) {
    self.leave_sparing(EndReason::Closed);
    let is_owed = self
      .phase
      .http()
      .is_some_and(|http| http.h1.is_awaiting_send());
    if is_owed {
      let written = self.queue(|connection| {
        let unix = connection.clock.unix();
        let Some(http) = connection.phase.http_mut() else {
          return Ok(());
        };
        status::write_violation(&mut http.h1, status, unix, &mut connection.tx)
      });
      if !written {
        return;
      }
      if let Some(exchange) = self.phase.exchange() {
        self.events.push_back(Event::ExchangeDone {
          exchange: exchange.id,
          status: status.code(),
        });
      }
    }
    self.end_http();
    self.raise(TransportState::CloseAfterFlush);
  }

  /// Reads no more of the request in flight, whose operation runs on. The files that did not come
  /// whole end as `why`.
  ///
  /// It changes nothing when it is called again.
  fn stop_reading(&mut self, why: UploadError) {
    self.cut_form(why);
    if let Some(exchange) = self.phase.exchange_mut() {
      exchange.stopped = true;
    }
    // The pump would do so in the next settle. A timer of the client's content that is due in this
    // very call would find it as it was, and stop the request a second time.
    self.stop(Rest::Held(Hold::Body));
    // This can be behind the question of this settle, and nothing need cause another one.
    self.end_unwanted();
  }

  /// The content of the request in flight passed a limit. That happens only before its answer is
  /// through: what is kept to be dropped afterwards is within every limit.
  fn outgrown(&mut self, refusal: &h1::Refusal) {
    let (status, limit) = match refusal {
      h1::Refusal::BodyTooLarge { .. } => (Status::CONTENT_TOO_LARGE, LimitKind::RequestBody),
      h1::Refusal::ChunkFramingTooLarge { .. } => (Status::BAD_REQUEST, LimitKind::ChunkFraming),
      _ => {
        self.sound(false);
        return;
      }
    };
    self.events.push_back(Event::LimitHit { limit });
    if self.phase.exchange().is_some_and(Exchange::runs_a_form) {
      self.stop_reading(UploadError::TooLarge);
      return;
    }
    if self.is_streaming() {
      self.end_stream(EndReason::Closed);
      return;
    }
    self.answer(&Answer::last(status), EndReason::Closed);
  }
}

#[cfg(all(test, feature = "std"))]
mod tests;
