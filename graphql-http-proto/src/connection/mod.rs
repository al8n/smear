//! One connection of the server, and what it owns: its buffers, its timers and clock, and how far
//! its transport has closed.
//!
//! [`turn`] is the one way a public call moves a connection, and [`waits`] the one table of its
//! timers. What the connection reads and answers is [`crate::http`]'s.

#[cfg(all(any(feature = "std", feature = "alloc"), target_has_atomic = "ptr"))]
use core::{num::NonZeroU32, time::Duration};
#[cfg(all(any(feature = "std", feature = "alloc"), target_has_atomic = "ptr"))]
use std::{boxed::Box, collections::VecDeque, sync::Arc, vec::Vec};

#[cfg(all(any(feature = "std", feature = "alloc"), target_has_atomic = "ptr"))]
use bytes_1::Bytes;
#[cfg(all(any(feature = "std", feature = "alloc"), target_has_atomic = "ptr"))]
use graphql_proto::session::{FieldError, OpId, ResolveToken, SessionLimits, SourceEnd};

#[cfg(all(any(feature = "std", feature = "alloc"), target_has_atomic = "ptr"))]
use crate::{
  Action, App, Authorized, Denial, DownloadError, EndReason, Event, ExchangeId, Handler, Instant,
  Now, Options, PartId, Representation, SchemaSet, SpoolError, StaleKind, Ticket, UploadId,
  binding::{AuthRefused, Ops, authenticated},
  connection::{
    input::InputBuffer,
    outlive::Outliving,
    phase::Phase,
    timers::{Clock, Timers},
    transmit::{Advance, TxQueue},
    turn::Faults,
    waits::Bound,
  },
  fulmar::{build::Protos, respond::RespondError},
  http::{Http, Rest, encode::Scratch, op::Note},
  ws::close::Code,
};

#[cfg(all(any(feature = "std", feature = "alloc"), target_has_atomic = "ptr"))]
pub(crate) mod input;
#[cfg(all(
  feature = "assert-contracts",
  any(feature = "std", feature = "alloc"),
  target_has_atomic = "ptr"
))]
mod invariants;
#[cfg(all(any(feature = "std", feature = "alloc"), target_has_atomic = "ptr"))]
pub(crate) mod outlive;
#[cfg(all(any(feature = "std", feature = "alloc"), target_has_atomic = "ptr"))]
pub(crate) mod phase;
#[cfg(all(any(feature = "std", feature = "alloc"), target_has_atomic = "ptr"))]
pub(crate) mod timers;
pub(crate) mod transmit;
#[cfg(all(any(feature = "std", feature = "alloc"), target_has_atomic = "ptr"))]
mod turn;
#[cfg(all(any(feature = "std", feature = "alloc"), target_has_atomic = "ptr"))]
pub(crate) mod waits;

pub use transmit::{Splice, Transmit};

/// The transport's close level, polled by the driver after every call.
///
/// It speaks of the transport alone. A mutation can still run when that is over: the connection's
/// `is_finished` says when nothing does.
///
/// It only moves forward, in the order the variants stand in. [`Closed`](Self::Closed) and
/// [`Abort`](Self::Abort) are two ends of one rank.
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
  /// The transport is over. Close it without writing further octets.
  Closed,
  /// A close-delimited body ended mid-stream; drop the transport abortively (TCP reset, and under
  /// TLS without `close_notify`) so the client does not read a truncated body as complete.
  Abort,
}

#[cfg(all(any(feature = "std", feature = "alloc"), target_has_atomic = "ptr"))]
impl TransportState {
  /// How far closed this level is.
  const fn rank(self) -> u8 {
    match self {
      Self::Open => 0,
      Self::Draining => 1,
      Self::Lingering => 2,
      Self::CloseAfterFlush => 3,
      Self::Closed | Self::Abort => 4,
    }
  }
}

/// The server's side of one connection, as a state machine without I/O.
///
/// The driver owns the socket and the clock. It reports what happened through the `handle_*`
/// calls, and after each of them it does what the connection then asks for:
///
/// 1. call [`poll_resolve`](Self::poll_resolve) while [`wants_poll`](Self::wants_poll) says so, and
///    take every [`poll_action`](Self::poll_action) and [`poll_event`](Self::poll_event);
/// 2. write what [`transmit`](Self::transmit) lends, and report it with
///    [`handle_transmitted`](Self::handle_transmitted) or [`handle_spliced`](Self::handle_spliced);
/// 3. follow [`transport`](Self::transport);
/// 4. read into [`read_buffer`](Self::read_buffer) when it lends one, and report it with
///    [`handle_read`](Self::handle_read), or with [`handle_eof`](Self::handle_eof) at the end;
/// 5. call [`handle_timeout`](Self::handle_timeout) when [`poll_timeout`](Self::poll_timeout) says;
/// 6. drop the connection once [`is_finished`](Self::is_finished) says so.
///
/// A driver that was late reports what the socket has before any other call: each call judges the
/// deadlines by its own time, and the connection cannot know what waits to be read.
///
/// A report that cannot be true, such as more octets than were lent, is a defect of the driver. It
/// is refused, and raises [`Event::Stale`] with [`StaleKind::Contract`]. With the `assert-contracts`
/// feature it panics instead. One about an answer or a file changes nothing. One about the
/// transport's octets, which is [`handle_read`](Self::handle_read),
/// [`handle_transmitted`](Self::handle_transmitted) or [`handle_spliced`](Self::handle_spliced),
/// cuts the connection: octets are missing from a stream then, or stand in it twice, and one
/// request could be read out of another.
///
/// Another call can cut the connection while the driver writes. At [`TransportState::Closed`] and
/// [`TransportState::Abort`] a report of octets is dropped, and raises nothing.
///
/// # What it asks of the application
///
/// Each request is a question first: [`Action::Authenticate`] asks who sent it, and none of its
/// content is read before [`handle_authenticated`](Self::handle_authenticated) answers. Its
/// operation then runs under that principal, through the [`Handler`] that `poll_resolve` is given,
/// and [`Action::OpEnded`] says when and why it ended. What it adds to the headers of its response
/// it adds through its context, and the driver has no part in that.
///
/// A request can turn the connection into a WebSocket that speaks graphql-transport-ws. It is asked
/// about once, when the client's `connection_init` arrives, and all its operations run under that
/// one principal.
///
/// A request can come as a multipart form with files. Its operation starts before they have come,
/// and each `null` that the form maps is an [`UploadId`]. [`Action::UploadStart`],
/// [`Action::UploadData`] and [`Action::UploadEnd`] say what comes of one, as far as its reader
/// asks with [`handle_upload_demand`](Self::handle_upload_demand).
///
/// The files come one behind the other, and resolvers can read them in any order. So a file that
/// nobody asks for within `upload_wait_spool`, or that several readers have, goes to a spool of the
/// driver's ([`Action::SpoolOpen`]), and [`Action::UploadReplay`] serves it from there. A body that
/// goes wrong once its operation runs fails the files that had not come whole, and no other.
///
/// A status says why an exchange ended, and never how far a mutation got. Only a result says that
/// it was applied. A 400, a 403 or a 500 can each follow one that ran, in part or whole, and
/// [`Action::OpEnded`] says how that ended.
///
/// Under the [`Options`]' download prefix it serves files: [`Action::OpenDownload`] asks for one
/// once its request is authenticated, and [`Action::ReadDownload`] for its octets.
///
/// An answer that comes too late is ignored, and raises [`Event::Stale`]. A [`ResolveToken`] or an
/// [`OpId`] of another connection panics, in every build.
///
/// # When the transport is over first
///
/// At [`TransportState::Closed`] and [`TransportState::Abort`], and once everything is written at
/// [`TransportState::CloseAfterFlush`], the driver closes its socket at once. A mutation that has
/// begun can still run then, and [`is_finished`](Self::is_finished) is false for as long. Until it
/// is true the driver goes on with everything but the transport: steps 1 and 5, the application's
/// answers, [`handle_revoke`](Self::handle_revoke) and [`shutdown`](Self::shutdown).
#[cfg(all(any(feature = "std", feature = "alloc"), target_has_atomic = "ptr"))]
pub struct Connection<A: App> {
  pub(crate) options: Arc<Options>,
  /// `None` is a connection over the server's limit, which refuses every request.
  pub(crate) schemas: Option<Arc<SchemaSet>>,
  pub(crate) protos: Protos,
  pub(crate) clock: Clock,
  /// The faults the clock showed at the last call.
  faults: Faults,
  pub(crate) input: InputBuffer,
  /// Octets ever reported read.
  read: u64,
  /// The client's side has ended.
  pub(crate) eof: bool,
  pub(crate) tx: TxQueue,
  timers: Timers,
  level: TransportState,
  /// When a shutdown ends whatever still runs.
  closes_at: Option<Instant>,
  pub(crate) phase: Phase<A>,
  /// The mutations whose client is gone. What they were part of has ended.
  pub(crate) outliving: Option<Outliving>,
  pub(crate) ops: Ops<A>,
  /// Why each operation ended whose end the session has not said yet. Empty between two calls.
  pub(crate) notes: Vec<Note>,
  /// The operations whose source is to be asked for an event, once there is room for its result.
  pub(crate) demands: VecDeque<OpId>,
  /// Where a result is written before any of it is queued.
  pub(crate) scratch: Scratch,
  /// What the parser of the last form worked in, for the next one.
  pub(crate) form_scratch: Option<Box<[u8]>>,
  pub(crate) actions: VecDeque<Action<A>>,
  pub(crate) events: VecDeque<Event>,
  #[cfg(feature = "assert-contracts")]
  pub(crate) records: invariants::Records,
}

#[cfg(all(any(feature = "std", feature = "alloc"), target_has_atomic = "ptr"))]
impl<A: App> Connection<A> {
  /// A new connection, which serves the classes of `schemas` under `options`.
  pub fn new(options: Arc<Options>, schemas: Arc<SchemaSet>, now: Now) -> Self {
    Self::build(options, Some(schemas), Ops::new(ONE_OPERATION), now)
  }

  /// A connection over the server's limit: every request is answered 503 and the connection closes.
  ///
  /// It keeps every timer of [`Options`], so a driver that wants to be rid of it sooner gives it
  /// shorter ones.
  pub fn refusing(options: Arc<Options>, now: Now) -> Self {
    Self::build(options, None, Ops::new(ONE_OPERATION), now)
  }

  fn build(options: Arc<Options>, schemas: Option<Arc<SchemaSet>>, ops: Ops<A>, now: Now) -> Self {
    let protos = Protos::new(&options);
    let mut connection = Self {
      schemas,
      clock: Clock::new(now),
      faults: Faults::default(),
      input: InputBuffer::new(options.input_buffer_max()),
      read: 0,
      eof: false,
      tx: TxQueue::new(options.transmit_high_water()),
      timers: Timers::new(),
      level: TransportState::Open,
      closes_at: None,
      phase: Phase::Http(Http::new(protos.h1())),
      outliving: None,
      protos,
      ops,
      notes: Vec::new(),
      demands: VecDeque::new(),
      scratch: Scratch::new(options.response_bytes_max()),
      form_scratch: None,
      actions: VecDeque::new(),
      events: VecDeque::new(),
      #[cfg(feature = "assert-contracts")]
      records: invariants::Records::default(),
      options,
    };
    // The client's time to send its first request runs from here.
    connection.turn(now, |_| {});
    connection
  }

  /// Where to read the client's next octets into, or `None` while none are wanted.
  ///
  /// It is `None` for good after [`handle_eof`](Self::handle_eof), and once the connection will
  /// read no more. Otherwise a call that reports progress can open it again.
  pub fn read_buffer(&mut self) -> Option<&mut [u8]> {
    if !self.offers() {
      return None;
    }
    let starved = self.is_starved();
    self.input.read_buffer(starved)
  }

  /// Whether [`read_buffer`](Self::read_buffer) lends a slice now. A driver asks it after its other
  /// calls, any of which can make room, before it waits for its socket.
  #[must_use]
  pub fn wants_read(&self) -> bool {
    self.offers() && self.input.has_room(self.is_starved())
  }

  /// Whether nothing comes of what is buffered until more arrives.
  fn is_starved(&self) -> bool {
    matches!(self.phase.http().map(Http::rest), Some(Rest::Starved))
  }

  /// Whether more of the client's octets are wanted, if there is room for them.
  fn offers(&self) -> bool {
    let reads = matches!(self.level, TransportState::Lingering)
      || match &self.phase {
        Phase::Http(http) => !matches!(http.rest(), Rest::Over),
        Phase::WebSocket(_) | Phase::Switching => self.is_reading(),
      };
    reads && !self.eof
  }

  /// Reports that `n` octets were read into the front of what [`read_buffer`](Self::read_buffer)
  /// lent, with no other call into the connection between the two. A call between them takes the
  /// buffer back, and the octets in it are lost.
  pub fn handle_read(&mut self, now: Now, n: usize) {
    self.turn(now, |connection| {
      connection.take_octets(|connection| {
        let possible = n == 0 || !connection.eof;
        if !possible || connection.input.commit_read(n).is_err() {
          return false;
        }
        let octets = u64::try_from(n).unwrap_or(u64::MAX);
        connection.read = connection.read.saturating_add(octets);
        if matches!(connection.level, TransportState::Lingering) {
          connection.input.clear();
        }
        true
      });
    });
  }

  /// Reports that the client's side has ended: it will send nothing more. It may still read, so
  /// what is owed is still written.
  ///
  /// Nobody can tell it from a client that has gone, though. So an operation that runs has
  /// `abandoned_timeout` from here on. An event stream ends at once, unless it is a mutation's that
  /// has begun.
  pub fn handle_eof(&mut self, now: Now) {
    self.turn(now, |connection| {
      connection.eof = true;
      // The answer may still be queued, so this is not the end of the connection yet.
      if matches!(connection.level, TransportState::Lingering) {
        connection.raise(TransportState::CloseAfterFlush);
      }
    });
  }

  /// Reports that the first `n` octets of the [`Transmit::Bytes`] that [`transmit`](Self::transmit)
  /// lent were written.
  pub fn handle_transmitted(&mut self, now: Now, n: usize) {
    self.turn(now, |connection| {
      connection
        .take_octets(|connection| n == 0 || connection.tx.advance(Advance::Bytes(n)).is_ok());
    });
  }

  /// Reports that the first `n` octets of the [`Transmit::Splice`] that
  /// [`transmit`](Self::transmit) named were written.
  ///
  /// The file stays open until the report that its last octet was. A driver that finds it shorter
  /// than it was said to be calls [`handle_download_ended`](Self::handle_download_ended) with an
  /// error.
  pub fn handle_spliced(&mut self, now: Now, n: u64) {
    self.turn(now, |connection| {
      connection.take_octets(|connection| {
        if n == 0 {
          return true;
        }
        let advanced = connection.tx.advance(Advance::Splice(n));
        if advanced == Ok(true) {
          connection.piece_written();
        }
        advanced.is_ok()
      });
    });
  }

  /// Reports the time alone. Due at every instant that [`poll_timeout`](Self::poll_timeout) names.
  pub fn handle_timeout(&mut self, now: Now) {
    self.turn(now, |_| {});
  }

  /// Takes the application's answer to [`Action::Authenticate`]: who sent the request, or why it is
  /// refused.
  ///
  /// `ticket` is the one the action carried. An answer to a question that is not open, whether it
  /// was answered or its exchange has ended, changes nothing and raises [`Event::Stale`] with
  /// [`StaleKind::Ticket`].
  pub fn handle_authenticated(
    &mut self,
    now: Now,
    ticket: Ticket,
    answer: Result<Authorized<A::Principal>, Denial>,
  ) {
    self.turn(now, |connection| {
      let now = connection.clock.now();
      let Some(pending) = connection.take_question() else {
        connection.stale_answer(None);
        return;
      };
      match authenticated(pending, ticket, answer, now) {
        Ok(who) => connection.authorize(who),
        Err(AuthRefused::Denied(denial)) => connection.deny(&denial, EndReason::Closed, false),
        Err(AuthRefused::Stale(pending)) => connection.stale_answer(Some(pending)),
      }
    });
  }

  /// Withdraws the principal that answers, or answered, `ticket`.
  ///
  /// The request it was asked about is answered `403 Forbidden`, and a question that is still open
  /// is spent: the application's answer to it is stale when it comes. A mutation that has begun is
  /// not cut in half. It runs on, for `drain_timeout` at most.
  ///
  /// A download whose head was not sent is answered the same, and one that is under way is cut.
  ///
  /// A WebSocket is closed with 4403, and what runs on it ends without a word. Only the mutations
  /// that have begun are finished first, and nothing new starts meanwhile.
  ///
  /// Raises [`Event::Revoked`] with `reason`, which is never written to the client, or
  /// [`Event::Stale`] with [`StaleKind::Ticket`] where the ticket names nothing any more. That is
  /// so too where only a mutation is left that outlives its client: it has its time, and a
  /// revocation does not change it. A WebSocket that closes over the principal already raises
  /// neither.
  pub fn handle_revoke(&mut self, now: Now, ticket: Ticket, reason: &'static str) {
    self.turn(now, |connection| connection.revoke(ticket, reason));
  }

  /// Finishes what runs, and closes. No other request is read. A WebSocket is closed with 1001 once
  /// the mutations that have begun on it are finished, and everything else on it ends.
  ///
  /// `grace` after `now` the connection is closed whatever still runs, and with a zero `grace` at
  /// once. A mutation that outlives its client ends then too. A second call may bring that nearer
  /// and never puts it off.
  pub fn shutdown(&mut self, now: Now, grace: Duration) {
    self.turn(now, |connection| {
      connection.raise(TransportState::Draining);
      if let Some(http) = connection.phase.http_mut() {
        http.close();
      }
      connection.drain(Code::GOING_AWAY, EndReason::Closed);
      match Bound::after(grace, connection.clock.mono()) {
        Bound::AtOnce => connection.end_everything(),
        Bound::At(at) => {
          let nearest = connection.closes_at.map_or(at, |earlier| earlier.min(at));
          connection.closes_at = Some(nearest);
        }
        Bound::Never => {}
      }
    });
  }

  /// Reports that the transport failed. Nothing more is read or written, and what runs ends, but
  /// for a mutation that has begun: it outlives its client, as [`is_finished`](Self::is_finished)
  /// says.
  ///
  /// It is the last report of the transport. The application's answers and the time are reported
  /// for as long as something runs.
  pub fn handle_reset(&mut self, now: Now) {
    self.turn(now, |connection| connection.cut_as(EndReason::Reset));
  }

  /// Runs what is ready: opens an operation whose request was read, lends `handler` at most
  /// `budget` fields to resolve, and queues the results that are complete.
  ///
  /// Returns how many fields it lent. When that is `budget` there may be more.
  pub fn poll_resolve<H: Handler<A>>(&mut self, now: Now, handler: &mut H, budget: usize) -> usize {
    self.turn(now, |_| {});
    if self.is_reading() {
      self.open_ready(handler);
    }
    let lent = self.ops.poll_resolve(handler, budget);
    self.take_outputs();
    self.settle();
    lent
  }

  /// Whether [`poll_resolve`](Self::poll_resolve) has something to do. While it has not, only a
  /// `handle_*` call can change that.
  pub fn wants_poll(&self) -> bool {
    let answers = self.has_ready_operation() || self.ops.has_ready_output();
    self.ops.has_ready_work() || (self.takes_outputs() && answers)
  }

  /// Whether an output can be taken: there is room for what it says, or nobody hears of it.
  pub(crate) fn takes_outputs(&self) -> bool {
    self.outliving.is_some() || (self.is_reading() && self.tx.under_high_water())
  }

  /// Takes the value of a field that the handler deferred.
  pub fn handle_resolved(&mut self, now: Now, token: ResolveToken, value: A::Value) {
    self.turn(now, |connection| {
      connection.check_running(token.op());
      connection.ops.handle_resolved(token, value);
    });
  }

  /// Takes the error of a field that the handler deferred.
  pub fn handle_field_error(&mut self, now: Now, token: ResolveToken, error: FieldError<A::Value>) {
    self.turn(now, |connection| {
      connection.check_running(token.op());
      connection.ops.handle_field_error(token, error);
    });
  }

  /// Takes the outcome of opening a subscription's source that the handler deferred.
  pub fn handle_source_opened(
    &mut self,
    now: Now,
    op: OpId,
    result: Result<(), FieldError<A::Value>>,
  ) {
    self.turn(now, |connection| {
      connection.check_running(op);
      connection.ops.handle_source_opened(op, result);
    });
  }

  /// Takes one event of a subscription's source.
  pub fn handle_source_event(&mut self, now: Now, op: OpId, value: A::Value) {
    self.turn(now, |connection| {
      connection.check_running(op);
      connection.withdraw_demand(op);
      connection.ops.handle_source_event(op, value);
    });
  }

  /// Takes the end of a subscription's source.
  pub fn handle_source_ended(&mut self, now: Now, op: OpId, end: SourceEnd<A::Value>) {
    self.turn(now, |connection| {
      connection.check_running(op);
      connection.withdraw_demand(op);
      connection.ops.handle_source_ended(op, end);
    });
  }

  /// Takes the demand of the reader of `upload` for `credit` more octets.
  ///
  /// Demands add up, to at most `upload_credit_max`. The octets come in [`Action::UploadData`] as
  /// they arrive, and at most 73 more than were asked for: that many can look like the end of a
  /// file until the octet behind them comes. A file that is spooled takes no account of demands,
  /// and is replayed whole.
  ///
  /// A demand can come before the file does. After the end of the upload it changes nothing, and
  /// once the request is over it raises [`Event::Stale`] with [`StaleKind::Upload`].
  pub fn handle_upload_demand(&mut self, now: Now, upload: UploadId, credit: NonZeroU32) {
    self.turn(now, |connection| connection.upload_demanded(upload, credit));
  }

  /// Reports that the reader of `upload` lets go of it: nothing more is said of it, its end
  /// included. A file that nobody reads any more is dropped as it comes, and its spool is
  /// discarded. So a reader that was given an [`Action::UploadReplay`] reports this when it is
  /// done.
  ///
  /// After the end of the upload it changes nothing, and once the request is over it raises
  /// [`Event::Stale`] with [`StaleKind::Upload`].
  pub fn handle_upload_released(&mut self, now: Now, upload: UploadId) {
    self.turn(now, |connection| connection.upload_released(upload));
  }

  /// Reports that `n` more octets of what [`Action::SpoolWrite`] gave for `part` are written.
  ///
  /// The file is replayed to its readers once all of it is, so nothing may be reported that could
  /// still be lost to them. More octets than were given are a mistake of the driver's. A report for
  /// a spool that was discarded changes nothing, and raises [`Event::Stale`] with
  /// [`StaleKind::Spool`].
  pub fn handle_spool_written(&mut self, now: Now, part: PartId, n: u64) {
    self.turn(now, |connection| connection.spool_written(part, n));
  }

  /// Reports that `part` could not be spooled, and why.
  ///
  /// Its readers are told, and its spool is discarded. The operation runs on.
  pub fn handle_spool_failed(&mut self, now: Now, part: PartId, error: SpoolError) {
    self.turn(now, |connection| connection.spool_lost(part, error));
  }

  /// Takes the answer to [`Action::OpenDownload`]: what the application opened for `exchange`, or
  /// why it did not.
  ///
  /// What it opened is released with one [`Action::CloseDownload`], whatever becomes of the
  /// exchange. So an answer that comes after the exchange has ended is told to release it again,
  /// beside [`Event::Stale`] with [`StaleKind::Download`].
  pub fn handle_download_opened(
    &mut self,
    now: Now,
    exchange: ExchangeId,
    result: Result<Representation, DownloadError>,
  ) {
    self.turn(now, |connection| {
      connection.download_opened(exchange, result)
    });
  }

  /// Takes the answer to [`Action::ReadDownload`]: the octets from the offset it named on, at least
  /// one and at most as many as it asked for.
  ///
  /// None, or too many, cut the connection: the client was promised something else.
  pub fn handle_download_data(&mut self, now: Now, exchange: ExchangeId, data: Bytes) {
    self.turn(now, |connection| connection.download_data(exchange, &data));
  }

  /// Takes the end of what the application opened for `exchange`.
  ///
  /// `Ok` answers a [`Action::ReadDownload`] of a file whose length was not known. The end of any
  /// other is known without it. An error ends every file, at any time, one that is spliced
  /// included, and cuts the connection.
  pub fn handle_download_ended(
    &mut self,
    now: Now,
    exchange: ExchangeId,
    result: Result<(), DownloadError>,
  ) {
    self.turn(now, |connection| {
      connection.download_ended(exchange, result)
    });
  }

  /// What to write next.
  pub fn transmit(&self) -> Transmit<'_> {
    self.tx.head()
  }

  /// When to call [`handle_timeout`](Self::handle_timeout), unless another call comes first.
  ///
  /// On a WebSocket the instant may have passed already. One
  /// [`handle_timeout`](Self::handle_timeout) at the clock's own time moves it on.
  pub fn poll_timeout(&self) -> Option<Instant> {
    match (self.timers.next(), self.socket_timeout()) {
      (Some(own), Some(socket)) => Some(own.min(socket)),
      (own, socket) => own.or(socket),
    }
  }

  /// The next thing the driver has to do for the connection.
  pub fn poll_action(&mut self) -> Option<Action<A>> {
    self.actions.pop_front()
  }

  /// The next notice, for logs and metrics.
  pub fn poll_event(&mut self) -> Option<Event> {
    self.events.pop_front()
  }

  /// What to do with the transport.
  ///
  /// The transport is over at [`Closed`](TransportState::Closed) and
  /// [`Abort`](TransportState::Abort), and at
  /// [`CloseAfterFlush`](TransportState::CloseAfterFlush) once [`transmit`](Self::transmit) is
  /// empty. The connection can still have something to do then: see
  /// [`is_finished`](Self::is_finished).
  pub fn transport(&self) -> TransportState {
    self.level
  }

  /// Whether the connection still reads requests and answers them.
  pub(crate) fn is_reading(&self) -> bool {
    matches!(self.level, TransportState::Open | TransportState::Draining)
  }

  /// Whether the connection is over: its transport is, and nothing runs any more. A driver keeps
  /// the connection until then, and takes what [`poll_action`](Self::poll_action) and
  /// [`poll_event`](Self::poll_event) still hold before it drops it.
  ///
  /// The transport can be over first. A mutation that has begun runs to its result although its
  /// client is gone: its root fields run one after another, and one that is cut leaves half of its
  /// writes behind. It can still read the files that had come whole. It has `drain_timeout` for
  /// that, or what is left of a time it had been given or of a shutdown's grace.
  ///
  /// It has begun once [`poll_resolve`](Self::poll_resolve) has opened it. One that is read together
  /// with its client's Close, or whose client goes before that call, never starts, and leaves no
  /// write behind.
  ///
  /// No event says that a mutation outlives its client. A driver sees it here: the
  /// [`transport`](Self::transport) is over, and this is still false. The mutation's
  /// [`Action::OpEnded`] then says how it ended, in the words of one whose client is there.
  ///
  /// Dropped earlier, a connection ends what runs where it stands, and says nothing of it. A driver
  /// that cannot wait calls [`shutdown`](Self::shutdown) with a zero `grace` first, and every
  /// operation ends in that call.
  #[must_use]
  pub fn is_finished(&self) -> bool {
    self.is_closed() && self.outliving.is_none()
  }

  /// Whether nothing more is read or written.
  fn is_closed(&self) -> bool {
    match self.level {
      TransportState::Closed | TransportState::Abort => true,
      TransportState::CloseAfterFlush => self.tx.is_empty(),
      TransportState::Open | TransportState::Draining | TransportState::Lingering => false,
    }
  }

  /// Whether a shutdown has begun, and something still runs.
  pub(crate) fn is_draining(&self) -> bool {
    matches!(self.level, TransportState::Draining)
  }

  /// Moves the level forward to `level`. One that is not further leaves it where it is.
  pub(crate) fn raise(&mut self, level: TransportState) {
    if level.rank() > self.level.rank() {
      self.level = level;
      #[cfg(feature = "assert-contracts")]
      self.records.reached(level);
    }
  }

  /// Ends the transport and writes nothing more. An operation that runs ends with it, but for a
  /// mutation that has begun.
  pub(crate) fn cut(&mut self) {
    self.cut_as(EndReason::Closed);
  }

  /// Ends the transport, and with it everything that runs. A shutdown alone calls this, when its
  /// grace is over: what is spared past that would end with the process.
  fn end_everything(&mut self) {
    self.cut();
    self.end_outliving(EndReason::Closed);
  }

  /// Cuts the connection. A mutation that has begun outlives it, and anything else that runs ends
  /// as `why`.
  ///
  /// A client can tell from the framing that its response was cut, unless the response ends with
  /// the connection. Then the transport itself has to say so, by a reset.
  fn cut_as(&mut self, why: EndReason) {
    let written = self.tx.is_empty();
    let passes_for_whole = self
      .phase
      .http()
      .is_some_and(|http| http.would_pass_for_whole(written));
    self.leave_sparing(why);
    self.cut_socket(why);
    self.tx.clear();
    // Nothing is read again, and a mutation can keep the connection for a while. So its octets go.
    self.input = InputBuffer::new(self.options.input_buffer_max());
    self.end_http();
    self.raise(if passes_for_whole {
      TransportState::Abort
    } else {
      TransportState::Closed
    });
  }

  /// Takes a report of octets that crossed the transport. `report` applies it, and answers whether
  /// it can be true.
  ///
  /// One that cannot be cuts the connection: from there on nobody knows what stands in the stream.
  /// One that comes behind a cut is no mistake. The driver was writing when another call cut the
  /// connection, and what it wrote is not queued any more.
  fn take_octets(&mut self, report: impl FnOnce(&mut Self) -> bool) {
    if matches!(self.level, TransportState::Closed | TransportState::Abort) {
      return;
    }
    let holds = report(self);
    if !self.taken(holds) {
      self.cut();
    }
  }

  /// Takes what a driver reported, or refuses it when it cannot be true.
  pub(crate) fn taken(&mut self, holds: bool) -> bool {
    #[cfg(feature = "assert-contracts")]
    assert!(
      holds,
      "the driver reported what the connection never offered"
    );
    if !holds {
      self.events.push_back(Event::Stale {
        what: StaleKind::Contract,
      });
    }
    holds
  }

  /// Passes on whether `holds`, which only a defect of this crate makes false. The connection is
  /// then cut, since nobody can say what the client would read.
  pub(crate) fn sound(&mut self, holds: bool) -> bool {
    #[cfg(feature = "assert-contracts")]
    assert!(holds, "the connection broke a rule of its own");
    if !holds {
      self.cut();
    }
    holds
  }

  /// Queues what `write` writes as one item, and answers whether it did.
  pub(crate) fn queue(
    &mut self,
    write: impl FnOnce(&mut Self) -> Result<(), RespondError>,
  ) -> bool {
    #[cfg(feature = "assert-contracts")]
    let before = self.tx.queued();
    let written = write(self).is_ok();
    #[cfg(feature = "assert-contracts")]
    self.records.item(self.tx.queued().saturating_sub(before));
    self.sound(written)
  }
}

/// An HTTP exchange runs one operation at a time. A WebSocket admits what its principal's class
/// allows once the principal is known.
#[cfg(all(any(feature = "std", feature = "alloc"), target_has_atomic = "ptr"))]
const ONE_OPERATION: SessionLimits = SessionLimits::new(1);

#[cfg(all(test, feature = "std"))]
mod tests;
