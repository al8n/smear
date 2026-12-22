//! One connection of the server, and what it owns: its buffers, its timers and clock, and how far
//! its transport has closed.
//!
//! [`turn`] is the one way a public call moves a connection, and [`waits`] the one table of its
//! timers. What the connection reads and answers is [`crate::http`]'s.

#[cfg(all(any(feature = "std", feature = "alloc"), target_has_atomic = "ptr"))]
use std::{collections::VecDeque, sync::Arc};

#[cfg(all(any(feature = "std", feature = "alloc"), target_has_atomic = "ptr"))]
use graphql_proto::session::SessionLimits;

#[cfg(all(any(feature = "std", feature = "alloc"), target_has_atomic = "ptr"))]
use crate::{
  Action, App, Event, Instant, Now, Options, SchemaSet, StaleKind,
  binding::Ops,
  connection::{
    input::InputBuffer,
    timers::{Clock, Timers},
    transmit::{Advance, TxQueue},
    turn::Faults,
  },
  fulmar::{build::Protos, respond::RespondError},
  http::{Http, Rest},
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
pub(crate) mod timers;
pub(crate) mod transmit;
#[cfg(all(any(feature = "std", feature = "alloc"), target_has_atomic = "ptr"))]
mod turn;
#[cfg(all(any(feature = "std", feature = "alloc"), target_has_atomic = "ptr"))]
mod waits;

pub use transmit::{Splice, Transmit};

/// The transport's close level, polled by the driver after every call.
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
  /// The connection is finished; close the transport without writing further bytes.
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
/// 1. take every [`poll_action`](Self::poll_action) and [`poll_event`](Self::poll_event);
/// 2. write what [`transmit`](Self::transmit) lends, and report it with
///    [`handle_transmitted`](Self::handle_transmitted) or [`handle_spliced`](Self::handle_spliced);
/// 3. follow [`transport`](Self::transport);
/// 4. read into [`read_buffer`](Self::read_buffer) when it lends one, and report it with
///    [`handle_read`](Self::handle_read), or with [`handle_eof`](Self::handle_eof) at the end;
/// 5. call [`handle_timeout`](Self::handle_timeout) when [`poll_timeout`](Self::poll_timeout) says.
///
/// A report that cannot be true, such as more octets than were lent, is a defect of the driver. It
/// is refused, changes nothing and raises [`Event::Stale`] with [`StaleKind::Contract`]. With the
/// `assert-contracts` feature it panics instead.
///
/// So far the connection answers what a request's head alone decides. A request it would run is
/// answered `501 Not Implemented`.
#[cfg(all(any(feature = "std", feature = "alloc"), target_has_atomic = "ptr"))]
pub struct Connection<A: App> {
  pub(crate) options: Arc<Options>,
  /// `None` is a connection over the server's limit, which refuses every request.
  pub(crate) schemas: Option<Arc<SchemaSet>>,
  #[allow(dead_code, reason = "builds the WebSocket's half after an upgrade")]
  protos: Protos,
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
  pub(crate) http: Http,
  #[allow(dead_code, reason = "read once a request is handed to the application")]
  ops: Ops<A>,
  actions: VecDeque<Action<A>>,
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
      http: Http::new(protos.h1()),
      protos,
      ops,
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
    let starved = matches!(self.http.rest(), Rest::Starved);
    self.input.read_buffer(starved)
  }

  /// Whether more of the client's octets are wanted, if there is room for them.
  fn offers(&self) -> bool {
    let reads =
      matches!(self.level, TransportState::Lingering) || !matches!(self.http.rest(), Rest::Over);
    reads && !self.eof
  }

  /// Reports that `n` octets were read into the front of what [`read_buffer`](Self::read_buffer)
  /// lent, with no other call into the connection between the two.
  pub fn handle_read(&mut self, now: Now, n: usize) {
    self.turn(now, |connection| {
      let possible = n == 0 || !connection.eof;
      let holds = possible && connection.input.commit_read(n).is_ok();
      if !connection.taken(holds) {
        return;
      }
      let octets = u64::try_from(n).unwrap_or(u64::MAX);
      connection.read = connection.read.saturating_add(octets);
      if matches!(connection.level, TransportState::Lingering) {
        connection.input.clear();
      }
    });
  }

  /// Reports that the client's side has ended: it will send nothing more. It may still read, so
  /// what is owed is still written.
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
      let holds = n == 0 || connection.tx.advance(Advance::Bytes(n)).is_ok();
      connection.taken(holds);
    });
  }

  /// Reports that the first `n` octets of the [`Transmit::Splice`] that
  /// [`transmit`](Self::transmit) named were written.
  pub fn handle_spliced(&mut self, now: Now, n: u64) {
    self.turn(now, |connection| {
      let holds = n == 0 || connection.tx.advance(Advance::Splice(n)).is_ok();
      connection.taken(holds);
    });
  }

  /// Reports the time alone. Due at every instant that [`poll_timeout`](Self::poll_timeout) names.
  pub fn handle_timeout(&mut self, now: Now) {
    self.turn(now, |_| {});
  }

  /// What to write next.
  pub fn transmit(&self) -> Transmit<'_> {
    self.tx.head()
  }

  /// When to call [`handle_timeout`](Self::handle_timeout), unless another call comes first.
  pub fn poll_timeout(&self) -> Option<Instant> {
    self.timers.next()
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
  /// The connection is finished at [`Closed`](TransportState::Closed) and
  /// [`Abort`](TransportState::Abort), and at
  /// [`CloseAfterFlush`](TransportState::CloseAfterFlush) once [`transmit`](Self::transmit) is
  /// empty.
  pub fn transport(&self) -> TransportState {
    self.level
  }

  /// Moves the level forward to `level`. One that is not further leaves it where it is.
  pub(crate) fn raise(&mut self, level: TransportState) {
    if level.rank() > self.level.rank() {
      self.level = level;
      #[cfg(feature = "assert-contracts")]
      self.records.reached(level);
    }
  }

  /// Ends the connection and writes nothing more.
  pub(crate) fn cut(&mut self) {
    self.tx.clear();
    self.input.clear();
    self.http.end();
    self.raise(TransportState::Closed);
  }

  /// Takes what a driver reported, or refuses it when it cannot be true.
  fn taken(&mut self, holds: bool) -> bool {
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
