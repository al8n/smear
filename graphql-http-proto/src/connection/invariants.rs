//! What must be true of a connection after every call, checked under `assert-contracts`.

use super::{Connection, TransportState, outlive::Outliving};
use crate::{
  App,
  http::{
    Hold, Http, Rest,
    exchange::{Exchange, Stage},
    upload::FormSide,
  },
  ws::socket::Socket,
};

/// The length of `HTTP/1.1 100 \r\n\r\n`, which may stand between what was queued before a request
/// and its answer.
const INVITATION: u64 = 17;

/// The length of `0\r\n\r\n`, which ends a stream whatever the mark says.
const LAST_CHUNK: u64 = 5;

/// What websocket-proto may have queued by itself: 19 frames of at most 127 octets.
const FRAMES: u64 = 2_413;

/// What the checks remember.
#[derive(Clone, Copy, PartialEq, Eq, Debug, Default)]
pub(crate) struct Records {
  /// The rank of the furthest level reached.
  furthest: u8,
  /// How many octets were buffered when the pump stopped for want of more. `None` when it stopped
  /// for another reason.
  seen: Option<usize>,
  /// The size of the largest item ever queued.
  largest: u64,
}

impl Records {
  /// The connection reached `level`.
  pub(super) fn reached(&mut self, level: TransportState) {
    self.furthest = self.furthest.max(level.rank());
  }

  /// The pump stopped, starved over `seen` octets or for another reason.
  pub(crate) const fn stopped(&mut self, seen: Option<usize>) {
    self.seen = seen;
  }

  /// An item of `size` octets was queued.
  pub(super) fn item(&mut self, size: u64) {
    self.largest = self.largest.max(size);
  }
}

impl<A: App> Connection<A> {
  /// Checks what must be true of the connection after every call.
  ///
  /// The driver's tests call this after each call and before the next, which could settle what the
  /// last one forgot.
  ///
  /// # Panics
  ///
  /// When one of the rules is broken, which is a defect of this crate.
  #[cfg_attr(docsrs, doc(cfg(feature = "assert-contracts")))]
  pub fn assert_invariants(&self) {
    assert!(
      self.level.rank() >= self.records.furthest,
      "the close level went back to {:?}",
      self.level
    );
    let due = self.timers.assert_no_due(self.clock.mono());
    assert!(
      due.is_ok(),
      "a deadline that has passed is still armed: {due:?}"
    );
    match self.phase.http().map(Http::rest) {
      Some(Rest::Starved) => {
        assert!(
          self.records.seen == Some(self.input.len()),
          "it waits for octets and has not looked at all it holds: saw {:?} of {}",
          self.records.seen,
          self.input.len()
        );
        assert!(
          self
            .phase
            .exchange()
            .is_none_or(|exchange| exchange.tail() == 0),
          "it waits for octets, and its form has some that it did not read"
        );
      }
      Some(Rest::Held(hold)) => self.assert_held(hold),
      Some(Rest::Over) | None => {}
    }
    if let Some(socket) = self.phase.socket() {
      self.assert_socket(socket);
    }
    self.assert_operations();
    let most = u64::from(self.options.transmit_high_water().get())
      .saturating_add(INVITATION)
      .saturating_add(LAST_CHUNK)
      .saturating_add(if self.phase.socket().is_some() {
        FRAMES
      } else {
        0
      })
      .saturating_add(self.records.largest);
    let queued = u64::try_from(self.tx.bytes()).unwrap_or(u64::MAX);
    assert!(
      queued <= most,
      "{queued} octets are queued, more than the high-water mark and one item"
    );
    assert!(
      !(self.eof && self.offers()),
      "a buffer would be offered after the end of input"
    );
    let kept = self
      .phase
      .exchange()
      .is_some_and(|exchange| exchange.is_through() && exchange.bound().is_some());
    assert!(
      !kept,
      "an exchange that was answered still holds its principal"
    );
    let form = self
      .phase
      .exchange()
      .is_some_and(|exchange| exchange.is_through() && exchange.form().is_some());
    assert!(!form, "an exchange that was answered still reads its form");
    assert!(
      self.notes.is_empty(),
      "the end of an operation was noted and never came"
    );
    assert!(
      !self.leaves_octets(),
      "octets of a download could be asked for, and are not"
    );
    assert!(
      self.demands.is_empty() || !self.tx.under_high_water(),
      "a source waits to be asked for an event, and there is room for it"
    );
  }

  /// Checks that each operation the session has stands in one record, and that a connection that is
  /// finished has nothing left.
  fn assert_operations(&self) {
    let of_the_exchange = self.phase.exchange().is_some_and(|exchange| {
      matches!(exchange.stage, Stage::Ready { .. } | Stage::Running { .. })
    });
    let of_the_socket = self.phase.socket().map_or(0, Socket::operations);
    let outliving = self.outliving.as_ref().map_or(0, Outliving::count);
    let records = usize::from(of_the_exchange)
      .saturating_add(of_the_socket)
      .saturating_add(outliving);
    assert!(
      u32::try_from(records) == Ok(self.ops.live()),
      "the connection's records and the session's operations differ"
    );
    let in_flight = self.phase.exchange().and_then(Exchange::form);
    if let Some(files) = in_flight.and_then(FormSide::files) {
      files.assert_bounds();
    }
    if let Some(files) = self.outliving.as_ref().and_then(Outliving::files) {
      files.assert_bounds();
      assert!(outliving == 1, "files go along with one operation");
      assert!(
        files.are_whole(),
        "a file that did not come whole outlives its client"
      );
    }
    assert!(
      outliving == 0 || outliving == records,
      "something runs beside what outlives its client"
    );
    assert!(
      !self.is_finished() || records == 0,
      "a connection that is finished still has an operation"
    );
    assert!(
      !self.is_finished() || self.poll_timeout().is_none(),
      "a connection that is finished still waits for something"
    );
  }

  /// Checks that a socket has read what it could, and holds no more than it may of what it could
  /// not.
  fn assert_socket(&self, socket: &Socket<A>) {
    let unread = socket.unread();
    let has_room = self.is_reading() && self.tx.under_high_water();
    let waits = unread.waits || !self.input.is_empty() || self.eof;
    assert!(
      !(has_room && socket.has_drained(self.tx.written())),
      "a socket that owes nothing any more was not closed"
    );
    assert!(
      !(has_room && waits),
      "what the client sent waits, and there is room to answer it"
    );
    let most = [self.options.ws_feed_chunk(), self.options.ws_max_message()]
      .map(|octets| u64::from(octets.get()))
      .into_iter()
      .fold(0, u64::saturating_add);
    let held = u64::try_from(unread.octets).unwrap_or(u64::MAX);
    assert!(
      held <= most,
      "{held} octets of messages wait, more than one slice and one message"
    );
    let now = self.clock.mono();
    assert!(
      self.socket_timeout().is_none_or(|at| at > now),
      "a deadline of websocket-proto that has passed was not told"
    );
  }

  /// Checks that what holds the inbound side is still there, and that a call is still to come.
  fn assert_held(&self, hold: Hold) {
    let exchange = self.phase.exchange();
    match hold {
      Hold::Mark => assert!(
        !self.tx.under_high_water(),
        "it is held by the high-water mark, and transmit is under it"
      ),
      Hold::Body => assert!(
        exchange.is_some_and(|exchange| !exchange.pulls()),
        "it is held by its exchange's body side, which would take more"
      ),
      Hold::Answer => assert!(
        exchange.is_some_and(|exchange| !exchange.is_through()),
        "it is held for an answer that was given"
      ),
    }
    // What can still come is a report of what is written, a step of the application's, or a poll.
    if let Some(form) = exchange.and_then(Exchange::form) {
      assert!(
        form.is_owed(),
        "a form waits, and neither a time nor a report will end that"
      );
    }
    let owed = !self.tx.is_empty()
      || self.wants_poll()
      || exchange.is_some_and(|exchange| exchange.waits_for_the_application());
    assert!(
      owed,
      "it is held with nothing queued, and nobody owes it a call"
    );
  }
}
