//! What a socket finishes before it closes.
//!
//! The root fields of a mutation run one after another, so one that is cut leaves half of its
//! writes behind. A graphql-ws client retries after a 4403 or a 1001, and would send it again. So a
//! mutation that has begun runs to its result, and its result is written out before the Close is
//! queued.

use core::mem;

use crate::{
  App, Connection, EndReason, TransportState,
  connection::{phase::Phase, waits::Bound},
  http::{encode, op::unopened},
  ws::{
    close::Code,
    socket::{Drain, Socket, State},
  },
};

/// Said to the client of a mutation that did not finish in time.
const CUT: &str = "operation cut: credential revoked or expired";

impl<A: App> Socket<A> {
  /// Whether the socket must still wait before it closes: a mutation that has begun runs, or the
  /// last message of one was not written out. `written` counts the octets the driver has written.
  ///
  /// Whether one runs is not enough. Behind a Close that is queued too early the client's time to
  /// answer it runs, and could end while a large result is still being written.
  fn owes(&self, written: u64) -> bool {
    written < self.last_told || self.mutations().next().is_some()
  }

  /// Whether the socket drains, and owes nothing any more.
  pub(crate) fn has_drained(&self, written: u64) -> bool {
    self.drain().is_some() && !self.owes(written)
  }

  /// Whether the socket drains because its credential ended, for good and with its bound set.
  pub(crate) fn drains_for_its_credential(&self) -> bool {
    self
      .drain()
      .is_some_and(|drain| drain.code == Code::FORBIDDEN)
  }
}

impl<A: App> Connection<A> {
  /// Closes the socket with `code`, at once or when nothing is owed any more. What it does not wait
  /// for ends as `why`, now, and its client is told nothing of it: one that reconnects subscribes
  /// again.
  ///
  /// | the socket | then |
  /// |---|---|
  /// | is not acknowledged, or owes nothing | it closes |
  /// | drains for a shutdown, and its credential ends | it closes with that code instead, in time |
  /// | drains already | nothing changes |
  pub(crate) fn drain(&mut self, code: Code, why: EndReason) {
    // A shutdown has its grace, which is the connection's.
    let bound = (code == Code::FORBIDDEN)
      .then(|| Bound::after(self.options.drain_timeout(), self.clock.mono()));
    let written = self.tx.written();
    let Phase::WebSocket(socket) = &mut self.phase else {
      return;
    };
    if let State::Draining(drain) = &mut socket.state {
      if bound.is_none() || drain.code == Code::FORBIDDEN {
        return;
      }
      drain.code = code;
      drain.why = why;
      drain.bound = bound;
    } else {
      if !socket.owes(written) || !socket.start_draining(code, why, bound) {
        self.close(code, why);
        return;
      }
      for (op, had_run) in socket.take_unspared() {
        let had_opened = self.end_op(op, why, unopened(why));
        self.expects(had_opened == had_run);
      }
      self.raise(TransportState::Draining);
    }
    if bound == Some(Bound::AtOnce) {
      self.end_drain();
    }
  }

  /// Ends a drain that had its time. A client that still listens is told of each mutation that is
  /// cut, where there is room for it. The Close waits for no room: the client may not be reading.
  pub(crate) fn end_drain(&mut self) {
    let Some(socket) = self.phase.socket_mut() else {
      return;
    };
    let Some(&Drain { why, .. }) = socket.drain() else {
      return;
    };
    // Every other operation ended when the drain began. These end before the socket does, which
    // would spare them past their time.
    let cut = mem::take(&mut socket.ops);
    for op in cut.keys() {
      let had_opened = self.end_op(*op, why, unopened(why));
      self.expects(had_opened);
    }
    for record in cut.into_values().filter(|record| !record.silent) {
      if !self.tx.under_high_water() {
        break;
      }
      self.say(&mut encode::error(&record.id, CUT), None);
    }
    self.close_drained();
  }

  /// Closes a socket that drains, as its drain says.
  pub(super) fn close_drained(&mut self) {
    if let Some(&Drain { code, why, .. }) = self.phase.socket().and_then(Socket::drain) {
      self.close(code, why);
    }
  }
}

#[cfg(all(test, feature = "std"))]
mod tests;
