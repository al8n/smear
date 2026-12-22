//! The table of timers. No path arms or stops one: each is set by where the connection stands.

use core::time::Duration;

use super::{
  Connection, TransportState,
  timers::{Timer, Wait},
};
use crate::{App, http::Rest};

/// What the connection does when a timer runs out.
#[derive(Clone, Copy, PartialEq, Eq, Debug)]
pub(super) enum End {
  /// The client had its time: write nothing more, and close.
  Cut,
  /// The client had its time for the content of a request: answer that, or cut a connection that
  /// has answered already.
  TimeOut,
  /// Everything is written, and enough of what the client still sent was read.
  Close,
}

/// One row of the table, for a timer that runs.
#[derive(Clone, Copy, PartialEq, Eq, Debug)]
pub(super) struct Row {
  wait: Wait,
  pub(super) end: End,
}

impl Row {
  const fn new(length: Duration, mark: u64, end: End) -> Self {
    Self {
      wait: Wait { length, mark },
      end,
    }
  }
}

impl<A: App> Connection<A> {
  /// The row of `timer`, or `None` while the connection does not wait for what it bounds.
  pub(super) fn row(&self, timer: Timer) -> Option<Row> {
    let options = &self.options;
    let starved = self.is_reading() && matches!(self.http.rest(), Rest::Starved);
    let exchange = self.http.exchange.as_ref();
    let between = exchange.is_none();
    // A client may wait for its 100 (Continue) before it sends the content.
    let invited = exchange.is_some_and(|exchange| self.tx.written() >= exchange.invited_at);
    match timer {
      // One call can end a head and begin the next, which must not inherit what is left of the
      // first one's time. So this row watches the heads taken.
      Timer::Header => (starved && between && !self.input.is_empty())
        .then(|| Row::new(options.header_timeout(), self.http.heads(), End::Cut)),
      Timer::Idle => (starved && between && self.input.is_empty() && self.tx.is_empty())
        .then(|| Row::new(options.idle_timeout(), 0, End::Cut)),
      Timer::BodyIdle => {
        (starved && invited).then(|| Row::new(options.body_idle_timeout(), self.read, End::TimeOut))
      }
      Timer::WriteStall => (!self.tx.is_empty())
        .then(|| Row::new(options.write_stall_timeout(), self.tx.written(), End::Cut)),
      Timer::Linger => (matches!(self.level, TransportState::Lingering) && self.tx.is_empty())
        .then(|| Row::new(options.linger_timeout(), 0, End::Close)),
      // Nothing starts these waits yet.
      Timer::RequestRate
      | Timer::ResponseRate
      | Timer::Init
      | Timer::SseKeepalive
      | Timer::UploadWaitSpool
      | Timer::Expiry
      | Timer::Drain
      | Timer::ShutdownGrace => None,
    }
  }

  /// Sets every timer by its row.
  pub(super) fn keep_timers(&mut self) {
    let now = self.clock.mono();
    for timer in Timer::ALL {
      let wanted = self.row(timer).map(|row| row.wait);
      self.timers.keep(timer, now, wanted);
    }
  }

  /// Does what a timer's row says for its end.
  pub(super) fn run_out(&mut self, end: End) {
    match end {
      End::Cut => self.cut(),
      End::TimeOut => self.time_out(),
      End::Close => self.raise(TransportState::Closed),
    }
  }
}
