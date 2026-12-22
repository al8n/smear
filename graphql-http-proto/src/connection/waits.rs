//! The table of timers. No path arms or stops one: each is set by where the connection stands.

use core::{num::NonZeroU32, time::Duration};

use super::{
  Connection, TransportState,
  timers::{Timer, Wait},
};
use crate::{
  App, EndReason, Event, Instant, LimitKind,
  binding::BoundHandle,
  http::{Http, Rest, credential::Cause},
};

/// How long something may still take, from an option or an argument that says so.
#[derive(Clone, Copy, PartialEq, Eq, Debug)]
pub(crate) enum Bound {
  /// Its time is up as it begins.
  AtOnce,
  /// Until this instant.
  At(Instant),
  /// For as long as the connection lasts, since the clock cannot reach the end.
  Never,
}

impl Bound {
  /// `length` from `now` on.
  pub(crate) fn after(length: Duration, now: Instant) -> Self {
    if length.is_zero() {
      return Self::AtOnce;
    }
    now
      .checked_add_duration(length)
      .map_or(Self::Never, Self::At)
  }
}

/// What the connection does when a timer runs out.
#[derive(Clone, Copy, PartialEq, Eq, Debug)]
pub(super) enum End {
  /// The time is up: write nothing more, and close.
  Cut,
  /// The client had its time for the content of a request: answer that, or cut a connection that
  /// has answered already.
  TimeOut,
  /// Do the same, unless the client sent enough in the window.
  RequestWindow,
  /// Cut the connection, unless the client read enough in the window.
  ResponseWindow,
  /// Nothing was said on a stream for a while: say something.
  KeepAlive,
  /// Everything is written, and enough of what the client still sent was read.
  /// The client had its time to say who it is.
  Init,
  Close,
  /// The principal's credential has expired.
  Expired,
  /// A mutation that was spared at a revocation had its time.
  Drained,
}

/// One row of the table, for a timer that runs.
#[derive(Clone, Copy, PartialEq, Eq, Debug)]
pub(super) struct Row {
  wait: Wait,
  end: End,
}

impl Row {
  const fn since(length: Duration, mark: u64, end: End) -> Self {
    Self {
      wait: Wait::Since { length, mark },
      end,
    }
  }

  const fn window(length: Duration, mark: u64, end: End) -> Self {
    Self {
      wait: Wait::Window { length, mark },
      end,
    }
  }

  const fn until(at: Instant, end: End) -> Self {
    Self {
      wait: Wait::Until(at),
      end,
    }
  }
}

/// Whether `octets` in `millis` milliseconds are at least `rate` octets for each second.
fn keeps_up(octets: u64, rate: NonZeroU32, millis: u128) -> bool {
  u128::from(octets).saturating_mul(1_000) >= u128::from(rate.get()).saturating_mul(millis)
}

impl<A: App> Connection<A> {
  /// The row of `timer`, or `None` while the connection does not wait for what it bounds.
  pub(super) fn row(&self, timer: Timer) -> Option<Row> {
    let options = &self.options;
    let http = self.phase.http();
    let starved =
      self.is_reading() && http.is_some_and(|http| matches!(http.rest(), Rest::Starved));
    let exchange = self.phase.exchange();
    let between = exchange.is_none();
    // A client may wait for its 100 (Continue) before it sends the content.
    let invited = exchange.is_some_and(|exchange| self.tx.written() >= exchange.invited_at);
    // The principal that is held, and what is known of its end.
    let bound = exchange.and_then(|exchange| Some((exchange, exchange.bound()?)));
    match timer {
      // One call can end a head and begin the next, which must not inherit what is left of the
      // first one's time. So this row watches the heads taken.
      Timer::Header => (starved && between && !self.input.is_empty()).then(|| {
        Row::since(
          options.header_timeout(),
          http.map_or(0, Http::heads),
          End::Cut,
        )
      }),
      Timer::Idle => (starved && between && self.input.is_empty() && self.tx.is_empty())
        .then(|| Row::since(options.idle_timeout(), 0, End::Cut)),
      Timer::BodyIdle => (starved && invited)
        .then(|| Row::since(options.body_idle_timeout(), self.read, End::TimeOut)),
      Timer::RequestRate => (starved && invited)
        .then(|| Row::window(options.rate_window(), self.read, End::RequestWindow)),
      Timer::WriteStall => (!self.tx.is_empty())
        .then(|| Row::since(options.write_stall_timeout(), self.tx.written(), End::Cut)),
      Timer::ResponseRate => (!self.tx.is_empty()).then(|| {
        Row::window(
          options.rate_window(),
          self.tx.written(),
          End::ResponseWindow,
        )
      }),
      Timer::Linger => (matches!(self.level, TransportState::Lingering) && self.tx.is_empty())
        .then(|| Row::since(options.linger_timeout(), 0, End::Close)),
      Timer::Expiry => bound
        .filter(|(exchange, _)| !exchange.outlives_expiry)
        .and_then(|(_, bound)| bound.deadline())
        .map(|at| Row::until(at, End::Expired)),
      Timer::Drain => bound.and_then(|(exchange, _)| match exchange.drain {
        Some(Bound::At(at)) => Some(Row::until(at, End::Drained)),
        Some(Bound::AtOnce | Bound::Never) | None => None,
      }),
      Timer::ShutdownGrace => self
        .closes_at
        .filter(|_| !self.is_finished())
        .map(|at| Row::until(at, End::Cut)),
      // Written to a client that has closed its socket it would draw a reset, which would cut the
      // one thing that still runs then, a mutation.
      Timer::SseKeepalive => (self.is_streaming() && !self.eof && self.tx.is_empty())
        .then(|| Row::since(options.sse_keepalive(), self.tx.queued(), End::KeepAlive)),
      Timer::Init => {
        let waits = self.is_reading() && self.phase.socket().is_some_and(Socket::awaits_init);
        waits.then(|| Row::since(options.init_timeout(), 0, End::Init))
      }
      // Nothing starts this wait yet.
      Timer::UploadWaitSpool => None,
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

  /// Does what the row of `timer` says for its end, if it still has one: an earlier end may have
  /// ended this wait too, and has answered then.
  pub(super) fn run_out(&mut self, timer: Timer) {
    let Some(row) = self.row(timer) else {
      return;
    };
    match row.end {
      End::Cut => self.cut(),
      End::TimeOut => self.time_out(),
      End::RequestWindow => {
        if self.lags(timer, self.read, self.options.min_request_rate()) {
          self.events.push_back(Event::LimitHit {
            limit: LimitKind::RequestRate,
          });
          self.time_out();
        }
      }
      End::ResponseWindow => {
        if self.lags(timer, self.tx.written(), self.options.min_response_rate()) {
          self.events.push_back(Event::LimitHit {
            limit: LimitKind::ResponseRate,
          });
          self.cut();
        }
      }
      End::KeepAlive => self.keep_stream_alive(),
      End::Close => self.raise(TransportState::Closed),
      End::Init => self.close(Code::INIT_TIMEOUT, EndReason::Closed),
      End::Expired => self.credential_ended(Cause::Expired),
      End::Drained => self.drained(),
    }
  }

  /// Whether the window of `timer` took too little: `counter` stands where it is now, and its mark
  /// is where it stood when the window began. A window that took enough is followed by another,
  /// since the timer no longer runs and its row still wants it.
  fn lags(&self, timer: Timer, counter: u64, rate: NonZeroU32) -> bool {
    let octets = counter.saturating_sub(self.timers.mark(timer));
    !keeps_up(octets, rate, self.options.rate_window().as_millis())
  }
}

#[cfg(all(test, feature = "std"))]
mod tests;
