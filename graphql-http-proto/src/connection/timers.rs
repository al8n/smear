//! Named connection timers and the clamped connection clock.

use core::time::Duration;

use crate::{
  http::date::has_imf_fixdate,
  time::{Instant, Now},
};

/// Declares [`Timer`] and its list of variants together, so that no timer can be left out of the
/// walks over `Timer::ALL`.
macro_rules! timers {
  ($($timer:ident),+ $(,)?) => {
    /// Named deadlines owned by the connection state machine, declared in firing order.
    #[derive(Clone, Copy, PartialEq, Eq, PartialOrd, Ord, Hash, Debug)]
    pub(crate) enum Timer {
      $($timer),+
    }

    impl Timer {
      const COUNT: usize = [$(Self::$timer),+].len();

      pub(crate) const ALL: [Self; Self::COUNT] = [$(Self::$timer),+];
    }
  };
}

timers! {
  Header,
  Idle,
  BodyIdle,
  RequestRate,
  WriteStall,
  ResponseRate,
  Linger,
  Init,
  SseKeepalive,
  UploadWaitSpool,
  Expiry,
  Drain,
  ShutdownGrace,
}

/// Fixed-capacity set of due timers yielded by [`Timers::fire_due`] in deterministic order.
#[derive(Clone, Copy, PartialEq, Eq, Debug)]
pub(crate) struct DueTimers {
  items: [Option<Timer>; Timer::COUNT],
  len: usize,
  index: usize,
}

impl DueTimers {
  const fn new() -> Self {
    Self {
      items: [None; Timer::COUNT],
      len: 0,
      index: 0,
    }
  }

  fn push(&mut self, timer: Timer) {
    if let Some(slot) = self.items.get_mut(self.len) {
      *slot = Some(timer);
      self.len = self.len.saturating_add(1);
    }
  }
}

impl Iterator for DueTimers {
  type Item = Timer;

  fn next(&mut self) -> Option<Self::Item> {
    if self.index >= self.len {
      return None;
    }
    let item = self.items.get(self.index).copied().flatten();
    self.index = self.index.saturating_add(1);
    item
  }
}

/// The connection's set of named monotonic deadlines.
#[derive(Clone, Copy, PartialEq, Eq, Debug, Default)]
pub(crate) struct Timers {
  header: Option<Instant>,
  idle: Option<Instant>,
  body_idle: Option<Instant>,
  request_rate: Option<Instant>,
  write_stall: Option<Instant>,
  response_rate: Option<Instant>,
  linger: Option<Instant>,
  init: Option<Instant>,
  sse_keepalive: Option<Instant>,
  upload_wait_spool: Option<Instant>,
  expiry: Option<Instant>,
  drain: Option<Instant>,
  shutdown_grace: Option<Instant>,
  /// The mark each timer had when [`keep`](Self::keep) last started it, in the order of `Timer`.
  marks: [u64; Timer::COUNT],
}

/// What a timer that is wanted runs by.
#[derive(Clone, Copy, PartialEq, Eq, Debug)]
pub(crate) enum Wait {
  /// It runs for `length`, and starts again when `mark` changes.
  Since { length: Duration, mark: u64 },
  /// It runs for `length` whatever `mark` does, and keeps the `mark` it started at.
  Window { length: Duration, mark: u64 },
  /// It runs until a deadline that was fixed beforehand.
  Until(Instant),
}

impl Timers {
  /// Creates an empty timer set with no deadline armed.
  pub(crate) const fn new() -> Self {
    Self {
      header: None,
      idle: None,
      body_idle: None,
      request_rate: None,
      write_stall: None,
      response_rate: None,
      linger: None,
      init: None,
      sse_keepalive: None,
      upload_wait_spool: None,
      expiry: None,
      drain: None,
      shutdown_grace: None,
      marks: [0; Timer::COUNT],
    }
  }

  const fn slot(&self, timer: Timer) -> &Option<Instant> {
    match timer {
      Timer::Header => &self.header,
      Timer::Idle => &self.idle,
      Timer::BodyIdle => &self.body_idle,
      Timer::RequestRate => &self.request_rate,
      Timer::WriteStall => &self.write_stall,
      Timer::ResponseRate => &self.response_rate,
      Timer::Linger => &self.linger,
      Timer::Init => &self.init,
      Timer::SseKeepalive => &self.sse_keepalive,
      Timer::UploadWaitSpool => &self.upload_wait_spool,
      Timer::Expiry => &self.expiry,
      Timer::Drain => &self.drain,
      Timer::ShutdownGrace => &self.shutdown_grace,
    }
  }

  const fn slot_mut(&mut self, timer: Timer) -> &mut Option<Instant> {
    match timer {
      Timer::Header => &mut self.header,
      Timer::Idle => &mut self.idle,
      Timer::BodyIdle => &mut self.body_idle,
      Timer::RequestRate => &mut self.request_rate,
      Timer::WriteStall => &mut self.write_stall,
      Timer::ResponseRate => &mut self.response_rate,
      Timer::Linger => &mut self.linger,
      Timer::Init => &mut self.init,
      Timer::SseKeepalive => &mut self.sse_keepalive,
      Timer::UploadWaitSpool => &mut self.upload_wait_spool,
      Timer::Expiry => &mut self.expiry,
      Timer::Drain => &mut self.drain,
      Timer::ShutdownGrace => &mut self.shutdown_grace,
    }
  }

  /// Arms `timer` to fire at `at`.
  pub(crate) fn arm(&mut self, timer: Timer, at: Instant) {
    *self.slot_mut(timer) = Some(at);
  }

  /// Arms `timer` at `now + duration`. It is left disarmed for a zero `duration`, which means no
  /// limit, and when the addition would overflow `Instant` (so an unreachable far-future deadline
  /// neither overflows nor fires early).
  pub(crate) fn arm_after(&mut self, timer: Timer, now: Instant, duration: Duration) {
    *self.slot_mut(timer) = if duration.is_zero() {
      None
    } else {
      now.checked_add_duration(duration)
    };
  }

  /// Brings `timer` in line with what is wanted of it: starts it when it is wanted and does not
  /// run, starts it again when its mark says so, and stops it when it is not wanted.
  pub(crate) fn keep(&mut self, timer: Timer, now: Instant, wanted: Option<Wait>) {
    let runs = self.deadline(timer).is_some();
    let (length, mark) = match wanted {
      None => {
        self.disarm(timer);
        return;
      }
      Some(Wait::Until(at)) => {
        self.arm(timer, at);
        return;
      }
      Some(Wait::Window { .. }) if runs => return,
      Some(Wait::Since { mark, .. }) if runs && mark == self.mark(timer) => return,
      Some(Wait::Window { length, mark } | Wait::Since { length, mark }) => (length, mark),
    };
    self.arm_after(timer, now, length);
    if let Some(kept) = self.marks.get_mut(timer as usize) {
      *kept = mark;
    }
  }

  /// The mark `timer` had when it last started.
  pub(crate) fn mark(&self, timer: Timer) -> u64 {
    self.marks.get(timer as usize).copied().unwrap_or_default()
  }

  /// Disarms `timer`.
  pub(crate) fn disarm(&mut self, timer: Timer) {
    *self.slot_mut(timer) = None;
  }

  /// Disarms every timer.
  #[allow(dead_code, reason = "each timer is stopped by its row")]
  pub(crate) fn disarm_all(&mut self) {
    *self = Self::new();
  }

  /// Returns `timer`'s current deadline, if armed.
  pub(crate) const fn deadline(&self, timer: Timer) -> Option<Instant> {
    *self.slot(timer)
  }

  /// Returns the earliest armed deadline across all timers.
  pub(crate) fn next(&self) -> Option<Instant> {
    let mut earliest: Option<Instant> = None;
    for timer in Timer::ALL {
      if let Some(at) = *self.slot(timer) {
        earliest = Some(match earliest {
          Some(current) if current <= at => current,
          _ => at,
        });
      }
    }
    earliest
  }

  /// Disarms and returns every timer whose deadline is at or before `now`, in deterministic order.
  pub(crate) fn fire_due(&mut self, now: Instant) -> DueTimers {
    let mut fired = DueTimers::new();
    for timer in Timer::ALL {
      let slot = self.slot_mut(timer);
      if let Some(at) = *slot
        && at <= now
      {
        *slot = None;
        fired.push(timer);
      }
    }
    fired
  }

  /// Verifies that no timer whose deadline is at or before `now` remains armed.
  #[cfg_attr(
    not(feature = "assert-contracts"),
    allow(dead_code, reason = "read by the connection's invariants")
  )]
  pub(crate) fn assert_no_due(&self, now: Instant) -> Result<(), Timer> {
    for timer in Timer::ALL {
      if let Some(at) = *self.slot(timer)
        && at <= now
      {
        return Err(timer);
      }
    }
    Ok(())
  }
}

/// Result of observing a caller-supplied [`Now`] on the connection clock.
#[derive(Clone, Copy, PartialEq, Eq, Debug)]
pub(crate) enum ClockObservation {
  /// Monotonic clock did not rewind and wall-clock `unix` formats as `IMF-fixdate`.
  Forward,
  /// Monotonic clock went backwards and was clamped to the previous instant.
  Backwards,
  /// Wall-clock `unix` is outside the 1900–9999 range of `IMF-fixdate`.
  Unreasonable,
  /// Both [`Backwards`](Self::Backwards) and [`Unreasonable`](Self::Unreasonable).
  BackwardsAndUnreasonable,
}

/// Connection clock that clamps rewound monotonic readings and flags unreasonable wall-clock
/// instants.
#[derive(Clone, Copy, Debug)]
pub(crate) struct Clock {
  mono: Instant,
  unix: i64,
}

impl Clock {
  /// Initialises the clock from the connection's opening timestamp.
  pub(crate) const fn new(now: Now) -> Self {
    Self {
      mono: now.mono,
      unix: now.unix,
    }
  }

  /// Observes `now`: takes its wall-clock seconds, and its monotonic reading unless that went
  /// backwards. The two clocks are judged apart, so one call can report a fault in each.
  pub(crate) fn observe(&mut self, now: Now) -> ClockObservation {
    let backwards = now.mono < self.mono;
    if !backwards {
      self.mono = now.mono;
    }
    self.unix = now.unix;
    match (backwards, has_imf_fixdate(now.unix)) {
      (false, true) => ClockObservation::Forward,
      (true, true) => ClockObservation::Backwards,
      (false, false) => ClockObservation::Unreasonable,
      (true, false) => ClockObservation::BackwardsAndUnreasonable,
    }
  }

  /// The current clamped monotonic instant paired with the latest wall-clock seconds.
  #[inline]
  pub(crate) const fn now(&self) -> Now {
    Now {
      mono: self.mono,
      unix: self.unix,
    }
  }

  /// The current clamped monotonic instant.
  #[inline]
  pub(crate) const fn mono(&self) -> Instant {
    self.mono
  }

  /// The latest observed wall-clock Unix seconds.
  #[inline]
  pub(crate) const fn unix(&self) -> i64 {
    self.unix
  }
}

#[cfg(all(test, feature = "std"))]
mod tests;
