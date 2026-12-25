//! The machine's next deadline, and the sleep that waits for it.

use core::{
  future::Future,
  pin::Pin,
  task::{Context, Poll},
};
use std::boxed::Box;

use agnostic_lite::{RuntimeLite, time::AsyncSleep};
use graphql_http_proto::{App, Connection, Instant, Now};

use crate::clock::Clock;

/// Something that wakes a task at an instant of its connection's clock.
pub(super) trait Alarm {
  /// Waits for `at`, or for nothing. It is ready once for each time that `at` has passed.
  fn poll_until(&mut self, cx: &mut Context<'_>, at: Option<Instant>) -> Poll<()>;
}

/// Tells `machine` the time if its next deadline has come, and leaves the task's waker with `alarm`
/// if it has not. Answers whether it had.
///
/// `now` is read once the alarm has gone off, and never before. It can go off after the pass read
/// its own time, and its waker is spent then. A loop that found "not yet" by the older reading
/// would go to sleep, and nothing would wake it.
pub(super) fn keep<A: App>(
  machine: &mut Connection<A>,
  alarm: &mut impl Alarm,
  now: impl FnOnce() -> Now,
  cx: &mut Context<'_>,
) -> bool {
  let at = machine.poll_timeout();
  if alarm.poll_until(cx, at).is_pending() {
    return false;
  }
  machine.handle_timeout(now());
  true
}

/// The runtime's sleep, as an [`Alarm`].
pub(super) struct Sleeper<R: RuntimeLite> {
  clock: Clock<R>,
  sleep: Option<Pin<Box<R::Sleep>>>,
  /// What the sleep waits for. `None` once it has fired, since it is set again before it is asked
  /// again.
  armed: Option<Instant>,
}

impl<R: RuntimeLite> Sleeper<R> {
  pub(super) fn new(clock: Clock<R>) -> Self {
    Self {
      clock,
      sleep: None,
      armed: None,
    }
  }
}

impl<R: RuntimeLite> Alarm for Sleeper<R> {
  fn poll_until(&mut self, cx: &mut Context<'_>, at: Option<Instant>) -> Poll<()> {
    let Some((at, wakes)) = at.and_then(|at| Some((at, self.clock.at(at)?))) else {
      // The sleep is kept, so that a request that waits for the application allocates none behind
      // it. It may still wake the task once, for nothing.
      return Poll::Pending;
    };
    let mut sleep = match self.sleep.take() {
      Some(mut sleep) => {
        if self.armed != Some(at) {
          AsyncSleep::reset(sleep.as_mut(), wakes);
        }
        sleep
      }
      None => Box::pin(R::sleep_until(wakes)),
    };
    let fired = Future::poll(sleep.as_mut(), cx);
    self.sleep = Some(sleep);
    self.armed = fired.is_pending().then_some(at);
    fired.map(|_| ())
  }
}

#[cfg(all(test, feature = "tokio"))]
mod tests;
