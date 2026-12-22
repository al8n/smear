//! The signal that stops a server.

use core::{
  future::Future,
  pin::Pin,
  task::{Context, Poll, ready},
  time::Duration,
};

use futures_channel::oneshot;
use futures_util::future::{FutureExt, Shared};

/// A signal that tells a server to stop, once. Dropping the trigger tells it nothing.
pub fn shutdown() -> (ShutdownTrigger, Shutdown) {
  let (sender, receiver) = oneshot::channel();
  let shutdown = Shutdown {
    grace: Some(receiver.shared()),
  };
  (ShutdownTrigger { sender }, shutdown)
}

/// The end of [`shutdown`] that gives the signal.
#[derive(Debug)]
pub struct ShutdownTrigger {
  sender: oneshot::Sender<Duration>,
}

impl ShutdownTrigger {
  /// Tells every holder of the [`Shutdown`] to stop: what runs may finish for `grace`, and then
  /// ends. A zero `grace` ends it at once.
  pub fn trigger(self, grace: Duration) {
    // Nobody listens where every server is gone already.
    let _ = self.sender.send(grace);
  }
}

/// The end of [`shutdown`] that hears the signal. It can be cloned for several servers.
///
/// As a future it gives the grace once it was triggered. Where the trigger was dropped it never
/// does, and neither does one that has given it.
#[derive(Clone, Debug)]
pub struct Shutdown {
  /// `None` once nothing more can come of it.
  grace: Option<Shared<oneshot::Receiver<Duration>>>,
}

impl Future for Shutdown {
  type Output = Duration;

  fn poll(mut self: Pin<&mut Self>, cx: &mut Context<'_>) -> Poll<Duration> {
    let Some(grace) = &mut self.grace else {
      return Poll::Pending;
    };
    let told = ready!(grace.poll_unpin(cx));
    self.grace = None;
    told.map_or(Poll::Pending, Poll::Ready)
  }
}

#[cfg(test)]
mod tests;
