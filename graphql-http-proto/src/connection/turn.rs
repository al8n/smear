//! The one way a public call moves a connection.

use super::{Connection, timers::ClockObservation};
use crate::{App, Event, Now};

/// Which of its clocks were wrong when a connection last looked at them.
#[derive(Clone, Copy, PartialEq, Eq, Debug, Default)]
pub(super) struct Faults {
  backwards: bool,
  unreasonable: bool,
}

impl Faults {
  const fn of(observation: ClockObservation) -> Self {
    Self {
      backwards: matches!(
        observation,
        ClockObservation::Backwards | ClockObservation::BackwardsAndUnreasonable
      ),
      unreasonable: matches!(
        observation,
        ClockObservation::Unreasonable | ClockObservation::BackwardsAndUnreasonable
      ),
    }
  }
}

impl<A: App> Connection<A> {
  /// Moves the connection by one call, which reports `fact` at `now`.
  ///
  /// What a call reports happened before `now`, so the machine takes it before any deadline is
  /// judged. A loop that runs late can report the end of a head after the head's deadline, though
  /// the octets reached the socket in time. Judged first, the deadline would cut that client. One
  /// that sent nothing is still closed, in this same call.
  pub(super) fn turn(&mut self, now: Now, fact: impl FnOnce(&mut Self)) {
    self.observe(now);
    fact(self);
    self.settle();
    if self.expire() {
      self.settle();
    }
  }

  /// Sets the clock to `now`, and reports each fault that it did not have at the last call. A clock
  /// that stays wrong would otherwise raise an event at every one.
  ///
  /// From here on the time is the connection's own clock's, which never goes back.
  fn observe(&mut self, now: Now) {
    let faults = Faults::of(self.clock.observe(now));
    if faults.backwards && !self.faults.backwards {
      self.events.push_back(Event::ClockWentBackwards);
    }
    if faults.unreasonable && !self.faults.unreasonable {
      self.events.push_back(Event::ClockUnreasonable);
    }
    self.faults = faults;
  }

  /// Moves everything that can move, then sets the timers by where that left the connection.
  ///
  /// [`turn`](Self::turn) calls it, and [`poll_resolve`](Self::poll_resolve) once more after its
  /// own work. Nothing else does.
  pub(super) fn settle(&mut self) {
    // Before the pump, which would read the end of input inside a request's content as a violation.
    self.end_unwanted_stream();
    self.pump();
    // Behind the pump, which may have just made the connection a WebSocket.
    self.move_socket();
    self.forward();
    self.ask_for_octets();
    self.keep_timers();
  }

  /// Ends every wait whose time is up, and answers whether something had ended.
  ///
  /// A credential is asked about first and in every call: its timer follows the monotonic clock
  /// alone, and the wall clock can reach the expiry before it.
  fn expire(&mut self) -> bool {
    let mut ended = self.expire_credential();
    for timer in self.timers.fire_due(self.clock.mono()) {
      ended = true;
      self.run_out(timer);
    }
    ended | self.expire_socket()
  }
}
