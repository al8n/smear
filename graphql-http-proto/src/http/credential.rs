//! What the end of a credential does: a revocation by the application, or an expiry.

use crate::{
  App, Connection, Denial, EndReason, Event, StaleKind, Ticket,
  binding::{BoundHandle, Pending},
  connection::waits::Bound,
  http::exchange::Stage,
  ws::close::Code,
};

/// How a credential ended.
#[derive(Clone, Copy, PartialEq, Eq, Debug)]
pub(crate) enum Cause {
  /// The application withdrew the principal.
  Revoked,
  /// The time the application gave it is over.
  Expired,
}

/// What a ticket names.
#[derive(Clone, Copy, PartialEq, Eq, Debug)]
enum Named {
  /// The question that is open.
  Question,
  /// The principal of the request in flight, or of the socket.
  Principal,
  /// Nothing that is still there.
  Nothing,
}

impl<A: App> Connection<A> {
  /// What `ticket` names now.
  fn named(&self, ticket: Ticket) -> Named {
    if let Some(socket) = self.phase.socket() {
      return if socket.pending().map(Pending::ticket) == Some(ticket) {
        Named::Question
      } else if socket.bound().map(BoundHandle::ticket) == Some(ticket) {
        Named::Principal
      } else {
        Named::Nothing
      };
    }
    let Some(exchange) = self.phase.exchange() else {
      return Named::Nothing;
    };
    let (own, named) = match &exchange.stage {
      Stage::Asked { pending } => (pending.ticket(), Named::Question),
      Stage::Reading { bound } | Stage::Ready { bound, .. } | Stage::Running { bound, .. } => {
        (bound.ticket(), Named::Principal)
      }
      Stage::Upgrading { .. } | Stage::Answered => return Named::Nothing,
    };
    if own == ticket { named } else { Named::Nothing }
  }

  /// Withdraws the principal that answers, or answered, `ticket`.
  pub(crate) fn revoke(&mut self, ticket: Ticket, reason: &'static str) {
    match self.named(ticket) {
      Named::Nothing => self.events.push_back(Event::Stale {
        what: StaleKind::Ticket,
      }),
      // The withdrawal overtook the answer. Read as stale it would be lost, and the answer would
      // then bind the principal that was withdrawn. So the question is spent, and the answer finds
      // none when it comes.
      Named::Question => {
        self.events.push_back(Event::Revoked { reason });
        self.deny(&Denial::Forbidden, EndReason::Revoked, false);
      }
      Named::Principal => {
        self.events.push_back(Event::Revoked { reason });
        self.credential_ended(Cause::Revoked);
      }
    }
  }

  /// Does what the end of its credential does to the principal of the request in flight, or of the
  /// socket. No other place says that.
  ///
  /// | the request | a revocation | an expiry |
  /// |---|---|---|
  /// | is read, or its operation is ready | 403 and `close` | 401 with its challenge, and `close` |
  /// | its operation runs | the same | the same |
  /// | its mutation runs | it runs on, for `drain_timeout` at most | it runs on |
  /// | the connection is a WebSocket | the socket closes 4403 | the same |
  ///
  /// Where the answer is an event stream that has begun, no other status can be stated. The stream
  /// ends in its place, without `complete`.
  ///
  /// The root fields of a mutation run one after another, so one that is cut leaves half of its
  /// writes behind. A 401 would then have the client send it again, since the status says that the
  /// request was not applied (RFC 9110 §15.5.2).
  pub(crate) fn credential_ended(&mut self, cause: Cause) {
    if let Some(socket) = self.phase.socket() {
      if socket.bound().is_some() {
        let why = match cause {
          Cause::Revoked => EndReason::Revoked,
          Cause::Expired => EndReason::Expired,
        };
        self.close(Code::FORBIDDEN, why);
      }
      return;
    }
    let Some(exchange) = self.phase.exchange_mut() else {
      return;
    };
    let (bound, spared) = match &exchange.stage {
      Stage::Reading { bound } | Stage::Ready { bound, .. } => (bound, false),
      Stage::Running { bound, run } => (bound, run.begun_mutation()),
      Stage::Upgrading { .. } | Stage::Asked { .. } | Stage::Answered => return,
    };
    match (cause, spared) {
      (Cause::Expired, true) => exchange.outlives_expiry = true,
      (Cause::Expired, false) => {
        // A principal without an expiry never gets here.
        let Some(expiry) = bound.expiry() else {
          return;
        };
        if exchange.streams {
          self.end_stream(EndReason::Expired);
          return;
        }
        let denial = Denial::Unauthenticated(expiry.challenge.clone());
        self.deny(&denial, EndReason::Expired, true);
      }
      (Cause::Revoked, false) => self.forbid(),
      (Cause::Revoked, true) => {
        // A second revocation does not start the time anew.
        if exchange.drain.is_some() {
          return;
        }
        let drain = Bound::after(self.options.drain_timeout(), self.clock.mono());
        exchange.drain = Some(drain);
        if drain == Bound::AtOnce {
          self.drained();
        }
      }
    }
  }

  /// Ends a mutation that was spared at a revocation and had its time.
  pub(crate) fn drained(&mut self) {
    self.forbid();
  }

  /// Ends the request in flight, whose principal was withdrawn.
  fn forbid(&mut self) {
    if self.is_streaming() {
      self.end_stream(EndReason::Revoked);
    } else {
      self.deny(&Denial::Forbidden, EndReason::Revoked, true);
    }
  }

  /// The principal whose expiry was not acted on, if the connection holds one.
  pub(crate) fn expiring(&self) -> Option<&BoundHandle<A>> {
    match self.phase.socket() {
      Some(socket) => socket.bound(),
      None => self
        .phase
        .exchange()
        .filter(|exchange| !exchange.outlives_expiry)?
        .bound(),
    }
  }

  /// Acts on the expiry of that principal, if it has come by either clock. Answers whether it did.
  pub(crate) fn expire_credential(&mut self) -> bool {
    let now = self.clock.now();
    let has_expired = self.expiring().is_some_and(|bound| bound.expired(now));
    if has_expired {
      self.credential_ended(Cause::Expired);
    }
    has_expired
  }
}
