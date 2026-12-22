//! What ends a request or a connection early.

use core::time::Duration;

use graphql_http_proto::{Event, Ticket};

use super::Harness;

impl Harness {
  /// The application withdraws the principal that `ticket` was answered with.
  pub fn revoke(&mut self, ticket: Ticket, reason: &'static str) {
    self.handler.revoked.push(ticket);
    self.call(|connection, now| connection.handle_revoke(now, ticket, reason));
    self.run();
  }

  /// The transport fails.
  pub fn reset(&mut self) {
    self.call(|connection, now| connection.handle_reset(now));
    self.run();
  }

  /// The server shuts down.
  pub fn shutdown(&mut self, grace_ms: u64) {
    let grace = Duration::from_millis(grace_ms);
    self.call(|connection, now| connection.shutdown(now, grace));
    self.run();
  }

  /// Whether a driver may drop the connection.
  pub fn finished(&self) -> bool {
    self.connection.is_finished()
  }

  /// The ticket of the last question asked.
  pub fn last_ticket(&self) -> Ticket {
    *self.tickets().last().expect("a question was asked")
  }

  /// How often `event` was raised.
  pub fn raised(&self, event: Event) -> usize {
    let events = self.events.iter();
    events.filter(|&&raised| raised == event).count()
  }
}
