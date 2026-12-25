//! Withdrawing a principal, from outside its connection.

use std::{
  collections::HashMap,
  fmt,
  sync::{Arc, Mutex, MutexGuard, PoisonError},
};

use futures_channel::mpsc;
use graphql_http_proto::Ticket;

use crate::ConnectionId;

/// One principal that is withdrawn.
#[derive(Clone, Copy, Debug)]
pub(crate) struct Revocation {
  /// The question that it was the answer to.
  pub(crate) ticket: Ticket,
  /// Why, for the application's own log.
  pub(crate) reason: &'static str,
}

/// The way to each connection that has not ended.
type Connections = HashMap<ConnectionId, mpsc::UnboundedSender<Revocation>>;

/// Withdraws the principals of a server's connections. Cheap to clone.
///
/// Revoking on a connection that has ended does nothing. Nor does it end a mutation that has begun
/// and whose client is gone: that one has a time of its own, and the connection reports the ticket
/// as stale.
#[derive(Clone)]
pub struct Revoker {
  connections: Arc<Mutex<Connections>>,
}

impl Revoker {
  pub(crate) fn new() -> Self {
    Self {
      connections: Arc::default(),
    }
  }

  /// Withdraws the principal that `ticket` of `connection` was answered with, or will be: a
  /// question that is still open is spent. The two are what
  /// [`AsyncHandler::authenticate`](crate::AsyncHandler::authenticate) was given.
  ///
  /// `reason` comes back in [`Event::Revoked`](graphql_http_proto::Event::Revoked). The client
  /// never sees it.
  pub fn revoke(&self, connection: ConnectionId, ticket: Ticket, reason: &'static str) {
    let connection = self.lock().get(&connection).cloned();
    if let Some(connection) = connection {
      // The connection may have ended since.
      let _ = connection.unbounded_send(Revocation { ticket, reason });
    }
  }

  /// Makes a row for `connection`, whose end of it is returned with it.
  pub(crate) fn enter(
    &self,
    connection: ConnectionId,
  ) -> (Row, mpsc::UnboundedReceiver<Revocation>) {
    let (sender, receiver) = mpsc::unbounded();
    self.lock().insert(connection, sender);
    let row = Row {
      revoker: self.clone(),
      connection,
    };
    (row, receiver)
  }

  /// A panic elsewhere leaves a whole table behind.
  fn lock(&self) -> MutexGuard<'_, Connections> {
    let locked = self.connections.lock();
    locked.unwrap_or_else(PoisonError::into_inner)
  }
}

impl fmt::Debug for Revoker {
  fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
    f.debug_struct("Revoker").finish_non_exhaustive()
  }
}

/// One connection's row in the table, which leaves it with this.
pub(crate) struct Row {
  revoker: Revoker,
  connection: ConnectionId,
}

impl Drop for Row {
  fn drop(&mut self) {
    self.revoker.lock().remove(&self.connection);
  }
}
