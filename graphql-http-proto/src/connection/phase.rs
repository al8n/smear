//! Which protocol a connection speaks.

use graphql_proto::session::OpId;

use crate::{
  App,
  http::{
    Http,
    exchange::{Exchange, Running},
  },
  ws::socket::Socket,
};

/// The protocol a connection speaks, and all that belongs to it alone.
#[allow(
  clippy::large_enum_variant,
  reason = "a connection has one phase, which is moved once"
)]
pub(crate) enum Phase<A: App> {
  /// HTTP/1.1, from the first octet on.
  Http(Http<A>),
  /// A WebSocket, from the answer to its upgrade on.
  WebSocket(Socket<A>),
  /// Neither, for as long as the switch from one to the other takes. No call ends in it.
  Switching,
}

/// An operation that runs.
#[derive(Clone, Copy)]
pub(crate) struct Opened<'p> {
  /// The client's own id for it, which it has on a WebSocket.
  pub(crate) id: Option<&'p str>,
  pub(crate) run: &'p Running,
}

impl<A: App> Phase<A> {
  pub(crate) const fn http(&self) -> Option<&Http<A>> {
    match self {
      Self::Http(http) => Some(http),
      Self::WebSocket(_) | Self::Switching => None,
    }
  }

  pub(crate) const fn http_mut(&mut self) -> Option<&mut Http<A>> {
    match self {
      Self::Http(http) => Some(http),
      Self::WebSocket(_) | Self::Switching => None,
    }
  }

  pub(crate) const fn socket(&self) -> Option<&Socket<A>> {
    match self {
      Self::WebSocket(socket) => Some(socket),
      Self::Http(_) | Self::Switching => None,
    }
  }

  pub(crate) const fn socket_mut(&mut self) -> Option<&mut Socket<A>> {
    match self {
      Self::WebSocket(socket) => Some(socket),
      Self::Http(_) | Self::Switching => None,
    }
  }

  /// The HTTP exchange whose request or answer is not finished.
  pub(crate) fn exchange(&self) -> Option<&Exchange<A>> {
    self.http()?.exchange.as_ref()
  }

  pub(crate) fn exchange_mut(&mut self) -> Option<&mut Exchange<A>> {
    self.http_mut()?.exchange.as_mut()
  }

  /// The operation `op`, if it runs.
  pub(crate) fn opened(&self, op: OpId) -> Option<Opened<'_>> {
    match self {
      Self::Http(http) => {
        let run = http.exchange.as_ref()?.run()?;
        (run.op == op).then_some(Opened { id: None, run })
      }
      Self::WebSocket(socket) => socket.opened(op),
      Self::Switching => None,
    }
  }
}
