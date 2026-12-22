//! Which protocol a connection speaks.

use graphql_proto::session::OpId;

use crate::{
  App,
  http::{
    Http,
    exchange::{Exchange, Running},
  },
};

/// The protocol a connection speaks, and all that belongs to it alone.
pub(crate) enum Phase<A: App> {
  /// HTTP/1.1, from the first octet on.
  Http(Http<A>),
}

/// An operation that runs.
#[derive(Clone, Copy)]
pub(crate) struct Opened<'p> {
  pub(crate) run: &'p Running,
}

impl<A: App> Phase<A> {
  pub(crate) const fn http(&self) -> Option<&Http<A>> {
    match self {
      Self::Http(http) => Some(http),
    }
  }

  pub(crate) const fn http_mut(&mut self) -> Option<&mut Http<A>> {
    match self {
      Self::Http(http) => Some(http),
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
        (run.op == op).then_some(Opened { run })
      }
    }
  }
}
