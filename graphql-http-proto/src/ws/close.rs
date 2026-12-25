//! How a socket ends. [`Connection::close`] is the only way this side closes one.

use std::vec::Vec;

use ::fulmar::proto::websocket::{connection::Closed, frame::CloseCode};

use crate::{
  App, Connection, EndReason, Event, TransportState,
  connection::phase::Phase,
  http::op::unopened,
  ws::socket::{Drain, SocketStage},
};

/// The longest reason a Close can carry: a control frame has 125 octets, and the code takes two.
const REASON_MAX: usize = 123;

/// The code of a socket that ended without a Close (RFC 6455 §7.4.1). It is never written.
const ABNORMAL: u16 = 1_006;

/// Why this side closes a socket, as the client is told. The codes and their reasons are those of
/// graphql-ws.
#[derive(Clone, Copy, PartialEq, Eq, Debug)]
pub(crate) struct Code {
  number: u16,
  reason: &'static str,
}

impl Code {
  pub(crate) const GOING_AWAY: Self = Self::new(1_001, "Going away");
  pub(crate) const INVALID_MESSAGE: Self = Self::new(4_400, "Invalid message received");
  pub(crate) const UNAUTHORIZED: Self = Self::new(4_401, "Unauthorized");
  pub(crate) const FORBIDDEN: Self = Self::new(4_403, "Forbidden");
  pub(crate) const SUBPROTOCOL: Self = Self::new(4_406, "Subprotocol not acceptable");
  pub(crate) const INIT_TIMEOUT: Self = Self::new(4_408, "Connection initialisation timeout");
  pub(crate) const TOO_MANY_INITS: Self = Self::new(4_429, "Too many initialisation requests");
  pub(crate) const INTERNAL: Self = Self::new(4_500, "Internal server error");
  /// The number behind which [`Connection::close_duplicate`] names the id.
  const DUPLICATE: u16 = 4_409;

  const fn new(number: u16, reason: &'static str) -> Self {
    Self { number, reason }
  }
}

/// As much of `reason` as a Close carries, cut between two characters.
fn cut_reason(reason: &str) -> &str {
  reason
    .get(..reason.floor_char_boundary(REASON_MAX))
    .unwrap_or_default()
}

impl<A: App> Connection<A> {
  /// Closes the socket with `code`, if the connection is one that is not closing yet. What still
  /// runs on it ends as `why`, but for a mutation that has begun.
  pub(crate) fn close(&mut self, code: Code, why: EndReason) {
    self.close_with(code.number, code.reason, why);
  }

  /// Closes the socket over a `subscribe` whose `id` names an operation already.
  pub(super) fn close_duplicate(&mut self, id: &str) {
    let reason = std::format!("Subscriber for {id} already exists");
    self.close_with(Code::DUPLICATE, &reason, EndReason::Closed);
  }

  fn close_with(&mut self, number: u16, reason: &str, why: EndReason) {
    if !self.end_socket(number, why) {
      return;
    }
    if let Phase::WebSocket(socket) = &mut self.phase {
      // It refuses only where a Close is on its way already, which is as good.
      let _ = socket
        .proto
        .close(CloseCode::from_u16(number), cut_reason(reason));
    }
    self.flush_frames();
    if self.options.ws_close_timeout().is_zero() {
      self.raise(TransportState::CloseAfterFlush);
    }
  }

  /// Ends what runs on the socket as `why`, and reports `number`, the first code it closed with.
  /// A mutation that has begun outlives the socket. Answers whether there was a socket that had not
  /// ended.
  pub(crate) fn end_socket(&mut self, number: u16, why: EndReason) -> bool {
    let fresh = self.spare(why);
    let Some(socket) = self.phase.socket_mut() else {
      return false;
    };
    // The time a drain gave them stands, though their client is gone before that is over.
    let spared = socket.drain().and_then(Drain::spared).unwrap_or(fresh);
    let Some(ops) = socket.begin_closing() else {
      return false;
    };
    let mut outliving = Vec::new();
    for (op, record) in ops {
      if record.is_begun_mutation() {
        outliving.push(op);
        continue;
      }
      let had_opened = self.end_op(op, why, unopened(why));
      self.expects(had_opened == matches!(record.stage, SocketStage::Running(_)));
    }
    self.events.push_back(Event::WsClosed { code: number });
    self.outlive(outliving, spared, None);
    true
  }

  /// Ends a socket that is cut, or whose transport failed. Nothing is said to its client.
  pub(crate) fn cut_socket(&mut self, why: EndReason) {
    self.end_socket(ABNORMAL, why);
  }

  /// The client's side ended without a Close, or without an answer to ours.
  pub(super) fn client_left(&mut self) {
    self.end_socket(ABNORMAL, EndReason::Closed);
    self.raise(TransportState::CloseAfterFlush);
  }

  /// The socket is over for websocket-proto: the client sent its Close, or broke the protocol and
  /// was told so.
  pub(super) fn socket_closed(&mut self, closed: Closed) {
    self.end_socket(closed.code().as_u16(), EndReason::Closed);
    // Nothing behind it is read.
    self.input.clear();
    // A client that broke the protocol may still be sending. Closed on it at once, its socket would
    // answer with a reset, and the reset could overtake the Close that says why.
    let lingers = !closed.clean() && !self.eof && !self.options.linger_timeout().is_zero();
    self.raise(if lingers {
      TransportState::Lingering
    } else {
      TransportState::CloseAfterFlush
    });
  }
}

#[cfg(all(test, feature = "std"))]
mod tests;
