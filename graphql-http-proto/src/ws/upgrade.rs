//! The request that turns a connection into a WebSocket (RFC 6455 §4.2).

use core::mem;
use std::{boxed::Box, sync::Arc};

use ::fulmar::proto::{
  h1::{TransitionRefused, TunnelWithRefused, Version},
  http_semantics::grammar::list_elements,
  websocket::handshake::{
    ExtraHeaders,
    h1::{Accept, ServerHandshakeError, UpgradeOffer},
  },
};

use crate::{
  App, Connection, EndReason, Event, Options, Origin, RequestHead,
  connection::phase::Phase,
  http::{
    Http,
    decide::{Refused, has_readable_credentials},
    exchange::Content,
    status::{Answer, Status},
  },
  ws::{close::Code, socket::Socket},
};

/// The one subprotocol this server speaks.
const SUBPROTOCOL: &str = "graphql-transport-ws";

/// Holds a 100 (Continue) that is still owed and the 101, which come to 192 octets.
const ANSWER_MAX: usize = 512;

/// Whether a GET asks for a WebSocket. Any other protocol it offers to switch to is ignored, and so
/// is any offer over HTTP/1.0 (RFC 9110 §7.8).
pub(crate) fn asks_for_a_socket(head: &RequestHead, version: Version) -> bool {
  head.method() == "GET"
    && matches!(version, Version::Http11)
    && head
      .headers("Upgrade")
      .flat_map(list_elements)
      .any(|protocol| protocol.eq_ignore_ascii_case(b"websocket"))
}

/// Judges the head of an upgrade, and answers whether the client offers the subprotocol this server
/// speaks.
pub(crate) fn judge(
  head: &RequestHead,
  content: Content,
  options: &Options,
) -> Result<bool, Refused> {
  let offer = UpgradeOffer::from_head(&head.view()).map_err(|error| match error {
    ServerHandshakeError::UnsupportedVersion => {
      Refused::with_field(Status::UPGRADE_REQUIRED, "Sec-WebSocket-Version", "13")
    }
    _ => Refused::of(Status::BAD_REQUEST),
  })?;
  if !matches!(content, Content::None) {
    return Err(Refused::of(Status::BAD_REQUEST));
  }
  if !origin_is_allowed(head, options) {
    return Err(Refused::of(Status::FORBIDDEN));
  }
  if !has_readable_credentials(head) {
    return Err(Refused::of(Status::BAD_REQUEST));
  }
  Ok(
    offer
      .request()
      .subprotocols()
      .any(|protocol| protocol == SUBPROTOCOL),
  )
}

/// Whether the origin of an upgrade is in the list for WebSockets. No CORS check follows an
/// upgrade, so this is the only thing that keeps another site's page from opening one with the
/// browser's credentials.
fn origin_is_allowed(head: &RequestHead, options: &Options) -> bool {
  head.headers("Origin").all(|value| {
    core::str::from_utf8(value)
      .ok()
      .and_then(|value| Origin::new(value).ok())
      .is_some_and(|origin| options.ws_allowed_origins().contains(&origin))
  })
}

/// The status for a request on which h1-proto or websocket-proto refused to switch.
///
/// Some heads are an offer to one of them and none to the other, and only the switch finds out.
/// Every other refusal is a mistake of this crate.
fn status_of(refusal: &TunnelWithRefused<ServerHandshakeError>) -> Status {
  match refusal {
    TunnelWithRefused::Transition(
      TransitionRefused::NO_UPGRADE_OFFERED
      | TransitionRefused::NOT_OPEN
      | TransitionRefused::READ_CLOSED,
    ) => Status::BAD_REQUEST,
    TunnelWithRefused::Transition(_) | TunnelWithRefused::Step(_) => Status::INTERNAL_SERVER_ERROR,
  }
}

impl<A: App> Connection<A> {
  /// Answers the upgrade in flight, which was read to its end: the connection is a WebSocket after
  /// it, or as it was.
  ///
  /// The client `speaks` graphql-transport-ws or it does not. If not, the 101 names no subprotocol,
  /// and the socket is closed at once with the code that says so.
  pub(crate) fn upgrade(&mut self, speaks: bool) {
    let Some(exchange) = self.phase.exchange() else {
      return;
    };
    let id = exchange.id;
    let head = Arc::clone(&exchange.head);
    let view = head.view();
    let Ok(offer) = UpgradeOffer::from_head(&view) else {
      self.answer(&Answer::bare(Status::BAD_REQUEST), EndReason::Closed);
      return;
    };
    let accept = Accept::new().with_subprotocol(speaks.then_some(SUBPROTOCOL));
    let mut out = [0_u8; ANSWER_MAX];
    let Http {
      h1,
      exchange,
      rest,
      heads,
      until_close,
    } = match mem::replace(&mut self.phase, Phase::Switching) {
      Phase::Http(http) => http,
      phase @ (Phase::WebSocket(_) | Phase::Switching) => {
        self.phase = phase;
        return;
      }
    };
    // What the client sent behind its request is still in the input buffer, and is read from there.
    let upgraded = match offer.accept(h1, &accept, &ExtraHeaders::new(), &[], &mut out) {
      Ok(upgraded) => upgraded,
      Err(refused) => {
        let (h1, refusal) = refused.into_parts();
        self.phase = Phase::Http(Http {
          h1,
          exchange,
          rest,
          heads,
          until_close,
        });
        self.answer(&Answer::bare(status_of(&refusal)), EndReason::Closed);
        return;
      }
    };
    let credential = head.header("Authorization").map(Box::from);
    self.phase = Phase::WebSocket(Socket::new(
      self.protos.ws(upgraded.negotiated(), self.clock.mono()),
      self.protos.ws_assembler(),
      Arc::clone(&head),
      credential,
    ));
    let answer = out.get(..upgraded.written()).unwrap_or(&[]);
    self.queue(|connection| {
      connection.tx.push_run(answer);
      Ok(())
    });
    self.events.push_back(Event::ExchangeDone {
      exchange: id,
      status: Status::SWITCHING_PROTOCOLS.code(),
    });
    if !speaks {
      self.close(Code::SUBPROTOCOL, EndReason::Closed);
    }
  }
}

#[cfg(all(test, feature = "std"))]
mod tests;
