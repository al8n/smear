//! Single construction seam for every fulmar protocol machine the server embeds.
//!
//! When fulmar's constructors accept a scanning tier, this struct gains that one field and no
//! other module changes.

use std::boxed::Box;

use ::fulmar::proto::{
  formdata::{FormData, FormDataError, Limits as FormLimits},
  h1,
  websocket::{
    connection::{self, ConnectionConfig, role::Server},
    negotiation::Negotiated,
  },
};

use crate::{
  Instant,
  fulmar::{respond::H1, ws_message::WsAssembler},
  options::Options,
};

/// The server's side of one WebSocket.
pub(crate) type Proto = connection::Connection<Instant, Server>;

/// Every fulmar protocol machine the server uses is built here.
pub(crate) struct Protos {
  h1: h1::Limits,
  ws: ConnectionConfig,
  /// How long one WebSocket message may be.
  ws_max_message: usize,
  form: FormLimits,
}

impl Protos {
  /// Captures protocol limits from `options`.
  pub(crate) fn new(options: &Options) -> Self {
    let h1 = H1::default_limits()
      .with_max_body_bytes(options.max_body_bytes())
      .with_max_chunk_framing_bytes(options.max_chunk_framing_bytes());
    // An interval of zero would be due again at the instant it was met.
    let keepalive = options
      .ws_keepalive()
      .filter(|interval| !interval.is_zero());
    let ws = ConnectionConfig::new()
      .with_max_frame_payload(u64::from(options.ws_max_frame().get()))
      .with_max_message_size(u64::from(options.ws_max_message().get()))
      .with_keepalive(keepalive)
      .with_close_timeout(options.ws_close_timeout());
    // `operations` and `map` are parts too.
    let form = FormLimits::new()
      .with_max_parts(usize::from(options.max_uploads()).saturating_add(2))
      .with_max_part_head_bytes(
        usize::try_from(options.part_head_max().get()).unwrap_or(usize::MAX),
      )
      .with_max_total_bytes(options.upload_total_max());
    Self {
      h1,
      ws,
      form,
      ws_max_message: usize::try_from(options.ws_max_message().get()).unwrap_or(usize::MAX),
    }
  }

  /// Builds an HTTP/1.1 server connection configured with the captured limits.
  pub(crate) fn h1(&self) -> H1 {
    H1::with_limits(self.h1)
  }

  /// The memory a form parser works in, as long as the longest part head.
  pub(crate) fn form_scratch(&self) -> Box<[u8]> {
    std::vec![0; self.form.max_part_head_bytes()].into_boxed_slice()
  }

  /// Builds a parser for the form that a request's `content_type` describes. It works in `scratch`,
  /// which is dropped with a value that is refused.
  pub(crate) fn form(
    &self,
    content_type: &[u8],
    scratch: Box<[u8]>,
  ) -> Result<FormData<Box<[u8]>>, FormDataError> {
    FormData::from_content_type_with_scratch(content_type, scratch, self.form)
  }

  /// Builds the WebSocket that a handshake `negotiated`, as of `now`.
  pub(crate) fn ws(&self, negotiated: &Negotiated, now: Instant) -> Proto {
    Proto::new(negotiated, self.ws, Server::new(), now)
  }

  /// Builds what puts the messages of one WebSocket together.
  pub(crate) fn ws_assembler(&self) -> WsAssembler {
    WsAssembler::new(self.ws_max_message)
  }
}

#[cfg(all(test, feature = "std"))]
mod tests;
