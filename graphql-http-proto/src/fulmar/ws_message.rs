//! Whole WebSocket messages, out of the events of websocket-proto's connection.

use ::fulmar::proto::websocket::{
  connection::Event,
  message::{Message, MessageAssembler, TextBuf},
};

/// The text of one whole message.
///
/// It has no `Debug`: a client's message may carry a password or a token.
pub(crate) struct WsText(TextBuf);

impl WsText {
  pub(crate) fn as_str(&self) -> &str {
    self.0.as_str()
  }

  #[cfg_attr(
    not(feature = "assert-contracts"),
    allow(dead_code, reason = "read by the connection's invariants")
  )]
  pub(crate) fn len(&self) -> usize {
    self.0.len()
  }
}

/// One whole message.
pub(crate) enum Assembled {
  Text(WsText),
  /// A binary message, whose octets are dropped: nothing here reads one.
  Binary,
}

/// The events of a message came in an order that websocket-proto never gives them in, or were more
/// than it lets through.
#[derive(Clone, Copy, PartialEq, Eq, Debug)]
pub(crate) struct AssembleFault;

/// Folds the events of one connection into whole messages.
pub(crate) struct WsAssembler(MessageAssembler);

impl WsAssembler {
  /// An assembler of messages that are at most `max_message` octets long.
  pub(crate) fn new(max_message: usize) -> Self {
    Self(MessageAssembler::new(max_message))
  }

  /// Takes one event, and gives the message that ends with it. Every event of the connection goes
  /// through here, since some end a message that will never be whole.
  pub(crate) fn push(&mut self, event: &Event<'_>) -> Result<Option<Assembled>, AssembleFault> {
    match self.0.push(event) {
      Ok(Some(Message::Text(text))) => Ok(Some(Assembled::Text(WsText(text)))),
      Ok(Some(Message::Binary(_))) => Ok(Some(Assembled::Binary)),
      Ok(None) => Ok(None),
      Err(_) => Err(AssembleFault),
    }
  }

  /// How many octets it holds of a message that is not whole yet.
  #[cfg_attr(
    not(feature = "assert-contracts"),
    allow(dead_code, reason = "read by the connection's invariants")
  )]
  pub(crate) fn in_flight(&self) -> usize {
    self.0.buffered()
  }

  /// Forgets the message it holds a part of.
  pub(crate) fn reset(&mut self) {
    self.0.reset();
  }
}

#[cfg(all(test, feature = "std"))]
mod tests;
