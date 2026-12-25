use core::time::Duration;

use ::fulmar::proto::websocket::{
  connection::{Connection, ConnectionConfig, role::Server},
  negotiation::Negotiated,
};

use super::{Assembled, WsAssembler};
use crate::Instant;

/// A frame from a client whose mask is all zeros, so that its payload stands as it is.
fn frame(first: u8, payload: &[u8]) -> Vec<u8> {
  let mut out = vec![
    first,
    0x80 | u8::try_from(payload.len()).unwrap(),
    0,
    0,
    0,
    0,
  ];
  out.extend_from_slice(payload);
  out
}

/// The whole messages in `octets`, a binary one as `None`, and what is left of the last.
fn assembled(mut octets: Vec<u8>) -> (Vec<Option<String>>, usize) {
  let now = Instant::from_duration(Duration::ZERO);
  let mut connection = Connection::new(
    &Negotiated::none(),
    ConnectionConfig::new(),
    Server::new(),
    now,
  );
  let mut assembler = WsAssembler::new(64);
  let mut messages = Vec::new();
  let mut events = connection.handle(now, &mut octets).unwrap();
  while let Some(event) = events.next() {
    match assembler.push(&event).unwrap() {
      Some(Assembled::Text(text)) => {
        assert_eq!(text.len(), text.as_str().len());
        messages.push(Some(text.as_str().to_owned()));
      }
      Some(Assembled::Binary) => messages.push(None),
      None => {}
    }
  }
  let in_flight = assembler.in_flight();
  assembler.reset();
  assert_eq!(assembler.in_flight(), 0);
  (messages, in_flight)
}

#[test]
fn fragments_make_one_message() {
  let octets = [
    frame(0x01, b"on"),
    frame(0x89, b"ping"),
    frame(0x80, b"e"),
    frame(0x82, b"\0"),
    frame(0x01, b"tw"),
  ];
  let (messages, in_flight) = assembled(octets.concat());
  assert_eq!(messages, [Some("one".to_owned()), None]);
  assert_eq!(in_flight, 2);
}
