//! The client's side of a WebSocket.

use graphql_http_proto::{AuthInput, Options, Transmit};

use super::{Harness, Who, who};
use crate::{
  app::Class,
  reply::{SWITCHED, upgrade},
};

/// The mask of every frame the client sends.
const MASK: [u8; 4] = [0x37, 0xfa, 0x21, 0x3d];

/// One frame of the server's.
#[derive(Clone, PartialEq, Eq, Debug)]
pub enum Frame {
  Text(String),
  Ping(Vec<u8>),
  Pong(Vec<u8>),
  /// Its code and its reason.
  Close(u16, String),
}

/// One masked frame of the client's.
pub fn ws_frame(fin: bool, opcode: u8, payload: &[u8]) -> Vec<u8> {
  let mut out = vec![(u8::from(fin) << 7) | opcode];
  match payload.len() {
    len @ 0..=125 => out.push(0x80 | u8::try_from(len).unwrap()),
    len @ 126..=65_535 => {
      out.push(0x80 | 126);
      out.extend_from_slice(&u16::try_from(len).unwrap().to_be_bytes());
    }
    len => {
      out.push(0x80 | 127);
      out.extend_from_slice(&u64::try_from(len).unwrap().to_be_bytes());
    }
  }
  out.extend_from_slice(&MASK);
  let masked = payload.iter().zip(MASK.iter().cycle());
  out.extend(masked.map(|(octet, mask)| octet ^ mask));
  out
}

/// One message of the client's.
pub fn ws_text(text: &str) -> Vec<u8> {
  ws_frame(true, 1, text.as_bytes())
}

/// Takes the first `n` octets of `octets`.
fn take<'o>(octets: &mut &'o [u8], n: usize) -> &'o [u8] {
  let (head, rest) = octets.split_at(n);
  *octets = rest;
  head
}

/// The frames in `octets`. Each is a whole message or a control frame, and none is masked.
fn frames(mut octets: &[u8]) -> Vec<Frame> {
  let text = |octets: &[u8]| String::from_utf8(octets.to_vec()).unwrap();
  let mut frames = Vec::new();
  while !octets.is_empty() {
    let header = take(&mut octets, 2);
    assert_eq!(header[0] & 0xf0, 0x80, "a frame is whole and plain");
    let len = match header[1] {
      126 => u64::from(u16::from_be_bytes(take(&mut octets, 2).try_into().unwrap())),
      127 => u64::from_be_bytes(take(&mut octets, 8).try_into().unwrap()),
      len => {
        assert!(len < 126, "a server does not mask");
        u64::from(len)
      }
    };
    let payload = take(&mut octets, usize::try_from(len).unwrap());
    frames.push(match header[0] & 0x0f {
      1 => Frame::Text(text(payload)),
      8 => {
        let code = u16::from_be_bytes(payload[..2].try_into().unwrap());
        Frame::Close(code, text(&payload[2..]))
      }
      9 => Frame::Ping(payload.to_vec()),
      10 => Frame::Pong(payload.to_vec()),
      opcode => panic!("the server sent the opcode {opcode}"),
    });
  }
  frames
}

impl Harness {
  /// A connection that has just become a WebSocket.
  pub fn up(options: Options) -> Self {
    let mut harness = Self::new(options);
    harness.feed(upgrade().as_bytes());
    assert_eq!(harness.take_output(), SWITCHED);
    harness
  }

  /// A WebSocket whose operations run under `answer`.
  pub fn acked_as(options: Options, answer: Who) -> Self {
    let mut harness = Self::up(options);
    harness.send(r#"{"type":"connection_init"}"#);
    harness.authenticate(answer);
    let ack = Frame::Text(r#"{"type":"connection_ack"}"#.to_owned());
    assert_eq!(harness.ws_frames(), [ack]);
    harness
  }

  /// A WebSocket whose operations run under the operator.
  pub fn acked(options: Options) -> Self {
    Self::acked_as(options, who(Class::Operator))
  }

  /// The client sends the message `text`.
  pub fn send(&mut self, text: &str) {
    self.feed(&ws_text(text));
  }

  /// The client asks for `query` as the operation `id`. Neither needs an escape.
  pub fn subscribe(&mut self, id: &str, query: &str) {
    self.send(&subscribe(id, query));
  }

  /// The client is done with the operation `id`.
  pub fn complete(&mut self, id: &str) {
    self.send(&format!(r#"{{"id":"{id}","type":"complete"}}"#));
  }

  /// The frames that were written since the output was last taken, all of it behind the 101.
  pub fn ws_frames(&mut self) -> Vec<Frame> {
    frames(&self.take_output_octets())
  }

  /// The frames that are offered and not written, in one run.
  pub fn unwritten(&self) -> Vec<Frame> {
    let Transmit::Bytes(octets) = self.connection.transmit() else {
      panic!("there are no octets to write");
    };
    frames(octets)
  }

  /// What each `connection_init` was asked about with.
  pub fn inits(&self) -> &[AuthInput] {
    &self.inits
  }

  /// All that was written since the output was last taken, which need not be text.
  pub fn take_output_octets(&mut self) -> Vec<u8> {
    core::mem::take(&mut self.output)
  }
}

/// The message that asks for `query` as the operation `id`.
pub fn subscribe(id: &str, query: &str) -> String {
  format!(r#"{{"id":"{id}","type":"subscribe","payload":{{"query":"{query}"}}}}"#)
}

/// The message with the result `payload` of the operation `id`.
pub fn next(id: &str, payload: &str) -> Frame {
  Frame::Text(format!(
    r#"{{"id":"{id}","type":"next","payload":{payload}}}"#
  ))
}

/// The message with the event `value` of a subscription to `ticks`.
pub fn tick(id: &str, value: i32) -> Frame {
  next(id, &format!(r#"{{"data":{{"ticks":{value}}}}}"#))
}

/// The message that says the operation `id` has no more to give.
pub fn done(id: &str) -> Frame {
  Frame::Text(format!(r#"{{"id":"{id}","type":"complete"}}"#))
}

/// The message that says `message` went wrong with the operation `id`.
pub fn failed(id: &str, message: &str) -> Frame {
  Frame::Text(format!(
    r#"{{"id":"{id}","type":"error","payload":[{{"message":"{message}"}}]}}"#
  ))
}

/// The Close the server sends with `code`, by the table of its codes.
pub fn closes(code: u16) -> Frame {
  let reason = match code {
    1_001 => "Going away",
    4_400 => "Invalid message received",
    4_401 => "Unauthorized",
    4_403 => "Forbidden",
    4_408 => "Connection initialisation timeout",
    4_429 => "Too many initialisation requests",
    4_500 => "Internal server error",
    code => panic!("{code} has a reason of its own"),
  };
  Frame::Close(code, reason.to_owned())
}
