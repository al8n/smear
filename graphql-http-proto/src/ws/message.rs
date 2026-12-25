//! What a client says over graphql-transport-ws, by the rules of graphql-ws (`src/common.ts`).

use std::{boxed::Box, sync::Arc};

use graphql_proto::json::{Members, Tape, Value, read as read_json};

use crate::{
  InitPayload, RequestHead, UploadTable,
  http::decode::{Named, named},
  request::{Decoded, VariablesAt},
};

/// The longest `id` of an operation, in octets.
///
/// It is kept for as long as the operation lives and stands in each of its messages, and no limit on
/// a result counts it there. graphql-ws sets none. Its clients send a UUID or a counter.
const ID_MAX: usize = 256;

/// One message of the client's.
pub(super) enum ClientMessage {
  Init(InitPayload),
  /// The whole message, for the payload its answer gives back.
  Ping(Tape),
  Pong,
  Subscribe {
    /// The client's id for the operation, which is not empty and at most [`ID_MAX`] octets long.
    id: Box<str>,
    request: Decoded,
  },
  Complete {
    id: Box<str>,
  },
}

/// A text is no message that a client may send.
#[derive(Clone, Copy, PartialEq, Eq, Debug)]
pub(super) struct Invalid;

/// Reads `text`, nested at most `max_depth` deep, from the client whose upgrade had `head`. A
/// member that is not known is ignored.
pub(super) fn read(
  text: &str,
  max_depth: usize,
  head: &Arc<RequestHead>,
) -> Result<ClientMessage, Invalid> {
  let tape = read_json(text, max_depth).map_err(|_| Invalid)?;
  let Value::Object(message) = tape.root() else {
    return Err(Invalid);
  };
  let Some(Value::String(kind)) = member(&message, "type") else {
    return Err(Invalid);
  };
  match kind {
    "connection_init" if may_carry(&message) => Ok(ClientMessage::Init(InitPayload::new(tape))),
    "ping" if may_carry(&message) => Ok(ClientMessage::Ping(tape)),
    "pong" if may_carry(&message) => Ok(ClientMessage::Pong),
    "complete" => Ok(ClientMessage::Complete { id: id(&message)? }),
    "subscribe" => {
      let id = id(&message)?;
      let Some(Value::Object(payload)) = member(&message, "payload") else {
        return Err(Invalid);
      };
      let Named {
        query,
        operation_name,
      } = named(payload).map_err(|_| Invalid)?;
      Ok(ClientMessage::Subscribe {
        id,
        request: Decoded {
          query,
          operation_name,
          variables: VariablesAt::new(tape, &["payload", "variables"]),
          head: Arc::clone(head),
          uploads: UploadTable::empty(),
        },
      })
    }
    _ => Err(Invalid),
  }
}

/// The payload of a `ping` that its answer gives back.
pub(super) fn payload(ping: &Tape) -> Option<Value<'_>> {
  let Value::Object(message) = ping.root() else {
    return None;
  };
  member(&message, "payload").filter(|payload| !matches!(payload, Value::Null))
}

fn member<'t>(object: &Members<'t>, name: &str) -> Option<Value<'t>> {
  let mut members = object.clone();
  members
    .find(|(member, _)| *member == name)
    .map(|(_, value)| value)
}

/// Whether the payload is an object, `null` or missing.
fn may_carry(message: &Members<'_>) -> bool {
  matches!(
    member(message, "payload"),
    None | Some(Value::Null | Value::Object(_))
  )
}

/// The `id`, which is a string that is not empty and at most [`ID_MAX`] octets long.
fn id(message: &Members<'_>) -> Result<Box<str>, Invalid> {
  match member(message, "id") {
    Some(Value::String(id)) if (1..=ID_MAX).contains(&id.len()) => Ok(Box::from(id)),
    _ => Err(Invalid),
  }
}

#[cfg(all(test, feature = "std"))]
mod tests;
