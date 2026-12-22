//! A POST's content, as a GraphQL request.

use std::{boxed::Box, sync::Arc, vec::Vec};

use bytes_1::Bytes;
use graphql_proto::json::{Members, Value, read};

use crate::{
  RequestHead, UploadTable,
  request::{Decoded, VariablesAt},
};

/// Why a request is no GraphQL request: one sentence for the client.
#[derive(Clone, Copy, PartialEq, Eq, Debug)]
pub(crate) struct NotWellFormed(pub(crate) &'static str);

/// What a request says beside its variables.
pub(crate) struct Named {
  pub(crate) query: Bytes,
  pub(crate) operation_name: Option<Box<str>>,
}

/// Reads the `members` of a GraphQL request, whatever carries it.
///
/// `null` stands for a member that is absent, except for `query`. A member that is not known is
/// ignored.
pub(crate) fn named(members: Members<'_>) -> Result<Named, NotWellFormed> {
  let mut query = None;
  let mut operation_name: Option<Box<str>> = None;
  for (name, value) in members {
    match (name, value) {
      ("query", Value::String(text)) => query = Some(Bytes::copy_from_slice(text.as_bytes())),
      ("query", _) => return Err(NotWellFormed("`query` is not a string")),
      ("operationName", Value::String(text)) => operation_name = Some(Box::from(text)),
      ("operationName" | "variables" | "extensions", Value::Null) => {}
      ("operationName", _) => return Err(NotWellFormed("`operationName` is not a string")),
      ("variables" | "extensions", Value::Object(_)) => {}
      ("variables", _) => return Err(NotWellFormed("`variables` is not an object")),
      ("extensions", _) => return Err(NotWellFormed("`extensions` is not an object")),
      _ => {}
    }
  }
  let Some(query) = query else {
    return Err(NotWellFormed("`query` is missing"));
  };
  Ok(Named {
    query,
    operation_name,
  })
}

/// Reads `body` as the JSON object of a GraphQL request, nested at most `max_depth` deep.
pub(crate) fn json(
  body: Vec<u8>,
  max_depth: usize,
  head: Arc<RequestHead>,
) -> Result<Decoded, NotWellFormed> {
  let text =
    core::str::from_utf8(&body).map_err(|_| NotWellFormed("the request body is not UTF-8"))?;
  let tape =
    read(text, max_depth).map_err(|_| NotWellFormed("the request body is not a JSON object"))?;
  // The tape holds all of it now.
  drop(body);
  let Value::Object(members) = tape.root() else {
    return Err(NotWellFormed("the request body is not a JSON object"));
  };
  let Named {
    query,
    operation_name,
  } = named(members)?;
  Ok(Decoded {
    query,
    operation_name,
    variables: VariablesAt::new(tape, &["variables"]),
    head,
    uploads: UploadTable::empty(),
  })
}

#[cfg(all(test, feature = "std"))]
mod tests;
