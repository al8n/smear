//! A POST's content, as a GraphQL request.

use std::{boxed::Box, sync::Arc, vec::Vec};

use bytes_1::Bytes;
/// Why a request is no GraphQL request: one sentence for the client.
#[derive(Clone, Copy, PartialEq, Eq, Debug)]
pub(crate) struct NotWellFormed(pub(crate) &'static str);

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
