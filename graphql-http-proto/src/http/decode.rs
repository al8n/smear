//! A POST's content, as a GraphQL request.

use std::{boxed::Box, sync::Arc, vec::Vec};

use bytes_1::Bytes;
use graphql_proto::json::{Members, Value, read};

use crate::{
  ExchangeId, PartId, RequestHead, UploadId, UploadTable,
  http::upload::{File, mapped::Mapped},
  request::{Decoded, Variables, VariablesAt},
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

const NO_MAP: NotWellFormed = NotWellFormed("`map` is not an object of arrays of strings");

/// Reads one request out of the first two parts of the form that came in `exchange`, and the files
/// it expects, which are at most `max_uploads`.
pub(super) fn form(
  operations: Vec<u8>,
  map: &[u8],
  head: Arc<RequestHead>,
  exchange: ExchangeId,
  max_uploads: u16,
  max_depth: usize,
) -> Result<(Decoded, Vec<File>), NotWellFormed> {
  let mut request = json(operations, max_depth, head)?;
  let text = core::str::from_utf8(map).map_err(|_| NO_MAP)?;
  let tape = read(text, max_depth).map_err(|_| NO_MAP)?;
  let Value::Object(members) = tape.root() else {
    return Err(NO_MAP);
  };
  let mut files = Vec::new();
  // In one order: the number that a value has in the variables is its place here.
  let mut uploads = Vec::new();
  let mut paths = Vec::new();
  for (index, (key, value)) in members.enumerate() {
    let Some(file) = u16::try_from(index).ok().filter(|file| *file < max_uploads) else {
      return Err(NotWellFormed("`map` names too many files"));
    };
    let Value::Array(elements) = value else {
      return Err(NO_MAP);
    };
    let part = PartId::new(exchange, file);
    let mut of_the_file = Vec::new();
    for (index, element) in elements.enumerate() {
      let Value::String(path) = element else {
        return Err(NO_MAP);
      };
      let Some(index) = u16::try_from(index).ok().filter(|index| *index < u16::MAX) else {
        return Err(NotWellFormed("`map` has too many paths for one file"));
      };
      of_the_file.push(UploadId::new(part, index));
      paths.push(path);
    }
    uploads.extend_from_slice(&of_the_file);
    files.push(File::new(key, part, of_the_file));
  }
  if !paths.is_empty() {
    let mapped = match request.variables() {
      Variables::Json(variables) => Mapped::resolve(variables, &paths),
      _ => None,
    };
    let Some(mapped) = mapped else {
      return Err(NotWellFormed(
        "a path of `map` leads to no `null` of its own in `variables`",
      ));
    };
    request.variables = request.variables.mapped(mapped);
  }
  request.uploads = UploadTable::from_uploads(uploads);
  Ok((request, files))
}

#[cfg(all(test, feature = "std"))]
mod tests;
