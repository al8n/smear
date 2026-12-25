//! A GET's query string, as a GraphQL request.

use std::{string::String, sync::Arc, vec::Vec};

use bytes_1::Bytes;
use graphql_proto::json::{Tape, Value, read};

use crate::{
  RequestHead, UploadTable,
  http::decode::NotWellFormed,
  request::{Decoded, VariablesAt},
};

/// The parameters of a GraphQL request, as the query string spells them.
#[derive(Clone, Copy, PartialEq, Eq, Debug, Default)]
struct Parameters<'t> {
  query: Option<&'t str>,
  operation_name: Option<&'t str>,
  variables: Option<&'t str>,
  extensions: Option<&'t str>,
}

impl<'t> Parameters<'t> {
  /// Finds them among the pairs of `query`. A parameter that is not known is ignored.
  fn find(query: &'t str) -> Result<Self, NotWellFormed> {
    let mut found = Self::default();
    for pair in query.split('&') {
      let (name, value) = pair.split_once('=').unwrap_or((pair, ""));
      let Ok(name) = decoded(name) else {
        continue;
      };
      let slot = match name.as_str() {
        "query" => &mut found.query,
        "operationName" => &mut found.operation_name,
        "variables" => &mut found.variables,
        "extensions" => &mut found.extensions,
        _ => continue,
      };
      if slot.replace(value).is_some() {
        return Err(NotWellFormed("a parameter is given more than once"));
      }
    }
    Ok(found)
  }
}

/// Reads what follows the first `?` of `target` as the parameters of a GraphQL request, whose JSON
/// may nest at most `max_depth` deep.
///
/// An optional parameter with an empty value is absent, as GraphQL over HTTP has it for a GET.
pub(crate) fn decode(
  target: &str,
  max_depth: usize,
  head: Arc<RequestHead>,
) -> Result<Decoded, NotWellFormed> {
  let query = target.split_once('?').map_or("", |(_, query)| query);
  let parameters = Parameters::find(query)?;
  let given = |value: Option<&str>| value.filter(|value| !value.is_empty()).map(decoded);
  let Some(query) = parameters.query else {
    return Err(NotWellFormed("`query` is missing"));
  };
  let query = decoded(query)?;
  let operation_name = given(parameters.operation_name).transpose()?;
  let variables = match given(parameters.variables).transpose()? {
    Some(text) => VariablesAt::new(
      object(&text, max_depth).ok_or(NotWellFormed("`variables` is not a JSON object"))?,
      &[],
    ),
    None => VariablesAt::none(),
  };
  if let Some(text) = given(parameters.extensions).transpose()? {
    object(&text, max_depth).ok_or(NotWellFormed("`extensions` is not a JSON object"))?;
  }
  Ok(Decoded {
    query: Bytes::from(query),
    operation_name: operation_name.map(String::into_boxed_str),
    variables,
    head,
    uploads: UploadTable::empty(),
  })
}

/// `text` as the JSON object it spells. `null` stands for none, as it does in a POST.
fn object(text: &str, max_depth: usize) -> Option<Tape> {
  read(text, max_depth)
    .ok()
    .filter(|tape| matches!(tape.root(), Value::Object(_) | Value::Null))
}

/// Undoes `application/x-www-form-urlencoded`: `+` is a space and `%XX` an octet. The octets have
/// to be UTF-8, without a NUL.
fn decoded(value: &str) -> Result<String, NotWellFormed> {
  let mut octets = Vec::with_capacity(value.len());
  let mut rest = value.bytes();
  while let Some(byte) = rest.next() {
    let octet = match byte {
      b'+' => b' ',
      b'%' => escaped(rest.next(), rest.next())
        .ok_or(NotWellFormed("a parameter is not percent-encoded"))?,
      _ => byte,
    };
    if octet == 0 {
      return Err(NotWellFormed("a parameter holds a NUL"));
    }
    octets.push(octet);
  }
  String::from_utf8(octets).map_err(|_| NotWellFormed("a parameter is not UTF-8"))
}

/// The octet that two hexadecimal digits spell.
fn escaped(high: Option<u8>, low: Option<u8>) -> Option<u8> {
  let digit = |byte: u8| u8::try_from(char::from(byte).to_digit(16)?).ok();
  let high = digit(high?)?;
  Some(high.wrapping_mul(16).wrapping_add(digit(low?)?))
}

#[cfg(all(test, feature = "std"))]
mod tests;
