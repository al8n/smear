//! What an application may add to the head of a response.

use ::fulmar::proto::http_semantics::grammar::{is_token, validate_field_value};

/// Whose response a header is for.
#[derive(Clone, Copy, PartialEq, Eq, Debug)]
pub(crate) enum Of {
  /// An operation's, whose octets the server writes.
  Operation,
  /// A file's, whose octets are the application's.
  File,
}

/// The names that an application may not state, in any case of letters. Beside them stand all that
/// begin with [`CORS`].
///
/// They are the framing and the connection, what describes the octets of the body, and what a
/// server or a request says of itself. The machine writes most of them, and a second value would
/// leave the client to choose between the two.
///
/// To take a name off this list breaks nobody. To put one on it breaks whoever states it.
const RESERVED: &[&str] = &[
  "Content-Length",
  "Transfer-Encoding",
  "Trailer",
  "TE",
  "Upgrade",
  "Connection",
  "Keep-Alive",
  "Proxy-Connection",
  "Content-Type",
  "Content-Range",
  "Accept-Ranges",
  "ETag",
  "Last-Modified",
  "Date",
  "Allow",
  "Host",
  "Expect",
];

/// The server does not encode what it writes. A file may have been encoded by the application.
const CONTENT_ENCODING: &str = "Content-Encoding";

/// Who may read a response is decided by the CORS policy, and by nothing the application says of
/// one response.
const CORS: &[u8] = b"Access-Control-";

/// What is wrong with a header.
#[derive(Clone, Copy, PartialEq, Eq, Debug)]
pub(crate) enum Fault {
  /// Its name is no token (RFC 9110 §5.6.2).
  Name,
  /// Its name is [`RESERVED`].
  Reserved,
  /// Its value has an octet that no field value has (RFC 9110 §5.5). A line break in one would
  /// begin another header, or the body.
  Value,
}

/// Checks the header `name: value`, which the application states in the response `of` an operation
/// or a file. No other place says what it may state.
///
/// h1-proto looks at the name and the value again as it writes them. A fault that got past here
/// would cut the connection, and not reach the client.
pub(crate) fn check(name: &str, value: &[u8], of: Of) -> Result<(), Fault> {
  if !is_token(name.as_bytes()) {
    return Err(Fault::Name);
  }
  if is_reserved(name, of) {
    return Err(Fault::Reserved);
  }
  validate_field_value(value).map_err(|_| Fault::Value)
}

fn is_reserved(name: &str, of: Of) -> bool {
  let is_cors = name
    .as_bytes()
    .get(..CORS.len())
    .is_some_and(|start| start.eq_ignore_ascii_case(CORS));
  is_cors
    || RESERVED
      .iter()
      .any(|reserved| reserved.eq_ignore_ascii_case(name))
    || (of == Of::Operation && CONTENT_ENCODING.eq_ignore_ascii_case(name))
}

#[cfg(all(test, feature = "std"))]
mod tests;
