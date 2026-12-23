//! What an application may add to the head of a response, and where the code that runs an operation
//! puts it.

#[cfg(feature = "std")]
mod handle;

use std::{boxed::Box, vec::Vec};

use ::fulmar::proto::http_semantics::grammar::{is_token, list_elements, validate_field_value};

use crate::Options;

#[cfg(feature = "std")]
pub(crate) use handle::Slot;
#[cfg(feature = "std")]
pub use handle::{ResponseHeaderError, ResponseHeaders};

/// One header that an application states: its name and its value.
pub(crate) type Line = (Box<str>, Box<[u8]>);

/// Whose response a header is for.
#[derive(Clone, Copy, PartialEq, Eq, Debug)]
pub(crate) enum Of {
  /// An operation's, whose octets the server writes.
  #[cfg_attr(
    not(feature = "std"),
    allow(dead_code, reason = "with `alloc` alone no operation adds a header")
  )]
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

const SET_COOKIE: &str = "Set-Cookie";
const CACHE_CONTROL: &str = "Cache-Control";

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

/// Whether the header `name: value` says what a cache may do with the response. An empty
/// `Cache-Control` says nothing.
pub(crate) fn rules_caches(name: &str, value: &[u8]) -> bool {
  name.eq_ignore_ascii_case(CACHE_CONTROL) && list_elements(value).next().is_some()
}

/// Takes the application's `Cache-Control` out of `lines`, where the answer they stand in is not
/// one that a cache may keep: it `has_errors`, or it sets a cookie. Answers whether it took one
/// out, and then the answer states `no-store`.
///
/// Whoever added it could not know, since only the whole answer shows either. An error can be about
/// this client alone, as that of a quota which is used up. A cookie names a client, and keeps no
/// cache from storing the answer (RFC 9111 §7.3).
pub(crate) fn withhold_cache_control(lines: &mut Vec<Line>, has_errors: bool) -> bool {
  let sets_a_cookie = lines
    .iter()
    .any(|(name, _)| name.eq_ignore_ascii_case(SET_COOKIE));
  let count = lines.len();
  if has_errors || sets_a_cookie {
    lines.retain(|(name, _)| !name.eq_ignore_ascii_case(CACHE_CONTROL));
  }
  lines.len() < count
}

/// How much an operation may add to its response.
#[derive(Clone, Copy, PartialEq, Eq, Debug)]
#[cfg_attr(
  not(feature = "std"),
  allow(dead_code, reason = "with `alloc` alone no operation adds a header")
)]
pub(crate) struct Limits {
  /// How many headers.
  count: usize,
  /// How many octets of the head they take.
  octets: usize,
}

impl Limits {
  pub(crate) fn of(options: &Options) -> Self {
    Self {
      count: usize::from(options.max_response_headers()),
      octets: usize::try_from(options.response_header_bytes_max().get()).unwrap_or(usize::MAX),
    }
  }
}

/// Where an exchange keeps the headers that its operation adds. With `alloc` alone there is no lock
/// for them, and it adds none.
#[cfg(not(feature = "std"))]
pub(crate) struct Slot;

#[cfg(not(feature = "std"))]
impl Slot {
  pub(crate) const fn new(_: Option<Limits>) -> Self {
    Self
  }

  pub(crate) const fn close(&self) -> Vec<Line> {
    Vec::new()
  }
}

#[cfg(all(test, feature = "std"))]
mod tests;
