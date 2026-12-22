//! What the application says of a file: checked, and then stated.

use std::boxed::Box;

use ::fulmar::proto::http_semantics::{
  date::{HttpDate, IMF_FIXDATE_LEN},
  grammar::{is_token, validate_field_value},
  validator::EntityTag,
};

use crate::{Body, Representation, http::date::imf_fixdate};

/// The names the machine writes for itself, and those that speak of the connection or of a request.
/// Beside them stand all that begin with [`CORS`]. `Vary` is no such name: it is joined.
///
/// A second value of one of these would leave the client to choose between the two.
const OWNED_NAMES: &[&str] = &[
  "Content-Length",
  "Transfer-Encoding",
  "Trailer",
  "TE",
  "Upgrade",
  "Connection",
  "Keep-Alive",
  "Proxy-Connection",
  "Date",
  "Content-Type",
  "ETag",
  "Last-Modified",
  "Content-Range",
  "Accept-Ranges",
  "Host",
  "Expect",
];

/// Who may read a response is decided by the CORS policy, and by nothing the application says of
/// one file.
const CORS: &[u8] = b"Access-Control-";

/// A [`Representation`] of which every part can be stated.
pub(super) struct Checked<'r> {
  pub(super) content_type: &'r [u8],
  pub(super) etag: Option<Tag<'r>>,
  pub(super) last_modified: Option<Modified>,
  pub(super) extras: &'r [(Box<str>, Box<[u8]>)],
  /// `None` when nobody knows it.
  pub(super) length: Option<u64>,
  pub(super) seekable: bool,
}

/// An entity-tag, as it is written and as it is compared.
#[derive(Clone, Copy, Debug)]
pub(super) struct Tag<'r> {
  pub(super) text: &'r [u8],
  pub(super) read: EntityTag<'r>,
}

/// When a file was last modified, as it is written and as it is compared.
#[derive(Clone, Copy, Debug)]
pub(super) struct Modified {
  pub(super) text: [u8; IMF_FIXDATE_LEN],
  pub(super) at: HttpDate,
}

impl Modified {
  /// `None` for a time that no HTTP date can say. One that has not come yet is `now`, since a
  /// server must not claim a later one (RFC 9110 §8.8.2.1).
  fn of(unix: i64, now: i64) -> Option<Self> {
    let unix = unix.min(now);
    Some(Self {
      text: imf_fixdate(unix)?,
      at: HttpDate::from_unix_seconds(unix).ok()?,
    })
  }
}

/// Checks `representation` at `now`, or says what is wrong with it.
pub(super) fn check(
  representation: &Representation,
  now: i64,
) -> Result<Checked<'_>, &'static str> {
  let Representation {
    content_type,
    etag,
    last_modified_unix,
    extra_headers,
    body,
    seekable,
  } = representation;
  if content_type.is_empty() || validate_field_value(content_type).is_err() {
    return Err("its content type is no field value");
  }
  let etag = match etag {
    None => None,
    Some(text) => Some(Tag {
      text,
      read: EntityTag::parse(text).map_err(|_| "its ETag is no entity-tag")?,
    }),
  };
  for (name, value) in extra_headers {
    if !is_token(name.as_bytes()) {
      return Err("the name of an extra header is no token");
    }
    if is_owned(name) {
      return Err("an extra header has a name that the machine writes itself");
    }
    if validate_field_value(value).is_err() {
      return Err("the value of an extra header is no field value");
    }
  }
  let length = match *body {
    Body::Pull { length } => length,
    Body::Splice { .. } => return Err("the machine cannot splice"),
  };
  Ok(Checked {
    content_type,
    etag,
    last_modified: last_modified_unix.and_then(|unix| Modified::of(unix, now)),
    extras: extra_headers,
    length,
    seekable: *seekable,
  })
}

/// Whether an extra header may not have `name`, in any case of letters.
fn is_owned(name: &str) -> bool {
  let is_cors = name
    .as_bytes()
    .get(..CORS.len())
    .is_some_and(|start| start.eq_ignore_ascii_case(CORS));
  is_cors
    || OWNED_NAMES
      .iter()
      .any(|owned| owned.eq_ignore_ascii_case(name))
}

#[cfg(all(test, feature = "std"))]
mod tests;
