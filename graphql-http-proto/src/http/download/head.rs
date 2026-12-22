//! What the application says of a file: checked, and then stated.

use std::{boxed::Box, string::String, vec::Vec};

use ::fulmar::proto::{
  h1::Version,
  http_semantics::{
    date::{HttpDate, IMF_FIXDATE_LEN},
    grammar::{is_token, validate_field_value},
    validator::EntityTag,
  },
};

use crate::{
  Body, DownloadMethod, Representation,
  fulmar::respond::Plan,
  http::{
    date::imf_fixdate,
    download::window::{Decision, Stop},
    status::{Field, Status},
  },
};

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
  /// The driver puts its octets into the transport itself.
  pub(super) splices: bool,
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
  let (length, splices) = match *body {
    Body::Pull { length } => (length, false),
    Body::Splice { length } => (Some(length), true),
  };
  Ok(Checked {
    content_type,
    etag,
    last_modified: last_modified_unix.and_then(|unix| Modified::of(unix, now)),
    extras: extra_headers,
    length,
    seekable: *seekable,
    splices,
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

/// What the head of a download states beside what every head does.
pub(super) struct Parts<'f> {
  pub(super) status: Status,
  pub(super) own: Vec<Field<'f>>,
  pub(super) content_type: Option<&'f [u8]>,
  pub(super) length: Option<u64>,
  pub(super) plan: Plan,
}

/// The `Content-Range` that `decision` states, for the file that `checked` describes.
pub(super) fn content_range(decision: Decision, checked: &Checked<'_>) -> Option<String> {
  let length = checked.length?;
  match decision {
    Decision::Send {
      from,
      end: Some(end),
      part: true,
    } => {
      let last = end.saturating_sub(1);
      Some(std::format!("bytes {from}-{last}/{length}"))
    }
    Decision::Stop(Stop::Unsatisfiable) => Some(std::format!("bytes */{length}")),
    Decision::Send { .. } | Decision::Stop(_) => None,
  }
}

/// What the head of `decision` states, for the file that `checked` describes and with the
/// `Content-Range` in `range`.
///
/// | | 200, 206 | 304 | any other |
/// |---|---|---|---|
/// | `Content-Type` | yes | | |
/// | `ETag` | if there is one | the same | |
/// | `Last-Modified` | if there is one | without an `ETag` | |
/// | `Accept-Ranges` | where a range can be asked for | | |
/// | the extras | all | those that a cache updates | |
/// | the length | if it is known | | 0 |
pub(super) fn parts<'f>(
  decision: Decision,
  method: DownloadMethod,
  version: Version,
  checked: &'f Checked<'_>,
  range: Option<&'f str>,
) -> Parts<'f> {
  let mut own = Vec::new();
  let is_sent = matches!(decision, Decision::Send { .. });
  let is_known = decision == Decision::Stop(Stop::NotModified);
  let etag = checked.etag.as_ref().filter(|_| is_sent || is_known);
  if let Some(tag) = etag {
    own.push(field("ETag", tag.text));
  }
  if let Some(modified) = &checked.last_modified
    && (is_sent || (is_known && etag.is_none()))
  {
    own.push(field("Last-Modified", &modified.text));
  }
  if is_sent && checked.seekable && checked.length.is_some() {
    own.push(field("Accept-Ranges", b"bytes"));
  }
  if let Some(range) = range {
    own.push(field("Content-Range", range.as_bytes()));
  }
  for (name, value) in checked.extras {
    if is_sent || (is_known && updates_a_cache(name)) {
      own.push(field(name, value));
    }
  }
  let (status, length, plan) = match decision {
    Decision::Send { from, end, part } => {
      let length = end.map(|end| end.saturating_sub(from));
      let plan = match (method, length, version) {
        // It has the head that a GET would have, and no body.
        (DownloadMethod::Head, ..) => Plan::Empty,
        (DownloadMethod::Get, Some(length), _) => Plan::Counted(length),
        (DownloadMethod::Get, None, Version::Http11) => Plan::Chunked,
        // An HTTP/1.0 client knows no chunks (RFC 9112 §6.1).
        (DownloadMethod::Get, None, _) => Plan::CloseDelimited,
      };
      let status = if part {
        Status::PARTIAL_CONTENT
      } else {
        Status::OK
      };
      (status, length, plan)
    }
    Decision::Stop(stop) => match stop {
      // The length it could state is that of the 200, which would only invite a mistake.
      Stop::NotModified => (Status::NOT_MODIFIED, None, Plan::Empty),
      Stop::PreconditionFailed => (Status::PRECONDITION_FAILED, Some(0), Plan::Empty),
      Stop::Unsatisfiable => (Status::RANGE_NOT_SATISFIABLE, Some(0), Plan::Empty),
      Stop::Refused(status) => (status, Some(0), Plan::Empty),
    },
  };
  Parts {
    status,
    own,
    content_type: is_sent.then_some(checked.content_type),
    length,
    plan,
  }
}

const fn field<'f>(name: &'f str, value: &'f [u8]) -> Field<'f> {
  Field { name, value }
}

/// Whether a 304 states the extra header `name`, as the 200 would (RFC 9110 §15.4.5).
fn updates_a_cache(name: &str) -> bool {
  ["Cache-Control", "Content-Location", "Expires", "Vary"]
    .iter()
    .any(|updated| updated.eq_ignore_ascii_case(name))
}

#[cfg(all(test, feature = "std"))]
mod tests;
