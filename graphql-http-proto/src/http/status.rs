//! What a final response states, and the one place that writes one.

use std::{string::ToString, vec::Vec};

use ::fulmar::proto::h1::SuggestedStatus;

use crate::{
  ResponseMedia,
  connection::transmit::TxQueue,
  fulmar::respond::{self, Fields, H1, Plan, RespondError},
  http::{date::imf_fixdate, negotiate::Media, origin::Cors, route::Route},
  response_headers::{Line, rules_caches},
};

/// A status code and its reason phrase.
#[derive(Clone, Copy, PartialEq, Eq, Debug)]
pub(crate) struct Status {
  code: u16,
  reason: &'static str,
}

impl Status {
  pub(crate) const SWITCHING_PROTOCOLS: Self = Self::new(101, "Switching Protocols");
  pub(crate) const OK: Self = Self::new(200, "OK");
  pub(crate) const NO_CONTENT: Self = Self::new(204, "No Content");
  pub(crate) const PARTIAL_CONTENT: Self = Self::new(206, "Partial Content");
  pub(crate) const NOT_MODIFIED: Self = Self::new(304, "Not Modified");
  pub(crate) const BAD_REQUEST: Self = Self::new(400, "Bad Request");
  pub(crate) const UNAUTHORIZED: Self = Self::new(401, "Unauthorized");
  pub(crate) const FORBIDDEN: Self = Self::new(403, "Forbidden");
  pub(crate) const NOT_FOUND: Self = Self::new(404, "Not Found");
  pub(crate) const METHOD_NOT_ALLOWED: Self = Self::new(405, "Method Not Allowed");
  pub(crate) const NOT_ACCEPTABLE: Self = Self::new(406, "Not Acceptable");
  pub(crate) const REQUEST_TIMEOUT: Self = Self::new(408, "Request Timeout");
  pub(crate) const PRECONDITION_FAILED: Self = Self::new(412, "Precondition Failed");
  pub(crate) const CONTENT_TOO_LARGE: Self = Self::new(413, "Content Too Large");
  pub(crate) const UNSUPPORTED_MEDIA_TYPE: Self = Self::new(415, "Unsupported Media Type");
  pub(crate) const RANGE_NOT_SATISFIABLE: Self = Self::new(416, "Range Not Satisfiable");
  pub(crate) const EXPECTATION_FAILED: Self = Self::new(417, "Expectation Failed");
  pub(crate) const UPGRADE_REQUIRED: Self = Self::new(426, "Upgrade Required");
  pub(crate) const TOO_MANY_REQUESTS: Self = Self::new(429, "Too Many Requests");
  pub(crate) const FIELDS_TOO_LARGE: Self = Self::new(431, "Request Header Fields Too Large");
  pub(crate) const INTERNAL_SERVER_ERROR: Self = Self::new(500, "Internal Server Error");
  pub(crate) const SERVICE_UNAVAILABLE: Self = Self::new(503, "Service Unavailable");

  const fn new(code: u16, reason: &'static str) -> Self {
    Self { code, reason }
  }

  pub(crate) const fn code(self) -> u16 {
    self.code
  }
}

impl From<SuggestedStatus> for Status {
  fn from(suggested: SuggestedStatus) -> Self {
    Self::new(suggested.code(), suggested.reason())
  }
}

/// One field of a response.
#[derive(Clone, Copy, PartialEq, Eq, Debug)]
pub(crate) struct Field<'a> {
  pub(crate) name: &'a str,
  pub(crate) value: &'a [u8],
}

impl Field<'_> {
  const fn is_vary(&self) -> bool {
    self.name.eq_ignore_ascii_case("Vary")
  }
}

impl<'a> From<&'a Line> for Field<'a> {
  fn from((name, value): &'a Line) -> Self {
    Self { name, value }
  }
}

/// The fields of a response head, in written order.
pub(crate) type FieldList<'f> = Vec<(&'f str, &'f [u8])>;

/// The most fields a response states beside its own: `Date`, `Upgrade`, `Cache-Control`, the type
/// and the framing of its body, `Vary`, five of CORS and `Connection`.
const FIELDS_MAX: usize = 12;

/// What every final response to a request states, whatever it answers. Decided once, from the
/// request's head.
#[derive(Clone, PartialEq, Eq, Debug)]
pub(crate) struct ReplyHead {
  /// See [`vary`]. `None` for a request that named no route.
  pub(crate) vary: Option<&'static str>,
  /// What the response tells the browser of an allowed origin.
  pub(crate) cors: Option<Cors>,
}

/// The body of a response that is written whole.
#[derive(Clone, Copy, PartialEq, Eq, Debug)]
pub(crate) struct Body<'a> {
  pub(crate) media: ResponseMedia,
  pub(crate) octets: &'a [u8],
  /// It answers a GET.
  pub(crate) of_get: bool,
}

/// What the head of a final response states beside what its [`ReplyHead`] does. Its body, if it has
/// one, is written behind it by whoever writes the head.
#[derive(Clone, Copy, PartialEq, Eq, Debug)]
pub(crate) struct Head<'a> {
  pub(crate) status: Status,
  /// The fields this response states for itself, in written order. A `Vary` among them is joined to
  /// the machine's own.
  pub(crate) own: &'a [Field<'a>],
  /// What a cache may do with it, where the machine says so.
  pub(crate) cache_control: Option<&'a [u8]>,
  pub(crate) content_type: Option<&'a [u8]>,
  /// The length to state, if one is.
  pub(crate) length: Option<u64>,
  pub(crate) plan: Plan,
}

/// One final response, beside what its [`ReplyHead`] states.
#[derive(Clone, Copy, PartialEq, Eq, Debug)]
pub(crate) struct Answer<'a> {
  pub(crate) status: Status,
  /// The field this answer states for itself, as a 405 states `Allow`.
  pub(crate) field: Option<Field<'a>>,
  /// What the application added to it.
  pub(crate) added: &'a [Line],
  /// No cache may keep it, though the application said that one may.
  pub(crate) no_store: bool,
  pub(crate) body: Option<Body<'a>>,
  /// No request can follow this answer.
  pub(crate) close: bool,
}

impl Answer<'_> {
  /// A response with a status and nothing else.
  pub(crate) const fn bare(status: Status) -> Self {
    Self {
      status,
      field: None,
      added: &[],
      no_store: false,
      body: None,
      close: false,
    }
  }

  /// The same, and no request can follow it.
  pub(crate) const fn last(status: Status) -> Self {
    Self {
      status,
      field: None,
      added: &[],
      no_store: false,
      body: None,
      close: true,
    }
  }
}

/// What became of a request that was read whole.
#[derive(Clone, Copy, PartialEq, Eq, Debug)]
pub(crate) enum Outcome {
  /// The request is no GraphQL request.
  NotWellFormed,
  /// Its document has a syntax error, or is over its limit.
  Unparsed,
  /// Its document is not valid, or its operation costs too much.
  Invalid,
  /// It names no operation that runs over this transport.
  NoOperation,
  /// Its variables are not of the types the operation declares.
  BadVariables,
  /// The operation ran.
  Result {
    /// Fields of it failed.
    has_errors: bool,
  },
  /// The request is a mutation, and a GET is safe (RFC 9110 §9.2.1).
  MutationOverGet,
  /// The server cannot answer: its result is too long or cannot be written, its operation had its
  /// time, or it is misconfigured.
  Unanswerable,
}

impl Outcome {
  /// Whether its answer says that anything went wrong.
  pub(crate) const fn has_errors(self) -> bool {
    !matches!(self, Self::Result { has_errors: false })
  }
}

/// The status of an outcome, and what its body is written as.
#[derive(Clone, Copy, PartialEq, Eq, Debug)]
pub(crate) struct Cell {
  pub(crate) status: Status,
  pub(crate) field: Option<Field<'static>>,
  /// `None` for a response without a body.
  pub(crate) media: Option<Media>,
}

/// The status and the media type of `outcome` for a client that is answered in `media`.
///
/// For JSON it is the mapping of graphql-http 1.23.3 (`src/handler.ts`, and `src/audits/server.ts`
/// for variables that do not coerce). For an event stream it is graphql-sse's (`src/handler.ts`),
/// which streams what it finds wrong once the operation is chosen, and what validation finds only
/// to a client that reads nothing but a stream.
pub(crate) const fn of_outcome(outcome: Outcome, media: Media) -> Cell {
  let json = Some(Media::Json(ResponseMedia::Json));
  let (status, field, media) = match outcome {
    Outcome::NotWellFormed => (Status::BAD_REQUEST, None, json),
    Outcome::Unparsed | Outcome::Invalid | Outcome::NoOperation | Outcome::BadVariables => {
      match media {
        Media::Json(ResponseMedia::GraphqlResponseJson) => (Status::BAD_REQUEST, None, Some(media)),
        Media::Json(ResponseMedia::Json) => (Status::OK, None, Some(media)),
        Media::EventStream { exact } => {
          let streams = match outcome {
            Outcome::BadVariables => true,
            Outcome::Invalid => exact,
            _ => false,
          };
          if streams {
            (Status::OK, None, Some(media))
          } else {
            (Status::BAD_REQUEST, None, json)
          }
        }
      }
    }
    Outcome::Result { .. } => (Status::OK, None, Some(media)),
    Outcome::MutationOverGet => (
      Status::METHOD_NOT_ALLOWED,
      Some(Field {
        name: "Allow",
        value: b"POST",
      }),
      json,
    ),
    Outcome::Unanswerable => (Status::INTERNAL_SERVER_ERROR, None, None),
  };
  Cell {
    status,
    field,
    media,
  }
}

const fn content_type(media: ResponseMedia) -> &'static [u8] {
  match media {
    ResponseMedia::Json => b"application/json; charset=utf-8",
    ResponseMedia::GraphqlResponseJson => b"application/graphql-response+json; charset=utf-8",
  }
}

/// What the response of a route depends on (RFC 9110 §12.5.5). A cache that holds a response for
/// one origin must not give it to another, and that is as true of an error as of a result.
pub(crate) const fn vary(route: Route, preflight: bool) -> &'static str {
  if preflight {
    return "Origin, Access-Control-Request-Method, Access-Control-Request-Headers";
  }
  match route {
    Route::Graphql => "Origin, Accept",
    Route::Download => "Origin",
  }
}

/// Writes `answer` whole, as the final response of the exchange in flight, which states `close`
/// when the connection carries no request after it.
pub(crate) fn write(
  h1: &mut H1,
  reply: &ReplyHead,
  answer: &Answer<'_>,
  close: bool,
  unix: i64,
  tx: &mut TxQueue,
) -> Result<(), RespondError> {
  let octets = answer.body.map(|body| body.octets);
  let length = octets.map_or(0, |octets| u64::try_from(octets.len()).unwrap_or(u64::MAX));
  // The application may not add one that an answer states for itself, so none is here twice.
  let added = answer.added.iter().map(Field::from);
  let own: Vec<Field<'_>> = answer.field.into_iter().chain(added).collect();
  let is_ruled = own
    .iter()
    .any(|field| rules_caches(field.name, field.value));
  let is_of_get = answer.body.is_some_and(|body| body.of_get);
  let head = Head {
    status: answer.status,
    own: &own,
    // A shared cache may store the answer to a GET and give it to the next client. It leaves alone
    // what was asked for with `Authorization` (RFC 9111 §3.5), but a cookie names a client too. So
    // this is what a GET states, unless the application knows better.
    //
    // Where the application's rule was withheld, any answer states it. Another field of the
    // application's can let a cache keep it, that of a POST too (RFC 9110 §9.3.3).
    cache_control: (answer.no_store || (is_of_get && !is_ruled)).then_some(&b"no-store"[..]),
    content_type: answer.body.map(|body| content_type(body.media)),
    // RFC 9110 §8.6: a 204 states no length.
    length: (answer.status != Status::NO_CONTENT).then_some(length),
    plan: if octets.is_some() {
      Plan::Counted(length)
    } else {
      Plan::Empty
    },
  };
  write_head(h1, reply, &head, close, unix, tx)?;
  if let Some(octets) = octets {
    respond::body(h1, &[octets], tx)?;
    respond::finish(h1, tx)?;
  }
  Ok(())
}

/// Writes the head of a final response, which states `close` when the connection carries no request
/// after it. Every final response has its head from here.
///
/// The fields stand in this order: `Date`; the response's own, the application's among them, and
/// `Upgrade` behind those of a 426; `Cache-Control`; `Content-Type`; its framing; `Vary`; the
/// `Access-Control-*` fields; `Connection`.
pub(crate) fn write_head(
  h1: &mut H1,
  reply: &ReplyHead,
  head: &Head<'_>,
  close: bool,
  unix: i64,
  tx: &mut TxQueue,
) -> Result<(), RespondError> {
  let date = imf_fixdate(unix);
  let length = head.length.map(|length| length.to_string());
  let vary = joined_vary(reply, head);
  let mut fields: FieldList<'_> = Vec::with_capacity(FIELDS_MAX.saturating_add(head.own.len()));
  if let Some(date) = &date {
    fields.push(("Date", date.as_slice()));
  }
  for field in head.own {
    if !field.is_vary() {
      fields.push((field.name, field.value));
    }
  }
  // A 426 names the protocol it requires (RFC 9110 §15.5.22), and whoever sends `Upgrade` sends the
  // option that goes with it (§7.8).
  let upgrades = head.status == Status::UPGRADE_REQUIRED;
  if upgrades {
    fields.push(("Upgrade", b"websocket"));
  }
  if let Some(cache_control) = head.cache_control {
    fields.push(("Cache-Control", cache_control));
  }
  if let Some(content_type) = head.content_type {
    fields.push(("Content-Type", content_type));
  }
  if let Some(length) = &length {
    fields.push(("Content-Length", length.as_bytes()));
  }
  if head.plan == Plan::Chunked {
    fields.push(("Transfer-Encoding", b"chunked"));
  }
  match &vary {
    Some(vary) => fields.push(("Vary", vary)),
    None => {
      if let Some(vary) = reply.vary {
        fields.push(("Vary", vary.as_bytes()));
      }
    }
  }
  if let Some(cors) = &reply.cors {
    cors.write(&mut fields);
  }
  let options: Option<&[u8]> = match (upgrades, close) {
    (true, true) => Some(b"upgrade, close"),
    (true, false) => Some(b"upgrade"),
    (false, true) => Some(b"close"),
    (false, false) => None,
  };
  if let Some(options) = options {
    fields.push(("Connection", options));
  }
  respond::head(
    h1,
    head.status.code,
    head.status.reason.as_bytes(),
    &Fields(&fields),
    head.plan,
    tx,
  )
}

/// The `Vary` of a response that states one of its own, joined to the machine's. `None` for one
/// that does not.
fn joined_vary(reply: &ReplyHead, head: &Head<'_>) -> Option<Vec<u8>> {
  let own: Vec<&[u8]> = head
    .own
    .iter()
    .filter(|field| field.is_vary() && !field.value.is_empty())
    .map(|field| field.value)
    .collect();
  if own.is_empty() {
    return None;
  }
  let mut all: Vec<&[u8]> = reply.vary.map(str::as_bytes).into_iter().collect();
  all.extend(own);
  Some(all.join(&b", "[..]))
}

/// Answers a request that could not be read. h1-proto adds `Connection: close`, and refuses one
/// that is stated here.
pub(crate) fn write_violation(
  h1: &mut H1,
  status: Status,
  unix: i64,
  tx: &mut TxQueue,
) -> Result<(), RespondError> {
  let date = imf_fixdate(unix);
  let mut fields: FieldList<'_> = Vec::with_capacity(FIELDS_MAX);
  if let Some(date) = &date {
    fields.push(("Date", date.as_slice()));
  }
  fields.push(("Content-Length", b"0"));
  respond::error_head(
    h1,
    status.code,
    status.reason.as_bytes(),
    &Fields(&fields),
    tx,
  )
}

#[cfg(all(test, feature = "std"))]
mod tests;
