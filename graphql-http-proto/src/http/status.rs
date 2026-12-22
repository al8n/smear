//! What a final response states, and the one place that writes one.

use std::{string::ToString, vec::Vec};

use ::fulmar::proto::h1::SuggestedStatus;

use crate::{
  ResponseMedia,
  connection::transmit::TxQueue,
  fulmar::respond::{self, Fields, H1, Plan, RespondError},
  http::{date::imf_fixdate, negotiate::Media, origin::Cors, route::Route},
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
  pub(crate) const BAD_REQUEST: Self = Self::new(400, "Bad Request");
  pub(crate) const UNAUTHORIZED: Self = Self::new(401, "Unauthorized");
  pub(crate) const FORBIDDEN: Self = Self::new(403, "Forbidden");
  pub(crate) const NOT_FOUND: Self = Self::new(404, "Not Found");
  pub(crate) const METHOD_NOT_ALLOWED: Self = Self::new(405, "Method Not Allowed");
  pub(crate) const NOT_ACCEPTABLE: Self = Self::new(406, "Not Acceptable");
  pub(crate) const REQUEST_TIMEOUT: Self = Self::new(408, "Request Timeout");
  pub(crate) const CONTENT_TOO_LARGE: Self = Self::new(413, "Content Too Large");
  pub(crate) const UNSUPPORTED_MEDIA_TYPE: Self = Self::new(415, "Unsupported Media Type");
  pub(crate) const EXPECTATION_FAILED: Self = Self::new(417, "Expectation Failed");
  pub(crate) const UPGRADE_REQUIRED: Self = Self::new(426, "Upgrade Required");
  pub(crate) const TOO_MANY_REQUESTS: Self = Self::new(429, "Too Many Requests");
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
  pub(crate) name: &'static str,
  pub(crate) value: &'a [u8],
}

/// The fields of a response head, in written order.
pub(crate) type FieldList<'f> = Vec<(&'f str, &'f [u8])>;

/// The most fields a response states: `Date`, one of its own, the type and the length of its body,
/// `Vary`, five of CORS and `Connection`. A stream has `Cache-Control` and no field of its own.
const FIELDS_MAX: usize = 11;

/// What every final response to a request states, whatever it answers. Decided once, from the
/// request's head.
#[derive(Clone, PartialEq, Eq, Debug)]
pub(crate) struct ReplyHead {
  /// See [`vary`]. `None` for a request that named no route.
  pub(crate) vary: Option<&'static str>,
  /// What the response tells the browser of an allowed origin.
  pub(crate) cors: Option<Cors>,
}

/// The body of a response.
#[derive(Clone, Copy, PartialEq, Eq, Debug)]
pub(crate) enum Body<'a> {
  /// All of it, whose length is stated.
  Whole {
    media: ResponseMedia,
    octets: &'a [u8],
  },
  /// An event stream, of which the head is written here and nothing else.
  Stream {
    /// Whether the client knows chunks. The stream to one that does not ends with the connection.
    chunked: bool,
  },
}

/// One final response, beside what its [`ReplyHead`] states.
#[derive(Clone, Copy, PartialEq, Eq, Debug)]
pub(crate) struct Answer<'a> {
  pub(crate) status: Status,
  /// The field this answer states for itself, as a 405 states `Allow`.
  pub(crate) field: Option<Field<'a>>,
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
      body: None,
      close: false,
    }
  }

  /// The same, and no request can follow it.
  pub(crate) const fn last(status: Status) -> Self {
    Self {
      status,
      field: None,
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
  /// The operation ran, whether or not it met errors.
  Result,
  /// The request is a mutation, and a GET is safe (RFC 9110 §9.2.1).
  MutationOverGet,
  /// The server cannot answer: its result is too long or cannot be written, or it is misconfigured.
  Unanswerable,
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
    Outcome::Result => (Status::OK, None, Some(media)),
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

/// Writes `answer` as the final response of the exchange in flight, which states `close` when the
/// connection carries no request after it.
///
/// Every final response states its fields in this order: `Date`; the answer's own field, and
/// `Upgrade` behind that of a 426;
/// `Content-Type` and `Cache-Control`, when it has a body; its framing; `Vary`; the
/// `Access-Control-*` fields; `Connection`.
pub(crate) fn write(
  h1: &mut H1,
  head: &ReplyHead,
  answer: &Answer<'_>,
  close: bool,
  unix: i64,
  tx: &mut TxQueue,
) -> Result<(), RespondError> {
  let date = imf_fixdate(unix);
  let octets: &[u8] = match answer.body {
    Some(Body::Whole { octets, .. }) => octets,
    Some(Body::Stream { .. }) | None => &[],
  };
  let length = octets.len().to_string();
  let mut fields: FieldList<'_> = Vec::with_capacity(FIELDS_MAX);
  if let Some(date) = &date {
    fields.push(("Date", date.as_slice()));
  }
  if let Some(field) = answer.field {
    fields.push((field.name, field.value));
  }
  // A 426 names the protocol it requires (RFC 9110 §15.5.22), and whoever sends `Upgrade` sends the
  // option that goes with it (§7.8).
  let upgrades = answer.status == Status::UPGRADE_REQUIRED;
  if upgrades {
    fields.push(("Upgrade", b"websocket"));
  }
  let plan = match answer.body {
    Some(Body::Whole { media, .. }) => {
      fields.push(("Content-Type", content_type(media)));
      fields.push(("Content-Length", length.as_bytes()));
      Plan::Counted(u64::try_from(octets.len()).unwrap_or(u64::MAX))
    }
    Some(Body::Stream { chunked }) => {
      fields.push(("Content-Type", b"text/event-stream; charset=utf-8"));
      fields.push(("Cache-Control", b"no-cache"));
      if chunked {
        fields.push(("Transfer-Encoding", b"chunked"));
        Plan::Chunked
      } else {
        Plan::CloseDelimited
      }
    }
    None => {
      // RFC 9110 §8.6: a 204 states no length.
      if answer.status != Status::NO_CONTENT {
        fields.push(("Content-Length", length.as_bytes()));
      }
      Plan::Empty
    }
  };
  if let Some(vary) = head.vary {
    fields.push(("Vary", vary.as_bytes()));
  }
  if let Some(cors) = &head.cors {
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
    answer.status.code,
    answer.status.reason.as_bytes(),
    &Fields(&fields),
    plan,
    tx,
  )?;
  if matches!(answer.body, Some(Body::Whole { .. })) {
    respond::body(h1, &[octets], tx)?;
    respond::finish(h1, tx)?;
  }
  Ok(())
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
