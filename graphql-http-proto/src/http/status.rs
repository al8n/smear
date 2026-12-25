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
  pub(crate) const NO_CONTENT: Self = Self::new(204, "No Content");
  pub(crate) const BAD_REQUEST: Self = Self::new(400, "Bad Request");
  pub(crate) const FORBIDDEN: Self = Self::new(403, "Forbidden");
  pub(crate) const NOT_FOUND: Self = Self::new(404, "Not Found");
  pub(crate) const METHOD_NOT_ALLOWED: Self = Self::new(405, "Method Not Allowed");
  pub(crate) const NOT_ACCEPTABLE: Self = Self::new(406, "Not Acceptable");
  pub(crate) const CONTENT_TOO_LARGE: Self = Self::new(413, "Content Too Large");
  pub(crate) const UNSUPPORTED_MEDIA_TYPE: Self = Self::new(415, "Unsupported Media Type");
  pub(crate) const EXPECTATION_FAILED: Self = Self::new(417, "Expectation Failed");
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

  fn from((name, value): &'a Line) -> Self {
    Self { name, value }
  }
}

/// The fields of a response head, in written order.
pub(crate) type FieldList<'f> = Vec<(&'f str, &'f [u8])>;

/// The most fields a response states beside its own: `Date`, `Upgrade`, `Cache-Control`, the type
/// and the framing of its body, `Vary`, five of CORS and `Connection`.
const FIELDS_MAX: usize = 12;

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

