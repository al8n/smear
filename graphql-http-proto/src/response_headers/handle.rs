//! The handle by which the code that runs an operation adds headers to its response.

use core::fmt;
use std::{
  boxed::Box,
  sync::{Arc, Mutex, MutexGuard, OnceLock, PoisonError, Weak},
  vec::Vec,
};

use super::{Fault, Limits, Line, Of, check};

/// The headers that an application adds to the response of one operation.
///
/// [`RequestContext::response_headers`](crate::RequestContext::response_headers) hands one out, to
/// [`Handler::begin`](crate::Handler::begin) and to each resolver. A resolver that answers later
/// takes it along. It can be sent to another thread, each clone adds to the same response, and none
/// keeps anything alive.
///
/// # What can be added
///
/// Any header but these, in any case of letters. The server states them itself, they describe the
/// octets that it writes, or only a request has them:
/// - `Content-Length`, `Transfer-Encoding`, `Trailer`, `TE`, `Connection`, `Keep-Alive`,
///   `Proxy-Connection` and `Upgrade`;
/// - `Content-Type`, `Content-Encoding`, `Content-Range`, `Accept-Ranges`, `ETag` and
///   `Last-Modified`;
/// - `Date`, `Allow`, `Host`, `Expect`, and all that begin with `Access-Control-`. Which headers a
///   page of another origin may read is said by
///   [`CorsPolicy::with_expose_graphql`](crate::CorsPolicy::with_expose_graphql).
///
/// A `Vary` is joined to the server's own.
///
/// # Where it is stated
///
/// `Ok` says that the header stands in the operation's answer, if that is what the client gets. It
/// is the result, with errors in it or without; the errors that refuse the operation once it has
/// begun; or a 500 where there is no result to give. An error of a later field takes no header
/// back.
///
/// An answer that turns the client away states none of them: a 401 or a 403 over its principal, or
/// one over the octets that it sent. Once a principal is withdrawn, not even the result of a
/// mutation that runs on states any, since one can be a cookie for the session that was withdrawn.
/// A result that was queued before stands as it is.
#[derive(Clone)]
pub struct ResponseHeaders(Weak<Shared>);

/// Prints no header, since a cookie can be a credential.
impl fmt::Debug for ResponseHeaders {
  fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
    f.debug_struct("ResponseHeaders").finish_non_exhaustive()
  }
}

impl ResponseHeaders {
  /// Adds the header `name: value` behind those that were added before.
  ///
  /// This is for `Set-Cookie`, and for a header whose value is a list. No other may stand in a
  /// response twice (RFC 9110 §5.3): [`insert`](Self::insert) it.
  ///
  /// **A `Cache-Control` is not always stated.** An answer that has an error in it or sets a cookie
  /// states `no-store` in its place, since no cache may keep that answer for the next client. A
  /// `GET` states it too where the application says nothing.
  ///
  /// # Errors
  ///
  /// [`ResponseHeaderError`], and then nothing has changed.
  pub fn append(&self, name: &str, value: impl AsRef<[u8]>) -> Result<(), ResponseHeaderError> {
    self.add(name, value.as_ref(), false)
  }

  /// Adds the header `name: value` in the place of each one of that name that the application has
  /// added.
  ///
  /// **A `Cache-Control` is not always stated.** An answer that has an error in it or sets a cookie
  /// states `no-store` in its place, since no cache may keep that answer for the next client. A
  /// `GET` states it too where the application says nothing.
  ///
  /// # Errors
  ///
  /// [`ResponseHeaderError`], and then nothing has changed.
  pub fn insert(&self, name: &str, value: impl AsRef<[u8]>) -> Result<(), ResponseHeaderError> {
    self.add(name, value.as_ref(), true)
  }

  fn add(&self, name: &str, value: &[u8], replaces: bool) -> Result<(), ResponseHeaderError> {
    check(name, value, Of::Operation)?;
    let list = self.0.upgrade().ok_or(ResponseHeaderError::TooLate)?;
    let mut open = lock(&list);
    let open = open.as_mut().ok_or(ResponseHeaderError::TooLate)?;
    open.add(name, value, replaces)
  }
}

/// Why a header was not added to a response.
#[derive(Clone, Copy, PartialEq, Eq, Debug)]
#[non_exhaustive]
pub enum ResponseHeaderError {
  /// The name is no token (RFC 9110 §5.6.2).
  Name,
  /// The application may not state a header of this name. [`ResponseHeaders`] lists them.
  Reserved,
  /// The value has an octet that no field value has, such as a line break (RFC 9110 §5.5).
  Value,
  /// The application has added as many headers as
  /// [`Options::with_max_response_headers`](crate::Options::with_max_response_headers) allows, or as
  /// many octets as
  /// [`Options::with_response_header_bytes_max`](crate::Options::with_response_header_bytes_max)
  /// does.
  Full,
  /// The response takes no more. It was queued, or nobody waits for it: its client has gone, its
  /// principal was withdrawn, or its operation was ended for another reason.
  TooLate,
  /// The operation runs over a WebSocket, or its client asked for an event stream. The head of such
  /// a response is not the operation's to add to.
  Streamed,
}

impl fmt::Display for ResponseHeaderError {
  fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
    f.write_str(match self {
      Self::Name => "the name of the header is no RFC 9110 token",
      Self::Reserved => "the application may not state a header of this name",
      Self::Value => "the value of the header has an octet that no field value has",
      Self::Full => "the response has as many headers of the application's as it may",
      Self::TooLate => "the response takes no more headers",
      Self::Streamed => "an event stream and a WebSocket take no headers from an operation",
    })
  }
}

impl core::error::Error for ResponseHeaderError {}

impl From<Fault> for ResponseHeaderError {
  fn from(fault: Fault) -> Self {
    match fault {
      Fault::Name => Self::Name,
      Fault::Reserved => Self::Reserved,
      Fault::Value => Self::Value,
    }
  }
}

/// The headers of one response, which is `None` once it takes no more.
type Shared = Mutex<Option<Open>>;

/// None of the application's code runs under the lock, so what a panic left behind is whole.
fn lock(list: &Shared) -> MutexGuard<'_, Option<Open>> {
  list.lock().unwrap_or_else(PoisonError::into_inner)
}

/// What was added to a response that still takes headers.
struct Open {
  lines: Vec<Line>,
  /// How many octets of the head `lines` take.
  octets: usize,
  limits: Limits,
}

impl Open {
  const fn new(limits: Limits) -> Self {
    Self {
      lines: Vec::new(),
      octets: 0,
      limits,
    }
  }

  /// Adds a header that was checked. Where it `replaces` those of its name, they are only gone if
  /// it finds room.
  fn add(&mut self, name: &str, value: &[u8], replaces: bool) -> Result<(), ResponseHeaderError> {
    let goes = |line: &Line| line.0.eq_ignore_ascii_case(name);
    let mut count = self.lines.len();
    let mut octets = self.octets;
    if replaces {
      for (name, value) in self.lines.iter().filter(|line| goes(line)) {
        count = count.saturating_sub(1);
        octets = octets.saturating_sub(size(name, value));
      }
    }
    octets = octets.saturating_add(size(name, value));
    if count >= self.limits.count || octets > self.limits.octets {
      return Err(ResponseHeaderError::Full);
    }
    if replaces {
      self.lines.retain(|line| !goes(line));
    }
    self.lines.push((Box::from(name), Box::from(value)));
    self.octets = octets;
    Ok(())
  }
}

/// How many octets of a head the header `name: value` takes, with the end of its line.
const fn size(name: &str, value: &[u8]) -> usize {
  name.len().saturating_add(value.len()).saturating_add(4)
}

/// Where an exchange keeps the headers that its operation adds. The two share it.
///
/// The list is made when somebody first asks for it, so a request that adds nothing pays for the
/// slot alone.
pub(crate) struct Slot {
  /// `None` where the response takes none from an operation: on a socket, and in an event stream.
  limits: Option<Limits>,
  /// `None` in it is a response that was closed before anybody asked.
  list: OnceLock<Option<Arc<Shared>>>,
}

impl Slot {
  pub(crate) const fn new(limits: Option<Limits>) -> Self {
    Self {
      limits,
      list: OnceLock::new(),
    }
  }

  /// A handle that adds to the response, if it still takes any.
  pub(crate) fn handle(&self) -> Result<ResponseHeaders, ResponseHeaderError> {
    let limits = self.limits.ok_or(ResponseHeaderError::Streamed)?;
    let list = self
      .list
      .get_or_init(|| Some(Arc::new(Mutex::new(Some(Open::new(limits))))));
    match list {
      Some(list) if lock(list).is_some() => Ok(ResponseHeaders(Arc::downgrade(list))),
      _ => Err(ResponseHeaderError::TooLate),
    }
  }

  /// Takes nothing more from here on. The first call hands out what was added, and any other
  /// nothing.
  pub(crate) fn close(&self) -> Vec<Line> {
    let list = self.list.get_or_init(|| None).as_ref();
    let open = list.and_then(|list| lock(list).take());
    open.map(|open| open.lines).unwrap_or_default()
  }
}

#[cfg(all(test, feature = "std"))]
mod tests;
