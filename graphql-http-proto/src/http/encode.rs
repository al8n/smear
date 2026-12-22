//! The JSON a response carries, written whole before any of it is sent.

use core::{fmt, num::NonZeroU32};
use std::{string::String, vec::Vec};

use graphql_proto::json::{Error, Json};

/// The most memory a connection keeps between two results.
const KEPT: usize = 16_384;

/// Where a result is written, up to the length a response may have. A result that is refused
/// halfway can still be answered with another status, since none of it was sent.
pub(crate) struct Scratch {
  octets: Vec<u8>,
  most: usize,
  /// The last write would have passed `most`.
  over: bool,
}

/// How writing one result went.
#[derive(Clone, Copy, PartialEq, Eq, Debug)]
pub(crate) enum Written {
  /// All of it is there.
  Whole,
  /// It is longer than a response may be.
  TooLarge,
  /// It has no JSON form, as a `Float` that is not finite has none, or no room was left for it.
  Unwritable,
}

impl Scratch {
  pub(crate) fn new(most: NonZeroU32) -> Self {
    Self {
      octets: Vec::new(),
      most: usize::try_from(most.get()).unwrap_or(usize::MAX),
      over: false,
    }
  }

  /// Writes one result with `write`, in place of what was here.
  pub(crate) fn fill(&mut self, write: impl FnOnce(&mut Self) -> Result<(), Error>) -> Written {
    self.octets.clear();
    self.over = false;
    match write(self) {
      Ok(()) => Written::Whole,
      Err(_) if self.over => Written::TooLarge,
      Err(_) => Written::Unwritable,
    }
  }

  /// Takes what was written, until [`put_back`](Self::put_back).
  pub(crate) fn take(&mut self) -> Vec<u8> {
    core::mem::take(&mut self.octets)
  }

  /// Keeps the memory of `octets` for the next result, or a little of it after a large one.
  pub(crate) fn put_back(&mut self, mut octets: Vec<u8>) {
    octets.clear();
    octets.shrink_to(KEPT);
    self.octets = octets;
  }
}

impl fmt::Write for Scratch {
  fn write_str(&mut self, s: &str) -> fmt::Result {
    if s.len() > self.most.saturating_sub(self.octets.len()) {
      self.over = true;
      return Err(fmt::Error);
    }
    self.octets.extend_from_slice(s.as_bytes());
    Ok(())
  }
}

/// Said in the place of a result that is longer than a response may be.
pub(crate) const RESPONSE_TOO_LARGE: &str = "response too large";
/// Said in the place of a result that has no JSON form.
pub(crate) const RESPONSE_UNWRITABLE: &str = "response could not be written";

/// `{"errors":[{"message":…}]}`: what this server itself has to say about a request, in the shape
/// of any other request error.
pub(crate) fn message(text: &str) -> Vec<u8> {
  let mut out = String::new();
  // A `String` refuses no write, and a text has a JSON form.
  let _ = write_message(&mut out, text);
  out.into_bytes()
}

fn write_message(out: &mut String, text: &str) -> Result<(), Error> {
  let mut json = Json::new(out);
  let mut root = json.object()?;
  let mut errors = root.key("errors")?.array()?;
  let mut error = errors.element()?.object()?;
  error.key("message")?.string(text)?;
  error.end()?;
  errors.end()?;
  root.end()
}

#[cfg(all(test, feature = "std"))]
mod tests;
