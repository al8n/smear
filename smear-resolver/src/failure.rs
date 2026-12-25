//! What goes wrong, and what a client reads of it.

use core::{convert::Infallible, error::Error, fmt};
use std::{boxed::Box, sync::Arc};

use crate::Utf8Bytes;

#[cfg(test)]
mod tests;

/// Why a field has no value.
///
/// **A client reads its message, and the client's program its code.** An application states both, and
/// a transport sends nothing else of a failure. No error becomes one by itself, so the text of a
/// database reaches nobody by accident. What a client is not to read is given to
/// [`internal`](Self::internal).
///
/// ```
/// use smear_resolver::Failure;
///
/// enum Problem {
///   Disk(std::io::Error),
///   NoSuchProduct,
/// }
///
/// impl From<Problem> for Failure {
///   fn from(problem: Problem) -> Self {
///     match problem {
///       Problem::Disk(error) => Failure::internal(error),
///       Problem::NoSuchProduct => Failure::new("there is no such product").with_code("NOT_FOUND"),
///     }
///   }
/// }
/// ```
///
/// A clone is a count, so the error of a whole level costs no more than that of one parent.
#[derive(Clone)]
pub struct Failure(Arc<Inner>);

#[derive(Clone)]
struct Inner {
  message: Utf8Bytes,
  code: Option<Utf8Bytes>,
  cause: Option<Arc<dyn Error + Send + Sync>>,
}

impl Failure {
  /// A failure of which a client reads `message`.
  pub fn new(message: impl Into<Utf8Bytes>) -> Self {
    Self(Arc::new(Inner {
      message: message.into(),
      code: None,
      cause: None,
    }))
  }

  /// A failure of which a client reads "internal error", and where it stands if a reader answered it
  /// (as `` `after`: internal error ``). Nothing of `cause` is read by a client:
  /// [`Resolver::report`](crate::Resolver::report) is given `cause`.
  ///
  /// An error that cannot leave its thread is given by its text:
  /// `Failure::internal(error.to_string())`.
  pub fn internal(cause: impl Into<Box<dyn Error + Send + Sync>>) -> Self {
    let mut failure = Self::unknown();
    Arc::make_mut(&mut failure.0).cause = Some(cause.into().into());
    failure
  }

  /// An internal error of which nobody knows more.
  pub(crate) fn unknown() -> Self {
    Self::new("internal error")
  }

  /// The same, about what stands at `place` of an input: an argument, a field, or an item of a list.
  /// A reader of a container of your own says by it which item is wrong.
  #[must_use]
  pub fn at(mut self, place: impl fmt::Display) -> Self {
    let inner = Arc::make_mut(&mut self.0);
    inner.message = std::format!("`{place}`: {}", inner.message.as_str()).into();
    self
  }

  /// The same with `code`, by which the program of a client tells it from others.
  #[must_use]
  pub fn with_code(mut self, code: impl Into<Utf8Bytes>) -> Self {
    Arc::make_mut(&mut self.0).code = Some(code.into());
    self
  }

  /// What a client reads.
  pub fn message(&self) -> &str {
    &self.0.message
  }

  /// What the program of a client reads.
  pub fn code(&self) -> Option<&str> {
    self.0.code.as_deref()
  }

  /// What was given to [`internal`](Self::internal). It is for a log, and a transport never sends it.
  pub fn cause(&self) -> Option<&(dyn Error + 'static)> {
    let cause = self.0.cause.as_deref()?;
    Some(cause)
  }
}

/// Prints what a client reads, and `..` where there is a cause: an answer that is printed may reach
/// a client.
impl fmt::Debug for Failure {
  fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
    let mut shown = f.debug_struct("Failure");
    shown.field("message", &self.message());
    shown.field("code", &self.code());
    match self.cause() {
      Some(_) => shown.finish_non_exhaustive(),
      None => shown.finish(),
    }
  }
}

/// Prints what a client reads.
impl fmt::Display for Failure {
  fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
    f.write_str(self.message())
  }
}

impl Error for Failure {
  /// Its [`cause`](Failure::cause), for a log. A transport never sends it.
  fn source(&self) -> Option<&(dyn Error + 'static)> {
    self.cause()
  }
}

/// For resolvers that never fail: `type Error = Infallible`.
impl From<Infallible> for Failure {
  fn from(never: Infallible) -> Self {
    match never {}
  }
}
