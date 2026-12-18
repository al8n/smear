//! `OwnedHead` retention: a request head kept past the call that read it.

use ::fulmar::proto::h1::{HeadView, OwnedHead};

/// A request head kept past the call that read it.
///
/// An exchange keeps one, and the application is handed one with each authentication request, each
/// operation's context and each download. It copies the head block once, when the exchange's head is
/// read, so it outlives the connection's input buffer.
///
/// `Debug` prints the method and the path and never a field value, since a request head carries
/// `Authorization` and `Cookie`. The query is not printed either: it can carry a credential.
#[derive(Clone)]
pub struct RequestHead {
  inner: OwnedHead,
}

impl RequestHead {
  /// Copies `view`'s head block.
  #[allow(
    dead_code,
    reason = "called when an exchange keeps its head, which a later task adds"
  )]
  pub(crate) fn keep(view: &HeadView<'_>) -> Self {
    Self {
      inner: OwnedHead::from(*view),
    }
  }

  /// The head as a view, for the upgrade and for preconditions.
  #[allow(
    dead_code,
    reason = "read by the upgrade and by preconditions, which later tasks add"
  )]
  pub(crate) fn view(&self) -> HeadView<'_> {
    self.inner.view()
  }

  /// The first value of the field `name`, matched ASCII case-insensitively.
  pub fn header(&self, name: &str) -> Option<&[u8]> {
    self.inner.view().header(name)
  }

  /// Every value of the field `name`, in arrival order, matched ASCII case-insensitively.
  pub fn headers<'a>(&'a self, name: &'a str) -> impl Iterator<Item = &'a [u8]> + 'a {
    self.inner.view().header_all(name)
  }

  /// The request method, case-sensitive as sent.
  ///
  /// Empty if the head were not a request's, which a head this crate keeps never is.
  pub fn method(&self) -> &str {
    self
      .inner
      .view()
      .request_line()
      .map_or("", |line| line.method)
  }

  /// The request-target's path and query, as sent.
  ///
  /// `None` for asterisk-form (`OPTIONS *`) and authority-form targets. `Some("")` for an
  /// absolute-form target with no path (`http://h`), which routes as `/` (RFC 9110 §4.2.3).
  pub fn path_and_query(&self) -> Option<&str> {
    self
      .inner
      .view()
      .request_line()
      .and_then(|line| line.target.path_and_query())
  }
}

impl core::fmt::Debug for RequestHead {
  fn fmt(&self, f: &mut core::fmt::Formatter<'_>) -> core::fmt::Result {
    let path = self
      .path_and_query()
      .map(|target| target.split_once('?').map_or(target, |(path, _)| path));
    f.debug_struct("RequestHead")
      .field("method", &self.method())
      .field("path", &path)
      .finish_non_exhaustive()
  }
}

#[cfg(all(test, feature = "std"))]
mod tests;
