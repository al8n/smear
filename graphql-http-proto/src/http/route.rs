//! Which of the server's paths a request names.

use crate::Options;

/// A path the server serves.
#[derive(Clone, Copy, PartialEq, Eq, Debug)]
pub(crate) enum Route {
  /// The GraphQL path.
  Graphql,
  /// A path the download prefix covers.
  Download,
}

impl Route {
  /// The route of a request-target's path and query. A target without a path, as `OPTIONS *` has,
  /// names none, and an empty path is `/` (RFC 9110 §4.2.3). Nothing is decoded or normalised.
  pub(crate) fn of(path_and_query: Option<&str>, options: &Options) -> Option<Self> {
    let target = path_and_query?;
    let path = target.split_once('?').map_or(target, |(path, _)| path);
    let path = if path.is_empty() { "/" } else { path };
    if path == options.graphql_path().as_str() {
      return Some(Self::Graphql);
    }
    options
      .download_prefix()
      .is_some_and(|prefix| covers(prefix.as_str(), path))
      .then_some(Self::Download)
  }

  /// The methods it serves besides `OPTIONS`.
  pub(crate) const fn methods(self) -> &'static [&'static str] {
    match self {
      Self::Graphql => &["GET", "POST"],
      Self::Download => &["GET", "HEAD"],
    }
  }

  /// [`methods`](Self::methods), as a preflight's answer lists them.
  pub(crate) const fn methods_value(self) -> &'static str {
    match self {
      Self::Graphql => "GET, POST",
      Self::Download => "GET, HEAD",
    }
  }

  /// Every method it serves, as `Allow` lists them.
  pub(crate) const fn allow_value(self) -> &'static str {
    match self {
      Self::Graphql => "GET, POST, OPTIONS",
      Self::Download => "GET, HEAD, OPTIONS",
    }
  }
}

/// Whether `prefix` covers `path`. It ends at a segment's end: `/files` covers `/files/a` and not
/// `/filesystem`.
fn covers(prefix: &str, path: &str) -> bool {
  path
    .strip_prefix(prefix)
    .is_some_and(|rest| prefix.ends_with('/') || rest.is_empty() || rest.starts_with('/'))
}
