//! CORS policy, serialised origins and validated HTTP header names (§10.7).

use core::{
  cmp::Ordering,
  fmt::{self, Write as _},
  hash::{Hash, Hasher},
  time::Duration,
};
use std::{string::String, vec::Vec};

use ::fulmar::proto::http_semantics::grammar::{is_token, is_valid_authority};

/// Default preflight cache lifetime (`Access-Control-Max-Age`), 600 seconds (§10.7, §16.2).
const DEFAULT_MAX_AGE: Duration = Duration::from_secs(600);

/// Default `Access-Control-Allow-Headers` entries (§10.7, revision 2's table).
const DEFAULT_ALLOWED_HEADERS: &[&str] = &[
  "Content-Type",
  "Authorization",
  "GraphQL-Require-Preflight",
  "Apollo-Require-Preflight",
  "X-Apollo-Operation-Name",
];

/// Default `Access-Control-Expose-Headers` entries on GraphQL responses (§10.7).
const DEFAULT_EXPOSE_GRAPHQL: &[&str] = &["Retry-After", "WWW-Authenticate"];

/// Default `Access-Control-Expose-Headers` entries on download responses (§10.7).
const DEFAULT_EXPOSE_DOWNLOADS: &[&str] = &[
  "Content-Length",
  "Content-Range",
  "Accept-Ranges",
  "ETag",
  "Last-Modified",
  "Content-Disposition",
];

/// An error returned when a string is not a valid serialised HTTP origin.
#[derive(Clone, Copy, PartialEq, Eq, Debug)]
#[non_exhaustive]
pub enum OriginError {
  /// The input did not contain a `://` scheme separator.
  MissingScheme,
  /// The scheme did not follow RFC 3986 §3.1 (`ALPHA *( ALPHA / DIGIT / "+" / "-" / "." )`).
  InvalidScheme,
  /// The authority was not a valid RFC 3986 host and optional port.
  InvalidAuthority,
  /// The optional port after `:` was empty or outside `u16`.
  InvalidPort,
  /// The host contained a `%XX` escape, which no browser sends in an `Origin`.
  PercentEncodedHost,
}

impl fmt::Display for OriginError {
  fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
    match self {
      Self::MissingScheme => f.write_str("origin must include a scheme (`scheme://host[:port]`)"),
      Self::InvalidScheme => f.write_str("origin has an invalid RFC 3986 scheme"),
      Self::InvalidAuthority => f.write_str("origin has an invalid authority"),
      Self::InvalidPort => f.write_str("origin has an invalid port"),
      Self::PercentEncodedHost => f.write_str("origin has a percent escape in its host"),
    }
  }
}

impl core::error::Error for OriginError {}

/// A validated serialised HTTP origin (`scheme://host[:port]`, RFC 6454 §6.1).
///
/// Checked at construction and, under `serde`, at deserialisation, and stored as a browser spells
/// it: the scheme and host in lower case, without the scheme's default port or leading zeros in the
/// port. So `https://Example.com:443` and `https://example.com` are one origin. The digits of an
/// IPv6 address are not rewritten; spell it compressed, as in `https://[::1]`.
///
/// Literal `null` and wildcard `*` are configured through [`AllowedOrigins`] rather than as an
/// `Origin`.
#[derive(Clone, PartialEq, Eq, PartialOrd, Ord, Hash, Debug)]
pub struct Origin(String);

/// The port a scheme implies when an origin states none.
fn default_port(scheme: &str) -> Option<u16> {
  if scheme.eq_ignore_ascii_case("https") || scheme.eq_ignore_ascii_case("wss") {
    Some(443)
  } else if scheme.eq_ignore_ascii_case("http") || scheme.eq_ignore_ascii_case("ws") {
    Some(80)
  } else {
    None
  }
}

impl Origin {
  /// Validates `origin` as a tuple origin (`scheme://host[:port]`) and stores its canonical
  /// spelling.
  ///
  /// # Errors
  ///
  /// Returns [`OriginError`] if `origin` lacks a `://` separator, has an invalid RFC 3986 scheme,
  /// carries a path, query, fragment, userinfo, percent escape or invalid host, or states an empty
  /// or out-of-range port.
  pub fn new(origin: &str) -> Result<Self, OriginError> {
    let Some((scheme, authority)) = origin.split_once("://") else {
      return Err(OriginError::MissingScheme);
    };

    let mut scheme_bytes = scheme.bytes();
    let Some(first) = scheme_bytes.next() else {
      return Err(OriginError::InvalidScheme);
    };
    if !first.is_ascii_alphabetic()
      || !scheme_bytes.all(|b| b.is_ascii_alphanumeric() || matches!(b, b'+' | b'-' | b'.'))
    {
      return Err(OriginError::InvalidScheme);
    }

    if !is_valid_authority(authority) {
      return Err(OriginError::InvalidAuthority);
    }

    if authority.contains('%') {
      return Err(OriginError::PercentEncodedHost);
    }

    // The last colon of a valid authority starts its port, unless it is inside an IP literal, which
    // then ends the authority with its bracket.
    let (host, port) = match authority.rsplit_once(':') {
      Some((host, port)) if !port.ends_with(']') => {
        let port = port.parse::<u16>().map_err(|_| OriginError::InvalidPort)?;
        (host, Some(port))
      }
      _ => (authority, None),
    };

    let mut canonical = String::with_capacity(origin.len());
    canonical.push_str(scheme);
    canonical.push_str("://");
    canonical.push_str(host);
    canonical.make_ascii_lowercase();
    if let Some(port) = port
      && default_port(scheme) != Some(port)
    {
      // Writing to a `String` cannot fail.
      let _ = write!(canonical, ":{port}");
    }
    Ok(Self(canonical))
  }

  /// The origin in its canonical spelling.
  #[inline]
  pub fn as_str(&self) -> &str {
    &self.0
  }
}

impl fmt::Display for Origin {
  fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
    f.write_str(&self.0)
  }
}

impl AsRef<str> for Origin {
  #[inline]
  fn as_ref(&self) -> &str {
    &self.0
  }
}

#[cfg(feature = "serde")]
impl serde::Serialize for Origin {
  fn serialize<S: serde::Serializer>(&self, serializer: S) -> Result<S::Ok, S::Error> {
    serializer.serialize_str(&self.0)
  }
}

#[cfg(feature = "serde")]
impl<'de> serde::Deserialize<'de> for Origin {
  fn deserialize<D: serde::Deserializer<'de>>(deserializer: D) -> Result<Self, D::Error> {
    let raw = String::deserialize(deserializer)?;
    Self::new(&raw).map_err(serde::de::Error::custom)
  }
}

/// An error returned when a string is not a valid RFC 9110 §5.6.2 HTTP field name token.
#[derive(Clone, Copy, PartialEq, Eq, Debug)]
#[non_exhaustive]
pub enum HeaderNameError {
  /// The header name was empty or contained bytes outside RFC 9110 §5.6.2 `tchar`.
  InvalidToken,
}

impl fmt::Display for HeaderNameError {
  fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
    match self {
      Self::InvalidToken => f.write_str("header name must be a non-empty RFC 9110 token"),
    }
  }
}

impl core::error::Error for HeaderNameError {}

/// A validated RFC 9110 §5.6.2 HTTP header field name.
///
/// Preserves its validated spelling in [`as_str`](Self::as_str) for response fields while
/// comparing and hashing ASCII case-insensitively per RFC 9110 §5.1.
#[derive(Clone, Debug)]
pub struct HeaderName(String);

impl HeaderName {
  /// Validates `name` as a non-empty RFC 9110 §5.6.2 token (`1*tchar`).
  ///
  /// # Errors
  ///
  /// Returns [`HeaderNameError::InvalidToken`] when `name` is empty or contains any byte outside
  /// RFC 9110 §5.6.2 `tchar`.
  pub fn new(name: &str) -> Result<Self, HeaderNameError> {
    if !is_token(name.as_bytes()) {
      return Err(HeaderNameError::InvalidToken);
    }
    Ok(Self(String::from(name)))
  }

  /// Constructs a `HeaderName` from a compile-time constant known to be a valid RFC 9110 token.
  pub(crate) fn from_static(name: &'static str) -> Self {
    Self(String::from(name))
  }

  /// The field name as validated.
  #[inline]
  pub fn as_str(&self) -> &str {
    &self.0
  }
}

impl PartialEq for HeaderName {
  #[inline]
  fn eq(&self, other: &Self) -> bool {
    self.0.eq_ignore_ascii_case(&other.0)
  }
}

impl Eq for HeaderName {}

impl PartialOrd for HeaderName {
  #[inline]
  fn partial_cmp(&self, other: &Self) -> Option<Ordering> {
    Some(self.cmp(other))
  }
}

impl Ord for HeaderName {
  #[inline]
  fn cmp(&self, other: &Self) -> Ordering {
    self
      .0
      .bytes()
      .map(|b| b.to_ascii_lowercase())
      .cmp(other.0.bytes().map(|b| b.to_ascii_lowercase()))
  }
}

impl Hash for HeaderName {
  fn hash<H: Hasher>(&self, state: &mut H) {
    for b in self.0.bytes() {
      state.write_u8(b.to_ascii_lowercase());
    }
    state.write_u8(0xff);
  }
}

impl fmt::Display for HeaderName {
  fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
    f.write_str(&self.0)
  }
}

impl AsRef<str> for HeaderName {
  #[inline]
  fn as_ref(&self) -> &str {
    &self.0
  }
}

#[cfg(feature = "serde")]
impl serde::Serialize for HeaderName {
  fn serialize<S: serde::Serializer>(&self, serializer: S) -> Result<S::Ok, S::Error> {
    serializer.serialize_str(&self.0)
  }
}

#[cfg(feature = "serde")]
impl<'de> serde::Deserialize<'de> for HeaderName {
  fn deserialize<D: serde::Deserializer<'de>>(deserializer: D) -> Result<Self, D::Error> {
    let raw = String::deserialize(deserializer)?;
    Self::new(&raw).map_err(serde::de::Error::custom)
  }
}

/// Which `Origin` values a [`CorsPolicy`] admits on HTTP routes.
#[derive(Clone, PartialEq, Eq, Debug)]
#[cfg_attr(feature = "serde", derive(serde::Serialize, serde::Deserialize))]
#[cfg_attr(feature = "serde", serde(deny_unknown_fields))]
pub enum AllowedOrigins {
  /// An explicit allow-list of origins, optionally admitting the literal `null` origin.
  List {
    /// Serialised origins admitted by this policy.
    #[cfg_attr(feature = "serde", serde(default))]
    origins: Vec<Origin>,
    /// Whether the literal `null` origin is admitted. Any page can send it, from a sandboxed frame
    /// for one, so it cannot combine with credentials.
    #[cfg_attr(feature = "serde", serde(default))]
    null: bool,
  },
  /// Any origin (`*`). Cannot combine with credentials and never covers WebSocket upgrades.
  Any,
}

impl Default for AllowedOrigins {
  fn default() -> Self {
    Self::List {
      origins: Vec::new(),
      null: false,
    }
  }
}

/// An error returned when constructing an invalid [`CorsPolicy`].
#[derive(Clone, Copy, PartialEq, Eq, Debug)]
#[non_exhaustive]
pub enum CorsError {
  /// [`AllowedOrigins::Any`] cannot combine with `allow_credentials: true`.
  AnyWithCredentials,
  /// An [`AllowedOrigins::List`] that admits `null` cannot combine with `allow_credentials: true`.
  NullWithCredentials,
}

impl fmt::Display for CorsError {
  fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
    match self {
      Self::AnyWithCredentials => {
        f.write_str("`AllowedOrigins::Any` cannot be combined with `allow_credentials: true`")
      }
      Self::NullWithCredentials => {
        f.write_str("the `null` origin cannot be combined with `allow_credentials: true`")
      }
    }
  }
}

impl core::error::Error for CorsError {}

fn header_list(names: &[&'static str]) -> Vec<HeaderName> {
  let mut out = Vec::with_capacity(names.len());
  for &name in names {
    out.push(HeaderName::from_static(name));
  }
  out
}

fn default_allowed_headers() -> Vec<HeaderName> {
  header_list(DEFAULT_ALLOWED_HEADERS)
}

fn default_expose_graphql() -> Vec<HeaderName> {
  header_list(DEFAULT_EXPOSE_GRAPHQL)
}

fn default_expose_downloads() -> Vec<HeaderName> {
  header_list(DEFAULT_EXPOSE_DOWNLOADS)
}

#[cfg(feature = "serde")]
const fn default_max_age() -> Duration {
  DEFAULT_MAX_AGE
}

/// HTTP CORS configuration.
///
/// Neither [`AllowedOrigins::Any`] nor the `null` origin can combine with
/// `allow_credentials: true`, since either would let any page read a credentialed response.
/// [`CorsPolicy::new`] enforces it, and `serde` deserialisation goes through it.
#[derive(Clone, PartialEq, Eq, Debug)]
pub struct CorsPolicy {
  allowed_origins: AllowedOrigins,
  allow_credentials: bool,
  allowed_headers: Vec<HeaderName>,
  expose_graphql: Vec<HeaderName>,
  expose_downloads: Vec<HeaderName>,
  max_age: Duration,
}

impl CorsPolicy {
  /// Builds a policy with the given origin rule and credential flag and the ruled defaults for
  /// header lists and `max_age`.
  ///
  /// # Errors
  ///
  /// When `allow_credentials` is `true`, returns [`CorsError::AnyWithCredentials`] for
  /// [`AllowedOrigins::Any`] and [`CorsError::NullWithCredentials`] for a list that admits `null`.
  pub fn new(allowed_origins: AllowedOrigins, allow_credentials: bool) -> Result<Self, CorsError> {
    if allow_credentials {
      match &allowed_origins {
        AllowedOrigins::Any => return Err(CorsError::AnyWithCredentials),
        AllowedOrigins::List { null: true, .. } => return Err(CorsError::NullWithCredentials),
        AllowedOrigins::List { null: false, .. } => {}
      }
    }
    Ok(Self {
      allowed_origins,
      allow_credentials,
      allowed_headers: default_allowed_headers(),
      expose_graphql: default_expose_graphql(),
      expose_downloads: default_expose_downloads(),
      max_age: DEFAULT_MAX_AGE,
    })
  }

  /// Sets the request headers permitted on CORS preflights.
  #[must_use]
  pub fn with_allowed_headers(mut self, headers: Vec<HeaderName>) -> Self {
    self.allowed_headers = headers;
    self
  }

  /// Sets the response headers exposed on GraphQL responses.
  #[must_use]
  pub fn with_expose_graphql(mut self, headers: Vec<HeaderName>) -> Self {
    self.expose_graphql = headers;
    self
  }

  /// Sets the response headers exposed on download responses.
  #[must_use]
  pub fn with_expose_downloads(mut self, headers: Vec<HeaderName>) -> Self {
    self.expose_downloads = headers;
    self
  }

  /// Sets the preflight `Access-Control-Max-Age` duration.
  #[must_use]
  pub const fn with_max_age(mut self, max_age: Duration) -> Self {
    self.max_age = max_age;
    self
  }

  #[allow(dead_code, reason = "read by the HTTP CORS layer, which PR 8b adds")]
  pub(crate) fn allowed_origins(&self) -> &AllowedOrigins {
    &self.allowed_origins
  }

  #[allow(dead_code, reason = "read by the HTTP CORS layer, which PR 8b adds")]
  pub(crate) const fn allow_credentials(&self) -> bool {
    self.allow_credentials
  }

  #[allow(dead_code, reason = "read by the HTTP CORS layer, which PR 8b adds")]
  pub(crate) fn allowed_headers(&self) -> &[HeaderName] {
    &self.allowed_headers
  }

  #[allow(dead_code, reason = "read by the HTTP CORS layer, which PR 8b adds")]
  pub(crate) fn expose_graphql(&self) -> &[HeaderName] {
    &self.expose_graphql
  }

  #[allow(dead_code, reason = "read by the HTTP CORS layer, which PR 8b adds")]
  pub(crate) fn expose_downloads(&self) -> &[HeaderName] {
    &self.expose_downloads
  }

  #[allow(dead_code, reason = "read by the HTTP CORS layer, which PR 8b adds")]
  pub(crate) const fn max_age(&self) -> Duration {
    self.max_age
  }

  /// The explicitly listed origins, or empty under [`AllowedOrigins::Any`].
  ///
  /// Used when `Options::ws_allowed_origins` is unset: `Any` never covers a WebSocket upgrade
  /// (gate 12, §10.7).
  #[allow(
    dead_code,
    reason = "resolved by Options::ws_allowed_origins and the WebSocket upgrade path"
  )]
  pub(crate) fn explicit_origins(&self) -> &[Origin] {
    match &self.allowed_origins {
      AllowedOrigins::List { origins, .. } => origins.as_slice(),
      AllowedOrigins::Any => &[],
    }
  }
}

impl Default for CorsPolicy {
  fn default() -> Self {
    Self {
      allowed_origins: AllowedOrigins::default(),
      allow_credentials: false,
      allowed_headers: default_allowed_headers(),
      expose_graphql: default_expose_graphql(),
      expose_downloads: default_expose_downloads(),
      max_age: DEFAULT_MAX_AGE,
    }
  }
}

#[cfg(feature = "serde")]
impl serde::Serialize for CorsPolicy {
  fn serialize<S: serde::Serializer>(&self, serializer: S) -> Result<S::Ok, S::Error> {
    #[derive(serde::Serialize)]
    struct Raw<'a> {
      allowed_origins: &'a AllowedOrigins,
      allow_credentials: bool,
      allowed_headers: &'a [HeaderName],
      expose_graphql: &'a [HeaderName],
      expose_downloads: &'a [HeaderName],
      max_age: Duration,
    }
    Raw {
      allowed_origins: &self.allowed_origins,
      allow_credentials: self.allow_credentials,
      allowed_headers: &self.allowed_headers,
      expose_graphql: &self.expose_graphql,
      expose_downloads: &self.expose_downloads,
      max_age: self.max_age,
    }
    .serialize(serializer)
  }
}

#[cfg(feature = "serde")]
impl<'de> serde::Deserialize<'de> for CorsPolicy {
  fn deserialize<D: serde::Deserializer<'de>>(deserializer: D) -> Result<Self, D::Error> {
    #[derive(serde::Deserialize)]
    #[serde(deny_unknown_fields)]
    struct Raw {
      #[serde(default)]
      allowed_origins: AllowedOrigins,
      #[serde(default)]
      allow_credentials: bool,
      #[serde(default = "default_allowed_headers")]
      allowed_headers: Vec<HeaderName>,
      #[serde(default = "default_expose_graphql")]
      expose_graphql: Vec<HeaderName>,
      #[serde(default = "default_expose_downloads")]
      expose_downloads: Vec<HeaderName>,
      #[serde(default = "default_max_age")]
      max_age: Duration,
    }
    let raw = Raw::deserialize(deserializer)?;
    Self::new(raw.allowed_origins, raw.allow_credentials)
      .map(|policy| {
        policy
          .with_allowed_headers(raw.allowed_headers)
          .with_expose_graphql(raw.expose_graphql)
          .with_expose_downloads(raw.expose_downloads)
          .with_max_age(raw.max_age)
      })
      .map_err(serde::de::Error::custom)
  }
}

#[cfg(all(test, feature = "std"))]
mod tests;
