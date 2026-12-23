//! Machine configuration: [`Options`], [`RoutePath`], and [`ResponseMedia`].

use core::{fmt, num::NonZeroU32, time::Duration};
use std::{string::String, vec::Vec};

use ::fulmar::proto::{h1, http_semantics::grammar::is_valid_path_and_query};

use crate::cors::{CorsPolicy, HeaderName, Origin};

/// Constructs a compile-time `NonZeroU32` from a positive constant without panicking.
const fn nz(value: u32) -> NonZeroU32 {
  NonZeroU32::MIN.saturating_add(value.saturating_sub(1))
}

const DEFAULT_GRAPHQL_PATH: &str = "/graphql";
const DEFAULT_INPUT_BUFFER_MAX: NonZeroU32 = nz(65_536);
const DEFAULT_TRANSMIT_HIGH_WATER: NonZeroU32 = nz(262_144);
const DEFAULT_WS_FEED_CHUNK: NonZeroU32 = nz(16_384);
const DEFAULT_PLAIN_BODY_MAX: u64 = 1_048_576;
const DEFAULT_UPLOAD_TOTAL_MAX: u64 = 1_073_741_824;
const DEFAULT_MAX_BODY_BYTES: u64 = 1_073_741_824;
const DEFAULT_MAX_CHUNK_FRAMING_BYTES: u64 = 1_048_576;
const DEFAULT_WS_MAX_FRAME: NonZeroU32 = nz(1_048_576);
const DEFAULT_WS_MAX_MESSAGE: NonZeroU32 = nz(1_048_576);
const DEFAULT_WS_KEEPALIVE: Option<Duration> = Some(Duration::from_secs(30));
const DEFAULT_WS_CLOSE_TIMEOUT: Duration = Duration::from_secs(5);
const DEFAULT_PART_HEAD_MAX: NonZeroU32 = nz(8_192);
const DEFAULT_OPERATIONS_MAX: NonZeroU32 = nz(1_048_576);
const DEFAULT_MAP_MAX: NonZeroU32 = nz(65_536);
const DEFAULT_MAX_UPLOADS: u16 = 64;
const DEFAULT_UPLOAD_CREDIT_MAX: NonZeroU32 = nz(262_144);
const DEFAULT_SPOOL_INFLIGHT_MAX: NonZeroU32 = nz(1_048_576);
const DEFAULT_UPLOAD_WAIT_SPOOL: Duration = Duration::from_secs(1);
const DEFAULT_JSON_MAX_DEPTH: NonZeroU32 = nz(64);
const DEFAULT_DOCUMENT_BYTES_MAX: NonZeroU32 = nz(131_072);
const DEFAULT_RESPONSE_BYTES_MAX: NonZeroU32 = nz(16_777_216);
const DEFAULT_MAX_RESPONSE_HEADERS: u16 = 32;
const DEFAULT_RESPONSE_HEADER_BYTES_MAX: NonZeroU32 = nz(8_192);
const DEFAULT_INIT_TIMEOUT: Duration = Duration::from_secs(3);
const DEFAULT_HEADER_TIMEOUT: Duration = Duration::from_secs(10);
const DEFAULT_IDLE_TIMEOUT: Duration = Duration::from_secs(60);
const DEFAULT_BODY_IDLE_TIMEOUT: Duration = Duration::from_secs(30);
const DEFAULT_WRITE_STALL_TIMEOUT: Duration = Duration::from_secs(30);
const DEFAULT_MIN_REQUEST_RATE: NonZeroU32 = nz(1_024);
const DEFAULT_MIN_RESPONSE_RATE: NonZeroU32 = nz(1_024);
const DEFAULT_RATE_WINDOW: Duration = Duration::from_secs(30);
const DEFAULT_SSE_KEEPALIVE: Duration = Duration::from_secs(15);
const DEFAULT_DISCARD_MAX: u64 = 1_048_576;
const DEFAULT_LINGER_TIMEOUT: Duration = Duration::from_secs(5);
const DEFAULT_DRAIN_TIMEOUT: Duration = Duration::from_secs(30);
const DEFAULT_ABANDONED_TIMEOUT: Duration = Duration::from_secs(30);
const DEFAULT_SPLICE_CHUNK_MAX: NonZeroU32 = nz(4_194_304);

/// The smallest input buffer that is honoured. A request head is consumed whole, so a buffer below
/// the largest head `h1-proto` reads would never let some legal requests finish.
const MIN_INPUT_BUFFER_MAX: NonZeroU32 = nz(16_384);
const _: () = assert!(MIN_INPUT_BUFFER_MAX.get() as usize >= h1::MAX_HEAD_BYTES);

/// Default non-simple header names satisfying the CSRF check.
const DEFAULT_CSRF_HEADERS: &[&str] = &[
  "GraphQL-Require-Preflight",
  "Apollo-Require-Preflight",
  "X-Apollo-Operation-Name",
];

fn default_graphql_path() -> RoutePath {
  RoutePath(String::from(DEFAULT_GRAPHQL_PATH))
}

fn default_csrf_headers() -> Vec<HeaderName> {
  let mut out = Vec::with_capacity(DEFAULT_CSRF_HEADERS.len());
  for &name in DEFAULT_CSRF_HEADERS {
    out.push(HeaderName::from_static(name));
  }
  out
}

/// An error returned when a route path is not a valid origin-form absolute path.
#[derive(Clone, Copy, PartialEq, Eq, Debug)]
#[non_exhaustive]
pub enum RoutePathError {
  /// The path was empty or did not start with `/`.
  MissingLeadingSlash,
  /// The path contained a `?` query delimiter.
  ContainsQuery,
  /// The path contained a `#` fragment delimiter.
  ContainsFragment,
  /// The path contained bytes outside RFC 3986 path characters or a malformed `%XX` escape.
  InvalidPath,
}

impl fmt::Display for RoutePathError {
  fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
    match self {
      Self::MissingLeadingSlash => f.write_str("route path must start with `/`"),
      Self::ContainsQuery => f.write_str("route path must not contain a `?` query"),
      Self::ContainsFragment => f.write_str("route path must not contain a `#` fragment"),
      Self::InvalidPath => f.write_str("route path contains invalid RFC 3986 path characters"),
    }
  }
}

impl core::error::Error for RoutePathError {}

/// An origin-form absolute path: starts with `/`, holds no `?` and no `#`, and uses only
/// RFC 3986 path characters checked by `http-semantics`'s target grammar.
///
/// Validated at construction and, under `serde`, at deserialisation.
#[derive(Clone, PartialEq, Eq, PartialOrd, Ord, Hash, Debug)]
pub struct RoutePath(String);

impl RoutePath {
  /// Validates `path` as an origin-form absolute path.
  ///
  /// # Errors
  ///
  /// Returns [`RoutePathError`] if `path` is empty, does not start with `/`, contains `?` or `#`,
  /// or fails RFC 3986 path character / percent-escape validation.
  pub fn new(path: &str) -> Result<Self, RoutePathError> {
    if !path.starts_with('/') {
      return Err(RoutePathError::MissingLeadingSlash);
    }
    if path.contains('?') {
      return Err(RoutePathError::ContainsQuery);
    }
    if path.contains('#') {
      return Err(RoutePathError::ContainsFragment);
    }
    if !is_valid_path_and_query(path) {
      return Err(RoutePathError::InvalidPath);
    }
    Ok(Self(String::from(path)))
  }

  /// The validated path string.
  #[inline]
  pub fn as_str(&self) -> &str {
    &self.0
  }
}

impl fmt::Display for RoutePath {
  fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
    f.write_str(&self.0)
  }
}

impl AsRef<str> for RoutePath {
  #[inline]
  fn as_ref(&self) -> &str {
    &self.0
  }
}

#[cfg(feature = "serde")]
impl serde::Serialize for RoutePath {
  fn serialize<S: serde::Serializer>(&self, serializer: S) -> Result<S::Ok, S::Error> {
    serializer.serialize_str(&self.0)
  }
}

#[cfg(feature = "serde")]
impl<'de> serde::Deserialize<'de> for RoutePath {
  fn deserialize<D: serde::Deserializer<'de>>(deserializer: D) -> Result<Self, D::Error> {
    let raw = String::deserialize(deserializer)?;
    Self::new(&raw).map_err(serde::de::Error::custom)
  }
}

/// Which JSON media type an HTTP request with an absent `Accept` field negotiates.
#[derive(Clone, Copy, PartialEq, Eq, Hash, Debug, Default)]
#[cfg_attr(feature = "serde", derive(serde::Serialize, serde::Deserialize))]
#[non_exhaustive]
pub enum ResponseMedia {
  /// `application/json; charset=utf-8` (the default).
  #[default]
  Json,
  /// `application/graphql-response+json; charset=utf-8`.
  GraphqlResponseJson,
}

/// Configuration for one `Connection` state machine.
///
/// Every field is private and starts at its default. Under `serde`, omitted fields take their
/// defaults, unknown fields are refused, and [`RoutePath`], [`Origin`], [`HeaderName`] and
/// [`CorsPolicy`] are validated as they deserialise.
#[derive(Clone, PartialEq, Eq, Debug)]
#[cfg_attr(feature = "serde", derive(serde::Serialize, serde::Deserialize))]
#[cfg_attr(feature = "serde", serde(deny_unknown_fields))]
pub struct Options {
  #[cfg_attr(feature = "serde", serde(default = "default_graphql_path"))]
  graphql_path: RoutePath,
  #[cfg_attr(feature = "serde", serde(default))]
  download_prefix: Option<RoutePath>,
  #[cfg_attr(feature = "serde", serde(default = "default_input_buffer_max"))]
  input_buffer_max: NonZeroU32,
  #[cfg_attr(feature = "serde", serde(default = "default_transmit_high_water"))]
  transmit_high_water: NonZeroU32,
  #[cfg_attr(feature = "serde", serde(default = "default_ws_feed_chunk"))]
  ws_feed_chunk: NonZeroU32,
  #[cfg_attr(feature = "serde", serde(default = "default_plain_body_max"))]
  plain_body_max: u64,
  #[cfg_attr(feature = "serde", serde(default = "default_upload_total_max"))]
  upload_total_max: u64,
  #[cfg_attr(feature = "serde", serde(default = "default_max_body_bytes"))]
  max_body_bytes: u64,
  #[cfg_attr(feature = "serde", serde(default = "default_max_chunk_framing_bytes"))]
  max_chunk_framing_bytes: u64,
  #[cfg_attr(feature = "serde", serde(default = "default_ws_max_frame"))]
  ws_max_frame: NonZeroU32,
  #[cfg_attr(feature = "serde", serde(default = "default_ws_max_message"))]
  ws_max_message: NonZeroU32,
  #[cfg_attr(feature = "serde", serde(default = "default_ws_keepalive"))]
  ws_keepalive: Option<Duration>,
  #[cfg_attr(feature = "serde", serde(default = "default_ws_close_timeout"))]
  ws_close_timeout: Duration,
  #[cfg_attr(feature = "serde", serde(default = "default_part_head_max"))]
  part_head_max: NonZeroU32,
  #[cfg_attr(feature = "serde", serde(default = "default_operations_max"))]
  operations_max: NonZeroU32,
  #[cfg_attr(feature = "serde", serde(default = "default_map_max"))]
  map_max: NonZeroU32,
  #[cfg_attr(feature = "serde", serde(default = "default_max_uploads"))]
  max_uploads: u16,
  #[cfg_attr(feature = "serde", serde(default))]
  bytes_per_upload: Option<u64>,
  #[cfg_attr(feature = "serde", serde(default = "default_upload_credit_max"))]
  upload_credit_max: NonZeroU32,
  #[cfg_attr(feature = "serde", serde(default = "default_spool_inflight_max"))]
  spool_inflight_max: NonZeroU32,
  #[cfg_attr(feature = "serde", serde(default = "default_upload_wait_spool"))]
  upload_wait_spool: Duration,
  #[cfg_attr(feature = "serde", serde(default = "default_json_max_depth"))]
  json_max_depth: NonZeroU32,
  #[cfg_attr(feature = "serde", serde(default = "default_document_bytes_max"))]
  document_bytes_max: NonZeroU32,
  #[cfg_attr(feature = "serde", serde(default = "default_response_bytes_max"))]
  response_bytes_max: NonZeroU32,
  #[cfg_attr(feature = "serde", serde(default = "default_max_response_headers"))]
  max_response_headers: u16,
  #[cfg_attr(
    feature = "serde",
    serde(default = "default_response_header_bytes_max")
  )]
  response_header_bytes_max: NonZeroU32,
  #[cfg_attr(feature = "serde", serde(default = "default_init_timeout"))]
  init_timeout: Duration,
  #[cfg_attr(feature = "serde", serde(default = "default_header_timeout"))]
  header_timeout: Duration,
  #[cfg_attr(feature = "serde", serde(default = "default_idle_timeout"))]
  idle_timeout: Duration,
  #[cfg_attr(feature = "serde", serde(default = "default_body_idle_timeout"))]
  body_idle_timeout: Duration,
  #[cfg_attr(feature = "serde", serde(default = "default_write_stall_timeout"))]
  write_stall_timeout: Duration,
  #[cfg_attr(feature = "serde", serde(default = "default_min_request_rate"))]
  min_request_rate: NonZeroU32,
  #[cfg_attr(feature = "serde", serde(default = "default_min_response_rate"))]
  min_response_rate: NonZeroU32,
  #[cfg_attr(feature = "serde", serde(default = "default_rate_window"))]
  rate_window: Duration,
  #[cfg_attr(feature = "serde", serde(default = "default_sse_keepalive"))]
  sse_keepalive: Duration,
  #[cfg_attr(feature = "serde", serde(default = "default_discard_max"))]
  discard_max: u64,
  #[cfg_attr(feature = "serde", serde(default = "default_linger_timeout"))]
  linger_timeout: Duration,
  #[cfg_attr(feature = "serde", serde(default = "default_drain_timeout"))]
  drain_timeout: Duration,
  #[cfg_attr(feature = "serde", serde(default = "default_abandoned_timeout"))]
  abandoned_timeout: Duration,
  #[cfg_attr(feature = "serde", serde(default = "default_splice_chunk_max"))]
  splice_chunk_max: NonZeroU32,
  #[cfg_attr(feature = "serde", serde(default))]
  cors: CorsPolicy,
  #[cfg_attr(feature = "serde", serde(default))]
  ws_allowed_origins: Option<Vec<Origin>>,
  #[cfg_attr(feature = "serde", serde(default = "default_csrf_headers"))]
  csrf_headers: Vec<HeaderName>,
  #[cfg_attr(feature = "serde", serde(default))]
  absent_accept: ResponseMedia,
  #[cfg_attr(feature = "serde", serde(default))]
  csrf_on_get: bool,
  #[cfg_attr(feature = "serde", serde(default))]
  expiry_ends_downloads: bool,
}

#[cfg(feature = "serde")]
const fn default_input_buffer_max() -> NonZeroU32 {
  DEFAULT_INPUT_BUFFER_MAX
}

#[cfg(feature = "serde")]
const fn default_transmit_high_water() -> NonZeroU32 {
  DEFAULT_TRANSMIT_HIGH_WATER
}

#[cfg(feature = "serde")]
const fn default_ws_feed_chunk() -> NonZeroU32 {
  DEFAULT_WS_FEED_CHUNK
}

#[cfg(feature = "serde")]
const fn default_plain_body_max() -> u64 {
  DEFAULT_PLAIN_BODY_MAX
}

#[cfg(feature = "serde")]
const fn default_upload_total_max() -> u64 {
  DEFAULT_UPLOAD_TOTAL_MAX
}

#[cfg(feature = "serde")]
const fn default_max_body_bytes() -> u64 {
  DEFAULT_MAX_BODY_BYTES
}

#[cfg(feature = "serde")]
const fn default_max_chunk_framing_bytes() -> u64 {
  DEFAULT_MAX_CHUNK_FRAMING_BYTES
}

#[cfg(feature = "serde")]
const fn default_ws_max_frame() -> NonZeroU32 {
  DEFAULT_WS_MAX_FRAME
}

#[cfg(feature = "serde")]
const fn default_ws_max_message() -> NonZeroU32 {
  DEFAULT_WS_MAX_MESSAGE
}

#[cfg(feature = "serde")]
const fn default_ws_keepalive() -> Option<Duration> {
  DEFAULT_WS_KEEPALIVE
}

#[cfg(feature = "serde")]
const fn default_ws_close_timeout() -> Duration {
  DEFAULT_WS_CLOSE_TIMEOUT
}

#[cfg(feature = "serde")]
const fn default_part_head_max() -> NonZeroU32 {
  DEFAULT_PART_HEAD_MAX
}

#[cfg(feature = "serde")]
const fn default_operations_max() -> NonZeroU32 {
  DEFAULT_OPERATIONS_MAX
}

#[cfg(feature = "serde")]
const fn default_map_max() -> NonZeroU32 {
  DEFAULT_MAP_MAX
}

#[cfg(feature = "serde")]
const fn default_max_uploads() -> u16 {
  DEFAULT_MAX_UPLOADS
}

#[cfg(feature = "serde")]
const fn default_upload_credit_max() -> NonZeroU32 {
  DEFAULT_UPLOAD_CREDIT_MAX
}

#[cfg(feature = "serde")]
const fn default_spool_inflight_max() -> NonZeroU32 {
  DEFAULT_SPOOL_INFLIGHT_MAX
}

#[cfg(feature = "serde")]
const fn default_upload_wait_spool() -> Duration {
  DEFAULT_UPLOAD_WAIT_SPOOL
}

#[cfg(feature = "serde")]
const fn default_json_max_depth() -> NonZeroU32 {
  DEFAULT_JSON_MAX_DEPTH
}

#[cfg(feature = "serde")]
const fn default_document_bytes_max() -> NonZeroU32 {
  DEFAULT_DOCUMENT_BYTES_MAX
}

#[cfg(feature = "serde")]
const fn default_response_bytes_max() -> NonZeroU32 {
  DEFAULT_RESPONSE_BYTES_MAX
}

#[cfg(feature = "serde")]
const fn default_max_response_headers() -> u16 {
  DEFAULT_MAX_RESPONSE_HEADERS
}

#[cfg(feature = "serde")]
const fn default_response_header_bytes_max() -> NonZeroU32 {
  DEFAULT_RESPONSE_HEADER_BYTES_MAX
}

#[cfg(feature = "serde")]
const fn default_init_timeout() -> Duration {
  DEFAULT_INIT_TIMEOUT
}

#[cfg(feature = "serde")]
const fn default_header_timeout() -> Duration {
  DEFAULT_HEADER_TIMEOUT
}

#[cfg(feature = "serde")]
const fn default_idle_timeout() -> Duration {
  DEFAULT_IDLE_TIMEOUT
}

#[cfg(feature = "serde")]
const fn default_body_idle_timeout() -> Duration {
  DEFAULT_BODY_IDLE_TIMEOUT
}

#[cfg(feature = "serde")]
const fn default_write_stall_timeout() -> Duration {
  DEFAULT_WRITE_STALL_TIMEOUT
}

#[cfg(feature = "serde")]
const fn default_min_request_rate() -> NonZeroU32 {
  DEFAULT_MIN_REQUEST_RATE
}

#[cfg(feature = "serde")]
const fn default_min_response_rate() -> NonZeroU32 {
  DEFAULT_MIN_RESPONSE_RATE
}

#[cfg(feature = "serde")]
const fn default_rate_window() -> Duration {
  DEFAULT_RATE_WINDOW
}

#[cfg(feature = "serde")]
const fn default_sse_keepalive() -> Duration {
  DEFAULT_SSE_KEEPALIVE
}

#[cfg(feature = "serde")]
const fn default_discard_max() -> u64 {
  DEFAULT_DISCARD_MAX
}

#[cfg(feature = "serde")]
const fn default_linger_timeout() -> Duration {
  DEFAULT_LINGER_TIMEOUT
}

#[cfg(feature = "serde")]
const fn default_drain_timeout() -> Duration {
  DEFAULT_DRAIN_TIMEOUT
}

#[cfg(feature = "serde")]
const fn default_abandoned_timeout() -> Duration {
  DEFAULT_ABANDONED_TIMEOUT
}

#[cfg(feature = "serde")]
const fn default_splice_chunk_max() -> NonZeroU32 {
  DEFAULT_SPLICE_CHUNK_MAX
}

impl Default for Options {
  #[inline]
  fn default() -> Self {
    Self::new()
  }
}

impl Options {
  /// Creates options with every default (`Default` returns the same value).
  pub fn new() -> Self {
    Self {
      graphql_path: default_graphql_path(),
      download_prefix: None,
      input_buffer_max: DEFAULT_INPUT_BUFFER_MAX,
      transmit_high_water: DEFAULT_TRANSMIT_HIGH_WATER,
      ws_feed_chunk: DEFAULT_WS_FEED_CHUNK,
      plain_body_max: DEFAULT_PLAIN_BODY_MAX,
      upload_total_max: DEFAULT_UPLOAD_TOTAL_MAX,
      max_body_bytes: DEFAULT_MAX_BODY_BYTES,
      max_chunk_framing_bytes: DEFAULT_MAX_CHUNK_FRAMING_BYTES,
      ws_max_frame: DEFAULT_WS_MAX_FRAME,
      ws_max_message: DEFAULT_WS_MAX_MESSAGE,
      ws_keepalive: DEFAULT_WS_KEEPALIVE,
      ws_close_timeout: DEFAULT_WS_CLOSE_TIMEOUT,
      part_head_max: DEFAULT_PART_HEAD_MAX,
      operations_max: DEFAULT_OPERATIONS_MAX,
      map_max: DEFAULT_MAP_MAX,
      max_uploads: DEFAULT_MAX_UPLOADS,
      bytes_per_upload: None,
      upload_credit_max: DEFAULT_UPLOAD_CREDIT_MAX,
      spool_inflight_max: DEFAULT_SPOOL_INFLIGHT_MAX,
      upload_wait_spool: DEFAULT_UPLOAD_WAIT_SPOOL,
      json_max_depth: DEFAULT_JSON_MAX_DEPTH,
      document_bytes_max: DEFAULT_DOCUMENT_BYTES_MAX,
      response_bytes_max: DEFAULT_RESPONSE_BYTES_MAX,
      max_response_headers: DEFAULT_MAX_RESPONSE_HEADERS,
      response_header_bytes_max: DEFAULT_RESPONSE_HEADER_BYTES_MAX,
      init_timeout: DEFAULT_INIT_TIMEOUT,
      header_timeout: DEFAULT_HEADER_TIMEOUT,
      idle_timeout: DEFAULT_IDLE_TIMEOUT,
      body_idle_timeout: DEFAULT_BODY_IDLE_TIMEOUT,
      write_stall_timeout: DEFAULT_WRITE_STALL_TIMEOUT,
      min_request_rate: DEFAULT_MIN_REQUEST_RATE,
      min_response_rate: DEFAULT_MIN_RESPONSE_RATE,
      rate_window: DEFAULT_RATE_WINDOW,
      sse_keepalive: DEFAULT_SSE_KEEPALIVE,
      discard_max: DEFAULT_DISCARD_MAX,
      linger_timeout: DEFAULT_LINGER_TIMEOUT,
      drain_timeout: DEFAULT_DRAIN_TIMEOUT,
      abandoned_timeout: DEFAULT_ABANDONED_TIMEOUT,
      splice_chunk_max: DEFAULT_SPLICE_CHUNK_MAX,
      cors: CorsPolicy::default(),
      ws_allowed_origins: None,
      csrf_headers: default_csrf_headers(),
      absent_accept: ResponseMedia::Json,
      csrf_on_get: false,
      expiry_ends_downloads: false,
    }
  }

  /// Sets the GraphQL HTTP and WebSocket route path (default `/graphql`).
  #[must_use]
  pub fn with_graphql_path(mut self, path: RoutePath) -> Self {
    self.graphql_path = path;
    self
  }

  /// Sets the download route prefix (unset by default; GraphQL path wins where covered).
  #[must_use]
  pub fn with_download_prefix(mut self, prefix: RoutePath) -> Self {
    self.download_prefix = Some(prefix);
    self
  }

  /// Sets the maximum input buffer size in bytes (default 64 KiB).
  ///
  /// A value below 16 KiB is read as 16 KiB, the largest request head the server accepts.
  #[must_use]
  pub const fn with_input_buffer_max(mut self, bytes: NonZeroU32) -> Self {
    self.input_buffer_max = bytes;
    self
  }

  /// Sets the transmit queue high-water mark in bytes (default 256 KiB).
  ///
  /// No further result is queued while more than this is. The last one can pass the mark by its own
  /// length, which [`with_response_bytes_max`](Self::with_response_bytes_max) limits.
  #[must_use]
  pub const fn with_transmit_high_water(mut self, bytes: NonZeroU32) -> Self {
    self.transmit_high_water = bytes;
    self
  }

  /// Sets the WebSocket feed slice size in bytes (default 16 KiB). A value above the maximum input
  /// buffer size is read as that size.
  #[must_use]
  pub const fn with_ws_feed_chunk(mut self, bytes: NonZeroU32) -> Self {
    self.ws_feed_chunk = bytes;
    self
  }

  /// Sets the maximum plain JSON request body size in bytes (default 1 MiB).
  ///
  /// Read as at most [`with_max_body_bytes`](Self::with_max_body_bytes), whatever the order of the
  /// calls.
  #[must_use]
  pub const fn with_plain_body_max(mut self, bytes: u64) -> Self {
    self.plain_body_max = bytes;
    self
  }

  /// Sets the maximum multipart upload request body size in bytes (default 1 GiB).
  ///
  /// Read as at most [`with_max_body_bytes`](Self::with_max_body_bytes), whatever the order of the
  /// calls: raise both to accept a larger upload.
  #[must_use]
  pub const fn with_upload_total_max(mut self, bytes: u64) -> Self {
    self.upload_total_max = bytes;
    self
  }

  /// Sets the ceiling on every request body of the connection, in bytes (default 1 GiB).
  ///
  /// It caps both [`with_plain_body_max`](Self::with_plain_body_max) and
  /// [`with_upload_total_max`](Self::with_upload_total_max), and raises neither.
  #[must_use]
  pub const fn with_max_body_bytes(mut self, bytes: u64) -> Self {
    self.max_body_bytes = bytes;
    self
  }

  /// Sets the chunk-framing budget passed to `h1-proto` (default 1 MiB).
  #[must_use]
  pub const fn with_max_chunk_framing_bytes(mut self, bytes: u64) -> Self {
    self.max_chunk_framing_bytes = bytes;
    self
  }

  /// Sets the maximum WebSocket frame payload size in bytes (default 1 MiB).
  #[must_use]
  pub const fn with_ws_max_frame(mut self, bytes: NonZeroU32) -> Self {
    self.ws_max_frame = bytes;
    self
  }

  /// Sets the maximum assembled WebSocket message size in bytes (default 1 MiB).
  #[must_use]
  pub const fn with_ws_max_message(mut self, bytes: NonZeroU32) -> Self {
    self.ws_max_message = bytes;
    self
  }

  /// Sets how long a WebSocket may be quiet before it is sent a ping (default 30 s). `None` and
  /// zero both mean that it never is.
  #[must_use]
  pub const fn with_ws_keepalive(mut self, interval: Option<Duration>) -> Self {
    self.ws_keepalive = interval;
    self
  }

  /// Sets how long the server waits for a client to answer its WebSocket Close (default 5 s). With
  /// zero it does not wait: the connection closes once its own Close is written.
  #[must_use]
  pub const fn with_ws_close_timeout(mut self, timeout: Duration) -> Self {
    self.ws_close_timeout = timeout;
    self
  }

  /// Sets the multipart part-head scratch size in bytes (default 8 KiB).
  #[must_use]
  pub const fn with_part_head_max(mut self, bytes: NonZeroU32) -> Self {
    self.part_head_max = bytes;
    self
  }

  /// Sets the maximum size of the multipart `operations` field in bytes (default 1 MiB).
  #[must_use]
  pub const fn with_operations_max(mut self, bytes: NonZeroU32) -> Self {
    self.operations_max = bytes;
    self
  }

  /// Sets the maximum size of the multipart `map` field in bytes (default 64 KiB).
  #[must_use]
  pub const fn with_map_max(mut self, bytes: NonZeroU32) -> Self {
    self.map_max = bytes;
    self
  }

  /// Sets the maximum number of mapped uploads per request (default 64).
  #[must_use]
  pub const fn with_max_uploads(mut self, count: u16) -> Self {
    self.max_uploads = count;
    self
  }

  /// Sets the maximum number of bytes per uploaded file.
  ///
  /// When unset, a file may be as large as the effective
  /// [`with_upload_total_max`](Self::with_upload_total_max), whatever the order of the calls.
  #[must_use]
  pub const fn with_bytes_per_upload(mut self, bytes: u64) -> Self {
    self.bytes_per_upload = Some(bytes);
    self
  }

  /// Sets the live upload credit ceiling in bytes (default 256 KiB).
  #[must_use]
  pub const fn with_upload_credit_max(mut self, bytes: NonZeroU32) -> Self {
    self.upload_credit_max = bytes;
    self
  }

  /// Sets how many octets of one request the driver may hold to spool and not have written, in all
  /// its files together (default 1 MiB). Nothing more of the request is read meanwhile.
  #[must_use]
  pub const fn with_spool_inflight_max(mut self, bytes: NonZeroU32) -> Self {
    self.spool_inflight_max = bytes;
    self
  }

  /// Sets how long a file waits for its reader to ask for it before it is spooled (default 1 s).
  /// Zero spools at once what nobody has asked for.
  ///
  /// A length that the clock cannot reach is no bound: a resolver that waits for a later file while
  /// nobody reads the one in front of it then waits until its client goes.
  #[must_use]
  pub const fn with_upload_wait_spool(mut self, timeout: Duration) -> Self {
    self.upload_wait_spool = timeout;
    self
  }

  /// Sets the maximum JSON nesting depth (default 64).
  #[must_use]
  pub const fn with_json_max_depth(mut self, depth: NonZeroU32) -> Self {
    self.json_max_depth = depth;
    self
  }

  /// Sets the maximum GraphQL document length in bytes (default 128 KiB).
  #[must_use]
  pub const fn with_document_bytes_max(mut self, bytes: NonZeroU32) -> Self {
    self.document_bytes_max = bytes;
    self
  }

  /// Sets the maximum serialised response length in bytes (default 16 MiB).
  ///
  /// A result is queued whole. So what one connection can hold unwritten is
  /// [`with_transmit_high_water`](Self::with_transmit_high_water) and one whole result, and a client
  /// that reads nothing holds it for [`with_write_stall_timeout`](Self::with_write_stall_timeout).
  /// How many connections a server can take depends on that.
  #[must_use]
  pub const fn with_response_bytes_max(mut self, bytes: NonZeroU32) -> Self {
    self.response_bytes_max = bytes;
    self
  }

  /// Sets how many headers the application may add to one response (default 32). Zero lets it add
  /// none.
  ///
  /// A client can ask for a list whose every item adds one, so there is a limit. Clients have
  /// theirs, and count the server's own beside these, twelve at most.
  #[must_use]
  pub const fn with_max_response_headers(mut self, count: u16) -> Self {
    self.max_response_headers = count;
    self
  }

  /// Sets how many bytes the headers that the application adds to one response may take (default
  /// 8 KiB). Each counts with its name, its value and four more, for the colon, the space and the
  /// end of its line.
  ///
  /// Whatever reads the response has a limit too, which takes the server's own headers in. Node's
  /// client reads 16 KiB. nginx as a proxy reads one page, 4 or 8 KiB, and takes a larger head for
  /// an invalid response, so raise its `proxy_buffer_size` where an application adds as much.
  #[must_use]
  pub const fn with_response_header_bytes_max(mut self, bytes: NonZeroU32) -> Self {
    self.response_header_bytes_max = bytes;
    self
  }

  /// Sets how long a WebSocket may take to send its `connection_init` (default 3 s). Zero is no
  /// limit.
  #[must_use]
  pub const fn with_init_timeout(mut self, timeout: Duration) -> Self {
    self.init_timeout = timeout;
    self
  }

  /// Sets the HTTP request header timeout (default 10 s; zero is no limit).
  #[must_use]
  pub const fn with_header_timeout(mut self, timeout: Duration) -> Self {
    self.header_timeout = timeout;
    self
  }

  /// Sets the HTTP keep-alive idle timeout (default 60 s; zero is no limit).
  #[must_use]
  pub const fn with_idle_timeout(mut self, timeout: Duration) -> Self {
    self.idle_timeout = timeout;
    self
  }

  /// Sets the HTTP request body idle timeout (default 30 s; zero is no limit).
  #[must_use]
  pub const fn with_body_idle_timeout(mut self, timeout: Duration) -> Self {
    self.body_idle_timeout = timeout;
    self
  }

  /// Sets the write-stall timeout (default 30 s; zero is no limit).
  #[must_use]
  pub const fn with_write_stall_timeout(mut self, timeout: Duration) -> Self {
    self.write_stall_timeout = timeout;
    self
  }

  /// Sets the minimum inbound request body rate in bytes per second (default 1 KiB/s).
  #[must_use]
  pub const fn with_min_request_rate(mut self, bytes_per_sec: NonZeroU32) -> Self {
    self.min_request_rate = bytes_per_sec;
    self
  }

  /// Sets the minimum outbound response rate in bytes per second (default 1 KiB/s).
  #[must_use]
  pub const fn with_min_response_rate(mut self, bytes_per_sec: NonZeroU32) -> Self {
    self.min_response_rate = bytes_per_sec;
    self
  }

  /// Sets the measurement window for minimum request and response rates (default 30 s). With zero,
  /// no rate is measured.
  #[must_use]
  pub const fn with_rate_window(mut self, window: Duration) -> Self {
    self.rate_window = window;
    self
  }

  /// Sets the SSE keepalive comment interval (default 15 s; zero disables keepalive).
  #[must_use]
  pub const fn with_sse_keepalive(mut self, interval: Duration) -> Self {
    self.sse_keepalive = interval;
    self
  }

  /// Sets the maximum counted request remainder discarded after an early response (default 1 MiB).
  #[must_use]
  pub const fn with_discard_max(mut self, bytes: u64) -> Self {
    self.discard_max = bytes;
    self
  }

  /// Sets the lingering-close timeout (default 5 s). Zero does not linger: the connection closes
  /// once its last response is written.
  #[must_use]
  pub const fn with_linger_timeout(mut self, timeout: Duration) -> Self {
    self.linger_timeout = timeout;
    self
  }

  /// Sets how long a mutation that has begun may still run once its client is gone or its principal
  /// was revoked (default 30 s). Zero ends it at once.
  ///
  /// A client that has only closed its side of an HTTP connection is not taken for gone:
  /// [`with_abandoned_timeout`](Self::with_abandoned_timeout) says how long it is served. An expiry
  /// counts on a WebSocket alone: over HTTP a request ends with its one result. The grace of a
  /// shutdown can end a mutation earlier.
  ///
  /// A length that the clock cannot reach is no bound at all: such a mutation holds its connection
  /// until it ends, or the server shuts down.
  #[must_use]
  pub const fn with_drain_timeout(mut self, bound: Duration) -> Self {
    self.drain_timeout = bound;
    self
  }

  /// Sets how long an operation still runs once its client has closed its side of an HTTP
  /// connection (default 30 s). Its answer is still written if it comes in time.
  ///
  /// Nobody can tell such a client from one that has gone. Zero takes it for gone at once: what
  /// waits for anything then is not answered with its result, whoever still reads.
  ///
  /// It counts from the end of the client's input, or from where the operation begins behind that.
  /// It counts too from where the rest of a form is no longer read, since the client's going would
  /// not be noticed from there on.
  /// It bounds a query and a mutation that has begun. On an event stream it bounds the mutation
  /// alone, since anything else ends there with the client's input. A download is not bounded by
  /// it, and neither is a question that the application has not answered.
  #[must_use]
  pub const fn with_abandoned_timeout(mut self, timeout: Duration) -> Self {
    self.abandoned_timeout = timeout;
    self
  }

  /// Sets the maximum payload length of a single splice segment in bytes (default 4 MiB).
  #[must_use]
  pub const fn with_splice_chunk_max(mut self, bytes: NonZeroU32) -> Self {
    self.splice_chunk_max = bytes;
    self
  }

  /// Sets the HTTP CORS policy (default [`CorsPolicy::default`]).
  #[must_use]
  pub fn with_cors(mut self, cors: CorsPolicy) -> Self {
    self.cors = cors;
    self
  }

  /// Sets the explicit allowed origins for WebSocket upgrades.
  ///
  /// When unset, WebSocket upgrades inherit the explicit entries of [`CorsPolicy`] (never `Any`),
  /// resolved at use regardless of builder call order.
  ///
  /// A WebSocket never accepts the origin `null`, even where the [`CorsPolicy`] admits it. An
  /// upgrade without an `Origin` is not a browser's, and is not judged by this list.
  #[must_use]
  pub fn with_ws_allowed_origins(mut self, origins: Vec<Origin>) -> Self {
    self.ws_allowed_origins = Some(origins);
    self
  }

  /// Sets the non-simple header names that satisfy the CSRF check.
  #[must_use]
  pub fn with_csrf_headers(mut self, headers: Vec<HeaderName>) -> Self {
    self.csrf_headers = headers;
    self
  }

  /// Sets the media type chosen when an HTTP request omits `Accept`
  /// (default [`ResponseMedia::Json`]).
  #[must_use]
  pub const fn with_absent_accept(mut self, media: ResponseMedia) -> Self {
    self.absent_accept = media;
    self
  }

  /// Sets whether GET GraphQL requests require one of the CSRF headers (default `false`).
  #[must_use]
  pub const fn with_csrf_on_get(mut self, on: bool) -> Self {
    self.csrf_on_get = on;
    self
  }

  /// Sets whether a principal's expiry terminates downloads in flight (default `false`).
  #[must_use]
  pub const fn with_expiry_ends_downloads(mut self, on: bool) -> Self {
    self.expiry_ends_downloads = on;
    self
  }

  pub(crate) fn graphql_path(&self) -> &RoutePath {
    &self.graphql_path
  }

  pub(crate) fn download_prefix(&self) -> Option<&RoutePath> {
    self.download_prefix.as_ref()
  }

  /// Effective input buffer maximum, at least [`MIN_INPUT_BUFFER_MAX`].
  pub(crate) const fn input_buffer_max(&self) -> NonZeroU32 {
    if self.input_buffer_max.get() < MIN_INPUT_BUFFER_MAX.get() {
      MIN_INPUT_BUFFER_MAX
    } else {
      self.input_buffer_max
    }
  }

  pub(crate) const fn transmit_high_water(&self) -> NonZeroU32 {
    self.transmit_high_water
  }

  /// Effective WebSocket feed slice, at most the effective input buffer maximum.
  pub(crate) const fn ws_feed_chunk(&self) -> NonZeroU32 {
    let max = self.input_buffer_max();
    if self.ws_feed_chunk.get() < max.get() {
      self.ws_feed_chunk
    } else {
      max
    }
  }

  /// Effective plain body limit, at most `max_body_bytes`.
  pub(crate) const fn plain_body_max(&self) -> u64 {
    self.capped_by_max_body(self.plain_body_max)
  }

  /// The multipart body limit in effect: the one that was set, or `max_body_bytes` where that is
  /// lower. A driver that stores uploads makes room for this much.
  pub const fn upload_total_max(&self) -> u64 {
    self.capped_by_max_body(self.upload_total_max)
  }

  /// `limit`, or the connection's body ceiling when that is lower. `h1-proto` enforces the ceiling
  /// without reporting it, so a limit read above it would be one no request can reach.
  const fn capped_by_max_body(&self, limit: u64) -> u64 {
    if limit < self.max_body_bytes {
      limit
    } else {
      self.max_body_bytes
    }
  }

  pub(crate) const fn max_body_bytes(&self) -> u64 {
    self.max_body_bytes
  }

  pub(crate) const fn max_chunk_framing_bytes(&self) -> u64 {
    self.max_chunk_framing_bytes
  }

  pub(crate) const fn ws_max_frame(&self) -> NonZeroU32 {
    self.ws_max_frame
  }

  pub(crate) const fn ws_max_message(&self) -> NonZeroU32 {
    self.ws_max_message
  }

  pub(crate) const fn ws_keepalive(&self) -> Option<Duration> {
    self.ws_keepalive
  }

  pub(crate) const fn ws_close_timeout(&self) -> Duration {
    self.ws_close_timeout
  }

  pub(crate) const fn part_head_max(&self) -> NonZeroU32 {
    self.part_head_max
  }

  pub(crate) const fn operations_max(&self) -> NonZeroU32 {
    self.operations_max
  }

  pub(crate) const fn map_max(&self) -> NonZeroU32 {
    self.map_max
  }

  /// The most uploads of one request in effect. At 0 no request has any.
  pub const fn max_uploads(&self) -> u16 {
    self.max_uploads
  }

  /// Effective limit per uploaded file: the effective `upload_total_max` when unset.
  pub(crate) const fn bytes_per_upload(&self) -> u64 {
    match self.bytes_per_upload {
      Some(bytes) => bytes,
      None => self.upload_total_max(),
    }
  }

  /// The most octets in effect that one upload's reader may ask for ahead.
  pub const fn upload_credit_max(&self) -> NonZeroU32 {
    self.upload_credit_max
  }

  pub(crate) const fn spool_inflight_max(&self) -> NonZeroU32 {
    self.spool_inflight_max
  }

  pub(crate) const fn upload_wait_spool(&self) -> Duration {
    self.upload_wait_spool
  }

  pub(crate) const fn json_max_depth(&self) -> NonZeroU32 {
    self.json_max_depth
  }

  pub(crate) const fn document_bytes_max(&self) -> NonZeroU32 {
    self.document_bytes_max
  }

  pub(crate) const fn response_bytes_max(&self) -> NonZeroU32 {
    self.response_bytes_max
  }

  pub(crate) const fn max_response_headers(&self) -> u16 {
    self.max_response_headers
  }

  pub(crate) const fn response_header_bytes_max(&self) -> NonZeroU32 {
    self.response_header_bytes_max
  }

  pub(crate) const fn init_timeout(&self) -> Duration {
    self.init_timeout
  }

  pub(crate) const fn header_timeout(&self) -> Duration {
    self.header_timeout
  }

  pub(crate) const fn idle_timeout(&self) -> Duration {
    self.idle_timeout
  }

  pub(crate) const fn body_idle_timeout(&self) -> Duration {
    self.body_idle_timeout
  }

  pub(crate) const fn write_stall_timeout(&self) -> Duration {
    self.write_stall_timeout
  }

  pub(crate) const fn min_request_rate(&self) -> NonZeroU32 {
    self.min_request_rate
  }

  pub(crate) const fn min_response_rate(&self) -> NonZeroU32 {
    self.min_response_rate
  }

  pub(crate) const fn rate_window(&self) -> Duration {
    self.rate_window
  }

  pub(crate) const fn sse_keepalive(&self) -> Duration {
    self.sse_keepalive
  }

  pub(crate) const fn discard_max(&self) -> u64 {
    self.discard_max
  }

  pub(crate) const fn linger_timeout(&self) -> Duration {
    self.linger_timeout
  }

  pub(crate) const fn drain_timeout(&self) -> Duration {
    self.drain_timeout
  }

  pub(crate) const fn abandoned_timeout(&self) -> Duration {
    self.abandoned_timeout
  }

  pub(crate) const fn splice_chunk_max(&self) -> NonZeroU32 {
    self.splice_chunk_max
  }

  pub(crate) fn cors(&self) -> &CorsPolicy {
    &self.cors
  }

  /// Resolved allowed origins for WebSocket upgrades.
  pub(crate) fn ws_allowed_origins(&self) -> &[Origin] {
    match &self.ws_allowed_origins {
      Some(origins) => origins.as_slice(),
      None => self.cors.explicit_origins(),
    }
  }

  pub(crate) fn csrf_headers(&self) -> &[HeaderName] {
    &self.csrf_headers
  }

  pub(crate) const fn absent_accept(&self) -> ResponseMedia {
    self.absent_accept
  }

  pub(crate) const fn csrf_on_get(&self) -> bool {
    self.csrf_on_get
  }

  pub(crate) const fn expiry_ends_downloads(&self) -> bool {
    self.expiry_ends_downloads
  }
}

#[cfg(all(test, feature = "std"))]
mod tests;
