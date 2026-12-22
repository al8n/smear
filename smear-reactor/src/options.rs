//! What a server is configured with: [`Options`], and [`Resolved`], which is that once checked.

use core::{fmt, num::NonZeroU32, time::Duration};
use std::sync::Arc;

const fn nz(value: u32) -> NonZeroU32 {
  NonZeroU32::MIN.saturating_add(value.saturating_sub(1))
}

const DEFAULT_MAX_CONNECTIONS: NonZeroU32 = nz(10_000);
const DEFAULT_MAX_CONNECTIONS_PER_ADDRESS: NonZeroU32 = nz(256);
const DEFAULT_MAX_REFUSING: NonZeroU32 = nz(64);
const DEFAULT_REFUSING_TIMEOUT: Duration = Duration::from_secs(2);

/// The options of a server.
///
/// [`resolve`](Self::resolve) checks them together.
#[derive(Clone, PartialEq, Eq, Debug)]
#[cfg_attr(feature = "serde", derive(serde::Serialize, serde::Deserialize))]
#[cfg_attr(feature = "serde", serde(default, deny_unknown_fields))]
pub struct Options {
  machine: graphql_http_proto::Options,
  max_connections: NonZeroU32,
  max_connections_per_address: NonZeroU32,
  max_refusing: NonZeroU32,
  refusing_timeout: Duration,
}

impl Default for Options {
  fn default() -> Self {
    Self::new()
  }
}

impl Options {
  /// Creates the default options.
  pub fn new() -> Self {
    Self {
      machine: graphql_http_proto::Options::new(),
      max_connections: DEFAULT_MAX_CONNECTIONS,
      max_connections_per_address: DEFAULT_MAX_CONNECTIONS_PER_ADDRESS,
      max_refusing: DEFAULT_MAX_REFUSING,
      refusing_timeout: DEFAULT_REFUSING_TIMEOUT,
    }
  }

  /// Sets what each connection's machine is configured with.
  #[must_use]
  pub fn with_machine(mut self, machine: graphql_http_proto::Options) -> Self {
    self.machine = machine;
    self
  }

  /// Sets how many connections are served at once (default 10,000). One holds its place until its
  /// last mutation has ended, which can be after its client has gone.
  #[must_use]
  pub const fn with_max_connections(mut self, max: NonZeroU32) -> Self {
    self.max_connections = max;
    self
  }

  /// Sets how many connections of one address are served at once (default 256).
  ///
  /// An IPv4 client counts as one address, whether it comes to an IPv4 listener or to one for both
  /// families. An IPv6 client is counted by its first 64 bits, since whoever has one such network
  /// has all of its addresses. So the link-local clients of one listener count as one, too.
  #[must_use]
  pub const fn with_max_connections_per_address(mut self, max: NonZeroU32) -> Self {
    self.max_connections_per_address = max;
    self
  }

  /// Sets how many connections over a limit are answered 503 at once (default 64). Any more are
  /// closed without an answer.
  #[must_use]
  pub const fn with_max_refusing(mut self, max: NonZeroU32) -> Self {
    self.max_refusing = max;
    self
  }

  /// Sets how long a client that is refused may take over each step: to send its request, to read
  /// the 503 and to close (default 2 s). Zero is refused by [`resolve`](Self::resolve).
  #[must_use]
  pub const fn with_refusing_timeout(mut self, timeout: Duration) -> Self {
    self.refusing_timeout = timeout;
    self
  }

  /// Checks the options together.
  ///
  /// # Errors
  ///
  /// [`OptionsError`], for the first thing that cannot be served.
  pub fn resolve(self) -> Result<Resolved, OptionsError> {
    let Self {
      machine,
      max_connections,
      max_connections_per_address,
      max_refusing,
      refusing_timeout,
    } = self;
    if refusing_timeout.is_zero() {
      return Err(OptionsError::NoRefusingTimeout);
    }
    // A connection that is refused runs the whole table of timers. It waits for its first octet on
    // the idle timer and lingers behind its 503, and only the window of the minimum rate ends a
    // client that reads one octet every second.
    let refusing = machine
      .clone()
      .with_header_timeout(refusing_timeout)
      .with_idle_timeout(refusing_timeout)
      .with_linger_timeout(refusing_timeout)
      .with_write_stall_timeout(refusing_timeout)
      .with_rate_window(refusing_timeout);
    Ok(Resolved {
      machine: Arc::new(machine),
      refusing: Arc::new(refusing),
      max_connections,
      max_connections_per_address,
      max_refusing,
    })
  }
}

/// Options that have been checked together.
#[derive(Clone, PartialEq, Eq, Debug)]
pub struct Resolved {
  /// What a connection that is served runs under.
  pub(crate) machine: Arc<graphql_http_proto::Options>,
  /// What a connection over a limit runs under, which is answered 503.
  pub(crate) refusing: Arc<graphql_http_proto::Options>,
  pub(crate) max_connections: NonZeroU32,
  pub(crate) max_connections_per_address: NonZeroU32,
  pub(crate) max_refusing: NonZeroU32,
}

/// Why [`Options`] were refused.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
#[non_exhaustive]
pub enum OptionsError {
  /// `refusing_timeout` is zero, which the machine reads as no limit: a refused client would hold
  /// its place for ever.
  NoRefusingTimeout,
}

impl fmt::Display for OptionsError {
  fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
    f.write_str(match self {
      Self::NoRefusingTimeout => "`refusing_timeout` is zero, and a refused client needs a limit",
    })
  }
}

impl core::error::Error for OptionsError {}

#[cfg(test)]
mod tests;
