//! What time it is for one connection.

use std::time::{SystemTime, UNIX_EPOCH};

use agnostic_lite::{RuntimeLite, time::Instant as RuntimeInstant};
use graphql_http_proto::{Instant, Now};

/// One connection's clock. Its origin is the moment the connection was accepted.
#[derive(Clone, Copy)]
pub(crate) struct Clock<R: RuntimeLite> {
  origin: R::Instant,
}

impl<R: RuntimeLite> Clock<R> {
  /// A clock whose origin is now.
  pub(crate) fn new() -> Self {
    Self { origin: R::now() }
  }

  /// The time since the origin, and the wall clock's.
  pub(crate) fn now(&self) -> Now {
    Now {
      mono: Instant::from_duration(RuntimeInstant::elapsed(&self.origin)),
      unix: unix(SystemTime::now()),
    }
  }

  /// When `deadline` is for the runtime. `None` past what it can say.
  pub(crate) fn at(&self, deadline: Instant) -> Option<R::Instant> {
    RuntimeInstant::checked_add(&self.origin, deadline.as_duration())
  }
}

/// The second since the Unix epoch in which `time` is. It is negative before 1970.
fn unix(time: SystemTime) -> i64 {
  match time.duration_since(UNIX_EPOCH) {
    Ok(since) => i64::try_from(since.as_secs()).unwrap_or(i64::MAX),
    Err(before) => {
      let before = before.duration();
      let begun = u64::from(before.subsec_nanos() > 0);
      let seconds = i64::try_from(before.as_secs().saturating_add(begun));
      seconds.map_or(i64::MIN, i64::saturating_neg)
    }
  }
}

#[cfg(all(test, feature = "tokio"))]
mod tests;
