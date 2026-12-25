//! The clocks of the harness.

use core::time::Duration;

use graphql_http_proto::{Instant, Now};

/// A monotonic clock in milliseconds and a wall clock in seconds, both moved by hand.
pub struct TestClock {
  mono: u64,
  unix: i64,
}

impl TestClock {
  /// `mono` 0, and `unix` at Tue, 14 Nov 2023 22:13:20 GMT.
  pub fn new() -> Self {
    Self {
      mono: 0,
      unix: 1_700_000_000,
    }
  }

  pub fn now(&self) -> Now {
    Now {
      mono: Self::instant(self.mono),
      unix: self.unix,
    }
  }

  pub fn mono(&self) -> u64 {
    self.mono
  }

  #[allow(dead_code, reason = "the fuzz targets alone read it")]
  pub fn unix(&self) -> i64 {
    self.unix
  }

  pub fn set_mono(&mut self, ms: u64) {
    self.mono = ms;
  }

  pub fn set_unix(&mut self, unix: i64) {
    self.unix = unix;
  }

  fn instant(ms: u64) -> Instant {
    Instant::from_duration(Duration::from_millis(ms))
  }
}

/// `at` in milliseconds. Every timeout of the options is a whole number of them.
pub fn millis(at: Instant) -> u64 {
  u64::try_from(at.as_duration().as_millis()).unwrap()
}
