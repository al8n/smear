#![doc = include_str!("../README.md")]
#![forbid(unsafe_code)]
#![deny(missing_docs)]
#![cfg_attr(docsrs, feature(doc_cfg))]
#![cfg_attr(docsrs, allow(unused_attributes))]
#![cfg_attr(
  not(test),
  deny(
    clippy::unwrap_used,
    clippy::expect_used,
    clippy::panic,
    clippy::panic_in_result_fn,
    clippy::indexing_slicing,
    clippy::integer_division,
    clippy::arithmetic_side_effects,
    clippy::unreachable,
    clippy::todo,
    clippy::unimplemented,
    clippy::string_slice
  )
)]

// The loop needs a runtime to run on. Its one caller is the server, and until that is here the loop
// is built for its tests alone.
#[cfg(all(test, feature = "tokio"))]
mod clock;
#[cfg(all(test, feature = "tokio"))]
mod conn;
mod options;
mod shutdown;
#[cfg(all(test, feature = "tokio"))]
mod tests;
#[cfg(all(test, feature = "tokio"))]
mod wire;

pub use options::{Options, OptionsError, Resolved};
pub use shutdown::{Shutdown, ShutdownTrigger, shutdown};
