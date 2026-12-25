//! Holds the Rust items of the schema package `ops`, which trees of other crates name.

#[allow(
  dead_code,
  missing_docs,
  unused_qualifications,
  clippy::style,
  clippy::complexity,
  clippy::perf,
  clippy::pedantic,
  clippy::nursery
)]
pub mod schema {
  include!(concat!(env!("OUT_DIR"), "/ops.rs"));
}
