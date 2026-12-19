//! Fixture crate that includes and compiles generated trees from `smear-codegen`.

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
pub mod app {
  include!(concat!(env!("OUT_DIR"), "/app.rs"));
}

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
pub mod legacy {
  include!(concat!(env!("OUT_DIR"), "/legacy.rs"));
}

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
pub mod names {
  include!(concat!(env!("OUT_DIR"), "/names.rs"));
}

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
pub mod generic {
  include!(concat!(env!("OUT_DIR"), "/generic.rs"));
}
