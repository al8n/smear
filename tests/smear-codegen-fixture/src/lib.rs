//! Fixture crate that includes and compiles generated trees from `smear-codegen`.

use core::cell::Cell;

std::thread_local! {
  static EVAL_COUNTER: Cell<i32> = const { Cell::new(0) };
}

/// Resets the thread-local evaluation-order test counter to zero.
pub fn reset_counter() {
  EVAL_COUNTER.with(|counter| counter.set(0));
}

/// Increments and returns the thread-local evaluation-order test counter (starting from 1).
pub fn next_counter() -> i32 {
  EVAL_COUNTER.with(|counter| {
    let next = counter.get() + 1;
    counter.set(next);
    next
  })
}

/// A column of the row `Row`, of the type `Ty`: what the plugin of the `plugged` tree adds one of for
/// each field.
pub struct Column<Row, Ty> {
  name: &'static str,
  of: core::marker::PhantomData<fn() -> (Row, Ty)>,
}

impl<Row, Ty> Column<Row, Ty> {
  /// The column `name`.
  pub const fn new(name: &'static str) -> Self {
    Self {
      name,
      of: core::marker::PhantomData,
    }
  }

  /// The column's name.
  pub const fn name(&self) -> &'static str {
    self.name
  }
}

/// A wrapper that holds its argument inline, which the `routes` tree's `Wrapper` is routed to.
#[derive(Debug, Clone)]
pub struct Inline<T>(pub T);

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
pub mod routes {
  include!(concat!(env!("OUT_DIR"), "/routes.rs"));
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
pub mod patch {
  include!(concat!(env!("OUT_DIR"), "/patch.rs"));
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
pub mod borrowed {
  include!(concat!(env!("OUT_DIR"), "/borrowed.rs"));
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
pub mod rows {
  include!(concat!(env!("OUT_DIR"), "/rows.rs"));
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
pub mod api {
  include!(concat!(env!("OUT_DIR"), "/api.rs"));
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
pub mod plugged {
  include!(concat!(env!("OUT_DIR"), "/plugged.rs"));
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
pub mod interfaces {
  include!(concat!(env!("OUT_DIR"), "/interfaces.rs"));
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
pub mod unions {
  include!(concat!(env!("OUT_DIR"), "/unions.rs"));
}
