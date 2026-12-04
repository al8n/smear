//! JSON: draft §7.2.1's writer for the draft §7.1 response the executor builds, and RFC 8259's
//! reader for the JSON a request arrives in.
//!
//! Most of this module is `graphql-proto`'s `json`, re-exported here whole, so every path in it is
//! the one a consumer of this crate already writes: [`Json`] and its scoped writers, [`Error`], and
//! the two doors that take a closure for each leaf, [`write_response_with`] and
//! [`write_request_error_result_with`]; and [`read`], which reads one JSON text into a [`Tape`].
//! That module's header has the writer's design, what it costs and what it refuses to guess, and
//! the reader's.
//!
//! # What is this crate's own, and why
//!
//! The door for a value that can write itself: [`WriteJson`], and [`write_response`] and
//! [`write_request_error_result`], which ask it instead of a closure. They stayed here when the
//! writer moved below this facade, because the trait's one implementation in this workspace is for
//! the materialised value tree — `materialized`, behind `materialized-numbers` — and that tree is
//! `smear-parser`'s: the orphan rule lets an implementation for it live only beside a trait of this
//! crate's. A trait in `graphql-proto` would have needed the tree there, behind a feature that
//! crate does not have.

use core::fmt;

#[doc(inline)]
pub use graphql_proto::json::*;

use crate::proto::{RequestErrorResult, Response};

#[cfg(feature = "materialized-numbers")]
#[cfg_attr(docsrs, doc(cfg(feature = "materialized-numbers")))]
pub mod materialized;

/// A value that can write itself as one JSON value.
///
/// Implemented here for the materialised constant value tree at every width (see
/// `materialized`); a driver whose values are self-describing implements it for its own type and
/// gets [`write_response`] for free.
///
/// **A handle is not self-describing**, and that is why [`write_response_with`] exists: a driver
/// whose `V` is an index into a table it owns cannot answer from `&self` alone, so it passes a
/// closure that has the table in scope. This is the same division
/// [`Values`](crate::proto::Values) draws by taking `&self` alongside every value it is
/// asked about, arrived at from the writing side.
pub trait WriteJson {
  /// Writes `self` as exactly one JSON value.
  ///
  /// "Exactly one" is the whole contract, and it is what lets a caller place the value anywhere a
  /// JSON value belongs. An implementation that writes two, or none, produces a document no
  /// bracket count can rescue.
  fn write_json<W: fmt::Write>(&self, out: &mut Json<W>) -> Result<(), Error>;
}

/// Writes a finished draft §7.1 execution result as JSON, each leaf through its own [`WriteJson`].
///
/// [`write_response_with`] with the leaf writer spelled out. `document` is the source text the
/// operation was parsed from, and that door says why it is not optional.
///
/// # Errors
///
/// As [`write_response_with`].
pub fn write_response<W, V>(out: W, response: &Response<'_, V>, document: &str) -> Result<(), Error>
where
  W: fmt::Write,
  V: WriteJson,
{
  write_response_with(out, response, document, |value, json| {
    value.write_json(json)
  })
}

/// Writes a draft §7.1.3 request error result as JSON, each value through its own [`WriteJson`].
///
/// [`write_request_error_result_with`] with the leaf writer spelled out; that door has the rest.
///
/// # Errors
///
/// As [`write_request_error_result_with`].
pub fn write_request_error_result<W, V>(
  out: W,
  result: &RequestErrorResult<V>,
  document: &str,
) -> Result<(), Error>
where
  W: fmt::Write,
  V: WriteJson,
{
  write_request_error_result_with(out, result, document, |value, json| value.write_json(json))
}
