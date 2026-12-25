#![doc = include_str!("../README.md")]
#![cfg_attr(not(feature = "std"), no_std)]
#![cfg_attr(docsrs, feature(doc_cfg))]
#![cfg_attr(docsrs, allow(unused_attributes))]
#![forbid(unsafe_code)]
#![deny(missing_docs)]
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

// The alloc-as-std alias: heap code spells its types `std::boxed::Box`, `std::string::String`,
// `std::vec::Vec`, and so on, which is the real `std` in a `std` build and `alloc` in a build with
// `alloc` alone. On targets without pointer-width atomics no heap module compiles, so the lint is
// allowed on the alias itself.
#[cfg(all(not(feature = "std"), feature = "alloc"))]
#[allow(unused_extern_crates)]
extern crate alloc as std;

#[cfg(feature = "std")]
#[allow(unused_extern_crates)]
extern crate std;

mod action;
mod app;
#[allow(
  dead_code,
  unused_imports,
  reason = "the connection calls this module's crate-private half, and a later task adds it"
)]
mod binding;
mod connection;
#[cfg(all(any(feature = "std", feature = "alloc"), target_has_atomic = "ptr"))]
mod cors;
mod event;
mod fulmar;
#[cfg(all(any(feature = "std", feature = "alloc"), target_has_atomic = "ptr"))]
mod http;
mod ids;
#[cfg(all(any(feature = "std", feature = "alloc"), target_has_atomic = "ptr"))]
mod options;
#[cfg(all(any(feature = "std", feature = "alloc"), target_has_atomic = "ptr"))]
mod request;
#[cfg(all(any(feature = "std", feature = "alloc"), target_has_atomic = "ptr"))]
mod response_headers;
mod time;
#[cfg(all(any(feature = "std", feature = "alloc"), target_has_atomic = "ptr"))]
mod upload_passes;
#[cfg(all(any(feature = "std", feature = "alloc"), target_has_atomic = "ptr"))]
mod ws;

pub use crate::connection::{Splice, Transmit, TransportState};
#[cfg(all(any(feature = "std", feature = "alloc"), target_has_atomic = "ptr"))]
#[cfg_attr(
  docsrs,
  doc(cfg(all(any(feature = "std", feature = "alloc"), target_has_atomic = "ptr")))
)]
pub use crate::{
  connection::Connection,
  cors::{AllowedOrigins, CorsError, CorsPolicy, HeaderName, HeaderNameError, Origin, OriginError},
  fulmar::RequestHead,
  options::{Options, ResponseMedia, RoutePath, RoutePathError},
  upload_passes::UploadPasses,
};
#[cfg(all(any(feature = "std", feature = "alloc"), target_has_atomic = "ptr"))]
#[cfg_attr(
  docsrs,
  doc(cfg(all(any(feature = "std", feature = "alloc"), target_has_atomic = "ptr")))
)]
pub use action::{Action, AuthInput, InitPayload, Representation, UploadContentType};
pub use action::{Body, DownloadError, DownloadMethod, EndReason, SpoolError, UploadError};
pub use app::Principal;
#[cfg(all(any(feature = "std", feature = "alloc"), target_has_atomic = "ptr"))]
#[cfg_attr(
  docsrs,
  doc(cfg(all(any(feature = "std", feature = "alloc"), target_has_atomic = "ptr")))
)]
pub use app::{App, Challenge, Denial, Handler, InvalidChallenge, WriteLeaf};
#[cfg(all(any(feature = "std", feature = "alloc"), target_has_atomic = "ptr"))]
#[cfg_attr(
  docsrs,
  doc(cfg(all(any(feature = "std", feature = "alloc"), target_has_atomic = "ptr")))
)]
pub use binding::{Authorized, ClassConfig, Expiry, RequestContext, SchemaSet};
pub use binding::{SchemaClass, Ticket};
pub use event::{DropReason, Event, LimitKind, StaleKind};
pub use ids::{ExchangeId, PartId, UploadId};
#[cfg(all(any(feature = "std", feature = "alloc"), target_has_atomic = "ptr"))]
#[cfg_attr(
  docsrs,
  doc(cfg(all(any(feature = "std", feature = "alloc"), target_has_atomic = "ptr")))
)]
pub use request::UploadTable;
#[cfg(all(feature = "std", target_has_atomic = "ptr"))]
#[cfg_attr(docsrs, doc(cfg(all(feature = "std", target_has_atomic = "ptr"))))]
pub use response_headers::{ResponseHeaderError, ResponseHeaders};
pub use time::{Instant, Now};

/// The features this crate was compiled with, as constants the facade asserts against.
///
/// **Not public API.** Cargo unifies a package's features across the whole graph, so a second
/// dependency naming this crate directly could switch a capability on behind a `smear` consumer who
/// never asked for it. The facade reads these constants and refuses to compile when one disagrees
/// with its own matching feature.
#[doc(hidden)]
pub mod __features {
  /// `alloc`, as this crate resolved it.
  pub const ALLOC: bool = cfg!(feature = "alloc");
  /// `assert-contracts`, as this crate resolved it.
  pub const ASSERT_CONTRACTS: bool = cfg!(feature = "assert-contracts");
  /// `introspection`, as this crate resolved it.
  pub const INTROSPECTION: bool = cfg!(feature = "introspection");
  /// `serde`, as this crate resolved it.
  pub const SERDE: bool = cfg!(feature = "serde");
  /// `std`, as this crate resolved it.
  pub const STD: bool = cfg!(feature = "std");
}
