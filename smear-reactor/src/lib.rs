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

mod adapter;
mod admission;
mod clock;
mod conn;
mod download;
mod handler;
mod options;
mod pieces;
mod revoke;
mod server;
mod shutdown;
mod spool;
mod task;
#[cfg(all(test, feature = "tokio"))]
mod tests;
#[cfg(any(feature = "tls-aws-lc-rs", feature = "tls-ring"))]
#[cfg_attr(docsrs, doc(cfg(any(feature = "tls-aws-lc-rs", feature = "tls-ring"))))]
pub mod tls;
mod uploads;
mod wire;

pub use agnostic_net;
pub use bytes_1::Bytes;
pub use download::{Download, DownloadRequest, DownloadSource, PullSource};
pub use futures_util::{future::BoxFuture, stream::BoxStream};
pub use graphql_http_proto::{
  self, App, AuthInput, Authorized, Body, Denial, DownloadError, DownloadMethod, Event,
  Representation, RequestContext, ResponseHeaderError, ResponseHeaders, Ticket, UploadContentType,
  UploadError,
};
pub use graphql_proto::{
  self, FieldRequest, Owned, SourceField,
  session::{FieldCx, FieldError},
};
pub use handler::{
  Answer, AsyncHandler, AuthRequest, ConnectionId, ServerApp, ServerEvent, SourceAnswer,
  SourceStream,
};
pub use options::{Options, OptionsError, Resolved};
pub use revoke::Revoker;
pub use server::Server;
pub use shutdown::{Shutdown, ShutdownTrigger, shutdown};
pub use uploads::{UploadHandle, UploadMetadata, UploadReader, Uploads};
