//! What an application writes, and what the server tells it.

use std::{boxed::Box, io, net::SocketAddr};

use bytes_1::Bytes;
use futures_util::{
  future::{BoxFuture, ready},
  stream::BoxStream,
};
use graphql_http_proto::{
  App, AuthInput, Authorized, Denial, DownloadError, Event, RequestContext, Ticket,
};
use graphql_proto::{
  FieldRequest, Owned, SourceField,
  session::{FieldCx, FieldError},
};

use crate::{Download, DownloadRequest, Uploads};

/// One connection of a server.
///
/// The ids come from one counter for the server's life, and none is given twice.
#[derive(Clone, Copy, PartialEq, Eq, PartialOrd, Ord, Hash, Debug)]
pub struct ConnectionId(u64);

impl ConnectionId {
  /// The first id a server gives.
  pub(crate) const FIRST: Self = Self(0);

  /// The number, for the names of what a connection has.
  pub(crate) const fn number(self) -> u64 {
    self.0
  }

  /// The id behind this one.
  pub(crate) const fn next(self) -> Self {
    Self(self.0.saturating_add(1))
  }
}

/// The application: who is asking, and what each field is.
///
/// One value serves every connection. Each future is `'static`, so it holds what it needs, as a
/// clone of an `Arc`.
pub trait AsyncHandler<A: App<Peer = SocketAddr>>: Send + Sync + 'static {
  /// An operation begins: returns the space its values live in, and the value its root fields are
  /// resolved from. See [`Handler::begin`](graphql_http_proto::Handler::begin).
  ///
  /// `uploads` are the files of its request. A space that keeps a clone can turn the number that an
  /// upload scalar is given into the file.
  ///
  /// One whose principal has expired or was revoked by then never gets here.
  fn begin(&self, cx: &RequestContext<A>, uploads: &Uploads) -> (A::Space, A::Value);

  /// One field.
  fn field(
    &self,
    cx: &mut FieldCx<'_, Bytes, A::Space, RequestContext<A>>,
    field: &FieldRequest<'_, 'static, Bytes, A::Value, Owned<Bytes>>,
  ) -> Answer<A::Value>;

  /// A subscription's source: a stream, pulled one item at a time.
  fn source(
    &self,
    cx: &mut FieldCx<'_, Bytes, A::Space, RequestContext<A>>,
    field: &SourceField<'_, 'static, Bytes, A::Value, Owned<Bytes>>,
  ) -> SourceAnswer<A::Value>;

  /// Who is asking. `connection` and `ticket` are what [`Revoker::revoke`](crate::Revoker::revoke)
  /// takes. One ticket is current on a connection at a time, so an application that revokes keeps
  /// the last one of each.
  ///
  /// Nothing bounds the answer: a client that has closed its side still waits for it, and holds its
  /// place under the limits. Put a time of your own around what this awaits.
  fn authenticate(
    &self,
    connection: ConnectionId,
    ticket: Ticket,
    peer: SocketAddr,
    input: AuthInput,
  ) -> BoxFuture<'static, Result<Authorized<A::Principal>, Denial>>;

  /// Opens a download. It is asked only under the machine's `download_prefix`, and by default there
  /// is nothing to download.
  ///
  /// Nothing bounds the answer, as with [`authenticate`](Self::authenticate).
  fn open_download(
    &self,
    _connection: ConnectionId,
    _request: DownloadRequest<A>,
  ) -> BoxFuture<'static, Result<Download, DownloadError>> {
    Box::pin(ready(Err(DownloadError::NotFound)))
  }

  /// Something worth a log line or a counter. Does nothing by default.
  ///
  /// It is called where the thing happened, on a connection's task or on the one that accepts, so
  /// it returns soon. A panic in it for a [`ServerEvent::Connection`] ends that connection, as one
  /// in [`field`](Self::field) does. A panic for anything else is caught.
  fn event(&self, _event: ServerEvent<'_>) {}
}

/// What the server tells the application beside its questions.
#[derive(Clone, Copy, Debug)]
#[non_exhaustive]
pub enum ServerEvent<'a> {
  /// A notice of one connection.
  Connection {
    /// The connection.
    connection: ConnectionId,
    /// What it says.
    event: &'a Event,
  },
  /// The connection has ended: its id means nothing any more. Once for each connection that was
  /// served, after its last event.
  ///
  /// Its client can have gone before: a mutation that has begun runs on for a time of its own, and
  /// the connection lasts as long. Its place under the limits is free by now, unless a file that it
  /// stored is still being written, read or deleted.
  Closed {
    /// The connection.
    connection: ConnectionId,
  },
  /// A socket over one of the limits. It has no id, and nothing else is said about it.
  Refused {
    /// Its client.
    peer: SocketAddr,
    /// It is told 503. Otherwise it is closed at once.
    answered: bool,
  },
  /// Accepting a socket failed, or making an accepted one ready. The server goes on.
  AcceptFailed {
    /// Why.
    error: &'a io::Error,
  },
}

/// What a field is, now or later.
pub enum Answer<V> {
  /// The field has its value, or its error.
  Now(Result<V, FieldError<V>>),
  /// It will. The future runs as a task of its own, and ends with the operation.
  Later(BoxFuture<'static, Result<V, FieldError<V>>>),
}

/// The events of a subscription's source. An error is its last.
pub type SourceStream<V> = BoxStream<'static, Result<V, FieldError<V>>>;

/// The source of a subscription, now or later.
pub enum SourceAnswer<V> {
  /// The source is open, or cannot be opened.
  Now(Result<SourceStream<V>, FieldError<V>>),
  /// It will be.
  Later(BoxFuture<'static, Result<SourceStream<V>, FieldError<V>>>),
}
