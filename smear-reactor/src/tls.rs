//! TLS, over the application's own configuration.
//!
//! [`Server::serve_tls`](crate::Server::serve_tls) takes a [`ServerConfig`]. [`provider`] helps to
//! make one, and [`rustls`] is the version that it has to be of.

// The loop of a connection is the same as over TCP, and a `TlsWire` tells it what differs:
//
// - **The handshake is a part of the connection.** The machine exists before it, so its idle timer
//   bounds a client that never finishes, and its place under the limits is held meanwhile. Until
//   `Wire::poll_ready` has answered, nothing is read or written.
// - **"Written" is said behind the flush.** rustls takes up to 64 KiB that the socket has not
//   taken, so what a write answers is no progress of the client's. One write is one record at most,
//   and that is how finely progress is told.
// - **An end has its alert, and a cut has none.** RFC 8446 §6.1: without a `close_notify` a client
//   knows that something may be missing. `poll_close` sends it, and the loop calls that for every
//   end. At `TransportState::Abort`, where a body ends with the connection and was cut, the loop
//   calls `Wire::arm_reset` and drops the wire. rustls sends nothing in its drop, and the socket
//   beneath is reset, so that the client reads an error. A response that states its length and was
//   cut has the alert too: there the client can tell by the length.
// - **A client that closes TCP without an alert has ended its input.** Many do. Whether its request
//   was whole is HTTP's to say, by its own framing.
// - **It is a layer over any sockets.** `TlsListener` prepares each as the listener within does,
//   and `TlsWire` resets the wire within. Nothing else of the server knows of TLS.

use core::{
  pin::Pin,
  task::{Context, Poll, ready},
};
use std::{io, net::SocketAddr, sync::Arc};

use futures_rustls::{Accept, TlsAcceptor, server::TlsStream};
use futures_util::io::{AsyncRead, AsyncWrite};
use rustls::{ServerConfig, crypto::CryptoProvider};

pub use rustls;

use crate::{server::Accepts, wire::Wire};

/// The most plaintext of one record (RFC 8446 §5.1).
const RECORD: usize = 16_384;

/// A provider of cryptography for a configuration of your own: the process's default if one is
/// installed, else aws-lc-rs if that is compiled in, else ring. It never panics, where
/// [`ServerConfig::builder`] does if both are compiled in and none is installed.
pub fn provider() -> Arc<CryptoProvider> {
  CryptoProvider::get_default().map_or_else(|| Arc::new(compiled_in()), Arc::clone)
}

#[cfg(feature = "tls-aws-lc-rs")]
fn compiled_in() -> CryptoProvider {
  rustls::crypto::aws_lc_rs::default_provider()
}

#[cfg(not(feature = "tls-aws-lc-rs"))]
#[allow(
  deprecated,
  reason = "it has no post-quantum key exchange, and `tls-ring` asks for it by name"
)]
fn compiled_in() -> CryptoProvider {
  rustls::crypto::ring::default_provider()
}

/// Refuses a configuration by which a client could choose a protocol that is not spoken here, or
/// send a request that is not read.
///
/// # Errors
///
/// [`InvalidInput`](io::ErrorKind::InvalidInput) where it offers a protocol other than `http/1.1`,
/// which a client could agree to and would not get. And where it accepts early data: that comes by
/// a way of its own, which nothing here reads, and a request in it would be lost without a word.
pub(crate) fn check(config: &ServerConfig) -> io::Result<()> {
  if config
    .alpn_protocols
    .iter()
    .any(|protocol| protocol != b"http/1.1")
  {
    let error = "the TLS configuration offers a protocol that is not `http/1.1`";
    return Err(io::Error::new(io::ErrorKind::InvalidInput, error));
  }
  if config.max_early_data_size != 0 {
    let error = "the TLS configuration accepts early data, which this server does not read";
    return Err(io::Error::new(io::ErrorKind::InvalidInput, error));
  }
  Ok(())
}

/// The sockets of another listener, which speak TLS.
pub(crate) struct TlsListener<L> {
  listener: L,
  acceptor: TlsAcceptor,
}

impl<L> TlsListener<L> {
  pub(crate) fn new(listener: L, config: Arc<ServerConfig>) -> Self {
    Self {
      listener,
      acceptor: TlsAcceptor::from(config),
    }
  }
}

impl<L: Accepts> Accepts for TlsListener<L> {
  type Runtime = L::Runtime;
  type Socket = L::Socket;
  type Stream = TlsWire<L::Stream>;

  fn accept(&self) -> impl Future<Output = io::Result<(Self::Socket, SocketAddr)>> + Send {
    self.listener.accept()
  }

  /// Begins the handshake, and does not wait for it: a client that is slow at it delays no other.
  fn prepare(&self, socket: Self::Socket) -> io::Result<Self::Stream> {
    let socket = self.listener.prepare(socket)?;
    Ok(TlsWire::Handshaking(self.acceptor.accept(socket)))
  }
}

/// One TLS connection, from its first octet.
pub(crate) enum TlsWire<S> {
  Handshaking(Accept<S>),
  Ready(TlsStream<S>),
}

impl<S: Wire> TlsWire<S> {
  /// The stream, once the handshake is over. The loop asks for it no sooner.
  fn stream(self: Pin<&mut Self>) -> io::Result<Pin<&mut TlsStream<S>>> {
    match self.get_mut() {
      Self::Ready(stream) => Ok(Pin::new(stream)),
      Self::Handshaking(_) => Err(io::ErrorKind::NotConnected.into()),
    }
  }
}

impl<S: Wire> AsyncRead for TlsWire<S> {
  fn poll_read(
    self: Pin<&mut Self>,
    cx: &mut Context<'_>,
    into: &mut [u8],
  ) -> Poll<io::Result<usize>> {
    self.stream()?.poll_read(cx, into)
  }
}

impl<S: Wire> AsyncWrite for TlsWire<S> {
  fn poll_write(
    self: Pin<&mut Self>,
    cx: &mut Context<'_>,
    octets: &[u8],
  ) -> Poll<io::Result<usize>> {
    self.stream()?.poll_write(cx, octets)
  }

  fn poll_flush(self: Pin<&mut Self>, cx: &mut Context<'_>) -> Poll<io::Result<()>> {
    self.stream()?.poll_flush(cx)
  }

  /// Sends the alert, and then ends this side's half. Reading goes on. In the handshake there is
  /// nothing to end but the socket, which goes with the drop.
  fn poll_close(self: Pin<&mut Self>, cx: &mut Context<'_>) -> Poll<io::Result<()>> {
    match self.get_mut() {
      Self::Ready(stream) => Pin::new(stream).poll_close(cx),
      Self::Handshaking(_) => Poll::Ready(Ok(())),
    }
  }
}

impl<S: Wire> Wire for TlsWire<S> {
  const WRITE_MAX: usize = RECORD;

  fn poll_ready(&mut self, cx: &mut Context<'_>) -> Poll<io::Result<()>> {
    if let Self::Handshaking(accept) = self {
      let stream = ready!(Pin::new(accept).poll(cx))?;
      *self = Self::Ready(stream);
    }
    Poll::Ready(Ok(()))
  }

  fn is_end(error: &io::Error) -> bool {
    error.kind() == io::ErrorKind::UnexpectedEof
  }

  /// It does nothing in the handshake, which lends no socket. No response has begun there, so there
  /// is none to cut.
  fn arm_reset(&self) {
    if let Self::Ready(stream) = self {
      let (socket, _) = stream.get_ref();
      socket.arm_reset();
    }
  }
}

#[cfg(all(test, feature = "tokio", feature = "tls-aws-lc-rs"))]
mod tests;
