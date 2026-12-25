//! A socket, as the loop of a connection needs it.

use core::{
  task::{Context, Poll},
  time::Duration,
};
use std::io;

use agnostic_net::TcpStream;
use futures_util::io::{AsyncRead, AsyncWrite};

/// A socket, as the loop needs it.
///
/// `poll_close` ends this side's half and leaves the client's open.
pub(crate) trait Wire: AsyncRead + AsyncWrite + Unpin + Send {
  /// The most octets of one write. A write is flushed before it is reported, so this is also how
  /// often a slow reader shows progress.
  const WRITE_MAX: usize;

  /// Whether octets may be read or written yet. Ready at once, unless the wire has a handshake.
  /// It is asked again in every pass after that.
  fn poll_ready(&mut self, _cx: &mut Context<'_>) -> Poll<io::Result<()>> {
    Poll::Ready(Ok(()))
  }

  /// Whether a read error is the peer closing without a word, which is the end of input.
  fn is_end(error: &io::Error) -> bool;

  /// Makes the drop of this socket a reset rather than an end.
  fn arm_reset(&self);
}

impl<S: TcpStream> Wire for S {
  // The kernel takes what it has room for, and there is nothing to flush.
  const WRITE_MAX: usize = usize::MAX;

  fn is_end(_: &io::Error) -> bool {
    false
  }

  fn arm_reset(&self) {
    // The client of a socket that refuses this sees an end where there was a cut. Nothing more can
    // be done about that.
    let _ = self.set_linger(Some(Duration::ZERO));
  }
}
