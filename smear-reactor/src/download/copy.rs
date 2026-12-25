//! A file on its way into the socket.
//!
//! The machine puts a splice point into its queue: "here go `n` octets of the file, from `offset`".
//! The loop asks for some of them before each write, and tells the machine how many the socket has
//! taken, which moves the point. So every question names the octet that goes out next, and that is
//! the one thing gone by here:
//!
//! - **What is kept is a window of the file, and where that begins.** No count is kept of what was
//!   written: after a short write the next question names an octet in the middle of the window, and
//!   the answer starts there.
//! - **An answer is a part of one read,** of at most what is left of the splice point, and never
//!   empty. An empty one would say that the file is over.
//! - **A read is positioned** (`pread`). An application may serve clones of one `File` to many
//!   clients at once. They share one position, so to seek first and then read would give one client
//!   what another one asked for.
//! - **A file that ends early has failed.** Its response said how long it is, so the client can
//!   tell.
//! - **The file and the buffer travel with the read,** which happens on a thread that may block. A
//!   read that is out when the machine lets go of the file ends by itself, and its octets are
//!   dropped. Until then it holds the connection's place under the limits.

use core::{
  num::NonZeroU32,
  pin::Pin,
  task::{Context, Poll, ready},
};
use std::{boxed::Box, fs::File, io, sync::Arc, vec::Vec};

use futures_channel::oneshot;

use crate::{admission::Permit, conn::host::SpliceError, task::Blocking};

/// A file, and the octets of it that were read last.
pub(super) struct SpliceCopy {
  file: Arc<File>,
  /// How much is read at once.
  size: NonZeroU32,
  window: Window,
  /// The read that is out. It has the buffer of `window`, which is empty meanwhile.
  read: Option<oneshot::Receiver<io::Result<Window>>>,
  place: Arc<Permit>,
  blocking: Blocking,
}

/// Octets of a file.
#[derive(Default)]
struct Window {
  /// The first `len` of these are the file's.
  buffer: Vec<u8>,
  len: usize,
  /// Where the first one stands in the file.
  from: u64,
}

impl Window {
  /// The octets from `offset` on, at most `most` of them. None if that octet is not among them.
  fn get(&self, offset: u64, most: u64) -> &[u8] {
    let octets = self.buffer.get(..self.len).unwrap_or(&[]);
    let behind = offset.checked_sub(self.from);
    let start = behind.and_then(|start| usize::try_from(start).ok());
    let octets = start.and_then(|start| octets.get(start..)).unwrap_or(&[]);
    let most = usize::try_from(most).unwrap_or(usize::MAX);
    octets.get(..most).unwrap_or(octets)
  }

  /// Reads up to `most` octets of `file` from `offset` on. It blocks.
  fn fill(mut self, file: &File, offset: u64, most: usize) -> io::Result<Self> {
    if self.buffer.len() < most {
      self.buffer.resize(most, 0);
    }
    let into = self.buffer.get_mut(..most).unwrap_or(&mut []);
    self.len = read_at(file, into, offset)?;
    self.from = offset;
    Ok(self)
  }
}

impl SpliceCopy {
  /// Copies `file`, `size` octets at once. `blocking` runs each read.
  pub(super) fn new(file: File, size: NonZeroU32, place: Arc<Permit>, blocking: Blocking) -> Self {
    Self {
      file: Arc::new(file),
      size,
      window: Window::default(),
      read: None,
      place,
      blocking,
    }
  }

  /// Octets of the file from `offset` on: at least one, and at most `n`, which is not 0.
  pub(super) fn poll(
    &mut self,
    cx: &mut Context<'_>,
    offset: u64,
    n: u64,
  ) -> Poll<Result<&[u8], SpliceError>> {
    if self.read.is_none() && self.window.get(offset, n).is_empty() {
      self.start(offset, n);
    }
    if let Some(read) = &mut self.read {
      // The runtime drops work that it has not begun when it stops.
      let read =
        ready!(Pin::new(read).poll(cx)).unwrap_or_else(|_| Err(io::Error::other("stopped")));
      self.read = None;
      match read {
        Ok(window) => self.window = window,
        Err(_) => return Poll::Ready(Err(SpliceError::Source)),
      }
    }
    let octets = self.window.get(offset, n);
    Poll::Ready(if octets.is_empty() {
      Err(SpliceError::Source)
    } else {
      Ok(octets)
    })
  }

  /// Has the next octets read, no more than are to go out.
  fn start(&mut self, offset: u64, n: u64) {
    let most = n.min(u64::from(self.size.get()));
    let most = usize::try_from(most).unwrap_or(usize::MAX);
    let window = core::mem::take(&mut self.window);
    let file = Arc::clone(&self.file);
    let place = Arc::clone(&self.place);
    let (sender, receiver) = oneshot::channel();
    (self.blocking)(Box::new(move || {
      let read = window.fill(&file, offset, most);
      // The last hold may be this one, and what it holds goes before the answer.
      drop((file, place));
      // The machine may have let go of the file since.
      let _ = sender.send(read);
    }));
    self.read = Some(receiver);
  }
}

/// Reads once from the octet `offset` of `file`, wherever its position is. Nothing is its end.
fn read_at(file: &File, into: &mut [u8], offset: u64) -> io::Result<usize> {
  loop {
    #[cfg(unix)]
    let read = std::os::unix::fs::FileExt::read_at(file, into, offset);
    #[cfg(windows)]
    let read = std::os::windows::fs::FileExt::seek_read(file, into, offset);
    #[cfg(not(any(unix, windows)))]
    let read: io::Result<usize> = Err(io::ErrorKind::Unsupported.into());
    match read {
      Err(error) if error.kind() == io::ErrorKind::Interrupted => {}
      read => return read,
    }
  }
}

#[cfg(all(test, feature = "tokio"))]
mod tests;
