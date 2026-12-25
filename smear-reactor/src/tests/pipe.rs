//! A socket in memory, with the quirks of real ones.

use core::{
  future::Future,
  pin::Pin,
  task::{Context, Poll, Waker},
};
use std::{
  collections::VecDeque,
  io,
  sync::{Arc, Mutex, MutexGuard},
};

use futures_util::io::{AsyncRead, AsyncWrite};
use tokio::time::{Instant, Sleep, sleep_until};

use crate::wire::Wire;

/// What a flush does.
#[derive(Clone, Copy, PartialEq, Eq, Debug, Default)]
pub(crate) enum Flush {
  #[default]
  Done,
  /// It never ends.
  Never,
  /// It is done, and wakes the task all the same.
  Wakes,
  Fails,
}

/// Both ends of the socket, as the test sees them.
pub(crate) struct Pipe {
  /// What the client sent and the loop has not read.
  sent: VecDeque<u8>,
  /// The client's half is closed.
  half_closed: bool,
  pub(crate) read_fails: bool,
  /// All that the loop wrote.
  pub(crate) received: Vec<u8>,
  /// How many octets in all the client has room for.
  pub(crate) room: usize,
  /// It has none before this.
  pub(crate) full_until: Option<Instant>,
  /// Each write first wakes the task and waits, and is taken when it is asked again.
  pub(crate) wakes_then_waits: bool,
  is_waiting: bool,
  pub(crate) write_fails: bool,
  /// The most octets that one write takes, chosen anew for each by this seed, up to 5,000.
  pub(crate) seed: Option<u64>,
  /// A write is taken, and none of its octets.
  pub(crate) takes_nothing: bool,
  pub(crate) flush: Flush,
  pub(crate) close_never_ends: bool,
  /// It has a handshake that is over at this instant.
  pub(crate) ready_at: Option<Instant>,
  pub(crate) never_ready: bool,

  pub(crate) reads: usize,
  /// How often the loop was told of the end of input.
  pub(crate) ends: usize,
  /// How many writes were taken.
  pub(crate) writes: usize,
  pub(crate) flushes: usize,
  pub(crate) closes: usize,
  /// The loop's half was closed.
  pub(crate) is_closed: bool,
  /// The drop is a reset.
  pub(crate) is_reset: bool,
  pub(crate) is_dropped: bool,

  reader: Option<Waker>,
  writer: Option<Waker>,
}

impl Pipe {
  /// The client sends `octets`.
  pub(crate) fn send(&mut self, octets: &str) {
    self.send_octets(octets.as_bytes());
  }

  pub(crate) fn send_octets(&mut self, octets: &[u8]) {
    self.sent.extend(octets);
    self.wake();
  }

  /// The client closes its half.
  pub(crate) fn half_close(&mut self) {
    self.half_closed = true;
    self.wake();
  }

  /// What the client sent and the loop has not read.
  pub(crate) fn unread(&self) -> usize {
    self.sent.len()
  }

  /// All that the client received, as text.
  pub(crate) fn text(&self) -> String {
    String::from_utf8(self.received.clone()).unwrap()
  }

  /// The client is gone.
  pub(crate) fn reset(&mut self) {
    self.read_fails = true;
    self.wake();
  }

  /// How much the next write takes.
  fn most(&mut self) -> usize {
    let Some(seed) = &mut self.seed else {
      return usize::MAX;
    };
    *seed = seed
      .wrapping_mul(6_364_136_223_846_793_005)
      .wrapping_add(1_442_695_040_888_963_407);
    usize::try_from((*seed >> 33) % 5_000).unwrap() + 1
  }

  /// Something about the socket has changed.
  pub(crate) fn wake(&mut self) {
    let wakers = [self.reader.take(), self.writer.take()];
    wakers.into_iter().flatten().for_each(Waker::wake);
  }
}

/// The loop's end of a [`Pipe`]. It takes at most `MAX` octets in one write.
pub(crate) struct Near<const MAX: usize> {
  pipe: Arc<Mutex<Pipe>>,
  sleep: Option<Pin<Box<Sleep>>>,
}

impl<const MAX: usize> Near<MAX> {
  pub(crate) fn new() -> (Self, Arc<Mutex<Pipe>>) {
    let pipe = Arc::new(Mutex::new(Pipe {
      sent: VecDeque::new(),
      half_closed: false,
      read_fails: false,
      received: Vec::new(),
      room: usize::MAX,
      full_until: None,
      wakes_then_waits: false,
      is_waiting: false,
      write_fails: false,
      seed: None,
      takes_nothing: false,
      flush: Flush::Done,
      close_never_ends: false,
      ready_at: None,
      never_ready: false,
      reads: 0,
      ends: 0,
      writes: 0,
      flushes: 0,
      closes: 0,
      is_closed: false,
      is_reset: false,
      is_dropped: false,
      reader: None,
      writer: None,
    }));
    let near = Self {
      pipe: Arc::clone(&pipe),
      sleep: None,
    };
    (near, pipe)
  }

  fn pipe(&self) -> MutexGuard<'_, Pipe> {
    self.pipe.lock().unwrap()
  }

  /// Waits for `at`.
  fn wait(&mut self, cx: &mut Context<'_>, at: Option<Instant>) -> Poll<()> {
    let Some(at) = at.filter(|at| Instant::now() < *at) else {
      return Poll::Ready(());
    };
    let sleep = self.sleep.insert(Box::pin(sleep_until(at)));
    sleep.as_mut().poll(cx)
  }
}

impl<const MAX: usize> AsyncRead for Near<MAX> {
  fn poll_read(
    self: Pin<&mut Self>,
    cx: &mut Context<'_>,
    out: &mut [u8],
  ) -> Poll<io::Result<usize>> {
    assert!(!out.is_empty(), "a read of nothing means the end");
    let mut pipe = self.pipe();
    pipe.reads += 1;
    if pipe.read_fails {
      return Poll::Ready(Err(io::ErrorKind::ConnectionReset.into()));
    }
    if pipe.sent.is_empty() {
      if pipe.half_closed {
        pipe.ends += 1;
        return Poll::Ready(Ok(0));
      }
      pipe.reader = Some(cx.waker().clone());
      return Poll::Pending;
    }
    let octets = out.len().min(pipe.sent.len());
    for (slot, octet) in out.iter_mut().zip(pipe.sent.drain(..octets)) {
      *slot = octet;
    }
    Poll::Ready(Ok(octets))
  }
}

impl<const MAX: usize> AsyncWrite for Near<MAX> {
  fn poll_write(
    mut self: Pin<&mut Self>,
    cx: &mut Context<'_>,
    octets: &[u8],
  ) -> Poll<io::Result<usize>> {
    assert!(!octets.is_empty(), "a write of nothing means the end");
    let until = self.pipe().full_until;
    if self.wait(cx, until).is_pending() {
      return Poll::Pending;
    }
    let mut pipe = self.pipe();
    assert!(!pipe.is_closed, "a write behind the close");
    if pipe.wakes_then_waits {
      pipe.is_waiting = !pipe.is_waiting;
      if pipe.is_waiting {
        cx.waker().wake_by_ref();
        return Poll::Pending;
      }
    }
    if pipe.write_fails {
      return Poll::Ready(Err(io::ErrorKind::BrokenPipe.into()));
    }
    if pipe.takes_nothing {
      return Poll::Ready(Ok(0));
    }
    let room = pipe.room.saturating_sub(pipe.received.len());
    if room == 0 {
      pipe.writer = Some(cx.waker().clone());
      return Poll::Pending;
    }
    pipe.writes += 1;
    let most = pipe.most();
    let octets = &octets[..octets.len().min(room).min(most)];
    pipe.received.extend_from_slice(octets);
    Poll::Ready(Ok(octets.len()))
  }

  fn poll_flush(self: Pin<&mut Self>, cx: &mut Context<'_>) -> Poll<io::Result<()>> {
    let mut pipe = self.pipe();
    pipe.flushes += 1;
    match pipe.flush {
      Flush::Done => Poll::Ready(Ok(())),
      Flush::Never => Poll::Pending,
      Flush::Wakes => {
        cx.waker().wake_by_ref();
        Poll::Ready(Ok(()))
      }
      Flush::Fails => Poll::Ready(Err(io::ErrorKind::BrokenPipe.into())),
    }
  }

  fn poll_close(self: Pin<&mut Self>, _: &mut Context<'_>) -> Poll<io::Result<()>> {
    let mut pipe = self.pipe();
    pipe.closes += 1;
    if pipe.close_never_ends {
      return Poll::Pending;
    }
    pipe.is_closed = true;
    Poll::Ready(Ok(()))
  }
}

impl<const MAX: usize> Wire for Near<MAX> {
  const WRITE_MAX: usize = MAX;

  fn poll_ready(&mut self, cx: &mut Context<'_>) -> Poll<io::Result<()>> {
    if self.pipe().never_ready {
      return Poll::Pending;
    }
    let ready_at = self.pipe().ready_at;
    self.wait(cx, ready_at).map(Ok)
  }

  fn is_end(_: &io::Error) -> bool {
    false
  }

  fn arm_reset(&self) {
    self.pipe().is_reset = true;
  }
}

impl<const MAX: usize> Drop for Near<MAX> {
  fn drop(&mut self) {
    // A row that has failed may have poisoned the lock, and its own text is the one to read.
    if let Ok(mut pipe) = self.pipe.lock() {
      pipe.is_dropped = true;
    }
  }
}
