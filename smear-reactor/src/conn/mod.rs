//! The loop of one connection: one machine joined to one socket.
//!
//! [`Conn::pass`] does everything once, in one order, and [`Conn::poll`] says when the task sleeps.

mod deadline;
pub(crate) mod host;
mod level;

use core::{
  future::{Future, poll_fn},
  pin::Pin,
  task::{Context, Poll},
  time::Duration,
};
use std::{boxed::Box, io};

use agnostic_lite::RuntimeLite;
use futures_util::io::{AsyncRead, AsyncWrite};
use graphql_http_proto::{App, Connection, DownloadError, Now, Transmit, TransportState};

use crate::{
  Shutdown,
  clock::Clock,
  conn::{
    deadline::Sleeper,
    host::{Host, SpliceError, answer},
    level::{Side, Step},
  },
  wire::Wire,
};

/// How many fields one pass resolves at most. One that resolves as many is the last of its poll.
const BUDGET: usize = 128;

/// How many answers one pass takes at most.
const ANSWERS: usize = 128;

/// How many passes one poll of the task makes at most.
const PASSES: usize = 16;

/// How long a client may take to let this side's half close, once everything is written.
const CLOSE_WAIT: Duration = Duration::from_secs(5);

/// One machine joined to one socket.
pub(crate) struct Conn<A: App, H, W, R: RuntimeLite> {
  machine: Connection<A>,
  host: H,
  /// `None` once the transport is over, which can be long before the machine is: a mutation that
  /// has begun runs on without its client.
  wire: Option<W>,
  /// How far this side of the wire is.
  write: Write,
  close: Close<R>,
  clock: Clock<R>,
  /// `None` once it was told.
  shutdown: Option<Shutdown>,
  sleeper: Sleeper<R>,
}

/// What the write side does.
#[derive(Clone, Copy, PartialEq, Eq, Debug)]
enum Write {
  Idle,
  /// These many octets were written, and have to leave the process before the machine hears of
  /// them.
  Flushing {
    octets: usize,
    spliced: bool,
  },
}

/// Whether this side's half was closed.
enum Close<R: RuntimeLite> {
  Open,
  /// It is being closed for this long at most, once nothing more is read.
  Waiting(Pin<Box<R::Sleep>>),
  Done,
}

/// What one pass did.
#[derive(Clone, Copy, PartialEq, Eq, Debug, Default)]
struct Pass {
  /// The connection is over.
  is_over: bool,
  /// How many fields it resolved.
  lent: usize,
  /// A source was ready, so what the machine wants may have changed.
  was_ready: bool,
  /// The wire has a handshake to finish, and holds the waker for both of its halves.
  wire_waits: bool,
  has_read: bool,
  has_written: bool,
}

/// One half of a wire at the end of a pass.
#[derive(Clone, Copy, PartialEq, Eq, Debug)]
struct Half {
  /// The loop waits for it.
  is_armed: bool,
  /// The pass polled it, so it has the waker.
  was_polled: bool,
}

/// What [`is_quiet`] goes by.
#[derive(Clone, Copy, PartialEq, Eq, Debug)]
struct End {
  was_ready: bool,
  wants_poll: bool,
  read: Half,
  write: Half,
}

/// Whether the task can sleep: nothing is left to do, and everything it waits for has its waker.
///
/// The second needs both halves of the wire. They are polled first in a pass, and what it does
/// later can arm either: a poll of the machine can open its buffer and queue nothing, and it can
/// queue a response and open no buffer.
const fn is_quiet(end: &End) -> bool {
  let read = !end.read.is_armed || end.read.was_polled;
  let write = !end.write.is_armed || end.write.was_polled;
  !end.was_ready && !end.wants_poll && read && write
}

impl<A, H, W, R> Conn<A, H, W, R>
where
  A: App,
  H: Host<A>,
  W: Wire,
  R: RuntimeLite,
{
  /// Joins `machine`, which reads `clock`, to `wire`.
  pub(crate) fn new(
    machine: Connection<A>,
    host: H,
    wire: W,
    clock: Clock<R>,
    shutdown: Shutdown,
  ) -> Self {
    Self {
      machine,
      host,
      wire: Some(wire),
      write: Write::Idle,
      close: Close::Open,
      clock,
      shutdown: Some(shutdown),
      sleeper: Sleeper::new(clock),
    }
  }

  /// Serves the connection until it is over. `holds` is what it has until then: it is dropped
  /// behind the connection, and so behind all that runs for it, however the task ends.
  pub(crate) fn serve<T>(self, holds: T) -> impl Future<Output = ()> {
    let mut tenancy = Tenancy {
      conn: self,
      _holds: holds,
    };
    poll_fn(move |cx| tenancy.poll(cx))
  }

  /// Goes on until there is nothing to do but to wait, or for as long as one task may.
  pub(crate) fn poll(&mut self, cx: &mut Context<'_>) -> Poll<()> {
    for _ in 0..PASSES {
      let pass = self.pass(cx);
      if pass.is_over {
        return Poll::Ready(());
      }
      if pass.lent >= BUDGET {
        // The pass has polled every source, so one round for each poll starves none.
        break;
      }
      if is_quiet(&self.end_of(pass)) {
        return Poll::Pending;
      }
    }
    cx.waker().wake_by_ref();
    Poll::Pending
  }

  /// What the loop waits for behind `pass`.
  fn end_of(&self, pass: Pass) -> End {
    let is_ready = self.wire.is_some() && !pass.wire_waits;
    let writes = self.write != Write::Idle || !self.machine.transmit().is_empty();
    End {
      was_ready: pass.was_ready,
      wants_poll: self.machine.wants_poll(),
      read: Half {
        is_armed: is_ready && self.machine.wants_read(),
        was_polled: pass.has_read,
      },
      write: Half {
        is_armed: is_ready && writes,
        was_polled: pass.has_written,
      },
    }
  }

  /// Does everything once.
  fn pass(&mut self, cx: &mut Context<'_>) -> Pass {
    let mut pass = Pass::default();
    let now = self.clock.now();

    // The machine judges its deadlines by the time of each call, and does not know what lies in the
    // socket. A loop that runs late would otherwise close a connection whose request came in time.
    self.poll_wire(cx, now, &mut pass);

    if let Some(shutdown) = &mut self.shutdown
      && let Poll::Ready(grace) = Pin::new(shutdown).poll(cx)
    {
      self.shutdown = None;
      self.machine.shutdown(now, grace);
      pass.was_ready = true;
    }
    for _ in 0..ANSWERS {
      // The host lets go of what the machine has ended before it is asked for an answer. It would
      // give the answer of an operation that this very pass has ended.
      self.act();
      let Poll::Ready(done) = self.host.poll_done(cx) else {
        break;
      };
      pass.was_ready = true;
      if !answer(&mut self.machine, now, done) {
        self.reset(now);
      }
    }

    if self.machine.wants_poll() {
      pass.lent = self.machine.poll_resolve(now, &mut self.host, BUDGET);
    }

    self.act();
    while let Some(event) = self.machine.poll_event() {
      self.host.event(event);
    }

    self.follow(cx);
    // Asked here alone, behind the actions and the events, so that none is lost with the machine.
    if self.wire.is_none() && self.machine.is_finished() {
      pass.is_over = true;
      return pass;
    }

    // Asked last: an instant read earlier may no longer be the machine's.
    let clock = self.clock;
    pass.was_ready |= deadline::keep(
      &mut self.machine,
      &mut self.sleeper,
      move || clock.now(),
      cx,
    );
    pass
  }

  /// Hands every action to the host.
  fn act(&mut self) {
    while let Some(action) = self.machine.poll_action() {
      self.host.act(action);
    }
  }

  /// Reads once and writes once, while there is a wire.
  fn poll_wire(&mut self, cx: &mut Context<'_>, now: Now, pass: &mut Pass) {
    let Some(wire) = &mut self.wire else {
      return;
    };
    match wire.poll_ready(cx) {
      Poll::Pending => pass.wire_waits = true,
      Poll::Ready(Ok(())) => {
        self.poll_read(cx, now, pass);
        self.poll_write(cx, now, pass);
      }
      Poll::Ready(Err(_)) => {
        pass.was_ready = true;
        self.reset(now);
      }
    }
  }

  /// Reads into what the machine lends, if it lends anything.
  fn poll_read(&mut self, cx: &mut Context<'_>, now: Now, pass: &mut Pass) {
    let Some(wire) = &mut self.wire else {
      return;
    };
    let Some(buffer) = self.machine.read_buffer() else {
      return;
    };
    pass.has_read = true;
    let Poll::Ready(read) = AsyncRead::poll_read(Pin::new(wire), cx, buffer) else {
      return;
    };
    pass.was_ready = true;
    match read {
      Ok(0) => self.machine.handle_eof(now),
      Ok(octets) => self.machine.handle_read(now, octets),
      Err(error) if W::is_end(&error) => self.machine.handle_eof(now),
      Err(_) => self.reset(now),
    }
  }

  /// Writes from what the machine has queued, and tells it once that has left the process.
  fn poll_write(&mut self, cx: &mut Context<'_>, now: Now, pass: &mut Pass) {
    if matches!(
      self.machine.transport(),
      TransportState::Closed | TransportState::Abort
    ) {
      // What was written belongs to a queue that is gone, and may not be reported.
      return;
    }
    let Some(wire) = &mut self.wire else {
      return;
    };
    if self.write == Write::Idle {
      let (written, spliced) = match self.machine.transmit() {
        Transmit::Empty => return,
        Transmit::Bytes(octets) => (write_some(wire, cx, octets), false),
        Transmit::Splice(splice) => match self.host.poll_splice(cx, splice) {
          Poll::Pending => {
            pass.has_written = true;
            return;
          }
          Poll::Ready(Ok(octets)) if !octets.is_empty() => {
            // No more than the machine asked for, whatever the file's reader gave.
            let most = usize::try_from(splice.n).unwrap_or(usize::MAX);
            let octets = octets.get(..most).unwrap_or(octets);
            (write_some(wire, cx, octets), true)
          }
          Poll::Ready(nothing) => {
            pass.was_ready = true;
            // A file that gives no octet where it owes one is shorter than it claimed.
            match nothing.err().unwrap_or(SpliceError::Source) {
              SpliceError::Unsupported => self.reset(now),
              SpliceError::Source => {
                let failed = Err(DownloadError::Failed);
                self
                  .machine
                  .handle_download_ended(now, splice.exchange, failed);
              }
            }
            return;
          }
        },
      };
      pass.has_written = true;
      match written {
        Poll::Pending => return,
        // A socket that takes nothing is dead, and so is one that fails.
        Poll::Ready(Ok(0) | Err(_)) => {
          pass.was_ready = true;
          self.reset(now);
          return;
        }
        Poll::Ready(Ok(octets)) => self.write = Write::Flushing { octets, spliced },
      }
    }
    let Write::Flushing { octets, spliced } = self.write else {
      return;
    };
    pass.has_written = true;
    let Poll::Ready(flushed) = AsyncWrite::poll_flush(Pin::new(wire), cx) else {
      return;
    };
    pass.was_ready = true;
    if flushed.is_err() {
      self.reset(now);
      return;
    }
    self.write = Write::Idle;
    if spliced {
      let octets = u64::try_from(octets).unwrap_or(u64::MAX);
      self.machine.handle_spliced(now, octets);
    } else {
      self.machine.handle_transmitted(now, octets);
    }
  }

  /// Does what the level of the transport asks of the wire.
  fn follow(&mut self, cx: &mut Context<'_>) {
    let Some(wire) = &mut self.wire else {
      return;
    };
    let side = Side {
      is_drained: self.write == Write::Idle && self.machine.transmit().is_empty(),
      is_closed: matches!(self.close, Close::Done),
    };
    match level::step(self.machine.transport(), side) {
      Step::Go => {}
      // The machine bounds how long it lingers.
      Step::HalfClose => {
        if AsyncWrite::poll_close(Pin::new(wire), cx).is_ready() {
          self.close = Close::Done;
        }
      }
      Step::Close => {
        if AsyncWrite::poll_close(Pin::new(wire), cx).is_ready() || self.has_waited(cx) {
          self.drop_wire();
        }
      }
      Step::CloseNow => {
        let _ = AsyncWrite::poll_close(Pin::new(wire), cx);
        self.drop_wire();
      }
      Step::Drop => self.drop_wire(),
      Step::Reset => {
        wire.arm_reset();
        self.drop_wire();
      }
    }
  }

  /// Whether the client had its time to let this side's half close. It runs from the first call.
  fn has_waited(&mut self, cx: &mut Context<'_>) -> bool {
    if matches!(self.close, Close::Open) {
      self.close = Close::Waiting(Box::pin(R::sleep(CLOSE_WAIT)));
    }
    let Close::Waiting(sleep) = &mut self.close else {
      return false;
    };
    Future::poll(sleep.as_mut(), cx).is_ready()
  }

  /// The transport failed, or cannot be gone on with. What the machine still has to do goes on.
  fn reset(&mut self, now: Now) {
    self.machine.handle_reset(now);
    self.drop_wire();
  }

  /// Lets go of the socket, which closes it. No other place does.
  fn drop_wire(&mut self) {
    self.wire = None;
    self.write = Write::Idle;
    self.close = Close::Open;
  }
}

/// A connection, and what its task holds. The connection is dropped first.
struct Tenancy<A: App, H, W, R: RuntimeLite, T> {
  conn: Conn<A, H, W, R>,
  _holds: T,
}

impl<A, H, W, R, T> Tenancy<A, H, W, R, T>
where
  A: App,
  H: Host<A>,
  W: Wire,
  R: RuntimeLite,
{
  fn poll(&mut self, cx: &mut Context<'_>) -> Poll<()> {
    self.conn.poll(cx)
  }
}

/// Writes the front of `octets`, as much of it as `wire` takes at once.
fn write_some<W: Wire>(
  wire: &mut W,
  cx: &mut Context<'_>,
  octets: &[u8],
) -> Poll<io::Result<usize>> {
  let octets = octets.get(..W::WRITE_MAX).unwrap_or(octets);
  AsyncWrite::poll_write(Pin::new(wire), cx, octets)
}

#[cfg(all(test, feature = "tokio"))]
mod tests;
