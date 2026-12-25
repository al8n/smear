//! A server whose sockets are in memory.

use core::time::Duration;
use std::{
  future::{pending, poll_fn},
  io,
  net::{IpAddr, Ipv4Addr, SocketAddr},
  sync::{Arc, Mutex, MutexGuard},
};

use agnostic_lite::tokio::TokioRuntime;
use futures_channel::mpsc;
use futures_util::StreamExt as _;
use tokio::{task::JoinHandle, time::sleep};

use super::{
  office::{Office, Told},
  pipe::{Near, Pipe},
  schema::{TestApp, schemas},
};
use crate::{AsyncHandler, Options, Revoker, Server, ShutdownTrigger, server::Accepts, shutdown};

pub(crate) type Socket = Near<{ usize::MAX }>;

/// What comes to the listener.
enum Comes {
  Socket {
    socket: Socket,
    /// It can be made ready.
    is_sound: bool,
  },
  Error(io::Error),
}

/// A listener that a row lets sockets come to.
pub(crate) struct Door {
  comes: Mutex<mpsc::UnboundedReceiver<Comes>>,
}

impl Accepts for Door {
  type Runtime = TokioRuntime;
  type Socket = (Socket, bool);
  type Stream = Socket;

  async fn accept(&self) -> io::Result<(Self::Socket, SocketAddr)> {
    let comes = poll_fn(|cx| self.comes.lock().unwrap().poll_next_unpin(cx)).await;
    let peer = SocketAddr::new(IpAddr::V4(Ipv4Addr::LOCALHOST), 1);
    match comes {
      Some(Comes::Socket { socket, is_sound }) => Ok(((socket, is_sound), peer)),
      Some(Comes::Error(error)) => Err(error),
      // The row is over with this site.
      None => pending().await,
    }
  }

  fn prepare(&self, (socket, is_sound): Self::Socket) -> io::Result<Socket> {
    if is_sound {
      Ok(socket)
    } else {
      Err(io::ErrorKind::InvalidInput.into())
    }
  }
}

pub(crate) struct Site {
  door: mpsc::UnboundedSender<Comes>,
  pub(crate) office: Office,
  pub(crate) revoker: Revoker,
  trigger: Option<ShutdownTrigger>,
  serves: JoinHandle<io::Result<()>>,
}

/// The other end of one socket.
pub(crate) struct Client(Arc<Mutex<Pipe>>);

impl Client {
  pub(crate) fn pipe(&self) -> MutexGuard<'_, Pipe> {
    self.0.lock().unwrap()
  }

  pub(crate) fn send(&self, octets: &str) {
    self.pipe().send(octets);
  }

  /// What it received, whether all of it is text or not.
  pub(crate) fn text(&self) -> String {
    String::from_utf8_lossy(&self.pipe().received).into_owned()
  }

  pub(crate) fn is_dropped(&self) -> bool {
    self.pipe().is_dropped
  }
}

impl Site {
  pub(crate) fn open(options: Options) -> Self {
    let office = Office::default();
    Self::run(options, office.clone(), office, |door| door)
  }

  /// One whose application is `handler`, which may tell `office` of what it hears. Its sockets are
  /// what `wrap` makes of those that come to the door.
  pub(crate) fn run<H: AsyncHandler<TestApp>, S: Accepts + 'static>(
    options: Options,
    handler: H,
    office: Office,
    wrap: impl FnOnce(Door) -> S,
  ) -> Self {
    let resolved = options.resolve().unwrap();
    let server = Server::<TestApp, H>::new(resolved, schemas(), handler);
    let revoker = server.revoker();
    let (door, comes) = mpsc::unbounded();
    let (trigger, shutdown) = shutdown();
    let door_within = Door {
      comes: Mutex::new(comes),
    };
    Self {
      door,
      office,
      revoker,
      trigger: Some(trigger),
      serves: tokio::spawn(server.run(wrap(door_within), shutdown)),
    }
  }

  /// One whose machines have `options`.
  pub(crate) fn with(options: graphql_http_proto::Options) -> Self {
    Self::open(Options::new().with_machine(options))
  }

  fn come(&self, is_sound: bool) -> Client {
    let (socket, pipe) = Near::new();
    let comes = Comes::Socket { socket, is_sound };
    self.door.unbounded_send(comes).unwrap();
    Client(pipe)
  }

  pub(crate) fn enter(&self) -> Client {
    self.come(true)
  }

  /// A socket comes that cannot be made ready.
  pub(crate) fn enter_unsound(&self) -> Client {
    self.come(false)
  }

  pub(crate) fn fail(&self, error: io::Error) {
    self.door.unbounded_send(Comes::Error(error)).unwrap();
  }

  pub(crate) fn shut_down(&mut self, ms: u64) {
    let trigger = self.trigger.take().expect("it was told once");
    trigger.trigger(Duration::from_millis(ms));
  }

  /// Whether `serve` has returned.
  pub(crate) fn is_over(&self) -> bool {
    self.serves.is_finished()
  }

  /// What `serve` has returned.
  pub(crate) async fn returned(self) -> io::Result<()> {
    self.serves.await.unwrap()
  }

  /// How many connections were told of as closed.
  pub(crate) fn closed(&self) -> usize {
    self.office.told(|told| matches!(told, Told::Closed(_)))
  }
}

/// Lets `ms` pass, and everything run that has something to do in it.
pub(crate) async fn pass(ms: u64) {
  sleep(Duration::from_millis(ms)).await;
}

/// Lets every task run that can, while the clock stands still.
pub(crate) async fn settle() {
  for _ in 0..100 {
    tokio::task::yield_now().await;
  }
}
