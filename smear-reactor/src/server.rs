//! The server: it accepts sockets, and serves each on a task of its own.

use core::{
  convert::Infallible, marker::PhantomData, panic::AssertUnwindSafe, pin::pin, time::Duration,
};
use std::{io, net::SocketAddr, panic::catch_unwind, sync::Arc};

use agnostic_lite::RuntimeLite;
use agnostic_net::{TcpListener, TcpStream};
use futures_channel::mpsc;
use futures_util::{
  StreamExt as _,
  future::{Either, select},
};
use graphql_http_proto::{App, Connection, SchemaSet};

use crate::{
  AsyncHandler, ConnectionId, Resolved, Revoker, ServerEvent, Shutdown,
  adapter::{Adapter, ForFiles},
  admission::{Admission, Admitted, Permit},
  clock::Clock,
  conn::Conn,
  revoke::Row,
  spool::{self, Spool},
  wire::Wire,
};

/// How long the server accepts nothing after an error that is no client's.
const ACCEPT_WAIT: Duration = Duration::from_secs(1);

/// A GraphQL server: over HTTP, as event streams and over WebSockets.
pub struct Server<A: App<Peer = SocketAddr>, H: AsyncHandler<A>> {
  options: Resolved,
  schemas: Arc<SchemaSet>,
  handler: Arc<H>,
  revoker: Revoker,
  _app: PhantomData<fn() -> A>,
}

/// Where the server's sockets come from.
pub(crate) trait Accepts: Send + Sync {
  type Runtime: RuntimeLite;
  type Socket: Send;
  type Stream: Wire + 'static;

  /// The next socket, and its client.
  fn accept(&self) -> impl Future<Output = io::Result<(Self::Socket, SocketAddr)>> + Send;

  /// What the server does to a socket before it serves it. An error costs that one socket.
  fn prepare(&self, socket: Self::Socket) -> io::Result<Self::Stream>;
}

impl<L: TcpListener> Accepts for L {
  type Runtime = L::Runtime;
  type Socket = L::Stream;
  type Stream = L::Stream;

  fn accept(&self) -> impl Future<Output = io::Result<(Self::Socket, SocketAddr)>> + Send {
    TcpListener::accept(self)
  }

  fn prepare(&self, socket: Self::Socket) -> io::Result<Self::Stream> {
    socket.set_nodelay(true)?;
    Ok(socket)
  }
}

/// What the accept loop does behind an error.
#[derive(Clone, Copy, PartialEq, Eq, Debug)]
enum After {
  /// It accepts again: it was one client's.
  Again,
  /// It waits first. A process that is out of descriptors is the common one, and accepts nothing
  /// until one is free.
  Wait,
}

fn after(error: &io::Error) -> After {
  match error.kind() {
    io::ErrorKind::ConnectionAborted
    | io::ErrorKind::ConnectionReset
    | io::ErrorKind::Interrupted => After::Again,
    _ => After::Wait,
  }
}

impl<A: App<Peer = SocketAddr>, H: AsyncHandler<A>> Server<A, H> {
  /// A server that serves the classes of `schemas` under `options`, and asks `handler`.
  pub fn new(options: Resolved, schemas: Arc<SchemaSet>, handler: H) -> Self {
    Self {
      options,
      schemas,
      handler: Arc::new(handler),
      revoker: Revoker::new(),
      _app: PhantomData,
    }
  }

  /// A way to revoke, from now on and for as long as the server lives.
  pub fn revoker(&self) -> Revoker {
    self.revoker.clone()
  }

  /// Accepts and serves until `shutdown`, and returns once everything it started has ended.
  ///
  /// At the shutdown the listener is closed at once, and what runs may finish within the grace. If
  /// the future of this is dropped, the listener is closed too, and the connections run on to their
  /// own ends.
  ///
  /// `shutdown` fires once. One that has been awaited to its end before, or a clone of that, stops
  /// nothing.
  ///
  /// An [`UploadReader`](crate::UploadReader) that the application has moved to a task of its own
  /// holds the return too, for as long as it is in the middle of a stored file.
  ///
  /// # Errors
  ///
  /// The directory for uploads cannot be made. Nobody is accepted then. An error of the listener
  /// does not end the server: the application is told of it, by [`ServerEvent::AcceptFailed`], and
  /// the server goes on.
  pub async fn serve<L: TcpListener>(self, listener: L, shutdown: Shutdown) -> io::Result<()> {
    self.run(listener, shutdown).await
  }

  /// As [`serve`](Self::serve), over TLS.
  ///
  /// `tls` is the application's own. It offers `http/1.1` by ALPN, or nothing.
  ///
  /// # Errors
  ///
  /// Those of [`serve`](Self::serve), and [`InvalidInput`](io::ErrorKind::InvalidInput) for a
  /// configuration that offers any protocol but `http/1.1`, or whose `max_early_data_size` is not
  /// 0: early data is not read here, and a request in it would be lost. Nobody is accepted then.
  #[cfg(any(feature = "tls-aws-lc-rs", feature = "tls-ring"))]
  #[cfg_attr(docsrs, doc(cfg(any(feature = "tls-aws-lc-rs", feature = "tls-ring"))))]
  pub async fn serve_tls<L: TcpListener>(
    self,
    listener: L,
    tls: Arc<crate::tls::rustls::ServerConfig>,
    shutdown: Shutdown,
  ) -> io::Result<()> {
    crate::tls::check(&tls)?;
    let sockets = crate::tls::TlsListener::new(listener, tls);
    self.run(sockets, shutdown).await
  }

  /// Makes the spool, on a thread that may block. There is none where no request may have an
  /// upload.
  async fn spool<R: RuntimeLite>(
    &self,
    running: mpsc::Sender<Infallible>,
  ) -> io::Result<Option<Arc<Spool>>> {
    if self.options.machine.max_uploads() == 0 {
      return Ok(None);
    }
    let options = self.options.spool.clone();
    let (released, files) = mpsc::unbounded();
    let made = R::spawn_blocking(move || Spool::create(&options, released, running)).await;
    let spool = made.map_err(Into::<io::Error>::into)??;
    R::spawn_detach(spool::delete::<R>(files));
    Ok(Some(Arc::new(spool)))
  }

  /// [`serve`](Self::serve), over sockets from anywhere.
  pub(crate) async fn run<S: Accepts>(self, sockets: S, shutdown: Shutdown) -> io::Result<()> {
    let (running, mut ended) = mpsc::channel(0);
    let spool = self.spool::<S::Runtime>(running.clone()).await?;
    let mut accepting = Accepting {
      spool,
      admission: Arc::new(Admission::new(&self.options)),
      server: self,
      next: ConnectionId::FIRST,
      running,
      shutdown: shutdown.clone(),
    };
    let mut stops = shutdown;
    loop {
      let accepted = match select(&mut stops, pin!(sockets.accept())).await {
        Either::Left(_) => break,
        Either::Right((accepted, _)) => accepted,
      };
      match accepted {
        Ok((socket, peer)) => accepting.admit(&sockets, socket, peer),
        Err(error) => {
          accepting.failed(&error);
          if after(&error) == After::Wait {
            let wait = pin!(<S::Runtime as RuntimeLite>::sleep(ACCEPT_WAIT));
            if let Either::Left(_) = select(&mut stops, wait).await {
              break;
            }
          }
        }
      }
    }
    // New clients go elsewhere from here on, and are not left to wait for those that are served.
    drop(sockets);
    drop(accepting);
    // Nothing is ever sent. It ends when every connection has dropped its own end, and the spool,
    // which every spooled file holds, has too.
    let _ = ended.next().await;
    Ok(())
  }
}

/// What the accept loop goes by.
struct Accepting<A: App<Peer = SocketAddr>, H: AsyncHandler<A>> {
  server: Server<A, H>,
  admission: Arc<Admission>,
  spool: Option<Arc<Spool>>,
  next: ConnectionId,
  running: mpsc::Sender<Infallible>,
  /// Never polled, so that each connection hears it from its clone.
  shutdown: Shutdown,
}

impl<A: App<Peer = SocketAddr>, H: AsyncHandler<A>> Accepting<A, H> {
  fn tell(&self, event: ServerEvent<'_>) {
    tell::<A, H>(&self.server.handler, event);
  }

  fn failed(&self, error: &io::Error) {
    self.tell(ServerEvent::AcceptFailed { error });
  }

  /// Serves `socket`, refuses it, or closes it.
  fn admit<S: Accepts>(&mut self, sockets: &S, socket: S::Socket, peer: SocketAddr) {
    let (permit, is_served) = match self.admission.admit(peer.ip()) {
      Admitted::Serve(permit) => (permit, true),
      Admitted::Refuse(permit) => (permit, false),
      Admitted::Close => {
        drop(socket);
        let answered = false;
        self.tell(ServerEvent::Refused { peer, answered });
        return;
      }
    };
    match sockets.prepare(socket) {
      Err(error) => self.failed(&error),
      Ok(stream) if is_served => self.serve::<S>(stream, peer, permit),
      Ok(stream) => {
        let answered = true;
        self.tell(ServerEvent::Refused { peer, answered });
        self.refuse::<S>(stream, peer, permit);
      }
    }
  }

  fn serve<S: Accepts>(&mut self, stream: S::Stream, peer: SocketAddr, permit: Permit) {
    let connection = self.next;
    self.next = connection.next();
    let (row, revocations) = self.server.revoker.enter(connection);
    let handler = Arc::clone(&self.server.handler);
    let permit = Arc::new(permit);
    let files = ForFiles {
      spool: self.spool.clone(),
      place: Arc::clone(&permit),
      credit: self.server.options.machine.upload_credit_max(),
      copy_buffer: self.server.options.splice_copy_buffer,
    };
    let holds = Holds {
      _row: Some(row),
      _permit: permit,
      _closed: Some(Closed {
        handler: Arc::clone(&handler),
        connection,
        _app: PhantomData,
      }),
      _running: self.running.clone(),
    };
    let clock = Clock::<S::Runtime>::new();
    let options = Arc::clone(&self.server.options.machine);
    let machine = Connection::new(options, Arc::clone(&self.server.schemas), clock.now());
    let host =
      Adapter::<A, H, S::Runtime>::new(handler, Some(connection), peer, revocations, files);
    let conn = Conn::new(machine, host, stream, clock, self.shutdown.clone());
    <S::Runtime as RuntimeLite>::spawn_detach(conn.serve(holds));
  }

  /// Answers 503 by the same loop. Its machine asks nobody, and its adapter tells nobody.
  fn refuse<S: Accepts>(&self, stream: S::Stream, peer: SocketAddr, permit: Permit) {
    let permit = Arc::new(permit);
    let files = ForFiles {
      spool: None,
      place: Arc::clone(&permit),
      credit: self.server.options.refusing.upload_credit_max(),
      copy_buffer: self.server.options.splice_copy_buffer,
    };
    let holds = Holds::<A, H> {
      _row: None,
      _permit: permit,
      _closed: None,
      _running: self.running.clone(),
    };
    let clock = Clock::<S::Runtime>::new();
    let options = Arc::clone(&self.server.options.refusing);
    let machine = Connection::refusing(options, clock.now());
    let handler = Arc::clone(&self.server.handler);
    let (_, revocations) = mpsc::unbounded();
    let host = Adapter::<A, H, S::Runtime>::new(handler, None, peer, revocations, files);
    let conn = Conn::new(machine, host, stream, clock, self.shutdown.clone());
    <S::Runtime as RuntimeLite>::spawn_detach(conn.serve(holds));
  }
}

/// What a connection has of the server's until its task ends, however that is.
///
/// Its place under the limits is free when the task has ended and none of its files is left. A
/// mutation can outlive its client, and work on a slow disk can outlive the task: a client that
/// starts either, leaves and comes again would otherwise have any number of them.
///
/// The fields are dropped in this order: who is told that the connection has ended finds its place
/// free, unless it left files, and the server returns once all of them were told.
struct Holds<A: App<Peer = SocketAddr>, H: AsyncHandler<A>> {
  _row: Option<Row>,
  _permit: Arc<Permit>,
  _closed: Option<Closed<A, H>>,
  _running: mpsc::Sender<Infallible>,
}

/// Tells the application that a connection has ended.
struct Closed<A: App<Peer = SocketAddr>, H: AsyncHandler<A>> {
  handler: Arc<H>,
  connection: ConnectionId,
  _app: PhantomData<fn() -> A>,
}

impl<A: App<Peer = SocketAddr>, H: AsyncHandler<A>> Drop for Closed<A, H> {
  fn drop(&mut self) {
    let connection = self.connection;
    tell::<A, H>(&self.handler, ServerEvent::Closed { connection });
  }
}

/// Tells the application something outside the loop of a connection.
///
/// A client can cause most of it, so a panic of the application's may not end the server. Nor may
/// it leave a drop, where it would end the process if the connection's task had panicked before.
fn tell<A: App<Peer = SocketAddr>, H: AsyncHandler<A>>(handler: &H, event: ServerEvent<'_>) {
  let _ = catch_unwind(AssertUnwindSafe(|| handler.event(event)));
}

#[cfg(test)]
mod tests;
