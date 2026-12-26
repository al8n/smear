//! The application, as the loop of one connection needs it.

use core::{
  num::NonZeroU32,
  panic::AssertUnwindSafe,
  task::{Context, Poll, ready},
};
use std::{collections::HashMap, net::SocketAddr, panic::catch_unwind, sync::Arc, vec::Vec};

use agnostic_lite::RuntimeLite;
use bytes_1::Bytes;
use futures_channel::mpsc;
use futures_util::{FutureExt as _, StreamExt as _, future::BoxFuture};
use graphql_http_proto::{
  Action, App, AuthInput, DownloadError, Event, ExchangeId, Handler, Principal, RequestContext,
  Splice, Ticket, UploadError,
};
use graphql_proto::{
  FieldRequest, Owned, SourceField,
  session::{FieldCx, FieldError, OpId, Resolution, Resolve, ResolveToken, SourceEnd},
};

use crate::{
  Answer, AsyncHandler, AuthRequest, ConnectionId, ServerApp, ServerEvent, SourceAnswer,
  SourceStream,
  admission::Permit,
  conn::host::{Done, Host, SpliceError},
  download::{DownloadRequest, Downloads, Told},
  revoke::Revocation,
  spool::{self, Spool, Spools},
  task::{Guarded, Task, blocking, quiet_drop},
  uploads::{Head, Live, Report},
};

/// One connection to the application, and everything that runs for it.
///
/// Whatever answers late is a task, and its answer comes in on one channel. The guard of each task
/// is here, so that the task ends when the machine has no more use for it, and an answer whose
/// guard is gone is not told.
pub(crate) struct Adapter<A: App, H, R: RuntimeLite> {
  handler: Arc<H>,
  /// `None` for a connection over a limit, whose machine asks nobody and whose events are nobody's.
  connection: Option<ConnectionId>,
  peer: SocketAddr,
  revocations: mpsc::UnboundedReceiver<Revocation>,
  answers: mpsc::UnboundedReceiver<Guarded<Done<A>>>,
  /// The other end of `answers`, for each task. What is answered here goes the same way: the
  /// channel has the waker of the connection's task, and a queue would have none.
  answering: mpsc::UnboundedSender<Guarded<Done<A>>>,
  /// The questions that are out.
  asked: Vec<Asked<R>>,
  /// The tasks of each operation that has any.
  ops: HashMap<OpId, Tasks<R>>,
  /// The uploads that the machine may still speak of.
  uploads: Live,
  /// The files that nobody has asked for yet.
  spools: Spools,
  downloads: Downloads<R>,
}

/// What a connection needs for the files of its requests.
pub(crate) struct ForFiles {
  /// Where uploads are stored. `None` where no request may have one.
  pub(crate) spool: Option<Arc<Spool>>,
  /// The connection's place under the limits, which each stored file holds.
  pub(crate) place: Arc<Permit>,
  /// How many octets the reader of an upload asks for at once.
  pub(crate) credit: NonZeroU32,
  /// How many octets of a file that is served are read at once.
  pub(crate) copy_buffer: NonZeroU32,
}

/// One question that is out.
struct Asked<R: RuntimeLite> {
  ticket: Ticket,
  _task: Task<R>,
}

/// The tasks of one operation.
struct Tasks<R: RuntimeLite> {
  fields: HashMap<ResolveToken, Task<R>>,
  source: Option<Source<R>>,
}

/// The source of a subscription, until it has ended.
enum Source<R: RuntimeLite> {
  /// It did not open, and the machine has not been told.
  Failed,
  Runs {
    /// Asks for one item.
    demand: mpsc::Sender<()>,
    _task: Task<R>,
  },
}

impl<R: RuntimeLite> Default for Tasks<R> {
  fn default() -> Self {
    Self {
      fields: HashMap::new(),
      source: None,
    }
  }
}

impl<A, H, R> Adapter<A, H, R>
where
  A: ServerApp,
  H: AsyncHandler<A>,
  R: RuntimeLite,
{
  /// The half of `connection`, which can be revoked by `revocations`.
  pub(crate) fn new(
    handler: Arc<H>,
    connection: Option<ConnectionId>,
    peer: SocketAddr,
    revocations: mpsc::UnboundedReceiver<Revocation>,
    files: ForFiles,
  ) -> Self {
    let ForFiles {
      spool,
      place,
      credit,
      copy_buffer,
    } = files;
    let (answering, answers) = mpsc::unbounded();
    Self {
      handler,
      connection,
      peer,
      revocations,
      answers,
      answering,
      asked: Vec::new(),
      ops: HashMap::new(),
      uploads: Live::new(credit, blocking::<R>),
      downloads: Downloads::new(Arc::clone(&place), copy_buffer),
      spools: Spools::new(spool, place, connection.map_or(0, ConnectionId::number)),
    }
  }

  /// Has what waits for the disk done, unless a job is at it. It answers for each part.
  fn write_spools(&self) {
    if let Some(queue) = self.spools.job() {
      let answering = self.answering.clone();
      R::spawn_blocking_detach(move || {
        spool::work(&queue, |part, outcome| {
          let done = match outcome {
            Ok(octets) => Done::SpoolWritten { part, octets },
            Err(error) => Done::SpoolFailed { part, error },
          };
          send::<A>(&answering, done);
        });
      });
    }
  }

  /// Answers the machine from here, by way of the channel.
  fn answer(&self, done: Done<A>) {
    send(&self.answering, done);
  }

  /// Asks the application who sent the request of `ticket`. The question goes to the task by value,
  /// and its answer comes back with its own ticket.
  fn ask(&mut self, ticket: Ticket, input: AuthInput) {
    let Some(connection) = self.connection else {
      return;
    };
    let handler = Guarded::new(Arc::clone(&self.handler));
    let answering = self.answering.clone();
    let request = AuthRequest {
      connection,
      ticket,
      peer: self.peer,
      input,
    };
    let task = Task::spawn(async move {
      let future = match handler.as_ref() {
        Some(handler) => match catch_unwind(AssertUnwindSafe(|| handler.authenticate(request))) {
          Ok(future) => Some(Guarded::new(future)),
          Err(payload) => {
            quiet_drop(payload);
            None
          }
        },
        None => None,
      };
      // Release the handler clone inside its guard before awaiting so cancellation never drops a
      // final handler reference unguarded.
      drop(handler);
      let done = match future {
        Some(future) => match caught(future).await {
          Some(answer) => Done::Authenticated { ticket, answer },
          // Nobody has said that this client may not be here, so it is not told so.
          None => Done::Broken,
        },
        None => Done::Broken,
      };
      send(&answering, done);
    });
    self.asked.push(Asked {
      ticket,
      _task: task,
    });
  }

  /// Has the application open what `exchange` asks for. The request is the action's own.
  fn open_download(&mut self, exchange: ExchangeId, request: DownloadRequest<A>) {
    let handler = Arc::clone(&self.handler);
    let connection = self.connection;
    self.downloads.open(exchange, async move {
      match connection {
        Some(connection) => handler.open_download(connection, request).await,
        None => Err(DownloadError::Failed),
      }
    });
  }

  /// Whether the machine still waits for `done`. What was answered has no guard from here on.
  fn is_wanted(&mut self, done: &Done<A>) -> bool {
    match done {
      Done::Authenticated { ticket, .. } => {
        let index = self.asked.iter().position(|asked| asked.ticket == *ticket);
        index.map(|index| self.asked.swap_remove(index)).is_some()
      }
      Done::Resolved { token, .. } => {
        let tasks = self.ops.get_mut(&token.op());
        tasks.is_some_and(|tasks| tasks.fields.remove(token).is_some())
      }
      Done::SourceOpened { op, answer: Ok(()) } | Done::SourceEvent { op, .. } => {
        self.ops.get(op).is_some_and(|tasks| tasks.source.is_some())
      }
      Done::SourceOpened { op, answer: Err(_) } | Done::SourceEnded { op, .. } => {
        let tasks = self.ops.get_mut(op);
        tasks.is_some_and(|tasks| tasks.source.take().is_some())
      }
      Done::SpoolWritten { part, .. } | Done::SpoolFailed { part, .. } => self.spools.has(*part),
      Done::Revoked { .. }
      | Done::DownloadOpened { .. }
      | Done::Pulled { .. }
      | Done::UploadDemand { .. }
      | Done::UploadReleased { .. }
      | Done::Broken => true,
    }
  }
}

/// Nobody hears it once the connection is gone, and then nobody waits for it.
fn send<A: App>(answering: &mpsc::UnboundedSender<Guarded<Done<A>>>, done: Done<A>) {
  let _ = answering.unbounded_send(Guarded::new(done));
}

/// What a panic of a resolver or of a source is to the client. Its text is for the process's own
/// log.
fn internal<V>() -> FieldError<V> {
  FieldError::new("internal error")
}

/// Awaits a boxed application future and drops it inside a separate unwind boundary so a panic in
/// poll, in drop, or in both returns `None` instead of unwinding out of the task or aborting
/// during cleanup.
async fn caught<T>(mut future: Guarded<BoxFuture<'static, T>>) -> Option<T> {
  let answer = {
    let inner = future.as_mut()?;
    AssertUnwindSafe(inner.as_mut()).catch_unwind().await
  };
  let dropped = match future.take() {
    Some(future) => catch_unwind(AssertUnwindSafe(move || drop(future))),
    None => Ok(()),
  };
  match (answer, dropped) {
    (Ok(value), Ok(())) => Some(value),
    (Ok(value), Err(payload)) => {
      quiet_drop(value);
      quiet_drop(payload);
      None
    }
    (Err(payload), Ok(())) => {
      quiet_drop(payload);
      None
    }
    (Err(poll_payload), Err(drop_payload)) => {
      quiet_drop(poll_payload);
      quiet_drop(drop_payload);
      None
    }
  }
}

/// Pulls one item of `events` for each demand, until they end.
async fn pull<A: App>(
  op: OpId,
  mut events: Guarded<SourceStream<A::Value>>,
  mut demands: mpsc::Receiver<()>,
  answering: mpsc::UnboundedSender<Guarded<Done<A>>>,
) {
  while demands.next().await.is_some() {
    let item = {
      let Some(stream) = events.as_mut() else {
        return;
      };
      AssertUnwindSafe(stream.next()).catch_unwind().await
    };
    let end = match item {
      Ok(Some(Ok(value))) => {
        send(&answering, Done::SourceEvent { op, value });
        continue;
      }
      Ok(Some(Err(error))) => SourceEnd::Error(error),
      Ok(None) => SourceEnd::Complete,
      Err(payload) => {
        quiet_drop(payload);
        SourceEnd::Error(internal())
      }
    };
    let dropped = match events.take() {
      Some(events) => catch_unwind(AssertUnwindSafe(move || drop(events))),
      None => Ok(()),
    };
    let end = match dropped {
      Ok(()) => end,
      Err(payload) => {
        quiet_drop(end);
        quiet_drop(payload);
        SourceEnd::Error(internal())
      }
    };
    send(&answering, Done::SourceEnded { op, end });
    return;
  }
}

type Cx<'c, A> = FieldCx<'c, Bytes, <A as App>::Space, RequestContext<A>>;

impl<A, H, R> Resolve<'static, Bytes, A::Space, RequestContext<A>, Owned<Bytes>>
  for Adapter<A, H, R>
where
  A: ServerApp,
  H: AsyncHandler<A>,
  R: RuntimeLite,
{
  fn field(
    &mut self,
    cx: &mut Cx<'_, A>,
    field: &FieldRequest<'_, 'static, Bytes, A::Value, Owned<Bytes>>,
  ) -> Resolution<A::Value> {
    // Caught here and not further out, so that this unwinding does not cross the machine: the other
    // operations of the connection, a mutation that has begun among them, go on.
    let handler = &self.handler;
    let answer = match catch_unwind(AssertUnwindSafe(|| handler.field(cx, field))) {
      Ok(answer) => answer,
      Err(payload) => {
        quiet_drop(payload);
        Answer::Now(Err(internal()))
      }
    };
    let answer = match answer {
      Answer::Now(Ok(value)) => return Resolution::Value(value),
      Answer::Now(Err(error)) => return Resolution::Error(error),
      Answer::Later(answer) => Guarded::new(answer),
    };
    let token = cx.token();
    let answering = self.answering.clone();
    let task = Task::spawn(async move {
      let answer = caught(answer).await.unwrap_or_else(|| Err(internal()));
      send::<A>(&answering, Done::Resolved { token, answer });
    });
    let tasks = self.ops.entry(cx.op()).or_default();
    tasks.fields.insert(token, task);
    Resolution::Pending
  }

  fn source(
    &mut self,
    cx: &mut Cx<'_, A>,
    field: &SourceField<'_, 'static, Bytes, A::Value, Owned<Bytes>>,
  ) -> Resolution<()> {
    let op = cx.op();
    let answering = self.answering.clone();
    // One demand is out at a time, and a channel holds one for each of its senders.
    let (demand, demands) = mpsc::channel(0);
    // As in `field`.
    let handler = &self.handler;
    let answer = match catch_unwind(AssertUnwindSafe(|| handler.source(cx, field))) {
      Ok(answer) => answer,
      Err(payload) => {
        quiet_drop(payload);
        SourceAnswer::Now(Err(internal()))
      }
    };
    let (task, resolution) = match answer {
      SourceAnswer::Now(Ok(events)) => {
        let events = Guarded::new(events);
        let task = Task::spawn(pull(op, events, demands, answering));
        (task, Resolution::Value(()))
      }
      SourceAnswer::Now(Err(error)) => {
        // An error with extensions of the application's own type cannot be returned from here.
        let answer = Err(error);
        self.ops.entry(op).or_default().source = Some(Source::Failed);
        self.answer(Done::SourceOpened { op, answer });
        return Resolution::Pending;
      }
      SourceAnswer::Later(opening) => {
        let opening = Guarded::new(opening);
        let task = Task::spawn(async move {
          match caught(opening).await.unwrap_or_else(|| Err(internal())) {
            Ok(events) => {
              let events = Guarded::new(events);
              send::<A>(&answering, Done::SourceOpened { op, answer: Ok(()) });
              pull(op, events, demands, answering).await;
            }
            Err(error) => {
              let answer = Err(error);
              send::<A>(&answering, Done::SourceOpened { op, answer });
            }
          }
        });
        (task, Resolution::Pending)
      }
    };
    self.ops.entry(op).or_default().source = Some(Source::Runs {
      demand,
      _task: task,
    });
    resolution
  }
}

impl<A, H, R> Handler<A> for Adapter<A, H, R>
where
  A: ServerApp,
  H: AsyncHandler<A>,
  R: RuntimeLite,
{
  fn begin(&mut self, cx: &RequestContext<A>) -> (A::Space, A::Value) {
    let uploads = self.uploads.begin(cx.uploads());
    self.handler.begin(cx, &uploads)
  }
}

impl<A, H, R> Host<A> for Adapter<A, H, R>
where
  A: ServerApp,
  H: AsyncHandler<A>,
  R: RuntimeLite,
{
  fn act(&mut self, action: Action<A>) {
    match action {
      Action::Authenticate { ticket, input } => self.ask(ticket, input),
      Action::Abandon { token } => {
        if let Some(tasks) = self.ops.get_mut(&token.op()) {
          tasks.fields.remove(&token);
        }
      }
      Action::SourceDemand { op } => {
        let source = self
          .ops
          .get_mut(&op)
          .and_then(|tasks| tasks.source.as_mut());
        if let Some(Source::Runs { demand, .. }) = source {
          // A task that is gone has sent the end of its source.
          let _ = demand.try_send(());
        }
      }
      Action::OpEnded { op, .. } => {
        self.ops.remove(&op);
      }
      Action::UploadStart {
        upload,
        filename,
        content_type,
      } => {
        let head = Head {
          filename,
          content_type,
        };
        self.uploads.start(upload, head);
      }
      Action::UploadData { upload, data } => self.uploads.data(upload, data),
      Action::UploadEnd { upload, result } => self.uploads.end(upload, result),
      Action::UploadReplay {
        upload,
        offset,
        len,
      } => {
        match self.spools.file(upload.part()) {
          Some(file) => self.uploads.replay(upload, file, offset, len),
          // The machine replays what was written, so there is one. A reader is not left to wait.
          None => self.uploads.end(upload, Err(UploadError::Spool)),
        }
      }
      Action::SpoolOpen { part, principal } => {
        self.spools.open(part, Principal::share_key(&principal))
      }
      Action::SpoolWrite { part, offset, data } => match self.spools.write(part, offset, data) {
        Ok(()) => self.write_spools(),
        Err(error) => self.answer(Done::SpoolFailed { part, error }),
      },
      Action::SpoolDiscard { part } => {
        self.uploads.discard(part);
        self.spools.discard(part);
        self.write_spools();
      }
      Action::OpenDownload {
        exchange,
        target,
        method,
        principal,
        head,
      } => {
        let request = DownloadRequest {
          target,
          method,
          principal,
          head,
        };
        self.open_download(exchange, request);
      }
      Action::ReadDownload {
        exchange,
        offset,
        max,
      } => self.downloads.read(exchange, offset, max),
      Action::CloseDownload { exchange } => self.downloads.close(exchange),
      // The end of what is spooled, whose last write says the same, and the end of a round, since
      // nothing is gathered here.
      _ => {}
    }
  }

  fn event(&mut self, event: Event) {
    if let Some(connection) = self.connection {
      let event = &event;
      self
        .handler
        .event(ServerEvent::Connection { connection, event });
    }
  }

  fn poll_done(&mut self, cx: &mut Context<'_>) -> Poll<Done<A>> {
    if let Poll::Ready(Some(revocation)) = self.revocations.poll_next_unpin(cx) {
      let Revocation { ticket, reason } = revocation;
      return Poll::Ready(Done::Revoked { ticket, reason });
    }
    // This end keeps a sender, so the channel does not close.
    while let Poll::Ready(Some(mut done)) = self.answers.poll_next_unpin(cx) {
      if done.as_ref().is_some_and(|done| self.is_wanted(done))
        && let Some(done) = done.take()
      {
        return Poll::Ready(done);
      }
    }
    if let Poll::Ready(report) = self.uploads.poll_report(cx) {
      return Poll::Ready(match report {
        Report::Demand { upload, credit } => Done::UploadDemand { upload, credit },
        Report::Released { upload } => Done::UploadReleased { upload },
      });
    }
    let told = ready!(self.downloads.poll_answer(cx));
    Poll::Ready(match told {
      Told::Opened { exchange, answer } => Done::DownloadOpened { exchange, answer },
      Told::Pulled { exchange, answer } => Done::Pulled { exchange, answer },
    })
  }

  fn poll_splice(
    &mut self,
    cx: &mut Context<'_>,
    splice: Splice,
  ) -> Poll<Result<&[u8], SpliceError>> {
    self.downloads.poll_splice(cx, splice)
  }
}
