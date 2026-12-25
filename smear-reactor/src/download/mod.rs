//! Files that the application serves beside its GraphQL endpoint.

mod copy;

use core::{
  num::NonZeroU32,
  panic::AssertUnwindSafe,
  task::{Context, Poll},
};
use std::{boxed::Box, collections::HashMap, fs::File, io, sync::Arc};

use agnostic_lite::RuntimeLite;
use bytes_1::Bytes;
use futures_channel::mpsc;
use futures_util::{FutureExt as _, StreamExt as _, future::BoxFuture};
use graphql_http_proto::{
  App, Body, DownloadError, DownloadMethod, ExchangeId, Representation, RequestHead, Splice,
};

use crate::{
  admission::Permit,
  conn::host::SpliceError,
  task::{Task, blocking},
};
use copy::SpliceCopy;

/// What a client asks to download. The server alone makes one, and more may come.
#[non_exhaustive]
pub struct DownloadRequest<A: App> {
  /// The path and the query behind the machine's `download_prefix`, as the client sent them.
  /// Decode it by segment, and refuse `..`, `%2F` and `%00`, before it goes near a file system.
  pub target: Box<str>,
  /// Whether it is a `GET` or a `HEAD`.
  pub method: DownloadMethod,
  /// Who asks.
  pub principal: A::Principal,
  /// The head of the request.
  pub head: Arc<RequestHead>,
}

/// An opened download: what it is, and where its octets come from.
#[non_exhaustive]
pub struct Download {
  /// What its response says of it.
  pub representation: Representation,
  /// Its octets. A source that is not of the kind that the representation's `body` states is a
  /// mistake, and its client is answered 500.
  pub source: DownloadSource,
}

impl Download {
  /// `representation`, with its octets from `source`.
  pub const fn new(representation: Representation, source: DownloadSource) -> Self {
    Self {
      representation,
      source,
    }
  }
}

/// Where the octets of a download come from.
#[non_exhaustive]
pub enum DownloadSource {
  /// From the application, for [`Body::Pull`].
  Pull(Box<dyn PullSource>),
  /// From a file that the server reads by itself, for [`Body::Splice`]. Its position is neither
  /// used nor changed on Unix, so clones of one `File` can be served at once there. On Windows
  /// their position moves, and nothing here goes by it.
  File(File),
}

/// Octets that the application gives when it is asked for them.
pub trait PullSource: Send + 'static {
  /// At least one and up to `max` octets from the octet `offset` of the representation on. None at
  /// all is its end, which a representation without a length has.
  ///
  /// An error cuts the download: its status has been sent.
  fn read(&mut self, offset: u64, max: NonZeroU32) -> BoxFuture<'_, io::Result<Bytes>>;
}

/// Whether the source is of the kind that the representation states.
fn agree(download: &Download) -> bool {
  matches!(
    (&download.representation.body, &download.source),
    (Body::Pull { .. }, DownloadSource::Pull(_)) | (Body::Splice { .. }, DownloadSource::File(_))
  )
}

/// The downloads of one connection, from the question until the machine lets go of them.
pub(crate) struct Downloads<R: RuntimeLite> {
  open: HashMap<ExchangeId, Source<R>>,
  answers: mpsc::UnboundedReceiver<Answer>,
  answering: mpsc::UnboundedSender<Answer>,
  /// The connection's place under the limits, which a read of a file holds too.
  place: Arc<Permit>,
  /// How much of a file is read at once.
  buffer: NonZeroU32,
}

/// Where one download is.
enum Source<R: RuntimeLite> {
  /// The application opens it.
  Opens {
    _task: Task<R>,
  },
  Pull(Box<dyn PullSource>),
  /// The application reads it. The task has the source, which its future borrows.
  Reads {
    _task: Task<R>,
  },
  File(SpliceCopy),
}

/// What a task brings back.
enum Answer {
  Opened {
    exchange: ExchangeId,
    result: Result<Download, DownloadError>,
  },
  Read {
    exchange: ExchangeId,
    source: Box<dyn PullSource>,
    result: Result<Bytes, DownloadError>,
  },
}

/// What the machine is told.
pub(crate) enum Told {
  Opened {
    exchange: ExchangeId,
    answer: Result<Representation, DownloadError>,
  },
  Pulled {
    exchange: ExchangeId,
    answer: Result<Bytes, DownloadError>,
  },
}

impl<R: RuntimeLite> Downloads<R> {
  pub(crate) fn new(place: Arc<Permit>, buffer: NonZeroU32) -> Self {
    let (answering, answers) = mpsc::unbounded();
    Self {
      open: HashMap::new(),
      answers,
      answering,
      place,
      buffer,
    }
  }

  /// Has the application open what `exchange` asks for. It is always answered, since the machine
  /// waits for that without a limit: a panic is a failure.
  pub(crate) fn open(
    &mut self,
    exchange: ExchangeId,
    opens: impl Future<Output = Result<Download, DownloadError>> + Send + 'static,
  ) {
    let answering = self.answering.clone();
    let task = Task::spawn(async move {
      let result = AssertUnwindSafe(opens).catch_unwind().await;
      let result = result.unwrap_or(Err(DownloadError::Failed));
      // Nobody waits for it once the connection is gone.
      let _ = answering.unbounded_send(Answer::Opened { exchange, result });
    });
    self.open.insert(exchange, Source::Opens { _task: task });
  }

  /// Has the application read up to `max` octets from `offset` on.
  pub(crate) fn read(&mut self, exchange: ExchangeId, offset: u64, max: NonZeroU32) {
    let Some(open) = self.open.remove(&exchange) else {
      return;
    };
    let mut source = match open {
      Source::Pull(source) => source,
      // The machine asks for one piece at a time, and of what is pulled alone.
      open => {
        self.open.insert(exchange, open);
        return;
      }
    };
    let answering = self.answering.clone();
    let task = Task::spawn(async move {
      let reads = async { source.read(offset, max).await };
      let result = match AssertUnwindSafe(reads).catch_unwind().await {
        Ok(Ok(octets)) => Ok(octets),
        // What went wrong is the application's to log.
        Ok(Err(_)) | Err(_) => Err(DownloadError::Failed),
      };
      let _ = answering.unbounded_send(Answer::Read {
        exchange,
        source,
        result,
      });
    });
    self.open.insert(exchange, Source::Reads { _task: task });
  }

  /// Lets go of what was opened for `exchange`, and of the task that has it.
  pub(crate) fn close(&mut self, exchange: ExchangeId) {
    self.open.remove(&exchange);
  }

  /// The next answer for the machine.
  pub(crate) fn poll_answer(&mut self, cx: &mut Context<'_>) -> Poll<Told> {
    // This end keeps a sender, so the channel does not close.
    while let Poll::Ready(Some(answer)) = self.answers.poll_next_unpin(cx) {
      match answer {
        Answer::Opened { exchange, result } => {
          let answer = self.opened(exchange, result);
          return Poll::Ready(Told::Opened { exchange, answer });
        }
        Answer::Read {
          exchange,
          source,
          result,
        } => {
          // The machine may have let go of it while it was read.
          if let Some(open) = self.open.get_mut(&exchange) {
            *open = Source::Pull(source);
            let answer = result;
            return Poll::Ready(Told::Pulled { exchange, answer });
          }
        }
      }
    }
    Poll::Pending
  }

  /// Keeps the source of what was opened. The machine closes it, whatever becomes of the exchange.
  fn opened(
    &mut self,
    exchange: ExchangeId,
    result: Result<Download, DownloadError>,
  ) -> Result<Representation, DownloadError> {
    self.open.remove(&exchange);
    let download = result?;
    if !agree(&download) {
      return Err(DownloadError::Failed);
    }
    let source = match download.source {
      DownloadSource::Pull(source) => Source::Pull(source),
      DownloadSource::File(file) => Source::File(SpliceCopy::new(
        file,
        self.buffer,
        Arc::clone(&self.place),
        blocking::<R>,
      )),
    };
    self.open.insert(exchange, source);
    Ok(download.representation)
  }

  /// Octets of the file that `splice` names.
  pub(crate) fn poll_splice(
    &mut self,
    cx: &mut Context<'_>,
    splice: Splice,
  ) -> Poll<Result<&[u8], SpliceError>> {
    match self.open.get_mut(&splice.exchange) {
      Some(Source::File(copy)) => copy.poll(cx, splice.offset, splice.n),
      // The machine names a file from its opening to its close, so nobody can say what this is.
      _ => Poll::Ready(Err(SpliceError::Unsupported)),
    }
  }
}
