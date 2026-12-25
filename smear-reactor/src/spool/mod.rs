//! The spool: files of a form that nobody has asked for yet, on disk.
//!
//! A server has one [`Spool`], which is a directory and a [`Ledger`]. Each connection has its own
//! [`Spools`], which are the parts it spools now, and one [`Queue`] of what is to be done for them.

mod file;
mod ledger;
mod queue;

use core::{
  convert::Infallible,
  hash::{BuildHasher as _, Hasher as _},
};
use std::{
  boxed::Box,
  collections::HashMap,
  fs::{self, DirBuilder},
  hash::RandomState,
  io,
  path::PathBuf,
  process,
  sync::{Arc, Mutex},
  time::{SystemTime, UNIX_EPOCH},
};

use agnostic_lite::RuntimeLite;
use bytes_1::Bytes;
use futures_channel::mpsc;
use futures_util::StreamExt as _;
use graphql_http_proto::{PartId, SpoolError};

pub(crate) use file::SpoolFile;
use ledger::Ledger;
pub(crate) use queue::{Queue, work};

use crate::admission::Permit;

/// How many names are tried for the directory.
const NAMES: usize = 8;

/// The spool of one server. The last hold of it removes the directory, and then lets `serve`
/// return.
pub(crate) struct Spool {
  directory: PathBuf,
  ledger: Ledger,
  /// Takes the files that readers let go of, to [`delete`].
  released: mpsc::UnboundedSender<Arc<SpoolFile>>,
  /// Never sent on. `serve` waits until every one of these is gone.
  _running: mpsc::Sender<Infallible>,
}

/// What a spool may take, and where it is.
#[derive(Clone, PartialEq, Eq, Debug)]
pub(crate) struct SpoolOptions {
  pub(crate) total: u64,
  pub(crate) share: u64,
  /// The directory that the spool makes its own in.
  pub(crate) parent: PathBuf,
}

impl Spool {
  /// Makes the directory, which nobody else may enter, under a name that nothing had. What readers
  /// let go of is sent to `released`.
  ///
  /// It blocks.
  pub(crate) fn create(
    options: &SpoolOptions,
    released: mpsc::UnboundedSender<Arc<SpoolFile>>,
    running: mpsc::Sender<Infallible>,
  ) -> io::Result<Self> {
    let directory = make(|| options.parent.join(name()))?;
    Ok(Self {
      directory,
      ledger: Ledger::new(options.total, options.share),
      released,
      _running: running,
    })
  }

  #[cfg(all(test, feature = "tokio"))]
  pub(crate) fn ledger(&self) -> &Ledger {
    &self.ledger
  }

  #[cfg(all(test, feature = "tokio"))]
  pub(crate) fn directory(&self) -> &std::path::Path {
    &self.directory
  }
}

impl Drop for Spool {
  fn drop(&mut self) {
    // Every file in it had an owner, which has deleted it. What else is there is not the server's.
    let _ = fs::remove_dir(&self.directory);
  }
}

/// Drops each file of `released` on a thread that may block, which deletes it if nobody else holds
/// it. It ends with the spool, whose files are the only ones.
pub(crate) async fn delete<R: RuntimeLite>(mut released: mpsc::UnboundedReceiver<Arc<SpoolFile>>) {
  while let Some(file) = released.next().await {
    R::spawn_blocking_detach(move || drop(file));
  }
}

/// Makes a directory under the first name of `names` that is free.
fn make(mut names: impl FnMut() -> PathBuf) -> io::Result<PathBuf> {
  let mut builder = DirBuilder::new();
  // A parent that is missing is a mistake in the options, and is not made.
  builder.recursive(false);
  #[cfg(unix)]
  std::os::unix::fs::DirBuilderExt::mode(&mut builder, 0o700);
  let mut tried = 0_usize;
  loop {
    let name = names();
    tried = tried.saturating_add(1);
    match builder.create(&name) {
      Ok(()) => return Ok(name),
      Err(error) if error.kind() == io::ErrorKind::AlreadyExists && tried < NAMES => {}
      Err(error) => return Err(error),
    }
  }
}

/// A name for the directory. Whoever cleans up behind a crash sees whose it was, and nobody can say
/// it beforehand.
fn name() -> String {
  let since = SystemTime::now().duration_since(UNIX_EPOCH);
  let nanos = since.map_or(0, |since| since.as_nanos());
  // Its keys are fresh, and the operating system's.
  let digits = RandomState::new().build_hasher().finish();
  format!("smear-spool-{}-{nanos}-{digits:016x}", process::id())
}

/// The parts that one connection spools.
pub(crate) struct Spools {
  /// `None` where no request may have an upload.
  spool: Option<Arc<Spool>>,
  /// The connection's place under the limits, which each file holds too.
  place: Arc<Permit>,
  /// The connection's number, for the names of its files.
  connection: u64,
  parts: HashMap<PartId, Part>,
  queue: Arc<Mutex<Queue>>,
}

/// A part from the time its spool is opened until it is discarded.
struct Part {
  /// Whose share it is taken from. The file has it once there is one.
  key: Box<[u8]>,
  file: Option<Arc<SpoolFile>>,
}

impl Spools {
  pub(crate) fn new(spool: Option<Arc<Spool>>, place: Arc<Permit>, connection: u64) -> Self {
    Self {
      spool,
      place,
      connection,
      parts: HashMap::new(),
      queue: Arc::default(),
    }
  }

  /// `part` is spooled from here on, out of the share `key`.
  pub(crate) fn open(&mut self, part: PartId, key: &[u8]) {
    let key = Box::from(key);
    self.parts.insert(part, Part { key, file: None });
  }

  /// Queues `data`, which stands at `offset` in `part`.
  ///
  /// # Errors
  ///
  /// Why the part has failed, once.
  pub(crate) fn write(&mut self, part: PartId, offset: u64, data: Bytes) -> Result<(), SpoolError> {
    let Some(kept) = self.parts.get_mut(&part) else {
      return Ok(());
    };
    let file = match &kept.file {
      Some(file) => file,
      None => {
        let spool = self.spool.as_ref().ok_or(SpoolError::Failed)?;
        let (exchange, file) = (part.exchange().get(), part.file());
        let name = format!("{}-{exchange}-{file}", self.connection);
        let path = spool.directory.join(name);
        let key = core::mem::take(&mut kept.key);
        let file = SpoolFile::new(
          Arc::clone(spool),
          Arc::clone(&self.place),
          key,
          path,
          offset,
        );
        &*kept.file.insert(Arc::new(file))
      }
    };
    queue::lock(&self.queue).push(part, file, offset, data)
  }

  /// Gives `part` up. Its file is deleted once no job writes it and no reader reads it.
  pub(crate) fn discard(&mut self, part: PartId) {
    if let Some(Part {
      file: Some(file), ..
    }) = self.parts.remove(&part)
    {
      queue::lock(&self.queue).discard(part, file);
    }
  }

  /// The file of `part`, to be read.
  pub(crate) fn file(&self, part: PartId) -> Option<Arc<SpoolFile>> {
    self.parts.get(&part)?.file.clone()
  }

  /// Whether `part` has not been given up.
  pub(crate) fn has(&self, part: PartId) -> bool {
    self.parts.contains_key(&part)
  }

  /// The queue, if a job has to be spawned for it now.
  pub(crate) fn job(&self) -> Option<Arc<Mutex<Queue>>> {
    queue::lock(&self.queue)
      .wants_job()
      .then(|| Arc::clone(&self.queue))
  }
}

#[cfg(all(test, feature = "tokio"))]
pub(crate) mod tests;
