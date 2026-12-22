//! One part of a form, on disk.

use core::sync::atomic::{AtomicBool, AtomicU64, Ordering};
use std::{
  boxed::Box,
  fs::{self, File, OpenOptions},
  io::{self, Read as _, Seek as _, SeekFrom, Write as _},
  path::PathBuf,
  sync::Arc,
};

use bytes_1::Bytes;
use graphql_http_proto::SpoolError;

use super::Spool;
use crate::{admission::Permit, pieces};

/// One part's file, by its path. Its drop deletes the file, gives back what was taken for it, and
/// then lets go of its connection's place.
///
/// It holds no descriptor. A client can send many files in the order in which nobody reads them,
/// and then send slowly: kept open, they would be as many descriptors for as long as it likes, and
/// a few connections would use up the process's. So each job opens the file by its path, and
/// closes it.
///
/// One job at a time writes. The readers come once all of it is written.
pub(crate) struct SpoolFile {
  /// Whose share it is taken from.
  key: Box<[u8]>,
  path: PathBuf,
  /// The part's octet that stands first in the file. Those before went to a reader.
  first: u64,
  /// How many octets were taken from the ledger for it.
  taken: AtomicU64,
  /// How many are written.
  written: AtomicU64,
  /// The file is this one's: it was made, and is to be deleted.
  is_made: AtomicBool,
  /// Nothing more is written of it, and that was told.
  has_failed: AtomicBool,
  /// The place of its connection under the limits. What a connection leaves behind on a slow disk
  /// is still its client's, whichever job or reader holds it.
  _place: Arc<Permit>,
  /// Behind the rest: the directory goes with the last of these.
  spool: Arc<Spool>,
}

impl SpoolFile {
  pub(super) fn new(
    spool: Arc<Spool>,
    place: Arc<Permit>,
    key: Box<[u8]>,
    path: PathBuf,
    first: u64,
  ) -> Self {
    Self {
      key,
      path,
      first,
      taken: AtomicU64::new(0),
      written: AtomicU64::new(0),
      is_made: AtomicBool::new(false),
      has_failed: AtomicBool::new(false),
      _place: place,
      spool,
    }
  }

  /// Lets go of this hold of the file where that may block. A reader can be dropped anywhere: on a
  /// worker of the runtime, whose other tasks would wait for the deletion, or outside of it, where
  /// nothing can be spawned.
  pub(crate) fn let_go(self: Arc<Self>) {
    // Not by a hold of the spool, which would then be let go of here.
    let released = self.spool.released.clone();
    // Once the runtime is gone this comes back, and is dropped here.
    let _ = released.unbounded_send(self);
  }

  /// Takes `octets` more from the ledger. Answers whether it had room.
  #[must_use]
  pub(super) fn take(&self, octets: u64) -> bool {
    let has_room = self.spool.ledger.take(&self.key, octets);
    if has_room {
      self.taken.fetch_add(octets, Ordering::Relaxed);
    }
    has_room
  }

  /// Notes that it has failed. Answers whether it had not before, so that it is told once.
  pub(super) fn fail(&self) -> bool {
    !self.has_failed.swap(true, Ordering::Relaxed)
  }

  pub(super) fn has_failed(&self) -> bool {
    self.has_failed.load(Ordering::Relaxed)
  }

  /// Where the part's octet `at` stands in the file. `None` for one that went to a reader.
  const fn place(&self, at: u64) -> Option<u64> {
    at.checked_sub(self.first)
  }

  /// Writes `octets`, the first of which is the part's octet `at`, behind what is written. When it
  /// returns, whoever opens the file reads them.
  ///
  /// It blocks.
  pub(super) fn write(&self, at: u64, octets: &[Bytes]) -> io::Result<()> {
    let end = self.written.load(Ordering::Relaxed);
    let place = self.place(at).filter(|place| *place == end);
    let place = place.ok_or(io::ErrorKind::InvalidInput)?;
    let mut file = self.open_to_write()?;
    file.seek(SeekFrom::Start(place))?;
    let mut end = end;
    for piece in octets {
      file.write_all(piece)?;
      end = end.saturating_add(pieces::octets(piece.len()));
    }
    self.written.store(end, Ordering::Relaxed);
    Ok(())
  }

  /// The first time it makes the file, and nothing that is there already will do.
  fn open_to_write(&self) -> io::Result<File> {
    let mut options = OpenOptions::new();
    options.write(true);
    if self.is_made.load(Ordering::Relaxed) {
      return options.open(&self.path);
    }
    options.create_new(true);
    #[cfg(unix)]
    std::os::unix::fs::OpenOptionsExt::mode(&mut options, 0o600);
    let file = options.open(&self.path)?;
    self.is_made.store(true, Ordering::Relaxed);
    Ok(file)
  }

  /// Reads the part's octets from `at` on, as many as `into` holds. Fewer are an error.
  ///
  /// It blocks.
  pub(crate) fn read(&self, at: u64, into: &mut [u8]) -> io::Result<()> {
    let place = self.place(at).ok_or(io::ErrorKind::InvalidInput)?;
    let mut file = File::open(&self.path)?;
    file.seek(SeekFrom::Start(place))?;
    file.read_exact(into)
  }
}

impl Drop for SpoolFile {
  fn drop(&mut self) {
    if self.is_made.load(Ordering::Relaxed) {
      // One that cannot be deleted leaves the directory too, and nobody is there to be told.
      let _ = fs::remove_file(&self.path);
    }
    let taken = self.taken.load(Ordering::Relaxed);
    self.spool.ledger.give(&self.key, taken);
  }
}

/// What the machine is told of `error`.
pub(super) fn why(error: &io::Error) -> SpoolError {
  match error.kind() {
    io::ErrorKind::StorageFull | io::ErrorKind::QuotaExceeded | io::ErrorKind::FileTooLarge => {
      SpoolError::Full
    }
    _ => SpoolError::Failed,
  }
}

#[cfg(all(test, feature = "tokio"))]
mod tests;
