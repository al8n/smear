//! What one connection has for its disk.

use std::{
  mem,
  sync::{Arc, Mutex, MutexGuard, PoisonError},
  vec::Vec,
};

use bytes_1::Bytes;
use graphql_http_proto::{PartId, SpoolError};

use super::file::{SpoolFile, why};
use crate::pieces::{self, Pieces};

/// What a connection has for its disk, and whether a job is out for it. The connection's task and
/// its job share it.
///
/// One job at a time takes all that waits. A job for each write, or for each part, would be bounded
/// in octets and not in number, and every connection shares the threads they block.
#[derive(Default)]
pub(crate) struct Queue {
  writes: Vec<Write>,
  /// Files that nobody writes any more. Whoever drops the last hold of one deletes it.
  removed: Vec<Arc<SpoolFile>>,
  is_running: bool,
}

/// The octets of one part that wait, in one row.
struct Write {
  part: PartId,
  file: Arc<SpoolFile>,
  /// Where the first of them stands in the part.
  offset: u64,
  pieces: Pieces,
}

/// All that waited, for the job.
pub(super) struct Batch {
  writes: Vec<Write>,
  removed: Vec<Arc<SpoolFile>>,
}

impl Write {
  /// Where the octet behind them stands in the part.
  const fn end(&self) -> u64 {
    self.offset.saturating_add(self.pieces.len())
  }

  /// Writes them. Answers how many there were or why not, and nothing for a part that has failed
  /// before.
  fn run(mut self) -> Option<Result<u64, SpoolError>> {
    if self.file.has_failed() {
      return None;
    }
    let octets = self.pieces.len();
    let pieces: Vec<Bytes> = core::iter::from_fn(|| self.pieces.pop()).collect();
    match self.file.write(self.offset, &pieces) {
      Ok(()) => Some(Ok(octets)),
      Err(error) => self.file.fail().then(|| Err(why(&error))),
    }
  }
}

impl Queue {
  /// Queues `data`, which stands at `offset` in `part`. Its octets are taken from the ledger here,
  /// before anything is written, and one that has no room for them fails the part.
  ///
  /// What comes for a part that has failed is dropped.
  pub(super) fn push(
    &mut self,
    part: PartId,
    file: &Arc<SpoolFile>,
    offset: u64,
    data: Bytes,
  ) -> Result<(), SpoolError> {
    if file.has_failed() {
      return Ok(());
    }
    if !file.take(pieces::octets(data.len())) {
      return if file.fail() {
        Err(SpoolError::Full)
      } else {
        Ok(())
      };
    }
    let mut writes = self.writes.iter_mut();
    let row = writes.find(|write| write.part == part && write.end() == offset);
    if let Some(write) = row {
      write.pieces.push(data);
      return Ok(());
    }
    let mut pieces = Pieces::default();
    pieces.push(data);
    self.writes.push(Write {
      part,
      file: Arc::clone(file),
      offset,
      pieces,
    });
    Ok(())
  }

  /// Drops what waits for `part`, whose octets nobody counts any more, and keeps its file for the
  /// job to delete. What a job has of it and has not begun to write is not written.
  pub(super) fn discard(&mut self, part: PartId, file: Arc<SpoolFile>) {
    file.fail();
    self.writes.retain(|write| write.part != part);
    self.removed.push(file);
  }

  /// Whether a job has to be spawned now. From then on one is out.
  pub(super) fn wants_job(&mut self) -> bool {
    let waits = !self.writes.is_empty() || !self.removed.is_empty();
    let wants = waits && !self.is_running;
    self.is_running |= wants;
    wants
  }

  /// All that waits, for the job that is out. When nothing does, that one ends.
  fn take(&mut self) -> Option<Batch> {
    if self.writes.is_empty() && self.removed.is_empty() {
      self.is_running = false;
      return None;
    }
    Some(Batch {
      writes: mem::take(&mut self.writes),
      removed: mem::take(&mut self.removed),
    })
  }

  /// How many octets wait.
  #[cfg(all(test, feature = "tokio"))]
  fn len(&self) -> u64 {
    self.writes.iter().map(|write| write.pieces.len()).sum()
  }
}

/// Nothing under the lock can panic half-way.
pub(super) fn lock(queue: &Mutex<Queue>) -> MutexGuard<'_, Queue> {
  queue.lock().unwrap_or_else(PoisonError::into_inner)
}

/// The job: does all that waits in `queue`, until nothing does. `tell` is given what became of the
/// octets of each part, once they can be read or cannot be written.
///
/// It finishes what the connection leaves behind, too. A file that is discarded meanwhile is
/// deleted behind its writes, since they hold it.
///
/// It blocks.
pub(crate) fn work(queue: &Mutex<Queue>, mut tell: impl FnMut(PartId, Result<u64, SpoolError>)) {
  loop {
    let batch = lock(queue).take();
    let Some(Batch { writes, removed }) = batch else {
      return;
    };
    for write in writes {
      let part = write.part;
      if let Some(outcome) = write.run() {
        tell(part, outcome);
      }
    }
    drop(removed);
  }
}

#[cfg(all(test, feature = "tokio"))]
mod tests;
