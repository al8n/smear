//! The files of a request, as its resolvers read them.

use core::{
  fmt,
  future::poll_fn,
  mem,
  num::NonZeroU32,
  pin::Pin,
  task::{Context, Poll, Waker, ready},
};
use std::{
  boxed::Box,
  collections::BTreeMap,
  io,
  sync::{Arc, Mutex, MutexGuard, PoisonError},
  vec,
};

use bytes_1::Bytes;
use futures_channel::{mpsc, oneshot};
use futures_util::{Stream, StreamExt as _};
use graphql_http_proto::{
  PartId, UploadContentType, UploadError, UploadId, UploadPasses, UploadTable,
};

use crate::{
  pieces::{self, Pieces},
  spool::SpoolFile,
  task::Blocking,
};

/// How many octets of a spooled file are read at once.
const REPLAY_READ: u64 = 65_536;

/// The uploads of one operation, by the numbers that stand for them in its variables.
///
/// An upload scalar's `custom_scalar` is given an
/// [`Opaque`](graphql_proto::coerce::InputKind::Opaque) number. Whoever builds the operation's
/// space from this can turn it into a value that holds the file.
#[derive(Clone, Default)]
pub struct Uploads {
  slots: Option<Arc<[Arc<Slot>]>>,
}

impl Uploads {
  /// The upload that stands for `opaque`.
  pub fn get(&self, opaque: u32) -> Option<UploadHandle> {
    let slot = self.slots().get(usize::try_from(opaque).ok()?)?;
    Some(UploadHandle {
      slot: Arc::clone(slot),
    })
  }

  /// How many there are.
  pub fn len(&self) -> usize {
    self.slots().len()
  }

  /// Whether the request has none.
  pub fn is_empty(&self) -> bool {
    self.slots.is_none()
  }

  fn slots(&self) -> &[Arc<Slot>] {
    self.slots.as_deref().unwrap_or(&[])
  }
}

impl fmt::Debug for Uploads {
  fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
    f.debug_struct("Uploads").field("len", &self.len()).finish()
  }
}

/// A file that may be read. Clone it freely: only the first [`attach`](Self::attach) succeeds.
#[derive(Clone)]
pub struct UploadHandle {
  slot: Arc<Slot>,
}

impl UploadHandle {
  /// The upload.
  pub fn id(&self) -> UploadId {
    self.slot.id
  }

  /// Takes the file's one read pass: its octets come once.
  ///
  /// # Errors
  ///
  /// [`UploadError::Taken`], for every call but the first on any clone.
  pub fn attach(&self) -> Result<UploadReader, UploadError> {
    lock(&self.slot.shared.passes).attach(self.slot.id)?;
    Ok(UploadReader {
      slot: Arc::clone(&self.slot),
      head: None,
      reading: Reading::Live,
    })
  }
}

impl fmt::Debug for UploadHandle {
  fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
    f.debug_struct("UploadHandle")
      .field("id", &self.slot.id)
      .finish_non_exhaustive()
  }
}

/// The octets of one file, in order. After an error it ends.
///
/// They come as the client sends them, as fast as they are asked for. Files that nobody asks for in
/// time are stored and come from there, which does not show. Dropping this lets the file go.
///
/// One that is moved to a task of the application's own can outlive its operation. For as long as
/// it is in the middle of a stored file it holds that file, its connection's place under the
/// limits, and the return of [`Server::serve`](crate::Server::serve).
///
/// Poll it on a task of the server's runtime.
pub struct UploadReader {
  slot: Arc<Slot>,
  /// What the part says of itself, once it was asked for.
  head: Option<Head>,
  reading: Reading,
}

/// What the part of a file says of itself. All of it is the client's word.
#[derive(Clone, Copy, PartialEq, Eq, Debug)]
#[non_exhaustive]
pub struct UploadMetadata<'r> {
  /// The file's name, if it has one. Never use it as a path.
  pub filename: Option<&'r [u8]>,
  /// Its content type.
  pub content_type: &'r UploadContentType,
}

/// How far a reader is.
enum Reading {
  /// It has what the slot has.
  Live,
  /// The rest is on disk.
  Replay(Replay),
  /// Nothing more comes, and the connection expects nothing more to be said.
  Over,
}

impl UploadReader {
  /// What the file's part says of itself, once it has begun.
  ///
  /// It asks for no octet. Where another file stands in front of this one and nobody reads that,
  /// it is stored first, after the machine's `upload_wait_spool`.
  ///
  /// # Errors
  ///
  /// Why the file has ended, if its part never began.
  pub async fn metadata(&mut self) -> Result<UploadMetadata<'_>, UploadError> {
    if self.head.is_none() {
      let slot = &self.slot;
      self.head = Some(poll_fn(|cx| slot.poll_head(cx)).await?);
    }
    match &self.head {
      Some(head) => Ok(UploadMetadata {
        filename: head.filename.as_deref(),
        content_type: &head.content_type,
      }),
      None => Err(UploadError::Missing),
    }
  }

  /// Lets go of the file, and tells the connection.
  fn release(&mut self) {
    self.reading = Reading::Over;
    self.slot.close();
    let upload = self.slot.id;
    self.slot.report(Report::Released { upload });
  }
}

impl Stream for UploadReader {
  type Item = Result<Bytes, UploadError>;

  fn poll_next(self: Pin<&mut Self>, cx: &mut Context<'_>) -> Poll<Option<Self::Item>> {
    let this = self.get_mut();
    if matches!(this.reading, Reading::Live) {
      match ready!(this.slot.poll_next(cx)) {
        Next::Piece(piece) => return Poll::Ready(Some(Ok(piece))),
        Next::Whole => {
          this.reading = Reading::Over;
          return Poll::Ready(None);
        }
        Next::Failed(error) => {
          this.reading = Reading::Over;
          return Poll::Ready(Some(Err(error)));
        }
        Next::Replay(replay) => this.reading = Reading::Replay(replay),
      }
    }
    let Reading::Replay(replay) = &mut this.reading else {
      return Poll::Ready(None);
    };
    let read = ready!(replay.poll(cx, this.slot.shared.blocking));
    let is_over = replay.left == 0 || !matches!(read, Some(Ok(_)));
    if is_over {
      this.release();
    }
    // Whatever went wrong with the disk is the server's to know.
    Poll::Ready(read.map(|read| read.map_err(|_| UploadError::Spool)))
  }
}

impl Drop for UploadReader {
  fn drop(&mut self) {
    if !matches!(self.reading, Reading::Over) {
      self.release();
    }
  }
}

impl fmt::Debug for UploadReader {
  fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
    f.debug_struct("UploadReader")
      .field("id", &self.slot.id)
      .finish_non_exhaustive()
  }
}

/// The rest of a file, out of the spool. Its drop lets the file go where that may block.
struct Replay {
  /// `None` once the last octets are being read: whoever reads those lets go of it.
  file: Option<Arc<SpoolFile>>,
  /// The part's octet that comes next.
  at: u64,
  left: u64,
  read: Option<oneshot::Receiver<io::Result<Bytes>>>,
}

impl Replay {
  /// Reads the next octets, on a thread that may block. `None` behind the last.
  fn poll(&mut self, cx: &mut Context<'_>, blocking: Blocking) -> Poll<Option<io::Result<Bytes>>> {
    if self.read.is_none() {
      let octets = self.left.min(REPLAY_READ);
      if octets == 0 {
        return Poll::Ready(None);
      }
      let is_last = octets == self.left;
      // The file is deleted where its last hold is dropped, and that blocks too.
      let file = if is_last {
        self.file.take()
      } else {
        self.file.clone()
      };
      let Some(file) = file else {
        return Poll::Ready(None);
      };
      let at = self.at;
      let (sender, receiver) = oneshot::channel();
      blocking(Box::new(move || {
        let mut into = vec![0; usize::try_from(octets).unwrap_or(0)];
        let read = file.read(at, &mut into).map(|()| Bytes::from(into));
        drop(file);
        // The reader may have gone since.
        let _ = sender.send(read);
      }));
      self.read = Some(receiver);
    }
    let Some(read) = &mut self.read else {
      return Poll::Ready(None);
    };
    // The runtime drops work that it has not begun when it stops.
    let read = ready!(Pin::new(read).poll(cx)).unwrap_or_else(|_| Err(io::Error::other("stopped")));
    self.read = None;
    let octets = read.as_ref().map_or(0, |read| pieces::octets(read.len()));
    self.at = self.at.saturating_add(octets);
    self.left = self.left.saturating_sub(octets);
    Poll::Ready(Some(read))
  }
}

impl Drop for Replay {
  fn drop(&mut self) {
    if let Some(file) = self.file.take() {
      file.let_go();
    }
  }
}

/// What the head of a part says.
#[derive(Clone)]
pub(crate) struct Head {
  pub(crate) filename: Option<Bytes>,
  pub(crate) content_type: UploadContentType,
}

/// What a reader reports to its connection.
#[derive(Clone, Copy, PartialEq, Eq, Debug)]
pub(crate) enum Report {
  /// It wants this many octets more.
  Demand {
    upload: UploadId,
    credit: NonZeroU32,
  },
  /// It is done with the upload.
  Released { upload: UploadId },
}

/// What the uploads of one operation have in common.
struct Shared {
  passes: Mutex<UploadPasses>,
  reports: mpsc::UnboundedSender<Report>,
  /// How much a reader asks for at once.
  credit: NonZeroU32,
  blocking: Blocking,
}

/// One upload, between its connection and its reader.
struct Slot {
  id: UploadId,
  shared: Arc<Shared>,
  state: Mutex<State>,
}

#[derive(Default)]
struct State {
  head: Option<Head>,
  pieces: Pieces,
  end: Option<End>,
  /// How much was asked for and did not come yet.
  credit: u64,
  /// The reader is gone, and nothing is kept for it.
  is_closed: bool,
  reader: Option<Waker>,
}

/// What comes behind the pieces.
enum End {
  Whole,
  Failed(UploadError),
  Replay(Replay),
  /// The reader has taken the replay.
  Taken,
}

/// What a slot has for its reader.
enum Next {
  Piece(Bytes),
  Whole,
  Failed(UploadError),
  Replay(Replay),
}

impl Slot {
  /// Tells the connection, if it is still there.
  fn report(&self, report: Report) {
    let _ = self.shared.reports.unbounded_send(report);
  }

  fn poll_head(&self, cx: &mut Context<'_>) -> Poll<Result<Head, UploadError>> {
    let mut state = lock(&self.state);
    if let Some(head) = &state.head {
      return Poll::Ready(Ok(head.clone()));
    }
    match &state.end {
      None => {
        state.reader = Some(cx.waker().clone());
        Poll::Pending
      }
      Some(End::Failed(error)) => Poll::Ready(Err(*error)),
      Some(End::Whole | End::Replay(_) | End::Taken) => Poll::Ready(Err(UploadError::Missing)),
    }
  }

  /// What comes next. A reader that waits for octets, and has asked for none, asks for some.
  fn poll_next(&self, cx: &mut Context<'_>) -> Poll<Next> {
    let mut state = lock(&self.state);
    if let Some(piece) = state.pieces.pop() {
      return Poll::Ready(Next::Piece(piece));
    }
    match &mut state.end {
      Some(End::Whole | End::Taken) => return Poll::Ready(Next::Whole),
      Some(End::Failed(error)) => return Poll::Ready(Next::Failed(*error)),
      Some(end @ End::Replay(_)) => {
        if let End::Replay(replay) = mem::replace(end, End::Taken) {
          return Poll::Ready(Next::Replay(replay));
        }
      }
      None => {}
    }
    state.reader = Some(cx.waker().clone());
    let asks = state.credit == 0;
    if asks {
      state.credit = u64::from(self.shared.credit.get());
    }
    drop(state);
    if asks {
      self.report(Report::Demand {
        upload: self.id,
        credit: self.shared.credit,
      });
    }
    Poll::Pending
  }

  /// Changes the state, unless its reader is gone, and wakes the reader.
  fn change<T>(&self, change: impl FnOnce(&mut State) -> T) {
    let mut state = lock(&self.state);
    if state.is_closed {
      return;
    }
    let left = change(&mut state);
    let reader = state.reader.take();
    drop(state);
    // Behind the lock: this can be the last hold of a file.
    drop(left);
    if let Some(reader) = reader {
      reader.wake();
    }
  }

  /// Ends the upload, unless it has ended. A replay that its reader has not begun is given up for
  /// `end`.
  fn end(&self, end: End) {
    self.change(|state| match state.end {
      None | Some(End::Replay(_)) => state.end.replace(end),
      Some(End::Whole | End::Failed(_) | End::Taken) => None,
    });
  }

  /// Ends the upload as `error` if nothing has. A replay stands.
  fn end_open(&self, error: UploadError) {
    self.change(|state| {
      state.end.get_or_insert(End::Failed(error));
    });
  }

  /// Keeps nothing from here on.
  fn close(&self) {
    let mut state = lock(&self.state);
    state.is_closed = true;
    let pieces = mem::take(&mut state.pieces);
    let end = state.end.take();
    state.reader = None;
    drop(state);
    drop((pieces, end));
  }
}

/// Nothing under these locks can panic half-way.
fn lock<T>(mutex: &Mutex<T>) -> MutexGuard<'_, T> {
  mutex.lock().unwrap_or_else(PoisonError::into_inner)
}

/// The connection's side: every upload that the machine may still speak of, or wants to hear of.
///
/// Its drop ends them all, so that a reader that outlives its connection does not wait for ever.
pub(crate) struct Live {
  slots: BTreeMap<UploadId, Arc<Slot>>,
  reports: mpsc::UnboundedReceiver<Report>,
  reporting: mpsc::UnboundedSender<Report>,
  credit: NonZeroU32,
  blocking: Blocking,
}

impl Live {
  /// No upload yet. A reader asks for `credit` octets at once.
  pub(crate) fn new(credit: NonZeroU32, blocking: Blocking) -> Self {
    let (reporting, reports) = mpsc::unbounded();
    Self {
      slots: BTreeMap::new(),
      reports,
      reporting,
      credit,
      blocking,
    }
  }

  /// The uploads of an operation that begins with `table`.
  pub(crate) fn begin(&mut self, table: &UploadTable) -> Uploads {
    if table.is_empty() {
      return Uploads::default();
    }
    let shared = Arc::new(Shared {
      passes: Mutex::new(UploadPasses::new()),
      reports: self.reporting.clone(),
      credit: self.credit,
      blocking: self.blocking,
    });
    let slots: Arc<[Arc<Slot>]> = (0..=u32::MAX)
      .map_while(|opaque| table.get(opaque))
      .map(|id| {
        let slot = Arc::new(Slot {
          id,
          shared: Arc::clone(&shared),
          state: Mutex::default(),
        });
        self.slots.insert(id, Arc::clone(&slot));
        slot
      })
      .collect();
    Uploads { slots: Some(slots) }
  }

  /// The part of `upload` has begun.
  pub(crate) fn start(&self, upload: UploadId, head: Head) {
    self.change(upload, |state| state.head = Some(head));
  }

  /// `upload` has more octets.
  pub(crate) fn data(&self, upload: UploadId, data: Bytes) {
    self.change(upload, |state| {
      // A few more can come than were asked for: they looked like the end of the file at first.
      let octets = pieces::octets(data.len());
      state.credit = state.credit.saturating_sub(octets);
      state.pieces.push(data);
    });
  }

  fn change(&self, upload: UploadId, change: impl FnOnce(&mut State)) {
    if let Some(slot) = self.slots.get(&upload) {
      slot.change(change);
    }
  }

  /// `upload` has ended, and nothing more is said of it on either side.
  pub(crate) fn end(&mut self, upload: UploadId, result: Result<(), UploadError>) {
    if let Some(slot) = self.slots.remove(&upload) {
      slot.end(result.map_or_else(End::Failed, |()| End::Whole));
    }
  }

  /// The rest of `upload` is in `file`: `len` octets, from the part's octet `at` on. Its reader
  /// still says when it is done.
  pub(crate) fn replay(&mut self, upload: UploadId, file: Arc<SpoolFile>, at: u64, len: u64) {
    if let Some(slot) = self.slots.get(&upload) {
      slot.end(End::Replay(Replay {
        file: Some(file),
        at,
        left: len,
        read: None,
      }));
    }
  }

  /// The spool of `part` is given up. A reader that was promised it keeps the file until it is
  /// done, and nobody else does: an application may keep the handle of a file that it never reads.
  pub(crate) fn discard(&mut self, part: PartId) {
    self.slots.retain(|upload, slot| {
      if upload.part() != part {
        return true;
      }
      if lock(&slot.shared.passes).holds(*upload) {
        slot.end_open(UploadError::Truncated);
      } else {
        slot.end(End::Failed(UploadError::Truncated));
      }
      false
    });
  }

  /// The next report that the machine wants to hear.
  pub(crate) fn poll_report(&mut self, cx: &mut Context<'_>) -> Poll<Report> {
    // This end keeps a sender, so the channel does not close.
    while let Poll::Ready(Some(report)) = self.reports.poll_next_unpin(cx) {
      let is_wanted = match &report {
        Report::Demand { upload, .. } => self.slots.contains_key(upload),
        Report::Released { upload } => self.slots.remove(upload).is_some(),
      };
      if is_wanted {
        return Poll::Ready(report);
      }
    }
    Poll::Pending
  }
}

impl Drop for Live {
  fn drop(&mut self) {
    for slot in self.slots.values() {
      slot.end(End::Failed(UploadError::Truncated));
    }
  }
}

#[cfg(all(test, feature = "tokio"))]
mod tests;
