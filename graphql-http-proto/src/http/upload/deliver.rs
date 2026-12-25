//! Where the octets of a form's files go: to the readers that ask for them, or to a spool of the
//! driver's until somebody does.
//!
//! The files come one after another on one stream, and a resolver may read them in another order,
//! late, or not at all. If the octets were held back for it, a resolver that waits for a later file
//! would wait for ever. So what nobody asks for is spooled, and replayed to each reader once all of
//! the file is on disk.

#[cfg(all(test, feature = "std"))]
use core::cell::Cell;
use core::num::{NonZeroU32, NonZeroU64};
use std::{boxed::Box, vec::Vec};

use ::fulmar::proto::formdata::Part;
use bytes_1::Bytes;

use super::{
  Out,
  part::{content_type, filename, is_encoded, is_named, is_nested},
};
use crate::{
  Action, App, Event, ExchangeId, LimitKind, Options, PartId, SpoolError, UploadError, UploadId,
};

/// The most octets that the parser holds back, since they may begin a delimiter. They are handed
/// out in front of the next input, whatever was asked for.
#[cfg(feature = "assert-contracts")]
const HELD_BACK: u64 = 73;

/// The files that a form's `map` names, by part and by path: what became of each upload, what its
/// reader asked for, and what is spooled. Whoever holds this can take a report about any of them.
pub(crate) struct Files {
  /// The exchange that the form came in. A report of an earlier form can still be on its way.
  exchange: ExchangeId,
  files: Vec<File>,
  /// The application was given the ids of the uploads. Until then nobody waits for one.
  given: bool,
  /// How many readers ask for octets of a file that has not come. A file that waits needs this in
  /// every call into the connection, and to count it there would walk every upload of the form.
  asked_ahead: usize,
  /// Octets that the driver was given to spool and has not reported written, of every file.
  unwritten: u64,
  /// The most of those.
  unwritten_max: u64,
  /// The most octets of one file.
  octets_max: u64,
}

/// One file: a key of `map`.
pub(crate) struct File {
  /// What its part is named.
  key: Box<str>,
  part: PartId,
  /// A part of that name was read.
  came: bool,
  /// That part was read to its end.
  whole: bool,
  /// How many of its octets were read.
  octets: u64,
  spool: Spool,
  /// One for each of its paths, in order.
  uploads: Vec<Upload>,
  /// How many of those a reader still holds.
  held: usize,
  /// How many uploads were looked at to count what is asked for.
  #[cfg(all(test, feature = "std"))]
  looked_at: Cell<usize>,
}

struct Upload {
  id: UploadId,
  reading: Reading,
  /// The most octets that were ever handed out in one piece beyond what was asked for.
  #[cfg(feature = "assert-contracts")]
  beyond: u64,
}

#[derive(Clone, Copy, PartialEq, Eq, Debug)]
enum Reading {
  /// Its reader may still get octets, this many more for now.
  Open { credit: u32 },
  /// Its reader was promised the rest out of the spool, and still holds that.
  Replaying,
  /// Its reader let go of it.
  Released,
  /// Its reader was told that nothing more comes.
  Ended,
}

impl Reading {
  /// Whether its reader has asked for octets and did not get them yet.
  const fn is_asked_for(self) -> bool {
    matches!(self, Self::Open { credit } if credit > 0)
  }

  /// Whether its reader still holds it, and was not told that nothing more comes.
  const fn is_held(self) -> bool {
    matches!(self, Self::Open { .. } | Self::Replaying)
  }
}

/// The spool of one file.
#[derive(Clone, Copy, PartialEq, Eq, Debug)]
enum Spool {
  /// It has none, and may still get one.
  None,
  Kept {
    /// The first octet of the file that is in it. Those before went to a reader.
    from: u64,
    /// How many octets the driver was given for it, and how many of them it reported written.
    given: u64,
    written: u64,
  },
  /// It is gone for good.
  Discarded,
}

/// What becomes of a file's next octets.
#[derive(Clone, Copy, PartialEq, Eq, Debug)]
pub(super) enum Next {
  /// Nobody reads them.
  Discard,
  /// To the spool, at most this many octets.
  Spool(NonZeroU64),
  /// To the reader, at most this many octets.
  Live(NonZeroU64),
  /// The driver has as much as it may hold unwritten. Its next report resumes.
  Full,
  /// Nobody wants these octets yet.
  Wait,
}

/// What a report about an upload or a spool finds.
#[derive(Clone, Copy, PartialEq, Eq, Debug)]
pub(super) enum Found {
  /// What it is about.
  It,
  /// What it was about, which is over.
  Gone,
  /// Nothing that ever was.
  Nothing,
}

impl File {
  /// The file `key`, whose part is `part`, and which stands for each of `uploads`.
  pub(crate) fn new(key: &str, part: PartId, uploads: Vec<UploadId>) -> Self {
    let open = |id| Upload {
      id,
      reading: Reading::Open { credit: 0 },
      #[cfg(feature = "assert-contracts")]
      beyond: 0,
    };
    Self {
      key: Box::from(key),
      part,
      came: false,
      whole: false,
      octets: 0,
      spool: Spool::None,
      held: uploads.len(),
      uploads: uploads.into_iter().map(open).collect(),
      #[cfg(all(test, feature = "std"))]
      looked_at: Cell::new(0),
    }
  }

  /// Whether a reader still holds an upload of it. While its part comes, such a reader may get
  /// octets of it.
  const fn is_held(&self) -> bool {
    self.held > 0
  }

  /// How many of its readers ask for octets and did not get them yet.
  fn asked_for(&self) -> usize {
    #[cfg(all(test, feature = "std"))]
    self
      .looked_at
      .set(self.looked_at.get() + self.uploads.len());
    let uploads = self.uploads.iter();
    uploads
      .filter(|upload| upload.reading.is_asked_for())
      .count()
  }

  /// Ends each upload whose reader may still get octets.
  fn end<A: App>(&mut self, result: Result<(), UploadError>, out: &mut Out<'_, A>) {
    for upload in &mut self.uploads {
      if matches!(upload.reading, Reading::Open { .. }) {
        upload.reading = Reading::Ended;
        self.held = self.held.saturating_sub(1);
        out.actions.push_back(Action::UploadEnd {
          upload: upload.id,
          result,
        });
      }
    }
  }
}

impl Files {
  pub(super) fn new(exchange: ExchangeId, files: Vec<File>, options: &Options) -> Self {
    Self {
      exchange,
      files,
      given: false,
      asked_ahead: 0,
      unwritten: 0,
      unwritten_max: u64::from(options.spool_inflight_max().get()),
      octets_max: options.bytes_per_upload(),
    }
  }

  pub(crate) const fn exchange(&self) -> ExchangeId {
    self.exchange
  }

  pub(super) const fn give_ids(&mut self) {
    self.given = true;
  }

  /// What becomes of the next octets of the file at `index`, by the first row that holds. `waited`
  /// is whether its readers had their time to ask for them.
  ///
  /// | when | then |
  /// |---|---|
  /// | no reader may get any more of it | they are dropped |
  /// | it is spooled already, or has more than one path | they are spooled |
  /// | its reader has asked for some | they go there |
  /// | a file that has not come yet is asked for | they are spooled |
  /// | its readers had their time | they are spooled |
  /// | otherwise | they wait |
  ///
  /// The driver may have only so many octets to spool that it has not written, so what is to be
  /// spooled can have to wait for its report.
  pub(super) fn next(&self, index: usize, waited: bool) -> Next {
    let Some(file) = self.files.get(index).filter(|file| file.is_held()) else {
      return Next::Discard;
    };
    let is_spooled = matches!(file.spool, Spool::Kept { .. });
    if is_spooled || file.uploads.len() > 1 {
      return self.spooled();
    }
    let credit = file
      .uploads
      .first()
      .and_then(|upload| match upload.reading {
        Reading::Open { credit } => NonZeroU64::new(u64::from(credit)),
        Reading::Replaying | Reading::Released | Reading::Ended => None,
      });
    if let Some(credit) = credit {
      return Next::Live(credit);
    }
    if waited || self.asked_ahead > 0 {
      return self.spooled();
    }
    Next::Wait
  }

  fn spooled(&self) -> Next {
    let room = self.unwritten_max.saturating_sub(self.unwritten);
    NonZeroU64::new(room).map_or(Next::Full, Next::Spool)
  }

  /// Takes the head of a part. Hands out the place of its file, unless the part is to be dropped.
  pub(super) fn begin<A: App>(&mut self, part: &Part<'_>, out: &mut Out<'_, A>) -> Option<usize> {
    let mut files = self.files.iter_mut().enumerate();
    let (index, file) = files.find(|(_, file)| is_named(part, &file.key))?;
    if file.uploads.is_empty() {
      return None;
    }
    if file.came {
      out.events.push_back(Event::LimitHit {
        limit: LimitKind::DuplicatePart,
      });
      return None;
    }
    file.came = true;
    self.asked_ahead = self.asked_ahead.saturating_sub(file.asked_for());
    // Made once for the part, however many uploads it is.
    let filename = filename(part);
    let content_type = content_type(part);
    for upload in &file.uploads {
      if matches!(upload.reading, Reading::Open { .. }) {
        out.actions.push_back(Action::UploadStart {
          upload: upload.id,
          filename: filename.clone(),
          content_type: content_type.clone(),
        });
      }
    }
    if is_encoded(part) {
      file.end(Err(UploadError::Encoded), out);
    } else if is_nested(part) {
      file.end(Err(UploadError::Nested), out);
    }
    Some(index)
  }

  /// Hands `data`, the next octets of the file at `index`, to where they go.
  pub(super) fn deliver<A: App>(
    &mut self,
    index: usize,
    data: &[u8],
    waited: bool,
    out: &mut Out<'_, A>,
  ) {
    let next = self.next(index, waited);
    let Some(file) = self.files.get_mut(index) else {
      return;
    };
    if next == Next::Discard {
      return;
    }
    let begins = file.octets;
    let octets = u64::try_from(data.len()).unwrap_or(u64::MAX);
    file.octets = begins.saturating_add(octets);
    if file.octets > self.octets_max {
      out.events.push_back(Event::LimitHit {
        limit: LimitKind::UploadBytes,
      });
      self.fail(index, UploadError::TooLarge, out);
      return;
    }
    let data = Bytes::copy_from_slice(data);
    if let (Next::Live(_), Some(upload)) = (next, file.uploads.first_mut()) {
      if let Reading::Open { credit } = &mut upload.reading {
        #[cfg(feature = "assert-contracts")]
        {
          let beyond = octets.saturating_sub(u64::from(*credit));
          upload.beyond = upload.beyond.max(beyond);
        }
        *credit = credit.saturating_sub(u32::try_from(octets).unwrap_or(u32::MAX));
      }
      out.actions.push_back(Action::UploadData {
        upload: upload.id,
        data,
      });
      return;
    }
    let part = file.part;
    if matches!(file.spool, Spool::None) {
      // Its operation runs, so it has a principal.
      let Some(principal) = out.principal else {
        self.fail(index, UploadError::Spool, out);
        return;
      };
      out.actions.push_back(Action::SpoolOpen {
        part,
        principal: principal.clone(),
      });
      file.spool = Spool::Kept {
        from: begins,
        given: 0,
        written: 0,
      };
    }
    if let Spool::Kept { given, .. } = &mut file.spool {
      *given = given.saturating_add(octets);
    }
    self.unwritten = self.unwritten.saturating_add(octets);
    out.actions.push_back(Action::SpoolWrite {
      part,
      offset: begins,
      data,
    });
  }

  /// The part of the file at `index` was read to its end.
  pub(super) fn finish<A: App>(&mut self, index: usize, out: &mut Out<'_, A>) {
    let Some(file) = self.files.get_mut(index) else {
      return;
    };
    file.whole = true;
    match file.spool {
      Spool::None => file.end(Ok(()), out),
      Spool::Kept { given, .. } => {
        out.actions.push_back(Action::SpoolFinish {
          part: file.part,
          len: given,
        });
        self.replay(index, out);
      }
      Spool::Discarded => {}
    }
  }

  /// Offers the file at `index` to its readers, once all of it is on disk: a driver may not replay
  /// what it has not written.
  fn replay<A: App>(&mut self, index: usize, out: &mut Out<'_, A>) {
    let Some(file) = self.files.get_mut(index) else {
      return;
    };
    let Spool::Kept {
      from,
      given,
      written,
    } = file.spool
    else {
      return;
    };
    if !file.whole || written < given {
      return;
    }
    for upload in &mut file.uploads {
      if matches!(upload.reading, Reading::Open { .. }) {
        upload.reading = Reading::Replaying;
        out.actions.push_back(Action::UploadReplay {
          upload: upload.id,
          offset: from,
          len: given,
        });
      }
    }
  }

  /// Ends the uploads of the file at `index` as `why`, and lets it go.
  fn fail<A: App>(&mut self, index: usize, why: UploadError, out: &mut Out<'_, A>) {
    if let Some(file) = self.files.get_mut(index) {
      if !file.came {
        self.asked_ahead = self.asked_ahead.saturating_sub(file.asked_for());
      }
      file.end(Err(why), out);
    }
    self.let_go(index, out);
  }

  /// Gives up the spool of the file at `index`, if it has one. No other place does.
  fn let_go<A: App>(&mut self, index: usize, out: &mut Out<'_, A>) {
    let Some(file) = self.files.get_mut(index) else {
      return;
    };
    if let Spool::Kept { given, written, .. } = file.spool {
      file.spool = Spool::Discarded;
      // What a job of the driver still holds of it is the driver's to bound.
      let unwritten = given.saturating_sub(written);
      self.unwritten = self.unwritten.saturating_sub(unwritten);
      out
        .actions
        .push_back(Action::SpoolDiscard { part: file.part });
    }
  }

  /// Ends each upload of a file that was not read to its end, as `why`. A file that was goes on: it
  /// is replayed once its last octet is written.
  pub(crate) fn cut<A: App>(&mut self, why: UploadError, out: &mut Out<'_, A>) {
    if !self.given {
      return;
    }
    for index in 0..self.files.len() {
      if self.files.get(index).is_some_and(|file| !file.whole) {
        self.fail(index, why, out);
      }
    }
  }

  /// Ends every upload that has not ended, since its operation has, and gives up every spool.
  pub(crate) fn end<A: App>(&mut self, out: &mut Out<'_, A>) {
    if !self.given {
      return;
    }
    for index in 0..self.files.len() {
      self.fail(index, UploadError::Truncated, out);
    }
  }

  /// Takes the demand of a reader for `credit` more octets, of which it may have `most` out.
  pub(super) fn demand(&mut self, upload: UploadId, credit: NonZeroU32, most: NonZeroU32) -> Found {
    let Some((index, upload)) = self.find(upload) else {
      return Found::Nothing;
    };
    if let Reading::Open { credit: has } = &mut upload.reading {
      let asks_anew = *has == 0;
      *has = has.saturating_add(credit.get()).min(most.get());
      if asks_anew && self.is_ahead(index) {
        self.asked_ahead = self.asked_ahead.saturating_add(1);
      }
    }
    Found::It
  }

  /// The reader of `upload` lets go of it. The last one of a file lets the file go.
  pub(super) fn release<A: App>(&mut self, upload: UploadId, out: &mut Out<'_, A>) -> Found {
    let Some((index, upload)) = self.find(upload) else {
      return Found::Nothing;
    };
    let reading = upload.reading;
    if !reading.is_held() {
      return Found::It;
    }
    upload.reading = Reading::Released;
    if reading.is_asked_for() && self.is_ahead(index) {
      self.asked_ahead = self.asked_ahead.saturating_sub(1);
    }
    let is_held = self.files.get_mut(index).is_some_and(|file| {
      file.held = file.held.saturating_sub(1);
      file.is_held()
    });
    if !is_held {
      self.let_go(index, out);
    }
    Found::It
  }

  /// Whether the part of the file at `index` has not come.
  fn is_ahead(&self, index: usize) -> bool {
    self.files.get(index).is_some_and(|file| !file.came)
  }

  fn find(&mut self, upload: UploadId) -> Option<(usize, &mut Upload)> {
    let index = usize::from(upload.part().file());
    let file = self.files.get_mut(index)?;
    Some((index, file.uploads.get_mut(usize::from(upload.path()))?))
  }

  /// The driver has written `octets` more of what it was given for `part`.
  pub(super) fn written<A: App>(
    &mut self,
    part: PartId,
    octets: u64,
    out: &mut Out<'_, A>,
  ) -> Found {
    let index = usize::from(part.file());
    match self.files.get_mut(index).map(|file| &mut file.spool) {
      None | Some(Spool::None) => return Found::Nothing,
      Some(Spool::Discarded) => return Found::Gone,
      Some(Spool::Kept { given, written, .. }) => {
        if octets > given.saturating_sub(*written) {
          return Found::Nothing;
        }
        *written = written.saturating_add(octets);
      }
    }
    self.unwritten = self.unwritten.saturating_sub(octets);
    self.replay(index, out);
    Found::It
  }

  /// The driver could not spool `part`. That is told to its readers, and to nobody else.
  pub(super) fn spool_failed<A: App>(
    &mut self,
    part: PartId,
    error: SpoolError,
    out: &mut Out<'_, A>,
  ) -> Found {
    let index = usize::from(part.file());
    match self.files.get(index).map(|file| file.spool) {
      None | Some(Spool::None) => return Found::Nothing,
      Some(Spool::Discarded) => return Found::Gone,
      Some(Spool::Kept { .. }) => {}
    }
    let why = match error {
      SpoolError::Full => UploadError::SpoolFull,
      SpoolError::Failed => UploadError::Spool,
    };
    self.fail(index, why, out);
    Found::It
  }
}

#[cfg(feature = "assert-contracts")]
impl Files {
  /// Whether a report of the driver's is still to come.
  pub(super) const fn is_owed(&self) -> bool {
    self.unwritten > 0
  }

  /// Whether every file that is still kept was read to its end.
  pub(crate) fn are_whole(&self) -> bool {
    self
      .files
      .iter()
      .all(|file| file.whole || (!file.is_held() && !matches!(file.spool, Spool::Kept { .. })))
  }

  /// Checks what bounds the memory that a form can ask for.
  pub(crate) fn assert_bounds(&self) {
    let uploads = self.files.iter().flat_map(|file| file.uploads.iter());
    for upload in uploads {
      assert!(
        upload.beyond <= HELD_BACK,
        "a reader got {} octets more than it asked for",
        upload.beyond
      );
    }
    let most = self.unwritten_max.saturating_add(HELD_BACK);
    assert!(
      self.unwritten <= most,
      "the driver holds {} octets to spool, more than it may",
      self.unwritten
    );
    let kept = self
      .files
      .iter()
      .map(|file| match file.spool {
        Spool::Kept { given, written, .. } => given.saturating_sub(written),
        Spool::None | Spool::Discarded => 0,
      })
      .fold(0, u64::saturating_add);
    assert!(
      kept == self.unwritten,
      "the octets that are not written are {kept}, and were counted as {}",
      self.unwritten
    );
    let ahead = self.files.iter().filter(|file| !file.came);
    let ahead = ahead.map(File::asked_for).fold(0, usize::saturating_add);
    assert!(
      ahead == self.asked_ahead,
      "{ahead} readers ask for a file that has not come, and were counted as {}",
      self.asked_ahead
    );
    for file in &self.files {
      let uploads = file.uploads.iter();
      let held = uploads.filter(|upload| upload.reading.is_held()).count();
      assert!(
        held == file.held,
        "{held} readers hold a file, and were counted as {}",
        file.held
      );
    }
  }
}

#[cfg(all(test, feature = "std"))]
mod tests;
