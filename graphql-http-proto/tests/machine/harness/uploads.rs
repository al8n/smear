//! A driver's half for uploads: the readers that resolvers attach, by script.

use core::num::NonZeroU32;
use std::collections::BTreeMap;

use bytes_1::Bytes;
use graphql_http_proto::{Action, UploadError, UploadId, UploadPasses};
use graphql_proto::session::{FieldError, OpId};

use super::{Harness, Seen};
use crate::app::{Attached, TestApp, TestValue};

/// The default of `upload_credit_max`.
const CREDIT: u32 = 262_144;

/// How a resolver reads one upload.
#[derive(Clone, Copy, Debug)]
pub enum Reader {
  /// All of it, as fast as it may.
  All,
  /// All of it, this many octets at a time.
  Each { octets: u32 },
  /// All of it, once the upload with this number has started.
  AfterStart { number: u32 },
  /// All of it, once it has waited for this long.
  After { ms: u64 },
  /// Up to this octet, and then it lets go.
  StopsAt { octets: u64 },
  /// It asks for nothing by itself. Its field is answered by the row.
  Never,
}

/// What the driver knows of one upload.
#[derive(Default)]
pub(super) struct Upload {
  filename: Option<Bytes>,
  pub(super) started: bool,
  content: Vec<u8>,
  pub(super) end: Option<Result<(), UploadError>>,
  pub(super) released: bool,
  /// What was offered from its spool: the first octet, and how many.
  pub(super) replay: Option<(u64, u64)>,
  /// What its reader asked for and did not get yet.
  out: u64,
}

impl Upload {
  /// Nothing more may be said of it.
  fn is_over(&self) -> bool {
    self.is_done() || self.replay.is_some()
  }

  /// Its reader has nothing more to do.
  fn is_done(&self) -> bool {
    self.end.is_some() || self.released
  }
}

/// A field that reads uploads and was not answered.
struct Field {
  attached: Attached,
  /// When it attached.
  at: u64,
}

#[derive(Default)]
pub struct Uploads {
  /// How the upload with a number is read, where a row says so.
  readers: BTreeMap<u32, Reader>,
  passes: Vec<(OpId, UploadPasses)>,
  fields: Vec<Field>,
  pub(super) known: BTreeMap<UploadId, Upload>,
}

impl Uploads {
  /// Takes what the connection says of an upload, and checks that it may say it now.
  pub fn take(&mut self, action: &Action<TestApp>) {
    match action {
      Action::UploadStart {
        upload, filename, ..
      } => {
        let known = self.known.entry(*upload).or_default();
        assert!(!known.started, "{upload:?} starts twice");
        assert!(!known.is_over(), "{upload:?} starts behind its end");
        known.started = true;
        known.filename.clone_from(filename);
      }
      Action::UploadData { upload, data } => {
        let known = self.known.entry(*upload).or_default();
        assert!(known.started, "{upload:?} has octets before its start");
        assert!(!known.is_over(), "{upload:?} has octets behind its end");
        assert!(!data.is_empty(), "{upload:?} has a piece without octets");
        known.content.extend_from_slice(data);
        known.out = known.out.saturating_sub(u64::try_from(data.len()).unwrap());
      }
      Action::UploadEnd { upload, result } => {
        let known = self.known.entry(*upload).or_default();
        assert!(!known.is_over(), "{upload:?} ends twice");
        known.end = Some(*result);
      }
      Action::UploadReplay {
        upload,
        offset,
        len,
      } => {
        let known = self.known.entry(*upload).or_default();
        assert!(known.started, "{upload:?} is replayed before its start");
        assert!(!known.is_over(), "{upload:?} is replayed behind its end");
        let had = u64::try_from(known.content.len()).unwrap();
        assert_eq!(*offset, had, "the replay of {upload:?} leaves a gap");
        known.replay = Some((*offset, *len));
      }
      _ => {}
    }
  }

  fn reader(&self, number: u32) -> Reader {
    self.readers.get(&number).copied().unwrap_or(Reader::All)
  }

  /// The pass of each upload of `attached` is taken, which nothing else may have done.
  fn attach(&mut self, attached: Attached, at: u64) {
    let index = self.passes.iter().position(|(op, _)| *op == attached.op);
    let index = index.unwrap_or_else(|| {
      self.passes.push((attached.op, UploadPasses::new()));
      self.passes.len() - 1
    });
    let mut attached = attached;
    // A document can name one variable twice. The second reader of its file is refused, as an
    // application's is, and reads nothing.
    attached
      .uploads
      .retain(|(_, upload)| self.passes[index].1.attach(*upload).is_ok());
    for (_, upload) in &attached.uploads {
      self.known.entry(*upload).or_default();
    }
    self.fields.push(Field { attached, at });
  }

  /// The next thing a reader does at `now`, if one has something to do.
  fn next(&self, now: u64) -> Option<Deed> {
    for field in &self.fields {
      for &(number, upload) in &field.attached.uploads {
        let known = &self.known[&upload];
        if known.is_done() {
          continue;
        }
        let asks = |credit| match known.replay {
          Some(_) => Some(Deed::Replay { upload }),
          None => (known.out == 0).then_some(Deed::Ask { upload, credit }),
        };
        let deed = match self.reader(number) {
          Reader::All => asks(CREDIT),
          Reader::Each { octets } => asks(octets),
          Reader::AfterStart { number } => {
            let mut uploads = field.attached.uploads.iter();
            let (_, awaited) = uploads.find(|(other, _)| *other == number).unwrap();
            if self.known[awaited].started {
              asks(CREDIT)
            } else {
              None
            }
          }
          Reader::After { ms } if now < field.at + ms => None,
          Reader::After { .. } => asks(CREDIT),
          Reader::StopsAt { octets } => {
            if u64::try_from(known.content.len()).unwrap() >= octets {
              Some(Deed::LetGo { upload })
            } else {
              asks(CREDIT)
            }
          }
          Reader::Never => None,
        };
        if deed.is_some() {
          return deed;
        }
      }
    }
    None
  }

  /// Takes a field whose readers are all done, and what it says.
  fn answered(&mut self) -> Option<(String, Result<TestValue, UploadError>)> {
    let index = self.fields.iter().position(|field| {
      let mut uploads = field.attached.uploads.iter();
      uploads.all(|(number, upload)| {
        !matches!(self.reader(*number), Reader::Never) && self.known[upload].is_done()
      })
    })?;
    let attached = self.fields.remove(index).attached;
    let mut texts = Vec::new();
    for (number, upload) in &attached.uploads {
      let known = &self.known[upload];
      if let Some(Err(error)) = known.end {
        return Some((attached.key, Err(error)));
      }
      let got = u64::try_from(known.content.len()).unwrap();
      let octets = match self.reader(*number) {
        Reader::StopsAt { octets } => octets.min(got),
        _ => got,
      };
      let name = known.filename.as_deref().unwrap_or_default();
      let name = String::from_utf8_lossy(name);
      texts.push(TestValue::Text(format!("{name}:{octets}")));
    }
    let value = if attached.is_list {
      TestValue::List(texts)
    } else {
      texts.into_iter().next().unwrap_or(TestValue::Null)
    };
    Some((attached.key, Ok(value)))
  }
}

/// One thing a reader does.
enum Deed {
  Ask {
    upload: UploadId,
    credit: u32,
  },
  LetGo {
    upload: UploadId,
  },
  /// Reads what its spool has for it, and lets go.
  Replay {
    upload: UploadId,
  },
}

impl Harness {
  /// The upload with the number `opaque` in the variables is read by `reader`, and all of it at
  /// once unless a row says so.
  pub fn reader(&mut self, opaque: u32, reader: Reader) {
    self.uploads.readers.insert(opaque, reader);
  }

  /// A reader asks for `credit` more octets of `upload`.
  pub fn demand(&mut self, upload: UploadId, credit: u32) {
    self.ask(upload, credit);
    self.run();
  }

  fn ask(&mut self, upload: UploadId, credit: u32) {
    self.uploads.known.entry(upload).or_default().out += u64::from(credit);
    let credit = NonZeroU32::new(credit).unwrap();
    self.call(|connection, now| connection.handle_upload_demand(now, upload, credit));
  }

  /// A reader lets go of `upload`.
  pub fn release(&mut self, upload: UploadId) {
    self.let_go(upload);
    self.run();
  }

  fn let_go(&mut self, upload: UploadId) {
    self.uploads.known.entry(upload).or_default().released = true;
    self.call(|connection, now| connection.handle_upload_released(now, upload));
  }

  /// The reader of `upload` reads what was offered from its spool.
  fn read_replay(&mut self, upload: UploadId) {
    let known = self.uploads.known.get_mut(&upload).unwrap();
    let (offset, len) = known.replay.expect("it was offered");
    let octets = self.spools.replayed(upload.part(), offset, len);
    known.content.extend_from_slice(octets);
  }

  /// Every upload that a field took which was not answered yet, by the order of the fields.
  pub fn attached(&self) -> Vec<UploadId> {
    let fields = self.uploads.fields.iter();
    fields
      .flat_map(|field| field.attached.uploads.iter().map(|(_, upload)| *upload))
      .collect()
  }

  /// The octets that the reader of `upload` got.
  pub fn content(&self, upload: UploadId) -> &[u8] {
    self
      .uploads
      .known
      .get(&upload)
      .map_or(&[], |known| &known.content)
  }

  /// Everything the driver was asked to do, with the pieces of an upload or of a spool that
  /// follow each other joined. How the client's octets arrived does not show in it.
  pub fn folded(&self) -> Vec<Seen> {
    let mut folded: Vec<Seen> = Vec::new();
    for seen in self.actions() {
      if let (
        Some(Seen::UploadData { upload, data }),
        Seen::UploadData {
          upload: next,
          data: more,
        },
      ) = (folded.last_mut(), seen)
        && upload == next
      {
        *data = Bytes::from([&data[..], &more[..]].concat());
      } else if let (
        Some(Seen::SpoolWrite { part, data, .. }),
        Seen::SpoolWrite {
          part: next,
          data: more,
          ..
        },
      ) = (folded.last_mut(), seen)
        && part == next
      {
        *data = Bytes::from([&data[..], &more[..]].concat());
      } else {
        folded.push(seen.clone());
      }
    }
    folded
  }

  /// Does one thing that a reader or its field has to do. Answers whether there was any.
  pub(super) fn serve_upload(&mut self) -> bool {
    let now = self.clock.mono();
    for attached in core::mem::take(&mut self.handler.attached) {
      self.uploads.attach(attached, now);
    }
    if let Some(deed) = self.uploads.next(now) {
      match deed {
        Deed::Ask { upload, credit } => self.ask(upload, credit),
        Deed::LetGo { upload } => self.let_go(upload),
        Deed::Replay { upload } => {
          self.read_replay(upload);
          self.let_go(upload);
        }
      }
      return true;
    }
    let Some((key, result)) = self.uploads.answered() else {
      return false;
    };
    // The operation can have ended without its field.
    let Some(index) = self
      .handler
      .waiting
      .iter()
      .position(|waiting| waiting.key == key)
    else {
      return true;
    };
    let token = self.handler.waiting.remove(index).token;
    self.call(|connection, now| match result {
      Ok(value) => connection.handle_resolved(now, token, value),
      Err(error) => {
        connection.handle_field_error(now, token, FieldError::new(error.to_string()));
      }
    });
    true
  }
}
