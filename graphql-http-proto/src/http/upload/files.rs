//! The files that a form's `map` names, and what their readers get of them.

use core::num::NonZeroU32;
use std::{boxed::Box, vec::Vec};

use ::fulmar::proto::{
  formdata::{FormDataError, Part, PartContentType},
  http_semantics::{grammar::ParamValue, multipart::MultipartError},
};
use bytes_1::Bytes;

use super::Out;
use crate::{Action, App, Event, LimitKind, UploadContentType, UploadError, UploadId};

/// The files that a form's `map` names, by part and by path: what became of each upload, and what
/// its reader asked for. Whoever holds this can take a report about any of them.
#[derive(Default)]
pub(crate) struct Files {
  files: Vec<File>,
  /// The application was given the ids of the uploads. Until then nobody waits for one.
  given: bool,
}

/// One file: a key of `map`.
pub(crate) struct File {
  /// What its part is named.
  key: Box<str>,
  /// A part of that name was read.
  came: bool,
  /// One for each of its paths, in order.
  uploads: Vec<Upload>,
}

impl File {
  /// The file `key`, which stands for each of `uploads`.
  pub(crate) fn new(key: &str, uploads: Vec<UploadId>) -> Self {
    let open = |id| Upload {
      id,
      reading: Reading::Open { credit: 0 },
    };
    Self {
      key: Box::from(key),
      came: false,
      uploads: uploads.into_iter().map(open).collect(),
    }
  }

  /// Ends each upload that has not ended.
  fn end<A: App>(&mut self, result: Result<(), UploadError>, out: &mut Out<'_, A>) {
    for upload in &mut self.uploads {
      if matches!(upload.reading, Reading::Open { .. }) {
        upload.reading = Reading::Ended;
        out.actions.push_back(Action::UploadEnd {
          upload: upload.id,
          result,
        });
      }
    }
  }
}

struct Upload {
  id: UploadId,
  reading: Reading,
}

#[derive(Clone, Copy, PartialEq, Eq, Debug)]
enum Reading {
  /// Its reader may still get octets, this many more for now.
  Open { credit: u32 },
  /// Its reader let go of it.
  Released,
  /// Its reader was told that nothing more comes.
  Ended,
}

/// What becomes of a file's next octets.
#[derive(Clone, Copy, PartialEq, Eq, Debug)]
pub(super) enum Next {
  /// Nobody reads them.
  Discard,
  /// They go to the readers of the file, at most this many.
  Live(NonZeroU32),
  /// A reader has not asked for them yet.
  Wait,
}

impl Files {
  pub(super) const fn new(files: Vec<File>) -> Self {
    Self {
      files,
      given: false,
    }
  }

  pub(super) const fn give_ids(&mut self) {
    self.given = true;
  }

  /// What becomes of the next octets of the file at `index`.
  ///
  /// Every upload of a file gets all of it, so the reader that has asked for least decides.
  pub(super) fn next(&self, index: usize) -> Next {
    let uploads = self.files.get(index).map(|file| file.uploads.iter());
    let credits = uploads
      .into_iter()
      .flatten()
      .filter_map(|upload| match upload.reading {
        Reading::Open { credit } => Some(credit),
        Reading::Released | Reading::Ended => None,
      });
    match credits.min().map(NonZeroU32::new) {
      None => Next::Discard,
      Some(None) => Next::Wait,
      Some(Some(credit)) => Next::Live(credit),
    }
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
    // Made once for the part, however many uploads it is.
    let filename = part
      .filename()
      .map(|name| Bytes::from(name.to_decoded().into_owned()));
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

  /// Hands `data`, the next octets of the file at `index`, to its readers.
  pub(super) fn deliver<A: App>(&mut self, index: usize, data: &[u8], out: &mut Out<'_, A>) {
    let Some(file) = self.files.get_mut(index) else {
      return;
    };
    // What nobody reads is not copied.
    let mut copy = None;
    for upload in &mut file.uploads {
      if let Reading::Open { credit } = &mut upload.reading {
        // The parser can hold back what may be a delimiter, so this can be more than was asked for.
        let octets = u32::try_from(data.len()).unwrap_or(u32::MAX);
        *credit = credit.saturating_sub(octets);
        let data = copy.get_or_insert_with(|| Bytes::copy_from_slice(data));
        out.actions.push_back(Action::UploadData {
          upload: upload.id,
          data: data.clone(),
        });
      }
    }
  }

  /// The part of the file at `index` has ended.
  pub(super) fn finish<A: App>(&mut self, index: usize, out: &mut Out<'_, A>) {
    if let Some(file) = self.files.get_mut(index) {
      file.end(Ok(()), out);
    }
  }

  /// Ends each upload that has not ended, as `why`. No other place ends them all.
  pub(super) fn end<A: App>(&mut self, why: UploadError, out: &mut Out<'_, A>) {
    if !self.given {
      return;
    }
    for file in &mut self.files {
      file.end(Err(why), out);
    }
  }

  /// Takes the demand of a reader for `credit` more octets, of which it may have `most` out.
  /// Answers whether there is such an upload.
  pub(super) fn demand(&mut self, upload: UploadId, credit: NonZeroU32, most: NonZeroU32) -> bool {
    let Some(upload) = self.find(upload) else {
      return false;
    };
    if let Reading::Open { credit: has } = &mut upload.reading {
      *has = has.saturating_add(credit.get()).min(most.get());
    }
    true
  }

  /// The reader of `upload` lets go of it. Answers whether there is such an upload.
  pub(super) fn release(&mut self, upload: UploadId) -> bool {
    let Some(upload) = self.find(upload) else {
      return false;
    };
    if matches!(upload.reading, Reading::Open { .. }) {
      upload.reading = Reading::Released;
    }
    true
  }

  fn find(&mut self, upload: UploadId) -> Option<&mut Upload> {
    let file = self.files.get_mut(usize::from(upload.part().file()))?;
    file.uploads.get_mut(usize::from(upload.path()))
  }
}

/// Whether `part` is named `name`, however it spells that.
pub(super) fn is_named(part: &Part<'_>, name: &str) -> bool {
  let Some(spelled) = part.name() else {
    return false;
  };
  let mut rest = name.as_bytes();
  for chunk in spelled.decoded() {
    match rest.strip_prefix(chunk) {
      Some(behind) => rest = behind,
      None => return false,
    }
  }
  rest.is_empty()
}

/// Whether the content of `part` is not the octets it stands for.
pub(super) fn is_encoded(part: &Part<'_>) -> bool {
  part.transfer_encoding().is_some_and(|encoding| {
    let plain: [&[u8]; 3] = [b"7bit", b"8bit", b"binary"];
    !plain.iter().any(|name| encoding.eq_ignore_ascii_case(name))
  })
}

/// Whether `part` holds a form of its own.
fn is_nested(part: &Part<'_>) -> bool {
  matches!(
    part.content_type(),
    PartContentType::Parsed(media)
      if media.ty().eq_ignore_ascii_case("multipart")
        && media.subtype().eq_ignore_ascii_case("mixed")
  )
}

/// The type `part` states. One that the parser could read is spelled again, since the parser keeps
/// no other view of it.
fn content_type(part: &Part<'_>) -> UploadContentType {
  let media = match part.content_type() {
    PartContentType::Absent => return UploadContentType::Absent,
    PartContentType::Unreadable(raw) => {
      return UploadContentType::Unreadable(Bytes::copy_from_slice(raw));
    }
    PartContentType::Parsed(media) => media,
  };
  let mut text = Vec::new();
  text.extend_from_slice(media.ty().as_bytes());
  text.push(b'/');
  text.extend_from_slice(media.subtype().as_bytes());
  // The parser has read each of them, so none is an error.
  for (name, value) in media.params().flatten() {
    text.extend_from_slice(b"; ");
    text.extend_from_slice(name);
    text.push(b'=');
    match value {
      ParamValue::Token(token) => text.extend_from_slice(token),
      ParamValue::Quoted(interior) => {
        text.push(b'"');
        text.extend_from_slice(interior);
        text.push(b'"');
      }
      _ => {}
    }
  }
  UploadContentType::Readable(Bytes::from(text))
}

/// What the reader of an upload is told when the form ends in `error`.
pub(super) const fn why(error: &FormDataError) -> UploadError {
  match error {
    FormDataError::TotalTooLarge => UploadError::TooLarge,
    FormDataError::Framing(MultipartError::Unterminated) => UploadError::Truncated,
    _ => UploadError::Malformed,
  }
}
