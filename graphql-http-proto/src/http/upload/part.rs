//! What the head of a part says.

use std::vec::Vec;

use ::fulmar::proto::{
  formdata::{FormDataError, Part, PartContentType},
  http_semantics::{grammar::ParamValue, multipart::MultipartError},
};
use bytes_1::Bytes;

use crate::{UploadContentType, UploadError};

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
pub(super) fn is_nested(part: &Part<'_>) -> bool {
  matches!(
    part.content_type(),
    PartContentType::Parsed(media)
      if media.ty().eq_ignore_ascii_case("multipart")
        && media.subtype().eq_ignore_ascii_case("mixed")
  )
}

/// The decoded `filename` of `part`, if it has one.
pub(super) fn filename(part: &Part<'_>) -> Option<Bytes> {
  let name = part.filename()?;
  Some(Bytes::from(name.to_decoded().into_owned()))
}

/// The type `part` states. One that the parser could read is spelled again, since the parser keeps
/// no other view of it.
pub(super) fn content_type(part: &Part<'_>) -> UploadContentType {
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
