//! Which octets of a file a response has: its preconditions first, then its range.

use std::vec::Vec;

use ::fulmar::proto::http_semantics::{
  conditional::{Method, Preconditions, Recipient, Verdict},
  range::{RangesSpecifier, Resolved},
  status::Status as Suggested,
  validator::Selected,
};

use crate::{
  DownloadMethod, RequestHead,
  http::{download::head::Checked, status::Status},
};

/// What a download is answered with.
#[derive(Clone, Copy, PartialEq, Eq, Debug)]
pub(super) enum Decision {
  /// The octets from `from` to `end`, which is behind the last one and is unknown for a file whose
  /// length is. They are a `part` that the client asked for, or the whole file.
  Send {
    from: u64,
    end: Option<u64>,
    part: bool,
  },
  /// No octets.
  Stop(Stop),
}

/// Why a file is not sent.
#[derive(Clone, Copy, PartialEq, Eq, Debug)]
pub(super) enum Stop {
  /// The client has it already.
  NotModified,
  /// It is another than the client means.
  PreconditionFailed,
  /// It has none of the octets that the client asks for.
  Unsatisfiable,
  /// The request cannot be read.
  Refused(Status),
}

/// Decides what the request of `head` is answered with, for the file that `checked` describes.
pub(super) fn decide(
  head: &RequestHead,
  method: DownloadMethod,
  checked: &Checked<'_>,
  now: i64,
) -> Decision {
  // A list may stand on several lines, and is read from one value.
  let if_match = joined(head, "If-Match");
  let if_none_match = joined(head, "If-None-Match");
  let mut preconditions = Preconditions::new(now);
  if let Some(tags) = &if_match {
    preconditions.push(b"If-Match", tags);
  }
  if let Some(tags) = &if_none_match {
    preconditions.push(b"If-None-Match", tags);
  }
  for name in ["If-Modified-Since", "If-Unmodified-Since"] {
    for value in head.headers(name) {
      preconditions.push(name.as_bytes(), value);
    }
  }
  if let Some(range) = one_range(head, method, checked) {
    preconditions.push(b"Range", range);
    for value in head.headers("If-Range") {
      preconditions.push(b"If-Range", value);
    }
  }

  // The machine cannot know that a file did not change twice in one second, so its time is a weak
  // validator (RFC 9110 §8.8.2.2), and an `If-Range` that names it gets the whole file.
  let mut selected = Selected::present();
  if let Some(tag) = checked.etag {
    selected = selected.with_etag(tag.read);
  }
  if let Some(modified) = checked.last_modified {
    selected = selected.with_last_modified(modified.at);
  }
  if let Some(length) = checked.length {
    selected = selected.with_complete_length(length);
  }
  let method = match method {
    DownloadMethod::Get => Method::Get,
    DownloadMethod::Head => Method::Head,
  };
  let verdict = preconditions.evaluate(&selected.build(), method, Recipient::OriginServer);
  answer(&verdict, preconditions.range(), checked.length)
}

/// What `verdict` comes to, for a request with this `range` of a file with this `length`.
fn answer(verdict: &Verdict, range: Option<&RangesSpecifier<'_>>, length: Option<u64>) -> Decision {
  match verdict {
    Verdict::PreconditionFailed { .. } | Verdict::PreconditionFailedFinal { .. } => {
      Decision::Stop(Stop::PreconditionFailed)
    }
    Verdict::NotModified { .. } => Decision::Stop(Stop::NotModified),
    Verdict::Refused { status, .. } => Decision::Stop(Stop::Refused(match status {
      Suggested::FieldsTooLarge => Status::FIELDS_TOO_LARGE,
      _ => Status::BAD_REQUEST,
    })),
    Verdict::IgnoreRange { .. } | Verdict::RangeUndecidable { .. } | Verdict::NotEvaluated => {
      whole(length)
    }
    // The first does not say that there is no range. One without an `If-Range` is no precondition,
    // and is not looked at.
    Verdict::Proceed | Verdict::RangeApplies { .. } | Verdict::RangeNotSatisfiable { .. } => {
      apply(range, length)
    }
  }
}

const fn whole(length: Option<u64>) -> Decision {
  Decision::Send {
    from: 0,
    end: length,
    part: false,
  }
}

/// The octets that `range` names of a file with this `length`.
fn apply(range: Option<&RangesSpecifier<'_>>, length: Option<u64>) -> Decision {
  let (Some(range), Some(complete)) = (range, length) else {
    return whole(length);
  };
  match range.resolve(0, complete) {
    // The last octet is part of a range as it is written, and below the length. So the place behind
    // it is one that a `u64` holds.
    Some(Resolved::Range(first, last)) => Decision::Send {
      from: first,
      end: Some(last.saturating_add(1)),
      part: true,
    },
    Some(Resolved::Unsatisfiable) => Decision::Stop(Stop::Unsatisfiable),
    // The end of an empty file is all of it, and no `Content-Range` can say so.
    Some(Resolved::EmptyRepresentation) | None => whole(length),
  }
}

/// The value of `Range`, where it is one range of octets that this file can be read from. Any other
/// may be ignored (RFC 9110 §14.2).
fn one_range<'h>(
  head: &'h RequestHead,
  method: DownloadMethod,
  checked: &Checked<'_>,
) -> Option<&'h [u8]> {
  if method != DownloadMethod::Get || !checked.seekable || checked.length.is_none() {
    return None;
  }
  let mut values = head.headers("Range");
  let (Some(value), None) = (values.next(), values.next()) else {
    return None;
  };
  let ranges = RangesSpecifier::parse(value).ok()?;
  // A set in another unit has no range of octets.
  (ranges.len() == 1).then_some(value)
}

/// All lines of the list field `name` as one value (RFC 9110 §5.3), or `None` without one.
fn joined(head: &RequestHead, name: &str) -> Option<Vec<u8>> {
  let mut values = head.headers(name);
  let mut all = Vec::from(values.next()?);
  for value in values {
    all.extend_from_slice(b", ");
    all.extend_from_slice(value);
  }
  Some(all)
}

#[cfg(all(test, feature = "std"))]
mod tests;
