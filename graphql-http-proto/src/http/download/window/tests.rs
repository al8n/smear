use ::fulmar::proto::http_semantics::{
  conditional::{
    EscapablePrecondition, NotModifiedPrecondition, PreconditionRefusal, RangeIgnored, TagField,
    Undecidable, Verdict,
  },
  range::RangesSpecifier,
  status::Status as Suggested,
};

use super::{Decision, Stop, answer, apply, whole};
use crate::http::status::Status;

fn part(from: u64, end: u64) -> Decision {
  Decision::Send {
    from,
    end: Some(end),
    part: true,
  }
}

#[test]
fn every_verdict_has_an_answer() {
  let range = RangesSpecifier::parse(b"bytes=0-9").unwrap();
  let rows = [
    (
      Verdict::PreconditionFailed {
        failed: EscapablePrecondition::IfMatch,
        status: Suggested::PreconditionFailed,
      },
      Decision::Stop(Stop::PreconditionFailed),
    ),
    (
      Verdict::PreconditionFailedFinal {
        status: Suggested::PreconditionFailed,
      },
      Decision::Stop(Stop::PreconditionFailed),
    ),
    (
      Verdict::NotModified {
        failed: NotModifiedPrecondition::IfNoneMatch,
        status: Suggested::NotModified,
      },
      Decision::Stop(Stop::NotModified),
    ),
    (
      Verdict::Refused {
        refusal: PreconditionRefusal::Malformed {
          field: TagField::IfMatch,
        },
        status: Suggested::BadRequest,
      },
      Decision::Stop(Stop::Refused(Status::BAD_REQUEST)),
    ),
    (
      Verdict::Refused {
        refusal: PreconditionRefusal::TooManyTags {
          field: TagField::IfMatch,
        },
        status: Suggested::FieldsTooLarge,
      },
      Decision::Stop(Stop::Refused(Status::FIELDS_TOO_LARGE)),
    ),
    (
      Verdict::IgnoreRange {
        reason: RangeIgnored::IfRangeFalse,
        status: Suggested::Ok,
      },
      whole(Some(100)),
    ),
    (
      Verdict::RangeUndecidable {
        reason: Undecidable::LengthUnknown,
        status: Suggested::Ok,
      },
      whole(Some(100)),
    ),
    (Verdict::NotEvaluated, whole(Some(100))),
    (Verdict::Proceed, part(0, 10)),
    (
      Verdict::RangeApplies {
        status: Suggested::PartialContent,
      },
      part(0, 10),
    ),
    (
      Verdict::RangeNotSatisfiable {
        status: Suggested::RangeNotSatisfiable,
        content_range: None,
      },
      part(0, 10),
    ),
  ];
  for (verdict, expected) in rows {
    assert_eq!(
      answer(&verdict, Some(&range), Some(100)),
      expected,
      "{verdict:?}"
    );
  }
}

#[test]
fn a_range_is_applied_to_a_length() {
  const MAX: u64 = u64::MAX;
  let unsatisfiable = Decision::Stop(Stop::Unsatisfiable);
  for (range, length, expected) in [
    ("bytes=0-", 0, unsatisfiable),
    ("bytes=-5", 0, whole(Some(0))),
    ("bytes=-0", 0, unsatisfiable),
    ("bytes=0-", 1, part(0, 1)),
    ("bytes=0-0", 1, part(0, 1)),
    ("bytes=1-", 1, unsatisfiable),
    ("bytes=-1", 1, part(0, 1)),
    ("bytes=1-1", 2, part(1, 2)),
    ("bytes=-1", 2, part(1, 2)),
    ("bytes=-3", 2, part(0, 2)),
    ("bytes=0-99", 1_000, part(0, 100)),
    ("bytes=999-5000", 1_000, part(999, 1_000)),
    ("bytes=999-", 1_000, part(999, 1_000)),
    ("bytes=1000-", 1_000, unsatisfiable),
    ("bytes=-1000", 1_000, part(0, 1_000)),
    ("bytes=-1001", 1_000, part(0, 1_000)),
    ("bytes=-0", 1_000, unsatisfiable),
    ("bytes=0-", MAX, part(0, MAX)),
    ("bytes=-1", MAX, part(MAX - 1, MAX)),
    ("bytes=18446744073709551614-", MAX, part(MAX - 1, MAX)),
    ("bytes=18446744073709551615-", MAX, unsatisfiable),
    ("bytes=99999999999999999999-", MAX, unsatisfiable),
    ("bytes=0-99999999999999999999", 2, part(0, 2)),
  ] {
    let read = RangesSpecifier::parse(range.as_bytes()).unwrap();
    assert_eq!(
      apply(Some(&read), Some(length)),
      expected,
      "{range} of {length}"
    );
  }
  assert_eq!(apply(None, Some(5)), whole(Some(5)));
  assert_eq!(apply(None, None), whole(None));
}
