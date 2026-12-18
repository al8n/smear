//! RFC 9110 §5.6.7 `IMF-fixdate` formatting for the `Date` and `Last-Modified` fields (§5.6).

use ::fulmar::proto::http_semantics::date::{HttpDate, IMF_FIXDATE_LEN, format_imf_fixdate};

/// Formats `unix` seconds since 1970-01-01T00:00:00Z into an RFC 9110 §5.6.7 `IMF-fixdate`.
///
/// Returns `None` when `unix` falls outside the years 1900–9999 representable by `IMF-fixdate`;
/// callers omit the `Date` field and report `Event::ClockUnreasonable` (§5.6).
#[allow(dead_code, reason = "used by HTTP response encoding in PR 8b")]
pub(crate) fn imf_fixdate(unix: i64) -> Option<[u8; IMF_FIXDATE_LEN]> {
  let date = HttpDate::from_unix_seconds(unix).ok()?;
  let mut out = [0u8; IMF_FIXDATE_LEN];
  let written = format_imf_fixdate(&date, &mut out).ok()?;
  (written == IMF_FIXDATE_LEN).then_some(out)
}

#[cfg(all(test, feature = "std"))]
mod tests;
