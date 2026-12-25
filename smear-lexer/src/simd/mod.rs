//! The quick scans that the lexers of both dialects share: the end of a line, and a decimal number
//! that is written as it should be.

/// Find the position of the next `\n` or `\r` in `input`, used for terminating
/// `#`-style comments on the syntactic lexers' text paths, `str`, `HipStr` and `Utf8Bytes`.
/// Their byte paths take a comment's line end from the walk that checks its body,
/// [`IllFormedUtf8::comment`](crate::utf8::IllFormedUtf8::comment), because a
/// byte source's comment must be well-formed UTF-8 (smear#251). The lossless
/// rule's regex finds its own line end.
#[inline(always)]
pub(crate) fn memchr_newline(input: &[u8]) -> Option<usize> {
  // Trivial scalar fallback first (most comments are short and contain no
  // special bytes between `#` and EOL). The branchy scalar loop is hard to
  // beat for short tails.
  if input.len() < 32 {
    return input.iter().position(|&b| b == b'\n' || b == b'\r');
  }
  // For longer comments we hand off to memchr2 which has the same
  // SIMD-saturation guarantees as memchr — a single `vceqq + vorrq +
  // shrn-extract` loop on aarch64.
  ::memspan::skip::skip_until(input, b"\n\r")
}

/// The dialect-agnostic validity-only fast scanner for **decimal** numeric
/// literals (`Int` / `Float`), shared by both dialects' syntactic lexers. Radix and
/// hex-float forms (GraphQLx) are never read here: they return `None`, and the
/// dialect's number grammar reads them.
pub(crate) mod scan;

pub(crate) use scan::{NumberKind, scan_number};
