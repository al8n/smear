use std::{borrow::Cow, string::String};

use derive_more::{From, IsVariant, TryUnwrap, Unwrap};
use tokora::utils::DisplayHuman;

#[cfg(any(feature = "graphql", feature = "graphqlx"))]
pub(crate) use self::u8_slice::skip_block_str_from_bytes;
pub(crate) use self::{
  str::{BlockStringToken, lex_block_str_from_str},
  u8_slice::{BlockStringToken as BytesBlockStringToken, lex_block_str_from_bytes},
};

mod str;
mod u8_slice;

use super::{
  LitPlainBlockStr,
  value::{BlockLines, is_block_value},
};

variant_type!(
  /// A block string representation in GraphQL containing one or more escaped triple quotes,
  /// carriage returns, leading/trailing blank lines, or common indentation.
  ///
  /// It is its source and nothing beside it, because a token and a tree are moved far more often
  /// than a block string is turned into its value. So each count that it answers is read off the
  /// source when it is asked for, in one walk over the literal.
  #[derive(Debug, Clone, Copy, Eq, PartialEq, Ord, PartialOrd, Hash)]
  #[repr(transparent)]
  pub struct LitComplexBlockStr {}
);

impl<S: AsRef<[u8]>> LitComplexBlockStr<S> {
  /// The number of escaped triple quotes in the string.
  #[inline]
  pub fn num_escaped_triple_quotes(&self) -> usize {
    find_block_close_simd(self.content()).escaped
  }

  /// Whether there are any carriage return (`\r`) or carriage return + line feed (`\r\n`)
  /// line terminators in the string.
  #[inline]
  pub fn has_cr_terminators(&self) -> bool {
    self.content().contains(&b'\r')
  }

  /// The number of leading blank lines (spaces/tabs only) to trim.
  #[inline]
  pub fn leading_blank_lines(&self) -> usize {
    self.measure().leading()
  }

  /// The number of trailing blank lines (spaces/tabs only) to trim.
  #[inline]
  pub fn trailing_blank_lines(&self) -> usize {
    self.measure().trailing()
  }

  /// The common indentation (spaces/tabs) across all non-blank lines
  /// *after the first* that should be stripped.
  #[inline]
  pub fn common_indent(&self) -> usize {
    self.measure().common()
  }

  /// The total number of lines in the block string (including blank lines).
  #[inline]
  pub fn total_lines(&self) -> usize {
    self.measure().total()
  }

  /// Required capacity to store the normalized string.
  ///
  /// It is an upper bound, and exact but for a blank line that is kept and has more whitespace than
  /// the common indentation: what such a line loses is not taken off here.
  #[inline]
  pub fn required_capacity(&self) -> usize {
    // Each escaped `"""` loses its backslash.
    self
      .measure()
      .capacity()
      .saturating_sub(self.num_escaped_triple_quotes())
  }

  /// What stands between the delimiters. Total on a source without them, as [`block_body`] is.
  #[inline]
  fn content(&self) -> &[u8] {
    let source = self.source_ref().as_ref();
    source
      .strip_prefix(b"\"\"\"")
      .and_then(|rest| rest.strip_suffix(b"\"\"\""))
      .unwrap_or(source)
  }

  /// Reads what its lines are.
  #[inline]
  fn measure(&self) -> BlockLines {
    BlockLines::of(self.content())
  }
}

/// A block string representation in GraphQL.
///
/// # Neither a map key nor an ordering against `str`/`[u8]`
///
/// Both refusals, and the reasoning behind each, are written out on
/// [`LitInlineStr`](super::LitInlineStr) — this type is the other half of the same shape. It is an
/// enum, so its derived `Ord` ranks `Plain` ahead of `Complex` before it compares a byte, while a
/// cross-type impl would answer on the source alone; two relations, and [`PartialOrd`]'s
/// requirements hold across implementations. The pins are the same two, in this type's spelling:
///
/// ```compile_fail,E0308
/// use smear_lexer::LitStr;
///
/// let LitStr::Block(lit) = LitStr::try_from("\"\"\"z\"\"\"").unwrap() else { unreachable!() };
/// let _ = lit < *"\"\"\"m\"\"\"";
/// ```
///
/// ```compile_fail,E0308
/// use smear_lexer::LitStr;
///
/// let LitStr::Block(lit) = LitStr::try_from(b"\"\"\"z\"\"\"".as_slice()).unwrap() else {
///   unreachable!()
/// };
/// let _ = lit < *b"\"\"\"m\"\"\"".as_slice();
/// ```
///
/// Per this repository's convention the error codes are checked only under a nightly
/// `cargo test --doc`; on stable the assertion is that the snippets do not compile at all.
#[derive(
  Copy, Clone, Debug, Eq, PartialEq, Ord, PartialOrd, Hash, From, IsVariant, Unwrap, TryUnwrap,
)]
#[unwrap(ref, ref_mut)]
#[try_unwrap(ref, ref_mut)]
pub enum LitBlockStr<S> {
  /// A clean block string, no escaped triple quotes, no CR/CRLF,
  /// no leading/trailing blank lines, and no common indent.
  Plain(LitPlainBlockStr<S>),

  /// A block string required some processing to unescape or normalize.
  /// This includes handling escaped triple quotes, line endings, and indentation.
  Complex(LitComplexBlockStr<S>),
}

impl<S: DisplayHuman> core::fmt::Display for LitBlockStr<S> {
  #[inline]
  fn fmt(&self, f: &mut core::fmt::Formatter<'_>) -> core::fmt::Result {
    match self {
      Self::Plain(s) => DisplayHuman::fmt(s.source_ref(), f),
      Self::Complex(c) => DisplayHuman::fmt(c.source_ref(), f),
    }
  }
}

impl<'a> LitBlockStr<&'a str> {
  /// Returns the str representation of the block string.
  #[inline(always)]
  pub const fn as_str(&self) -> &'a str {
    match self {
      Self::Plain(s) => s.as_str(),
      Self::Complex(c) => c.as_str(),
    }
  }
}

impl<'a> LitBlockStr<&'a [u8]> {
  /// Returns the byte slice representation of the block string.
  #[inline(always)]
  pub const fn as_bytes(&self) -> &'a [u8] {
    match self {
      Self::Plain(s) => s.as_bytes(),
      Self::Complex(c) => c.as_bytes(),
    }
  }
}

impl<S> LitBlockStr<Option<S>> {
  /// a
  #[inline(always)]
  pub fn transpose(self) -> Option<LitBlockStr<S>> {
    match self {
      Self::Plain(s) => s.transpose().map(LitBlockStr::Plain),
      Self::Complex(s) => s.transpose().map(LitBlockStr::Complex),
    }
  }
}

impl<S> LitBlockStr<S> {
  /// The literal of `source`, which has `content` between its delimiters, and there `escaped`
  /// escaped triple quotes.
  #[inline]
  fn lexed(source: S, content: &[u8], escaped: usize) -> Self {
    if escaped == 0 && is_block_value(content) {
      Self::Plain(LitPlainBlockStr::new(source))
    } else {
      Self::Complex(LitComplexBlockStr::new(source))
    }
  }

  /// Returns the underlying source.
  #[inline(always)]
  pub const fn source(&self) -> S
  where
    S: Copy,
  {
    match self {
      Self::Plain(s) => s.source(),
      Self::Complex(c) => c.source(),
    }
  }

  /// Returns the reference to the underlying source.
  #[inline(always)]
  pub const fn source_ref(&self) -> &S {
    match self {
      Self::Plain(s) => s.source_ref(),
      Self::Complex(c) => c.source_ref(),
    }
  }

  /// Converts this to an equivalent type.
  #[inline(always)]
  pub fn to_equivalent<T>(&self) -> LitBlockStr<T>
  where
    S: tokora::utils::ToEquivalent<T>,
  {
    match self {
      Self::Plain(s) => LitBlockStr::Plain(s.to_equivalent()),
      Self::Complex(c) => LitBlockStr::Complex(c.to_equivalent()),
    }
  }

  /// Converts this to an equivalent type.
  #[inline(always)]
  pub fn into_equivalent<T>(self) -> LitBlockStr<T>
  where
    S: tokora::utils::IntoEquivalent<T>,
  {
    match self {
      Self::Plain(s) => LitBlockStr::Plain(s.into_equivalent()),
      Self::Complex(c) => LitBlockStr::Complex(c.into_equivalent()),
    }
  }
}

impl_common_traits!(LitBlockStr::<&'a str>::as_str);
impl_common_traits!(LitBlockStr::<&'a [u8]>::as_bytes);
impl_common_traits!(LitComplexBlockStr::<&'a str>::as_str);
impl_common_traits!(LitComplexBlockStr::<&'a [u8]>::as_bytes);

// The complex carrier only. `LitBlockStr` is an enum, and its derived `Ord` ranks `Plain` ahead of
// `Complex` before it reads a byte, so a source-ordered impl beside it would not be part of the
// same order — see `impl_source_ordering`.
impl_source_ordering!(LitComplexBlockStr::<&'a str>::as_str);
impl_source_ordering!(LitComplexBlockStr::<&'a [u8]>::as_bytes);

/// What [`find_block_close_simd`] found in a block-string body: how far it read, where the body
/// closes and how many `\"""` escapes came before.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
struct BlockScan {
  /// How many bytes of the body the scan consumed. For a body with no close it is where the
  /// unterminated literal ends; nothing reads it when the body closes.
  read: usize,
  /// The byte offset, within the body, of the start of the closing `"""`, or `None` if the body
  /// has none.
  close: Option<usize>,
  /// How many `\"""` escape sequences the scan passed.
  escaped: usize,
}

/// SIMD-accelerated scan over a block-string body to locate the closing
/// `"""` and count any `\"""` escape sequences along the way.
///
/// This replaces the inner per-byte `BlockStringToken` Logos DFA with a
/// memchr-style hop: we use `memspan::skip::skip_until` to jump straight
/// to the next `"`, then verify the surrounding bytes scalar-side. Most
/// real description blocks contain only a handful of `"` candidates
/// (often zero before the closing triple), so this is essentially a
/// single SIMD scan over the whole body.
///
/// The grammar is GraphQL §2.9.5: `\"""` is the only escape; a lone `\`
/// is just content. A `"""` is the end iff the immediately preceding
/// byte is *not* `\`.
///
/// It serves a text and its bytes alike: both `"` (0x22) and `\` (0x5C)
/// are below 0x80 and so never stand inside a UTF-8 sequence. Whether the
/// content it delimits is UTF-8 is a separate question, answered
/// afterwards by [`IllFormedUtf8`](crate::utf8::IllFormedUtf8).
///
/// Returns a [`BlockScan`] whose `close` is the byte offset (within `body`)
/// of the start of the closing `"""`, or `None` if `body` does not contain a
/// closing triple-quote (caller will emit `StringError::unterminated_block_string`),
/// and whose `escaped` is the count of `\"""` escapes passed.
#[inline]
fn find_block_close_simd(body: &[u8]) -> BlockScan {
  let mut pos = 0usize;
  let mut escaped = 0usize;

  while pos < body.len() {
    // Hop to the next `"` candidate. memchr inside lexsimd routes to
    // the platform-optimal SIMD path; on aarch64 this is the NEON
    // `vceqq + vorrq + shrn-extract` chain seen in `memspan::skip::*`.
    let q_off = match memspan::skip::skip_until(&body[pos..], b'"') {
      Some(n) => pos + n,
      None => {
        return BlockScan {
          read: body.len(),
          close: None,
          escaped,
        };
      }
    };

    // Need three bytes to form `"""`. If we don't have them, the body
    // ends inside an opening run of fewer than three quotes — that's
    // unterminated.
    if q_off + 3 > body.len() {
      return BlockScan {
        read: body.len(),
        close: None,
        escaped,
      };
    }

    // Verify the next two bytes are also `"` (i.e. this `"` starts a
    // triple). If not, this is a single `"` of content; resume past it.
    if body[q_off + 1] != b'"' || body[q_off + 2] != b'"' {
      pos = q_off + 1;
      continue;
    }

    // We have `"""` at `q_off`. Is it `\"""` (escape)?
    //
    // GraphQL block-string escape rules: only `\"""` is recognized.
    // A standalone `\` is just literal content. So we only need to
    // look at the single byte immediately before — no need to count
    // backslashes for "escape the escape" semantics. (`\\"""` is
    // parsed as `\` + `\"""`.)
    if q_off > 0 && body[q_off - 1] == b'\\' {
      escaped += 1;
      pos = q_off + 3;
      continue;
    }

    return BlockScan {
      read: pos,
      close: Some(q_off),
      escaped,
    };
  }

  BlockScan {
    read: pos,
    close: None,
    escaped,
  }
}

/// Strips a block literal's `"""` delimiters.
///
/// Total on a slice that does not carry them, for the reason the inline conversion's `inline_body`
/// is: the carriers are `pub(crate)`-constructed and every construction in this crate spans a whole
/// `"""…"""` token, so re-checking the lexer with a panicking index would only add a way for this
/// conversion to abort.
#[inline]
fn block_body(raw: &str) -> &str {
  raw
    .strip_prefix(r#"""""#)
    .and_then(|rest| rest.strip_suffix(r#"""""#))
    .unwrap_or(raw)
}

/// Answers the literal's **value** — draft §2.9.4's `BlockStringValue` — borrowing it whenever the
/// spelling between the delimiters already *is* the value.
///
/// # Value, not spelling
///
/// The same split as [`LitInlineStr`](super::LitInlineStr)'s conversion: `as_str`,
/// [`Deref`](core::ops::Deref), [`AsRef`] and `From<LitBlockStr<&str>> for &str` answer the
/// **source spelling**, `"""` delimiters and all;
/// this one answers the cooked value. `Plain` used to answer the spelling too, which made the two
/// variants disagree about what the conversion was for.
///
/// # The algorithm is §2.9.4's, step for step
///
/// [`Plain`](LitBlockStr::Plain) is the case where the algorithm is the identity — the lexer asked
/// `is_block_value` — so it is a reslice. [`Complex`](LitBlockStr::Complex) runs the steps through
/// the block walk [`decode_string_value`](crate::decode_string_value) takes too: the common indent
/// comes off every line **but the first of the raw split** (step 4, which exempts neither a blank
/// line nor the line that happens to survive steps 5 and 6), leading and trailing blank lines go
/// (steps 5 and 6), each surviving line is joined by a single line feed whatever terminator the
/// source spelled (step 8), and `\"""` — §2.9.5's only escape — becomes `"""` on the way past. The
/// walk that measures the lines also bounds the value's length, which sizes the one allocation. A
/// block of nothing but blank lines has no value to write and allocates nothing.
///
/// # `Plain` means the lexer looked, and looked at *this* grammar
///
/// The identity case is a claim about *these* bytes read under *this* algorithm — §2.9.4's, which
/// has nothing to do to them. Both halves have to be the lexer's.
///
/// **The bytes.** A source-replacing conversion falsified that half, which is why this type has no
/// `map` — a `Plain` `"""block"""` remapped to `"""a\n"""` stayed `Plain`, and this conversion
/// returned the trailing line feed that step 5 removes. [`into_equivalent`] is the only
/// representation change left, and its sealed bound keeps the bytes.
///
/// **The algorithm.** Removing `map` did not close the other half, because the carrier does not
/// name a grammar — the variant does, and one kind-agnostic carrier fitted both. An inline
/// literal's carrier re-labelled as a block one is an honest source under an algorithm that never
/// ran on it, and `block_body` finds no `"""` to strip, so the inline quotes stay in the value.
/// [`LitPlainStr`](super::LitPlainStr) carries its kind in its type now:
///
/// ```compile_fail,E0308
/// use smear_lexer::{LitBlockStr, LitInlineStr, LitStr};
///
/// let LitStr::Inline(inline) = LitStr::try_from("\"x\"").unwrap() else { unreachable!() };
/// let LitInlineStr::Plain(carrier) = inline else { unreachable!() };
/// // This used to typecheck, and `Cow::from` of it answered the spelling `"x"` — quotes included
/// // — where the value of the literal the carrier came from is `x`.
/// let forged = LitBlockStr::Plain(carrier);
/// ```
///
/// Per this repository's convention the error code above is checked only under a nightly
/// `cargo test --doc`; on stable the assertion is that the snippet does not compile at all.
///
/// [`into_equivalent`]: LitBlockStr::into_equivalent
impl<'a> From<LitBlockStr<&'a str>> for Cow<'a, str> {
  #[inline]
  fn from(value: LitBlockStr<&'a str>) -> Self {
    match value {
      LitBlockStr::Plain(s) => Cow::Borrowed(block_body(s.as_str())),
      LitBlockStr::Complex(s) => {
        let content = block_body(s.as_str());
        let lines = BlockLines::of(content.as_bytes());
        let mut cooked = String::with_capacity(lines.capacity());
        // A `String` takes every piece, so the walk answers `Ok` and there is no refusal to read.
        let _ = lines.write(content, &mut |piece: &str| -> core::fmt::Result {
          cooked.push_str(piece);
          Ok(())
        });
        Cow::Owned(cooked)
      }
    }
  }
}
