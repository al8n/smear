//! What the lexing functions of both dialects share: a source as its bytes, and the readers of
//! comments, string literals and names.

use core::ops::Range;

use tokora::{ReadFrontier, SimpleSpan, Slice, Source, utils::CharLen};

use crate::{
  LitBlockStr, LitComplexBlockStr, LitComplexInlineStr, LitInlineStr, LitPlainBlockStr,
  LitPlainInlineStr,
  simd::memchr_newline,
  skip_block_str_from_bytes, skip_inline_str_simd,
  string_lexer::{DelegateStringError, DelegatedRefusal},
  utf8::IllFormedUtf8,
};

/// What a source counts characters in, which says what its backings hold in the end.
pub(crate) trait Unit: CharLen + Copy {
  /// The text itself, behind every backing.
  type Text: ?Sized;
}

impl Unit for char {
  type Text = str;
}

impl Unit for u8 {
  type Text = [u8];
}

/// A source that the syntactic lexers read: a text or its bytes, in any backing.
///
/// It is implemented for whatever fits, so that a function which reads one needs no other bound.
pub(crate) trait Text<'inp>:
  Source<usize, Slice<'inp> = <Self as Text<'inp>>::Piece>
  + DelegateStringError<Char = <Self as Text<'inp>>::Unit>
  + AsRef<<<Self as Text<'inp>>::Unit as Unit>::Text>
  + 'inp
{
  /// What a token holds of it.
  type Piece: Slice<'inp, Char = Self::Unit> + Clone;
  /// `char` for a text, and `u8` for bytes.
  type Unit: Unit;

  /// All of its bytes.
  fn octets(&self) -> &[u8];

  /// The text behind the backing.
  #[inline(always)]
  fn text(&self) -> &<Self::Unit as Unit>::Text {
    self.as_ref()
  }

  /// The piece from `start` to `end`, where an item that was read there begins and ends.
  #[inline(always)]
  fn piece(&'inp self, start: usize, end: usize) -> Self::Piece {
    self
      .slice(start..end)
      .expect("an item's borders are borders of the source")
  }

  /// The character at `at`, which is a border of the source and not its end.
  #[inline(always)]
  fn unit(&'inp self, at: usize) -> Self::Unit {
    self
      .slice(at..)
      .and_then(|rest| rest.iter().next())
      .expect("a byte that was read is a character of the source")
  }
}

impl<'inp, S> Text<'inp> for S
where
  S: Source<usize>
    + DelegateStringError<Char = <S::Slice<'inp> as Slice<'inp>>::Char>
    + AsRef<<<S::Slice<'inp> as Slice<'inp>>::Char as Unit>::Text>
    + AsRef<[u8]>
    + ?Sized
    + 'inp,
  S::Slice<'inp>: Clone,
  <S::Slice<'inp> as Slice<'inp>>::Char: Unit,
{
  type Piece = S::Slice<'inp>;
  type Unit = <S::Slice<'inp> as Slice<'inp>>::Char;

  #[inline(always)]
  fn octets(&self) -> &[u8] {
    self.as_ref()
  }
}

// ── classes of bytes ────────────────────────────────────────────────────────────────────────────

/// Continues a name.
pub(crate) const NAME: u8 = 1 << 0;
/// Begins a name.
pub(crate) const NAME_START: u8 = 1 << 1;
/// Is no token and separates two: a blank, a line's end or a comma.
pub(crate) const BLANK: u8 = 1 << 2;
/// Is a decimal digit.
pub(crate) const DIGIT: u8 = 1 << 3;
/// Is a mark of one byte, whatever comes behind it. Each dialect says which are.
pub(crate) const MARK: u8 = 1 << 4;
/// Is a mark that opens a level.
pub(crate) const OPENS: u8 = 1 << 5;
/// Is a mark that closes a level.
pub(crate) const CLOSES: u8 = 1 << 6;

/// U+FEFF, which is no token wherever it stands.
pub(crate) const BYTE_ORDER_MARK: &[u8] = b"\xEF\xBB\xBF";

/// The classes of `byte` that the two dialects agree on: the ones without a mark.
pub(crate) const fn class_of(byte: u8) -> u8 {
  match byte {
    b'a'..=b'z' | b'A'..=b'Z' | b'_' => NAME | NAME_START,
    b'0'..=b'9' => NAME | DIGIT,
    b' ' | b'\t' | b'\r' | b'\n' | b',' => BLANK,
    _ => 0,
  }
}

/// Where the run of bytes of class `class` that covers `at` ends.
#[inline(always)]
pub(crate) fn run_end(classes: &[u8; 256], bytes: &[u8], at: usize, class: u8) -> usize {
  let mut end = at + 1;
  while end < bytes.len() && classes[bytes[end] as usize] & class != 0 {
    end += 1;
  }
  end
}

/// The integer that covers `at`, where a digit other than `0` is, if it is nothing but its digits:
/// where it ends. A fraction, an exponent and a suffix are for the reader of all numbers.
#[inline(always)]
pub(crate) fn plain_integer(classes: &[u8; 256], bytes: &[u8], at: usize) -> Option<usize> {
  let end = run_end(classes, bytes, at, DIGIT);
  match bytes.get(end) {
    Some(&byte) if byte == b'.' || classes[byte as usize] & NAME != 0 => None,
    _ => Some(end),
  }
}

/// How far deciding a number at `at` that ends at `end` can have looked.
///
/// Every rule of a number reads bytes that a number may hold, and one behind them. So what decides
/// one ends with the first byte at or behind `at` that no number holds, or with the byte behind the
/// item where a refusal takes more than that. A refusal also tells a byte order mark from a
/// character that begins with the same byte, by two bytes more.
pub(crate) fn number_frontier(bytes: &[u8], at: usize, end: usize) -> ReadFrontier<usize> {
  let run = bytes[at..]
    .iter()
    .take_while(|byte| byte.is_ascii_alphanumeric() || matches!(byte, b'_' | b'.' | b'+' | b'-'))
    .count();
  let behind = at + run;
  let mark = if bytes.get(behind) == Some(&BYTE_ORDER_MARK[0]) {
    BYTE_ORDER_MARK.len() - 1
  } else {
    0
  };
  ReadFrontier::ReadTo(end.max(behind + mark))
}

// ── comments ────────────────────────────────────────────────────────────────────────────────────

/// A comment whose body is not well-formed UTF-8, which only a source of bytes can hold.
pub(crate) struct IllFormedComment<'a> {
  /// Where the body starts, one byte behind the `#`.
  body: usize,
  /// The first ill-formed sequence, counted from the body's start.
  first: Range<usize>,
  /// The walk that finds the others, and the comment's end.
  walk: IllFormedUtf8<'a, true>,
}

impl IllFormedComment<'_> {
  /// The refusal that `build` makes of the ill-formed sequences, with where the comment ends. It is
  /// given each with its span and the source's own unit at its first byte, and has to take them all:
  /// the walk knows where the comment ends once it has ended itself.
  pub(crate) fn refuse<'inp, S, E>(
    self,
    src: &'inp S,
    build: impl FnOnce(&mut dyn Iterator<Item = (SimpleSpan, S::Unit)>) -> E,
  ) -> (E, usize)
  where
    S: Text<'inp> + ?Sized,
  {
    let Self {
      body,
      first,
      mut walk,
    } = self;
    let mut sequences = core::iter::once(first).chain(walk.by_ref()).map(|bad| {
      let start = body + bad.start;
      (SimpleSpan::new(start, body + bad.end), src.unit(start))
    });
    let refusal = build(&mut sequences);
    drop(sequences);
    (refusal, body + walk.body_len())
  }
}

/// Where the comment whose `#` is at `at` ends: at its line terminator, or at the end of the
/// source.
///
/// A source of bytes has its comments checked for well-formed UTF-8 by the scan that finds the end
/// (smear#251). A text is well-formed by its type, and pays nothing for it.
#[inline(always)]
pub(crate) fn comment_end<'inp, S>(src: &'inp S, at: usize) -> Result<usize, IllFormedComment<'inp>>
where
  S: Text<'inp> + ?Sized,
{
  let bytes = src.octets();
  if S::UTF8 {
    let rest = &bytes[at..];
    return Ok(at + memchr_newline(rest).unwrap_or(rest.len()));
  }
  let body = at + 1;
  let mut walk = IllFormedUtf8::comment(&bytes[body..]);
  match walk.next() {
    None => Ok(body + walk.body_len()),
    Some(first) => Err(IllFormedComment { body, first, walk }),
  }
}

// ── string literals ─────────────────────────────────────────────────────────────────────────────

/// Does a block string begin at `at`, where a `"` is?
#[inline(always)]
pub(crate) fn begins_block(bytes: &[u8], at: usize) -> bool {
  bytes[at..].starts_with(b"\"\"\"")
}

/// The inline string whose opening `"` is at `at`, by what the quick scan measures. It holds how
/// far the literal goes behind that quote. `None` is a literal that is refused.
///
/// The constant picks the scanner that also checks a source of bytes for well-formed UTF-8
/// (smear#246), so that each instance keeps one of the two.
#[inline(always)]
fn measure_inline<'inp, S>(src: &'inp S, at: usize) -> Option<LitInlineStr<usize>>
where
  S: Text<'inp> + ?Sized,
{
  let body = &src.octets()[at + 1..];
  if S::UTF8 {
    skip_inline_str_simd::<false>(at + 1, body).ok()
  } else {
    skip_inline_str_simd::<true>(at + 1, body).ok()
  }
}

/// As [`measure_inline`], for the block string whose opening `"""` is at `at`: it holds how far the
/// literal goes behind those three.
#[inline(always)]
fn measure_block<'inp, S>(src: &'inp S, at: usize) -> Option<LitBlockStr<usize>>
where
  S: Text<'inp> + ?Sized,
{
  let body = &src.octets()[at + 3..];
  if S::UTF8 {
    skip_block_str_from_bytes::<false>(body).ok()
  } else {
    skip_block_str_from_bytes::<true>(body).ok()
  }
}

/// A literal of `S` and where it ends, or its refusal.
type Literal<'inp, S, L> = Result<(L, usize), DelegatedRefusal<<S as Text<'inp>>::Unit>>;

/// The inline string whose opening `"` is at `at`, and where it ends, or its refusal.
#[inline]
pub(crate) fn inline_string<'inp, S>(
  src: &'inp S,
  at: usize,
) -> Literal<'inp, S, LitInlineStr<S::Piece>>
where
  S: Text<'inp> + ?Sized,
{
  let Some(measured) = measure_inline(src, at) else {
    return Err(src.delegate_string_error(at, false));
  };
  let end = at + 1 + *measured.source_ref();
  let piece = src.piece(at, end);
  let literal = match measured {
    LitInlineStr::Plain(_) => LitInlineStr::Plain(LitPlainInlineStr::new(piece)),
    LitInlineStr::Complex(it) => {
      LitInlineStr::Complex(LitComplexInlineStr::new(piece, it.required_capacity()))
    }
  };
  Ok((literal, end))
}

/// The block string whose opening `"""` is at `at`, and where it ends, or its refusal.
#[inline]
pub(crate) fn block_string<'inp, S>(
  src: &'inp S,
  at: usize,
) -> Literal<'inp, S, LitBlockStr<S::Piece>>
where
  S: Text<'inp> + ?Sized,
{
  let Some(measured) = measure_block(src, at) else {
    return Err(src.delegate_string_error(at, true));
  };
  let end = at + 3 + *measured.source_ref();
  let piece = src.piece(at, end);
  let literal = match measured {
    LitBlockStr::Plain(_) => LitBlockStr::Plain(LitPlainBlockStr::new(piece)),
    LitBlockStr::Complex(it) => LitBlockStr::Complex(LitComplexBlockStr::new(
      piece,
      it.num_escaped_triple_quotes(),
      it.has_cr_terminators(),
      it.leading_blank_lines(),
      it.trailing_blank_lines(),
      it.common_indent(),
      it.total_lines(),
      it.required_capacity(),
    )),
  };
  Ok((literal, end))
}

/// Where the string whose opening quote is at `at` ends, a block string when `block`, or its
/// refusal.
#[cfg(feature = "graphqlx")]
#[inline]
pub(crate) fn string_end<'inp, S>(
  src: &'inp S,
  at: usize,
  block: bool,
) -> Result<usize, DelegatedRefusal<S::Unit>>
where
  S: Text<'inp> + ?Sized,
{
  let end = if block {
    measure_block(src, at).map(|it| at + 3 + *it.source_ref())
  } else {
    measure_inline(src, at).map(|it| at + 1 + *it.source_ref())
  };
  end.ok_or_else(|| src.delegate_string_error(at, block))
}
