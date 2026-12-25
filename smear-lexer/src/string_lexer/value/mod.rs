//! Draft §2.9's `StringValue` static semantics, read off the bytes of a spelling: the one place
//! this workspace applies them.
//!
//! # Why this reads a spelling and not a literal
//!
//! The carriers above keep their source, and a caller that holds one cooks it with a `Cow`
//! conversion. That door does not reach a caller that holds the spelling alone, and the callers
//! that matter do: a parsed `StringValue` publishes its source and nothing the lexer measured,
//! the schema builder is generic over `S: AsRef<[u8]>`, and an executor answering
//! `__type(name:)` meets the literal in a document of any source type. So the public functions
//! here take the spelling — delimiters included — and apply §2.9.1's escapes or §2.9.4's
//! `BlockStringValue()` themselves.
//!
//! # One reading behind every door
//!
//! The walks here are the only ones. The `Cow` conversions run them over a lexed carrier's body, a
//! block carrier answers from them what its lines are, and `smear`'s JSON writer runs them through
//! [`string_value_pieces_from_str`]. The inline walk
//! reads every escape with the one escape reader, `escape`, and its caller says what a backslash
//! that begins no escape is: a refusal here, and content in the `Cow` conversion, which answers on
//! a literal the lexer already accepted and so must neither panic nor refuse.
//!
//! # Bytes in, text out
//!
//! The spelling is bytes because a source is; the value is text because draft §2.9 says a string is
//! a sequence of Unicode scalar values. The two meet once, where the delimiters come off: the
//! content is checked for UTF-8 there, and every escape produces a scalar value, so every piece
//! handed out afterwards is a `&str`, which any [`core::fmt::Write`] takes with no check left to
//! make. The parsers' byte lexer refuses a string literal that is not UTF-8 (smear#246), so a
//! spelling they lexed passes that check; [`StringValueError::NotUtf8`] answers a spelling from
//! anywhere else.
//!
//! A caller that holds the spelling as text already has what that check establishes, so
//! [`string_value_pieces_from_str`] takes a `&str` and leaves the check out. It is the same walk
//! behind a second door, and the two doors differ in nothing else. The check reads the whole
//! content before the first piece is handed out, so making it again over text would spend a read
//! of the whole literal even on a caller that refuses the first piece: the JSON writer, whose sink
//! can refuse any write, is that caller.
//!
//! # Pieces, and the callers that want them
//!
//! [`string_value_pieces`] hands the value out as consecutive `&str` pieces — runs of the
//! spelling's own bytes, one escape's character, a line feed between two block lines — and never
//! splits a character across two of them. [`string_value_len`] adds them up, which is how an arena
//! is reserved from the decoded length before a byte of it is written, and [`decode_string_value`]
//! writes them to any `fmt::Write`. [`decode_string_value_to_string`] does both for a `String`: it
//! reserves the decoded length, then writes the pieces into that room. A printer that re-encodes
//! the value walks the pieces too and needs no buffer of its own.
//!
//! A caller can refuse a piece, as a `fmt::Write` refuses a write, and the walk stops at the
//! refusal, so the rest of a long literal is neither decoded nor handed to a writer that has
//! already failed.

use core::{fmt, ops::Range};
use std::string::String;

use super::escape::{Escape, escape};
use crate::error::StringValueError;

/// Walks the value a GraphQL `StringValue` spelling denotes, one piece at a time.
///
/// `spelling` is the literal as a document wrote it, delimiters included: `"…"` takes draft
/// §2.9.1's escapes — `\"` `\\` `\/` `\b` `\f` `\n` `\r` `\t`, `\uXXXX` with surrogate pairs, and
/// `\u{X…}` of one to six digits, the lexer's own bound — and `"""…"""` takes §2.9.4's
/// `BlockStringValue()`: common indentation off every line but the first, blank lines off both
/// ends, lines joined by a line feed whatever terminator the source spelled, and `\"""` read as
/// `"""`.
///
/// The pieces concatenate to the value and never split a character, so each is valid UTF-8 on its
/// own. Nothing allocates.
///
/// `piece` answers each piece as a [`fmt::Write`] answers a write. `Err(fmt::Error)` refuses it,
/// and the walk stops there: nothing after the refused piece is decoded or handed out. A caller
/// that takes every piece answers `Ok(())`.
///
/// The content between the delimiters is checked for UTF-8 before the first piece is handed out.
/// A spelling already held as text has passed that check, and [`string_value_pieces_from_str`]
/// walks it without making it again.
///
/// # Errors
///
/// [`StringValueError`]: a spelling with no delimiters, content that is not UTF-8, or a backslash
/// that begins no escape. A refusal can come after some pieces were handed out; a caller that
/// must write nothing on a refusal walks the spelling with [`string_value_len`] first, as
/// [`decode_string_value`] does, and so meets every refusal before it writes.
///
/// [`StringValueError::Sink`] when `piece` refused one, which was the last piece it was handed.
pub fn string_value_pieces(
  spelling: &[u8],
  mut piece: impl FnMut(&str) -> fmt::Result,
) -> Result<(), StringValueError> {
  let (content, block) = delimited(spelling)?;
  // The one check the text door leaves out.
  let content = core::str::from_utf8(&spelling[content]).map_err(|_| StringValueError::NotUtf8)?;
  walk(content, block, &mut piece)
}

/// Walks the value a `StringValue` spelling denotes, one piece at a time, from a spelling already
/// held as text: [`string_value_pieces`] for a `&str`.
///
/// The same walk, handing out the same pieces with the same answers, less the UTF-8 check the byte
/// door makes over the content before its first piece, which a `&str` has already passed. So
/// refusing an early piece of a long inline value costs a read of the spelling up to that piece,
/// not of all of it. A block value is the exception at either door: every line's indentation is
/// measured before the first line can be handed out.
///
/// # Errors
///
/// As [`string_value_pieces`], except that [`StringValueError::NotUtf8`] cannot happen: a `&str` is
/// UTF-8.
pub fn string_value_pieces_from_str(
  spelling: &str,
  mut piece: impl FnMut(&str) -> fmt::Result,
) -> Result<(), StringValueError> {
  let (content, block) = delimited(spelling.as_bytes())?;
  walk(&spelling[content], block, &mut piece)
}

/// Returns the length in bytes of the value a `StringValue` spelling denotes.
///
/// An exact count, not a bound, because it is the same walk with the bytes added up instead of
/// written. [`decode_string_value_to_string`] reserves it before it writes, so a `String` with no
/// room grows once.
///
/// # Errors
///
/// The spelling's refusals, as [`string_value_pieces`] gives them. Never
/// [`StringValueError::Sink`]: adding a piece's length up refuses nothing.
pub fn string_value_len(spelling: &[u8]) -> Result<usize, StringValueError> {
  let mut len = 0usize;
  string_value_pieces(spelling, |piece| {
    len += piece.len();
    Ok(())
  })?;
  Ok(len)
}

/// Appends the value a `StringValue` spelling denotes to `out`.
///
/// The spelling is checked whole before a byte is written, so a refused spelling writes nothing. A
/// writer that fails midway has received a prefix of the value, and the answer is
/// [`StringValueError::Sink`]. A `String` caller that wants one allocation calls
/// [`decode_string_value_to_string`], which reserves the value's length first.
///
/// Any [`core::fmt::Write`] takes the value: a `String`, a `&mut dyn fmt::Write`, or the
/// [`fmt::Formatter`] a `Display` implementation is handed.
///
/// # Errors
///
/// The spelling's refusals, as [`string_value_pieces`] gives them, with nothing written; and
/// [`StringValueError::Sink`] when `out` refuses a write, after which nothing more is written to
/// it.
pub fn decode_string_value<W>(spelling: &[u8], out: &mut W) -> Result<(), StringValueError>
where
  W: fmt::Write + ?Sized,
{
  // The checking walk: it meets every refusal of the spelling before a byte reaches `out`.
  string_value_len(spelling)?;
  string_value_pieces(spelling, |piece| out.write_str(piece))
}

/// Appends the value a `StringValue` spelling denotes to a `String`, reserving its length first.
///
/// [`decode_string_value`] for the writer that can be told how much is coming. The spelling is
/// measured with [`string_value_len`] before a byte is written, `out` reserves that many more
/// bytes with [`String::reserve`], and the walk copies the value in: one allocation at most, and
/// none when `out` already has the room. The generic door cannot say how much is coming, so a
/// `String` handed to it grows as the pieces arrive, and the last piece of a long value can
/// reallocate it to twice the room the value needs.
///
/// The reservation is amortized rather than exact, which is what keeps a reused `String` cheap. On
/// an empty `String` with no room, [`String::reserve`] allocates the length asked for and no more
/// (`String` allocates at least 8 bytes, so a value shorter than that gets 8), so a one-shot decode
/// takes one allocation and never doubles. A scratch `String` cleared and handed back for the next
/// value grows geometrically, so a run of increasingly long values reallocates it a few times; an
/// exact reservation would reallocate it for every value longer than the one before.
///
/// # Errors
///
/// The spelling's refusals, as [`string_value_pieces`] gives them, with nothing appended and
/// nothing reserved. Never [`StringValueError::Sink`]: a `String` takes every piece.
pub fn decode_string_value_to_string(
  spelling: &[u8],
  out: &mut String,
) -> Result<(), StringValueError> {
  let len = string_value_len(spelling)?;
  out.reserve(len);
  // The measuring walk accepted the spelling, and a `String` takes every piece, so this walk
  // appends exactly `len` bytes and answers `Ok`.
  string_value_pieces(spelling, |piece| {
    out.push_str(piece);
    Ok(())
  })
}

/// Where a spelling's content lies between its delimiters, and whether they are a block string's.
///
/// The delimiters are ASCII quotes, so both ends of the range fall on character boundaries of a
/// spelling that is text: the text door cuts its content out with nothing to check.
fn delimited(spelling: &[u8]) -> Result<(Range<usize>, bool), StringValueError> {
  match spelling {
    [b'"', b'"', b'"', .., b'"', b'"', b'"'] => Ok((3..spelling.len() - 3, true)),
    // `"""` opens a block string and nothing else, so a spelling that starts with one and does not
    // end with one is no string at all rather than an inline one holding quotes.
    [b'"', b'"', b'"', ..] => Err(StringValueError::Unquoted),
    [b'"', .., b'"'] => Ok((1..spelling.len() - 1, false)),
    _ => Err(StringValueError::Unquoted),
  }
}

/// The walk behind both piece doors, over the content between the delimiters: the inline or the
/// block reading hands the value to `piece`, which can refuse a piece.
///
/// A refused piece stops the walk with [`StringValueError::Sink`].
fn walk<F>(content: &str, block: bool, piece: &mut F) -> Result<(), StringValueError>
where
  F: FnMut(&str) -> fmt::Result,
{
  if block {
    block_value(content, piece).map_err(|fmt::Error| StringValueError::Sink)
  } else {
    inline_value(content, Invalid::Refuse, piece)
  }
}

/// What the inline walk makes of a backslash that begins no escape draft §2.9.1 defines.
#[derive(Clone, Copy)]
pub(crate) enum Invalid {
  /// The spelling is refused, with [`StringValueError::InvalidEscape`], once the run before the
  /// backslash is handed out: the decoder's answer, and through [`string_value_pieces_from_str`]
  /// the JSON writer's.
  Refuse,
  /// The backslash is content, and the walk reads on from the byte after it: the `Cow`
  /// conversion's answer. That conversion runs on a literal the lexer already accepted, so it is
  /// allowed neither a panic nor a refusal. The lexer hands it no such backslash; only a carrier
  /// built inside this crate, past the lexer, can hold one.
  CopyThrough,
}

/// An inline string's content, its escapes applied, handed to `piece` a run or a character at a
/// time.
///
/// `invalid` says what a backslash that begins no escape is. A piece `piece` refuses stops the walk
/// with [`StringValueError::Sink`], and nothing more is handed to it.
pub(crate) fn inline_value<F>(
  content: &str,
  invalid: Invalid,
  piece: &mut F,
) -> Result<(), StringValueError>
where
  F: FnMut(&str) -> fmt::Result,
{
  let bytes = content.as_bytes();
  // The run not yet handed out starts at `copied`, and the next backslash is looked for from
  // `from`. The two part only past a backslash copied through, which stays in the run.
  let mut copied = 0;
  let mut from = 0;
  // `str::find` with a `char` takes the memchr route. Both offsets are always character
  // boundaries: the start, or just past a backslash or an escape, which are ASCII to their last
  // byte.
  while let Some(offset) = content[from..].find('\\') {
    let slash = from + offset;
    let read = escape(&bytes[slash + 1..]);
    if read.is_none() && matches!(invalid, Invalid::CopyThrough) {
      from = slash + 1;
      continue;
    }
    hand_out(piece, &content[copied..slash])?;
    // `+ 1` for the opening quote, so the offset names the backslash in the spelling.
    let Escape { ch, len } = read.ok_or(StringValueError::InvalidEscape(slash + 1))?;
    hand_out(piece, ch.encode_utf8(&mut [0u8; 4]))?;
    copied = slash + 1 + len;
    from = copied;
  }
  hand_out(piece, &content[copied..])
}

/// Hands `text` to `piece` unless it is empty, which no piece is, and answers a refusal as
/// [`StringValueError::Sink`].
fn hand_out<F>(piece: &mut F, text: &str) -> Result<(), StringValueError>
where
  F: FnMut(&str) -> fmt::Result,
{
  if text.is_empty() {
    return Ok(());
  }
  piece(text).map_err(|fmt::Error| StringValueError::Sink)
}

/// A block string's content, as draft §2.9.4's `BlockStringValue()` reads it.
///
/// Two walks over the lines: [`BlockLines::of`] finds which of them are the value and how much
/// indentation they share, and [`BlockLines::write`] hands them out.
///
/// A piece `piece` refuses stops the walk, and nothing more is handed to it.
fn block_value<F>(content: &str, piece: &mut F) -> fmt::Result
where
  F: FnMut(&str) -> fmt::Result,
{
  BlockLines::of(content.as_bytes()).write(content, piece)
}

/// What draft §2.9.4's `BlockStringValue()` makes of the lines of a block string's content.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub(crate) struct BlockLines {
  /// How many lines there are.
  total: usize,
  /// The first and the last line that is not blank, or `None` where every line is: steps 5 and 6
  /// take the blank ones off both ends.
  kept: Option<(usize, usize)>,
  /// The indentation of every line but the first, blank ones aside: step 4 takes it off.
  common: usize,
  /// Bounds the value's length from above; see [`capacity`](Self::capacity).
  capacity: usize,
}

impl BlockLines {
  /// Reads the lines of `content`, what stands between the delimiters.
  pub(crate) fn of(content: &[u8]) -> Self {
    let mut total = 0;
    let mut kept: Option<(usize, usize)> = None;
    let mut common: Option<usize> = None;
    // The bytes of the lines up to the last one that is not blank, and those of the blank ones
    // behind it, which count once another line follows that is not blank.
    let mut bytes = 0;
    let mut behind = 0;
    // How many lines set the common indentation, each of which loses it.
    let mut indented = 0;
    for (index, line) in Lines::new(content).enumerate() {
      total += 1;
      let line = &content[line];
      let width = indent(line);
      if width == line.len() {
        if kept.is_some() {
          behind += width;
        }
        continue;
      }
      kept = Some((kept.map_or(index, |(first, _)| first), index));
      bytes += behind + line.len();
      behind = 0;
      if index > 0 {
        indented += 1;
        common = Some(common.map_or(width, |common| common.min(width)));
      }
    }
    let common = common.unwrap_or(0);
    let feeds = kept.map_or(0, |(first, last)| last - first);
    Self {
      total,
      kept,
      common,
      capacity: (bytes + feeds).saturating_sub(common.saturating_mul(indented)),
    }
  }

  /// How many lines there are. Content without a line terminator is one line, and a terminator at
  /// the end opens one more.
  pub(crate) const fn total(&self) -> usize {
    self.total
  }

  /// How many blank lines come first, or all of them where no line is anything else.
  pub(crate) const fn leading(&self) -> usize {
    match self.kept {
      Some((first, _)) => first,
      None => self.total,
    }
  }

  /// How many blank lines come last, or all of them where no line is anything else.
  pub(crate) const fn trailing(&self) -> usize {
    match self.kept {
      Some((_, last)) => self.total - 1 - last,
      None => self.total,
    }
  }

  /// The indentation, in spaces and tabs, that every line but the first loses.
  pub(crate) const fn common(&self) -> usize {
    self.common
  }

  /// How long the value is at most.
  ///
  /// Two things make it shorter, and are not taken off here: the backslash of each escaped `"""`,
  /// and what a blank line that is kept loses to the common indentation.
  pub(crate) const fn capacity(&self) -> usize {
    self.capacity
  }

  /// Hands out the value of `content`, whose lines these are.
  ///
  /// Every byte the algorithm removes is a space, a tab or a line terminator, so a cut never lands
  /// inside a character. A piece `piece` refuses stops the walk, and nothing more is handed to it.
  pub(crate) fn write<F>(&self, content: &str, piece: &mut F) -> fmt::Result
  where
    F: FnMut(&str) -> fmt::Result,
  {
    // Every line blank: steps 5 and 6 remove them all, and the value is empty.
    let Some((first, last)) = self.kept else {
      return Ok(());
    };
    for (index, line) in Lines::new(content.as_bytes())
      .enumerate()
      .take(last + 1)
      .skip(first)
    {
      if index > first {
        piece("\n")?;
      }
      let line = &content[line];
      // Step 4 exempts the first line of the raw split, and that line only: not a blank line, and
      // not the first line steps 5 and 6 leave, which is a different line whenever the block opens
      // with a terminator. A blank line shorter than the common indentation loses all of it.
      let line = if index == 0 {
        line
      } else {
        &line[indent(line.as_bytes()).min(self.common)..]
      };
      unescape_triple_quotes(line, piece)?;
    }
    Ok(())
  }
}

/// Is `content`, which holds no escape, its own value: does draft §2.9.4's `BlockStringValue()`
/// leave it as it is?
///
/// It does where neither the first line nor the last is blank, every terminator is a line feed, and,
/// where there is more than one line, one behind the first is neither blank nor indented. The lexers
/// ask it of each block string. Most are answered by the first byte, since their text begins on a
/// line of its own, and most others are one line.
pub(crate) fn is_block_value(content: &[u8]) -> bool {
  /// Is the line blank that `bytes` begin with, from either of its ends?
  fn is_blank<'a>(bytes: impl Iterator<Item = &'a u8>) -> bool {
    bytes
      .copied()
      .find(|byte| !matches!(byte, b' ' | b'\t'))
      .is_none_or(|byte| matches!(byte, b'\n' | b'\r'))
  }

  if content.is_empty() {
    return true;
  }
  if is_blank(content.iter()) || is_blank(content.iter().rev()) {
    return false;
  }
  let mut rest = content;
  let mut one_line = true;
  let mut flush = false;
  while let Some(end) = line_end(rest) {
    if rest[end] == b'\r' {
      return false;
    }
    one_line = false;
    rest = &rest[end + 1..];
    flush |= rest
      .first()
      .is_some_and(|byte| !matches!(byte, b' ' | b'\t' | b'\n' | b'\r'));
  }
  one_line || flush
}

/// The leading spaces and tabs of a line — draft §2.9.4's `WhiteSpace`, both one byte.
fn indent(line: &[u8]) -> usize {
  line
    .iter()
    .take_while(|&&byte| byte == b' ' || byte == b'\t')
    .count()
}

/// Where the first line terminator of `text` begins.
#[inline]
fn line_end(text: &[u8]) -> Option<usize> {
  memspan::skip::skip_until(text, *b"\n\r")
}

/// One block line, with §2.9.5's only escape read: `\"""` is `"""`.
fn unescape_triple_quotes<F>(line: &str, piece: &mut F) -> fmt::Result
where
  F: FnMut(&str) -> fmt::Result,
{
  let mut rest = line;
  while let Some(at) = rest.find("\\\"\"\"") {
    if at > 0 {
      piece(&rest[..at])?;
    }
    piece("\"\"\"")?;
    rest = &rest[at + 4..];
  }
  if !rest.is_empty() {
    piece(rest)?;
  }
  Ok(())
}

/// Where the lines of a block string's content are, split on draft §2.9.4's `LineTerminator`s:
/// `\r\n`, `\n` and `\r`.
///
/// An empty content is one empty line, and a trailing terminator opens one more — the split the
/// algorithm's steps are written against. A terminator is ASCII, so in a text each line begins and
/// ends at a character's border.
struct Lines<'a> {
  content: &'a [u8],
  /// Where the next line begins, and `None` behind the last one.
  next: Option<usize>,
}

impl<'a> Lines<'a> {
  fn new(content: &'a [u8]) -> Self {
    Self {
      content,
      next: Some(0),
    }
  }
}

impl Iterator for Lines<'_> {
  type Item = Range<usize>;

  fn next(&mut self) -> Option<Range<usize>> {
    let start = self.next?;
    let Some(len) = line_end(&self.content[start..]) else {
      self.next = None;
      return Some(start..self.content.len());
    };
    let end = start + len;
    let terminator = if self.content[end..].starts_with(b"\r\n") {
      2
    } else {
      1
    };
    self.next = Some(end + terminator);
    Some(start..end)
  }
}

#[cfg(test)]
mod tests;
