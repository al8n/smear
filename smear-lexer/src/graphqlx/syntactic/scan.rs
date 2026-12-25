//! The GraphQLx syntactic lexer as a function of source, place and state.
//!
//! One table says what a byte can be, so names and most marks take one lookup and no call. What is
//! rarer is read out of line. The state is asked once, at the start, whether a `const { … }` block
//! is open: outside of one nothing else is asked of it but the ceiling, behind a bracket that
//! opens.

use core::ops::ControlFlow;

use tokora::{ReadFrontier, SimpleSpan, state::RecursionLimitExceeded, utils::CharLen};

use crate::{
  error::{BadStateError, UnterminatedSpreadOperatorError},
  graphqlx::{
    LitChar, LitFloat, LitInt, LitPrefixedStr, StrPrefix,
    error::{self, LexerError, LexerErrorData, LexerErrors, TouchedLiteral},
  },
  simd::{NumberKind, scan_number},
  string_lexer::{
    DelegatedRefusal,
    byte_str::{ByteStr, ByteStrBody},
    char_literal::{CharBody, CharLiteral},
  },
  text::{
    self, BLANK, BYTE_ORDER_MARK, CLOSES, MARK, NAME, NAME_START, OPENS, Text, class_of,
    number_frontier, plain_integer, run_end,
  },
};
use tokora::{Aside, Scan};

use super::{
  SyntacticLexer, SyntacticState, SyntacticToken, SyntacticTokenKind as Kind,
  dot_begins_a_fraction, number::NumberUnit, unlikely,
};

/// What a byte can be: one lookup decides where a scan goes. A `<`, a `>`, a `:` and a `=` are no
/// [`MARK`], since each may be the first of two bytes.
static CLASSES: [u8; 256] = {
  let mut classes = [0; 256];
  let mut byte = 0;
  while byte < 256 {
    classes[byte] = match byte as u8 {
      b'!' | b'$' | b'%' | b'&' | b'*' | b'+' | b'/' | b'@' | b'^' | b'|' | b'~' => MARK,
      b'(' | b'[' | b'{' => MARK | OPENS,
      b')' | b']' | b'}' => MARK | CLOSES,
      byte => class_of(byte),
    };
    byte += 1;
  }
  classes
};

/// The kind of each byte that is a [`MARK`]. The others stand for nothing.
static MARKS: [Kind; 256] = {
  let mut marks = [Kind::Bang; 256];
  marks[b'$' as usize] = Kind::Dollar;
  marks[b'%' as usize] = Kind::Percent;
  marks[b'&' as usize] = Kind::Ampersand;
  marks[b'(' as usize] = Kind::LParen;
  marks[b')' as usize] = Kind::RParen;
  marks[b'*' as usize] = Kind::Asterisk;
  marks[b'+' as usize] = Kind::Plus;
  marks[b'/' as usize] = Kind::Slash;
  marks[b'@' as usize] = Kind::At;
  marks[b'[' as usize] = Kind::LBracket;
  marks[b']' as usize] = Kind::RBracket;
  marks[b'^' as usize] = Kind::Caret;
  marks[b'{' as usize] = Kind::LBrace;
  marks[b'|' as usize] = Kind::Pipe;
  marks[b'}' as usize] = Kind::RBrace;
  marks[b'~' as usize] = Kind::Tilde;
  marks
};

type Errors<Char> = LexerErrors<Char, RecursionLimitExceeded>;

/// Where a scan of `S` leaves a literal that is more than a kind and a text, or why it refused one.
type Out<'inp, S> =
  Aside<SyntacticToken<<S as Text<'inp>>::Piece>, Errors<<S as Text<'inp>>::Unit>>;

/// The lexer as a function: names and marks by one table, and all else out of line.
///
/// A literal that says more than its kind and its text is left aside: a string, a character, and a
/// number that is not decimal. A bracket that opens more levels than the state allows stops the
/// parse in front of it, and so does the next token where a caller handed in a state that is
/// already past its ceiling.
///
/// The lexer enters and leaves no `const { … }` block by what it reads: its parser does, through
/// the state.
impl<'inp, S> tokora::Lexer<'inp> for SyntacticLexer<'inp, S>
where
  S: Text<'inp, Unit: NumberUnit + CharBody + ByteStrBody> + ?Sized,
{
  type Offset = usize;
  type Source = S;
  type Token = SyntacticToken<S::Slice<'inp>>;
  type State = SyntacticState;
  type Scratch = ();
  type Span = SimpleSpan;

  #[inline(always)]
  fn scan(
    src: &'inp S,
    at: usize,
    state: &mut SyntacticState,
    out: &mut Aside<Self::Token, tokora::LexErrorOf<'inp, Self>>,
    (): &mut (),
  ) -> Scan<Kind> {
    if unlikely(!state.plain()) {
      return scan_special(src, at, state, out);
    }
    scan_body::<S, true>(src, at, state, out)
  }

  #[inline(always)]
  fn token(kind: Kind, text: S::Slice<'inp>) -> SyntacticToken<S::Slice<'inp>> {
    match kind {
      Kind::Identifier => SyntacticToken::Identifier(text),
      Kind::Int => SyntacticToken::LitInt(LitInt::Decimal(text)),
      Kind::Float => SyntacticToken::LitFloat(LitFloat::Decimal(text)),
      Kind::Dollar => SyntacticToken::Dollar,
      Kind::FatArrow => SyntacticToken::FatArrow,
      Kind::LAngle => SyntacticToken::LAngle,
      Kind::RAngle => SyntacticToken::RAngle,
      Kind::LParen => SyntacticToken::LParen,
      Kind::RParen => SyntacticToken::RParen,
      Kind::Spread => SyntacticToken::Spread,
      Kind::Colon => SyntacticToken::Colon,
      Kind::Equal => SyntacticToken::Equal,
      Kind::Asterisk => SyntacticToken::Asterisk,
      Kind::At => SyntacticToken::At,
      Kind::LBracket => SyntacticToken::LBracket,
      Kind::RBracket => SyntacticToken::RBracket,
      Kind::LBrace => SyntacticToken::LBrace,
      Kind::RBrace => SyntacticToken::RBrace,
      Kind::Pipe => SyntacticToken::Pipe,
      Kind::Bang => SyntacticToken::Bang,
      Kind::Ampersand => SyntacticToken::Ampersand,
      Kind::Plus => SyntacticToken::Plus,
      Kind::Minus => SyntacticToken::Minus,
      Kind::PathSeparator => SyntacticToken::PathSeparator,
      Kind::Tilde => SyntacticToken::Tilde,
      Kind::DotDot => SyntacticToken::DotDot,
      Kind::Caret => SyntacticToken::Caret,
      Kind::Slash => SyntacticToken::Slash,
      Kind::Percent => SyntacticToken::Percent,
      Kind::Shl => SyntacticToken::Shl,
      Kind::Shr => SyntacticToken::Shr,
      Kind::Separator => SyntacticToken::Separator,
      Kind::InlineString | Kind::BlockString | Kind::Char | Kind::PrefixedString => {
        unreachable!("a scan leaves this literal aside")
      }
    }
  }
}

/// [`scan_body`] inside a `const { … }` block, and where the state is past its ceiling.
#[inline(never)]
fn scan_special<'inp, S>(
  src: &'inp S,
  at: usize,
  state: &mut SyntacticState,
  out: &mut Out<'inp, S>,
) -> Scan<Kind>
where
  S: Text<'inp, Unit: NumberUnit + CharBody + ByteStrBody> + ?Sized,
{
  scan_body::<S, false>(src, at, state, out)
}

/// One item from `at` on.
///
/// `PLAIN` says that no block is open and the brackets open are within the ceiling, so nothing is
/// asked of the state but the ceiling, behind a bracket that opens. The other instance asks whether
/// a block is open at each place that a block lexes otherwise: a comma, `-`, `<`, `>`, the braces,
/// and a name touching a quote.
#[inline(always)]
fn scan_body<'inp, S, const PLAIN: bool>(
  src: &'inp S,
  mut at: usize,
  state: &mut SyntacticState,
  out: &mut Out<'inp, S>,
) -> Scan<Kind>
where
  S: Text<'inp, Unit: NumberUnit + CharBody + ByteStrBody> + ?Sized,
{
  let bytes = src.octets();
  let in_block = !PLAIN && state.in_const_block();
  // Inside a block with no `<` open a comma is a token.
  let separates = in_block && state.open_angles() == 0;
  let mark = |kind, start, len| Scan::Token {
    kind,
    start,
    end: start + len,
  };
  loop {
    let (byte, class) = loop {
      let Some(&byte) = bytes.get(at) else {
        return Scan::End { at };
      };
      let class = CLASSES[byte as usize];
      if class & BLANK == 0 {
        break (byte, class);
      }
      if !PLAIN && separates && byte == b',' {
        return mark(Kind::Separator, at, 1);
      }
      at += 1;
    };
    if !PLAIN
      && !matches!(byte, b'#' | 0xEF)
      && let Err(limit) = state.check()
    {
      return out.halt(limit.into(), at, at);
    }
    if class & NAME_START != 0 {
      let end = run_end(&CLASSES, bytes, at, NAME);
      if in_block && matches!(bytes.get(end), Some(b'"' | b'\'')) {
        return prefixed(src, at, end, out);
      }
      return Scan::Token {
        kind: Kind::Identifier,
        start: at,
        end,
      };
    }
    if class & MARK != 0 {
      if class & (OPENS | CLOSES) != 0 {
        // A brace clears the count of open `<`.
        if in_block && matches!(byte, b'{' | b'}') {
          state.clear_angles();
        }
        if class & OPENS != 0 {
          state.increase_depth();
          if let Err(limit) = state.check() {
            return out.halt(refused_level::<S>(at, limit), at, at + 1);
          }
        } else {
          state.decrease_depth();
        }
      }
      return mark(MARKS[byte as usize], at, 1);
    }
    let next = bytes.get(at + 1);
    match byte {
      b':' if next == Some(&b':') => return mark(Kind::PathSeparator, at, 2),
      b':' => return mark(Kind::Colon, at, 1),
      b'=' if next == Some(&b'>') => return mark(Kind::FatArrow, at, 2),
      b'=' => return mark(Kind::Equal, at, 1),
      // `<<` is one token wherever it stands, and a shift opens nothing.
      b'<' if next == Some(&b'<') => return mark(Kind::Shl, at, 2),
      b'<' => {
        if in_block {
          state.open_angle();
        }
        state.increase_depth();
        if let Err(limit) = state.check() {
          return out.halt(refused_level::<S>(at, limit), at, at + 1);
        }
        return mark(Kind::LAngle, at, 1);
      }
      b'>' => {
        if in_block {
          // With no `<` open `>>` is a shift, which closes nothing.
          if state.open_angles() != 0 {
            state.close_angle();
          } else if next == Some(&b'>') {
            return mark(Kind::Shr, at, 2);
          }
        }
        state.decrease_depth();
        return mark(Kind::RAngle, at, 1);
      }
      // Inside a block no number carries a sign.
      b'-' if in_block => return mark(Kind::Minus, at, 1),
      b'1'..=b'9' => {
        if let Some(end) = plain_integer(&CLASSES, bytes, at) {
          return Scan::Token {
            kind: Kind::Int,
            start: at,
            end,
          };
        }
      }
      _ => {}
    }
    match scan_rare(src, at, byte, in_block, out) {
      ControlFlow::Continue(next) => at = next,
      ControlFlow::Break(scan) => return scan,
    }
  }
}

/// Reads what begins at `at` with `byte` and is neither a name, nor a mark but for the dotted ones,
/// nor a plain integer. It breaks with an item, and goes on at a place behind a text that is none.
#[inline(never)]
fn scan_rare<'inp, S>(
  src: &'inp S,
  at: usize,
  byte: u8,
  in_block: bool,
  out: &mut Out<'inp, S>,
) -> ControlFlow<Scan<Kind>, usize>
where
  S: Text<'inp, Unit: NumberUnit + CharBody + ByteStrBody> + ?Sized,
{
  let bytes = src.octets();
  let item = |kind, end| Scan::Token {
    kind,
    start: at,
    end,
  };
  ControlFlow::Break(match byte {
    b'#' => match text::comment_end(src, at) {
      Ok(end) => return ControlFlow::Continue(end),
      Err(comment) => {
        let (errors, end) = comment.refuse(src, |sequences| Errors::ill_formed_comment(sequences));
        out.error(errors, at, end)
      }
    },
    b'"' if text::begins_block(bytes, at) => match text::block_string(src, at) {
      Ok((literal, end)) => {
        out.token(SyntacticToken::LitBlockStr(literal));
        item(Kind::BlockString, end)
      }
      Err(refusal) => refused_string::<S>(refusal, at, out),
    },
    b'"' => match text::inline_string(src, at) {
      Ok((literal, end)) => {
        out.token(SyntacticToken::LitInlineStr(literal));
        item(Kind::InlineString, end)
      }
      Err(refusal) => refused_string::<S>(refusal, at, out),
    },
    b'\'' => {
      let CharLiteral { len, read } = S::Unit::read_char_literal(&bytes[at + 1..], at);
      let end = at + len;
      match read {
        Ok(value) => {
          out.token(SyntacticToken::LitChar(LitChar::new(
            src.piece(at, end),
            value,
          )));
          item(Kind::Char, end)
        }
        Err(refusal) => out.error(
          error::char_refusal(refusal, SimpleSpan::new(at, end)),
          at,
          end,
        ),
      }
    }
    b'0'..=b'9' | b'-' => match scan_number(&bytes[at..]) {
      Some(number) => item(
        match number.kind {
          NumberKind::Int => Kind::Int,
          NumberKind::Float => Kind::Float,
        },
        at + number.len,
      ),
      None => rare_number(src, at, in_block, out),
    },
    // The longest match: `...` is the spread, `..` the parent module's sigil, and `.5`, `._5` and
    // `.ap1` are floats without their integer.
    b'.' if bytes[at..].starts_with(b"...") => item(Kind::Spread, at + 3),
    b'.' if bytes[at..].starts_with(b"..") => item(Kind::DotDot, at + 2),
    b'.' if dot_begins_a_fraction(&bytes[at..]) => rare_number(src, at, in_block, out),
    b'.' => {
      let (span, end) = (SimpleSpan::new(at, at + 1), at + 1);
      out
        .error(Errors::unterminated_spread_operator(span), at, end)
        .looked(number_frontier(bytes, at, end))
    }
    0xEF if bytes[at..].starts_with(BYTE_ORDER_MARK) => {
      return ControlFlow::Continue(at + BYTE_ORDER_MARK.len());
    }
    _ => unknown(src, at, byte, out),
  })
}

/// Reads the number or the `-` at `at` with the grammar of all of them, where the quick scan saw
/// something that is not a clean decimal.
#[inline(never)]
fn rare_number<'inp, S>(
  src: &'inp S,
  at: usize,
  in_block: bool,
  out: &mut Out<'inp, S>,
) -> Scan<Kind>
where
  S: Text<'inp, Unit: NumberUnit> + ?Sized,
{
  let (scan, end) = match S::Unit::read_number(src.text(), at, in_block) {
    Ok((number, end)) => {
      out.token(number.into_syntactic_token(src.piece(at, end)));
      let kind = number.kind();
      let start = at;
      (Scan::Token { kind, start, end }, end)
    }
    Err((errors, span)) => (out.error(errors, span.start(), span.end()), span.end()),
  };
  scan.looked(number_frontier(src.octets(), at, end))
}

/// A name touching a quote inside a block: one item over the name, from `at` to `quote`, and the
/// literal behind it. `b` or `i` before a string makes a prefixed string, and any other name before
/// a string, or any name before a character, is a reserved prefix, whose refusal holds the
/// literal's own errors behind its own.
#[cold]
#[inline(never)]
fn prefixed<'inp, S>(src: &'inp S, at: usize, quote: usize, out: &mut Out<'inp, S>) -> Scan<Kind>
where
  S: Text<'inp, Unit: CharBody + ByteStrBody> + ?Sized,
{
  let bytes = src.octets();
  let prefix = match &bytes[at..quote] {
    b"b" => Some(StrPrefix::Bytes),
    b"i" => Some(StrPrefix::Id),
    _ => None,
  };
  let character = bytes[quote] == b'\'';
  let block = !character && text::begins_block(bytes, quote);

  // Where the literal ends, and its refusal when it is refused.
  let (end, refused) = if character {
    let CharLiteral { len, read } = S::Unit::read_char_literal(&bytes[quote + 1..], quote);
    (quote + len, read.err().map(TouchedLiteral::Char))
  } else if prefix == Some(StrPrefix::Bytes) && !block {
    let ByteStr { len, read } = S::Unit::read_byte_str(&bytes[quote + 1..], quote);
    (quote + len, read.err().map(TouchedLiteral::String))
  } else {
    match text::string_end(src, quote, block) {
      Ok(end) => (end, None),
      Err(DelegatedRefusal { errors, end }) => (end, Some(TouchedLiteral::String(errors))),
    }
  };

  match (prefix, character, refused) {
    (Some(prefix), false, None) => {
      let literal = LitPrefixedStr::new(prefix, block, src.piece(quote, end));
      out.token(SyntacticToken::LitPrefixedStr(literal));
      Scan::Token {
        kind: Kind::PrefixedString,
        start: at,
        end,
      }
    }
    (prefix, character, refused) => out.error(
      error::prefixed_refusal(
        SimpleSpan::new(at, end),
        prefix.is_none() || character,
        refused,
      ),
      at,
      end,
    ),
  }
}

/// Refuses the string literal at `at` with every error it holds.
#[cold]
#[inline(never)]
fn refused_string<'inp, S>(
  DelegatedRefusal { errors, end }: DelegatedRefusal<S::Unit>,
  at: usize,
  out: &mut Out<'inp, S>,
) -> Scan<Kind>
where
  S: Text<'inp> + ?Sized,
{
  let error = LexerError::new(SimpleSpan::new(at, end), LexerErrorData::String(errors));
  out.error(error.into(), at, end)
}

/// Refuses the character at `at`, whose first byte is `byte`: no token begins with it.
#[cold]
#[inline(never)]
fn unknown<'inp, S>(src: &'inp S, at: usize, byte: u8, out: &mut Out<'inp, S>) -> Scan<Kind>
where
  S: Text<'inp> + ?Sized,
{
  let character = src.unit(at);
  let end = at + character.char_len();
  let error = LexerError::unknown_char(SimpleSpan::new(at, end), character, at);
  let scan = out.error(error.into(), at, end);
  if byte == BYTE_ORDER_MARK[0] {
    // It took two bytes more to see that this is no byte order mark.
    return scan.looked(ReadFrontier::ReadTo(at + BYTE_ORDER_MARK.len() - 1));
  }
  scan
}

/// The refusal of the bracket at `at`, which opens one level more than `limit` allows.
#[cold]
#[inline(never)]
fn refused_level<'inp, S>(at: usize, limit: RecursionLimitExceeded) -> Errors<S::Unit>
where
  S: Text<'inp> + ?Sized,
{
  Errors::bad_state(SimpleSpan::new(at, at + 1), limit)
}
