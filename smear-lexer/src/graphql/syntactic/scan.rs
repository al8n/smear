//! The GraphQL syntactic lexer as a function of source, place and state.
//!
//! One table says what a byte can be, so the tokens that a document is made of, its names and its
//! marks, take one lookup and no call. What is rarer is read out of line: comments, literals but
//! for the plain integer, and whatever is refused.

use core::ops::ControlFlow;

use tokora::{ReadFrontier, SimpleSpan, state::RecursionLimitExceeded, utils::CharLen};

use crate::{
  error::{BadStateError, UnterminatedSpreadOperatorError},
  graphql::error::{LexerError, LexerErrorData, LexerErrors},
  limits::SyntacticLimits,
  simd::{NumberKind, scan_number},
  string_lexer::DelegatedRefusal,
  text::{
    self, BLANK, BYTE_ORDER_MARK, CLOSES, DIGIT, MARK, NAME, NAME_START, OPENS, Text, class_of,
    number_frontier, plain_integer, run_end,
  },
};
use tokora::{Aside, Scan};

use super::{SyntacticLexer, SyntacticToken, SyntacticTokenKind as Kind, number::NumberUnit};

/// What a byte can be: one lookup decides where a scan goes.
static CLASSES: [u8; 256] = {
  let mut classes = [0; 256];
  let mut byte = 0;
  while byte < 256 {
    classes[byte] = match byte as u8 {
      b'!' | b'$' | b'&' | b':' | b'=' | b'@' | b'|' => MARK,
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
  marks[b'&' as usize] = Kind::Ampersand;
  marks[b'(' as usize] = Kind::LParen;
  marks[b')' as usize] = Kind::RParen;
  marks[b':' as usize] = Kind::Colon;
  marks[b'=' as usize] = Kind::Equal;
  marks[b'@' as usize] = Kind::At;
  marks[b'[' as usize] = Kind::LBracket;
  marks[b']' as usize] = Kind::RBracket;
  marks[b'{' as usize] = Kind::LBrace;
  marks[b'|' as usize] = Kind::Pipe;
  marks[b'}' as usize] = Kind::RBrace;
  marks
};

type Errors<Char> = LexerErrors<Char, RecursionLimitExceeded>;

/// Where a scan of `S` leaves a string literal, or why it refused a text.
type Out<'inp, S> =
  Aside<SyntacticToken<<S as Text<'inp>>::Piece>, Errors<<S as Text<'inp>>::Unit>>;

/// The lexer as a function: names and marks by one table, and all else out of line.
///
/// A string literal is left aside, since its token says more than its kind and its text. A bracket
/// that opens more levels than the state allows stops the parse in front of it, and so does the
/// next token where a caller handed in a state that is already past its ceiling.
impl<'inp, S> tokora::Lexer<'inp> for SyntacticLexer<'inp, S>
where
  S: Text<'inp, Unit: NumberUnit> + ?Sized,
{
  type Offset = usize;
  type Source = S;
  type Token = SyntacticToken<S::Slice<'inp>>;
  type State = SyntacticLimits;
  type Scratch = ();
  type Span = SimpleSpan;

  #[inline(always)]
  fn scan(
    src: &'inp S,
    mut at: usize,
    state: &mut SyntacticLimits,
    out: &mut Aside<Self::Token, tokora::LexErrorOf<'inp, Self>>,
    (): &mut (),
  ) -> Scan<Kind> {
    let bytes = src.octets();
    loop {
      let (byte, class) = loop {
        let Some(&byte) = bytes.get(at) else {
          return Scan::End { at };
        };
        let class = CLASSES[byte as usize];
        if class & BLANK == 0 {
          break (byte, class);
        }
        at += 1;
      };
      // Past its ceiling a state is only where a caller handed in such a one: the bracket that would
      // lead there is refused below, and with it the step that it took.
      if let Err(limit) = state.check()
        && !matches!(byte, b'#' | 0xEF)
      {
        return out.halt(past_ceiling::<S>(limit), at, at);
      }
      if class & NAME_START != 0 {
        return Scan::Token {
          kind: Kind::Identifier,
          start: at,
          end: run_end(&CLASSES, bytes, at, NAME),
        };
      }
      if class & MARK != 0 {
        if class & (OPENS | CLOSES) != 0 {
          if class & OPENS != 0 {
            state.increase();
            if let Err(limit) = state.check() {
              return out.halt(refused_level::<S>(at, limit), at, at + 1);
            }
          } else {
            state.decrease();
          }
        }
        return Scan::Token {
          kind: MARKS[byte as usize],
          start: at,
          end: at + 1,
        };
      }
      if class & DIGIT != 0
        && byte != b'0'
        && let Some(end) = plain_integer(&CLASSES, bytes, at)
      {
        return Scan::Token {
          kind: Kind::Int,
          start: at,
          end,
        };
      }
      if byte == b'.' && bytes[at..].starts_with(b"...") {
        return Scan::Token {
          kind: Kind::Spread,
          start: at,
          end: at + 3,
        };
      }
      match scan_rare(src, at, byte, out) {
        ControlFlow::Continue(next) => at = next,
        ControlFlow::Break(scan) => return scan,
      }
    }
  }

  #[inline(always)]
  fn token(kind: Kind, text: S::Slice<'inp>) -> SyntacticToken<S::Slice<'inp>> {
    match kind {
      Kind::Identifier => SyntacticToken::Identifier(text),
      Kind::Int => SyntacticToken::LitInt(text),
      Kind::Float => SyntacticToken::LitFloat(text),
      Kind::Dollar => SyntacticToken::Dollar,
      Kind::LParen => SyntacticToken::LParen,
      Kind::RParen => SyntacticToken::RParen,
      Kind::Spread => SyntacticToken::Spread,
      Kind::Colon => SyntacticToken::Colon,
      Kind::Equal => SyntacticToken::Equal,
      Kind::At => SyntacticToken::At,
      Kind::LBracket => SyntacticToken::LBracket,
      Kind::RBracket => SyntacticToken::RBracket,
      Kind::LBrace => SyntacticToken::LBrace,
      Kind::RBrace => SyntacticToken::RBrace,
      Kind::Pipe => SyntacticToken::Pipe,
      Kind::Bang => SyntacticToken::Bang,
      Kind::Ampersand => SyntacticToken::Ampersand,
      Kind::InlineString | Kind::BlockString => {
        unreachable!("a scan leaves a string literal aside")
      }
    }
  }
}

/// Reads what begins at `at` with `byte` and is neither a name, nor a mark, nor a plain integer,
/// nor a spread. It breaks with an item, and goes on at a place behind a text that is none.
#[inline(never)]
fn scan_rare<'inp, S>(
  src: &'inp S,
  at: usize,
  byte: u8,
  out: &mut Out<'inp, S>,
) -> ControlFlow<Scan<Kind>, usize>
where
  S: Text<'inp, Unit: NumberUnit> + ?Sized,
{
  let bytes = src.octets();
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
        Scan::Token {
          kind: Kind::BlockString,
          start: at,
          end,
        }
      }
      Err(refusal) => refused_string::<S>(refusal, at, out),
    },
    b'"' => match text::inline_string(src, at) {
      Ok((literal, end)) => {
        out.token(SyntacticToken::LitInlineStr(literal));
        Scan::Token {
          kind: Kind::InlineString,
          start: at,
          end,
        }
      }
      Err(refusal) => refused_string::<S>(refusal, at, out),
    },
    b'0'..=b'9' | b'-' | b'+' => match scan_number(&bytes[at..]) {
      Some(number) => Scan::Token {
        kind: match number.kind {
          NumberKind::Int => Kind::Int,
          NumberKind::Float => Kind::Float,
        },
        start: at,
        end: at + number.len,
      },
      None => rare_number(src, at, out),
    },
    // `.5` is a float without its integer, which the number grammar names. Else the `.` or the `..`
    // begins a spread and does not end it.
    b'.' if bytes.get(at + 1).is_some_and(u8::is_ascii_digit) => rare_number(src, at, out),
    b'.' => {
      let end = at + 1 + usize::from(bytes.get(at + 1) == Some(&b'.'));
      let span = SimpleSpan::new(at, end);
      out.error(Errors::unterminated_spread_operator(span), at, end)
    }
    0xEF if bytes[at..].starts_with(BYTE_ORDER_MARK) => {
      return ControlFlow::Continue(at + BYTE_ORDER_MARK.len());
    }
    _ => unknown(src, at, byte, out),
  })
}

/// Reads the number at `at` with the grammar of all of them, where the quick scan saw something
/// that is not clean.
#[cold]
#[inline(never)]
fn rare_number<'inp, S>(src: &'inp S, at: usize, out: &mut Out<'inp, S>) -> Scan<Kind>
where
  S: Text<'inp, Unit: NumberUnit> + ?Sized,
{
  let (scan, end) = match S::Unit::read_number(src.text(), at) {
    Ok((number, end)) => {
      let kind = number.kind();
      let start = at;
      (Scan::Token { kind, start, end }, end)
    }
    Err((errors, span)) => (out.error(errors, span.start(), span.end()), span.end()),
  };
  scan.looked(number_frontier(src.octets(), at, end))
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

/// The refusal of whatever comes next, in a state that is past its ceiling already.
#[cold]
#[inline(never)]
fn past_ceiling<'inp, S>(limit: RecursionLimitExceeded) -> Errors<S::Unit>
where
  S: Text<'inp> + ?Sized,
{
  limit.into()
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
