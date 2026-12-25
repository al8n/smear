//! The four lexers, against what a lexing function promises and against each other.
//!
//! - Each prefix of a text is lexed as if more might come, and no item that is given for sure may be
//!   another one in the whole text.
//! - The syntactic lexer gives the significant items of the lossless one, whose grammar is a Logos
//!   enum of its own.
//! - Every backing gives the items of the text, or of the bytes, that it holds.

use core::fmt::Debug;
use std::{format, string::String, vec::Vec};

use tokora::{ReadFrontier, SimpleSpan, Source, Token};

use tokora::{Aside, Scan};

/// Texts of up to this many symbols are tried in full. One of four passes too, and takes half a
/// minute.
const SYMBOLS: usize = if cfg!(miri) { 1 } else { 3 };
/// How many texts are put together by chance.
const MIXED: usize = if cfg!(miri) { 4 } else { 600 };

/// What means something to one of the lexers, alone or beside another one.
const ALPHABET: &[&str] = &[
  "a", "b", "i", "_", "0", "1", "e", "x", "p", "u", ".", "-", "+", "\"", "'", "\\", "\n", " ", ",",
  "#", "{", "}", "<", ">", ":", "=", "(", ")", "é", "\u{feff}",
];

/// Whole tokens and broken ones, trivia, and shorter documents.
const PIECES: &[&str] = &[
  "query",
  "on",
  "true",
  "null",
  "a",
  "_b1",
  "id",
  "b",
  "i",
  "{",
  "}",
  "(",
  ")",
  "[",
  "]",
  "<",
  ">",
  "<<",
  ">>",
  ":",
  "::",
  "=",
  "=>",
  "!",
  "|",
  "&",
  "@",
  "$",
  "...",
  "..",
  ".",
  "*",
  "+",
  "-",
  "/",
  "%",
  "^",
  "~",
  "0",
  "1",
  "-1",
  "+1",
  "123456789012345678901234567890123456",
  "00",
  "007",
  "1.5",
  "-2.5e3",
  "1e5",
  "1E-5",
  "1.",
  "1.x",
  "1.5.",
  "1e",
  "1e+",
  "1.5e",
  "-",
  "-.5",
  ".5",
  "._5",
  ".ap1",
  ".5x",
  "1a",
  "1_",
  "1_000",
  "0x1F",
  "0x",
  "0xZZ",
  "0xFF_u32",
  "1u8",
  "1.5f32",
  "0b01",
  "0b",
  "0b2",
  "0o17",
  "0o8",
  "0x1.8p3",
  "0x1.8",
  "0x1p",
  "0x{",
  "0b<",
  "\"\"",
  "\"a b\"",
  "\"\\n\\u00e9\\u{1F600}\"",
  "\"\\uD83D\\uDE00\"",
  "\"\\q\"",
  "\"\\u12\"",
  "\"\\u{12\"",
  "\"é\"",
  "\"unterminated",
  "\"cut\n",
  "\"\"\"\"\"\"",
  "\"\"\"block\"\"\"",
  "\"\"\"\n  a\n    b\n  \"\"\"",
  "\"\"\"a\\\"\"\"b\"\"\"",
  "\"\"\"é\"\"\"",
  "\"\"\"open",
  "'a'",
  "'\\n'",
  "'\\''",
  "''",
  "'ab'",
  "'é'",
  "'",
  "'\n",
  "b\"a\\x41\"",
  "b\"\\x4\"",
  "b\"\"\"x\"\"\"",
  "i\"x\"",
  "i\"\"",
  "c\"x\"",
  "b'x'",
  "i\"open",
  "# a comment\n",
  "#\r\n",
  "# é\n",
  "#",
  " ",
  "\n",
  "\r\n",
  "\t",
  ",",
  ", ",
  "\n        ",
  "\u{feff}",
  "é",
  "\u{ff01}",
  "\u{f8ff}",
  "\u{1f600}",
  "\u{0}",
  "\\",
  ";",
  "?",
  "`",
  "query Q($a: [Int!]! = [1, -2]) @d { a: b(c: {d: \"x\"}) ...F ... on T { x } }",
  "\"\"\"\nA type.\n\"\"\"\ntype T implements I & J @k(v: 1.5) { f(a: Int = 1): [T!]! # one\n}",
];

/// One item: a token or an error, and where it is.
type Item<'inp, T> = (Result<T, <T as Token<'inp>>::Error>, usize, usize);

/// An item with the state behind it and how far the lexer looked.
type Scanned<'inp, T, St> = (Item<'inp, T>, St, ReadFrontier<usize>);

/// The items of a text, and whether a limit ended them.
fn lexed<'inp, L, T, S>(
  src: &'inp S,
  mut state: L::State,
) -> (Vec<Scanned<'inp, T, L::State>>, bool)
where
  S: Source<usize> + ?Sized + 'inp,
  T: Token<'inp>,
  L: tokora::Lexer<'inp, Source = S, Token = T, Span = SimpleSpan, Offset = usize>,
  L::State: Copy,
{
  let mut at = 0;
  let mut scratch = L::Scratch::default();
  let mut items = Vec::new();
  loop {
    let mut aside = Aside::Empty;
    let scan = L::scan(src, at, &mut state, &mut aside, &mut scratch);
    let refusal = |aside| match aside {
      Aside::Error(error) => Err(error),
      _ => panic!("an error is left aside"),
    };
    let (item, start, end, read) = match scan {
      Scan::End { at } => {
        assert!(at <= src.len());
        return (items, false);
      }
      Scan::Halt { start, end, .. } => {
        items.push(((refusal(aside), start, end), state, ReadFrontier::Unbounded));
        return (items, true);
      }
      Scan::Error {
        start, end, read, ..
      } => (refusal(aside), start, end, read),
      Scan::Token { kind, start, end } => {
        let token = token_of::<L, T, S>(src, aside, kind, start, end);
        (Ok(token), start, end, ReadFrontier::SpanEnd)
      }
      Scan::Looked {
        kind,
        start,
        end,
        read,
      } => {
        let token = token_of::<L, T, S>(src, aside, kind, start, end);
        (Ok(token), start, end, read)
      }
    };
    assert!(at <= start && start < end && end <= src.len());
    at = end;
    items.push(((item, start, end), state, read));
  }
}

fn token_of<'inp, L, T, S>(
  src: &'inp S,
  aside: Aside<T, T::Error>,
  kind: T::Kind,
  start: usize,
  end: usize,
) -> T
where
  S: Source<usize> + ?Sized + 'inp,
  T: Token<'inp>,
  L: tokora::Lexer<'inp, Source = S, Token = T, Offset = usize>,
{
  let token = match aside {
    Aside::Token(token) => token,
    Aside::Empty => L::token(kind, src.slice(start..end).unwrap()),
    Aside::Error(_) => panic!("a token is no error"),
  };
  assert_eq!(token.kind(), kind);
  token
}

/// Would more text behind the first `len` bytes change the item that ends at `end`?
fn may_change(read: &ReadFrontier<usize>, end: usize, len: usize) -> bool {
  match read {
    ReadFrontier::SpanEnd => end >= len,
    ReadFrontier::ReadTo(at) => *at >= len,
    _ => true,
  }
}

/// An item by the names that the two lexers of a dialect share: a token's kind or the errors of a
/// refusal, and where it is.
type Named = (Result<String, String>, usize, usize);

/// The items that are no trivia, up to the refusal of a limit, which each lexer words by its own
/// limits, and whether there was one.
fn significant<'inp, L, T, S>(src: &'inp S, state: L::State) -> (Vec<Named>, bool)
where
  S: Source<usize> + ?Sized + 'inp,
  T: Token<'inp>,
  T::Error: Debug,
  L: tokora::Lexer<'inp, Source = S, Token = T, Span = SimpleSpan, Offset = usize>,
  L::State: Copy,
{
  let (mut items, stopped) = lexed::<L, T, S>(src, state);
  if stopped {
    items.pop();
  }
  let mut named = Vec::new();
  for ((item, start, end), _, _) in items {
    let item = match item {
      Ok(token) if token.is_trivia() => continue,
      Ok(token) => Ok(format!("{:?}", token.kind())),
      Err(errors) => Err(format!("{errors:?}")),
    };
    named.push((item, start, end));
  }
  (named, stopped)
}

/// What the items of a text are and where they lie, with nothing of the text in them: a kind, or
/// none for a refusal, the borders, the state behind it and how far the lexer looked.
type Outline<K, St> = (
  Vec<(Option<K>, usize, usize, St, ReadFrontier<usize>)>,
  bool,
);

fn outline<'inp, T: Token<'inp>, St>(
  (items, stopped): (Vec<Scanned<'inp, T, St>>, bool),
) -> Outline<T::Kind, St> {
  let items = items
    .into_iter()
    .map(|((item, start, end), state, read)| {
      let kind = item.ok().map(|token| token.kind());
      (kind, start, end, state, read)
    })
    .collect();
  (items, stopped)
}

/// What is given for sure over the first bytes of a text is what the whole text gives.
fn settled<'inp, L, T, S>(whole: &'inp S, cuts: impl Iterator<Item = &'inp S>, state: L::State)
where
  S: Source<usize> + ?Sized + 'inp,
  T: Token<'inp> + PartialEq + Debug,
  T::Error: PartialEq + Debug,
  L: tokora::Lexer<'inp, Source = S, Token = T, Span = SimpleSpan, Offset = usize>,
  L::State: Copy + PartialEq + Debug,
{
  let (items, _) = lexed::<L, T, S>(whole, state);
  for cut in cuts {
    let (first, _) = lexed::<L, T, S>(cut, state);
    let sure = first
      .into_iter()
      .take_while(|((_, _, end), _, read)| !may_change(read, *end, cut.len()));
    for (i, (item, state, _)) in sure.enumerate() {
      let in_whole = items.get(i).map(|(item, state, _)| (item, state));
      assert_eq!(in_whole, Some((&item, &state)), "{cut:?} of {whole:?}");
    }
  }
}

/// Every text of up to [`SYMBOLS`] symbols, each piece alone, and pieces put together by chance.
fn texts() -> impl Iterator<Item = String> {
  let short = (0..=SYMBOLS).flat_map(|length| {
    (0..ALPHABET.len().pow(length as u32)).map(move |mut number| {
      let mut text = String::new();
      for _ in 0..length {
        text.push_str(ALPHABET[number % ALPHABET.len()]);
        number /= ALPHABET.len();
      }
      text
    })
  });
  let pieces = PIECES.iter().map(|piece| String::from(*piece));
  let mut chance = Chance(0x9E37_79B9_7F4A_7C15);
  let mixed = (0..MIXED).map(move |_| {
    let mut text = String::new();
    for _ in 0..=chance.below(24) {
      text.push_str(PIECES[chance.below(PIECES.len())]);
      if chance.below(3) != 0 {
        text.push([' ', '\n', ','][chance.below(3)]);
      }
    }
    text
  });
  short.chain(pieces).chain(mixed)
}

/// The same numbers in each run: xorshift.
struct Chance(u64);

impl Chance {
  fn below(&mut self, limit: usize) -> usize {
    self.0 ^= self.0 << 13;
    self.0 ^= self.0 >> 7;
    self.0 ^= self.0 << 17;
    (self.0 % limit as u64) as usize
  }
}

/// The text with some of its bytes changed, so that it is no text any more.
fn broken(text: &str, chance: &mut Chance) -> Vec<u8> {
  let mut bytes = Vec::from(text);
  if !bytes.is_empty() {
    for _ in 0..=chance.below(3) {
      let at = chance.below(bytes.len());
      bytes[at] = [0xFF, 0xC3, 0x80, 0xE2, 0xF0, 0xEF, 0xBB, 0x0A][chance.below(8)];
    }
  }
  bytes
}

fn cuts(text: &str) -> impl Iterator<Item = &str> {
  text.char_indices().map(|(at, _)| &text[..at])
}

fn byte_cuts(bytes: &[u8]) -> impl Iterator<Item = &[u8]> {
  (0..bytes.len()).map(|at| &bytes[..at])
}

/// Holds one lexer to its word in each of `$states`: over a text, over its bytes, and over bytes that
/// are no text.
macro_rules! hold {
  ($text:ty, $bytes:ty, $states:expr) => {{
    let mut chance = Chance(0x2545_F491_4F6C_DD1D);
    for text in texts() {
      let broken = broken(&text, &mut chance);
      for state in $states {
        settled::<$text, _, str>(&text, cuts(&text), state);
        settled::<$bytes, _, [u8]>(text.as_bytes(), byte_cuts(text.as_bytes()), state);
        settled::<$bytes, _, [u8]>(&broken, byte_cuts(&broken), state);
      }
    }
  }};
}

/// Holds a syntactic lexer to the lossless one of its dialect, each in the state that stands behind
/// it: over a text and over its bytes.
macro_rules! agree {
  ($syntactic:ident, $here:expr; $lossless:ident, $there:expr) => {{
    for text in texts() {
      let (text, bytes) = (text.as_str(), text.as_bytes());
      assert_eq!(
        significant::<$syntactic<'_, str>, _, str>(text, $here),
        significant::<$lossless<'_, &str>, _, str>(text, $there),
        "{text:?}"
      );
      assert_eq!(
        significant::<$syntactic<'_, [u8]>, _, [u8]>(bytes, $here),
        significant::<$lossless<'_, &[u8]>, _, [u8]>(bytes, $there),
        "{text:?}, its bytes"
      );
    }
  }};
}

/// Holds one syntactic lexer to the same items over every backing of a text and of its bytes.
macro_rules! hold_backings {
  ($lexer:ident, $state:expr) => {{
    for text in PIECES {
      let (state, bytes) = ($state, text.as_bytes());
      let of_text = outline(lexed::<$lexer<'_, str>, _, str>(text, state));
      let of_bytes = outline(lexed::<$lexer<'_, [u8]>, _, [u8]>(bytes, state));
      #[cfg(feature = "bytes_1")]
      assert_eq!(
        outline(lexed::<$lexer<'_, bytes_1::Bytes>, _, _>(
          &bytes_1::Bytes::from_static(bytes),
          state
        )),
        of_bytes,
        "{text:?}"
      );
      #[cfg(feature = "bstr_1")]
      assert_eq!(
        outline(lexed::<$lexer<'_, bstr_1::BStr>, _, _>(
          bstr_1::BStr::new(bytes),
          state
        )),
        of_bytes,
        "{text:?}"
      );
      #[cfg(feature = "hipstr_0_8")]
      {
        use hipstr_0_8::{HipByt, HipStr};
        assert_eq!(
          outline(lexed::<$lexer<'_, HipStr<'_>>, _, _>(
            &HipStr::from_static(text),
            state
          )),
          of_text,
          "{text:?}"
        );
        assert_eq!(
          outline(lexed::<$lexer<'_, HipByt<'_>>, _, _>(
            &HipByt::from_static(bytes),
            state
          )),
          of_bytes,
          "{text:?}"
        );
      }
      #[cfg(feature = "packvec_0_2")]
      {
        use packvec_0_2::{Utf8Bytes, Vec as PackVec};
        assert_eq!(
          outline(lexed::<$lexer<'_, Utf8Bytes>, _, _>(
            &Utf8Bytes::from(*text),
            state
          )),
          of_text,
          "{text:?}"
        );
        assert_eq!(
          outline(lexed::<$lexer<'_, PackVec<u8>>, _, _>(
            &PackVec::<u8>::from(bytes),
            state
          )),
          of_bytes,
          "{text:?}"
        );
      }
      let _ = (of_text, of_bytes);
    }
  }};
}

#[cfg(feature = "graphql")]
mod graphql {
  use super::*;
  use crate::{
    graphql::{lossless::LosslessLexer, syntactic::SyntacticLexer},
    limits::{LosslessLimits, SyntacticLimits},
  };

  #[test]
  fn syntactic() {
    hold!(
      SyntacticLexer<'_, str>,
      SyntacticLexer<'_, [u8]>,
      [
        SyntacticLimits::new(),
        SyntacticLimits::with_max_nesting_depth(1)
      ]
    );
    hold_backings!(SyntacticLexer, SyntacticLimits::new());
  }

  #[test]
  fn lossless() {
    hold!(
      LosslessLexer<'_, &str>,
      LosslessLexer<'_, &[u8]>,
      [
        LosslessLimits::new(),
        LosslessLimits::with_max_nesting_depth(1).with_max_tokens(3),
      ]
    );
  }

  #[test]
  fn both_lexers_give_the_same_significant_items() {
    agree!(SyntacticLexer, SyntacticLimits::new(); LosslessLexer, LosslessLimits::new());
  }
}

#[cfg(feature = "graphqlx")]
mod graphqlx {
  use super::*;
  use crate::{
    graphqlx::{
      lossless::{LosslessLexer, LosslessState},
      syntactic::{SyntacticLexer, SyntacticState},
    },
    limits::{LosslessLimits, SyntacticLimits},
  };

  #[test]
  fn syntactic() {
    let mut block = SyntacticState::new(SyntacticLimits::with_max_nesting_depth(2));
    block.enter_const_block();
    hold!(
      SyntacticLexer<'_, str>,
      SyntacticLexer<'_, [u8]>,
      [
        SyntacticState::default(),
        SyntacticState::new(SyntacticLimits::with_max_nesting_depth(1)),
        block,
      ]
    );
    hold_backings!(SyntacticLexer, block);
    hold_backings!(SyntacticLexer, SyntacticState::default());
  }

  #[test]
  fn lossless() {
    let mut block = LosslessState::new(LosslessLimits::with_max_nesting_depth(2));
    block.enter_const_block();
    hold!(
      LosslessLexer<'_, &str>,
      LosslessLexer<'_, &[u8]>,
      [
        LosslessState::new(LosslessLimits::new()),
        LosslessState::new(LosslessLimits::with_max_nesting_depth(1).with_max_tokens(3)),
        block,
      ]
    );
  }

  #[test]
  fn both_lexers_give_the_same_significant_items() {
    agree!(SyntacticLexer, SyntacticState::default(); LosslessLexer, LosslessState::default());

    let (mut here, mut there) = (SyntacticState::default(), LosslessState::default());
    here.enter_const_block();
    there.enter_const_block();
    agree!(SyntacticLexer, here; LosslessLexer, there);
  }
}

/// An item that a blank follows is given at once: nothing behind the blank is part of it.
#[test]
fn what_a_blank_ends_is_not_held_back() {
  let mut cells = 0;
  for piece in PIECES {
    // A literal that nothing closes takes the blank, and whatever is behind it.
    if ["open", "unterminated"]
      .iter()
      .any(|open| piece.ends_with(open))
      || piece.ends_with('\'')
    {
      continue;
    }
    let text = format!("{piece} ");
    #[cfg(feature = "graphql")]
    {
      type Lexer<'a> = crate::graphql::syntactic::SyntacticLexer<'a, str>;
      let (items, _) = lexed::<Lexer<'_>, _, _>(&*text, Default::default());
      for ((item, _, end), _, read) in items {
        assert!(!may_change(&read, end, text.len()), "{text:?}: {item:?}");
        cells += 1;
      }
    }
    #[cfg(feature = "graphqlx")]
    {
      type Lexer<'a> = crate::graphqlx::syntactic::SyntacticLexer<'a, str>;
      let (items, _) = lexed::<Lexer<'_>, _, _>(&*text, Default::default());
      for ((item, _, end), _, read) in items {
        assert!(!may_change(&read, end, text.len()), "{text:?}: {item:?}");
        cells += 1;
      }
    }
  }
  assert!(cells > PIECES.len());
}
