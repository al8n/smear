#![cfg(all(any(feature = "std", feature = "alloc"), feature = "proto"))]

//! `smear::json::read` against `serde_json`, on valid input: the same texts, read by a reader that
//! shares no code with this one, give the same values.
//!
//! # The property
//!
//! For every text the generator below writes — valid RFC 8259, no name repeated in an object, and
//! no deeper than the reader's default — both readers accept it and agree on every value: the same
//! kinds in the same places, the same booleans, equal strings once decoded, the same members by
//! name, and numbers serde reads as equal. A number is compared by handing *our* spelling of it to
//! serde, so what is checked is that the spelling kept is the one the text had, as serde reads it.
//!
//! The one valid text the two answer differently, on purpose, is a repeated name: serde keeps the
//! last, and this reader refuses the text. That is pinned in its own test, at the end.
//!
//! # The generator
//!
//! Deterministic: a fixed seed into xorshift64*, so a failure reproduces from the case it names.
//! It writes every kind of value, nested, with RFC 8259's four whitespace characters between
//! tokens, and strings with every two-character escape, `\u` escapes in both cases — surrogate
//! pairs included — raw non-ASCII, U+2028 and DEL. A name begins with its index and a `|`, written
//! plainly, so no two names of one object are equal whatever the rest of them decodes to.
//!
//! `serde_json` is a dev-dependency of this package already, as the JSON writer's oracle, with
//! `float_roundtrip` on, so a number's spelling reads back exactly; `Cargo.toml` has why.

use std::fmt::Write as _;

use serde_json::Value as Oracle;
use smear::json::{DEFAULT_MAX_DEPTH, ReadErrorKind, Value, read};

/// How many texts are written and read by both.
const CASES: u32 = 1500;

/// How deep the generator nests, at most: well inside both readers' limits.
const DEPTH: u32 = 5;

/// xorshift64*: small, deterministic, and good enough to pick shapes.
struct Rng(u64);

impl Rng {
  fn next(&mut self) -> u64 {
    let mut x = self.0;
    x ^= x >> 12;
    x ^= x << 25;
    x ^= x >> 27;
    self.0 = x;
    x.wrapping_mul(0x2545_F491_4F6C_DD1D)
  }

  fn below(&mut self, bound: u64) -> u64 {
    self.next() % bound
  }

  fn chance(&mut self, percent: u64) -> bool {
    self.below(100) < percent
  }

  fn pick<'a, T>(&mut self, items: &'a [T]) -> &'a T {
    &items[self.below(items.len() as u64) as usize]
  }
}

/// Up to two of RFC 8259's four whitespace characters.
fn whitespace(rng: &mut Rng, out: &mut String) {
  for _ in 0..rng.below(3) {
    out.push(*rng.pick(&[' ', '\t', '\n', '\r']));
  }
}

/// One value, nested at most `depth` more levels.
fn value(rng: &mut Rng, depth: u32, out: &mut String) {
  let kinds = if depth == 0 { 4 } else { 6 };
  match rng.below(kinds) {
    0 => out.push_str("null"),
    1 => out.push_str(if rng.chance(50) { "true" } else { "false" }),
    2 => number(rng, out),
    3 => string(rng, "", out),
    4 => array(rng, depth - 1, out),
    _ => object(rng, depth - 1, out),
  }
}

/// A number in RFC 8259's grammar, kept inside a double's range: at most thirteen integer digits
/// and a two-digit exponent.
fn number(rng: &mut Rng, out: &mut String) {
  if rng.chance(30) {
    out.push('-');
  }
  if rng.chance(20) {
    out.push('0');
  } else {
    out.push(digit(rng, 1));
    for _ in 0..rng.below(12) {
      out.push(digit(rng, 0));
    }
  }
  if rng.chance(40) {
    out.push('.');
    for _ in 0..=rng.below(10) {
      out.push(digit(rng, 0));
    }
  }
  if rng.chance(30) {
    out.push(if rng.chance(50) { 'e' } else { 'E' });
    match rng.below(3) {
      0 => out.push('+'),
      1 => out.push('-'),
      _ => {}
    }
    for _ in 0..=rng.below(2) {
      out.push(digit(rng, 0));
    }
  }
}

/// A decimal digit from `from` up.
fn digit(rng: &mut Rng, from: u8) -> char {
  char::from(b'0' + from + rng.below(u64::from(10 - from)) as u8)
}

/// A string literal: `prefix` as itself, then random pieces.
fn string(rng: &mut Rng, prefix: &str, out: &mut String) {
  out.push('"');
  out.push_str(prefix);
  for _ in 0..rng.below(8) {
    match rng.below(8) {
      0 => out.push_str(rng.pick(&["\\\"", "\\\\", "\\/", "\\b", "\\f", "\\n", "\\r", "\\t"])),
      1 => {
        // A `\u` escape of a character in the Basic Multilingual Plane, outside the surrogates.
        let unit = loop {
          let unit = rng.below(0x1_0000) as u32;
          if !(0xD800..=0xDFFF).contains(&unit) {
            break unit;
          }
        };
        let _ = write!(out, "\\u{unit:04x}");
      }
      2 => {
        // A character past U+FFFF, as a surrogate pair, in either case.
        let past = rng.below(0x10_0000) as u32;
        let (high, low) = (0xD800 + (past >> 10), 0xDC00 + (past & 0x3FF));
        if rng.chance(50) {
          let _ = write!(out, "\\u{high:04X}\\u{low:04X}");
        } else {
          let _ = write!(out, "\\u{high:04x}\\u{low:04x}");
        }
      }
      3 => out.push(*rng.pick(&[
        '\u{e9}',
        '\u{20ac}',
        '\u{1f600}',
        '\u{3c0}',
        '\u{2028}',
        '\u{7f}',
      ])),
      _ => {
        // A printable ASCII character the string can hold as itself.
        let byte = loop {
          let byte = 0x20 + rng.below(0x5F) as u8;
          if byte != b'"' && byte != b'\\' {
            break byte;
          }
        };
        out.push(char::from(byte));
      }
    }
  }
  out.push('"');
}

/// An array of up to four values.
fn array(rng: &mut Rng, depth: u32, out: &mut String) {
  out.push('[');
  whitespace(rng, out);
  for index in 0..rng.below(5) {
    if index > 0 {
      out.push(',');
      whitespace(rng, out);
    }
    value(rng, depth, out);
    whitespace(rng, out);
  }
  out.push(']');
}

/// An object of up to four members, with distinct names.
fn object(rng: &mut Rng, depth: u32, out: &mut String) {
  out.push('{');
  whitespace(rng, out);
  for index in 0..rng.below(5) {
    if index > 0 {
      out.push(',');
      whitespace(rng, out);
    }
    // The index and a `|`, written plainly: every name of this object decodes to a different
    // prefix, so none repeats whatever the random part decodes to.
    string(rng, &format!("{index}|"), out);
    whitespace(rng, out);
    out.push(':');
    whitespace(rng, out);
    value(rng, depth, out);
    whitespace(rng, out);
  }
  out.push('}');
}

/// One text: a value, with whitespace around it.
fn document(rng: &mut Rng) -> String {
  let mut out = String::new();
  whitespace(rng, &mut out);
  value(rng, DEPTH, &mut out);
  whitespace(rng, &mut out);
  out
}

/// Holds our reading of one value to serde's, recursively; `at` says where, for the message.
fn agree(ours: Value<'_>, theirs: &Oracle, at: &str) {
  match (ours, theirs) {
    (Value::Null, Oracle::Null) => {}
    (Value::Bool(ours), Oracle::Bool(theirs)) => assert_eq!(ours, *theirs, "{at}"),
    (Value::Number(ours), Oracle::Number(theirs)) => {
      let spelling = ours.as_str();
      let reread: serde_json::Number = serde_json::from_str(spelling)
        .unwrap_or_else(|error| panic!("{at}: our spelling {spelling:?} is no number: {error}"));
      assert_eq!(&reread, theirs, "{at}: {spelling:?}");
    }
    (Value::String(ours), Oracle::String(theirs)) => assert_eq!(ours, theirs.as_str(), "{at}"),
    (Value::Array(ours), Oracle::Array(theirs)) => {
      assert_eq!(ours.len(), theirs.len(), "{at}: the array's length");
      for (index, (ours, theirs)) in ours.zip(theirs).enumerate() {
        agree(ours, theirs, &format!("{at}[{index}]"));
      }
    }
    (Value::Object(ours), Oracle::Object(theirs)) => {
      assert_eq!(ours.len(), theirs.len(), "{at}: the object's member count");
      for (name, ours) in ours {
        let theirs = theirs
          .get(name)
          .unwrap_or_else(|| panic!("{at}: serde read no member {name:?}"));
        agree(ours, theirs, &format!("{at}.{name:?}"));
      }
    }
    (ours, theirs) => panic!("{at}: this reader read {ours:?} where serde read {theirs}"),
  }
}

#[test]
fn read_agrees_with_serde_json_on_valid_input() {
  let mut rng = Rng(0x9E37_79B9_7F4A_7C15);
  for case in 0..CASES {
    let text = document(&mut rng);
    let theirs: Oracle = serde_json::from_str(&text).unwrap_or_else(|error| {
      panic!("case {case}: the generator wrote a text serde refuses ({error}): {text}")
    });
    let tape = read(&text, DEFAULT_MAX_DEPTH)
      .unwrap_or_else(|error| panic!("case {case}: refused ({error}): {text}"));
    agree(tape.root(), &theirs, &format!("case {case}"));
  }
}

/// The one valid text the two readers answer differently, on purpose: serde keeps a repeated
/// name's last value, and this reader refuses the text rather than pick a reading.
#[test]
fn a_repeated_name_is_where_the_two_readers_part() {
  let text = r#"{"a":1,"a":2}"#;
  let theirs: Oracle = serde_json::from_str(text).expect("serde accepts a repeated name");
  assert_eq!(theirs["a"], serde_json::json!(2));
  assert_eq!(
    read(text, DEFAULT_MAX_DEPTH)
      .map(|_| ())
      .map_err(|error| error.kind()),
    Err(ReadErrorKind::DuplicateKey)
  );
}
