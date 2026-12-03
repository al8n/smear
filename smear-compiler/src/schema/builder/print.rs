//! The canonical text of a constant value, in graphql-js 16's `print` form, and the literal tree a
//! declared default is kept as.
//!
//! # What canonical means here
//!
//! Draft §4's `defaultValue` is "a GraphQL-formatted string", and the schema keeps one per input
//! value that declares a default. It is printed once, at build, the way graphql-js 16 prints a
//! value node: a list as `[a, b]`, an object as `{a: 1, b: 2}`, a string re-encoded as a quoted
//! string — a block string included, since graphql-js 16 prints what it decoded rather than how it
//! was spelled — and an integer, a float, an enum value, a boolean and `null` as written. Two
//! spellings of one literal therefore print the same, and printing a printed value gives it back
//! unchanged.
//!
//! Draft §4.2.4 names no print form, and graphql-js's has moved since: 17 prints an object as
//! `{ a: 1 }`, keeps a block string a block string, and breaks a list or an object past eighty
//! columns across lines. Its `defaultValue` is the literal the document wrote, as this one is, in
//! that form. graphql-js 16's is not even the literal: it prints the value *after coercing it* to
//! the argument's type, so `[Int] = 1` reports `[1]`, a `Float` written `1.0` reports `1`, and an
//! input object reports the fields its own defaults fill in. This prints the literal the document
//! wrote, because coercion is execution's and the schema keeps no coerced values.
//!
//! # A walk with a stack of its own
//!
//! The literal's depth is the caller's — every carrier on the route to a default has a public
//! constructor — so the walk holds one frame per open container on the heap and none on the native
//! stack, and stops where [`SchemaBuilder::const_value`](super::SchemaBuilder::const_value) stops:
//! past [`MAX_CONST_VALUE_DEPTH`] open containers. That literal is already refused by then, so
//! stopping prints nothing and reports nothing.
//!
//! # One walk, three destinations
//!
//! A declared default is kept by one walk, [`keep`], straight into the schema-wide tables: its
//! canonical text into the text arena, one node per value into the default tables, and each
//! string's decoded value into their strings. The walk tells its sink where each value opens and
//! closes, puts an object field's name before its value, and hands the sink each piece of a
//! string's value as the piece is decoded, so each node's range is where the walk put that value's
//! text. Each write is checked against its destination's limit before it is made. The first one
//! past a limit refuses the walk, which stops there, and what the default wrote is truncated.
//!
//! A [`Measure`] counts what a walk would write, for the built-ins' share of the tables, and a
//! `String` takes the text alone, for the introspection door. Neither refuses.

use core::convert::Infallible;
use std::{string::String, vec::Vec};

use smear_parser::{
  graphql::ast::{ConstInputValue, ConstObjectField},
  lexer::string_value_pieces,
};
use tokora::{SimpleSpan, span::AsSpan};

use super::{DefaultTables, MAX_CONST_VALUE_DEPTH, Text, TextArena};
use crate::schema::repr::{ConstKind, Range32, default::Node};

/// What the `null` literal prints as.
const NULL: &str = "null";
/// What `true` prints as.
const TRUE: &str = "true";
/// What `false` prints as.
const FALSE: &str = "false";
/// What an empty list prints as.
const EMPTY_LIST: &str = "[]";
/// What an empty object prints as.
const EMPTY_OBJECT: &str = "{}";

/// Where printed text goes: a `String`, a count of what would have gone there, or the tables a
/// declared default is kept in.
///
/// The walk calls [`open`](Sink::open) before a value's first piece and [`close`](Sink::close)
/// after its last, puts an object field's name through [`name`](Sink::name), and hands each piece
/// of a string's value to [`decoded`](Sink::decoded) before it escapes the piece. Every method but
/// `put` has a default, which a `String` keeps.
///
/// Each method answers whether the sink took the piece. The walk stops at the first refusal, so
/// nothing is written after it; a sink that never refuses names an uninhabited
/// [`Refused`](Sink::Refused), and the walk's answer costs it nothing.
pub(crate) trait Sink {
  /// Why the sink took no more.
  type Refused;

  /// Takes the next piece of text.
  fn put(&mut self, text: &str) -> Result<(), Self::Refused>;

  /// Takes an object field's name, the next piece of text.
  #[inline]
  fn name(&mut self, name: &str) -> Result<(), Self::Refused> {
    self.put(name)
  }

  /// A value opens: its kind and, for a list or an object, how many items or fields it holds.
  #[inline]
  fn open(&mut self, _kind: ConstKind, _entries: usize) -> Result<(), Self::Refused> {
    Ok(())
  }

  /// The value opened last, and not yet closed, closes.
  #[inline]
  fn close(&mut self) -> Result<(), Self::Refused> {
    Ok(())
  }

  /// The next piece of the string being printed, decoded, before it is escaped and put.
  #[inline]
  fn decoded(&mut self, _piece: &str) -> Result<(), Self::Refused> {
    Ok(())
  }
}

impl Sink for String {
  type Refused = Infallible;

  #[inline]
  fn put(&mut self, text: &str) -> Result<(), Infallible> {
    self.push_str(text);
    Ok(())
  }
}

/// What keeping a value would write, counted: its canonical text's bytes, its nodes, and its
/// strings' decoded bytes. The build counts the built-ins' share of the text arena and of the
/// default tables with it, which [`SchemaBuilder::inject`](super::SchemaBuilder::inject)
/// reserves before anything is injected.
///
/// Each count saturates, so a count that would wrap reads as too large rather than as a small one.
#[derive(Debug, Default)]
pub(super) struct Measure {
  /// The canonical text's bytes.
  pub(super) bytes: usize,
  /// The values in the literal, one node each.
  pub(super) nodes: usize,
  /// The bytes of its strings' values, decoded.
  pub(super) values: usize,
}

impl Sink for Measure {
  type Refused = Infallible;

  #[inline]
  fn put(&mut self, text: &str) -> Result<(), Infallible> {
    self.bytes = self.bytes.saturating_add(text.len());
    Ok(())
  }

  #[inline]
  fn open(&mut self, _kind: ConstKind, _entries: usize) -> Result<(), Infallible> {
    self.nodes = self.nodes.saturating_add(1);
    Ok(())
  }

  #[inline]
  fn decoded(&mut self, piece: &str) -> Result<(), Infallible> {
    self.values = self.values.saturating_add(piece.len());
    Ok(())
  }
}

/// Why a constant value has no canonical text.
#[derive(Debug, Clone, Copy)]
pub(crate) enum Unprinted {
  /// The value opens more than [`MAX_CONST_VALUE_DEPTH`] containers, which
  /// [`SchemaBuilder::const_value`](super::SchemaBuilder::const_value) has already refused it for.
  TooDeep,
  /// A string in it is not text, or a spelling in it is not UTF-8; the span is that literal's.
  ///
  /// No parse produces such a value: a `&str` source is UTF-8 throughout, the byte lexer refuses a
  /// string literal that is not (smear#246), and every other lexeme it prints is ASCII by grammar.
  /// It is the text arena's admission rule.
  Unreadable(SimpleSpan),
  /// The sink took no more: a destination past its limit, or a walk it cannot follow. Only the
  /// sink a default is kept through refuses.
  Refused,
}

/// A sink's refusal, as the walk reports it.
#[inline]
fn refused<R>(_: R) -> Unprinted {
  Unprinted::Refused
}

/// Prints a constant value in graphql-js 16's `print` form. See the module header for the form.
///
/// The introspection door prints a response's default with this too, where it has to compare a
/// specified directive's argument with the one the build injects.
pub(crate) fn canonical<S, K>(value: &ConstInputValue<S>, sink: &mut K) -> Result<(), Unprinted>
where
  S: AsRef<[u8]>,
  K: Sink,
{
  /// A container whose children are still being printed.
  enum Frame<'a, S> {
    List(PrintFrame<'a, ConstInputValue<S>>),
    Object(PrintFrame<'a, ConstObjectField<S>>),
  }

  /// A container's children still to print, and whether the next one is its first: the payload of
  /// both [`Frame`] variants, over the children's type.
  struct PrintFrame<'a, T> {
    rest: core::slice::Iter<'a, T>,
    first: bool,
  }

  let mut frames: Vec<Frame<'_, S>> = Vec::new();
  let mut current = Some(value);
  loop {
    let Some(value) = current.take() else {
      // Nothing in hand: take the next child of the innermost open container, or close it.
      match frames.last_mut() {
        None => return Ok(()),
        Some(Frame::List(PrintFrame { rest, first })) => match rest.next() {
          Some(item) => {
            if !core::mem::replace(first, false) {
              sink.put(", ").map_err(refused)?;
            }
            current = Some(item);
          }
          None => {
            sink.put("]").map_err(refused)?;
            sink.close().map_err(refused)?;
            frames.pop();
          }
        },
        Some(Frame::Object(PrintFrame { rest, first })) => match rest.next() {
          Some(field) => {
            if !core::mem::replace(first, false) {
              sink.put(", ").map_err(refused)?;
            }
            let name = field.name();
            sink
              .name(readable(name.source().as_ref(), *name.as_span())?)
              .map_err(refused)?;
            sink.put(": ").map_err(refused)?;
            current = Some(field.value());
          }
          None => {
            sink.put("}").map_err(refused)?;
            sink.close().map_err(refused)?;
            frames.pop();
          }
        },
      }
      continue;
    };

    match value {
      ConstInputValue::Null(_) => {
        sink.open(ConstKind::Null, 0).map_err(refused)?;
        sink.put(NULL).map_err(refused)?;
        sink.close().map_err(refused)?;
      }
      ConstInputValue::Boolean(boolean) => {
        sink.open(ConstKind::Boolean, 0).map_err(refused)?;
        sink
          .put(if boolean.value() { TRUE } else { FALSE })
          .map_err(refused)?;
        sink.close().map_err(refused)?;
      }
      ConstInputValue::Int(int) => {
        sink.open(ConstKind::Int, 0).map_err(refused)?;
        sink
          .put(readable(int.source().as_ref(), *int.span())?)
          .map_err(refused)?;
        sink.close().map_err(refused)?;
      }
      ConstInputValue::Float(float) => {
        sink.open(ConstKind::Float, 0).map_err(refused)?;
        sink
          .put(readable(float.source().as_ref(), *float.span())?)
          .map_err(refused)?;
        sink.close().map_err(refused)?;
      }
      ConstInputValue::Enum(member) => {
        sink.open(ConstKind::Enum, 0).map_err(refused)?;
        sink
          .put(readable(member.source().as_ref(), *member.span())?)
          .map_err(refused)?;
        sink.close().map_err(refused)?;
      }
      ConstInputValue::String(string) => {
        sink.open(ConstKind::String, 0).map_err(refused)?;
        quote_spelling(string.source().as_ref(), sink).map_err(|unquoted| match unquoted {
          Unquoted::Unreadable => Unprinted::Unreadable(*string.span()),
          Unquoted::Refused => Unprinted::Refused,
        })?;
        sink.close().map_err(refused)?;
      }
      // The ceiling is read before the frame is pushed, as `const_value` reads it, so the two stop
      // at the same container. An empty container needs no frame — `[]` and `{}` are the commonest
      // defaults there are — so it costs the walk no allocation at all.
      ConstInputValue::List(list) => {
        if frames.len() >= MAX_CONST_VALUE_DEPTH {
          return Err(Unprinted::TooDeep);
        }
        match list.values() {
          [] => {
            sink.open(ConstKind::List, 0).map_err(refused)?;
            sink.put(EMPTY_LIST).map_err(refused)?;
            sink.close().map_err(refused)?;
          }
          values => {
            sink.open(ConstKind::List, values.len()).map_err(refused)?;
            sink.put("[").map_err(refused)?;
            frames.push(Frame::List(PrintFrame {
              rest: values.iter(),
              first: true,
            }));
          }
        }
      }
      ConstInputValue::Object(object) => {
        if frames.len() >= MAX_CONST_VALUE_DEPTH {
          return Err(Unprinted::TooDeep);
        }
        match object.fields() {
          [] => {
            sink.open(ConstKind::Object, 0).map_err(refused)?;
            sink.put(EMPTY_OBJECT).map_err(refused)?;
            sink.close().map_err(refused)?;
          }
          fields => {
            sink
              .open(ConstKind::Object, fields.len())
              .map_err(refused)?;
            sink.put("{").map_err(refused)?;
            frames.push(Frame::Object(PrintFrame {
              rest: fields.iter(),
              first: true,
            }));
          }
        }
      }
    }
  }
}

/// A lexeme as text: an integer, a float, an enum value or an object field's name, as it was
/// spelled.
///
/// All four are ASCII by the grammar that lexed them, so the UTF-8 check is the arena's admission
/// rule rather than a reading the parse leaves open.
fn readable(bytes: &[u8], span: SimpleSpan) -> Result<&str, Unprinted> {
  core::str::from_utf8(bytes).map_err(|_| Unprinted::Unreadable(span))
}

/// Writes a `StringValue` spelling as the quoted string graphql-js prints for its value.
fn quote_spelling<K: Sink>(spelling: &[u8], sink: &mut K) -> Result<(), Unquoted> {
  sink.put("\"").map_err(|_| Unquoted::Refused)?;
  let mut refused = false;
  let decoded = string_value_pieces(spelling, |piece| {
    if sink.decoded(piece).is_err() || escape(piece, sink).is_err() {
      refused = true;
      return Err(core::fmt::Error);
    }
    Ok(())
  });
  match decoded {
    Ok(()) => sink.put("\"").map_err(|_| Unquoted::Refused),
    Err(_) if refused => Err(Unquoted::Refused),
    Err(_) => Err(Unquoted::Unreadable),
  }
}

/// Why a string's spelling was not quoted: it is not text, or the sink took no more of it.
enum Unquoted {
  Unreadable,
  Refused,
}

/// The hex digits graphql-js's `\u00XX` escapes spell, upper case.
const HEX: [&str; 16] = [
  "0", "1", "2", "3", "4", "5", "6", "7", "8", "9", "A", "B", "C", "D", "E", "F",
];

/// `printString`'s escaping, without the quotes: the short forms for `\b` `\t` `\n` `\f` `\r` `"`
/// and `\`, and `\u00XX` for every other code point in U+0000–U+001F and U+007F–U+009F. `/` is left
/// alone, as graphql-js leaves it.
///
/// The introspection door writes a response's descriptions and reasons through this too, between
/// two quotes, which is what makes its SDL safe to hand the parser: a quote or a line terminator in
/// the text comes out escaped, so no text can close the literal it sits in.
pub(crate) fn escape<K: Sink>(text: &str, sink: &mut K) -> Result<(), K::Refused> {
  let mut clean = 0;
  for (at, ch) in text.char_indices() {
    let short = match ch {
      '"' => Some("\\\""),
      '\\' => Some("\\\\"),
      '\u{8}' => Some("\\b"),
      '\t' => Some("\\t"),
      '\n' => Some("\\n"),
      '\u{c}' => Some("\\f"),
      '\r' => Some("\\r"),
      _ if ch <= '\u{1f}' || ('\u{7f}'..='\u{9f}').contains(&ch) => None,
      _ => continue,
    };
    sink.put(&text[clean..at])?;
    match short {
      Some(short) => sink.put(short)?,
      None => {
        // At most U+009F, so the high digit is at most 9.
        let code = u32::from(ch) as usize;
        sink.put("\\u00")?;
        sink.put(HEX[code >> 4])?;
        sink.put(HEX[code & 0xf])?;
      }
    }
    clean = at + ch.len_utf8();
  }
  sink.put(&text[clean..])
}

// ---------------------------------------------------------------------------------------------
// keeping a declared default
// ---------------------------------------------------------------------------------------------

/// A slot a value's node fills when the value opens.
pub(super) const SLOT: Node = Node {
  kind: ConstKind::Null,
  name: Range32::EMPTY,
  span: Range32::EMPTY,
  children: Range32::EMPTY,
};

/// Keeps a declared default in one walk, and answers its root's slot in the default tables and its
/// canonical text in the arena.
///
/// The canonical text goes straight into the text arena; one slot per value into the tables'
/// nodes, the root's first and then each list's or object's children as one run after it; and each
/// string's decoded pieces into the tables' strings. Each write is checked against its
/// destination's limit before it is made, and the first one past a limit refuses the walk, as a
/// walk the tables cannot follow does. On that refusal, and on any other [`Unprinted`], the three
/// destinations are truncated to where this default began: nothing it wrote stays, though the
/// capacity it grew does.
pub(super) fn keep<S>(
  value: &ConstInputValue<S>,
  texts: &mut TextArena,
  tables: &mut DefaultTables,
) -> Result<(u32, Text), Unprinted>
where
  S: AsRef<[u8]>,
{
  let text_at = texts.text.len();
  let nodes_at = tables.nodes.len();
  let strings_at = tables.strings.len();
  let mut sink = Keep {
    texts,
    tables,
    containers: Vec::new(),
    leaf: None,
    root: None,
    name: Range32::EMPTY,
  };
  match canonical(value, &mut sink).and_then(|()| sink.finish()) {
    // Both ends fit a `u32`: the arena holds no byte past its ceiling.
    Ok(root) => Ok((
      root,
      Text::new(text_at as u32, (sink.texts.text.len() - text_at) as u32),
    )),
    Err(unprinted) => {
      sink.texts.text.truncate(text_at);
      sink.tables.nodes.truncate(nodes_at);
      sink.tables.strings.truncate(strings_at);
      Err(unprinted)
    }
  }
}

/// Why [`keep`]'s sink took no more: a destination past its limit, or a walk its tables cannot
/// follow.
#[derive(Debug)]
pub(crate) struct Refused;

/// The sink [`keep`] walks a default through.
struct Keep<'a> {
  texts: &'a mut TextArena,
  tables: &'a mut DefaultTables,
  /// The open containers: each one's slot, the slot its next child fills, and the end of its
  /// children's run.
  containers: Vec<(u32, u32, u32)>,
  /// The scalar open now, by slot.
  leaf: Option<u32>,
  /// The root's slot, once the walk has opened it.
  root: Option<u32>,
  /// The name the next value to open is given, an object field's: a range of the arena.
  name: Range32,
}

impl Keep<'_> {
  /// Where a value of `kind` starts or ends: a string's in the tables' strings, every other's in
  /// the arena. Each length fits a `u32`, since each is held under its limit.
  #[inline]
  fn cursor(&self, kind: ConstKind) -> u32 {
    match kind {
      ConstKind::String => self.tables.strings.len() as u32,
      _ => self.texts.text.len() as u32,
    }
  }

  /// The root's slot, when the walk opened one value and closed every value it opened.
  fn finish(&self) -> Result<u32, Unprinted> {
    match self.root {
      Some(root) if self.leaf.is_none() && self.containers.is_empty() => Ok(root),
      _ => Err(Unprinted::Refused),
    }
  }
}

impl Sink for Keep<'_> {
  type Refused = Refused;

  #[inline]
  fn put(&mut self, text: &str) -> Result<(), Refused> {
    match self.texts.copy(text) {
      text if text.is_none() => Err(Refused),
      _ => Ok(()),
    }
  }

  fn name(&mut self, name: &str) -> Result<(), Refused> {
    let start = self.texts.text.len() as u32;
    self.put(name)?;
    self.name = Range32::new(start, self.texts.text.len() as u32);
    Ok(())
  }

  fn open(&mut self, kind: ConstKind, entries: usize) -> Result<(), Refused> {
    if self.leaf.is_some() {
      return Err(Refused);
    }
    let slot = match self.containers.last_mut() {
      Some((_, next, end)) if *next < *end => {
        let slot = *next;
        *next += 1;
        slot
      }
      // A child past the run its container reserved.
      Some(_) => return Err(Refused),
      // The root: the first slot the walk reserves, so that nothing is written after the walk.
      None if self.root.is_none() => {
        let slot = self.tables.reserve(1).ok_or(Refused)?;
        self.root = Some(slot);
        slot
      }
      // A second root.
      None => return Err(Refused),
    };
    let start = self.cursor(kind);
    let mut node = Node {
      kind,
      name: core::mem::take(&mut self.name),
      span: Range32::new(start, start),
      children: Range32::EMPTY,
    };
    match entries {
      0 => self.leaf = Some(slot),
      entries => {
        let first = self.tables.reserve(entries).ok_or(Refused)?;
        // Within `u32`: the run ends at or below the node limit.
        let end = first + entries as u32;
        node.children = Range32::new(first, end);
        self.containers.push((slot, first, end));
      }
    }
    *self.tables.nodes.get_mut(slot as usize).ok_or(Refused)? = node;
    Ok(())
  }

  fn close(&mut self) -> Result<(), Refused> {
    let slot = match self.leaf.take() {
      Some(slot) => slot,
      None => match self.containers.pop() {
        Some((slot, next, end)) if next == end => slot,
        // No value open, or a container closed before its run was filled.
        _ => return Err(Refused),
      },
    };
    let kind = self.tables.nodes.get(slot as usize).ok_or(Refused)?.kind;
    let end = self.cursor(kind);
    let node = self.tables.nodes.get_mut(slot as usize).ok_or(Refused)?;
    node.span = Range32::new(node.span.start(), end);
    Ok(())
  }

  #[inline]
  fn decoded(&mut self, piece: &str) -> Result<(), Refused> {
    if self.tables.push_str(piece) {
      Ok(())
    } else {
      Err(Refused)
    }
  }
}
#[cfg(test)]
mod tests;
