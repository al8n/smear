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
//! # Measured, then written
//!
//! Every print runs twice: into a [`Measure`] that only counts, and then into the text it is for,
//! which is reserved from the count in between. The first pass is also where an unreadable string
//! is found, so no text ever holds half a value.
//!
//! # One print, two owners
//!
//! A declared default is printed into the [`DefaultValue`] the schema keeps for it, by
//! [`literal`], and the text arena copies that literal's canonical text rather than printing it
//! again, so the two cannot disagree. A list or an object is printed through a [`Tree`], which
//! the walk tells where each value opens and closes and hands each piece of a string's value as the
//! piece is decoded, so that each node's range is where the walk put that value's text. The
//! [`Measure`] counts the values and the decoded bytes too, so the literal is allocated once, at
//! its final size, and refused before anything is reserved when it would not fit.

use core::alloc::Layout;
use std::{borrow::Cow, boxed::Box, string::String, vec::Vec};

use smear_parser::{
  graphql::ast::{ConstInputValue, ConstObjectField},
  lexer::{error::StringValueError, string_value_pieces},
};
use tokora::{SimpleSpan, span::AsSpan};

use super::{MAX_CONST_VALUE_DEPTH, MAX_TEXT_BYTES};
use crate::schema::repr::{ConstKind, DefaultValue, Range32, default::Node};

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

/// Where printed text goes: the text arena, a count of what would have gone there, or a [`Tree`].
///
/// The walk calls [`open`](Sink::open) before a value's first piece and [`close`](Sink::close)
/// after its last, puts an object field's name through [`name`](Sink::name), and hands each piece
/// of a string's value to [`decoded`](Sink::decoded) before it escapes the piece. Every method but
/// `put` has a default, which the arena keeps.
pub(crate) trait Sink {
  /// Takes the next piece of text.
  fn put(&mut self, text: &str);

  /// Takes an object field's name, the next piece of text.
  #[inline]
  fn name(&mut self, name: &str) {
    self.put(name);
  }

  /// A value opens: its kind and, for a list or an object, how many items or fields it holds.
  #[inline]
  fn open(&mut self, _kind: ConstKind, _entries: usize) {}

  /// The value opened last, and not yet closed, closes.
  #[inline]
  fn close(&mut self) {}

  /// The next piece of the string being printed, decoded, before it is escaped and put.
  #[inline]
  fn decoded(&mut self, _piece: &str) {}
}

impl Sink for String {
  #[inline]
  fn put(&mut self, text: &str) {
    self.push_str(text);
  }
}

/// What a print would write, counted so that it can be reserved before anything is written: the
/// canonical text's bytes, for the arena, and for a [`Tree`] of the same value its nodes and its
/// strings' decoded bytes.
///
/// Each count saturates, so a literal whose count would wrap reads as too large to admit rather
/// than as a small one.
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
  #[inline]
  fn put(&mut self, text: &str) {
    self.bytes = self.bytes.saturating_add(text.len());
  }

  #[inline]
  fn open(&mut self, _kind: ConstKind, _entries: usize) {
    self.nodes = self.nodes.saturating_add(1);
  }

  #[inline]
  fn decoded(&mut self, piece: &str) {
    self.values = self.values.saturating_add(piece.len());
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
              sink.put(", ");
            }
            current = Some(item);
          }
          None => {
            sink.put("]");
            sink.close();
            frames.pop();
          }
        },
        Some(Frame::Object(PrintFrame { rest, first })) => match rest.next() {
          Some(field) => {
            if !core::mem::replace(first, false) {
              sink.put(", ");
            }
            let name = field.name();
            sink.name(readable(name.source().as_ref(), *name.as_span())?);
            sink.put(": ");
            current = Some(field.value());
          }
          None => {
            sink.put("}");
            sink.close();
            frames.pop();
          }
        },
      }
      continue;
    };

    match value {
      ConstInputValue::Null(_) => {
        sink.open(ConstKind::Null, 0);
        sink.put(NULL);
        sink.close();
      }
      ConstInputValue::Boolean(boolean) => {
        sink.open(ConstKind::Boolean, 0);
        sink.put(if boolean.value() { TRUE } else { FALSE });
        sink.close();
      }
      ConstInputValue::Int(int) => {
        sink.open(ConstKind::Int, 0);
        sink.put(readable(int.source().as_ref(), *int.span())?);
        sink.close();
      }
      ConstInputValue::Float(float) => {
        sink.open(ConstKind::Float, 0);
        sink.put(readable(float.source().as_ref(), *float.span())?);
        sink.close();
      }
      ConstInputValue::Enum(member) => {
        sink.open(ConstKind::Enum, 0);
        sink.put(readable(member.source().as_ref(), *member.span())?);
        sink.close();
      }
      ConstInputValue::String(string) => {
        sink.open(ConstKind::String, 0);
        quote_spelling(string.source().as_ref(), sink)
          .map_err(|_| Unprinted::Unreadable(*string.span()))?;
        sink.close();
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
            sink.open(ConstKind::List, 0);
            sink.put(EMPTY_LIST);
            sink.close();
          }
          values => {
            sink.open(ConstKind::List, values.len());
            sink.put("[");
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
            sink.open(ConstKind::Object, 0);
            sink.put(EMPTY_OBJECT);
            sink.close();
          }
          fields => {
            sink.open(ConstKind::Object, fields.len());
            sink.put("{");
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
fn quote_spelling<K: Sink>(spelling: &[u8], sink: &mut K) -> Result<(), StringValueError> {
  sink.put("\"");
  string_value_pieces(spelling, |piece| {
    sink.decoded(piece);
    escape(piece, sink);
    Ok(())
  })?;
  sink.put("\"");
  Ok(())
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
pub(crate) fn escape<K: Sink>(text: &str, sink: &mut K) {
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
    sink.put(&text[clean..at]);
    match short {
      Some(short) => sink.put(short),
      None => {
        // At most U+009F, so the high digit is at most 9.
        let code = u32::from(ch) as usize;
        sink.put("\\u00");
        sink.put(HEX[code >> 4]);
        sink.put(HEX[code & 0xf]);
      }
    }
    clean = at + ch.len_utf8();
  }
  sink.put(&text[clean..]);
}

/// Whether a literal of this measure can be kept: its text — the canonical text and the strings'
/// values after it — no longer than `max_bytes`, so that a `u32` range addresses every byte of it,
/// and its text and its node table each no larger than one allocation can be on this target.
///
/// Asked before anything is reserved or written, the text arena's copy of the canonical text
/// included, so a literal it refuses costs the build its measure and nothing else. The second half
/// is not implied by the first on a 32-bit target, where one allocation stops at `isize::MAX`,
/// about 2 GiB, inside the 4 GiB a `u32` addresses: a string default of 1 GiB holds 2 GiB of text.
pub(super) fn literal_fits(measure: &Measure, max_bytes: u32) -> bool {
  measure
    .bytes
    .checked_add(measure.values)
    .is_some_and(|len| {
      len <= max_bytes as usize
        && Layout::array::<u8>(len).is_ok()
        && Layout::array::<Node>(measure.nodes.saturating_sub(1)).is_ok()
    })
}

/// Builds the literal a declared default is kept as, from the value and its [`Measure`].
///
/// - `null`, `true`, `false`, `[]` and `{}` keep their canonical text as a static string and
///   allocate nothing.
/// - Every other scalar is its canonical text, printed into the one allocation its literal makes,
///   with a string's value decoded again after it.
/// - A list or an object with anything in it is printed through a [`Tree`].
///
/// `None` when [`literal_fits`] refuses the measure at [`MAX_TEXT_BYTES`], when an allocation is
/// refused, and when the print and the measure disagree, which no literal the measure was taken of
/// can make them do. The build refuses each as it refuses a full text arena.
///
/// The canonical text is the one the text arena keeps, and each string's value is shorter than its
/// quoted spelling in it, so the literals together hold less than twice the text the arena does,
/// which [`MAX_TEXT_BYTES`] already bounds. A list's or an object's node table is one node per
/// value of the literal the caller handed in.
pub(super) fn literal<S>(value: &ConstInputValue<S>, measure: &Measure) -> Option<DefaultValue>
where
  S: AsRef<[u8]>,
{
  if !literal_fits(measure, MAX_TEXT_BYTES) {
    return None;
  }
  let len = measure.bytes.checked_add(measure.values)?;
  let (kind, fixed) = match value {
    ConstInputValue::Null(_) => (ConstKind::Null, Some(NULL)),
    ConstInputValue::Boolean(boolean) => (
      ConstKind::Boolean,
      Some(if boolean.value() { TRUE } else { FALSE }),
    ),
    ConstInputValue::List(list) if list.values().is_empty() => (ConstKind::List, Some(EMPTY_LIST)),
    ConstInputValue::Object(object) if object.fields().is_empty() => {
      (ConstKind::Object, Some(EMPTY_OBJECT))
    }
    ConstInputValue::List(_) | ConstInputValue::Object(_) => return tree(value, measure),
    ConstInputValue::Int(_) => (ConstKind::Int, None),
    ConstInputValue::Float(_) => (ConstKind::Float, None),
    ConstInputValue::Enum(_) => (ConstKind::Enum, None),
    ConstInputValue::String(_) => (ConstKind::String, None),
  };
  let (text, canonical_len) = match fixed {
    Some(fixed) => (Cow::Borrowed(fixed), fixed.len()),
    None => {
      let mut text = String::new();
      text.try_reserve_exact(len).ok()?;
      canonical(value, &mut text).ok()?;
      let canonical_len = text.len();
      if let ConstInputValue::String(string) = value {
        // Decoded a second time rather than held apart while the canonical text is printed, so
        // that the text stays the literal's one allocation.
        string_value_pieces(string.source().as_ref(), |piece| {
          text.push_str(piece);
          Ok(())
        })
        .ok()?;
      }
      (Cow::Owned(text), canonical_len)
    }
  };
  // One node, its root, whose canonical text the measure counted, with a string's value after it.
  if measure.nodes != 1 || canonical_len != measure.bytes || text.len() != len {
    return None;
  }
  let span = match kind {
    ConstKind::String => Range32::new(canonical_len as u32, len as u32),
    _ => Range32::new(0, len as u32),
  };
  Some(DefaultValue {
    kind,
    span,
    children: Range32::EMPTY,
    nodes: Box::default(),
    text,
  })
}

/// A list or an object with anything in it, printed through a [`Tree`] sized by its measure.
fn tree<S>(value: &ConstInputValue<S>, measure: &Measure) -> Option<DefaultValue>
where
  S: AsRef<[u8]>,
{
  let len = measure.bytes.checked_add(measure.values)?;
  let mut nodes = Vec::new();
  nodes
    .try_reserve_exact(measure.nodes.checked_sub(1)?)
    .ok()?;
  let mut text = String::new();
  text.try_reserve_exact(len).ok()?;
  let mut values = String::new();
  values.try_reserve_exact(measure.values).ok()?;
  let mut tree = Tree {
    root: SLOT,
    rooted: false,
    nodes,
    text,
    values,
    values_at: measure.bytes,
    containers: Vec::new(),
    leaf: None,
    name: Range32::EMPTY,
    broken: false,
  };
  canonical(value, &mut tree).ok()?;
  tree.finish()
}

/// The index the walk writes the root at: the literal keeps its root inline, not in its table.
const ROOT: u32 = u32::MAX;

/// What a list or an object writes into each slot it reserves, until that child is printed.
const SLOT: Node = Node {
  kind: ConstKind::Null,
  name: Range32::EMPTY,
  span: Range32::EMPTY,
  children: Range32::EMPTY,
};

/// The sink that builds a list's or an object's [`DefaultValue`]: the canonical text as it is
/// printed, each string's value as it is decoded, and one node per value, the root inline and every
/// other value written into the slot its list or object reserved.
///
/// Every offset fits a `u32`: [`literal_fits`] admits a text no longer than [`MAX_TEXT_BYTES`],
/// and every value prints at least one byte of it, so the node count is smaller still.
struct Tree {
  /// The root, once it has opened.
  root: Node,
  /// Whether the root has opened: a second root is a walk the table cannot follow.
  rooted: bool,
  /// Every node but the root. A list or an object reserves its children's slots, after every slot
  /// already taken, when it opens.
  nodes: Vec<Node>,
  /// The canonical text. The strings' values are appended to it once the walk ends.
  text: String,
  /// The strings' values, decoded, in the order the canonical text spells the strings.
  values: String,
  /// The canonical text's length, from the [`Measure`]: where the values will start.
  values_at: usize,
  /// The open lists and objects, innermost last: each one's node, and the slot its next child
  /// takes.
  containers: Vec<(u32, u32)>,
  /// The value opened last, while it is a leaf: a scalar, or an empty list or object.
  leaf: Option<u32>,
  /// The range of the name the next value opens under, when it is an object field's value.
  name: Range32,
  /// Set when the walk calls in an order the table cannot follow, which [`canonical`] never does.
  broken: bool,
}

impl Tree {
  /// Where the value about to be written starts, or ends: in the values for a string, and in the
  /// canonical text for everything else.
  fn cursor(&self, kind: ConstKind) -> u32 {
    let at = match kind {
      ConstKind::String => self.values_at + self.values.len(),
      _ => self.text.len(),
    };
    at as u32
  }

  /// The node at `index`: the root at [`ROOT`], and a slot of the table everywhere else.
  fn node(&self, index: u32) -> Option<&Node> {
    match index {
      ROOT => Some(&self.root),
      index => self.nodes.get(index as usize),
    }
  }

  /// [`Tree::node`], to write.
  fn node_mut(&mut self, index: u32) -> Option<&mut Node> {
    match index {
      ROOT => Some(&mut self.root),
      index => self.nodes.get_mut(index as usize),
    }
  }

  /// The literal, with the strings' values appended after the canonical text: `None` when the walk
  /// left anything open or wrote a canonical text the measure did not count.
  fn finish(mut self) -> Option<DefaultValue> {
    if self.broken
      || !self.rooted
      || self.leaf.is_some()
      || !self.containers.is_empty()
      || self.text.len() != self.values_at
    {
      return None;
    }
    self.text.push_str(&self.values);
    Some(DefaultValue {
      kind: self.root.kind,
      span: self.root.span,
      children: self.root.children,
      nodes: self.nodes.into_boxed_slice(),
      text: Cow::Owned(self.text),
    })
  }
}

impl Sink for Tree {
  #[inline]
  fn put(&mut self, text: &str) {
    self.text.push_str(text);
  }

  #[inline]
  fn name(&mut self, name: &str) {
    let start = self.text.len() as u32;
    self.text.push_str(name);
    self.name = Range32::new(start, self.text.len() as u32);
  }

  fn open(&mut self, kind: ConstKind, entries: usize) {
    if self.leaf.is_some() {
      self.broken = true;
      return;
    }
    let index = match self.containers.last_mut() {
      Some((_, next)) => {
        let index = *next;
        *next += 1;
        index
      }
      None if !self.rooted => {
        self.rooted = true;
        ROOT
      }
      None => {
        // A second root.
        self.broken = true;
        return;
      }
    };
    let start = self.cursor(kind);
    let mut node = Node {
      kind,
      name: core::mem::take(&mut self.name),
      span: Range32::new(start, start),
      children: Range32::EMPTY,
    };
    match entries {
      0 => self.leaf = Some(index),
      entries => {
        let first = self.nodes.len();
        self.nodes.resize(first + entries, SLOT);
        node.children = Range32::new(first as u32, self.nodes.len() as u32);
        self.containers.push((index, first as u32));
      }
    }
    match self.node_mut(index) {
      Some(slot) => *slot = node,
      None => self.broken = true,
    }
  }

  fn close(&mut self) {
    let index = match self.leaf.take() {
      Some(index) => index,
      None => match self.containers.pop() {
        Some((index, next)) => {
          // Every slot the container reserved has been written.
          let filled = self
            .node(index)
            .is_some_and(|node| node.children.end() == next);
          if !filled {
            self.broken = true;
          }
          index
        }
        None => {
          self.broken = true;
          return;
        }
      },
    };
    let Some(kind) = self.node(index).map(|node| node.kind) else {
      self.broken = true;
      return;
    };
    let end = self.cursor(kind);
    if let Some(node) = self.node_mut(index) {
      node.span = Range32::new(node.span.start(), end);
    }
  }

  #[inline]
  fn decoded(&mut self, piece: &str) {
    self.values.push_str(piece);
  }
}

#[cfg(test)]
mod tests;
