//! RFC 8259 JSON in: one text read into an owned [`Tape`], and a view that borrows it.
//!
//! # The shape
//!
//! [`read`] takes the whole text as a `&str` and hands back a [`Tape`] that owns everything it
//! read: one vector of entries in document order, and one string arena holding every string's
//! decoded value and every number's spelling. Nothing borrows the input afterwards, so a driver can
//! reuse the buffer the text arrived in while the tape lives. [`Tape::root`] is the way in, and a
//! [`Value`] is a view that borrows the tape.
//!
//! An array's or an object's entry records where its last descendant ends and how many children it
//! has, so a walk steps over a subtree in one move and knows a container's length without counting
//! it. An object's member is its name's entry followed by its value's entries.
//!
//! # Strict, and the two places that is a choice
//!
//! The grammar is RFC 8259's and nothing else: one value with optional whitespace around it, any
//! value at the top, and no comments, trailing commas, byte order mark, single quotes, unquoted
//! names, `NaN`, `Infinity`, hexadecimal or leading `+`. Whitespace is §2's four characters. A string
//! takes §7's eight two-character escapes and `\u` with four hexadecimal digits, and refuses an
//! unescaped character below U+0020. Two things the RFC leaves to the receiver are refused:
//!
//! - **A name that repeats in one object.** §4 says names SHOULD be unique and that receivers
//!   disagree about what a repeat means: some keep the last, some the first, some report it. A
//!   request whose `variables` names `"id"` twice has two readings, so the reader picks neither.
//!   Names are compared as decoded, so `"a"` and `"a"` are the same name. JSONTestSuite's
//!   `y_object_duplicated_key` rows are accepted there and refused here, on purpose.
//! - **A lone surrogate**: a `\u` escape naming a UTF-16 surrogate that is not one half of a
//!   high-then-low pair. §8.2 says such a string's behaviour is unpredictable; it has no Unicode
//!   scalar value to decode to, and a `&str` cannot hold one.
//!
//! # Numbers are kept as written
//!
//! A number is its text, exactly as the input spelled it, and nothing here decides whether it is an
//! `Int` or a `Float`. That is coercion's, which accepts any integer-valued number in range for an
//! `Int`, as graphql-js does — `1.0` and `1e2` included — and requires a `Float` to be finite. Both
//! readings need the spelling: an `f64` read here would already have lost the integers above 2⁵³
//! and turned `1e400` into an infinity.
//!
//! # Bounded
//!
//! - **Depth.** At most `max_depth` arrays and objects are open at once, [`DEFAULT_MAX_DEPTH`] by
//!   the machine's default, and one more is [`ReadErrorKind::TooDeep`]. The reader is one loop over
//!   an explicit stack, so a level costs a small frame on the heap and no native stack at all, and
//!   a text deeper than the limit is refused at the bracket that would pass it, having read nothing
//!   beyond.
//! - **Entries ≤ input bytes.** Every entry has an input byte of its own: a container its opening
//!   bracket, a string or a name its opening quote, a number or a literal its first character. So
//!   a tape never has more entries than the text has bytes, whatever its shape.
//! - **Arena ≤ input bytes.** A decoded string is never longer than its spelling — the quotes are
//!   not kept, a two-character escape decodes to one byte, `\uXXXX` to at most three and a pair of
//!   them to four — and a number is its spelling.
//! - **Time.** One pass over the input, plus a sort of each object's names when it closes, for the
//!   duplicate check: O(k log k) comparisons for an object of k members, and never a comparison of
//!   every pair, which a client could make quadratic with one wide object.
//! - **One allocation each.** The arena is reserved at the input's length before the first byte is
//!   read, so by the bound above it never grows. The entries, the stack of open arrays and objects
//!   and the open objects' names grow as `std` grows a vector until doubling would pass what one
//!   allocation of them can hold, `isize::MAX` bytes; then to that ceiling, once, and a value or name
//!   that would need one element more is [`ReadErrorKind::TapeTooLarge`] at its first byte, before
//!   any of it is read. So is a text that has committed to more than the tape can hold: a `,`
//!   after an element is refused at the comma when the next element's smallest completion does not
//!   fit (one entry in an array, a name and a value in an object), and so is an object's first
//!   member at its opening quote. [`ReadErrorKind::UnexpectedEnd`] is kept for a text that more
//!   input could still complete within the ceilings. Doubling past it, as `Vec::push` does, would
//!   panic on a 32-bit target instead.
//!
//! Below those ceilings an allocator that refuses aborts the process, as `Vec` and `String` do.
//! The bounds above are stated on the input, and the caller bounds the input: the machine refuses
//! an `operations` field or a plain body past its configured size before the reader sees it.
//!
//! # What it does not decide
//!
//! Anything about GraphQL. That a request's `null` `variables` means the same as leaving them out
//! is the machine's reading of a request, and what a value means for a variable's type is
//! coercion's, which reads the tape through its own view.

use core::fmt;

use std::{string::String, vec::Vec};

use derive_more::{IsVariant, TryUnwrap, Unwrap};

#[cfg(all(test, feature = "std"))]
mod tests;

/// How many arrays and objects [`read`] admits open at once unless told otherwise: 64.
///
/// The machine's `json_max_depth` default. A GraphQL request's JSON is a few levels deep — the
/// envelope, `variables`, and an input object per level a variable's type nests — so 64 is far
/// above anything a schema declares and far below what a caller should want to walk.
pub const DEFAULT_MAX_DEPTH: usize = 64;

/// Reads one JSON text, exactly as RFC 8259 defines one, into an owned [`Tape`].
///
/// `max_depth` is how many arrays and objects may be open at once: `[[1]]` needs 2, a lone scalar
/// needs 0, and [`DEFAULT_MAX_DEPTH`] is the machine's.
///
/// # Errors
///
/// The first [`ReadError`] in the reader's order, which is the input's order except for a
/// repeated name: an object's names are compared when the object closes, so a text with a repeated
/// name early and a syntax error later inside the same object answers the syntax error. That is the
/// one exception: a `,` or a member the tape has no room to complete is refused where it begins,
/// as [`ReadErrorKind::TapeTooLarge`], and not at the input's end. The module header lists what is
/// refused.
///
/// # Examples
///
/// ```
/// use graphql_proto::json::{DEFAULT_MAX_DEPTH, ReadErrorKind, Value, read};
///
/// let tape = read(r#"{"id": 1.0, "tags": ["a\u0062"]}"#, DEFAULT_MAX_DEPTH).unwrap();
/// let Value::Object(mut members) = tape.root() else { unreachable!() };
///
/// let (name, id) = members.next().unwrap();
/// assert_eq!(name, "id");
/// // Kept as written: whether `1.0` is an `Int` is coercion's question.
/// assert_eq!(id.unwrap_number().as_str(), "1.0");
///
/// let (_, tags) = members.next().unwrap();
/// let mut tags = tags.unwrap_array();
/// assert_eq!(tags.len(), 1);
/// assert_eq!(tags.next().unwrap().unwrap_string(), "ab");
///
/// let refused = read(r#"{"a": 1, "a": 2}"#, DEFAULT_MAX_DEPTH).unwrap_err();
/// assert_eq!(refused.kind(), ReadErrorKind::DuplicateKey);
/// assert_eq!(refused.offset(), 9);
/// ```
pub fn read(input: &str, max_depth: usize) -> Result<Tape, ReadError> {
  Reader::new(input, max_depth).document()
}

/// One JSON text, read: every value and name in it, owned.
///
/// Made by [`read`] and read through [`Tape::root`]. It borrows nothing, so it outlives the text it
/// was read from.
#[derive(Debug, Clone)]
pub struct Tape {
  /// Every value and every name, in document order. Never empty: a text has one value.
  entries: Vec<Entry>,
  /// Every string's decoded value and every number's spelling, back to back.
  arena: String,
}

impl Tape {
  /// The text's one top-level value.
  #[inline]
  pub fn root(&self) -> Value<'_> {
    self.value(0)
  }

  /// The value whose entry is at `index`, which is a value's and not a name's.
  fn value(&self, index: usize) -> Value<'_> {
    match self.entries[index] {
      Entry::Null => Value::Null,
      Entry::Bool(value) => Value::Bool(value),
      Entry::Number(text) => Value::Number(Number(self.text(text))),
      Entry::String(text) => Value::String(self.text(text)),
      Entry::Array(extent) => Value::Array(Elements {
        tape: self,
        next: index + 1,
        remaining: extent.len,
      }),
      Entry::Object(extent) => Value::Object(Members {
        tape: self,
        next: index + 1,
        remaining: extent.len,
      }),
    }
  }

  /// Where the entries after the subtree at `index` begin.
  fn after(&self, index: usize) -> usize {
    match self.entries[index] {
      Entry::Array(extent) | Entry::Object(extent) => extent.end,
      Entry::Null | Entry::Bool(_) | Entry::Number(_) | Entry::String(_) => index + 1,
    }
  }

  /// A range of the arena, as the text it is.
  fn text(&self, text: Text) -> &str {
    &self.arena[text.start..text.end]
  }
}

/// One value or one name on a [`Tape`].
#[derive(Debug, Clone, Copy)]
enum Entry {
  Null,
  Bool(bool),
  /// The number's spelling.
  Number(Text),
  /// A string's decoded value, or an object member's decoded name, which is the entry before the
  /// member's value.
  String(Text),
  Array(Extent),
  Object(Extent),
}

/// A range of a [`Tape`]'s arena.
#[derive(Debug, Clone, Copy)]
struct Text {
  start: usize,
  end: usize,
}

/// What an array's or an object's entry knows about its contents.
#[derive(Debug, Clone, Copy)]
struct Extent {
  /// The index one past the container's last descendant, which is where the next sibling is.
  end: usize,
  /// How many elements, or members, it has.
  len: usize,
}

/// One value of a [`Tape`], borrowed from it.
///
/// RFC 8259's six kinds of value. A string is its decoded value; a number is its spelling, as a
/// [`Number`]; an array and an object are iterators over their children, in document order.
#[derive(Debug, Clone, IsVariant, Unwrap, TryUnwrap)]
#[unwrap(ref, ref_mut)]
#[try_unwrap(ref, ref_mut)]
pub enum Value<'t> {
  /// `null`.
  #[unwrap(ignore)]
  #[try_unwrap(ignore)]
  Null,
  /// `true` or `false`.
  Bool(bool),
  /// A number, as the input spelled it.
  Number(Number<'t>),
  /// A string, with its escapes decoded.
  String(&'t str),
  /// An array's elements.
  Array(Elements<'t>),
  /// An object's members, each a decoded name and a value.
  Object(Members<'t>),
}

/// A JSON number, as the input spelled it.
///
/// The text matches RFC 8259 §6's grammar — an optional `-`, an integer part with no leading zero,
/// an optional fraction and an optional exponent — and is nothing more: no range, no precision and
/// no `Int` or `Float` has been decided about it. Two numbers are equal here when their spellings
/// are, so `1.0` and `1` differ.
#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
pub struct Number<'t>(&'t str);

impl<'t> Number<'t> {
  /// The number's text, exactly as the input spelled it.
  #[inline]
  pub const fn as_str(&self) -> &'t str {
    self.0
  }
}

/// An array's elements, in document order. Returned inside [`Value::Array`].
///
/// It knows its length before it is walked, from the array's entry.
#[derive(Clone)]
pub struct Elements<'t> {
  tape: &'t Tape,
  /// The next element's entry.
  next: usize,
  /// How many elements are left.
  remaining: usize,
}

impl<'t> Iterator for Elements<'t> {
  type Item = Value<'t>;

  fn next(&mut self) -> Option<Self::Item> {
    if self.remaining == 0 {
      return None;
    }
    let value = self.tape.value(self.next);
    self.next = self.tape.after(self.next);
    self.remaining -= 1;
    Some(value)
  }

  #[inline]
  fn size_hint(&self) -> (usize, Option<usize>) {
    (self.remaining, Some(self.remaining))
  }
}

impl ExactSizeIterator for Elements<'_> {}

impl core::iter::FusedIterator for Elements<'_> {}

/// Written by hand rather than derived: a derived `Debug` would print the whole tape it borrows,
/// and one that printed the elements would recurse as deep as the array nests.
impl fmt::Debug for Elements<'_> {
  fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
    f.debug_struct("Elements")
      .field("remaining", &self.remaining)
      .finish()
  }
}

/// An object's members, in document order: each its decoded name and its value. Returned inside
/// [`Value::Object`].
///
/// The names are distinct, which [`read`] checked, and the object's length is known before it is
/// walked.
#[derive(Clone)]
pub struct Members<'t> {
  tape: &'t Tape,
  /// The next member's name's entry.
  next: usize,
  /// How many members are left.
  remaining: usize,
}

impl<'t> Iterator for Members<'t> {
  type Item = (&'t str, Value<'t>);

  fn next(&mut self) -> Option<Self::Item> {
    if self.remaining == 0 {
      return None;
    }
    // A member's name is a string entry by construction; anything else would be a tape `read`
    // never builds, and the walk ends there rather than inventing a name.
    let Entry::String(name) = self.tape.entries[self.next] else {
      self.remaining = 0;
      return None;
    };
    let value = self.next + 1;
    let member = (self.tape.text(name), self.tape.value(value));
    self.next = self.tape.after(value);
    self.remaining -= 1;
    Some(member)
  }

  #[inline]
  fn size_hint(&self) -> (usize, Option<usize>) {
    (self.remaining, Some(self.remaining))
  }
}

impl ExactSizeIterator for Members<'_> {}

impl core::iter::FusedIterator for Members<'_> {}

/// Written by hand rather than derived, for the reason [`Elements`]' is.
impl fmt::Debug for Members<'_> {
  fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
    f.debug_struct("Members")
      .field("remaining", &self.remaining)
      .finish()
  }
}

/// Why [`read`] refused its input: what was wrong, and where.
#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
pub struct ReadError {
  kind: ReadErrorKind,
  offset: usize,
}

impl ReadError {
  #[inline]
  const fn new(kind: ReadErrorKind, offset: usize) -> Self {
    Self { kind, offset }
  }

  /// What was wrong.
  #[inline]
  pub const fn kind(&self) -> ReadErrorKind {
    self.kind
  }

  /// The byte offset in the input where the reader stopped.
  ///
  /// The offending byte for most kinds. For [`ReadErrorKind::UnexpectedEnd`] it is the input's
  /// length; for an escape it is the escape's backslash; for [`ReadErrorKind::DuplicateKey`] it is
  /// the opening quote of the first name that repeats an earlier one; for
  /// [`ReadErrorKind::TooDeep`] it is the bracket that would have opened one level too many; and
  /// for [`ReadErrorKind::TapeTooLarge`] it is the first byte of the value or name that did not
  /// fit, or the `,` after which the next element could not.
  #[inline]
  pub const fn offset(&self) -> usize {
    self.offset
  }
}

impl fmt::Display for ReadError {
  fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
    write!(f, "{} at byte {}", self.kind, self.offset)
  }
}

impl core::error::Error for ReadError {}

/// What was wrong with a JSON text [`read`] refused.
///
/// `#[non_exhaustive]`: what the reader refuses is its own vocabulary and may grow, so a release
/// may add a variant without breaking a caller's `match`.
#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash, IsVariant)]
#[non_exhaustive]
pub enum ReadErrorKind {
  /// The input ended where the grammar needs more: inside a value, a string or an escape, or
  /// before the one value a text must hold.
  UnexpectedEnd,
  /// A byte the grammar does not allow where it stands: one that begins no value, or a missing
  /// `,`, `:`, `]` or `}`, or a literal that is not `true`, `false` or `null`.
  UnexpectedByte,
  /// Something other than whitespace after the text's one value.
  TrailingContent,
  /// A number §6's grammar does not admit: a leading zero, or no digit where one is due after
  /// `-`, `.`, `e` or the exponent's sign.
  InvalidNumber,
  /// A character below U+0020 inside a string, unescaped.
  ControlCharacter,
  /// An escape §7 does not define, or a `\u` without four hexadecimal digits.
  InvalidEscape,
  /// A `\u` escape naming a UTF-16 surrogate that is not one half of a high-then-low pair.
  LoneSurrogate,
  /// A name that repeats an earlier name of the same object, compared as decoded.
  DuplicateKey,
  /// More arrays and objects open at once than `max_depth` admits.
  TooDeep,
  /// More than one allocation can hold on this target: the tape's entries, the stack of open arrays
  /// and objects, or the names of the open objects would pass `isize::MAX` bytes.
  ///
  /// A limit of the representation, not of RFC 8259 and not one a caller sets. Each of the three
  /// is refused at its own ceiling, before the push that would pass it, and nowhere below it: an
  /// allocator that refuses memory below a ceiling aborts the process, as `std`'s collections do.
  /// On a 32-bit target, where one allocation stops near 2 GiB, a text of more than a hundred
  /// megabytes can reach one.
  TapeTooLarge,
}

impl fmt::Display for ReadErrorKind {
  fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
    f.write_str(match self {
      Self::UnexpectedEnd => "the JSON text ends where the grammar needs more",
      Self::UnexpectedByte => "a byte the JSON grammar does not allow here",
      Self::TrailingContent => "more than whitespace after the JSON text's one value",
      Self::InvalidNumber => "a number the JSON grammar does not admit",
      Self::ControlCharacter => "an unescaped control character in a string",
      Self::InvalidEscape => "an escape JSON does not define",
      Self::LoneSurrogate => "a \\u escape naming half of a surrogate pair alone",
      Self::DuplicateKey => "a name repeated in one object",
      Self::TooDeep => "more arrays and objects open at once than the reader admits",
      Self::TapeTooLarge => "more than one allocation on this target can hold",
    })
  }
}

/// The reader's state, for one text.
struct Reader<'i> {
  input: &'i str,
  bytes: &'i [u8],
  /// The next byte to read.
  at: usize,
  max_depth: usize,
  entries: Vec<Entry>,
  arena: String,
  /// One frame per open array or object.
  stack: Vec<Frame>,
  /// The names of every object still open, outermost first, so a closing object's own names are
  /// the stack's top run.
  names: Vec<Name>,
  /// The most entries the tape may hold: [`MAX_ENTRIES`], which only a test lowers.
  entry_limit: usize,
  /// The most frames the stack may hold: [`MAX_FRAMES`], which only a test lowers.
  frame_limit: usize,
  /// The most names [`names`](Self::names) may hold: [`MAX_NAMES`], which only a test lowers.
  name_limit: usize,
}

/// The most bytes one allocation can hold on this target: `isize::MAX`, about 2 GiB on a 32-bit
/// target.
const MAX_ALLOCATION_BYTES: usize = isize::MAX as usize;

/// The most entries one allocation of them can hold on this target.
const MAX_ENTRIES: usize = MAX_ALLOCATION_BYTES / core::mem::size_of::<Entry>();

/// The most frames one allocation of them can hold on this target, which only a `max_depth` above
/// it lets a text reach.
const MAX_FRAMES: usize = MAX_ALLOCATION_BYTES / core::mem::size_of::<Frame>();

/// The most names one allocation of them can hold on this target.
const MAX_NAMES: usize = MAX_ALLOCATION_BYTES / core::mem::size_of::<Name>();

/// An array or object [`Reader`] has opened and not yet closed.
struct Frame {
  /// Where its entry is.
  entry: usize,
  /// How many elements, or members, are complete.
  len: usize,
  object: bool,
  /// Where its names begin in [`Reader::names`].
  names: usize,
}

/// One name of an open object.
#[derive(Clone, Copy)]
struct Name {
  text: Text,
  /// The offset of its opening quote, which is where a repeat is reported.
  at: usize,
}

impl<'i> Reader<'i> {
  /// A reader at the start of `input`, its tables empty and their ceilings the target's.
  fn new(input: &'i str, max_depth: usize) -> Self {
    Self {
      input,
      bytes: input.as_bytes(),
      at: 0,
      max_depth,
      entries: Vec::new(),
      // The arena is never longer than the input, so this is its one allocation.
      arena: String::with_capacity(input.len()),
      stack: Vec::new(),
      names: Vec::new(),
      entry_limit: MAX_ENTRIES,
      frame_limit: MAX_FRAMES,
      name_limit: MAX_NAMES,
    }
  }

  /// Reads the text's one value, and refuses anything but whitespace after it.
  ///
  /// One loop and no recursion: the outer loop reads a value's first token, and a container's
  /// opening pushes a frame and goes round for its first child; the inner loop runs after each
  /// complete value, counting it into the open container and reading the `,` that asks for the
  /// next child or the bracket that completes the container, which is itself a complete value one
  /// level up.
  fn document(mut self) -> Result<Tape, ReadError> {
    'value: loop {
      self.skip_whitespace();
      let at = self.at;
      match self.bytes.get(at).copied() {
        Some(b'[') => {
          self.open(at, false)?;
          self.skip_whitespace();
          if self.peek() == Some(b']') {
            self.at += 1;
            self.close();
          } else {
            continue 'value;
          }
        }
        Some(b'{') => {
          self.open(at, true)?;
          self.skip_whitespace();
          if self.peek() == Some(b'}') {
            self.at += 1;
            self.close();
          } else {
            self.name()?;
            continue 'value;
          }
        }
        Some(b'"') => {
          self.entry_room(at)?;
          self.at = at + 1;
          let text = self.string()?;
          self.push_entry(Entry::String(text), at)?;
        }
        Some(b't') => self.literal(b"true", Entry::Bool(true))?,
        Some(b'f') => self.literal(b"false", Entry::Bool(false))?,
        Some(b'n') => self.literal(b"null", Entry::Null)?,
        Some(b'-' | b'0'..=b'9') => self.number()?,
        Some(_) => return Err(ReadError::new(ReadErrorKind::UnexpectedByte, at)),
        None => return Err(self.end()),
      }

      loop {
        let Some(frame) = self.stack.last_mut() else {
          self.skip_whitespace();
          if self.at < self.bytes.len() {
            return Err(ReadError::new(ReadErrorKind::TrailingContent, self.at));
          }
          return Ok(Tape {
            entries: self.entries,
            arena: self.arena,
          });
        };
        frame.len += 1;
        let object = frame.object;

        self.skip_whitespace();
        let at = self.at;
        match self.bytes.get(at).copied() {
          Some(b',') => {
            // A comma commits the text to another element, so it is refused here when the
            // smallest completion cannot fit: a value in an array, a name and a value in an object.
            if object {
              self.member_room(at)?;
            } else {
              self.entry_room(at)?;
            }
            self.at = at + 1;
            if object {
              self.skip_whitespace();
              self.name()?;
            }
            continue 'value;
          }
          Some(b']') if !object => {
            self.at = at + 1;
            self.close();
          }
          Some(b'}') if object => {
            self.repeated_name()?;
            self.at = at + 1;
            self.close();
          }
          Some(_) => return Err(ReadError::new(ReadErrorKind::UnexpectedByte, at)),
          None => return Err(self.end()),
        }
      }
    }
  }

  /// Opens an array or an object at `at`, which holds its bracket.
  fn open(&mut self, at: usize, object: bool) -> Result<(), ReadError> {
    if self.stack.len() >= self.max_depth {
      return Err(ReadError::new(ReadErrorKind::TooDeep, at));
    }
    // Every refusal comes before any growth: the stack's, too, so that a full stack does not cost
    // the tape a reservation the refusal then discards.
    room(&self.stack, self.frame_limit, at)?;
    self.at = at + 1;
    let entry = self.entries.len();
    let open = Extent { end: 0, len: 0 };
    self.push_entry(
      if object {
        Entry::Object(open)
      } else {
        Entry::Array(open)
      },
      at,
    )?;
    let frame = Frame {
      entry,
      len: 0,
      object,
      names: self.names.len(),
    };
    push_within(&mut self.stack, frame, self.frame_limit, at)
  }

  /// Appends the entry of the value or name whose first byte is at `at`, or refuses it there when
  /// the tape is at its ceiling.
  fn push_entry(&mut self, entry: Entry, at: usize) -> Result<(), ReadError> {
    push_within(&mut self.entries, entry, self.entry_limit, at)
  }

  /// Refuses the value or name whose first byte is at `at` when the tape is at its ceiling: there,
  /// before any of it is read, as a container is refused at its bracket, so that an input ending
  /// inside it is not taken for one that more input could complete. The push after the read asks
  /// again, and is what holds the ceiling. An array's comma asks it too, at the comma, for the
  /// value it commits to.
  fn entry_room(&self, at: usize) -> Result<(), ReadError> {
    room(&self.entries, self.entry_limit, at)
  }

  /// Refuses an object member whose first byte is at `at`, an opening quote or the comma before
  /// it, when the tape has no room for its smallest completion: the name and its value, two
  /// entries, and one name on the stack. The member is committed to there, so an input ending
  /// inside it is not an end that more input could mend.
  fn member_room(&self, at: usize) -> Result<(), ReadError> {
    room_for(&self.entries, 2, self.entry_limit, at)?;
    room(&self.names, self.name_limit, at)
  }

  /// Closes the innermost open array or object, whose closing bracket has been read: its entry
  /// learns where its subtree ends and how many children it has, and its names leave the stack.
  fn close(&mut self) {
    let Some(frame) = self.stack.pop() else {
      return;
    };
    let extent = Extent {
      end: self.entries.len(),
      len: frame.len,
    };
    self.entries[frame.entry] = if frame.object {
      Entry::Object(extent)
    } else {
      Entry::Array(extent)
    };
    self.names.truncate(frame.names);
  }

  /// Refuses the innermost open object if one of its names repeats another.
  ///
  /// The names are sorted, so a repeat is a neighbour: O(k log k) comparisons for k names, where
  /// comparing every pair would be k² and is what one wide object would buy a client. Ties sort by
  /// offset, so the offset reported is the first name in document order that repeats an earlier
  /// one. The sort reorders the names in place, and nothing reads them after: the object is about
  /// to close and its names to leave the stack.
  fn repeated_name(&mut self) -> Result<(), ReadError> {
    let Some(frame) = self.stack.last() else {
      return Ok(());
    };
    let names = &mut self.names[frame.names..];
    if names.len() < 2 {
      return Ok(());
    }
    let arena = self.arena.as_str();
    let text = |name: &Name| &arena[name.text.start..name.text.end];
    names.sort_unstable_by(|a, b| text(a).cmp(text(b)).then(a.at.cmp(&b.at)));
    let mut first: Option<usize> = None;
    for pair in names.windows(2) {
      if text(&pair[0]) == text(&pair[1]) {
        first = Some(first.map_or(pair[1].at, |at| at.min(pair[1].at)));
      }
    }
    match first {
      Some(at) => Err(ReadError::new(ReadErrorKind::DuplicateKey, at)),
      None => Ok(()),
    }
  }

  /// Reads one member's name and the `:` after it, at a position that has had its whitespace
  /// skipped.
  fn name(&mut self) -> Result<(), ReadError> {
    let at = self.at;
    match self.bytes.get(at).copied() {
      Some(b'"') => {}
      Some(_) => return Err(ReadError::new(ReadErrorKind::UnexpectedByte, at)),
      None => return Err(self.end()),
    }
    self.member_room(at)?;
    self.at = at + 1;
    let text = self.string()?;

    // The colon is read before either vector grows, so that no refusal follows a growth: the rooms
    // for the name and its value were checked at the quote, and nothing after the colon can refuse.
    self.skip_whitespace();
    let colon = self.at;
    match self.bytes.get(colon).copied() {
      Some(b':') => {}
      Some(_) => return Err(ReadError::new(ReadErrorKind::UnexpectedByte, colon)),
      None => return Err(self.end()),
    }
    self.push_entry(Entry::String(text), at)?;
    push_within(&mut self.names, Name { text, at }, self.name_limit, at)?;
    self.at = colon + 1;
    Ok(())
  }

  /// Reads a string whose opening quote has been read, through its closing quote, and appends its
  /// decoded value to the arena.
  ///
  /// The runs between escapes are copied whole. Each run ends at a `"`, a `\` or a control
  /// character, all of them ASCII, so both ends of a run are character boundaries of the input.
  fn string(&mut self) -> Result<Text, ReadError> {
    let input = self.input;
    let bytes = self.bytes;
    let start = self.arena.len();
    let mut run = self.at;
    loop {
      let Some(found) = bytes.get(run..).and_then(|rest| {
        rest
          .iter()
          .position(|&byte| byte == b'"' || byte == b'\\' || byte < 0x20)
      }) else {
        return Err(self.end());
      };
      let at = run + found;
      self.arena.push_str(&input[run..at]);
      match bytes[at] {
        b'"' => {
          self.at = at + 1;
          return Ok(Text {
            start,
            end: self.arena.len(),
          });
        }
        b'\\' => run = self.escape(at)?,
        _ => return Err(ReadError::new(ReadErrorKind::ControlCharacter, at)),
      }
    }
  }

  /// Decodes the escape whose backslash is at `at` into the arena, and returns the offset after it.
  fn escape(&mut self, at: usize) -> Result<usize, ReadError> {
    let decoded = match self.bytes.get(at + 1).copied() {
      Some(b'"') => '"',
      Some(b'\\') => '\\',
      Some(b'/') => '/',
      Some(b'b') => '\u{8}',
      Some(b'f') => '\u{c}',
      Some(b'n') => '\n',
      Some(b'r') => '\r',
      Some(b't') => '\t',
      Some(b'u') => return self.unicode(at),
      Some(_) => return Err(ReadError::new(ReadErrorKind::InvalidEscape, at)),
      None => return Err(self.end()),
    };
    self.arena.push(decoded);
    Ok(at + 2)
  }

  /// Decodes the `\u` escape whose backslash is at `at`, with the low half of a surrogate pair when
  /// it names a high one, and returns the offset after it.
  ///
  /// A code unit's first two digits settle what it names: `D8` to `DB` a high surrogate, `DC` to
  /// `DF` a low one, and anything else a character. Each decision is taken at the byte that settles
  /// it, so the input ending is an end only while what has arrived could still be completed.
  fn unicode(&mut self, at: usize) -> Result<usize, ReadError> {
    let lead = self.hex(at, 0..2)?;
    let (scalar, after) = match lead {
      0xD8..=0xDB => {
        let high = (lead << 8) | self.hex(at, 2..4)?;
        // A high surrogate names nothing alone: the next six bytes must be a `\u` escape of a low
        // one, and the two together name one character past U+FFFF. A byte that is there and rules
        // the low half out leaves the high half alone: no backslash, no `u`, a first digit other
        // than `D`, or a second outside `C` to `F`.
        let second = at + 6;
        for (offset, expected) in [(second, b'\\'), (second + 1, b'u')] {
          match self.bytes.get(offset).copied() {
            Some(byte) if byte == expected => {}
            Some(_) => return Err(ReadError::new(ReadErrorKind::LoneSurrogate, at)),
            None => return Err(self.end()),
          }
        }
        if self.hex(second, 0..1)? != 0xD {
          return Err(ReadError::new(ReadErrorKind::LoneSurrogate, at));
        }
        let next = self.hex(second, 1..2)?;
        if !(0xC..=0xF).contains(&next) {
          return Err(ReadError::new(ReadErrorKind::LoneSurrogate, at));
        }
        let low = 0xD000 | (next << 8) | self.hex(second, 2..4)?;
        let scalar = 0x1_0000 + ((u32::from(high) - 0xD800) << 10) + (u32::from(low) - 0xDC00);
        (scalar, second + 6)
      }
      // A low half with no high one before it, whatever its last two digits are.
      0xDC..=0xDF => return Err(ReadError::new(ReadErrorKind::LoneSurrogate, at)),
      _ => (u32::from((lead << 8) | self.hex(at, 2..4)?), at + 6),
    };
    // Every value reaching here is a scalar value: a code unit outside the surrogates, or a pair
    // put together above. The `None` arm answers what cannot happen rather than panicking on it.
    match char::from_u32(scalar) {
      Some(decoded) => {
        self.arena.push(decoded);
        Ok(after)
      }
      None => Err(ReadError::new(ReadErrorKind::LoneSurrogate, at)),
    }
  }

  /// Reads `digits` of the four hexadecimal digits of the `\u` escape whose backslash is at `at`, in
  /// order, and returns their value. Each is decided as it arrives: a byte that is not a digit is
  /// [`ReadErrorKind::InvalidEscape`] at the backslash, and the input ending first is an end.
  fn hex(&self, at: usize, digits: core::ops::Range<usize>) -> Result<u16, ReadError> {
    let mut value = 0u16;
    for offset in digits {
      let digit = match self.bytes.get(at + 2 + offset).copied() {
        Some(byte @ b'0'..=b'9') => byte - b'0',
        Some(byte @ b'a'..=b'f') => byte - b'a' + 10,
        Some(byte @ b'A'..=b'F') => byte - b'A' + 10,
        Some(_) => return Err(ReadError::new(ReadErrorKind::InvalidEscape, at)),
        None => return Err(self.end()),
      };
      value = (value << 4) | u16::from(digit);
    }
    Ok(value)
  }

  /// Reads `word`, whose first byte is at the cursor, and pushes `entry` for it.
  fn literal(&mut self, word: &[u8], entry: Entry) -> Result<(), ReadError> {
    let at = self.at;
    self.entry_room(at)?;
    for (offset, &expected) in word.iter().enumerate() {
      match self.bytes.get(at + offset).copied() {
        Some(byte) if byte == expected => {}
        Some(_) => return Err(ReadError::new(ReadErrorKind::UnexpectedByte, at + offset)),
        None => return Err(self.end()),
      }
    }
    self.at = at + word.len();
    self.push_entry(entry, at)
  }

  /// Reads a number, whose first byte (`-` or a digit) is at the cursor, and keeps its spelling.
  ///
  /// §6's grammar, and only it: `-`? then `0` or a nonzero digit and more digits, then `.` and at
  /// least one digit, then `e` or `E`, a sign, and at least one digit, the last two parts each
  /// optional. A digit after a leading `0` is refused here rather than read as a second value.
  fn number(&mut self) -> Result<(), ReadError> {
    let input = self.input;
    let bytes = self.bytes;
    let start = self.at;
    self.entry_room(start)?;
    let mut at = start;
    if bytes.get(at) == Some(&b'-') {
      at += 1;
    }
    match bytes.get(at).copied() {
      Some(b'0') => {
        at += 1;
        if let Some(b'0'..=b'9') = bytes.get(at).copied() {
          return Err(ReadError::new(ReadErrorKind::InvalidNumber, at));
        }
      }
      Some(b'1'..=b'9') => at = digits(bytes, at + 1),
      Some(_) => return Err(ReadError::new(ReadErrorKind::InvalidNumber, at)),
      None => return Err(self.end()),
    }
    if bytes.get(at) == Some(&b'.') {
      at = self.required_digits(at + 1)?;
    }
    if let Some(b'e' | b'E') = bytes.get(at).copied() {
      at += 1;
      if let Some(b'+' | b'-') = bytes.get(at).copied() {
        at += 1;
      }
      at = self.required_digits(at)?;
    }

    let text = Text {
      start: self.arena.len(),
      end: self.arena.len() + (at - start),
    };
    self.arena.push_str(&input[start..at]);
    self.push_entry(Entry::Number(text), start)?;
    self.at = at;
    Ok(())
  }

  /// Reads at least one digit at `at`, and every digit after it, and returns the offset past them.
  fn required_digits(&self, at: usize) -> Result<usize, ReadError> {
    match self.bytes.get(at).copied() {
      Some(b'0'..=b'9') => Ok(digits(self.bytes, at + 1)),
      Some(_) => Err(ReadError::new(ReadErrorKind::InvalidNumber, at)),
      None => Err(self.end()),
    }
  }

  /// Steps over §2's four whitespace characters: space, tab, line feed and carriage return.
  fn skip_whitespace(&mut self) {
    while let Some(b' ' | b'\t' | b'\n' | b'\r') = self.bytes.get(self.at).copied() {
      self.at += 1;
    }
  }

  fn peek(&self) -> Option<u8> {
    self.bytes.get(self.at).copied()
  }

  /// The input ran out: [`ReadErrorKind::UnexpectedEnd`], at the input's length.
  fn end(&self) -> ReadError {
    ReadError::new(ReadErrorKind::UnexpectedEnd, self.bytes.len())
  }
}

/// The offset past the run of ASCII digits starting at `at`.
fn digits(bytes: &[u8], mut at: usize) -> usize {
  while let Some(b'0'..=b'9') = bytes.get(at).copied() {
    at += 1;
  }
  at
}

/// Refuses with [`ReadErrorKind::TapeTooLarge`] at `at` when `table` already holds `limit`
/// elements, its ceiling.
fn room<T>(table: &[T], limit: usize, at: usize) -> Result<(), ReadError> {
  if table.len() >= limit {
    return Err(ReadError::new(ReadErrorKind::TapeTooLarge, at));
  }
  Ok(())
}

/// Refuses with [`ReadErrorKind::TapeTooLarge`] at `at` when `table`, whose ceiling is `limit`
/// elements, has room for fewer than `additional` more.
fn room_for<T>(table: &[T], additional: usize, limit: usize, at: usize) -> Result<(), ReadError> {
  if limit.saturating_sub(table.len()) < additional {
    return Err(ReadError::new(ReadErrorKind::TapeTooLarge, at));
  }
  Ok(())
}

/// Appends `element` to `table`, whose ceiling is `limit` elements, growing it as
/// [`reserve_within`] does; or, when the table is at its ceiling, refuses with
/// [`ReadErrorKind::TapeTooLarge`] at `at` before anything grows.
fn push_within<T>(
  table: &mut Vec<T>,
  element: T,
  limit: usize,
  at: usize,
) -> Result<(), ReadError> {
  room(table, limit, at)?;
  reserve_within(table, 1, limit);
  table.push(element);
  Ok(())
}

// The growth rule below is the schema build's (`smear-compiler`'s interner), which is private to
// that crate.

/// The capacity a table grows to when it needs room for `additional` more elements and its
/// stated limit is `limit`: doubled below the limit, as `std` grows a vector, and the limit itself
/// where doubling would pass it. That last growth is one reallocation, and the table grows no more
/// until the limit refuses; growing by the need there instead would copy the whole table on every
/// growth between half the limit and the limit.
///
/// `first` is `std`'s first capacity for the element, so that a table below its limit grows
/// exactly as `std` grows one. The caller has checked `len + additional` against `limit`, so the
/// capacity never passes the limit, a table already at its limit is never asked to grow, and no
/// growth can overflow capacity, as `std`'s doubling does on a 32-bit target past a gigabyte. The
/// reservation is `std`'s and infallible: an allocator refusal aborts.
fn grown_capacity(
  len: usize,
  capacity: usize,
  additional: usize,
  first: usize,
  limit: usize,
) -> usize {
  let needed = len.saturating_add(additional);
  if needed <= capacity {
    return capacity;
  }
  needed.max(capacity.saturating_mul(2).max(first).min(limit))
}

/// `std`'s first capacity for a vector of `T`: 8 for bytes, 4 for an element up to a kilobyte, and
/// 1 past that.
const fn first_capacity<T>() -> usize {
  match core::mem::size_of::<T>() {
    1 => 8,
    size if size <= 1024 => 4,
    _ => 1,
  }
}

/// Makes room for `additional` more elements of a table whose stated limit is `limit`, as
/// [`grown_capacity`] sizes it.
///
/// A table whose spare capacity already covers the request, which is most requests, answers at
/// once.
#[inline]
fn reserve_within<T>(table: &mut Vec<T>, additional: usize, limit: usize) {
  if table.capacity() - table.len() >= additional {
    return;
  }
  let target = grown_capacity(
    table.len(),
    table.capacity(),
    additional,
    first_capacity::<T>(),
    limit,
  );
  table.reserve_exact(target - table.len());
}
