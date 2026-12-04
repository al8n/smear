//! JSON: draft §7.2.1's serialisation of the draft §7.1 response this crate builds, and
//! [`read`], RFC 8259's reader for the JSON a request arrives in.
//!
//! # The reader
//!
//! [`read`] takes one JSON text as a `&str` and hands back a [`Tape`]: one vector of entries and one
//! string arena, owned, so it outlives the buffer the text arrived in. [`Tape::root`] is a
//! [`Value`] that borrows it. The reader is strict where RFC 8259 leaves a choice — a name repeated
//! in one object and a lone surrogate escape are both refused — and it keeps a number as the input
//! spelled it, as a [`Number`], because whether `1.0` is an `Int` is coercion's question. It is one
//! loop over an explicit stack, bounded by `max_depth` ([`DEFAULT_MAX_DEPTH`] is the machine's 64),
//! and a tape never has more entries, or more arena bytes, than the text has bytes. [`ReadError`]
//! says what was wrong and at which byte.
//!
//! Everything below this section is about the writer.
//!
//! # Why the writer is here, and the part that is not
//!
//! The writer was a module of `smear`, above both the response and the materialised value tree. It
//! moved into this crate when the server's machine needed it below the facade: `smear` mounts the
//! machine, the machine depends on this crate, and Cargo refuses a package cycle. `smear`
//! re-exports this module whole as `smear::json`, so no path a consumer writes changed.
//!
//! It still does not write a driver's leaf. [`Values`](crate::Values) asks eight structural
//! questions and none of them is *write this*, so a leaf reaches the writer through the closure
//! [`write_response_with`] and [`write_request_error_result_with`] take, which the driver supplies.
//!
//! **Four items stayed in `smear`**, beside its `materialized-numbers`: the `WriteJson` trait, for
//! a value that can write itself; `write_response` and `write_request_error_result`, the two doors
//! that take one instead of a closure; and `json::materialized`, the trait's implementation for the
//! materialised value tree. The orphan rule decides it. The value tree is `smear-parser`'s, so the
//! implementation can live only with the trait, and a trait here would have needed the value tree
//! here, behind a feature this crate does not have. A closure is all the server's machine needs,
//! and it is what a driver whose values are handles into its own table writes anyway.
//!
//! # What the writer refuses to guess
//!
//! Three of JSON's edges are decisions rather than mechanics, and each one is taken here on the
//! record rather than inherited:
//!
//! - **Integers beyond draft §3.5.1's 32-bit `Int` are written as JSON strings**, which is what
//!   `BigInt`-style custom scalars already do. [`Json::int_leaf`] is the rule; [`Json::number`] is
//!   the plain JSON number a `line`, a `column` or a response-path index needs, and the two are
//!   separate methods so that neither can be reached by accident.
//! - **A non-finite `Float` is refused**, not written. Draft §3.5.2 makes a `Float` a *finite*
//!   double and JSON has no spelling for the others; see [`Json::double`] for why this is not
//!   symmetrical with the integer rule.
//! - **No `\u` escape is ever emitted above U+001F**, so no surrogate escape — paired or lone —
//!   can appear in this writer's output at all. [`Json::string`] has the argument.
//!
//! # What it costs
//!
//! Every entry point writes into a caller's [`core::fmt::Write`], strings are escaped as they
//! stream past, and the two number formatters ([`itoa`] and [`zmij`], both `#![no_std]` with zero
//! dependencies) render into stack buffers. Nothing here buffers the response, and no leaf, no key
//! and no message is ever assembled before it is written.
//!
//! **Four `Vec`s, and each is the answer to a cost a remote client chooses.** This module claimed
//! "nothing on the heap" when it was first written, and the claim was kept by spending the
//! resources a client can drive instead — the native stack, a walk of the document per error, and a
//! re-climb of the response tree per path segment — which is the wrong trade in every case:
//!
//! - `data` is written by an **explicit work stack**, one frame per open container, so the native
//!   stack does not grow with the response. It used to recurse, which put the depth of an
//!   attacker-shaped response on the native stack at the last stage of a pipeline that had
//!   deliberately kept it off — draft §6.3's collection walk runs on an explicit stack for exactly
//!   this reason, and a budget on what the executor *retains* says nothing about what a serialiser
//!   *recurses through*. The frames cost one allocation per response, sized by its depth, and a
//!   response whose `data` is a leaf or a null allocates nothing.
//! - Draft §7.1.2's `line` and `column` are resolved through a **checkpoint index over the
//!   document**, built once on the first location and never rebuilt. Deriving them by walking the
//!   prefix made a response with *k* errors quadratic in the document, which is a remotely
//!   triggerable cost precisely when a service is already degraded. The index is three words per
//!   256 bytes of document — 24 bytes per 256 on a 64-bit target, and flat, so that no shape a
//!   client can send amplifies it — and a response with no locations never builds it.
//! - Every error's **response path** is turned around into one buffer that serves the whole
//!   response, sized from a depth the executor recorded, rather than into a fresh unhinted `Vec`
//!   per error.
//! - A **materialised value** is walked on an explicit stack of its own, for the same reason `data`
//!   is and against a depth that is bounded by even less: a value lives *inside* one response
//!   position, so nothing in this stack — not [`Response::depth`](crate::Response::depth), not
//!   this crate's ceilings, not the parser's nesting limit — has ever looked at how deep one is.
//!   `smear::json::materialized` has that argument and the numbers.
//!
//! # What can grow without bound, and the argument that this list is all of it
//!
//! **Read this before adding anything to the enumeration below, because the enumeration is the
//! part that keeps failing.** Four rounds of review found four costs here, and every one of them
//! got past an instrument that had been written, carefully, for the round before: an allocation pin
//! could not see a byte walk, a traversal counter could not see reallocation, a native-stack gate
//! stayed green on a heap buffer doubling to 64 MiB, and an enumeration of every allocation could
//! not see a recursion. Each instrument was right about its own axis. What was wrong each time was
//! the belief that the axis was the only one.
//!
//! So the list is argued from what a function *is* rather than from what the last defect was. A
//! serialiser is a pure function of a value and a sink, and what such a function can spend is:
//!
//! 1. **Automatic storage — the native stack.** Grows with recursion depth. Exhausting it is not an
//!    error a caller sees: the guard page faults and the process aborts, mid-response, after the
//!    status line and part of the body have gone to the client. Rust offers no fallible form, so
//!    the only bounds are *do not recurse* and *bound the depth first*.
//! 2. **Dynamic storage — the heap.** Grows with container capacity. `try_reserve` makes exhausting
//!    it an answer; `push`, `reserve` and `with_capacity` make it the same abort as (1).
//! 3. **CPU time.** Superlinear work over an input a client shapes. It does not kill the process,
//!    it makes the service the amplifier — the axis the quadratic prefix walk lived on and the one
//!    an allocation pin is structurally blind to.
//! 4. **Bytes handed to the sink.** Output amplification. The sink is the caller's, so exhausting
//!    it is the caller's, but the expansion factor is this module's choice, and it is a constant:
//!    at most six output bytes per byte of string content, where a control character becomes
//!    `\u00XX`; two per container; and a bounded rendering per number.
//!
//! The first two kill the process and the last two degrade it, which is why the enumeration below
//! has a column for the first two and a sentence for the others.
//!
//! And the two that are listed to be closed rather than tracked. **Operating-system resources** —
//! descriptors, handles, threads, locks — is empty by construction: the writer's whole import list
//! is [`core::fmt`], `std::vec::Vec`, [`itoa`], [`zmij`] and `smear-lexer`'s
//! [`string_value_pieces_from_str`], and it opens, spawns and locks nothing. **Non-termination** is
//! not a fifth resource but a way of making any of the four infinite, and it needs a cycle: the
//! response tree is the executor's slabs, which are a tree by construction, and a materialised
//! value is an owned tree over `Vec` with no shared and no interior-mutable node, so neither can
//! contain one. A driver's own leaf writer can, and that is the driver's.
//!
//! **Static storage is deliberately not on the list, and it is the one to check next.** A `Vec` in
//! a `static` or a thread-local is (2) plus *retention*: a peak that is freed with the call is
//! bounded by one call and a cached one is not. This module has no such state — the only
//! thread-locals it declares are the `#[cfg(test)]` counters, which are `Cell<u64>` — and every
//! buffer below is a local, freed when the write returns.
//!
//! # The enumeration, which is the two fatal axes crossed with every function on the path
//!
//! An axis list is worth only as much as the extent it is crossed with, and that is precisely how
//! the previous enumeration failed: it was complete over {heap} × {`json::response`}, and the
//! defect that survived it was at {native stack} × {`json::materialized`}. So both columns:
//!
//! | growth point | axis | what bounds it | on refusal |
//! |---|---|---|---|
//! | `response::write_node`'s frame stack | heap | the response's depth, recorded by the executor | one `try_reserve_exact`, [`Error::Allocation`] |
//! | `write_response_with`'s `segments` | heap | the deepest error path in the response | one `try_reserve` per path, [`Error::Allocation`] |
//! | `response::Locations`'s checkpoints | heap | the document's length | one `try_reserve_exact`, [`Error::Allocation`] |
//! | `smear::json::materialized`'s value stack | heap | the value's own nesting, which nothing recorded | `try_reserve` per level, amortised, [`Error::Allocation`] |
//! | every walk in this module, and the value walk | native stack | **nothing recurses**: `write_node`, the value walk, the string-cooking walk `smear-lexer` runs for it, the location arithmetic and the escape scan are loops, and the only frame locals that are not words are [`itoa`]'s and [`zmij`]'s fixed buffers | — |
//! | the caller's `write_leaf` and `Display` | both | the caller's | the caller's |
//!
//! **And which rows are measured, said exactly, because "measured" is what the last enumeration
//! was not.** The four heap rows are measured twice over. First an allocation count, on a fixture
//! shaped so that the row's own buffer is the one that would grow: two response depths sixteen
//! apart for the frames, two error counts for the index and the path, two value depths for the
//! value stack. Then an allocator that says no — again one fixture per buffer, so that the refusal
//! is attributable — against which the write **returns** [`Error::Allocation`] rather than
//! aborting. The value stack's two readings are `smear`'s tests, beside the walk. The
//! native-stack row is witnessed rather than measured, for the two walks that could plausibly grow,
//! `write_node` and the value walk: each is run at a depth that a recursion could not survive, on a
//! stack too small for one, so a walk that recursed would abort the test binary instead of reading
//! as a small number. For the rest of that row it is read off the code, which is sound because
//! "this function does not call itself" is a syntactic property and not a quantity. Time is
//! measured as document bytes per location. Output amplification is not measured at all; it is a
//! constant factor over the two escape maps.
//!
//! The last row is the boundary and not an omission. `write_leaf` is a closure, a driver's own,
//! and [`Json::display`] renders whatever `Display` it was handed; a
//! recursive one spends native frames this module cannot count. What this module owes is that
//! *it* adds no unbounded term, and this crate's own `Display` adds none.
//!
//! # The third thing an enumeration can get wrong: its dismissals
//!
//! The axis list closed which resources exist and the extent closed which functions they are
//! crossed with. Neither says anything about the rows that were *reached and then crossed off*, and
//! that is where the round after this table found its defect. The census behind it had a row for
//! this crate's path iterator — an infallible allocation sized by the client — dismissed with
//! **"not on the writer's path"**. It was not on the writer's path. It was public, it backed
//! `Debug` and `Display`, and logging a deep path aborted the process. The criterion was sound and
//! the caller it was applied to was the wrong one.
//!
//! So a dismissal is worth what its criterion is worth, and the criteria are not equal:
//!
//! | criterion | what it is worth |
//! |---|---|
//! | **by resource** — a fixed-size stack array is not the heap | syntactic; holds for every caller |
//! | **by absence** — the function contains no growth at all | syntactic; holds for every caller |
//! | **by ceiling** — the quantity is bounded by a configured constant | holds wherever the ceiling is checked *before* the allocation |
//! | **by ownership** — the sink and the driver's `V` are the caller's | a boundary rather than a bound, so it has to be stated as one |
//! | **by entry point** — nothing on this path reaches it | **the suspect one.** Worth only as much as the *widest* entry point it names, and for a `pub` item the widest is `{}` and `{:?}` |
//!
//! Every row of the table rests on one of the first three. The last row rests on ownership, and
//! says so. **Nothing here rests on an entry point**, which is the repair: the extent above is
//! "every function reachable from an entry point", so a row dismissed by naming a *narrower* path
//! than that extent is a row that contradicts the enumeration it belongs to.

use core::fmt;

use smear_lexer::string_value_pieces_from_str;

pub use reader::{
  DEFAULT_MAX_DEPTH, Elements, Members, Number, ReadError, ReadErrorKind, Tape, Value, read,
};
pub use response::{write_request_error_result_with, write_response_with};

mod reader;
mod response;

// `std` as well as `test`: the module drives threads, the crate's counting `System` allocator and
// `thread_local!` counters, all of which are `std`'s, and `format!`/`String` unqualified besides, so
// it does not compile as the `no_std` row `--no-default-features --features alloc` builds it.
#[cfg(all(test, feature = "std"))]
mod tests;

/// What stopped a value from being written.
///
/// `#[non_exhaustive]`: what the writer can refuse is its own vocabulary and grows with it, so a
/// 0.1.x release may add a variant without breaking a caller's `match`. An in-crate `match` stays
/// wildcard-free; one outside the crate carries a wildcard arm.
#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
#[non_exhaustive]
pub enum Error {
  /// The sink refused the write.
  ///
  /// [`core::fmt::Error`] carries nothing, so neither does this: a `fmt::Write` implementation
  /// reports only *that* it failed, and inventing a cause here would be a claim the sink never
  /// made.
  Sink,
  /// A `Float` that is not finite reached [`Json::double`].
  ///
  /// Draft §3.5.2's `Float` is a finite IEEE 754 double and JSON has no number literal for a NaN
  /// or an infinity.
  NonFiniteFloat,
  /// A GraphQL string literal carried an escape the lexer would not have produced, or is no
  /// literal at all because its `"` or `"""` delimiters are missing.
  ///
  /// The escapes include a `\u` that names a UTF-16 surrogate in either spelling, a lone `\uD800`
  /// or the braced `\u{D800}`: neither names a Unicode scalar value, so neither has a character to
  /// write. A *paired* `\uD800\uDC00` is not this: it names U+10000 and is written as that one
  /// character.
  ///
  /// Unreachable from a literal this workspace lexed — `smear-lexer` validates every escape and
  /// both delimiters before a `StringValue` exists. [`Json::graphql_string`] answers it rather than
  /// panicking because it reads whatever spelling a caller hands it.
  MalformedEscape,
  /// The allocator refused room for one of the writer's own buffers.
  ///
  /// # Every allocation this writer makes is behind this variant
  ///
  /// That sentence is the claim, and it is worth having as one because the variant it replaces
  /// said the opposite — it named the response path alone and recorded, correctly at the time, that
  /// the frame stack "aborts". Four of this module's five rounds each repaired one growth point and
  /// left the next one, so what closes the class is not a fifth repair but an **enumeration**: it
  /// is in this module's header, crossed with the two resources that can be exhausted rather than
  /// with allocations alone, because the round that enumerated allocations alone is the round the
  /// native stack survived.
  ///
  /// - `data`'s **frame stack**, one frame per open container, reserved from
  ///   [`Response::depth`](crate::Response::depth).
  /// - An error's **response path**, reserved from [`Path::len`](crate::Path::len) through
  ///   [`Path::collect_into`](crate::Path::collect_into).
  /// - The **checkpoint index** over the document, reserved from the document's length.
  /// - A materialised **value's own frames**, grown amortised because nothing recorded a value's
  ///   depth and measuring one costs a walk with the same stack — see `smear::json::materialized`.
  ///
  /// The first three are reserved once from a quantity known before the fill and the fourth is not,
  /// which is a difference in exactness and not in the door: all four are `try_reserve`. This
  /// module's `tests::every_buffer_the_writer_grows_refuses_rather_than_aborts` puts each of the
  /// first three on its own fixture under an allocator that says no and reads back this variant
  /// from a call that returned, and `smear`'s tests do the same for the fourth, beside its walk.
  ///
  /// # Why a refusal is an answer here rather than a reason to die
  ///
  /// The first two are as large as the response is deep, and how deep a response is depends on the
  /// query and on how many list elements the driver returned; the third is a fixed fraction of a
  /// document a client sent; the fourth is as deep as a value the driver built, which no ceiling
  /// anywhere in this stack bounds at all. This crate's ceilings bound the first three and the
  /// ceilings are configurable, so the largest admissible response is a deployment's decision —
  /// which makes "the allocator said no" something a server should be able to *say*, mid-response,
  /// rather than something it dies of. `Vec::push` and `Vec::with_capacity` would both have called
  /// the allocation-error handler instead, after part of the body had already reached the client.
  ///
  /// It is also why the fourth is not answered with a nesting ceiling of its own. A refusal on a
  /// depth this writer invented would turn a legal response into an error on a rule no
  /// specification has; a refusal from the allocator is a fact about the machine.
  ///
  /// # One variant and not four
  ///
  /// Which buffer refused is not a distinction a caller can act on — the response is half written
  /// either way, and all three are sized by the same request — so naming them separately would put
  /// three of this module's internals in a public enum to carry no decision. It is the same reason
  /// the variant carries no payload: `TryReserveError` separates a layout that cannot exist from an
  /// allocator that refused, which is also not actionable here, and it is not `Copy` while this
  /// type is.
  Allocation,
}

impl fmt::Display for Error {
  fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
    f.write_str(match self {
      Self::Sink => "the output sink refused the write",
      Self::NonFiniteFloat => "a Float that is not finite has no JSON number literal",
      Self::MalformedEscape => {
        "a string literal carried a malformed escape or lacked its delimiters"
      }
      Self::Allocation => "the allocator refused room for a buffer this response needs",
    })
  }
}

impl core::error::Error for Error {}

impl From<fmt::Error> for Error {
  #[inline]
  fn from(_: fmt::Error) -> Self {
    Self::Sink
  }
}

/// A JSON sink.
///
/// Structure is written through [`Json::array`] and [`Json::object`], which return scoped writers
/// that place the separators. Nothing here tracks whether a *value* was written where one was
/// promised: the type stops a missing comma, not a missing value, and each entry point in this
/// module is written so the two cannot come apart.
#[derive(Debug)]
pub struct Json<W> {
  out: W,
}

impl<W> Json<W> {
  /// Wraps a sink.
  #[inline]
  pub const fn new(out: W) -> Self {
    Self { out }
  }

  /// Returns the sink, which has whatever was written to it.
  #[inline]
  pub fn into_inner(self) -> W {
    self.out
  }
}

impl<W: fmt::Write> Json<W> {
  /// Writes `null`.
  #[inline]
  pub fn null(&mut self) -> Result<(), Error> {
    self.out.write_str("null")?;
    Ok(())
  }

  /// Writes `true` or `false`.
  #[inline]
  pub fn bool(&mut self, value: bool) -> Result<(), Error> {
    self.out.write_str(if value { "true" } else { "false" })?;
    Ok(())
  }

  /// Writes a JSON number.
  ///
  /// **Not** the door for a GraphQL `Int` leaf — that one is [`int_leaf`](Json::int_leaf), and the
  /// two are separate because the response has integers of both kinds in it. A `line`, a `column`
  /// and a response-path index are `proto`'s own counts and are always numbers; a driver's `Int`
  /// is a value the reader may be a JavaScript client, and draft §3.5.1 bounds it.
  #[inline]
  pub fn number(&mut self, value: i64) -> Result<(), Error> {
    let mut buffer = itoa::Buffer::new();
    self.out.write_str(buffer.format(value))?;
    Ok(())
  }

  /// Writes a GraphQL `Int` leaf, as a number when draft §3.5.1 can hold it and as a JSON string
  /// when it cannot.
  ///
  /// Draft §3.5.1's `Int` is a signed 32-bit integer. A value outside that range is a well-formed
  /// `IntValue` under §2.9.1's grammar and is not an `Int`, so it is written the way GraphQL
  /// services already write one — as a string, which is what every `BigInt`-style custom scalar
  /// does, and for the reason they do it: JSON has one number type and a consumer that reads it as
  /// an IEEE 754 double silently loses the value.
  ///
  /// **This is where the two materialised widths meet the writer.** The materialised tree at
  /// `i32` cannot reach the string branch at all — its parser refused the literal — and at `i64`
  /// it can, which is the difference between the permissive reading and the specification's made
  /// visible in the response rather than only in the parse. The branch below is on the *value*,
  /// so one body serves both and the `i32` claim stays a fact about the parser.
  ///
  /// No escaping on the string branch: a decimal integer's spelling is `-` and ASCII digits.
  pub fn int_leaf(&mut self, value: i64) -> Result<(), Error> {
    let mut buffer = itoa::Buffer::new();
    let rendered = buffer.format(value);
    if i64::from(i32::MIN) <= value && value <= i64::from(i32::MAX) {
      self.out.write_str(rendered)?;
    } else {
      self.out.write_char('"')?;
      self.out.write_str(rendered)?;
      self.out.write_char('"')?;
    }
    Ok(())
  }

  /// Writes a GraphQL `Float` leaf.
  ///
  /// # A non-finite double is refused, and that is not the integer rule inverted
  ///
  /// [`int_leaf`](Json::int_leaf) renders an out-of-range integer as a string because a string
  /// *is* how GraphQL already carries an integer JSON cannot hold — `BigInt` scalars are declared
  /// as strings in schemas that exist, and a client reading one knows to parse it. There is no
  /// such convention for `"NaN"`: a client would read a string where the schema promised a
  /// `Float`, and the response would be wrong in a way no reader could detect. Draft §3.5.2 says a
  /// `Float` is finite, so the honest answer is that the value cannot be serialised, which is
  /// [`Error::NonFiniteFloat`].
  ///
  /// It is also not reachable from a parsed document: a literal naming no finite double is
  /// `FloatOverflow` at the point the materialising parser reads it.
  pub fn double(&mut self, value: f64) -> Result<(), Error> {
    if !value.is_finite() {
      return Err(Error::NonFiniteFloat);
    }
    let mut buffer = zmij::Buffer::new();
    self.out.write_str(buffer.format_finite(value))?;
    Ok(())
  }

  /// Writes a Rust string as a quoted, escaped JSON string.
  ///
  /// # What is escaped, and the one class that is unreachable
  ///
  /// RFC 8259 §7 requires exactly three things to be escaped — `"`, `\`, and the control
  /// characters below U+0020 — and permits, without requiring, a `\uXXXX` escape for anything
  /// else. This writer takes the minimum: the two-character escapes for `"` `\` `\b` `\f` `\n`
  /// `\r` `\t`, `\u00XX` for the remaining control characters, and every other character as its
  /// own UTF-8 bytes.
  ///
  /// **So no `\u` escape is ever emitted above U+001F, and therefore no surrogate escape is ever
  /// emitted at all.** That is the deliberate answer to the question a JSON writer has to answer
  /// somewhere: a lone surrogate cannot appear in this output, not because a check rejects one but
  /// because the only construct that could spell one is never used. The alternative — escaping
  /// non-ASCII as `\uXXXX` — puts the writer one arithmetic slip away from emitting `\uD83D`
  /// without its pair, which is the defect filed against tokora's own JSON example as
  /// `al8n/tokora#272`, seen from the writing side. A `&str` cannot carry a surrogate either, so
  /// the input side of the same question is closed by the type.
  ///
  /// `/` is **not** escaped. RFC 8259 permits `\/` and nothing requires it; the convention exists
  /// to keep `</script>` out of an HTML document, which is an obligation of whatever embeds the
  /// response, not of the response. U+2028 and U+2029 are likewise written as themselves: they are
  /// legal JSON string content, and it is a JavaScript parser predating ES2019 that could not
  /// read them back.
  pub fn string(&mut self, value: &str) -> Result<(), Error> {
    self.out.write_char('"')?;
    escape(&mut self.out, value)?;
    self.out.write_char('"')?;
    Ok(())
  }

  /// Writes a [`core::fmt::Display`] rendering as a quoted, escaped JSON string.
  ///
  /// Escaped as it streams: the rendering is never assembled in a buffer, so a response with four
  /// hundred field errors allocates four hundred times nothing here too, which is the property
  /// this crate's error table exists to keep.
  pub fn display(&mut self, value: &dyn fmt::Display) -> Result<(), Error> {
    use fmt::Write as _;

    self.out.write_char('"')?;
    write!(Escaping { out: &mut self.out }, "{value}")?;
    self.out.write_char('"')?;
    Ok(())
  }

  /// Writes the *value* of a GraphQL string literal — source spelling in, JSON string out.
  ///
  /// `literal` is the literal as the document spells it, delimiters included: either
  /// `"…"` or `"""…"""`. The two are told apart by the delimiter, which is unambiguous — `""` is
  /// the empty inline string and does not begin with three quotes, and the shortest block string
  /// is `""""""`.
  ///
  /// # How the literal is cooked
  ///
  /// The materialised value tree keeps a string leaf as its **source slice, escapes and all** —
  /// that is what makes materialisation allocate nothing — so something has to apply draft §2.9.1's
  /// escapes and draft §2.9.4's block-string algorithm before a JSON string can be written.
  ///
  /// That is `smear-lexer`'s reading of a `StringValue`, the one in this workspace, which the
  /// lexer's own `Cow<str>` conversions run too. The writer takes it at
  /// [`string_value_pieces_from_str`], its door for a spelling that is already text, so the literal
  /// is not read through for UTF-8 before the walk starts. The walk hands the value out a piece at
  /// a time, and each piece is escaped into the sink as it arrives: the literal is walked once, and
  /// no `String` is built for it. A `Cow` conversion would cost a **`String` per literal that
  /// needed cooking**, and the allocation gates in this module's tests are what say this door
  /// costs none.
  ///
  /// # Escapes, and what is refused
  ///
  /// Inline: `\"` `\\` `\/` `\b` `\f` `\n` `\r` `\t`, the fixed-width `\uXXXX` including a
  /// surrogate **pair**, and the braced `\u{X…}`. Block: `\"""`, and nothing else — a backslash in
  /// a block string is a backslash.
  ///
  /// A spelling no lexer produces — an escape outside that list, or no delimiters — is
  /// [`Error::MalformedEscape`], once the value before it has been written. A sink that refuses a
  /// write is [`Error::Sink`] at that write: nothing after it is decoded.
  pub fn graphql_string(&mut self, literal: &str) -> Result<(), Error> {
    self.out.write_char('"')?;
    cook(&mut self.out, literal)?;
    self.out.write_char('"')?;
    Ok(())
  }

  /// Writes one of JSON's structural characters.
  ///
  /// **Not API, and not a general escape hatch.** [`Array`] and [`Object`] are how structure is
  /// written, and the whole point of them is that the separators are not the caller's to remember.
  /// The walks that cannot use them are the ones that run on an explicit stack so the native one
  /// does not grow — `response::write_node` over the response, and `smear::json::materialized`'s
  /// over a value — because a scoped writer cannot be *kept* on such a stack: each one borrows the
  /// [`Json`] the enclosing one already borrows. Those walks place their own separators, and this
  /// is the door they do it through.
  ///
  /// **Two callers and not one, which is the same exception rather than a widened one.** It was one
  /// when only the response was walked iteratively; the second arrived when the value walk stopped
  /// recursing, for the identical reason and with the identical borrow in the way. It was private
  /// while both callers were in one crate. The value walk stayed in `smear` when this module moved
  /// here, because `materialized-numbers` is that crate's feature, so the door is `pub` for it and
  /// `#[doc(hidden)]` for everyone else: a third caller is still a conversation, not an import.
  #[doc(hidden)]
  #[inline]
  pub fn punct(&mut self, ch: char) -> Result<(), Error> {
    self.out.write_char(ch)?;
    Ok(())
  }

  /// Opens an array, which the caller closes with [`Array::end`].
  #[inline]
  #[must_use = "an array that is never `end`ed is never closed"]
  pub fn array(&mut self) -> Result<Array<'_, W>, Error> {
    self.out.write_char('[')?;
    Ok(Array {
      json: self,
      empty: true,
    })
  }

  /// Opens an object, which the caller closes with [`Object::end`].
  #[inline]
  #[must_use = "an object that is never `end`ed is never closed"]
  pub fn object(&mut self) -> Result<Object<'_, W>, Error> {
    self.out.write_char('{')?;
    Ok(Object {
      json: self,
      empty: true,
    })
  }
}

/// An array being written. Returned by [`Json::array`].
#[derive(Debug)]
pub struct Array<'a, W> {
  json: &'a mut Json<W>,
  empty: bool,
}

impl<W: fmt::Write> Array<'_, W> {
  /// Begins one element, returning the sink its value is written to.
  pub fn element(&mut self) -> Result<&mut Json<W>, Error> {
    if !self.empty {
      self.json.out.write_char(',')?;
    }
    self.empty = false;
    Ok(self.json)
  }

  /// Closes the array.
  #[inline]
  pub fn end(self) -> Result<(), Error> {
    self.json.out.write_char(']')?;
    Ok(())
  }
}

/// An object being written. Returned by [`Json::object`].
#[derive(Debug)]
pub struct Object<'a, W> {
  json: &'a mut Json<W>,
  empty: bool,
}

impl<W: fmt::Write> Object<'_, W> {
  /// Begins one member, returning the sink its value is written to.
  ///
  /// The key is escaped exactly as [`Json::string`] escapes any other string. Duplicate keys are
  /// not this type's to refuse: the response's keys are draft §6.3's response keys, which
  /// collection already made unique, and a driver's `extensions` map holds unique keys by
  /// construction.
  pub fn key(&mut self, key: &str) -> Result<&mut Json<W>, Error> {
    if !self.empty {
      self.json.out.write_char(',')?;
    }
    self.empty = false;
    self.json.string(key)?;
    self.json.out.write_char(':')?;
    Ok(self.json)
  }

  /// Closes the object.
  #[inline]
  pub fn end(self) -> Result<(), Error> {
    self.json.out.write_char('}')?;
    Ok(())
  }
}

/// A sink that escapes everything written through it, for [`Json::display`].
struct Escaping<'a, W> {
  out: &'a mut W,
}

impl<W: fmt::Write> fmt::Write for Escaping<'_, W> {
  #[inline]
  fn write_str(&mut self, s: &str) -> fmt::Result {
    escape(self.out, s)
  }
}

/// Writes `value` with JSON's escapes applied and no surrounding quotes.
///
/// Byte-wise rather than character-wise, and that is sound rather than a shortcut: every byte this
/// escapes is ASCII, and no byte of a multi-byte UTF-8 sequence is, so a split at one of these
/// positions is always at a character boundary.
fn escape<W: fmt::Write>(out: &mut W, value: &str) -> fmt::Result {
  let mut flushed = 0;
  for (at, byte) in value.bytes().enumerate() {
    let two = match byte {
      b'"' => '"',
      b'\\' => '\\',
      0x08 => 'b',
      0x0C => 'f',
      b'\n' => 'n',
      b'\r' => 'r',
      b'\t' => 't',
      0x00..=0x1F => {
        out.write_str(&value[flushed..at])?;
        write_control(out, byte)?;
        flushed = at + 1;
        continue;
      }
      _ => continue,
    };
    out.write_str(&value[flushed..at])?;
    out.write_char('\\')?;
    out.write_char(two)?;
    flushed = at + 1;
  }
  out.write_str(&value[flushed..])
}

/// Writes a control character below U+0020 as `\u00XX`.
fn write_control<W: fmt::Write>(out: &mut W, byte: u8) -> fmt::Result {
  const HEX: [u8; 16] = *b"0123456789abcdef";
  out.write_str("\\u00")?;
  out.write_char(HEX[usize::from(byte >> 4)] as char)?;
  out.write_char(HEX[usize::from(byte & 0x0f)] as char)
}

/// Writes the value of a GraphQL string literal, JSON-escaped, as `string_value_pieces_from_str`
/// hands it out a piece at a time.
///
/// The sink's first refusal ends the walk: nothing after the refused piece is decoded, and the
/// refusal is the answer. The literal is a `&str`, so the walk takes it at the text door and does
/// not read it through for UTF-8 before the first piece reaches the sink.
fn cook<W: fmt::Write>(out: &mut W, literal: &str) -> Result<(), Error> {
  string_value_pieces_from_str(literal, |piece| escape(out, piece)).map_err(|refusal| {
    if refusal.is_sink() {
      Error::Sink
    } else {
      // Every other refusal is of the spelling, so of a literal no lexer produced: an escape it
      // would refuse, or no delimiters. The text door never answers `NotUtf8`.
      Error::MalformedEscape
    }
  })
}
