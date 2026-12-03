//! What the arena does at its ceilings.
//!
//! # Why the ceilings are injected rather than reached
//!
//! [`MAX_ARENA_BYTES`] is four gigabytes of interned bytes. No suite allocates that, so every cell
//! below drives [`Interner::intern_within`] — the whole mechanism, with the two ceilings as
//! parameters — at a ceiling it can stand on. [`Interner::intern`] adds only the two constants, and
//! `the_shipped_ceilings_are_the_widths_they_address` is what keeps those two numbers from drifting
//! away from the widths they are derived from.
//!
//! The unchecked arithmetic these replaced was measured at the real boundary, at `fcac941`, by
//! padding `strings` directly; the two rows are in the [`Interner`] header. They are not cells here
//! because a 4 GiB resize is not something a test run should do.

use super::*;

/// A symbol of this module's own, so that no cell names a symbol type from outside it.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
struct Id(u32);

impl Symbol for Id {
  fn from_index(index: u32) -> Self {
    Self(index)
  }

  fn index(self) -> u32 {
    self.0
  }
}

/// The arena every cell drives, over [`Id`].
type Interner = super::Interner<Id>;

/// The two shipped ceilings are the widths their derivations name.
///
/// A constant that drifts off the width it is derived from is the failure the derivation cannot
/// see: the guard still refuses, at a number that no longer means anything.
#[test]
fn the_shipped_ceilings_are_the_widths_they_address() {
  assert_eq!(MAX_ARENA_BYTES, u32::MAX, "a span's offsets are `u32`");
  assert_eq!(MAX_ARENA_SYMBOLS, u32::MAX, "a symbol is a `u32`");
}

/// Exactly at the byte ceiling a spelling is interned; one byte past it the arena refuses.
///
/// Both halves, because a ceiling that only ever refuses is indistinguishable from a prohibition —
/// and because the accepting half is what says the guard is `<=` rather than `<`.
#[test]
fn the_byte_ceiling_is_a_price_at_it_and_a_refusal_one_past_it() {
  let mut interner = Interner::default();
  let alpha = interner.intern_within(b"alpha", 8, MAX_ARENA_SYMBOLS);
  let beta = interner.intern_within(b"bet", 8, MAX_ARENA_SYMBOLS);

  assert_eq!(interner.bytes(alpha), b"alpha");
  assert_eq!(interner.bytes(beta), b"bet");
  assert_eq!(
    interner.spans[beta.index() as usize],
    ByteRange::new(5, 8),
    "a spelling ending exactly at the ceiling is interned"
  );
  assert!(interner.refused.is_none());

  let past = interner.intern_within(b"c", 8, MAX_ARENA_SYMBOLS);
  assert_eq!(
    interner.refused,
    Some(past),
    "one byte past the ceiling is a refusal, and the arena says so"
  );
}

/// A refused spelling answers an empty one, and nothing that was already interned moves.
///
/// This is the differential against `fcac941`, at an injected ceiling instead of at four
/// gigabytes: the wrapped cast recorded `(4294967295, 3)` and `(0, 4)` there, so `bytes()` either
/// panicked on the inverted range or handed back a *different* name's bytes. Here the span is
/// never recorded at all.
#[test]
fn a_refused_spelling_is_empty_rather_than_a_slice_of_another_one() {
  let mut interner = Interner::default();
  let alpha = interner.intern_within(b"alpha", 5, MAX_ARENA_SYMBOLS);
  let refused = interner.intern_within(b"beta", 5, MAX_ARENA_SYMBOLS);

  assert_eq!(
    interner.bytes(refused),
    b"",
    "the placeholder spells nothing; wrapping spelled `alph`"
  );
  assert_eq!(
    interner.strings.len(),
    5,
    "a refusal grows the byte arena by nothing"
  );
  assert_eq!(
    interner.bytes(alpha),
    b"alpha",
    "and leaves every span already recorded where it was"
  );
  assert_eq!(
    interner.lookup(b"beta"),
    None,
    "a refused spelling is not in the arena, so nothing can find it there"
  );
}

/// However many spellings an arena turns away, it mints one placeholder.
#[test]
fn every_refusal_after_the_first_answers_the_same_symbol() {
  let mut interner = Interner::default();
  interner.intern_within(b"alpha", 5, MAX_ARENA_SYMBOLS);
  let first = interner.intern_within(b"beta", 5, MAX_ARENA_SYMBOLS);
  let spans = interner.spans.len();

  for spelling in [&b"gamma"[..], b"delta", b"epsilon"] {
    assert_eq!(
      interner.intern_within(spelling, 5, MAX_ARENA_SYMBOLS),
      first
    );
  }
  assert_eq!(
    interner.spans.len(),
    spans,
    "a refused arena stops growing rather than growing by a span per refusal"
  );
}

/// The symbol count is the other cast, and it refuses on its own ceiling.
///
/// Unreachable through [`Interner::intern`] — a spelling costs a byte, so [`MAX_ARENA_BYTES`] is
/// hit first — and guarded anyway, which is what this cell is for: the guard is a property of the
/// type rather than of the call sites it has today.
#[test]
fn the_symbol_ceiling_refuses_rather_than_wrapping_the_index() {
  let mut interner = Interner::default();
  let alpha = interner.intern_within(b"alpha", MAX_ARENA_BYTES, 2);
  let beta = interner.intern_within(b"beta", MAX_ARENA_BYTES, 2);
  assert_eq!(interner.bytes(alpha), b"alpha");
  assert_eq!(interner.bytes(beta), b"beta");
  assert!(interner.refused.is_none(), "two symbols is the ceiling");

  let past = interner.intern_within(b"gamma", MAX_ARENA_BYTES, 2);
  assert_eq!(interner.refused, Some(past));
  assert_eq!(interner.bytes(past), b"");
  assert_eq!(
    interner.strings.len(),
    9,
    "the refusal is asked before anything grows, so the bytes are not spent either"
  );
}

/// The growth rule under an injected limit: below the limit a table's capacity doubles, from
/// `std`'s first capacity, as `std`'s does; where doubling would pass the limit it grows to the
/// limit, once; and it never passes the limit, so no growth overflows capacity.
#[test]
fn growth_doubles_below_the_limit_and_stops_at_it() {
  const LIMIT: usize = 40;
  assert_eq!(grown_capacity(0, 0, 3, 8, LIMIT), 8, "std's first capacity");
  assert_eq!(
    grown_capacity(0, 0, 20, 8, LIMIT),
    20,
    "or the need, past it"
  );
  assert_eq!(grown_capacity(8, 8, 1, 8, LIMIT), 16, "the doubling");
  assert_eq!(
    grown_capacity(20, 20, 1, 8, LIMIT),
    40,
    "a doubling that ends at the limit is still the doubling"
  );
  assert_eq!(
    grown_capacity(10, 10, 25, 8, LIMIT),
    35,
    "the need, past the doubling"
  );
  assert_eq!(
    grown_capacity(30, 30, 1, 8, LIMIT),
    40,
    "the limit, where doubling would pass it"
  );
  assert_eq!(grown_capacity(39, 39, 1, 8, LIMIT), 40);
  assert_eq!(
    grown_capacity(0, 0, 3, 8, 5),
    5,
    "std's first capacity, held to a limit below it"
  );
  assert_eq!(
    grown_capacity(10, 20, 5, 8, LIMIT),
    20,
    "no growth while the room is there"
  );

  // Every table under the limit, asked for every amount the limit admits.
  for capacity in 0..=LIMIT {
    for len in 0..=capacity {
      for additional in 0..=LIMIT - len {
        let target = grown_capacity(len, capacity, additional, 8, LIMIT);
        assert!(
          target <= LIMIT,
          "({len}, {capacity}) + {additional} -> {target}"
        );
        assert!(
          target >= len + additional,
          "({len}, {capacity}) + {additional} -> {target}"
        );
      }
    }
  }
}

/// A table grows to the capacity the rule names, and the rule's first step is `std`'s, so a build
/// below its limits grows exactly as `std` grew it. A table at its limit is never asked to grow:
/// the limit refuses first.
#[test]
fn a_table_grows_to_the_capacity_the_rule_names() {
  assert_eq!(first_capacity::<u8>(), 8);
  assert_eq!(first_capacity::<ByteRange>(), 4);

  let mut table = Vec::with_capacity(30);
  table.extend_from_slice(&[0u8; 30]);
  reserve_within(&mut table, 1, 1_000);
  assert_eq!(table.capacity(), 60, "the doubling, below the limit");

  let mut table = Vec::with_capacity(30);
  table.extend_from_slice(&[0u8; 30]);
  reserve_within(&mut table, 1, 40);
  assert_eq!(
    table.capacity(),
    40,
    "the limit, where doubling would pass it"
  );
  table.extend_from_slice(&[0u8; 10]);
  reserve_within(&mut table, 0, 40);
  assert_eq!(table.capacity(), 40, "full at the limit, and not grown");

  // Through the arena: the first spelling fills it to its ceiling, and the next one is refused
  // before the arena is asked to grow.
  let mut interner = Interner::default();
  interner.intern_within(b"alpha", 5, MAX_ARENA_SYMBOLS);
  assert_eq!(
    interner.strings.capacity(),
    5,
    "std's first capacity, held to the ceiling"
  );
  interner.intern_within(b"b", 5, MAX_ARENA_SYMBOLS);
  assert!(interner.refused.is_some());
  assert_eq!(
    interner.strings.capacity(),
    5,
    "a refusal at the limit grows nothing"
  );
}

/// Minting the placeholder never grows a span table that has allocated: every admitted spelling
/// leaves a slot spare, and the placeholder takes it. Four spellings are where a table that kept no
/// spare slot would be full, and doubled by the placeholder.
#[test]
fn minting_the_placeholder_never_grows_an_allocated_span_table() {
  let mut interner = Interner::default();
  for spelling in [&b"a"[..], b"b", b"c", b"d"] {
    interner.intern(spelling);
    assert!(
      interner.spans.capacity() > interner.spans.len(),
      "a slot stays spare"
    );
  }
  let capacity = interner.spans.capacity();
  interner.refuse();
  assert_eq!(
    interner.spans.capacity(),
    capacity,
    "the placeholder took the spare slot"
  );

  // The one exception: a table that has allocated nothing makes its first, smallest allocation.
  let mut empty = Interner::default();
  empty.refuse();
  assert_eq!(empty.spans.capacity(), first_capacity::<ByteRange>());
}
