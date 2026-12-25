//! What a production does when a token is wrong: it tells it, and goes on.
//!
//! What is the same in both dialects is here. Their tables are not: which kinds make a pair, at which
//! tokens the parse goes on, and what stands where. Each dialect hands them over from its own `recover`.
//!
//! # A stop is not recovered from
//!
//! [`Failure`](super::tk::Failure) keeps a stop apart from an error of the text, and every function here
//! gives a stop back at once. So a production that recovers matches on `Failure::Error`, and what stopped
//! the parse comes to the door that has begun it.
//!
//! # Who takes a token, and who takes none
//!
//! A loop that goes on after a function which took nothing has no end. [`unexpected`],
//! [`skip_unexpected`] and the two `resync` functions take a token whenever there is one that they may
//! take. [`unclosed`] and [`report_unexpected`] take none: whoever calls them returns, or has taken
//! something itself.
//!
//! # How much may be searched
//!
//! A search for a place to go on at that finds none goes back, and one token goes into an `Error` node.
//! Then the parse meets the next token and may search again, so a text without such a place is walked
//! once for each token in it. A search that finds one has no such cost, since what it passed over is
//! never passed over again.
//!
//! No length bounds a search: one may pass over twenty thousand tokens, and be right. What is bounded is
//! what was in vain. With the counts of the parse's [`Meter`](super::meter::Meter), no search is made
//! while
//!
//! ```text
//! spent - looked  >  SCAN_ALLOWANCE_FACTOR * taken + SCAN_ALLOWANCE_FLOOR
//! ```
//!
//! and one token goes into an `Error` node at once, which is what a search in vain ends with, too. So the
//! work of a parse is linear in its text, whatever the text is: at most `FACTOR` times the tokens and the
//! floor, and the search that was begun last. All counts are of items. In bytes it would not hold: one
//! comment is one item, and as long as its writer likes.
//!
//! It is a rate and no latch. Each token that is taken pays for more, so a parse that comes out of such
//! a text searches again.
//!
//! What it changes: where a search that would have found a place is left out, there are more `Error` nodes
//! of one token, or fewer notes of a region that was passed over, by one for each search at most. The text
//! of the tree is the source in any case, and each token that is wrong is told.
//!
//! [`look`] goes back whatever it finds, so it is counted for itself, and has the same allowance for
//! itself: [`allowances`] gives both answers.

use core::cell::Cell;

use tokora::{
  SimpleSpan, Token as _,
  error::{TokenHint, Unclosed, UnexpectedEot},
  input::Balance,
  utils::DowncastRef,
};

use super::{
  LosslessContext,
  meter::Meters as _,
  tk::{
    Input, PResult,
    input::{Kind, Tok, Wanted},
    problem::{UnexpectedEndOf, UnexpectedTokenOf},
  },
  trivia::peek_kind,
};

/// Which kinds open and close a pair, and which pair that is. The pair of `{` and `}` is `b'{'`.
pub type Delimiters<K> = fn(&K) -> Balance<u8>;

/// The span of the mark that a pair begins with, which was taken last and ends at `end`. In both
/// dialects it is one byte.
#[inline]
pub const fn opener_span(end: usize) -> SimpleSpan {
  SimpleSpan::const_new(end.saturating_sub(1), end)
}

/// The keyword that a token spells: see [`peek_as`](super::trivia::peek_as).
#[inline]
pub fn keyword_of<Kw, T: DowncastRef<Kw>>(token: &T) -> Option<Kw> {
  token.downcast_ref()
}

/// Tells that a pair has no end, for the source has ended before. `err` holds the span of the mark that
/// begins it: a mark that is missing has no place.
///
/// Nothing is taken, and there is nothing to take.
pub fn unclosed<'inp, C, D>(
  inp: &mut Input<'inp, C>,
  err: Unclosed<D, SimpleSpan, C::Lang>,
) -> PResult<'inp, (), C>
where
  C: LosslessContext<'inp>,
  C::Error: From<Unclosed<D, SimpleSpan, C::Lang>>,
{
  inp.emit(err.span(), err.into())
}

/// Tells that the next token is none of `wanted`, or that the source ends there. **Nothing is taken.**
///
/// The end is told behind the last token that was taken, and not behind the blank text that follows it.
///
/// It is for a token that is worth more to the next production than it is in an `Error` node:
///
/// - a keyword is missing, as the `on` of a type condition: the name that stands there is its type;
/// - a pair is empty and may not be: the mark that ends it is the next to be taken;
/// - something has no tail, as a `...` in front of a `}`, or a part is missing in front of a mark that
///   ends a pair: the pair is the one around it;
/// - a list is not ended, in front of the `}` of a block around it.
///
/// Whoever calls it returns then, or has taken a token of its own.
pub fn report_unexpected<'inp, C: LosslessContext<'inp>>(
  inp: &mut Input<'inp, C>,
  wanted: impl Wanted<Kind<'inp, C>> + Copy,
) -> PResult<'inp, (), C> {
  let found: Option<UnexpectedTokenOf<'inp, C>> = inp.unexpected_head(wanted)?;
  let (span, error): (SimpleSpan, C::Error) = match found {
    Some(found) => (found.span(), found.into()),
    None => {
      let at = inp.offset();
      let end: UnexpectedEndOf<'inp, C> =
        UnexpectedEot::maybe_expected_of(at, None, TokenHint, Some(wanted.expected()));
      (SimpleSpan::new(at, at), end.into())
    }
  };
  inp.emit(span, error)
}

/// Tells that the next token is none of `wanted`, and passes over it and what belongs to it.
///
/// See [`skip_unexpected`]. The token is told first, since the report names it.
pub fn unexpected<'inp, C: LosslessContext<'inp>>(
  inp: &mut Input<'inp, C>,
  wanted: impl Wanted<Kind<'inp, C>> + Copy,
  delimiters: Delimiters<Kind<'inp, C>>,
  is_sync_point: fn(&Tok<'inp, C>) -> bool,
  error_kind: u16,
  allowance_exhausted: bool,
) -> PResult<'inp, (), C> {
  report_unexpected(inp, wanted)?;
  skip_unexpected(
    inp,
    delimiters,
    is_sync_point,
    error_kind,
    allowance_exhausted,
  )
}

/// Passes over a token that is wrong, and over what belongs to it, up to a token outside of all pairs at
/// which the parse can go on. If there is none, or if it is the first, that first token goes into an
/// `Error` node: so a token is taken whenever there is one.
///
/// It is [`unexpected`] without its report, for a production that looks further in between.
/// `allowance_exhausted` is what [`allowances`] said before that report.
///
/// # A `}` that it did not open
///
/// Pairs are counted, and not matched: in a broken text they need not match. So a search may pass over a
/// `}` whose `{` stands in front of it, which ends a block around the production. What is passed over
/// ends in front of the first such `}`. To know whether there is a place to go on at, the search has to
/// read on: so there are two. The first goes back if it took such a `}` and kept anything, and the second
/// stops there, too.
///
/// A `}` that is itself the wrong token is taken, as every other token. Whoever may stand at the end of a
/// block around it asks before it calls.
pub fn skip_unexpected<'inp, C: LosslessContext<'inp>>(
  inp: &mut Input<'inp, C>,
  delimiters: Delimiters<Kind<'inp, C>>,
  is_sync_point: fn(&Tok<'inp, C>) -> bool,
  error_kind: u16,
  allowance_exhausted: bool,
) -> PResult<'inp, (), C> {
  if !allowance_exhausted && skip_to(inp, delimiters, is_sync_point)? {
    return Ok(());
  }
  take_as_error(inp, error_kind)
}

/// The search of [`skip_unexpected`]. Was a token passed over?
fn skip_to<'inp, C: LosslessContext<'inp>>(
  inp: &mut Input<'inp, C>,
  delimiters: Delimiters<Kind<'inp, C>>,
  is_sync_point: fn(&Tok<'inp, C>) -> bool,
) -> PResult<'inp, bool, C> {
  let start = inp.offset();
  let braces = Cell::new(0_usize);
  let is_foreign = Cell::new(false);
  let mut branch = inp.begin();
  let found = branch.sync_balanced(
    |kind: &Kind<'inp, C>| -> Balance<u8> {
      let class = delimiters(kind);
      match class {
        Balance::Open(b'{') => braces.set(braces.get() + 1),
        Balance::Close(b'{') if braces.get() == 0 => is_foreign.set(true),
        Balance::Close(b'{') => braces.set(braces.get() - 1),
        _ => {}
      }
      class
    },
    |token| is_sync_point(token.data),
  );
  if !is_foreign.get() || branch.offset() == start {
    branch.commit();
    return Ok(found?.is_ok_and(|hole| hole.skipped() > 0));
  }
  // What stopped the search lies behind the `}`: the parse comes to it, or not.
  branch.lift_stop();
  branch.rollback();

  let depth = Cell::new(0_usize);
  let braces = Cell::new(0_usize);
  let found = inp.sync_balanced(
    // The pairs are counted here, so that the other closure is asked at each token.
    |kind: &Kind<'inp, C>| -> Balance<u8> {
      match delimiters(kind) {
        Balance::Open(pair) => {
          depth.set(depth.get() + 1);
          braces.set(braces.get() + usize::from(pair == b'{'));
        }
        Balance::Close(pair) => {
          depth.set(depth.get().saturating_sub(1));
          braces.set(braces.get().saturating_sub(usize::from(pair == b'{')));
        }
        Balance::Neutral => {}
      }
      Balance::Neutral
    },
    |token| match delimiters(&token.data.kind()) {
      Balance::Close(b'{') if braces.get() == 0 => true,
      _ => depth.get() == 0 && is_sync_point(token.data),
    },
  )?;
  Ok(found.is_ok_and(|hole| hole.skipped() > 0))
}

/// The next token goes into an `Error` node of its own. At the end of the source there is none.
pub(crate) fn take_as_error<'inp, C: LosslessContext<'inp>>(
  inp: &mut Input<'inp, C>,
  error_kind: u16,
) -> PResult<'inp, (), C> {
  let mark = inp.cst_mark();
  if !inp.is_end()? {
    inp.take();
    inp.cst_start_at(mark, error_kind);
    inp.cst_finish(error_kind);
  }
  Ok(())
}

/// Passes over the wreckage of a production that failed, up to the next token outside of all pairs at
/// which another one can begin.
///
/// It says nothing: the production has told what was wrong, and where.
///
/// A token at which another one can begin is not taken, even if it is the first: `type T { a scalar S }`
/// has a definition `S`. Where there is none up to the end of the source, one token goes into an `Error`
/// node.
pub fn resync_to<'inp, C: LosslessContext<'inp>>(
  inp: &mut Input<'inp, C>,
  delimiters: Delimiters<Kind<'inp, C>>,
  is_restart_point: fn(&Tok<'inp, C>) -> bool,
  error_kind: u16,
  allowance_exhausted: bool,
) -> PResult<'inp, (), C> {
  resync_to_closing(
    inp,
    delimiters,
    is_restart_point,
    0,
    error_kind,
    allowance_exhausted,
  )
}

/// [`resync_to`] for a wreckage in which `left` pairs were begun and not ended.
///
/// The first `left` marks that end a pair, outside of what the search itself has begun, are the
/// wreckage's. Nothing begins anew in front of the last of them. Otherwise the parse would go on inside
/// of the wreckage, and later take its mark for the one that ends the shape around it.
///
/// A search in vain forgets what it has counted. A caller that reads `left` from the lexer's state has
/// the right number again for the next one.
pub fn resync_to_closing<'inp, C: LosslessContext<'inp>>(
  inp: &mut Input<'inp, C>,
  delimiters: Delimiters<Kind<'inp, C>>,
  is_restart_point: fn(&Tok<'inp, C>) -> bool,
  left: usize,
  error_kind: u16,
  allowance_exhausted: bool,
) -> PResult<'inp, (), C> {
  // The trivia in front are no part of the wreckage.
  if peek_kind(inp)?.is_none() {
    return Ok(());
  }
  let is_at_hand = if allowance_exhausted {
    // No search, but the token that is there may be the one.
    let is_at_hand = left == 0 && inp.head_satisfies(is_restart_point)?;
    #[cfg(all(feature = "test-support", feature = "std"))]
    if is_at_hand {
      scan_allowance::record_restart_point_at_hand();
    }
    is_at_hand
  } else {
    let mut left = left;
    let found = inp.sync_balanced(delimiters, |token| {
      if left == 0 {
        return is_restart_point(token.data);
      }
      left -= usize::from(delimiters(&token.data.kind()).is_close());
      false
    })?;
    found.is_ok()
  };
  if is_at_hand {
    return Ok(());
  }
  take_as_error(inp, error_kind)
}

/// Runs `f`, and goes back whatever it gives.
///
/// It is counted for itself: see [`allowances`].
///
/// # A stop ahead
///
/// A stop that `f` meets is the look's, and not the parse's. The parse goes on to where it stands, and is
/// stopped there: so all that lies in front of it is in the tree, and what is wrong with it is told
/// first. A production that handed the stop on would end the tree where it began to look.
pub fn look<'inp, C, T>(inp: &mut Input<'inp, C>, f: impl FnOnce(&mut Input<'inp, C>) -> T) -> T
where
  C: LosslessContext<'inp>,
{
  let before = inp.emitter().meter().given_back();
  let out = inp.look_ahead(|inp| {
    let out = f(inp);
    inp.lift_stop();
    out
  });
  inp.emitter().meter().looked_since(before);
  out
}

/// How many items a parse may take in vain for each one that it keeps.
///
/// A parse that never goes back has one for one. The texts that this is against have from 40 to 1,000.
/// One would refuse a search to a text that is only broken, and more than this buys nothing but time.
pub(crate) const SCAN_ALLOWANCE_FACTOR: usize = 8;

/// How many items every parse may take in vain. Without it a parse at its beginning has no search at
/// all, and that is where the one search of a short text falls.
pub(crate) const SCAN_ALLOWANCE_FLOOR: usize = 4_096;

/// What the parse may still do in vain: `(exhausted, may_look)`.
///
/// - `exhausted`: no further search. See the module's own words.
/// - `may_look`: a [`look`] may be made. It has the same allowance for itself, and none where searches
///   have none. A look costs a search nothing, and a search costs a look nothing.
///
/// Both are read in one moment, in front of a report. What is done between it and the search does not
/// change the answer.
#[inline]
#[must_use]
pub fn allowances<'inp, C: LosslessContext<'inp>>(inp: &Input<'inp, C>) -> (bool, bool) {
  let meter = inp.emitter().meter();
  let (spent, looked, taken) = (meter.spent(), meter.looked(), meter.taken());
  #[cfg(all(feature = "test-support", feature = "std"))]
  scan_allowance::record(spent, looked, taken);
  let (exhausted, may_look) = allowances_from(spent, looked, taken);
  #[cfg(all(feature = "test-support", feature = "std"))]
  if exhausted {
    scan_allowance::record_refusal(taken);
  }
  (exhausted, may_look)
}

/// May a [`look`] be made? See [`allowances`].
#[inline]
#[must_use]
pub fn may_look<'inp, C: LosslessContext<'inp>>(inp: &Input<'inp, C>) -> bool {
  let meter = inp.emitter().meter();
  allowances_from(meter.spent(), meter.looked(), meter.taken()).1
}

/// [`allowances`] of these three counts. One that has come to its end says nothing any more, and then
/// nothing is allowed.
#[inline]
pub(crate) fn allowances_from(spent: usize, looked: usize, taken: usize) -> (bool, bool) {
  let allowed = SCAN_ALLOWANCE_FACTOR
    .saturating_mul(taken)
    .saturating_add(SCAN_ALLOWANCE_FLOOR);
  let exhausted = spent == usize::MAX || spent.saturating_sub(looked) > allowed;
  (exhausted, !exhausted && looked <= allowed)
}

/// What the tests of [`allowances`] read: how often it refused, and the largest of its three counts.
///
/// Counts are the same on every machine, where a clock is not. They belong to a thread, as a test does.
#[cfg(all(feature = "test-support", feature = "std"))]
pub mod scan_allowance {
  use core::cell::Cell;

  std::thread_local! {
    static REFUSALS: Cell<usize> = const { Cell::new(0) };
    static PEAK_SPENT: Cell<usize> = const { Cell::new(0) };
    static PEAK_LOOK_AHEAD_SPENT: Cell<usize> = const { Cell::new(0) };
    static PEAK_COMMITTED: Cell<usize> = const { Cell::new(0) };
    static LAST_REFUSAL_COMMITTED: Cell<usize> = const { Cell::new(0) };
    static MIN_COMMIT_BETWEEN_REFUSALS: Cell<usize> = const { Cell::new(usize::MAX) };
    static RESTART_POINTS_AT_HAND: Cell<usize> = const { Cell::new(0) };
  }

  #[inline]
  pub(crate) fn record_refusal(committed: usize) {
    let n = REFUSALS.with(|c| {
      let n = c.get().saturating_add(1);
      c.set(n);
      n
    });
    // The first one has none before it.
    if n > 1 {
      let prev = LAST_REFUSAL_COMMITTED.with(Cell::get);
      MIN_COMMIT_BETWEEN_REFUSALS.with(|c| c.set(c.get().min(committed.saturating_sub(prev))));
    }
    LAST_REFUSAL_COMMITTED.with(|c| c.set(committed));
  }

  #[inline]
  pub(crate) fn record_restart_point_at_hand() {
    RESTART_POINTS_AT_HAND.with(|c| c.set(c.get().saturating_add(1)));
  }

  #[inline]
  pub(crate) fn record(spent: usize, look_ahead_spent: usize, committed: usize) {
    PEAK_SPENT.with(|c| c.set(c.get().max(spent)));
    PEAK_LOOK_AHEAD_SPENT.with(|c| c.set(c.get().max(look_ahead_spent)));
    PEAK_COMMITTED.with(|c| c.set(c.get().max(committed)));
  }

  /// Sets all counts of this thread to zero, before the parse that is measured.
  pub fn reset() {
    REFUSALS.with(|c| c.set(0));
    PEAK_SPENT.with(|c| c.set(0));
    PEAK_LOOK_AHEAD_SPENT.with(|c| c.set(0));
    PEAK_COMMITTED.with(|c| c.set(0));
    LAST_REFUSAL_COMMITTED.with(|c| c.set(0));
    MIN_COMMIT_BETWEEN_REFUSALS.with(|c| c.set(usize::MAX));
    RESTART_POINTS_AT_HAND.with(|c| c.set(0));
  }

  /// How many searches were refused since the last [`reset`].
  pub fn refusals() -> usize {
    REFUSALS.with(Cell::get)
  }

  /// The most items that were taken in all when a recovery asked, those of looks included. Zero is a
  /// parse in which none asked.
  pub fn peak_spent() -> usize {
    PEAK_SPENT.with(Cell::get)
  }

  /// How many of [`peak_spent`]'s items were a look's.
  pub fn peak_look_ahead_spent() -> usize {
    PEAK_LOOK_AHEAD_SPENT.with(Cell::get)
  }

  /// The most items that were kept when a recovery asked. `peak_spent / peak_committed` says how often
  /// an item was taken.
  pub fn peak_committed() -> usize {
    PEAK_COMMITTED.with(Cell::get)
  }

  /// How often [`resync_to`](super::resync_to) or [`resync_to_closing`](super::resync_to_closing) was
  /// refused a search and stood at the right token already.
  ///
  /// A parse whose searches were refused at some time need not have been refused one there: a test that
  /// wants that case asks for this count.
  pub fn restart_points_at_hand_under_refusal() -> usize {
    RESTART_POINTS_AT_HAND.with(Cell::get)
  }

  /// The fewest items that were kept between two refusals. `None` if there were less than two.
  pub fn min_commit_between_refusals() -> Option<usize> {
    let v = MIN_COMMIT_BETWEEN_REFUSALS.with(Cell::get);
    (v != usize::MAX).then_some(v)
  }
}
