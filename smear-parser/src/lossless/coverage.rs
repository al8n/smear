//! Nodes of the tree, and which of them a suite of texts has reached.
//!
//! A gate of each dialect injects trivia between all tokens of its corpus and wants the same nodes. It is
//! as green over a corpus that reaches three productions as over one that reaches all, so the corpus has
//! to show that it reaches them. With `feature = "lossless-coverage"` each node that a production opens is
//! counted by its kind.
//!
//! # A production cannot forget it
//!
//! It opens a node with [`node`] or [`node_at`], and those count. Without the feature nothing is counted,
//! and nothing of it is compiled.
//!
//! # What is counted
//!
//! A node, and not the try of one: a production that fails has none, and an alias or a `!` that is not
//! there has none. A node in a branch that the parse goes back from is counted all the same. So a kind
//! may be counted that is in no tree, and none is in a tree and not counted.
//!
//! # One count for each kind space
//!
//! There are no generic statics, so the counts lie in one map by [`KindSpace::NAME`].

use super::{
  KindSpace,
  tk::{Context, CstEmitter, Input, PResult, cst::EventMark},
};

/// What `body` takes is a node of this kind. If it fails there is no node, and what it had taken lies in
/// the one around it.
#[inline]
pub fn node<'inp, C, K, T>(
  inp: &mut Input<'inp, C>,
  kind: K,
  body: impl FnOnce(&mut Input<'inp, C>) -> PResult<'inp, T, C>,
) -> PResult<'inp, T, C>
where
  C: Context<'inp>,
  C::Emitter: CstEmitter<'inp, C::Lexer, C::Error>,
  K: KindSpace,
{
  let mark = inp.cst_start(kind.raw());
  let out = body(inp);
  if out.is_ok() {
    inp.cst_finish(kind.raw());
    count(kind);
  } else {
    inp.cst_demote(mark, kind.raw());
  }
  out
}

/// What was taken since `mark`, and what `body` takes, is a node of this kind. If it fails there is none.
#[inline]
pub fn node_at<'inp, C, K, T>(
  inp: &mut Input<'inp, C>,
  mark: EventMark,
  kind: K,
  body: impl FnOnce(&mut Input<'inp, C>) -> PResult<'inp, T, C>,
) -> PResult<'inp, T, C>
where
  C: Context<'inp>,
  C::Emitter: CstEmitter<'inp, C::Lexer, C::Error>,
  K: KindSpace,
{
  let out = body(inp)?;
  wrap(inp, mark, kind);
  Ok(out)
}

/// As [`node_at`], where `body` says whether there is a node: a token behind something shows what that
/// was. Is there?
#[inline]
pub fn node_at_if<'inp, C, K>(
  inp: &mut Input<'inp, C>,
  mark: EventMark,
  kind: K,
  body: impl FnOnce(&mut Input<'inp, C>) -> PResult<'inp, bool, C>,
) -> PResult<'inp, bool, C>
where
  C: Context<'inp>,
  C::Emitter: CstEmitter<'inp, C::Lexer, C::Error>,
  K: KindSpace,
{
  let is_there = body(inp)?;
  if is_there {
    wrap(inp, mark, kind);
  }
  Ok(is_there)
}

#[inline]
fn wrap<'inp, C, K>(inp: &mut Input<'inp, C>, mark: EventMark, kind: K)
where
  C: Context<'inp>,
  C::Emitter: CstEmitter<'inp, C::Lexer, C::Error>,
  K: KindSpace,
{
  inp.cst_start_at(mark, kind.raw());
  inp.cst_finish(kind.raw());
  count(kind);
}

#[cfg(not(feature = "lossless-coverage"))]
#[inline(always)]
fn count<K: KindSpace>(_: K) {}

#[cfg(feature = "lossless-coverage")]
use counter::count;
#[cfg(feature = "lossless-coverage")]
#[cfg_attr(docsrs, doc(cfg(feature = "lossless-coverage")))]
pub use counter::{hits, hits_of, reset};

/// The counts of a thread, one row for each kind space.
#[cfg(feature = "lossless-coverage")]
mod counter {
  use std::{cell::RefCell, collections::BTreeMap, vec, vec::Vec};

  use crate::lossless::KindSpace;

  thread_local! {
    /// By [`KindSpace::NAME`]. Each test runs in a thread of its own, so what one has reached says
    /// nothing about another.
    static HITS: RefCell<BTreeMap<&'static str, Vec<u32>>> = const { RefCell::new(BTreeMap::new()) };
  }

  #[inline]
  pub(super) fn count<K: KindSpace>(kind: K) {
    HITS.with(|hits| {
      let mut hits = hits.borrow_mut();
      let row = hits.entry(K::NAME).or_insert_with(|| vec![0; K::ALL.len()]);
      if let Some(slot) = row.get_mut(kind.raw() as usize) {
        *slot += 1;
      }
    });
  }

  /// Sets the counts of `K` in this thread to zero, before something is measured.
  pub fn reset<K: KindSpace>() {
    HITS.with(|hits| {
      if let Some(row) = hits.borrow_mut().get_mut(K::NAME) {
        row.fill(0);
      }
    });
  }

  /// The counts of `K` in this thread, by raw kind. Where nothing was counted they are zero.
  pub fn hits<K: KindSpace>() -> Vec<u32> {
    HITS.with(|hits| {
      hits
        .borrow()
        .get(K::NAME)
        .cloned()
        .unwrap_or_else(|| vec![0; K::ALL.len()])
    })
  }

  /// How many nodes of this kind were counted in this thread since the last [`reset`].
  pub fn hits_of<K: KindSpace>(kind: K) -> u32 {
    HITS.with(|hits| {
      hits
        .borrow()
        .get(K::NAME)
        .and_then(|row| row.get(kind.raw() as usize))
        .copied()
        .unwrap_or_default()
    })
  }
}
