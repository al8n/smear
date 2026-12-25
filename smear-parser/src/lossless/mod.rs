//! What the lossless layers of both dialects stand on.
//!
//! The crate has the parts that name no dialect at its root, and each dialect builds its grammar of them
//! under a module of its own, and imports nothing of the other one's. This module is that for the lossless
//! layers: the contract of a [kind space](KindSpace), how a production looks at a token with the trivia in
//! front of it, how it opens a node and how it goes on behind an error, and what a parse gives.
//!
//! What names a token, a kind, a keyword or an error of a dialect is not here. The productions are not
//! either: a shared one would need more hooks than it has lines. `tests/lossless_isolation.rs` holds the
//! line.
//!
//! # A dialect
//!
//! - its kinds implement [`KindSpace`];
//! - its context is a [`LosslessContext`], with a trait over it that says which tokens its lexer gives;
//! - its productions use [`trivia`], [`coverage`] and [`recover`], with its own tables;
//! - its door makes a [`Parse`](runner::Parse) of what they have written down, with
//!   [`runner::finish_root`].

// Each module has its words in its own `//!` header and none here: rustdoc resolves the links of both in
// the scope of the first of them.
//
// Nearly all of it is `pub`, and that keeps the build green in which there is no dialect, as
// `cargo hack --each-feature` makes it: what is `pub(crate)` has no caller there, and the lint for dead
// code is an error in CI. Whatever is not `pub` has the `cfg` of a dialect.

pub mod ast;

pub mod coverage;

#[cfg(any(feature = "graphql", feature = "graphqlx"))]
mod macros;

pub mod meter;

pub mod project;

pub mod recover;

pub mod runner;

pub mod source;

pub mod trivia;

pub use source::{LosslessSource, LosslessView, NonUtf8Source, Refused, SourceTooLong};

#[cfg(any(feature = "graphql", feature = "graphqlx"))]
pub(crate) use macros::{
  description_head_predicate, directive_location_predicate, lossless_door, lossless_drivers,
  lossless_error_impls, lossless_roots,
};

/// tokora's input layer, by the crate's one name for it.
pub(crate) use crate::tk;

use tk::{
  Context, CstEmitter, Lexer,
  problem::{UnexpectedEndOf, UnexpectedTokenOf},
};
use tokora::SimpleSpan;

/// What the parts of this module ask of the context that a lossless parse runs in.
///
/// The text is counted in bytes. The emitter hears where a node begins and ends, and has a
/// [`Meter`](meter::Meter) that a recovery reads. The error takes a token that nobody expected, and the
/// end of the source where a token has to stand.
///
/// Whatever fits is one. A dialect asks for its own tokens besides, in a trait of its own over this one,
/// and its productions have that single bound.
pub trait LosslessContext<'inp>:
  Context<
    'inp,
    Lexer: Lexer<'inp, Offset = usize, Span = SimpleSpan>,
    Emitter: CstEmitter<'inp, <Self as Context<'inp>>::Lexer, <Self as Context<'inp>>::Error>
               + meter::Meters,
    Error: From<UnexpectedTokenOf<'inp, Self>> + From<UnexpectedEndOf<'inp, Self>>,
  >
{
}

impl<'inp, C> LosslessContext<'inp> for C where
  C: Context<
      'inp,
      Lexer: Lexer<'inp, Offset = usize, Span = SimpleSpan>,
      Emitter: CstEmitter<'inp, <C as Context<'inp>>::Lexer, <C as Context<'inp>>::Error>
                 + meter::Meters,
      Error: From<UnexpectedTokenOf<'inp, C>> + From<UnexpectedEndOf<'inp, C>>,
    >
{
}

/// What a dialect's syntax-kind space must provide for the shared runner, coverage counter and
/// typed layer to work over it.
///
/// The three kinds that no grammar has, and the way to a raw number and back, are needed by the profile
/// of the tree, by its check of a kind, by the counts of [`coverage`] and by `rowan::Language`.
///
/// `test_support::assert_kind_space_is_well_formed`, with `feature = "test-support"`, checks an impl.
///
/// # What has to hold, and for what
///
/// - [`raw`](Self::raw) is the declaration index, so [`from_raw`](Self::from_raw) can index
///   [`ALL`](Self::ALL). This is what makes the sink's kind validator a bounds check rather than a
///   match.
/// - The bookkeeping triple is the **last three** kinds, in the order [`ERROR`](Self::ERROR),
///   [`GAP`](Self::GAP), [`ROOT`](Self::ROOT). The shared runner is parameterised over them; a
///   dialect that appends a content kind after `Root` breaks the coverage tally's width and the
///   validator's upper bound at once.
/// - Nothing may occupy `u16::MAX`, which tokora reserves crate-wide as a tombstone.
pub trait KindSpace: Copy + Eq + core::fmt::Debug + 'static {
  /// The dialect's short name — `"graphql"`, `"graphqlx"`.
  ///
  /// Keys the coverage tally's lane and names the space in the validator's panic. It is on the
  /// *kind space* rather than on a separate marker because the kind space is the thing that is
  /// per-dialect in every one of those places.
  const NAME: &'static str;

  /// The recovery-hole kind the sink materializes a skipped region as.
  const ERROR: Self;

  /// The gap-tile kind the sink materializes uncovered bytes as.
  const GAP: Self;

  /// The synthetic document root `finish` is named at.
  const ROOT: Self;

  /// Every kind, in declaration order. [`from_raw`](Self::from_raw) indexes this by raw value.
  const ALL: &'static [Self];

  /// The raw `u16` the event channel and the sink speak.
  fn raw(self) -> u16;

  /// The fallible inverse of [`raw`](Self::raw).
  ///
  /// `rowan::Language::kind_from_raw` has no fallible form, which is why tokora carries the kind
  /// validator as profile data. This is the door that validator uses.
  fn from_raw(raw: u16) -> Option<Self>;
}

/// A check of a [`KindSpace`] impl, with `feature = "test-support"`.
///
/// The trait is open, and a dialect outside of this crate implements it. What has to hold is said in its
/// documentation, and nothing else asks for it before the tree refuses a kind.
#[cfg(feature = "test-support")]
#[cfg_attr(docsrs, doc(cfg(feature = "test-support")))]
pub mod test_support {
  use super::KindSpace;

  /// Assert `K` satisfies every invariant [`KindSpace`] states.
  ///
  /// Written once, so that a dialect has the checks with its impl.
  pub fn assert_kind_space_is_well_formed<K: KindSpace>() {
    assert!(
      !K::ALL.is_empty(),
      "{}: the kind space is empty, so every loop below is vacuous",
      K::NAME
    );

    for (index, kind) in K::ALL.iter().enumerate() {
      assert_eq!(
        kind.raw(),
        index as u16,
        "{}: declaration index drifted at {kind:?}",
        K::NAME
      );
      assert_ne!(
        kind.raw(),
        u16::MAX,
        "{}: {kind:?} collides with tokora's tombstone",
        K::NAME
      );
      assert_eq!(
        K::from_raw(kind.raw()),
        Some(*kind),
        "{}: {kind:?} did not round-trip through raw {}",
        K::NAME,
        kind.raw()
      );
    }

    let content = K::ALL.len() as u16 - 3;
    assert_eq!(
      K::ERROR.raw(),
      content,
      "{}: ERROR is not third-from-last",
      K::NAME
    );
    assert_eq!(
      K::GAP.raw(),
      content + 1,
      "{}: GAP is not second-from-last",
      K::NAME
    );
    assert_eq!(K::ROOT.raw(), content + 2, "{}: ROOT is not last", K::NAME);

    assert_eq!(
      K::from_raw(K::ALL.len() as u16),
      None,
      "{}: from_raw admitted a kind one past the end",
      K::NAME
    );
  }
}
