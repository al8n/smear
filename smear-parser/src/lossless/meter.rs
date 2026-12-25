//! What a recovery costs.
//!
//! An input gives a token that was given back once more without reading the text again, and asks nothing
//! of its budget for it. So a search that ran to the end of the text and found nothing is cheap for the
//! budget, and it can be made anew at each token behind it: the time is the square of the text's length
//! then. A [`Meter`] counts what was taken and what was given back, and [`recover`](super::recover)
//! reads it before each search.

use core::cell::Cell;

use super::tk::{Answer, Emitter, KindOf, LexErrorOf, Lexer, Problem, alloc::Alloc, cst::Sink};

/// How many items a parse has taken, and how many of them it has given back.
///
/// An item is a token, or a text that the lexer refused.
#[derive(Debug, Clone, Default)]
pub struct Meter {
  taken: Cell<usize>,
  given_back: Cell<usize>,
  looked: Cell<usize>,
  refused: Cell<usize>,
}

impl Meter {
  /// The items that were taken and not given back: how far the parse is.
  #[inline]
  pub fn taken(&self) -> usize {
    self.taken.get()
  }

  /// The items that were taken and given back.
  #[inline]
  pub fn given_back(&self) -> usize {
    self.given_back.get()
  }

  /// The items that were taken, whether they were given back or not: the work.
  #[inline]
  pub fn spent(&self) -> usize {
    self.taken().saturating_add(self.given_back())
  }

  /// How often a text was told that the lexer refuses. The count does not go back with the parse, so a
  /// [look](super::recover::look) that has met such a text knows of it.
  #[inline]
  pub fn refused(&self) -> usize {
    self.refused.get()
  }

  /// How much of [`spent`](Self::spent) was a [look](super::recover::look)'s.
  #[inline]
  pub fn looked(&self) -> usize {
    self.looked.get()
  }

  /// All that was given back since [`given_back`](Self::given_back) was `before` was a look's.
  #[inline]
  pub(super) fn looked_since(&self, before: usize) {
    let items = self.given_back() - before;
    self.looked.set(self.looked().saturating_add(items));
  }

  #[inline]
  fn take(&self) {
    self.taken.set(self.taken() + 1);
  }

  #[inline]
  fn refuse(&self) {
    self.take();
    self.refused.set(self.refused() + 1);
  }

  /// The parse goes back to where it had taken so many.
  #[inline]
  fn go_back(&self, taken: usize) {
    let items = self.taken().saturating_sub(taken);
    self.given_back.set(self.given_back().saturating_add(items));
    self.taken.set(taken);
  }
}

/// An emitter that has a [`Meter`] in it.
pub trait Meters {
  /// What it has counted.
  fn meter(&self) -> &Meter;
}

/// An emitter around another one that counts what the parse takes and gives back. All else it hands on.
#[derive(Debug, Clone, Default)]
pub struct Metered<M> {
  inner: M,
  meter: Meter,
}

impl<M> Metered<M> {
  /// Counts from here on.
  #[inline]
  pub fn new(inner: M) -> Self {
    Self {
      inner,
      meter: Meter::default(),
    }
  }

  /// The emitter that hears of all else.
  #[inline]
  pub const fn inner_ref(&self) -> &M {
    &self.inner
  }
}

impl<M> Meters for Metered<M> {
  #[inline]
  fn meter(&self) -> &Meter {
    &self.meter
  }
}

impl<'inp, L: Lexer<'inp>, M: Meters, A: Alloc> Meters for Sink<'inp, L, M, A> {
  #[inline]
  fn meter(&self) -> &Meter {
    self.inner_ref().meter()
  }
}

/// A moment of a [`Metered`], with the inner emitter's.
#[derive(Debug, Clone, Copy)]
pub struct MeteredMark<M> {
  taken: usize,
  inner: M,
}

impl<'inp, L, E, M> Emitter<'inp, L, E> for Metered<M>
where
  L: Lexer<'inp>,
  M: Emitter<'inp, L, E>,
{
  type Mark = MeteredMark<M::Mark>;

  #[inline]
  fn mark(&mut self) -> Self::Mark {
    MeteredMark {
      taken: self.meter.taken(),
      inner: self.inner.mark(),
    }
  }

  #[inline]
  fn rewind(&mut self, to: &L::Offset, mark: Self::Mark) {
    self.meter.go_back(mark.taken);
    self.inner.rewind(to, mark.inner);
  }

  #[inline]
  fn error(&mut self, span: L::Span, error: E) -> Answer<E> {
    self.inner.error(span, error)
  }

  #[inline]
  fn lexer_error(&mut self, span: L::Span, error: LexErrorOf<'inp, L>) -> Answer<E> {
    self.meter.refuse();
    self.inner.lexer_error(span, error)
  }

  #[inline]
  fn problem<P: Problem<'inp, L>>(&mut self, span: L::Span, problem: P) -> Answer<E>
  where
    E: From<P>,
  {
    self.inner.problem(span, problem)
  }

  #[inline]
  fn warning(&mut self, span: L::Span, warning: E) -> Answer<E> {
    self.inner.warning(span, warning)
  }

  #[inline]
  fn skipped(&mut self, span: L::Span, tokens: usize) -> Answer<E> {
    self.inner.skipped(span, tokens)
  }

  #[inline]
  fn enter_label(&mut self, label: &'static str) {
    self.inner.enter_label(label);
  }

  #[inline]
  fn exit_label(&mut self) {
    self.inner.exit_label();
  }

  #[inline]
  fn bind(&mut self, src: &'inp L::Source) {
    self.inner.bind(src);
  }

  #[inline]
  fn token(&mut self, kind: KindOf<'inp, L>, start: &L::Offset, end: &L::Offset) {
    self.meter.take();
    self.inner.token(kind, start, end);
  }
}
