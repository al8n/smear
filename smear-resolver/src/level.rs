//! The parents of a call, and one answer for each.

use core::{fmt, num::NonZeroUsize, ptr::NonNull};
use std::vec::Vec;

use futures_util::{StreamExt as _, stream::FuturesUnordered};

use crate::{Failure, Held, Holds, Output, Value};

#[cfg(test)]
mod tests;

/// Every parent that a field is asked of at once, in order.
///
/// A resolver below a root is given its whole level: the hundred products of a list come in one
/// call. One parent is a level of one. Two of them can be equal, since a list may name a product
/// twice.
///
/// [`map`](Self::map) and [`try_map`](Self::try_map) answer each of them:
///
/// ```
/// use smear_resolver::{Each, Level};
///
/// fn doubled(numbers: Level<'_, i32>) -> Each<i32> {
///   numbers.map(|number| number * 2)
/// }
///
/// let answers = doubled(Level::of(&[&1, &2, &3]));
/// let answers: Result<Vec<_>, _> = answers.iter().collect();
/// assert_eq!(answers.unwrap(), [&2, &4, &6]);
/// ```
pub struct Level<'l, P>(&'l [&'l P]);

impl<'l, P> Level<'l, P> {
  /// The level of `parents`, for a test of a resolver.
  pub const fn of(parents: &'l [&'l P]) -> Self {
    Self(parents)
  }

  /// How many parents it has.
  pub const fn len(self) -> usize {
    self.0.len()
  }

  /// Whether it has none, which no call has.
  pub const fn is_empty(self) -> bool {
    self.0.is_empty()
  }

  /// The parents. What is borrowed from one lives as long as the call.
  pub fn iter(self) -> impl ExactSizeIterator<Item = &'l P> {
    self.0.iter().copied()
  }

  fn from_addr(self) -> NonZeroUsize {
    // Every `Level<'l, P>` borrows `&'l [&'l P]`, whose elements are non-zero-sized references
    // `&'l P` even when `P` is a zero-sized type. While a call keeps its non-empty `parents`
    // buffer alive, no other live slice can share this base address.
    NonNull::from(self.0).addr()
  }

  /// Answers each parent with what `answer` makes of it.
  pub fn map<T>(self, mut answer: impl FnMut(&'l P) -> T) -> Each<T> {
    Each {
      answers: self.iter().map(|parent| Ok(answer(parent))).collect(),
      from: Some(self.from_addr()),
    }
  }

  /// Answers each parent with what `answer` makes of it. One that fails, fails alone.
  pub fn try_map<T, E: Into<Failure>>(
    self,
    mut answer: impl FnMut(&'l P) -> Result<T, E>,
  ) -> Each<T> {
    let answer = |parent| answer(parent).map_err(Into::into);
    Each {
      answers: self.iter().map(answer).collect(),
      from: Some(self.from_addr()),
    }
  }
}

impl<P> Clone for Level<'_, P> {
  fn clone(&self) -> Self {
    *self
  }
}

impl<P> Copy for Level<'_, P> {}

impl<P: fmt::Debug> fmt::Debug for Level<'_, P> {
  fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
    f.debug_list().entries(self.iter()).finish()
  }
}

/// One answer for each parent of a [`Level`], in its order: a value, or why there is none.
///
/// Only a level makes one, so that no parent is left out, and none gets the answer of another. A
/// resolver must answer the level it was given ([`Level::of`] is for tests); returning an `Each`
/// made from another level is refused by the table as an internal error. An `Each` kept from an
/// earlier call and answered later is never promised to be noticed.
#[derive(Clone)]
pub struct Each<T> {
  answers: Vec<Result<T, Failure>>,
  from: Option<NonZeroUsize>,
}

impl<T: fmt::Debug> fmt::Debug for Each<T> {
  fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
    f.debug_tuple("Each").field(&self.answers).finish()
  }
}

impl<T> Each<T> {
  /// The answer of a level of one.
  pub(crate) fn one(value: T) -> Self {
    Self {
      answers: std::vec![Ok(value)],
      from: None,
    }
  }

  /// Whether this `Each` was made from the live parent slice at `of`.
  pub(crate) const fn is_from(&self, of: NonZeroUsize) -> bool {
    matches!(self.from, Some(from) if from.get() == of.get())
  }

  /// Whether this `Each` came from [`Self::one`] rather than a [`Level`].
  pub(crate) const fn is_one(&self) -> bool {
    self.from.is_none()
  }

  /// How many answers it has.
  pub const fn len(&self) -> usize {
    self.answers.len()
  }

  /// Whether it has none, as the level that it answers.
  pub const fn is_empty(&self) -> bool {
    self.answers.is_empty()
  }

  /// The answers.
  pub fn iter(&self) -> impl ExactSizeIterator<Item = Result<&T, &Failure>> {
    self.answers.iter().map(Result::as_ref)
  }

  /// The value of each answer. They stay in the one list that the resolver made, which has one
  /// owner, and each value is a part of that.
  pub fn into_values<K: Holds<Self>>(
    self,
  ) -> impl ExactSizeIterator<Item = Result<Value<K>, Failure>>
  where
    T: Output<K>,
  {
    let each = Held::<_, K>::new(self);
    (0..each.get().len()).map(move |at| {
      let answer = each
        .lend()
        .try_part(|each| each.answers.get(at)?.as_ref().ok());
      answer.map(T::view).ok_or_else(|| {
        let answer = each.get().answers.get(at);
        let failure = answer.and_then(|answer| answer.as_ref().err());
        failure.cloned().unwrap_or_else(Failure::unknown)
      })
    })
  }
}

impl<T, E: Into<Failure>, F: Future<Output = Result<T, E>>> Each<F> {
  /// Awaits the futures side by side, for a service that knows one key at a time. One that fails,
  /// fails alone.
  ///
  /// ```
  /// use smear_resolver::{Each, Failure, Level};
  ///
  /// struct Product {
  ///   id: u32,
  /// }
  ///
  /// async fn stock(id: u32) -> Result<i32, Failure> {
  ///   // … asks another service …
  ///   Ok(i32::try_from(id).unwrap_or(0))
  /// }
  ///
  /// async fn stocks(products: Level<'_, Product>) -> Each<i32> {
  ///   products.map(|product| stock(product.id)).join().await
  /// }
  /// ```
  pub async fn join(self) -> Each<T> {
    // In a `FuturesUnordered` each future has an allocation of its own, and is polled when it was
    // woken itself. `join_all` and `FuturesOrdered` make a shared reference to a future at each
    // poll, and that ends a mutable one which the future holds into itself.
    let from = self.from;
    let mut waiting = FuturesUnordered::new();
    let start = |(at, future): (usize, Result<F, Failure>)| match future {
      Ok(future) => {
        waiting.push(async move { (at, future.await) });
        None
      }
      Err(failure) => Some(Err(failure)),
    };
    let futures = self.answers.into_iter().enumerate();
    let mut answers: Vec<Option<Result<T, Failure>>> = futures.map(start).collect();
    while let Some((at, answer)) = waiting.next().await {
      if let Some(place) = answers.get_mut(at) {
        *place = Some(answer.map_err(Into::into));
      }
    }
    let told = |answer: Option<_>| answer.unwrap_or_else(|| Err(Failure::unknown()));
    Each {
      answers: answers.into_iter().map(told).collect(),
      from,
    }
  }
}
