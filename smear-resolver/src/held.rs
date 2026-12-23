//! A value that is shared, and the parts of one.
//!
//! A [`Held`] keeps a value alive, and points to it or to a part of it: a field, an element of a
//! list, what stands in an `Option`. A [`Lent`] is the same for as long as a borrow, and counts
//! nothing. So the answer of a resolver has one owner, and each value in it is reached without a
//! copy.
//!
//! # The one `unsafe` operation, and why it is sound
//!
//! This module has all of the crate's `unsafe`: the `NonNull::as_ref` in [`Held::get`], and the two
//! `unsafe impl`s that let a `Held` of a shared program cross threads. `get` answers a `&T` for as
//! long as the `Held` is borrowed. Four premises make that reference valid:
//!
//! - **P1, it points into what its owner keeps,** or to something that lives for ever. A `Held` is
//!   written in five places. The two impls of [`Holds`] put the value into its `Arc` or `Rc` first,
//!   and then point into that. [`Held::part`] and [`Held::try_part`] point where a getter says, and
//!   move the owner. [`Lent::keep`] points where its `Lent` does, and a `Lent` is written out of a
//!   `Held`, out of another `Lent` by a getter, and by [`Lent::entries`].
//!
//!   A getter is taken for every lifetime, `for<'x> FnOnce(&'x T) -> &'x U`, and `T` and `U` are
//!   `'static`. So it answers for a borrow that is as long as the owner's life too, and it does not
//!   know which one it was given. What it answers is therefore borrowed from its argument or lives
//!   for ever. A reference that it captured lives for neither, and rustc refuses it. The bounds of
//!   `entries` say the same of an iterator. The bound `'static` is part of it: a `T` or a `U` with
//!   a lifetime of its own would tell the getter that `'x` is no longer than that.
//! - **P2, what it points into is alive.** The `Held` has a count of that owner for its whole life.
//! - **P3, nobody changes or takes it.** The owner is private, and nothing here asks it for a
//!   `&mut` or for its value back. What a value changes behind a `&`, as a `Cell` does, it may
//!   change here as well.
//! - **P4, it stays where it is.** The allocation of an `Arc` or an `Rc` does not move with its
//!   handle. The field is a pointer and no `&'static T`, since a reference promises more: one that
//!   is passed to a function holds until that returns, and the function may drop the last owner.
//!
//! The kinds are sealed, so an owner is one of the two types that this is said of. [`Holds`] is
//! sealed too, and nobody else writes a `Held`.
//!
//! **Threads.** A `Held` lends a `&T`, and has an owner. To send or to share one takes `T: Sync`
//! for the first. The second is an `Arc<dyn Any + Send + Sync>` in a shared program, which can do
//! both. A `Held` of a [`Local`] program has an `Rc`, whose count is of one thread, and it has
//! neither impl.
//!
//! `held/plants.rs` breaks P1, P4 and the two impls, each behind a `cfg` of its own, and a lane that
//! must see it does. P2 has no plant: a `Held` that took no count would free its owner twice, and the
//! tests that keep two parts of one value would meet that.

use core::fmt;
#[cfg(not(smear_resolver_plant_static_reference))]
use core::ptr::NonNull;
use std::{rc::Rc, sync::Arc};

#[cfg(smear_resolver_plant_static_reference)]
use plants::NonNull;

use crate::kind::{
  Kind, Local, Shared,
  sealed::{TOKEN, Token},
};

#[cfg(any(
  smear_resolver_plant_early_pointer,
  smear_resolver_plant_loose_getter,
  smear_resolver_plant_static_reference,
  smear_resolver_plant_local_sent,
  smear_resolver_plant_local_shared,
  smear_resolver_plant_cell_sent,
  smear_resolver_plant_cell_shared,
))]
mod plants;
#[cfg(test)]
mod tests;

/// A value that is shared, or a part of one.
///
/// It keeps the whole value alive, and lends the part. A clone is one more count.
///
/// ```
/// use smear_resolver::Held;
///
/// struct Product {
///   name: String,
/// }
///
/// let product: Held<Product> = Held::new(Product { name: "tea".into() });
/// let name = product.part(|product| &product.name);
/// assert_eq!(name.get(), "tea");
/// ```
///
/// There is no `Deref`: the value is reached by [`get`](Self::get). So a method that is added here
/// later never takes the place of one that the value has.
pub struct Held<T: ?Sized + 'static, K: Kind = Shared> {
  part: NonNull<T>,
  owner: K::Owner,
}

// SAFETY: who is sent a `Held` reads its `T`, which `T: Sync` allows, and may drop the owner, which
// is an `Arc<dyn Any + Send + Sync>` and `Send` itself.
#[cfg(not(smear_resolver_plant_cell_sent))]
unsafe impl<T: ?Sized + Sync> Send for Held<T, Shared> {}

// SAFETY: who shares a `Held` reads its `T`, which `T: Sync` allows, and may clone the owner, which
// is an `Arc<dyn Any + Send + Sync>` and `Sync` itself.
#[cfg(not(smear_resolver_plant_cell_shared))]
unsafe impl<T: ?Sized + Sync> Sync for Held<T, Shared> {}

impl<T: 'static, K: Holds<T>> Held<T, K> {
  /// Takes `value` in. This is the one place that allocates.
  pub fn new(value: T) -> Self {
    K::hold(value, TOKEN)
  }
}

impl<T: ?Sized + 'static, K: Kind> Held<T, K> {
  /// What is held.
  pub fn get(&self) -> &T {
    // SAFETY: `part` points into what `owner` keeps, or to what lives for ever (P1). The owner is
    // alive as long as `self` is borrowed (P2), nobody has the value exclusively (P3), and it has
    // not moved (P4).
    unsafe { self.part.as_ref() }
  }

  /// The same for as long as this one is borrowed, and without a count.
  pub fn lend(&self) -> Lent<'_, T, K> {
    Lent {
      part: self.get(),
      owner: &self.owner,
    }
  }

  /// A part of it, in its place: the owner moves, and nothing is counted. What `of` answers is
  /// borrowed from its argument, or lives for ever.
  ///
  /// Where the whole is still wanted, it is lent: `held.lend().part(…).keep()`.
  pub fn part<U: ?Sized + 'static>(self, of: impl for<'x> FnOnce(&'x T) -> &'x U) -> Held<U, K> {
    Held {
      part: NonNull::from(of(self.get())),
      owner: self.owner,
    }
  }

  /// A part that may not be there. If it is not, this share of the whole is dropped.
  pub fn try_part<U: ?Sized + 'static>(
    self,
    of: impl for<'x> FnOnce(&'x T) -> Option<&'x U>,
  ) -> Option<Held<U, K>> {
    Some(Held {
      part: NonNull::from(of(self.get())?),
      owner: self.owner,
    })
  }
}

impl<T: ?Sized + 'static, K: Kind> Clone for Held<T, K> {
  fn clone(&self) -> Self {
    self.lend().keep()
  }
}

impl<T: ?Sized + fmt::Debug + 'static, K: Kind> fmt::Debug for Held<T, K> {
  fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
    T::fmt(self.get(), f)
  }
}

/// A [`Held`] for as long as a borrow of it. It is copied, and counts nothing until it is kept.
///
/// As in a [`Held`], there is no `Deref`: the value is reached by [`get`](Self::get).
pub struct Lent<'h, T: ?Sized + 'static, K: Kind = Shared> {
  part: &'h T,
  owner: &'h K::Owner,
}

impl<'h, T: ?Sized + 'static, K: Kind> Lent<'h, T, K> {
  /// What is lent, for the whole borrow.
  pub fn get(self) -> &'h T {
    self.part
  }

  /// A part of it. What `of` answers is borrowed from its argument, or lives for ever.
  #[cfg(not(smear_resolver_plant_loose_getter))]
  pub fn part<U: ?Sized + 'static>(
    self,
    of: impl for<'x> FnOnce(&'x T) -> &'x U,
  ) -> Lent<'h, U, K> {
    Lent {
      part: of(self.part),
      owner: self.owner,
    }
  }

  /// A part that may not be there.
  pub fn try_part<U: ?Sized + 'static>(
    self,
    of: impl for<'x> FnOnce(&'x T) -> Option<&'x U>,
  ) -> Option<Lent<'h, U, K>> {
    of(self.part).map(|part| Lent {
      part,
      owner: self.owner,
    })
  }

  /// The entries of a map, each as two parts of it.
  pub fn entries<A: ?Sized + 'static, B: ?Sized + 'static>(
    self,
  ) -> impl Iterator<Item = (Lent<'h, A, K>, Lent<'h, B, K>)>
  where
    for<'x> &'x T: IntoIterator<Item = (&'x A, &'x B)>,
  {
    let owner = self.owner;
    let entries = self.part.into_iter();
    entries.map(move |(key, value)| (Lent { part: key, owner }, Lent { part: value, owner }))
  }

  /// Keeps it, for one more count.
  pub fn keep(self) -> Held<T, K> {
    Held {
      part: NonNull::from(self.part),
      owner: self.owner.clone(),
    }
  }
}

impl<T: ?Sized + 'static, K: Kind> Clone for Lent<'_, T, K> {
  fn clone(&self) -> Self {
    *self
  }
}

impl<T: ?Sized + 'static, K: Kind> Copy for Lent<'_, T, K> {}

impl<T: ?Sized + fmt::Debug + 'static, K: Kind> fmt::Debug for Lent<'_, T, K> {
  fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
    T::fmt(self.part, f)
  }
}

/// A kind of program that can hold a `T`. There is nothing to implement: a [`Shared`] program holds
/// what is `Send` and `Sync`, and a [`Local`] one holds all.
///
/// In a bound the kind stands first: `K: Holds<Product>`. rustc never infers the type that a bound
/// is about, so the kind comes from the program. A product with an `Rc` in it is then refused for
/// its `Rc`, and is not taken for one of a local program.
pub trait Holds<T: 'static>: Kind {
  /// Takes `value` in.
  #[doc(hidden)]
  fn hold(value: T, _: Token) -> Held<T, Self>;

  /// The same value, whose type is put away.
  #[doc(hidden)]
  fn erase(value: &T) -> &Self::Any;
}

impl<T: Send + Sync + 'static> Holds<T> for Shared {
  #[cfg(not(smear_resolver_plant_early_pointer))]
  fn hold(value: T, _: Token) -> Held<T, Self> {
    let owner = Arc::new(value);
    let part = NonNull::from(&*owner);
    Held { part, owner }
  }

  #[cfg(smear_resolver_plant_early_pointer)]
  fn hold(value: T, _: Token) -> Held<T, Self> {
    let part = NonNull::from(&value);
    let owner = Arc::new(value);
    Held { part, owner }
  }

  fn erase(value: &T) -> &Self::Any {
    value
  }
}

impl<T: 'static> Holds<T> for Local {
  fn hold(value: T, _: Token) -> Held<T, Self> {
    let owner = Rc::new(value);
    let part = NonNull::from(&*owner);
    Held { part, owner }
  }

  fn erase(value: &T) -> &Self::Any {
    value
  }
}
