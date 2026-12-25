//! The two kinds of program: the values and futures of one move between threads, and those of the
//! other stay on theirs.

use core::{
  any::Any,
  fmt,
  pin::Pin,
  task::{Context, Poll},
};
use std::{boxed::Box, rc::Rc, sync::Arc};

use sealed::{TOKEN, Token};

#[cfg(test)]
mod tests;

pub(crate) mod sealed {
  //! What keeps the traits of this crate to its two kinds.

  /// What a kind is, and nothing else.
  pub trait Sealed {}

  impl Sealed for super::Shared {}
  impl Sealed for super::Local {}

  /// An argument of each function that this crate alone calls. Nobody else can name its type, so
  /// nobody else can implement a trait that has such a function.
  pub struct Token(());

  /// The one that this crate gives.
  pub(crate) const TOKEN: Token = Token(());
}

/// What a program does with its values and its futures: [`Shared`] or [`Local`], and no third.
pub trait Kind: sealed::Sealed + Copy + fmt::Debug + 'static {
  /// Keeps a value alive, whatever its type.
  #[doc(hidden)]
  type Owner: Clone + 'static;

  /// Any value that a program of this kind can hold.
  #[doc(hidden)]
  type Any: ?Sized + 'static;

  /// A future in a box.
  #[doc(hidden)]
  type Dyn<'f, T>: Future<Output = T> + Unpin;

  /// The same value, without what the kind knows of it.
  #[doc(hidden)]
  fn plain(value: &Self::Any) -> &dyn Any;
}

/// Values and futures move between threads: a server whose tasks run where there is room.
///
/// A program is of this kind if nobody says otherwise.
#[derive(Clone, Copy, Debug)]
pub struct Shared;

/// Values and futures stay on one thread, and may hold an `Rc` or a `RefCell`: a server with a
/// program of its own on each core, and a program that blocks.
#[derive(Clone, Copy, Debug)]
pub struct Local;

impl Kind for Shared {
  type Owner = Arc<dyn Any + Send + Sync>;
  type Any = dyn Any + Send + Sync;
  type Dyn<'f, T> = Pin<Box<dyn Future<Output = T> + Send + 'f>>;

  fn plain(value: &Self::Any) -> &dyn Any {
    value
  }
}

impl Kind for Local {
  type Owner = Rc<dyn Any>;
  type Any = dyn Any;
  type Dyn<'f, T> = Pin<Box<dyn Future<Output = T> + 'f>>;

  fn plain(value: &Self::Any) -> &dyn Any {
    value
  }
}

/// A future in a box, as the kind of its program asks: one that can go to another thread, or any.
///
/// [`pin`] makes one. It is a type of its own and no projection of the kind, so rustc infers the
/// kind through it.
#[must_use = "a future does nothing until it is awaited"]
pub struct Boxed<'f, T, K: Kind = Shared>(K::Dyn<'f, T>);

impl<T, K: Kind> Future for Boxed<'_, T, K> {
  type Output = T;

  fn poll(mut self: Pin<&mut Self>, cx: &mut Context<'_>) -> Poll<T> {
    Pin::new(&mut self.0).poll(cx)
  }
}

impl<T, K: Kind> fmt::Debug for Boxed<'_, T, K> {
  fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
    f.debug_struct("Boxed").finish_non_exhaustive()
  }
}

/// A kind of program that can run the future `F`. There is nothing to implement: a [`Shared`]
/// program runs what is `Send`, and a [`Local`] one runs all.
pub trait Boxes<'f, F: Future>: Kind {
  /// Puts `future` into a box.
  #[doc(hidden)]
  fn boxed(future: F, _: Token) -> Self::Dyn<'f, F::Output>;
}

impl<'f, F: Future + Send + 'f> Boxes<'f, F> for Shared {
  fn boxed(future: F, _: Token) -> Self::Dyn<'f, F::Output> {
    Box::pin(future)
  }
}

impl<'f, F: Future + 'f> Boxes<'f, F> for Local {
  fn boxed(future: F, _: Token) -> Self::Dyn<'f, F::Output> {
    Box::pin(future)
  }
}

/// Puts `future` into a box, as `Box::pin` does, for the kind that the box is wanted by.
pub fn pin<'f, F: Future, K: Boxes<'f, F>>(future: F) -> Boxed<'f, F::Output, K> {
  Boxed(K::boxed(future, TOKEN))
}
