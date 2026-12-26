//! Tasks that end with their owner, guarded drops, and work that blocks.

use core::panic::AssertUnwindSafe;
use std::{boxed::Box, panic::catch_unwind};

use agnostic_lite::{AsyncSpawner, JoinHandle, RuntimeLite};

type Handle<R> = <<R as RuntimeLite>::Spawner as AsyncSpawner>::JoinHandle<()>;

/// A spawned task that ends with its owner. A handle alone does not do: tokio's detaches its task
/// when it is dropped, and smol's cancels it.
pub(crate) struct Task<R: RuntimeLite>(Option<Handle<R>>);

impl<R: RuntimeLite> Task<R> {
  /// Runs `future` until it is done, or this is dropped.
  pub(crate) fn spawn(future: impl Future<Output = ()> + Send + 'static) -> Self {
    Self(Some(R::spawn(future)))
  }
}

impl<R: RuntimeLite> Drop for Task<R> {
  fn drop(&mut self) {
    if let Some(handle) = self.0.take() {
      JoinHandle::abort(handle);
    }
  }
}

/// Drops `value` inside an unwind boundary so a panicking destructor cannot unwind past a cleanup
/// path or abort a cancelled task. If dropping the caught panic payload itself panics, the nested
/// payload is forgotten rather than unwinding again.
pub(crate) fn quiet_drop<T>(value: T) {
  if let Err(payload) = catch_unwind(AssertUnwindSafe(move || drop(value)))
    && let Err(nested) = catch_unwind(AssertUnwindSafe(move || drop(payload)))
  {
    core::mem::forget(nested);
  }
}

/// Owns an application value held by a spawned task and drops it through [`quiet_drop`] if the
/// task is cancelled before first poll, while suspended, or on return.
pub(crate) struct Guarded<T>(Option<T>);

impl<T> Guarded<T> {
  /// Wraps `value` so its drop runs inside [`quiet_drop`].
  pub(crate) const fn new(value: T) -> Self {
    Self(Some(value))
  }

  /// Borrows the inner value while it is still present.
  pub(crate) fn as_mut(&mut self) -> Option<&mut T> {
    self.0.as_mut()
  }

  /// Takes the inner value so the caller can move or drop it explicitly.
  pub(crate) fn take(&mut self) -> Option<T> {
    self.0.take()
  }
}

impl<T> Drop for Guarded<T> {
  fn drop(&mut self) {
    if let Some(value) = self.0.take() {
      quiet_drop(value);
    }
  }
}

/// Runs work that blocks, where the runtime has it done. It is called on a task of the runtime's.
pub(crate) type Blocking = fn(Box<dyn FnOnce() + Send + 'static>);

/// The [`Blocking`] of `R`.
pub(crate) fn blocking<R: RuntimeLite>(work: Box<dyn FnOnce() + Send + 'static>) {
  R::spawn_blocking_detach(work);
}
