//! Tasks that end with their owner, and work that blocks.

use std::boxed::Box;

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

/// Runs work that blocks, where the runtime has it done. It is called on a task of the runtime's.
pub(crate) type Blocking = fn(Box<dyn FnOnce() + Send + 'static>);

/// The [`Blocking`] of `R`.
pub(crate) fn blocking<R: RuntimeLite>(work: Box<dyn FnOnce() + Send + 'static>) {
  R::spawn_blocking_detach(work);
}
