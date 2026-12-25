//! A count of the steps the generation takes, for the tests that hold its growth: each walk over
//! types, values and applied directives ticks once for each step, so that a count, and never a
//! clock, says how the work grows with the schema.

use core::cell::Cell;

std::thread_local! {
  static STEPS: Cell<usize> = const { Cell::new(0) };
}

/// Counts one step on this thread.
pub(crate) fn tick() {
  STEPS.with(|steps| steps.set(steps.get() + 1));
}

/// What `run` answers, and the steps it took on this thread.
pub(crate) fn counted<R>(run: impl FnOnce() -> R) -> (R, usize) {
  STEPS.with(|steps| steps.set(0));
  let answer = run();
  (answer, STEPS.with(Cell::get))
}

mod tests;
