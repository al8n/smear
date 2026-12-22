//! What one run is made of.

use smear_compiler::graphqlx::{Analysis, Bound};

use crate::{Generator, Output, Plan, driver};

/// One run: the generator that writes the tree, and the plan it writes it by.
#[derive(Debug)]
pub struct Run<'r, 'a, G: ?Sized> {
  generator: &'r G,
  plan: Option<Plan<'a>>,
}

impl<'r, 'a, G: Generator + ?Sized> Run<'r, 'a, G> {
  /// A run of `generator` with no plan: every definition gets its item, with every member.
  #[inline]
  pub const fn new(generator: &'r G) -> Self {
    Self {
      generator,
      plan: None,
    }
  }

  /// The same run, by `plan`.
  #[must_use]
  pub fn with_plan(mut self, plan: Plan<'a>) -> Self {
    self.plan = Some(plan);
    self
  }
}

/// Generates the Rust source file of `analysis` by `run`, as [`generate`](crate::generate) does
/// for a run with no plan.
///
/// A plan made from another analysis is `smear::codegen::model-error`, and nothing is written.
pub fn generate_run<'a, G: Generator + ?Sized>(
  run: Run<'_, 'a, G>,
  analysis: &'a Analysis,
  texts: &Bound<'_>,
) -> Output {
  driver::run(run.generator, run.plan.as_ref(), analysis, texts)
}
