//! What one run is made of.

use smear_compiler::graphqlx::{Analysis, Bound};

use crate::{Generator, Output, Plan, Plugin, driver};

/// One run: the generator that writes the tree, the plan it writes it by, and the plugins that add
/// to it.
pub struct Run<'r, 'a, G: ?Sized> {
  generator: &'r G,
  plan: Option<Plan<'a>>,
  plugins: Vec<&'r dyn Plugin>,
}

impl<'r, 'a, G: Generator + ?Sized> Run<'r, 'a, G> {
  /// A run of `generator` with no plan and no plugin: every definition gets its item, with every
  /// member.
  #[inline]
  pub const fn new(generator: &'r G) -> Self {
    Self {
      generator,
      plan: None,
      plugins: Vec::new(),
    }
  }

  /// The same run, by `plan`.
  #[must_use]
  pub fn with_plan(mut self, plan: Plan<'a>) -> Self {
    self.plan = Some(plan);
    self
  }

  /// The same run, with `plugins` beside the generator in place of those given before. Their order is
  /// the order of the items they add for one definition.
  #[must_use]
  pub fn with_plugins(mut self, plugins: &[&'r dyn Plugin]) -> Self {
    self.plugins = plugins.to_vec();
    self
  }
}

/// Generates the Rust source file of `analysis` by `run`, as [`generate`](crate::generate) does
/// for a run with no plan and no plugin.
///
/// A plan made from another analysis is `smear::codegen::model-error`, and nothing is written.
pub fn generate_run<'a, G: Generator + ?Sized>(
  run: Run<'_, 'a, G>,
  analysis: &'a Analysis,
  texts: &Bound<'_>,
) -> Output {
  driver::run(
    run.generator,
    run.plan.as_ref(),
    &run.plugins,
    analysis,
    texts,
  )
}
