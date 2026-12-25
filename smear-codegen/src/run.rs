//! What one run is made of.

use std::sync::Arc;

use smear_compiler::graphqlx::{Analysis, Bound};

use crate::{CodegenOptions, Generator, Output, Plan, Plugin, Written, driver, written::Record};

/// One run: the generator that writes the tree, the plan it writes it by, and the plugins that add
/// to it.
pub struct Run<'r, 'a, G: ?Sized> {
  generator: &'r G,
  plan: Option<Plan<'a>>,
  plugins: Vec<&'r dyn Plugin>,
  /// What the run before it in its build wrote.
  earlier: Option<Arc<Record>>,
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
      earlier: None,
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

  /// The same run, after the one that `earlier` is the record of in the same build: a marker's impl that
  /// this one or one before it wrote for a type that no run writes is not written again.
  pub(crate) fn after(mut self, earlier: Option<Arc<Record>>) -> Self {
    self.earlier = earlier;
    self
  }

  /// What the run answers over `analysis`, for a caller that asks for no record.
  pub(crate) fn output(self, analysis: &Analysis, texts: &Bound<'_>) -> Output {
    self.start(analysis, texts, false).0
  }

  /// The options of the run's generator.
  pub(crate) fn options(&self) -> &CodegenOptions {
    self.generator.options().as_ref()
  }

  /// [`driver::run`], with a record of what it wrote when `recorded` asks for one.
  fn start(
    self,
    analysis: &Analysis,
    texts: &Bound<'_>,
    recorded: bool,
  ) -> (Output, Option<Record>) {
    let plan = self.plan.as_ref();
    driver::run(
      self.generator,
      plan,
      &self.plugins,
      analysis,
      texts,
      recorded,
      self.earlier.as_deref(),
    )
  }
}

/// What one run answers: the file or the reports, and what it wrote.
#[derive(Clone, Debug)]
pub struct Generated<'a> {
  output: Output,
  written: Option<Written<'a>>,
}

impl<'a> Generated<'a> {
  /// The file or the reports.
  #[inline]
  pub const fn output(&self) -> &Output {
    &self.output
  }

  /// The file or the reports, taken out.
  #[inline]
  pub fn into_output(self) -> Output {
    self.output
  }

  /// What the run wrote: there exactly when the output has a file.
  #[inline]
  pub const fn written(&self) -> Option<&Written<'a>> {
    self.written.as_ref()
  }
}

/// Generates the Rust source file of `analysis` by `run`, as [`generate`](crate::generate) does
/// for a run with no plan and no plugin.
///
/// A plan made from another analysis is `smear::codegen::model-error`, and nothing is written. What
/// the run wrote, [`Generated::written`], is what the plan of a later run finds items in.
///
/// A caller who makes several runs of one crate by hand owns a marker's impls for the types that no run
/// writes, a scalar's or the one that a plan holds a definition as: each run writes them for a marker of
/// another crate, and two are E0119. [`build::write_runs`](crate::build::write_runs) has each run write
/// what no earlier one did.
pub fn generate_run<'a, G: Generator + ?Sized>(
  run: Run<'_, 'a, G>,
  analysis: &'a Analysis,
  texts: &Bound<'_>,
) -> Generated<'a> {
  let (output, record) = run.start(analysis, texts, true);
  Generated {
    output,
    written: record.map(|record| Written::new(analysis.model(), record)),
  }
}
