//! What the unit tests share: an analysis of one package, `begin` run alone, `generate` with the
//! base or with another generator, and a generator that records and marks.

use core::cell::RefCell;

use quote::format_ident;
use smear_compiler::graphqlx::{
  Analysis, Bound, Cx, Def, DefKind, Diagnostics, Layout, Limits, Options, Package, Packages,
  SourceFile, SourceId, Tier, Visitor, analyze as analyze_packages, schema, visit,
};
use syn::parse_quote;
use tokora::diagnostic::Diagnose;

use crate::{
  Base, BaseForm, CodegenOptions, ExternPackage, GenCx, Generator, Item, Items, Output, Plan,
  Plugin, Run,
  base::{self, Lookups},
  build::Schema,
  driver::{Driver, Tables},
};

/// `files`, each a path and a text, analyzed as the root package `app` (`Flat`, `Std`) alone,
/// under `Limits::new()` and `Options::new()`.
pub(crate) fn analyze(files: &[(&str, &str)]) -> Analysis {
  let root: Package<&str> = Package::new("app", Layout::Flat, Tier::Std).with_files(
    files
      .iter()
      .map(|&(path, text)| SourceFile::new(path, text)),
  );
  analyze_packages(&root, &[], &Limits::new(), &Options::new())
}

/// `files` analyzed as the root package `app` (`Flat`, `Std`) with the base added in the form and
/// under the names of `options`, through `build::Schema`.
pub(crate) fn analyze_with_base(files: &[(&str, &str)], options: &CodegenOptions) -> Analysis {
  let root: Package<&str> = Package::new("app", Layout::Flat, Tier::Std).with_files(
    files
      .iter()
      .map(|&(path, text)| SourceFile::new(path, text)),
  );
  let generator = Base::new(options.clone());
  Schema::new(&generator, &root, &[]).analyze(&Limits::new(), &Options::new())
}

/// `packages`, each a name and its one file, analyzed with the base: the first is the root, and
/// each declares every one after it. Nothing is reported but a missing query root.
pub(crate) fn analyze_all(packages: &[(&str, &str)]) -> Analysis {
  let mut all: Vec<Package<&str>> = packages
    .iter()
    .enumerate()
    .map(|(index, &(name, text))| {
      Package::new(name, Layout::Flat, Tier::Std)
        .with_files([SourceFile::new("schema.graphqlx", text)])
        .with_dependencies(packages[index + 1..].iter().map(|(name, _)| *name))
    })
    .collect();
  let root = all.remove(0);
  let analysis = Schema::new(&Base::new(CodegenOptions::new()), &root, &all)
    .analyze(&Limits::new(), &Options::new());
  let unexpected: Vec<_> = analysis
    .diagnostics()
    .iter()
    .filter(|report| report.code() != schema::MISSING_QUERY_ROOT_OPERATION_TYPE)
    .collect();
  assert!(unexpected.is_empty(), "{unexpected:#?}");
  analysis
}

/// The options that waive the query root a library has not, and state each of `packages`, a name
/// and a path.
pub(crate) fn stating(packages: &[(&str, &str)]) -> CodegenOptions {
  CodegenOptions::new()
    .with_waived([schema::MISSING_QUERY_ROOT_OPERATION_TYPE])
    .with_extern_packages(
      packages
        .iter()
        .map(|&(name, path)| ExternPackage::new(name, syn::parse_str(path).expect("a path"))),
    )
}

/// Runs `run` with `analysis`'s sources bound as a build binds them for `generator`, to the base
/// alone: its file, in its own package or in the root, with the very text `generator`'s options
/// hold, as `build::Schema` adds it. The analyses these tests make with the base hold it at that
/// place, so `generate` identifies it as it identifies an injected base; no other file's text is
/// bound.
fn with_base_bound<G: Generator + ?Sized, R>(
  generator: &G,
  analysis: &Analysis,
  run: impl FnOnce(&Bound<'_>) -> R,
) -> R {
  let options = generator.options().as_ref();
  let names = options.base_names();
  let model = analysis.model();
  let name = model.package(model.root_package()).name();
  let file = SourceFile::new(names.file(), names.text());
  let (root, dependencies) = match options.base_form() {
    BaseForm::Package => (
      Package::new(name, Layout::Flat, Tier::Std),
      vec![Package::new(names.package(), Layout::Flat, Tier::Alloc).with_files([file])],
    ),
    _ => (
      Package::new(name, Layout::Flat, Tier::Std).with_files([file]),
      Vec::new(),
    ),
  };
  run(&analysis.sources().bind(&root, &dependencies))
}

/// The base's file in `analysis` as `generate` identifies it for `generator`, through
/// [`with_base_bound`].
pub(crate) fn injected<G: Generator + ?Sized>(
  generator: &G,
  analysis: &Analysis,
) -> Option<SourceId> {
  with_base_bound(generator, analysis, |texts| {
    base::injected(
      analysis.model(),
      analysis.sources(),
      texts,
      generator.options().as_ref(),
    )
  })
}

/// The base's definitions in `analysis` under `options`, the base identified as `generate`
/// identifies it.
pub(crate) fn base_lookups(analysis: &Analysis, options: &CodegenOptions) -> Lookups {
  let base = Base::new(options.clone());
  Lookups::find(analysis.model(), injected(&base, analysis), base.options())
}

/// `begin` alone, as `generate` runs it for the base under `options`: the tables it builds, and
/// what it reported.
pub(crate) fn begin(analysis: &Analysis, options: &CodegenOptions) -> (Tables, Diagnostics) {
  let base = Base::new(options.clone());
  let injected = injected(&base, analysis);
  begin_with(analysis, &base, None, injected)
}

/// `begin` alone, as `generate` runs it for `generator`: the tables it builds, and what it
/// reported.
pub(crate) fn begin_for<G: Generator + ?Sized>(
  generator: &G,
  analysis: &Analysis,
) -> (Tables, Diagnostics) {
  let injected = injected(generator, analysis);
  begin_with(analysis, generator, None, injected)
}

/// `begin` alone, as `generate_run` runs it for the base under `options` by `plan`: the tables it
/// builds, and what it reported.
pub(crate) fn begin_run(
  analysis: &Analysis,
  options: &CodegenOptions,
  plan: &Plan<'_>,
) -> (Tables, Diagnostics) {
  let base = Base::new(options.clone());
  let injected = injected(&base, analysis);
  begin_with(analysis, &base, Some(plan), injected)
}

/// `begin` alone under `options`, with `claimed` taken for the base's file whatever its text: a
/// stand-in for an injection of another text than the options', which no build makes.
pub(crate) fn begin_claiming(
  analysis: &Analysis,
  options: &CodegenOptions,
  claimed: SourceId,
) -> (Tables, Diagnostics) {
  begin_with(analysis, &Base::new(options.clone()), None, Some(claimed))
}

/// `begin` alone under `generator`, with `injected` for the base's file.
fn begin_with<G: Generator + ?Sized>(
  analysis: &Analysis,
  generator: &G,
  plan: Option<&Plan<'_>>,
  injected: Option<SourceId>,
) -> (Tables, Diagnostics) {
  let options = generator.options().as_ref();
  let mut driver = with_base_bound(generator, analysis, |texts| {
    Driver::new(generator, options, plan, &[], analysis, injected, texts)
  });
  let reported = visit(analysis, Packages::Supplied, &mut BeginOnly(&mut driver));
  let tables = driver.into_tables().expect("`begin` builds the tables");
  (tables, reported)
}

/// The base's walk under `options`, run as `generate` runs it once the precondition holds, whatever
/// the analysis reports: what it reported, as a waiver that let the analysis through would leave
/// it.
pub(crate) fn walk(analysis: &Analysis, options: &CodegenOptions) -> Diagnostics {
  let base = Base::new(options.clone());
  let injected = injected(&base, analysis);
  let mut driver = with_base_bound(&base, analysis, |texts| {
    Driver::new(&base, base.options(), None, &[], analysis, injected, texts)
  });
  visit(analysis, Packages::Supplied, &mut driver)
}

/// A visitor whose `begin` is the visitor's it holds, and whose every other hook does nothing.
struct BeginOnly<'v, V>(&'v mut V);

impl<V: Visitor> Visitor for BeginOnly<'_, V> {
  fn begin(&mut self, cx: &mut Cx<'_>) {
    self.0.begin(cx);
  }
}

/// `generate` with the base under `options`.
pub(crate) fn generate(analysis: &Analysis, options: &CodegenOptions) -> Output {
  generate_with(&Base::new(options.clone()), analysis)
}

/// `generate` with `generator`, the texts bound by [`with_base_bound`].
pub(crate) fn generate_with<G: Generator + ?Sized>(generator: &G, analysis: &Analysis) -> Output {
  with_base_bound(generator, analysis, |texts| {
    crate::generate(generator, analysis, texts)
  })
}

/// `run`, one of `generator`'s, over `analysis`, the texts bound by [`with_base_bound`]: with what it
/// wrote.
pub(crate) fn record_with<'a, G: Generator + ?Sized>(
  generator: &G,
  run: Run<'_, 'a, G>,
  analysis: &'a Analysis,
) -> crate::Generated<'a> {
  with_base_bound(generator, analysis, |texts| {
    crate::generate_run(run, analysis, texts)
  })
}

/// `generate_run` with `generator` by `plan` and with `plugins`, the texts bound by
/// [`with_base_bound`].
pub(crate) fn run_with<'a, G: Generator + ?Sized>(
  generator: &G,
  plan: Plan<'a>,
  plugins: &[&dyn Plugin],
  analysis: &'a Analysis,
) -> Output {
  with_base_bound(generator, analysis, |texts| {
    let run = Run::new(generator).with_plan(plan).with_plugins(plugins);
    crate::generate_run(run, analysis, texts).into_output()
  })
}

/// A generator that records the name of each definition `extra_items` is called for, and adds for
/// each definition it marks one item, `pub struct <name>Marker;`.
pub(crate) struct Markers {
  options: CodegenOptions,
  marks: fn(Def<'_>) -> bool,
  called: RefCell<Vec<String>>,
}

impl Markers {
  /// The generator that marks each scalar and each directive definition.
  pub(crate) fn new(options: CodegenOptions) -> Self {
    Self::marking(options, |def: Def<'_>| {
      matches!(def.kind(), DefKind::Scalar | DefKind::Directive)
    })
  }

  /// The generator that marks each definition `marks` answers `true` for.
  pub(crate) fn marking(options: CodegenOptions, marks: fn(Def<'_>) -> bool) -> Self {
    Self {
      options,
      marks,
      called: RefCell::new(Vec::new()),
    }
  }

  /// The names of the definitions `extra_items` was called for, in the order of the calls.
  pub(crate) fn called(&self) -> Vec<String> {
    self.called.borrow().clone()
  }
}

impl Generator for Markers {
  type Options = CodegenOptions;

  fn options(&self) -> &CodegenOptions {
    &self.options
  }

  fn extra_items(&self, _cx: &mut GenCx<'_, '_>, def: Def<'_>) -> Items {
    self.called.borrow_mut().push(def.name().to_owned());
    if !(self.marks)(def) {
      return Items::new();
    }
    let name = format_ident!("{}Marker", def.name());
    Items::new().with(Item::syn(def.location(), parse_quote!(pub struct #name;)))
  }
}
