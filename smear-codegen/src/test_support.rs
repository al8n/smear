//! What the unit tests share: an analysis of one package, `begin` run alone, `generate` with the
//! base or with another generator, and a generator that records and marks.

use core::cell::RefCell;

use quote::format_ident;
use smear_compiler::graphqlx::{
  Analysis, Cx, Def, DefKind, Diagnostics, Layout, Limits, Options, Package, Packages, SourceFile,
  Tier, Visitor, analyze as analyze_packages, visit,
};
use syn::parse_quote;

use crate::{
  Base, CodegenOptions, GenCx, Generator, Item, Items, Output,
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

/// `begin` alone, as `generate` runs it for the base under `options`: the tables it builds, and
/// what it reported.
pub(crate) fn begin(analysis: &Analysis, options: &CodegenOptions) -> (Tables, Diagnostics) {
  let base = Base::new(options.clone());
  let mut driver = Driver::new(&base, base.options(), analysis);
  let reported = visit(analysis, Packages::Supplied, &mut BeginOnly(&mut driver));
  let tables = driver.into_tables().expect("`begin` builds the tables");
  (tables, reported)
}

/// The base's walk under `options`, run as `generate` runs it once the precondition holds, whatever
/// the analysis reports: what it reported, as a waiver that let the analysis through would leave
/// it.
pub(crate) fn walk(analysis: &Analysis, options: &CodegenOptions) -> Diagnostics {
  let base = Base::new(options.clone());
  let mut driver = Driver::new(&base, base.options(), analysis);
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

/// `generate` with `generator`. The texts are bound to a root package of the analysis's root's name
/// that holds no file, so that no file's text is found: `generate` reads none.
pub(crate) fn generate_with<G: Generator + ?Sized>(generator: &G, analysis: &Analysis) -> Output {
  let model = analysis.model();
  let root: Package<&str> = Package::new(
    model.package(model.root_package()).name(),
    Layout::Flat,
    Tier::Std,
  );
  let texts = analysis.sources().bind(&root, &[]);
  crate::generate(generator, analysis, &texts)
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
