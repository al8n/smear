//! The `build.rs` helper: packages in, one Rust file out, or one for each of several runs.
//!
//! The helper is Sans-I/O as smear is, but for [`Directory`], which reads a directory, and
//! [`write()`], which writes the file. A [`Schema`] is made from the generator and the packages. It
//! adds the base's directives in the form and under the names that generator's options say, so that
//! the form, the names and the generation have one source.
//!
//! # A `build.rs`
//!
//! ```rust,ignore
//! use smear_codegen::{
//!   Base, CodegenOptions,
//!   build::{self, Directory, Schema},
//!   graphqlx::{Layout, Limits, Options, Tier, schema},
//! };
//!
//! fn main() -> Result<(), build::Failed> {
//!   let directory = Directory::read("app", "schema", Layout::Flat, Tier::Std)
//!     .expect("the schema directory is readable");
//!   directory
//!     .rerun_if_changed()
//!     .expect("cargo reads the build script's stdout");
//!
//!   // A library has no query root, so that analysis error is waived.
//!   let options = CodegenOptions::new()
//!     .with_waived([schema::MISSING_QUERY_ROOT_OPERATION_TYPE]);
//!   let generator = Base::new(options);
//!   let root = directory.package();
//!   let schema = Schema::new(&generator, &root, &[]);
//!
//!   build::write(&schema, &Limits::new(), &Options::new(), "schema.rs")?;
//!   Ok(())
//! }
//! ```
//!
//! A schema's error stops the build with its rendering: `Failed`'s `Debug` writes what its
//! `Display` writes, which is what a `main` that returns a `Result` prints. A warning is printed as
//! `cargo:warning=` lines.
//!
//! [`write_runs`] writes several trees from one analysis: a run's plan can then find an item in the
//! tree of an earlier one. [`write_graphql`], [`write_graphql_into`], [`check_graphql`] and
//! [`prepare_graphql`] lower the same [`Schema`] to standard GraphQL SDL and validate the result
//! through GraphQL's own schema builder.
//!
//! # Including the output
//!
//! Include the file in a module of its own, with the allows below. The output is made of absolute
//! paths and of every method family vitrina writes, and the schema chooses the names, so the
//! module allows the lints that those names and that completeness trip:
//!
//! ```rust,ignore
//! #[allow(
//!   dead_code,
//!   missing_docs,
//!   unused_qualifications,
//!   clippy::style,
//!   clippy::complexity,
//!   clippy::perf,
//!   clippy::pedantic,
//!   clippy::nursery
//! )]
//! mod schema {
//!   include!(concat!(env!("OUT_DIR"), "/schema.rs"));
//! }
//! ```
//!
//! The module holds nothing else: the generated items reach one another through it.
//!
//! # Where an item came from
//!
//! Each item made for a definition ends its docs with where the schema defines it,
//! ``Defined at `schema.graphqlx:12:3`.``, unless
//! [`CodegenOptions::with_defined_at`](crate::CodegenOptions::with_defined_at) turns that off.
//!
//! Beside the file, `<file_name>.spans.json` is written: the file's
//! [`SpanTable`], which says for each item, field, variant and method its lines,
//! its bytes and the schema position it came from, and names the file it is of by length and hash.
//! [`CodegenOptions::with_span_table`](crate::CodegenOptions::with_span_table) turns it off; none is
//! then written, and one that is there is left.
//!
//! A `build.rs` cannot rewrite the messages rustc reports for the crate that includes the file: an
//! error there names a line of the generated file, and the table leads from it to the schema.

use std::{
  collections::BTreeSet,
  ffi::OsString,
  fmt, fs,
  io::{self, Write},
  iter, panic,
  path::{Path, PathBuf},
  sync::{
    Arc,
    atomic::{AtomicUsize, Ordering},
  },
  thread,
};

use smear_compiler::graphqlx::{
  Analysis, Bound, Diagnostics, Layout, Limits, Options, Package, SourceFile, Tier, analyze,
};
use tokora::diagnostic::{Code, Diagnose, Severity};

use crate::{
  BaseForm, CodegenOptions, Downstream, Generator, Output, Plugin, Run, SpanTable, Written,
  agree::refusal, generate_run, tree, waivers, written::Record,
};

mod directory;
mod graphql;
mod render;

pub use directory::Directory;
pub use graphql::{
  PreparedGraphql, check_graphql, prepare_graphql, write_graphql, write_graphql_into,
};
pub use render::render;

/// The packages of one build, with the base added in the generator's own form and names.
///
/// The Package form adds the package named `codegen` (`Flat`, `Alloc`, one file), and makes every
/// given package declare it: a dependency writes `@rust` on its own types, so the root alone would
/// be too few. The File form adds one more file to the root package.
///
/// The base's text is borrowed from the generator's [`BaseNames`](crate::BaseNames), and what a
/// downstream registers from its [`Downstream`].
pub struct Schema<'t, G: Generator + ?Sized> {
  generator: &'t G,
  root: Package<&'t str>,
  dependencies: Vec<Package<&'t str>>,
  /// How many of `dependencies` were given: they stand first, before the base's package and the
  /// downstreams'.
  given: usize,
  plugins: Vec<&'t dyn Plugin>,
}

impl<'t, G: Generator + ?Sized> Schema<'t, G> {
  /// The packages `root` and `dependencies`, with the base added as `generator`'s options say.
  ///
  /// [`dependencies`](Self::dependencies) holds the given ones, each declaring the base, and then
  /// the base's package, in the Package form.
  pub fn new(generator: &'t G, root: &Package<&'t str>, dependencies: &[Package<&'t str>]) -> Self {
    let options = generator.options().as_ref();
    let names = options.base_names();
    // The package that defines `@default` says that it states a field's default.
    let stating = |package: Package<&'t str>| {
      if options.reads_default_directive() {
        package.with_default_directive(names.default_directive())
      } else {
        package
      }
    };
    match options.base_form() {
      BaseForm::Package => {
        // `Alloc`: the base's directives take `^::alloc::string`, which a tier rule that judges
        // metadata judges against the base's own tier, and not against the tiers of the packages
        // that apply them.
        let base = Package::new(names.package(), Layout::Flat, Tier::Alloc)
          .with_files([SourceFile::new(names.file(), names.text())]);
        let mut all: Vec<Package<&'t str>> = dependencies
          .iter()
          .map(|package| declaring(package, names.package()))
          .collect();
        all.push(stating(base));
        Self {
          generator,
          root: declaring(root, names.package()),
          dependencies: all,
          given: dependencies.len(),
          plugins: Vec::new(),
        }
      }
      BaseForm::File => Self {
        generator,
        root: stating(adding(root, [SourceFile::new(names.file(), names.text())])),
        dependencies: dependencies.to_vec(),
        given: dependencies.len(),
        plugins: Vec::new(),
      },
    }
  }

  /// The same packages, with what each of `downstreams` adds, beside what was added before.
  ///
  /// In the Package form a downstream with definitions or scalars is a package of its name (`Flat`,
  /// `Std`, its one file), which declares the base, and which the root and every given dependency
  /// declare. It is `Std` so that it may hold a scalar of any tier, each of which states its own.
  /// Its routes are one more file of the root, so one with routes alone adds no package. In the
  /// File form both files are the root's.
  #[must_use]
  pub fn with_downstreams(mut self, downstreams: &'t [&'t Downstream]) -> Self {
    let options = self.generator.options().as_ref();
    let base = options.base_names().package();
    let routes = downstreams
      .iter()
      .filter_map(|downstream| downstream.routes())
      .map(|(path, text)| SourceFile::new(path, text));
    let supplying = downstreams
      .iter()
      .filter(|downstream| !downstream.text().is_empty());
    match options.base_form() {
      BaseForm::Package => {
        self.root = adding(&self.root, routes);
        for downstream in supplying {
          let name = downstream.package();
          self.root = declaring(&self.root, name);
          for package in &mut self.dependencies[..self.given] {
            *package = declaring(package, name);
          }
          let file = SourceFile::new(downstream.file(), downstream.text());
          self.dependencies.push(
            Package::new(name, Layout::Flat, Tier::Std)
              .with_files([file])
              .with_dependencies([base]),
          );
        }
      }
      BaseForm::File => {
        let files = supplying.map(|one| SourceFile::new(one.file(), one.text()));
        self.root = adding(&self.root, files.chain(routes));
      }
    }
    self
  }

  /// The same packages, with `plugins` beside the generator in place of those given before.
  #[must_use]
  pub fn with_plugins(mut self, plugins: &[&'t dyn Plugin]) -> Self {
    self.plugins = plugins.to_vec();
    self
  }

  /// The plugins beside the generator, in the order their items take.
  #[inline]
  pub fn plugins(&self) -> &[&'t dyn Plugin] {
    &self.plugins
  }

  /// The generator.
  #[inline]
  pub const fn generator(&self) -> &'t G {
    self.generator
  }

  /// The root package, with the base added or declared.
  #[inline]
  pub const fn root(&self) -> &Package<&'t str> {
    &self.root
  }

  /// The dependencies: in the Package form the given ones, each declaring the base, then the
  /// base's package, then the downstreams'.
  #[inline]
  pub fn dependencies(&self) -> &[Package<&'t str>] {
    &self.dependencies
  }

  /// Analyzes the packages.
  pub fn analyze(&self, limits: &Limits, options: &Options) -> Analysis {
    analyze(&self.root, &self.dependencies, limits, options)
  }

  /// `analysis`'s sources, bound to the packages it was made from.
  pub fn bind<'s>(&'s self, analysis: &'s Analysis) -> Bound<'s> {
    analysis.sources().bind(&self.root, &self.dependencies)
  }

  /// Generates `analysis`'s file with the generator and the plugins:
  /// [`generate_run`], on the
  /// caller's thread, which needs the stack that [`generate`](crate::generate)'s docs state.
  pub fn generate(&self, analysis: &Analysis) -> Output {
    let run = Run::new(self.generator).with_plugins(&self.plugins);
    run.output(analysis, &self.bind(analysis))
  }
}

/// `package`, declaring `name` too when it does not yet.
fn declaring<'t>(package: &Package<&'t str>, name: &str) -> Package<&'t str> {
  let mut declared: Vec<Vec<u8>> = package.dependencies().map(<[u8]>::to_vec).collect();
  if !declared.iter().any(|one| one == name.as_bytes()) {
    declared.push(name.as_bytes().to_vec());
  }
  package.clone().with_dependencies(declared)
}

/// `package`, with `files` after its own.
fn adding<'t>(
  package: &Package<&'t str>,
  files: impl IntoIterator<Item = SourceFile<&'t str>>,
) -> Package<&'t str> {
  package
    .clone()
    .with_files(package.files().iter().cloned().chain(files))
}

/// Analyzes and generates `schema`, and writes the file to `OUT_DIR/<file_name>`: [`write_into`]
/// with the directory cargo gives the build script.
///
/// # Errors
///
/// [`Failed`], as [`write_into`] says; and when `OUT_DIR` is not set.
pub fn write<G: Generator + Sync + ?Sized>(
  schema: &Schema<'_, G>,
  limits: &Limits,
  options: &Options,
  file_name: &str,
) -> Result<PathBuf, Failed> {
  write_into(&out_dir()?, schema, limits, options, file_name)
}

/// The directory cargo gives the build script for its files.
fn out_dir() -> Result<PathBuf, Failed> {
  out_dir_for("write")
}

/// The directory cargo gives the build script for its files, naming `caller` when `OUT_DIR` is not
/// set.
fn out_dir_for(caller: &str) -> Result<PathBuf, Failed> {
  std::env::var_os("OUT_DIR")
    .map(PathBuf::from)
    .ok_or_else(|| {
      Failed::new(format!(
        "error: `OUT_DIR` is not set: `smear_codegen::build::{caller}` runs in a build script"
      ))
    })
}

/// What a generation gives, for a caller that writes it itself.
#[derive(Clone, Debug)]
pub struct Prepared {
  file: String,
  spans: Option<String>,
  warnings: String,
}

impl Prepared {
  /// The file's text.
  #[inline]
  pub fn file(&self) -> &str {
    &self.file
  }

  /// The span table as JSON, to stand beside the file at [`table_beside`]; `None` when the options
  /// have none.
  #[inline]
  pub fn spans(&self) -> Option<&str> {
    self.spans.as_deref()
  }

  /// Each warning, rendered as [`render()`] renders it. Empty for none.
  #[inline]
  pub fn warnings(&self) -> &str {
    &self.warnings
  }
}

/// Analyzes and generates `schema` on a thread of [`STACK`] bytes, and writes nothing: no file, and
/// no line to stdout. `name` is what the diagnostics call the output.
///
/// The file and its span table are the ones [`write_into`] writes.
///
/// # Errors
///
/// [`Failed`], as [`write_into`] says, but for the errors of writing.
pub fn prepare<G: Generator + Sync + ?Sized>(
  schema: &Schema<'_, G>,
  limits: &Limits,
  options: &Options,
  name: &Path,
) -> Result<Prepared, Failed> {
  let dir = name.parent().unwrap_or_else(|| Path::new(""));
  let file_name = name
    .file_name()
    .map(|file| file.to_string_lossy().into_owned())
    .unwrap_or_default();
  let built = on_stack(|| Ok(build(schema, limits, options, dir, &file_name)))?;
  let mut trees = built.files.map_err(Failed::new)?.into_iter();
  // A build of one run that is not refused has its one file.
  let Some(Tree { text, spans, .. }) = trees.next() else {
    return Err(Failed::new(String::from("error: no file was generated")));
  };
  Ok(Prepared {
    file: text,
    spans,
    warnings: built.warnings.join("\n"),
  })
}

/// Analyzes and generates `schema`, prints each warning as `cargo:warning=` lines, and writes the
/// file to `<dir>/<file_name>`, returning its path.
///
/// The computation runs on a thread it starts with a stack of [`STACK`] bytes: the analysis, the
/// generation, which parses each `@rust` string and prints each item, and the drops of what they
/// made. So every platform's build script meets smear's own calibration, Windows', whose main
/// thread has 1 MiB, included. The generator is shared with that thread, and so is `Sync`. A panic
/// on that thread is resumed on the caller's. That thread answers owned text, the lines cargo reads
/// and the file's, and the caller's thread writes them, to stdout and to the file: a build script
/// that holds stdout's lock meanwhile still writes, since the lock is its own thread's.
///
/// The span table, `<file_name>.spans.json`, is written after the file, each whole or not at all,
/// unless [`CodegenOptions::span_table`](crate::CodegenOptions::span_table) is off.
///
/// The file is written only when none is refused: the analysis's errors the generator waives, and
/// honours, are passed over, and any other error, the analysis's or the walk's, writes nothing.
/// The diagnostics are the analysis's merged with the walk's.
///
/// When the walk's diagnostics passed the analysis's ceiling,
/// [`Limits::max_diagnostics`](crate::graphqlx::Limits::max_diagnostics), a block after them says
/// how many errors and warnings are not shown, of which file and package, and how to see them: in
/// the failure when it fails, and as `cargo:warning=` lines when it writes the file.
///
/// # Errors
///
/// [`Failed`], holding the errors rendered with [`render()`]; or an I/O error, which
/// [`Failed::io_error`] answers and its rendering names with what failed and where: the thread
/// that could not start, a line cargo reads that could not be written to stdout, or the file.
pub fn write_into<G: Generator + Sync + ?Sized>(
  dir: &Path,
  schema: &Schema<'_, G>,
  limits: &Limits,
  options: &Options,
  file_name: &str,
) -> Result<PathBuf, Failed> {
  let built = on_stack(|| Ok(build(schema, limits, options, dir, file_name)))?;
  publish(built, &mut io::stdout())?;
  Ok(dir.join(file_name))
}

/// The stack of the build helper's thread, in bytes: 64 MiB. It holds smear's analysis, calibrated
/// to 2 MiB, and four times over what the generation was measured to cost at its stated limits, in
/// the debug profile a build script compiles in: a Rust fragment of the most bytes smear-codegen
/// reads, 256, each byte a level of nesting at 45 KiB, in an item printed inside the most modules
/// an item is printed inside, 65, at 1 KiB each. That is 2 MiB and 4 × 11.3 MiB, 47.3 MiB.
pub const STACK: usize = 64 << 20;

// The rule the limits were chosen by, which a change to any of them must keep.
const _: () = assert!(
  (2 << 20)
    + 4
      * (crate::fragment::LIMIT * crate::fragment::FRAME
        + crate::print::MAX_DEPTH * crate::print::MODULE_FRAME)
    <= STACK
);

/// Runs `work` on a thread of [`STACK`] bytes, and answers what it returns. A thread that cannot
/// start is a [`Failed`] that holds its I/O error, and a panic on it is resumed here.
fn on_stack<T: Send>(work: impl FnOnce() -> Result<T, Failed> + Send) -> Result<T, Failed> {
  thread::scope(|scope| {
    let started = thread::Builder::new()
      .name(String::from("smear-codegen"))
      .stack_size(STACK)
      .spawn_scoped(scope, work);
    match started {
      Ok(handle) => handle
        .join()
        .unwrap_or_else(|payload| panic::resume_unwind(payload)),
      Err(error) => Err(Failed::io(
        format!(
          "error: could not start the thread smear-codegen generates on, with a stack of {STACK} \
           bytes: {error}"
        ),
        error,
      )),
    }
  })
}

/// Analyzes `schema` once, hands the analysis to `runs` on the build's thread, and writes each file
/// that it generated to `OUT_DIR`: every one of them, or none when a run was refused.
/// [`write_runs_into`] with the directory cargo gives the build script.
///
/// # Errors
///
/// [`Failed`], as [`write_runs_into`] says; and when `OUT_DIR` is not set.
///
/// # Panics
///
/// As [`write_runs_into`] says.
pub fn write_runs<G: Generator + Sync + ?Sized>(
  schema: &Schema<'_, G>,
  limits: &Limits,
  options: &Options,
  runs: impl FnOnce(&mut Runs<'_>) + Send,
) -> Result<Vec<PathBuf>, Failed> {
  write_runs_into(&out_dir()?, schema, limits, options, runs)
}

/// Analyzes `schema` once, hands the analysis to `runs` on the build's thread, and writes each file
/// that it generated to `dir`, returning their paths in the order of the runs: every one of them, or
/// none when a run was refused.
///
/// Each run brings its own plugins, and its generator's options name the base's directives as the
/// schema's do. The reports of the analysis and of every run are one list, in which two equal ones are
/// shown once. An error of the analysis is passed over only when every run waives it.
///
/// Each file, and its span table after it, is written whole or left as it was. They are written one
/// after another, so a disk that fails between two may leave the first one new.
///
/// The thread, its stack and what is printed are as [`write_into`] says.
///
/// # Errors
///
/// [`Failed`], as [`write_into`] says, for all the files together.
///
/// # Panics
///
/// If `schema` has plugins of its own, which no run would call; and as [`Runs::run`] says.
pub fn write_runs_into<G: Generator + Sync + ?Sized>(
  dir: &Path,
  schema: &Schema<'_, G>,
  limits: &Limits,
  options: &Options,
  runs: impl FnOnce(&mut Runs<'_>) + Send,
) -> Result<Vec<PathBuf>, Failed> {
  assert!(
    schema.plugins.is_empty(),
    "the schema has plugins of its own, which no run calls: give each run its plugins with \
     `Run::with_plugins`"
  );
  let built = on_stack(|| Ok(build_runs(schema, limits, options, dir, runs)))?;
  publish(built, &mut io::stdout())
}

/// The runs of one build, which read one analysis.
pub struct Runs<'a> {
  analysis: &'a Analysis,
  texts: &'a Bound<'a>,
  limits: &'a Limits,
  dir: &'a Path,
  /// The options that the schema's base was added by.
  base: &'a CodegenOptions,
  /// The files that the runs were given, and their span tables.
  paths: BTreeSet<PathBuf>,
  trees: Vec<Tree>,
  /// Every run's reports.
  diagnostics: Diagnostics,
  /// What the ceiling dropped of them, a block for each file.
  omitted: Vec<String>,
  /// The codes that every run so far waives; `None` before the first.
  waived: Option<Vec<Code>>,
  runs: usize,
  /// What the last run wrote.
  last: Option<Arc<Record>>,
  /// Whether a run wrote no file.
  refused: bool,
}

impl<'a> Runs<'a> {
  /// The analysis that every run reads.
  pub const fn analysis(&self) -> &'a Analysis {
    self.analysis
  }

  /// Generates one tree for the file `file_name`, and answers what it wrote, which a later run's plan
  /// takes in. `None` when the run was refused: the build then fails, and no file is written.
  ///
  /// # Panics
  ///
  /// If `file_name` was given to an earlier run, or is the name of its span table.
  pub fn run<H: Generator + ?Sized>(
    &mut self,
    file_name: &str,
    run: Run<'_, 'a, H>,
  ) -> Option<Written<'a>> {
    let path = self.dir.join(file_name);
    let fresh = self.paths.insert(table_beside(&path)) && self.paths.insert(path.clone());
    assert!(
      fresh,
      "two runs of this build write the file `{file_name}`, or its span table"
    );
    self.runs += 1;
    let options = run.options();
    let waives = |code: &Code| options.waived().contains(code) && waivers::waivable(*code);
    match &mut self.waived {
      Some(waived) => waived.retain(waives),
      None => self.waived = Some(options.waived().iter().copied().filter(waives).collect()),
    }

    let model = self.analysis.model();
    let named_alike = options.base_form() == self.base.base_form()
      && options.base_names() == self.base.base_names();
    if !named_alike {
      let report = refusal(
        tree::package_source(model, model.root_package()),
        "this run's options name the base's directives otherwise than the schema was built with, so \
         it would read no `@rust`",
        "give every run the base names of the schema's options",
      );
      self.diagnostics.merge(iter::once(report).collect());
      self.refused = true;
      return None;
    }

    let generated = generate_run(run.after(self.last.clone()), self.analysis, self.texts);
    let written = generated.written().cloned();
    if let Some(written) = &written {
      self.last = Some(Arc::clone(written.record()));
    }
    let output = generated.into_output();
    let warning_count = output.warning_count();
    let spans = output.spans().map(SpanTable::to_json);
    let (file, walked) = output.into_parts();
    if let Some(omitted) = Omitted::of(&walked, warning_count) {
      let package = model.package(model.root_package()).name();
      let block = omitted.block(&path, package, self.limits.max_diagnostics());
      self.omitted.push(block);
    }
    self.diagnostics.merge(walked);
    match file {
      Some(text) => self.trees.push(Tree { path, text, spans }),
      None => self.refused = true,
    }
    written
  }
}

/// One tree of a build: owned text, for the caller's thread to write.
pub(crate) struct Tree {
  path: PathBuf,
  text: String,
  /// The file's span table as JSON, when there is one.
  spans: Option<String>,
}

/// What the build's thread answers.
pub(crate) struct Built {
  /// The lines cargo reads, `cargo:warning=` lines, in order.
  lines: Vec<String>,
  /// The warnings those lines are of, each rendered, for a caller that is not cargo.
  warnings: Vec<String>,
  /// The files, or, when the build fails, the errors rendered.
  files: Result<Vec<Tree>, String>,
}

/// [`write_into`]'s computation, on the build's thread: [`build_runs`], of one run of the schema's
/// generator and plugins.
pub(crate) fn build<G: Generator + ?Sized>(
  schema: &Schema<'_, G>,
  limits: &Limits,
  options: &Options,
  dir: &Path,
  file_name: &str,
) -> Built {
  build_runs(schema, limits, options, dir, |runs| {
    let run = Run::new(schema.generator()).with_plugins(&schema.plugins);
    runs.run(file_name, run);
  })
}

/// [`write_runs_into`]'s computation, on the build's thread: the analysis, each generation, and the
/// text of every line and of every file, with the files' paths named in them.
pub(crate) fn build_runs<G: Generator + ?Sized>(
  schema: &Schema<'_, G>,
  limits: &Limits,
  options: &Options,
  dir: &Path,
  runs: impl FnOnce(&mut Runs<'_>),
) -> Built {
  let analysis = schema.analyze(limits, options);
  let texts = schema.bind(&analysis);
  let mut all = Runs {
    analysis: &analysis,
    texts: &texts,
    limits,
    dir,
    base: schema.generator().options().as_ref(),
    paths: BTreeSet::new(),
    trees: Vec::new(),
    diagnostics: iter::empty().collect(),
    omitted: Vec::new(),
    waived: None,
    runs: 0,
    last: None,
    refused: false,
  };
  runs(&mut all);
  let Runs {
    trees,
    diagnostics: walked,
    omitted,
    waived,
    runs,
    refused,
    ..
  } = all;

  // The analysis's own errors that every run waived are not the user's to read.
  let waived = waived.unwrap_or_default();
  let mut diagnostics: Diagnostics = analysis
    .diagnostics()
    .iter()
    .filter(|report| report.severity() != Severity::Error || !waived.contains(&report.code()))
    .cloned()
    .collect();
  diagnostics.merge(walked);
  let refused = refused || diagnostics.has_errors();

  // Each diagnostic is rendered once: the warnings' lines and a failure's text share the blocks.
  let mut blocks = render::blocks(&diagnostics, &texts, analysis.model());
  if runs > 1 {
    // What two runs say alike is said once.
    let (mut told, mut kept) = (BTreeSet::new(), Vec::new());
    diagnostics = diagnostics
      .iter()
      .zip(blocks)
      .filter(|(_, block)| told.insert(block.clone()))
      .map(|(report, block)| {
        kept.push(block);
        report.clone()
      })
      .collect();
    blocks = kept;
  }
  let mut lines = warning_lines(&diagnostics, &blocks);
  let mut warnings = warning_blocks(&diagnostics, &blocks);
  if refused {
    blocks.extend(omitted);
    return Built {
      lines,
      warnings,
      files: Err(blocks.join("\n")),
    };
  }
  lines.extend(omitted.iter().flat_map(|omitted| cargo_warnings(omitted)));
  warnings.extend(omitted);
  Built {
    lines,
    warnings,
    files: Ok(trees),
  }
}

/// The writes, on the caller's thread: `built`'s lines to `out`, then, when the build did not fail,
/// each file and then its span table beside it. The files' paths, in order.
pub(crate) fn publish(built: Built, out: &mut dyn Write) -> Result<Vec<PathBuf>, Failed> {
  let trees = match built.files {
    // The schema's errors stand first, whatever stdout does.
    Err(rendered) => {
      return Err(match print_lines(out, built.lines) {
        Ok(()) => Failed::new(rendered),
        Err(error) => Failed::io(
          format!("{rendered}\nerror: could not write the warnings to stdout: {error}"),
          error,
        ),
      });
    }
    Ok(trees) => trees,
  };
  print_lines(out, built.lines).map_err(|error| {
    let paths: Vec<String> = trees
      .iter()
      .map(|tree| tree.path.display().to_string())
      .collect();
    let verb = if paths.len() == 1 { "is" } else { "are" };
    Failed::io(
      format!(
        "error: could not write the warnings to stdout, so {} {verb} not written: {error}",
        paths.join(", ")
      ),
      error,
    )
  })?;
  let mut paths = Vec::with_capacity(trees.len());
  for Tree { path, text, spans } in trees {
    store(&path, text.as_bytes())?;
    if let Some(spans) = spans {
      store(&table_beside(&path), spans.as_bytes())?;
    }
    paths.push(path);
  }
  Ok(paths)
}

/// [`write_file`], its failure a [`Failed`] that names `path`.
fn store(path: &Path, bytes: &[u8]) -> Result<(), Failed> {
  write_file(path, bytes).map_err(|error| {
    Failed::io(
      format!(
        "error: the file {} could not be written: {error}",
        path.display()
      ),
      error,
    )
  })
}

/// Where the span table of the file at `path` is written: its name, and `.spans.json`.
pub fn table_beside(path: &Path) -> PathBuf {
  let mut name = path.file_name().map(OsString::from).unwrap_or_default();
  name.push(".spans.json");
  path.with_file_name(name)
}

/// Writes each of `lines` to `out`, one to a line, and flushes it.
fn print_lines(out: &mut dyn Write, lines: impl IntoIterator<Item = String>) -> io::Result<()> {
  for line in lines {
    writeln!(out, "{line}")?;
  }
  out.flush()
}

/// Writes `bytes` to `path` whole or not at all: into a new file beside it, synced to the disk,
/// then renamed over it, so that a write that fails, on a full disk or at the file system's
/// writeback, leaves the file that was there as it was. The new file is removed when any step
/// fails.
///
/// # Errors
///
/// The I/O error of the step that failed, which names it and the path.
pub fn write_file(path: &Path, bytes: &[u8]) -> io::Result<()> {
  write_whole_with(path, |file| file.write_all(bytes), fs::File::sync_all)
}

/// [`write_file`], with `fill` writing the new file and `sync` syncing it.
fn write_whole_with(
  path: &Path,
  fill: impl FnOnce(&mut fs::File) -> io::Result<()>,
  sync: impl FnOnce(&fs::File) -> io::Result<()>,
) -> io::Result<()> {
  let (temporary, mut file) = beside(path)?;
  let written = fill(&mut file)
    .map_err(|error| directory::failed("write", &temporary, error))
    .and_then(|()| sync(&file).map_err(|error| directory::failed("sync", &temporary, error)));
  drop(file);
  let done = written.and_then(|()| {
    fs::rename(&temporary, path)
      .map_err(|error| directory::failed("rename the new file over", path, error))
  });
  if done.is_err() {
    let _ = fs::remove_file(&temporary);
  }
  done
}

/// A new file in `path`'s directory, named for `path`'s file and for this process, created so that
/// it takes no file that is there: its path, and the file, open to write.
fn beside(path: &Path) -> io::Result<(PathBuf, fs::File)> {
  /// The tries a name taken already is passed over for.
  const TRIES: usize = 64;
  /// Numbers the new files of this process, so that two writes never pick one name.
  static NEXT: AtomicUsize = AtomicUsize::new(0);

  let Some(name) = path.file_name() else {
    return Err(io::Error::new(
      io::ErrorKind::InvalidInput,
      format!("the path {} names no file", path.display()),
    ));
  };
  let directory = path.parent().unwrap_or_else(|| Path::new(""));
  let mut tries = 0;
  loop {
    let mut temporary = OsString::from(".");
    temporary.push(name);
    temporary.push(format!(
      ".{}.{}.tmp",
      std::process::id(),
      NEXT.fetch_add(1, Ordering::Relaxed)
    ));
    let temporary = directory.join(temporary);
    match fs::OpenOptions::new()
      .write(true)
      .create_new(true)
      .open(&temporary)
    {
      Ok(file) => return Ok((temporary, file)),
      Err(error) if error.kind() == io::ErrorKind::AlreadyExists && tries < TRIES => tries += 1,
      Err(error) => return Err(directory::failed("create", &temporary, error)),
    }
  }
}

/// The warnings of `diagnostics`, as the lines `cargo:warning=<line>` that cargo prints as
/// warnings of the build, from `blocks`, the diagnostics rendered, one each, in the list's order.
pub(crate) fn warning_lines(diagnostics: &Diagnostics, blocks: &[String]) -> Vec<String> {
  warning_blocks(diagnostics, blocks)
    .iter()
    .flat_map(|block| cargo_warnings(block))
    .collect()
}

/// The blocks of `blocks`, the diagnostics rendered, that are warnings'.
fn warning_blocks(diagnostics: &Diagnostics, blocks: &[String]) -> Vec<String> {
  diagnostics
    .iter()
    .zip(blocks)
    .filter(|(diagnostic, _)| diagnostic.severity() == Severity::Warning)
    .map(|(_, block)| block.clone())
    .collect()
}

/// Each line of `text` that holds something, as `cargo:warning=<line>`.
fn cargo_warnings(text: &str) -> Vec<String> {
  text
    .lines()
    .filter(|line| !line.is_empty())
    .map(|line| format!("cargo:warning={line}"))
    .collect()
}

/// What the analysis's diagnostic ceiling dropped of the walk's list.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub(crate) struct Omitted {
  /// The errors the walk reported and its list does not hold.
  pub(crate) errors: usize,
  /// The warnings the walk reported and its list does not hold.
  pub(crate) warnings: usize,
}

impl Omitted {
  /// What `walked`, the walk's list, dropped, the walk having reported `warning_count` warnings;
  /// `None` when it dropped nothing.
  pub(crate) fn of(walked: &Diagnostics, warning_count: usize) -> Option<Self> {
    if !walked.truncated() {
      return None;
    }
    let kept = |severity: Severity| {
      walked
        .iter()
        .filter(|diagnostic| diagnostic.severity() == severity)
        .count()
    };
    Some(Self {
      errors: walked.error_count().saturating_sub(kept(Severity::Error)),
      warnings: warning_count.saturating_sub(kept(Severity::Warning)),
    })
  }

  /// The block that says so, for the generation of `path` from the package `package` under a
  /// ceiling of `ceiling`: an `error:` line when an error is dropped, a `warning:` one otherwise,
  /// and its help.
  pub(crate) fn block(self, path: &Path, package: &str, ceiling: u32) -> String {
    let word = if self.errors > 0 { "error" } else { "warning" };
    format!(
      "{word}: {} and {} of the generation of {} from the package `{package}` are not shown: the \
       diagnostic ceiling, `Limits::max_diagnostics`, is {ceiling}\n  = help: raise \
       `Limits::max_diagnostics` and build again to see every diagnostic\n",
      counted(self.errors, "error"),
      counted(self.warnings, "warning"),
      path.display(),
    )
  }
}

/// `count` and `noun`, plural but for one.
fn counted(count: usize, noun: &str) -> String {
  if count == 1 {
    format!("1 {noun}")
  } else {
    format!("{count} {noun}s")
  }
}

/// What [`write()`] returns when the build fails: the errors, rendered, and the I/O error the build
/// failed on, when it did.
///
/// `Display` writes the rendering, and so does `Debug`: `unwrap` and a `main` that returns a
/// `Result` print the error with `Debug`, and a build log should show the rendering and not a
/// struct. The I/O error is its [`source`](core::error::Error::source).
pub struct Failed {
  rendered: String,
  cause: Option<io::Error>,
}

impl Failed {
  fn new(rendered: String) -> Self {
    Self {
      rendered,
      cause: None,
    }
  }

  /// A failure on `cause`, rendered as `rendered`, which names what failed and where.
  fn io(rendered: String, cause: io::Error) -> Self {
    Self {
      rendered,
      cause: Some(cause),
    }
  }

  /// The rendered errors, as `Display` writes them.
  #[inline]
  pub fn rendered(&self) -> &str {
    &self.rendered
  }

  /// The I/O error the build failed on, when it failed on one: a thread that could not start, a
  /// line that could not be written to stdout, or the file.
  #[inline]
  pub fn io_error(&self) -> Option<&io::Error> {
    self.cause.as_ref()
  }
}

impl fmt::Display for Failed {
  fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
    f.write_str(&self.rendered)
  }
}

impl fmt::Debug for Failed {
  fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
    f.write_str(&self.rendered)
  }
}

impl core::error::Error for Failed {
  fn source(&self) -> Option<&(dyn core::error::Error + 'static)> {
    self
      .cause
      .as_ref()
      .map(|cause| cause as &(dyn core::error::Error + 'static))
  }
}

#[cfg(test)]
mod tests;
