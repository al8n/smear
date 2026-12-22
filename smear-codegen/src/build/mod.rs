//! The `build.rs` helper (design §14): packages in, one Rust file out.
//!
//! The helper is Sans-I/O as smear is, but for [`Directory`], which reads a directory, and
//! [`write()`], which writes the file. A [`Schema`] is made from the generator and the packages. It
//! adds the base's directives in the form and under the names that generator's options say, so that
//! the form, the names and the generation have one source (design §2.4).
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
//! [`SpanTable`](crate::SpanTable), which says for each item, field, variant and method its lines,
//! its bytes and the schema position it came from, and names the file it is of by length and hash.
//! [`CodegenOptions::with_span_table`](crate::CodegenOptions::with_span_table) turns it off; none is
//! then written, and one that is there is left.
//!
//! A `build.rs` cannot rewrite the messages rustc reports for the crate that includes the file: an
//! error there names a line of the generated file, and the table leads from it to the schema.

use std::{
  ffi::OsString,
  fmt, fs,
  io::{self, Write},
  panic,
  path::{Path, PathBuf},
  sync::atomic::{AtomicUsize, Ordering},
  thread,
};

use smear_compiler::graphqlx::{
  Analysis, Bound, Diagnostics, Layout, Limits, Options, Package, SourceFile, Tier, analyze,
};
use tokora::diagnostic::{Diagnose, Severity};

use crate::{BaseForm, Generator, Output, Plugin, Run, SpanTable, generate_run, waivers};

mod directory;
mod render;

pub use directory::Directory;
pub use render::render;

/// The packages of one build, with the base added in the generator's own form and names.
///
/// The Package form adds the package named `codegen` (`Flat`, `Alloc`, one file), and makes every
/// given package declare it: a dependency writes `@rust` on its own types, so the root alone would
/// be too few. The File form adds one more file to the root package.
///
/// The base's text is borrowed from the generator's [`BaseNames`](crate::BaseNames).
pub struct Schema<'t, G: Generator + ?Sized> {
  generator: &'t G,
  root: Package<&'t str>,
  dependencies: Vec<Package<&'t str>>,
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
    match options.base_form() {
      BaseForm::Package => {
        let declaring = |package: &Package<&'t str>| {
          let mut names_declared: Vec<Vec<u8>> =
            package.dependencies().map(<[u8]>::to_vec).collect();
          if !names_declared
            .iter()
            .any(|declared| declared == names.package().as_bytes())
          {
            names_declared.push(names.package().as_bytes().to_vec());
          }
          package.clone().with_dependencies(names_declared)
        };
        // `Alloc`: the base's directives take `^::alloc::string`, which a tier rule that judges
        // metadata judges against the base's own tier, and not against the tiers of the packages
        // that apply them.
        let base = Package::new(names.package(), Layout::Flat, Tier::Alloc)
          .with_files([SourceFile::new(names.file(), names.text())]);
        let mut all: Vec<Package<&'t str>> = dependencies.iter().map(declaring).collect();
        all.push(base);
        Self {
          generator,
          root: declaring(root),
          dependencies: all,
          plugins: Vec::new(),
        }
      }
      BaseForm::File => Self {
        generator,
        root: root.clone().with_files(
          root
            .files()
            .iter()
            .cloned()
            .chain([SourceFile::new(names.file(), names.text())]),
        ),
        dependencies: dependencies.to_vec(),
        plugins: Vec::new(),
      },
    }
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

  /// The dependencies, each declaring the base, and the base's package after them in the Package
  /// form.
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
  /// [`generate_run`](crate::generate_run), on the
  /// caller's thread, which needs the stack that [`generate`](crate::generate)'s docs state.
  pub fn generate(&self, analysis: &Analysis) -> Output {
    let run = Run::new(self.generator).with_plugins(&self.plugins);
    run.output(analysis, &self.bind(analysis))
  }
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
  let Some(dir) = std::env::var_os("OUT_DIR") else {
    return Err(Failed::new(String::from(
      "error: `OUT_DIR` is not set: `smear_codegen::build::write` runs in a build script",
    )));
  };
  write_into(Path::new(&dir), schema, limits, options, file_name)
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
  let path = dir.join(file_name);
  let built = on_stack(|| Ok(build(schema, limits, options, &path)))?;
  publish(built, path, &mut io::stdout())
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

/// What the build's thread answers: owned text, for the caller's thread to write.
pub(crate) struct Built {
  /// The lines cargo reads, `cargo:warning=` lines, in order.
  lines: Vec<String>,
  /// The file's text, or, when the build fails, the errors rendered.
  file: Result<String, String>,
  /// The file's span table as JSON, when there is a file and a table of it.
  spans: Option<String>,
}

/// [`write_into`]'s computation, on the build's thread: the analysis, the generation, and the text
/// of every line and of the file, the file's path, `path`, named in them.
pub(crate) fn build<G: Generator + ?Sized>(
  schema: &Schema<'_, G>,
  limits: &Limits,
  options: &Options,
  path: &Path,
) -> Built {
  let analysis = schema.analyze(limits, options);
  let output = schema.generate(&analysis);
  let warning_count = output.warning_count();
  let spans = output.spans().map(SpanTable::to_json);
  let (file, walked) = output.into_parts();
  let model = analysis.model();
  let omitted = Omitted::of(&walked, warning_count).map(|omitted| {
    omitted.block(
      path,
      model.package(model.root_package()).name(),
      limits.max_diagnostics(),
    )
  });
  let waived = schema.generator().options().as_ref().waived();

  // The analysis's own errors that the run waived are not the user's to read.
  let mut diagnostics: Diagnostics = analysis
    .diagnostics()
    .iter()
    .filter(|diagnostic| {
      diagnostic.severity() != Severity::Error
        || !(waived.contains(&diagnostic.code()) && waivers::waivable(diagnostic.code()))
    })
    .cloned()
    .collect();
  diagnostics.merge(walked);

  let texts = schema.bind(&analysis);
  // Each diagnostic is rendered once: the warnings' lines and a failure's text share the blocks.
  let blocks = render::blocks(&diagnostics, &texts, model);
  let lines = warning_lines(&diagnostics, &blocks);
  match file {
    None => {
      let mut rendered = blocks.join("\n");
      if let Some(omitted) = omitted {
        if !rendered.is_empty() {
          rendered.push('\n');
        }
        rendered.push_str(&omitted);
      }
      Built {
        lines,
        file: Err(rendered),
        spans: None,
      }
    }
    Some(file) => Built {
      lines: lines
        .into_iter()
        .chain(omitted.iter().flat_map(|omitted| cargo_warnings(omitted)))
        .collect(),
      file: Ok(file),
      spans,
    },
  }
}

/// [`write_into`]'s writes, on the caller's thread: `built`'s lines to `out`, then, when the build
/// did not fail, its file to `path` and then its span table beside it.
pub(crate) fn publish(built: Built, path: PathBuf, out: &mut dyn Write) -> Result<PathBuf, Failed> {
  let file = match built.file {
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
    Ok(file) => file,
  };
  print_lines(out, built.lines).map_err(|error| {
    Failed::io(
      format!(
        "error: could not write the warnings to stdout, so {} is not written: {error}",
        path.display()
      ),
      error,
    )
  })?;
  store(&path, file.as_bytes())?;
  if let Some(spans) = built.spans {
    store(&table_beside(&path), spans.as_bytes())?;
  }
  Ok(path)
}

/// [`write_whole`], its failure a [`Failed`] that names `path`.
fn store(path: &Path, bytes: &[u8]) -> Result<(), Failed> {
  write_whole(path, bytes).map_err(|error| {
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
fn table_beside(path: &Path) -> PathBuf {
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
fn write_whole(path: &Path, bytes: &[u8]) -> io::Result<()> {
  write_whole_with(path, |file| file.write_all(bytes), fs::File::sync_all)
}

/// [`write_whole`], with `fill` writing the new file and `sync` syncing it.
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
  diagnostics
    .iter()
    .zip(blocks)
    .filter(|(diagnostic, _)| diagnostic.severity() == Severity::Warning)
    .flat_map(|(_, block)| cargo_warnings(block))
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
