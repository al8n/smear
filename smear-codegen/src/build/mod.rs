//! The `build.rs` helper (design §14): packages in, one Rust file out.
//!
//! The helper is Sans-I/O as smear is, but for [`Directory`], which reads a directory, and
//! [`write`], which writes the file. A [`Schema`] is made from the generator and the packages. It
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
//!   directory.rerun_if_changed();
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

use std::{
  fmt,
  path::{Path, PathBuf},
};

use smear_compiler::graphqlx::{
  Analysis, Bound, Diagnostics, Layout, Limits, Model, Options, Package, SourceFile, Tier, analyze,
};
use tokora::diagnostic::{Diagnose, Severity};

use crate::{BaseForm, Generator, Output, generate, waivers};

mod directory;
mod render;

pub use directory::Directory;
pub use render::render;

/// The packages of one build, with the base added in the generator's own form and names.
///
/// The Package form adds the package named `codegen` (`Flat`, `Core`, one file), and makes every
/// given package declare it: a dependency writes `@rust` on its own types, so the root alone would
/// be too few. The File form adds one more file to the root package.
///
/// The base's text is borrowed from the generator's [`BaseNames`](crate::BaseNames).
pub struct Schema<'t, G: Generator + ?Sized> {
  generator: &'t G,
  root: Package<&'t str>,
  dependencies: Vec<Package<&'t str>>,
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
        let base = Package::new(names.package(), Layout::Flat, Tier::Core)
          .with_files([SourceFile::new(names.file(), names.text())]);
        let mut all: Vec<Package<&'t str>> = dependencies.iter().map(declaring).collect();
        all.push(base);
        Self {
          generator,
          root: declaring(root),
          dependencies: all,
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
      },
    }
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

  /// Generates `analysis`'s file with the generator: [`generate`](crate::generate).
  pub fn generate(&self, analysis: &Analysis) -> Output {
    generate(self.generator, analysis, &self.bind(analysis))
  }
}

/// Analyzes and generates `schema`, and writes the file to `OUT_DIR/<file_name>`: [`write_into`]
/// with the directory cargo gives the build script.
///
/// # Errors
///
/// [`Failed`], as [`write_into`] says; and when `OUT_DIR` is not set.
pub fn write<G: Generator + ?Sized>(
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
/// [`Failed`], holding the errors rendered with [`render()`], or the I/O error of the write.
pub fn write_into<G: Generator + ?Sized>(
  dir: &Path,
  schema: &Schema<'_, G>,
  limits: &Limits,
  options: &Options,
  file_name: &str,
) -> Result<PathBuf, Failed> {
  let analysis = schema.analyze(limits, options);
  let output = schema.generate(&analysis);
  let warning_count = output.warning_count();
  let (file, walked) = output.into_parts();
  let path = dir.join(file_name);
  let model = analysis.model();
  let omitted = Omitted::of(&walked, warning_count).map(|omitted| {
    omitted.block(
      &path,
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
  let Some(file) = file else {
    for line in warning_lines(&diagnostics, &texts, model) {
      println!("{line}");
    }
    let mut rendered = render(&diagnostics, &texts, model);
    if let Some(omitted) = omitted {
      if !rendered.is_empty() {
        rendered.push('\n');
      }
      rendered.push_str(&omitted);
    }
    return Err(Failed::new(rendered));
  };
  let lines = warning_lines(&diagnostics, &texts, model)
    .into_iter()
    .chain(omitted.iter().flat_map(|omitted| cargo_warnings(omitted)));
  for line in lines {
    println!("{line}");
  }
  std::fs::write(&path, file).map_err(|error| {
    Failed::new(format!(
      "error: the file {} could not be written: {error}",
      path.display()
    ))
  })?;
  Ok(path)
}

/// The warnings of `diagnostics`, rendered, as the lines `cargo:warning=<line>` that cargo prints
/// as warnings of the build.
pub(crate) fn warning_lines(
  diagnostics: &Diagnostics,
  texts: &Bound<'_>,
  model: &Model,
) -> Vec<String> {
  let warnings: Diagnostics = diagnostics
    .iter()
    .filter(|diagnostic| diagnostic.severity() == Severity::Warning)
    .cloned()
    .collect();
  cargo_warnings(&render(&warnings, texts, model))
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

/// What [`write`] returns when the build fails: the errors, rendered.
///
/// `Display` writes the rendering, and so does `Debug`: `unwrap` and a `main` that returns a
/// `Result` print the error with `Debug`, and a build log should show the rendering and not a
/// struct.
#[derive(Clone, PartialEq, Eq)]
pub struct Failed {
  rendered: String,
}

impl Failed {
  fn new(rendered: String) -> Self {
    Self { rendered }
  }

  /// The rendered errors, as `Display` writes them.
  #[inline]
  pub fn rendered(&self) -> &str {
    &self.rendered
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

impl core::error::Error for Failed {}

#[cfg(test)]
mod tests;
