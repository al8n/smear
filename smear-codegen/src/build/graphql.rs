//! Lowering a [`Schema`] to standard GraphQL SDL, validating it with GraphQL's schema builder, and
//! writing or checking the resulting file.

use std::{
  fs,
  io::{self, Write},
  path::{Path, PathBuf},
};

use smear_compiler::graphqlx::{Limits, Lowering, Member, Options};
use tokora::diagnostic::{Diagnose, Severity};

use super::{
  Failed, Schema, cargo_warnings, counted, on_stack, out_dir_for, print_lines, render, store,
  warning_blocks, warning_lines,
};
use crate::Generator;

/// What a GraphQL lowering gives, for a caller that writes or compares it itself.
#[derive(Clone, Debug)]
pub struct PreparedGraphql {
  sdl: String,
  warnings: String,
}

impl PreparedGraphql {
  /// The lowered GraphQL SDL text.
  #[inline]
  pub fn sdl(&self) -> &str {
    &self.sdl
  }

  /// Each warning, rendered as [`render()`](super::render) renders it. Empty for none.
  #[inline]
  pub fn warnings(&self) -> &str {
    &self.warnings
  }
}

/// Analyzes `schema`, lowers it to GraphQL with `lowering`, validates the lowered text through
/// GraphQL's schema builder on a thread of [`STACK`](super::STACK) bytes, and writes nothing: no
/// file, and no line to stdout.
///
/// The text is the one [`write_graphql_into`] writes. Base and downstream directives (`@rust`,
/// `@default`, `@extern`, `@repr`) are not written to the lowered SDL.
///
/// # Errors
///
/// [`Failed`], holding the rendered diagnostics when analysis, lowering or GraphQL validation
/// fails (including a schema without a query root); or an I/O error if the worker thread could not
/// start.
pub fn prepare_graphql<G, F>(
  schema: &Schema<'_, G>,
  limits: &Limits,
  options: &Options,
  lowering: &Lowering<F>,
) -> Result<PreparedGraphql, Failed>
where
  G: Generator + Sync + ?Sized,
  F: Fn(Member<'_>) -> bool + Sync,
{
  let built = on_stack(|| Ok(build_graphql(schema, limits, options, lowering)))?;
  let sdl = built.sdl.map_err(Failed::new)?;
  Ok(PreparedGraphql {
    sdl,
    warnings: built.warnings.join("\n"),
  })
}

/// Analyzes, lowers and validates `schema`, and writes the GraphQL SDL to `OUT_DIR/<file_name>`:
/// [`write_graphql_into`] with the directory cargo gives the build script.
///
/// # Errors
///
/// [`Failed`], as [`write_graphql_into`] says; and when `OUT_DIR` is not set.
pub fn write_graphql<G, F>(
  schema: &Schema<'_, G>,
  limits: &Limits,
  options: &Options,
  lowering: &Lowering<F>,
  file_name: &str,
) -> Result<PathBuf, Failed>
where
  G: Generator + Sync + ?Sized,
  F: Fn(Member<'_>) -> bool + Sync,
{
  write_graphql_into(
    &out_dir_for("write_graphql")?,
    schema,
    limits,
    options,
    lowering,
    file_name,
  )
}

/// Analyzes `schema`, lowers it with `lowering`, validates the lowered SDL through GraphQL's
/// schema builder, prints each warning as `cargo:warning=` lines, and writes the file whole or not
/// at all to `<dir>/<file_name>`, returning its path.
///
/// The computation runs on a thread of [`STACK`](super::STACK) bytes, as
/// [`write_into`](super::write_into) does. Validation is always performed before writing: a schema
/// with any analysis, lowering or GraphQL validation error (including one without a query root)
/// returns `Err` and writes nothing.
///
/// # Errors
///
/// [`Failed`], holding the errors rendered with [`render()`](super::render); or an I/O error when
/// the worker thread could not start, stdout could not be written, or the file could not be
/// written.
pub fn write_graphql_into<G, F>(
  dir: &Path,
  schema: &Schema<'_, G>,
  limits: &Limits,
  options: &Options,
  lowering: &Lowering<F>,
  file_name: &str,
) -> Result<PathBuf, Failed>
where
  G: Generator + Sync + ?Sized,
  F: Fn(Member<'_>) -> bool + Sync,
{
  let built = on_stack(|| Ok(build_graphql(schema, limits, options, lowering)))?;
  let path = dir.join(file_name);
  publish_graphql(built, &path, &mut io::stdout())?;
  Ok(path)
}

/// Analyzes `schema`, lowers it with `lowering`, validates the lowered SDL through GraphQL's
/// schema builder, prints each warning as `cargo:warning=` lines, and checks that the committed
/// file at `path` matches the lowered SDL, writing nothing.
///
/// Two texts that differ in their line endings (`\n` vs `\r\n`) alone are equal.
///
/// # Errors
///
/// [`Failed`], holding the rendered diagnostics when analysis, lowering or GraphQL validation
/// fails; a drift failure naming the first differing line when `path` does not match; or an I/O
/// error when `path` does not exist or cannot be read, the worker thread could not start, or
/// stdout could not be written.
pub fn check_graphql<G, F>(
  path: &Path,
  schema: &Schema<'_, G>,
  limits: &Limits,
  options: &Options,
  lowering: &Lowering<F>,
) -> Result<(), Failed>
where
  G: Generator + Sync + ?Sized,
  F: Fn(Member<'_>) -> bool + Sync,
{
  let built = on_stack(|| Ok(build_graphql(schema, limits, options, lowering)))?;
  check_graphql_with(built, path, &mut io::stdout())
}

/// What the lowering thread answers: `cargo:warning=` lines, rendered warning blocks, and either
/// the validated SDL or the rendered errors.
struct BuiltGraphql {
  lines: Vec<String>,
  warnings: Vec<String>,
  sdl: Result<String, String>,
}

/// Analyzes `schema`, lowers it with `lowering`, and validates the lowered SDL via
/// `Lowered::schema()`.
fn build_graphql<G, F>(
  schema: &Schema<'_, G>,
  limits: &Limits,
  options: &Options,
  lowering: &Lowering<F>,
) -> BuiltGraphql
where
  G: Generator + ?Sized,
  F: Fn(Member<'_>) -> bool,
{
  let analysis = schema.analyze(limits, options);
  let texts = schema.bind(&analysis);
  let model = analysis.model();
  let mut diagnostics = analysis.diagnostics().clone();

  let sdl = if analysis.is_ok() {
    match lowering.lower(&analysis) {
      Ok(lowered) => {
        diagnostics.merge(lowered.warnings().clone());
        match lowered.schema() {
          Ok(_) => Some(lowered.sdl().to_owned()),
          Err(refused) => {
            diagnostics.merge(refused);
            None
          }
        }
      }
      Err(refused) => {
        diagnostics.merge(refused);
        None
      }
    }
  } else {
    None
  };

  let mut blocks = render::blocks(&diagnostics, &texts, model);
  let mut lines = warning_lines(&diagnostics, &blocks);
  let mut warnings = warning_blocks(&diagnostics, &blocks);
  match sdl {
    Some(sdl) => {
      if diagnostics.truncated() {
        let package = model.package(model.root_package()).name();
        let notice = format!(
          "warning: some diagnostics of lowering the package `{package}` to GraphQL are not \
           shown: the diagnostic ceiling, `Limits::max_diagnostics`, is {}\n  = help: raise \
           `Limits::max_diagnostics` and build again to see every diagnostic\n",
          limits.max_diagnostics(),
        );
        lines.extend(cargo_warnings(&notice));
        warnings.push(notice);
      }
      BuiltGraphql {
        lines,
        warnings,
        sdl: Ok(sdl),
      }
    }
    None => {
      if diagnostics.truncated() {
        let kept = diagnostics
          .iter()
          .filter(|diagnostic| diagnostic.severity() == Severity::Error)
          .count();
        let dropped = diagnostics.error_count().saturating_sub(kept);
        if dropped > 0 || blocks.is_empty() {
          let package = model.package(model.root_package()).name();
          blocks.push(format!(
            "error: {} of lowering the package `{package}` to GraphQL are not shown: the \
             diagnostic ceiling, `Limits::max_diagnostics`, is {}\n  = help: raise \
             `Limits::max_diagnostics` and build again to see every diagnostic\n",
            counted(dropped, "error"),
            limits.max_diagnostics(),
          ));
        }
      }
      BuiltGraphql {
        lines,
        warnings,
        sdl: Err(blocks.join("\n")),
      }
    }
  }
}

/// Prints `built`'s warning lines to `out` and, when lowering and validation succeeded, writes the
/// SDL atomically to `path`.
fn publish_graphql(built: BuiltGraphql, path: &Path, out: &mut dyn Write) -> Result<(), Failed> {
  let sdl = match built.sdl {
    Err(rendered) => {
      return Err(match print_lines(out, built.lines) {
        Ok(()) => Failed::new(rendered),
        Err(error) => Failed::io(
          format!("{rendered}\nerror: could not write the warnings to stdout: {error}"),
          error,
        ),
      });
    }
    Ok(sdl) => sdl,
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
  store(path, sdl.as_bytes())
}

/// Prints `built`'s warning lines to `out` and, when lowering and validation succeeded, compares
/// the SDL against the file at `path`.
fn check_graphql_with(built: BuiltGraphql, path: &Path, out: &mut dyn Write) -> Result<(), Failed> {
  let sdl = match built.sdl {
    Err(rendered) => {
      return Err(match print_lines(out, built.lines) {
        Ok(()) => Failed::new(rendered),
        Err(error) => Failed::io(
          format!("{rendered}\nerror: could not write the warnings to stdout: {error}"),
          error,
        ),
      });
    }
    Ok(sdl) => sdl,
  };
  print_lines(out, built.lines).map_err(|error| {
    Failed::io(
      format!(
        "error: could not write the warnings to stdout while checking {}: {error}",
        path.display()
      ),
      error,
    )
  })?;
  let current = fs::read(path).map_err(|error| {
    let message = if error.kind() == io::ErrorKind::NotFound {
      format!(
        "error: {} does not exist: write the lowered GraphQL schema first",
        path.display()
      )
    } else {
      format!("error: could not read {}: {error}", path.display())
    };
    Failed::io(message, error)
  })?;
  let found = unix_lines(&current);
  let wanted = unix_lines(sdl.as_bytes());
  if found == wanted {
    return Ok(());
  }
  let (line, text) = first_difference(&found, &wanted);
  Err(Failed::new(format!(
    "error: {} does not match the lowered GraphQL schema\n  first difference at line {line}, \
     which would be: {text}",
    path.display()
  )))
}

/// `text` with each `\r\n` as `\n`.
fn unix_lines(text: &[u8]) -> Vec<u8> {
  let mut out = Vec::with_capacity(text.len());
  let mut bytes = text.iter().copied().peekable();
  while let Some(byte) = bytes.next() {
    if byte != b'\r' || bytes.peek() != Some(&b'\n') {
      out.push(byte);
    }
  }
  out
}

/// The 1-based line number of the first line where `found` differs from `wanted`, and `wanted`'s
/// text at that line.
fn first_difference(found: &[u8], wanted: &[u8]) -> (usize, String) {
  fn lines(text: &[u8]) -> impl Iterator<Item = &[u8]> {
    text.split(|&byte| byte == b'\n')
  }
  let same = lines(found)
    .zip(lines(wanted))
    .take_while(|(found, wanted)| found == wanted)
    .count();
  let line = lines(wanted).nth(same).unwrap_or_default();
  (same + 1, String::from_utf8_lossy(line).into_owned())
}

#[cfg(test)]
mod tests;
