//! The rendering of diagnostics for a build log (plan §1 row 12), one block for each.

use std::fmt::Write as _;

use smear_compiler::graphqlx::{Bound, Diagnostics, Model, SourceId};
use tokora::diagnostic::{Diagnose, Location, Severity};

/// Renders `diagnostics` against the bound `texts` of the analysis `model` is of, one block for each
/// diagnostic, in the list's order, the blocks apart by a blank line.
///
/// ```text
/// error[smear::schema::undefined-type]: <message>
///   --> schema.graphqlx:1:18
///   --> schema.graphqlx:3:5 in package `geo`: <label>
///   = help: <help>
/// ```
///
/// A warning starts `warning[`. The first `-->` line is the primary location, and each label adds
/// its own, with `: <label>`. Line and column are 1-based, and a column counts `char`s of the
/// text; a source whose text is not bound is written by its path alone.
///
/// A file of the root package is written by its path, and a file of any other package adds
/// `` in package `<name>` ``, so that two packages' files of one path never render alike. A
/// package source, which has no text, is written `` package `<name>` ``.
pub fn render(diagnostics: &Diagnostics, texts: &Bound<'_>, model: &Model) -> String {
  let mut out = String::new();
  for (index, diagnostic) in diagnostics.iter().enumerate() {
    if index != 0 {
      out.push('\n');
    }
    let word = match diagnostic.severity() {
      Severity::Warning => "warning",
      Severity::Advice => "advice",
      _ => "error",
    };
    let _ = writeln!(out, "{word}[{}]: {diagnostic}", diagnostic.code());
    let _ = write!(out, "  --> {}", place(diagnostic.primary(), texts, model));
    if let Some(label) = diagnostic.primary_label() {
      let _ = write!(out, ": {label}");
    }
    out.push('\n');
    for index in 0..diagnostic.labels() {
      if let Some(label) = diagnostic.label(index) {
        let _ = writeln!(
          out,
          "  --> {}: {}",
          place(label.location(), texts, model),
          label.text()
        );
      }
    }
    if let Some(help) = diagnostic.help() {
      let _ = writeln!(out, "  = help: {help}");
    }
  }
  out
}

/// How a location is written: see [`render()`].
fn place(at: Location, texts: &Bound<'_>, model: &Model) -> String {
  let id = SourceId::new(at.source());
  let Some(path) = texts.path(id) else {
    // A source of the consumer's own, past the analysis's.
    return format!("source {}", at.source());
  };
  let package = model
    .packages()
    .into_iter()
    .find(|&package| model.package(package).sources().contains(id));
  let named = package.map(|package| (package, model.package(package).name()));
  if path.is_empty() {
    return named.map_or_else(
      || format!("source {}", at.source()),
      |(_, name)| format!("package `{name}`"),
    );
  }
  let mut out = String::from(path);
  if let (Some(span), Some(text)) = (at.span(), texts.text(id)) {
    let (line, column) = line_and_column(text, span.start());
    let _ = write!(out, ":{line}:{column}");
  }
  if let Some((package, name)) = named
    && package != model.root_package()
  {
    let _ = write!(out, " in package `{name}`");
  }
  out
}

/// The 1-based line and column of byte `offset` in `text`, the column counting `char`s. An offset
/// past the end, or inside a character, is read as the nearest boundary before it.
fn line_and_column(text: &str, offset: usize) -> (usize, usize) {
  let mut end = offset.min(text.len());
  while !text.is_char_boundary(end) {
    end -= 1;
  }
  let before = &text[..end];
  let line = 1 + before.matches('\n').count();
  let column = 1
    + before
      .rsplit('\n')
      .next()
      .map_or(0, |last| last.chars().count());
  (line, column)
}
