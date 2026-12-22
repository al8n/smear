//! The rendering of diagnostics for a build log (plan §1 row 12), one block for each.

use std::fmt::Write as _;

use smear_compiler::graphqlx::{Bound, Diagnostics, Model, SourceId};
use tokora::diagnostic::{Diagnose, Location, Severity};

use crate::locate::{self, locate_all};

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
  blocks(diagnostics, texts, model).join("\n")
}

/// The block of each diagnostic of `diagnostics`, in the list's order, each ending in a newline:
/// [`render()`]'s text is the blocks apart by a newline.
///
/// Every location is placed in one forward pass over its source, so that the cost is the size of
/// the sources and the number of locations, and no source is read again for each location.
pub(crate) fn blocks(diagnostics: &Diagnostics, texts: &Bound<'_>, model: &Model) -> Vec<String> {
  #[cfg(test)]
  counters::RENDERED.with(|rendered| rendered.set(rendered.get() + diagnostics.len()));
  let mut locations = Vec::new();
  for diagnostic in diagnostics.iter() {
    locations.push(diagnostic.primary());
    for index in 0..diagnostic.labels() {
      if let Some(label) = diagnostic.label(index) {
        locations.push(label.location());
      }
    }
  }
  let mut placed = locate_all(&locations, texts).into_iter();
  let mut out = Vec::with_capacity(diagnostics.len());
  for diagnostic in diagnostics.iter() {
    let mut block = String::new();
    let word = match diagnostic.severity() {
      Severity::Warning => "warning",
      Severity::Advice => "advice",
      _ => "error",
    };
    let _ = writeln!(block, "{word}[{}]: {diagnostic}", diagnostic.code());
    let at = placed.next().flatten();
    let _ = write!(
      block,
      "  --> {}",
      place(diagnostic.primary(), at, texts, model)
    );
    if let Some(label) = diagnostic.primary_label() {
      let _ = write!(block, ": {label}");
    }
    block.push('\n');
    for index in 0..diagnostic.labels() {
      if let Some(label) = diagnostic.label(index) {
        let at = placed.next().flatten();
        let _ = writeln!(
          block,
          "  --> {}: {}",
          place(label.location(), at, texts, model),
          label.text()
        );
      }
    }
    if let Some(help) = diagnostic.help() {
      let _ = writeln!(block, "  = help: {help}");
    }
    out.push(block);
  }
  out
}

/// How a location is written, `line_and_column` its line and column when it has them: see
/// [`render()`].
fn place(
  at: Location,
  line_and_column: Option<(usize, usize)>,
  texts: &Bound<'_>,
  model: &Model,
) -> String {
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
  let named = named
    .filter(|&(package, _)| package != model.root_package())
    .map(|(_, name)| name);
  locate::written(path, line_and_column, named, str::to_owned)
}

/// What the tests read of the work a rendering did, on the thread that rendered.
#[cfg(test)]
pub(super) mod counters {
  use std::cell::Cell;

  std::thread_local! {
    /// The diagnostics rendered.
    pub(in crate::build) static RENDERED: Cell<usize> = const { Cell::new(0) };
  }
}
