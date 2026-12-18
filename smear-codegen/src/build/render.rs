//! The rendering of diagnostics for a build log (plan §1 row 12), one block for each.

use std::{collections::BTreeMap, fmt::Write as _};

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
  let mut out = String::from(path);
  if let Some((line, column)) = line_and_column {
    let _ = write!(out, ":{line}:{column}");
  }
  if let Some((package, name)) = named
    && package != model.root_package()
  {
    let _ = write!(out, " in package `{name}`");
  }
  out
}

/// The 1-based line and column of the start of each location of `locations` that has one, in the
/// order of `locations`: a location of a source whose text is bound and path is not empty, and
/// that holds a span.
fn locate_all(locations: &[Location], texts: &Bound<'_>) -> Vec<Option<(usize, usize)>> {
  let mut found = vec![None; locations.len()];
  let mut wanted = BTreeMap::new();
  for (index, at) in locations.iter().enumerate() {
    let id = SourceId::new(at.source());
    if let Some(span) = at.span()
      && texts.path(id).is_some_and(|path| !path.is_empty())
      && texts.text(id).is_some()
    {
      wanted
        .entry(at.source())
        .or_insert_with(Vec::new)
        .push((span.start(), index));
    }
  }
  for (source, mut offsets) in wanted {
    if let Some(text) = texts.text(SourceId::new(source)) {
      locate(text, &mut offsets, &mut found);
    }
  }
  found
}

/// Answers each `(offset, index)` of `wanted`, sorted by offset here, with the 1-based line and
/// column of byte `offset` in `text`, the column counting `char`s, into `found[index]`, in one
/// forward pass over `text`. An offset past the end, or inside a character, is read as the
/// nearest boundary before it.
fn locate(text: &str, wanted: &mut [(usize, usize)], found: &mut [Option<(usize, usize)>]) {
  wanted.sort_unstable_by_key(|&(offset, _)| offset);
  let (mut at, mut line, mut column) = (0, 1, 1);
  for &(offset, index) in wanted.iter() {
    let target = offset.min(text.len());
    while let Some(next) = text[at..].chars().next().map(|c| (c, at + c.len_utf8()))
      && next.1 <= target
    {
      #[cfg(test)]
      counters::SCANNED.with(|scanned| scanned.set(scanned.get() + next.0.len_utf8()));
      at = next.1;
      if next.0 == '\n' {
        line += 1;
        column = 1;
      } else {
        column += 1;
      }
    }
    found[index] = Some((line, column));
  }
}

/// What the tests read of the work a rendering did, on the thread that rendered.
#[cfg(test)]
pub(super) mod counters {
  use std::cell::Cell;

  std::thread_local! {
    /// The bytes of sources that the forward passes walked.
    pub(in crate::build) static SCANNED: Cell<usize> = const { Cell::new(0) };
    /// The diagnostics rendered.
    pub(in crate::build) static RENDERED: Cell<usize> = const { Cell::new(0) };
  }
}
