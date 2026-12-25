//! The line and column of an offset of a text, and how a schema position is written for a person.

use std::{collections::BTreeMap, fmt::Write as _};

use smear_compiler::graphqlx::{Bound, SourceId};
use tokora::diagnostic::Location;

/// How a position in the file at `path` is written: `schema.graphqlx:12:3`, the line and column
/// left out when there are none, as `code` writes it, and then `` in package `geo` `` for a file of
/// `package`, which is `None` for a file of the root package.
pub(crate) fn written(
  path: &str,
  line_and_column: Option<(usize, usize)>,
  package: Option<&str>,
  code: fn(&str) -> String,
) -> String {
  let mut position = String::from(path);
  if let Some((line, column)) = line_and_column {
    let _ = write!(position, ":{line}:{column}");
  }
  let mut out = code(&position);
  if let Some(name) = package {
    let _ = write!(out, " in package `{name}`");
  }
  out
}

/// The 1-based line and column of the start of each location of `locations` that has one, in the
/// order of `locations`: a location of a source whose text is bound and path is not empty, and
/// that holds a span.
pub(crate) fn locate_all(locations: &[Location], texts: &Bound<'_>) -> Vec<Option<(usize, usize)>> {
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
pub(crate) fn locate(
  text: &str,
  wanted: &mut [(usize, usize)],
  found: &mut [Option<(usize, usize)>],
) {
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

/// What the tests read of the work placing did, on the thread that placed.
#[cfg(test)]
pub(crate) mod counters {
  use std::cell::Cell;

  std::thread_local! {
    /// The bytes of texts that the forward passes walked.
    pub(crate) static SCANNED: Cell<usize> = const { Cell::new(0) };
  }
}
