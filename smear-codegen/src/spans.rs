//! The span table: where each part of a generated file stands, and the schema position it came
//! from. rustc reports an error in the file at its bytes and lines; the table leads from those back
//! to the schema.

use std::{
  cmp::Reverse,
  collections::{BTreeMap, BTreeSet},
  fmt::Write as _,
  ops::Range,
  rc::Rc,
};

use smear_compiler::graphqlx::{Analysis, Bound, SourceId};
use tokora::diagnostic::Location;

use crate::{
  locate,
  plugin::By,
  print::{
    Emitted, lexer,
    parts::{Part, parts},
  },
};

/// Where each part of a generated file stands, and the schema position it came from.
///
/// It is of one file, which it names by its length and a hash: a reader asks
/// [`is_of`](Self::is_of) before it believes a row.
#[derive(Clone, Debug, PartialEq, Eq)]
pub struct SpanTable {
  /// The file's length in bytes.
  bytes: usize,
  /// The FNV-1a hash of the file's bytes.
  hash: u64,
  /// The schema's files the entries name, in the analysis's order.
  sources: Vec<SpanSource>,
  /// By first byte, an outer part before what it holds.
  entries: Vec<SpanPart>,
}

impl SpanTable {
  /// Whether `text` is the file this table is of.
  pub fn is_of(&self, text: &str) -> bool {
    text.len() == self.bytes && fnv1a64(text.as_bytes()) == self.hash
  }

  /// A table read back, from what its JSON holds: the length and the hash of its file, the schema's
  /// files, and the parts. The parts are kept by first byte, an outer one before what it holds.
  pub fn from_parts(
    bytes: usize,
    hash: u64,
    sources: Vec<SpanSource>,
    mut parts: Vec<SpanPart>,
  ) -> Self {
    parts.sort_by_key(|part| (part.from, Reverse(part.to)));
    Self {
      bytes,
      hash,
      sources,
      entries: parts,
    }
  }

  /// The schema's files, which a part's place names by its index here.
  #[inline]
  pub fn sources(&self) -> &[SpanSource] {
    &self.sources
  }

  /// The parts that hold the byte `at` of the file, the outermost first.
  pub fn at(&self, at: usize) -> impl Iterator<Item = &SpanPart> {
    let begun = self.entries.partition_point(|part| part.from <= at);
    self.entries[..begun]
      .iter()
      .filter(move |part| at < part.to)
  }

  /// The table as JSON, which the build helper writes beside the file.
  ///
  /// `first` and `last` are lines of the file, 1-based, and `from` and `to` its bytes. `source` is
  /// an index into `sources`, `start` and `end` are bytes of that file of the schema, and `line`
  /// and `column` where `start` stands in it, 1-based, the column counting characters. A part with
  /// no place in the schema has `null` for these five, and one whose schema text was not read
  /// for `line` and `column`. `by` is the name of the plugin that added the item, and `null` for the
  /// layout owner's. A reader finds a column by its name in `columns`.
  pub fn to_json(&self) -> String {
    let mut out = String::new();
    let _ = write!(
      out,
      "{{\"version\":1,\n\"file\":{{\"bytes\":{},\"fnv1a64\":\"{:016x}\"}},\n\"sources\":[",
      self.bytes, self.hash
    );
    for (index, source) in self.sources.iter().enumerate() {
      if index != 0 {
        out.push(',');
      }
      out.push_str("{\"package\":");
      string(&mut out, &source.package);
      out.push_str(",\"path\":");
      string(&mut out, &source.path);
      out.push('}');
    }
    out.push_str(
      "],\n\"columns\":[\"first\",\"last\",\"from\",\"to\",\"kind\",\"name\",\"source\",\"start\",\
       \"end\",\"line\",\"column\",\"by\"],\n\"spans\":[",
    );
    for (index, entry) in self.entries.iter().enumerate() {
      out.push_str(if index == 0 { "\n" } else { ",\n" });
      let kind = match entry.kind {
        SpanKind::Item => "item",
        SpanKind::Field => "field",
        SpanKind::Variant => "variant",
        SpanKind::Method => "method",
      };
      let _ = write!(
        out,
        "[{},{},{},{},\"{kind}\",",
        entry.first, entry.last, entry.from, entry.to
      );
      string(&mut out, &entry.name);
      match entry.place {
        None => out.push_str(",null,null,null,null,null"),
        Some(SpanPlace {
          source,
          start,
          end,
          position,
        }) => {
          let _ = write!(out, ",{source},{start},{end},");
          let _ = match position {
            Some((line, column)) => write!(out, "{line},{column}"),
            None => write!(out, "null,null"),
          };
        }
      }
      out.push(',');
      match &entry.by {
        Some(plugin) => string(&mut out, plugin),
        None => out.push_str("null"),
      }
      out.push(']');
    }
    out.push_str("\n]}\n");
    out
  }

  /// The table of `text`, whose parts are `marks`, the places those name read in `analysis`'s
  /// sources, whose texts are `texts`.
  pub(crate) fn new(text: &str, marks: Vec<Mark>, analysis: &Analysis, texts: &Bound<'_>) -> Self {
    let model = analysis.model();
    let map = analysis.sources();

    // The line of each mark's first byte and of its last, in one pass over the file.
    let mut offsets: Vec<(usize, usize)> = marks
      .iter()
      .enumerate()
      .flat_map(|(index, mark)| {
        [
          (mark.from, 2 * index),
          (mark.to.saturating_sub(1), 2 * index + 1),
        ]
      })
      .collect();
    let mut lines = vec![None; offsets.len()];
    locate::locate(text, &mut offsets, &mut lines);

    let locations: Vec<Location> = marks.iter().map(|mark| mark.at).collect();
    let positions = locate::locate_all(&locations, texts);

    // A place is a span of one of the analysis's sources.
    let spanned = |at: Location| -> Option<(u32, usize, usize)> {
      let span = at.span()?;
      texts.path(SourceId::new(at.source()))?;
      Some((at.source(), span.start(), span.end()))
    };
    let used: BTreeSet<u32> = locations
      .iter()
      .filter_map(|&at| spanned(at).map(|(source, ..)| source))
      .collect();
    let mut sources = Vec::with_capacity(used.len());
    let mut index_of = BTreeMap::new();
    for id in used {
      let path = texts.path(SourceId::new(id));
      let package = map.written_by(Location::entire(id));
      if let (Some(path), Some(package)) = (path, package) {
        index_of.insert(id, sources.len());
        sources.push(SpanSource {
          package: model.package(package).name().to_owned(),
          path: path.to_owned(),
        });
      }
    }

    let entries = marks
      .into_iter()
      .zip(lines.as_chunks::<2>().0)
      .zip(positions)
      .map(|((mark, lines), position)| {
        let line = |found: Option<(usize, usize)>| found.map_or(1, |(line, _)| line);
        let place = spanned(mark.at).and_then(|(source, start, end)| {
          index_of.get(&source).map(|&source| SpanPlace {
            source,
            start,
            end,
            position,
          })
        });
        SpanPart {
          first: line(lines[0]),
          last: line(lines[1]),
          from: mark.from,
          to: mark.to,
          kind: mark.kind,
          name: mark.name,
          place,
          by: mark.by.as_deref().map(String::from),
        }
      })
      .collect();

    Self {
      bytes: text.len(),
      hash: fnv1a64(text.as_bytes()),
      sources,
      entries,
    }
  }
}

/// A file of the schema.
#[derive(Clone, Debug, PartialEq, Eq)]
pub struct SpanSource {
  package: String,
  path: String,
}

impl SpanSource {
  /// The file `path` of the package `package`.
  pub fn new(package: impl Into<String>, path: impl Into<String>) -> Self {
    Self {
      package: package.into(),
      path: path.into(),
    }
  }

  /// The name of the package that wrote the file.
  #[inline]
  pub fn package(&self) -> &str {
    &self.package
  }

  /// The file's path in its package.
  #[inline]
  pub fn path(&self) -> &str {
    &self.path
  }
}

/// What a part of an item is.
#[derive(Clone, Copy, Debug, PartialEq, Eq, PartialOrd, Ord)]
#[non_exhaustive]
pub enum SpanKind {
  /// The item itself.
  Item,
  /// A named field of a struct.
  Field,
  /// A variant of an enum.
  Variant,
  /// A function of an `impl` or a trait.
  Method,
}

/// One part of a generated file: an item, or a field, a variant or a method of one.
#[derive(Clone, Debug, PartialEq, Eq)]
pub struct SpanPart {
  /// The line of its first byte.
  pub(crate) first: usize,
  /// The line of its last byte.
  pub(crate) last: usize,
  /// Its first byte.
  pub(crate) from: usize,
  /// The byte after its last.
  pub(crate) to: usize,
  /// What it is.
  pub(crate) kind: SpanKind,
  /// Its name.
  pub(crate) name: String,
  /// Where in the schema it came from.
  pub(crate) place: Option<SpanPlace>,
  /// The plugin that added it, when a table says.
  by: Option<String>,
}

impl SpanPart {
  /// The part of kind `kind` and name `name` that stands on the lines `lines`, the first and the
  /// last, 1-based, and at the bytes `bytes` of its file, and came from `place`.
  pub fn new(
    lines: (usize, usize),
    bytes: Range<usize>,
    kind: SpanKind,
    name: impl Into<String>,
    place: Option<SpanPlace>,
  ) -> Self {
    Self {
      first: lines.0,
      last: lines.1,
      from: bytes.start,
      to: bytes.end,
      kind,
      name: name.into(),
      place,
      by: None,
    }
  }

  /// The same part, added by the plugin `plugin`.
  #[must_use]
  pub fn with_by(mut self, plugin: impl Into<String>) -> Self {
    self.by = Some(plugin.into());
    self
  }

  /// The lines of its first byte and of its last, 1-based.
  #[inline]
  pub const fn lines(&self) -> (usize, usize) {
    (self.first, self.last)
  }

  /// The bytes of the file it stands at.
  #[inline]
  pub const fn bytes(&self) -> Range<usize> {
    self.from..self.to
  }

  /// What it is.
  #[inline]
  pub const fn kind(&self) -> SpanKind {
    self.kind
  }

  /// Its name, without `r#`.
  #[inline]
  pub fn name(&self) -> &str {
    &self.name
  }

  /// Where in the schema it came from, when it has a place there.
  #[inline]
  pub const fn place(&self) -> Option<SpanPlace> {
    self.place
  }

  /// The plugin that added it, when the table says.
  #[inline]
  pub fn by(&self) -> Option<&str> {
    self.by.as_deref()
  }
}

/// A position in the schema.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub struct SpanPlace {
  /// The index of its file among the table's sources.
  pub(crate) source: usize,
  /// Its first byte in that file.
  pub(crate) start: usize,
  /// The byte after its last.
  pub(crate) end: usize,
  /// The line and column of `start`, when the file's text was read.
  pub(crate) position: Option<(usize, usize)>,
}

impl SpanPlace {
  /// The bytes `bytes` of the schema's file at `source` among the table's, which start at
  /// `position`, a line and a column, 1-based, when the file's text was read.
  pub const fn new(source: usize, bytes: Range<usize>, position: Option<(usize, usize)>) -> Self {
    Self {
      source,
      start: bytes.start,
      end: bytes.end,
      position,
    }
  }

  /// The index of its file among [`SpanTable::sources`].
  #[inline]
  pub const fn source(&self) -> usize {
    self.source
  }

  /// The bytes of that file.
  #[inline]
  pub const fn bytes(&self) -> Range<usize> {
    self.start..self.end
  }

  /// The line and column where it starts, 1-based, the column counting characters.
  #[inline]
  pub const fn position(&self) -> Option<(usize, usize)> {
    self.position
  }
}

#[cfg(test)]
impl SpanTable {
  /// The entries, in order.
  pub(crate) fn entries(&self) -> &[SpanPart] {
    &self.entries
  }
}

/// Where in the schema a part of an emitted item came from.
pub(crate) type Places<'p> = &'p dyn Fn(&Emitted, &Part) -> Location;

/// A part of a text being assembled: its bytes, `from..to`, and the schema position it came from.
pub(crate) struct Mark {
  from: usize,
  to: usize,
  kind: SpanKind,
  name: String,
  at: Location,
  /// The plugin that added its item.
  by: Option<Rc<str>>,
}

/// A text being assembled, with the items whose parts are to be marked, and their marks once
/// [`mark`](Self::mark) has made them.
///
/// The parts are found only for a file that is written: finding them reads every token of every
/// item, which a refused run owes nobody.
#[derive(Default)]
pub(crate) struct Page {
  text: String,
  /// Each held item, and the bytes its published text stands at.
  held: Vec<(Range<usize>, Emitted)>,
  marks: Vec<Mark>,
}

impl Page {
  /// Appends `text`, which holds no part.
  pub(crate) fn push_str(&mut self, text: &str) {
    self.text.push_str(text);
  }

  /// Appends `text`, `emitted`'s published text, whose parts are to be marked.
  pub(crate) fn hold(&mut self, text: &str, emitted: Emitted) {
    let from = self.text.len();
    self.text.push_str(text);
    self.held.push((from..self.text.len(), emitted));
  }

  /// Makes a mark for each part of each held item, in the text's order, each from the position
  /// `places` answers.
  ///
  /// A published text lexes to the item's tokens one for one, so a part begins at the first byte
  /// that is no whitespace after the token before it, and ends where its last token does.
  pub(crate) fn mark(&mut self, places: Places<'_>) {
    for (range, emitted) in std::mem::take(&mut self.held) {
      let shift = range.start;
      let Some(text) = self.text.get(range) else {
        continue;
      };
      let Some(lexed) = lexer::lex(text) else {
        continue;
      };
      let by = match &emitted.by {
        By::Owner => None,
        By::Plugin { name, .. } => Some(Rc::clone(name)),
      };
      let end = |token: usize| lexed.get(token).map(|&(_, end)| end);
      for part in parts(&emitted.tokens) {
        let after = part.first.checked_sub(1).map_or(Some(0), end);
        let to = part.last.checked_sub(1).and_then(end);
        let (Some(after), Some(to)) = (after, to) else {
          continue;
        };
        let Some(rest) = text.get(after..) else {
          continue;
        };
        let from = after + (rest.len() - rest.trim_start().len());
        let at = places(&emitted, &part);
        self.marks.push(Mark {
          from: shift + from,
          to: shift + to,
          kind: part.kind,
          name: part.name,
          at,
          by: by.clone(),
        });
      }
    }
  }

  /// Appends `other`, its held items and marks moved past what stands before it.
  pub(crate) fn append(&mut self, other: Page) {
    let shift = self.text.len();
    self
      .held
      .extend(other.held.into_iter().map(|(range, emitted)| {
        #[cfg(test)]
        crate::steps::tick();
        (shift + range.start..shift + range.end, emitted)
      }));
    self.marks.extend(other.marks.into_iter().map(|mut mark| {
      #[cfg(test)]
      crate::steps::tick();
      mark.from += shift;
      mark.to += shift;
      mark
    }));
    self.text.push_str(&other.text);
  }

  /// Whether nothing was appended.
  pub(crate) fn is_empty(&self) -> bool {
    self.text.is_empty()
  }

  /// The text and its marks.
  pub(crate) fn into_parts(self) -> (String, Vec<Mark>) {
    (self.text, self.marks)
  }
}

/// The 64-bit FNV-1a hash of `bytes`, whose value no release of the standard library changes.
fn fnv1a64(bytes: &[u8]) -> u64 {
  bytes.iter().fold(0xcbf2_9ce4_8422_2325, |hash, &byte| {
    (hash ^ u64::from(byte)).wrapping_mul(0x0000_0100_0000_01b3)
  })
}

/// Appends `text` to `out` as a JSON string: `"`, `\` and each character below U+0020 escaped, and
/// every other character as it is.
fn string(out: &mut String, text: &str) {
  out.push('"');
  for c in text.chars() {
    match c {
      '"' => out.push_str("\\\""),
      '\\' => out.push_str("\\\\"),
      c if c < ' ' => {
        let _ = write!(out, "\\u{:04x}", u32::from(c));
      }
      c => out.push(c),
    }
  }
  out.push('"');
}

#[cfg(test)]
mod tests;
