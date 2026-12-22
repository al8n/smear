//! The span table: where each part of a generated file stands, and the schema position it came
//! from. rustc reports an error in the file at its bytes and lines; the table leads from those back
//! to the schema.

use std::{
  collections::{BTreeMap, BTreeSet},
  fmt::Write as _,
  ops::Range,
};

use smear_compiler::graphqlx::{Analysis, Bound, SourceId};
use tokora::diagnostic::Location;

use crate::{
  locate,
  print::{
    Emitted, lexer,
    parts::{Part, PartKind, parts},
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
  sources: Vec<Source>,
  /// By first byte, an outer part before what it holds.
  entries: Vec<Entry>,
}

impl SpanTable {
  /// Whether `text` is the file this table is of.
  pub fn is_of(&self, text: &str) -> bool {
    text.len() == self.bytes && fnv1a64(text.as_bytes()) == self.hash
  }

  /// The table as JSON, which the build helper writes beside the file.
  ///
  /// `first` and `last` are lines of the file, 1-based, and `from` and `to` its bytes. `source` is
  /// an index into `sources`, `start` and `end` are bytes of that file of the schema, and `line`
  /// and `column` where `start` stands in it, 1-based, the column counting characters. A part with
  /// no place in the schema has `null` for the last five, and one whose schema text was not read
  /// for `line` and `column`. A reader finds a column by its name in `columns`.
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
       \"end\",\"line\",\"column\"],\n\"spans\":[",
    );
    for (index, entry) in self.entries.iter().enumerate() {
      out.push_str(if index == 0 { "\n" } else { ",\n" });
      let kind = match entry.kind {
        PartKind::Item => "item",
        PartKind::Field => "field",
        PartKind::Variant => "variant",
        PartKind::Method => "method",
      };
      let _ = write!(
        out,
        "[{},{},{},{},\"{kind}\",",
        entry.first, entry.last, entry.from, entry.to
      );
      string(&mut out, &entry.name);
      match entry.place {
        None => out.push_str(",null,null,null,null,null]"),
        Some(Place {
          source,
          start,
          end,
          position,
        }) => {
          let _ = write!(out, ",{source},{start},{end},");
          let _ = match position {
            Some((line, column)) => write!(out, "{line},{column}]"),
            None => write!(out, "null,null]"),
          };
        }
      }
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
        sources.push(Source {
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
          index_of.get(&source).map(|&source| Place {
            source,
            start,
            end,
            position,
          })
        });
        Entry {
          first: line(lines[0]),
          last: line(lines[1]),
          from: mark.from,
          to: mark.to,
          kind: mark.kind,
          name: mark.name,
          place,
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
struct Source {
  package: String,
  path: String,
}

/// One part of the file: its lines, 1-based; its bytes, `from..to`; its kind and name; its place.
#[derive(Clone, Debug, PartialEq, Eq)]
pub(crate) struct Entry {
  /// The line of its first byte.
  pub(crate) first: usize,
  /// The line of its last byte.
  pub(crate) last: usize,
  /// Its first byte.
  pub(crate) from: usize,
  /// The byte after its last.
  pub(crate) to: usize,
  /// What it is.
  pub(crate) kind: PartKind,
  /// Its name.
  pub(crate) name: String,
  /// Where in the schema it came from.
  pub(crate) place: Option<Place>,
}

/// A position in the schema.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub(crate) struct Place {
  /// The index of its file among the table's sources.
  pub(crate) source: usize,
  /// Its first byte in that file.
  pub(crate) start: usize,
  /// The byte after its last.
  pub(crate) end: usize,
  /// The line and column of `start`, when the file's text was read.
  pub(crate) position: Option<(usize, usize)>,
}

#[cfg(test)]
impl SpanTable {
  /// The entries, in order.
  pub(crate) fn entries(&self) -> &[Entry] {
    &self.entries
  }
}

/// Where in the schema a part of an emitted item came from.
pub(crate) type Places<'p> = &'p dyn Fn(&Emitted, &Part) -> Location;

/// A part of a text being assembled: its bytes, `from..to`, and the schema position it came from.
pub(crate) struct Mark {
  from: usize,
  to: usize,
  kind: PartKind,
  name: String,
  at: Location,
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
