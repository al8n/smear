//! `explain`: cargo's JSON messages, each about a generated file followed by the lines of the schema
//! it comes from.

use std::{
  collections::{BTreeMap, BTreeSet},
  io::{self, BufRead, Write},
  path::{Path, PathBuf},
};

use serde::Deserialize;
use serde_json::Value;
use smear_codegen::{SpanKind, SpanPart, SpanTable};

use crate::{DONE, FAILED, UNUSABLE, table};

/// The most of a line's buffer kept for the next line.
const KEPT: usize = 1 << 16;

/// Reads cargo's messages from `input`, one JSON object a line, and writes each compiler message's
/// rendering to `err`, followed by a line for each schema position it touches in a generated file.
/// A line that is no JSON object goes to `out` as it is.
///
/// A file is found at its `file_name`, or else under `root`, and its table is read once.
///
/// Answers the exit code: 1 when a `build-finished` says the build failed or a message's level is an
/// error's, 2 when `input` could not be read, and 0 otherwise.
pub fn explain(
  input: &mut dyn BufRead,
  root: &Path,
  out: &mut dyn Write,
  err: &mut dyn Write,
) -> u8 {
  let mut run = Run {
    root,
    tables: BTreeMap::new(),
    status: DONE,
  };
  match run.read(input, out, err) {
    Ok(()) => run.status,
    Err(error) => {
      let _ = writeln!(err, "error: could not read the messages: {error}");
      UNUSABLE
    }
  }
}

/// One line of cargo's messages, as far as it is read.
#[derive(Deserialize)]
struct Message {
  /// The message as rustc writes it for a terminal.
  rendered: Option<String>,
  level: String,
  #[serde(default)]
  spans: Vec<Span>,
  #[serde(default)]
  children: Vec<Message>,
}

/// A span of a message.
#[derive(Deserialize)]
struct Span {
  file_name: String,
  byte_start: usize,
  is_primary: bool,
  expansion: Option<Box<Expansion>>,
}

/// The macro a span stands in.
#[derive(Deserialize)]
struct Expansion {
  /// Where the macro was applied.
  span: Span,
}

/// A byte a message points at.
struct Point<'m> {
  primary: bool,
  file: &'m str,
  byte: usize,
}

/// The state of one reading.
struct Run<'r> {
  root: &'r Path,
  /// Each file asked about, and its table when it has one that is believed.
  tables: BTreeMap<PathBuf, Option<SpanTable>>,
  status: u8,
}

impl Run<'_> {
  fn read(
    &mut self,
    input: &mut dyn BufRead,
    out: &mut dyn Write,
    err: &mut dyn Write,
  ) -> io::Result<()> {
    let mut line = Vec::new();
    loop {
      let start = match input.fill_buf() {
        Ok(buffered) => buffered.first().copied(),
        Err(error) if error.kind() == io::ErrorKind::Interrupted => continue,
        Err(error) => return Err(error),
      };
      match start {
        None => return Ok(()),
        // An object starts with its brace: any other line is passed through without being held.
        Some(b'{') => {
          line.clear();
          line.shrink_to(KEPT);
          input.read_until(b'\n', &mut line)?;
          self.object(&line, out, err);
        }
        Some(_) => pass(input, out)?,
      }
    }
  }

  /// Answers the line `line`, which begins an object.
  fn object(&mut self, line: &[u8], out: &mut dyn Write, err: &mut dyn Write) {
    let Ok(mut value) = serde_json::from_slice::<Value>(line) else {
      print(out, line);
      return;
    };
    match value.get("reason").and_then(Value::as_str) {
      Some("build-finished") => {
        if value.get("success").and_then(Value::as_bool) == Some(false) {
          self.status = FAILED;
        }
      }
      Some("compiler-message") => match value.get_mut("message").map(Value::take) {
        Some(message) => match Message::deserialize(message) {
          Ok(message) => self.message(&message, err),
          Err(_) => print(out, line),
        },
        None => print(out, line),
      },
      _ => {}
    }
  }

  /// Writes `message` and the schema's lines for it.
  fn message(&mut self, message: &Message, err: &mut dyn Write) {
    if message.level.starts_with("error") {
      self.status = FAILED;
    }
    let Some(rendered) = &message.rendered else {
      return;
    };
    let lines = self.lines(message, err);
    if lines.is_empty() {
      print(err, rendered.as_bytes());
      return;
    }
    // Before the blank line rustc ends a message with.
    let body = rendered.trim_end_matches('\n');
    let mut whole = format!("{body}\n");
    for line in lines {
      whole.push_str(&line);
      whole.push('\n');
    }
    if rendered.len() > body.len() + 1 {
      whole.push('\n');
    }
    print(err, whole.as_bytes());
  }

  /// The lines of the schema for `message`: one for each part its spans, and its children's, stand
  /// in, the primary ones first.
  fn lines(&mut self, message: &Message, err: &mut dyn Write) -> Vec<String> {
    let mut points = Vec::new();
    collect(message, &mut points);
    points.sort_by_key(|point| !point.primary);

    // Each part met, once, with its file.
    let mut met: Vec<(PathBuf, SpanPart)> = Vec::new();
    let mut seen = BTreeSet::new();
    for point in points {
      let Some(file) = self.load(point.file, err) else {
        continue;
      };
      let Some(Some(table)) = self.tables.get(&file) else {
        continue;
      };
      // The innermost part that holds the byte.
      let Some(part) = table.at(point.byte).last() else {
        continue;
      };
      let bytes = part.bytes();
      if part.place().is_some() && seen.insert((file.clone(), bytes.start, bytes.end)) {
        met.push((file, part.clone()));
      }
    }

    let holds = |outer: &(PathBuf, SpanPart), inner: &(PathBuf, SpanPart)| {
      let (outer_at, inner_at) = (outer.1.bytes(), inner.1.bytes());
      outer.0 == inner.0
        && outer_at != inner_at
        && outer_at.start <= inner_at.start
        && inner_at.end <= outer_at.end
    };
    met
      .iter()
      .filter(|outer| !met.iter().any(|inner| holds(outer, inner)))
      .filter_map(|(file, part)| {
        let table = self.tables.get(file)?.as_ref()?;
        described(table, part)
      })
      .collect()
  }

  /// The path the file `name` is at, its table read when it is first asked about. A table that is
  /// not believed is said once.
  fn load(&mut self, name: &str, err: &mut dyn Write) -> Option<PathBuf> {
    let as_it_is = Path::new(name);
    let path = if as_it_is.is_file() {
      as_it_is.to_path_buf()
    } else {
      self.root.join(as_it_is)
    };
    if !self.tables.contains_key(&path) {
      let table = table::beside(&path).unwrap_or_else(|problem| {
        let _ = writeln!(err, "warning: {problem}");
        None
      });
      self.tables.insert(path.clone(), table);
    }
    Some(path)
  }
}

/// Appends each byte `message` and its children point at, and, for a span in a macro, where the
/// macro was applied, outward.
fn collect<'m>(message: &'m Message, points: &mut Vec<Point<'m>>) {
  for span in &message.spans {
    let mut next = Some(span);
    while let Some(at) = next {
      points.push(Point {
        primary: span.is_primary,
        file: &at.file_name,
        byte: at.byte_start,
      });
      next = at.expansion.as_ref().map(|expansion| &expansion.span);
    }
  }
  for child in &message.children {
    collect(child, points);
  }
}

/// The line that says where `part`, of `table`, came from, or `None` when it has no place.
fn described(table: &SpanTable, part: &SpanPart) -> Option<String> {
  let place = part.place()?;
  let source = table.sources().get(place.source())?;
  // The item's name is the outermost part's.
  let item = table.at(part.bytes().start).next()?.name();
  let what = match part.kind() {
    SpanKind::Field => format!("the field `{}` of `{item}`", part.name()),
    SpanKind::Variant => format!("the variant `{}` of `{item}`", part.name()),
    SpanKind::Method => format!("the method `{}` of `{item}`", part.name()),
    _ => format!("`{}`", part.name()),
  };
  let mut line = format!("  = schema: {}", source.path());
  if let Some((number, column)) = place.position() {
    line.push_str(&format!(":{number}:{column}"));
  }
  let package = source.package();
  if table.sources().iter().any(|one| one.package() != package) {
    line.push_str(&format!(" in package `{package}`"));
  }
  line.push_str(", ");
  line.push_str(&what);
  if let Some(plugin) = part.by() {
    line.push_str(&format!(", added by the plugin `{plugin}`"));
  }
  Some(line)
}

/// Writes `bytes`. A reader that has gone is no error to report.
fn print(out: &mut dyn Write, bytes: &[u8]) {
  let _ = out.write_all(bytes).and_then(|()| out.flush());
}

/// Passes the line `input` stands at through to `out`, a buffer at a time.
fn pass(input: &mut dyn BufRead, out: &mut dyn Write) -> io::Result<()> {
  loop {
    let buffered = match input.fill_buf() {
      Ok(buffered) => buffered,
      Err(error) if error.kind() == io::ErrorKind::Interrupted => continue,
      Err(error) => return Err(error),
    };
    if buffered.is_empty() {
      return Ok(());
    }
    let newline = buffered.iter().position(|&byte| byte == b'\n');
    let taken = newline.map_or(buffered.len(), |at| at + 1);
    print(out, &buffered[..taken]);
    input.consume(taken);
    if newline.is_some() {
      return Ok(());
    }
  }
}
