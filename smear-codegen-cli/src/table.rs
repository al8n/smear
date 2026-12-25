//! Span tables read back from their JSON, and believed only when they are of the file they stand
//! beside.

use std::{
  fmt, fs, io,
  path::{Path, PathBuf},
};

use serde::Deserialize;
use serde_json::Value;
use smear_codegen::{SpanKind, SpanPart, SpanPlace, SpanSource, SpanTable, build};

/// Why a table that stands beside a file is not believed.
#[derive(Debug)]
pub enum Problem {
  /// The table, or its file, could not be read, or the table is not one.
  Unreadable(PathBuf, String),
  /// The table is not of the file's text.
  NotOf {
    /// The table.
    table: PathBuf,
    /// The file.
    file: PathBuf,
  },
  /// The file is the table's but for its line endings, which a checkout changed.
  LineEndings(PathBuf),
}

impl fmt::Display for Problem {
  fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
    match self {
      Self::Unreadable(path, why) => write!(f, "`{}` could not be read: {why}", path.display()),
      Self::NotOf { table, file } => write!(
        f,
        "`{}` is not of `{}`: build again",
        table.display(),
        file.display()
      ),
      Self::LineEndings(file) => write!(
        f,
        "`{}` has other line endings than it was written with: give it `text eol=lf` in \
         `.gitattributes`",
        file.display()
      ),
    }
  }
}

impl std::error::Error for Problem {}

/// The span table of `file`, when one stands beside it ([`build::table_beside`]) and is of the text
/// `file` holds now; `None` when none stands there.
///
/// # Errors
///
/// [`Problem`], when a table stands there that is not believed.
pub fn beside(file: &Path) -> Result<Option<SpanTable>, Problem> {
  let at = build::table_beside(file);
  let json = match fs::read(&at) {
    Ok(json) => json,
    Err(error) if error.kind() == io::ErrorKind::NotFound => return Ok(None),
    Err(error) => return Err(Problem::Unreadable(at, error.to_string())),
  };
  let table = match parse(&json) {
    Ok(table) => table,
    Err(why) => return Err(Problem::Unreadable(at, why)),
  };
  let text = fs::read_to_string(file)
    .map_err(|error| Problem::Unreadable(file.to_path_buf(), error.to_string()))?;
  if table.is_of(&text) {
    Ok(Some(table))
  } else if table.is_of(&text.replace("\r\n", "\n")) {
    Err(Problem::LineEndings(file.to_path_buf()))
  } else {
    Err(Problem::NotOf {
      table: at,
      file: file.to_path_buf(),
    })
  }
}

/// The table as its JSON writes it: the columns are found by their names, so a later writer may add
/// one.
#[derive(Deserialize)]
struct Raw {
  file: RawFile,
  sources: Vec<RawSource>,
  columns: Vec<String>,
  spans: Vec<Vec<Value>>,
}

/// The file a table is of.
#[derive(Deserialize)]
struct RawFile {
  bytes: usize,
  fnv1a64: String,
}

/// A file of the schema.
#[derive(Deserialize)]
struct RawSource {
  package: String,
  path: String,
}

/// Where each column of a row stands.
struct Columns {
  first: usize,
  last: usize,
  from: usize,
  to: usize,
  kind: usize,
  name: usize,
  source: usize,
  start: usize,
  end: usize,
  line: usize,
  column: usize,
  /// The plugin that added a part, which a table need not say.
  by: Option<usize>,
}

impl Columns {
  fn read(names: &[String]) -> Result<Self, String> {
    let find = |wanted: &str| names.iter().position(|name| name == wanted);
    let needed = |wanted: &str| find(wanted).ok_or_else(|| format!("it has no column `{wanted}`"));
    Ok(Self {
      first: needed("first")?,
      last: needed("last")?,
      from: needed("from")?,
      to: needed("to")?,
      kind: needed("kind")?,
      name: needed("name")?,
      source: needed("source")?,
      start: needed("start")?,
      end: needed("end")?,
      line: needed("line")?,
      column: needed("column")?,
      by: find("by"),
    })
  }

  /// The part `row` holds, whose place is one of `sources` files.
  fn part(&self, row: &[Value], sources: usize) -> Result<SpanPart, String> {
    let value = |at: usize| row.get(at).unwrap_or(&Value::Null);
    let number = |at: usize| {
      value(at)
        .as_u64()
        .and_then(|number| usize::try_from(number).ok())
    };
    let needed = |at: usize| number(at).ok_or_else(|| String::from("a row lacks a number"));
    let text = |at: usize| value(at).as_str();
    let kind = match text(self.kind) {
      Some("item") => SpanKind::Item,
      Some("field") => SpanKind::Field,
      Some("variant") => SpanKind::Variant,
      Some("method") => SpanKind::Method,
      _ => return Err(String::from("a row has no kind it knows")),
    };
    let name = text(self.name).ok_or_else(|| String::from("a row lacks its name"))?;
    let place = match number(self.source) {
      None => None,
      Some(source) if source < sources => Some(SpanPlace::new(
        source,
        needed(self.start)?..needed(self.end)?,
        number(self.line).zip(number(self.column)),
      )),
      Some(_) => return Err(String::from("a row names a file the table does not list")),
    };
    let part = SpanPart::new(
      (needed(self.first)?, needed(self.last)?),
      needed(self.from)?..needed(self.to)?,
      kind,
      name,
      place,
    );
    Ok(match self.by.and_then(text) {
      Some(plugin) => part.with_by(plugin),
      None => part,
    })
  }
}

/// The table `json` holds, or why it holds none.
fn parse(json: &[u8]) -> Result<SpanTable, String> {
  let value: Value = serde_json::from_slice(json).map_err(|error| error.to_string())?;
  match value.get("version").and_then(Value::as_u64) {
    Some(1) => {}
    Some(version) => return Err(format!("it is of version {version}, which is not read")),
    None => return Err(String::from("it states no version")),
  }
  let raw = Raw::deserialize(value).map_err(|error| error.to_string())?;
  let hash = u64::from_str_radix(&raw.file.fnv1a64, 16).map_err(|error| error.to_string())?;
  let columns = Columns::read(&raw.columns)?;
  let sources: Vec<SpanSource> = raw
    .sources
    .into_iter()
    .map(|source| SpanSource::new(source.package, source.path))
    .collect();
  let parts = raw
    .spans
    .iter()
    .map(|row| columns.part(row, sources.len()))
    .collect::<Result<Vec<_>, _>>()?;
  Ok(SpanTable::from_parts(raw.file.bytes, hash, sources, parts))
}
