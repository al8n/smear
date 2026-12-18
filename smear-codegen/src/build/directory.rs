//! `Directory`: a package read from a directory of `.graphqlx` and `.graphql` files.

use std::{
  fmt, fs,
  io::{self, Write},
  path::{Path, PathBuf},
};

use smear_compiler::graphqlx::{Layout, Package, SourceFile, Tier};

/// A package read from a directory: its name, layout and tier, the declared dependencies, and the
/// owned texts of its files.
///
/// [`read`](Self::read) walks the directory with an explicit stack and reads each file whose name
/// ends in `.graphqlx` or `.graphql`. It skips every entry whose name starts with `.` and every
/// symlinked directory, and it reads a symlink to a file. A file's path is relative to the
/// directory and joined with `/` on every platform, and the files are sorted by that path, so the
/// package does not depend on the platform or on the order the file system lists.
#[derive(Clone, Debug)]
pub struct Directory {
  name: String,
  layout: Layout,
  tier: Tier,
  dependencies: Vec<String>,
  /// Each file's path in the package and its text, sorted by path.
  files: Vec<(String, String)>,
  /// The directory, each directory under it, and each file read.
  watched: Vec<PathBuf>,
}

impl Directory {
  /// Reads the package `name` from `dir`.
  ///
  /// # Errors
  ///
  /// An I/O error of the directory or of a file, of the kind the operating system gave, whose
  /// message names what was being done and the path: listing a directory, reading an entry's
  /// metadata, following a symlink, or reading a file; or one of kind
  /// [`InvalidData`](io::ErrorKind::InvalidData), naming the path, for a file whose path or text
  /// is not UTF-8.
  pub fn read(name: &str, dir: impl AsRef<Path>, layout: Layout, tier: Tier) -> io::Result<Self> {
    let dir = dir.as_ref();
    let mut directories: Vec<PathBuf> = vec![dir.to_path_buf()];
    let mut files: Vec<(String, String, PathBuf)> = Vec::new();
    let mut stack: Vec<PathBuf> = vec![dir.to_path_buf()];
    while let Some(current) = stack.pop() {
      let listing =
        fs::read_dir(&current).map_err(|error| failed("list the directory", &current, error))?;
      for entry in listing {
        let entry = entry.map_err(|error| failed("list the directory", &current, error))?;
        if entry.file_name().to_string_lossy().starts_with('.') {
          continue;
        }
        let path = entry.path();
        let mut kind = fs::symlink_metadata(&path)
          .map_err(|error| failed("read the metadata of", &path, error))?;
        if kind.is_symlink() {
          kind = fs::metadata(&path).map_err(|error| failed("follow the symlink", &path, error))?;
          if kind.is_dir() {
            // A symlinked directory is not followed.
            continue;
          }
        }
        if kind.is_dir() {
          directories.push(path.clone());
          stack.push(path);
        } else if kind.is_file() && is_schema(&path) {
          let relative = relative(dir, &path)?;
          let bytes = fs::read(&path).map_err(|error| failed("read the file", &path, error))?;
          let text = String::from_utf8(bytes)
            .map_err(|_| invalid(format!("the file {} is not UTF-8", path.display())))?;
          files.push((relative, text, path));
        }
      }
    }
    files.sort_by(|a, b| a.0.cmp(&b.0));
    directories.sort();
    let mut watched = directories;
    watched.extend(files.iter().map(|(_, _, path)| path.clone()));
    Ok(Self {
      name: name.to_owned(),
      layout,
      tier,
      dependencies: Vec::new(),
      files: files
        .into_iter()
        .map(|(relative, text, _)| (relative, text))
        .collect(),
      watched,
    })
  }

  /// The same package, declaring `names` as its dependencies.
  #[must_use]
  pub fn with_dependencies<I, S>(mut self, names: I) -> Self
  where
    I: IntoIterator<Item = S>,
    S: AsRef<str>,
  {
    self.dependencies = names
      .into_iter()
      .map(|name| name.as_ref().to_owned())
      .collect();
    self
  }

  /// The smear package, borrowing the texts.
  pub fn package(&self) -> Package<&str> {
    Package::new(&self.name, self.layout, self.tier)
      .with_files(
        self
          .files
          .iter()
          .map(|(path, text)| SourceFile::new(path, text.as_str())),
      )
      .with_dependencies(&self.dependencies)
  }

  /// The paths cargo watches: the directory, each directory under it that was read, and each file
  /// read.
  #[inline]
  pub fn watched(&self) -> &[PathBuf] {
    &self.watched
  }

  /// Prints one `cargo:rerun-if-changed=<path>` line for each [`watched`](Self::watched) path, to
  /// stdout, where cargo reads a build script's directives, once every path is checked: no line is
  /// printed when one path cannot be.
  ///
  /// # Errors
  ///
  /// An error of kind [`InvalidData`](io::ErrorKind::InvalidData), naming the path, for a watched
  /// path that no line carries as cargo reads it back: one that is not UTF-8, since cargo skips a
  /// line that is not; one that holds a line break, which ends cargo's line or a terminal's; or one
  /// that ends in whitespace, which cargo trims off a directive's value. Otherwise, the I/O error
  /// of a write to stdout, of the kind the operating system gave, whose message says that the
  /// lines could not be written there. It never panics.
  pub fn rerun_if_changed(&self) -> io::Result<()> {
    self.write_rerun_lines(&mut io::stdout())
  }

  /// Writes the lines [`rerun_if_changed`](Self::rerun_if_changed) prints to `out`, which is
  /// stdout's place, once every path is checked.
  pub(crate) fn write_rerun_lines(&self, out: &mut dyn Write) -> io::Result<()> {
    let lines = self.rerun_lines()?;
    let wrote = |error| {
      failed(
        "write `cargo:rerun-if-changed` lines to",
        Path::new("stdout"),
        error,
      )
    };
    for line in lines {
      writeln!(out, "{line}").map_err(wrote)?;
    }
    out.flush().map_err(wrote)
  }

  /// The lines [`rerun_if_changed`](Self::rerun_if_changed) prints, or the error of the first path
  /// no line carries.
  pub(crate) fn rerun_lines(&self) -> io::Result<Vec<String>> {
    self.watched.iter().map(|path| rerun_line(path)).collect()
  }
}

/// The `cargo:rerun-if-changed` line that carries `path`, as cargo reads it back: cargo splits a
/// build script's output at each line feed, skips a line that is not UTF-8, and trims the
/// whitespace off the end of a directive's value. A path that is not UTF-8, that holds a line
/// break, a line feed, a carriage return, a vertical tab, a form feed, U+0085, U+2028 or U+2029,
/// or that ends in whitespace, is an error of kind [`InvalidData`](io::ErrorKind::InvalidData)
/// that names it, written with its escapes.
pub(super) fn rerun_line(path: &Path) -> io::Result<String> {
  let refused = |why: &str| {
    invalid(format!(
      "the watched path {path:?} {why}, so no `cargo:rerun-if-changed` line carries it"
    ))
  };
  let text = path.to_str().ok_or_else(|| refused("is not UTF-8"))?;
  if text.contains([
    '\n', '\r', '\u{0B}', '\u{0C}', '\u{85}', '\u{2028}', '\u{2029}',
  ]) {
    return Err(refused("holds a line break"));
  }
  if text.ends_with(char::is_whitespace) {
    return Err(refused("ends in whitespace, which cargo trims off"));
  }
  Ok(format!("cargo:rerun-if-changed={text}"))
}

/// Whether `path` names a schema file: it ends in `.graphqlx` or `.graphql`.
fn is_schema(path: &Path) -> bool {
  matches!(
    path.extension().and_then(|extension| extension.to_str()),
    Some("graphqlx" | "graphql")
  )
}

/// `path` relative to `dir`, each component joined with `/`.
fn relative(dir: &Path, path: &Path) -> io::Result<String> {
  let rest = path.strip_prefix(dir).map_err(|_| {
    invalid(format!(
      "the file {} is outside its directory",
      path.display()
    ))
  })?;
  let mut out = String::new();
  for component in rest.components() {
    let part = component
      .as_os_str()
      .to_str()
      .ok_or_else(|| invalid(format!("the path {} is not UTF-8", path.display())))?;
    if !out.is_empty() {
      out.push('/');
    }
    out.push_str(part);
  }
  Ok(out)
}

fn invalid(message: String) -> io::Error {
  io::Error::new(io::ErrorKind::InvalidData, message)
}

/// `error`, which `operation` on `path` failed with, as an error of the same kind that names both,
/// and whose source is `error`.
pub(super) fn failed(operation: &'static str, path: &Path, error: io::Error) -> io::Error {
  io::Error::new(
    error.kind(),
    Failure {
      operation,
      path: path.to_path_buf(),
      error,
    },
  )
}

/// An I/O error, with what was being done and the path it was done to.
#[derive(Debug)]
struct Failure {
  operation: &'static str,
  path: PathBuf,
  error: io::Error,
}

impl fmt::Display for Failure {
  fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
    write!(
      f,
      "could not {} {}: {}",
      self.operation,
      self.path.display(),
      self.error
    )
  }
}

impl core::error::Error for Failure {
  fn source(&self) -> Option<&(dyn core::error::Error + 'static)> {
    Some(&self.error)
  }
}
