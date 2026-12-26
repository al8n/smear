//! The `smear-codegen` command: what a manifest names, written or checked, and rustc's errors in
//! what was written, explained by the schema. See the crate's README.
//!
//! It runs the base generator of [`smear_codegen`], through [`smear_codegen::build`] as a build
//! script does, and so writes what one with the same options writes.

use std::{
  collections::BTreeMap,
  fs,
  io::{self, Write},
  path::{Component, Path, PathBuf},
};

use smear_codegen::{
  Base,
  build::{self, Directory, Schema},
};

use self::manifest::Manifest;

pub use explain::explain;

mod explain;
mod manifest;
pub mod table;

/// The name of the manifest the command reads when it is given none.
pub const MANIFEST: &str = "smear-codegen.toml";

/// Everything was written, or is up to date.
const DONE: u8 = 0;
/// A schema has an error, or `check` found a stale file.
const FAILED: u8 = 1;
/// The manifest, or a file, could not be read or written. It wins over [`FAILED`].
const UNUSABLE: u8 = 2;

/// What to do with each output.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub enum Command {
  /// Write each file that differs from what is generated.
  Generate,
  /// Write nothing, and fail when a file differs.
  Check,
}

/// Runs `command` over the manifest at `manifest`, writing what it says to `out` and what is wrong
/// to `err`, and answers the exit code: 0 when everything was written or is up to date, 1 when a
/// schema has an error or `check` found a stale file, 2 when the manifest or a file could not be
/// read or written.
pub fn run(command: Command, manifest: &Path, out: &mut dyn Write, err: &mut dyn Write) -> u8 {
  let text = match fs::read_to_string(manifest) {
    Ok(text) => text,
    Err(error) => {
      let _ = writeln!(
        err,
        "error: could not read the manifest {}: {error}",
        manifest.display()
      );
      return UNUSABLE;
    }
  };
  let read = match manifest::read(&text) {
    Ok(read) => read,
    Err(mistakes) => {
      for mistake in mistakes {
        let _ = writeln!(err, "error: {}:{mistake}", manifest.display());
      }
      return UNUSABLE;
    }
  };
  let base = manifest.parent().unwrap_or_else(|| Path::new(""));
  let mut status = DONE;

  // Each package an output reaches, read once, and all before anything is written: an output may
  // not be a file that a package reads.
  let mut directories: Vec<Option<Directory>> = read.packages.iter().map(|_| None).collect();
  let mut unread = vec![false; read.packages.len()];
  let roots = read
    .outputs
    .iter()
    .map(|output| output.root)
    .chain(read.graphql.iter().map(|graphql| graphql.root));
  for root in roots {
    for index in read.reached(root) {
      if directories[index].is_some() || unread[index] {
        continue;
      }
      let package = &read.packages[index];
      match Directory::read(
        &package.name,
        base.join(&package.dir),
        package.layout,
        package.tier,
      ) {
        Ok(directory) => {
          directories[index] = Some(directory.with_dependencies(&package.declares));
        }
        Err(error) => {
          let _ = writeln!(err, "error: the package `{}`: {error}", package.name);
          unread[index] = true;
          status = UNUSABLE;
        }
      }
    }
  }

  let clashes = clashes(&read, manifest, base, &directories);
  if !clashes.is_empty() {
    for clash in clashes {
      let _ = writeln!(err, "error: {}: {clash}", manifest.display());
    }
    return UNUSABLE;
  }
  // A reached directory that could not be read leaves its files unknown to the clash check, so
  // publish nothing.
  if status == UNUSABLE {
    return UNUSABLE;
  }

  for output in &read.outputs {
    let reached = read.reached(output.root);
    let packages: Option<Vec<_>> = reached
      .iter()
      .map(|&index| directories[index].as_ref().map(Directory::package))
      .collect();
    // One that could not be read was reported.
    let Some(packages) = packages else {
      continue;
    };
    let [root, dependencies @ ..] = packages.as_slice() else {
      continue;
    };
    let generator = Base::new(output.options.clone());
    let schema = Schema::new(&generator, root, dependencies);
    let file = Path::new(&output.file);
    let prepared = match build::prepare(&schema, &read.limits, &read.analysis, file) {
      Ok(prepared) => prepared,
      Err(failed) => {
        let _ = writeln!(err, "{failed}");
        status = status.max(if failed.io_error().is_some() {
          UNUSABLE
        } else {
          FAILED
        });
        continue;
      }
    };
    let _ = write!(err, "{}", prepared.warnings());

    let rust = Written {
      shown: output.file.clone(),
      text: prepared.file(),
      lines: true,
    };
    let table = prepared.spans().map(|text| Written {
      shown: table_as_written(&output.file),
      text,
      lines: false,
    });
    for written in [Some(rust), table].into_iter().flatten() {
      status = status.max(written.settle(command, base, out, err));
    }
  }

  for graphql in &read.graphql {
    let reached = read.reached(graphql.root);
    let packages: Option<Vec<_>> = reached
      .iter()
      .map(|&index| directories[index].as_ref().map(Directory::package))
      .collect();
    // One that could not be read was reported.
    let Some(packages) = packages else {
      continue;
    };
    let [root, dependencies @ ..] = packages.as_slice() else {
      continue;
    };
    let generator = Base::new(graphql.options.clone());
    let schema = Schema::new(&generator, root, dependencies);
    let prepared =
      match build::prepare_graphql(&schema, &read.limits, &read.analysis, &graphql.lowering) {
        Ok(prepared) => prepared,
        Err(failed) => {
          let _ = writeln!(err, "{failed}");
          status = status.max(if failed.io_error().is_some() {
            UNUSABLE
          } else {
            FAILED
          });
          continue;
        }
      };
    let _ = write!(err, "{}", prepared.warnings());

    let written = Written {
      shown: graphql.file.clone(),
      text: prepared.sdl(),
      lines: true,
    };
    status = status.max(written.settle(command, base, out, err));
  }
  status
}

/// One file of an output, as it is generated.
struct Written<'t> {
  /// Its path as the manifest writes it.
  shown: String,
  text: &'t str,
  /// Whether a difference is told by its first line: a table's is not.
  lines: bool,
}

impl Written<'_> {
  /// Writes the file under `base` when it differs, or, for `check`, says that it does; and answers
  /// the exit code. Two texts that differ in their line endings alone are equal, since a checkout
  /// may turn `\n` into `\r\n`.
  fn settle(&self, command: Command, base: &Path, out: &mut dyn Write, err: &mut dyn Write) -> u8 {
    let path = base.join(&self.shown);
    let shown = &self.shown;
    let current = match fs::read(&path) {
      Ok(bytes) => Some(bytes),
      Err(error) if error.kind() == io::ErrorKind::NotFound => None,
      Err(error) => {
        let _ = writeln!(err, "error: could not read {shown}: {error}");
        return UNUSABLE;
      }
    };
    let wanted = unix_lines(self.text.as_bytes());
    let found = current.as_deref().map(unix_lines);
    let same = found.as_ref() == Some(&wanted);
    match command {
      Command::Generate if same => {
        let _ = writeln!(out, "{shown} is up to date");
        DONE
      }
      Command::Generate => {
        let directory = path.parent().filter(|one| !one.as_os_str().is_empty());
        if directory.is_some_and(|one| !one.is_dir()) {
          let _ = writeln!(err, "error: the directory of {shown} does not exist");
          return UNUSABLE;
        }
        match build::write_file(&path, self.text.as_bytes()) {
          Ok(()) => {
            let _ = writeln!(out, "wrote {shown}");
            DONE
          }
          Err(error) => {
            let _ = writeln!(err, "error: {shown} could not be written: {error}");
            UNUSABLE
          }
        }
      }
      Command::Check if same => DONE,
      Command::Check => {
        let _ = writeln!(err, "{shown} is stale: run smear-codegen generate");
        if self.lines
          && let Some(found) = found
        {
          let (line, text) = first_difference(&found, &wanted);
          let _ = writeln!(
            err,
            "  first difference at line {line}, which would be: {text}"
          );
        }
        FAILED
      }
    }
  }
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

/// The number of the first line of `wanted` that `found` does not have there, and the line:
/// `wanted`'s, or nothing when it ends before `found` does. The two differ.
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

/// [`build::table_beside`] of `file`, written as `file` is: a path a program joins takes the
/// platform's separator, and a message shows what the manifest says.
fn table_as_written(file: &str) -> String {
  let path = Path::new(file);
  let table = build::table_beside(path);
  let directory = path
    .file_name()
    .and_then(|name| name.to_str())
    .and_then(|name| file.strip_suffix(name));
  match (directory, table.file_name().and_then(|name| name.to_str())) {
    (Some(directory), Some(name)) => format!("{directory}{name}"),
    _ => table.display().to_string(),
  }
}

/// What stops `generate` from writing over a schema, or over another output: two outputs of one
/// file (an output's span table and any `[[graphql]]` output counted), and an output that is the
/// manifest or a file a package reads.
fn clashes(
  read: &Manifest,
  manifest: &Path,
  base: &Path,
  directories: &[Option<Directory>],
) -> Vec<String> {
  let mut taken: BTreeMap<PathBuf, String> = BTreeMap::new();
  taken.insert(identity(manifest), String::from("the manifest"));
  for (package, directory) in read.packages.iter().zip(directories) {
    for watched in directory.iter().flat_map(|directory| directory.watched()) {
      let what = format!("a file that the package `{}` reads", package.name);
      taken.insert(identity(watched), what);
    }
  }
  let mut clashes = Vec::new();
  for output in &read.outputs {
    let table = output
      .options
      .span_table()
      .then(|| table_as_written(&output.file));
    for path in [Some(output.file.clone()), table].into_iter().flatten() {
      let what = format!("the output `{}`", output.file);
      if let Some(other) = taken.insert(identity(&base.join(&path)), what) {
        clashes.push(format!(
          "the output `{}` would write {path}, which is {other}",
          output.file
        ));
      }
    }
  }
  for graphql in &read.graphql {
    let path = &graphql.file;
    let what = format!("the graphql output `{path}`");
    if let Some(other) = taken.insert(identity(&base.join(path)), what) {
      clashes.push(format!(
        "the graphql output `{path}` would write {path}, which is {other}"
      ));
    }
  }
  clashes
}

/// The one name of the file at `path`, whether it is there or not.
fn identity(path: &Path) -> PathBuf {
  if let Ok(real) = fs::canonicalize(path) {
    return real;
  }
  let parent = path
    .parent()
    .filter(|parent| !parent.as_os_str().is_empty())
    .unwrap_or_else(|| Path::new("."));
  match (fs::canonicalize(parent), path.file_name()) {
    (Ok(parent), Some(name)) => parent.join(name),
    // Neither is there: the path with its `.` and `..` read off it.
    _ => {
      let mut out = PathBuf::new();
      for component in path.components() {
        match component {
          Component::CurDir => {}
          Component::ParentDir if out.file_name().is_some() => {
            out.pop();
          }
          other => out.push(other),
        }
      }
      out
    }
  }
}
