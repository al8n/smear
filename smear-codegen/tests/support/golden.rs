//! The golden comparison every golden test of this crate goes through.
//!
//! Cargo builds no target from `tests/support/`: a test reaches this file with
//! `#[path = "support/golden.rs"] mod golden;`, allowing `dead_code` at the include, since each
//! reader uses part of it.
//!
//! The house rules, as `smear/tests/lossless_golden.rs` arranges them:
//!
//! - **Nothing is written without `UPDATE_GOLDEN=1`.** A missing golden is a failure, not an
//!   invitation.
//! - **An update run still fails.** With the variable set, a golden that differs or is missing is
//!   written and the check still answers `Err`, naming the file and saying to read the diff and
//!   run again without the variable. A stray `UPDATE_GOLDEN=1` in an environment cannot turn a
//!   real difference into a pass.
//! - **A failure prints the diff,** as unified hunks against the committed file.
//! - **Text is LF.** `.gitattributes` holds every checkout to it.
//!
//! The line diff is written here, with no dependency, so that a failure is readable by someone who
//! did not write the change.

use std::{fmt::Write as _, fs, io, path::Path};

/// The environment variable that blesses a golden.
pub const UPDATE_VAR: &str = "UPDATE_GOLDEN";

/// The unchanged lines a hunk keeps on each side of a change.
const CONTEXT: usize = 3;

/// Past this many cells the quadratic table of the line diff stops being free. The common head
/// and tail of the two texts are cut off first, so what is measured is the part that differs.
const TABLE_LIMIT: usize = 16_000_000;

/// Compares `produced` with the committed file at `path`.
///
/// - Without `UPDATE_GOLDEN=1`: `Ok` on a match; `Err` with unified hunks (3 lines of context) on
///   a difference; `Err` naming the file when it is missing. Nothing is written.
/// - With `UPDATE_GOLDEN=1`: on a difference or a missing file, writes the file and still returns
///   `Err`, naming it and saying to read the diff and run again without the variable. On a match,
///   `Ok`.
pub fn check(path: &Path, produced: &str) -> Result<(), String> {
  let committed = match fs::read_to_string(path) {
    Ok(text) => Some(text),
    Err(error) if error.kind() == io::ErrorKind::NotFound => None,
    Err(error) => {
      return Err(format!(
        "the golden {} could not be read: {error}",
        path.display()
      ));
    }
  };
  if committed.as_deref() == Some(produced) {
    return Ok(());
  }

  if std::env::var(UPDATE_VAR).as_deref() == Ok("1") {
    if let Some(parent) = path.parent() {
      fs::create_dir_all(parent).map_err(|error| {
        format!(
          "{UPDATE_VAR}=1: the directory of the golden {} could not be created: {error}",
          path.display()
        )
      })?;
    }
    fs::write(path, produced).map_err(|error| {
      format!(
        "{UPDATE_VAR}=1: the golden {} could not be written: {error}",
        path.display()
      )
    })?;
    return Err(format!(
      "{UPDATE_VAR}=1: wrote the golden {}.\n\
       Nothing is blessed yet. Read its diff (`git diff`), satisfy yourself that every changed \
       line is what you meant to produce, then run again WITHOUT {UPDATE_VAR} set.",
      path.display()
    ));
  }

  match committed {
    None => Err(format!(
      "the golden {} is missing, and a missing golden is a failure, not an invitation to write \
       one.\nTo create it, run with {UPDATE_VAR}=1, read the file, and run again without it.",
      path.display()
    )),
    Some(committed) => Err(format!(
      "the golden {} does not match what was produced.\n\
       If every change is intended, run with {UPDATE_VAR}=1, read the diff, and run again \
       without it.\n{}",
      path.display(),
      unified_diff(&committed, produced)
    )),
  }
}

/// What one line of the edit script does.
#[derive(Clone, Copy, PartialEq, Eq)]
enum Op {
  Keep,
  Delete,
  Insert,
}

/// The edit script that turns `old` into `new`, one line per step.
fn edit_script<'a>(old: &[&'a str], new: &[&'a str]) -> Vec<(Op, &'a str)> {
  let head = old.iter().zip(new).take_while(|(a, b)| a == b).count();
  let tail = old[head..]
    .iter()
    .rev()
    .zip(new[head..].iter().rev())
    .take_while(|(a, b)| a == b)
    .count();
  let (old_mid, new_mid) = (&old[head..old.len() - tail], &new[head..new.len() - tail]);

  let mut script: Vec<(Op, &str)> = Vec::with_capacity(old.len().max(new.len()));
  script.extend(old[..head].iter().map(|line| (Op::Keep, *line)));
  script.extend(diff_middle(old_mid, new_mid));
  script.extend(old[old.len() - tail..].iter().map(|line| (Op::Keep, *line)));
  script
}

/// The edit script of two runs of lines that share neither their first line nor their last.
fn diff_middle<'a>(old: &[&'a str], new: &[&'a str]) -> Vec<(Op, &'a str)> {
  let (n, m) = (old.len(), new.len());
  if n == 0 || m == 0 || n.saturating_mul(m) > TABLE_LIMIT {
    // Nothing to align, or too much to align: the whole run is replaced.
    return old
      .iter()
      .map(|line| (Op::Delete, *line))
      .chain(new.iter().map(|line| (Op::Insert, *line)))
      .collect();
  }

  // The longest common subsequence's lengths, filled from the back so the walk runs forwards.
  let width = m + 1;
  let mut table = vec![0u32; (n + 1) * width];
  for i in (0..n).rev() {
    for j in (0..m).rev() {
      table[i * width + j] = if old[i] == new[j] {
        table[(i + 1) * width + j + 1] + 1
      } else {
        table[(i + 1) * width + j].max(table[i * width + j + 1])
      };
    }
  }

  let mut script = Vec::with_capacity(n + m);
  let (mut i, mut j) = (0, 0);
  while i < n && j < m {
    if old[i] == new[j] {
      script.push((Op::Keep, old[i]));
      i += 1;
      j += 1;
    } else if table[(i + 1) * width + j] >= table[i * width + j + 1] {
      script.push((Op::Delete, old[i]));
      i += 1;
    } else {
      script.push((Op::Insert, new[j]));
      j += 1;
    }
  }
  script.extend(old[i..].iter().map(|line| (Op::Delete, *line)));
  script.extend(new[j..].iter().map(|line| (Op::Insert, *line)));
  script
}

/// `committed` against `produced`, as unified hunks with [`CONTEXT`] lines of context.
fn unified_diff(committed: &str, produced: &str) -> String {
  let old: Vec<&str> = committed.lines().collect();
  let new: Vec<&str> = produced.lines().collect();
  let script = edit_script(&old, &new);

  let changed: Vec<usize> = script
    .iter()
    .enumerate()
    .filter(|(_, (op, _))| *op != Op::Keep)
    .map(|(index, _)| index)
    .collect();
  if changed.is_empty() {
    return "(no line differs: the two texts differ only in line endings or the final newline)\n"
      .to_string();
  }

  // How many lines of each side come before each step: the numbers a hunk's header carries.
  let mut old_before = Vec::with_capacity(script.len() + 1);
  let mut new_before = Vec::with_capacity(script.len() + 1);
  let (mut old_seen, mut new_seen) = (0usize, 0usize);
  for (op, _) in &script {
    old_before.push(old_seen);
    new_before.push(new_seen);
    if *op != Op::Insert {
      old_seen += 1;
    }
    if *op != Op::Delete {
      new_seen += 1;
    }
  }
  old_before.push(old_seen);
  new_before.push(new_seen);

  let mut out = String::from("--- committed\n+++ produced\n");
  let mut group = 0;
  while group < changed.len() {
    // Changes with no more than two contexts of unchanged lines between them share a hunk.
    let mut last = group;
    while last + 1 < changed.len() && changed[last + 1] - changed[last] <= 2 * CONTEXT + 1 {
      last += 1;
    }
    let from = changed[group].saturating_sub(CONTEXT);
    let to = (changed[last] + CONTEXT + 1).min(script.len());

    let old_count = old_before[to] - old_before[from];
    let new_count = new_before[to] - new_before[from];
    // An empty side names the line before it, as `diff -u` does.
    let old_start = old_before[from] + usize::from(old_count > 0);
    let new_start = new_before[from] + usize::from(new_count > 0);
    let _ = writeln!(
      out,
      "@@ -{old_start},{old_count} +{new_start},{new_count} @@"
    );
    for (op, line) in &script[from..to] {
      let marker = match op {
        Op::Keep => ' ',
        Op::Delete => '-',
        Op::Insert => '+',
      };
      let _ = writeln!(out, "{marker}{line}");
    }
    group = last + 1;
  }
  out
}
