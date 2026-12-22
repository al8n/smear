//! Fails a build when a public entry takes source text at a concrete type, or when a public error
//! type does not answer the diagnostic contract.
//!
//! `smear` ships four source-representation integrations so a consumer can pick one. §3, syntactic
//! §5 and §6/§7 honour that with `S: AsRef<[u8]>`. Nothing fails when a new public entry spells the
//! same parameter `&str` instead: it compiles, it passes every test, it reads naturally, and the
//! narrowing is discovered by a consumer at a call site. That is al8n/smear#122, and this is the
//! mechanism it asks for.
//!
//! The [`diagnose`] census is al8n/smear#126's D1–D4, and it is here rather than in a tool of its
//! own because it is the same defect one level up and needs the same three things: the crate's
//! public surface derived from the code, a table of recorded exceptions each carrying an argument,
//! and a selftest that makes every branch of the verdict fire.
//!
//! Run from the repository root:
//!
//! ```text
//! cargo run -p source-census --                # both censuses, exit 1 on an unexplained finding
//! cargo run -p source-census -- --selftest     # prove every branch of both verdicts can fail
//! cargo run -p source-census -- --verbose      # also list what costs nothing
//! cargo run -p source-census -- --no-probe     # skip D2's `cargo check`; fails, loudly, on purpose
//! ```
//!
//! The [`roots`] census is smear PR #189's, and it is here for the third time for the same three
//! reasons: it needs the source parsed rather than grepped, a declared table whose every row is an
//! argument, and a selftest that makes the verdict fire. Its subject is one sentence in
//! `smear-parser/src/lossless/depth.rs` that three consecutive sweeps wrote wrong.
//!
//! Nine modules carry the design and each states its own reasoning:
//!
//! * [`surface`] — which entries a consumer can reach, derived from the code rather than listed.
//! * [`rule`] — what counts as a parameter carrying source text, which is the whole judgement.
//! * [`exempt`] — the recorded narrowings, and what makes an unexplained one fail.
//! * [`diagnose`] — the diagnostic contract's four checks and what each of them derives.
//! * [`diagnose::probe`] — why D2 hands the trait question to `rustc` instead of answering it.
//! * [`diagnose::exempt`] — the types recorded as outside the contract, and their arguments.
//! * [`roots`] — who calls the functions that judge, mint and spend a document root's verdict.
//! * [`hold`] — the source rules that the soundness of `graphql-proto`'s owned holder rests on.
//! * [`binding`] — who names what `graphql-http-proto`'s principal binding is made of.
//!
//! # What makes this gate non-vacuous
//!
//! `ci/miri_scope.py` fails a Miri cell when the interpreted set is not what the scripts claim.
//! The same idea applies here in three places:
//!
//! * `--selftest` runs both verdicts against synthetic crates and requires every branch to fire.
//! * An exemption that matches nothing is a failure, so both tables are live canaries: if the
//!   reader ever stops finding the surface — a moved file, a `mod` shape it cannot walk — the
//!   tables go stale in the same instant and the run goes red, rather than reporting a clean crate.
//! * A run that reads zero public entries, zero parameters, zero error types, zero accessor
//!   matches or zero inventories fails outright, and so does a D2 probe with nothing in it.
//! * [`roots`] fails on a source file it cannot parse, on a tree with fewer files than it was
//!   written against, and on an occurrence of a watched name it cannot classify — a caller set is
//!   a claim about absence, and absence is only evidence once the instrument has been shown to
//!   find things.

mod binding;
mod census;
mod diagnose;
mod exempt;
mod hold;
mod roots;
mod rule;
mod selftest;
mod surface;

#[cfg(test)]
mod tests;

use std::{
  path::{Path, PathBuf},
  process::ExitCode,
};

use census::{Report, Verdict};
use rule::Cost;

/// Every crate root the default run reads, each mounted at the path a consumer of the umbrella
/// writes for it.
///
/// One row per root the umbrella mounts, and the mount name is the umbrella's spelling rather than
/// the member's own crate name — `smear::lexer`, not `smear_lexer`. `smear-compiler` is three rows,
/// because the umbrella mounts three of its modules at three paths: its `schema` and `graphql`
/// modules, whose roots are `mod.rs` files, and its `graphqlx` module. The census's question is
/// "what can a dependent reach", a dependent reaches all of this through `smear`, and both
/// exemption tables and D2's generated probe are written in that vocabulary.
///
/// NOT DERIVED, because the mount name cannot be: `smear-lexer` is published by the umbrella as
/// `lexer`, and only the umbrella's `lib.rs` knows that. What IS derived is the table's
/// COMPLETENESS — `ci/feature_reachability.py` reads this const out of this file and fails when a
/// publishable workspace member is missing from it, so a member added and not mounted here is a
/// red gate rather than a surface the census quietly stops reading. Miri losing the lexer, and
/// this census going blind, were both that defect; the check exists so neither recurs by growth.
const DEFAULT_ROOTS: &[(&str, &str)] = &[
  ("smear/src/lib.rs", "smear"),
  ("smear-lexer/src/lib.rs", "smear::lexer"),
  ("smear-parser/src/lib.rs", "smear::parser"),
  (
    "smear-compiler/src/schema/mod.rs",
    "smear::validator::schema",
  ),
  ("smear-compiler/src/graphql/mod.rs", "smear::validator"),
  ("graphql-proto/src/lib.rs", "smear::proto"),
  (
    "smear-compiler/src/graphqlx/mod.rs",
    "smear::analysis::graphqlx",
  ),
];

fn main() -> ExitCode {
  // Roots and names are collected as parallel lists so both flags stay repeatable and pair by
  // position. Passing either one replaces the default table wholesale rather than adding to it:
  // `--crate-root` exists so this tool can be pointed at a crate that is not this workspace's,
  // and a default that leaked into such a run would read files that are not there.
  let mut roots: Vec<PathBuf> = Vec::new();
  let mut crate_names: Vec<String> = Vec::new();
  let mut verbose = false;
  let mut run_selftest = false;
  let mut probe = true;
  let mut probe_dir: Option<PathBuf> = None;
  let mut jobs: Option<usize> = None;

  let mut args = std::env::args().skip(1);
  while let Some(arg) = args.next() {
    match arg.as_str() {
      "--selftest" => run_selftest = true,
      "--verbose" => verbose = true,
      "--no-probe" => probe = false,
      "--crate-root" => match args.next() {
        Some(value) => roots.push(PathBuf::from(value)),
        None => return fail("--crate-root needs a path to a crate's lib.rs"),
      },
      "--crate-name" => match args.next() {
        Some(value) => crate_names.push(value),
        None => return fail("--crate-name needs a name"),
      },
      "--probe-dir" => match args.next() {
        Some(value) => probe_dir = Some(PathBuf::from(value)),
        None => return fail("--probe-dir needs a path"),
      },
      "--jobs" | "-j" => match args.next().map(|value| value.parse()) {
        Some(Ok(value)) => jobs = Some(value),
        _ => return fail("--jobs needs a number, which is passed to D2's `cargo check`"),
      },
      "--help" | "-h" => {
        println!(
          "source-census [--crate-root LIB_RS --crate-name NAME]... \
           [--verbose] [--selftest] [--no-probe] [--probe-dir DIR] [--jobs N]"
        );
        println!("default roots:");
        for (root, name) in DEFAULT_ROOTS {
          println!("  {root} as {name}");
        }
        return ExitCode::SUCCESS;
      }
      other => return fail(&format!("unknown argument {other:?}")),
    }
  }

  if run_selftest {
    return selftests();
  }

  let defaulted = roots.is_empty() && crate_names.is_empty();
  if defaulted {
    for (root, name) in DEFAULT_ROOTS {
      roots.push(PathBuf::from(root));
      crate_names.push((*name).to_string());
    }
  }
  if roots.len() != crate_names.len() {
    return fail(&format!(
      "{} --crate-root and {} --crate-name: they pair by position, so there must be one of each",
      roots.len(),
      crate_names.len()
    ));
  }

  // A gate that only works from one directory is a gate someone runs from the wrong one and
  // reads the error as noise. The default paths are tried against the working directory first and
  // then against this crate's own location, which is fixed relative to the repository.
  for root in &mut roots {
    if !root.is_file() && defaulted {
      let beside = PathBuf::from(env!("CARGO_MANIFEST_DIR"))
        .join("..")
        .join("..")
        .join(&*root);
      if beside.is_file() {
        *root = beside;
      }
    }
    if !root.is_file() {
      return fail(&format!(
        "no such crate root: {} — run this from the repository root, or pass --crate-root",
        root.display()
      ));
    }
  }

  let mounted: Vec<(PathBuf, String)> = roots.iter().cloned().zip(crate_names).collect();
  let surface = match surface::load_many(&mounted) {
    Ok(surface) => surface,
    Err(message) => return fail(&message),
  };
  // D2 writes a probe crate with a path dependency on ONE package and generates `use smear::…`
  // paths into it, so the package it points at has to be the umbrella — the first root, which is
  // the only one every mounted path resolves through.
  let root = roots[0].clone();

  let mut report = census::detect(&surface);
  census::reconcile(&mut report);
  render(&report, &mounted, verbose);
  let source_ok = verdict(&report);

  let contract = diagnose::detect(&surface);
  let mut probe_ok = true;
  let outcome = if probe {
    match run_probe(&contract, &root, probe_dir, jobs) {
      Ok(outcome) => Some(outcome),
      Err(message) => {
        error(&format!("D2 could not be run at all: {message}"));
        probe_ok = false;
        None
      }
    }
  } else {
    Some(diagnose::probe::Outcome::skipped(
      "--no-probe was passed, so no assertion reached the compiler",
    ))
  };
  diagnose::render(&contract, outcome.as_ref(), verbose);
  let contract_ok = diagnose::verdict(&contract, outcome.as_ref());

  // Reads a directory rather than a mounted crate root, because its subject is `pub(crate)` and
  // therefore invisible to `surface`. It is skipped when `--crate-root` points this tool at some
  // other workspace, where `smear-parser/src` is not there to read.
  let (roots_ok, hold_ok, binding_ok) = if defaulted {
    match roots::repository_root() {
      Ok(repository) => {
        let report = roots::detect(&repository);
        roots::render(&report, verbose);
        let r_ok = roots::verdict(&report);

        let hold_report = hold::detect(&repository);
        hold::render(&hold_report, verbose);
        let h_ok = hold::verdict(&hold_report);

        let mut b_ok = true;
        for tree in binding::TREES {
          let binding_report = binding::detect(&repository, tree);
          binding::render(&binding_report);
          b_ok &= binding::verdict(&binding_report);
        }
        (r_ok, h_ok, b_ok)
      }
      Err(message) => {
        error(&format!(
          "the caller/hold/binding censuses could not be run at all: {message}"
        ));
        (false, false, false)
      }
    }
  } else {
    (true, true, true)
  };

  if source_ok && contract_ok && probe_ok && roots_ok && hold_ok && binding_ok {
    ExitCode::SUCCESS
  } else {
    ExitCode::FAILURE
  }
}

/// Both selftests, so `--selftest` means what it says rather than "the first one".
fn selftests() -> ExitCode {
  let mut ok = true;
  match selftest::run() {
    Ok(cases) => println!("source-census selftest OK: {cases} cases"),
    Err(problems) => {
      error("the source-genericity selftest did not behave as `rule`'s header claims");
      for problem in problems {
        println!("  - {problem}");
      }
      ok = false;
    }
  }
  match diagnose::selftest::run() {
    Ok(cases) => println!("diagnostic-census selftest OK: {cases} cases"),
    Err(problems) => {
      error("the diagnostic-contract selftest did not behave as `diagnose`'s header claims");
      for problem in problems {
        println!("  - {problem}");
      }
      ok = false;
    }
  }
  match roots::selftest() {
    Ok(cases) => println!("caller-census selftest OK: {cases} cases"),
    Err(problems) => {
      error("the caller census did not read the shapes `roots`'s header claims it reads");
      for problem in problems {
        println!("  - {problem}");
      }
      ok = false;
    }
  }
  match hold::selftest() {
    Ok(cases) => println!("hold-census selftest OK: {cases} cases"),
    Err(problems) => {
      error("the hold soundness census did not catch every plant `hold`'s header claims");
      for problem in problems {
        println!("  - {problem}");
      }
      ok = false;
    }
  }
  match binding::selftest() {
    Ok(cases) => println!("binding-census selftest OK: {cases} cases"),
    Err(problems) => {
      error("the binding census did not refuse what `binding`'s header claims it refuses");
      for problem in problems {
        println!("  - {problem}");
      }
      ok = false;
    }
  }
  if ok {
    ExitCode::SUCCESS
  } else {
    ExitCode::FAILURE
  }
}

/// Writes D2's probe crate beside the build and hands it to `cargo check`.
fn run_probe(
  report: &diagnose::Report,
  root: &Path,
  dir: Option<PathBuf>,
  jobs: Option<usize>,
) -> Result<diagnose::probe::Outcome, String> {
  let crate_dir = manifest_dir(root)?;
  let dir = match dir {
    Some(dir) => dir,
    None => diagnose::probe::default_dir()?,
  };
  diagnose::probe::run(report, &crate_dir, &dir, jobs)
}

/// The nearest ancestor of the crate root that holds a `Cargo.toml`.
///
/// Derived rather than assumed to be `../..` so that `--crate-root` keeps working on a crate laid
/// out differently, and so that a wrong answer is "no manifest above this file" rather than a
/// path dependency pointing at whatever happens to be two directories up.
fn manifest_dir(root: &Path) -> Result<PathBuf, String> {
  let mut dir = root
    .canonicalize()
    .map_err(|e| format!("{}: {e}", root.display()))?;
  while dir.pop() {
    if dir.join("Cargo.toml").is_file() {
      return Ok(dir);
    }
  }
  Err(format!(
    "no Cargo.toml above {} — D2 writes a crate with a path dependency on the crate under \
     census, and there is nothing to point it at",
    root.display()
  ))
}

const RULE: &str =
  "────────────────────────────────────────────────────────────────────────────────────────────";

fn render(report: &Report, mounted: &[(PathBuf, String)], verbose: bool) {
  println!();
  println!("── Source genericity census ─{}", &RULE[..RULE.len() - 84]);
  // Every mounted root, not only the first: a run that quietly read one member fewer than it
  // meant to would otherwise look exactly like a run that read them all.
  println!("crate roots ({}):", mounted.len());
  for (root, name) in mounted {
    println!("  {} as {name}", root.display());
  }
  println!(
    "read: {} files, {} publicly reachable modules, {} public entries, {} parameters",
    report.files_read,
    report.public_modules.len(),
    report.entries_read,
    report.params_read,
  );
  println!(
    "source positions derived from the crate ({}): {}",
    report.source_positions.len(),
    render_positions(report),
  );
  println!(
    "item-position macro invocations, whose expansions this tool cannot see: {}",
    report.macro_invocations,
  );
  render_macro_templates(report);

  section(
    report,
    Verdict::Neutral,
    "NEUTRAL",
    "a byte view; `S: AsRef<[u8]>` already produces one",
    verbose,
  );
  section(
    report,
    Verdict::Datum,
    "DATUM",
    "concrete text that is not the document",
    true,
  );

  let narrowed: Vec<usize> = report
    .observations
    .iter()
    .enumerate()
    .filter(|(_, o)| o.verdict == Verdict::Narrowed)
    .map(|(i, _)| i)
    .collect();
  println!();
  println!(
    "NARROWED — concrete text standing where the crate elsewhere puts a source type: {}",
    narrowed.len()
  );
  for (index, exemption) in &report.recorded {
    let o = &report.observations[*index];
    println!(
      "  ! [{}] {}::{}  {}: {} <{}>{}",
      exemption.label(),
      o.module,
      o.entry,
      o.param,
      o.ty,
      cost_tag(o.cost),
      inner_text(o),
    );
    println!("      {}", o.location);
    println!("      {}", o.why);
    println!("      reason: {}", squash(exemption.reason));
  }
  for index in &report.unexplained {
    let o = &report.observations[*index];
    println!(
      "  x [UNEXPLAINED] {}::{}  {}: {} <{}>{}",
      o.module,
      o.entry,
      o.param,
      o.ty,
      cost_tag(o.cost),
      inner_text(o)
    );
    println!("      {}", o.location);
    println!("      {}", o.why);
  }
  println!("{RULE}");
  println!();
}

fn section(report: &Report, want: Verdict, title: &str, gloss: &str, show: bool) {
  let rows: Vec<_> = report
    .observations
    .iter()
    .filter(|o| o.verdict == want)
    .collect();
  println!();
  println!("{title} — {gloss}: {}", rows.len());
  if !show {
    println!("  (listed with --verbose)");
    return;
  }
  for o in rows {
    println!(
      "  . {}::{}  {}: {}{}",
      o.module,
      o.entry,
      o.param,
      o.ty,
      inner_text(o)
    );
    println!("      {}", o.why);
  }
}

/// What step 1 of the rule charged this parameter.
fn cost_tag(cost: Cost) -> &'static str {
  match cost {
    Cost::None => "bytes",
    Cost::Utf8 => "utf-8",
    Cost::Representation => "owned",
  }
}

/// `  [via Cow<'static, str>]` when the text type is nested inside a larger parameter type.
fn inner_text(o: &census::Observation) -> String {
  if o.text == o.ty {
    String::new()
  } else {
    format!("  [via {}]", o.text)
  }
}

/// The one place the census cannot see, measured rather than described.
fn render_macro_templates(report: &Report) {
  let unguarded: Vec<_> = report
    .macro_templates
    .iter()
    .filter(|t| !t.konstant && !t.doc_hidden)
    .collect();
  println!(
    "`pub fn` templates inside `macro_rules!` taking concrete text: {} ({} constant, {} \
     `doc(hidden)`, {} neither)",
    report.macro_templates.len(),
    report.macro_templates.iter().filter(|t| t.konstant).count(),
    report
      .macro_templates
      .iter()
      .filter(|t| !t.konstant && t.doc_hidden)
      .count(),
    unguarded.len(),
  );
  for template in &report.macro_templates {
    let verdict = if template.konstant {
      "constant"
    } else if template.doc_hidden {
      "`doc(hidden)`, so not API"
    } else {
      "NOT GUARDED"
    };
    println!(
      "    {}! {}: {}  ({}:{}) — {verdict}",
      template.macro_name, template.param, template.rendered, template.file, template.line
    );
  }
}

fn render_positions(report: &Report) -> String {
  let mut out: Vec<String> = report
    .source_positions
    .iter()
    .map(|(family, indices)| {
      let list: Vec<String> = indices.iter().map(usize::to_string).collect();
      format!("{family}<{}>", list.join(","))
    })
    .collect();
  out.sort();
  if out.is_empty() {
    return "none".to_string();
  }
  out.join(" ")
}

/// Prints every reason the run fails, and returns whether it passed.
fn verdict(report: &Report) -> bool {
  let mut ok = true;

  for problem in &report.table_problems {
    error(&format!("the exemption table is not usable: {problem}"));
    ok = false;
  }

  if report.entries_read == 0 || report.params_read == 0 {
    error(
      "the census read no public entries, or no parameters. It would then pass by having nothing \
       to check, which is the defect it exists to catch — the reader has stopped finding the \
       crate's surface",
    );
    ok = false;
  }

  if !report.unexplained.is_empty() {
    error(&format!(
      "{} public {} source text at a concrete type and {} not recorded",
      report.unexplained.len(),
      plural(
        report.unexplained.len(),
        "parameter takes",
        "parameters take"
      ),
      plural(report.unexplained.len(), "is", "are"),
    ));
    for index in &report.unexplained {
      let o = &report.observations[*index];
      println!(
        "  - {}::{}  {}: {}  ({})",
        o.module, o.entry, o.param, o.ty, o.location
      );
      println!("    {}", o.why);
    }
    println!(
      "  Either make the entry generic over the source — `S: AsRef<[u8]>`, as §3, syntactic §5 \
       and §6/§7 already are — or record it in ci/source_census/src/exempt.rs with a reason and \
       the issue that owns it. Deleting the parameter from the census is not one of the options: \
       there is nowhere to delete it from."
    );
    ok = false;
  }

  let unguarded: Vec<_> = report
    .macro_templates
    .iter()
    .filter(|t| !t.konstant && !t.doc_hidden)
    .collect();
  if !unguarded.is_empty() {
    error(&format!(
      "{} `pub fn` {} inside a `macro_rules!` source text at a concrete type",
      unguarded.len(),
      plural(unguarded.len(), "template takes", "templates take"),
    ));
    for template in &unguarded {
      println!(
        "  - {}! {}: {}  ({}:{})",
        template.macro_name, template.param, template.rendered, template.file, template.line
      );
    }
    println!(
      "  A macro is where a narrowing multiplies: `lossless_drivers!` alone expands into fourteen \
       modules. The census cannot read the items a macro produces, so it reads the template \
       instead — make the parameter generic over the source, or make the expansion \
       `#[doc(hidden)]` if it is not API, or `&'\''static str` if it is a constant."
    );
    ok = false;
  }

  if !report.stale.is_empty() {
    error(&format!(
      "{} {} in the exemption table {} nothing in the crate",
      report.stale.len(),
      plural(report.stale.len(), "entry", "entries"),
      plural(report.stale.len(), "matches", "match"),
    ));
    for exemption in &report.stale {
      println!(
        "  - {}::{}  {}",
        exemption.module, exemption.entry, exemption.param
      );
    }
    println!(
      "  A stale exemption is not harmless: it is a recorded narrowing that no longer exists, or \
       a reader that has stopped seeing the entry. If the door was widened, delete the line — \
       that is how this table is made to shrink. If it was not, the census is no longer reading \
       what it thinks it is."
    );
    ok = false;
  }

  if ok {
    let misfires = report
      .recorded
      .iter()
      .filter(|(_, e)| e.kind == exempt::Kind::NotSource)
      .count();
    println!(
      "source-census OK: {} public entries, {} parameters, {} narrowed and all recorded with a \
       reason ({} tracked, {} structural, {misfires} where the rule misfired)",
      report.entries_read,
      report.params_read,
      report.recorded.len(),
      report
        .recorded
        .iter()
        .filter(|(_, e)| e.kind == exempt::Kind::Tracked)
        .count(),
      report
        .recorded
        .iter()
        .filter(|(_, e)| e.kind == exempt::Kind::Structural)
        .count(),
    );
  }
  ok
}

fn plural(n: usize, one: &str, many: &str) -> String {
  if n == 1 { one } else { many }.to_string()
}

fn squash(text: &str) -> String {
  text.split_whitespace().collect::<Vec<_>>().join(" ")
}

fn error(message: &str) {
  if std::env::var_os("GITHUB_ACTIONS").is_some() {
    println!("::error::source-census: {message}");
  } else {
    println!("error: source-census: {message}");
  }
}

fn fail(message: &str) -> ExitCode {
  error(message);
  ExitCode::FAILURE
}
