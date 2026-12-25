//! The selftests, as `cargo test` targets as well as a `--selftest` flag.
//!
//! `ci/miri_scope.py` runs its selftest first inside the job it guards, before anything expensive,
//! and the census does the same — the CI step calls `--selftest` before the census proper. Running
//! the identical cases here as well is what puts them in `cargo test --workspace --all-features`,
//! so a change to either rule that breaks the discrimination fails on a developer's machine and
//! not only in the job.

use crate::{binding, diagnose, repository_root, selftest};

#[test]
fn the_rule_discriminates() {
  match selftest::run() {
    Ok(cases) => assert!(cases > 0, "the selftest ran no cases"),
    Err(problems) => panic!("{}", problems.join("\n")),
  }
}

#[test]
fn the_contract_checks_discriminate() {
  match diagnose::selftest::run() {
    Ok(cases) => assert!(cases > 0, "the contract selftest ran no cases"),
    Err(problems) => panic!("{}", problems.join("\n")),
  }
}

#[test]
fn the_binding_census_refuses_every_plant() {
  match binding::selftest() {
    Ok(cases) => assert!(cases > 0, "the binding selftest ran no cases"),
    Err(problems) => panic!("{}", problems.join("\n")),
  }
}

/// The binding census against the real trees, so it fails on a developer's machine and not only in the
/// job. Unlike the selftests above this one reads the repository, and `repository_root` is what makes it
/// work from either the crate directory or the repository root.
#[test]
fn the_binding_is_named_only_where_it_may_be() {
  let repository = repository_root().expect("the repository this crate is a member of");
  for tree in binding::TREES {
    let report = binding::detect(&repository, tree);
    assert!(
      report.findings.is_empty(),
      "the binding census refuses the {tree:?}: {:#?}",
      report.findings
    );
  }
}
