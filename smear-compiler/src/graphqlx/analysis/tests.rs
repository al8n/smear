//! End-to-end analysis behaviour when the name interner refuses at its stated ceilings.

use core::cmp::Ordering;
use std::{format, string::String, vec, vec::Vec};

use tokora::diagnostic::{Diagnose, Location};

use super::*;
use crate::{
  graphqlx::{
    id::Sym,
    package::{Layout, SourceFile, Tier},
  },
  kernel::interner::{MAX_ARENA_BYTES, MAX_ARENA_SYMBOLS},
};

/// Runs the real analysis pipeline with `configure` setting the builder's name-arena boundary.
fn analyze_with_builder(
  root: &Package<&str>,
  dependencies: &[Package<&str>],
  configure: impl FnOnce(&mut ModelBuilder),
) -> Analysis {
  let limits = Limits::new();
  let options = Options::new();
  let mut prepared = prepare(views(root, dependencies), &limits);
  let documents = parse::files(
    &Syntactic::new(),
    &prepared.packages,
    &prepared.sources,
    prepared.within,
    &mut prepared.reporter,
    None,
  );
  let mut builder = builder_of(
    &prepared.packages,
    &prepared.sources,
    &prepared.dependencies,
  );
  configure(&mut builder);
  finish_with(prepared, &documents, &limits, &options, builder)
}

/// Asserts that `analysis` failed with `smear::graphqlx::resource-limit` at the root package
/// source, that every committed module path has non-empty segments in strictly increasing
/// `(package, path)` order, and that every package has a valid root module.
fn assert_refused_cleanly(analysis: &Analysis) {
  assert!(
    !analysis.is_ok(),
    "a name interner refusal must fail the analysis"
  );
  let root_source = Location::entire(analysis.sources().package_sources(ROOT).start());
  let resource = DiagnosticKind::ResourceLimit.code();
  assert!(
    analysis
      .diagnostics()
      .iter()
      .any(|d| d.code() == resource && d.primary() == root_source),
    "expected {resource} at {root_source:?}, got: {:#?}",
    analysis.diagnostics()
  );

  let model = analysis.model();
  for pkg in model.packages() {
    let root = model.package(pkg).root_module();
    assert_eq!(model.module(root).package(), pkg);
  }
  let mut previous: Option<(PackageId, Vec<&str>)> = None;
  for id in model.modules() {
    let module = model.module(id);
    let segments: Vec<&str> = module
      .path()
      .iter()
      .map(|sym: &Sym| model.name(*sym))
      .collect();
    for segment in &segments {
      assert!(
        !segment.is_empty(),
        "module {id:?} committed an empty placeholder segment: {segments:?}"
      );
    }
    if let Some((prev_pkg, prev_path)) = &previous {
      let order = prev_pkg
        .cmp(&module.package())
        .then_with(|| prev_path.as_slice().cmp(segments.as_slice()));
      assert_eq!(
        order,
        Ordering::Less,
        "module {id:?} ({:?}, {segments:?}) is out of order after ({prev_pkg:?}, {prev_path:?})",
        module.package()
      );
    }
    previous = Some((module.package(), segments));
  }
}

/// Directory modules across root and dependency packages: refusing a later sibling at the byte
/// ceiling stops the analysis, returns `resource-limit`, preserves module order in both debug and
/// release builds, and still gives every later package its root module.
#[test]
fn module_name_refusal_at_byte_ceiling_stops_analysis_with_resource_limit() {
  let root = Package::new("app", Layout::Directory, Tier::Std)
    .with_dependencies(["dep"])
    .with_files([
      SourceFile::new("schema.graphqlx", "type Query { ok: Int }"),
      SourceFile::new("alpha/a.graphqlx", "scalar A"),
      SourceFile::new("beta/b.graphqlx", "scalar B"),
      SourceFile::new("gamma/c.graphqlx", "scalar C"),
    ]);
  let dep = Package::new("dep", Layout::Directory, Tier::Std)
    .with_files([SourceFile::new("sub/d.graphqlx", "scalar D")]);

  // Control: with default ceilings the program analyzes cleanly.
  let ok = analyze_with_builder(&root, &[dep.clone()], |_| {});
  assert!(ok.is_ok(), "{:#?}", ok.diagnostics());
  assert!(ok.model().module_by_path("^::app::alpha").is_some());
  assert!(ok.model().module_by_path("^::app::beta").is_some());
  assert!(ok.model().module_by_path("^::app::gamma").is_some());
  assert!(ok.model().module_by_path("^::dep::sub").is_some());

  // 5 bytes admits "alpha" and refuses "beta".
  let analysis = analyze_with_builder(&root, &[dep], |builder| {
    builder.set_name_limits(5, MAX_ARENA_SYMBOLS);
  });
  assert_refused_cleanly(&analysis);
  assert_eq!(
    analysis.diagnostics().len(),
    1,
    "later phases and rules must not run after a terminal refusal: {:#?}",
    analysis.diagnostics()
  );

  let model = analysis.model();
  assert!(model.module_by_path("^::app::alpha").is_some());
  assert_eq!(model.module_by_path("^::app::beta"), None);
  assert_eq!(model.module_by_path("^::app::gamma"), None);
  assert_eq!(model.module_by_path("^::app::"), None);
  assert!(model.module_by_path("^::dep").is_some());
  assert_eq!(model.module_by_path("^::dep::sub"), None);
}

/// Refusing a later sibling at the symbol ceiling behaves identically to the byte ceiling: no
/// placeholder enters any path, order holds, and `resource-limit` is returned.
#[test]
fn module_name_refusal_at_symbol_ceiling_stops_analysis_with_resource_limit() {
  let root = Package::new("app", Layout::Directory, Tier::Std)
    .with_dependencies(["dep"])
    .with_files([
      SourceFile::new("schema.graphqlx", "type Query { ok: Int }"),
      SourceFile::new("alpha/a.graphqlx", "scalar A"),
      SourceFile::new("beta/b.graphqlx", "scalar B"),
    ]);
  let dep = Package::new("dep", Layout::Directory, Tier::Std)
    .with_files([SourceFile::new("sub/d.graphqlx", "scalar D")]);

  let analysis = analyze_with_builder(&root, &[dep], |builder| {
    builder.set_name_limits(MAX_ARENA_BYTES, 1);
  });
  assert_refused_cleanly(&analysis);
  assert_eq!(analysis.diagnostics().len(), 1);

  let model = analysis.model();
  assert!(model.module_by_path("^::app::alpha").is_some());
  assert_eq!(model.module_by_path("^::app::beta"), None);
  assert!(model.module_by_path("^::dep").is_some());
  assert_eq!(model.module_by_path("^::dep::sub"), None);
}

/// Refusing a nested inline module stops before both its later siblings and outer siblings.
#[test]
fn nested_inline_module_refusal_keeps_only_preceding_paths() {
  let root = Package::new("app", Layout::Flat, Tier::Std).with_files([SourceFile::new(
    "lib.graphqlx",
    "type Query { ok: Int }\nmod alpha { mod m {} mod z {} }\nmod beta {}",
  )]);

  // "alpha" (5) + "m" (1) = 6 bytes fit; "z" refuses.
  let analysis = analyze_with_builder(&root, &[], |builder| {
    builder.set_name_limits(6, MAX_ARENA_SYMBOLS);
  });
  assert_refused_cleanly(&analysis);
  assert_eq!(analysis.diagnostics().len(), 1);

  let model = analysis.model();
  assert!(model.module_by_path("^::app::alpha").is_some());
  assert!(model.module_by_path("^::app::alpha::m").is_some());
  assert_eq!(model.module_by_path("^::app::alpha::z"), None);
  assert_eq!(model.module_by_path("^::app::beta"), None);
}

/// When the full symbol space has refused with symbol 0 (aliasing the real spelling `"seed"`),
/// no named module — not even one spelled `"seed"` — is committed and the analysis stops cleanly.
#[test]
fn full_symbol_space_symbol_zero_refusal_stops_analysis_without_aliasing() {
  let root = Package::new("app", Layout::Flat, Tier::Std)
    .with_dependencies(["dep"])
    .with_files([SourceFile::new(
      "lib.graphqlx",
      "type Query { ok: Int }\nmod alpha {}\nmod seed {}",
    )]);
  let dep = Package::new("dep", Layout::Flat, Tier::Std)
    .with_files([SourceFile::new("lib.graphqlx", "mod d {}")]);

  let analysis = analyze_with_builder(&root, &[dep], |builder| {
    assert_eq!(builder.intern("seed"), Some(Sym::new(0)));
    builder.refuse_full_symbol_space();
  });
  assert_refused_cleanly(&analysis);
  assert_eq!(analysis.diagnostics().len(), 1);

  let model = analysis.model();
  assert_eq!(model.module_by_path("^::app::alpha"), None);
  assert_eq!(model.module_by_path("^::app::seed"), None);
  assert!(model.module_by_path("^::dep").is_some());
  assert_eq!(model.module_by_path("^::dep::d"), None);
}

/// Sibling interner refusal sites after module numbering — declaration names, `use` aliases,
/// lowering members, type occurrences, directive applications, and enum value paths — all stop
/// analysis cleanly with `resource-limit` and satisfy `order::check`.
#[test]
fn sibling_interner_refusal_sites_stop_analysis_cleanly() {
  // Large enough to exceed a 3000-byte ceiling well above the built-in library's own names.
  let long: String = "N".repeat(4096);
  let cases: Vec<(&str, String)> = vec![
    (
      "declare definition name",
      format!("type Query {{ ok: Int }}\nscalar {long}"),
    ),
    (
      "resolve use alias",
      format!("mod m {{ scalar Target }}\nuse ~::m::Target as {long}\ntype Query {{ ok: Int }}"),
    ),
    (
      "lower type param",
      format!("scalar Box<{long}>\ntype Query {{ ok: Int }}"),
    ),
    ("lower field name", format!("type Query {{ {long}: Int }}")),
    (
      "lower field argument",
      format!("type Query {{ ok({long}: Int): Int }}"),
    ),
    (
      "lower nested type expression path",
      format!("scalar Box<T>\ntype Query {{ ok: [Box<{long}>] }}"),
    ),
    (
      "lower directive application path",
      format!("type Query @{long} {{ ok: Int }}"),
    ),
    (
      "lower enum value path",
      format!(
        "directive @tag(v: E) on OBJECT\nenum E {{ A }}\ntype Query @tag(v: {long}) {{ ok: Int }}"
      ),
    ),
    (
      "lower extension type params",
      format!(
        "directive @tag on SCALAR\nscalar Box<T>\nextend scalar Box<{long}> @tag\ntype Query {{ ok: Int }}"
      ),
    ),
    (
      "lower schema root path",
      format!("schema {{ query: {long} }}"),
    ),
  ];

  for (label, source) in cases {
    let root = Package::new("app", Layout::Flat, Tier::Std)
      .with_files([SourceFile::new("lib.graphqlx", source.as_str())]);
    let analysis = analyze_with_builder(&root, &[], |builder| {
      builder.set_name_limits(3000, MAX_ARENA_SYMBOLS);
    });
    assert_refused_cleanly(&analysis);
    assert_eq!(
      analysis.diagnostics().len(),
      1,
      "{label}: expected only resource-limit diagnostic, got {:#?}",
      analysis.diagnostics()
    );
    // Verify no committed path segment anywhere in the model is an empty placeholder.
    let model = analysis.model();
    for def in model.defs() {
      assert!(
        !model.name(model.def(def).name()).is_empty(),
        "{label}: committed empty definition name"
      );
    }
  }
}
