//! End-to-end analysis behaviour when the name interner refuses at its stated ceilings.

use core::cmp::Ordering;
use std::{collections::BTreeSet, format, string::String, vec, vec::Vec};

use tokora::diagnostic::{Diagnose, Location};

use super::*;
use crate::{
  graphqlx::{
    id::{Sym, dense},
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

/// Measures the exact byte length and distinct symbol count of smear's non-primitive built-in
/// definitions (the exact set [`declare::rebuild_with_builtins`] appends).
fn built_in_def_footprint() -> (u32, u32) {
  let empty = Package::new("app", Layout::Flat, Tier::Std);
  let control = analyze_with_builder(&empty, &[], |_| {});
  let model = control.model();
  let mut seen: BTreeSet<&str> = BTreeSet::new();
  let mut bytes: usize = 0;
  for def in model.defs() {
    let view = model.def(def);
    if view.intrinsic().is_some() {
      continue;
    }
    let name = view.name();
    if seen.insert(name) {
      bytes += name.len();
    }
  }
  (dense(bytes), dense(seen.len()))
}

/// Calls every mandatory public built-in accessor to verify none panics on a refused model.
fn assert_all_builtins_present(model: &Model) {
  let b = model.builtins();
  let defs = [
    b.marker(),
    b.set(),
    b.map(),
    b.r#extern(),
    b.repr(),
    b.heap(),
    b.deprecated(),
    b.specified_by(),
    b.one_of(),
    b.skip(),
    b.include(),
    b.type_ref(),
    b.map_key(),
    b.non_zero(),
    b.string(),
    b.bytes(),
    b.id(),
  ];
  for def in defs {
    assert!(!model.def(def).name().is_empty());
  }
}

/// Asserts that `analysis` failed with `smear::graphqlx::resource-limit` at the root package
/// source, that every committed module path has non-empty segments in strictly increasing
/// `(package, path)` order, that every package has a valid root module, and that no empty
/// placeholder span remains in the finished name table.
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
  for index in 0..model.name_count() {
    assert!(
      !model.name(Sym::new(dense(index))).is_empty(),
      "finished model retained an empty refusal placeholder at symbol {index}"
    );
  }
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

/// Directory modules across root and dependency packages: refusing an oversized later sibling
/// during module numbering stops the analysis, returns `resource-limit`, preserves every
/// mandatory built-in accessor and every preceding path in order, drops placeholder spans, and
/// still gives every later package its root module.
#[test]
fn module_name_refusal_at_byte_ceiling_stops_analysis_with_resource_limit() {
  let oversized_dir = "b".repeat(4096);
  let oversized_path = format!("{oversized_dir}/b.graphqlx");
  let root = Package::new("app", Layout::Directory, Tier::Std)
    .with_dependencies(["dep"])
    .with_files([
      SourceFile::new("schema.graphqlx", "type Query { ok: Int }"),
      SourceFile::new("alpha/a.graphqlx", "scalar A"),
      SourceFile::new(oversized_path.as_str(), ""),
      SourceFile::new("gamma/c.graphqlx", "scalar C"),
    ]);
  let dep = Package::new("dep", Layout::Directory, Tier::Std)
    .with_files([SourceFile::new("sub/d.graphqlx", "scalar D")]);

  let deps = [dep];

  // Control: with default ceilings the program analyzes cleanly.
  let ok = analyze_with_builder(&root, &deps, |_| {});
  assert!(ok.is_ok(), "{:#?}", ok.diagnostics());
  assert!(ok.model().module_by_path("^::app::alpha").is_some());
  assert!(
    ok.model()
      .module_by_path(format!("^::app::{oversized_dir}"))
      .is_some()
  );
  assert!(ok.model().module_by_path("^::app::gamma").is_some());
  assert!(ok.model().module_by_path("^::dep::sub").is_some());

  // 2000 bytes fits all built-ins and "alpha", and refuses the 4096-byte sibling directory.
  let analysis = analyze_with_builder(&root, &deps, |builder| {
    builder.set_name_limits(2000, MAX_ARENA_SYMBOLS);
  });
  assert_refused_cleanly(&analysis);
  assert_all_builtins_present(analysis.model());
  assert_eq!(
    analysis.diagnostics().len(),
    1,
    "later phases and rules must not run after a terminal refusal: {:#?}",
    analysis.diagnostics()
  );

  let model = analysis.model();
  assert!(model.module_by_path("^::app::alpha").is_some());
  assert_eq!(
    model.module_by_path(format!("^::app::{oversized_dir}")),
    None
  );
  assert_eq!(model.module_by_path("^::app::gamma"), None);
  assert_eq!(model.module_by_path("^::app::"), None);
  assert!(model.module_by_path("^::dep").is_some());
  assert_eq!(model.module_by_path("^::dep::sub"), None);
}

/// When supplied module names fit during `Tree::push` but exhaust the arena before built-in
/// definitions finish declaring, the failure-path rebuild preserves every mandatory built-in
/// definition and the prefix of module paths that fit alongside them.
#[test]
fn early_builtin_declaration_refusal_rebuilds_with_builtins_and_module_prefix() {
  let (builtin_bytes, _) = built_in_def_footprint();
  let alpha = "a".repeat(builtin_bytes as usize);
  let beta = "b".repeat(builtin_bytes as usize);
  let alpha_path = format!("{alpha}/a.graphqlx");
  let beta_path = format!("{beta}/b.graphqlx");
  let root = Package::new("app", Layout::Directory, Tier::Std)
    .with_dependencies(["dep"])
    .with_files([
      SourceFile::new("schema.graphqlx", "type Query { ok: Int }"),
      SourceFile::new(alpha_path.as_str(), "scalar A"),
      SourceFile::new(beta_path.as_str(), "scalar B"),
    ]);
  let dep = Package::new("dep", Layout::Directory, Tier::Std)
    .with_files([SourceFile::new("sub/d.graphqlx", "scalar D")]);

  // Fits all three supplied module names in Tree::push (2 * B + 3 <= 2 * B + 10), then refuses
  // during built-in declarations (3 * B + 3 > 2 * B + 10). On rebuild, built-ins + alpha fit
  // (2 * B <= 2 * B + 10) while beta refuses (3 * B > 2 * B + 10).
  let ceiling = builtin_bytes * 2 + 10;
  let analysis = analyze_with_builder(&root, &[dep], |builder| {
    builder.set_name_limits(ceiling, MAX_ARENA_SYMBOLS);
  });
  assert_refused_cleanly(&analysis);
  assert_all_builtins_present(analysis.model());
  assert_eq!(analysis.diagnostics().len(), 1);

  let model = analysis.model();
  assert!(model.module_by_path(format!("^::app::{alpha}")).is_some());
  assert_eq!(model.module_by_path(format!("^::app::{beta}")), None);
  assert!(model.module_by_path("^::dep").is_some());
  assert_eq!(model.module_by_path("^::dep::sub"), None);
}

/// Refusing a later sibling at the symbol ceiling preserves every mandatory built-in accessor and
/// the ordered prefix of module paths, with no placeholder and `resource-limit` reported.
#[test]
fn module_name_refusal_at_symbol_ceiling_stops_analysis_with_resource_limit() {
  let (_, builtin_symbols) = built_in_def_footprint();
  let mut files: Vec<(String, &'static str)> =
    vec![(String::from("schema.graphqlx"), "type Query { ok: Int }")];
  // More distinct module names than `builtin_symbols + 1`, so `Tree::push` itself hits the symbol
  // ceiling before declarations begin.
  for i in 0..(builtin_symbols + 3) {
    files.push((format!("m{i:03}/f.graphqlx"), "scalar S"));
  }
  let source_files: Vec<SourceFile<&str>> = files
    .iter()
    .map(|(path, text)| SourceFile::new(path.as_str(), *text))
    .collect();
  let root = Package::new("app", Layout::Directory, Tier::Std)
    .with_dependencies(["dep"])
    .with_files(source_files);
  let dep = Package::new("dep", Layout::Directory, Tier::Std)
    .with_files([SourceFile::new("sub/d.graphqlx", "scalar D")]);

  let analysis = analyze_with_builder(&root, &[dep], |builder| {
    builder.set_name_limits(MAX_ARENA_BYTES, builtin_symbols + 1);
  });
  assert_refused_cleanly(&analysis);
  assert_all_builtins_present(analysis.model());
  assert_eq!(analysis.diagnostics().len(), 1);

  let model = analysis.model();
  assert!(model.module_by_path("^::app::m000").is_some());
  assert_eq!(model.module_by_path("^::app::m001"), None);
  assert!(model.module_by_path("^::dep").is_some());
  assert_eq!(model.module_by_path("^::dep::sub"), None);
}

/// Refusing a nested inline module stops before both its later siblings and outer siblings while
/// preserving mandatory built-ins.
#[test]
fn nested_inline_module_refusal_keeps_only_preceding_paths() {
  let (builtin_bytes, _) = built_in_def_footprint();
  let z_name = "z".repeat(4096);
  let source = format!(
    "type Query {{ ok: Int }}\nmod alpha {{ mod m {{}} mod {z_name} {{}} }}\nmod beta {{}}"
  );
  let root = Package::new("app", Layout::Flat, Tier::Std)
    .with_files([SourceFile::new("lib.graphqlx", source.as_str())]);

  let analysis = analyze_with_builder(&root, &[], |builder| {
    builder.set_name_limits(builtin_bytes + 6, MAX_ARENA_SYMBOLS);
  });
  assert_refused_cleanly(&analysis);
  assert_all_builtins_present(analysis.model());
  assert_eq!(analysis.diagnostics().len(), 1);

  let model = analysis.model();
  assert!(model.module_by_path("^::app::alpha").is_some());
  assert!(model.module_by_path("^::app::alpha::m").is_some());
  assert_eq!(
    model.module_by_path(format!("^::app::alpha::{z_name}")),
    None
  );
  assert_eq!(model.module_by_path("^::app::beta"), None);
}

/// When the full symbol space has refused with symbol 0 (aliasing the real spelling `"seed"`),
/// no named supplied module — not even one spelled `"seed"` — is committed, mandatory built-ins
/// remain accessible, and the analysis stops cleanly with `resource-limit`.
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
  assert_all_builtins_present(analysis.model());
  assert_eq!(analysis.diagnostics().len(), 1);

  let model = analysis.model();
  assert_eq!(model.module_by_path("^::app::alpha"), None);
  assert_eq!(model.module_by_path("^::app::seed"), None);
  assert!(model.module_by_path("^::dep").is_some());
  assert_eq!(model.module_by_path("^::dep::d"), None);
}

/// Sibling interner refusal sites after module numbering — declaration names, `use` aliases,
/// lowering members, type occurrences, directive applications, and enum value paths — all stop
/// analysis cleanly with `resource-limit`, preserve every mandatory built-in, drop placeholder
/// spans, and satisfy `order::check`.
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
    assert_all_builtins_present(analysis.model());
    assert_eq!(
      analysis.diagnostics().len(),
      1,
      "{label}: expected only resource-limit diagnostic, got {:#?}",
      analysis.diagnostics()
    );
    let model = analysis.model();
    for def in model.defs() {
      assert!(
        !model.def(def).name().is_empty(),
        "{label}: committed empty definition name"
      );
    }
  }
}

/// Alias-free schemas clear `Model::has_aliases`, skip alias-body lowering for non-alias
/// definitions, and still run direct self-referential directive detection; alias-bearing schemas
/// set `Model::has_aliases` and dispatch both alias-mediated cycles and `alias-misuse`.
#[test]
fn model_has_aliases_flag_and_fast_path_dispatch() {
  let run = |source: &str| {
    let root = Package::new("app", Layout::Flat, Tier::Std)
      .with_files([SourceFile::new("schema.graphqlx", source)]);
    analyze(&root, &[], &Limits::new(), &Options::new())
  };

  let plain = run(
    "directive @tag(a: Int) on OBJECT | SCALAR\n\
     scalar S @tag(a: 1)\n\
     interface I { x: S }\n\
     type A implements I @tag(a: 2) { x: S }\n\
     union U = A\n\
     enum E { V }\n\
     input In { e: E }\n\
     type Query { a(arg: In): U }\n",
  );
  assert!(plain.is_ok(), "{:#?}", plain.diagnostics());
  assert!(!plain.model().has_aliases());
  for def in plain.model().defs() {
    assert_eq!(plain.model().def(def).aliased(), None);
  }

  let direct_cycle = run(
    "input In @d { x: Int }\n\
     directive @d(a: In) on INPUT_OBJECT\n\
     type Query { ok: Int }\n",
  );
  assert!(!direct_cycle.model().has_aliases());
  let direct_codes: Vec<&str> = direct_cycle
    .diagnostics()
    .iter()
    .map(|d| d.code().as_str())
    .collect();
  assert_eq!(direct_codes, ["smear::schema::self-referential-directive"]);

  let alias_cycle = run(
    "type InAlias = In\n\
     input In @d { x: Int }\n\
     directive @d(a: InAlias) on INPUT_OBJECT\n\
     type Query { ok: Int }\n",
  );
  assert!(alias_cycle.model().has_aliases());
  let alias_cycle_codes: Vec<&str> = alias_cycle
    .diagnostics()
    .iter()
    .map(|d| d.code().as_str())
    .collect();
  assert_eq!(
    alias_cycle_codes,
    ["smear::schema::self-referential-directive"]
  );

  let alias_ext = run(
    "type A = Int\n\
     extend type A { x: Int }\n\
     type Query { ok: Int }\n",
  );
  assert!(alias_ext.model().has_aliases());
  let alias_ext_codes: Vec<&str> = alias_ext
    .diagnostics()
    .iter()
    .map(|d| d.code().as_str())
    .collect();
  assert_eq!(
    alias_ext_codes,
    [DiagnosticKind::AliasMisuse.code().as_str()]
  );
}
