//! What [`ModelBuilder`] does when its name interner refuses a spelling at a stated limit.

use core::cmp::Ordering;
use std::vec::Vec;

use super::*;
use crate::graphqlx::package::{Layout, Tier};

/// Builds `core`, `alloc`, `std`, `app` and `dep`, with root modules pushed for the first four.
fn base_builder() -> (ModelBuilder, PackageId, ModuleId, PackageId) {
  let mut builder = ModelBuilder::default();
  for (name, kind, tier) in [
    ("core", PackageKind::BuiltIn, Tier::Core),
    ("alloc", PackageKind::BuiltIn, Tier::Alloc),
    ("std", PackageKind::BuiltIn, Tier::Std),
  ] {
    let package = builder.push_package(name, kind, tier, Layout::Directory, 1);
    builder
      .push_module(package, None, None, ModuleKind::Root)
      .expect("built-in root module");
  }
  let app = builder.push_package("app", PackageKind::Root, Tier::Std, Layout::Directory, 1);
  let app_root = builder
    .push_module(app, None, None, ModuleKind::Root)
    .expect("root package root module");
  let dep = builder.push_package(
    "dep",
    PackageKind::Dependency,
    Tier::Std,
    Layout::Directory,
    1,
  );
  (builder, app, app_root, dep)
}

/// Asserts that every module in `model` has non-empty path segments and sits in strictly
/// increasing `(package, path)` bytewise order — the invariant debug builds assert in
/// `order::check` and release builds must keep as well.
fn assert_modules_ordered_without_placeholders(model: &Model) {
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
        "module {id:?} ({:?}, {segments:?}) is not after ({prev_pkg:?}, {prev_path:?})",
        module.package()
      );
    }
    previous = Some((module.package(), segments));
  }
}

/// A later sibling whose name passes the byte ceiling is refused without committing an empty
/// placeholder, so earlier siblings keep their order and `finish` succeeds in debug and release
/// builds alike.
#[test]
fn refused_module_name_at_byte_ceiling_commits_no_placeholder_and_preserves_order() {
  let (mut builder, app, app_root, dep) = base_builder();
  builder.set_name_limits(5, MAX_ARENA_SYMBOLS);

  let alpha = builder
    .push_module(app, Some(app_root), Some("alpha"), ModuleKind::Directory)
    .expect("five bytes fit within a five-byte ceiling");
  assert!(!builder.names_refused());

  let paths_before = builder.model.paths.len();
  let modules_before = builder.model.modules.len();
  assert_eq!(
    builder.push_module(app, Some(app_root), Some("beta"), ModuleKind::Directory),
    None,
    "a spelling past the byte ceiling must be refused"
  );
  assert!(builder.names_refused());
  assert!(builder.arenas_overflowed());
  assert_eq!(
    builder.model.paths.len(),
    paths_before,
    "no placeholder segment enters the path pool"
  );
  assert_eq!(
    builder.model.modules.len(),
    modules_before,
    "no module row is appended for a refused name"
  );

  // A later package's root module interns no name and still succeeds so package invariants hold.
  let dep_root = builder
    .push_module(dep, None, None, ModuleKind::Root)
    .expect("root module interns no name");

  let model = builder.finish();
  assert_modules_ordered_without_placeholders(&model);
  assert_eq!(
    model.name_count(),
    1,
    "finished span table must exclude the unregistered refusal placeholder"
  );
  assert_eq!(model.name(Sym::new(0)), "alpha");
  assert_eq!(model.module_by_path("^::app::alpha"), Some(alpha));
  assert_eq!(model.module_by_path("^::app::beta"), None);
  assert_eq!(model.module_by_path("^::app::"), None);
  assert_eq!(model.module_by_path("^::dep"), Some(dep_root));

  // Model equality must match a model built with only the accepted prefix and no refusal attempt.
  let (mut clean, clean_app, clean_root, clean_dep) = base_builder();
  clean
    .push_module(
      clean_app,
      Some(clean_root),
      Some("alpha"),
      ModuleKind::Directory,
    )
    .expect("alpha fits");
  clean
    .push_module(clean_dep, None, None, ModuleKind::Root)
    .expect("dep root");
  assert_eq!(
    model,
    clean.finish(),
    "a refused push must leave no observable placeholder in the finished model"
  );
}

/// A module name past the symbol ceiling is refused without committing a placeholder.
#[test]
fn refused_module_name_at_symbol_ceiling_commits_no_placeholder() {
  let (mut builder, app, app_root, dep) = base_builder();
  builder.set_name_limits(MAX_ARENA_BYTES, 1);

  let alpha = builder
    .push_module(app, Some(app_root), Some("alpha"), ModuleKind::Directory)
    .expect("the first symbol fits within a one-symbol ceiling");
  assert_eq!(
    builder.push_module(app, Some(app_root), Some("beta"), ModuleKind::Directory),
    None,
    "the second distinct spelling passes the symbol ceiling"
  );
  assert!(builder.names_refused());
  assert_eq!(builder.model.paths.len(), 1);

  builder
    .push_module(dep, None, None, ModuleKind::Root)
    .expect("root module interns no name");
  let model = builder.finish();
  assert_modules_ordered_without_placeholders(&model);
  assert_eq!(
    model.name_count(),
    1,
    "finished span table must exclude the unregistered refusal placeholder"
  );
  assert_eq!(model.module_by_path("^::app::alpha"), Some(alpha));
  assert_eq!(model.module_by_path("^::app::beta"), None);
}

/// When the symbol space is full, the interner's placeholder is symbol 0 — the first real
/// spelling ever interned rather than an empty string. The builder still refuses without aliasing
/// that real name into a later module's path.
#[test]
fn full_symbol_space_symbol_zero_placeholder_commits_no_alias() {
  let (mut builder, app, app_root, dep) = base_builder();
  let alpha = builder
    .push_module(app, Some(app_root), Some("alpha"), ModuleKind::Directory)
    .expect("alpha is symbol 0");
  builder.refuse_full_symbol_space();

  let placeholder = builder
    .names
    .refused()
    .expect("arena is marked refused at symbol 0");
  assert_eq!(placeholder, Sym::new(0));
  assert_eq!(
    builder.spelling(placeholder),
    b"alpha",
    "symbol 0 spells a real name, not an empty string"
  );

  assert_eq!(
    builder.push_module(app, Some(app_root), Some("beta"), ModuleKind::Directory),
    None,
    "a refused full symbol space must not alias symbol 0 into a sibling path"
  );
  assert_eq!(
    builder.push_module(app, Some(alpha), Some("alpha"), ModuleKind::Directory),
    None,
    "refusal is terminal even when the spelling is already in the arena"
  );
  assert_eq!(builder.intern("alpha"), None);
  assert_eq!(builder.intern("gamma"), None);
  assert_eq!(builder.model.paths.len(), 1);

  builder
    .push_module(dep, None, None, ModuleKind::Root)
    .expect("root module interns no name");
  let model = builder.finish();
  assert_modules_ordered_without_placeholders(&model);
  assert_eq!(
    model.name_count(),
    1,
    "a full-symbol-space refusal aliasing symbol 0 must preserve genuine symbol 0"
  );
  assert_eq!(model.name(Sym::new(0)), "alpha");
  assert_eq!(model.module_by_path("^::app::alpha"), Some(alpha));
  assert_eq!(model.module_by_path("^::app::alpha::alpha"), None);
  assert_eq!(model.module_by_path("^::app::beta"), None);
}

/// Once the name arena has refused, every later intern or named module push returns `None` even
/// when the requested spelling was already interned earlier.
#[test]
fn name_refusal_is_terminal_even_for_already_interned_spellings() {
  let (mut builder, app, app_root, dep) = base_builder();
  builder.set_name_limits(5, MAX_ARENA_SYMBOLS);

  let alpha = builder
    .push_module(app, Some(app_root), Some("alpha"), ModuleKind::Directory)
    .expect("alpha fits");
  assert_eq!(
    builder.push_module(app, Some(app_root), Some("beta"), ModuleKind::Directory),
    None
  );
  assert_eq!(
    builder.push_module(app, Some(alpha), Some("alpha"), ModuleKind::Directory),
    None,
    "a previously interned spelling must not commit a module after refusal"
  );
  assert_eq!(builder.intern("alpha"), None);
  assert_eq!(builder.model.paths.len(), 1);

  builder
    .push_module(dep, None, None, ModuleKind::Root)
    .expect("root module interns no name");
  let model = builder.finish();
  assert_modules_ordered_without_placeholders(&model);
  assert_eq!(model.module_by_path("^::app::alpha"), Some(alpha));
}

/// Refusing a nested module leaves the path pool untouched: none of the parent's inherited
/// segments are copied before the child's name is accepted.
#[test]
fn nested_module_refusal_does_not_leak_inherited_path_segments() {
  let (mut builder, app, app_root, dep) = base_builder();
  builder.set_name_limits(8, MAX_ARENA_SYMBOLS);

  let alpha = builder
    .push_module(app, Some(app_root), Some("alpha"), ModuleKind::Directory)
    .expect("5 bytes fit");
  let mid = builder
    .push_module(app, Some(alpha), Some("mid"), ModuleKind::Directory)
    .expect("8 bytes fit exactly");
  let paths_before = builder.model.paths.len();
  assert_eq!(paths_before, 3);

  assert_eq!(
    builder.push_module(app, Some(mid), Some("leaf"), ModuleKind::Directory),
    None
  );
  assert_eq!(
    builder.model.paths.len(),
    paths_before,
    "inherited segments are not appended when interning refuses"
  );

  builder
    .push_module(dep, None, None, ModuleKind::Root)
    .expect("root module interns no name");
  let model = builder.finish();
  assert_modules_ordered_without_placeholders(&model);
  assert_eq!(model.module_by_path("^::app::alpha::mid"), Some(mid));
  assert_eq!(model.module_by_path("^::app::alpha::mid::leaf"), None);
}

/// Spellings landing exactly on the byte and symbol ceilings are accepted; one byte or one symbol
/// past either ceiling is refused.
#[test]
fn module_names_at_exact_ceilings_succeed_and_one_past_refuses() {
  let (mut builder, app, app_root, dep) = base_builder();
  builder.set_name_limits(9, 2);

  let alpha = builder
    .push_module(app, Some(app_root), Some("alpha"), ModuleKind::Directory)
    .expect("5 bytes, 1 symbol");
  let beta = builder
    .push_module(app, Some(app_root), Some("beta"), ModuleKind::Directory)
    .expect("9 bytes, 2 symbols — exact boundary");
  assert!(!builder.names_refused());

  assert_eq!(
    builder.push_module(app, Some(app_root), Some("c"), ModuleKind::Directory),
    None
  );
  assert!(builder.names_refused());

  builder
    .push_module(dep, None, None, ModuleKind::Root)
    .expect("root module interns no name");
  let model = builder.finish();
  assert_modules_ordered_without_placeholders(&model);
  assert_eq!(model.name_count(), 2);
  assert_eq!(model.module_by_path("^::app::alpha"), Some(alpha));
  assert_eq!(model.module_by_path("^::app::beta"), Some(beta));
  assert_eq!(model.module_by_path("^::app::c"), None);
}

/// Even if an empty spelling was legitimately interned earlier as symbol 0, a later ordinary
/// refusal removes only its own unregistered trailing placeholder span and preserves symbol 0.
#[test]
fn ordinary_refusal_drops_only_unregistered_placeholder_even_when_empty_was_interned() {
  let (mut builder, _app, _app_root, dep) = base_builder();
  builder.set_name_limits(0, MAX_ARENA_SYMBOLS);
  assert_eq!(builder.intern(""), Some(Sym::new(0)));
  assert_eq!(builder.intern("nonempty"), None);
  assert!(builder.names_refused());

  builder
    .push_module(dep, None, None, ModuleKind::Root)
    .expect("dep root");
  let model = builder.finish();
  assert_eq!(
    model.name_count(),
    1,
    "genuine symbol 0 (`\"\"`) is preserved while the unregistered refusal slot is dropped"
  );
  assert_eq!(model.name(Sym::new(0)), "");
}

/// Refusing the very first spelling on an empty arena leaves zero spans in the finished model.
#[test]
fn refusing_the_first_spelling_leaves_no_placeholder_span() {
  let (mut builder, app, app_root, dep) = base_builder();
  builder.set_name_limits(0, MAX_ARENA_SYMBOLS);
  assert_eq!(
    builder.push_module(app, Some(app_root), Some("alpha"), ModuleKind::Directory),
    None
  );
  assert!(builder.names_refused());

  builder
    .push_module(dep, None, None, ModuleKind::Root)
    .expect("dep root");
  let model = builder.finish();
  assert_modules_ordered_without_placeholders(&model);
  assert_eq!(model.name_count(), 0);
}
