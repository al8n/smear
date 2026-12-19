use smear_compiler::graphqlx::{
  DefId, Layout, Limits, MemberId, Model, Namespace, Options, Package, SourceFile, Tier,
  analyze as analyze_packages, schema,
};
use tokora::diagnostic::{Diagnose, Location};

use crate::{
  CodegenOptions, DiagnosticKind,
  test_support::{analyze, analyze_with_base, begin},
};

fn waive_query_root() -> CodegenOptions {
  CodegenOptions::new().with_waived([schema::MISSING_QUERY_ROOT_OPERATION_TYPE])
}

fn def_id(model: &Model, canonical: &str) -> DefId {
  model
    .lookup(Namespace::Type, canonical)
    .unwrap_or_else(|| panic!("no type `{canonical}`"))
}

fn member_id(model: &Model, def: DefId, name: &str) -> MemberId {
  let def = model.def(def);
  def
    .fields()
    .into_iter()
    .chain(def.input_fields())
    .chain(def.enum_values())
    .find(|&id| model.member(id).name() == name)
    .unwrap_or_else(|| panic!("no member `{name}`"))
}

fn assert_collision(
  reported: &smear_compiler::graphqlx::Diagnostics,
  later: Location,
  earlier: Location,
) {
  let collisions: Vec<_> = reported
    .iter()
    .filter(|d| d.code() == DiagnosticKind::NameCollision.code())
    .collect();
  assert_eq!(collisions.len(), 1, "{reported:#?}");
  let diagnostic = collisions[0];
  assert_eq!(diagnostic.primary(), later, "{diagnostic:#?}");
  assert_eq!(diagnostic.labels(), 1, "{diagnostic:#?}");
  assert_eq!(
    diagnostic.label(0).expect("earlier label").location(),
    earlier,
    "{diagnostic:#?}"
  );
  let help = diagnostic.help().expect("help");
  assert!(help.contains("@rust(name:"), "{help}");
}

#[test]
fn two_fields_that_become_one_collide() {
  let analysis = analyze(&[("schema.graphqlx", "type User { userID: ID  userId: ID }\n")]);
  let (tables, reported) = begin(&analysis, &waive_query_root());
  let model = analysis.model();
  let user = def_id(model, "^::app::User");
  let first = member_id(model, user, "userID");
  let second = member_id(model, user, "userId");
  assert_collision(
    &reported,
    model.member(second).location(),
    model.member(first).location(),
  );
  assert!(tables.names().member(first).is_some());
  assert!(tables.names().member(second).is_none());
}

#[test]
fn two_variants_that_become_one_collide() {
  let analysis = analyze(&[("schema.graphqlx", "enum Kind { FOO_BAR  FooBar }\n")]);
  let (tables, reported) = begin(&analysis, &waive_query_root());
  let model = analysis.model();
  let kind = def_id(model, "^::app::Kind");
  let first = member_id(model, kind, "FOO_BAR");
  let second = member_id(model, kind, "FooBar");
  assert_collision(
    &reported,
    model.member(second).location(),
    model.member(first).location(),
  );
  assert!(tables.names().variant(first).is_some());
  assert!(tables.names().variant(second).is_none());

  let one_of = analyze(&[(
    "schema.graphqlx",
    "input Pick @oneOf { foo_bar: Int  FooBar: Int }\n",
  )]);
  let (tables, reported) = begin(&one_of, &waive_query_root());
  let model = one_of.model();
  let pick = def_id(model, "^::app::Pick");
  let first = member_id(model, pick, "foo_bar");
  let second = member_id(model, pick, "FooBar");
  assert_collision(
    &reported,
    model.member(second).location(),
    model.member(first).location(),
  );
  assert!(tables.names().variant(first).is_some());
  assert!(tables.names().variant(second).is_none());
}

#[test]
fn a_lowercase_type_and_a_module_of_one_name_collide() {
  let analysis = analyze(&[(
    "schema.graphqlx",
    "mod foo { scalar A }\ntype foo { a: Int }\n",
  )]);
  let (tables, reported) = begin(&analysis, &waive_query_root());
  let model = analysis.model();
  let foo_def = def_id(model, "^::app::foo");
  let foo_mod = model
    .modules()
    .into_iter()
    .find(|&id| {
      model
        .module(id)
        .path()
        .last()
        .is_some_and(|&s| model.name(s) == "foo")
    })
    .expect("module `foo`");
  assert_collision(
    &reported,
    model.def(foo_def).location(),
    model.module(foo_mod).location().expect("module location"),
  );
  assert!(tables.names().def(foo_def).is_none());
  assert!(tables.tree().path_to(model, None, foo_def).is_none());
}

#[test]
fn a_name_that_becomes_no_identifier_collides() {
  // `_id` loses its leading underscore in heck and collides with `id`.
  let analysis = analyze(&[("schema.graphqlx", "type User { id: ID  _id: ID }\n")]);
  let (tables, reported) = begin(&analysis, &waive_query_root());
  let model = analysis.model();
  let user = def_id(model, "^::app::User");
  let first = member_id(model, user, "id");
  let second = member_id(model, user, "_id");
  assert_collision(
    &reported,
    model.member(second).location(),
    model.member(first).location(),
  );
  assert!(tables.names().member(second).is_none());

  // Under SafeIdent's rename `_` -> `__`, `_` collides with a sibling `__`.
  let root: Package<&str> = Package::new("app", Layout::Flat, Tier::Std)
    .with_files([SourceFile::new("schema.graphqlx", "scalar A\n")])
    .with_dependencies(["_", "__"]);
  let deps = [
    Package::new("_", Layout::Flat, Tier::Std)
      .with_files([SourceFile::new("a.graphqlx", "scalar B\n")]),
    Package::new("__", Layout::Flat, Tier::Std)
      .with_files([SourceFile::new("b.graphqlx", "scalar C\n")]),
  ];
  let analysis = analyze_packages(&root, &deps, &Limits::new(), &Options::new());
  let (_, reported) = begin(&analysis, &waive_query_root());
  let collisions: Vec<_> = reported
    .iter()
    .filter(|d| d.code() == DiagnosticKind::NameCollision.code())
    .collect();
  assert_eq!(collisions.len(), 1, "{reported:#?}");

  // A name that truly spells no Rust identifier at all is also `name-collision`.
  let bad_pkg: Package<&str> = Package::new("---", Layout::Flat, Tier::Std)
    .with_files([SourceFile::new("schema.graphqlx", "scalar A\n")]);
  let analysis = analyze_packages(&bad_pkg, &[], &Limits::new(), &Options::new());
  let (tables, reported) = begin(&analysis, &waive_query_root());
  let collisions: Vec<_> = reported
    .iter()
    .filter(|d| d.code() == DiagnosticKind::NameCollision.code())
    .collect();
  assert_eq!(collisions.len(), 1, "{reported:#?}");
  assert!(
    collisions[0]
      .to_string()
      .contains("becomes no Rust identifier"),
    "{}",
    collisions[0]
  );
  assert!(
    tables
      .names()
      .package(analysis.model().root_package())
      .is_none()
  );
}

#[test]
fn two_packages_that_become_one_module_collide() {
  let root: Package<&str> = Package::new("app", Layout::Flat, Tier::Std)
    .with_files([SourceFile::new("schema.graphqlx", "scalar A\n")])
    .with_dependencies(["myPkg", "my_pkg"]);
  let deps = [
    Package::new("myPkg", Layout::Flat, Tier::Std)
      .with_files([SourceFile::new("a.graphqlx", "scalar B\n")]),
    Package::new("my_pkg", Layout::Flat, Tier::Std)
      .with_files([SourceFile::new("b.graphqlx", "scalar C\n")]),
  ];
  let analysis = analyze_packages(&root, &deps, &Limits::new(), &Options::new());
  let (tables, reported) = begin(&analysis, &waive_query_root());
  let model = analysis.model();
  let mut matching: Vec<_> = model
    .packages()
    .into_iter()
    .filter(|&p| matches!(model.package(p).name(), "myPkg" | "my_pkg"))
    .collect();
  matching.sort_by_key(|p| p.get());
  let earlier = crate::tree::package_source(model, matching[0]);
  let later = crate::tree::package_source(model, matching[1]);
  assert_collision(&reported, later, earlier);
  assert!(tables.names().package(matching[0]).is_some());
  assert!(tables.names().package(matching[1]).is_none());
}

#[test]
fn the_escape_resolves_a_collision() {
  let options = waive_query_root();
  let analysis = analyze_with_base(
    &[(
      "schema.graphqlx",
      "use ^::codegen::rust\n\
       mod foo { scalar A }\n\
       type foo @rust(name: \"Foo\") {\n\
         userID: ID\n\
         userId: ID @rust(name: \"alt_user_id\")\n\
       }\n\
       enum Kind {\n\
         FOO_BAR\n\
         FooBar @rust(name: \"FooBarCamel\")\n\
       }\n",
    )],
    &options,
  );
  let (tables, reported) = begin(&analysis, &options);
  assert!(reported.is_empty(), "{reported:#?}");
  let model = analysis.model();
  let foo = def_id(model, "^::app::foo");
  assert_eq!(tables.names().def(foo).unwrap().to_string(), "Foo");
  assert!(tables.tree().path_to(model, None, foo).is_some());
  assert_eq!(
    tables
      .names()
      .member(member_id(model, foo, "userId"))
      .unwrap()
      .to_string(),
    "alt_user_id"
  );
  let kind = def_id(model, "^::app::Kind");
  assert_eq!(
    tables
      .names()
      .variant(member_id(model, kind, "FooBar"))
      .unwrap()
      .to_string(),
    "FooBarCamel"
  );
}
