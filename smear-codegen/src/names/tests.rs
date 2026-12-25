use smear_compiler::graphqlx::{
  DefId, Layout, Limits, MemberId, Model, Namespace, Options, Package, SourceFile, Tier,
  analyze as analyze_packages, schema,
};

use tokora::diagnostic::Diagnose;

use super::{as_written, is_camel_case, snake, upper_camel};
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

fn field_id(model: &Model, def: DefId, name: &str) -> MemberId {
  let def = model.def(def);
  def
    .fields()
    .into_iter()
    .chain(def.input_fields())
    .chain(def.enum_values())
    .find(|&id| model.member(id).name() == name)
    .unwrap_or_else(|| panic!("no member `{name}`"))
}

#[test]
fn conversions_follow_heck() {
  assert_eq!(snake("userID").unwrap().to_string(), "user_id");
  assert_eq!(snake("HTTPServer").unwrap().to_string(), "http_server");
  assert_eq!(snake("v2Id").unwrap().to_string(), "v2_id");
  assert_eq!(
    upper_camel("IN_PROGRESS").unwrap().to_string(),
    "InProgress"
  );
  assert_eq!(snake("myPackage").unwrap().to_string(), "my_package");
  assert_eq!(
    as_written("user_profile").unwrap().to_string(),
    "user_profile"
  );

  let root: Package<&str> =
    Package::new("myPackage", Layout::Flat, Tier::Std).with_files([SourceFile::new(
      "schema.graphqlx",
      "type user_profile { userID: ID  HTTPServer: String  v2Id: Int }\n\
       enum Status { IN_PROGRESS }\n",
    )]);
  let analysis = analyze_packages(&root, &[], &Limits::new(), &Options::new());
  let (tables, reported) = begin(&analysis, &waive_query_root());
  assert!(reported.is_empty(), "{reported:#?}");
  let model = analysis.model();
  let names = tables.names();

  assert_eq!(
    names.package(model.root_package()).unwrap().to_string(),
    "my_package"
  );
  let profile = def_id(model, "^::myPackage::user_profile");
  assert_eq!(names.def(profile).unwrap().to_string(), "user_profile");
  assert_eq!(
    names
      .member(field_id(model, profile, "userID"))
      .unwrap()
      .to_string(),
    "user_id"
  );
  assert_eq!(
    names
      .member(field_id(model, profile, "HTTPServer"))
      .unwrap()
      .to_string(),
    "http_server"
  );
  assert_eq!(
    names
      .member(field_id(model, profile, "v2Id"))
      .unwrap()
      .to_string(),
    "v2_id"
  );
  let status = def_id(model, "^::myPackage::Status");
  assert_eq!(
    names
      .variant(field_id(model, status, "IN_PROGRESS"))
      .unwrap()
      .to_string(),
    "InProgress"
  );
}

#[test]
fn keywords_are_raw_and_four_take_an_underscore() {
  assert_eq!(snake("type").unwrap().to_string(), "r#type");
  assert_eq!(snake("gen").unwrap().to_string(), "r#gen");
  assert_eq!(as_written("type").unwrap().to_string(), "r#type");
  assert_eq!(as_written("gen").unwrap().to_string(), "r#gen");

  for (raw, expected) in [
    ("self", "self_"),
    ("Self", "Self_"),
    ("super", "super_"),
    ("crate", "crate_"),
    ("_", "__"),
  ] {
    assert_eq!(as_written(raw).unwrap().to_string(), expected, "{raw}");
  }
  assert_eq!(snake("self").unwrap().to_string(), "self_");
  assert_eq!(snake("Self").unwrap().to_string(), "self_");
  assert_eq!(snake("super").unwrap().to_string(), "super_");
  assert_eq!(snake("crate").unwrap().to_string(), "crate_");
  assert_eq!(upper_camel("Self").unwrap().to_string(), "Self_");
  assert_eq!(upper_camel("self").unwrap().to_string(), "Self_");
}

#[test]
fn the_escape_sets_the_name() {
  let options = waive_query_root();
  let analysis = analyze_with_base(
    &[(
      "schema.graphqlx",
      "use ^::codegen::rust\n\
       type RawUser @rust(name: \"User\") {\n\
         rawField: Int @rust(name: \"count\")\n\
       }\n\
       enum Status {\n\
         RAW_DONE @rust(name: \"Finished\")\n\
       }\n\
       input Pick @oneOf {\n\
         raw_id: ID @rust(name: \"Identifier\")\n\
       }\n",
    )],
    &options,
  );
  assert!(analysis.is_ok() || analysis.diagnostics().len() == 1);
  let (tables, reported) = begin(&analysis, &options);
  assert!(reported.is_empty(), "{reported:#?}");
  let model = analysis.model();
  let names = tables.names();

  let user = def_id(model, "^::app::RawUser");
  assert_eq!(names.def(user).unwrap().to_string(), "User");
  assert_eq!(
    names
      .member(field_id(model, user, "rawField"))
      .unwrap()
      .to_string(),
    "count"
  );
  let status = def_id(model, "^::app::Status");
  assert_eq!(
    names
      .variant(field_id(model, status, "RAW_DONE"))
      .unwrap()
      .to_string(),
    "Finished"
  );
  let pick = def_id(model, "^::app::Pick");
  assert_eq!(
    names
      .variant(field_id(model, pick, "raw_id"))
      .unwrap()
      .to_string(),
    "Identifier"
  );
}

#[test]
fn a_type_named_like_a_primitive_or_the_prelude_keeps_its_name() {
  let analysis = analyze(&[(
    "schema.graphqlx",
    "type i32 { a: Int }\ntype Option { a: Int }\ntype Vec { a: Int }\n",
  )]);
  let (tables, reported) = begin(&analysis, &waive_query_root());
  assert!(reported.is_empty(), "{reported:#?}");
  let model = analysis.model();
  let names = tables.names();
  for name in ["i32", "Option", "Vec"] {
    let id = def_id(model, &format!("^::app::{name}"));
    assert_eq!(names.def(id).unwrap().to_string(), name);
  }
}

#[test]
fn the_camel_allow_follows_rustcs_rule() {
  for needs_allow in ["user", "STATUS_ACTIVE", "Foo_1", "Foo__Bar", "self_"] {
    assert!(
      !is_camel_case(needs_allow),
      "{needs_allow} should need allow"
    );
  }
  for clean in ["SKU", "HTTPServer", "User", "Foo1_2", "Self_", "_Foo", "__"] {
    assert!(is_camel_case(clean), "{clean} should not need allow");
  }

  let analysis = analyze(&[(
    "schema.graphqlx",
    "type user { a: Int }\n\
     type STATUS_ACTIVE { a: Int }\n\
     type SKU { a: Int }\n\
     type HTTPServer { a: Int }\n\
     type type { a: Int }\n",
  )]);
  let (tables, reported) = begin(&analysis, &waive_query_root());
  assert!(reported.is_empty(), "{reported:#?}");
  let model = analysis.model();
  let names = tables.names();

  for name in ["user", "STATUS_ACTIVE", "type"] {
    let id = def_id(model, &format!("^::app::{name}"));
    assert!(names.camel_allow(id), "{name} should set camel_allow");
  }
  for name in ["SKU", "HTTPServer"] {
    let id = def_id(model, &format!("^::app::{name}"));
    assert!(!names.camel_allow(id), "{name} should not set camel_allow");
  }
}

#[test]
fn field_rename_colliding_with_phantom_marker_is_refused_on_generic_structs() {
  let options = waive_query_root();
  for escape in ["__phantom", "r#__phantom"] {
    let schema = format!(
      "use ^::codegen::rust\n\
       type Boxed<T> {{ value: T @rust(name: \"{escape}\") }}\n"
    );
    let analysis = analyze_with_base(&[("schema.graphqlx", &schema)], &options);
    let (_, reported) = begin(&analysis, &options);
    assert!(
      reported
        .iter()
        .any(|d| d.code() == DiagnosticKind::NameCollision.code()),
      "escape `{escape}` on generic struct must report name-collision: {reported:#?}"
    );
  }

  // A non-generic struct emits no `__phantom` field, so renaming a field to `__phantom` is valid.
  let non_generic = analyze_with_base(
    &[(
      "schema.graphqlx",
      "use ^::codegen::rust\n\
       type Plain { value: Int @rust(name: \"__phantom\") }\n",
    )],
    &options,
  );
  let (_, reported_plain) = begin(&non_generic, &options);
  assert!(reported_plain.is_empty(), "{reported_plain:#?}");
}

#[test]
fn a_parse_error_meets_a_type() {
  let analysis = analyze(&[(
    "schema.graphqlx",
    "enum Color { RED }\ntype ParseColorError { a: Int }\n",
  )]);
  for (display, expected) in [(true, 1), (false, 0)] {
    let (_, reported) = begin(&analysis, &waive_query_root().with_display(display));
    let collisions = reported
      .iter()
      .filter(|report| report.code() == DiagnosticKind::NameCollision.code())
      .count();
    assert_eq!(collisions, expected, "{display}: {reported:#?}");
  }
}
