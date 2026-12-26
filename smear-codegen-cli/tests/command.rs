//! The command over directories made for each test.

use std::{
  fs,
  path::{Path, PathBuf},
  process,
  time::SystemTime,
};

use smear_codegen::{
  Base, BaseForm, BaseNames, CodegenOptions,
  build::{self, Directory, Schema},
  graphqlx::{Layout, Limits, Lowering, Options, Tier, schema},
};
use smear_codegen_cli::{Command, MANIFEST, run};

/// A directory of one test's own, empty.
struct Scratch(PathBuf);

impl Scratch {
  fn new(name: &str) -> Self {
    let path = Path::new(env!("CARGO_TARGET_TMPDIR")).join(name);
    let _ = fs::remove_dir_all(&path);
    fs::create_dir_all(&path).expect("a scratch directory");
    Self(path)
  }

  fn path(&self, file: &str) -> PathBuf {
    self.0.join(file)
  }

  fn write(&self, file: &str, text: &str) {
    let path = self.path(file);
    fs::create_dir_all(path.parent().expect("a parent")).expect("a directory");
    fs::write(path, text).expect("a file");
  }

  fn read(&self, file: &str) -> String {
    fs::read_to_string(self.path(file)).unwrap_or_else(|error| panic!("{file}: {error}"))
  }

  /// Runs `command` over this directory's manifest, and answers the exit code, the standard output
  /// and the standard error.
  fn run(&self, command: Command) -> (u8, String, String) {
    let (mut out, mut err) = (Vec::new(), Vec::new());
    let code = run(command, &self.path(MANIFEST), &mut out, &mut err);
    let text = |bytes| String::from_utf8(bytes).expect("UTF-8");
    (code, text(out), text(err))
  }

  fn modified(&self, file: &str) -> SystemTime {
    fs::metadata(self.path(file))
      .and_then(|metadata| metadata.modified())
      .expect("a modification time")
  }
}

const PACKAGE: &str = "\
[[package]]
name = \"app\"
dir = \"app\"
layout = \"flat\"
tier = \"std\"
";

const OUTPUT: &str = "
[[output]]
file = \"out/app.rs\"
root = \"app\"
";

const SCHEMA: &str = "\
type Query {
  article: Article
}

type Article {
  id: ID!
  title: String!
}
";

/// One package, `app`, of [`SCHEMA`], written to `out/app.rs`.
fn one_output(name: &str) -> Scratch {
  let scratch = Scratch::new(name);
  scratch.write(MANIFEST, &format!("{PACKAGE}{OUTPUT}"));
  scratch.write("app/schema.graphqlx", SCHEMA);
  scratch.write("out/.keep", "");
  scratch
}

const TABLE: &str = "out/app.rs.spans.json";

#[test]
fn the_command_writes_what_a_build_writes() {
  let scratch = Scratch::new("same-bytes");
  let manifest = "\
[[package]]
name = \"app\"
dir = \"app\"
layout = \"directory\"
tier = \"std\"

[[package]]
name = \"legacy\"
dir = \"legacy\"
layout = \"flat\"
tier = \"std\"

[[output]]
file = \"out/app.rs\"
root = \"app\"
waive = [\"smear::schema::missing-query-root-operation-type\"]

[[output]]
file = \"out/legacy.rs\"
root = \"legacy\"
base-form = \"file\"
";
  scratch.write(MANIFEST, manifest);
  scratch.write(
    "app/schema.graphqlx",
    include_str!("../../tests/smear-codegen-fixture/schemas/app/schema.graphqlx"),
  );
  scratch.write(
    "app/models/types.graphqlx",
    include_str!("../../tests/smear-codegen-fixture/schemas/app/models/types.graphqlx"),
  );
  scratch.write(
    "legacy/schema.graphql",
    include_str!("../../tests/smear-codegen-fixture/schemas/legacy/schema.graphql"),
  );
  scratch.write("out/.keep", "");
  let (code, _, err) = scratch.run(Command::Generate);
  assert_eq!(code, 0, "{err}");

  let as_written = CodegenOptions::new().with_defined_at(false);
  let cases = [
    (
      "app",
      Layout::Directory,
      as_written
        .clone()
        .with_waived([schema::MISSING_QUERY_ROOT_OPERATION_TYPE]),
    ),
    (
      "legacy",
      Layout::Flat,
      as_written.with_base_form(BaseForm::File),
    ),
  ];
  for (name, layout, options) in cases {
    let directory =
      Directory::read(name, scratch.path(name), layout, Tier::Std).expect("a directory");
    let generator = Base::new(options);
    let package = directory.package();
    let program = Schema::new(&generator, &package, &[]);
    let file = format!("out/{name}.rs");
    let prepared = build::prepare(&program, &Limits::new(), &Options::new(), Path::new(&file))
      .unwrap_or_else(|failed| panic!("{failed}"));
    assert_eq!(scratch.read(&file), prepared.file(), "{name}");
    assert_eq!(
      Some(scratch.read(&format!("{file}.spans.json")).as_str()),
      prepared.spans(),
      "{name}"
    );
  }
}

#[test]
fn a_second_run_writes_nothing() {
  let scratch = one_output("second-run");
  let (code, out, err) = scratch.run(Command::Generate);
  assert_eq!(code, 0, "{err}");
  assert_eq!(out, format!("wrote out/app.rs\nwrote {TABLE}\n"));

  for crlf in [false, true] {
    if crlf {
      for file in ["out/app.rs", TABLE] {
        scratch.write(file, &scratch.read(file).replace('\n', "\r\n"));
      }
    }
    let before = [scratch.modified("out/app.rs"), scratch.modified(TABLE)];
    let (code, out, err) = scratch.run(Command::Generate);
    assert_eq!(code, 0, "{err}");
    assert_eq!(
      out,
      format!("out/app.rs is up to date\n{TABLE} is up to date\n")
    );
    assert_eq!(
      before,
      [scratch.modified("out/app.rs"), scratch.modified(TABLE)]
    );
  }
}

#[test]
fn each_file_of_an_output_is_judged() {
  let scratch = one_output("each-file");
  assert_eq!(scratch.run(Command::Generate).0, 0);
  scratch.write("app/schema.graphqlx", &format!("# a comment\n{SCHEMA}"));

  let (code, _, err) = scratch.run(Command::Check);
  assert_eq!(code, 1, "{err}");
  assert_eq!(
    err,
    format!("{TABLE} is stale: run smear-codegen generate\n")
  );

  let (code, out, err) = scratch.run(Command::Generate);
  assert_eq!(code, 0, "{err}");
  assert_eq!(out, format!("out/app.rs is up to date\nwrote {TABLE}\n"));
  assert_eq!(scratch.run(Command::Check).0, 0);
}

#[test]
fn check_finds_a_stale_a_missing_and_an_edited_file() {
  let scratch = one_output("check");
  assert_eq!(scratch.run(Command::Generate).0, 0);
  let written = scratch.read("out/app.rs");

  scratch.write(
    "app/schema.graphqlx",
    &SCHEMA.replace("title: String!", "title: String!\n  body: String"),
  );
  let (code, _, err) = scratch.run(Command::Check);
  assert_eq!(code, 1, "{err}");
  assert!(
    err.contains("out/app.rs is stale: run smear-codegen generate\n  first difference at line "),
    "{err}"
  );
  assert_eq!(scratch.read("out/app.rs"), written);
  scratch.write("app/schema.graphqlx", SCHEMA);

  let edited = format!("// edited\n{written}");
  scratch.write("out/app.rs", &edited);
  let (code, _, err) = scratch.run(Command::Check);
  assert_eq!(code, 1, "{err}");
  assert!(err.contains("first difference at line 1,"), "{err}");
  assert_eq!(scratch.read("out/app.rs"), edited);

  fs::remove_file(scratch.path("out/app.rs")).expect("removed");
  let (code, _, err) = scratch.run(Command::Check);
  assert_eq!(code, 1, "{err}");
  assert_eq!(err, "out/app.rs is stale: run smear-codegen generate\n");
  assert!(!scratch.path("out/app.rs").exists());
}

#[test]
fn check_takes_other_line_endings() {
  let scratch = one_output("line-endings");
  assert_eq!(scratch.run(Command::Generate).0, 0);
  for file in ["out/app.rs", TABLE] {
    scratch.write(file, &scratch.read(file).replace('\n', "\r\n"));
  }
  let (code, _, err) = scratch.run(Command::Check);
  assert_eq!(code, 0, "{err}");
  assert_eq!(err, "");
}

#[test]
fn the_manifest_may_stand_anywhere() {
  let scratch = Scratch::new("anywhere");
  scratch.write(&format!("a/b/{MANIFEST}"), &format!("{PACKAGE}{OUTPUT}"));
  scratch.write("a/b/app/schema.graphqlx", SCHEMA);
  scratch.write("a/b/out/.keep", "");
  let status = process::Command::new(env!("CARGO_BIN_EXE_smear-codegen"))
    .current_dir(&scratch.0)
    .args(["--manifest", &format!("a/b/{MANIFEST}"), "generate"])
    .status()
    .expect("the command runs");
  assert_eq!(status.code(), Some(0));
  assert!(scratch.path("a/b/out/app.rs").is_file());
}

#[test]
fn each_mistake_of_the_manifest_is_named() {
  let both = format!("{PACKAGE}{OUTPUT}");
  // A line added after `both` is the manifest's line 10.
  let cases: [(&str, String, &[&str]); 11] = [
    (
      "unknown key",
      format!("{both}colour = true\n"),
      &["unknown field `colour`", "line 10"],
    ),
    (
      "missing dir",
      both.replace("dir = \"app\"\n", ""),
      &["missing field `dir`"],
    ),
    (
      "bad layout",
      both.replace("\"flat\"", "\"tree\""),
      &["unknown variant `tree`", "line 4"],
    ),
    (
      "no such code",
      format!("{both}waive = [\"smear::schema::nothing\"]\n"),
      &[":10: `waive`: smear has no code `smear::schema::nothing`"],
    ),
    (
      "a keyword",
      format!("{both}scope = \"fn\"\n"),
      &[":10: `scope` is not one: `fn`"],
    ),
    (
      "no suffix",
      format!("{both}[output.arguments]\nsuffix = \"a b\"\n"),
      &[":11: `suffix` is one or more ASCII letters, digits or `_`, not `a b`"],
    ),
    (
      "two packages of one name",
      format!("{PACKAGE}{both}"),
      &[":7: two packages are named `app`"],
    ),
    (
      "a dependency that is none",
      format!("{PACKAGE}dependencies = [\"geo\"]\n{OUTPUT}"),
      &[":6: the package `app` depends on `geo`, which is no package"],
    ),
    (
      "an output twice",
      format!("{both}{OUTPUT}"),
      &["would write out/app.rs, which is the output `out/app.rs`"],
    ),
    (
      "over a schema",
      both.replace("out/app.rs", "app/schema.graphqlx"),
      &["which is a file that the package `app` reads"],
    ),
    (
      "over the manifest",
      both.replace("out/app.rs", MANIFEST),
      &["which is the manifest"],
    ),
  ];
  let scratch = one_output("mistakes");
  for (name, manifest, expected) in cases {
    scratch.write(MANIFEST, &manifest);
    let (code, out, err) = scratch.run(Command::Generate);
    assert_eq!(code, 2, "{name}: {err}");
    assert_eq!(out, "", "{name}");
    for text in expected {
      assert!(err.contains(text), "{name}: no `{text}` in {err}");
    }
    assert!(!scratch.path("out/app.rs").exists(), "{name}");
    assert_eq!(scratch.read("app/schema.graphqlx"), SCHEMA, "{name}");
    assert_eq!(scratch.read(MANIFEST), manifest, "{name}");
  }
}

#[test]
fn a_table_turns_the_arguments_structs_on() {
  let scratch = one_output("arguments");
  scratch.write(
    "app/schema.graphqlx",
    "type Query { article(id: ID!): Int }\n",
  );
  for (table, expected) in [
    ("", None),
    ("[output.arguments]\n", Some("QueryArticleArgs")),
    (
      "[output.arguments]\nsuffix = \"Input\"\n",
      Some("QueryArticleInput"),
    ),
  ] {
    scratch.write(MANIFEST, &format!("{PACKAGE}{OUTPUT}{table}"));
    let (code, _, err) = scratch.run(Command::Generate);
    assert_eq!(code, 0, "{err}");
    let file = scratch.read("out/app.rs");
    assert_eq!(file.contains("QueryArticle"), expected.is_some(), "{file}");
    if let Some(name) = expected {
      assert!(file.contains(&format!("pub struct {name} {{")), "{file}");
    }
  }
}

#[test]
fn a_schemas_errors_do_not_stop_the_other_outputs() {
  let scratch = one_output("errors");
  let bad = "[[package]]\nname = \"bad\"\ndir = \"bad\"\nlayout = \"flat\"\ntier = \"std\"\n";
  let manifest =
    format!("{bad}{PACKAGE}\n[[output]]\nfile = \"out/bad.rs\"\nroot = \"bad\"\n{OUTPUT}");
  scratch.write(MANIFEST, &manifest);
  scratch.write("bad/schema.graphqlx", "type Query { a: Missing }\n");

  let (code, _, err) = scratch.run(Command::Generate);
  assert_eq!(code, 1, "{err}");
  assert!(err.contains("schema.graphqlx:1:"), "{err}");
  assert!(!scratch.path("out/bad.rs").exists());
  assert!(scratch.path("out/app.rs").is_file());

  scratch.write(MANIFEST, &manifest.replace("out/app.rs", "nowhere/app.rs"));
  let (code, _, err) = scratch.run(Command::Generate);
  assert_eq!(code, 2, "{err}");
  assert!(
    err.contains("the directory of nowhere/app.rs does not exist"),
    "{err}"
  );
  assert!(!scratch.path("nowhere").exists());
}

#[test]
fn a_limit_can_be_raised() {
  let scratch = one_output("limits");
  scratch.write(
    "app/schema.graphqlx",
    "input P { a: [Int!] = [1, 2, 3] }\ntype Query { f(p: P = {}): Int }\n",
  );
  scratch.write(
    MANIFEST,
    &format!("[analysis]\nmax-value-steps = 1\n\n{PACKAGE}{OUTPUT}"),
  );
  let (code, _, err) = scratch.run(Command::Generate);
  assert_eq!(code, 1, "{err}");
  assert!(err.contains("smear::graphqlx::resource-limit"), "{err}");

  scratch.write(
    MANIFEST,
    &format!("[analysis]\nmax-value-steps = 100000\n\n{PACKAGE}{OUTPUT}"),
  );
  let (code, _, err) = scratch.run(Command::Generate);
  assert_eq!(code, 0, "{err}");

  // The operators of a `const` block have a limit of their own.
  scratch.write(
    "app/schema.graphqlx",
    "input P { a: Int = const { 1 + 2 } }\ntype Query { f(p: P = {}): Int }\n",
  );
  let by = |steps: u32| {
    scratch.write(
      MANIFEST,
      &format!("[analysis]\nmax-expression-steps = {steps}\n\n{PACKAGE}{OUTPUT}"),
    );
    scratch.run(Command::Generate)
  };
  let (code, _, err) = by(1);
  assert_eq!(code, 1, "{err}");
  assert!(err.contains("smear::graphqlx::resource-limit"), "{err}");
  let (code, _, err) = by(1000);
  assert_eq!(code, 0, "{err}");
}

#[test]
fn nothing_says_cargo() {
  let scratch = one_output("cargo");
  // `set_a` takes the name of `a`'s setter, so a warning says which method is left out.
  scratch.write(
    "app/schema.graphqlx",
    "type Row { set_a: Int  a: Int }\ntype Query { r: Row }\n",
  );
  let output = process::Command::new(env!("CARGO_BIN_EXE_smear-codegen"))
    .current_dir(&scratch.0)
    .arg("generate")
    .output()
    .expect("the command runs");
  let text = |bytes| String::from_utf8(bytes).expect("UTF-8");
  let (out, err) = (text(output.stdout), text(output.stderr));
  assert_eq!(output.status.code(), Some(0), "{err}");
  assert!(
    err.contains("warning[smear::codegen::method-dropped]"),
    "{err}"
  );
  for line in out.lines().chain(err.lines()) {
    assert!(!line.starts_with("cargo:"), "{line}");
  }
}

const GRAPHQL: &str = "
[[graphql]]
file = \"out/app.graphql\"
root = \"app\"
";

/// One package, `app`, of [`SCHEMA`], lowered to `out/app.graphql`.
fn one_graphql(name: &str) -> Scratch {
  let scratch = Scratch::new(name);
  scratch.write(MANIFEST, &format!("{PACKAGE}{GRAPHQL}"));
  scratch.write("app/schema.graphqlx", SCHEMA);
  scratch.write("out/.keep", "");
  scratch
}

#[test]
fn graphql_generate_writes_what_prepare_graphql_writes_and_strips_base_directives() {
  let scratch = Scratch::new("graphql-same-bytes");
  let manifest = "\
[[package]]
name = \"app\"
dir = \"app\"
layout = \"flat\"
tier = \"std\"
dependencies = [\"geo\"]

[[package]]
name = \"geo\"
dir = \"geo\"
layout = \"flat\"
tier = \"std\"

[[package]]
name = \"legacy\"
dir = \"legacy\"
layout = \"flat\"
tier = \"std\"

[[output]]
file = \"out/app.rs\"
root = \"app\"

[[graphql]]
file = \"out/app.graphql\"
root = \"app\"

[[graphql]]
file = \"out/legacy.graphql\"
root = \"legacy\"
base-form = \"file\"

[graphql.base-names]
rust = \"rs\"
default-directive = \"def\"
default-literal = \"DefLit\"
";
  scratch.write(MANIFEST, manifest);
  scratch.write(
    "geo/geo.graphqlx",
    "use ^::codegen::rust\n\
     type Point @rust(name: \"GeoPoint\") { x: Int!  y: Int! }\n",
  );
  scratch.write(
    "app/schema.graphqlx",
    "use ^::codegen::rust\n\
     use ^::codegen::default\n\
     use ^::geo::Point\n\
     type Page<T> { items: [T!]! }\n\
     type Query @rust(name: \"Root\") {\n\
       points: Page<Point>\n\
       limit: Int! @default(value: 10)\n\
     }\n",
  );
  scratch.write(
    "legacy/schema.graphql",
    "type Query @rs(name: \"LegacyRoot\") {\n\
       ok: Boolean! @def(value: true)\n\
     }\n",
  );
  scratch.write("out/.keep", "");

  let (code, out, err) = scratch.run(Command::Generate);
  assert_eq!(code, 0, "{err}");
  assert!(out.contains("wrote out/app.graphql\n"), "{out}");
  assert!(out.contains("wrote out/legacy.graphql\n"), "{out}");
  assert!(!scratch.path("out/app.graphql.spans.json").exists());
  assert!(!scratch.path("out/legacy.graphql.spans.json").exists());

  // Compare against `build::prepare_graphql` directly.
  let app_dir = Directory::read("app", scratch.path("app"), Layout::Flat, Tier::Std)
    .unwrap()
    .with_dependencies(["geo"]);
  let geo_dir = Directory::read("geo", scratch.path("geo"), Layout::Flat, Tier::Std).unwrap();
  let app_gen = Base::new(CodegenOptions::new());
  let app_pkg = app_dir.package();
  let geo_pkg = geo_dir.package();
  let app_schema = Schema::new(&app_gen, &app_pkg, core::slice::from_ref(&geo_pkg));
  let expected_app = build::prepare_graphql(
    &app_schema,
    &Limits::new(),
    &Options::new(),
    &Lowering::new(),
  )
  .unwrap();
  let written_app = scratch.read("out/app.graphql");
  assert_eq!(written_app, expected_app.sdl());
  assert!(written_app.contains("type PagePoint {"), "{written_app}");
  for forbidden in ["@rust", "@default", "DefaultLiteral", "directive "] {
    assert!(!written_app.contains(forbidden), "{written_app}");
  }

  let legacy_dir =
    Directory::read("legacy", scratch.path("legacy"), Layout::Flat, Tier::Std).unwrap();
  let legacy_names = BaseNames::new()
    .with_rust("rs")
    .with_default_directive("def")
    .with_default_literal("DefLit");
  let legacy_gen = Base::new(
    CodegenOptions::new()
      .with_base_form(BaseForm::File)
      .with_base_names(legacy_names),
  );
  let legacy_pkg = legacy_dir.package();
  let legacy_schema = Schema::new(&legacy_gen, &legacy_pkg, &[]);
  let expected_legacy = build::prepare_graphql(
    &legacy_schema,
    &Limits::new(),
    &Options::new(),
    &Lowering::new(),
  )
  .unwrap();
  let written_legacy = scratch.read("out/legacy.graphql");
  assert_eq!(written_legacy, expected_legacy.sdl());
  for forbidden in ["@rs", "@def", "DefLit", "directive "] {
    assert!(!written_legacy.contains(forbidden), "{written_legacy}");
  }

  // Second run writes nothing on LF or CRLF.
  for crlf in [false, true] {
    if crlf {
      scratch.write(
        "out/app.graphql",
        &scratch.read("out/app.graphql").replace('\n', "\r\n"),
      );
    }
    let before = scratch.modified("out/app.graphql");
    let (code, out, err) = scratch.run(Command::Generate);
    assert_eq!(code, 0, "{err}");
    assert!(out.contains("out/app.graphql is up to date\n"), "{out}");
    assert_eq!(scratch.modified("out/app.graphql"), before);
  }
}

#[test]
fn graphql_check_finds_stale_missing_and_edited_files() {
  let scratch = one_graphql("graphql-check");
  let (code, _, err) = scratch.run(Command::Generate);
  assert_eq!(code, 0, "{err}");
  let written = scratch.read("out/app.graphql");

  // Matching LF and CRLF both pass.
  assert_eq!(scratch.run(Command::Check).0, 0);
  scratch.write("out/app.graphql", &written.replace('\n', "\r\n"));
  let (code, _, err) = scratch.run(Command::Check);
  assert_eq!(code, 0, "{err}");
  assert_eq!(err, "");
  scratch.write("out/app.graphql", &written);

  // Schema edit makes committed GraphQL stale without modifying it.
  scratch.write(
    "app/schema.graphqlx",
    &SCHEMA.replace("title: String!", "title: String!\n  body: String"),
  );
  let (code, _, err) = scratch.run(Command::Check);
  assert_eq!(code, 1, "{err}");
  assert!(
    err.contains(
      "out/app.graphql is stale: run smear-codegen generate\n  first difference at line "
    ),
    "{err}"
  );
  assert_eq!(scratch.read("out/app.graphql"), written);
  scratch.write("app/schema.graphqlx", SCHEMA);

  // Hand edit makes it stale at line 1.
  let edited = format!("# edited\n{written}");
  scratch.write("out/app.graphql", &edited);
  let (code, _, err) = scratch.run(Command::Check);
  assert_eq!(code, 1, "{err}");
  assert!(err.contains("first difference at line 1,"), "{err}");
  assert_eq!(scratch.read("out/app.graphql"), edited);

  // Missing file fails check without creating it.
  fs::remove_file(scratch.path("out/app.graphql")).expect("removed");
  let (code, _, err) = scratch.run(Command::Check);
  assert_eq!(code, 1, "{err}");
  assert_eq!(
    err,
    "out/app.graphql is stale: run smear-codegen generate\n"
  );
  assert!(!scratch.path("out/app.graphql").exists());
}

#[test]
fn graphql_budgets_in_manifest_are_honored() {
  let scratch = one_graphql("graphql-budgets");
  scratch.write(
    "app/schema.graphqlx",
    "input R<T = Int> { v: [[T]] = [[1]] }\n\
     type Query { f(r: R<Int>): Int }\n",
  );

  // `max-rows`
  scratch.write(MANIFEST, &format!("{PACKAGE}{GRAPHQL}max-rows = 1\n"));
  let (code, _, err) = scratch.run(Command::Generate);
  assert_eq!(code, 1, "{err}");
  assert!(err.contains("smear::graphqlx::resource-limit"), "{err}");
  assert!(err.contains("with_max_rows"), "{err}");
  assert!(!scratch.path("out/app.graphql").exists());

  // `max-text-bytes`
  scratch.write(MANIFEST, &format!("{PACKAGE}{GRAPHQL}max-text-bytes = 8\n"));
  let (code, _, err) = scratch.run(Command::Generate);
  assert_eq!(code, 1, "{err}");
  assert!(err.contains("smear::graphqlx::resource-limit"), "{err}");
  assert!(err.contains("with_max_text_bytes"), "{err}");
  assert!(!scratch.path("out/app.graphql").exists());

  // `max-nesting-depth`
  scratch.write(
    MANIFEST,
    &format!("{PACKAGE}{GRAPHQL}max-nesting-depth = 2\n"),
  );
  let (code, _, err) = scratch.run(Command::Generate);
  assert_eq!(code, 1, "{err}");
  assert!(err.contains("smear::graphqlx::resource-limit"), "{err}");
  assert!(err.contains("with_max_nesting_depth"), "{err}");
  assert!(!scratch.path("out/app.graphql").exists());

  // Raising all three succeeds.
  scratch.write(
    MANIFEST,
    &format!(
      "{PACKAGE}{GRAPHQL}\
       max-rows = 1000\n\
       max-text-bytes = 65536\n\
       max-nesting-depth = 3\n"
    ),
  );
  let (code, _, err) = scratch.run(Command::Generate);
  assert_eq!(code, 0, "{err}");
  assert!(
    scratch
      .read("out/app.graphql")
      .contains("v: [[Int]] = [[1]]")
  );
}

#[test]
fn graphql_validation_refusal_writes_nothing_and_does_not_stop_siblings() {
  let scratch = one_graphql("graphql-invalid");
  let lib = "[[package]]\nname = \"lib\"\ndir = \"lib\"\nlayout = \"flat\"\ntier = \"std\"\n";
  scratch.write("lib/lib.graphqlx", "type Point { x: Int! }\n");
  scratch.write(
    MANIFEST,
    &format!(
      "{lib}{PACKAGE}\
       [[graphql]]\nfile = \"out/lib.graphql\"\nroot = \"lib\"\n\
       {GRAPHQL}"
    ),
  );
  let (code, _, err) = scratch.run(Command::Generate);
  assert_eq!(code, 1, "{err}");
  assert!(
    err.contains("smear::schema::missing-query-root-operation-type"),
    "{err}"
  );
  assert!(!scratch.path("out/lib.graphql").exists());
  assert!(scratch.path("out/app.graphql").is_file());
}

#[test]
fn graphql_manifest_mistakes_and_clashes_are_refused() {
  let both = format!("{PACKAGE}{GRAPHQL}");
  let cases: [(&str, String, &[&str]); 7] = [
    (
      "unknown validate key",
      format!("{both}validate = false\n"),
      &["unknown field `validate`"],
    ),
    (
      "unknown root package",
      both.replace("root = \"app\"", "root = \"missing\""),
      &["has the root `missing`, which is no package"],
    ),
    (
      "bad base-names directive",
      format!("{both}[graphql.base-names]\nrust = \"deprecated\"\n"),
      &["`rust` is a GraphQL name that is none of GraphQL's own directives"],
    ),
    (
      "duplicate graphql output",
      format!("{both}{GRAPHQL}"),
      &["would write out/app.graphql, which is the graphql output `out/app.graphql`"],
    ),
    (
      "clash with rust output",
      format!("{PACKAGE}{OUTPUT}[[graphql]]\nfile = \"out/app.rs\"\nroot = \"app\"\n"),
      &["would write out/app.rs, which is the output `out/app.rs`"],
    ),
    (
      "over a schema file",
      both.replace("out/app.graphql", "app/schema.graphqlx"),
      &["which is a file that the package `app` reads"],
    ),
    (
      "over the manifest",
      both.replace("out/app.graphql", MANIFEST),
      &["which is the manifest"],
    ),
  ];
  let scratch = one_graphql("graphql-mistakes");
  for (name, manifest, expected) in cases {
    scratch.write(MANIFEST, &manifest);
    let (code, out, err) = scratch.run(Command::Generate);
    assert_eq!(code, 2, "{name}: {err}");
    assert_eq!(out, "", "{name}");
    for text in expected {
      assert!(err.contains(text), "{name}: no `{text}` in {err}");
    }
    assert!(!scratch.path("out/app.graphql").exists(), "{name}");
    assert_eq!(scratch.read("app/schema.graphqlx"), SCHEMA, "{name}");
  }
}

#[test]
fn graphql_warnings_never_say_cargo() {
  let scratch = one_graphql("graphql-cargo");
  scratch.write(
    "app/schema.graphqlx",
    "scalar string\ntype Query { s: string }\n",
  );
  let output = process::Command::new(env!("CARGO_BIN_EXE_smear-codegen"))
    .current_dir(&scratch.0)
    .arg("generate")
    .output()
    .expect("the command runs");
  let text = |bytes| String::from_utf8(bytes).expect("UTF-8");
  let (out, err) = (text(output.stdout), text(output.stderr));
  assert_eq!(output.status.code(), Some(0), "{err}");
  assert!(
    err.contains("warning[smear::graphqlx::shadowed-primitive]"),
    "{err}"
  );
  for line in out.lines().chain(err.lines()) {
    assert!(!line.starts_with("cargo:"), "{line}");
  }
}

#[test]
fn an_unreadable_reached_package_stops_all_publication() {
  let scratch = Scratch::new("unreadable-package");
  let manifest = "\
[[package]]
name = \"a\"
dir = \"a\"
layout = \"flat\"
tier = \"std\"

[[package]]
name = \"b\"
dir = \"b\"
layout = \"flat\"
tier = \"std\"

[[output]]
root = \"a\"
file = \"out/a.rs\"

[[graphql]]
root = \"a\"
file = \"b/source.graphql\"

[[graphql]]
root = \"b\"
file = \"out/b.graphql\"
";
  let original_b_source = "type Original { keep: Int }\n";
  scratch.write(MANIFEST, manifest);
  scratch.write("a/schema.graphqlx", "type Query { ok: Int }\n");
  scratch.write("b/source.graphql", original_b_source);
  scratch.write("out/.keep", "");
  fs::write(scratch.path("b/bad.graphqlx"), [0xff, 0xfe, 0xfd]).expect("write invalid UTF-8");

  for command in [Command::Generate, Command::Check] {
    let (code, out, err) = scratch.run(command);
    assert_eq!(code, 2, "{command:?}: {err}");
    assert_eq!(out, "", "{command:?}");
    assert!(err.contains("error: the package `b`"), "{command:?}: {err}");
    assert_eq!(scratch.read("b/source.graphql"), original_b_source);
    assert!(!scratch.path("out/a.rs").exists());
    assert!(!scratch.path("out/b.graphql").exists());
  }
}
