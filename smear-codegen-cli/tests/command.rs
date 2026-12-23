//! The command over directories made for each test.

use std::{
  fs,
  path::{Path, PathBuf},
  process,
  time::SystemTime,
};

use smear_codegen::{
  Base, BaseForm, CodegenOptions,
  build::{self, Directory, Schema},
  graphqlx::{Layout, Limits, Options, Tier, schema},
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
