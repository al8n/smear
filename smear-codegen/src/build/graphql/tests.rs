use std::{
  fs, io,
  path::{Path, PathBuf},
};

use smear_compiler::graphqlx::{
  Layout, Limits, Lowering, Member, Options, Package, SourceFile, Tier, schema,
};

use super::{
  build_graphql, check_graphql, prepare_graphql, publish_graphql, write_graphql, write_graphql_into,
};
use crate::{Base, BaseForm, BaseNames, CodegenOptions, Downstream, Scalar, build::Schema};

/// A scratch directory under the system's, made for one test and removed with it.
struct Scratch(PathBuf);

impl Scratch {
  fn new(test: &str) -> Self {
    let dir = std::env::temp_dir().join(format!(
      "smear-codegen-graphql-{test}-{}",
      std::process::id()
    ));
    let _ = fs::remove_dir_all(&dir);
    fs::create_dir_all(&dir).expect("the scratch directory is made");
    Self(dir)
  }

  fn path(&self, name: &str) -> PathBuf {
    self.0.join(name)
  }
}

impl Drop for Scratch {
  fn drop(&mut self) {
    let _ = fs::remove_dir_all(&self.0);
  }
}

fn package<'t>(
  name: &str,
  files: &[(&'t str, &'t str)],
  dependencies: &[&str],
) -> Package<&'t str> {
  Package::new(name, Layout::Flat, Tier::Std)
    .with_files(
      files
        .iter()
        .map(|&(path, text)| SourceFile::new(path, text)),
    )
    .with_dependencies(dependencies)
}

fn entries(dir: &Path) -> Vec<String> {
  let mut names: Vec<String> = fs::read_dir(dir)
    .unwrap()
    .map(|entry| entry.unwrap().file_name().to_string_lossy().into_owned())
    .collect();
  names.sort();
  names
}

/// A stdout whose reader has gone: every write fails.
struct Closed;

impl io::Write for Closed {
  fn write(&mut self, _: &[u8]) -> io::Result<usize> {
    Err(io::Error::new(
      io::ErrorKind::BrokenPipe,
      "the pipe is closed",
    ))
  }

  fn flush(&mut self) -> io::Result<()> {
    Ok(())
  }
}

#[test]
fn prepare_and_write_graphql_match_lowering_sdl_without_span_table() {
  let scratch = Scratch::new("prepare-write");
  let generator = Base::new(CodegenOptions::new());
  let root = package(
    "app",
    &[(
      "schema.graphqlx",
      "type Page<T> { items: [T!]! }\n\
       type User { id: ID!  count: u64 }\n\
       type Query { users: Page<User> }\n",
    )],
    &[],
  );
  let schema = Schema::new(&generator, &root, &[]);
  let lowering = Lowering::new();

  let prepared = prepare_graphql(&schema, &Limits::new(), &Options::new(), &lowering)
    .unwrap_or_else(|failed| panic!("{failed}"));
  assert!(prepared.warnings().is_empty(), "{}", prepared.warnings());

  let analysis = schema.analyze(&Limits::new(), &Options::new());
  let lowered = lowering.lower(&analysis).expect("lowering succeeds");
  assert_eq!(prepared.sdl(), lowered.sdl());
  assert!(prepared.sdl().contains("type PageUser {"));
  assert!(prepared.sdl().contains("scalar U64"));

  let written = write_graphql_into(
    &scratch.0,
    &schema,
    &Limits::new(),
    &Options::new(),
    &lowering,
    "schema.graphql",
  )
  .unwrap_or_else(|failed| panic!("{failed}"));
  assert_eq!(written, scratch.path("schema.graphql"));
  assert_eq!(fs::read_to_string(&written).unwrap(), prepared.sdl());
  assert_eq!(
    entries(&scratch.0),
    ["schema.graphql"],
    "no `.spans.json` is written beside a GraphQL SDL file"
  );
}

#[test]
fn write_graphql_requires_out_dir() {
  if std::env::var_os("OUT_DIR").is_some() {
    return;
  }
  let generator = Base::new(CodegenOptions::new());
  let root = package(
    "app",
    &[("schema.graphqlx", "type Query { ok: Int }\n")],
    &[],
  );
  let schema = Schema::new(&generator, &root, &[]);
  let failed = write_graphql(
    &schema,
    &Limits::new(),
    &Options::new(),
    &Lowering::new(),
    "schema.graphql",
  )
  .expect_err("`OUT_DIR` is not set in library unit tests");
  let text = failed.to_string();
  assert!(text.contains("OUT_DIR"), "{text}");
  assert!(text.contains("write_graphql"), "{text}");
}

#[test]
fn check_graphql_detects_match_crlf_drift_and_missing_file() {
  let scratch = Scratch::new("check");
  let generator = Base::new(CodegenOptions::new());
  let root = package(
    "app",
    &[(
      "schema.graphqlx",
      "type User { id: ID!  name: String! }\n\
       type Query { user: User }\n",
    )],
    &[],
  );
  let schema = Schema::new(&generator, &root, &[]);
  let lowering = Lowering::new();
  let path = scratch.path("schema.graphql");

  // Missing file fails with NotFound.
  let missing = check_graphql(&path, &schema, &Limits::new(), &Options::new(), &lowering)
    .expect_err("missing file fails check");
  assert_eq!(
    missing.io_error().map(io::Error::kind),
    Some(io::ErrorKind::NotFound)
  );
  assert!(missing.to_string().contains("does not exist"), "{missing}");
  assert!(!path.exists());

  // Write, then check matches on both LF and CRLF.
  write_graphql_into(
    &scratch.0,
    &schema,
    &Limits::new(),
    &Options::new(),
    &lowering,
    "schema.graphql",
  )
  .unwrap();
  check_graphql(&path, &schema, &Limits::new(), &Options::new(), &lowering).unwrap();

  let lf = fs::read_to_string(&path).unwrap();
  fs::write(&path, lf.replace('\n', "\r\n")).unwrap();
  check_graphql(&path, &schema, &Limits::new(), &Options::new(), &lowering).unwrap();

  // Drift fails with the first differing line and no I/O error, leaving the file untouched.
  let drifted = lf.replace("name: String!", "name: Int!");
  fs::write(&path, &drifted).unwrap();
  let failed = check_graphql(&path, &schema, &Limits::new(), &Options::new(), &lowering)
    .expect_err("drifted file fails check");
  assert!(failed.io_error().is_none(), "{failed}");
  let text = failed.to_string();
  assert!(
    text.contains("does not match the lowered GraphQL schema"),
    "{text}"
  );
  assert!(text.contains("first difference at line "), "{text}");
  assert!(text.contains("name: String!"), "{text}");
  assert_eq!(fs::read_to_string(&path).unwrap(), drifted);
}

#[test]
fn base_and_downstream_directives_are_stripped_from_lowered_sdl() {
  for (form, custom_names) in [
    (BaseForm::Package, false),
    (BaseForm::Package, true),
    (BaseForm::File, false),
  ] {
    let mut options = CodegenOptions::new().with_base_form(form);
    let (rust_name, default_name, literal_name) = if custom_names {
      let names = BaseNames::new()
        .with_package("cg")
        .with_rust("rs")
        .with_default_directive("def")
        .with_default_literal("DefLit");
      options = options.with_base_names(names);
      ("rs", "def", "DefLit")
    } else {
      ("rust", "default", "DefaultLiteral")
    };

    let downstream = Downstream::new("ext", &options)
      .with_definitions(
        "directive @internal on OBJECT | FIELD_DEFINITION\n\
         scalar UnusedDownstream\n",
      )
      .with_scalar(
        Scalar::new("Money", "rust_decimal::Decimal", Tier::Alloc)
          .with_literal("crate::money")
          .with_view("&str", "crate::money_view"),
      )
      .with_route("^::alloc::string", "String");
    let generator = Base::new(options);

    let (uses, money_ty, internal_dir, rust_dir, default_dir) = match (form, custom_names) {
      (BaseForm::Package, false) => (
        "use ^::codegen::rust\nuse ^::codegen::default\nuse ^::ext::Money\nuse ^::ext::internal\n",
        "Money",
        "internal",
        "rust",
        "default",
      ),
      (BaseForm::Package, true) => (
        "use ^::cg::rs\nuse ^::cg::def\nuse ^::ext::Money\nuse ^::ext::internal\n",
        "Money",
        "internal",
        "rs",
        "def",
      ),
      (BaseForm::File, _) => ("", "Money", "internal", "rust", "default"),
    };
    let source = format!(
      "{uses}\
       scalar Stamp @specifiedBy(url: \"https://example.com/stamp\")\n\
       input Patch @{rust_dir}(presence: true) {{\n\
         note: String @{rust_dir}(name: \"memo\")\n\
       }}\n\
       input Choice @oneOf {{\n\
         a: Int\n\
         b: String\n\
       }}\n\
       enum Status {{\n\
         OPEN @{rust_dir}(name: \"Active\")\n\
         OLD @deprecated(reason: \"use OPEN\")\n\
       }}\n\
       type Query @{rust_dir}(name: \"Root\") @{internal_dir} {{\n\
         total(patch: Patch, choice: Choice): {money_ty}!\n\
         count: Int! @{default_dir}(value: 7)\n\
         status: Status! @{rust_dir}(name: \"state\")\n\
         stamp: Stamp\n\
       }}\n"
    );
    let root = package("app", &[("schema.graphqlx", source.as_str())], &[]);
    let downstreams = [&downstream];
    let schema = Schema::new(&generator, &root, &[]).with_downstreams(&downstreams);

    let prepared = prepare_graphql(&schema, &Limits::new(), &Options::new(), &Lowering::new())
      .unwrap_or_else(|failed| panic!("{form:?} custom={custom_names}: {failed}"));
    let sdl = prepared.sdl();

    // Base and downstream directives, their definitions, `DefaultLiteral`, `@extern`, `@repr`, and
    // unreachable downstream types must not stand in the lowered GraphQL text.
    for forbidden in [
      &format!("@{rust_name}"),
      &format!("@{default_name}"),
      literal_name,
      "@internal",
      "@extern",
      "@repr",
      "directive ",
      "UnusedDownstream",
      "rust_decimal",
    ] {
      assert!(
        !sdl.contains(forbidden),
        "{form:?} custom={custom_names}: unexpected `{forbidden}` in:\n{sdl}"
      );
    }

    // Reached schema definitions and standard GraphQL directives remain intact.
    assert!(sdl.contains("scalar Money\n"), "{sdl}");
    assert!(
      sdl.contains("scalar Stamp @specifiedBy(url: \"https://example.com/stamp\")\n"),
      "{sdl}"
    );
    assert!(sdl.contains("input Choice @oneOf {"), "{sdl}");
    assert!(
      sdl.contains("OLD @deprecated(reason: \"use OPEN\")"),
      "{sdl}"
    );
    assert!(
      sdl.contains("  total(patch: Patch, choice: Choice): Money!\n"),
      "{sdl}"
    );
    assert!(sdl.contains("  count: Int!\n"), "{sdl}");
  }
}

#[test]
fn validation_refusal_returns_error_and_writes_nothing() {
  let scratch = Scratch::new("invalid");
  let existing = scratch.path("existing.graphql");
  fs::write(&existing, "# kept\n").unwrap();

  // 1. A library without a query root is refused even when the generator waives that code for
  // Rust codegen.
  let library =
    Base::new(CodegenOptions::new().with_waived([schema::MISSING_QUERY_ROOT_OPERATION_TYPE]));
  let rootless = package("lib", &[("lib.graphqlx", "type Point { x: Int! }\n")], &[]);
  let lib_schema = Schema::new(&library, &rootless, &[]);
  let failed = write_graphql_into(
    &scratch.0,
    &lib_schema,
    &Limits::new(),
    &Options::new(),
    &Lowering::new(),
    "existing.graphql",
  )
  .expect_err("rootless library cannot be written as a GraphQL schema");
  assert!(
    failed
      .to_string()
      .contains("smear::schema::missing-query-root-operation-type"),
    "{failed}"
  );
  assert_eq!(fs::read_to_string(&existing).unwrap(), "# kept\n");
  assert!(!scratch.path("lib.graphql").exists());

  // `check_graphql` reports the schema error before checking whether a target file exists.
  let checked = check_graphql(
    &scratch.path("missing.graphql"),
    &lib_schema,
    &Limits::new(),
    &Options::new(),
    &Lowering::new(),
  )
  .expect_err("invalid schema fails before file check");
  assert!(checked.io_error().is_none(), "{checked}");
  assert!(
    checked
      .to_string()
      .contains("smear::schema::missing-query-root-operation-type"),
    "{checked}"
  );

  // 2. A lowering that succeeds on its own but produces invalid GraphQL (an object with all its
  // fields left out) is caught by `Lowered::schema()` and writes nothing.
  let generator = Base::new(CodegenOptions::new());
  let root = package(
    "app",
    &[("schema.graphqlx", "type Query { ok: Int }\n")],
    &[],
  );
  let ok_schema = Schema::new(&generator, &root, &[]);
  let empty_query = Lowering::new().without(|member: Member<'_>| member.name() == "ok");
  let failed = write_graphql_into(
    &scratch.0,
    &ok_schema,
    &Limits::new(),
    &Options::new(),
    &empty_query,
    "empty.graphql",
  )
  .expect_err("empty Query object is rejected by Lowered::schema()");
  assert!(
    failed
      .to_string()
      .contains("smear::schema::empty-fields-definition"),
    "{failed}"
  );
  assert!(!scratch.path("empty.graphql").exists());
}

#[test]
fn lowering_budgets_and_warnings_and_stdout_errors_are_honored() {
  let scratch = Scratch::new("budgets");
  let generator = Base::new(CodegenOptions::new());
  let root = package(
    "app",
    &[(
      "schema.graphqlx",
      "input R<T = Int> { v: [[T]] = [[1]] }\n\
       type Query { f(r: R<Int>): Int }\n",
    )],
    &[],
  );
  let schema = Schema::new(&generator, &root, &[]);

  // Tight nesting depth ceiling refuses `[[1]]`, raising it succeeds.
  let tight = Lowering::new().with_max_nesting_depth(2);
  let failed = prepare_graphql(&schema, &Limits::new(), &Options::new(), &tight)
    .expect_err("nesting depth 2 refuses `[[1]]`");
  let text = failed.to_string();
  assert!(text.contains("smear::graphqlx::resource-limit"), "{text}");
  assert!(text.contains("with_max_nesting_depth"), "{text}");

  let loose = Lowering::new().with_max_nesting_depth(3);
  let prepared = prepare_graphql(&schema, &Limits::new(), &Options::new(), &loose)
    .expect("nesting depth 3 accepts `[[1]]`");
  assert!(prepared.sdl().contains("v: [[Int]] = [[1]]"));

  // Truncated diagnostic ceiling still produces a non-empty failure message.
  let bad_root = package(
    "app",
    &[("schema.graphqlx", "type Query { a: Missing }\n")],
    &[],
  );
  let bad_schema = Schema::new(&generator, &bad_root, &[]);
  let failed = prepare_graphql(
    &bad_schema,
    &Limits::new().with_max_diagnostics(0),
    &Options::new(),
    &Lowering::new(),
  )
  .expect_err("invalid schema fails even under ceiling 0");
  assert!(
    failed.to_string().contains("Limits::max_diagnostics"),
    "{failed}"
  );

  // Warnings surface in `PreparedGraphql::warnings()` and as `cargo:warning=` on stdout.
  let warned_root = package(
    "app",
    &[(
      "schema.graphqlx",
      "scalar string\n\
       type Query { s: string }\n",
    )],
    &[],
  );
  let warned_schema = Schema::new(&generator, &warned_root, &[]);
  let prepared = prepare_graphql(
    &warned_schema,
    &Limits::new(),
    &Options::new(),
    &Lowering::new(),
  )
  .expect("warning does not fail lowering");
  assert!(
    prepared
      .warnings()
      .contains("warning[smear::graphqlx::shadowed-primitive]"),
    "{}",
    prepared.warnings()
  );

  let built = build_graphql(
    &warned_schema,
    &Limits::new(),
    &Options::new(),
    &Lowering::new(),
  );
  let failed = publish_graphql(built, &scratch.path("warned.graphql"), &mut Closed)
    .expect_err("closed stdout stops write");
  assert_eq!(
    failed.io_error().map(io::Error::kind),
    Some(io::ErrorKind::BrokenPipe)
  );
  assert!(!scratch.path("warned.graphql").exists());
}

#[test]
fn successful_graphql_lowering_reports_truncated_warnings() {
  let scratch = Scratch::new("truncated-warnings");
  let generator = Base::new(CodegenOptions::new());
  let warned_root = package(
    "app",
    &[(
      "schema.graphqlx",
      "scalar string\n\
       type Query { ok: Int }\n",
    )],
    &[],
  );
  let warned_schema = Schema::new(&generator, &warned_root, &[]);
  let zero = Limits::new().with_max_diagnostics(0);

  let prepared = prepare_graphql(&warned_schema, &zero, &Options::new(), &Lowering::new())
    .expect("warning-only schema succeeds under max_diagnostics(0)");
  assert!(
    prepared.warnings().contains("warning:"),
    "{}",
    prepared.warnings()
  );
  assert!(
    prepared.warnings().contains("Limits::max_diagnostics"),
    "{}",
    prepared.warnings()
  );

  // `publish_graphql` surfaces the same truncation notice as `cargo:warning=` lines.
  let built = build_graphql(&warned_schema, &zero, &Options::new(), &Lowering::new());
  let mut out = Vec::new();
  publish_graphql(built, &scratch.path("schema.graphql"), &mut out).expect("publishing succeeds");
  let printed = String::from_utf8(out).expect("UTF-8 stdout");
  assert!(
    printed.contains("cargo:warning=warning:") && printed.contains("Limits::max_diagnostics"),
    "{printed}"
  );

  // A clean schema with no warnings produces no truncation note even under ceiling 0.
  let clean_root = package(
    "app",
    &[("schema.graphqlx", "type Query { ok: Int }\n")],
    &[],
  );
  let clean_schema = Schema::new(&generator, &clean_root, &[]);
  let clean = prepare_graphql(&clean_schema, &zero, &Options::new(), &Lowering::new())
    .expect("clean schema succeeds");
  assert!(clean.warnings().is_empty(), "{}", clean.warnings());
}
