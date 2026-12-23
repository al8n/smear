use std::{
  fs,
  path::{Path, PathBuf},
};

use smear_compiler::graphqlx::{
  Def, DefKind, Diagnostic, Layout, Limits, Model, Namespace, Options, Package, SourceFile,
  SourceId, Tier, schema,
};
use syn::parse_quote;
use tokora::{
  SimpleSpan,
  diagnostic::{Code, Location, Severity},
};

use super::*;
use crate::{
  Base, BaseForm, BaseNames, CodegenOptions, DiagnosticKind, Downstream, ExternPackage, GenCx,
  Item, Items, PluginCx, Scalar,
  base::{Place, RustAttrs},
  test_support::begin,
};

/// A scratch directory under the system's, made for one test and removed with it.
struct Scratch(PathBuf);

impl Scratch {
  fn new(test: &str) -> Self {
    let dir = std::env::temp_dir().join(format!("smear-codegen-{test}-{}", std::process::id()));
    let _ = fs::remove_dir_all(&dir);
    fs::create_dir_all(&dir).expect("the scratch directory is made");
    Self(dir)
  }

  fn write(&self, path: &str, text: &str) {
    let file = self.0.join(path);
    fs::create_dir_all(file.parent().unwrap()).unwrap();
    fs::write(file, text).unwrap();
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

fn declared(package: &Package<&str>) -> Vec<String> {
  package
    .dependencies()
    .map(|name| String::from_utf8(name.to_vec()).unwrap())
    .collect()
}

#[test]
fn the_base_joins_as_a_package_that_every_package_declares() {
  let generator = Base::new(CodegenOptions::new());
  let root = package(
    "app",
    &[(
      "schema.graphqlx",
      "use ^::codegen::rust\nuse ^::geo::Point\ntype Query @rust(name: \"Root\") { a: Int }\n",
    )],
    &["geo"],
  );
  let geo = package(
    "geo",
    &[(
      "geo.graphqlx",
      "use ^::codegen::rust\ntype Point @rust(name: \"P\") { x: Int }\n",
    )],
    &[],
  );
  let own = package("own", &[("own.graphqlx", "scalar Own\n")], &["codegen"]);
  let schema = Schema::new(&generator, &root, &[geo, own]);

  assert_eq!(declared(schema.root()), ["geo", "codegen"]);
  let [geo, own, base] = schema.dependencies() else {
    panic!("the dependencies are the two given and the base");
  };
  assert_eq!(declared(geo), ["codegen"]);
  assert_eq!(
    declared(own),
    ["codegen"],
    "a package that declares it is unchanged"
  );
  assert_eq!(base.name(), b"codegen");
  assert_eq!(base.layout(), Layout::Flat);
  assert_eq!(base.tier(), Tier::Alloc);
  assert_eq!(declared(base), Vec::<String>::new());
  let [file] = base.files() else {
    panic!("the base is one file");
  };
  assert_eq!(file.path(), b"codegen.graphqlx");
  assert_eq!(*file.text(), BaseNames::new().text());

  let analysis = schema.analyze(&Limits::new(), &Options::new());
  assert!(analysis.is_ok(), "{:#?}", analysis.diagnostics());
}

#[test]
fn the_base_joins_the_root_as_a_file_in_the_file_form() {
  let generator = Base::new(CodegenOptions::new().with_base_form(BaseForm::File));
  let root = package(
    "app",
    &[(
      "schema.graphqlx",
      "type Query @rust(name: \"Root\") { a: Int }\n",
    )],
    &["geo"],
  );
  let geo = package("geo", &[("geo.graphqlx", "scalar Money\n")], &[]);
  let schema = Schema::new(&generator, &root, core::slice::from_ref(&geo));

  assert_eq!(
    declared(schema.root()),
    ["geo"],
    "no package is added or declared"
  );
  assert_eq!(schema.dependencies().len(), 1);
  let paths: Vec<&[u8]> = schema.root().files().iter().map(SourceFile::path).collect();
  assert_eq!(paths, [b"schema.graphqlx".as_slice(), b"codegen.graphqlx"]);
  assert_eq!(*schema.root().files()[1].text(), BaseNames::new().text());

  let analysis = schema.analyze(&Limits::new(), &Options::new());
  assert!(analysis.is_ok(), "{:#?}", analysis.diagnostics());
  assert!(
    analysis
      .model()
      .lookup(Namespace::Directive, "@^::app::rust")
      .is_some()
  );
}

#[test]
fn a_schema_reads_the_rust_of_its_own_generator() {
  // PG2: the generator's names are the ones the base is rendered under and looked up by.
  let names = BaseNames::new().with_rust("rs");
  let options = CodegenOptions::new()
    .with_base_form(BaseForm::File)
    .with_base_names(names);
  let generator = Base::new(options);
  let root = package(
    "app",
    &[(
      "schema.graphqlx",
      "type Query @rs(name: \"Root\") { a: Int }\n",
    )],
    &[],
  );
  let schema = Schema::new(&generator, &root, &[]);
  let analysis = schema.analyze(&Limits::new(), &Options::new());
  assert!(analysis.is_ok(), "{:#?}", analysis.diagnostics());

  let (tables, reported) = begin(&analysis, generator.options());
  assert!(reported.is_empty(), "{reported:#?}");
  let query = analysis
    .model()
    .lookup(Namespace::Type, "^::app::Query")
    .unwrap();
  let attrs: &RustAttrs = tables.rust_attrs();
  assert_eq!(
    attrs.name(Place::Def(query)).map(ToString::to_string),
    Some(String::from("Root"))
  );
}

#[test]
fn a_directory_reads_sorted_slash_paths() {
  let scratch = Scratch::new("sorted");
  scratch.write("b/c.graphqlx", "scalar C\n");
  scratch.write("a.graphql", "scalar A\n");
  scratch.write(".hidden.graphqlx", "scalar Hidden\n");
  scratch.write(".git/x.graphqlx", "scalar Git\n");
  scratch.write("notes.txt", "not a schema\n");

  let directory = Directory::read("app", &scratch.0, Layout::Flat, Tier::Std)
    .unwrap()
    .with_dependencies(["geo"]);
  let package = directory.package();
  let paths: Vec<String> = package
    .files()
    .iter()
    .map(|file| String::from_utf8(file.path().to_vec()).unwrap())
    .collect();
  assert_eq!(paths, ["a.graphql", "b/c.graphqlx"]);
  assert_eq!(*package.files()[1].text(), "scalar C\n");
  assert_eq!(package.name(), b"app");
  assert_eq!(declared(&package), ["geo"]);
}

#[test]
fn watched_paths_cover_files_and_directories() {
  let scratch = Scratch::new("watched");
  scratch.write("b/c.graphqlx", "scalar C\n");
  scratch.write("a.graphql", "scalar A\n");
  scratch.write("empty/notes.txt", "x\n");

  let directory = Directory::read("app", &scratch.0, Layout::Flat, Tier::Std).unwrap();
  let root = scratch.0.as_path();
  assert_eq!(
    directory.watched(),
    [
      root.to_path_buf(),
      root.join("b"),
      root.join("empty"),
      root.join("a.graphql"),
      root.join("b").join("c.graphqlx"),
    ]
  );
  let lines = directory.rerun_lines().unwrap();
  assert_eq!(lines.len(), 5);
  assert!(
    lines
      .iter()
      .all(|line| line.starts_with("cargo:rerun-if-changed="))
  );
  assert_eq!(
    lines[0],
    format!("cargo:rerun-if-changed={}", root.display())
  );
}

#[cfg(unix)]
#[test]
fn a_symlinked_directory_is_not_followed() {
  let scratch = Scratch::new("symlink");
  scratch.write("real/a.graphqlx", "scalar A\n");
  scratch.write("top.graphqlx", "scalar Top\n");
  std::os::unix::fs::symlink(scratch.0.join("real"), scratch.0.join("link")).unwrap();
  std::os::unix::fs::symlink(
    scratch.0.join("top.graphqlx"),
    scratch.0.join("alias.graphqlx"),
  )
  .unwrap();

  let directory = Directory::read("app", &scratch.0, Layout::Flat, Tier::Std).unwrap();
  let package = directory.package();
  let paths: Vec<&[u8]> = package.files().iter().map(SourceFile::path).collect();
  assert_eq!(
    paths,
    [
      b"alias.graphqlx".as_slice(),
      b"real/a.graphqlx",
      b"top.graphqlx"
    ],
    "the linked directory is skipped, and the linked file is read"
  );
}

#[test]
fn a_directory_that_cannot_be_listed_names_its_path() {
  let scratch = Scratch::new("unlisted");
  let missing = scratch.0.join("nowhere");
  let error = Directory::read("app", &missing, Layout::Flat, Tier::Std).unwrap_err();
  assert_eq!(error.kind(), std::io::ErrorKind::NotFound);
  let text = error.to_string();
  assert!(
    text.starts_with(&format!(
      "could not list the directory {}: ",
      missing.display()
    )),
    "{text}"
  );
  // The operating system's error is kept as the source.
  let source = core::error::Error::source(&error).expect("the source");
  assert!(text.ends_with(&source.to_string()), "{text}");
}

#[cfg(unix)]
#[test]
fn a_dangling_symlink_names_its_path() {
  let scratch = Scratch::new("dangling");
  let link = scratch.0.join("dangling.graphqlx");
  std::os::unix::fs::symlink(scratch.0.join("missing.graphqlx"), &link).unwrap();
  let error = Directory::read("app", &scratch.0, Layout::Flat, Tier::Std).unwrap_err();
  assert_eq!(error.kind(), std::io::ErrorKind::NotFound);
  let text = error.to_string();
  assert!(
    text.starts_with(&format!(
      "could not follow the symlink {}: ",
      link.display()
    )),
    "{text}"
  );
}

#[test]
fn a_file_that_is_not_utf8_names_its_path() {
  let scratch = Scratch::new("utf8");
  fs::write(scratch.0.join("bad.graphqlx"), [0xff, 0xfe]).unwrap();
  let error = Directory::read("app", &scratch.0, Layout::Flat, Tier::Std).unwrap_err();
  assert_eq!(error.kind(), std::io::ErrorKind::InvalidData);
  assert!(error.to_string().contains("bad.graphqlx"), "{error}");
}

/// A generator that waives the query root a library has not.
fn library() -> Base {
  Base::new(CodegenOptions::new().with_waived([schema::MISSING_QUERY_ROOT_OPERATION_TYPE]))
}

#[test]
fn write_into_writes_only_without_errors() {
  let scratch = Scratch::new("write");

  // An ok schema: the file is the one `Schema::generate` writes.
  let generator = library();
  let root = package("app", &[("schema.graphqlx", "scalar Money\n")], &[]);
  let ok = Schema::new(&generator, &root, &[]);
  let path = write_into(
    &scratch.0,
    &ok,
    &Limits::new(),
    &Options::new(),
    "schema.rs",
  )
  .unwrap();
  assert_eq!(path, scratch.0.join("schema.rs"));
  let analysis = ok.analyze(&Limits::new(), &Options::new());
  let expected = ok.generate(&analysis);
  assert_eq!(
    fs::read_to_string(&path).unwrap(),
    expected.file().expect("a file")
  );

  // A schema with an error: `Failed`, and no file.
  let generator = Base::new(CodegenOptions::new());
  let root = package(
    "app",
    &[("schema.graphqlx", "type Query { a: Missing }\n")],
    &[],
  );
  let bad = Schema::new(&generator, &root, &[]);
  let failed = write_into(&scratch.0, &bad, &Limits::new(), &Options::new(), "bad.rs").unwrap_err();
  let text = failed.to_string();
  assert!(
    text.contains("error[smear::schema::undefined-type]"),
    "{text}"
  );
  assert!(text.contains("--> schema.graphqlx:1:17"), "{text}");
  assert!(!scratch.0.join("bad.rs").exists());
}

/// The names of the entries of `dir`, sorted.
fn entries(dir: &std::path::Path) -> Vec<String> {
  let mut names: Vec<String> = fs::read_dir(dir)
    .unwrap()
    .map(|entry| entry.unwrap().file_name().to_string_lossy().into_owned())
    .collect();
  names.sort();
  names
}

#[test]
fn the_file_is_written_whole_or_not_at_all() {
  let scratch = Scratch::new("whole");
  let path = scratch.0.join("out.rs");
  fs::write(&path, "the previous output\n").unwrap();

  // A write that fails partway, as on a full disk, leaves the previous file, and nothing beside it.
  let error = write_whole_with(
    &path,
    |file| {
      std::io::Write::write_all(file, b"half of the ")?;
      Err(std::io::Error::new(
        std::io::ErrorKind::StorageFull,
        "the disk is full",
      ))
    },
    fs::File::sync_all,
  )
  .unwrap_err();
  assert_eq!(error.kind(), std::io::ErrorKind::StorageFull);
  assert!(error.to_string().starts_with("could not write "), "{error}");
  assert_eq!(fs::read_to_string(&path).unwrap(), "the previous output\n");
  assert_eq!(entries(&scratch.0), ["out.rs"]);

  // Every byte written, and the sync refused, as a file system that reports a writeback failure
  // there does: the previous file stays, and nothing beside it.
  let error = write_whole_with(
    &path,
    |file| std::io::Write::write_all(file, b"the whole of the next output\n"),
    |_| {
      Err(std::io::Error::new(
        std::io::ErrorKind::StorageFull,
        "the writeback failed",
      ))
    },
  )
  .unwrap_err();
  assert_eq!(error.kind(), std::io::ErrorKind::StorageFull);
  assert!(error.to_string().starts_with("could not sync "), "{error}");
  assert_eq!(fs::read_to_string(&path).unwrap(), "the previous output\n");
  assert_eq!(entries(&scratch.0), ["out.rs"]);

  // One that succeeds replaces the file, and leaves nothing beside it.
  let generator = library();
  let root = package("app", &[("schema.graphqlx", "scalar Money\n")], &[]);
  let schema = Schema::new(&generator, &root, &[]);
  let written = write_into(
    &scratch.0,
    &schema,
    &Limits::new(),
    &Options::new(),
    "out.rs",
  )
  .unwrap();
  assert_eq!(written, path);
  assert!(
    fs::read_to_string(&path)
      .unwrap()
      .contains("pub enum Scope {}")
  );
  assert_eq!(entries(&scratch.0), ["out.rs", "out.rs.spans.json"]);
}

#[test]
fn the_table_is_written_beside_the_file() {
  let scratch = Scratch::new("beside");
  let generator = library();
  let root = package("app", &[("schema.graphqlx", "type T { a: Int }\n")], &[]);
  let schema = Schema::new(&generator, &root, &[]);
  let limits = Limits::new();
  let path = write_into(&scratch.0, &schema, &limits, &Options::new(), "out.rs").unwrap();
  assert_eq!(entries(&scratch.0), ["out.rs", "out.rs.spans.json"]);
  let file = fs::read_to_string(&path).unwrap();
  let table = fs::read_to_string(scratch.0.join("out.rs.spans.json")).unwrap();
  let output = schema.generate(&schema.analyze(&limits, &Options::new()));
  let expected = output.spans().expect("a table");
  assert!(expected.is_of(&file));
  assert_eq!(table, expected.to_json());

  // A schema with an error leaves the old pair as it was.
  let strict = Base::new(CodegenOptions::new());
  let bad = package(
    "app",
    &[("schema.graphqlx", "type Query { a: Missing }\n")],
    &[],
  );
  let bad = Schema::new(&strict, &bad, &[]);
  write_into(&scratch.0, &bad, &limits, &Options::new(), "out.rs").unwrap_err();
  assert_eq!(entries(&scratch.0), ["out.rs", "out.rs.spans.json"]);
  assert_eq!(fs::read_to_string(&path).unwrap(), file);
  assert_eq!(
    fs::read_to_string(scratch.0.join("out.rs.spans.json")).unwrap(),
    table
  );

  // With the option off, the file is written alone.
  let scratch = Scratch::new("alone");
  let generator = Base::new(
    CodegenOptions::new()
      .with_waived([schema::MISSING_QUERY_ROOT_OPERATION_TYPE])
      .with_span_table(false),
  );
  let schema = Schema::new(&generator, &root, &[]);
  write_into(&scratch.0, &schema, &limits, &Options::new(), "out.rs").unwrap();
  assert_eq!(entries(&scratch.0), ["out.rs"]);
}

#[test]
fn waived_errors_are_not_rendered_beside_a_walk_error() {
  let scratch = Scratch::new("waived");
  // The query root is waived, and the scalar's `@rust(name:)` is a walk error.
  let generator = library();
  let root = package(
    "app",
    &[(
      "schema.graphqlx",
      "use ^::codegen::rust\nscalar Money @rust(name: \"M\")\n",
    )],
    &[],
  );
  let schema = Schema::new(&generator, &root, &[]);
  let failed = write_into(
    &scratch.0,
    &schema,
    &Limits::new(),
    &Options::new(),
    "out.rs",
  )
  .unwrap_err();
  let text = failed.to_string();
  assert!(text.contains("smear::codegen::rust-misuse"), "{text}");
  assert!(!text.contains("missing-query-root"), "{text}");
}

#[test]
fn a_truncated_walk_says_what_it_dropped() {
  let scratch = Scratch::new("truncated");

  // A struct is no map key: one error, which a ceiling of 0 drops, so the failure
  // holds the block alone, and is never blank.
  let generator = Base::new(CodegenOptions::new());
  let root = package(
    "app",
    &[(
      "schema.graphqlx",
      "type Thing implements MapKey { id: ID }\ntype Query { ok: Int }\n",
    )],
    &[],
  );
  let schema = Schema::new(&generator, &root, &[]);
  let limits = Limits::new().with_max_diagnostics(0);
  let failed = write_into(&scratch.0, &schema, &limits, &Options::new(), "out.rs").unwrap_err();
  let text = failed.to_string();
  let target = scratch.0.join("out.rs");
  assert_eq!(
    text,
    format!(
      "error: 1 error and 0 warnings of the generation of {} from the package `app` are not \
       shown: the diagnostic ceiling, `Limits::max_diagnostics`, is 0\n  = help: raise \
       `Limits::max_diagnostics` and build again to see every diagnostic\n",
      target.display()
    )
  );
  assert!(!target.exists());

  // A ceiling of one keeps the warning, which sorts first, and drops the error.
  let root = package(
    "app",
    &[(
      "schema.graphqlx",
      "directive @d(r: WithRef) on FIELD\ninput WithRef { t: TypeRef }\ntype Thing implements MapKey { id: ID }\ntype Query { ok: Int }\n",
    )],
    &[],
  );
  let schema = Schema::new(&generator, &root, &[]);
  let limits = Limits::new().with_max_diagnostics(1);
  let failed = write_into(&scratch.0, &schema, &limits, &Options::new(), "out.rs").unwrap_err();
  let text = failed.to_string();
  assert!(
    text.starts_with("warning[smear::codegen::left-out]"),
    "{text}"
  );
  assert!(
    text.contains("\n\nerror: 1 error and 0 warnings of the generation of "),
    "{text}"
  );
  assert!(!target.exists());
}

#[test]
fn a_written_file_says_what_warnings_were_dropped() {
  // Two input objects left out, each a warning, under a ceiling of one: the file is written, and
  // one warning is not shown.
  let generator = library();
  let root = package(
    "app",
    &[(
      "schema.graphqlx",
      "directive @d(a: A, b: B) on FIELD\ninput A { t: TypeRef }\ninput B { t: TypeRef }\n",
    )],
    &[],
  );
  let schema = Schema::new(&generator, &root, &[]);
  let limits = Limits::new().with_max_diagnostics(1);
  let analysis = schema.analyze(&limits, &Options::new());
  let output = schema.generate(&analysis);
  assert!(output.file().is_some(), "{:#?}", output.diagnostics());
  assert_eq!(output.warning_count(), 2);
  let omitted = Omitted::of(output.diagnostics(), output.warning_count());
  assert_eq!(
    omitted,
    Some(Omitted {
      errors: 0,
      warnings: 1
    })
  );
  let block = omitted
    .expect("a warning is dropped")
    .block(Path::new("out.rs"), "app", 1);
  assert!(
    block.starts_with(
      "warning: 0 errors and 1 warning of the generation of out.rs from the package `app` are not \
       shown"
    ),
    "{block}"
  );

  let scratch = Scratch::new("warned");
  let path = write_into(&scratch.0, &schema, &limits, &Options::new(), "out.rs").unwrap();
  assert!(path.exists());
}

#[test]
fn failed_debugs_as_it_displays() {
  let generator = Base::new(CodegenOptions::new());
  let root = package(
    "app",
    &[("schema.graphqlx", "type Query { a: Missing b: Missing }\n")],
    &[],
  );
  let schema = Schema::new(&generator, &root, &[]);
  let scratch = Scratch::new("debug");
  let failed =
    write_into(&scratch.0, &schema, &Limits::new(), &Options::new(), "x.rs").unwrap_err();
  assert_eq!(format!("{failed:?}"), format!("{failed}"));
  assert!(
    format!("{failed:?}").contains('\n'),
    "a real newline, not an escape"
  );
  assert!(!format!("{failed:?}").contains("\\n"));
  let boxed: Box<dyn core::error::Error> = Box::new(failed);
  assert!(boxed.to_string().contains("undefined-type"));
}

#[test]
fn render_shows_the_code_the_place_the_labels_and_the_help() {
  let root = package(
    "app",
    &[(
      "schema.graphqlx",
      "use ^::geo::Point\ntype Query { a: Point }\n",
    )],
    &["geo"],
  );
  let geo = package(
    "geo",
    &[(
      "schema.graphqlx",
      "type Point {\n  é: Int\n  x: Missing\n}\n",
    )],
    &[],
  );
  let generator = Base::new(CodegenOptions::new());
  let schema = Schema::new(&generator, &root, &[geo]);
  let analysis = schema.analyze(&Limits::new(), &Options::new());
  let texts = schema.bind(&analysis);
  let model = analysis.model();

  // A diagnostic of the dependency's file, with a label in the root's and a help.
  let id = analysis
    .sources()
    .sources()
    .into_iter()
    .find(|&id| {
      texts.path(id) == Some("schema.graphqlx")
        && texts
          .text(id)
          .is_some_and(|text| text.starts_with("type Point"))
    })
    .expect("the dependency's file");
  let root_file = analysis
    .sources()
    .sources()
    .into_iter()
    .find(|&id| {
      texts
        .text(id)
        .is_some_and(|text| text.starts_with("use ^::geo"))
    })
    .expect("the root's file");
  let at = |source: smear_compiler::graphqlx::SourceId, start, end| {
    Location::new(source.get(), SimpleSpan::new(start, end))
  };
  let error = Diagnostic::builder(DiagnosticKind::Unsupported.code(), at(id, 28, 35))
    .message("the message")
    .primary_label("the primary label")
    .label(at(root_file, 34, 39), "the label")
    .label(at(id, 17, 18), "the colon")
    .help("the help")
    .build();
  let warning = Diagnostic::builder(DiagnosticKind::LeftOut.code(), Location::entire(id.get()))
    .severity(Severity::Warning)
    .message("a warning")
    .build();
  let package_source = model
    .package(model.root_package())
    .sources()
    .into_iter()
    .next()
    .unwrap()
    .get();
  let at_package = Diagnostic::builder(
    DiagnosticKind::AnalysisNotOk.code(),
    Location::entire(package_source),
  )
  .message("a whole package")
  .build();
  let list: Diagnostics = [error, warning, at_package].into_iter().collect();

  let rendered = render(&list, &texts, model);
  // The list's own order: by source, a whole source before a span of it.
  let expected = "\
error[smear::codegen::analysis-not-ok]: a whole package
  --> package `app`

warning[smear::codegen::left-out]: a warning
  --> schema.graphqlx in package `geo`

error[smear::codegen::unsupported]: the message
  --> schema.graphqlx:3:6 in package `geo`: the primary label
  --> schema.graphqlx:2:17: the label
  --> schema.graphqlx:2:4 in package `geo`: the colon
  = help: the help
";
  assert_eq!(rendered, expected);
}

#[test]
fn warnings_print_as_cargo_warnings() {
  let generator = library();
  let root = package("app", &[("schema.graphqlx", "scalar Money\n")], &[]);
  let schema = Schema::new(&generator, &root, &[]);
  let analysis = schema.analyze(&Limits::new(), &Options::new());
  let texts = schema.bind(&analysis);
  let source = analysis
    .model()
    .package(analysis.model().root_package())
    .sources()
    .into_iter()
    .nth(1)
    .unwrap()
    .get();
  let list: Diagnostics = [
    Diagnostic::builder(
      DiagnosticKind::LeftOut.code(),
      Location::new(source, SimpleSpan::new(0, 6)),
    )
    .severity(Severity::Warning)
    .message("left out")
    .help("a help")
    .build(),
    Diagnostic::builder(DiagnosticKind::Unsupported.code(), Location::entire(source))
      .message("an error is not a warning")
      .build(),
  ]
  .into_iter()
  .collect();
  let blocks = render::blocks(&list, &texts, analysis.model());
  let lines = warning_lines(&list, &blocks);
  assert_eq!(
    lines,
    [
      "cargo:warning=warning[smear::codegen::left-out]: left out",
      "cargo:warning=  --> schema.graphqlx:1:1",
      "cargo:warning=  = help: a help",
    ]
  );
}

/// A stdout whose reader has gone: every write fails.
struct Closed;

impl std::io::Write for Closed {
  fn write(&mut self, _: &[u8]) -> std::io::Result<usize> {
    Err(std::io::Error::new(
      std::io::ErrorKind::BrokenPipe,
      "the pipe is closed",
    ))
  }

  fn flush(&mut self) -> std::io::Result<()> {
    Ok(())
  }
}

#[test]
fn a_write_to_stdout_that_fails_is_returned() {
  let scratch = Scratch::new("stdout");
  // A warning to print, and no error: the file is not written, and the failure names stdout.
  let generator = library();
  let root = package(
    "app",
    &[(
      "schema.graphqlx",
      "directive @d(r: WithRef) on FIELD\ninput WithRef { t: TypeRef }\n",
    )],
    &[],
  );
  let schema = Schema::new(&generator, &root, &[]);
  let built = build(
    &schema,
    &Limits::new(),
    &Options::new(),
    &scratch.0,
    "out.rs",
  );
  let failed = publish(built, &mut Closed).unwrap_err();
  assert_eq!(
    failed.io_error().map(std::io::Error::kind),
    Some(std::io::ErrorKind::BrokenPipe)
  );
  assert!(failed.rendered().contains("stdout"), "{failed}");
  assert!(!scratch.0.join("out.rs").exists());

  // An error and a warning: the schema's error stands first, and the failure of stdout after it.
  let generator = Base::new(CodegenOptions::new());
  let root = package(
    "app",
    &[(
      "schema.graphqlx",
      "directive @d(r: WithRef) on FIELD\ninput WithRef { t: TypeRef }\ntype Thing implements MapKey { id: ID }\ntype Query { ok: Int }\n",
    )],
    &[],
  );
  let schema = Schema::new(&generator, &root, &[]);
  let built = build(
    &schema,
    &Limits::new(),
    &Options::new(),
    &scratch.0,
    "out.rs",
  );
  let failed = publish(built, &mut Closed).unwrap_err();
  let text = failed.to_string();
  assert!(
    text.starts_with("warning[smear::codegen::left-out]"),
    "{text}"
  );
  assert!(
    text.contains("error[smear::codegen::unsupported]"),
    "{text}"
  );
  assert!(
    text.ends_with("error: could not write the warnings to stdout: the pipe is closed"),
    "{text}"
  );

  // `cargo:rerun-if-changed` lines too.
  scratch.write("a.graphqlx", "scalar A\n");
  let directory = Directory::read("app", &scratch.0, Layout::Flat, Tier::Std).unwrap();
  let error = directory.write_rerun_lines(&mut Closed).unwrap_err();
  assert_eq!(error.kind(), std::io::ErrorKind::BrokenPipe);
  assert!(
    error
      .to_string()
      .starts_with("could not write `cargo:rerun-if-changed` lines to stdout: "),
    "{error}"
  );
}

#[test]
fn a_path_no_line_carries_is_refused_before_any_line() {
  use super::directory::rerun_line;
  use std::{io::ErrorKind, path::Path};

  for (path, why) in [
    ("schema/a\nb.graphqlx", "holds a line break"),
    ("schema/a\rb.graphqlx", "holds a line break"),
    ("schema/a\u{2028}b.graphqlx", "holds a line break"),
    ("schema/a\u{85}b", "holds a line break"),
    ("schema/dir ", "ends in whitespace"),
    ("schema/dir\t", "ends in whitespace"),
    ("schema/dir\u{3000}", "ends in whitespace"),
  ] {
    let error = rerun_line(Path::new(path)).unwrap_err();
    assert_eq!(error.kind(), ErrorKind::InvalidData, "{path:?}");
    let message = error.to_string();
    assert!(
      message.starts_with(&format!("the watched path {:?} {why}", Path::new(path))),
      "{message}"
    );
    // The path is written with its escapes: the message is one line.
    assert!(!message.contains(['\n', '\r']), "{message}");
  }
  // What cargo reads back as written: a leading space, `=` and `#`, and a space inside.
  for path in [
    " schema/a.graphqlx",
    "schema/a=b#c.graphqlx",
    "my schema/a b.graphqlx",
  ] {
    assert_eq!(
      rerun_line(Path::new(path)).unwrap(),
      format!("cargo:rerun-if-changed={path}")
    );
  }

  #[cfg(unix)]
  {
    use std::{ffi::OsStr, os::unix::ffi::OsStrExt};
    let path = Path::new(OsStr::from_bytes(b"schema/a\xffb.graphqlx"));
    let error = rerun_line(path).unwrap_err();
    assert_eq!(error.kind(), ErrorKind::InvalidData);
    assert!(
      error
        .to_string()
        .starts_with("the watched path \"schema/a\\xFFb.graphqlx\" is not UTF-8"),
      "{error}"
    );
  }
}

#[cfg(unix)]
#[test]
fn a_directory_with_a_path_no_line_carries_writes_no_line() {
  // A file whose name holds a line feed: its line would end there and cargo would read a second
  // line from the rest. Every path is checked before the first line is written.
  let scratch = Scratch::new("rerun-newline");
  scratch.write("a.graphqlx", "scalar A\n");
  scratch.write("z\ncargo:rustc-cfg=injected.graphqlx", "scalar Z\n");
  let directory = Directory::read("app", &scratch.0, Layout::Flat, Tier::Std).unwrap();
  let mut out = Vec::new();
  let error = directory.write_rerun_lines(&mut out).unwrap_err();
  assert_eq!(error.kind(), std::io::ErrorKind::InvalidData);
  assert!(error.to_string().contains("holds a line break"), "{error}");
  assert!(out.is_empty(), "{}", String::from_utf8_lossy(&out));
}

#[cfg(target_os = "linux")]
#[test]
fn a_directory_whose_name_is_not_utf8_writes_no_line() {
  // Codex's case: a directory under the package's, which holds no schema file, so that no relative
  // path of a file is read from it. Linux names a directory with any bytes, and `display` would
  // write another name in its line.
  use std::{ffi::OsStr, os::unix::ffi::OsStrExt};
  let scratch = Scratch::new("rerun-not-utf8");
  scratch.write("a.graphqlx", "scalar A\n");
  fs::create_dir(scratch.0.join(OsStr::from_bytes(b"d\xff"))).unwrap();
  let directory = Directory::read("app", &scratch.0, Layout::Flat, Tier::Std).unwrap();
  let mut out = Vec::new();
  let error = directory.write_rerun_lines(&mut out).unwrap_err();
  assert_eq!(error.kind(), std::io::ErrorKind::InvalidData);
  assert!(error.to_string().contains("is not UTF-8"), "{error}");
  assert!(out.is_empty(), "{}", String::from_utf8_lossy(&out));
}

/// A generator that records the name of the thread its `program` hook runs on, and panics there
/// when it is asked to.
struct OnThread {
  options: CodegenOptions,
  name: std::sync::Mutex<Option<String>>,
  panics: bool,
}

impl crate::Generator for OnThread {
  type Options = CodegenOptions;

  fn options(&self) -> &CodegenOptions {
    &self.options
  }

  fn program(&self, _cx: &mut crate::GenCx<'_, '_>, _model: &Model) -> crate::Items {
    assert!(!self.panics, "the generator panicked on purpose");
    *self.name.lock().unwrap() = std::thread::current().name().map(str::to_owned);
    crate::Items::new()
  }
}

#[test]
fn the_build_runs_on_a_thread_of_its_own() {
  let scratch = Scratch::new("thread");
  let generator = OnThread {
    options: CodegenOptions::new().with_waived([schema::MISSING_QUERY_ROOT_OPERATION_TYPE]),
    name: std::sync::Mutex::new(None),
    panics: false,
  };
  let root = package("app", &[("schema.graphqlx", "scalar Money\n")], &[]);
  let schema = Schema::new(&generator, &root, &[]);
  write_into(
    &scratch.0,
    &schema,
    &Limits::new(),
    &Options::new(),
    "out.rs",
  )
  .unwrap();
  assert_eq!(
    generator.name.lock().unwrap().as_deref(),
    Some("smear-codegen")
  );
}

#[test]
#[should_panic(expected = "the generator panicked on purpose")]
fn a_panic_on_the_builds_thread_is_resumed_on_the_callers() {
  let scratch = Scratch::new("panic");
  let generator = OnThread {
    options: CodegenOptions::new().with_waived([schema::MISSING_QUERY_ROOT_OPERATION_TYPE]),
    name: std::sync::Mutex::new(None),
    panics: true,
  };
  let root = package("app", &[("schema.graphqlx", "scalar Money\n")], &[]);
  let schema = Schema::new(&generator, &root, &[]);
  let _ = write_into(
    &scratch.0,
    &schema,
    &Limits::new(),
    &Options::new(),
    "out.rs",
  );
}

/// Each shape that nests deepest for its bytes, `length` bytes long, padded with spaces to that
/// length: its name, the argument of `@rust` it is given to, and its text.
fn shapes(length: usize) -> Vec<(&'static str, &'static str, String)> {
  // `levels` levels of `open`, then `core`, then `levels` of `close`, as many levels as fit.
  let nest = |open: &str, core: &str, close: &str| -> String {
    let levels = (length - core.len()) / (open.len() + close.len());
    let mut text = format!("{}{core}{}", open.repeat(levels), close.repeat(levels));
    text.push_str(&" ".repeat(length - text.len()));
    text
  };
  vec![
    ("a unary chain", "default", nest("!", "true", "")),
    ("a `&` chain in a type", "view", nest("&", "u8", "")),
    ("a `*` chain in a type", "view", nest("*const ", "u8", "")),
    ("nested parentheses", "default", nest("(", "x", ")")),
    ("nested brackets", "default", nest("[", "x", "]")),
    ("nested blocks", "default", nest("{", "x", "}")),
    ("nested generics in a type", "view", nest("A<", "u8", ">")),
    (
      "nested generics in a path",
      "literal",
      nest("a::<", "a", ">"),
    ),
    ("nested closures", "default", nest("||", "x", "")),
  ]
}

/// The schema that gives `text` to `@rust`'s `argument`: a field's default, or a scalar's view or
/// literal constructor.
fn giving(argument: &str, text: &str) -> String {
  let uses = "use ^::codegen::rust\n";
  match argument {
    "default" => format!("{uses}input In {{ f: Int @rust(default: \"{text}\") }}\n"),
    "view" => format!(
      "{uses}scalar S @extern(lang: \"rust\", type: \"s::S\") \
       @rust(view: \"{text}\", via: \"s::v\")\n"
    ),
    _ => {
      format!("{uses}scalar S @extern(lang: \"rust\", type: \"s::S\") @rust(literal: \"{text}\")\n")
    }
  }
}

/// What the generation of `schema` reports, on the build's own thread: each diagnostic's code,
/// where it starts, and its message.
fn reported_on_stack(schema: &str) -> Vec<(Code, Option<usize>, String)> {
  let generator = library();
  let root = package("app", &[("schema.graphqlx", schema)], &[]);
  let built = Schema::new(&generator, &root, &[]);
  on_stack(|| {
    let analysis = built.analyze(&Limits::new(), &Options::new());
    let output = built.generate(&analysis);
    Ok(
      output
        .diagnostics()
        .iter()
        .map(|diagnostic| {
          (
            diagnostic.code(),
            diagnostic.primary().span().map(|span| span.start()),
            diagnostic.to_string(),
          )
        })
        .collect(),
    )
  })
  .unwrap()
}

#[test]
fn a_fragment_at_the_limit_is_read_and_one_byte_longer_is_refused() {
  for (shape, argument, text) in shapes(crate::fragment::LIMIT) {
    assert_eq!(text.len(), crate::fragment::LIMIT, "{shape}");
    let schema = giving(argument, &text);
    let reported = reported_on_stack(&schema);
    assert!(
      !reported
        .iter()
        .any(|(code, ..)| *code == DiagnosticKind::InvalidRustType.code()),
      "{shape} at the limit: {reported:#?}"
    );
  }
  for (shape, argument, text) in shapes(crate::fragment::LIMIT + 1) {
    let schema = giving(argument, &text);
    let reported: Vec<_> = reported_on_stack(&schema)
      .into_iter()
      .filter(|(code, ..)| *code == DiagnosticKind::InvalidRustType.code())
      .collect();
    let [(_, at, message)] = reported.as_slice() else {
      panic!("{shape} one byte over the limit: {reported:#?}");
    };
    // At the string, which starts at its quote.
    assert_eq!(*at, schema.find(&format!("\"{text}")), "{shape}");
    assert!(
      message.contains(&format!(
        "holds {} bytes, past the {}",
        text.len(),
        crate::fragment::LIMIT
      )),
      "{shape}: {message}"
    );
  }
}

#[test]
fn a_fragment_at_the_limit_prints_on_the_builds_stack() {
  // What a later part does with a fragment, in an item it emits: printed by prettyplease at the
  // deepest depth an item is printed at, and published through the one boundary there and past it,
  // where it is laid out from its tokens, each text lexed back and its tokens compared, written by
  // `Display`, the boundary's last net, and dropped, on the build's thread.
  use crate::print::{INDENT, MAX_DEPTH};
  for (shape, argument, text) in shapes(crate::fragment::LIMIT) {
    let (pretty, published, laid_out, displayed) = on_stack(|| {
      let item: syn::Item = match argument {
        "view" => {
          let ty: syn::Type = syn::parse_str(&text).expect("a type");
          syn::parse_quote!(pub type T = #ty;)
        }
        _ => {
          let expr: syn::Expr = syn::parse_str(&text).expect("an expression");
          syn::parse_quote!(pub const _: () = { let _ = #expr; };)
        }
      };
      let tokens = quote::ToTokens::to_token_stream(&item);
      assert!(crate::print::unspellable(&tokens).is_none());
      Ok((
        crate::print::pretty(&item, MAX_DEPTH),
        crate::print::item(&item, &tokens, MAX_DEPTH),
        // The layout's text, which the boundary writes past the deepest depth.
        crate::print::item(&item, &tokens, MAX_DEPTH + 1),
        tokens.to_string(),
      ))
    })
    .unwrap();
    assert!(pretty.is_some(), "{shape}");
    let published = published.unwrap_or_else(|| panic!("{shape} is not published"));
    assert!(published.starts_with(&INDENT.repeat(MAX_DEPTH)), "{shape}");
    assert!(laid_out.is_some(), "{shape}");
    assert!(!displayed.is_empty(), "{shape}");
  }
}

#[test]
fn an_item_at_the_deepest_depth_prints_on_the_builds_stack() {
  use crate::print::{INDENT, MAX_DEPTH};
  let (at, past) = on_stack(|| {
    let unit: syn::Item = syn::parse_quote!(
      pub struct Unit;
    );
    let tokens = quote::ToTokens::to_token_stream(&unit);
    Ok((
      crate::print::item(&unit, &tokens, MAX_DEPTH),
      crate::print::item(&unit, &tokens, MAX_DEPTH + 1),
    ))
  })
  .unwrap();
  assert_eq!(
    at.as_deref(),
    Some(format!("{}pub struct Unit;\n", INDENT.repeat(MAX_DEPTH)).as_str())
  );
  // One deeper, it is laid out from its tokens.
  assert_eq!(
    past.as_deref(),
    Some(format!("{}pub struct Unit;\n", INDENT.repeat(MAX_DEPTH + 1)).as_str())
  );
}

/// The variable that makes a run of this binary the build of
/// [`a_build_that_holds_stdout_completes`], into the directory it names.
const HELD: &str = "SMEAR_CODEGEN_STDOUT_HELD";

#[test]
fn a_build_that_holds_stdout_completes() {
  if let Some(dir) = std::env::var_os(HELD) {
    // A build script that holds stdout's lock across the build, which writes a warning to it.
    let guard = std::io::stdout().lock();
    let generator = library();
    let root = package(
      "app",
      &[(
        "schema.graphqlx",
        "directive @d(r: WithRef) on FIELD\ninput WithRef { t: TypeRef }\n",
      )],
      &[],
    );
    let schema = Schema::new(&generator, &root, &[]);
    write_into(
      Path::new(&dir),
      &schema,
      &Limits::new(),
      &Options::new(),
      "out.rs",
    )
    .expect("the build writes the file");
    drop(guard);
    return;
  }
  // Run in a child of this binary, which a build that waits on the lock would never let end.
  let scratch = Scratch::new("held");
  let mut child = std::process::Command::new(std::env::current_exe().expect("this binary"))
    .args([
      "--exact",
      "build::tests::a_build_that_holds_stdout_completes",
      "--nocapture",
      "--test-threads=1",
    ])
    .env(HELD, &scratch.0)
    .stdout(std::process::Stdio::null())
    .stderr(std::process::Stdio::null())
    .spawn()
    .expect("the child starts");
  let deadline = std::time::Instant::now() + std::time::Duration::from_secs(60);
  let status = loop {
    if let Some(status) = child.try_wait().expect("the child is waited on") {
      break status;
    }
    if std::time::Instant::now() > deadline {
      let _ = child.kill();
      let _ = child.wait();
      panic!("the build that holds stdout's lock did not end in 60 seconds");
    }
    std::thread::sleep(std::time::Duration::from_millis(20));
  };
  assert!(status.success(), "{status}");
  assert!(scratch.0.join("out.rs").exists());
}

#[test]
fn the_base_holds_under_judged_metadata() {
  // A tier rule that judges metadata judges the base's directive arguments, `^::alloc::string`
  // among them, against the tier of the package that defines them. The base's own package is
  // `Alloc`, so a `Core` root applies them all the same.
  let judged = Options::new().with_judged_metadata(true);
  let text =
    "scalar Money @extern(lang: \"rust\", type: \"m::Money\") @rust(literal: \"m::parse\")\n";
  let codes = |analysis: &Analysis| -> Vec<(Code, Option<SourceId>)> {
    analysis
      .diagnostics()
      .iter()
      .map(|diagnostic| {
        (
          diagnostic.code(),
          Some(SourceId::new(diagnostic.primary().source())),
        )
      })
      .collect()
  };
  for (form, tier) in [
    (BaseForm::Package, Tier::Core),
    (BaseForm::Package, Tier::Alloc),
    (BaseForm::Package, Tier::Std),
    (BaseForm::File, Tier::Alloc),
    (BaseForm::File, Tier::Std),
  ] {
    let scratch = Scratch::new(&format!("judged-{form:?}-{tier:?}"));
    let generator = Base::new(
      CodegenOptions::new()
        .with_base_form(form)
        .with_waived([schema::MISSING_QUERY_ROOT_OPERATION_TYPE]),
    );
    let uses = match form {
      BaseForm::Package => "use ^::codegen::rust\n",
      _ => "",
    };
    let file = format!("{uses}{text}");
    let root = Package::new("app", Layout::Flat, tier)
      .with_files([SourceFile::new("schema.graphqlx", file.as_str())]);
    let schema = Schema::new(&generator, &root, &[]);
    let analysis = schema.analyze(&Limits::new(), &judged);
    assert_eq!(
      codes(&analysis)
        .into_iter()
        .map(|(code, _)| code)
        .collect::<Vec<_>>(),
      [schema::MISSING_QUERY_ROOT_OPERATION_TYPE],
      "{form:?}, {tier:?}: {:#?}",
      analysis.diagnostics()
    );
    write_into(&scratch.0, &schema, &Limits::new(), &judged, "out.rs")
      .unwrap_or_else(|failed| panic!("{form:?}, {tier:?}: {failed}"));
  }

  // In the File form the base joins the root, so a `Core` root is refused at the base's own
  // arguments, each a `^::alloc::string`, as `BaseForm::File` says.
  let generator = Base::new(
    CodegenOptions::new()
      .with_base_form(BaseForm::File)
      .with_waived([schema::MISSING_QUERY_ROOT_OPERATION_TYPE]),
  );
  let root = Package::new("app", Layout::Flat, Tier::Core)
    .with_files([SourceFile::new("schema.graphqlx", text)]);
  let schema = Schema::new(&generator, &root, &[]);
  let analysis = schema.analyze(&Limits::new(), &judged);
  let base = analysis
    .model()
    .package(analysis.model().root_package())
    .sources()
    .into_iter()
    .find(|&source| analysis.sources().source(source).path() == "codegen.graphqlx")
    .expect("the base's file");
  let tier = smear_compiler::graphqlx::DiagnosticKind::Tier.code();
  let refused: Vec<_> = codes(&analysis)
    .into_iter()
    .filter(|(code, _)| *code == tier)
    .collect();
  assert_eq!(refused.len(), 6, "{:#?}", analysis.diagnostics());
  assert!(refused.iter().all(|&(_, at)| at == Some(base)));
}

/// The 1-based line and column of byte `offset` in `text`, found the way the first renderer did: a
/// count from byte zero for each location.
fn naive_line_and_column(text: &str, offset: usize) -> (usize, usize) {
  let mut end = offset.min(text.len());
  while !text.is_char_boundary(end) {
    end -= 1;
  }
  let before = &text[..end];
  let line = 1 + before.matches('\n').count();
  let column = 1
    + before
      .rsplit('\n')
      .next()
      .map_or(0, |last| last.chars().count());
  (line, column)
}

#[test]
fn rendering_scans_each_source_once_however_many_diagnostics_stand_in_it() {
  use super::render::counters::RENDERED;
  use crate::locate::counters::SCANNED;

  // A source of some 1 MiB, each line's `é` two bytes, with the diagnostics at its very end.
  let mut text = String::new();
  while text.len() < (1 << 20) {
    text.push_str("# é a comment line\n");
  }
  text.push_str("scalar Last\n");
  let generator = Base::new(CodegenOptions::new());
  let root = package("app", &[("schema.graphqlx", text.as_str())], &[]);
  let schema = Schema::new(&generator, &root, &[]);
  let analysis = schema.analyze(&Limits::new(), &Options::new());
  let texts = schema.bind(&analysis);
  let id = analysis
    .sources()
    .sources()
    .into_iter()
    .find(|&id| {
      texts
        .text(id)
        .is_some_and(|bound| bound.len() == text.len())
    })
    .expect("the root's file");

  // 16,384 locations from the last 2 KiB, deliberately out of order, with an offset inside the
  // `é` of a line and one past the end, and a label on every other diagnostic.
  const COUNT: usize = 16_384;
  let tail = text.len() - 2048;
  let offsets: Vec<usize> = (0..COUNT)
    .map(|index| match index {
      0 => text.len() + 100,
      1 => tail + 3,
      _ => tail + (index * 7919) % 2048,
    })
    .collect();
  let list: Diagnostics = offsets
    .iter()
    .enumerate()
    .map(|(index, &offset)| {
      let at = |offset| Location::new(id.get(), SimpleSpan::new(offset, offset + 1));
      let mut builder = Diagnostic::builder(DiagnosticKind::Unsupported.code(), at(offset))
        .message(format!("d{index}"));
      if index % 2 == 0 {
        builder = builder.label(at(offsets[COUNT - 1 - index]), "l");
      }
      builder.build()
    })
    .collect();
  let held: Vec<Diagnostic> = list.iter().cloned().collect();
  assert_eq!(held.len(), COUNT, "the list holds every diagnostic");

  SCANNED.with(|scanned| scanned.set(0));
  RENDERED.with(|rendered| rendered.set(0));
  let rendered = render(&list, &texts, analysis.model());
  let scanned = SCANNED.with(std::cell::Cell::get);
  // One forward pass up to the furthest offset: never more bytes than the source holds. A rescan
  // for each location would read some 16 GiB.
  assert!(
    scanned <= text.len(),
    "scanned {scanned} bytes of a {} byte source",
    text.len()
  );
  assert!(scanned > text.len() - 4096, "scanned {scanned}");
  assert_eq!(RENDERED.with(std::cell::Cell::get), COUNT);

  // The text is the one the per-location count writes, in the list's order.
  let mut expected = String::new();
  for (index, diagnostic) in list.iter().enumerate() {
    if index != 0 {
      expected.push('\n');
    }
    let span = diagnostic.primary().span().expect("a span");
    let (line, column) = naive_line_and_column(&text, span.start());
    expected.push_str(&format!(
      "error[smear::codegen::unsupported]: {diagnostic}\n  --> schema.graphqlx:{line}:{column}\n"
    ));
    for label in 0..diagnostic.labels() {
      let label = diagnostic.label(label).expect("a label");
      let span = label.location().span().expect("a span");
      let (line, column) = naive_line_and_column(&text, span.start());
      expected.push_str(&format!(
        "  --> schema.graphqlx:{line}:{column}: {}\n",
        label.text()
      ));
    }
  }
  assert!(
    rendered == expected,
    "the rendering differs from the per-location count"
  );
}

#[test]
fn a_failed_build_renders_each_diagnostic_once() {
  use super::render::counters::RENDERED;

  let scratch = Scratch::new("once");
  // A warning and an error, as the stdout test builds them.
  let generator = Base::new(CodegenOptions::new());
  let root = package(
    "app",
    &[(
      "schema.graphqlx",
      "directive @d(r: WithRef) on FIELD\ninput WithRef { t: TypeRef }\ntype Thing implements MapKey { id: ID }\ntype Query { ok: Int }\n",
    )],
    &[],
  );
  let schema = Schema::new(&generator, &root, &[]);
  RENDERED.with(|rendered| rendered.set(0));
  let built = build(
    &schema,
    &Limits::new(),
    &Options::new(),
    &scratch.0,
    "out.rs",
  );
  let rendered = RENDERED.with(std::cell::Cell::get);
  let failed = publish(built, &mut Vec::new()).unwrap_err();
  let text = failed.to_string();
  let warnings = text.matches("\nwarning[").count() + usize::from(text.starts_with("warning["));
  let errors = text.matches("\nerror[").count() + usize::from(text.starts_with("error["));
  assert!(warnings > 0 && errors > 0, "{text}");
  assert_eq!(rendered, warnings + errors, "{text}");
}

#[test]
fn the_build_runs_its_plugins() {
  /// Adds a unit struct beside each object.
  struct Columns;
  impl Plugin for Columns {
    fn name(&self) -> &str {
      "columns"
    }
    fn items(&self, _cx: &mut PluginCx<'_, '_>, def: Def<'_>) -> Items {
      if def.kind() != DefKind::Object {
        return Items::new();
      }
      let name = quote::format_ident!("{}Columns", def.name());
      Items::new().with(Item::syn(def.location(), parse_quote!(pub struct #name;)))
    }
  }
  let scratch = Scratch::new("plugins");
  let generator = Base::new(CodegenOptions::new());
  let root = package(
    "app",
    &[("schema.graphqlx", "type Query { a: Int }\n")],
    &[],
  );
  let schema = Schema::new(&generator, &root, &[]).with_plugins(&[&Columns]);
  assert_eq!(schema.plugins().len(), 1);
  let path = write_into(
    &scratch.0,
    &schema,
    &Limits::new(),
    &Options::new(),
    "app.rs",
  )
  .expect("the build");
  let file = fs::read_to_string(path).expect("the file");
  assert!(file.contains("pub struct QueryColumns;"), "{file}");
}

/// The base under its own options, that drops the fields named `dropped`.
struct Drops(CodegenOptions, &'static str);

impl Generator for Drops {
  type Options = CodegenOptions;

  fn options(&self) -> &CodegenOptions {
    &self.0
  }

  fn field(
    &self,
    cx: &mut crate::GenCx<'_, '_>,
    owner: Def<'_>,
    field: smear_compiler::graphqlx::Member<'_>,
  ) -> Option<vitrina_codegen::FieldModel> {
    if field.name() == self.1 {
      return None;
    }
    cx.default_field(self, owner, field)
  }
}

const TWO: &str = "use ^::codegen::rust\n\
                   type Row { note: Int  a: Int @rust(name: \"b\") }\ntype Query { r: Row }\n";

/// Builds the trees that `runs` makes of [`TWO`], and publishes them in `scratch`.
fn two(
  scratch: &Scratch,
  text: &str,
  runs: impl FnOnce(&mut Runs<'_>),
) -> Result<Vec<PathBuf>, Failed> {
  let generator = Base::new(CodegenOptions::new());
  let root = package("app", &[("schema.graphqlx", text)], &[]);
  let schema = Schema::new(&generator, &root, &[]);
  let built = build_runs(&schema, &Limits::new(), &Options::new(), &scratch.0, runs);
  publish(built, &mut Vec::new())
}

#[test]
fn several_trees_from_one_analysis() {
  let scratch = Scratch::new("several");
  let paths = two(&scratch, TWO, |runs| {
    let first = Base::new(CodegenOptions::new());
    let row = runs
      .analysis()
      .model()
      .lookup(Namespace::Type, "^::app::Row")
      .expect("`Row`");
    let mut plan = crate::Plan::new(runs.analysis());
    plan.at(parse_quote!(crate::rows));
    let rows = runs
      .run("rows.rs", Run::new(&first).with_plan(plan))
      .expect("a record");
    // Made apart, under the same names.
    let second = Base::new(CodegenOptions::new());
    let mut plan = crate::Plan::new(runs.analysis());
    plan.find_in(row, &rows);
    assert!(
      runs
        .run("api.rs", Run::new(&second).with_plan(plan))
        .is_some()
    );
    assert!(runs.run("whole.rs", Run::new(&second)).is_some());
  })
  .unwrap();
  let names = ["rows.rs", "api.rs", "whole.rs"].map(|name| scratch.0.join(name));
  assert_eq!(paths, names);
  let [rows, api, whole] = names.map(|path| fs::read_to_string(path).unwrap());
  assert!(rows.contains("fn with_b(") && whole.contains("fn with_b("));
  assert!(!api.contains("pub struct Row") && api.contains("crate::rows::app::Row"));
  assert!(scratch.0.join("api.rs.spans.json").exists());
}

#[test]
fn each_tree_has_its_table() {
  let scratch = Scratch::new("tables");
  let base = Base::new(CodegenOptions::new());
  let paths = two(&scratch, TWO, |runs| {
    let drops = Drops(CodegenOptions::new(), "note");
    assert!(runs.run("rows.rs", Run::new(&drops)).is_some());
    assert!(runs.run("api.rs", Run::new(&base)).is_some());
  })
  .unwrap();
  let sizes: Vec<usize> = paths
    .iter()
    .map(|path| {
      let bytes = fs::read(path).unwrap().len();
      let table = fs::read_to_string(table_beside(path)).unwrap();
      assert!(
        table.contains(&format!("\"bytes\":{bytes},")),
        "{path:?}: {bytes}"
      );
      bytes
    })
    .collect();
  assert_ne!(sizes[0], sizes[1]);
  assert_eq!(fs::read_dir(&scratch.0).unwrap().count(), 4);

  let scratch = Scratch::new("no-tables");
  let refused = two(&scratch, TWO, |runs| {
    assert!(runs.run("rows.rs", Run::new(&base)).is_some());
    let model = runs.analysis().model();
    let row = model.lookup(Namespace::Type, "^::app::Row").expect("`Row`");
    let mut plan = crate::Plan::new(runs.analysis());
    plan.skip(row);
    assert!(
      runs
        .run("api.rs", Run::new(&base).with_plan(plan))
        .is_none()
    );
  });
  assert!(refused.is_err());
  assert_eq!(fs::read_dir(&scratch.0).unwrap().count(), 0);
}

/// The base, whose tree has beside `Fee` what a plan holds one as.
struct Refs(CodegenOptions);

impl Generator for Refs {
  type Options = CodegenOptions;

  fn options(&self) -> &CodegenOptions {
    &self.0
  }

  fn extra_items(&self, _cx: &mut GenCx<'_, '_>, def: Def<'_>) -> Items {
    if def.name() != "Fee" {
      return Items::new();
    }
    let item = parse_quote!(
      #[derive(Debug, Clone)]
      pub struct FeeRef;
    );
    Items::new().with(Item::syn(def.location(), item))
  }
}

#[test]
fn a_marker_of_another_crate_has_one_impl_in_a_build() {
  let scratch = Scratch::new("marker");
  let ops = ExternPackage::new("ops", parse_quote!(::ops));
  let owner = Refs(CodegenOptions::new().with_extern_packages([ops]));
  let text = "scalar Cents implements ^::ops::Sortable & ^::ops::Tag<Int> & ^::ops::Tag<Int!> \
              @extern(lang: \"rust\", type: \"crate::Cents\")\n\
              type Fee implements ^::ops::Sortable { c: Cents }\ntype Query { fee: Fee }\n";
  let root = package("app", &[("schema.graphqlx", text)], &["ops"]);
  let ops = package(
    "ops",
    &[(
      "schema.graphqlx",
      "interface Sortable @marker\ninterface Tag<X> @marker\n",
    )],
    &[],
  );
  let dependencies = [ops];
  let schema = Schema::new(&owner, &root, &dependencies);
  let built = build_runs(
    &schema,
    &Limits::new(),
    &Options::new(),
    &scratch.0,
    |runs| {
      for name in ["first", "second", "third"] {
        let model = runs.analysis().model();
        let fee = model.lookup(Namespace::Type, "^::app::Fee").expect("`Fee`");
        let root = quote::format_ident!("{name}");
        let mut plan = crate::Plan::new(runs.analysis());
        plan
          .at(parse_quote!(crate::#root))
          .hold_as(fee, crate::HeldType::beside(parse_quote!(FeeRef)));
        let run = Run::new(&owner).with_plan(plan);
        assert!(runs.run(&format!("{name}.rs"), run).is_some());
      }
    },
  );
  let texts: Vec<String> = publish(built, &mut Vec::new())
    .unwrap()
    .iter()
    .map(|path| fs::read_to_string(path).unwrap())
    .collect();
  let counts = |line: &str| -> Vec<usize> {
    let texts = texts.iter();
    texts.map(|text| text.matches(line).count()).collect()
  };
  assert_eq!(
    counts("impl ::ops::Sortable for crate::Cents {}"),
    [1, 0, 0]
  );
  // Each of the two that a marker with a parameter has.
  assert_eq!(counts("impl ::ops::Tag<"), [2, 0, 0]);
  assert_eq!(
    counts("impl ::ops::Sortable for self::app::FeeRef {}"),
    [1, 1, 1]
  );
  assert_eq!(
    counts("impl ::ops::Sortable for super::app::Fee {}"),
    [1, 1, 1]
  );
}

#[test]
fn a_run_that_names_the_base_otherwise_is_refused() {
  let scratch = Scratch::new("otherwise");
  let failed = two(&scratch, TWO, |runs| {
    let first = Base::new(CodegenOptions::new());
    assert!(runs.run("rows.rs", Run::new(&first)).is_some());
    let names = BaseNames::new().with_rust("native");
    let second = Base::new(CodegenOptions::new().with_base_names(names));
    assert!(runs.run("api.rs", Run::new(&second)).is_none());
  })
  .unwrap_err();
  assert!(
    failed.rendered().contains("so it would read no `@rust`"),
    "{failed}"
  );
  assert!(!scratch.0.join("rows.rs").exists());
}

#[test]
fn one_refused_run_writes_nothing() {
  let scratch = Scratch::new("refused");
  // The first run warns of a dropped method, and the second is refused.
  let text = "type Row { set_a: Int  a: Int }\ntype Query { r: Row }\n";
  let failed = two(&scratch, text, |runs| {
    let first = Base::new(CodegenOptions::new());
    assert!(runs.run("rows.rs", Run::new(&first)).is_some());
    let row = runs
      .analysis()
      .model()
      .lookup(Namespace::Type, "^::app::Row")
      .expect("`Row`");
    let mut plan = crate::Plan::new(runs.analysis());
    plan.skip(row);
    assert!(
      runs
        .run("api.rs", Run::new(&first).with_plan(plan))
        .is_none()
    );
  })
  .unwrap_err();
  let text = failed.rendered();
  assert!(
    text.contains("warning[smear::codegen::method-dropped]"),
    "{text}"
  );
  assert!(
    text.contains("error[smear::codegen::unsupported]"),
    "{text}"
  );
  assert_eq!(fs::read_dir(&scratch.0).unwrap().count(), 0);
}

#[test]
fn a_report_of_two_runs_is_shown_once() {
  let generator = Base::new(CodegenOptions::new());
  let text = "type Row { set_a: Int  a: Int }\ntype Query { r: Row }\n";
  let root = package("app", &[("schema.graphqlx", text)], &[]);
  let schema = Schema::new(&generator, &root, &[]);
  let lines = |names: &[&str]| {
    let built = build_runs(
      &schema,
      &Limits::new(),
      &Options::new(),
      Path::new("out"),
      |runs| {
        for name in names {
          assert!(runs.run(name, Run::new(&generator)).is_some());
        }
      },
    );
    built.lines
  };
  let one = lines(&["a.rs"]);
  assert!(!one.is_empty());
  assert_eq!(lines(&["a.rs", "b.rs"]), one);
}

#[test]
fn a_hook_of_one_run_changes_no_other() {
  let scratch = Scratch::new("hooks");
  let paths = two(&scratch, TWO, |runs| {
    let drops = Drops(CodegenOptions::new(), "note");
    assert!(runs.run("rows.rs", Run::new(&drops)).is_some());
    let whole = Base::new(CodegenOptions::new());
    assert!(runs.run("api.rs", Run::new(&whole)).is_some());
  })
  .unwrap();
  let texts: Vec<String> = paths
    .iter()
    .map(|path| fs::read_to_string(path).unwrap())
    .collect();
  assert!(!texts[0].contains("fn with_note(") && texts[1].contains("fn with_note("));
}

#[test]
#[should_panic(expected = "two runs of this build write the file `a.rs`")]
fn a_file_name_given_twice_panics() {
  let scratch = Scratch::new("twice");
  let _ = two(&scratch, TWO, |runs| {
    let base = Base::new(CodegenOptions::new());
    runs.run("a.rs", Run::new(&base));
    runs.run("a.rs", Run::new(&base));
  });
}

#[test]
#[should_panic(expected = "the schema has plugins of its own")]
fn a_schema_with_plugins_of_its_own_panics() {
  /// Adds nothing.
  struct Nothing;
  impl Plugin for Nothing {
    fn name(&self) -> &str {
      "nothing"
    }
  }
  let generator = Base::new(CodegenOptions::new());
  let root = package("app", &[("schema.graphqlx", TWO)], &[]);
  let schema = Schema::new(&generator, &root, &[]).with_plugins(&[&Nothing]);
  let _ = write_runs_into(
    Path::new("out"),
    &schema,
    &Limits::new(),
    &Options::new(),
    |_| {},
  );
}

/// The downstream `query`, of one scalar, `Money`.
fn query(options: &CodegenOptions) -> Downstream {
  Downstream::new("query", options).with_scalar(Scalar::new(
    "Money",
    "rust_decimal::Decimal",
    Tier::Alloc,
  ))
}

/// The options of a library: no query root, and in `form`.
fn library_in(form: BaseForm) -> CodegenOptions {
  CodegenOptions::new()
    .with_base_form(form)
    .with_waived([schema::MISSING_QUERY_ROOT_OPERATION_TYPE])
}

/// The file generated for `schema`, or what refused it, rendered.
fn generated(schema: &Schema<'_, Base>) -> Result<String, String> {
  let analysis = schema.analyze(&Limits::new(), &Options::new());
  let output = schema.generate(&analysis);
  match output.file() {
    Some(file) => Ok(file.to_string()),
    None => {
      let mut all: Diagnostics = analysis.diagnostics().iter().cloned().collect();
      all.merge(output.diagnostics().iter().cloned().collect());
      Err(render(&all, &schema.bind(&analysis), analysis.model()))
    }
  }
}

#[test]
fn a_scalar_reaches_the_root_and_a_dependency() {
  let options = library_in(BaseForm::Package);
  let query = query(&options);
  let generator = Base::new(options);
  let root = package(
    "app",
    &[(
      "schema.graphqlx",
      "use ^::geo::Point\ntype Cart { total: ^::query::Money!  at: Point }\n",
    )],
    &["geo"],
  );
  let geo = package(
    "geo",
    &[(
      "geo.graphqlx",
      "use ^::query::Money\ntype Point { fee: Money! }\n",
    )],
    &[],
  );
  let downstreams = [&query];
  let schema =
    Schema::new(&generator, &root, core::slice::from_ref(&geo)).with_downstreams(&downstreams);
  assert_eq!(declared(schema.root()), ["geo", "codegen", "query"]);
  let [geo, base, added] = schema.dependencies() else {
    panic!("the given dependency, the base and the downstream");
  };
  assert_eq!(declared(geo), ["codegen", "query"]);
  assert_eq!(declared(base), Vec::<String>::new());
  assert_eq!(added.name(), b"query");
  assert_eq!(added.tier(), Tier::Std);
  assert_eq!(declared(added), ["codegen"]);
  let file = generated(&schema).unwrap_or_else(|refused| panic!("{refused}"));
  assert!(file.contains("rust_decimal::Decimal"), "{file}");
}

#[test]
fn the_file_form_adds_two_files() {
  let options = library_in(BaseForm::File);
  let query = query(&options).with_route("String", "i64");
  let generator = Base::new(options);
  let root = package(
    "app",
    &[(
      "schema.graphql",
      "type Cart { total: Money!  name: String }\n",
    )],
    &[],
  );
  let downstreams = [&query];
  let schema = Schema::new(&generator, &root, &[]).with_downstreams(&downstreams);
  let paths: Vec<&[u8]> = schema.root().files().iter().map(SourceFile::path).collect();
  assert_eq!(
    paths,
    [
      b"schema.graphql".as_slice(),
      b"codegen.graphqlx",
      b"query-builtin.graphqlx",
      b"query-routes.graphqlx",
    ]
  );
  assert!(schema.dependencies().is_empty());
}

#[test]
fn two_downstreams_in_the_file_form() {
  let options = library_in(BaseForm::File);
  let query = query(&options);
  let wire = Downstream::new("wire", &options).with_scalar(Scalar::new("Raw", "u8", Tier::Core));
  let generator = Base::new(options);
  let root = package(
    "app",
    &[("schema.graphql", "type Cart { total: Money!  raw: Raw! }\n")],
    &[],
  );
  let downstreams = [&query, &wire];
  let schema = Schema::new(&generator, &root, &[]).with_downstreams(&downstreams);
  let file = generated(&schema).unwrap_or_else(|refused| panic!("{refused}"));
  assert!(file.contains("rust_decimal::Decimal"), "{file}");
}

#[test]
fn routes_alone_add_no_package() {
  for (form, of) in [(BaseForm::Package, "string"), (BaseForm::File, "String")] {
    let options = CodegenOptions::new().with_base_form(form);
    let routed = Downstream::new("query", &options).with_route(of, "i64");
    let generator = Base::new(options);
    let root = package(
      "app",
      &[("schema.graphqlx", "type Query { name: String! }\n")],
      &[],
    );
    let downstreams = [&routed];
    let schema = Schema::new(&generator, &root, &[]).with_downstreams(&downstreams);
    assert!(
      schema
        .dependencies()
        .iter()
        .all(|one| one.name() != b"query"),
      "{form:?}"
    );
    let file = generated(&schema).unwrap_or_else(|refused| panic!("{form:?}: {refused}"));
    assert!(file.contains("i64"), "{form:?}: {file}");
  }
}

#[test]
fn a_route_holds_everywhere_but_where_a_position_says() {
  let options = CodegenOptions::new();
  let routed = Downstream::new("query", &options).with_route("string", "::std::string::String");
  let generator = Base::new(options);
  let root = package(
    "app",
    &[(
      "schema.graphqlx",
      "use ^::geo::Point\ntype Query { own: string! @repr(lang: \"rust\", type: \"crate::Own\")  \
       at: Point }\n",
    )],
    &["geo"],
  );
  let geo = package(
    "geo",
    &[("geo.graphqlx", "type Point { label: string! }\n")],
    &[],
  );
  let downstreams = [&routed];
  let schema =
    Schema::new(&generator, &root, core::slice::from_ref(&geo)).with_downstreams(&downstreams);
  let file = generated(&schema).unwrap_or_else(|refused| panic!("{refused}"));
  assert!(file.contains("::std::string::String"), "{file}");
  assert!(file.contains("crate::Own"), "{file}");
}

#[test]
fn a_library_takes_a_route() {
  let text = "type Cart { name: string! }\n";
  for (waived, takes) in [
    (
      vec![
        schema::MISSING_QUERY_ROOT_OPERATION_TYPE,
        schema::SCHEMA_EXTENSION_WITHOUT_SCHEMA,
      ],
      true,
    ),
    (vec![schema::MISSING_QUERY_ROOT_OPERATION_TYPE], false),
  ] {
    let options = CodegenOptions::new().with_waived(waived);
    let routed = Downstream::new("query", &options).with_route("string", "::std::string::String");
    let generator = Base::new(options);
    let root = package("app", &[("schema.graphqlx", text)], &[]);
    let downstreams = [&routed];
    let schema = Schema::new(&generator, &root, &[]).with_downstreams(&downstreams);
    match generated(&schema) {
      Ok(file) => {
        assert!(takes, "{file}");
        assert!(file.contains("::std::string::String"), "{file}");
      }
      Err(refused) => {
        assert!(!takes, "{refused}");
        assert!(
          refused.contains("smear::codegen::analysis-not-ok"),
          "{refused}"
        );
        assert!(
          refused.contains("CodegenOptions::with_waived")
            && refused.contains("smear::schema::schema-extension-without-schema"),
          "{refused}"
        );
      }
    }
  }
}

#[test]
fn a_mistake_in_a_registration_has_a_place() {
  for (form, place) in [
    (BaseForm::Package, "builtin.graphqlx:1:"),
    (BaseForm::File, "query-builtin.graphqlx:1:"),
  ] {
    let options = library_in(form);
    let bad =
      Downstream::new("query", &options).with_scalar(Scalar::new("Bad", "Vec<", Tier::Alloc));
    let generator = Base::new(options);
    let field = match form {
      BaseForm::Package => "type Cart { bad: ^::query::Bad! }\n",
      _ => "type Cart { bad: Bad! }\n",
    };
    let root = package("app", &[("schema.graphqlx", field)], &[]);
    let downstreams = [&bad];
    let schema = Schema::new(&generator, &root, &[]).with_downstreams(&downstreams);
    let refused = generated(&schema).expect_err("`Vec<` is no type");
    assert!(refused.contains(place), "{form:?}: {refused}");
    if form == BaseForm::Package {
      assert!(refused.contains("in package `query`"), "{refused}");
    }
  }
}

#[test]
fn each_scalar_states_its_tier() {
  for (tier, fits) in [(Tier::Alloc, true), (Tier::Std, false)] {
    let options = library_in(BaseForm::Package);
    let held = Downstream::new("query", &options).with_scalar(Scalar::new("Held", "u8", tier));
    let generator = Base::new(options);
    let root = Package::new("app", Layout::Flat, Tier::Alloc).with_files([SourceFile::new(
      "schema.graphqlx",
      "type Cart { held: ^::query::Held! }\n",
    )]);
    let downstreams = [&held];
    let schema = Schema::new(&generator, &root, &[]).with_downstreams(&downstreams);
    match generated(&schema) {
      Ok(_) => assert!(fits),
      Err(refused) => {
        assert!(!fits, "{refused}");
        let code = smear_compiler::graphqlx::DiagnosticKind::Tier.code();
        assert!(refused.contains(code.as_str()), "{refused}");
        assert!(refused.contains("schema.graphqlx:1:"), "{refused}");
      }
    }
  }
}

#[test]
fn two_downstreams_of_one_name() {
  let options = library_in(BaseForm::Package);
  let one = query(&options);
  let other = Downstream::new("query", &options).with_scalar(Scalar::new("Raw", "u8", Tier::Core));
  let generator = Base::new(options);
  let root = package("app", &[("schema.graphqlx", "scalar Own\n")], &[]);
  let downstreams = [&one, &other];
  let schema = Schema::new(&generator, &root, &[]).with_downstreams(&downstreams);
  let analysis = schema.analyze(&Limits::new(), &Options::new());
  let code = smear_compiler::graphqlx::DiagnosticKind::DuplicatePackageName.code();
  let reported = analysis
    .diagnostics()
    .iter()
    .filter(|report| report.code() == code)
    .count();
  assert_eq!(reported, 1, "{:#?}", analysis.diagnostics());
}
