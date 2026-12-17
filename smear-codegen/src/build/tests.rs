use std::{
  fs,
  path::{Path, PathBuf},
};

use smear_compiler::graphqlx::{
  Diagnostic, Layout, Limits, Namespace, Options, Package, SourceFile, Tier, schema,
};
use tokora::{
  SimpleSpan,
  diagnostic::{Location, Severity},
};

use super::*;
use crate::{
  Base, BaseForm, BaseNames, CodegenOptions, DiagnosticKind,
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
  assert_eq!(base.tier(), Tier::Core);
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
  let lines = directory.rerun_lines();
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

  // The query root's object is unsupported in this release: one error, which a ceiling of 0 drops,
  // so the failure holds the block alone, and is never blank.
  let generator = Base::new(CodegenOptions::new());
  let root = package(
    "app",
    &[("schema.graphqlx", "type Query { ok: Int }\n")],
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
      "directive @d(r: WithRef) on FIELD\ninput WithRef { t: TypeRef }\ntype Query { ok: Int }\n",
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
  let lines = warning_lines(&list, &texts, analysis.model());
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
  let failed = write_lines_into(
    &scratch.0,
    &schema,
    &Limits::new(),
    &Options::new(),
    "out.rs",
    &mut Closed,
  )
  .unwrap_err();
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
      "directive @d(r: WithRef) on FIELD\ninput WithRef { t: TypeRef }\ntype Query { ok: Int }\n",
    )],
    &[],
  );
  let schema = Schema::new(&generator, &root, &[]);
  let failed = write_lines_into(
    &scratch.0,
    &schema,
    &Limits::new(),
    &Options::new(),
    "out.rs",
    &mut Closed,
  )
  .unwrap_err();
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
