//! `explain` over messages written as rustc's `--error-format=json` documents them, wrapped as cargo
//! wraps them. The command reads a message's `rendered` and `level`, its `spans` and `children`, and
//! of a span its `file_name`, `byte_start`, `is_primary` and `expansion.span`.

use std::{
  fs,
  path::{Path, PathBuf},
};

use serde_json::{Value, json};
use smear_codegen::{
  Base, CodegenOptions,
  build::Schema,
  graphqlx::{Layout, Limits, Options, Package, SourceFile, Tier, schema},
};
use smear_codegen_cli::{Command, MANIFEST, explain, run, table};

/// A directory of one test's own, empty.
struct Scratch(PathBuf);

impl Scratch {
  fn new(name: &str) -> Self {
    let path = Path::new(env!("CARGO_TARGET_TMPDIR")).join(format!("explain-{name}"));
    let _ = fs::remove_dir_all(&path);
    fs::create_dir_all(&path).expect("a scratch directory");
    Self(path)
  }

  fn write(&self, file: &str, text: &str) {
    let path = self.0.join(file);
    fs::create_dir_all(path.parent().expect("a parent")).expect("a directory");
    fs::write(path, text).expect("a file");
  }

  /// The absolute name of `file`, as rustc gives one in `OUT_DIR`.
  fn name(&self, file: &str) -> String {
    self.0.join(file).to_str().expect("a UTF-8 path").to_owned()
  }

  /// Explains `messages`, relative names looked for under this directory, and answers the exit code,
  /// the standard output and the standard error.
  fn explain(&self, messages: &str) -> (u8, String, String) {
    let (mut out, mut err) = (Vec::new(), Vec::new());
    let code = explain(&mut messages.as_bytes(), &self.0, &mut out, &mut err);
    let text = |bytes| String::from_utf8(bytes).expect("UTF-8");
    (code, text(out), text(err))
  }
}

/// A span at `byte` of `file`.
fn span(file: &str, byte: usize, primary: bool) -> Value {
  json!({"file_name": file, "byte_start": byte, "is_primary": primary, "expansion": null})
}

/// A line of cargo's: a message of `level` with `spans` and `children`.
fn message(level: &str, spans: Value, children: Value) -> String {
  let rendered = format!("{level}[E0277]: a trait is missing\n  --> here\n\n");
  let line = json!({
    "reason": "compiler-message",
    "message": {"level": level, "rendered": rendered, "spans": spans, "children": children},
  });
  format!("{line}\n")
}

/// What `message` of `level` renders, and after it, before its blank line, `lines`.
fn explained(level: &str, lines: &[&str]) -> String {
  let mut text = format!("{level}[E0277]: a trait is missing\n  --> here\n");
  for line in lines {
    text.push_str(line);
    text.push('\n');
  }
  text.push('\n');
  text
}

/// The generated file of the tests that make their own table.
const FILE: &str = "#[derive(Debug)]\npub struct Session { pub id: u8, pub started: u8 }\n";

const SESSION: &str = "  = schema: schema.graphqlx:40:1, `Session`";
const ID: &str = "  = schema: schema.graphqlx:40:16, the field `id` of `Session`";
const STARTED: &str = "  = schema: schema.graphqlx:41:3, the field `started` of `Session`";

/// The byte of [`FILE`] where `text` first stands.
fn byte(text: &str) -> usize {
  FILE.find(text).expect("in the file")
}

/// The FNV-1a hash of `text`, as a table writes it.
fn hash(text: &str) -> String {
  let hash = text.bytes().fold(0xcbf2_9ce4_8422_2325_u64, |hash, byte| {
    (hash ^ u64::from(byte)).wrapping_mul(0x0000_0100_0000_01b3)
  });
  format!("{hash:016x}")
}

/// The table of [`FILE`]; the field `started` came from a plugin when `by` is given, and the table
/// then has the column.
fn table_of_file(by: Option<&str>) -> String {
  let row = |from: usize, to: usize, kind: &str, name: &str, line: usize, column: usize| {
    json!([1, 2, from, to, kind, name, 0, 0, 1, line, column])
  };
  let mut rows = [
    row(0, FILE.len() - 1, "item", "Session", 40, 1),
    row(byte("pub id"), byte(", pub started"), "field", "id", 40, 16),
    row(byte("pub started"), byte(" }"), "field", "started", 41, 3),
  ];
  let mut columns = vec![
    "first", "last", "from", "to", "kind", "name", "source", "start", "end", "line", "column",
  ];
  if let Some(plugin) = by {
    columns.push("by");
    for (row, value) in rows
      .iter_mut()
      .zip([json!(null), json!(null), json!(plugin)])
    {
      row.as_array_mut().expect("a row").push(value);
    }
  }
  json!({
    "version": 1,
    "file": {"bytes": FILE.len(), "fnv1a64": hash(FILE)},
    "sources": [{"package": "app", "path": "schema.graphqlx"}],
    "columns": columns,
    "spans": rows,
  })
  .to_string()
}

/// A directory with [`FILE`] and its table at `out/schema.rs`.
fn generated(name: &str) -> Scratch {
  let scratch = Scratch::new(name);
  scratch.write("out/schema.rs", FILE);
  scratch.write("out/schema.rs.spans.json", &table_of_file(None));
  scratch
}

/// An error whose spans stand at each of `bytes` of `file`, the first of them primary.
fn error_at(file: &str, bytes: &[usize]) -> String {
  let spans: Vec<Value> = bytes
    .iter()
    .enumerate()
    .map(|(index, &byte)| span(file, byte, index == 0))
    .collect();
  message("error", json!(spans), json!([]))
}

#[test]
fn a_message_about_a_field_names_its_line() {
  let scratch = Scratch::new("generated");
  scratch.write(
    MANIFEST,
    "[[package]]\nname = \"app\"\ndir = \"app\"\nlayout = \"flat\"\ntier = \"std\"\n\n\
     [[output]]\nfile = \"out/schema.rs\"\nroot = \"app\"\n",
  );
  scratch.write(
    "app/schema.graphqlx",
    "type Query {\n  article: Article\n}\n\ntype Article {\n  id: ID!\n  title: String!\n}\n",
  );
  scratch.write("out/.keep", "");
  let (mut out, mut err) = (Vec::new(), Vec::new());
  let code = run(
    Command::Generate,
    &scratch.0.join(MANIFEST),
    &mut out,
    &mut err,
  );
  assert_eq!(code, 0, "{}", String::from_utf8_lossy(&err));

  let file = fs::read_to_string(scratch.0.join("out/schema.rs")).expect("the file");
  let item = file.find("pub struct Article").expect("the struct");
  let field = item + file[item..].find("title").expect("the field");
  let (code, out, err) = scratch.explain(&error_at(&scratch.name("out/schema.rs"), &[field]));
  assert_eq!((code, out.as_str()), (1, ""));
  assert_eq!(
    err,
    explained(
      "error",
      &["  = schema: schema.graphqlx:7:3, the field `title` of `Article`"]
    )
  );
}

#[test]
fn a_message_with_two_places_names_both_once() {
  let scratch = generated("two-places");
  let file = scratch.name("out/schema.rs");
  let spans = json!([span(&file, byte("started"), true)]);
  let children = json!([
    {"level": "note", "rendered": null, "spans": [span(&file, byte("id:"), false)], "children": []},
  ]);
  let (_, _, err) = scratch.explain(&message("error", spans, children));
  assert_eq!(err, explained("error", &[STARTED, ID]));

  let (_, _, err) = scratch.explain(&error_at(&file, &[byte("started"), byte("u8 }")]));
  assert_eq!(err, explained("error", &[STARTED]));
}

#[test]
fn the_bytes_tell_two_parts_on_a_line() {
  let scratch = generated("one-line");
  let (_, _, err) = scratch.explain(&error_at(
    &scratch.name("out/schema.rs"),
    &[byte("started")],
  ));
  assert_eq!(err, explained("error", &[STARTED]));
}

#[test]
fn an_item_is_not_named_beside_its_field() {
  let scratch = generated("derive");
  let file = scratch.name("out/schema.rs");
  let (_, _, err) = scratch.explain(&error_at(&file, &[byte("Debug"), byte("id:")]));
  assert_eq!(err, explained("error", &[ID]));
  let (_, _, err) = scratch.explain(&error_at(&file, &[byte("Debug")]));
  assert_eq!(err, explained("error", &[SESSION]));
}

#[test]
fn a_macros_expansion_is_followed() {
  let scratch = generated("expansion");
  let mut inner = span("elsewhere.rs", 0, true);
  inner["expansion"] = json!({"span": span(&scratch.name("out/schema.rs"), byte("id:"), false)});
  let (_, _, err) = scratch.explain(&message("error", json!([inner]), json!([])));
  assert_eq!(err, explained("error", &[ID]));
}

#[test]
fn other_messages_pass_through() {
  let scratch = generated("others");
  scratch.write("src/main.rs", "fn main() {}\n");
  let messages = format!(
    "{}{}{}\n{}\n",
    message("warning", json!([span("src/main.rs", 0, true)]), json!([])),
    "a build script's line\n",
    json!({"reason": "compiler-artifact"}),
    json!({"reason": "build-finished", "success": true}),
  );
  let (code, out, err) = scratch.explain(&messages);
  assert_eq!(code, 0);
  assert_eq!(out, "a build script's line\n");
  assert_eq!(err, explained("warning", &[]));
}

#[test]
fn a_stale_table_is_not_believed() {
  let scratch = generated("stale");
  let file = scratch.name("out/schema.rs");
  let twice = error_at(&file, &[byte("id:")]).repeat(2);
  for (text, words) in [
    (format!("// more\n{FILE}"), "build again"),
    (FILE.replace('\n', "\r\n"), "text eol=lf"),
  ] {
    scratch.write("out/schema.rs", &text);
    let (_, _, err) = scratch.explain(&twice);
    assert!(!err.contains("= schema:"), "{err}");
    assert_eq!(err.matches("warning: ").count(), 1, "{err}");
    assert!(err.contains(words), "{err}");
  }
}

#[test]
fn a_plugins_item_says_whose_it_is() {
  let scratch = generated("plugin");
  let at = error_at(&scratch.name("out/schema.rs"), &[byte("started")]);
  let (_, _, err) = scratch.explain(&at);
  assert_eq!(err, explained("error", &[STARTED]));
  scratch.write("out/schema.rs.spans.json", &table_of_file(Some("columns")));
  let (_, _, err) = scratch.explain(&at);
  let line = format!("{STARTED}, added by the plugin `columns`");
  assert_eq!(err, explained("error", &[&line]));
}

#[test]
fn the_exit_code_follows_the_errors() {
  let scratch = Scratch::new("exit");
  let nothing = json!([]);
  for (level, code) in [
    ("warning", 0),
    ("error", 1),
    ("error: internal compiler error", 1),
  ] {
    let line = message(level, nothing.clone(), nothing.clone());
    assert_eq!(scratch.explain(&line).0, code, "{level}");
  }
  let failed = format!(
    "{}\n",
    json!({"reason": "build-finished", "success": false})
  );
  assert_eq!(scratch.explain(&failed).0, 1);

  let error = message("error", nothing.clone(), nothing);
  let (code, out, _) = scratch.explain(&format!("{{not json\n{error}"));
  assert_eq!((code, out.as_str()), (1, "{not json\n"));
}

#[test]
fn a_checked_in_file_is_found_from_the_root() {
  let scratch = generated("root");
  let (_, _, err) = scratch.explain(&error_at("out/schema.rs", &[byte("id:")]));
  assert_eq!(err, explained("error", &[ID]));
}

#[test]
fn the_reader_reads_what_the_writer_writes() {
  let text = "type Query { a: Row }\ntype Row { b: Int  c: String! }\nenum E { F G }\n";
  let root: Package<&str> = Package::new("app", Layout::Flat, Tier::Std)
    .with_files([SourceFile::new("a \"b\" é.graphqlx", text)]);
  let generator =
    Base::new(CodegenOptions::new().with_waived([schema::MISSING_QUERY_ROOT_OPERATION_TYPE]));
  let built = Schema::new(&generator, &root, &[]);
  let analysis = built.analyze(&Limits::new(), &Options::new());
  let output = built.generate(&analysis);
  let (file, written) = (
    output.file().expect("a file"),
    output.spans().expect("a table"),
  );

  let scratch = Scratch::new("reader");
  scratch.write("schema.rs", file);
  scratch.write("schema.rs.spans.json", &written.to_json());
  let read = table::beside(&scratch.0.join("schema.rs"))
    .expect("a table that is believed")
    .expect("a table");
  assert_eq!(&read, written);
}
