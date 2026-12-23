use std::{fs, path::PathBuf};

use proc_macro2::TokenStream;
use quote::ToTokens;
use smear_compiler::graphqlx::{
  Def, Layout, Limits, Model, Namespace, Options, Package, SourceFile, Tier, schema,
};
use syn::{ext::IdentExt, parse::Parser, parse_quote};
use tokora::diagnostic::{Diagnose, Location};

use super::{Mark, Page, SpanKind, SpanPart, SpanPlace, SpanSource, SpanTable, fnv1a64};
use crate::{
  Base, CodegenOptions, DiagnosticKind, GenCx, Generator, Item, Items, Plan, Plugin, PluginCx,
  build::Schema,
  plugin::By,
  print::{self, Emitted, parts::parts},
  test_support::{analyze, generate, generate_with, run_with},
};

/// The options that waive the query root a library has not.
fn waive_query_root() -> CodegenOptions {
  CodegenOptions::new().with_waived([schema::MISSING_QUERY_ROOT_OPERATION_TYPE])
}

/// The file the base writes for `root`, and its table, every text bound.
fn generated(root: &Package<&str>) -> (String, SpanTable) {
  let generator = Base::new(waive_query_root());
  let schema = Schema::new(&generator, root, &[]);
  let analysis = schema.analyze(&Limits::new(), &Options::new());
  let output = schema.generate(&analysis);
  let file = output
    .file()
    .unwrap_or_else(|| panic!("no file: {:#?}", output.diagnostics()));
  (file.to_owned(), output.spans().expect("a table").clone())
}

/// What `result`, of parsing `text`, holds: `text` is one part and no more.
fn parsed<T>(result: syn::Result<T>, text: &str) -> T {
  result.unwrap_or_else(|error| panic!("{error}:\n{text}"))
}

/// The name of the part of `kind` that `text` is.
fn name_of(kind: SpanKind, text: &str) -> String {
  let ident = match kind {
    SpanKind::Item => match parsed(syn::parse_str::<syn::Item>(text), text) {
      syn::Item::Struct(item) => item.ident,
      syn::Item::Enum(item) => item.ident,
      syn::Item::Trait(item) => item.ident,
      syn::Item::Const(item) => item.ident,
      syn::Item::Fn(item) => item.sig.ident,
      syn::Item::Type(item) => item.ident,
      syn::Item::Impl(item) => match *item.self_ty {
        syn::Type::Path(path) => match path.path.segments.last() {
          Some(segment) => segment.ident.clone(),
          None => return String::new(),
        },
        _ => return String::new(),
      },
      _ => return String::new(),
    },
    SpanKind::Field => parsed(syn::Field::parse_named.parse_str(text), text)
      .ident
      .expect("a named field"),
    SpanKind::Variant => parsed(syn::parse_str::<syn::Variant>(text), text).ident,
    // A trait's has no body, and an `impl`'s may have a visibility.
    SpanKind::Method => {
      let of_impl = syn::parse_str::<syn::ImplItemFn>(text).map(|item| item.sig);
      let sig = of_impl.or_else(|_| syn::parse_str::<syn::TraitItemFn>(text).map(|item| item.sig));
      parsed(sig, text).ident
    }
  };
  ident.unraw().to_string()
}

/// Asserts that the bytes `from..to` of `file` are the part `name` of `kind`.
fn holds(file: &str, kind: SpanKind, name: &str, from: usize, to: usize) {
  let text = &file[from..to];
  assert_eq!(text, text.trim(), "{kind:?} {name}");
  assert_eq!(name_of(kind, text), name, "{kind:?}:\n{text}");
}

/// Asserts the property of every entry of `table`, `file`'s: its bytes are its part, and its lines
/// are the ones those bytes stand on.
fn every_entry_holds(file: &str, table: &SpanTable) {
  let newlines: Vec<usize> = file.match_indices('\n').map(|(at, _)| at).collect();
  let line = |offset: usize| newlines.partition_point(|&newline| newline < offset) + 1;
  for entry in table.entries() {
    holds(file, entry.kind, &entry.name, entry.from, entry.to);
    assert_eq!(
      (entry.first, entry.last),
      (line(entry.from), line(entry.to - 1)),
      "{entry:?}"
    );
  }
}

/// One item published from `tokens` and marked: the text and its marks.
fn paged(tokens: &TokenStream) -> (String, Vec<Mark>) {
  let item: syn::Item = syn::parse2(tokens.clone()).expect("an item");
  let text = print::item(&item, tokens, 0).expect("a published text");
  let count = parts(tokens).len();
  let mut page = Page::default();
  let held = Emitted {
    item,
    tokens: tokens.clone(),
    at: Location::entire(0),
    def: None,
    by: By::Owner,
  };
  page.hold(&text, held);
  page.mark(&|emitted, _| emitted.at);
  let (text, marks) = page.into_parts();
  assert_eq!(marks.len(), count, "a part has no mark:\n{text}");
  for mark in &marks {
    holds(&text, mark.kind, &mark.name, mark.from, mark.to);
  }
  (text, marks)
}

/// The tokens syn writes of the item `text` spells: each mark apart from the next.
fn emitted(text: &str) -> TokenStream {
  syn::parse_str::<syn::Item>(text)
    .expect("an item")
    .to_token_stream()
}

/// The only entry of `table` of `kind` and `name`.
fn only<'t>(table: &'t SpanTable, kind: SpanKind, name: &str) -> &'t SpanPart {
  let found: Vec<&SpanPart> = table
    .entries()
    .iter()
    .filter(|entry| entry.kind == kind && entry.name == name)
    .collect();
  assert_eq!(found.len(), 1, "{kind:?} {name}: {found:#?}");
  found[0]
}

/// The byte of the schema where `entry`'s place starts.
fn start(entry: &SpanPart) -> usize {
  entry.place.expect("a place").start
}

/// The one file of `type T` with a getter's name that a setter's collides with.
const CLAIMED: &str = "type T { name: String  set_name: Int }\n";

#[test]
fn every_mark_of_every_golden_case_holds_its_part() {
  let directory = PathBuf::from(env!("CARGO_MANIFEST_DIR")).join("tests/golden");
  let mut cases: Vec<String> = fs::read_dir(&directory)
    .expect("the cases")
    .map(|entry| entry.expect("an entry").file_name())
    .filter_map(|name| name.into_string().ok())
    .filter(|name| name.ends_with(".graphqlx"))
    .collect();
  cases.sort();
  assert!(cases.len() >= 10, "{cases:?}");
  for case in cases {
    let text = fs::read_to_string(directory.join(&case)).expect("the case");
    let root: Package<&str> = Package::new("app", Layout::Flat, Tier::Std)
      .with_files([SourceFile::new(case.as_str(), text.as_str())]);
    let (file, table) = generated(&root);
    every_entry_holds(&file, &table);
  }
}

#[test]
fn a_method_stands_for_the_field_it_was_given_to() {
  let analysis = analyze(&[("schema.graphqlx", CLAIMED)]);
  let output = generate(&analysis, &waive_query_root());
  let table = output.spans().expect("a table");
  let at = |text: &str| CLAIMED.find(text).expect("in the schema");
  assert_eq!(
    start(only(table, SpanKind::Method, "set_name")),
    at("set_name")
  );
  assert_eq!(
    start(only(table, SpanKind::Method, "with_name")),
    at("name")
  );
  let dropped = output
    .diagnostics()
    .iter()
    .filter(|diagnostic| diagnostic.code() == DiagnosticKind::MethodDropped.code())
    .count();
  assert_eq!(dropped, 1, "{:#?}", output.diagnostics());
}

#[test]
fn a_part_with_no_member_stands_for_its_definition() {
  let analysis = analyze(&[("schema.graphqlx", CLAIMED)]);
  let output = generate(&analysis, &waive_query_root());
  let table = output.spans().expect("a table");
  assert_eq!(
    start(only(table, SpanKind::Method, "new")),
    CLAIMED.find('T').expect("the name")
  );
}

/// A generator that adds to `T` items which hold a part of a member's name by chance.
struct Namesakes(CodegenOptions);

impl Generator for Namesakes {
  type Options = CodegenOptions;

  fn options(&self) -> &CodegenOptions {
    &self.0
  }

  fn extra_items(&self, _cx: &mut GenCx<'_, '_>, def: Def<'_>) -> Items {
    if def.name() != "T" {
      return Items::new();
    }
    let at = def.location();
    Items::new()
      .with(Item::syn(
        at,
        parse_quote!(
          pub struct Helper {
            pub name: u8,
          }
        ),
      ))
      .with(Item::syn(
        at,
        parse_quote!(
          impl crate::Named for super::app::T {
            fn name(&self) -> u8 {
              0
            }
          }
        ),
      ))
  }
}

#[test]
fn a_name_alone_makes_no_member() {
  let text = "type T { name: String }\n";
  let analysis = analyze(&[("schema.graphqlx", text)]);
  let output = generate_with(&Namesakes(waive_query_root()), &analysis);
  let file = output.file().expect("a file");
  let table = output.spans().expect("a table");
  let definition = text.find('T').expect("the name");
  let field = text.find("name").expect("the field");

  // The parts `name` inside the item whose text holds `marker`.
  let names_in = |marker: &str| -> Vec<usize> {
    let item = table
      .entries()
      .iter()
      .find(|entry| entry.kind == SpanKind::Item && file[entry.from..entry.to].contains(marker))
      .unwrap_or_else(|| panic!("no item holds `{marker}`:\n{file}"));
    table
      .entries()
      .iter()
      .filter(|entry| entry.kind != SpanKind::Item && entry.name == "name")
      .filter(|entry| item.from <= entry.from && entry.to <= item.to)
      .map(start)
      .collect()
  };
  assert_eq!(names_in("struct Helper"), [definition]);
  assert_eq!(names_in("crate::Named"), [definition]);
  assert_eq!(names_in("struct T"), [field]);
}

/// A generator whose `program` returns one item, from the position of `T`'s first field.
struct Program(CodegenOptions);

impl Generator for Program {
  type Options = CodegenOptions;

  fn options(&self) -> &CodegenOptions {
    &self.0
  }

  fn program(&self, _cx: &mut GenCx<'_, '_>, model: &Model) -> Items {
    let id = model.lookup(Namespace::Type, "^::app::T").expect("`T`");
    let field = model.def(id).fields().into_iter().next().expect("a field");
    Items::new().with(Item::syn(
      model.member(field).location(),
      parse_quote!(
        pub struct P;
      ),
    ))
  }
}

#[test]
fn an_item_of_program_stands_at_its_origin() {
  let text = "type T { name: String }\n";
  let analysis = analyze(&[("schema.graphqlx", text)]);
  let output = generate_with(&Program(waive_query_root()), &analysis);
  let table = output.spans().expect("a table");
  assert_eq!(
    start(only(table, SpanKind::Item, "P")),
    text.find("name").expect("the field")
  );
}

/// Adds a unit struct beside each object.
struct Beside;

impl Plugin for Beside {
  fn name(&self) -> &str {
    "beside"
  }

  fn items(&self, _cx: &mut PluginCx<'_, '_>, def: Def<'_>) -> Items {
    let name = quote::format_ident!("{}Beside", def.name());
    Items::new().with(Item::syn(def.location(), parse_quote!(pub struct #name;)))
  }
}

#[test]
fn an_item_says_who_added_it() {
  let analysis = analyze(&[("schema.graphqlx", "type T { name: String }\n")]);
  let base = Base::new(waive_query_root());
  let output = run_with(&base, Plan::new(&analysis), &[&Beside], &analysis);
  let table = output.spans().expect("a table");
  // The struct, and each impl of it.
  let mut own = table.entries().iter();
  assert!(own.any(|entry| entry.kind == SpanKind::Item && entry.name == "T"));
  let mut own = table
    .entries()
    .iter()
    .filter(|entry| entry.name != "TBeside");
  assert!(own.all(|entry| entry.by().is_none()));
  assert_eq!(only(table, SpanKind::Item, "TBeside").by(), Some("beside"));
  let json = table.to_json();
  assert!(json.contains(",\"beside\"]") && json.contains(",null]"));
}

#[test]
fn each_printer_keeps_the_marks() {
  // prettyplease's.
  paged(&emitted("pub enum E { A, B(u8), }"));
  paged(&emitted(
    "impl S { fn a(&self) -> u8 { 1 } fn b(&self) {} }",
  ));

  // The layout writer's, for an opaque attribute and for a macro in a body. The short struct stays
  // on one line, so its two fields are told apart by their bytes alone.
  let (text, marks) = paged(&emitted("#[custom] pub struct S { a: u8, b: u8 }"));
  let line = |at: usize| text[..at].matches('\n').count();
  let [_, a, b] = marks.as_slice() else {
    panic!("not a struct and two fields:\n{text}");
  };
  assert_eq!(line(a.from), line(b.from), "{text}");
  assert!(a.to < b.from, "{text}");
  paged(&emitted("impl S { fn f() -> u8 { m!(1) } fn g() {} }"));

  // `Display`'s: the layout ends a line between the two `;`, which are held together.
  let tokens: TokenStream = "impl S { fn f() { m! { ;; } } fn g(&self) {} }"
    .parse()
    .expect("tokens");
  let (text, marks) = paged(&tokens);
  assert_eq!(text.lines().count(), 1, "{text}");
  assert_eq!(marks.len(), 3, "{text}");
}

#[test]
fn a_mark_is_taken_from_the_published_text() {
  let (text, marks) = paged(&emitted("pub struct P { a: Vec<Vec<u8>>, b: u8, }"));
  assert!(text.contains("Vec<Vec<u8> >"), "not repaired:\n{text}");
  assert_eq!(marks.len(), 3, "{text}");
}

#[test]
fn nested_modules_shift_their_marks() {
  let root: Package<&str> = Package::new("app", Layout::Directory, Tier::Std).with_files([
    SourceFile::new(
      "t.graphqlx",
      "type R { a: Int }\n\"\"\"\nDescribed.\n\"\"\"\nmod m { type M { b: Int } }\n",
    ),
    SourceFile::new("x/t.graphqlx", "type X { c: Int }\n"),
    SourceFile::new("x/y/t.graphqlx", "type Y { d: Int }\n"),
    SourceFile::new("x/y/z/t.graphqlx", "type Z { e: Int }\n"),
  ]);
  let (file, table) = generated(&root);
  every_entry_holds(&file, &table);
  for name in ["R", "M", "X", "Y", "Z"] {
    assert!(
      table.entries().iter().any(|entry| entry.name == name),
      "{name}:\n{file}"
    );
  }
}

#[test]
fn the_table_knows_its_file() {
  assert_eq!(fnv1a64(b""), 0xcbf2_9ce4_8422_2325);
  assert_eq!(fnv1a64(b"a"), 0xaf63_dc4c_8601_ec8c);

  let analysis = analyze(&[("schema.graphqlx", CLAIMED)]);
  let output = generate(&analysis, &waive_query_root());
  let file = output.file().expect("a file");
  let table = output.spans().expect("a table");
  assert!(table.is_of(file));
  assert!(!table.is_of(&file.replacen("pub", "Pub", 1)));
  assert!(!table.is_of(&file[..file.len() - 1]));
}

#[test]
fn the_json_is_json() {
  let entry = |kind, name: &str, position: Option<Option<(usize, usize)>>| SpanPart {
    first: 1,
    last: 2,
    from: 0,
    to: 8,
    kind,
    name: name.to_owned(),
    place: position.map(|position| SpanPlace {
      source: 0,
      start: 3,
      end: 4,
      position,
    }),
    by: (kind == SpanKind::Method).then(|| String::from("columns")),
  };
  let table = SpanTable {
    bytes: 9,
    hash: 0x0123_4567_89ab_cdef,
    sources: vec![SpanSource {
      package: String::from("app"),
      path: String::from("a\"b\\c\u{7}é.graphqlx"),
    }],
    entries: vec![
      entry(SpanKind::Item, "P", Some(Some((1, 4)))),
      entry(SpanKind::Field, "a", Some(None)),
      entry(SpanKind::Variant, "V", None),
      entry(SpanKind::Method, "m", None),
    ],
  };
  assert_eq!(
    table.to_json(),
    concat!(
      "{\"version\":1,\n",
      "\"file\":{\"bytes\":9,\"fnv1a64\":\"0123456789abcdef\"},\n",
      "\"sources\":[{\"package\":\"app\",\"path\":\"a\\\"b\\\\c\\u0007é.graphqlx\"}],\n",
      "\"columns\":[\"first\",\"last\",\"from\",\"to\",\"kind\",\"name\",\"source\",\"start\",",
      "\"end\",\"line\",\"column\",\"by\"],\n",
      "\"spans\":[\n",
      "[1,2,0,8,\"item\",\"P\",0,3,4,1,4,null],\n",
      "[1,2,0,8,\"field\",\"a\",0,3,4,null,null,null],\n",
      "[1,2,0,8,\"variant\",\"V\",null,null,null,null,null,null],\n",
      "[1,2,0,8,\"method\",\"m\",null,null,null,null,null,\"columns\"]\n",
      "]}\n",
    )
  );

  // A file of the schema whose text is not bound has its source and its bytes, and no line.
  let analysis = analyze(&[("schema.graphqlx", CLAIMED)]);
  let output = generate(&analysis, &waive_query_root());
  let table = output.spans().expect("a table");
  let place = only(table, SpanKind::Field, "name").place.expect("a place");
  assert_eq!(place.start, CLAIMED.find("name").expect("the field"));
  assert_eq!(place.position, None);
  assert_eq!(table.sources[place.source].path, "schema.graphqlx");
  assert_eq!(table.sources[place.source].package, "app");
}

#[test]
fn the_root_modules_own_items_have_no_entry() {
  let analysis = analyze(&[("schema.graphqlx", CLAIMED)]);
  let output = generate(&analysis, &waive_query_root());
  let file = output.file().expect("a file");
  let table = output.spans().expect("a table");
  let scope = 1
    + file
      .lines()
      .position(|line| line == "pub enum Scope {}")
      .expect("the scope marker");
  assert!(!table.entries().is_empty());
  assert!(
    table
      .entries()
      .iter()
      .all(|entry| scope < entry.first || entry.last < scope),
    "{table:#?}"
  );
}
