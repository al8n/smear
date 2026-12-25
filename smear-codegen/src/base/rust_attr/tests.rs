use core::cell::RefCell;

use quote::ToTokens;
use smear_compiler::graphqlx::{Analysis, Def, Diagnostics, MemberId, Model, Namespace, schema};
use tokora::diagnostic::Diagnose;

use super::*;
use crate::{
  BaseForm, BaseNames, CodegenOptions, DiagnosticKind, GenCx, Generator, Items,
  driver::Tables,
  test_support::{analyze_with_base, begin, generate, generate_with},
};

/// The schema every test starts with: the base's two directives in scope.
const USES: &str = "use ^::codegen::rust\nuse ^::codegen::default\n";

/// One schema, analyzed with the base, and stage 1 run over it.
struct Run {
  text: String,
  analysis: Analysis,
  tables: Tables,
  reported: Diagnostics,
}

impl Run {
  /// `schema`, after `USES`. The analysis must be ok: a test of `@rust` is not about smear's own
  /// refusals.
  fn new(schema: &str) -> Self {
    let run = Self::any(schema);
    assert!(run.analysis.is_ok(), "{:#?}", run.analysis.diagnostics());
    run
  }

  /// `schema`, after `USES`, whatever smear reports for it: stage 1 judges what it reads whether
  /// or not smear's own rules judged it.
  fn any(schema: &str) -> Self {
    let text = format!("{USES}{schema}");
    let options = CodegenOptions::new();
    let analysis = analyze_with_base(&[("schema.graphqlx", text.as_str())], &options);
    let (tables, reported) = begin(&analysis, &options);
    Self {
      text,
      analysis,
      tables,
      reported,
    }
  }

  fn model(&self) -> &Model {
    self.analysis.model()
  }

  /// The place of the type `name`.
  fn def(&self, name: &str) -> Place {
    let id = self
      .model()
      .lookup(Namespace::Type, format!("^::app::{name}"))
      .unwrap_or_else(|| panic!("no type `{name}`"));
    Place::Def(id)
  }

  /// The field, input field or enum value `member` of the type `owner`.
  fn member(&self, owner: &str, member: &str) -> MemberId {
    let Place::Def(id) = self.def(owner) else {
      unreachable!()
    };
    let def: Def<'_> = self.model().def(id);
    def
      .fields()
      .into_iter()
      .chain(def.input_fields())
      .chain(def.enum_values())
      .find(|&id| self.model().member(id).name() == member)
      .unwrap_or_else(|| panic!("no member `{owner}.{member}`"))
  }

  /// The byte offset where `needle` first stands in the schema.
  fn at(&self, needle: &str) -> usize {
    self
      .text
      .find(needle)
      .unwrap_or_else(|| panic!("`{needle}` is not in the schema"))
  }

  /// The start offsets of the reports of `kind`, in order, and `usize::MAX` for one that points at
  /// a whole source.
  fn spots(&self, kind: DiagnosticKind) -> Vec<usize> {
    self
      .reported
      .iter()
      .filter(|diagnostic| diagnostic.code() == kind.code())
      .map(|diagnostic| {
        diagnostic
          .primary()
          .span()
          .map_or(usize::MAX, |span| span.start())
      })
      .collect()
  }

  /// The offset of the argument `arg` of the application that follows `after`.
  fn arg(&self, after: &str, arg: &str) -> usize {
    let start = self.at(after);
    start
      + self.text[start..]
        .find(&format!("{arg}:"))
        .unwrap_or_else(|| panic!("no `{arg}:` after `{after}`"))
  }

  /// Every report's code, in order.
  fn codes(&self) -> Vec<&'static str> {
    self
      .reported
      .iter()
      .map(|diagnostic| diagnostic.code().as_str())
      .collect()
  }
}

#[test]
fn name_applies_to_definitions_fields_and_values_and_not_to_scalars() {
  let run = Run::new(
    "type Query @rust(name: \"Root\") { a: Int @rust(name: \"x\") }\n\
     interface I @rust(name: \"I2\") { a: Int }\n\
     union U @rust(name: \"U2\") = Query\n\
     enum E @rust(name: \"E2\") { A @rust(name: \"Aa\") }\n\
     input In @rust(name: \"In2\") { f: Int @rust(name: \"g\") }\n\
     scalar S @rust(name: \"bad\")\n",
  );
  assert_eq!(
    run.codes(),
    ["smear::codegen::rust-misuse"],
    "{:#?}",
    run.reported
  );
  assert_eq!(
    run.spots(DiagnosticKind::RustMisuse),
    [run.at("name: \"bad\"")]
  );
  let name = |place| run.tables.rust_attrs().name(place).map(ToString::to_string);
  for (type_name, rust) in [
    ("Query", "Root"),
    ("I", "I2"),
    ("U", "U2"),
    ("E", "E2"),
    ("In", "In2"),
  ] {
    assert_eq!(
      name(run.def(type_name)),
      Some(rust.to_owned()),
      "{type_name}"
    );
  }
  assert_eq!(name(run.def("S")), None, "a refused name is kept nowhere");
  assert_eq!(
    name(Place::Member(run.member("Query", "a"))),
    Some("x".to_owned())
  );
  assert_eq!(
    name(Place::Member(run.member("E", "A"))),
    Some("Aa".to_owned())
  );
  assert_eq!(
    name(Place::Member(run.member("In", "f"))),
    Some("g".to_owned())
  );
}

#[test]
fn name_and_item_must_be_identifiers() {
  let run = Run::new(
    "type Query {\n\
       a: Int @rust(name: \"type\")\n\
       b: Int @rust(name: \"r#type\")\n\
       c: Int @rust(name: \"1a\")\n\
       d: [Int!]! @rust(item: \"type\")\n\
       e: [Int!]! @rust(item: \"r#fn\")\n\
       f: [Int!]! @rust(item: \"two words\")\n\
     }\n",
  );
  assert_eq!(
    run.spots(DiagnosticKind::InvalidRustType),
    [
      run.at("name: \"type\""),
      run.at("name: \"1a\""),
      run.at("item: \"type\""),
      run.at("item: \"two words\""),
    ]
  );
  assert_eq!(run.reported.len(), 4, "{:#?}", run.reported);
  let attrs = run.tables.rust_attrs();
  let name = |member: &str| {
    attrs
      .name(Place::Member(run.member("Query", member)))
      .map(ToString::to_string)
  };
  assert_eq!(name("a"), None);
  assert_eq!(name("b"), Some("r#type".to_owned()));
  assert_eq!(name("c"), None);
  let item = |member: &str| {
    attrs
      .item(run.member("Query", member))
      .map(ToString::to_string)
  };
  assert_eq!(item("d"), None);
  assert_eq!(item("e"), Some("r#fn".to_owned()));
}

#[test]
fn a_keyword_of_rust_2024_must_be_written_raw() {
  // syn reads `gen` as an identifier, and Rust 2024, the output's edition, reserves it.
  let run = Run::new(
    "type Query {\n\
       a: Int @rust(name: \"gen\")\n\
       b: Int @rust(name: \"r#gen\")\n\
       c: [Int!]! @rust(item: \"gen\")\n\
       d: Int @rust(default: \"gen::DEFAULT\")\n\
     }\n\
     scalar S @extern(lang: \"rust\", type: \"s::S\") @rust(view: \"gen::View\", via: \"s::view\")\n",
  );
  assert_eq!(
    run.spots(DiagnosticKind::InvalidRustType),
    [
      run.at("name: \"gen\""),
      run.at("item: \"gen\""),
      run.at("default: \"gen"),
      run.arg("scalar S", "view"),
    ]
  );
  assert_eq!(run.reported.len(), 4, "{:#?}", run.reported);
  let name = |member: &str| {
    run
      .tables
      .rust_attrs()
      .name(Place::Member(run.member("Query", member)))
      .map(ToString::to_string)
  };
  assert_eq!(name("a"), None);
  assert_eq!(name("b"), Some(String::from("r#gen")));
}

#[test]
fn gen_is_judged_where_a_name_stands_and_not_in_a_macros_body() {
  // `stringify!(gen)` is valid Rust 2024, since the macro's body is its own, and `r#gen` would
  // change the string it makes. A lifetime named `gen` is refused, and not told to be written raw.
  let run = Run::new(
    "type Query {\n\
       a: String @rust(default: \"String::from(stringify!(gen))\")\n\
       b: Int @rust(default: \"gen!(1)\")\n\
       c: Int @rust(default: \"x.gen\")\n\
     }\n\
     scalar S @extern(lang: \"rust\", type: \"s::S\") \
       @rust(view: \"&'gen str\", via: \"s::view\")\n",
  );
  assert_eq!(
    run.spots(DiagnosticKind::InvalidRustType),
    [
      run.at("default: \"gen!"),
      run.at("default: \"x.gen"),
      run.arg("scalar S", "view"),
    ]
  );
  assert_eq!(run.reported.len(), 3, "{:#?}", run.reported);
  let messages: Vec<String> = run.reported.iter().map(ToString::to_string).collect();
  assert!(messages[0].contains("`r#gen`"), "{}", messages[0]);
  assert!(messages[1].contains("`r#gen`"), "{}", messages[1]);
  assert!(!messages[2].contains("r#gen"), "{}", messages[2]);
  assert!(messages[2].contains("names no lifetime"), "{}", messages[2]);
  assert!(
    run
      .tables
      .rust_attrs()
      .default(run.member("Query", "a"))
      .is_some()
  );
}

#[test]
fn gen_among_the_tokens_syn_keeps_is_left_to_rustc() {
  // syn keeps a grouped import, a bodyless function and their attributes as tokens, which the
  // check does not read: each default is kept, and rustc reports the bare `gen` in the file.
  let run = Run::new(
    "type Query {\n\
       a: Int @rust(default: \"{ use {::core::mem::size_of as gen}; 0 }\")\n\
       b: Int @rust(default: \"{ #[cfg(any())] fn b(x: [u8; if !(gen) {1} else {2}]); 0 }\")\n\
       c: Int @rust(default: \"{ #[cfg(any())] #[gen] use {::std::mem}; 0 }\")\n\
     }\n",
  );
  assert!(
    run.spots(DiagnosticKind::InvalidRustType).is_empty(),
    "{:#?}",
    run.reported
  );
  for member in ["a", "b", "c"] {
    assert!(
      run
        .tables
        .rust_attrs()
        .default(run.member("Query", member))
        .is_some(),
      "{member}"
    );
  }
}

#[test]
fn view_and_via_go_together_on_a_scalar_with_a_rust_extern() {
  let run = Run::new(
    "type Query { a: Int }\n\
     scalar Good @extern(lang: \"rust\", type: \"g::Good\") @rust(view: \"&str\", via: \"g::view\")\n\
     scalar Bare @rust(view: \"&str\", via: \"g::view\")\n\
     scalar Foreign @extern(lang: \"ts\", type: \"Foreign\") @rust(view: \"&str\", via: \"g::view\")\n\
     scalar ViewOnly @extern(lang: \"rust\", type: \"g::A\") @rust(view: \"&str\")\n\
     scalar ViaOnly @extern(lang: \"rust\", type: \"g::B\") @rust(via: \"g::f\")\n\
     scalar BadView @extern(lang: \"rust\", type: \"g::C\") @rust(view: \"Vec<\", via: \"g::f\")\n\
     scalar BadVia @extern(lang: \"rust\", type: \"g::D\") @rust(view: \"&str\", via: \"g::f(\")\n",
  );
  assert_eq!(
    run.spots(DiagnosticKind::RustMisuse),
    [
      run.arg("scalar Bare", "view"),
      run.arg("scalar Bare", "via"),
      run.arg("scalar Foreign", "view"),
      run.arg("scalar Foreign", "via"),
      run.arg("scalar ViewOnly", "view"),
      run.arg("scalar ViaOnly", "via"),
    ]
  );
  assert_eq!(
    run.spots(DiagnosticKind::InvalidRustType),
    [
      run.arg("scalar BadView", "view"),
      run.arg("scalar BadVia", "via")
    ]
  );
  assert_eq!(run.reported.len(), 8, "{:#?}", run.reported);
}

#[test]
fn via_const_needs_view_and_via_and_copy_excludes_them() {
  let run = Run::new(
    "type Query { a: Int }\n\
     scalar Const @extern(lang: \"rust\", type: \"g::A\") @rust(view: \"&str\", via: \"g::f\", viaConst: true)\n\
     scalar LoneConst @extern(lang: \"rust\", type: \"g::B\") @rust(viaConst: true)\n\
     scalar HalfConst @extern(lang: \"rust\", type: \"g::C\") @rust(via: \"g::f\", viaConst: true)\n\
     scalar Plain @extern(lang: \"rust\", type: \"g::D\") @rust(copy: true)\n\
     scalar Both @extern(lang: \"rust\", type: \"g::E\") @rust(copy: true, view: \"&str\", via: \"g::f\")\n\
     scalar CopyOnly @extern(lang: \"ts\", type: \"F\") @rust(copy: true)\n",
  );
  assert_eq!(
    run.spots(DiagnosticKind::RustMisuse),
    [
      run.arg("scalar LoneConst", "viaConst"),
      run.arg("scalar HalfConst", "via"),
      run.arg("scalar HalfConst", "viaConst"),
      run.arg("scalar Both", "copy"),
      run.arg("scalar CopyOnly", "copy"),
    ]
  );
  assert_eq!(run.reported.len(), 5, "{:#?}", run.reported);
}

#[test]
fn literal_is_a_path_and_literal_const_needs_it() {
  let run = Run::new(
    "type Query { a: Int }\n\
     scalar Good @extern(lang: \"rust\", type: \"g::A\") @rust(literal: \"g::lit\", literalConst: true)\n\
     scalar Alone @extern(lang: \"rust\", type: \"g::B\") @rust(literalConst: true)\n\
     scalar NotPath @extern(lang: \"rust\", type: \"g::C\") @rust(literal: \"g::lit(\")\n\
     scalar NoExtern @rust(literal: \"g::lit\")\n",
  );
  assert_eq!(
    run.spots(DiagnosticKind::RustMisuse),
    [
      run.arg("scalar Alone", "literalConst"),
      run.arg("scalar NoExtern", "literal")
    ]
  );
  assert_eq!(
    run.spots(DiagnosticKind::InvalidRustType),
    [run.arg("scalar NotPath", "literal")]
  );
  assert_eq!(run.reported.len(), 3, "{:#?}", run.reported);
}

#[test]
fn collection_needs_a_map_or_set_scalar() {
  let run = Run::new(
    "type Query { a: Int }\n\
     scalar Bag<T> @set @extern(lang: \"rust\", type: \"g::Bag\") @rust(collection: true)\n\
     scalar Table<K, V> @map @extern(lang: \"rust\", type: \"g::Table\") @rust(collection: true)\n\
     scalar Plain @extern(lang: \"rust\", type: \"g::Plain\") @rust(collection: true)\n\
     scalar Bare<T> @set @rust(collection: true)\n",
  );
  assert_eq!(
    run.spots(DiagnosticKind::RustMisuse),
    [
      run.arg("scalar Plain", "collection"),
      run.arg("scalar Bare", "collection")
    ]
  );
  assert_eq!(run.reported.len(), 2, "{:#?}", run.reported);
}

#[test]
fn default_is_an_expression_on_a_field_or_an_input_field() {
  let run = Run::new(
    "type Query {\n\
       a: Int @rust(default: \"1 + 2\")\n\
       b: Int @rust(default: \"1 +\")\n\
     }\n\
     input In { f: Int @rust(default: \"Some(3)\") }\n\
     enum E { A @rust(default: \"1\") }\n\
     type Other @rust(default: \"1\") { c: Int }\n",
  );
  assert_eq!(
    run.spots(DiagnosticKind::InvalidRustType),
    [run.at("default: \"1 +\"")]
  );
  assert_eq!(
    run.spots(DiagnosticKind::RustMisuse),
    [
      run.arg("enum E", "default"),
      run.arg("type Other", "default")
    ]
  );
  let attrs = run.tables.rust_attrs();
  let default = |owner: &str, member: &str| {
    attrs
      .default(run.member(owner, member))
      .map(|expr| expr.to_token_stream().to_string())
  };
  assert_eq!(default("Query", "a").as_deref(), Some("1 + 2"));
  assert_eq!(default("Query", "b"), None);
  assert_eq!(default("In", "f").as_deref(), Some("Some (3)"));
  assert_eq!(default("E", "A"), None);
}

#[test]
fn default_on_a_one_of_field_is_misuse() {
  let run = Run::new(
    "type Query { a: Int }\n\
     input Choice @oneOf { x: Int @rust(default: \"1\") y: Int }\n\
     input Plain { x: Int @rust(default: \"1\") }\n",
  );
  assert_eq!(
    run.spots(DiagnosticKind::RustMisuse),
    [run.arg("input Choice", "default")]
  );
  assert_eq!(run.reported.len(), 1, "{:#?}", run.reported);
  let attrs = run.tables.rust_attrs();
  assert!(attrs.default(run.member("Choice", "x")).is_none());
  assert!(attrs.default(run.member("Plain", "x")).is_some());
}

#[test]
fn part_2_arguments_are_judged_and_not_read() {
  let run = Run::new(
    "type Query { a: Int }\n\
     scalar Money @extern(lang: \"rust\", type: \"g::Money\") @rust(view: \"&str\", via: \"g::view\", viaConst: true, literal: \"g::lit\", literalConst: true)\n\
     scalar Id @extern(lang: \"rust\", type: \"g::Id\") @rust(copy: true)\n",
  );
  assert!(run.reported.is_empty(), "{:#?}", run.reported);
  assert!(run.tables.rust_attrs().name(run.def("Money")).is_none());
}

#[test]
fn default_states_a_fields_default() {
  let run = Run::new("type Query { a: Int @default(value: 1) b: Int }\n");
  assert!(run.reported.is_empty(), "{:#?}", run.reported);
  let field = run.model().member(run.member("Query", "a"));
  let default = field.default().expect("a default");
  assert!(run.model().value(default).kind().is_int());

  // Either form and any name of the directive, and the field starts at it.
  let named = BaseNames::new().with_default_directive("dflt");
  for (options, name) in [
    (CodegenOptions::new(), "^::codegen::default"),
    (
      CodegenOptions::new().with_base_form(BaseForm::File),
      "default",
    ),
    (
      CodegenOptions::new().with_base_names(named),
      "^::codegen::dflt",
    ),
  ] {
    let text = format!("type Query {{ a: Int! @{name}(value: 7) }}\n");
    let analysis = analyze_with_base(&[("schema.graphqlx", &text)], &options);
    let output = generate(&analysis, &options);
    assert!(
      output.diagnostics().is_empty(),
      "{text}: {:#?}",
      output.diagnostics()
    );
    let file = output.file().expect("a file");
    assert!(file.contains("pub const fn new() -> Self"), "{file}");
    assert!(file.contains("7i32"), "{file}");
    assert!(!file.contains("DefaultLiteral"), "{file}");
  }
}

#[test]
fn default_is_unsupported_where_the_analysis_reads_none() {
  let options = CodegenOptions::new().with_default_directive_read(false);
  let text = "type Query { a: Int @^::codegen::default(value: 1) }\n";
  let analysis = analyze_with_base(&[("schema.graphqlx", text)], &options);
  let (_, reported) = begin(&analysis, &options);
  let [diagnostic] = reported.iter().collect::<Vec<_>>()[..] else {
    panic!("not one report: {reported:#?}");
  };
  assert_eq!(diagnostic.code(), DiagnosticKind::Unsupported.code());
  let span = diagnostic.primary().span().expect("the application");
  assert_eq!(
    &text[span.start()..span.end()],
    "@^::codegen::default(value: 1)"
  );
  let help = diagnostic.help().expect("a help");
  assert!(help.contains("with_default_directive"), "{help}");
}

#[test]
fn rust_is_judged_wherever_an_application_stands() {
  // smear's own rule reports the schema's and the directive's too, as `unsupported-directive-location`,
  // but it says nothing within a contribution a phase refused something in, so stage 1 judges each itself:
  // one report at each application's path, and nothing kept. The rule passes over a directive's argument,
  // which stands at the location that a field's does.
  let run = Run::any(
    "schema @rust(name: \"S\") { query: Query }\n\
     type Query { f(a: Int @rust(name: \"a_b\")): Int }\n\
     directive @tag(x: Int @rust(item: \"x\")) @rust(name: \"T\") on OBJECT\n",
  );
  // The path follows the `@`.
  let path = |needle: &str| run.at(needle) + 1;
  assert_eq!(
    run.spots(DiagnosticKind::RustMisuse),
    [
      path("@rust(name: \"S\")"),
      path("@rust(item: \"x\")"),
      path("@rust(name: \"T\")"),
    ]
  );
  assert_eq!(run.reported.len(), 3, "{:#?}", run.reported);
  let messages: Vec<String> = run.reported.iter().map(ToString::to_string).collect();
  for (message, what) in
    messages
      .iter()
      .zip(["the schema", "an argument", "a directive definition"])
  {
    assert!(message.contains(what), "{message}");
  }
}

#[test]
fn rust_is_judged_where_smears_rule_says_nothing() {
  // The argument's default does not fit, so smear's rules say nothing within the directive's
  // contribution: the `@rust` on the argument is refused by stage 1 alone.
  let options = CodegenOptions::new().with_base_form(BaseForm::File);
  let text = "directive @tag(x: Int = \"bad\" @rust(name: \"X\")) on OBJECT\n";
  let analysis = analyze_with_base(&[("schema.graphqlx", text)], &options);
  let codes: Vec<_> = analysis
    .diagnostics()
    .iter()
    .map(|diagnostic| diagnostic.code())
    .collect();
  assert!(codes.contains(&schema::INVALID_DEFAULT_VALUE), "{codes:?}");
  assert!(
    !codes.contains(&schema::UNSUPPORTED_DIRECTIVE_LOCATION),
    "{codes:?}"
  );
  let (_, reported) = begin(&analysis, &options);
  let found: Vec<_> = reported
    .iter()
    .map(|diagnostic| {
      (
        diagnostic.code(),
        diagnostic.primary().span().map(|span| span.start()),
      )
    })
    .collect();
  let path = text.find("@rust").expect("the application") + 1;
  assert_eq!(found, [(DiagnosticKind::RustMisuse.code(), Some(path))]);
}

#[test]
fn a_second_rust_at_one_place_is_refused() {
  // `@rust` is not repeatable: smear's rule reports the second, and stage 1 keeps the first alone.
  let run = Run::any("type Query @rust(name: \"A\") @rust(name: \"B\") { ok: Int }\n");
  assert_eq!(
    run.spots(DiagnosticKind::RustMisuse),
    [run.at("@rust(name: \"B\")") + 1]
  );
  assert_eq!(run.reported.len(), 1, "{:#?}", run.reported);
  assert_eq!(
    run
      .tables
      .rust_attrs()
      .name(run.def("Query"))
      .map(ToString::to_string),
    Some(String::from("A"))
  );
}

#[test]
fn an_argument_given_twice_is_refused() {
  let run = Run::any("type Query @rust(name: \"A\", name: \"B\") { ok: Int }\n");
  assert_eq!(
    run.spots(DiagnosticKind::RustMisuse),
    [run.at("name: \"B\"")]
  );
  assert_eq!(run.reported.len(), 1, "{:#?}", run.reported);
  assert_eq!(
    run
      .tables
      .rust_attrs()
      .name(run.def("Query"))
      .map(ToString::to_string),
    Some(String::from("A"))
  );
}

#[test]
fn default_is_judged_wherever_an_application_stands() {
  // It states the default of an output field alone, and of no argument and no schema.
  let run = Run::any(
    "schema @default(value: 1) { query: Query }\n\
     type Query { f(a: Int @default(value: 1)): Int }\n",
  );
  assert_eq!(
    run.spots(DiagnosticKind::Unsupported),
    [
      run.at("@default(value: 1) {"),
      run.at("@default(value: 1))"),
    ]
  );
  assert_eq!(run.reported.len(), 2, "{:#?}", run.reported);
}

#[test]
fn applications_in_a_schema_without_the_base_are_not_judged() {
  let analysis = crate::test_support::analyze(&[(
    "schema.graphqlx",
    "directive @rust(name: String) on OBJECT\ntype Query @rust(name: \"1a\") { a: Int }\n",
  )]);
  let (tables, reported) = begin(&analysis, &CodegenOptions::new());
  assert!(reported.is_empty(), "{reported:#?}");
  let _ = tables;
}

/// A generator that records, for each field of each definition, what `default_singular` answers.
struct Singulars {
  options: CodegenOptions,
  found: RefCell<Vec<(String, Option<String>)>>,
}

impl Generator for Singulars {
  type Options = CodegenOptions;

  fn options(&self) -> &CodegenOptions {
    &self.options
  }

  fn extra_items(&self, cx: &mut GenCx<'_, '_>, def: Def<'_>) -> Items {
    for field in def.fields() {
      let field = cx.model().member(field);
      let singular = cx.default_singular(self, field);
      self.found.borrow_mut().push((
        field.name().to_owned(),
        singular.map(|ident| ident.to_string()),
      ));
    }
    Items::new()
  }
}

#[test]
fn singular_reads_item() {
  let run = Run::new(
    "type Query {\n\
       tags: [String!]! @rust(item: \"tag\")\n\
       plain: [String!]!\n\
     }\n",
  );
  let generator = Singulars {
    options: CodegenOptions::new(),
    found: RefCell::new(Vec::new()),
  };
  let _ = generate_with(&generator, &run.analysis);
  assert_eq!(
    *generator.found.borrow(),
    [
      ("tags".to_owned(), Some("tag".to_owned())),
      ("plain".to_owned(), None)
    ]
  );
}

#[test]
fn presence_stands_where_absent_and_null_differ() {
  /// The input object of each row whose fields are asked for.
  const OWNER: &str = "I";
  let kept: &[(&str, &[&str])] = &[
    ("input I { a: Int @rust(presence: true) }", &["a"]),
    (
      "input I @rust(presence: true) { a: Int  b: Int!  c: Int = 1  d: Int @rust(presence: false)  \
       e: Int @rust(default: \"None\") }",
      &["a"],
    ),
    (
      "input I<T> @rust(presence: true) { eq: T  all: [T!]  n: T! }",
      &["eq", "all"],
    ),
    (
      "input I { a: Int }\nextend input I @rust(presence: true)",
      &["a"],
    ),
    ("input I { a: Int! @rust(presence: false) }", &[]),
  ];
  for (schema, expected) in kept {
    let run = Run::new(&format!("{schema}\ntype Query {{ ok: Int }}\n"));
    assert!(run.reported.is_empty(), "{schema}: {:#?}", run.reported);
    let Place::Def(owner) = run.def(OWNER) else {
      unreachable!()
    };
    let model = run.model();
    let found: Vec<&str> = model
      .def(owner)
      .input_fields()
      .into_iter()
      .filter(|&field| run.tables.rust_attrs().presence(field))
      .map(|field| model.member(field).name())
      .collect();
    assert_eq!(found, *expected, "{schema}");
  }

  for schema in [
    "input I { a: Int! @rust(presence: true) }",
    "input I { a: Int = 1 @rust(presence: true) }",
    "input I { a: Int @rust(presence: true, default: \"None\") }",
    "input I @oneOf { a: Int @rust(presence: true)  b: Int }",
    "input I @oneOf @rust(presence: true) { a: Int  b: Int }",
    "type T { a: Int @rust(presence: true) }",
    "type T @rust(presence: true) { a: Int }",
    "enum E { A @rust(presence: false) }",
    "scalar S @extern(lang: \"rust\", type: \"u8\") @rust(presence: true)",
  ] {
    let run = Run::new(&format!("{schema}\ntype Query {{ ok: Int }}\n"));
    assert_eq!(
      run.spots(DiagnosticKind::RustMisuse),
      [run.at("presence:")],
      "{schema}: {:#?}",
      run.reported
    );
    assert_eq!(run.reported.len(), 1, "{schema}: {:#?}", run.reported);
  }
}

#[test]
fn each_word_on_an_argument() {
  let run = Run::new(
    "type Query {\n\
       f(\n\
         a: Int @rust(name: \"kind\")\n\
         b: [Int!]! @rust(item: \"one\")\n\
         c: Int @rust(default: \"None\")\n\
         d: Int @rust(presence: true)\n\
         e: Int! @rust(presence: true)\n\
         g: Int @rust(view: \"&str\")\n\
       ): Int\n\
     }\n",
  );
  assert_eq!(
    run.spots(DiagnosticKind::RustMisuse),
    [run.arg("e: Int!", "presence"), run.arg("g: Int", "view")]
  );
  assert_eq!(run.reported.len(), 2, "{:#?}", run.reported);
  let model = run.model();
  let field = model.member(run.member("Query", "f"));
  let argument = |name: &str| {
    let mut arguments = field.arguments().into_iter();
    let found = arguments.find(|&id| model.member(id).name() == name);
    found.unwrap_or_else(|| panic!("no argument `{name}`"))
  };
  let attrs = run.tables.rust_attrs();
  let name = attrs.name(Place::Member(argument("a")));
  assert_eq!(name.map(ToString::to_string).as_deref(), Some("kind"));
  let item = attrs.item(argument("b"));
  assert_eq!(item.map(ToString::to_string).as_deref(), Some("one"));
  assert!(attrs.default(argument("c")).is_some());
  let told: Vec<&str> = field
    .arguments()
    .into_iter()
    .filter(|&id| attrs.presence(id))
    .map(|id| model.member(id).name())
    .collect();
  assert_eq!(told, ["d"]);
}
