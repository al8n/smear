use std::sync::Mutex;

use smear_compiler::graphqlx::{Def, Member, MemberId, Model, Namespace, schema};
use syn::parse_quote;
use vitrina_codegen::FieldModel;

use super::*;
use crate::{
  CodegenOptions, GenCx, Generator, HeldType, Items, Plan, Plugin, PluginCx,
  test_support::{analyze, analyze_all, analyze_with_base, begin, begin_run, run_with, stating},
  types::size::MAX_TYPES,
};

/// The member `name` of the type `owner`.
fn member_id(model: &Model, owner: &str, name: &str) -> MemberId {
  let def = model
    .lookup(Namespace::Type, owner)
    .unwrap_or_else(|| panic!("no type `{owner}`"));
  let def = model.def(def);
  def
    .fields()
    .into_iter()
    .chain(def.input_fields())
    .find(|&id| model.member(id).name() == name)
    .unwrap_or_else(|| panic!("no field `{owner}.{name}`"))
}

/// `layer` in short: `N` is `Nullable`, `L` a list, `S` a set, `M` a map, `B` bytes, `V` a value,
/// `T` and `T!` a parameter.
fn short(layer: &Layer) -> String {
  match layer {
    Layer::Nullable(inner) => format!("N({})", short(inner)),
    Layer::List(inner) => format!("L({})", short(inner)),
    Layer::Set(inner) => format!("S({})", short(inner)),
    Layer::Map { key, value } => format!("M({}, {})", short(key), short(value)),
    Layer::Bytes => String::from("B"),
    Layer::Param { non_null: false } => String::from("T"),
    Layer::Param { non_null: true } => String::from("T!"),
    Layer::Value => String::from("V"),
  }
}

/// A member, and its layers in short.
struct Row(&'static str, &'static str, &'static str);

const SCHEMA: &str = "use ^::codegen::rust\n\
  type Query { q: Int }\n\
  extend schema @repr(for: bytes, lang: \"rust\", type: \"::std::vec::Vec<u8>\")\n\
  scalar Hash32 @extern(lang: \"rust\", type: \"[u8; 32]\")\n\
  scalar Bag<T> @set @extern(lang: \"rust\", type: \"g::Bag\")\n\
  scalar Table<K, V> @map @extern(lang: \"rust\", type: \"g::Table\")\n\
  enum E { A }\n\
  type Obj { x: Int }\n\
  type Page<T> { first: T! }\n\
  type Node { next: Node @heap  again: Node }\n\
  type A {\n\
    a: bytes!  b: bytes  c: [u8!]!  d: [u8]!  e: [bytes!]!\n\
    f: HashMap<bytes, [u8!]!>!  g: HashMap<string, Int>!  h: BTreeSet<bytes>!\n\
    i: string!  j: Int!  k: E!  l: Obj!  m: Page<bytes!>!  n: Hash32!\n\
    o: Bag<Int!>!  p: Table<string, Int!>!\n\
    q: [u8!]! @repr(lang: \"rust\", type: \"crate::Blob\")\n\
  }\n\
  type P<T> { a: T  b: T!  c: [T]! }\n\
  type M<K, V> where K: MapKey { m: HashMap<K, V>! }\n\
  input Pick @oneOf { b: bytes  t: Int }\n\
  input D<T> { a: Int @rust(presence: true)  x: T @rust(presence: true) }\n";

#[test]
fn each_layer_is_the_schemas() {
  let rows = [
    Row("^::app::A", "a", "B"),
    Row("^::app::A", "b", "N(B)"),
    Row("^::app::A", "c", "L(V)"),
    Row("^::app::A", "d", "L(N(V))"),
    Row("^::app::A", "e", "L(B)"),
    Row("^::app::A", "f", "M(B, L(V))"),
    Row("^::app::A", "g", "M(V, N(V))"),
    Row("^::app::A", "h", "S(B)"),
    Row("^::app::A", "i", "V"),
    Row("^::app::A", "j", "V"),
    Row("^::app::A", "k", "V"),
    Row("^::app::A", "l", "V"),
    Row("^::app::A", "m", "V"),
    Row("^::app::A", "n", "V"),
    Row("^::app::A", "o", "S(V)"),
    Row("^::app::A", "p", "M(V, V)"),
    Row("^::app::A", "q", "L(V)"),
    Row("^::app::Node", "next", "N(V)"),
    Row("^::app::Node", "again", "N(V)"),
    Row("^::app::P", "a", "T"),
    Row("^::app::P", "b", "T!"),
    Row("^::app::P", "c", "L(T)"),
    Row("^::app::M", "m", "M(T!, T)"),
    Row("^::app::Pick", "b", "B"),
    Row("^::app::D", "a", "N(V)"),
    Row("^::app::D", "x", "N(T!)"),
  ];
  let options = CodegenOptions::new();
  let analysis = analyze_with_base(&[("schema.graphqlx", SCHEMA)], &options);
  let model = analysis.model();
  let (tables, _) = begin(&analysis, &options);
  for Row(owner, name, expected) in rows {
    let found = of(model, &tables, member_id(model, owner, name));
    assert_eq!(
      found.as_ref().map(short).as_deref(),
      Some(expected),
      "{owner}.{name}"
    );
  }

  // A definition that the run's plan holds as another type is a value all the same.
  let mut plan = Plan::new(&analysis);
  plan.hold_as(
    model.lookup(Namespace::Type, "^::app::Obj").expect("`Obj`"),
    HeldType::new(parse_quote!(crate::Obj)),
  );
  let (tables, _) = begin_run(&analysis, &options, &plan);
  let held = of(model, &tables, member_id(model, "^::app::A", "l"));
  assert_eq!(held, Some(Layer::Value));
}

#[test]
fn a_one_of_of_a_stated_package_is_one_too() {
  let analysis = analyze_all(&[
    ("app", "type Query { q: Int }\n"),
    ("ops", "input Pick @oneOf { b: bytes  t: Int }\n"),
  ]);
  let model = analysis.model();
  let (tables, _) = begin(&analysis, &stating(&[("ops", "::ops_items")]));
  let found = of(model, &tables, member_id(model, "^::ops::Pick", "b"));
  assert_eq!(found, Some(Layer::Bytes));
}

#[test]
fn a_type_past_the_ceiling_has_no_layers() {
  let params: Vec<String> = (0..MAX_TYPES).map(|i| format!("T{i}")).collect();
  let text = format!(
    "type G<{}> {{ v: Int }}\ntype Q {{ n: Int  g: G<{}> }}\n",
    params.join(", "),
    vec!["Int!"; params.len()].join(", ")
  );
  let analysis = analyze(&[("schema.graphqlx", &text)]);
  let model = analysis.model();
  let member = member_id(model, "^::app::Q", "g");
  // A run that writes the position stops at it, so only one that leaves it out can ask.
  let mut plan = Plan::new(&analysis);
  plan.leave_out(member);
  let (tables, _) = begin_run(&analysis, &CodegenOptions::new(), &plan);
  let (found, steps) = crate::steps::counted(|| of(model, &tables, member));
  assert_eq!(found, None);
  assert!(steps < 16 * MAX_TYPES as usize, "{steps} steps");
}

#[test]
fn a_type_that_did_not_resolve_has_no_layers() {
  let analysis = analyze(&[("schema.graphqlx", "type A { x: Missing  y: [Missing!]! }\n")]);
  let model = analysis.model();
  let (tables, _) = begin(&analysis, &CodegenOptions::new());
  for name in ["x", "y"] {
    let found = of(model, &tables, member_id(model, "^::app::A", name));
    assert_eq!(found, None, "{name}");
  }
}

/// A generator that records the layers of `A.e` when it is asked for the field.
struct Asking {
  options: CodegenOptions,
  heard: Mutex<Option<Layer>>,
}

impl Generator for Asking {
  type Options = CodegenOptions;

  fn options(&self) -> &CodegenOptions {
    &self.options
  }

  fn field(&self, cx: &mut GenCx<'_, '_>, owner: Def<'_>, field: Member<'_>) -> Option<FieldModel> {
    if owner.name() == "A" {
      *self.heard.lock().expect("no panic") = cx.layers(field.id());
    }
    cx.default_field(self, owner, field)
  }
}

/// A plugin that records the layers of `A`'s field.
#[derive(Default)]
struct Listening(Mutex<Option<Layer>>);

impl Plugin for Listening {
  fn name(&self) -> &str {
    "listening"
  }

  fn items(&self, cx: &mut PluginCx<'_, '_>, def: Def<'_>) -> Items {
    if def.name() == "A" {
      for field in def.fields() {
        *self.0.lock().expect("no panic") = cx.layers(field);
      }
    }
    Items::new()
  }
}

#[test]
fn both_contexts_answer_alike() {
  let analysis = analyze(&[(
    "schema.graphqlx",
    "type A { e: [bytes!]! }\ntype Query { a: A }\n",
  )]);
  let generator = Asking {
    options: CodegenOptions::new().with_waived([schema::MISSING_QUERY_ROOT_OPERATION_TYPE]),
    heard: Mutex::new(None),
  };
  let plugin = Listening::default();
  let output = run_with(&generator, Plan::new(&analysis), &[&plugin], &analysis);
  assert!(output.file().is_some(), "{:#?}", output.diagnostics());
  let expected = Some(Layer::List(Box::new(Layer::Bytes)));
  assert_eq!(*generator.heard.lock().expect("no panic"), expected);
  assert_eq!(*plugin.0.lock().expect("no panic"), expected);
}
