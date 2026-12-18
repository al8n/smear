//! Defaults part 1 (§4.5, §6.8, §7.2): output field defaults on `type` / `interface` / `extend`,
//! least-fixed-point `Ty::has_default()` (D6–D8), fill-by-position for object and input-object
//! literals (gate M3), operator-free `const { … }` block and parenthesis transparency (2M2),
//! `missing-default` with self-cycle chains and growing-definition help, DC33 part 1 fixtures,
//! generics and derived instantiations (D11), Z4 part 1 union/interface interim refusal, layer
//! agreement, deep non-recursive traversal, and permutation determinism.
#![cfg(all(any(feature = "std", feature = "alloc"), feature = "analysis"))]

use smear::{
  analysis::graphqlx::{
    Analysis, Cx, Diagnostic, DiagnosticKind, Layout, Limits, MemberId, Model, Namespace, Options,
    Package, PackageId, Packages, Site, SourceFile, SourceId, Tier, TyId, ValueId, ValueKind,
    Visitor, analyze, visit,
  },
  diagnostic::{Diagnose, Location, Severity},
  lexer::tokora::SimpleSpan,
};

const NO_QUERY_ROOT: &str = "smear::schema::missing-query-root-operation-type";
const INVALID_DEFAULT: &str = "smear::schema::invalid-default-value";
const MISSING_REQUIRED_INPUT_FIELD: &str = "smear::schema::missing-required-input-object-field";
const UNDEFINED_INPUT_FIELD: &str = "smear::schema::undefined-input-object-field";
const FIELD_TYPE_NOT_OUTPUT: &str = "smear::schema::field-type-not-output-type";
const ARGUMENT_NOT_INPUT: &str = "smear::schema::argument-type-not-input-type";

const MISSING_DEFAULT: &str = DiagnosticKind::MissingDefault.code().as_str();
const UNKNOWN_ITEM: &str = DiagnosticKind::UnknownItem.code().as_str();
const WIDTH_OVERFLOW: &str = DiagnosticKind::WidthOverflow.code().as_str();
const INVALID_OPERAND: &str = DiagnosticKind::InvalidOperand.code().as_str();

fn analyze_text(text: &str) -> Analysis {
  analyze_with_opts(text, &Limits::new(), &Options::new())
}

fn analyze_with_opts(text: &str, limits: &Limits, options: &Options) -> Analysis {
  let root: Package<&str> = Package::new("app", Layout::Flat, Tier::Std)
    .with_files([SourceFile::new("schema.graphqlx", text)]);
  analyze(&root, &[], limits, options)
}

fn schema_file(analysis: &Analysis) -> SourceId {
  let sources = analysis.sources();
  analysis
    .model()
    .package(PackageId::new(3))
    .sources()
    .into_iter()
    .find(|id: &SourceId| sources.source(*id).path() == "schema.graphqlx")
    .expect("schema.graphqlx")
}

fn reported(analysis: &Analysis) -> Vec<&Diagnostic> {
  analysis
    .diagnostics()
    .iter()
    .filter(|d: &&Diagnostic| d.code().as_str() != NO_QUERY_ROOT)
    .collect()
}

fn codes(analysis: &Analysis) -> Vec<&'static str> {
  reported(analysis)
    .into_iter()
    .map(|d: &Diagnostic| d.code().as_str())
    .collect()
}

fn after(source: SourceId, text: &str, before: &str, literal: &str) -> Location {
  let written = format!("{before}{literal}");
  let start = text
    .find(written.as_str())
    .unwrap_or_else(|| panic!("`{written}` not found in:\n{text}"))
    + before.len();
  Location::new(source.get(), SimpleSpan::new(start, start + literal.len()))
}

fn has_label(diag: &Diagnostic, want: &str) -> bool {
  (0..diag.labels())
    .filter_map(|index: usize| diag.label(index))
    .any(|label| label.text() == want)
}

fn field_of(model: &Model, type_name: &str, field_name: &str) -> MemberId {
  let canonical = format!("^::app::{type_name}");
  let def = model
    .lookup(Namespace::Type, &canonical)
    .unwrap_or_else(|| panic!("missing type `{canonical}`"));
  model
    .def(def)
    .fields()
    .into_iter()
    .find(|&m| model.member(m).name() == field_name)
    .unwrap_or_else(|| panic!("missing field `{field_name}` on `{type_name}`"))
}

fn field_ty(model: &Model, type_name: &str, field_name: &str) -> TyId {
  let member = field_of(model, type_name, field_name);
  let ty_expr = model
    .member(member)
    .ty()
    .unwrap_or_else(|| panic!("field `{type_name}.{field_name}` has no type"));
  model.type_expr(ty_expr).ty()
}

fn input_field_ty(model: &Model, input_name: &str, field_name: &str) -> TyId {
  let canonical = format!("^::app::{input_name}");
  let def = model
    .lookup(Namespace::Type, &canonical)
    .unwrap_or_else(|| panic!("missing input `{canonical}`"));
  let member = model
    .def(def)
    .input_fields()
    .into_iter()
    .find(|&m| model.member(m).name() == field_name)
    .unwrap_or_else(|| panic!("missing input field `{field_name}` on `{input_name}`"));
  let ty_expr = model
    .member(member)
    .ty()
    .unwrap_or_else(|| panic!("input field `{input_name}.{field_name}` has no type"));
  model.type_expr(ty_expr).ty()
}

// -----------------------------------------------------------------------------------------------
// 1. Output field defaults on type, interface, extend type, extend interface
// -----------------------------------------------------------------------------------------------

#[test]
fn output_field_defaults_scalars_collections_constants_and_expressions() {
  let text = r#"
    enum Color { RED GREEN BLUE }
    const TEN: i32 = 10

    interface Named {
      label: string! = "unnamed"
    }
    extend interface Named {
      tag: i32! = 7
    }

    type Query implements Named {
      label: string! = "root"
      tag: i32!
      n: i32! = 42
      wide: u64! = 100u64
      flag: bool! = true
      ch: char! = 'z'
      color: Color! = GREEN
      items: [i32!]! = [1, 2, 3]
      lone: [i32!]! = 5
      set: HashSet<i32>! = set!{ 1, 2 }
      map: HashMap<string, i32>! = map!{ "a" => 1 }
      from_const: i32! = TEN
      computed: i32! = const { TEN + 2 * 3 }
      with_arg(limit: i32! = 5): [string!]! = ["ok"]
      deprecated_field: string! = "old" @deprecated(reason: "legacy")
    }
    extend type Query {
      extra: f64! = 1.5
    }
  "#;
  let analysis = analyze_text(text);
  assert!(
    analysis.is_ok(),
    "expected clean analysis, got: {:?}",
    analysis.diagnostics()
  );
  let model = analysis.model();

  let n_val = model
    .member(field_of(model, "Query", "n"))
    .default()
    .expect("Query.n default");
  assert!(matches!(model.value(n_val).kind(), ValueKind::Int(_)));

  let computed_val = model
    .member(field_of(model, "Query", "computed"))
    .default()
    .expect("Query.computed default");
  let ValueKind::Int(int_val) = model.value(computed_val).kind() else {
    panic!("expected Int for computed default");
  };
  assert_eq!(int_val.to_u128(), Some(16));
  assert!(model.value(computed_val).expr().is_some());

  let iface_label = model
    .member(field_of(model, "Named", "label"))
    .default()
    .expect("Named.label default");
  assert_eq!(
    model.value(iface_label).kind(),
    ValueKind::String("unnamed")
  );

  let iface_tag = model
    .member(field_of(model, "Named", "tag"))
    .default()
    .expect("Named.tag default");
  assert!(matches!(model.value(iface_tag).kind(), ValueKind::Int(_)));

  let ext_extra = model
    .member(field_of(model, "Query", "extra"))
    .default()
    .expect("Query.extra default");
  assert!(matches!(model.value(ext_extra).kind(), ValueKind::Float(_)));
}

#[test]
fn implementation_check_ignores_field_defaults() {
  let text = r#"
    interface I {
      a: i32! = 1
      b: i32!
    }
    type Impl implements I {
      a: i32!
      b: i32! = 2
    }
    type Query { x: Impl }
  "#;
  let analysis = analyze_text(text);
  assert!(
    analysis.is_ok(),
    "implementation check must ignore field defaults: {:?}",
    analysis.diagnostics()
  );
}

#[test]
fn visitor_walks_field_defaults_under_site_default() {
  struct CollectFieldDefaults {
    seen: Vec<(String, ValueId)>,
  }

  impl Visitor for CollectFieldDefaults {
    fn value(&mut self, cx: &mut Cx<'_>, id: ValueId) {
      if cx.site() == Some(Site::Default) {
        let model = cx.model();
        let owner_member = model
          .defs()
          .into_iter()
          .flat_map(|d| model.def(d).fields().into_iter())
          .find(|&m| model.member(m).default() == Some(id));
        if let Some(m) = owner_member {
          self.seen.push((model.member(m).name().to_string(), id));
        }
      }
    }
  }

  let text = r#"
    type Query {
      a: i32! = 1
      b: string! = "hi"
    }
  "#;
  let analysis = analyze_text(text);
  assert!(analysis.is_ok(), "{:?}", analysis.diagnostics());
  let mut visitor = CollectFieldDefaults { seen: Vec::new() };
  let _ = visit(&analysis, Packages::Root, &mut visitor);
  let names: Vec<&str> = visitor.seen.iter().map(|(n, _)| n.as_str()).collect();
  assert_eq!(names, ["a", "b"]);
}

#[test]
fn output_field_default_reports_invalid_default_value_and_width_overflow() {
  let text = r#"
    type Query {
      bad_kind: i32! = "nope"
      bad_null: i32! = null
      bad_width: u8! = 300u8
    }
  "#;
  let analysis = analyze_text(text);
  assert_eq!(
    codes(&analysis),
    [INVALID_DEFAULT, INVALID_DEFAULT, WIDTH_OVERFLOW]
  );
}

// -----------------------------------------------------------------------------------------------
// 2. D7: Ty::has_default() across every type kind
// -----------------------------------------------------------------------------------------------

#[test]
fn ty_has_default_exhaustive_d7() {
  let text = r#"
    scalar Custom
    enum Status { OK FAIL }
    interface Node { id: id! }
    type Leaf implements Node { id: id! }
    union Any = Leaf

    input One @oneOf {
      a: i32
      b: string
    }
    input GoodIn {
      x: i32!
      y: id! = "0"
    }
    input BadIn {
      id: id!
    }
    type GoodObj {
      x: i32!
      name: string!
      tag: id
      custom_id: id! = "default"
    }
    type BadObj {
      id: id!
      name: string!
    }
    type Box<T> {
      item: T!
    }

    input InputProbe {
      null_oneof: One
      null_bad_in: BadIn
      nn_oneof: One!
      nn_good_in: GoodIn!
      nn_bad_in: BadIn!
    }

    type Query {
      # Nullable types always have default `null`
      null_int: i32
      null_id: id
      null_custom: Custom
      null_enum: Status
      null_iface: Node
      null_union: Any
      null_bad_obj: BadObj
      null_nz: NonZero<i32>

      # Lists, sets, maps (even non-null) have empty defaults
      list_bad: [BadObj!]!
      set_id: HashSet<id>!
      map_id: HashMap<id, BadObj!>!

      # Built-in primitives, string, bytes have defaults
      prim_bool: bool!
      prim_char: char!
      prim_i32: i32!
      prim_u64: u64!
      prim_f32: f32!
      prim_f64: f64!
      prim_string: string!
      prim_bytes: bytes!

      # id, NonZero, TypeRef have no type-level default when non-null
      nn_id: id!
      nn_nz: NonZero<i32>!
      # Enums, custom scalars, interfaces, unions have no type-level default when non-null
      nn_enum: Status!
      nn_custom: Custom!
      nn_iface: Node!
      nn_union: Any!

      # Objects depend on their fields
      nn_good_obj: GoodObj!
      nn_bad_obj: BadObj!

      # Closed generic instantiations
      box_i32: Box<i32>!
      box_id: Box<id>!
      box_good_obj: Box<GoodObj>!
      box_bad_obj: Box<BadObj>!
    }

    directive @meta(r: TypeRef!) on OBJECT
  "#;
  let analysis = analyze_text(text);
  assert!(analysis.is_ok(), "{:?}", analysis.diagnostics());
  let model = analysis.model();

  let expect = |type_name: &str, field: &str, want: bool| {
    let ty = field_ty(model, type_name, field);
    assert_eq!(
      model.ty(ty).has_default(),
      want,
      "{type_name}.{field} has_default mismatch"
    );
  };
  let expect_in = |input_name: &str, field: &str, want: bool| {
    let ty = input_field_ty(model, input_name, field);
    assert_eq!(
      model.ty(ty).has_default(),
      want,
      "{input_name}.{field} has_default mismatch"
    );
  };

  for field in [
    "null_int",
    "null_id",
    "null_custom",
    "null_enum",
    "null_iface",
    "null_union",
    "null_bad_obj",
    "null_nz",
    "list_bad",
    "set_id",
    "map_id",
    "prim_bool",
    "prim_char",
    "prim_i32",
    "prim_u64",
    "prim_f32",
    "prim_f64",
    "prim_string",
    "prim_bytes",
    "nn_good_obj",
    "box_i32",
    "box_good_obj",
  ] {
    expect("Query", field, true);
  }

  for field in [
    "nn_id",
    "nn_nz",
    "nn_enum",
    "nn_custom",
    "nn_iface",
    "nn_union",
    "nn_bad_obj",
    "box_id",
    "box_bad_obj",
  ] {
    expect("Query", field, false);
  }

  expect_in("InputProbe", "null_oneof", true);
  expect_in("InputProbe", "null_bad_in", true);
  expect_in("InputProbe", "nn_good_in", true);
  expect_in("InputProbe", "nn_oneof", false);
  expect_in("InputProbe", "nn_bad_in", false);

  // Open generic type parameter has_default() == false
  expect("Box", "item", false);

  // TypeRef! on directive argument has_default() == false
  let meta_def = model
    .lookup(Namespace::Directive, "@^::app::meta")
    .expect("@meta");
  let arg = model
    .def(meta_def)
    .arguments()
    .into_iter()
    .next()
    .expect("r argument");
  let arg_ty = model.type_expr(model.member(arg).ty().unwrap()).ty();
  assert!(!model.ty(arg_ty).has_default(), "TypeRef! has no default");
}

// -----------------------------------------------------------------------------------------------
// 3. D8 least fixed point & DC33 part 1 fixtures
// -----------------------------------------------------------------------------------------------

#[test]
fn dc33_non_null_field_cycle_alone_is_silent_and_has_no_default() {
  let text = r#"
    type A { next: A! }
    type B { c: C! }
    type C { b: B! }
    type Query {
      a: A!
      b: B!
      c: C!
      a_null: A
    }
  "#;
  let analysis = analyze_text(text);
  assert!(
    analysis.is_ok(),
    "a cycle of non-null fields alone must be silent: {:?}",
    analysis.diagnostics()
  );
  let model = analysis.model();
  assert!(!model.ty(field_ty(model, "Query", "a")).has_default());
  assert!(!model.ty(field_ty(model, "Query", "b")).has_default());
  assert!(!model.ty(field_ty(model, "Query", "c")).has_default());
  assert!(model.ty(field_ty(model, "Query", "a_null")).has_default());
}

#[test]
fn dc33_self_cyclic_field_default_reports_missing_default_with_chain() {
  let text = r#"
type A { next: A! = {} }
type Query { a: A! }
"#;
  let analysis = analyze_text(text);
  assert_eq!(codes(&analysis), [MISSING_DEFAULT]);
  let diag = reported(&analysis)[0];
  let schema = schema_file(&analysis);
  assert_eq!(diag.severity(), Severity::Error);
  assert_eq!(diag.primary(), after(schema, text, "next: A! = ", "{}"));
  assert!(
    has_label(diag, "this field has no default"),
    "expected omitted field label on: {diag:?}"
  );
  let help = diag.help().expect("cycle chain help");
  assert!(
    help.contains("`A.next` -> `A.next`"),
    "expected cycle chain in help, got: {help}"
  );
  assert!(
    !analysis
      .model()
      .ty(field_ty(analysis.model(), "Query", "a"))
      .has_default()
  );
}

#[test]
fn dc33_self_cycle_through_block_and_parens_transparent() {
  for rhs in ["const { {} }", "const { ({}) }"] {
    let text = format!("type A {{ next: A! = {rhs} }}\ntype Query {{ a: A! }}\n");
    let analysis = analyze_text(&text);
    assert_eq!(codes(&analysis), [MISSING_DEFAULT], "{rhs}");
    let help = reported(&analysis)[0].help().expect("help");
    assert!(
      help.contains("`A.next` -> `A.next`"),
      "{rhs}: expected cycle chain, got: {help}"
    );
    assert!(
      !analysis
        .model()
        .ty(field_ty(analysis.model(), "Query", "a"))
        .has_default(),
      "{rhs}"
    );
  }
}

#[test]
fn mutual_cycle_two_written_defaults_reports_each_with_its_own_chain() {
  let text = r#"
    type A { b: B! = {} }
    type B { a: A! = {} }
    type Query { a: A! b: B! }
  "#;
  let analysis = analyze_text(text);
  let diags = reported(&analysis);
  assert_eq!(codes(&analysis), [MISSING_DEFAULT, MISSING_DEFAULT]);
  let help0 = diags[0].help().expect("A.b help");
  let help1 = diags[1].help().expect("B.a help");
  assert!(
    help0.contains("`A.b` -> `B.a` -> `A.b`"),
    "unexpected A.b help: {help0}"
  );
  assert!(
    help1.contains("`B.a` -> `A.b` -> `B.a`"),
    "unexpected B.a help: {help1}"
  );
  let model = analysis.model();
  assert!(!model.ty(field_ty(model, "Query", "a")).has_default());
  assert!(!model.ty(field_ty(model, "Query", "b")).has_default());
}

#[test]
fn cycle_broken_by_nullable_or_list_has_default() {
  let text = r#"
    type NodeNull {
      val: i32!
      next: NodeNull = null
    }
    type NodeList {
      val: i32!
      children: [NodeList!]! = []
    }
    type NodeImplicit {
      val: i32!
      next: NodeImplicit
      children: [NodeImplicit!]!
    }
    type Query {
      a: NodeNull! = {}
      b: NodeList! = {}
      c: NodeImplicit! = {}
    }
  "#;
  let analysis = analyze_text(text);
  assert!(analysis.is_ok(), "{:?}", analysis.diagnostics());
  let model = analysis.model();
  assert!(model.ty(field_ty(model, "Query", "a")).has_default());
  assert!(model.ty(field_ty(model, "Query", "b")).has_default());
  assert!(model.ty(field_ty(model, "Query", "c")).has_default());
}

#[test]
fn d8_reads_from_written_default_not_fit_no_cascade() {
  let text = r#"
    type B { x: i32! = "bad" }
    type A { b: B! = {} }
    type Query { a: A! b: B! }
  "#;
  let analysis = analyze_text(text);
  // Only B.x's type error fires; A.b does not cascade missing-default.
  assert_eq!(codes(&analysis), [INVALID_DEFAULT]);
  let model = analysis.model();
  assert!(model.ty(field_ty(model, "Query", "b")).has_default());
  assert!(model.ty(field_ty(model, "Query", "a")).has_default());
}

#[test]
fn d8_nested_cycle_through_written_field() {
  let text = r#"
    type Wrap { inner: A! }
    type A { w: Wrap! = { inner: {} } }
    type Query { a: A! }
  "#;
  let analysis = analyze_text(text);
  assert_eq!(codes(&analysis), [MISSING_DEFAULT]);
  let help = reported(&analysis)[0].help().expect("help");
  assert!(
    help.contains("`A.w` -> `A.w`"),
    "expected self-cycle chain through nested written field, got: {help}"
  );
  assert!(
    !analysis
      .model()
      .ty(field_ty(analysis.model(), "Query", "a"))
      .has_default()
  );
}

// -----------------------------------------------------------------------------------------------
// 4. Fill by position (gate M3) & operator-free block transparency (2M2)
// -----------------------------------------------------------------------------------------------

#[test]
fn object_literal_fill_by_position_holds_only_written_fields_gate_m3() {
  let text = r#"
    type Point {
      x: i32! = 10
      y: i32!
      label: string! = "origin"
    }
    type Outer {
      p: Point! = { x: 3 }
      tag: string! = "t"
    }
    type Query {
      p_direct: Point! = { x: 1 }
      p_block: Point! = const { { x: 1 } }
      p_paren: Point! = const { ({ x: 1 }) }
      p_empty: Point! = {}
      o_nested: Outer! = { p: { x: 4 } }
    }
  "#;
  let analysis = analyze_text(text);
  assert!(analysis.is_ok(), "{:?}", analysis.diagnostics());
  let model = analysis.model();

  for field in ["p_direct", "p_block", "p_paren"] {
    let val = model
      .member(field_of(model, "Query", field))
      .default()
      .unwrap();
    let ValueKind::Object(entries) = model.value(val).kind() else {
      panic!("expected Object for Query.{field}");
    };
    // Gate M3: holds ONLY the written field `x`, never copies of omitted `y` or `label`.
    assert_eq!(
      entries.len(),
      1,
      "Query.{field} must hold only written fields"
    );
    assert_eq!(model.member(entries[0].field()).name(), "x");
    assert!(entries[0].name().is_some());
  }

  let empty_val = model
    .member(field_of(model, "Query", "p_empty"))
    .default()
    .unwrap();
  let ValueKind::Object(entries) = model.value(empty_val).kind() else {
    panic!("expected Object for Query.p_empty");
  };
  assert!(entries.is_empty(), "Query.p_empty must hold 0 entries");

  // Nested object literal in default-leaning position also holds only written fields at every depth.
  let nested_val = model
    .member(field_of(model, "Query", "o_nested"))
    .default()
    .unwrap();
  let ValueKind::Object(outer_entries) = model.value(nested_val).kind() else {
    panic!("expected Object for Query.o_nested");
  };
  assert_eq!(outer_entries.len(), 1);
  assert_eq!(model.member(outer_entries[0].field()).name(), "p");
  let ValueKind::Object(inner_entries) = model.value(outer_entries[0].value()).kind() else {
    panic!("expected nested Object for Query.o_nested.p");
  };
  assert_eq!(inner_entries.len(), 1);
  assert_eq!(model.member(inner_entries[0].field()).name(), "x");
}

#[test]
fn fill_by_position_differs_between_field_default_and_graphql_input() {
  let text = r#"
    type Point {
      x: i32!
      y: i32!
    }
    input Pair {
      x: i32!
      y: i32!
    }
    input PairWithDef {
      x: i32!
      y: i32! = 9
    }
    directive @tag(p: Pair!) on OBJECT
    directive @withdef(p: PairWithDef!) on OBJECT

    type OkDefault {
      # Default-leaning position: omitted `y: i32!` has default 0 -> accepted, holds `x` alone!
      p: Point! = { x: 1 }
    }
    type CopiedInput @withdef(p: { x: 1 }) {
      # GraphQL input position: copies omitted `y: 9` into ValueKind::Object!
      ok: i32
    }
    type BadInput @tag(p: { x: 1 }) {
      # GraphQL input position: omitted required `y: i32!` -> GraphQL rule fires!
      ok: i32
    }
    type Query { ok: OkDefault copied: CopiedInput bad: BadInput }
  "#;
  let analysis = analyze_text(text);
  assert_eq!(codes(&analysis), [MISSING_REQUIRED_INPUT_FIELD]);

  let model = analysis.model();
  let copied_def = model
    .lookup(Namespace::Type, "^::app::CopiedInput")
    .unwrap();
  let app = model.def(copied_def).applications()[0];
  let arg_val = model.application(app).arguments()[0].value();
  let ValueKind::Object(entries) = model.value(arg_val).kind() else {
    panic!("expected Object on @withdef(p:)");
  };
  assert_eq!(
    entries.len(),
    2,
    "GraphQL input position copies omitted default"
  );
  assert!(entries[0].name().is_some());
  assert!(entries[1].name().is_none());
}

#[test]
fn fill_by_position_object_with_no_default_field() {
  let text = r#"
    type User {
      id: id!
      name: string!
    }
    type OkHolder {
      u: User! = { id: "u1" }
      u_null: User = null
      us: [User!]! = { id: "u2" }
    }
    type BadHolder {
      u_missing_id: User! = { name: "bob" }
      u_empty: User = {}
    }
    type Query {
      ok: OkHolder!
      bad: BadHolder!
      user: User!
    }
  "#;
  let analysis = analyze_text(text);
  assert_eq!(codes(&analysis), [MISSING_DEFAULT, MISSING_DEFAULT]);
  let model = analysis.model();
  assert!(!model.ty(field_ty(model, "Query", "user")).has_default());
  assert!(model.ty(field_ty(model, "Query", "ok")).has_default());
  assert!(!model.ty(field_ty(model, "Query", "bad")).has_default());
}

#[test]
fn oneof_keeps_its_rule_in_every_position() {
  let text = r#"
    input Choice @oneOf {
      a: i32
      b: string
    }
    input Holder {
      ok: Choice! = { a: 1 }
      empty: Choice! = {}
      both: Choice! = { a: 1, b: "x" }
      null_field: Choice! = { a: null }
    }
    type Query { ok: i32 }
  "#;
  let analysis = analyze_text(text);
  assert_eq!(
    codes(&analysis),
    [INVALID_DEFAULT, INVALID_DEFAULT, INVALID_DEFAULT]
  );

  // Even if an output field mistakenly names a @oneOf input object, coercion enforces @oneOf
  // rather than filling omitted fields (`empty` fails coercion; `ok` fails field-type-not-output).
  let bad_field_empty = r#"
    input Choice @oneOf { a: i32, b: string }
    type Query { empty: Choice! = {} }
  "#;
  assert_eq!(codes(&analyze_text(bad_field_empty)), [INVALID_DEFAULT]);

  let bad_field_ok = r#"
    input Choice @oneOf { a: i32, b: string }
    type Query { ok: Choice! = { a: 1 } }
  "#;
  assert_eq!(codes(&analyze_text(bad_field_ok)), [FIELD_TYPE_NOT_OUTPUT]);
}

#[test]
fn unknown_field_and_null_field_on_object_literal_in_field_default() {
  let text = r#"
    type Point {
      x: i32!
      y: i32!
    }
    input Pair {
      x: i32!
      y: i32!
    }
    input Holder {
      bad_in_field: Pair! = { x: 1, y: 1, z: 2 }
      bad_in_null: Pair! = { x: null, y: 1 }
    }
    type Query {
      bad_obj_field: Point! = { x: 1, z: 2 }
      bad_obj_null: Point! = { x: null }
    }
  "#;
  let analysis = analyze_text(text);
  assert_eq!(
    codes(&analysis),
    [
      UNDEFINED_INPUT_FIELD,
      MISSING_REQUIRED_INPUT_FIELD,
      INVALID_DEFAULT,
      INVALID_DEFAULT
    ]
  );
}

#[test]
fn constant_and_expression_used_at_object_field_default_refused_cleanly() {
  let text = r#"
    const N: i32 = 1
    type Point { x: i32!, y: i32! }
    type Query {
      from_const: Point! = N
      from_expr: Point! = const { 1 + 2 }
      from_scalar: Point! = 42
    }
  "#;
  let analysis = analyze_text(text);
  assert_eq!(
    codes(&analysis),
    [INVALID_DEFAULT, INVALID_OPERAND, INVALID_DEFAULT]
  );
}

// -----------------------------------------------------------------------------------------------
// 5. Generics, derived instantiations (D11), and growing definitions
// -----------------------------------------------------------------------------------------------

#[test]
fn generic_field_default_checked_at_written_and_derived_instantiations() {
  let text = r#"
    type Point { x: i32!, y: i32! }
    type User { id: id!, name: string! }
    type Admin { id: id!, name: string! }
    type Box<T> { value: T! = {} }
    type Holder<U> { inner: Box<U> }

    type Query {
      good: Box<Point>
      bad_written: Box<User>
      bad_derived: Holder<Admin>
    }
  "#;
  let analysis = analyze_text(text);
  assert_eq!(codes(&analysis), [MISSING_DEFAULT, MISSING_DEFAULT]);
  let diags = reported(&analysis);
  let schema = schema_file(&analysis);
  assert_eq!(
    diags[0].primary(),
    after(schema, text, "bad_written: ", "Box<User>")
  );
  assert_eq!(
    diags[1].primary(),
    after(schema, text, "bad_derived: ", "Holder<Admin>")
  );
  assert!(has_label(diags[0], "this field has no default"));
  assert!(has_label(diags[1], "this derives that instantiation"));
  assert!(has_label(diags[1], "this field has no default"));
}

#[test]
fn generic_self_cyclic_field_default_reports_missing_default_with_chain() {
  let text = r#"
    type Node<T> {
      val: T!
      next: Node<T>! = {}
    }
    type Query {
      n: Node<i32>!
    }
  "#;
  let analysis = analyze_text(text);
  assert_eq!(codes(&analysis), [MISSING_DEFAULT]);
  let help = reported(&analysis)[0].help().expect("help");
  assert!(
    help.contains("`Node.next` -> `Node.next`"),
    "expected generic self-cycle chain, got: {help}"
  );
  assert!(
    !analysis
      .model()
      .ty(field_ty(analysis.model(), "Query", "n"))
      .has_default()
  );
}

#[test]
fn growing_generic_derived_instantiation_has_no_default_and_explains_why() {
  let text = r#"
    type Grow<T> {
      val: T!
      deeper: Grow<[T]>!
    }
    type GrowNullable<T> {
      val: T!
      deeper: GrowNullable<[T]>
    }
    type Query {
      bad: Grow<i32>! = {}
      good: GrowNullable<i32>! = {}
    }
  "#;
  let analysis = analyze_text(text);
  assert_eq!(codes(&analysis), [MISSING_DEFAULT]);
  let help = reported(&analysis)[0].help().expect("growing help");
  assert!(
    help.contains("growing definition `Grow`"),
    "expected growing definition explanation in help, got: {help}"
  );
  let model = analysis.model();
  assert!(!model.ty(field_ty(model, "Query", "bad")).has_default());
  assert!(model.ty(field_ty(model, "Query", "good")).has_default());
}

// -----------------------------------------------------------------------------------------------
// 6. Z4 part 1 interim: union- and interface-typed output field defaults
// -----------------------------------------------------------------------------------------------

#[test]
fn union_and_interface_field_defaults_are_interim_unknown_item() {
  for text in [
    "type A { x: i32! }\nunion U = A\ntype Query { u: U = A }\n",
    "type A { x: i32! }\nunion U = A\ntype Query { u: U = null }\n",
    "type A { x: i32! }\nunion U = A\ntype Query { us: [U] = [A] }\n",
    "interface I { x: i32! }\ntype A implements I { x: i32! }\ntype Query { i: I = A }\n",
    "type A { x: i32! }\nunion U = A\ntype Box<T> { v: T = {} }\ntype Query { b: Box<U> }\n",
  ] {
    let analysis = analyze_text(text);
    assert_eq!(codes(&analysis), [UNKNOWN_ITEM], "{text}");
    assert!(!analysis.is_ok(), "{text}");
  }

  // Empty list of unions and null list of unions are accepted.
  let ok_list = r#"
    type A { x: i32! }
    union U = A
    type Query {
      empty: [U] = []
      null_list: [U] = null
    }
  "#;
  let analysis = analyze_text(ok_list);
  assert!(analysis.is_ok(), "{:?}", analysis.diagnostics());

  // A union-typed argument still keeps GraphQL's argument-type-not-input-type rule.
  let bad_arg = r#"
    type A { x: i32! }
    union U = A
    type Query { f(u: U = 1): i32 }
  "#;
  let analysis = analyze_text(bad_arg);
  assert_eq!(codes(&analysis), [ARGUMENT_NOT_INPUT]);
}

// -----------------------------------------------------------------------------------------------
// 7. Non-recursive deep chain, both parser layers, and permutation determinism
// -----------------------------------------------------------------------------------------------

#[cfg(feature = "std")]
#[test]
fn deep_object_chain_does_not_overflow_stack() {
  let handle = std::thread::Builder::new()
    .name("d8-deep-chain".into())
    .stack_size(2 * 1024 * 1024)
    .spawn(|| {
      let depth = 500usize;
      let mut text = String::new();
      for i in 0..depth {
        text.push_str(&format!("type T{i} {{ next: T{}! }}\n", i + 1));
      }
      text.push_str(&format!("type T{depth} {{ end: i32! }}\n"));
      text.push_str("type Query { root: T0! = {} }\n");

      let analysis = analyze_text(&text);
      assert!(analysis.is_ok(), "{:?}", analysis.diagnostics());
      assert!(
        analysis
          .model()
          .ty(field_ty(analysis.model(), "Query", "root"))
          .has_default()
      );

      // Now break the bottom with `id!` and verify missing-default without recursion.
      let bad_text = text.replace("end: i32!", "end: id!");
      let bad = analyze_text(&bad_text);
      assert_eq!(codes(&bad), [MISSING_DEFAULT]);
      assert!(
        !bad
          .model()
          .ty(field_ty(bad.model(), "Query", "root"))
          .has_default()
      );
    })
    .expect("spawn thread");
  handle
    .join()
    .expect("thread completed without stack overflow");
}

#[cfg(all(feature = "rowan_0_17", feature = "std"))]
#[test]
fn both_parser_layers_produce_identical_models_and_diagnostics() {
  use smear::{analysis::graphqlx::analyze_with, parser::graphqlx::Lossless};

  for text in [
    "type Point { x: i32! = 1 y: i32! }\ntype Query { p: Point! = const { ({ x: 2 }) } }\n",
    "type A { next: A! = {} }\ntype Query { a: A! }\n",
    "type User { id: id! name: string! }\ntype Box<T> { v: T! = {} }\ntype Query { b: Box<User> }\n",
    "type A { x: i32! }\nunion U = A\ntype Query { u: U = A }\n",
  ] {
    let root: Package<&str> = Package::new("app", Layout::Flat, Tier::Std)
      .with_files([SourceFile::new("schema.graphqlx", text)]);
    let syntactic = analyze(&root, &[], &Limits::new(), &Options::new());
    let (lossless, _) = analyze_with(
      &Lossless::new(),
      &root,
      &[],
      &Limits::new(),
      &Options::new(),
    );
    assert_eq!(lossless, syntactic, "{text:?}");
  }
}

#[test]
fn file_order_permutation_is_deterministic() {
  let files = [
    ("a.graphqlx", "type A { b: B! = {} }\n"),
    ("b.graphqlx", "type B { c: C! = {} }\n"),
    ("c.graphqlx", "type C { a: A! = {} }\n"),
    ("q.graphqlx", "type Query { a: A! b: B! c: C! }\n"),
  ];
  let forward = Package::new("app", Layout::Flat, Tier::Std)
    .with_files(files.iter().map(|&(p, s)| SourceFile::new(p, s)));
  let reverse = Package::new("app", Layout::Flat, Tier::Std)
    .with_files(files.iter().rev().map(|&(p, s)| SourceFile::new(p, s)));
  let a = analyze(&forward, &[], &Limits::new(), &Options::new());
  let b = analyze(&reverse, &[], &Limits::new(), &Options::new());
  assert_eq!(a, b);
  assert_eq!(
    codes(&a),
    [MISSING_DEFAULT, MISSING_DEFAULT, MISSING_DEFAULT]
  );
}
