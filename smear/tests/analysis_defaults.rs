//! Defaults (§4.5, §4.3, §5.3, §6.8, §7.2): output field defaults on `type` / `interface` /
//! `extend`, definition-level defaults on `enum` / `scalar` / `interface` (D3, D5), typed forms as
//! ascriptions (`T { … }` and `T(…)`, gate S2, `Value::typed()`, `ValueKind::Variant`), DC26 and
//! DC36, 2N2, typed operands in constant expressions, least-fixed-point `Ty::has_default()`
//! (D6–D8), fill-by-position for object and input-object literals (gate M3), operator-free
//! `const { … }` block and parenthesis transparency (2M2), `missing-default` with self-cycle
//! chains and growing-definition help, DC33 part 1 & part 2 fixtures, parameter-typed defaults
//! (D9, D10, gate S1, §4.5:880 empties-alone coercion, `parameter-typed-default`), generics and
//! derived instantiations (D11), Z5 union interim refusal, layer agreement, deep non-recursive
//! traversal (incl. 2S4), and permutation determinism.
#![cfg(all(any(feature = "std", feature = "alloc"), feature = "analysis"))]

use smear::{
  analysis::graphqlx::{
    Analysis, Cx, Diagnostic, DiagnosticKind, Layout, Limits, LiteralKind, MemberId, Model,
    Namespace, Options, Package, PackageId, Packages, Site, SourceFile, SourceId, Tier, TyId,
    TyKind, ValueId, ValueKind, Visitor, analyze, visit,
  },
  diagnostic::{Diagnose, Location, Severity},
  lexer::tokora::SimpleSpan,
};

const NO_QUERY_ROOT: &str = "smear::schema::missing-query-root-operation-type";
const INVALID_DEFAULT: &str = "smear::schema::invalid-default-value";
const UNDEFINED_TYPE: &str = "smear::schema::undefined-type";
const MISSING_REQUIRED_INPUT_FIELD: &str = "smear::schema::missing-required-input-object-field";
const UNDEFINED_INPUT_FIELD: &str = "smear::schema::undefined-input-object-field";
const FIELD_TYPE_NOT_OUTPUT: &str = "smear::schema::field-type-not-output-type";
const ARGUMENT_NOT_INPUT: &str = "smear::schema::argument-type-not-input-type";

const MISSING_DEFAULT: &str = DiagnosticKind::MissingDefault.code().as_str();
const PARAMETER_TYPED_DEFAULT: &str = DiagnosticKind::ParameterTypedDefault.code().as_str();
const UNKNOWN_ITEM: &str = DiagnosticKind::UnknownItem.code().as_str();
const WIDTH_OVERFLOW: &str = DiagnosticKind::WidthOverflow.code().as_str();
const ARITHMETIC_OVERFLOW: &str = DiagnosticKind::ArithmeticOverflow.code().as_str();
const INVALID_OPERAND: &str = DiagnosticKind::InvalidOperand.code().as_str();
const INVALID_CONSTANT: &str = DiagnosticKind::InvalidConstantValue.code().as_str();
const CONSTANT_CYCLE: &str = DiagnosticKind::ConstantCycle.code().as_str();
const SHADOWED_PRIMITIVE: &str = DiagnosticKind::ShadowedPrimitive.code().as_str();
const RESOURCE_LIMIT: &str = DiagnosticKind::ResourceLimit.code().as_str();
const GENERIC_ARITY: &str = DiagnosticKind::GenericArity.code().as_str();
const UNSATISFIED_BOUND: &str = DiagnosticKind::UnsatisfiedBound.code().as_str();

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
    type Box<T = Point> { value: T! = {} }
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
    type Node<T = i32> {
      val: T!
      next: Node<T>! = {}
    }
    type Query {
      n: Node<i32>!
    }
  "#;
  let analysis = analyze_text(text);
  assert_eq!(codes(&analysis), [MISSING_DEFAULT, MISSING_DEFAULT]);
  for diag in reported(&analysis) {
    let help = diag.help().expect("help");
    assert!(
      help.contains("`Node.next` -> `Node.next`"),
      "expected generic self-cycle chain, got: {help}"
    );
  }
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
// 6. Z5 interim: union-typed output field defaults
// -----------------------------------------------------------------------------------------------

#[test]
fn union_field_defaults_are_interim_unknown_item() {
  for text in [
    "type A { x: i32! }\nunion U = A\ntype Query { u: U = A }\n",
    "type A { x: i32! }\nunion U = A\ntype Query { u: U = null }\n",
    "type A { x: i32! }\nunion U = A\ntype Query { us: [U] = [A] }\n",
    "type A { x: i32! }\nunion U = A\ntype Box<T = A> { v: T = {} }\ntype Query { b: Box<U> }\n",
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
// 7. Part 2: definition-level defaults (enum, scalar, interface) & built-in scalar refusal
// -----------------------------------------------------------------------------------------------

#[test]
fn definition_defaults_enum_scalar_and_interface_update_has_default() {
  let text = r#"
    enum Color { RED GREEN BLUE } = GREEN
    enum Plain { A B }
    scalar Duration = 0
    scalar Json = { a: 1 }
    scalar Opaque
    interface Node { x: i32! } = Leaf
    interface Rich { x: i32!  label: string! } = const { Leaf { label: "ok" } }
    interface Bare { x: i32! }
    type Leaf implements Node & Rich & Bare { x: i32!  label: string! }
    type Query {
      c: Color!
      p: Plain!
      d: Duration!
      j: Json!
      o: Opaque!
      n: Node!
      r: Rich!
      b: Bare!
    }
  "#;
  let analysis = analyze_text(text);
  assert!(analysis.is_ok(), "{:?}", analysis.diagnostics());
  let model = analysis.model();

  for (field, want) in [
    ("c", true),
    ("p", false),
    ("d", true),
    ("j", true),
    ("o", false),
    ("n", true),
    ("r", true),
    ("b", false),
  ] {
    assert_eq!(
      model.ty(field_ty(model, "Query", field)).has_default(),
      want,
      "Query.{field} has_default"
    );
  }

  let color_def = model.lookup(Namespace::Type, "^::app::Color").unwrap();
  let color_default = model.def(color_def).default().expect("Color default");
  assert!(matches!(
    model.value(color_default).kind(),
    ValueKind::Enum(_)
  ));

  let dur_def = model.lookup(Namespace::Type, "^::app::Duration").unwrap();
  let dur_default = model.def(dur_def).default().expect("Duration default");
  assert!(matches!(
    model.value(dur_default).kind(),
    ValueKind::Literal(_)
  ));

  let node_def = model.lookup(Namespace::Type, "^::app::Node").unwrap();
  let leaf_def = model.lookup(Namespace::Type, "^::app::Leaf").unwrap();
  let node_default = model.def(node_def).default().expect("Node default");
  let ValueKind::Variant(node_var) = model.value(node_default).kind() else {
    panic!("expected Variant on Node default");
  };
  assert_eq!(node_var.index(), None);
  assert_eq!(node_var.value(), None);
  assert!(model.value(node_default).path().is_some());
  assert!(matches!(
    model.ty(node_var.member()).kind(),
    TyKind::Named(named) if named.def() == leaf_def && !model.ty(node_var.member()).non_null()
  ));

  let rich_def = model.lookup(Namespace::Type, "^::app::Rich").unwrap();
  let rich_default = model.def(rich_def).default().expect("Rich default");
  let ValueKind::Variant(rich_var) = model.value(rich_default).kind() else {
    panic!("expected Variant on Rich default");
  };
  assert!(model.value(rich_default).typed().is_some());
  assert_eq!(rich_var.index(), None);
  let inner = rich_var.value().expect("Rich variant inner object");
  let ValueKind::Object(entries) = model.value(inner).kind() else {
    panic!("expected Object inside Rich variant");
  };
  // Fill-by-position: holds only the written field `label` (`x: i32!` defaults to 0).
  assert_eq!(entries.len(), 1);
  assert_eq!(model.member(entries[0].field()).name(), "label");
}

#[test]
fn definition_defaults_refuse_null_and_replaced_builtin_scalars() {
  for text in [
    "enum Color { RED } = null\ntype Query { x: i32 }\n",
    "scalar Custom = null\ntype Query { x: i32 }\n",
    "interface Node { x: i32! } = null\ntype Query { x: i32 }\n",
  ] {
    let analysis = analyze_text(text);
    assert_eq!(codes(&analysis), [INVALID_DEFAULT], "{text}");
  }

  for text in [
    "scalar Int = 1\ntype Query { x: i32 }\n",
    "scalar ID = \"a\"\ntype Query { x: i32 }\n",
    "scalar String = \"\"\ntype Query { x: i32 }\n",
  ] {
    let analysis = analyze_text(text);
    assert_eq!(codes(&analysis), [INVALID_DEFAULT], "{text}");
    let help = reported(&analysis)[0]
      .help()
      .expect("D7 help on replaced built-in scalar");
    assert!(
      help.contains("D7") || help.contains("built-in"),
      "expected D7 built-in help, got: {help}"
    );
  }

  // Declaring `scalar Int = 1` in a sub-module defines a user scalar (not replacing GraphQL's
  // root built-in), so it is accepted cleanly with its own default.
  let sub_int = r#"
    mod sub {
      scalar Int = 1
    }
    type Query { x: sub::Int! }
  "#;
  let analysis = analyze_text(sub_int);
  assert!(analysis.is_ok(), "{:?}", analysis.diagnostics());
  assert!(codes(&analysis).is_empty(), "{:?}", codes(&analysis));
  assert!(
    analysis
      .model()
      .ty(field_ty(analysis.model(), "Query", "x"))
      .has_default()
  );

  // Shadowing a GraphQLx primitive in a sub-module defines a user scalar with a
  // `shadowed-primitive` warning alone, and its own default is accepted.
  let shadowed = r#"
    mod sub {
      scalar i32 = 1
    }
    type Query { x: sub::i32! }
  "#;
  let analysis = analyze_text(shadowed);
  assert!(analysis.is_ok(), "{:?}", analysis.diagnostics());
  assert_eq!(codes(&analysis), [SHADOWED_PRIMITIVE]);
  assert!(
    analysis
      .model()
      .ty(field_ty(analysis.model(), "Query", "x"))
      .has_default()
  );
}

// -----------------------------------------------------------------------------------------------
// 8. Part 2: typed forms as ascriptions (gate S2), 2N2, constant expressions, S5 cycles
// -----------------------------------------------------------------------------------------------

#[test]
fn typed_forms_are_ascriptions_never_conversions_gate_s2() {
  let ok = r#"
    scalar Json
    scalar Url
    const HOME: Url = "https://example.com"
    type Ints = [i32]
    enum Color { RED GREEN }
    type Point { x: i32!  y: i32! }
    input In { x: i32!  y: i32! = 9 }
    type Query {
      u: u16! = u16(300)
      nz: NonZero<u32>! = NonZeroU32(5)
      id_cap: id! = ID("abc")
      id_low: id! = id("def")
      col: Color! = Color(RED)
      pt: Point! = Point { x: 1 }
      j: Json! = Json { a: 1 }
      u1: Url! = Url("https://example.com")
      u2: Url! = Url(HOME)
      xs: [i32]! = Ints([1, 2])
      lone_alias: [i32]! = Ints(7)
      lone_elem: [u8]! = u8(4)
      raw_bytes: bytes! = [u8(1), u8(2)]
      expr_bytes: bytes! = const { [u8(1), u8(1 + 2)] }
      f(inp: In! = In { x: 1 }): i32
    }
  "#;
  let analysis = analyze_text(ok);
  assert!(analysis.is_ok(), "{:?}", analysis.diagnostics());
  let model = analysis.model();

  for field in [
    "u",
    "nz",
    "id_cap",
    "id_low",
    "col",
    "pt",
    "j",
    "u1",
    "u2",
    "xs",
    "lone_alias",
    "f",
  ] {
    if field == "f" {
      let f = field_of(model, "Query", "f");
      let arg = model.member(f).arguments().into_iter().next().unwrap();
      let val = model.member(arg).default().unwrap();
      assert!(model.value(val).typed().is_some(), "Query.f(inp:) typed");
      let ValueKind::Object(entries) = model.value(val).kind() else {
        panic!("expected Object for In {{ x: 1 }}");
      };
      // GraphQL input position copies omitted field default `y = 9`.
      assert_eq!(entries.len(), 2);
      continue;
    }
    let val = model
      .member(field_of(model, "Query", field))
      .default()
      .unwrap();
    assert!(
      model.value(val).typed().is_some(),
      "Query.{field} must record Value::typed()"
    );
  }

  let pt_val = model
    .member(field_of(model, "Query", "pt"))
    .default()
    .unwrap();
  let ValueKind::Object(pt_entries) = model.value(pt_val).kind() else {
    panic!("expected Object for Point {{ x: 1 }}");
  };
  assert_eq!(
    pt_entries.len(),
    1,
    "Point {{ x: 1 }} holds written field alone"
  );

  // Type mismatch refuses conversion: `u16(300)` at `u32`, `i32(1)` at `f64`, `Point {}` at `Other`.
  let bad = r#"
    type Point { x: i32! }
    type Other { x: i32! }
    type Query {
      a: u32! = u16(300)
      b: f64! = i32(1)
      c: Other! = Point { x: 1 }
    }
  "#;
  let bad_analysis = analyze_text(bad);
  assert_eq!(
    codes(&bad_analysis),
    [INVALID_DEFAULT, INVALID_DEFAULT, INVALID_DEFAULT]
  );
}

#[test]
fn typed_operands_in_constant_expressions_and_s5_cycle() {
  let ok = r#"
    type Query {
      whole: u8! = const { u8(1 + 2) }
      both: u8! = const { u8(1) + u8(2) }
    }
  "#;
  let analysis = analyze_text(ok);
  assert!(analysis.is_ok(), "{:?}", analysis.diagnostics());
  let model = analysis.model();
  let both = model
    .member(field_of(model, "Query", "both"))
    .default()
    .unwrap();
  let ValueKind::Int(iv) = model.value(both).kind() else {
    panic!("expected Int");
  };
  assert_eq!(iv.to_u128(), Some(3));

  // §5.3:1106: `u8(200 + 100) - 100` overflows at `200 + 100` even under FinalValue because
  // `u8(...)` fixes the inner sub-expression's position check, whereas `200 + 100 - 100` succeeds.
  let no_wrap = "type Query {\n  good: u8! = const { 200 + 100 - 100 }\n}\n";
  let nw_analysis = analyze_text(no_wrap);
  assert!(nw_analysis.is_ok(), "{:?}", nw_analysis.diagnostics());

  let overflow = r#"
    type Query {
      bad: u8! = const { u8(200 + 100) - 100 }
    }
  "#;
  let ov_analysis = analyze_text(overflow);
  assert_eq!(codes(&ov_analysis), [ARITHMETIC_OVERFLOW]);

  // Mismatched typed operand in expression is `invalid-operand`.
  let mismatch = r#"
    type Query {
      bad: u8! = const { u16(1) + 2 }
    }
  "#;
  let mm_analysis = analyze_text(mismatch);
  assert_eq!(codes(&mm_analysis), [INVALID_OPERAND]);

  // Gate S5: constant cycle through a typed object literal in a block.
  let cycle = r#"
    input In { x: In = X }
    const X: In = const { In {} }
    type Query { ok: i32 }
  "#;
  let cy_analysis = analyze_text(cycle);
  assert_eq!(codes(&cy_analysis), [CONSTANT_CYCLE]);
}

// -----------------------------------------------------------------------------------------------
// 9. Part 2: interface defaults (`= Impl`, `Impl { … }`, `Impl({ … })`), DC26, DC36, DC33 part 2
// -----------------------------------------------------------------------------------------------

#[test]
fn interface_field_defaults_variants_missing_default_and_generics() {
  let text = r#"
    interface I { x: i32! }
    type Good implements I { x: i32! }
    type NeedsId implements I { x: i32!  id: id! }
    type Unrelated { x: i32! }
    type Gen<T = i32> implements I { x: i32!  v: T! }
    type Query {
      by_path: I! = Good
      by_obj: I! = Good { x: 5 }
      by_paren: I! = Good({ x: 6 })
      by_gen_path: I! = Gen
      by_gen_obj: I! = Gen<i32> { v: 1 }
      bad_missing: I! = NeedsId
      bad_obj_missing: I! = NeedsId { x: 1 }
      bad_unrelated: I! = Unrelated
      bad_unrelated_obj: I! = Unrelated { x: 1 }
    }
  "#;
  let analysis = analyze_text(text);
  assert_eq!(
    codes(&analysis),
    [
      MISSING_DEFAULT,
      MISSING_DEFAULT,
      INVALID_DEFAULT,
      INVALID_DEFAULT,
    ]
  );
  let model = analysis.model();
  let by_path = model
    .member(field_of(model, "Query", "by_path"))
    .default()
    .unwrap();
  assert!(matches!(
    model.value(by_path).kind(),
    ValueKind::Variant(v) if v.value().is_none() && v.index().is_none()
  ));
  assert!(model.value(by_path).path().is_some());

  for field in ["by_obj", "by_paren", "by_gen_obj"] {
    let val = model
      .member(field_of(model, "Query", field))
      .default()
      .unwrap();
    assert!(
      matches!(model.value(val).kind(), ValueKind::Variant(v) if v.value().is_some()),
      "Query.{field} must hold Variant with inner object"
    );
    assert!(
      model.value(val).typed().is_some(),
      "Query.{field} must hold Value::typed()"
    );
  }
}

#[test]
fn dc26_help_for_name_before_brace_in_list() {
  let enum_list = r#"
    enum Color { RED GREEN }
    type Query { xs: [Color] = [RED { a: 1 }] }
  "#;
  let a1 = analyze_text(enum_list);
  assert_eq!(codes(&a1), [UNDEFINED_TYPE]);
  let help1 = reported(&a1)[0].help().expect("DC26 enum help");
  assert!(help1.contains("RED"), "got: {help1}");
  assert!(help1.contains("Color"), "got: {help1}");
  assert!(help1.contains("const {"), "got: {help1}");

  let const_list = r#"
    const K: i32 = 1
    type Query { xs: [i32] = [K { a: 1 }] }
  "#;
  let a2 = analyze_text(const_list);
  assert_eq!(codes(&a2), [INVALID_DEFAULT]);
  let help2 = reported(&a2)[0].help().expect("DC26 constant help");
  assert!(help2.contains("constant"), "got: {help2}");
  assert!(help2.contains("const {"), "got: {help2}");

  let mod_list = r#"
    mod sub {}
    type Query { xs: [i32] = [sub { a: 1 }] }
  "#;
  let a3 = analyze_text(mod_list);
  assert_eq!(codes(&a3), [INVALID_DEFAULT]);
  let help3 = reported(&a3)[0].help().expect("DC26 module help");
  assert!(help3.contains("module"), "got: {help3}");
  assert!(help3.contains("const {"), "got: {help3}");

  let custom_list = r#"
    scalar Json
    type Query { xs: [Json] = [RED { a: 1 }] }
  "#;
  let a4 = analyze_text(custom_list);
  assert_eq!(codes(&a4), [UNDEFINED_TYPE]);
  let help4 = reported(&a4)[0]
    .help()
    .expect("DC26 custom scalar list help");
  assert!(help4.contains("const {"), "got: {help4}");
}

#[test]
fn dc36_custom_scalars_inside_blocks_require_constants() {
  let ok = r#"
    scalar Json
    scalar Url
    const META: Json = { a: 1 }
    const HOME: Url = "https://example.com"
    interface I { meta: Json } = const { A { meta: META } }
    type A implements I { meta: Json }
    type Query {
      i: I!
      urls: [Url] = const { [Url(HOME)] }
    }
  "#;
  let analysis = analyze_text(ok);
  assert!(analysis.is_ok(), "{:?}", analysis.diagnostics());

  for bad in [
    "scalar Json\ninterface I { meta: Json } = const { A { meta: { a: 1 } } }\ntype A implements I { meta: Json }\ntype Query { i: I! }\n",
    "scalar Url\ntype Query { urls: [Url] = const { [Url(\"https://example.com\")] } }\n",
    "scalar S = const { S { a: 1 } }\ntype Query { x: i32 }\n",
  ] {
    let a = analyze_text(bad);
    assert_eq!(codes(&a), [INVALID_OPERAND], "{bad}");
  }
}

#[test]
fn dc33_part2_typed_object_and_interface_self_cycles() {
  // Fixture 1: `type A { next: A! = A {} }`
  let f1 = "type A { next: A! = A {} }\ntype Query { a: A! }\n";
  let a1 = analyze_text(f1);
  assert_eq!(codes(&a1), [MISSING_DEFAULT]);
  let h1 = reported(&a1)[0].help().expect("f1 help");
  assert!(h1.contains("`A.next` -> `A.next`"), "f1 help: {h1}");
  assert!(
    !a1
      .model()
      .ty(field_ty(a1.model(), "Query", "a"))
      .has_default()
  );

  // Fixture 2: `interface I { x: i32! } = A` + `type A implements I { x: i32!, next: I! }`
  let f2 = r#"
    interface I { x: i32! } = A
    type A implements I { x: i32!  next: I! }
    type Query { i: I!  a: A! }
  "#;
  let a2 = analyze_text(f2);
  assert_eq!(codes(&a2), [MISSING_DEFAULT]);
  let h2 = reported(&a2)[0].help().expect("f2 help");
  assert!(
    h2.contains("`I` -> `A` -> `A.next` -> `I`"),
    "f2 help: {h2}"
  );
  assert!(
    !a2
      .model()
      .ty(field_ty(a2.model(), "Query", "i"))
      .has_default()
  );
  assert!(
    !a2
      .model()
      .ty(field_ty(a2.model(), "Query", "a"))
      .has_default()
  );

  // Fixture 3: `interface I { x: i32! } = const { A {} }` + `type A implements I { x: i32!, next: A! }`
  let f3 = r#"
    interface I { x: i32! } = const { A {} }
    type A implements I { x: i32!  next: A! }
    type Query { i: I!  a: A! }
  "#;
  let a3 = analyze_text(f3);
  assert_eq!(codes(&a3), [MISSING_DEFAULT]);
  assert!(
    !a3
      .model()
      .ty(field_ty(a3.model(), "Query", "i"))
      .has_default()
  );
  assert!(
    !a3
      .model()
      .ty(field_ty(a3.model(), "Query", "a"))
      .has_default()
  );

  // Mutual interface cycle: I -> A.b -> J -> B.a -> I
  let f4 = r#"
    interface I { x: i32! } = A
    interface J { y: i32! } = B
    type A implements I { x: i32!  b: J! }
    type B implements J { y: i32!  a: I! }
    type Query { i: I!  j: J! }
  "#;
  let a4 = analyze_text(f4);
  assert_eq!(codes(&a4), [MISSING_DEFAULT, MISSING_DEFAULT]);
  let d4 = reported(&a4);
  assert!(
    d4[0]
      .help()
      .unwrap_or("")
      .contains("`I` -> `A` -> `A.b` -> `J` -> `B` -> `B.a` -> `I`"),
    "f4[0] help: {:?}",
    d4[0].help()
  );
  assert!(
    d4[1]
      .help()
      .unwrap_or("")
      .contains("`J` -> `B` -> `B.a` -> `I` -> `A` -> `A.b` -> `J`"),
    "f4[1] help: {:?}",
    d4[1].help()
  );
  assert!(
    !a4
      .model()
      .ty(field_ty(a4.model(), "Query", "i"))
      .has_default()
  );
  assert!(
    !a4
      .model()
      .ty(field_ty(a4.model(), "Query", "j"))
      .has_default()
  );
}

// -----------------------------------------------------------------------------------------------
// 10. Non-recursive deep chain, both parser layers, and permutation determinism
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
    "type A { next: A! = A {} }\ntype Query { a: A! }\n",
    "enum Color { RED GREEN } = RED\nscalar Duration = 0\ninterface I { x: i32! } = const { A { x: i32(1) } }\ntype A implements I { x: i32! }\ntype Query { c: Color!  i: I! = A  u: u8! = const { u8(1) + u8(2) } }\n",
    "type User { id: id! name: string! }\ntype Box<T> { v: T! = {} }\ntype Query { b: Box<User> }\n",
    "scalar Tags<T> @set = set!{}\nscalar Dict<K, V> @map = map!{}\nscalar Meters<T> = 0\ntype Bag<T> { xs: [T] = []  nested: [[T]] = [[]]  s: Tags<T> = set!{}  m: Dict<string, T> = map!{}  blk: [T] = const { [] } }\ntype Range<T = string> { max: T = 10 }\ninterface GI<T> { x: T! } = A\ntype A implements GI<i32> { x: i32! = 0 }\ntype Query { b: Bag<i32>  m: Meters<string>  r: Range<i32> }\n",
    "type A { x: i32! }\nunion U = A\ntype Query { u: U = A }\n",
    "type Strict = i32!\ninput Pick @oneOf { n: i32 }\ninput Blob<T = u8> { tag: T  a: bytes = [T(1)]  b: bytes = const { [T(1) + 1] } }\ntype Query { ok: i32 = Strict(42)  bad: i32 = Strict(i32(null))  p(x: Pick = { n: i32(null) }): i32  g(b: Blob<u8> = {}): i32 }\n",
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

// -----------------------------------------------------------------------------------------------
// 11. Part 3: parameter-typed defaults (D9, D10, gate S1, §4.5:880 empties-alone coercion)
// -----------------------------------------------------------------------------------------------

#[test]
fn d10_exempt_cells_require_no_default_type_and_coerce_empties_alone() {
  let text = r#"
    scalar Tags<T> @set = set!{}
    scalar Dict<K, V> @map = map!{}
    scalar Meters<T> = 0
    type Pair<A, B> {
      first: A
      second: B
    }
    type Bag<T> {
      xs: [T] = []
      s: Tags<T> = set!{}
      m: Dict<string, T> = map!{}
      nested: [[T]] = [[]]
      list_of_sets: [Tags<T>] = [set!{}]
      map_of_empty_list: Dict<string, [T]> = map!{ "k" => [] }
      blk: [T] = const { [] }
      null_list: [T] = null
      null_set: Tags<T> = null
      null_map: Dict<string, T> = null
      null_pair: Pair<i32, T> = null
    }
    type Query {
      b: Bag<string>
      m: Meters<string>
      t: Tags<i32>!
      d: Dict<string, i32>!
    }
  "#;
  let analysis = analyze_text(text);
  assert!(analysis.is_ok(), "{:#?}", analysis.diagnostics());
  let model = analysis.model();

  // §4.5:880: empties-alone defaults written outside a block are coerced once into real
  // `List` / `Set` / `Map` values of their open types.
  let xs = model
    .member(field_of(model, "Bag", "xs"))
    .default()
    .expect("xs default");
  assert_eq!(model.value(xs).kind(), ValueKind::List(&[]));
  assert!(matches!(
    model.ty(model.value(xs).ty()).kind(),
    TyKind::List(_)
  ));

  let s = model
    .member(field_of(model, "Bag", "s"))
    .default()
    .expect("s default");
  assert_eq!(model.value(s).kind(), ValueKind::Set(&[]));

  let m = model
    .member(field_of(model, "Bag", "m"))
    .default()
    .expect("m default");
  assert_eq!(model.value(m).kind(), ValueKind::Map(&[]));

  let nested = model
    .member(field_of(model, "Bag", "nested"))
    .default()
    .expect("nested default");
  let ValueKind::List(&[inner]) = model.value(nested).kind() else {
    panic!(
      "expected outer List with one inner empty List, got {:?}",
      model.value(nested).kind()
    );
  };
  assert_eq!(model.value(inner).kind(), ValueKind::List(&[]));

  let list_of_sets = model
    .member(field_of(model, "Bag", "list_of_sets"))
    .default()
    .expect("list_of_sets default");
  let ValueKind::List(&[inner_set]) = model.value(list_of_sets).kind() else {
    panic!(
      "expected List holding empty Set, got {:?}",
      model.value(list_of_sets).kind()
    );
  };
  assert_eq!(model.value(inner_set).kind(), ValueKind::Set(&[]));

  // Generic collection definition defaults made of empties alone also coerce once into Set / Map.
  let tags_def = model.lookup(Namespace::Type, "^::app::Tags").unwrap();
  let tags_default = model.def(tags_def).default().expect("Tags default");
  assert_eq!(model.value(tags_default).kind(), ValueKind::Set(&[]));

  let dict_def = model.lookup(Namespace::Type, "^::app::Dict").unwrap();
  let dict_default = model.def(dict_def).default().expect("Dict default");
  assert_eq!(model.value(dict_default).kind(), ValueKind::Map(&[]));

  // DC24: `const { [] }` stays a whole `Literal(Block)` under a type parameter.
  let blk = model
    .member(field_of(model, "Bag", "blk"))
    .default()
    .expect("blk default");
  let ValueKind::Literal(lit) = model.value(blk).kind() else {
    panic!(
      "DC24: expected Literal(Block), got {:?}",
      model.value(blk).kind()
    );
  };
  assert_eq!(lit.kind(), LiteralKind::Block);
  assert_eq!(lit.text(), "const { [] }");

  // DC25: `scalar Meters<T> = 0` keeps the literal as written and gives `Meters<string>` a default.
  let meters_def = model.lookup(Namespace::Type, "^::app::Meters").unwrap();
  let meters_default = model.def(meters_def).default().expect("Meters default");
  assert!(matches!(
    model.value(meters_default).kind(),
    ValueKind::Literal(_)
  ));
  assert!(model.ty(field_ty(model, "Query", "m")).has_default());
  assert!(model.ty(field_ty(model, "Query", "t")).has_default());
  assert!(model.ty(field_ty(model, "Query", "d")).has_default());
}

#[test]
fn d9_non_exempt_cells_fire_parameter_typed_default_labelled_at_missing_params() {
  // Every non-union "Not exempt" cell of §4.5's table, plus §4.5:878 object literals and open
  // typed forms, multi-parameter, transitive parameter dependencies, and gate S1 definition
  // defaults.
  let cases: &[(&str, &str, &[&str])] = &[
    // `opt: T = null`
    (
      "type Box<T> { opt: T = null }\ntype Query { ok: i32 }\n",
      "null",
      &["T"],
    ),
    // `bad: T = []`
    (
      "type Box<T> { bad: T = [] }\ntype Query { ok: i32 }\n",
      "[]",
      &["T"],
    ),
    // `type Pair<T> { first: T = 1 }`
    (
      "type Pair<T> { first: T = 1 }\ntype Query { ok: i32 }\n",
      "1",
      &["T"],
    ),
    // `max: T = const { LIMIT - 1 }`
    (
      "const LIMIT: i32 = 10\ntype Range<T> { max: T = const { LIMIT - 1 } }\ntype Query { ok: i32 }\n",
      "const { LIMIT - 1 }",
      &["T"],
    ),
    // `max: T = TEN`
    (
      "const TEN: i32 = 10\ntype Range<T> { max: T = TEN }\ntype Query { ok: i32 }\n",
      "TEN",
      &["T"],
    ),
    // `p: Pair<i32, T> = { first: 1 }` (§4.5:878)
    (
      "type Pair<A, B> { first: A  second: B }\ntype Holder<T> { p: Pair<i32, T> = { first: 1 } }\ntype Query { ok: i32 }\n",
      "{ first: 1 }",
      &["T"],
    ),
    // Typed form naming a type parameter (`Box<T> { v: 1 }`)
    (
      "type Box<T> { v: T }\ntype Holder<T> { x: Box<T> = Box<T> { v: 1 } }\ntype Query { ok: i32 }\n",
      "Box<T> { v: 1 }",
      &["T"],
    ),
    // Closed field type holding an open typed form (`i: I! = A<T> {}`)
    (
      "interface I { x: i32! }\ntype A<T> implements I { x: i32!  tag: T }\ntype Holder<T> { i: I! = A<T> {} }\ntype Query { ok: i32 }\n",
      "A<T> {}",
      &["T"],
    ),
    // Multiple missing type parameters labelled on one diagnostic
    (
      "type Pair<A, B> { a: A  b: B }\ntype Holder<A, B> { p: Pair<A, B> = {} }\ntype Query { ok: i32 }\n",
      "{}",
      &["A", "B"],
    ),
    // Transitive missing type parameter (`B = [A]`, `A` has no default)
    (
      "type Wrap<A, B = [A]> { b: B = [1] }\ntype Query { ok: i32 }\n",
      "[1]",
      &["A"],
    ),
    // Gate S1: generic interface definition default `= A`
    (
      "interface I<T> { x: T! } = A\ntype A implements I<i32> { x: i32! = 0 }\ntype Query { ok: i32 }\n",
      "A",
      &["T"],
    ),
    // Gate S1: generic interface definition default `= const { A<T> {} }` and `= A<T>({})`
    (
      "interface I<T> { x: T! } = const { A<T> {} }\ntype A<T = i32> implements I<T> { x: T! = 0 }\ntype Query { ok: i32 }\n",
      "const { A<T> {} }",
      &["T"],
    ),
    (
      "interface I<T> { x: T! } = A<T>({})\ntype A<T = i32> implements I<T> { x: T! = 0 }\ntype Query { ok: i32 }\n",
      "A<T>({})",
      &["T"],
    ),
    // Gate S1: non-empty generic `@set` definition default
    (
      "scalar Tags<T> @set = set!{ 1 }\ntype Query { ok: i32 }\n",
      "set!{ 1 }",
      &["T"],
    ),
    // Gate S1: non-empty generic `@map` definition defaults (both params missing, and partial)
    (
      "scalar Dict<K, V> @map = map!{ \"a\" => 1 }\ntype Query { ok: i32 }\n",
      "map!{ \"a\" => 1 }",
      &["K", "V"],
    ),
    (
      "scalar Dict<K, V = i32> @map = map!{ \"a\" => 1 }\ntype Query { ok: i32 }\n",
      "map!{ \"a\" => 1 }",
      &["K"],
    ),
  ];

  for &(text, default_text, expected_params) in cases {
    let analysis = analyze_text(text);
    assert_eq!(
      codes(&analysis),
      [PARAMETER_TYPED_DEFAULT],
      "unexpected diagnostics for:\n{text}\ngot: {:#?}",
      analysis.diagnostics()
    );
    let diag = reported(&analysis)[0];
    let schema = schema_file(&analysis);
    assert_eq!(
      diag.primary(),
      after(schema, text, "= ", default_text),
      "primary span mismatch for:\n{text}"
    );
    assert_eq!(
      diag.labels(),
      expected_params.len(),
      "expected {} parameter label(s) for:\n{text}\ngot: {diag:#?}",
      expected_params.len()
    );
    for idx in 0..diag.labels() {
      let label = diag.label(idx).expect("label");
      assert_eq!(label.text(), "this type parameter has no default type");
    }
  }
}

#[test]
fn d9_valid_defaults_partial_params_and_gate_s1_definition_defaults() {
  let text = r#"
    type Range<T = i32> {
      max: T = 100
    }
    type Pair<A, B = i32> {
      a: A
      b: B = 1
    }
    type Wrap<A = i32, B = [A]> {
      b: B = [1]
    }
    interface I<T = i32> {
      x: T!
    } = Impl
    type Impl implements I<i32> {
      x: i32! = 0
    }
    interface GI<T = i32> {
      x: T!
    } = const { GImpl<T> {} }
    type GImpl<T = i32> implements GI<T> {
      x: T! = 0
    }
    scalar Tags<T = i32> @set = set!{ 1 }
    type Query {
      r: Range<i32>
      p: Pair<string, i32>
      w: Wrap
      i: I<i32>!
      gi: GI<i32>!
      t: Tags<i32>!
    }
  "#;
  let analysis = analyze_text(text);
  assert!(analysis.is_ok(), "{:#?}", analysis.diagnostics());
  let model = analysis.model();
  // Non-empty parameter-typed default still stays kept as written on the generic definition.
  let max_val = model
    .member(field_of(model, "Range", "max"))
    .default()
    .expect("Range.max default");
  let ValueKind::Literal(lit) = model.value(max_val).kind() else {
    panic!(
      "expected Literal(Int), got {:?}",
      model.value(max_val).kind()
    );
  };
  assert_eq!(lit.kind(), LiteralKind::Int);
  assert_eq!(lit.text(), "100");
  assert!(model.ty(field_ty(model, "Query", "i")).has_default());
  assert!(model.ty(field_ty(model, "Query", "gi")).has_default());
  assert!(model.ty(field_ty(model, "Query", "t")).has_default());
}

#[test]
fn d9_misfit_and_missing_default_under_default_type_arguments() {
  // Value misfit under default type arguments (`invalid-default-value`).
  let bad_val = "input Range<T = string> {\n  max: T = 10\n}\ntype Query { ok: i32 }\n";
  let analysis = analyze_text(bad_val);
  assert_eq!(codes(&analysis), [INVALID_DEFAULT]);
  let diag = reported(&analysis)[0];
  let schema = schema_file(&analysis);
  assert_eq!(diag.primary(), after(schema, bad_val, "max: T = ", "10"));
  assert!(
    diag
      .to_string()
      .contains("under the default type arguments"),
    "got: {diag}"
  );

  // `null` misfit when default type is non-null (`<T = i32!>`).
  let bad_null = "input Box<T = i32!> {\n  opt: T = null\n}\ntype Query { ok: i32 }\n";
  let analysis = analyze_text(bad_null);
  assert_eq!(codes(&analysis), [INVALID_DEFAULT]);
  assert!(
    reported(&analysis)[0]
      .to_string()
      .contains("under the default type arguments"),
    "got: {}",
    reported(&analysis)[0]
  );

  // `missing-default` under default type arguments (`User` has `id: id!` with no default).
  let bad_missing = r#"
    type User { id: id! }
    type Box<T = User> { v: T! = {} }
    type Query { ok: i32 }
  "#;
  let analysis = analyze_text(bad_missing);
  assert_eq!(codes(&analysis), [MISSING_DEFAULT]);
  let diag = reported(&analysis)[0];
  assert!(
    diag
      .to_string()
      .contains("under the default type arguments"),
    "got: {diag}"
  );
  assert!(has_label(diag, "this field has no default"));

  // Gate S1: generic interface definition default failing under default type arguments.
  let bad_iface = r#"
    interface I<T = string> { x: T! } = A
    type A implements I<i32> { x: i32! = 0 }
    type Query { ok: i32 }
  "#;
  let analysis = analyze_text(bad_iface);
  assert_eq!(codes(&analysis), [INVALID_DEFAULT]);
  assert!(
    reported(&analysis)[0]
      .to_string()
      .contains("under the default type arguments"),
    "got: {}",
    reported(&analysis)[0]
  );

  // Gate S1: generic interface definition default whose impl lacks a default under default type
  // arguments (bare `= A` and typed object `= const { A {} }` also check the written `I<id>`
  // occurrence in `implements I<id>` per §4.5:864, while `= const { A<T> {} }` has no written
  // closed instantiation so it reports once at the definition).
  let bad_iface_missing = r#"
    interface I<T = id> { x: T! } = A
    type A implements I<id> { x: id! }
    type Query { ok: i32 }
  "#;
  let analysis = analyze_text(bad_iface_missing);
  assert_eq!(codes(&analysis), [MISSING_DEFAULT, MISSING_DEFAULT]);
  let diag = reported(&analysis)[0];
  assert!(
    diag
      .to_string()
      .contains("under the default type arguments"),
    "got: {diag}"
  );
  assert!(
    diag.to_string().contains("`A` has no default"),
    "got: {diag}"
  );

  let bad_iface_obj_missing = r#"
    interface I<T = id> { x: T! } = const { A {} }
    type A implements I<id> { x: id! }
    type Query { ok: i32 }
  "#;
  let analysis = analyze_text(bad_iface_obj_missing);
  // Concrete typed object `const { A {} }` is D10-exempt at `I<T>`, so it is judged once at the
  // written `I<id>` occurrence in `implements I<id>` (§4.5:864, §4.5:866).
  assert_eq!(codes(&analysis), [MISSING_DEFAULT]);
  let diag = reported(&analysis)[0];
  assert!(has_label(diag, "this field has no default"));

  let bad_generic_iface_obj_missing = r#"
    interface I<T = id> { x: T! } = const { A<T> {} }
    type A<U> implements I<U> { x: U! }
    type Query { ok: i32 }
  "#;
  let analysis = analyze_text(bad_generic_iface_obj_missing);
  assert_eq!(codes(&analysis), [MISSING_DEFAULT]);
  let diag = reported(&analysis)[0];
  assert!(
    diag
      .to_string()
      .contains("under the default type arguments"),
    "got: {diag}"
  );
  assert!(has_label(diag, "this field has no default"));

  // Valid under default type arguments, refused at written and derived closed instantiations
  // (§4.5:864).
  let closed_checks = r#"
    input Range<T = i32> { max: T = 10 }
    input Wrap<U> { r: Range<U> }
    type Query {
      good(r: Range<i32>): i32
      bad_written(r: Range<string>): i32
      bad_derived(w: Wrap<bool>): i32
    }
  "#;
  let analysis = analyze_text(closed_checks);
  assert_eq!(codes(&analysis), [INVALID_DEFAULT, INVALID_DEFAULT]);
  let schema = schema_file(&analysis);
  assert_eq!(
    reported(&analysis)[0].primary(),
    after(schema, closed_checks, "bad_written(r: ", "Range<string>")
  );
  assert_eq!(
    reported(&analysis)[1].primary(),
    after(schema, closed_checks, "bad_derived(w: ", "Wrap<bool>")
  );

  // DC36 under generic custom scalar: `scalar Meters<T> = const { 0 }` is refused with
  // `invalid-operand` once at the definition even when instantiated.
  let blocked_generic_scalar = "scalar Meters<T> = const { 0 }\ntype Query { m: Meters<i32> }\n";
  let analysis = analyze_text(blocked_generic_scalar);
  assert_eq!(codes(&analysis), [INVALID_OPERAND]);
}

// -----------------------------------------------------------------------------------------------
// 12. 2S4: non-recursive 2^17 operator chain under a type parameter on a 2 MiB thread
// -----------------------------------------------------------------------------------------------

#[cfg(feature = "std")]
#[test]
fn non_recursive_2_pow_17_operator_chain_under_type_parameter_all_modes() {
  use smear::analysis::graphqlx::IntegerArithmetic;

  const OPS: usize = 1 << 17;
  let mut src = String::with_capacity(OPS * 2 + 128);
  src.push_str("type Chain<T = i64> {\n  v: T = const { 1");
  for _ in 0..OPS {
    src.push_str("+1");
  }
  src.push_str(" }\n}\ntype Query {\n  a: Chain<i64>\n  b: Chain<u64>\n}\n");

  for mode in [
    IntegerArithmetic::FinalValue,
    IntegerArithmetic::EveryStep,
    IntegerArithmetic::Rust,
  ] {
    let text = src.clone();
    let handle = std::thread::Builder::new()
      .name(format!("z4-2s4-{mode:?}"))
      .stack_size(2 * 1024 * 1024)
      .spawn(move || {
        let limits = Limits::new().with_max_expression_steps(4_000_000);
        let options = Options::new().with_integer_arithmetic(mode);
        let analysis = analyze_with_opts(&text, &limits, &options);
        assert!(analysis.is_ok(), "{mode:?}: {:?}", analysis.diagnostics());
        let model = analysis.model();
        let def_val = model
          .member(field_of(model, "Chain", "v"))
          .default()
          .expect("Chain.v default");
        assert!(
          model.value(def_val).expr().is_none(),
          "DC24: uninstantiated generic block keeps expr() == None"
        );
        let ValueKind::Literal(lit) = model.value(def_val).kind() else {
          panic!("DC24: expected Literal(Block)");
        };
        assert_eq!(lit.kind(), LiteralKind::Block);
      })
      .expect("spawn 2 MiB thread");
    handle
      .join()
      .expect("2 MiB thread panicked or overflowed stack");
  }
}

// -----------------------------------------------------------------------------------------------
// 13. Edge-case coverage: count caching, lists, open typed forms, @oneOf, nullness, and budgets
// -----------------------------------------------------------------------------------------------

#[test]
fn generic_default_uncached_expression_copy_respects_step_budget() {
  let text = r#"
    input A<T = bool> {
      x: T = const { !false }
    }
    type Query {
      f(a: A<bool> = {}): i32
    }
  "#;
  let tight = analyze_with_opts(
    text,
    &Limits::new().with_max_expression_steps(1),
    &Options::new(),
  );
  // With budget 1: D9 spends step 1 (uncached), then both the omitted-field fill and the written
  // `A<bool>` instantiation check report `resource-limit` cleanly without a paid/copied mismatch.
  assert_eq!(codes(&tight), [RESOURCE_LIMIT, RESOURCE_LIMIT]);

  // 3 steps cover D9 (1) + fill/copy (1, cached) + written instantiation check (1).
  let enough = analyze_with_opts(
    text,
    &Limits::new().with_max_expression_steps(3),
    &Options::new(),
  );
  assert!(enough.is_ok(), "{:?}", enough.diagnostics());
  let model = enough.model();
  let arg = model
    .member(field_of(model, "Query", "f"))
    .arguments()
    .into_iter()
    .next()
    .expect("f.a");
  let root = model.member(arg).default().expect("a default");
  let ValueKind::Object(entries) = model.value(root).kind() else {
    panic!("expected copied object");
  };
  assert_eq!(entries.len(), 1);
  assert_eq!(
    model.value(entries[0].value()).kind(),
    ValueKind::Bool(true)
  );
}

#[test]
fn interface_default_cycle_through_list_field_has_no_default() {
  for text in [
    r#"
      interface I { x: i32 }
      type A implements I {
        x: i32
        xs: [I!]! = A
      }
      type Query { a: A! = {} }
    "#,
    r#"
      interface I { x: i32 }
      type A implements I {
        x: i32
        xs: [[I!]!]! = A
      }
      type Query { a: A! = {} }
    "#,
  ] {
    let analysis = analyze_text(text);
    // Both `A.xs = A` and `Query.a = {}` are written defaults that need an unavailable default.
    assert_eq!(
      codes(&analysis),
      [MISSING_DEFAULT, MISSING_DEFAULT],
      "{text}"
    );
    let model = analysis.model();
    assert!(
      !model.ty(field_ty(model, "Query", "a")).has_default(),
      "{text}"
    );
    // List types always have a default (`[]`, D6), while their element `I!` does not.
    let xs_ty = field_ty(model, "A", "xs");
    assert!(model.ty(xs_ty).has_default(), "{text}");
    let mut elem = xs_ty;
    while let TyKind::List(inner) = model.ty(elem).kind() {
      elem = inner;
    }
    assert!(!model.ty(elem).has_default(), "{text}");
  }
}

#[test]
fn closed_field_with_open_typed_default_is_judged_on_fill() {
  let bad_input = r#"
    input Box<T = i32> {
      t: T
      x: i32 = T(1)
    }
    type Query {
      f(b: Box<bool> = {}): i32
    }
  "#;
  let analysis = analyze_text(bad_input);
  assert_eq!(codes(&analysis), [INVALID_DEFAULT]);

  let bad_directive = r#"
    directive @d<T = i32>(t: T, x: i32 = T(1)) on OBJECT
    type Query @d<bool>(t: true) { ok: i32 }
  "#;
  let analysis = analyze_text(bad_directive);
  assert_eq!(codes(&analysis), [INVALID_DEFAULT]);

  let ok_input = r#"
    input Box<T = i32> {
      t: T
      x: i32 = T(1)
    }
    type Query {
      f(b: Box<i32> = {}): i32
    }
  "#;
  let analysis = analyze_text(ok_input);
  assert!(analysis.is_ok(), "{:?}", analysis.diagnostics());
}

#[test]
fn constant_cycle_through_generic_typed_object_default_env() {
  let forward = r#"
    input Wrap<T = i32> {
      c: Child<T> = Child<T> { back: ROOT }
    }
    input Child<U> {
      v: U
      back: Wrap<i32>
    }
    const ROOT: Wrap<i32> = {}
    type Query { ok: i32 }
  "#;
  let reversed = r#"
    const ROOT: Wrap<i32> = {}
    input Child<U> {
      v: U
      back: Wrap<i32>
    }
    input Wrap<T = i32> {
      c: Child<T> = Child<T> { back: ROOT }
    }
    type Query { ok: i32 }
  "#;
  for text in [forward, reversed] {
    let analysis = analyze_text(text);
    assert_eq!(codes(&analysis), [CONSTANT_CYCLE], "{text}");
  }
}

#[test]
fn derived_instantiation_through_open_typed_default() {
  let text = r#"
    interface I { x: i32 }
    type Impl<U = i32> implements I {
      x: i32
      value: U = 1
    }
    type Holder<T = i32> {
      t: T
      i: I = Impl<T> { x: 1 }
    }
    type Query {
      h: Holder<bool>
    }
  "#;
  let analysis = analyze_text(text);
  assert_eq!(codes(&analysis), [INVALID_DEFAULT]);
  let diag = reported(&analysis)[0];
  let schema = schema_file(&analysis);
  assert_eq!(diag.primary(), after(schema, text, "h: ", "Holder<bool>"));
  assert!(
    has_label(diag, "this derives that instantiation"),
    "got: {diag}"
  );

  // Growth through a typed default must be detected and bounded in D11 instead of looping.
  let growing = r#"
    interface I { x: id! }
    type Node<U = i32> implements I {
      x: id!
      next: I = Node<[U]> { x: "a", next: null }
    }
    type Query {
      n: Node<i32>
    }
  "#;
  let analysis = analyze_text(growing);
  assert!(analysis.is_ok(), "{:?}", analysis.diagnostics());
}

#[test]
fn constant_graph_charges_omitted_input_object_defaults() {
  let text = r#"
    input Big {
      a: i32 = 1
      b: i32 = 2
      c: i32 = 3
      d: i32 = 4
      e: i32 = 5
    }
    const K: [Big] = [Big {}, Big {}, Big {}, Big {}]
    type Query { ok: i32 }
  "#;
  let tight = analyze_with_opts(
    text,
    &Limits::new().with_max_value_steps(3),
    &Options::new(),
  );
  assert!(
    codes(&tight).contains(&RESOURCE_LIMIT),
    "got: {:?}",
    codes(&tight)
  );

  let ok = analyze_text(text);
  assert!(ok.is_ok(), "{:?}", ok.diagnostics());
}

#[test]
fn one_of_rejects_null_through_typed_block_and_constant() {
  let text = r#"
    const NULL_I32: i32 = null
    input Pick @oneOf { n: i32 }
    const BAD_PICK: Pick = { n: i32(null) }
    const COPY_PICK: Pick = BAD_PICK
    type Query {
      a(p: Pick = { n: i32(null) }): i32
      b(p: Pick = { n: const { i32(null) } }): i32
      c(p: Pick = { n: NULL_I32 }): i32
    }
  "#;
  let analysis = analyze_text(text);
  assert_eq!(
    codes(&analysis),
    [
      INVALID_CONSTANT,
      INVALID_DEFAULT,
      INVALID_DEFAULT,
      INVALID_DEFAULT,
    ]
  );

  let generic_one_of = r#"
    input GenPick<T = i32> @oneOf { n: T }
    input Holder<T = i32> { p: GenPick<T> = { n: T(null) } }
    type Query { h(x: Holder<i32>): i32 }
  "#;
  let analysis = analyze_text(generic_one_of);
  assert_eq!(codes(&analysis), [INVALID_DEFAULT, INVALID_DEFAULT]);
}

#[test]
fn has_default_propagates_value_steps_limit_instead_of_false() {
  let text = r#"
    type Box<T> { x: T! }
    type Query { b: Box<i32>! }
  "#;
  let analysis = analyze_with_opts(
    text,
    &Limits::new().with_max_value_steps(0),
    &Options::new(),
  );
  assert_eq!(codes(&analysis), [RESOURCE_LIMIT]);
}

#[test]
fn nested_typed_ascription_and_expression_operand_validate_types_without_orphans() {
  let arity_text = r#"
    type Query {
      a: i32 = i32(i32<u8>(1))
      b: i32 = const { i32<u8>(1) + 2 }
    }
  "#;
  let analysis = analyze_text(arity_text);
  assert_eq!(codes(&analysis), [GENERIC_ARITY, GENERIC_ARITY]);

  let bound_text = r#"
    interface M @marker
    type Checked<T> = i32 where T: M
    type Query {
      a: i32 = i32(Checked<bool>(1))
      b: i32 = const { i32(Checked<bool>(1)) + 2 }
    }
  "#;
  let analysis = analyze_text(bound_text);
  assert_eq!(codes(&analysis), [UNSATISFIED_BOUND, UNSATISFIED_BOUND]);

  #[cfg(feature = "test-support")]
  {
    use smear::analysis::graphqlx::{TypeExprId, test_support};

    struct CountTypeExprs(u32);
    impl Visitor for CountTypeExprs {
      fn type_expr(&mut self, _cx: &mut Cx<'_>, _ty: TypeExprId) {
        self.0 += 1;
      }
    }
    let mut visitor = CountTypeExprs(0);
    let _ = visit(&analysis, Packages::All, &mut visitor);
    let counts = test_support::counts(analysis.model());
    assert_eq!(
      visitor.0, counts.type_exprs,
      "unretained typed-form judging must leave zero orphan TypeExprRows"
    );
  }
}

#[test]
fn non_null_alias_ascription_forbids_null_and_preserves_expected_ty() {
  let text = r#"
    type Strict = i32!
    const NULL_I32: i32 = null
    const BAD_CONST: i32 = Strict(i32(null))
    type Query {
      a: i32 = Strict(null)
      b: i32 = Strict(i32(null))
      c: i32 = Strict(NULL_I32)
      ok: i32 = Strict(42)
    }
  "#;
  let analysis = analyze_text(text);
  assert_eq!(
    codes(&analysis),
    [
      INVALID_CONSTANT,
      INVALID_DEFAULT,
      INVALID_DEFAULT,
      INVALID_DEFAULT,
    ]
  );
  let model = analysis.model();
  let ok_val = model
    .member(field_of(model, "Query", "ok"))
    .default()
    .expect("Query.ok default");
  let value = model.value(ok_val);
  assert!(
    !model.ty(value.ty()).non_null(),
    "expected Value::ty() to stay nullable i32"
  );
  let typed = value.typed().expect("Strict ascription recorded");
  assert!(
    model.ty(model.type_expr(typed).ty()).non_null(),
    "Strict alias ascription itself is non-null"
  );

  let generic = r#"
    type Strict = i32!
    input Wrap<T = i32> { v: T = Strict(i32(null)) }
    type Query { w(x: Wrap<i32>): i32 }
  "#;
  let analysis = analyze_text(generic);
  assert_eq!(codes(&analysis), [INVALID_DEFAULT, INVALID_DEFAULT]);
}

#[test]
fn interface_typed_object_variant_charges_synthetic_row_against_max_values() {
  let text = r#"
    interface I { x: i32 } = const { A {} }
    type A implements I { x: i32 }
    type Query { ok: i32 }
  "#;
  let tight = analyze_with_opts(text, &Limits::new().with_max_values(1), &Options::new());
  assert_eq!(codes(&tight), [RESOURCE_LIMIT]);
  #[cfg(feature = "test-support")]
  {
    use smear::analysis::graphqlx::test_support;
    let empty: Package<&str> = Package::new("app", Layout::Flat, Tier::Std);
    let library =
      test_support::counts(analyze(&empty, &[], &Limits::new(), &Options::new()).model()).values;
    let made = test_support::counts(tight.model())
      .values
      .saturating_sub(library);
    assert!(
      made <= 1,
      "expected <= 1 user value row under max_values=1, got {made}"
    );
  }

  let enough = analyze_with_opts(text, &Limits::new().with_max_values(2), &Options::new());
  assert!(enough.is_ok(), "{:?}", enough.diagnostics());
}

#[test]
fn bytes_list_resolves_open_typed_element_and_expression_under_env() {
  let open_field = r#"
    input Blob<B = bytes, T = u8> {
      tag: T
      a: B = [T(1)]
      b: B = const { [T(1) + 1] }
    }
    type Query {
      ok(x: Blob<bytes, u8> = {}): i32
      bad(x: Blob<bytes, i32>): i32
    }
  "#;
  let analysis = analyze_text(open_field);
  assert_eq!(codes(&analysis), [INVALID_DEFAULT]);
  let model = analysis.model();
  let ok_arg = model
    .member(field_of(model, "Query", "ok"))
    .arguments()
    .into_iter()
    .next()
    .expect("ok.x");
  let ok_root = model.member(ok_arg).default().expect("ok.x default");
  let ValueKind::Object(entries) = model.value(ok_root).kind() else {
    panic!("expected copied Blob object");
  };
  assert_eq!(entries.len(), 2);
  assert_eq!(
    model.value(entries[0].value()).kind(),
    ValueKind::Bytes(&[1])
  );
  assert_eq!(
    model.value(entries[1].value()).kind(),
    ValueKind::Bytes(&[2])
  );

  let closed_field = r#"
    input ClosedBlob<T = u8> {
      tag: T
      a: bytes = [T(1)]
      b: bytes = const { [T(1) + 1] }
    }
    type Query {
      ok(x: ClosedBlob<u8> = {}): i32
      bad(x: ClosedBlob<i32>): i32
    }
  "#;
  let analysis = analyze_text(closed_field);
  assert_eq!(codes(&analysis), [INVALID_DEFAULT]);
  let model = analysis.model();
  let ok_arg = model
    .member(field_of(model, "Query", "ok"))
    .arguments()
    .into_iter()
    .next()
    .expect("ok.x");
  let ok_root = model.member(ok_arg).default().expect("ok.x default");
  let ValueKind::Object(entries) = model.value(ok_root).kind() else {
    panic!("expected copied ClosedBlob object");
  };
  assert_eq!(entries.len(), 2);
  assert_eq!(
    model.value(entries[0].value()).kind(),
    ValueKind::Bytes(&[1])
  );
  assert_eq!(
    model.value(entries[1].value()).kind(),
    ValueKind::Bytes(&[2])
  );

  let bad_bytes_typed = r#"
    interface M @marker
    type ByteChecked<T> = u8 where T: M
    type Query {
      a: bytes = [u8<i32>(1)]
      b: bytes = [ByteChecked<bool>(1)]
    }
  "#;
  let analysis = analyze_text(bad_bytes_typed);
  assert_eq!(codes(&analysis), [GENERIC_ARITY, UNSATISFIED_BOUND]);
}

#[test]
fn typed_custom_scalar_object_rejects_nested_const_block() {
  let text = r#"
    scalar Json = Json({ x: const { 1 + 2 } })
    const J: Json = { a: 1 }
    const BAD_CONST: Json = Json({ x: const { 1 + 2 } })
    input Holder<T = Json> {
      v: T = Json { x: const { 1 + 2 } }
    }
    type Query {
      field: Json = Json { x: const { 1 + 2 } }
      ok_typed_obj: Json = Json { x: 1 }
      ok_const_ascription: Json = Json(J)
      bad_holder(h: Holder<Json> = {}): i32
    }
  "#;
  let analysis = analyze_text(text);
  assert_eq!(
    codes(&analysis),
    [
      INVALID_OPERAND,
      INVALID_OPERAND,
      INVALID_DEFAULT,
      INVALID_OPERAND,
      INVALID_DEFAULT,
    ],
    "diagnostics: {:#?}",
    analysis.diagnostics()
  );
  // Primary span for field default points at the nested `const { 1 + 2 }` block.
  let schema = schema_file(&analysis);
  let field_diag = reported(&analysis)[3];
  assert_eq!(
    field_diag.primary(),
    after(schema, text, "field: Json = Json { x: ", "const { 1 + 2 }")
  );
}

#[test]
fn d10_exempts_concrete_interface_implementor_typed_heads_and_checks_instantiations() {
  let ok_text = r#"
    interface I<T> { n: T }
    interface GI<T> { n: T } = A({ n: 1 })
    type A implements I<i32> & GI<i32> { n: i32 }
    type Box<T> { v: T }
    type Ints = [i32]
    type W<T> {
      ascribed: I<T> = A({ n: 1 })
      typed_obj: I<T> = A { n: 1 }
      in_block: I<T> = const { A { n: 1 } }
      in_list: [I<T>] = [A({ n: 1 }), A { n: 1 }]
      lone_list: [I<T>] = A({ n: 1 })
      closed_box: Box<T> = Box<i32> { v: 1 }
      closed_list: [T] = Ints([1])
    }
    type Query {
      w: W<i32>
      gi: GI<i32>
    }
  "#;
  let analysis = analyze_text(ok_text);
  assert!(analysis.is_ok(), "{:#?}", analysis.diagnostics());

  // Incompatible closed instantiation must still be rejected at each instantiation site.
  let bad_inst = r#"
    interface I<T> { n: T }
    type A implements I<i32> { n: i32 }
    type W1<T> {
      ascribed: I<T> = A({ n: 1 })
    }
    type W2<T> {
      typed_obj: I<T> = A { n: 1 }
    }
    type Query {
      w1: W1<bool>
      w2: W2<bool>
    }
  "#;
  let analysis = analyze_text(bad_inst);
  assert_eq!(
    codes(&analysis),
    [INVALID_DEFAULT, INVALID_DEFAULT],
    "diagnostics: {:#?}",
    analysis.diagnostics()
  );

  // Bare type parameters, lone-value typed heads at a bare parameter, and nested open typed forms
  // inside a closed head must still require a default type parameter (D9).
  let still_d9 = r#"
    interface I<T> { n: T }
    type A implements I<i32> { n: i32 }
    type B<U> { u: U }
    type Bare<T> {
      a: T = A({ n: 1 })
      b: T = A { n: 1 }
      c: [T] = i32(1)
      d: I<T> = A({ n: B<T> { u: 1 } })
    }
    type Query { ok: i32 }
  "#;
  let analysis = analyze_text(still_d9);
  assert_eq!(
    codes(&analysis),
    [
      PARAMETER_TYPED_DEFAULT,
      PARAMETER_TYPED_DEFAULT,
      PARAMETER_TYPED_DEFAULT,
      PARAMETER_TYPED_DEFAULT,
    ],
    "diagnostics: {:#?}",
    analysis.diagnostics()
  );
}
