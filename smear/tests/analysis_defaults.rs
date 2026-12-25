//! An output field's default and which types have one: a default coerced against its field's type,
//! an object literal of an object type and the fields it may leave out, `missing-default` with why
//! it is said, `Ty::has_default` for every kind of type and for the cycles of them, generic
//! definitions at each instantiation, a default under a type parameter, a definition's own default,
//! a type written before a value, an interface's value and a union's, and what none of it may turn
//! on: the order of a program, or a budget.
#![cfg(all(any(feature = "std", feature = "alloc"), feature = "analysis"))]

use std::{collections::BTreeMap, fmt::Write as _};

use smear::{
  analysis::graphqlx::{
    Analysis, Cx, DefKind, Diagnostic, DiagnosticKind, Layout, Limits, LiteralKind, MemberId,
    Model, Namespace, Options, Package, PackageId, Packages, Site, SourceFile, SourceId, Tier,
    TyId, TyKind, TypeExprId, ValueId, ValueKind, Visitor, analyze, test_support, visit,
  },
  diagnostic::{Diagnose, Location, Severity},
  lexer::tokora::SimpleSpan,
};

const NO_QUERY_ROOT: &str = "smear::schema::missing-query-root-operation-type";
const INVALID_DEFAULT: &str = "smear::schema::invalid-default-value";
const MISSING_REQUIRED_INPUT_FIELD: &str = "smear::schema::missing-required-input-object-field";
const UNDEFINED_INPUT_FIELD: &str = "smear::schema::undefined-input-object-field";
const DEFAULT_CYCLE: &str = "smear::schema::input-object-default-value-cycle";
const FIELD_TYPE_NOT_OUTPUT: &str = "smear::schema::field-type-not-output-type";
const ARGUMENT_NOT_INPUT: &str = "smear::schema::argument-type-not-input-type";
const MISSING_DEFAULT: &str = DiagnosticKind::MissingDefault.code().as_str();
const WIDTH_OVERFLOW: &str = DiagnosticKind::WidthOverflow.code().as_str();
const INVALID_OPERAND: &str = DiagnosticKind::InvalidOperand.code().as_str();
const LIMIT: &str = DiagnosticKind::ResourceLimit.code().as_str();

/// The analysis of `text` under the default limits. A short program is held to
/// [`whole_or_limited`] as it is analyzed, but not under Miri, where each analysis is slow.
fn analyze_text(text: &str) -> Analysis {
  let free = analyze_free(text);
  if text.len() <= 2048 && !cfg!(miri) {
    whole_or_limited(text, &free, 64);
  }
  free
}

fn analyze_free(text: &str) -> Analysis {
  analyze_with_opts(text, &Limits::new(), &Options::new())
}

/// The bounds each program is swept over: how each is set, with what `spent` says of it.
type Bound = (fn(Limits, u32) -> Limits, fn(test_support::Spent) -> u32);

/// What `Limits` calls a budget of steps or of values, each with what an analysis spent of it.
const BOUNDS: [Bound; 3] = [
  (
    |limits: Limits, most: u32| limits.with_max_value_steps(most),
    |spent: test_support::Spent| spent.value_steps,
  ),
  (
    |limits: Limits, most: u32| limits.with_max_expression_steps(most),
    |spent: test_support::Spent| spent.expression_steps,
  ),
  (
    |limits: Limits, most: u32| limits.with_max_values(most),
    |spent: test_support::Spent| spent.values,
  ),
];

/// Each code `analysis` reports, with where.
fn places(analysis: &Analysis) -> Vec<(&'static str, Location)> {
  reported(analysis)
    .into_iter()
    .map(|d: &Diagnostic| (d.code().as_str(), d.primary()))
    .collect()
}

/// Holds `text`, whose analysis under the default limits is `free`, to be whole or to say a limit
/// at each bound, `first` below it and then doubling, and where the free one stopped spending: the
/// same reports and the same model, or `resource-limit`.
fn whole_or_limited(text: &str, free: &Analysis, first: u32) {
  let expected = places(free);
  let spent = test_support::spent(free);
  for (set, spent_of) in BOUNDS {
    let most = spent_of(spent);
    let mut bounds: Vec<u32> = (0..=first).collect();
    let mut bound = first.max(1);
    while bound < most.saturating_mul(2) {
      bound *= 2;
      bounds.push(bound);
    }
    bounds.extend([most.saturating_sub(1), most]);
    for bound in bounds {
      let run = analyze_with_opts(text, &set(Limits::new(), bound), &Options::new());
      let found = places(&run);
      if found
        .iter()
        .any(|&(code, _): &(&'static str, Location)| code == LIMIT)
      {
        continue;
      }
      assert_eq!(found, expected, "at {bound} of {spent:?}: {text}");
      assert_eq!(run.model(), free.model(), "at {bound} of {spent:?}: {text}");
    }
  }
}

fn analyze_with_opts(text: &str, limits: &Limits, options: &Options) -> Analysis {
  let root: Package<&str> = Package::new("app", Layout::Flat, Tier::Std)
    .with_files([SourceFile::new("schema.graphqlx", text)]);
  let analysis = analyze(&root, &[], limits, options);
  assert!(
    !analysis
      .diagnostics()
      .iter()
      .any(|d: &Diagnostic| d.code() == DiagnosticKind::UnknownItem.code()),
    "every form of the language has its meaning: {text}"
  );
  analysis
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

/// `ty` as a program writes it.
fn spelled(model: &Model, ty: TyId) -> String {
  let ty = model.ty(ty);
  let mut text = match ty.kind() {
    TyKind::Named(named) => {
      let name = model.def(named.def()).name().to_string();
      if named.args().is_empty() {
        name
      } else {
        let args: Vec<String> = named
          .args()
          .iter()
          .map(|&arg: &TyId| spelled(model, arg))
          .collect();
        format!("{name}<{}>", args.join(", "))
      }
    }
    TyKind::Param(param) => format!("${}", param.index()),
    TyKind::List(element) => format!("[{}]", spelled(model, element)),
    TyKind::Unresolved => String::from("?"),
    other => panic!("a kind of type this spells no name for: {other:?}"),
  };
  if ty.non_null() {
    text.push('!');
  }
  text
}

/// Whether each type of `model` has a default, by its spelling.
fn defaults_of(model: &Model) -> BTreeMap<String, bool> {
  (0..test_support::counts(model).types)
    .map(TyId::new)
    .map(|ty: TyId| (spelled(model, ty), model.ty(ty).has_default()))
    .collect()
}

// ---------------------------------------------------------------------------------------------
// Output field defaults on type, interface, extend type, extend interface
// ---------------------------------------------------------------------------------------------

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

// ---------------------------------------------------------------------------------------------
// Ty::has_default() across every type kind
// ---------------------------------------------------------------------------------------------

#[test]
fn has_default_for_every_kind_of_type() {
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

// ---------------------------------------------------------------------------------------------
// A least fixed point
// ---------------------------------------------------------------------------------------------

#[test]
fn a_cycle_of_types_alone_is_silent_and_has_no_default() {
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
fn a_self_cyclic_field_default_reports_missing_default_with_chain() {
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
fn a_self_cycle_is_seen_through_a_block_and_parentheses() {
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
fn a_misfit_is_said_once() {
  let text = r#"
    type B { x: i32! = "bad" }
    type A { b: B! = {} }
    type Query { a: A! b: B! }
  "#;
  let analysis = analyze_text(text);
  // What `B.x` holds does not fit, and nothing that leans on `B` is refused for it.
  assert_eq!(codes(&analysis), [INVALID_DEFAULT]);
  let model = analysis.model();
  assert!(model.ty(field_ty(model, "Query", "b")).has_default());
  assert!(model.ty(field_ty(model, "Query", "a")).has_default());
}

#[test]
fn a_cycle_through_a_written_field_is_named() {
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

// ---------------------------------------------------------------------------------------------
// Fill by position of the literal
// ---------------------------------------------------------------------------------------------

#[test]
fn an_object_literal_holds_only_the_fields_it_writes() {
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
    // The written field `x` alone, and no copy of `y` or `label`.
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

// ---------------------------------------------------------------------------------------------
// Generics, derived instantiations, and growing definitions
// ---------------------------------------------------------------------------------------------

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
  assert_eq!(
    places(&analysis),
    [(
      MISSING_DEFAULT,
      after(schema_file(&analysis), text, "next: Node<T>! = ", "{}")
    )]
  );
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

// ---------------------------------------------------------------------------------------------
// A union's value
// ---------------------------------------------------------------------------------------------

  // An empty list of unions and a null list of unions are accepted.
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

    type A { x: i32! }
    union U = A
    type Query { f(u: U = 1): i32 }
  "#;
  let analysis = analyze_text(bad_arg);
  assert_eq!(codes(&analysis), [ARGUMENT_NOT_INPUT]);
}

// ---------------------------------------------------------------------------------------------
// Why a field has no default
// ---------------------------------------------------------------------------------------------

#[test]
fn a_type_that_did_not_resolve_is_said_once() {
  for own in ["", " = 1"] {
    let analysis = analyze_text(&format!(
      "type Q {{ x: Missng{own}  y: i32 }}\ntype R {{ q: Q! = {{}} }}\ntype S {{ r: R! }}\n\
       type T {{ s: S! = {{}} }}\ntype Query {{ t: T }}\n"
    ));
    assert_eq!(codes(&analysis), ["smear::schema::undefined-type"], "{own}");
  }
}

#[test]
fn a_long_chain_back_is_named() {
  let text = "type Profile { user: User! }\n\
              type User { profile: Profile! }\n\
              type Query { u: User = {} }\n";
  let analysis = analyze_text(text);
  assert_eq!(codes(&analysis), [MISSING_DEFAULT]);
  let schema = schema_file(&analysis);
  let diag = reported(&analysis)[0];
  assert_eq!(diag.primary(), after(schema, text, "u: User = ", "{}"));
  let label = (0..diag.labels())
    .filter_map(|index: usize| diag.label(index))
    .find(|label| label.text() == "this field has no default")
    .expect("the field left out is labelled");
  assert_eq!(
    label.location(),
    after(schema, text, "type User { ", "profile")
  );
}

#[test]
fn a_chain_of_many_links_is_cut() {
  let mut text = String::from("type Query { a: T0! }\n");
  for i in 0..40 {
    let _ = writeln!(text, "type T{i} {{ f: T{}! = {{}} }}", (i + 1) % 40);
  }
  let analysis = analyze_free(&text);
  assert_eq!(codes(&analysis), [MISSING_DEFAULT; 40]);
  let help = reported(&analysis)[0].help().expect("help");
  assert!(help.starts_with("this default needs itself: `T0.f` -> `T1.f`"));
  assert!(help.contains("`T16.f` -> … -> `T0.f`"), "{help}");
}

#[test]
fn an_inputs_default_is_graphqls() {
  let analysis = analyze_text("input InA { x: i32! }\ntype Query { f(a: InA = {}): Int }\n");
  assert_eq!(codes(&analysis), [MISSING_REQUIRED_INPUT_FIELD]);
}

#[test]
fn a_constant_of_another_type_does_not_fit_an_object_type() {
  const DECLARED: &str = "input I { x: i32! }\ntype Point { x: i32! }\n\
                          const ONE: I = { x: 1 }\nconst MANY: [I] = [{ x: 1 }]\n";
  for field in ["p: Point = ONE", "p: [Point] = ONE", "p: [Point] = MANY"] {
    let analysis = analyze_text(&format!("{DECLARED}type Query {{ {field} }}\n"));
    assert_eq!(codes(&analysis), [INVALID_DEFAULT], "{field}");
  }
}

#[test]
fn a_constant_can_take_a_cycle_report_from_what_does_not_name_it() {
  const INPUTS: &str = "input A { a: A = {} }\n\
                        input B { b: B = {} }\n\
                        input Z { a: A = {}  b: B = {} }\n\
                        input P { z: Z = {} }\n";
  // `T` leans on its own default whatever the constant is, and `Query.p` fills nothing.
  const TYPES: &str = "type T { t: T! = {} }\ntype Query { p: P = {}  t: T }\n";
  for (constant, cycles) in [("", 2), ("const K: P = {}\n", 1)] {
    let text = format!("{INPUTS}{constant}{TYPES}");
    let analysis = analyze_text(&text);
    let found = codes(&analysis);
    let count = |wanted: &str| {
      found
        .iter()
        .filter(|&&code: &&&'static str| code == wanted)
        .count()
    };
    assert_eq!(count(DEFAULT_CYCLE), cycles, "{text}{found:?}");
    assert_eq!(count(MISSING_DEFAULT), 1, "{text}{found:?}");
    let model = analysis.model();
    let value = model
      .member(field_of(model, "Query", "p"))
      .default()
      .expect("Query.p's default");
    let ValueKind::Object(entries) = model.value(value).kind() else {
      panic!("Query.p's default is no object: {text}");
    };
    assert!(entries.is_empty(), "{text}");
  }
}

// ---------------------------------------------------------------------------------------------
// What none of it may turn on
// ---------------------------------------------------------------------------------------------

/// A definition: its text up to its fields, and the fields; one that starts with `=` is the
/// definition's own default, written after them.
type Written = (&'static str, &'static [&'static str]);

/// `definitions`, each with its fields, as a program; in reverse, fields and all, when `reversed`.
fn program(definitions: &[Written], reversed: bool) -> String {
  let mut parts: Vec<String> = definitions
    .iter()
    .map(|&(head, fields): &Written| {
      let (own, mut fields): (Vec<&str>, Vec<&str>) = fields
        .iter()
        .copied()
        .partition(|field: &&str| field.starts_with('='));
      if reversed {
        fields.reverse();
      }
      let body = if fields.is_empty() {
        String::new()
      } else {
        format!(" {{ {} }}", fields.join("  "))
      };
      format!("{head}{body} {}\n", own.concat())
    })
    .collect();
  if reversed {
    parts.reverse();
  }
  parts.concat()
}

const PROGRAMS: &[&[Written]] = &[
  &[("type A", &["next: A! = {}"]), ("type Query", &["a: A!"])],
  &[
    ("type A", &["b: B! = {}", "id: id!"]),
    ("type B", &["a: A! = {}", "n: i32!"]),
    ("type Query", &["a: A!", "b: B!", "c: A! = { id: \"1\" }"]),
  ],
  &[
    ("type A", &["x: i32!", "b: B! = {}"]),
    ("type B", &["c: C!", "y: [A!]!"]),
    ("type C", &["d: D = {}", "z: string!"]),
    ("type D", &["a: A! = {}", "w: id!"]),
    ("type Query", &["a: A! = {}", "d: D"]),
  ],
  &[
    ("type Wrap", &["inner: A!", "tag: string!"]),
    ("type A", &["w: Wrap! = { inner: {} }", "n: i32"]),
    ("type Query", &["a: A!", "w: Wrap = {}"]),
  ],
  &[
    ("type User", &["id: id!", "name: string!"]),
    ("type Point", &["x: i32!", "y: i32!"]),
    (
      "type Box<T = Point>",
      &["value: T! = {}", "other: Point! = {}"],
    ),
    (
      "type Holder<U = Point>",
      &["inner: Box<U>", "own: Box<U>! = {}"],
    ),
    (
      "type Query",
      &[
        "good: Holder<Point>",
        "bad: Box<User>",
        "derived: Holder<User>",
      ],
    ),
  ],
  &[
    ("type Node<T = i32>", &["val: T!", "next: Node<T>! = {}"]),
    ("type Query", &["n: Node<i32>!", "m: Node<id>"]),
  ],
  &[
    ("type Grow<T>", &["val: T!", "deeper: Grow<[T]>!"]),
    ("type Ends<T>", &["val: T!", "deeper: Ends<[T]>"]),
    (
      "type Query",
      &["bad: Grow<i32>! = {}", "good: Ends<i32>! = {}"],
    ),
  ],
  &[
    ("input In", &["x: i32!", "y: id! = \"0\""]),
    ("input Bare", &["x: i32!", "y: id!"]),
    ("type B", &["x: i32! = \"bad\"", "n: i32!"]),
    ("type A", &["b: B! = {}", "c: B! = { n: 2 }"]),
    ("type Query", &["a: A!", "f(i: In!, b: Bare!): i32"]),
  ],
  &[
    ("enum Color", &["RED", "GREEN", "= GREEN"]),
    ("scalar Size", &["= 1"]),
    ("interface Shape", &["area: i32!", "= Square"]),
    (
      "type Square implements Shape",
      &["area: i32!", "side: Size!", "color: Color!"],
    ),
    (
      "type Query",
      &[
        "s: Shape!",
        "t: Shape! = Square { area: i32(2) }",
        "q: Square! = Square({ color: Color(RED) })",
      ],
    ),
  ],
  &[
    ("interface I", &["x: i32!", "= A"]),
    ("type A implements I", &["x: i32!", "next: I!"]),
    ("type Query", &["i: I!", "a: A! = {}"]),
  ],
  &[
    ("interface I", &["x: i32"]),
    (
      "type Impl<U = i32> implements I",
      &["x: i32", "value: U = 1"],
    ),
    ("type Holder<T = i32>", &["t: T", "i: I = Impl<T> { x: 1 }"]),
    ("type Query", &["h: Holder<bool>", "k: Holder<i32>! = {}"]),
  ],
  &[
    ("interface I<X>", &["n: i32"]),
    ("type Box<A = i32>", &["v: A = 1"]),
    (
      "type Nest<T = string> implements I<T>",
      &["n: i32", "b: Box<T>"],
    ),
    ("type Mid<V>", &["i: I<V> = Nest"]),
    ("type Uses<W>", &["x: Nest<W>"]),
    ("type Top<W>", &["m: Mid<W>", "u: Uses<W>"]),
    ("type Query", &["t: Top<string>"]),
  ],
];

#[test]
fn has_default_does_not_turn_on_an_order() {
  for definitions in PROGRAMS {
    let text = program(definitions, false);
    let [forward, backward] =
      [text.clone(), program(definitions, true)].map(|text: String| analyze_text(&text));
    let [mut one, mut other] = [codes(&forward), codes(&backward)];
    one.sort_unstable();
    other.sort_unstable();
    assert_eq!(one, other, "{text}");
    let other = defaults_of(backward.model());
    for (ty, has) in defaults_of(forward.model()) {
      // What a report or an answer did not need is not built, and that is an order's to say.
      if let Some(&found) = other.get(&ty) {
        assert_eq!(found, has, "`{ty}` in {text}");
      }
    }
  }
}

#[test]
fn a_type_the_implementation_check_builds_is_answered() {
  let analysis = analyze_text(
    "interface Animal { n: Int }\n\
     type Dog implements Animal { n: Int }\n\
     type Box<T> { v: T }\n\
     interface HasBox<T> { b: Box<T>! }\n\
     type X implements HasBox<Animal> { b: Box<Dog>! }\n\
     type Query { x: X }\n",
  );
  assert!(analysis.is_ok(), "{:?}", analysis.diagnostics());
  assert_eq!(
    defaults_of(analysis.model()).get("Box<Animal>!"),
    Some(&true)
  );
}

/// Holds the work an analysis of `make(n)` takes to a multiple of `n`: twice the program is no
/// more than about twice the work.
fn linear(make: impl Fn(usize) -> String) {
  let n = 256;
  let small = test_support::work(&analyze_free(&make(n)));
  let large = test_support::work(&analyze_free(&make(2 * n)));
  assert!(small > 0, "nothing was counted");
  assert!(
    large * 10 <= small * 22,
    "{small} turns at {n}, and {large} at twice that"
  );
}

#[test]
fn the_last_pass_reads_a_definition_once() {
  linear(|n: usize| {
    let mut text = String::from("type Box<T> {\n  v: T\n");
    for i in 0..n {
      let _ = writeln!(text, "  c{i}: i32!");
    }
    text.push_str("}\n");
    for i in 0..n {
      let _ = writeln!(text, "scalar S{i}");
    }
    text.push_str("type Query {\n");
    for i in 0..n {
      let _ = writeln!(text, "  f{i}: Box<S{i}>!");
    }
    text.push_str("}\n");
    text
  });
}

#[test]
fn a_budget_that_stops_an_answer_says_so() {
  let text = r#"
    type Box<T> { x: T! }
    type Query { b: Box<i32>! }
  "#;
  let analysis = analyze_with_opts(
    text,
    &Limits::new().with_max_value_steps(0),
    &Options::new(),
  );
  assert_eq!(codes(&analysis), [LIMIT]);
}

/// A type of `n` fields that each have a default, and an object type of `n` fields whose defaults
/// leave each of them out.
fn left_out(n: usize) -> String {
  let mut text = String::from("type T {\n");
  for i in 0..n {
    let _ = writeln!(text, "  a{i}: i32! = 1");
  }
  text.push_str("}\ntype Holder {\n");
  for i in 0..n {
    let _ = writeln!(text, "  f{i}: T! = {{}}");
  }
  text.push_str("}\ntype Query { h: Holder! }\n");
  text
}

#[test]
fn a_field_left_out_is_paid_for() {
  for n in [128, 256] {
    let text = left_out(n);
    let analysis = analyze_free(&text);
    assert!(analysis.is_ok(), "{:?}", analysis.diagnostics());
    let steps = u64::from(test_support::spent(&analysis).value_steps);
    let fields = (n * n) as u64;
    // Once where each literal is written, and once where `Holder!`'s default needs it.
    assert_eq!(steps, 2 * fields, "at {n}");
    let work = test_support::work(&analysis);
    let paid = steps + text.len() as u64;
    assert!(
      work <= 2 * paid,
      "{work} turns at {n}, for {steps} steps and {} bytes",
      text.len()
    );
  }
}

#[test]
fn a_budget_stops_at_the_literal_it_cannot_pay_for() {
  let text = "type T { a: i32! = 1  b: i32! = 1  c: i32! = 1 }\n\
              type Query { f: T! = {}  g: T! = {}  last: T! = {} }\n";
  let run = |steps: u32| {
    analyze_with_opts(
      text,
      &Limits::new().with_max_value_steps(steps),
      &Options::new(),
    )
  };
  assert!(run(9).is_ok());
  let stopped = run(8);
  assert_eq!(
    places(&stopped),
    [(
      LIMIT,
      after(schema_file(&stopped), text, "last: T! = ", "{}")
    )]
  );
}

#[test]
fn a_graphql_schema_pays_nothing_for_types_defaults() {
  let analysis = analyze_text(
    "interface Node { id: ID! }\n\
     type User implements Node { id: ID!  name: String!  posts: [Post!]!  best: Post! }\n\
     type Post implements Node { id: ID!  author: User!  stats: Stats! }\n\
     type Stats { likes: Int!  shared: Boolean! }\n\
     input Filter { text: String!  page: Page! }\n\
     input Page { first: Int!  after: String }\n\
     type Query { user(id: ID!): User!  posts(filter: Filter!): [Post!]!  stats: Stats! }\n",
  );
  assert!(analysis.is_ok(), "{:?}", analysis.diagnostics());
  assert_eq!(test_support::spent(&analysis).value_steps, 0);
  let model = analysis.model();
  assert!(model.ty(field_ty(model, "Query", "stats")).has_default());
  assert!(!model.ty(field_ty(model, "Query", "user")).has_default());
}

// ---------------------------------------------------------------------------------------------
// A definition's own default
// ---------------------------------------------------------------------------------------------

  const TYPES: &str = "scalar Tags<E> @set\nscalar Dict<K, V> @map\nscalar Meters<M> = 0\n\
                       interface I<X> { n: i32 }\ntype A implements I<i32> { n: i32 }\n\
                       type Same = A\ntype B<U> { u: U }\ntype Ints = [i32]\nenum Color { RED }\n\
                       const SOME_INT: i32 = 1\nconst SOME_MAP: Dict<string, i32> = map!{}\n\
                       type Pair<P, Q> { first: P  second: Q }\n";
  for (field, clear) in [
    ("x: [T] = []", true),
    ("x: [T] = const { [] }", true),
    ("x: [[T]] = [[]]", true),
    ("x: [[T]!] = [null]", true),
    ("x: [T] = null", true),
    ("x: Tags<T> = set!{}", true),
    ("x: Tags<T> = null", true),
    ("x: Tags<T> = Tags<i32>(set!{ 1 })", true),
    ("x: [Tags<T>] = set!{}", true),
    ("x: Dict<string, T> = map!{}", true),
    ("x: Dict<string, [T]> = map!{ \"k\" => [] }", true),
    ("x: Meters<T> = 1", true),
    ("x: Meters<T> = { a: 1 }", true),
    ("x: Pair<i32, T> = null", true),
    ("x: B<T> = B<i32> { u: 1 }", true),
    ("x: [T] = Ints([1])", true),
    ("x: I<T> = A", true),
    ("x: I<T> = Same", true),
    ("x: I<T> = A { n: 1 }", true),
    ("x: I<T> = Same({ n: 1 })", true),
    ("x: [I<T>] = [A, null]", true),
    ("x: T = 1", false),
    ("x: T! = 1", false),
    ("x: T = null", false),
    ("x: T = []", false),
    ("x: T = SOME_INT", false),
    ("x: T = A { n: 1 }", false),
    ("x: T = const { 1 + 2 }", false),
    ("x: [T] = 1", false),
    ("x: [T] = [1]", false),
    ("x: [T] = [null]", false),
    ("x: [T] = i32(1)", false),
    ("x: Tags<T> = set!{ 1 }", false),
    ("x: Tags<T> = []", false),
    ("x: Dict<string, T> = map!{ \"k\" => 1 }", false),
    ("x: Dict<string, T> = SOME_MAP", false),
    ("x: Meters<T> = T(1)", false),
    ("x: Meters<T> = { a: T(1) }", false),
    ("x: Pair<i32, T> = { first: 1 }", false),
    ("x: B<T> = B<T> { u: 1 }", false),
    ("x: I<T> = A({ n: B<T> { u: 1 } })", false),
    ("x: I<T> = SOME_INT", false),
    ("x: I<T> = Color", false),
    ("x: [i32] = [T(1)]", false),
  ] {
    let text = format!("{TYPES}type Holder<T> {{ {field} }}\ntype Query {{ ok: Int }}\n");
    let analysis = analyze_text(&text);
    let expected: &[&str] = if clear { &[] } else { &[PARAMETER_TYPED] };
    assert_eq!(codes(&analysis), expected, "{field}");
  }
}

  // `RED` is right where it is written, a value of `Color`, and is no type.
  const TYPES: &str = "enum Color { RED }\ninterface Shape { x: i32 }\n\
                       type Impl<U> implements Shape { x: i32  u: U }\n\
                       type Pair<P, S> { first: P  second: S }\n";
  for (ty, value) in [
    ("V", "RED"),
    ("[V]", "[RED]"),
    ("[V]", "RED"),
    ("Pair<V, i32>", "{ first: RED }"),
    // A type that no default fills: under `Color` it is a name that is none of its values.
    ("V", "Impl"),
  ] {
    let text = format!(
      "{TYPES}type G<V = Color> {{ c: {ty} = {value} }}\ntype Query {{ a: G<Color>  b: G<Shape> }}\n"
    );
    let analysis = analyze_text(&text);
    let schema = schema_file(&analysis);
    let refused = (INVALID_DEFAULT, after(schema, &text, "b: ", "G<Shape>"));
    let found: Vec<(&'static str, Location)> = places(&analysis)
      .into_iter()
      .filter(|&(_, at): &(&'static str, Location)| at == refused.1)
      .collect();
    assert_eq!(found, [refused], "{ty} = {value}");
    assert!(
      codes(&analysis)
        .iter()
        .all(|&code: &&'static str| code == INVALID_DEFAULT),
      "{ty} = {value}: {:?}",
      analysis.diagnostics()
    );
    if value != "Impl" {
      assert_eq!(codes(&analysis).len(), 1, "{ty} = {value}");
    }
  }
}

/// The definition refuses the default for what it depends on, and what does not fit at an
/// instantiation is said there all the same.
#[test]
fn a_name_under_a_parameter_with_no_default_type_is_refused_in_both_places() {
  let text = "enum Color { RED }\ninterface Shape { x: i32 }\ntype G<V> { c: V = RED }\n\
              type Query { a: G<Color>  b: G<Shape> }\n";
  let analysis = analyze_text(text);
  let schema = schema_file(&analysis);
  assert_eq!(
    places(&analysis),
    [
      (PARAMETER_TYPED, after(schema, text, "c: V = ", "RED")),
      (INVALID_DEFAULT, after(schema, text, "b: ", "G<Shape>")),
    ]
  );
}

  const TYPES: &str = "enum E { RED }\nscalar Json\ninput P { x: i32 }\n\
                       input Pick @oneOf { a: i32  b: i32 }\ntype N = i32!\ntype L = [i32]\n\
                       type LL = [[i32]]\n";
  for (value, ty, fits) in [
    ("i32(1)", "i32", true),
    ("i32(1)", "u32", false),
    ("i32(\"a\")", "i32", false),
    ("i32(null)", "i32", true),
    ("N(1)", "i32", true),
    ("N(null)", "i32", false),
    ("i32(1)", "[i32]", true),
    ("L([1, 2])", "[i32]", true),
    ("L(1)", "[i32]", true),
    ("L(1)", "[[i32]]", true),
    ("L(null)", "[[i32]]", true),
    ("L(\"a\")", "[[i32]]", false),
    ("L(1)", "[[u32]]", false),
    ("LL(1)", "[[[i32]]]", true),
    ("LL(1)", "[[i32]]", true),
    ("LL(1)", "[i32]", false),
    ("E(RED)", "E", true),
    ("E(BLUE)", "E", false),
    ("Json({ a: 1 })", "Json", true),
    ("Json { a: 1 }", "Json", true),
    ("Json(1)", "i32", false),
    ("P { x: 1 }", "P", true),
    ("P({ x: 1 })", "P", true),
    ("P { x: \"a\" }", "P", false),
    ("P { y: 1 }", "P", false),
    ("P { x: 1 }", "Pick", false),
    ("Pick { a: 1 }", "Pick", true),
    ("Pick { a: i32(null) }", "Pick", false),
    ("Pick {}", "Pick", false),
    ("E { x: 1 }", "E", false),
    ("[u8(1), 2]", "bytes", true),
    ("[u16(1)]", "bytes", false),
    ("const { i32(1) + 2 }", "i32", true),
    ("const { u8(1) + 2 }", "i32", false),
    ("i32(i32(1))", "i32", true),
    ("i32(u8(1))", "i32", false),
  ] {
    let mut doors = vec![
      format!("type Query {{ f(a: {ty} = {value}): Int }}\n"),
      format!(
        "input Held {{ v: {ty} = {value} }}\ninput Holder {{ h: Held = {{}} }}\n\
         type Query {{ f(a: Holder = {{}}): Int }}\n"
      ),
      format!("input G<T = {ty}> {{ v: T = {value} }}\ntype Query {{ f(a: G<{ty}>): Int }}\n"),
    ];
    let object = value
      .split_once(' ')
      .is_some_and(|(head, held): (&str, &str)| {
        head != "const" && head.chars().all(char::is_alphanumeric) && held.starts_with('{')
      });
    // A constant's value is an item's end, where a typed object is written in a block. A custom
    // scalar takes no block, so none of its constants is one.
    if !object {
      doors.push(format!(
        "const K: {ty} = {value}\ntype Query {{ f(a: {ty} = K): Int }}\n"
      ));
    } else if ty != "Json" {
      doors.push(format!(
        "const K: {ty} = const {{ {value} }}\ntype Query {{ f(a: {ty} = K): Int }}\n"
      ));
    }
    for door in doors {
      let analysis = analyze_text(&format!("{TYPES}{door}"));
      assert_eq!(
        analysis.is_ok(),
        fits,
        "`{value}` at `{ty}`: {door}{:?}",
        analysis.diagnostics()
      );
    }
  }
}

#[cfg(feature = "std")]
#[test]
fn deep_object_chain_does_not_overflow_stack() {
  let handle = std::thread::Builder::new()
    .name("deep-chain".into())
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

#[cfg(all(feature = "rowan_0_17", feature = "std"))]
#[test]
fn both_parser_layers_produce_identical_models_and_diagnostics() {
