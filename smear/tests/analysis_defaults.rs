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
const INVALID_ARGUMENT: &str = "smear::schema::invalid-directive-argument-value";
const UNDEFINED_TYPE: &str = "smear::schema::undefined-type";

const MISSING_DEFAULT: &str = DiagnosticKind::MissingDefault.code().as_str();
const WIDTH_OVERFLOW: &str = DiagnosticKind::WidthOverflow.code().as_str();
const PARAMETER_TYPED: &str = DiagnosticKind::ParameterTypedDefault.code().as_str();
const GENERIC_DEFAULT: &str = DiagnosticKind::GenericDefault.code().as_str();
const INVALID_OPERAND: &str = DiagnosticKind::InvalidOperand.code().as_str();
const ARITHMETIC_OVERFLOW: &str = DiagnosticKind::ArithmeticOverflow.code().as_str();
const INVALID_CONSTANT: &str = DiagnosticKind::InvalidConstantValue.code().as_str();
const CONSTANT_CYCLE: &str = DiagnosticKind::ConstantCycle.code().as_str();
const SHADOWED_PRIMITIVE: &str = DiagnosticKind::ShadowedPrimitive.code().as_str();
const GENERIC_ARITY: &str = DiagnosticKind::GenericArity.code().as_str();
const UNSATISFIED_BOUND: &str = DiagnosticKind::UnsatisfiedBound.code().as_str();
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

#[test]
fn a_unions_field_default_is_one_of_a_member() {
  for text in [
    "type A { x: i32! }\nunion U = A\ntype Query { u: U = A }\n",
    "type A { x: i32! }\nunion U = A\ntype Query { u: U = null }\n",
    "type A { x: i32! }\nunion U = A\ntype Query { us: [U] = [A] }\n",
    "type A { x: i32! }\nunion U = A\ntype Box<T = A> { v: T = {} }\ntype Query { b: Box<U> }\n",
  ] {
    let analysis = analyze_text(text);
    assert!(analysis.is_ok(), "{text}\n{:?}", analysis.diagnostics());
  }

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

  // A union with an object among its members is no argument's type, and its value says nothing.
  let bad_arg = r#"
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
      .expect("help on replaced built-in scalar");
    assert!(
      help.contains("built-in"),
      "expected built-in help, got: {help}"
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

// ---------------------------------------------------------------------------------------------
// A type written before a value
// ---------------------------------------------------------------------------------------------

#[test]
fn typed_forms_say_a_type_and_convert_nothing() {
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

  // Type mismatch refuses conversion: `u16(300)` at `u32`, `i32(1)` at `f64`, `Point {}` at
  // `Other`.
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
fn typed_operands_in_constant_expressions() {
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
  let cycle = r#"
    input In { x: In = X }
    const X: In = const { In {} }
    type Query { ok: i32 }
  "#;
  let cy_analysis = analyze_text(cycle);
  assert_eq!(codes(&cy_analysis), [CONSTANT_CYCLE]);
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
  assert_eq!(
    places(&analysis),
    [(
      INVALID_DEFAULT,
      after(
        schema_file(&analysis),
        generic,
        "v: T = ",
        "Strict(i32(null))"
      )
    )]
  );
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
  assert_eq!(
    places(&analysis),
    [(
      INVALID_DEFAULT,
      after(
        schema_file(&analysis),
        generic_one_of,
        "p: GenPick<T> = ",
        "{ n: T(null) }"
      )
    )]
  );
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
fn a_name_before_a_brace_says_how_two_elements_are_written() {
  let enum_list = r#"
    enum Color { RED GREEN }
    type Query { xs: [Color] = [RED { a: 1 }] }
  "#;
  let a1 = analyze_text(enum_list);
  assert_eq!(codes(&a1), [UNDEFINED_TYPE]);
  let help1 = reported(&a1)[0].help().expect("enum help");
  assert!(help1.contains("RED"), "got: {help1}");
  assert!(help1.contains("Color"), "got: {help1}");
  assert!(help1.contains("const {"), "got: {help1}");

  let const_list = r#"
    const K: i32 = 1
    type Query { xs: [i32] = [K { a: 1 }] }
  "#;
  let a2 = analyze_text(const_list);
  assert_eq!(codes(&a2), [INVALID_DEFAULT]);
  let help2 = reported(&a2)[0].help().expect("constant help");
  assert!(help2.contains("constant"), "got: {help2}");
  assert!(help2.contains("const {"), "got: {help2}");

  let mod_list = r#"
    mod sub {}
    type Query { xs: [i32] = [sub { a: 1 }] }
  "#;
  let a3 = analyze_text(mod_list);
  assert_eq!(codes(&a3), [INVALID_DEFAULT]);
  let help3 = reported(&a3)[0].help().expect("module help");
  assert!(help3.contains("module"), "got: {help3}");
  assert!(help3.contains("const {"), "got: {help3}");

  let custom_list = r#"
    scalar Json
    type Query { xs: [Json] = [RED { a: 1 }] }
  "#;
  let a4 = analyze_text(custom_list);
  assert_eq!(codes(&a4), [UNDEFINED_TYPE]);
  let help4 = reported(&a4)[0].help().expect("custom scalar list help");
  assert!(help4.contains("const {"), "got: {help4}");
}

#[test]
fn custom_scalars_inside_blocks_require_constants() {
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

// ---------------------------------------------------------------------------------------------
// An interface's value
// ---------------------------------------------------------------------------------------------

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
fn typed_objects_and_interfaces_that_need_themselves() {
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

  // Fixture 3: `interface I { x: i32! } = const { A {} }` + `type A implements I { x: i32!, next:
  // A! }`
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
    // List types always have a default (`[]`), while their element `I!` does not.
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
fn interface_typed_object_variant_charges_synthetic_row_against_max_values() {
  let text = r#"
    interface I { x: i32 } = const { A {} }
    type A implements I { x: i32 }
    type Query { ok: i32 }
  "#;
  let tight = analyze_with_opts(text, &Limits::new().with_max_values(1), &Options::new());
  assert_eq!(codes(&tight), [LIMIT]);
  #[cfg(feature = "test-support")]
  {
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

// ---------------------------------------------------------------------------------------------
// A type that names a type parameter
// ---------------------------------------------------------------------------------------------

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
fn constant_cycle_through_generic_typed_object_default() {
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

  // Growth through a typed default is found, and bounded.
  let growing = r#"
    interface I { x: i32 }
    type Node<U = i32> implements I {
      x: i32
      next: I = Node<[U]> { x: 1 }
    }
    type Query {
      n: Node<i32>
    }
  "#;
  let analysis = analyze_text(growing);
  assert_eq!(codes(&analysis), [MISSING_DEFAULT]);
}

#[test]
fn each_default_a_constant_leaves_out_is_a_step() {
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
  assert!(codes(&tight).contains(&LIMIT), "got: {:?}", codes(&tight));

  let ok = analyze_text(text);
  assert!(ok.is_ok(), "{:?}", ok.diagnostics());
}

// ---------------------------------------------------------------------------------------------
// A default under a type parameter
// ---------------------------------------------------------------------------------------------

#[test]
fn a_default_clear_of_every_parameter_needs_no_default_type() {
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

  // What is made of empties alone, outside a block, is a value of a type that names the parameter.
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

  // A block stays as it is written.
  let blk = model
    .member(field_of(model, "Bag", "blk"))
    .default()
    .expect("blk default");
  let ValueKind::Literal(lit) = model.value(blk).kind() else {
    panic!(
      "expected the block as written, got {:?}",
      model.value(blk).kind()
    );
  };
  assert_eq!(lit.kind(), LiteralKind::Block);
  assert_eq!(lit.text(), "const { [] }");

  // A custom scalar keeps its literal as it is written, whatever its type arguments are.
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
fn a_default_at_a_parameter_with_no_default_type_is_refused() {
  // Each program, its default, and the type parameters that are labelled.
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
    // An object literal is not read into.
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
    // An interface's own default.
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
    // A set's own, and a map's.
    (
      "scalar Tags<T> @set = set!{ 1 }\ntype Query { ok: i32 }\n",
      "set!{ 1 }",
      &["T"],
    ),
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
      [PARAMETER_TYPED],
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
fn a_default_that_fits_under_the_default_types_is_clean() {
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
fn a_default_that_does_not_fit_under_the_default_types_is_refused() {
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

  // `= A` writes nothing, and is judged at each instantiation alone.
  let bad_iface = r#"
    interface I<T = string> { x: T! } = A
    type A implements I<i32> { x: i32! = 0 }
    type Query { ok: i32 }
  "#;
  let analysis = analyze_text(bad_iface);
  assert!(analysis.is_ok(), "{:?}", analysis.diagnostics());
  let written = bad_iface.replace("ok: i32", "i: I<string>");
  let analysis = analyze_text(&written);
  assert_eq!(
    places(&analysis),
    [(
      INVALID_DEFAULT,
      after(schema_file(&analysis), &written, "i: ", "I<string>")
    )]
  );

  // So is one whose type has no default: at the `I<id>` that `A` implements.
  let bad_iface_missing = r#"
    interface I<T = id> { x: T! } = A
    type A implements I<id> { x: id! }
    type Query { ok: i32 }
  "#;
  let analysis = analyze_text(bad_iface_missing);
  assert_eq!(
    places(&analysis),
    [(
      MISSING_DEFAULT,
      after(
        schema_file(&analysis),
        bad_iface_missing,
        "implements ",
        "I<id>"
      )
    )]
  );
  assert!(
    !reported(&analysis)[0]
      .to_string()
      .contains("under the default type arguments"),
    "got: {}",
    reported(&analysis)[0]
  );

  let bad_iface_obj_missing = r#"
    interface I<T = id> { x: T! } = const { A {} }
    type A implements I<id> { x: id! }
    type Query { ok: i32 }
  "#;
  let analysis = analyze_text(bad_iface_obj_missing);
  // A type that names no parameter closes what is inside it: exempt, and judged at `I<id>`.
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

  // One that fits under the default types is judged at every other instantiation all the same.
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

  // A block is no literal a custom scalar keeps, whatever its type arguments are: it is refused
  // where it is written, whether or not anything instantiates the scalar.
  for query in ["m: Meters<i32>", "ok: i32"] {
    let text = format!("scalar Meters<T> = const {{ 0 }}\ntype Query {{ {query} }}\n");
    let analysis = analyze_text(&text);
    assert_eq!(
      places(&analysis),
      [(
        INVALID_OPERAND,
        after(schema_file(&analysis), &text, "= ", "const { 0 }")
      )]
    );
  }
}

#[cfg(feature = "std")]
#[test]
fn a_long_chain_of_operators_under_a_parameter_needs_no_deep_stack() {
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
      .name(format!("operators-{mode:?}"))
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
          "a block kept as written is no expression"
        );
        let ValueKind::Literal(lit) = model.value(def_val).kind() else {
          panic!("expected the block as written");
        };
        assert_eq!(lit.kind(), LiteralKind::Block);
      })
      .expect("spawn 2 MiB thread");
    handle
      .join()
      .expect("2 MiB thread panicked or overflowed stack");
  }
}

#[test]
fn a_default_read_alike_pays_its_expression_once() {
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
    &Limits::new().with_max_expression_steps(0),
    &Options::new(),
  );
  assert!(!codes(&tight).is_empty());
  assert!(
    codes(&tight)
      .iter()
      .all(|&code: &&'static str| code == LIMIT),
    "{:?}",
    tight.diagnostics()
  );

  // The literal that leaves it out, `A`'s own check and `A<bool>` are one reading.
  let enough = analyze_with_opts(
    text,
    &Limits::new().with_max_expression_steps(1),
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
fn a_type_that_names_no_parameter_closes_what_is_inside_it() {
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

  // It closes nothing at a bare type parameter, and one that names a parameter is not read into,
  // wherever it stands.
  let at_parameter = r#"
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
  let analysis = analyze_text(at_parameter);
  assert_eq!(
    codes(&analysis),
    [
      PARAMETER_TYPED,
      PARAMETER_TYPED,
      PARAMETER_TYPED,
      PARAMETER_TYPED,
    ],
    "diagnostics: {:#?}",
    analysis.diagnostics()
  );
}

/// `n` type parameters with default types, and `n` defaults, one at each.
#[test]
fn an_owner_is_instantiated_once() {
  let make = |n: usize| {
    let params: Vec<String> = (0..n).map(|i: usize| format!("T{i} = i32")).collect();
    let fields: String = (0..n)
      .map(|i: usize| format!("  f{i}: T{i} = 1\n"))
      .collect();
    format!(
      "input Wide<{}> {{\n{fields}}}\ntype Query {{ ok: Int }}\n",
      params.join(", ")
    )
  };
  linear(make);
  let held = |n: usize| {
    let analysis = analyze_free(&make(n));
    assert!(analysis.is_ok(), "{:?}", analysis.diagnostics());
    test_support::counts(analysis.model()).ty_args
  };
  let empty: Package<&str> = Package::new("app", Layout::Flat, Tier::Std);
  let library =
    test_support::counts(analyze(&empty, &[], &Limits::new(), &Options::new()).model()).ty_args;
  let (small, large) = (held(256) - library, held(512) - library);
  assert!(
    large * 10 <= small * 22,
    "{small} type arguments at 256, and {large} at 512"
  );
}

/// Holds `text` to report `expected` alone, each code with where it is: right after the text
/// before it.
fn says(text: &str, expected: &[(&'static str, &str, &str)]) {
  let analysis = analyze_text(text);
  let schema = schema_file(&analysis);
  let expected: Vec<(&'static str, Location)> = expected
    .iter()
    .map(|&(code, before, literal): &(&'static str, &str, &str)| {
      (code, after(schema, text, before, literal))
    })
    .collect();
  assert_eq!(places(&analysis), expected, "{text}");
}

#[test]
fn a_mistake_under_the_defaults_is_the_definitions() {
  says(
    "input Range<T = string> { max: T = 10 }\n\
     type Query { a(r: Range<string>): Int  b(r: Range): Int  c(r: Range<i32>): Int }\n",
    &[(INVALID_DEFAULT, "max: T = ", "10")],
  );
}

#[test]
fn a_directive_says_it_once() {
  says(
    "directive @d<T = string>(a: T = 10) on OBJECT\ntype A @d { x: Int }\ntype B @d { y: Int }\n\
     type Query { ok: Int }\n",
    &[(INVALID_DEFAULT, "a: T = ", "10")],
  );
}

#[test]
fn a_default_that_fills_it_says_nothing() {
  const RANGE: &str = "input Range<T = string> { max: T = 10 }\n";
  const WIDE: &str = "input W<U = string> { r: Range<U> = {} }\n";
  for definitions in [[RANGE, WIDE], [WIDE, RANGE]] {
    for constant in ["", "const K: W<string> = {}\n"] {
      says(
        &format!(
          "{constant}{}type Query {{ ok: Int }}\n",
          definitions.concat()
        ),
        &[(INVALID_DEFAULT, "max: T = ", "10")],
      );
    }
  }
}

#[test]
fn a_constant_that_reads_it_first_changes_nothing() {
  // The constant's literal leaves the field out before the walk begins.
  says(
    "const K: W<string> = {}\ninput Range<T = string> { max: T = 10 }\n\
     input W<U = string> { r: Range<U> = {} }\ntype Query { ok: Int }\n",
    &[(INVALID_DEFAULT, "max: T = ", "10")],
  );
}

#[test]
fn a_literal_of_a_type_nobody_writes_says_nothing() {
  says(
    "input Range<T = string> { max: T = 10 }\ninput W<U> { r: Range<U> }\n\
     type Query { f(w: W<string> = { r: {} }): Int }\n",
    &[(INVALID_DEFAULT, "max: T = ", "10")],
  );
}

#[test]
fn what_it_derives_does_not_say_it_again() {
  says(
    "input Inner<X = i32> { v: X = 1 }\ninput Outer<T = string> { p: Inner<T> = {} }\n\
     type Query { f(o: Outer<string>): Int }\n",
    &[(INVALID_DEFAULT, "p: Inner<T> = ", "{}")],
  );
}

#[test]
fn another_instantiation_is_still_judged() {
  says(
    "input Range<T = i32> { max: T = 10 }\ntype Query { a(r: Range<string>): Int }\n",
    &[(INVALID_DEFAULT, "r: ", "Range<string>")],
  );
}

#[test]
fn two_instantiations_that_read_it_alike_say_nothing() {
  const QUERY: &str =
    "type Query { x(p: Pair<i32, string>): Int  y(p: Pair<bool, string>): Int }\n";
  says(
    &format!("input Pair<A, B = string> {{ a: A  b: B = 10 }}\n{QUERY}"),
    &[(INVALID_DEFAULT, "b: B = ", "10")],
  );
}

/// What a head is read under is a part of the reading, so neither occurrence reads the default as
/// the definition does: that is the price of keying a count by the reading alone.
#[test]
fn a_head_makes_each_instantiation_a_reading() {
  says(
    "input Pair<A, B = string> { a: A  b: B = B(10) }\n\
     type Query { x(p: Pair<i32, string>): Int  y(p: Pair<bool, string>): Int }\n",
    &[
      (INVALID_DEFAULT, "b: B = ", "B(10)"),
      (INVALID_DEFAULT, "x(p: ", "Pair<i32, string>"),
      (INVALID_DEFAULT, "y(p: ", "Pair<bool, string>"),
    ],
  );
}

/// A default that names only type parameters with a default type is its definition's to judge,
/// whatever other the definition has: with no instantiation at all, and for one read in one go.
#[test]
fn a_parameter_a_default_does_not_name_keeps_nothing_from_being_judged() {
  says(
    "input Pair<A, B = string> { a: A  b: B = B(10) }\ntype Query { ok: Int }\n",
    &[(INVALID_DEFAULT, "b: B = ", "B(10)")],
  );
  let sum = |first: &str| {
    let text = format!(
      "input Pair<{first}, B = u8> {{ a: A  n: i32 = const {{ B(1) + 1 }} }}\n\
       type Query {{ ok: Int }}\n"
    );
    let analysis = analyze_text(&text);
    let codes = codes(&analysis);
    assert_eq!(codes.len(), 1, "{:#?}", analysis.diagnostics());
    codes
  };
  assert_eq!(sum("A"), sum("A = i32"));
  // One it names has none.
  says(
    "input Pair<A, B = string> { a: A = A(10)  b: B }\ntype Query { ok: Int }\n",
    &[(PARAMETER_TYPED, "a: A = ", "A(10)")],
  );
}

#[test]
fn a_directive_is_an_owner_too() {
  let text = "directive @d<T>(a: T = 1) on OBJECT\ntype Query { ok: Int }\n";
  says(text, &[(PARAMETER_TYPED, "a: T = ", "1")]);
  let analysis = analyze_text(text);
  let diag = reported(&analysis)[0];
  assert_eq!(
    diag.label(0).map(|label| label.location()),
    Some(after(schema_file(&analysis), text, "@d<", "T"))
  );
}

#[test]
fn a_refused_parameter_list_is_said_once() {
  let analysis = analyze_text("input X<A = i32, B> { a: A = 1  b: B }\ntype Query { ok: Int }\n");
  assert_eq!(codes(&analysis), [GENERIC_DEFAULT]);
}

/// Each way a default may stand under a type parameter that has no default type: clear of it, or
/// not.
#[test]
fn each_cell() {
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

/// A type under its definition's default type arguments that a limit keeps from being built is said
/// at each default judged there, and at no instantiation.
#[test]
fn a_limit_on_the_default_types_is_said_at_the_default() {
  let text = "input Deep<T = [[i32]]> { x: T = [[1]] }\ntype Query { ok: Int }\n";
  let analysis = analyze_with_opts(
    text,
    &Limits::new().with_max_substitutions(1),
    &Options::new(),
  );
  assert_eq!(
    places(&analysis),
    [(
      LIMIT,
      after(schema_file(&analysis), text, "x: T = ", "[[1]]")
    )]
  );
}

// ---------------------------------------------------------------------------------------------
// What is written, by whom, and said how often
// ---------------------------------------------------------------------------------------------

/// The type of the field `field_name` of `type_name`, with whether it has a default.
fn field_has_default(analysis: &Analysis, type_name: &str, field_name: &str) -> bool {
  let model = analysis.model();
  model
    .ty(field_ty(model, type_name, field_name))
    .has_default()
}

#[test]
fn an_ascribed_operand_is_paid_once() {
  let analysis =
    analyze_text("input I { x: i32 = const { i32(1) + 2 } }\ntype Query { f(a: I = {}): i32 }\n");
  assert!(analysis.is_ok(), "{:?}", analysis.diagnostics());
}

#[test]
fn a_directives_default_under_a_generic_host() {
  let text = |argument: &str| {
    format!(
      "directive @d<T = i32>(a: T = T(1)) on OBJECT\ntype Host<U> @d<U> {{ x: U }}\n\
       type Query {{ h: Host<{argument}> }}\n"
    )
  };
  let analysis = analyze_text(&text("i32"));
  assert!(analysis.is_ok(), "{:?}", analysis.diagnostics());
  let text = text("bool");
  let analysis = analyze_text(&text);
  assert_eq!(
    places(&analysis),
    [(
      INVALID_DEFAULT,
      after(schema_file(&analysis), &text, "h: ", "Host<bool>")
    )]
  );
}

#[test]
fn an_order_of_fields_turns_no_answer() {
  for fields in [
    "a: Outer = {}  b: I = Nest<i32> {}",
    "b: I = Nest<i32> {}  a: Outer = {}",
  ] {
    let analysis = analyze_text(&format!(
      "interface I {{ n: i32! }}\ntype Nest<T> implements I {{ n: i32!  deeper: Nest<[T]> }}\n\
       type Wrap<T> {{ x: Nest<T>! }}\ntype Outer {{ w: Wrap<i32>! }}\ntype Query {{ {fields} }}\n"
    ));
    assert!(analysis.is_ok(), "{fields}: {:?}", analysis.diagnostics());
    assert!(field_has_default(&analysis, "Outer", "w"), "{fields}");
  }
}

#[test]
fn a_name_kept_as_written_is_written() {
  for fields in [
    "a: Outer = {}  b: G<i32>! = {}",
    "b: G<i32>! = {}  a: Outer = {}",
  ] {
    let analysis = analyze_text(&format!(
      "interface I<X> {{ n: i32! }}\n\
       type Nest<T = i32> implements I<i32> {{ n: i32!  deeper: Nest<[T]> }}\n\
       type Wrap<T> {{ x: Nest<T>! }}\ntype Outer {{ w: Wrap<i32>! }}\n\
       type G<T = i32> {{ i: I<T>! = Nest }}\ntype Query {{ {fields} }}\n"
    ));
    assert!(analysis.is_ok(), "{fields}: {:?}", analysis.diagnostics());
  }
}

#[test]
fn a_name_that_cannot_be_filled_is_said_at_the_name() {
  let text = "interface I<X> { n: Int }\ntype Impl<U> implements I<i32> { n: Int }\n\
              type G<T = i32> { i: I<T> = Impl }\ntype Query { g: G<i32>  h: G<i32> }\n";
  let analysis = analyze_text(text);
  assert_eq!(
    places(&analysis),
    [(
      GENERIC_ARITY,
      after(schema_file(&analysis), text, "I<T> = ", "Impl")
    )]
  );
}

#[test]
fn an_instantiation_only_a_name_writes_is_judged() {
  let text = "interface I { n: i32 }\ntype Pair<A> { a: A }\n\
              type Nest<T = string> implements I { n: i32  p: Pair<T> = Pair<i32> { a: 1 } }\n\
              type Query { i: I = Nest }\n";
  let analysis = analyze_text(text);
  let schema = schema_file(&analysis);
  assert_eq!(
    places(&analysis),
    [(INVALID_DEFAULT, after(schema, text, "i: I = ", "Nest"))]
  );
  let diag = reported(&analysis)[0];
  assert!(
    (0..diag.labels())
      .filter_map(|index: usize| diag.label(index))
      .any(|label| label.location() == after(schema, text, "Pair<T> = ", "Pair<i32> { a: 1 }")),
    "{diag:?}"
  );
}

#[test]
fn a_name_only_a_derived_check_reads_is_judged() {
  let text = |argument: &str| {
    format!(
      "interface I {{ n: i32 }}\ntype Pair<A> {{ a: A }}\n\
       type Nest<T = string> implements I {{ n: i32  p: Pair<T> = Pair<i32> {{ a: 1 }} }}\n\
       enum E {{ Nest }}\ntype G<V = E> {{ v: V = Nest }}\ntype H<W> {{ g: G<W> }}\n\
       type Query {{ h: H<{argument}> }}\n"
    )
  };
  let named = text("I");
  let analysis = analyze_text(&named);
  assert_eq!(
    places(&analysis),
    [(
      INVALID_DEFAULT,
      after(schema_file(&analysis), &named, "v: V = ", "Nest")
    )]
  );
  let analysis = analyze_text(&text("E"));
  assert!(analysis.is_ok(), "{:?}", analysis.diagnostics());
}

/// The interface and the box that the programs of paths share: `Box<string>` holds a `1` that does
/// not fit.
const BOXED: &str = "interface I<X> { n: i32 }\ntype Box<A = i32> { v: A = 1 }\n";

#[test]
fn a_name_that_nobody_reads_is_not_judged() {
  for (kept, query) in [
    ("type Mid<V> { i: I<V> = Nest }\n", "b: Box<i32>"),
    (
      "enum Color { Nest }\ntype G<V = Color> { c: V = Nest }\n",
      "b: Box<i32>  g: G<Color>",
    ),
  ] {
    let analysis = analyze_text(&format!(
      "{BOXED}interface J<X> {{ n: i32 }}\n\
       type Leaf<T = string> implements J<T> {{ n: i32  b: Box<T> }}\n\
       type Nest<T = string> implements I<T> {{ n: i32  j: J<T> = Leaf }}\n\
       {kept}type Query {{ {query} }}\n"
    ));
    assert!(analysis.is_ok(), "{kept}: {:?}", analysis.diagnostics());
  }
}

#[test]
fn a_name_is_judged_whoever_reads_it_first() {
  for nest in [
    // What a default fills derives the failure.
    "type Nest<T = string, U = Box<T>> implements I<T> { n: i32  u: U }\n\
     type Top<W> { m: Mid<W> }\n",
    // The definition grows.
    "type Nest<T = string> implements I<T> { n: i32  next: Nest<[T]>  b: Box<T> }\n\
     type Top<W> { m: Mid<W> }\n",
    // Another instantiation derives what the path writes.
    "type Nest<T = string> implements I<T> { n: i32  b: Box<T> }\n\
     type Uses<W> { x: Nest<W> }\ntype Top<W> { m: Mid<W>  u: Uses<W> }\n",
  ] {
    // Read first by the check of a derived instantiation, and by that of a written one.
    for query in ["t: Top<string>", "t: Top<string>  m: Mid<string>"] {
      let text =
        format!("{BOXED}{nest}type Mid<V> {{ i: I<V> = Nest }}\ntype Query {{ {query} }}\n");
      let analysis = analyze_text(&text);
      assert_eq!(
        places(&analysis),
        [(
          INVALID_DEFAULT,
          after(schema_file(&analysis), &text, "i: I<V> = ", "Nest")
        )],
        "{text}"
      );
    }
  }
}

#[test]
fn a_name_of_an_alias_makes_what_the_alias_writes() {
  let text = format!(
    "{BOXED}type Nest<T> implements I<string> {{ n: i32  u: T }}\n\
     type N<X = string> = Nest<Box<X>>\n\
     type Query {{ i: I<string> = N  again: I<string> = N }}\n"
  );
  let analysis = analyze_text(&text);
  let schema = schema_file(&analysis);
  assert_eq!(
    places(&analysis),
    [
      (
        INVALID_DEFAULT,
        after(schema, &text, "i: I<string> = ", "N")
      ),
      (
        INVALID_DEFAULT,
        after(schema, &text, "again: I<string> = ", "N")
      ),
    ]
  );
}

/// A type written before a value is judged once, where it is written, in every place a value may
/// stand, and nothing is said beside it.
#[test]
fn every_head_is_judged_where_it_stands() {
  for (ty, program) in [
    ("S", "scalar S = Bad<[i32]>(1)\ntype Query { ok: Int }\n"),
    (
      "E",
      "enum E { A } = Bad<[i32]>(A)\ntype Query { ok: Int }\n",
    ),
    (
      "I",
      "interface I { n: Int } = Bad<[i32]>(Obj)\ntype Obj implements I { n: Int }\n\
       type Query { ok: Int }\n",
    ),
    (
      "Obj",
      "interface I { n: Int } = const { Bad<[i32]> { n: 1 } }\ntype Obj implements I { n: Int }\n\
       type Query { ok: Int }\n",
    ),
    (
      "Obj",
      "type Obj { n: Int }\ntype Query { o: Obj = Bad<[i32]> { n: 1 } }\n",
    ),
    (
      "In",
      "input In { n: Int }\ntype Query { f(a: In = Bad<[i32]> { n: 1 }): Int }\n",
    ),
    (
      "i32",
      "const K: i32 = Bad<[i32]>(1)\ntype Query { ok: Int }\n",
    ),
    (
      "i32",
      "input In { n: i32 = Bad<[i32]>(1) }\ntype Query { ok: Int }\n",
    ),
    (
      "i32",
      "input G<T = i32> { v: T = Bad<[i32]>(1) }\ntype Query { f(g: G<i32>): Int }\n",
    ),
    (
      "i32",
      "directive @d(x: i32) on OBJECT\ntype Query @d(x: Bad<[i32]>(1)) { ok: Int }\n",
    ),
    (
      "i32",
      "directive @d(x: i32 = Bad<[i32]>(1)) on OBJECT\ntype Query { ok: Int }\n",
    ),
    (
      "i32",
      "type Query { ok: Int }\nschema @d(x: Bad<[i32]>(1)) { query: Query }\n\
       directive @d(x: i32) on SCHEMA\n",
    ),
    (
      "i32",
      "type Query { xs: [i32] = const { [1, 1 + Bad<[i32]>(1)] } }\n",
    ),
    ("u8", "type Query { b: bytes = [Bad<[i32]>(1)] }\n"),
  ] {
    let text = format!("type Bad<X> = {ty} where X: MapKey\n{program}");
    let analysis = analyze_text(&text);
    assert_eq!(
      places(&analysis),
      [(
        UNSATISFIED_BOUND,
        after(schema_file(&analysis), &text, "", "Bad<[i32]>")
      )],
      "{text}"
    );
  }
}

#[test]
fn a_name_under_a_parameter_is_asked_in_silence() {
  let analysis = analyze_text(
    "enum Color { RED GREEN }\nconst TEN: i32 = 10\n\
     type G<T = Color, U = i32> { v: T = GREEN  w: U = TEN }\ntype Query { g: G<Color, i32> }\n",
  );
  assert!(analysis.is_ok(), "{:?}", analysis.diagnostics());
}

#[test]
fn a_missing_name_is_said_once() {
  for (text, before, name) in [
    (
      "interface I<X> { n: i32 }\ntype G<T = i32> { i: I<T> = Missing }\n\
       type Query { g: G<i32>  h: G<i32> }\n",
      "I<T> = ",
      "Missing",
    ),
    (
      "interface I { n: i32 }\ntype Query { i: I = Impll }\n",
      "i: I = ",
      "Impll",
    ),
  ] {
    let analysis = analyze_text(text);
    assert_eq!(
      places(&analysis),
      [(
        UNDEFINED_TYPE,
        after(schema_file(&analysis), text, before, name)
      )],
      "{text}"
    );
  }
}

#[test]
fn a_constant_against_an_interface_does_not_fit() {
  let analysis =
    analyze_text("const K: Int = 1\ninterface I { n: i32 }\ntype Query { i: I = K }\n");
  assert_eq!(codes(&analysis), [INVALID_DEFAULT]);
}

#[test]
fn a_head_that_names_nothing_is_said_once() {
  let text = "scalar Url\ninput G<T = Url> { u: T = Missing(\"x\") }\n\
              type Query { f(g: G<Url>): Int }\n";
  let analysis = analyze_text(text);
  assert_eq!(
    places(&analysis),
    [(
      UNDEFINED_TYPE,
      after(schema_file(&analysis), text, "u: T = ", "Missing")
    )]
  );
}

#[test]
fn a_head_in_a_kept_literal_is_said_once() {
  let text = "scalar Json\ninput I { j: Json = { a: Missing(1) } }\ntype Query { ok: Int }\n";
  let analysis = analyze_text(text);
  assert_eq!(
    places(&analysis),
    [(
      UNDEFINED_TYPE,
      after(schema_file(&analysis), text, "a: ", "Missing")
    )]
  );
  let help = reported(&analysis)[0].help().expect("help");
  assert!(help.contains("const {"), "{help}");
}

#[test]
fn a_help_reads_no_more_than_its_cap() {
  let work = |n: usize| {
    let mut text = String::from("type Leaf { w: Wide! }\ntype Wide {\n");
    for i in 0..4096 {
      let _ = writeln!(text, "  w{i}: Int");
    }
    text.push_str("  id: id!\n}\ntype Query {\n");
    for i in 0..n {
      let _ = writeln!(text, "  f{i}: Leaf! = {{}}");
    }
    text.push_str("}\n");
    let analysis = analyze_free(&text);
    assert_eq!(codes(&analysis), vec![MISSING_DEFAULT; n]);
    test_support::work(&analysis)
  };
  let (one, many) = (work(1), work(64));
  assert!(
    many.saturating_sub(one) <= 63 * 2_200,
    "{one} turns for one report, and {many} for 64"
  );
}

#[test]
fn an_instantiation_reads_its_own_default() {
  for fields in [
    "a: G<i32>! = {}  h: Holder! = {}",
    "h: Holder! = {}  a: G<i32>! = {}",
  ] {
    let text = format!(
      "interface I {{ x: i32 }}\ntype Impl<U> implements I {{ x: i32  v: U! }}\n\
       type G<T = i32> {{ i: I! = Impl<T> {{}} }}\ntype Holder {{ g: G<id>! }}\n\
       type Query {{ {fields} }}\n"
    );
    let analysis = analyze_text(&text);
    let schema = schema_file(&analysis);
    assert_eq!(
      places(&analysis),
      [
        (MISSING_DEFAULT, after(schema, &text, "g: ", "G<id>!")),
        (MISSING_DEFAULT, after(schema, &text, "h: Holder! = ", "{}")),
      ],
      "{text}"
    );
    assert!(field_has_default(&analysis, "Query", "a"), "{text}");
    assert!(!field_has_default(&analysis, "Holder", "g"), "{text}");
    assert!(!field_has_default(&analysis, "Query", "h"), "{text}");
  }
}

#[test]
fn a_rule_says_it_alone() {
  let analysis = analyze_text(
    "interface I { x: Int }\ntype Impl implements I { x: Int }\n\
     type Query { f(a: I = Impl { x: 1 }): Int }\n",
  );
  assert_eq!(codes(&analysis), [ARGUMENT_NOT_INPUT]);
}

#[test]
fn a_null_under_a_non_null_head() {
  let analysis = analyze_text(
    "type N = i32!\ninput I { x: i32 }\ntype Query { f(a: I = { x: N(null) }): Int }\n",
  );
  assert_eq!(codes(&analysis), [INVALID_DEFAULT]);
}

#[test]
fn a_default_that_grows_through_a_default() {
  let text = "interface I { n: i32 }\n\
              type A<T = i32> implements I { n: i32  child: I = A<[T]> {} }\n\
              type Query { a: A<i32> }\n";
  let analysis = analyze_text(text);
  assert_eq!(
    places(&analysis),
    [(
      MISSING_DEFAULT,
      after(schema_file(&analysis), text, "child: I = ", "A<[T]> {}")
    )]
  );
  let help = reported(&analysis)[0].help().expect("help");
  assert!(help.contains("growing definition `A`"), "{help}");
  let model = analysis.model();
  let def = model
    .lookup(Namespace::Type, "^::app::A")
    .expect("the type `A`");
  assert!(model.def(def).grows());
}

#[test]
fn a_plain_string_is_read_once() {
  linear(|n: usize| {
    let long = "a".repeat(n);
    let mut text = format!(
      "input Pair {{ b: bytes  h: i32 }}\n\
       input G<T = S0> {{ p: Pair = {{ b: \"{long}\", h: T(1) }} }}\n"
    );
    for i in 0..n {
      let _ = writeln!(text, "scalar S{i}");
    }
    text.push_str("type Query {\n");
    for i in 0..n {
      let _ = writeln!(text, "  f{i}(g: G<S{i}>): Int");
    }
    text.push_str("}\n");
    text
  });
}

#[test]
fn a_directive_that_is_not_instantiated_keeps_its_default() {
  for argument in [
    "a: i32 = T(1)",
    "a: bytes = [T(1)]",
    "a: i32 = const { T(1) + 1 }",
  ] {
    let text = format!("directive @d<T>({argument}) on OBJECT\ntype Query @d {{ ok: Int }}\n");
    let analysis = analyze_text(&text);
    assert_eq!(codes(&analysis), [PARAMETER_TYPED, GENERIC_ARITY], "{text}");
  }
}

#[test]
fn a_limit_on_a_lone_value_decides_nothing_else() {
  // `A` grows, so whether it has a default turns on whether `A<i32>` is written. Each program's
  // literals take the whole of `Limits::max_values`, so the row under `xs`'s default is one too
  // many.
  for (ty, value, literals) in [("[I]", "A", 3), ("J", "B { i: A }", 4)] {
    let text = format!(
      "interface I {{ n: i32 }}\n\
       type A<X = i32> implements I {{ n: i32 = 0  more: A<[X]> }}\n\
       interface J {{ i: I }}\ntype B implements J {{ i: I }}\n\
       type Q {{ xs: {ty} = {value} }}\ntype R {{ q: Q! }}\ntype S {{ r: R! = {{}} }}\n\
       type Query {{ s: S }}\n"
    );
    let free = analyze_text(&text);
    assert!(free.is_ok(), "{value}: {:?}", free.diagnostics());
    let analysis = analyze_with_opts(
      &text,
      &Limits::new().with_max_values(literals),
      &Options::new(),
    );
    assert_eq!(
      places(&analysis),
      [(
        LIMIT,
        after(
          schema_file(&analysis),
          &text,
          &format!("xs: {ty} = "),
          value
        )
      )],
      "{value}"
    );
  }
}

#[test]
fn a_custom_scalar_keeps_the_object_without_its_type() {
  let analysis = analyze_text(
    "scalar Json\ninput P {\n  j: Json = Json { a: 1 }\n  k: Json = Json({ a: 1 })\n  \
     l: Json = Json # { a comment\n    { a: 1 }\n}\ntype Query { f(p: P = {}): Int }\n",
  );
  assert!(analysis.is_ok(), "{:?}", analysis.diagnostics());
  let model = analysis.model();
  let text = |value: ValueId| match model.value(value).kind() {
    ValueKind::Literal(literal) => literal.text().to_string(),
    other => panic!("no literal: {other:?}"),
  };
  let def = model
    .lookup(Namespace::Type, "^::app::P")
    .expect("the input object `P`");
  for field in model.def(def).input_fields() {
    let value = model.member(field).default().expect("a default");
    assert_eq!(text(value), "{ a: 1 }");
    assert!(model.value(value).typed().is_some());
  }
  let argument = model
    .member(field_of(model, "Query", "f"))
    .arguments()
    .into_iter()
    .next()
    .expect("the argument `p`");
  let filled = model.member(argument).default().expect("its default");
  let ValueKind::Object(entries) = model.value(filled).kind() else {
    panic!("no object");
  };
  assert_eq!(entries.len(), 3);
  for entry in entries {
    assert_eq!(text(entry.value()), "{ a: 1 }");
  }
}

#[test]
fn a_name_under_a_parameter_is_refused_where_it_is_instantiated() {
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

#[test]
fn a_list_around_a_lone_value_has_no_head() {
  for (ty, lists) in [("[u8]", 1), ("[[u8]]", 2)] {
    let text =
      |value: &str| format!("input I {{ xs: {ty} = {value} }}\ntype Query {{ f(i: I): Int }}\n");
    let analysis = analyze_text(&text("u8(1)"));
    assert!(analysis.is_ok(), "{ty}: {:?}", analysis.diagnostics());
    let model = analysis.model();
    let def = model
      .lookup(Namespace::Type, "^::app::I")
      .expect("the input object `I`");
    let xs = model
      .def(def)
      .input_fields()
      .into_iter()
      .next()
      .expect("`xs`");
    let mut value = model.member(xs).default().expect("`xs`'s default");
    for _ in 0..lists {
      assert!(model.value(value).typed().is_none(), "{ty}");
      let ValueKind::List(&[held]) = model.value(value).kind() else {
        panic!("{ty}: a list of one value");
      };
      value = held;
    }
    assert!(model.value(value).typed().is_some(), "{ty}");
    // The type is written once, and is one occurrence.
    let plain = analyze_text(&text("1"));
    assert_eq!(
      test_support::counts(model).type_exprs,
      test_support::counts(plain.model()).type_exprs + 1,
      "{ty}"
    );
  }
}

#[test]
fn a_copy_has_no_head() {
  let analysis = analyze_text("input P { u: u16 = u16(3) }\ntype Query { f(a: P = {}): i32 }\n");
  assert!(analysis.is_ok(), "{:?}", analysis.diagnostics());
  let model = analysis.model();
  let of = |name: &str| {
    let def = model
      .lookup(Namespace::Type, format!("^::app::{name}"))
      .expect("a type");
    let definition = model.def(def);
    let fields = if definition.kind() == DefKind::InputObject {
      definition.input_fields()
    } else {
      definition.fields()
    };
    fields.into_iter().next().expect("a field")
  };
  let own = model.member(of("P")).default().expect("`P.u`'s default");
  assert!(model.value(own).typed().is_some());
  let argument = model
    .member(of("Query"))
    .arguments()
    .into_iter()
    .next()
    .expect("the argument `a`");
  let written = model.member(argument).default().expect("its default");
  let ValueKind::Object(entries) = model.value(written).kind() else {
    panic!("no object");
  };
  let copy = model.value(entries[0].value());
  assert!(copy.typed().is_none());
  assert_eq!(copy.kind(), model.value(own).kind());
}

/// Whether a value fits where each of the four walks reads it.
#[test]
fn four_doors() {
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

/// A list a type is written for is read there, though a list of it is expected: what its object
/// leaves out is asked for as if the type were not written.
#[test]
fn a_list_in_a_lone_value_leaves_out_what_its_object_does() {
  for (field, given) in [("i32!", true), ("id!", false)] {
    for value in ["{}", "Items({})", "Item {}"] {
      let analysis = analyze_text(&format!(
        "type Items = [Item]\ntype Item {{ x: {field} }}\n\
         type Holder {{ items: [[Item]] = {value} }}\ntype Query {{ h: Holder! }}\n"
      ));
      let model = analysis.model();
      assert_eq!(
        model.ty(field_ty(model, "Query", "h")).has_default(),
        given,
        "{field}, {value}: {:?}",
        analysis.diagnostics()
      );
    }
  }
}

#[test]
fn a_type_that_a_value_writes_is_reached_before_what_it_holds() {
  struct Sites {
    seen: Vec<String>,
  }

  impl Visitor for Sites {
    fn type_expr(&mut self, cx: &mut Cx<'_>, ty: TypeExprId) {
      if cx.site() == Some(Site::ValueType) {
        let model = cx.model();
        self.seen.push(spelled(model, model.type_expr(ty).ty()));
      }
    }

    fn value(&mut self, cx: &mut Cx<'_>, id: ValueId) {
      let site = match cx.site() {
        Some(Site::Default) => "default",
        Some(Site::TypeDefault) => "type default",
        _ => "other",
      };
      let kind = match cx.model().value(id).kind() {
        ValueKind::Variant(_) => "variant",
        ValueKind::Object(_) => "object",
        ValueKind::Int(_) => "int",
        _ => "value",
      };
      self.seen.push(format!("{site} {kind}"));
    }
  }

  let analysis = analyze_text(
    "interface I { x: i32 } = const { Impl { x: i32(1) } }\ntype Impl implements I { x: i32 }\n\
     type Query { i: I = I(Impl({ x: 2 })) }\n",
  );
  assert!(analysis.is_ok(), "{:?}", analysis.diagnostics());
  let mut sites = Sites { seen: Vec::new() };
  let _ = visit(&analysis, Packages::Root, &mut sites);
  assert_eq!(
    sites.seen,
    [
      "type default variant",
      "Impl",
      "type default object",
      "type default int",
      "i32",
      "default variant",
      "I",
      "default object",
      "Impl",
      "default int",
    ]
  );
}

#[test]
fn a_type_where_an_application_stands_is_judged_as_its_place_is() {
  let analysis =
    analyze_text("directive @d(x: i32) on OBJECT\ntype Query @d(x: u8(1)) { ok: Int }\n");
  assert_eq!(codes(&analysis), [INVALID_ARGUMENT]);
}

// ---------------------------------------------------------------------------------------------
// Depth, and the two parser layers
// ---------------------------------------------------------------------------------------------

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
  use smear::{analysis::graphqlx::analyze_with, parser::graphqlx::Lossless};

  for text in [
    "type Point { x: i32! = 1 y: i32! }\ntype Query { p: Point! = const { ({ x: 2 }) } }\n",
    "type A { next: A! = {} }\ntype Query { a: A! }\n",
    "type A { next: A! = A {} }\ntype Query { a: A! }\n",
    "enum Color { RED GREEN } = RED\nscalar Duration = 0\ninterface I { x: i32! } = const { A { x: i32(1) } }\ntype A implements I { x: i32! }\ntype Query { c: Color!  i: I! = A  u: u8! = const { u8(1) + u8(2) } }\n",
    "type User { id: id! name: string! }\ntype Box<T = i32> { v: T! = {} }\ntype Query { b: Box<User> }\n",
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
