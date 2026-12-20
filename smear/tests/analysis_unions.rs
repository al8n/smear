//! Unions (§4.7, §4.5, §7.2–§7.3): generalized union members of any type, `union-member-non-null`,
//! `union-cycle`, `mixed-union`, flattened `duplicate-union-member`, `[Z2]` pins, input/output
//! union places (U2, RN3), U3 two-step coercion row by row, `ambiguous-union-value` with tailored
//! hints, nested `VariantValue` (`index()` & `value()`), typed forms & `ID`/`id` (2N2), union
//! defaults (D4), D8 fixed point through union defaults & `Ty::has_default()`, fill-by-position
//! for input objects & OneOf (gate M3), all four union cells of §4.5's D10 exemptions table,
//! union halves of RN6 tests (2M4 `2^53 + 1` against `f32 | u64`, 2M2 block/paren transparency,
//! DC36 `META` in union default, RN2 custom scalar in block, 2N11 `char_from_string`, DC31
//! disagreeing suffixed operands, DC18 shift RHS, `constant-enum-collision`), `max_value_steps`
//! bound on wide unions, 2S4 `2^17` zero-recursion test under a union, and layer agreement.
#![cfg(all(any(feature = "std", feature = "alloc"), feature = "analysis"))]

use smear::{
  analysis::graphqlx::{
    Analysis, DefId, Diagnostic, DiagnosticKind, Layout, Limits, Model, Namespace, Options,
    Package, PackageId, SourceFile, SourceId, Tier, TyId, ValueId, ValueKind, analyze,
  },
  diagnostic::{Diagnose, Location},
  lexer::tokora::SimpleSpan,
};

const NO_QUERY_ROOT: &str = "smear::schema::missing-query-root-operation-type";
const INVALID_DEFAULT: &str = "smear::schema::invalid-default-value";
const INVALID_DIRECTIVE_ARG: &str = "smear::schema::invalid-directive-argument-value";
const DUPLICATE_UNION_MEMBER: &str = "smear::schema::duplicate-union-member";
const ARGUMENT_NOT_INPUT: &str = "smear::schema::argument-type-not-input-type";
const FIELD_NOT_OUTPUT: &str = "smear::schema::field-type-not-output-type";
const MISSING_REQUIRED_INPUT_FIELD: &str = "smear::schema::missing-required-input-object-field";
const INVALID_IFACE_FIELD_TYPE: &str = "smear::schema::invalid-interface-field-type";

const UNION_MEMBER_NON_NULL: &str = DiagnosticKind::UnionMemberNonNull.code().as_str();
const UNION_CYCLE: &str = DiagnosticKind::UnionCycle.code().as_str();
const MIXED_UNION: &str = DiagnosticKind::MixedUnion.code().as_str();
const AMBIGUOUS_UNION: &str = DiagnosticKind::AmbiguousUnionValue.code().as_str();
const MISSING_DEFAULT: &str = DiagnosticKind::MissingDefault.code().as_str();
const PARAMETER_TYPED_DEFAULT: &str = DiagnosticKind::ParameterTypedDefault.code().as_str();
const CONSTANT_ENUM_COLLISION: &str = DiagnosticKind::ConstantEnumCollision.code().as_str();
const INVALID_OPERAND: &str = DiagnosticKind::InvalidOperand.code().as_str();
const INVALID_CONSTANT_VALUE: &str = DiagnosticKind::InvalidConstantValue.code().as_str();
const CONSTANT_CYCLE: &str = DiagnosticKind::ConstantCycle.code().as_str();
const TYPEREF_MISUSE: &str = DiagnosticKind::TypeRefMisuse.code().as_str();
const RESOURCE_LIMIT: &str = DiagnosticKind::ResourceLimit.code().as_str();
const UNDEFINED_UNION_MEMBER: &str = "smear::schema::undefined-union-member";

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

fn lookup_def(model: &Model, name: &str) -> DefId {
  let canonical = format!("^::app::{name}");
  model
    .lookup(Namespace::Type, &canonical)
    .unwrap_or_else(|| panic!("missing type `{canonical}`"))
}

fn def_default_val(model: &Model, name: &str) -> ValueId {
  let def = lookup_def(model, name);
  model
    .def(def)
    .default()
    .unwrap_or_else(|| panic!("missing definition default on `{name}`"))
}

fn field_default_val(model: &Model, type_name: &str, field_name: &str) -> ValueId {
  let def = lookup_def(model, type_name);
  let member = model
    .def(def)
    .fields()
    .into_iter()
    .find(|&m| model.member(m).name() == field_name)
    .unwrap_or_else(|| panic!("missing field `{field_name}` on `{type_name}`"));
  model
    .member(member)
    .default()
    .unwrap_or_else(|| panic!("missing default on `{type_name}.{field_name}`"))
}

fn field_ty(model: &Model, type_name: &str, field_name: &str) -> TyId {
  let def = lookup_def(model, type_name);
  let member = model
    .def(def)
    .fields()
    .into_iter()
    .find(|&m| model.member(m).name() == field_name)
    .unwrap_or_else(|| panic!("missing field `{field_name}` on `{type_name}`"));
  let te = model
    .member(member)
    .ty()
    .unwrap_or_else(|| panic!("missing type on `{type_name}.{field_name}`"));
  model.type_expr(te).ty()
}

fn arg_ty(model: &Model, type_name: &str, field_name: &str, arg_name: &str) -> TyId {
  let def = lookup_def(model, type_name);
  let field = model
    .def(def)
    .fields()
    .into_iter()
    .find(|&m| model.member(m).name() == field_name)
    .unwrap_or_else(|| panic!("missing field `{field_name}` on `{type_name}`"));
  let arg = model
    .member(field)
    .arguments()
    .into_iter()
    .find(|&a| model.member(a).name() == arg_name)
    .unwrap_or_else(|| panic!("missing arg `{arg_name}` on `{type_name}.{field_name}`"));
  let te = model
    .member(arg)
    .ty()
    .unwrap_or_else(|| panic!("missing type on `{type_name}.{field_name}({arg_name})`"));
  model.type_expr(te).ty()
}

fn variant_of(model: &Model, val: ValueId) -> (TyId, Option<u32>, Option<ValueId>) {
  let ValueKind::Variant(var) = model.value(val).kind() else {
    panic!(
      "expected ValueKind::Variant, got {:?}",
      model.value(val).kind()
    );
  };
  (var.member(), var.index(), var.value())
}

// -----------------------------------------------------------------------------------------------
// 1. Part 1: generalized union members, the three refusals, flattening, places (U1, U2, U6, [Z2])
// -----------------------------------------------------------------------------------------------

#[test]
fn part1_generalized_union_members_and_recursive_json() {
  let src = r#"
    union Json = string | f64 | bool | [Json] | HashMap<string, Json>
    enum Color { RED GREEN }
    type AliasStr = string
    union Inner = i32 | Color
    union Outer = Inner | AliasStr

    type Query {
      j: Json
      o: Outer
      accept_json(x: Json): Json
      accept_outer(x: Outer): Outer
    }
  "#;
  let analysis = analyze_text(src);
  assert!(analysis.is_ok(), "{:?}", analysis.diagnostics());
}

#[test]
fn part1_union_member_non_null_direct_alias_generic_and_derived() {
  let src = r#"
    type Req = i32!
    union Direct = i32! | string
    union ViaAlias = Req | string
    union Either<A, B> = A | B
    type Wrap<T> { x: Either<T, string> }

    type Query {
      d: Direct
      a: ViaAlias
      g: Either<i32!, string>
      w: Wrap<i32!>
    }
  "#;
  let analysis = analyze_text(src);
  assert_eq!(
    codes(&analysis),
    [
      UNION_MEMBER_NON_NULL,
      UNION_MEMBER_NON_NULL,
      UNION_MEMBER_NON_NULL,
      UNION_MEMBER_NON_NULL,
    ]
  );

  // Silent beside an unresolved member phase error.
  let beside = "union U = Missing!\ntype Query { u: U }\n";
  let analysis = analyze_text(beside);
  assert_eq!(codes(&analysis), [UNDEFINED_UNION_MEMBER]);
}

#[test]
fn part1_union_cycle_direct_mutual_three_way_and_silent() {
  let src = r#"
    union SelfCyc = SelfCyc | i32
    union M1 = M2 | string
    union M2 = M1
    union C1 = C2
    union C2 = C3
    union C3 = C1 | bool
    type Query { s: SelfCyc  m: M1  c: C1 }
  "#;
  let analysis = analyze_text(src);
  assert_eq!(codes(&analysis), [UNION_CYCLE, UNION_CYCLE, UNION_CYCLE]);

  // Silent when a cycle contains an unresolved member? No, a direct cycle still fires; an
  // unresolved member alone does not produce a spurious cycle.
  let no_cyc = "union U = Missing | i32\ntype Query { u: U }\n";
  let analysis = analyze_text(no_cyc);
  assert_eq!(codes(&analysis), [UNDEFINED_UNION_MEMBER]);
}

#[test]
fn part1_mixed_union_direct_interface_and_nested() {
  let src = r#"
    type User { id: id! }
    interface Node { id: id! }
    input InA { x: i32 }
    union OutU = User
    union InU = InA

    union MixObj = User | InA
    union MixIface = Node | InA
    union MixNested = OutU | InU

    type Query { ok: i32 }
  "#;
  let analysis = analyze_text(src);
  assert_eq!(codes(&analysis), [MIXED_UNION, MIXED_UNION, MIXED_UNION]);
  for diag in reported(&analysis) {
    assert!(diag.labels() >= 1, "expected secondary label: {diag}");
  }

  // Using a mixed union in output or input positions also triggers `MemberTypeKind` per U2.
  let used = r#"
    type User { id: id! }
    input InA { x: i32 }
    union MixObj = User | InA
    type Query { a: MixObj  f(b: MixObj): i32 }
  "#;
  let analysis = analyze_text(used);
  assert_eq!(
    codes(&analysis),
    [MIXED_UNION, FIELD_NOT_OUTPUT, ARGUMENT_NOT_INPUT]
  );

  // Silent beside unresolved member.
  let beside = "type User { id: id! }\nunion U = User | Missing\ntype Query { u: U }\n";
  let analysis = analyze_text(beside);
  assert_eq!(codes(&analysis), [UNDEFINED_UNION_MEMBER]);
}

#[test]
fn part1_flattened_duplicates_and_z2_generic_pins() {
  let src = r#"
    type User { id: id! }
    type Post { title: string! }
    union Inner = User | Post
    union Outer = Inner | User
    union Either<A, B> = A | B

    type Api {
      z2_arg(x: Either<User, Int>): Int
    }

    type Query {
      dup_flat: Outer
      z2_ok: Either<User, Int>
      z2_dup: Either<User, User>
    }
  "#;
  let analysis = analyze_text(src);
  let diags = reported(&analysis);
  assert_eq!(
    codes(&analysis),
    [
      DUPLICATE_UNION_MEMBER,
      ARGUMENT_NOT_INPUT,
      DUPLICATE_UNION_MEMBER,
    ],
    "got: {diags:#?}"
  );
  let schema = schema_file(&analysis);
  assert_eq!(
    diags[1].primary(),
    after(schema, src, "z2_arg(x: Either<", "User"),
  );
}

#[test]
fn part1_places_input_and_output_unions_and_typeref_reachability() {
  let src = r#"
    type User { id: id! }
    input InA { x: i32 }
    input Binding { t: TypeRef! }
    union OutU = User | string
    union InU = InA | string
    union Pure = i32 | string
    union HasRef = Binding | i32
    union DirectRef = TypeRef | i32

    directive @tag(v: Pure) on FIELD_DEFINITION
    const C: Pure = 42

    input Filter {
      ok_in: InU
      ok_pure: Pure
      bad_out: OutU
    }

    type Query {
      ok_out: OutU @tag(v: "hi")
      ok_pure: Pure
      bad_in: InU
      ok_arg(a: InU, b: Pure): Int
      bad_arg(a: OutU): Int
      bad_ref_arg(a: HasRef): Int
    }
  "#;
  let analysis = analyze_text(src);
  let got = codes(&analysis);
  assert_eq!(
    got.iter().filter(|&&c| c == FIELD_NOT_OUTPUT).count(),
    1,
    "got: {got:?}"
  );
  assert_eq!(
    got.iter().filter(|&&c| c == ARGUMENT_NOT_INPUT).count(),
    1,
    "got: {got:?}"
  );
  assert!(
    got.contains(&"smear::schema::input-field-type-not-input-type"),
    "got: {got:?}"
  );
  assert!(
    got.contains(&TYPEREF_MISUSE),
    "expected typeref-misuse through union: {got:?}"
  );
}

// -----------------------------------------------------------------------------------------------
// 2. Part 2: U3 Steps 0 and 1 (null, typed forms, nested Variants, interface members, 2N2, = A)
// -----------------------------------------------------------------------------------------------

#[test]
fn u3_step0_and_step1_typed_forms_nested_variants_interfaces_and_2n2() {
  let src = r#"
    interface Shape { area: i32! }
    type Circle implements Shape { area: i32! = 1  r: i32! = 2 }
    type Square { s: i32! = 3 }
    union Inner = i32 | string
    union Outer = Inner | bool
    union IdOrStr = id | string
    union ShapeOrSq = Shape | Square

    type Query {
      n: Outer = null
      self_null: Outer = Outer(null)
      self_val: Outer = Outer(true)
      sub_union: Outer = Inner(42)
      deep_leaf: Outer = i32(7)
      id_upper: IdOrStr = ID("abc")
      id_lower: IdOrStr = id("xyz")
      iface_obj: ShapeOrSq = Circle { r: 5 }
      iface_call: ShapeOrSq = Circle({ r: 6 })
      iface_bare: ShapeOrSq = Circle
      sq_bare: ShapeOrSq = Square
    }
  "#;
  let analysis = analyze_text(src);
  assert!(analysis.is_ok(), "{:?}", analysis.diagnostics());
  let model = analysis.model();

  // Step 0: null on nullable union.
  assert!(matches!(
    model.value(field_default_val(model, "Query", "n")).kind(),
    ValueKind::Null
  ));
  assert!(matches!(
    model
      .value(field_default_val(model, "Query", "self_null"))
      .kind(),
    ValueKind::Null
  ));

  // Exact self `Outer(true)` -> Variant(bool, index: Some(1), value: Some(Bool(true))).
  let (_, idx, inner) = variant_of(model, field_default_val(model, "Query", "self_val"));
  assert_eq!(idx, Some(1));
  assert!(matches!(
    model.value(inner.unwrap()).kind(),
    ValueKind::Bool(true)
  ));

  // Nested sub-union `Inner(42)` -> Outer Variant(Inner, Some(0)) -> Inner Variant(i32, Some(0)) -> 42.
  let (_, idx1, v1) = variant_of(model, field_default_val(model, "Query", "sub_union"));
  assert_eq!(idx1, Some(0));
  let (_, idx2, v2) = variant_of(model, v1.unwrap());
  assert_eq!(idx2, Some(0));
  assert!(matches!(model.value(v2.unwrap()).kind(), ValueKind::Int(_)));

  // Deep leaf `i32(7)` produces the exact same nested Variant chain!
  let (_, idx1, v1) = variant_of(model, field_default_val(model, "Query", "deep_leaf"));
  assert_eq!(idx1, Some(0));
  let (_, idx2, v2) = variant_of(model, v1.unwrap());
  assert_eq!(idx2, Some(0));
  assert!(matches!(model.value(v2.unwrap()).kind(), ValueKind::Int(_)));

  // 2N2: both `ID("abc")` and `id("xyz")` choose `id` (index 0) against `id | string`.
  for field in ["id_upper", "id_lower"] {
    let (_, idx, v) = variant_of(model, field_default_val(model, "Query", field));
    assert_eq!(idx, Some(0), "{field}");
    assert!(matches!(
      model.value(v.unwrap()).kind(),
      ValueKind::String(_)
    ));
  }

  // Interface member via typed object / typed value / bare path:
  // Outer Variant(Shape, Some(0)) -> Inner Variant(Circle, None) -> Object / None.
  for (field, expect_inner) in [
    ("iface_obj", true),
    ("iface_call", true),
    ("iface_bare", false),
  ] {
    let (_, idx1, v1) = variant_of(model, field_default_val(model, "Query", field));
    assert_eq!(idx1, Some(0), "{field}");
    let (_, idx2, v2) = variant_of(model, v1.unwrap());
    assert_eq!(
      idx2, None,
      "{field} inner interface variant has index() == None"
    );
    assert_eq!(v2.is_some(), expect_inner, "{field}");
  }

  // Bare member path `= Square` -> Variant(Square, Some(1), None) with path preserved.
  let sq_val = field_default_val(model, "Query", "sq_bare");
  let (_, idx, inner) = variant_of(model, sq_val);
  assert_eq!(idx, Some(1));
  assert_eq!(inner, None);
  assert!(model.value(sq_val).path().is_some());
}

#[test]
fn u3_step0_and_step1_refusals_and_ties() {
  let src = r#"
    interface I1 { a: i32! }
    interface I2 { b: i32! }
    type Both implements I1 & I2 { a: i32! = 1  b: i32! = 2 }
    type RED { x: i32! = 1 }
    enum Color { RED GREEN }
    input InA { x: i32 = 1 }
    input InB { y: i32 = 2 }
    union U = i32 | string
    type ReqU = U!
    union AmbIface = I1 | I2
    union TieMemberEnum = RED | Color = RED
    union InU = InA | InB

    type Query {
      non_null_null: U! = null
      member_null: U = i32(null)
      non_null_ascr: U = ReqU(null)
      not_a_member: U = bool(true)
      amb_iface: AmbIface = Both { a: 1 b: 2 }
      tie_in_field: TieMemberEnum = RED
      non_lean_path(a: InU = InA): Int
    }
  "#;
  let analysis = analyze_text(src);
  let diags = reported(&analysis);
  assert_eq!(
    codes(&analysis),
    [
      AMBIGUOUS_UNION, // TieMemberEnum default = RED
      INVALID_DEFAULT, // non_null_null
      INVALID_DEFAULT, // member_null: i32(null)
      INVALID_DEFAULT, // non_null_ascr: U!(null)
      INVALID_DEFAULT, // not_a_member: bool(true)
      AMBIGUOUS_UNION, // amb_iface: Both { ... }
      AMBIGUOUS_UNION, // tie_in_field: RED
      INVALID_DEFAULT, // non_lean_path: a: InU = InA
    ],
    "got: {diags:#?}"
  );
  // Tie hints distinguish definition-level (`const { RED {} }`) from field-level (`RED {}`).
  let h0 = diags[0].help().unwrap_or("");
  assert!(h0.contains("const { RED {} }"), "{h0}");
  assert!(h0.contains("Color::RED"), "{h0}");
  let h6 = diags[6].help().unwrap_or("");
  assert!(h6.contains("RED {}"), "{h6}");
  // Non-member refusal lists union members in help.
  let h4 = diags[4].help().unwrap_or("");
  assert!(h4.contains("`i32`, `string`"), "{h4}");
  // Non-leaning bare member path help (§4.5:797).
  let h7 = diags[7].help().unwrap_or("");
  assert!(h7.contains("InA { … }") || h7.contains("InA(…)"), "{h7}");
}

// -----------------------------------------------------------------------------------------------
// 3. Part 2: U3 Step 2 (exact table row by row) and Step 3 (coercion table row by row)
// -----------------------------------------------------------------------------------------------

#[test]
fn u3_step2_exact_matches_row_by_row() {
  let src = r#"
    enum Color { RED GREEN }
    enum Traffic { RED YELLOW }
    type Paint = Color
    input InA { x: i32 = 1 }
    input InB { y: i32 = 2 }
    type ObjA { a: i32! = 1 }

    union Ints = u8 | u16
    union IntNz = u8 | NonZero<u8>
    union Floats = f32 | f64
    union Scalars = char | bool | string | bytes | id | i32
    union Enums = Color | Traffic | i32
    union Lists = [u8] | [u16]
    union Sets = HashSet<u8> | HashSet<string>
    union Maps = HashMap<string, u8> | HashMap<string, bool>
    union SingleObj = ObjA | i32
    union SingleIn = InA | i32

    const C_U8: u8 = 7
    const C_INTS: Ints = 9u16

    type Query {
      s_int: Ints = 1u8
      s_int_nz: IntNz = 1u8
      s_flt: Floats = 1.5f32
      s_char: Scalars = 'a'
      s_bytes: Scalars = const { b"ab" }
      s_id: Scalars = const { i"7" }
      s_bool: Scalars = true
      s_str: Scalars = "hi"
      s_const: Ints = C_U8
      s_same_union_const: Ints = C_INTS
      s_enum_bare: Enums = GREEN
      s_enum_qual: Enums = Color::RED
      s_enum_alias: Enums = Paint::RED
      s_list: Lists = [1u8, 2u8]
      s_set: Sets = set!{ 1u8 }
      s_map: Maps = map!{ "k" => 1u8 }
      s_obj: SingleObj = { a: 2 }
      s_in(a: SingleIn = { x: 3 }): Int
      # 2M2: block and parenthesis transparency
      s_blk: Ints = const { 1u8 }
      s_paren: Ints = const { (1u8) }
      s_obj_blk: SingleObj = const { ({ a: 4 }) }
    }
  "#;
  let analysis = analyze_text(src);
  assert!(analysis.is_ok(), "{:?}", analysis.diagnostics());
  let model = analysis.model();

  assert_eq!(
    variant_of(model, field_default_val(model, "Query", "s_int")).1,
    Some(0)
  );
  assert_eq!(
    variant_of(model, field_default_val(model, "Query", "s_int_nz")).1,
    Some(0)
  );
  assert_eq!(
    variant_of(model, field_default_val(model, "Query", "s_flt")).1,
    Some(0)
  );
  assert_eq!(
    variant_of(model, field_default_val(model, "Query", "s_char")).1,
    Some(0)
  );
  assert_eq!(
    variant_of(model, field_default_val(model, "Query", "s_bytes")).1,
    Some(3)
  );
  assert_eq!(
    variant_of(model, field_default_val(model, "Query", "s_id")).1,
    Some(4)
  );
  assert_eq!(
    variant_of(model, field_default_val(model, "Query", "s_bool")).1,
    Some(1)
  );
  assert_eq!(
    variant_of(model, field_default_val(model, "Query", "s_str")).1,
    Some(2)
  );
  assert_eq!(
    variant_of(model, field_default_val(model, "Query", "s_const")).1,
    Some(0)
  );
  assert_eq!(
    variant_of(
      model,
      field_default_val(model, "Query", "s_same_union_const")
    )
    .1,
    Some(1)
  );
  assert_eq!(
    variant_of(model, field_default_val(model, "Query", "s_enum_bare")).1,
    Some(0)
  );
  assert_eq!(
    variant_of(model, field_default_val(model, "Query", "s_enum_qual")).1,
    Some(0)
  );
  assert_eq!(
    variant_of(model, field_default_val(model, "Query", "s_enum_alias")).1,
    Some(0)
  );
  assert_eq!(
    variant_of(model, field_default_val(model, "Query", "s_list")).1,
    Some(0)
  );
  assert_eq!(
    variant_of(model, field_default_val(model, "Query", "s_set")).1,
    Some(0)
  );
  assert_eq!(
    variant_of(model, field_default_val(model, "Query", "s_map")).1,
    Some(0)
  );
  assert_eq!(
    variant_of(model, field_default_val(model, "Query", "s_obj")).1,
    Some(0)
  );
  assert_eq!(
    variant_of(model, field_default_val(model, "Query", "s_blk")).1,
    Some(0)
  );
  assert_eq!(
    variant_of(model, field_default_val(model, "Query", "s_paren")).1,
    Some(0)
  );
  assert_eq!(
    variant_of(model, field_default_val(model, "Query", "s_obj_blk")).1,
    Some(0)
  );
}

#[test]
fn u3_step2_ties_no_range_or_field_name_disambiguation_and_no_lone_list() {
  let src = r#"
    enum E1 { SHARED }
    enum E2 { SHARED }
    input InA { only_a: i32 = 1 }
    input InB { only_b: i32 = 2 }
    union Ints = u8 | u16
    union Floats = f32 | f64
    union Enums = E1 | E2
    union Objs = InA | InB
    union Lists = [i32] | [string]
    union ListOrStr = [i32] | string

    type Query {
      # 300 overflows u8, yet still ties u8 | u16 (no numeric range disambiguation)
      tie_int: Ints = 300
      tie_expr: Ints = const { 200 + 100 }
      tie_flt: Floats = 1.5
      tie_enum: Enums = SHARED
      # field name `only_a` does NOT disambiguate InA | InB
      tie_obj(a: Objs = { only_a: 1 }): Int
      tie_list: Lists = []
      # U1: lone value never wraps into a list inside a union
      no_lone: ListOrStr = 42
    }
  "#;
  let analysis = analyze_text(src);
  let diags = reported(&analysis);
  assert_eq!(
    codes(&analysis),
    [
      AMBIGUOUS_UNION, // tie_int
      AMBIGUOUS_UNION, // tie_expr
      AMBIGUOUS_UNION, // tie_flt
      AMBIGUOUS_UNION, // tie_enum
      AMBIGUOUS_UNION, // tie_obj
      AMBIGUOUS_UNION, // tie_list
      INVALID_DEFAULT, // no_lone
    ],
    "got: {diags:#?}"
  );
  assert!(
    diags[0].help().unwrap_or("").contains("suffix"),
    "{:?}",
    diags[0].help()
  );
  assert!(
    diags[3].help().unwrap_or("").contains("E1::SHARED"),
    "{:?}",
    diags[3].help()
  );
  assert!(
    diags[4].help().unwrap_or("").contains("InA"),
    "{:?}",
    diags[4].help()
  );
  assert!(
    diags[5].help().unwrap_or("").contains("alias"),
    "{:?}",
    diags[5].help()
  );
}

#[test]
fn u3_operators_rn7_dc18_dc31_and_constant_operand_category() {
  let src = r#"
    const K: u8 = 1
    union Ints = u8 | u16
    union IntOrStr = i32 | string
    union BoolOrInt = bool | u8
    union ShU = u8 | u32
    union ShTie = i32 | u32
    union ListInts = [u8] | [u16]

    type Query {
      ok_unsuff: IntOrStr = const { 1 + 2 }
      ok_bool: BoolOrInt = const { !true }
      ok_int_not: BoolOrInt = const { !0 }
      ok_suff: Ints = const { 1u8 + 2 }
      # DC18: shift RHS `3u32` does not type the outer expression or conflict with `1u8`
      ok_shl: ShU = const { 1u8 << 3u32 }
      tie_shl: ShTie = const { 1 << 3u32 }
      # Constant operand contributes category only (no member selection)
      tie_const_op: Ints = const { K + 2 }
      # DC31: disagreeing suffixed operands -> invalid-operand at `2u16`, NOT a tie!
      bad_dc31: Ints = const { 1u8 + 2u16 }
      # RN7: operator expression inside an aggregate element
      ok_list_expr: ListInts = const { [1u8 + 2] }
    }
  "#;
  let analysis = analyze_text(src);
  let schema = schema_file(&analysis);
  let diags = reported(&analysis);
  assert_eq!(
    codes(&analysis),
    [
      AMBIGUOUS_UNION, // tie_shl
      AMBIGUOUS_UNION, // tie_const_op
      INVALID_OPERAND, // bad_dc31
    ],
    "got: {diags:#?}"
  );
  assert_eq!(
    diags[2].primary(),
    after(schema, src, "1u8 + ", "2u16"),
    "DC31 primary span must point at second disagreeing operand"
  );
}

#[test]
fn u3_step3_coercions_2n11_rn2_dc36_and_2m4() {
  let src = r#"
    scalar Url
    scalar Json
    const HOME: Url = "https://example.com"
    const META: Json = { a: 1 }
    const BIG: u128 = 9007199254740993

    type A { meta: Json }
    type B { n: i32 }

    union FltOrStr = f64 | string
    union IdOrStr = id | string
    union IdOrBool = id | bool
    union BytesOrBool = bytes | bool
    union IdOrBytes = id | bytes
    union CharOrId = char | id
    union UrlOrInt = Url | i32
    union JsonOrInt = Json | i32
    union NumBig = f32 | u64
    union ListCoerce = [f64] | [string]
    union Dc36 = A | B = const { A { meta: META } }

    type Query {
      c_int_flt: FltOrStr = 42
      c_int_id: IdOrStr = 42
      c_str_id: IdOrBool = "abc"
      c_str_bytes: BytesOrBool = "abc"
      c_char_id: CharOrId = "a"
      c_url_out: UrlOrInt = "https://example.com"
      c_url_const_blk: UrlOrInt = const { HOME }
      c_url_typed_const_blk: UrlOrInt = const { Url(HOME) }
      c_json_out: JsonOrInt = { x: 1 }
      c_list: ListCoerce = [1, 2]
      c_big: NumBig = BIG
      c_dc36: Dc36!
    }
  "#;

  // Test with BOTH `char_from_string` / `rounded_float_constants` off AND on (2N11, 2M4).
  for flag in [false, true] {
    let opts = Options::new()
      .with_char_from_string(flag)
      .with_rounded_float_constants(flag);
    let analysis = analyze_with_opts(src, &Limits::new(), &opts);
    assert!(
      analysis.is_ok(),
      "flag={flag}: {:?}",
      analysis.diagnostics()
    );
    let model = analysis.model();
    assert_eq!(
      variant_of(model, field_default_val(model, "Query", "c_int_flt")).1,
      Some(0)
    );
    assert_eq!(
      variant_of(model, field_default_val(model, "Query", "c_int_id")).1,
      Some(0)
    );
    assert_eq!(
      variant_of(model, field_default_val(model, "Query", "c_str_id")).1,
      Some(0)
    );
    assert_eq!(
      variant_of(model, field_default_val(model, "Query", "c_str_bytes")).1,
      Some(0)
    );
    // 2N11: `"a"` against `char | id` chooses `id` (index 1) both ways.
    assert_eq!(
      variant_of(model, field_default_val(model, "Query", "c_char_id")).1,
      Some(1)
    );
    assert_eq!(
      variant_of(model, field_default_val(model, "Query", "c_url_out")).1,
      Some(0)
    );
    assert_eq!(
      variant_of(model, field_default_val(model, "Query", "c_url_const_blk")).1,
      Some(0)
    );
    assert_eq!(
      variant_of(
        model,
        field_default_val(model, "Query", "c_url_typed_const_blk")
      )
      .1,
      Some(0)
    );
    assert_eq!(
      variant_of(model, field_default_val(model, "Query", "c_json_out")).1,
      Some(0)
    );
    assert_eq!(
      variant_of(model, field_default_val(model, "Query", "c_list")).1,
      Some(0)
    );
    // 2M4: `2^53 + 1` against `f32 | u64` chooses `u64` (index 1) both ways.
    assert_eq!(
      variant_of(model, field_default_val(model, "Query", "c_big")).1,
      Some(1)
    );
  }

  // RN2: inside a block, a literal never fits a custom scalar member (site refusal, NOT
  // choosing `Url` and then `invalid-operand`). Also `id | bytes` tie hints outside vs in block.
  let rn2_and_ties = r#"
    scalar Url
    union UrlOrInt = Url | i32
    union IdOrBytes = id | bytes
    type Query {
      rn2_lit_blk: UrlOrInt = const { "https://example.com" }
      rn2_typed_lit_blk: UrlOrInt = const { Url("https://example.com") }
      tie_id_bytes_out: IdOrBytes = "abc"
      tie_id_bytes_blk: IdOrBytes = const { "abc" }
    }
  "#;
  let analysis = analyze_text(rn2_and_ties);
  let diags = reported(&analysis);
  assert_eq!(
    codes(&analysis),
    [
      INVALID_DEFAULT, // RN2: no member matched in block
      INVALID_OPERAND, // explicit `Url("...")` in block chooses Url then refuses block literal
      AMBIGUOUS_UNION, // tie_id_bytes_out
      AMBIGUOUS_UNION, // tie_id_bytes_blk
    ],
    "got: {diags:#?}"
  );
  assert!(
    diags[2].help().unwrap_or("").contains("ID"),
    "{:?}",
    diags[2].help()
  );
  assert!(
    diags[3].help().unwrap_or("").contains("i\"…\""),
    "{:?}",
    diags[3].help()
  );
}

#[test]
fn constant_enum_collision_union_half() {
  let src = r#"
    const RED: i32 = 1
    enum Color { RED GREEN }
    union U = Color | i32
    directive @d(x: U) on FIELD_DEFINITION

    type Query {
      f: U = RED
      g(a: U = RED): Int @d(x: RED)
    }
  "#;
  let analysis = analyze_text(src);
  assert_eq!(
    codes(&analysis),
    [
      CONSTANT_ENUM_COLLISION,
      CONSTANT_ENUM_COLLISION,
      CONSTANT_ENUM_COLLISION,
    ]
  );

  // Constant of union type itself also triggers `constant-enum-collision` on bare colliding name.
  let in_const = r#"
    const RED: i32 = 1
    enum Color { RED GREEN }
    union U = Color | i32
    const BAD: U = RED
    type Query { ok: i32 }
  "#;
  let analysis = analyze_text(in_const);
  assert_eq!(codes(&analysis), [CONSTANT_ENUM_COLLISION]);
}

// -----------------------------------------------------------------------------------------------
// 4. Part 2: D8 rows through union defaults & Ty::has_default() (§7.2, §7.3, DC33)
// -----------------------------------------------------------------------------------------------

#[test]
fn d8_through_union_defaults_and_ty_has_default() {
  // Row 1: `union Subject = User | Profile = User` where `User` has a field `subject: Subject!`.
  let row1 = r#"
    type User { subject: Subject! }
    type Profile { bio: string! }
    union Subject = User | Profile = User
    type Query { s: Subject!  u: User!  p: Profile! }
  "#;
  let analysis = analyze_text(row1);
  let diags = reported(&analysis);
  assert_eq!(codes(&analysis), [MISSING_DEFAULT], "got: {diags:#?}");
  assert!(
    diags[0].help().unwrap_or("").contains("needs itself"),
    "expected cycle chain help, got: {:?}",
    diags[0].help()
  );
  let model = analysis.model();
  assert!(!model.ty(field_ty(model, "Query", "s")).has_default());
  assert!(!model.ty(field_ty(model, "Query", "u")).has_default());
  assert!(model.ty(field_ty(model, "Query", "p")).has_default());

  // Row 2: `union U = A | B = A` where `type A { next: U! }` (cyclic) vs `type A { x: i32! }` (ok).
  let row2_cyc = r#"
    type A { next: U! }
    type B { x: i32! }
    union U = A | B = A
    type Query { u: U!  a: A!  b: B! }
  "#;
  let analysis = analyze_text(row2_cyc);
  assert_eq!(codes(&analysis), [MISSING_DEFAULT]);
  assert!(
    reported(&analysis)[0]
      .help()
      .unwrap_or("")
      .contains("needs itself"),
    "{:?}",
    reported(&analysis)[0].help()
  );
  let model = analysis.model();
  assert!(!model.ty(field_ty(model, "Query", "u")).has_default());
  assert!(!model.ty(field_ty(model, "Query", "a")).has_default());
  assert!(model.ty(field_ty(model, "Query", "b")).has_default());

  let row2_ok = r#"
    type A { x: i32! }
    type B { id: id! }
    union U = A | B = A
    type Query { u: U!  a: A!  b: B! }
  "#;
  let analysis = analyze_text(row2_ok);
  assert!(analysis.is_ok(), "{:?}", analysis.diagnostics());
  let model = analysis.model();
  assert!(model.ty(field_ty(model, "Query", "u")).has_default());
  assert!(model.ty(field_ty(model, "Query", "a")).has_default());
  assert!(!model.ty(field_ty(model, "Query", "b")).has_default());

  // Row 3: `union U = A | B = const { A {} }` where `type A { next: U! }` (cyclic through block).
  let row3_cyc = r#"
    type A { next: U! }
    type B { x: i32! }
    union U = A | B = const { A {} }
    type Query { u: U!  a: A! }
  "#;
  let analysis = analyze_text(row3_cyc);
  assert_eq!(codes(&analysis), [MISSING_DEFAULT]);
  assert!(
    reported(&analysis)[0]
      .help()
      .unwrap_or("")
      .contains("needs itself"),
    "{:?}",
    reported(&analysis)[0].help()
  );
  let model = analysis.model();
  assert!(!model.ty(field_ty(model, "Query", "u")).has_default());
  assert!(!model.ty(field_ty(model, "Query", "a")).has_default());

  // Union with NO default has `has_default() == false` when non-null, `true` when nullable.
  let no_def = r#"
    type A { x: i32! }
    union NoDef = A | i32
    type Query { req: NoDef!  opt: NoDef }
  "#;
  let analysis = analyze_text(no_def);
  assert!(analysis.is_ok(), "{:?}", analysis.diagnostics());
  let model = analysis.model();
  assert!(!model.ty(field_ty(model, "Query", "req")).has_default());
  assert!(model.ty(field_ty(model, "Query", "opt")).has_default());
}

// -----------------------------------------------------------------------------------------------
// 5. Part 2: fill-by-position for input objects and OneOf in union defaults (gate M3)
// -----------------------------------------------------------------------------------------------

#[test]
fn fill_by_position_for_input_object_and_oneof_in_union() {
  // 1. `union In = InA | InB = const { InA {} }` with `input InA { x: i32! }`:
  //    accepted because a union's own default leans on types' defaults; its `Object` row holds 0 entries.
  let ok_lean = r#"
    input InA { x: i32! }
    input InB { y: string! }
    union In = InA | InB = const { InA {} }
    type Query { f(a: In!): Int }
  "#;
  let analysis = analyze_text(ok_lean);
  assert!(analysis.is_ok(), "{:?}", analysis.diagnostics());
  let model = analysis.model();
  let def_val = def_default_val(model, "In");
  let (_, idx, inner) = variant_of(model, def_val);
  assert_eq!(idx, Some(0));
  let ValueKind::Object(entries) = model.value(inner.unwrap()).kind() else {
    panic!("expected Object");
  };
  assert_eq!(
    entries.len(),
    0,
    "default-leaning fill leaves omitted fields uncopied"
  );
  assert!(model.ty(arg_ty(model, "Query", "f", "a")).has_default());

  // 2. `f(a: In = InA {})` is in an argument default (does NOT lean): missing required field!
  let bad_arg = r#"
    input InA { x: i32! }
    input InB { y: string! }
    union In = InA | InB
    type Query { f(a: In = InA {}): Int }
  "#;
  let analysis = analyze_text(bad_arg);
  assert_eq!(codes(&analysis), [MISSING_REQUIRED_INPUT_FIELD]);

  // 3. OneOf input object in a union's own default still requires writing exactly one field!
  let oneof_bad = r#"
    input Pick @oneOf { a: i32  b: string }
    input Other { x: i32! }
    union U = Pick | Other = const { Pick {} }
    type Query { f(u: U): Int }
  "#;
  let analysis = analyze_text(oneof_bad);
  assert_eq!(codes(&analysis), [INVALID_DEFAULT]);

  let oneof_ok = r#"
    input Pick @oneOf { a: i32  b: string }
    input Other { x: i32! }
    union U = Pick | Other = const { Pick { a: 1 } }
    type Query { f(u: U!): Int }
  "#;
  let analysis = analyze_text(oneof_ok);
  assert!(analysis.is_ok(), "{:?}", analysis.diagnostics());
}

// -----------------------------------------------------------------------------------------------
// 6. Part 2: all four union cells of §4.5's D10 table of exemptions
// -----------------------------------------------------------------------------------------------

#[test]
fn d10_four_union_exemption_cells() {
  // Cell 1 (exempt): `union Maybe<T> = T | Nothing = const { Nothing {} }` — closed member named.
  let cell1 = r#"
    type Nothing { ok: bool! = true }
    union Maybe<T> = T | Nothing = const { Nothing {} }
    type Query { m: Maybe<id>! }
  "#;
  let analysis = analyze_text(cell1);
  assert!(analysis.is_ok(), "{:?}", analysis.diagnostics());
  assert!(
    analysis
      .model()
      .ty(field_ty(analysis.model(), "Query", "m"))
      .has_default()
  );

  // Cell 2 (NOT exempt): `union Maybe<T> = T | Nothing = 5` — open member, value names no member.
  let cell2 = r#"
    type Nothing { ok: bool! = true }
    union Maybe<T> = T | Nothing = 5
    type Query { ok: i32 }
  "#;
  let analysis = analyze_text(cell2);
  assert_eq!(codes(&analysis), [PARAMETER_TYPED_DEFAULT]);

  // Cell 3 (exempt): `union Either<A, B> = A | B = A` — bare parameter member path writes nothing at A.
  // Accepted at the definition; checked at each closed instantiation (ok for i32, missing-default for id).
  let cell3 = r#"
    union Either<A, B> = A | B = A
    type Query {
      ok_e: Either<i32, string>!
      bad_e: Either<id, string>!
    }
  "#;
  let analysis = analyze_text(cell3);
  let diags = reported(&analysis);
  assert_eq!(codes(&analysis), [MISSING_DEFAULT], "got: {diags:#?}");
  let schema = schema_file(&analysis);
  assert_eq!(
    diags[0].primary(),
    after(schema, cell3, "bad_e: ", "Either<id, string>!"),
  );
  let model = analysis.model();
  assert!(model.ty(field_ty(model, "Query", "ok_e")).has_default());
  assert!(!model.ty(field_ty(model, "Query", "bad_e")).has_default());

  // Cell 4 (NOT exempt): `union Either<A, B> = A | B = const { A { x: 1 } }` — open typed form.
  let cell4 = r#"
    union Either<A, B> = A | B = const { A { x: 1 } }
    type Query { ok: i32 }
  "#;
  let analysis = analyze_text(cell4);
  assert_eq!(codes(&analysis), [PARAMETER_TYPED_DEFAULT]);

  // Cell 2 with default type parameter `T = i32`: judged under default type args and accepted!
  let cell2_defaulted = r#"
    type Nothing { ok: bool! = true }
    union Maybe<T = i32> = T | Nothing = 5
    type Query {
      ok_m: Maybe<i32>
      bad_m: Maybe<string>
    }
  "#;
  let analysis = analyze_text(cell2_defaulted);
  assert_eq!(codes(&analysis), [INVALID_DEFAULT]);
}

// -----------------------------------------------------------------------------------------------
// 7. Part 2: wide union bounded by `Limits::max_value_steps` & constant / directive uses
// -----------------------------------------------------------------------------------------------

#[test]
fn wide_union_is_bounded_by_max_value_steps() {
  let mut src = String::from("union Wide = ");
  for i in 0..40 {
    if i > 0 {
      src.push_str(" | ");
    }
    src.push_str(&format!("M{i}"));
  }
  src.push('\n');
  for i in 0..40 {
    src.push_str(&format!("type M{i} {{ v: i32! = {i} }}\n"));
  }
  src.push_str("type Query { w: Wide = 1 }\n");

  let limits = Limits::new().with_max_value_steps(10);
  let analysis = analyze_with_opts(&src, &limits, &Options::new());
  assert_eq!(codes(&analysis), [RESOURCE_LIMIT]);
}

#[test]
fn union_in_constants_and_directives() {
  let src = r#"
    input InA { x: i32 = 1 }
    input InB { y: string = "b" }
    union Val = i32 | string | InA | InB
    directive @meta(v: Val = InA { x: 2 }) on FIELD_DEFINITION

    const C_OBJ: Val = const { InA { x: 10 } }
    const C_BAD: Val = true

    type Query {
      ok_default: i32 @meta
      ok_const: i32 @meta(v: C_OBJ)
      ok_lit: i32 @meta(v: "hi")
      bad_arg: i32 @meta(v: false)
    }
  "#;
  let analysis = analyze_text(src);
  assert_eq!(
    codes(&analysis),
    [INVALID_CONSTANT_VALUE, INVALID_DIRECTIVE_ARG]
  );
}

// -----------------------------------------------------------------------------------------------
// 8. Part 2: 2S4 zero-recursion 2^17 operator chain under a union on a 2 MiB thread
// -----------------------------------------------------------------------------------------------

#[cfg(feature = "std")]
#[test]
fn non_recursive_2_pow_17_operator_chain_under_union_all_modes() {
  use smear::analysis::graphqlx::IntegerArithmetic;

  const OPS: usize = 1 << 17;
  let mut src = String::with_capacity(OPS * 2 + 128);
  src.push_str("union NumOrStr = i64 | string\ntype Query {\n  v: NumOrStr = const { 1");
  for _ in 0..OPS {
    src.push_str("+1");
  }
  src.push_str(" }\n}\n");

  for mode in [
    IntegerArithmetic::FinalValue,
    IntegerArithmetic::EveryStep,
    IntegerArithmetic::Rust,
  ] {
    let text = src.clone();
    let handle = std::thread::Builder::new()
      .name(format!("z5-2s4-{mode:?}"))
      .stack_size(2 * 1024 * 1024)
      .spawn(move || {
        let limits = Limits::new()
          .with_max_expression_steps(4_000_000)
          .with_max_value_steps(4_000_000);
        let options = Options::new().with_integer_arithmetic(mode);
        let analysis = analyze_with_opts(&text, &limits, &options);
        assert!(analysis.is_ok(), "{mode:?}: {:?}", analysis.diagnostics());
        let model = analysis.model();
        let val = field_default_val(model, "Query", "v");
        let (_, idx, inner) = variant_of(model, val);
        assert_eq!(idx, Some(0));
        assert!(model.value(inner.unwrap()).expr().is_some());
      })
      .expect("spawn 2 MiB thread");
    handle
      .join()
      .expect("2 MiB thread panicked or overflowed stack");
  }
}

// -----------------------------------------------------------------------------------------------
// 9. Layer agreement (Syntactic vs Lossless)
// -----------------------------------------------------------------------------------------------

#[cfg(all(feature = "rowan_0_17", feature = "std"))]
#[test]
fn both_parser_layers_produce_identical_union_models_and_diagnostics() {
  use smear::{analysis::graphqlx::analyze_with, parser::graphqlx::Lossless};

  for text in [
    "type A { x: i32! }\ntype B { y: string! }\nunion U = A | B = A\ntype Query { u: U! = const { A { x: 1 } } }\n",
    "union Inner = i32 | string\nunion Outer = Inner | bool = Inner(42)\ntype Query { o: Outer! }\n",
    "union Ints = u8 | u16\ntype Query { a: Ints = 300  b: Ints = const { 1u8 + 2u16 } }\n",
    "union Bad = i32! | Bad\ntype Query { b: Bad }\n",
    "union Either<A, B> = A | B = A\ntype Query { ok: Either<i32, string>!  bad: Either<id, string>! }\n",
    "interface I { id: id! }\ntype Impl implements I { id: id! }\ntype X { n: i32 }\nunion U = I | X\ninterface Has { a: U  b: [U] }\ntype Good implements Has { a: Impl  b: [Impl] }\ntype Query { g: Good }\n",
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

// -----------------------------------------------------------------------------------------------
// 10. Part 3: U5 subtyping (through interface members, gate S6, unions, lists, generics, cycles)
// -----------------------------------------------------------------------------------------------

#[test]
fn u5_subtyping_through_interface_member_gate_s6() {
  let src = r#"
    interface I { id: id! }
    interface SubI implements I { id: id!  tag: string! }
    type Impl implements I { id: id! }
    type SubImpl implements SubI & I { id: id!  tag: string! }
    type X { n: i32 }
    union U = I | X
    union ListU = [I] | X

    interface Contract {
      single: U
      single_req: U!
      list: [U]
      list_req: [U!]!
      from_sub_iface: U
      list_member: ListU
    }

    type Good implements Contract {
      single: Impl
      single_req: Impl!
      list: [Impl]
      list_req: [Impl!]!
      from_sub_iface: SubI
      list_member: [SubImpl]
    }

    type Query { g: Good }
  "#;
  let analysis = analyze_text(src);
  assert!(analysis.is_ok(), "{:?}", analysis.diagnostics());
}

#[test]
fn u5_subtyping_union_to_union_nested_generic_and_json() {
  let src = r#"
    interface I { id: id! }
    type Impl implements I { id: id! }
    type A { a: i32 }
    type B { b: string }
    type C { c: bool }
    enum Color { RED GREEN }

    union Inner = I | A
    union Sup = Inner | B | C
    union Sub = Impl | B
    union ScalarU = i32 | Color | string
    union Either<L, R> = L | R
    union Json = string | f64 | bool | [Json] | HashMap<string, Json>

    interface Base {
      u_opt: Sup
      u_req: Sup!
      u_list: [Sup]
      s_int: ScalarU
      s_enum: ScalarU
      e_cov: Either<I, A>
      e_swap: Either<string, i32>
      j_list: Json
      j_nested: Json
      j_map: Json
    }

    type Derived implements Base {
      u_opt: Sub
      u_req: Sub!
      u_list: [Sub!]
      s_int: i32!
      s_enum: Color
      e_cov: Either<Impl, A>
      e_swap: Either<i32, string>
      j_list: [string]
      j_nested: [[string]]
      j_map: HashMap<string, [string]>
    }

    # Type parameter bounded by interface member `I` satisfies `U = I | A`
    interface HasU { item: Inner }
    type GenericBox<T> implements HasU where T: I { item: T }

    type Query { d: Derived  b: GenericBox<Impl> }
  "#;
  let analysis = analyze_text(src);
  assert!(analysis.is_ok(), "{:?}", analysis.diagnostics());
}

#[test]
fn u5_subtyping_refusals_nullability_non_member_union_vs_interface_and_cyclic() {
  let src = r#"
    interface Node { id: id! }
    type User implements Node { id: id! }
    type Post implements Node { id: id! }
    type Other { x: i32 }

    union Subject = User | Post
    union Small = User | Post
    union Extra = User | Other
    union Json = string | f64 | bool | [Json] | HashMap<string, Json>

    interface Contract {
      req_u: Small!
      sub_u: Small
      iface: Node
      json: Json
    }

    type Bad implements Contract {
      # Nullable union cannot implement non-null union
      req_u: Small
      # Extra holds Other, which is not a subtype of Small
      sub_u: Extra
      # Union is NOT a subtype of an interface even when all its members implement it
      iface: Subject
      # `[i32]` is not a subtype of `Json`
      json: [i32]
    }

    type Query { b: Bad }
  "#;
  let analysis = analyze_text(src);
  assert_eq!(
    codes(&analysis),
    [
      INVALID_IFACE_FIELD_TYPE,
      INVALID_IFACE_FIELD_TYPE,
      INVALID_IFACE_FIELD_TYPE,
      INVALID_IFACE_FIELD_TYPE,
    ]
  );

  // Cyclic union is refused by `union-cycle` and does NOT hang or flatten during subtyping.
  let cyc = r#"
    type A { x: i32 }
    union Cyc = Cyc | A
    union Target = A
    interface H { f: Target }
    type T implements H { f: Cyc }
    type Query { t: T }
  "#;
  let analysis = analyze_text(cyc);
  let got = codes(&analysis);
  assert!(got.contains(&UNION_CYCLE), "got: {got:?}");
  assert!(got.contains(&INVALID_IFACE_FIELD_TYPE), "got: {got:?}");
}

#[test]
fn u5_subtyping_bounded_by_max_implementation_steps() {
  let mut src = String::from("type Leaf { x: i32 }\n");
  src.push_str("union U0 = Leaf\n");
  for i in 1..=30 {
    src.push_str(&format!("union U{i} = U{}\n", i - 1));
  }
  src.push_str("interface H { f: U30 }\ntype T implements H { f: Leaf }\ntype Query { t: T }\n");

  let limits = Limits::new().with_max_implementation_steps(10);
  let analysis = analyze_with_opts(&src, &limits, &Options::new());
  let got = codes(&analysis);
  assert!(
    !got.is_empty() && got.iter().all(|&c| c == RESOURCE_LIMIT),
    "got: {got:?}"
  );
}

// -----------------------------------------------------------------------------------------------
// 11. Codex Round 1 adversarial regression tests (F1–F10)
// -----------------------------------------------------------------------------------------------

#[test]
fn r1_f1_relayed_generic_union_cycle_and_diamond_dag() {
  // Relayed direct self-cycle through generic union parameter must report `union-cycle` and never
  // hang coercion.
  let relayed_self = r#"
    union Relay<T> = T
    union Loop = Relay<Loop> = 1
    type Query { l: Loop }
  "#;
  let analysis = analyze_text(relayed_self);
  assert_eq!(codes(&analysis), [UNION_CYCLE]);

  // Relayed mutual cycle through a generic union parameter.
  let relayed_mutual = r#"
    union Relay<T> = T
    union A = Relay<B>
    union B = A
    type Query { a: A }
  "#;
  let analysis = analyze_text(relayed_mutual);
  assert_eq!(codes(&analysis), [UNION_CYCLE]);

  // Generic list wrapper does NOT create a cycle.
  let boxed_ok = r#"
    union Boxed<T> = [T]
    union Json = Boxed<Json> | i32
    type Query { j: Json = [] }
  "#;
  let analysis = analyze_text(boxed_ok);
  assert!(analysis.is_ok(), "{:?}", analysis.diagnostics());

  // Diamond union DAG does not blow up exponentially during flattening or duplicate checks.
  let mut dag = String::from("union U0 = i32\n");
  for i in 1..=20 {
    dag.push_str(&format!("union U{i} = U{} | U{}\n", i - 1, i - 1));
  }
  dag.push_str("type Query { u: U20 = 1 }\n");
  let analysis = analyze_text(&dag);
  let got = codes(&analysis);
  assert!(
    got.iter().all(|&c| c == DUPLICATE_UNION_MEMBER),
    "unexpected diagnostics: {got:?}"
  );
}

#[cfg(feature = "std")]
#[test]
fn r1_f2_deep_recursive_union_const_copy_linear_and_budgeted() {
  // Build a 36-level nested singleton list through chained type aliases and constants so parser
  // nesting depth stays 1 while copying `C36` into recursive `union Json = i32 | [Json]` exercises
  // 36 nested union levels (which would be 2^36 without iterative memoization).
  const DEPTH: usize = 36;
  let mut src = String::from("union Json = i32 | [Json]\ntype T0 = i32\nconst C0: T0 = 1\n");
  for i in 1..=DEPTH {
    src.push_str(&format!(
      "type T{i} = [T{}]\nconst C{i}: T{i} = [C{}]\n",
      i - 1,
      i - 1
    ));
  }
  src.push_str(&format!(
    "const COPY: Json = C{DEPTH}\ntype Query {{ j: Json = COPY }}\n"
  ));

  let text = src.clone();
  let handle = std::thread::Builder::new()
    .name("z5-r1-f2".into())
    .stack_size(2 * 1024 * 1024)
    .spawn(move || {
      let analysis = analyze_text(&text);
      assert!(analysis.is_ok(), "{:?}", analysis.diagnostics());
    })
    .expect("spawn 2 MiB thread");
  handle
    .join()
    .expect("2 MiB thread panicked or overflowed stack");

  // Constrained budget stops constant evaluation and coercion cleanly.
  let limits = Limits::new().with_max_value_steps(20);
  let analysis = analyze_with_opts(&src, &limits, &Options::new());
  let got = codes(&analysis);
  assert!(got.contains(&RESOURCE_LIMIT), "got: {got:?}");
}

#[test]
fn r1_f3_invalid_typed_list_operand_in_union_expr_and_copied_directive_default() {
  let src = r#"
    type Ns = [i32]
    union U = Ns | bool
    directive @d(x: U = const { !Ns([1]) }) on OBJECT
    type Query @d { ok: i32 }
  "#;
  let analysis = analyze_text(src);
  assert_eq!(codes(&analysis), [INVALID_DEFAULT]);

  let typed_str = r#"
    union U = string | bool
    directive @d(x: U = const { !string("a") }) on OBJECT
    type Query @d { ok: i32 }
  "#;
  let analysis = analyze_text(typed_str);
  assert_eq!(codes(&analysis), [INVALID_DEFAULT]);
}

#[test]
fn r1_f4_union_aggregate_constant_cycle_through_omitted_field() {
  let single = r#"
    input Node { next: Roots = ROOTS }
    union Roots = [Node]
    const ROOTS: Roots = [{}]
    type Query { ok: i32 }
  "#;
  let analysis = analyze_text(single);
  assert_eq!(codes(&analysis), [CONSTANT_CYCLE]);

  let multi = r#"
    input Node { next: Roots = ROOTS }
    union Roots = [Node] | [string]
    const ROOTS: Roots = [{}]
    type Query { ok: i32 }
  "#;
  let analysis = analyze_text(multi);
  assert_eq!(codes(&analysis), [CONSTANT_CYCLE]);

  let typed_sub = r#"
    input Node { next: Outer = R }
    union Inner = Node | i32
    union Outer = Inner | bool
    const R: Outer = const { Inner {} }
    type Query { ok: i32 }
  "#;
  let analysis = analyze_text(typed_sub);
  assert_eq!(codes(&analysis), [CONSTANT_CYCLE]);
}

#[test]
fn r1_f5_deep_acyclic_union_chain_budgeted() {
  let mut src = String::from("union U0 = i32\n");
  for i in 1..=200 {
    src.push_str(&format!("union U{i} = U{}\n", i - 1));
  }
  src.push_str("type Query { u: U200 = 1 }\n");

  let tight = Limits::new().with_max_value_steps(50);
  let analysis = analyze_with_opts(&src, &tight, &Options::new());
  assert_eq!(codes(&analysis), [RESOURCE_LIMIT]);

  let ok = analyze_text(&src);
  assert!(ok.is_ok(), "{:?}", ok.diagnostics());
}

#[test]
fn r1_f6_oneof_typed_null_and_const_null_in_union_defaults() {
  let typed_null = r#"
    union U = i32 | string
    input Pick @oneOf { v: U }
    union Outer = Pick | bool = const { Pick { v: U(null) } }
    type Query { f(o: Outer): i32 }
  "#;
  let analysis = analyze_text(typed_null);
  assert_eq!(codes(&analysis), [INVALID_DEFAULT]);

  // Same inside a copied directive default (exercises counting + copy parity).
  let copied_dir = r#"
    union U = i32 | string
    input Pick @oneOf { v: U }
    union Outer = Pick | bool
    directive @d(x: Outer = const { Pick { v: U(null) } }) on OBJECT
    type Query @d { ok: i32 }
  "#;
  let analysis = analyze_text(copied_dir);
  assert_eq!(codes(&analysis), [INVALID_DEFAULT]);

  // Constant evaluating to null at a OneOf field.
  let const_null = r#"
    union U = i32 | string
    const N: U = null
    input Pick @oneOf { v: U }
    union Outer = Pick | bool = const { Pick { v: N } }
    type Query { f(o: Outer): i32 }
  "#;
  let analysis = analyze_text(const_null);
  assert_eq!(codes(&analysis), [INVALID_DEFAULT]);
}

#[test]
fn r1_f7_bare_enum_matching_bounded_by_max_value_steps() {
  let mut src = String::new();
  for i in 0..30 {
    src.push_str(&format!("enum E{i} {{ V{i} }}\n"));
  }
  src.push_str("union AllEnums = ");
  for i in 0..30 {
    if i > 0 {
      src.push_str(" | ");
    }
    src.push_str(&format!("E{i}"));
  }
  src.push_str("\ntype Query { xs: [AllEnums] = [");
  for i in 0..30 {
    if i > 0 {
      src.push_str(", ");
    }
    src.push_str(&format!("V{i}"));
  }
  src.push_str("] }\n");

  let limits = Limits::new().with_max_value_steps(40);
  let analysis = analyze_with_opts(&src, &limits, &Options::new());
  let got = codes(&analysis);
  assert!(
    !got.is_empty() && got.iter().all(|&c| c == RESOURCE_LIMIT),
    "got: {got:?}"
  );
}

#[test]
fn r1_f8_open_nested_union_hides_no_mixed_members() {
  let src = r#"
    type Out { x: i32 }
    input In { x: i32 }
    union Inner<T> = Out | T
    union Bad<T> = Inner<T> | In
    union Good<T> = Inner<T> | i32
    type Query { ok: i32 }
  "#;
  let analysis = analyze_text(src);
  assert_eq!(codes(&analysis), [MIXED_UNION]);
}

#[test]
fn r1_f9_nested_member_default_path_in_aggregate_trials() {
  let ok_src = r#"
    type A { x: i32! }
    union Inner = A
    union Outer = [Inner] = [A]
    type Query { o: Outer! }
  "#;
  let analysis = analyze_text(ok_src);
  assert!(analysis.is_ok(), "{:?}", analysis.diagnostics());
  let model = analysis.model();
  assert!(model.ty(field_ty(model, "Query", "o")).has_default());
  let outer_def = def_default_val(model, "Outer");
  let (_, idx, list_val) = variant_of(model, outer_def);
  assert_eq!(idx, Some(0));
  let ValueKind::List(items) = model.value(list_val.expect("list")).kind() else {
    panic!("expected list payload");
  };
  assert_eq!(items.len(), 1);
  let (_, inner_idx, inner_payload) = variant_of(model, items[0]);
  assert_eq!(inner_idx, Some(0));
  assert_eq!(inner_payload, None);

  // Missing default through nested union member path in aggregate default.
  let missing_src = r#"
    scalar S
    type NoDef { s: S! }
    union Inner = NoDef
    union Outer = [Inner] = [NoDef]
    type Query { o: Outer }
  "#;
  let analysis = analyze_text(missing_src);
  assert_eq!(codes(&analysis), [MISSING_DEFAULT]);

  // Non-leaning position rejects member-default path inside aggregate.
  let non_leaning = r#"
    input A { x: i32! }
    union Inner = A
    union Outer = [Inner]
    const C: Outer = [A]
    type Query { ok: i32 }
  "#;
  let analysis = analyze_text(non_leaning);
  assert_eq!(codes(&analysis), [INVALID_CONSTANT_VALUE]);
}

#[test]
fn r1_f10_typed_object_naming_nested_union_and_self_union() {
  let src = r#"
    input A { x: i32! }
    union Inner = A | string
    union Outer = Inner | bool = const { Inner { x: 1 } }
    const C_SUB: Outer = const { Inner { x: 2 } }
    const C_SELF: Outer = const { Outer { x: 3 } }
    directive @d(v: Outer = const { Inner { x: 4 } }) on OBJECT
    type Query @d {
      f(o: Outer!, self_u: Outer = const { Outer { x: 5 } }): i32
    }
  "#;
  let analysis = analyze_text(src);
  assert!(analysis.is_ok(), "{:?}", analysis.diagnostics());
  let model = analysis.model();
  assert!(model.ty(arg_ty(model, "Query", "f", "o")).has_default());
  let def_val = def_default_val(model, "Outer");
  let (_, outer_idx, inner_var) = variant_of(model, def_val);
  assert_eq!(outer_idx, Some(0));
  let (_, inner_idx, obj_val) = variant_of(model, inner_var.expect("inner variant"));
  assert_eq!(inner_idx, Some(0));
  assert!(matches!(
    model.value(obj_val.expect("object")).kind(),
    ValueKind::Object(_)
  ));

  // Missing default propagates through `Inner {}` in D8.
  let missing = r#"
    scalar S
    type NoDef { s: S! }
    union Inner = NoDef | string
    union Outer = Inner | bool = const { Inner {} }
    type Query { o: Outer }
  "#;
  let analysis = analyze_text(missing);
  assert_eq!(codes(&analysis), [MISSING_DEFAULT]);

  // Two object members inside the named sub-union produce `ambiguous-union-value`.
  let ambig = r#"
    input A { x: i32 }
    input B { y: i32 }
    union Inner = A | B
    union Outer = Inner | bool = const { Inner { x: 1 } }
    type Query { f(o: Outer): i32 }
  "#;
  let analysis = analyze_text(ambig);
  assert_eq!(codes(&analysis), [AMBIGUOUS_UNION]);
}

#[test]
fn r2_f4_typed_subunion_and_self_object_kept_scalar_constant_copy() {
  let src = r#"
    scalar Meta
    union Inner = Meta | u8
    union Outer = Inner | bool
    const C_SUB: [Outer] = [Inner { x: 1 }]
    const C_SELF: [Outer] = [Outer { x: 2 }]
    type Query {
      a: [Outer] = C_SUB
      b: [Outer] = C_SELF
    }
  "#;
  let analysis = analyze_text(src);
  assert!(analysis.is_ok(), "{:?}", analysis.diagnostics());
  let model = analysis.model();
  for field in ["a", "b"] {
    let list_val = field_default_val(model, "Query", field);
    let ValueKind::List(items) = model.value(list_val).kind() else {
      panic!("expected list payload for {field}");
    };
    assert_eq!(items.len(), 1);
    let (_, outer_idx, inner_var) = variant_of(model, items[0]);
    assert_eq!(outer_idx, Some(0));
    let (_, inner_idx, kept_val) = variant_of(model, inner_var.expect("inner variant"));
    assert_eq!(inner_idx, Some(0));
    assert!(
      matches!(
        model.value(kept_val.expect("kept literal")).kind(),
        ValueKind::Literal(_)
      ),
      "expected kept literal payload for {field}"
    );
  }
}

#[test]
fn r2_f12_mixed_union_skips_open_non_union_leaves() {
  // Open non-union leaves (`Box<T>`, `[Box<T>]`) name a type parameter and do not trigger
  // definition-time `mixed-union` alongside closed input members.
  for ok_src in [
    r#"
      type Box<T> { v: T }
      input In { n: i32 }
      union Choice<T> = Box<T> | In
      type Query { ok: i32 }
    "#,
    r#"
      type Box<T> { v: T }
      input In { n: i32 }
      union Choice<T> = [Box<T>] | In
      type Query { ok: i32 }
    "#,
    r#"
      type Box<T> { v: T }
      input In { n: i32 }
      union Inner<X> = X | i32
      union Choice<T> = Inner<Box<T>> | In
      type Query { ok: i32 }
    "#,
  ] {
    let analysis = analyze_text(ok_src);
    assert!(analysis.is_ok(), "{ok_src}: {:?}", analysis.diagnostics());
  }

  // Closed output leaves reachable through open nested unions or relay slots still trigger
  // definition-time `mixed-union` alongside closed input members.
  for bad_src in [
    r#"
      type Out { x: i32 }
      input In { n: i32 }
      union Inner<T> = Out | T
      union Bad<T> = Inner<T> | In
      type Query { ok: i32 }
    "#,
    r#"
      type Out { x: i32 }
      input In { n: i32 }
      union Relay<A, B> = A | B
      union Bad<T> = Relay<Out, T> | In
      type Query { ok: i32 }
    "#,
  ] {
    let analysis = analyze_text(bad_src);
    assert_eq!(codes(&analysis), [MIXED_UNION], "{bad_src}");
  }
}
