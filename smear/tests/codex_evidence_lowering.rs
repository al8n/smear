//! Evidence tests for the GraphQLx lowering and coercion findings (`#1`, `#7`, `#8`, `#9`).
#![cfg(all(
  any(feature = "std", feature = "alloc"),
  feature = "analysis",
  feature = "proto"
))]

use std::collections::BTreeMap;

use smear::{
  analysis::graphqlx::{
    Analysis, DiagnosticKind, Layout, Limits, Lowering, Options, Package, SourceFile, Tier,
    ValueKind, analyze,
  },
  diagnostic::Diagnose,
  proto::coerce::{Build, Coerced, Input, Literal, LiteralError, Refusal, coerce_literal},
  validator::{
    Schema,
    schema::{DefaultValue, Deprecation, FieldDef, InputValueDef, PackedType, TypeId},
  },
};

/// Analyzes a single GraphQLx source file with `limits`.
fn analyze_with_limits(source: &str, limits: &Limits) -> Analysis {
  let root: Package<&str> = Package::new("app", Layout::Flat, Tier::Std)
    .with_files([SourceFile::new("schema.graphqlx", source)]);
  analyze(&root, &[], limits, &Options::new())
}

/// Minimal coerced GraphQL default value tree for executor comparison.
#[derive(Clone, Debug)]
enum Tree {
  Float(f64),
  Other,
  Object(BTreeMap<String, Tree>),
}

/// Coercer target building [`Tree`].
struct Trees;

impl Build for Trees {
  type Value = Tree;

  fn null(&mut self) -> Tree {
    Tree::Other
  }

  fn int(&mut self, _: i32) -> Tree {
    Tree::Other
  }

  fn float(&mut self, value: f64) -> Tree {
    Tree::Float(value)
  }

  fn string(&mut self, _: &str) -> Tree {
    Tree::Other
  }

  fn boolean(&mut self, _: bool) -> Tree {
    Tree::Other
  }

  fn enum_value(&mut self, _: &str) -> Tree {
    Tree::Other
  }

  fn list(&mut self, _: Vec<Tree>) -> Tree {
    Tree::Other
  }

  fn object(&mut self, fields: Vec<(&str, Tree)>) -> Tree {
    Tree::Object(
      fields
        .into_iter()
        .map(|(name, value): (&str, Tree)| (String::from(name), value))
        .collect(),
    )
  }

  fn custom_scalar(&mut self, _: &str, _: &impl Input) -> Result<Tree, Refusal> {
    Err(Refusal::new("default values are literals"))
  }

  fn custom_scalar_literal(&mut self, _: &str, _: &impl Literal) -> Result<Tree, Refusal> {
    Ok(Tree::Other)
  }
}

/// Coerces `default` at `ty` in `schema`.
fn coerce_default(schema: &Schema, ty: PackedType, default: DefaultValue<'_>) -> Tree {
  coerce_literal(schema, ty, &default.root(), &Coerced::new(), &mut Trees)
    .unwrap_or_else(|refused: LiteralError| panic!("failed to coerce lowered default: {refused:?}"))
}

/// Finds `name`'s `TypeId` in `schema`.
fn type_id(schema: &Schema, name: &str) -> TypeId {
  let (id, _) = schema
    .type_by_name(name.as_bytes())
    .unwrap_or_else(|| panic!("missing type `{name}`"));
  id
}

/// Finding `#1` (high): lowering an input-object constant converted across generic instantiations
/// must preserve the model's coerced field value (or refuse it), never letting GraphQL fill a
/// different destination field default.
#[test]
fn lowering_01_high_converted_input_object_constant_default() {
  let source = "\
input Cell<T = f32> {
  x: T = 16777217.0
  tag: Int
}
const SEED: Cell<f32> = { tag: 1 }
type Query { f(p: Cell<f64> = SEED): Int }
";
  let analysis = analyze_with_limits(source, &Limits::new());
  assert!(analysis.is_ok(), "{:?}", analysis.diagnostics());

  let model = analysis.model();
  let query_id = model
    .defs()
    .into_iter()
    .find(|&id| model.def(id).name() == "Query")
    .expect("Query def");
  let f_id = model
    .def(query_id)
    .fields()
    .into_iter()
    .find(|&id| model.member(id).name() == "f")
    .expect("Query.f");
  let p_id = model
    .member(f_id)
    .arguments()
    .into_iter()
    .find(|&id| model.member(id).name() == "p")
    .expect("Query.f(p)");
  let p_default = model.member(p_id).default().expect("p default in model");
  let ValueKind::Object(entries) = model.value(p_default).kind() else {
    panic!("expected object default for p");
  };
  let model_x = entries
    .iter()
    .find(|entry| model.member(entry.field()).name() == "x")
    .map(|entry| match model.value(entry.value()).kind() {
      ValueKind::Float(float) => float.to_f64(),
      other => panic!("expected float for x, got {other:?}"),
    })
    .expect("model holds x entry");

  match Lowering::new().lower(&analysis) {
    Err(reports) => {
      let codes: Vec<&str> = reports.iter().map(|d| d.code().as_str()).collect();
      eprintln!("EVIDENCE lowering#1: lower_ok=false model_x={model_x:?} refused_codes={codes:?}");
    }
    Ok(lowered) => {
      let sdl_p = lowered
        .sdl()
        .lines()
        .find(|line: &&str| line.contains("f(p:"))
        .unwrap_or("<missing>")
        .trim();
      let schema = lowered
        .schema()
        .unwrap_or_else(|reports| panic!("lowered schema invalid: {reports:?}"));
      let f_def: &FieldDef = schema
        .fields_of(type_id(&schema, "Query"))
        .iter()
        .find(|field: &&FieldDef| schema.name(field.name()) == "f")
        .expect("Query.f");
      let at = schema
        .inputs(f_def.args())
        .iter()
        .position(|arg: &InputValueDef| schema.name(arg.name()) == "p")
        .expect("argument p");
      let default = schema
        .input_default(f_def.args(), at)
        .expect("lowered default on p");
      let coerced = coerce_default(&schema, schema.inputs(f_def.args())[at].ty(), default);
      let exec_x = match &coerced {
        Tree::Object(fields) => match fields.get("x") {
          Some(Tree::Float(value)) => Some(*value),
          _ => None,
        },
        _ => None,
      };
      eprintln!(
        "EVIDENCE lowering#1: lower_ok=true model_x={model_x:?} executor_x={exec_x:?} sdl_p={sdl_p:?}"
      );
      assert_eq!(
        exec_x.map(f64::to_bits),
        Some(model_x.to_bits()),
        "lowered SDL `{sdl_p}` causes executor to fill x={exec_x:?} instead of model's x={model_x:?}"
      );
    }
  }
}

/// Finding `#7` (medium): a decimal integer conversion whose documented step cost exceeds
/// `Limits::max_value_steps` (even at `u32::MAX`) must stop with `resource-limit` before running.
#[test]
fn lowering_07_medium_decimal_cost_saturation_exceeds_value_budget() {
  // Smallest digit count whose documented cost `ceil(d / 9) * (d * 3322 / 32000 + 2)` exceeds
  // `u32::MAX`: `67_801 * 63_349 = 4_295_125_549 > 4_294_967_295`.
  const DIGITS: usize = 610_207;
  let d = DIGITS as u64;
  let exact_cost = d.div_ceil(9) * (d * 3322 / 32_000 + 2);
  assert!(exact_cost > u64::from(u32::MAX));

  let literal = "9".repeat(DIGITS);
  let source = format!("type Query {{ f(x: Int = const {{ {literal} * 0 }}): Int }}\n");
  let limits = Limits::new().with_max_value_steps(u32::MAX);
  let analysis = analyze_with_limits(&source, &limits);
  let codes: Vec<&str> = analysis
    .diagnostics()
    .iter()
    .map(|d| d.code().as_str())
    .collect();
  let has_resource_limit = codes
    .iter()
    .any(|&code| code == DiagnosticKind::ResourceLimit.code().as_str());

  let model = analysis.model();
  let query_id = model
    .defs()
    .into_iter()
    .find(|&id| model.def(id).name() == "Query")
    .expect("Query def");
  let f_id = model
    .def(query_id)
    .fields()
    .into_iter()
    .find(|&id| model.member(id).name() == "f")
    .expect("Query.f");
  let x_id = model
    .member(f_id)
    .arguments()
    .into_iter()
    .find(|&id| model.member(id).name() == "x")
    .expect("Query.f(x)");
  let value_summary = match model
    .member(x_id)
    .default()
    .map(|id| model.value(id).kind())
  {
    Some(ValueKind::Int(int)) => {
      format!(
        "Int(neg={}, mag_len={})",
        int.is_negative(),
        int.magnitude().len()
      )
    }
    other => format!("{other:?}"),
  };

  eprintln!(
    "EVIDENCE lowering#7: digits={DIGITS} exact_cost={exact_cost} max_value_steps={} analysis_ok={} has_resource_limit={has_resource_limit} codes={codes:?} value={value_summary}",
    u32::MAX,
    analysis.is_ok()
  );
  assert!(
    has_resource_limit && !analysis.is_ok(),
    "decimal conversion costing {exact_cost} steps (> u32::MAX) was accepted without resource-limit (value={value_summary})"
  );
}

/// Finding `#8` (medium): `Lowering::lower` itself must refuse a map key whose emitted type
/// exceeds GraphQL's wrapper depth ceiling with `UnsupportedInGraphql`.
#[test]
fn lowering_08_medium_map_key_escapes_lowered_type_depth_check() {
  let source = "\
scalar Index<K, V> @map
type Query { entries: Index<[[[[[[[[Int!]!]!]!]!]!]!]!], Int> }
";
  let analysis = analyze_with_limits(source, &Limits::new());
  assert!(analysis.is_ok(), "{:?}", analysis.diagnostics());

  match Lowering::new().lower(&analysis) {
    Err(reports) => {
      let lower_codes: Vec<&str> = reports.iter().map(|d| d.code().as_str()).collect();
      let has_unsupported = lower_codes
        .iter()
        .any(|&code| code == DiagnosticKind::UnsupportedInGraphql.code().as_str());
      eprintln!(
        "EVIDENCE lowering#8: lower_ok=false lower_codes={lower_codes:?} has_unsupported={has_unsupported}"
      );
      assert!(
        has_unsupported,
        "expected UnsupportedInGraphql from Lowering::lower, got {lower_codes:?}"
      );
    }
    Ok(lowered) => {
      let schema_result = lowered.schema();
      let schema_ok = schema_result.is_ok();
      let schema_codes: Vec<String> = match schema_result {
        Ok(_) => Vec::new(),
        Err(reports) => reports
          .iter()
          .map(|d| String::from(d.code().as_str()))
          .collect(),
      };
      eprintln!(
        "EVIDENCE lowering#8: lower_ok=true schema_ok={schema_ok} schema_codes={schema_codes:?}"
      );
      panic!(
        "Lowering::lower accepted map key exceeding MAX_WRAPPERS (schema_ok={schema_ok}, schema_codes={schema_codes:?})"
      );
    }
  }
}

/// Finding `#9` (medium): lowering `@deprecated(reason: null)` against a root-redeclared nullable
/// `@deprecated` directive must not silently fabricate `"No longer supported"`.
#[test]
fn lowering_09_medium_null_deprecation_reason_becomes_default_reason() {
  let source = "\
directive @deprecated(reason: String) on FIELD_DEFINITION
type Query { old: Int @deprecated(reason: null) }
";
  let analysis = analyze_with_limits(source, &Limits::new());
  assert!(analysis.is_ok(), "{:?}", analysis.diagnostics());

  match Lowering::new().lower(&analysis) {
    Err(reports) => {
      let codes: Vec<&str> = reports.iter().map(|d| d.code().as_str()).collect();
      eprintln!("EVIDENCE lowering#9: lower_ok=false refused_codes={codes:?}");
    }
    Ok(lowered) => {
      let sdl_old = lowered
        .sdl()
        .lines()
        .find(|line: &&str| line.contains("old:"))
        .unwrap_or("<missing>")
        .trim();
      let schema = lowered
        .schema()
        .unwrap_or_else(|reports| panic!("lowered schema invalid: {reports:?}"));
      let query_id = type_id(&schema, "Query");
      let old_idx = schema
        .fields_of(query_id)
        .iter()
        .position(|field: &FieldDef| schema.name(field.name()) == "old")
        .expect("Query.old");
      let meta = &schema.field_meta_of(query_id)[old_idx];
      let schema_reason = match meta.deprecation() {
        Deprecation::NotDeprecated => None,
        Deprecation::Deprecated(reason) => Some(schema.text(reason).map(str::to_owned)),
      };
      eprintln!(
        "EVIDENCE lowering#9: lower_ok=true sdl_old={sdl_old:?} schema_reason={schema_reason:?}"
      );
      assert_eq!(
        schema_reason,
        Some(None),
        "lowered SDL `{sdl_old}` replaced explicit null reason with {schema_reason:?}"
      );
    }
  }
}
