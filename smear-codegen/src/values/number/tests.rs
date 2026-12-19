use quote::ToTokens;
use smear_compiler::graphqlx::{DefId, MemberId, Model, Namespace, ValueId, ValueKind, schema};
use tokora::diagnostic::Diagnose;

use super::{lower_float, lower_int, lower_non_zero};
use crate::{rust_type::FloatWidth, test_support::analyze};

fn default_value(model: &Model, owner: &str, field: &str) -> ValueId {
  let def: DefId = model
    .lookup(Namespace::Type, owner)
    .unwrap_or_else(|| panic!("no type `{owner}`"));
  let member: MemberId = model
    .def(def)
    .input_fields()
    .into_iter()
    .find(|&id| model.member(id).name() == field)
    .unwrap_or_else(|| panic!("no field `{owner}.{field}`"));
  model
    .member(member)
    .default()
    .unwrap_or_else(|| panic!("no default on `{owner}.{field}`"))
}

fn compact(expr: &syn::Expr) -> String {
  expr.to_token_stream().to_string().replace(' ', "")
}

#[test]
fn integers_carry_their_suffix() {
  let analysis = analyze(&[(
    "schema.graphqlx",
    "input Nums {\n\
       a: Int = 10\n\
       b: i8 = -128\n\
       c: i128 = -170141183460469231731687303715884105728\n\
       d: u128 = 340282366920938463463374607431768211455\n\
     }\n",
  )]);
  assert!(
    analysis
      .diagnostics()
      .iter()
      .all(|d| d.code() == schema::MISSING_QUERY_ROOT_OPERATION_TYPE),
    "{:#?}",
    analysis.diagnostics()
  );
  let model = analysis.model();

  let int_of = |field| match model
    .value(default_value(model, "^::app::Nums", field))
    .kind()
  {
    ValueKind::Int(int) => int,
    other => panic!("expected Int on {field}, got {other:?}"),
  };

  assert_eq!(compact(&lower_int(int_of("a"), true, 32).unwrap()), "10i32");
  assert_eq!(compact(&lower_int(int_of("b"), true, 8).unwrap()), "-128i8");
  assert_eq!(
    compact(&lower_int(int_of("c"), true, 128).unwrap()),
    "-170141183460469231731687303715884105728i128"
  );
  assert_eq!(
    compact(&lower_int(int_of("d"), false, 128).unwrap()),
    "340282366920938463463374607431768211455u128"
  );
}

#[test]
fn floats_print_shortest_for_their_width() {
  let analysis = analyze(&[(
    "schema.graphqlx",
    "input Floats {\n\
       narrow: f32 = 0.1\n\
       huge: Float = 1e300\n\
       negZero: Float = -0.0\n\
     }\n",
  )]);
  let model = analysis.model();
  let float_of = |field| match model
    .value(default_value(model, "^::app::Floats", field))
    .kind()
  {
    ValueKind::Float(f) => f.to_f64(),
    other => panic!("expected Float on {field}, got {other:?}"),
  };

  let narrow = compact(&lower_float(float_of("narrow"), FloatWidth::F32).unwrap());
  assert_eq!(narrow, "0.1f32");

  let huge = compact(&lower_float(float_of("huge"), FloatWidth::F64).unwrap());
  assert_eq!(huge, "1e300f64");
  assert!(lower_float(float_of("huge"), FloatWidth::F32).is_none());

  let neg_zero = compact(&lower_float(float_of("negZero"), FloatWidth::F64).unwrap());
  assert_eq!(neg_zero, "-0.0f64");
}

#[test]
fn nonzero_is_a_const_match() {
  let analysis = analyze(&[("schema.graphqlx", "input Nz { n: NonZeroU32 = 5 }\n")]);
  let model = analysis.model();
  let ValueKind::Int(int) = model.value(default_value(model, "^::app::Nz", "n")).kind() else {
    panic!("expected Int");
  };
  let expr = lower_non_zero(int, false, 32).expect("nonzero expr");
  let tokens = expr.to_token_stream().to_string();
  assert!(tokens.contains("match"), "{tokens}");
  assert!(
    tokens.contains(":: core :: num :: NonZero :: < :: core :: primitive :: u32 > :: new (5u32)"),
    "{tokens}"
  );
  assert!(tokens.contains(":: core :: panic !"), "{tokens}");
}
