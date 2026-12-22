//! What the design leans on, read off smear's model.
//!
//! Each test is a premise of `smear/specs/2026-12-10-smear-codegen-design.md`: a shape the model
//! must hold for the generator's rules to be right. A failing premise is reported, never fixed
//! here: its assertion stays as written, and the shape the model holds is what gets reported.
//!
//! Each schema is the one file `schema.graphqlx` of the root package `app` (`Flat`, `Std`),
//! analyzed under `Limits::new()` and `Options::new()`. Each holds `type Query { ok: Int }`, so
//! that the analysis is ok.

#![allow(
  clippy::disallowed_methods,
  reason = "these tests read the schema itself"
)]

use smear_codegen::{
  diagnostic::Diagnose,
  graphqlx::{
    Analysis, DefId, Layout, Limits, LiteralKind, MemberId, Model, Namespace, Options, Package,
    Resolution, SourceFile, Tier, TyKind, ValueId, ValueKind, analyze,
  },
};

/// The root package `app`'s one file, analyzed as it stands.
fn analyzed(schema: &str) -> Analysis {
  let text = format!("type Query {{ ok: Int }}\n{schema}");
  let root: Package<&str> = Package::new("app", Layout::Flat, Tier::Std)
    .with_files([SourceFile::new("schema.graphqlx", text.as_str())]);
  analyze(&root, &[], &Limits::new(), &Options::new())
}

/// Every code the analysis reported, with its count, for a failure message.
fn reported(analysis: &Analysis) -> String {
  let mut codes: Vec<&str> = analysis
    .diagnostics()
    .iter()
    .map(|diagnostic| diagnostic.code().as_str())
    .collect();
  codes.sort_unstable();
  let mut counted: Vec<(&str, usize)> = Vec::new();
  for code in codes {
    match counted.last_mut() {
      Some((last, count)) if *last == code => *count += 1,
      _ => counted.push((code, 1)),
    }
  }
  format!("{counted:?}")
}

/// `schema`, analyzed, which must be ok.
fn ok(schema: &str) -> Analysis {
  let analysis = analyzed(schema);
  assert!(
    analysis.is_ok(),
    "the schema is not ok; the codes reported: {}",
    reported(&analysis)
  );
  analysis
}

/// The definition the root package's `name` names in the type namespace.
fn type_def(model: &Model, name: &str) -> DefId {
  let canonical = format!("^::app::{name}");
  model
    .lookup(Namespace::Type, &canonical)
    .unwrap_or_else(|| panic!("no type `{canonical}`"))
}

/// The input field `name` of the root package's input object `owner`.
fn input_field(model: &Model, owner: &str, name: &str) -> MemberId {
  model
    .def(type_def(model, owner))
    .input_fields()
    .into_iter()
    .find(|id: &MemberId| model.member(*id).name() == name)
    .unwrap_or_else(|| panic!("no input field `{owner}.{name}`"))
}

/// The default of the input field `name` of `owner`.
fn default(model: &Model, owner: &str, name: &str) -> ValueId {
  model
    .member(input_field(model, owner, name))
    .default()
    .unwrap_or_else(|| panic!("`{owner}.{name}` has no default"))
}

/// The fields an input object value lists, each with its value, in the model's order.
fn entries(model: &Model, value: ValueId) -> Vec<(String, ValueId)> {
  let ValueKind::Object(entries) = model.value(value).kind() else {
    panic!(
      "the value is no input object: {:?}",
      model.value(value).kind()
    );
  };
  entries
    .iter()
    .map(|entry| (model.member(entry.field()).name().to_owned(), entry.value()))
    .collect()
}

/// How many values `root` holds, itself and everything nested in it, counted with an explicit
/// stack.
fn values_held(model: &Model, root: ValueId) -> usize {
  let mut count = 0;
  let mut stack = vec![root];
  while let Some(id) = stack.pop() {
    count += 1;
    match model.value(id).kind() {
      ValueKind::Object(entries) => stack.extend(entries.iter().map(|entry| entry.value())),
      ValueKind::List(items) | ValueKind::Set(items) => stack.extend(items.iter().copied()),
      ValueKind::Map(pairs) => {
        for (key, value) in pairs {
          stack.push(*key);
          stack.push(*value);
        }
      }
      _ => {}
    }
  }
  count
}

#[test]
fn a_literal_that_leaves_a_generic_field_out_carries_its_default_coerced() {
  // CG2's fixture (design §8.2).
  let analysis = ok("input Range<T = Int> { max: T = 10 }\ninput Q { r: Range<Int> = {} }\n");
  let model = analysis.model();
  let literal = default(model, "Q", "r");
  assert!(
    matches!(model.value(literal).kind(), ValueKind::Object(_)),
    "Q.r's default is not an input object: {:?}",
    model.value(literal).kind()
  );
  let max = entries(model, literal)
    .into_iter()
    .find(|(name, _)| name == "max")
    .map(|(_, value)| model.value(value))
    .expect("Q.r's default has no entry for `max`");
  assert!(!max.written(), "the entry for `max` is written, not filled");
  let ValueKind::Int(int) = max.kind() else {
    panic!("the entry for `max` is not an integer: {:?}", max.kind());
  };
  assert_eq!(int.to_i128(), Some(10));
}

#[test]
fn a_literal_lists_its_filled_copies_in_field_order() {
  let analysis = ok("input P { a: Int = 3\n  b: Int! }\ninput Q { p: P = { b: 1 } }\n");
  let model = analysis.model();
  let listed: Vec<(String, Option<i128>, bool)> = entries(model, default(model, "Q", "p"))
    .into_iter()
    .map(|(name, id)| {
      let value = model.value(id);
      let ValueKind::Int(int) = value.kind() else {
        panic!("`{name}` is not an integer: {:?}", value.kind());
      };
      (name, int.to_i128(), value.written())
    })
    .collect();
  assert_eq!(
    listed,
    [
      (String::from("a"), Some(3), false),
      (String::from("b"), Some(1), true),
    ]
  );
}

#[test]
fn a_chain_of_filled_defaults_analyzes_at_the_depth_c4_uses() {
  // PG4: the model charges each copy of a default, so a chain's values grow with the square of
  // its depth. C4's deep-chain test generates this depth.
  const DEPTH: usize = 1_000;
  let mut schema = String::new();
  for level in 0..DEPTH - 1 {
    schema.push_str(&format!(
      "input I{level} {{ next: I{} = {{}} }}\n",
      level + 1
    ));
  }
  schema.push_str(&format!("input I{} {{ x: Int = 1 }}\n", DEPTH - 1));

  let analysis = ok(&schema);
  let model = analysis.model();
  let held: usize = (0..DEPTH - 1)
    .map(|level| values_held(model, default(model, &format!("I{level}"), "next")))
    .sum();
  // Printed with `--nocapture`: the hand-back records the depth and the sum.
  println!("PG4: depth {DEPTH}, values held by the defaults {held}");
  // About 500,500 (the exact count is DEPTH * (DEPTH + 1) / 2 - 1), well under `max_values`' 2^20.
  assert!(
    (400_000..=600_000).contains(&held),
    "the chain's defaults hold {held} values, not about 500,500"
  );
}

#[test]
fn the_drafts_one_of_that_names_itself_is_accepted() {
  ok("input Filter @oneOf { not: Filter\n  eq: String }\n");
}

#[test]
fn one_of_is_the_application_its_own_package_writes() {
  let analysis = ok("input Filter @oneOf { not: Filter\n  eq: String }\n");
  let model = analysis.model();
  let filter = model.def(type_def(model, "Filter"));
  let one_of = model.builtins().one_of();
  let application = filter
    .applications()
    .iter()
    .map(|id| model.application(*id))
    .find(|application| {
      matches!(application.directive(), Resolution::Resolved(directive) if directive == one_of)
    })
    .expect("Filter has no application of `@oneOf`");
  assert_eq!(
    analysis.sources().written_by(application.path_location()),
    Some(model.module(filter.module()).package()),
  );
}

#[test]
fn a_collections_key_is_non_null_and_its_value_keeps_its_nullness() {
  let analysis = ok(
    "input C { f: HashMap<string, Int>!\n  g: HashMap<string, Int!>!\n  s: BTreeSet<string>! }\n",
  );
  let model = analysis.model();
  // `member`'s type, as its collection's name and the arguments, each with its definition's name
  // and whether it is non-null.
  let arguments = |member: &str| -> (String, Vec<(String, bool)>) {
    let id = input_field(model, "C", member);
    let expr = model.member(id).ty().expect("the field has a type");
    let ty = model.ty(model.type_expr(expr).ty());
    let TyKind::Named(named) = ty.kind() else {
      panic!("`C.{member}` is not a named type: {:?}", ty.kind());
    };
    let args = named
      .args()
      .iter()
      .map(|arg| {
        let arg = model.ty(*arg);
        let TyKind::Named(inner) = arg.kind() else {
          panic!(
            "an argument of `C.{member}` is not a named type: {:?}",
            arg.kind()
          );
        };
        (model.def(inner.def()).name().to_owned(), arg.non_null())
      })
      .collect();
    (model.def(named.def()).name().to_owned(), args)
  };

  // Each argument, as its definition's name and whether it is non-null. The type of `Int` is the
  // definition `i32`: the interned type expands the scalar's name.
  let expected = |collection: &str, args: &[(&str, bool)]| {
    let args = args
      .iter()
      .map(|(name, non_null)| (name.to_string(), *non_null));
    (collection.to_string(), args.collect::<Vec<_>>())
  };
  assert_eq!(
    arguments("f"),
    expected("HashMap", &[("string", true), ("i32", false)])
  );
  assert_eq!(
    arguments("g"),
    expected("HashMap", &[("string", true), ("i32", true)])
  );
  assert_eq!(arguments("s"), expected("BTreeSet", &[("string", true)]));
}

#[test]
fn a_map_literals_null_value_is_held_as_null() {
  let analysis = ok("input M { v: HashMap<string, Int> = map!{\"a\" => null} }\n");
  let model = analysis.model();
  let ValueKind::Map(pairs) = model.value(default(model, "M", "v")).kind() else {
    panic!("M.v's default is no map");
  };
  assert_eq!(pairs.len(), 1);
  assert_eq!(model.value(pairs[0].1).kind(), ValueKind::Null);
}

#[test]
fn a_generic_inputs_defaults_are_kept_as_written() {
  let analysis = ok("input I<T = Int> { x: T = 1\n  l: [T] = [1] }\n");
  let model = analysis.model();
  let kind_of = |field: &str| {
    let value = model.value(default(model, "I", field));
    let ValueKind::Literal(literal) = value.kind() else {
      panic!(
        "`I.{field}`'s default is not kept as written: {:?}",
        value.kind()
      );
    };
    literal.kind()
  };
  assert_eq!(kind_of("x"), LiteralKind::Int);
  assert_eq!(kind_of("l"), LiteralKind::List);
}

#[test]
fn an_id_keeps_an_integer_as_an_integer() {
  let analysis = ok("input I { a: ID = 7 }\n");
  let model = analysis.model();
  let value = model.value(default(model, "I", "a"));
  let ValueKind::Int(int) = value.kind() else {
    panic!("`I.a`'s default is not an integer: {:?}", value.kind());
  };
  assert_eq!(int.to_i128(), Some(7));
}
