use smear_compiler::graphqlx::{
  Analysis, Def, Layout, Limits, Namespace, Options, Package, SourceFile, Tier,
  analyze as analyze_packages, schema,
};
use syn::parse_quote;
use tokora::diagnostic::Diagnose;

use super::MAX_TYPES;
use crate::{
  ArgumentOptions, Base, CodegenOptions, DiagnosticKind, GenCx, Generator, HeldType, Items, Output,
  Plan,
  fragment::LIMIT,
  test_support::{analyze, generate, generate_with, run_with},
};

fn waive_query_root() -> CodegenOptions {
  CodegenOptions::new().with_waived([schema::MISSING_QUERY_ROOT_OPERATION_TYPE])
}

/// Runs `test` on the stack a build runs on.
fn on_a_builds_stack(test: fn()) {
  std::thread::Builder::new()
    .stack_size(crate::build::STACK)
    .spawn(test)
    .expect("the thread starts")
    .join()
    .expect("the test passes");
}

/// Asserts that `output` holds one error, `unsupported` with `message` at byte `at` of the schema,
/// and no file.
fn refused(output: &Output, at: usize, message: &str) {
  assert!(output.file().is_none());
  let [error] = output.diagnostics().iter().collect::<Vec<_>>()[..] else {
    panic!("not one report: {:#?}", output.diagnostics());
  };
  assert_eq!(error.code(), DiagnosticKind::Unsupported.code());
  assert_eq!(error.primary().span().map(|span| span.start()), Some(at));
  assert!(error.to_string().contains(message), "{error}");
  assert!(
    error.help().is_some_and(|help| help.contains("@repr(")),
    "{error:#?}"
  );
}

#[test]
fn what_a_held_definition_passes_is_read_for_its_size() {
  let text = format!(
    "type F<T, A = T> {{ v: T }}\ninterface Tag<X> @marker\n\
     type Big implements Tag<{}Int{}> {{ n: Int }}\ntype Q {{ big: Big }}\n",
    "F<".repeat(14),
    ">".repeat(14)
  );
  let analysis = analyze(&[("schema.graphqlx", &text)]);
  let model = analysis.model();
  let big = model.lookup(Namespace::Type, "^::app::Big").expect("`Big`");
  let mut plan = Plan::new(&analysis);
  plan
    .skip(big)
    .hold_as(big, HeldType::new(parse_quote!(crate::Big)));
  let output = run_with(&Base::new(waive_query_root()), plan, &[], &analysis);
  let at = text.find("Tag<F").expect("the entry");
  refused(&output, at, "");
}

/// `definitions` input objects, each naming the next at a type twice as large, and a literal nested
/// to the last, whose own type writes out two to the power of `definitions` types.
fn doubling(definitions: usize) -> String {
  let mut text = String::from("input Pair<A, B> { a: A  b: B }\n");
  for i in 1..definitions {
    text.push_str(&format!(
      "input P{i}<T> {{ n: Int  x: P{}<Pair<T, T>> }}\n",
      i + 1
    ));
  }
  text.push_str(&format!("input P{definitions}<T> {{ n: Int  v: T }}\n"));
  text.push_str(&format!(
    "input Root {{ p: P1<Int> = {}{{ n: 1 }}{} }}\n",
    "{ x: ".repeat(definitions - 1),
    " }".repeat(definitions - 1)
  ));
  text
}

#[test]
fn a_literal_at_the_ceiling_is_written_and_one_past_it_is_not() {
  on_a_builds_stack(|| {
    let definitions = MAX_TYPES.ilog2() as usize;
    assert_eq!(MAX_TYPES, 1 << definitions);
    let at_the_ceiling = analyze(&[("schema.graphqlx", &doubling(definitions))]);
    let output = generate(&at_the_ceiling, &waive_query_root());
    assert!(output.file().is_some(), "{:#?}", output.diagnostics());

    let text = doubling(definitions + 1);
    let past_it = analyze(&[("schema.graphqlx", &text)]);
    refused(
      &generate(&past_it, &waive_query_root()),
      text.find("{ n: 1 }").expect("the innermost literal"),
      "more than 1024 Rust types",
    );
  });
}

/// A field of a type with `params` arguments, and `tail` after the field.
fn wide(params: usize, tail: &str) -> String {
  let names: Vec<String> = (0..params).map(|i| format!("T{i}")).collect();
  format!(
    "type G<{}> {{ v: Int }}\ntype Q {{ g: G<{}> {tail} }}\n",
    names.join(", "),
    vec!["Int!"; params].join(", ")
  )
}

#[test]
fn a_position_at_the_ceiling_is_written_and_one_past_it_is_not() {
  on_a_builds_stack(|| {
    // The definition itself is one of the types.
    let ceiling = MAX_TYPES as usize - 1;
    let at_the_ceiling = analyze(&[("schema.graphqlx", &wide(ceiling, ""))]);
    let output = generate(&at_the_ceiling, &waive_query_root());
    assert!(output.file().is_some(), "{:#?}", output.diagnostics());

    let text = wide(ceiling + 1, "");
    let past_it = analyze(&[("schema.graphqlx", &text)]);
    refused(
      &generate(&past_it, &waive_query_root()),
      text.find("G<Int!").expect("the field's type"),
      "more than 1024 Rust types",
    );

    // Its own `@repr` writes another type, whose size nothing asks.
    let text = wide(ceiling + 1, "@repr(lang: \"rust\", type: \"crate::Alias\")");
    let mapped = analyze(&[("schema.graphqlx", &text)]);
    let output = generate(&mapped, &waive_query_root());
    assert!(output.file().is_some(), "{:#?}", output.diagnostics());
  });
}

/// A generator that writes the object `Q` alone.
struct OnlyQ(CodegenOptions);

impl Generator for OnlyQ {
  type Options = CodegenOptions;

  fn options(&self) -> &CodegenOptions {
    &self.0
  }

  fn object(&self, cx: &mut GenCx<'_, '_>, def: Def<'_>) -> Items {
    if def.name() == "Q" {
      cx.default_object(self, def)
    } else {
      Items::new()
    }
  }
}

/// A chain of `links` definitions, each with the one before for its parameter's default, and a
/// field of the last, whose type nests one level more than there are links.
fn chained(links: usize) -> (String, Analysis) {
  let mut text = String::from("type D1<T = Int> { n: Int }\n");
  for i in 2..=links {
    text.push_str(&format!("type D{i}<T = D{}> {{ n: Int }}\n", i - 1));
  }
  text.push_str(&format!("type Q {{ d: D{links} }}\n"));
  let root: Package<&str> = Package::new("app", Layout::Flat, Tier::Std)
    .with_files([SourceFile::new("schema.graphqlx", text.as_str())]);
  let limits = Limits::new()
    .with_max_generic_depth(1 << 10)
    .with_max_type_wrappers(1 << 10);
  let analysis = analyze_packages(&root, &[], &limits, &Options::new());
  (text, analysis)
}

#[test]
fn a_type_as_deep_as_the_stack_is_sized_for_is_written_and_one_level_more_is_not() {
  on_a_builds_stack(|| {
    let generator = OnlyQ(waive_query_root());
    let (_, at_the_limit) = chained(LIMIT - 1);
    let output = generate_with(&generator, &at_the_limit);
    assert!(output.file().is_some(), "{:#?}", output.diagnostics());

    let (text, past_it) = chained(LIMIT);
    refused(
      &generate_with(&generator, &past_it),
      text.rfind(&format!("D{LIMIT}")).expect("the field's type"),
      "more than 256 levels deep",
    );
  });
}

#[test]
fn an_argument_past_the_ceiling_is_refused_where_a_struct_holds_it() {
  let text = format!(
    "input F<T, A = T, B = T> {{ v: T }}\ntype Q {{ f(in: {}Int{}): Int }}\n",
    "F<".repeat(8),
    ">".repeat(8)
  );
  let analysis = analyze(&[("schema.graphqlx", &text)]);
  let options = waive_query_root().with_arguments(Some(ArgumentOptions::new()));
  refused(
    &generate(&analysis, &options),
    text.find("F<F<").expect("the argument's type"),
    "more than 1024 Rust types",
  );
  let output = generate(&analysis, &waive_query_root());
  assert!(output.file().is_some(), "{:#?}", output.diagnostics());
}
