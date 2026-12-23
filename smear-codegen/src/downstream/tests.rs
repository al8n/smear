use smear_compiler::graphqlx::{Collection, Namespace, Tier};

use super::*;
use crate::{BaseNames, test_support::analyze_with_base};

/// The scalar `Money`, held by `Decimal`, at `Alloc`.
fn money() -> Scalar {
  Scalar::new("Money", "rust_decimal::Decimal", Tier::Alloc)
}

/// The line `money` starts with.
const MONEY: &str =
  "scalar Money @extern(lang: \"rust\", type: \"rust_decimal::Decimal\", tier: ALLOC)";

fn text(scalar: Scalar, options: &CodegenOptions) -> String {
  Downstream::new("query", options)
    .with_scalar(scalar)
    .text()
    .to_string()
}

#[test]
fn the_text_is_what_a_person_would_write() {
  let options = CodegenOptions::new();
  assert_eq!(text(money(), &options), format!("{MONEY}\n"));
  let head = "scalar Money";
  let tail = "@extern(lang: \"rust\", type: \"rust_decimal::Decimal\", tier: ALLOC)";
  let at = " @^::codegen::rust";
  let cases = [
    (
      money().with_description("A sum."),
      format!("\"A sum.\" {MONEY}"),
    ),
    (
      money().with_params(&["T", "U"]),
      format!("{head}<T, U> {tail}"),
    ),
    (
      money().with_map_key(),
      format!("{head} implements MapKey {tail}"),
    ),
    (
      money().with_collection(Collection::Map),
      format!("{head} @map {tail}{at}(collection: true)"),
    ),
    (
      money().with_collection(Collection::Set),
      format!("{head} @set {tail}{at}(collection: true)"),
    ),
    (
      money().with_view("&str", "q::view"),
      format!("{MONEY}{at}(view: \"&str\", via: \"q::view\")"),
    ),
    (
      money().with_const_view("&str", "q::view"),
      format!("{MONEY}{at}(view: \"&str\", via: \"q::view\", viaConst: true)"),
    ),
    (money().with_copy(), format!("{MONEY}{at}(copy: true)")),
    (
      money().with_literal("query::money"),
      format!("{MONEY}{at}(literal: \"query::money\")"),
    ),
    (
      money().with_const_literal("query::money"),
      format!("{MONEY}{at}(literal: \"query::money\", literalConst: true)"),
    ),
    (
      money()
        .with_description("A sum.")
        .with_params(&["T"])
        .with_map_key()
        .with_collection(Collection::Set)
        .with_const_view("&str", "q::view")
        .with_copy()
        .with_const_literal("query::money"),
      format!(
        "\"A sum.\" {head}<T> implements MapKey @set {tail}{at}(view: \"&str\", via: \
         \"q::view\", viaConst: true, copy: true, literal: \"query::money\", literalConst: true, \
         collection: true)"
      ),
    ),
  ];
  for (scalar, expected) in cases {
    assert_eq!(text(scalar, &options), format!("{expected}\n"));
  }

  let renamed =
    CodegenOptions::new().with_base_names(BaseNames::new().with_package("gen").with_rust("r"));
  assert_eq!(
    text(money().with_copy(), &renamed),
    format!("{MONEY} @^::gen::r(copy: true)\n")
  );
  let file = CodegenOptions::new().with_base_form(BaseForm::File);
  assert_eq!(
    text(money().with_copy(), &file),
    format!("{MONEY} @~::rust(copy: true)\n")
  );
}

#[test]
fn a_downstream_holds_its_parts_in_order() {
  let options = CodegenOptions::new();
  let empty = Downstream::new("query", &options);
  assert_eq!(
    (empty.package(), empty.file(), empty.text(), empty.routes()),
    ("query", "builtin.graphqlx", "", None)
  );
  let full = empty
    .with_scalar(money())
    .with_definitions("enum Unit { ONE }")
    .with_route("^::alloc::string", "String")
    .with_route("~::Money", "i64");
  assert_eq!(full.text(), format!("enum Unit {{ ONE }}\n{MONEY}\n"));
  assert_eq!(
    full.routes(),
    Some((
      "query-routes.graphqlx",
      "extend schema @repr(for: ^::alloc::string, lang: \"rust\", type: \"String\")\n\
       extend schema @repr(for: ~::Money, lang: \"rust\", type: \"i64\")\n"
    ))
  );
  assert_eq!(full.with_file("a.graphqlx").file(), "a.graphqlx");
  let file = CodegenOptions::new().with_base_form(BaseForm::File);
  assert_eq!(
    Downstream::new("query", &file).file(),
    "query-builtin.graphqlx"
  );
}

#[test]
fn a_string_is_escaped() {
  let raw = "a\"b\\c\nd\u{7}e";
  let escaped = "\"a\\\"b\\\\c\\u000Ad\\u0007e\"";
  let options = CodegenOptions::new();
  let scalar = Scalar::new("Odd", raw, Tier::Alloc).with_description(raw);
  let written = text(scalar, &options);
  assert_eq!(
    written,
    format!("{escaped} scalar Odd @extern(lang: \"rust\", type: {escaped}, tier: ALLOC)\n")
  );

  // The analysis reads the type back as it was given.
  let analysis = analyze_with_base(&[("schema.graphqlx", &written)], &options);
  let model = analysis.model();
  let odd = model.lookup(Namespace::Type, "^::app::Odd").expect("`Odd`");
  let types: Vec<&str> = model.def(odd).externs().map(|one| one.r#type()).collect();
  assert_eq!(types, [raw]);
}

#[test]
fn a_bad_name_panics_at_its_setter() {
  let options = CodegenOptions::new();
  let panics = |run: &dyn Fn(), setter: &str| {
    let payload = std::panic::catch_unwind(std::panic::AssertUnwindSafe(run))
      .expect_err("a bad name is refused");
    let message = payload.downcast_ref::<String>().expect("a message");
    assert!(message.contains(setter), "{message}");
  };
  panics(
    &|| {
      let _ = Downstream::new("a b", &options);
    },
    "Downstream::new",
  );
  panics(
    &|| {
      let _ = Scalar::new("a-b", "u8", Tier::Core);
    },
    "Scalar::new",
  );
  panics(
    &|| {
      let _ = money().with_params(&["1"]);
    },
    "Scalar::with_params",
  );
  for of in ["a b", "^:geo", "", "^::", "a::"] {
    panics(
      &|| {
        let _ = Downstream::new("query", &options).with_route(of, "u8");
      },
      "Downstream::with_route",
    );
  }
}
