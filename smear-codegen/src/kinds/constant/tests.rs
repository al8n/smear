use smear_compiler::graphqlx::{
  Analysis, Def, IntegerProvider, Layout, Limits, Options, Package, SourceFile, Tier,
  analyze as analyze_packages, schema,
};
use tokora::diagnostic::Diagnose;

use crate::{
  ArgumentOptions, CodegenOptions, DiagnosticKind, GenCx, Generator, Items, Output,
  test_support::{analyze, analyze_with_base, generate, generate_with},
};

fn options() -> CodegenOptions {
  CodegenOptions::new().with_waived([schema::MISSING_QUERY_ROOT_OPERATION_TYPE])
}

fn one(text: &str) -> Analysis {
  if text.contains("@rust") {
    let text = format!("use ^::codegen::rust\n{text}");
    return analyze_with_base(&[("schema.graphqlx", &text)], &options());
  }
  analyze(&[("schema.graphqlx", text)])
}

fn run(text: &str) -> Output {
  generate(&one(text), &options())
}

/// `output`'s file with no white space, which was written with nothing reported.
fn silent(output: &Output) -> String {
  assert!(
    output.diagnostics().is_empty(),
    "{:#?}",
    output.diagnostics()
  );
  let file = output.file().expect("a file");
  file.chars().filter(|char| !char.is_whitespace()).collect()
}

/// The one report of `output`, of `kind`: where it starts, its message, its help, and whether it has
/// a label. No file is written.
fn refused(output: &Output, kind: DiagnosticKind) -> (Option<usize>, String, String, bool) {
  assert!(output.file().is_none());
  let [report] = output.diagnostics().iter().collect::<Vec<_>>()[..] else {
    panic!("not one report: {:#?}", output.diagnostics());
  };
  assert_eq!(report.code(), kind.code(), "{report}");
  (
    report.primary().span().map(|span| span.start()),
    report.to_string(),
    report.help().unwrap_or_default().to_string(),
    report.labels() > 0,
  )
}

#[test]
fn a_constant_is_a_function_and_an_item_where_it_can() {
  let text = "<::packvec::Utf8Bytes>::from_static";
  let vec = "::std::vec::Vec<::core::primitive::i32>";
  let time = |constant: bool| {
    format!(
      "scalar Time @extern(lang: \"rust\", type: \"crate::Time\") \
       @rust(literal: \"crate::time\", literalConst: {constant})\n"
    )
  };
  let (still, moving) = (time(true), time(false));
  // What stands before the constant, the constant, its type, its value, and whether it is an item.
  let rows: [(&str, &str, &str, String, bool); 13] = [
    (
      "",
      "X: Int = 10",
      "::core::primitive::i32",
      "10i32".into(),
      true,
    ),
    (
      "",
      "X: Float = 0.1",
      "::core::primitive::f64",
      "0.1f64".into(),
      true,
    ),
    (
      "",
      "X: Boolean = true",
      "::core::primitive::bool",
      "true".into(),
      true,
    ),
    (
      "",
      "X: string = \"us-east-1\"",
      "::packvec::Utf8Bytes",
      format!("{text}(\"us-east-1\")"),
      true,
    ),
    (
      "",
      "X: id = 7",
      "::packvec::Utf8Bytes",
      format!("{text}(\"7\")"),
      true,
    ),
    (
      "",
      "X: Int = null",
      "::core::option::Option<::core::primitive::i32>",
      "::core::option::Option::None".into(),
      true,
    ),
    (
      "",
      "X: [Int!] = []",
      vec,
      "::std::vec::Vec::new()".into(),
      true,
    ),
    (
      "",
      "X: [Int!] = [1]",
      vec,
      "::std::vec![1i32]".into(),
      false,
    ),
    (
      "enum Color { RED }\n",
      "X: Color = RED",
      "super::app::Color",
      "super::app::Color::Red".into(),
      true,
    ),
    (
      "const LIMIT: Int = 10\n",
      "X: Int = const { LIMIT + 1 }",
      "::core::primitive::i32",
      "11i32".into(),
      true,
    ),
    // The outer `Option` alone is left out.
    (
      "",
      "X: [Int] = [null]",
      "::std::vec::Vec<::core::option::Option<::core::primitive::i32>>",
      "::std::vec![::core::option::Option::None]".into(),
      false,
    ),
    (
      &still,
      "X: Time = \"noon\"",
      "crate::Time",
      "const{crate::time(\"noon\")}".into(),
      true,
    ),
    (
      &moving,
      "X: Time = \"noon\"",
      "crate::Time",
      "crate::time(\"noon\")".into(),
      false,
    ),
  ];
  for (before, constant, ty, value, item) in rows {
    let file = silent(&run(&format!("{before}const {constant}\n")));
    let (own, function) = if item {
      (
        format!("pubconstX:{ty}={value};"),
        format!("pubconstfnx()->{ty}{{super::app::X}}"),
      )
    } else {
      (String::new(), format!("pubfnx()->{ty}{{{value}}}"))
    };
    assert!(file.contains(&own), "{constant}: no `{own}`: {file}");
    assert!(
      file.contains(&function),
      "{constant}: no `{function}`: {file}"
    );
    assert_eq!(file.contains("pubconstX:"), item, "{constant}: {file}");
    // The item of a packvec handle alone carries the allow its type asks for.
    let allowed = "#[allow(clippy::declare_interior_mutable_const)]pubconstX:";
    assert_eq!(
      file.contains(allowed),
      item && ty.contains("::packvec::"),
      "{constant}: {file}"
    );
  }

  let text =
    "scalar Time @extern(lang: \"rust\", type: \"crate::Time\")\nconst X: Time = \"noon\"\n";
  let (at, message, help, labelled) = refused(&run(text), DiagnosticKind::UnloweredValue);
  assert_eq!((at, labelled), (text.find("X:"), true));
  assert!(message.contains("the constant `X`"), "{message}");
  assert!(!help.contains("@rust(default:"), "{help}");
}

#[test]
fn a_constant_of_a_map_with_packvec_keys_answers_clippy() {
  for (constant, allowed) in [
    ("X: HashMap<string, Int> = map!{ \"a\" => 1 }", true),
    ("X: HashMap<string, Int> = map!{}", true),
    ("X: HashMap<Int, Int> = map!{ 1 => 1 }", false),
  ] {
    let file = silent(&run(&format!("const {constant}\n")));
    let allow = "#[allow(clippy::mutable_key_type)]pubfnx()";
    assert_eq!(file.contains(allow), allowed, "{constant}: {file}");
  }
}

#[test]
fn a_constants_names_are_values() {
  // A type has the other namespace of Rust's: here the enum and the constant's item share a name.
  silent(&run("const color: Int = 1\nenum COLOR { RED }\n"));

  let text = "const maxSize: Int = 1\nconst MAX_SIZE: Int = 2\n";
  let (at, _, help, labelled) = refused(&run(text), DiagnosticKind::NameCollision);
  assert_eq!((at, labelled), (text.find("MAX_SIZE"), true));
  assert!(
    help.contains("a constant takes no directive") && !help.contains("@rust"),
    "{help}"
  );

  // Both cases of a name with no letter are one name, which is the function's.
  let file = silent(&run("const _1: Int = 1\n"));
  assert!(
    file.contains("pubconstfn_1()->::core::primitive::i32{1i32}") && !file.contains("pubconst_1"),
    "{file}"
  );

  let file = silent(&run("const type: Int = 1\n"));
  assert!(
    file.contains("pubconstTYPE:") && file.contains("pubconstfnr#type()"),
    "{file}"
  );
}

#[test]
fn a_constant_meets_a_field() {
  let page = |name: &str| format!("input Page {{ n: Int! @rust(name: \"{name}\") }}\n");
  let limit = "const LIMIT: Int = 10\n";
  let text = format!("{limit}{}", page("LIMIT"));
  let (at, message, help, labelled) = refused(&run(&text), DiagnosticKind::NameCollision);
  let before = "use ^::codegen::rust\n".len();
  assert_eq!(
    (at, labelled),
    (text.find("n: Int!").map(|at| at + before), true)
  );
  assert!(message.contains("a parameter of `new`"), "{message}");
  assert_eq!(help, "give the field another Rust name");

  // A function is no pattern, and a constant of another module is not in scope.
  silent(&run(&format!("{limit}{}", page("limit"))));
  silent(&run(&format!(
    "{limit}mod other {{ use ^::codegen::rust\n{} }}\n",
    page("LIMIT")
  )));

  // An argument is a parameter too, of the `new` of its field's struct.
  let text = format!("{limit}type Q {{ f(a: Int @rust(name: \"LIMIT\")): Int }}\n");
  let on = options().with_arguments(Some(ArgumentOptions::new()));
  let (at, message, help, labelled) =
    refused(&generate(&one(&text), &on), DiagnosticKind::NameCollision);
  assert_eq!(
    (at, labelled),
    (text.find("a: Int").map(|at| at + before), true)
  );
  assert!(message.contains("the argument `a` of `Q.f`"), "{message}");
  assert_eq!(help, "give the argument another Rust name");
  silent(&run(&text));
}

/// The base, but that it writes no constant.
struct Quiet(CodegenOptions);

impl Generator for Quiet {
  type Options = CodegenOptions;

  fn options(&self) -> &CodegenOptions {
    &self.0
  }

  fn constant(&self, _cx: &mut GenCx<'_, '_>, _def: Def<'_>) -> Items {
    Items::new()
  }
}

#[test]
fn a_constant_a_hook_drops_is_no_error() {
  let text =
    "scalar Time @extern(lang: \"rust\", type: \"crate::Time\")\nconst X: Time = \"noon\"\n";
  let file = silent(&generate_with(&Quiet(options()), &one(text)));
  assert!(!file.contains("noon"), "{file}");
}

#[test]
fn a_constant_and_its_uses_agree() {
  let file = silent(&run(
    "input Opts { a: Int }\nconst O: Opts = { a: 1 }\ninput Q { o: Opts = O }\n",
  ));
  let value = "super::app::Opts::new().with_a(1i32)";
  assert!(
    file.contains(&format!("pubconstO:super::app::Opts={value};")),
    "{file}"
  );
  assert!(
    file.contains(&format!("::core::option::Option::Some({value})")),
    "{file}"
  );
}

#[test]
fn a_const_item_calls_only_const_news() {
  let file = |field: &str| {
    silent(&run(&format!(
      "input Page {{ {field} }}\nconst P: Page = {{}}\n"
    )))
  };
  let constant = file("limit: Int = 3");
  assert!(
    constant.contains("pubconstP:super::app::Page=super::app::Page::new();"),
    "{constant}"
  );
  let moving = file("sizes: [Int!]! = [1]");
  assert!(
    moving.contains("pubfnp()->super::app::Page{super::app::Page::new()}")
      && !moving.contains("pubconstP:"),
    "{moving}"
  );
}

#[test]
fn a_constants_type_reaches_a_bounded_parameter() {
  let file = silent(&run(
    "input Page<T> { first: T!  maybe: T }\ninput Opts { a: Int }\n\
     const P: Page<Opts> = { first: { a: 1 } }\n",
  ));
  assert!(
    file.contains("impl::vitrina::Nullness<self::Scope>forself::app::Opts"),
    "{file}"
  );
}

#[test]
fn a_computed_value_reaches_a_constructor_as_its_digits() {
  let text = "schema @repr(for: i128, lang: \"rust\", type: \"String\")\n\
                     @repr(for: i64, lang: \"rust\", type: \"String\") { query: Query }\n\
              type Query { ok: Int }\n\
              const BIG: i128 = const { 1 << 100 }\n\
              const LOW: i128 = const { 0 - BIG }\n\
              const PLAIN: i64 = 0x10\n\
              input I {\n\
                big: i128! = BIG\n\
                own: i128! = const { BIG + 1 }\n\
                small: i64! = const { 2 * 21 }\n\
                plain: i64! = PLAIN\n\
              }\n";
  let file = silent(&run(text));
  for (digits, times) in [
    // The constant, and the default that names it.
    ("1267650600228229401496703205376", 2),
    ("-1267650600228229401496703205376", 1),
    ("1267650600228229401496703205377", 1),
    ("42", 1),
    // One number is given as it is written.
    ("0x10", 2),
  ] {
    let call = format!("::std::string::String::from(\"{digits}\")");
    assert_eq!(file.matches(&call).count(), times, "{digits}: {file}");
  }
  assert!(!file.contains("<<"), "{file}");
}

#[test]
fn a_computed_value_past_every_primitive_is_its_digits() {
  let text = "schema @repr(for: u256, lang: \"rust\", type: \"String\") { query: Query }\n\
              type Query { ok: Int }\n\
              const WIDE: u256 = const { 1 << 200 }\n";
  let root: Package<&str> = Package::new("app", Layout::Flat, Tier::Std)
    .with_integers(IntegerProvider::numo())
    .with_files([SourceFile::new("schema.graphqlx", text)]);
  let analysis = analyze_packages(&root, &[], &Limits::new(), &Options::new());
  let file = silent(&generate(&analysis, &options()));
  let digits = "1606938044258990275541962092341162602522202993782792835301376";
  assert!(
    file.contains(&format!("::std::string::String::from(\"{digits}\")")),
    "{file}"
  );
}
