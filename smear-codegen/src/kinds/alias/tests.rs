use smear_compiler::graphqlx::{Analysis, DefId, Namespace, schema};
use syn::parse_quote;
use tokora::diagnostic::Diagnose;

use crate::{
  Base, CodegenOptions, DiagnosticKind, HeldType, Output, Plan,
  test_support::{analyze, analyze_with_base, generate, run_with},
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

/// `output`'s file with no white space, and with no comma before a closing bracket.
fn compact(output: &Output) -> String {
  let file = output
    .file()
    .unwrap_or_else(|| panic!("no file: {:#?}", output.diagnostics()));
  let file: String = file.chars().filter(|char| !char.is_whitespace()).collect();
  file.replace(",>", ">")
}

/// The same, of an output with nothing reported.
fn silent(output: &Output) -> String {
  assert!(
    output.diagnostics().is_empty(),
    "{:#?}",
    output.diagnostics()
  );
  compact(output)
}

/// Each report of `output`: its code, where it starts, its message and its help.
fn reports(output: &Output) -> Vec<(&'static str, Option<usize>, String, String)> {
  output
    .diagnostics()
    .iter()
    .map(|report| {
      (
        report.code().as_str(),
        report.primary().span().map(|span| span.start()),
        report.to_string(),
        report.help().unwrap_or_default().to_owned(),
      )
    })
    .collect()
}

fn def(analysis: &Analysis, name: &str) -> DefId {
  let found = analysis
    .model()
    .lookup(Namespace::Type, format!("^::app::{name}"));
  found.unwrap_or_else(|| panic!("no `{name}`"))
}

#[test]
fn an_alias_is_its_type_without_its_nullness() {
  let int = "::core::option::Option<::core::primitive::i32>";
  let rows = [
    (
      "type Ids = [id!]",
      "pubtypeIds=::std::vec::Vec<::packvec::Utf8Bytes>;".to_owned(),
    ),
    (
      "type Ids = [id!]!",
      "pubtypeIds=::std::vec::Vec<::packvec::Utf8Bytes>;".to_owned(),
    ),
    ("type U = User", "pubtypeU=super::app::User;".to_owned()),
    (
      "type Dict<K, V> = HashMap<K, V> where K: MapKey",
      "pubtypeDict<K,V>=::std::collections::HashMap<K,V>;".to_owned(),
    ),
    ("type Same<T> = T", "pubtypeSame<T>=T;".to_owned()),
    ("type Bare<T> = T!", "pubtypeBare<T>=T;".to_owned()),
    (
      "type Both<T> = HashMap<T, T> where T: MapKey",
      "pubtypeBoth<T>=::std::collections::HashMap<\
       <Tas::vitrina::Nullness<super::Scope>>::NonNull,T>;"
        .to_owned(),
    ),
    (
      "type Pair<A, B = Int> = HashMap<string, Two<A, B>>\ntype Two<X, Y> { x: X  y: Y }",
      format!(
        "pubtypePair<A,B={int}>=::std::collections::HashMap<::packvec::Utf8Bytes,\
         ::core::option::Option<super::app::Two<A,B>>>;"
      ),
    ),
    (
      "type Pair<A, B = Int> = HashMap<string, Two<A, B>>\ntype Two<X, Y> { x: X  y: Y! }",
      "pubtypePair<A,B=::core::primitive::i32>=".to_owned(),
    ),
    (
      "type color_map = [Int]",
      format!("#[allow(non_camel_case_types)]pubtypecolor_map=::std::vec::Vec<{int}>;"),
    ),
  ];
  for (alias, expected) in rows {
    let output = run(&format!("type User {{ id: ID! }}\n{alias}\n"));
    let file = silent(&output);
    assert!(
      file.contains(&expected),
      "{alias}: no `{expected}` in {file}"
    );
  }
}

#[test]
fn a_position_writes_the_type_out() {
  let output = run(
    "type Ids = [id!]\ntype Dict<K, V> = HashMap<K, V> where K: MapKey\n\
     type Q { ids: Ids  one: Ids!  counts: Dict<string, Int!>! }\n",
  );
  let file = silent(&output);
  let list = "::std::vec::Vec<::packvec::Utf8Bytes>";
  assert!(
    file.contains(&format!("ids:::core::option::Option<{list}>")),
    "{file}"
  );
  assert!(file.contains(&format!("one:{list}")), "{file}");
  assert!(
    file
      .contains("counts:::std::collections::HashMap<::packvec::Utf8Bytes,::core::primitive::i32>"),
    "{file}"
  );
  for name in ["app::Ids", "app::Dict"] {
    assert!(!file.contains(name), "{file}");
  }
}

#[test]
fn an_alias_rust_cannot_write_is_left_out() {
  for (alias, reason) in [
    (
      "type Ids<T> = [Int]",
      "does not name its type parameter `T`",
    ),
    ("type Ids = Mark", "`Mark`, a marker"),
    ("type Ids<T> = [Holder<T>]", "no value enum"),
  ] {
    let text = format!("interface Mark @marker\ninterface Holder<T> {{ v: T }}\n{alias}\n");
    let output = run(&text);
    let found = reports(&output);
    let [(code, at, message, _)] = found.as_slice() else {
      panic!("{alias}: not one report: {found:#?}");
    };
    assert_eq!(*code, DiagnosticKind::LeftOut.code().as_str(), "{alias}");
    assert_eq!(*at, text.find("Ids"), "{alias}");
    assert!(message.contains(reason), "{alias}: {message}");
    assert!(!compact(&output).contains("pubtype"), "{alias}");
  }

  // A scalar with no Rust type is an error, as at a position.
  let found = reports(&run("scalar Money\ntype Price = Money\n"));
  assert_eq!(found.len(), 1, "{found:#?}");
  assert_eq!(found[0].0, DiagnosticKind::UnmappedType.code().as_str());
}

#[test]
fn an_alias_meets_a_type() {
  let output = run("type Other @rust(name: \"Ids\") { a: Int }\ntype Ids = [Int]\n");
  assert!(output.file().is_none());
  let found = reports(&output);
  let [(code, _, _, help)] = found.as_slice() else {
    panic!("not one report: {found:#?}");
  };
  assert_eq!(*code, DiagnosticKind::NameCollision.code().as_str());
  assert!(!help.contains("@rust"), "{help}");
}

#[test]
fn a_schema_routes_through_an_alias() {
  let schema = |routes: &str| {
    format!(
      "scalar Decimal\ntype Money = Decimal\ntype Ids = [Int]\nschema {routes} {{ query: Query }}\n\
       type Query {{ a: Decimal! }}\n"
    )
  };
  let route = |of: &str, ty: &str| format!("@repr(for: {of}, lang: \"rust\", type: \"{ty}\")");
  let money = route("Money", "crate::Decimal");
  assert!(silent(&run(&schema(&money))).contains("a:crate::Decimal"));

  // One of the definition too, when the two are one type, and when they are not.
  let same = format!("{money} {}", route("Decimal", "crate::Decimal"));
  assert!(silent(&run(&schema(&same))).contains("a:crate::Decimal"));
  for (routes, part) in [
    (
      format!("{money} {}", route("Decimal", "crate::Other")),
      "two Rust types",
    ),
    (
      format!("{money} {}", route("Ids", "crate::Ids")),
      "`Ids`, which stands for a list",
    ),
  ] {
    let output = run(&schema(&routes));
    assert!(output.file().is_none(), "{routes}");
    let found = reports(&output);
    let unsupported = DiagnosticKind::Unsupported.code().as_str();
    assert!(
      found
        .iter()
        .any(|(code, _, message, _)| *code == unsupported && message.contains(part)),
      "{routes}: {found:#?}"
    );
  }
}

#[test]
fn an_alias_of_an_alias() {
  let file = silent(&run("type A = B\ntype B = [Int]\n"));
  for name in ["A", "B"] {
    let expected =
      format!("pubtype{name}=::std::vec::Vec<::core::option::Option<::core::primitive::i32>>;");
    assert!(file.contains(&expected), "{file}");
  }
}

#[test]
fn a_member_through_an_alias_is_named_by_it() {
  let output = run(
    "type User { a: Int }\ntype Repo { a: Int }\ntype Page<T> { v: T! }\n\
     type P = Page<User>\ntype Q<T> = Page<T>\nunion U = P | Q<Repo>\n",
  );
  let file = silent(&output);
  for expected in [
    "P(super::app::Page<super::app::User>)",
    "QRepo(super::app::Page<super::app::Repo>)",
  ] {
    assert!(file.contains(expected), "no `{expected}` in {file}");
  }
}

#[test]
fn a_union_of_aliases_is_told_by_what_they_stand_for() {
  let serde = options().with_serde(Some(crate::SerdeOptions::new()));
  let text = "type User { a: Int }\ntype Repo { a: Int }\ntype Someone = User\n\
              union Hit = Someone | Repo\ninput ByName { a: Int }\ntype Named = ByName\n\
              union Filter = Int | Named\n";
  let output = generate(&one(text), &serde);
  let file = silent(&output);
  assert!(
    file.contains("#[serde(rename=\"User\")]Someone(super::app::User)"),
    "{file}"
  );
  assert!(
    file.contains("#[serde(rename=\"named\")]Named(super::app::ByName)"),
    "{file}"
  );
}

#[test]
fn an_alias_alone_names_a_type() {
  let output = run(
    "type Page<T> { a: T!  b: T }\ntype User { id: ID! }\ntype S = Page<User>\n\
     enum Color implements MapKey { RED }\ntype M = BTreeMap<Color, Int>\n",
  );
  let file = silent(&output);
  assert!(
    file.contains("impl::vitrina::Nullness<self::Scope>forself::app::User"),
    "{file}"
  );
  assert!(file.contains("PartialOrd"), "{file}");

  // So does the default of a parameter that the alias passes on.
  let output = run(
    "type Page<T> { a: T!  b: T }\ntype User { id: ID! }\ntype S<T = User> = Page<T>\n\
     enum Color implements MapKey { RED }\ntype M<K = Color> = BTreeMap<K, Int> where K: MapKey\n",
  );
  let file = silent(&output);
  assert!(
    file.contains("impl::vitrina::Nullness<self::Scope>forself::app::User"),
    "{file}"
  );
  assert!(file.contains("PartialOrd"), "{file}");
}

#[test]
fn a_plan_and_an_alias() {
  let analysis = one("type Ids = [Int!]\ntype Q { ids: Ids! }\n");
  let mut plan = Plan::new(&analysis);
  plan.skip(def(&analysis, "Ids"));
  let output = run_with(&Base::new(options()), plan, &[], &analysis);
  let file = silent(&output);
  assert!(!file.contains("pubtype"), "{file}");
  assert!(
    file.contains("ids:::std::vec::Vec<::core::primitive::i32>"),
    "{file}"
  );

  let mut plan = Plan::new(&analysis);
  plan.hold_as(
    def(&analysis, "Ids"),
    HeldType::new(parse_quote!(crate::Ids)),
  );
  let output = run_with(&Base::new(options()), plan, &[], &analysis);
  let found = reports(&output);
  let [(code, _, _, help)] = found.as_slice() else {
    panic!("not one report: {found:#?}");
  };
  assert_eq!(*code, DiagnosticKind::ModelError.code().as_str());
  assert!(help.contains("what it stands for"), "{help}");
}

#[test]
fn an_object_implements_through_an_alias() {
  let output = run("interface Node { id: ID! }\ntype N = Node\ntype T implements N { id: ID! }\n");
  let file = silent(&output);
  assert!(
    file.contains("implsuper::app::Nodeforsuper::app::T{"),
    "{file}"
  );
  assert!(file.contains("pubtypeN=super::app::NodeValue;"), "{file}");
}
