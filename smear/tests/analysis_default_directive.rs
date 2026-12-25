//! A directive that states a field's default: that the model holds what `= …` gives, whichever way
//! the field wrote it; that the directive's argument quotes the value and judges nothing; that one
//! mistake is said once, and a second default too; which directives state one; and that it costs
//! what the native form costs.
#![cfg(all(any(feature = "std", feature = "alloc"), feature = "analysis"))]

use smear::{
  analysis::graphqlx::{
    Analysis, Diagnostic, DiagnosticKind, Layout, Limits, LiteralKind, MemberId, Model, Namespace,
    Options, Package, SourceFile, Tier, TyKind, ValueId, ValueKind, analyze, test_support,
  },
  diagnostic::{Diagnose, Location},
};

const NO_QUERY_ROOT: &str = "smear::schema::missing-query-root-operation-type";
const INVALID_ARGUMENT: &str = "smear::schema::invalid-directive-argument-value";
const DUPLICATE_USE: &str = "smear::schema::duplicate-directive-use";
const DUPLICATE_ARGUMENT: &str = "smear::schema::duplicate-directive-argument-use";
const DUPLICATE_DEFAULT: &str = DiagnosticKind::DuplicateDefault.code().as_str();

/// What every program here holds beside its own.
const SHARED: &str = "scalar Any\nscalar Money\nconst LIMIT: Int = 10\nenum Color { RED GREEN }\n\
                      type Circle { name: String!  fill: Color! = RED }\n\
                      directive @default(value: Any!) on FIELD_DEFINITION\n";

/// `text` as the one file of the root package, which names `directive` when it is given.
fn package<'t>(text: &'t str, directive: Option<&str>) -> Package<&'t str> {
  let package = Package::new("app", Layout::Flat, Tier::Std)
    .with_files([SourceFile::new("schema.graphqlx", text)]);
  match directive {
    Some(name) => package.with_default_directive(name),
    None => package,
  }
}

/// The analysis of `text`, whose package says that `@default` states a default.
fn stated(text: &str) -> Analysis {
  within(text, &Limits::new())
}

fn within(text: &str, limits: &Limits) -> Analysis {
  analyze(
    &package(text, Some("default")),
    &[],
    limits,
    &Options::new(),
  )
}

/// A program of [`SHARED`] and the type `Query`, whose field `f: ty` holds `rest`.
fn field(ty: &str, rest: &str) -> String {
  format!("{SHARED}type Query {{ f: {ty} {rest} }}\n")
}

/// The same field with the default `value`, written both ways.
fn both(ty: &str, value: &str) -> [String; 2] {
  [
    field(ty, &format!("= {value}")),
    field(ty, &format!("@default(value: {value})")),
  ]
}

fn reported(analysis: &Analysis) -> Vec<&Diagnostic> {
  analysis
    .diagnostics()
    .iter()
    .filter(|report: &&Diagnostic| report.code().as_str() != NO_QUERY_ROOT)
    .collect()
}

/// What `text` holds at `at`.
fn written(text: &str, at: Location) -> &str {
  at.span()
    .and_then(|span| text.get(span.start()..span.end()))
    .unwrap_or("")
}

/// Each report's code, and what it stands at.
fn codes<'t>(analysis: &Analysis, text: &'t str) -> Vec<(&'static str, &'t str)> {
  reported(analysis)
    .into_iter()
    .map(|report: &Diagnostic| (report.code().as_str(), written(text, report.primary())))
    .collect()
}

/// The field `name` of the object type or input object `owner`.
fn member(model: &Model, owner: &str, name: &str) -> MemberId {
  let def = model
    .lookup(Namespace::Type, format!("^::app::{owner}"))
    .unwrap_or_else(|| panic!("no `{owner}`"));
  let def = model.def(def);
  def
    .fields()
    .into_iter()
    .chain(def.input_fields())
    .find(|&member: &MemberId| model.member(member).name() == name)
    .unwrap_or_else(|| panic!("no `{owner}.{name}`"))
}

fn default(model: &Model) -> Option<ValueId> {
  model.member(member(model, "Query", "f")).default()
}

/// The value the first application on `member` gives its first argument.
fn argument(model: &Model, member: MemberId) -> ValueId {
  let application = model.member(member).applications()[0];
  model.application(application).arguments()[0].value()
}

/// `value` and what it holds: each one's kind and text, and whether an expression gave it.
fn shown(model: &Model, value: ValueId) -> String {
  let row = model.value(value);
  let all = |values: &[ValueId]| -> String {
    values
      .iter()
      .map(|&value: &ValueId| shown(model, value))
      .collect::<Vec<String>>()
      .join(", ")
  };
  let text = match row.kind() {
    ValueKind::Null => String::from("null"),
    ValueKind::Bool(flag) => flag.to_string(),
    ValueKind::Char(ch) => format!("{ch:?}"),
    ValueKind::Int(int) => format!("{:?}", int.to_i128()),
    ValueKind::Float(float) => format!("{:?}", float.to_f64()),
    ValueKind::String(text) => format!("{text:?}"),
    ValueKind::Bytes(bytes) => format!("b{bytes:?}"),
    ValueKind::Enum(of) => model.member(of.value()).name().to_owned(),
    ValueKind::List(items) => format!("[{}]", all(items)),
    ValueKind::Set(items) => format!("set {}", all(items)),
    ValueKind::Map(items) => items
      .iter()
      .map(|&(key, item): &(ValueId, ValueId)| {
        format!("{} => {}", shown(model, key), shown(model, item))
      })
      .collect(),
    ValueKind::Object(entries) => entries
      .iter()
      .map(|entry| {
        let name = model.member(entry.field()).name();
        format!("{name}: {}; ", shown(model, entry.value()))
      })
      .collect(),
    ValueKind::Literal(literal) => format!("{:?} `{}`", literal.kind(), literal.text()),
    other => format!("{other:?}"),
  };
  format!(
    "{text}{}{}",
    if row.expr().is_some() { " by expr" } else { "" },
    if row.typed().is_some() { " typed" } else { "" }
  )
}

/// Every form a default takes, each fitting its type, with the kind of literal it is.
const FORMS: &[(&str, &str, LiteralKind)] = &[
  ("Int!", "5", LiteralKind::Int),
  ("i64!", "0x10", LiteralKind::Int),
  ("Float!", "1.5", LiteralKind::Float),
  ("Boolean!", "true", LiteralKind::Boolean),
  ("String!", "\"a\"", LiteralKind::String),
  ("ID!", "7", LiteralKind::Int),
  ("char!", "'c'", LiteralKind::Char),
  ("bytes!", "\"a\"", LiteralKind::String),
  ("bytes!", "const { b\"a\" }", LiteralKind::Block),
  ("Money!", "\"12.50\"", LiteralKind::String),
  ("Money!", "{ units: 12 }", LiteralKind::Object),
  ("[Int!]!", "[1, 2]", LiteralKind::List),
  ("[Int!]!", "5", LiteralKind::Int),
  ("Color!", "GREEN", LiteralKind::Enum),
  ("HashSet<Int>!", "set!{ 1, 2 }", LiteralKind::Set),
  (
    "HashMap<string, Int>!",
    "map!{ \"a\" => 1 }",
    LiteralKind::Map,
  ),
  ("Circle!", "{ name: \"unit\" }", LiteralKind::Object),
  ("Int", "null", LiteralKind::Null),
  ("Int!", "LIMIT", LiteralKind::Enum),
  ("Int!", "const { LIMIT + 2 }", LiteralKind::Block),
  ("[Int!]!", "[1, LIMIT]", LiteralKind::List),
  ("Circle!", "Circle { name: \"unit\" }", LiteralKind::Object),
  ("u8!", "u8(5)", LiteralKind::Int),
];

#[test]
fn both_ways_give_one_model() {
  for &(ty, value, _) in FORMS {
    let [native, directive] = both(ty, value).map(|text: String| {
      let analysis = stated(&text);
      assert!(codes(&analysis, &text).is_empty(), "{text}");
      let model = analysis.model();
      let default = default(model).unwrap_or_else(|| panic!("no default: {text}"));
      // What it is, where it stands in the text, and its type.
      (
        shown(model, default),
        written(&text, model.value(default).location()).to_owned(),
        model.value(default).ty(),
      )
    });
    assert_eq!(native, directive, "{ty} = {value}");
  }
}

#[test]
fn the_argument_is_a_quotation() {
  for &(ty, value, kind) in FORMS {
    let [_, text] = both(ty, value);
    let analysis = stated(&text);
    let model = analysis.model();
    let quoted = model.value(argument(model, member(model, "Query", "f")));
    let ValueKind::Literal(literal) = quoted.kind() else {
      panic!("no literal: {text}: {:?}", quoted.kind());
    };
    assert_eq!((literal.text(), literal.kind()), (value, kind), "{text}");
    assert_eq!(written(&text, quoted.location()), value, "{text}");
    let TyKind::Named(of) = model.ty(quoted.ty()).kind() else {
      panic!("no named type: {text}");
    };
    assert_eq!(model.def(of.def()).name(), "Any", "{text}");
  }
}

#[test]
fn what_does_not_fit_is_said_once() {
  for (ty, value) in [
    ("Int!", "\"x\""),
    ("Int!", "null"),
    ("u8!", "300"),
    ("String!", "LIMIT"),
    ("Int!", "const { true }"),
    ("Int!", "MISSING"),
    ("Circle!", "{ name: 5 }"),
    ("Color!", "Nothing { a: 1 }"),
    // A width that no package supplies, which lowering refuses to read.
    ("Int", "1i500"),
  ] {
    let [native, directive] = both(ty, value);
    let expected = codes(&stated(&native), &native)
      .into_iter()
      .map(|(code, at)| (code, at.to_owned()))
      .collect::<Vec<_>>();
    let found = codes(&stated(&directive), &directive)
      .into_iter()
      .map(|(code, at)| (code, at.to_owned()))
      .collect::<Vec<_>>();
    assert!(!expected.is_empty(), "{native}");
    assert_eq!(found, expected, "{directive}");
  }
}

#[test]
fn a_field_states_one_default() {
  for value in ["2", "LIMIT", "null"] {
    let text = field("Int", &format!("= 1 @default(value: {value})"));
    let analysis = stated(&text);
    let at = format!("@default(value: {value})");
    assert_eq!(
      codes(&analysis, &text),
      [(DUPLICATE_DEFAULT, at.as_str())],
      "{text}"
    );
    let report = reported(&analysis)[0];
    assert_eq!(report.labels(), 1);
    let label = report.label(0).expect("the native default's label");
    assert_eq!(written(&text, label.location()), "1");
    let model = analysis.model();
    assert_eq!(
      default(model).map(|value: ValueId| shown(model, value)),
      Some(String::from("Some(1)"))
    );
  }

  // The first application's stands, and the rule on a directive applied twice reports the second.
  let text = field("Int", "@default(value: 1) @default(value: LIMIT)");
  let analysis = stated(&text);
  let found: Vec<&str> = codes(&analysis, &text)
    .into_iter()
    .map(|(code, _)| code)
    .collect();
  assert_eq!(found, [DUPLICATE_USE]);
  let model = analysis.model();
  assert_eq!(
    default(model).map(|value: ValueId| shown(model, value)),
    Some(String::from("Some(1)"))
  );

  // So does the first of an argument given twice, and the second is read as any argument is.
  let text = field("Int", "@default(value: 1, value: 2)");
  let analysis = stated(&text);
  let found: Vec<&str> = codes(&analysis, &text)
    .into_iter()
    .map(|(code, _)| code)
    .collect();
  assert_eq!(found, [DUPLICATE_ARGUMENT]);
  let model = analysis.model();
  assert_eq!(
    default(model).map(|value: ValueId| shown(model, value)),
    Some(String::from("Some(1)"))
  );
}

#[test]
fn only_a_named_directive_states_one() {
  let program = |definition: &str, value: &str, name: &str| {
    format!(
      "scalar Any\nconst LIMIT: Int = 10\n{definition}\n\
       type Query {{ f: Int @default({name}: {value}) }}\n"
    )
  };
  let plain = "directive @default(value: Any!) on FIELD_DEFINITION";
  for (definition, named, argument) in [
    (plain, None, "value"),
    (plain, Some("stated"), "value"),
    (plain, Some("Any"), "value"),
    (
      "directive @default(v: Any!) on FIELD_DEFINITION",
      Some("default"),
      "v",
    ),
    (
      "directive @default(value: Any!) repeatable on FIELD_DEFINITION",
      Some("default"),
      "value",
    ),
    (
      "directive @default<T = Int>(value: Any!) on FIELD_DEFINITION",
      Some("default"),
      "value",
    ),
  ] {
    let text = program(definition, "1", argument);
    let analysis = analyze(&package(&text, named), &[], &Limits::new(), &Options::new());
    let model = analysis.model();
    assert_eq!(default(model), None, "{text}");
    let directive = model
      .lookup(Namespace::Directive, "@^::app::default")
      .expect("`@default`");
    assert!(!model.def(directive).states_default(), "{text}");
  }

  // The argument is judged against its own type then, which takes no other type's constant.
  let text = program(plain, "LIMIT", "value");
  let analysis = analyze(&package(&text, None), &[], &Limits::new(), &Options::new());
  assert_eq!(codes(&analysis, &text), [(INVALID_ARGUMENT, "LIMIT")]);

  // A name is its own package's: the root names one that a dependency defines, and it says nothing.
  let base: Package<&str> =
    Package::new("base", Layout::Flat, Tier::Std).with_files([SourceFile::new(
      "base.graphqlx",
      "scalar Any\ndirective @default(value: Any!) on FIELD_DEFINITION\n",
    )]);
  let text = "type Query { f: Int @^::base::default(value: 1) }\n";
  let root = package(text, Some("default")).with_dependencies(["base"]);
  let analysis = analyze(&root, &[base], &Limits::new(), &Options::new());
  assert!(codes(&analysis, text).is_empty());
  assert_eq!(default(analysis.model()), None);
}

#[test]
fn a_dependency_names_its_own() {
  let base: Package<&str> = Package::new("base", Layout::Flat, Tier::Std)
    .with_files([SourceFile::new(
      "base.graphqlx",
      "scalar Any\ndirective @default(value: Any!) on FIELD_DEFINITION\n",
    )])
    .with_default_directive("default");
  for text in [
    "type Query { f: Int @^::base::default(value: 1) }\n",
    "use ^::base::default as initial\ntype Query { f: Int @initial(value: 1) }\n",
    // A module of its own may hold another of the name.
    "directive @default on OBJECT\ntype Query @default { f: Int @^::base::default(value: 1) }\n",
  ] {
    let root = package(text, None).with_dependencies(["base"]);
    let analysis = analyze(
      &root,
      core::slice::from_ref(&base),
      &Limits::new(),
      &Options::new(),
    );
    assert!(codes(&analysis, text).is_empty(), "{text}");
    let model = analysis.model();
    assert_eq!(
      default(model).map(|value: ValueId| shown(model, value)),
      Some(String::from("Some(1)")),
      "{text}"
    );
  }
}

#[test]
fn an_argument_and_an_input_field_have_their_own() {
  let text = "scalar Any\n\
              directive @default(value: Any!) on\n\
                FIELD_DEFINITION | ARGUMENT_DEFINITION | INPUT_FIELD_DEFINITION\n\
              type Query { f(a: Int @default(value: 1)): Int }\n\
              input I { x: Int @default(value: 1) }\n";
  let analysis = stated(text);
  assert!(codes(&analysis, text).is_empty());
  let model = analysis.model();
  let f = member(model, "Query", "f");
  let a = model.member(f).arguments().into_iter().next().expect("`a`");
  for of in [a, member(model, "I", "x")] {
    assert_eq!(model.member(of).default(), None);
    assert_eq!(shown(model, argument(model, of)), "Int `1`");
  }
  assert_eq!(model.member(f).default(), None);
}

#[test]
fn under_a_generic_definition() {
  let run = |default: &str| {
    let text = format!(
      "{SHARED}type P<T = Int> {{ x: [T!]! {default} }}\n\
       type Query {{ p: P<String>  q: P<Int> }}\n"
    );
    let analysis = stated(&text);
    let found: Vec<(&str, String)> = codes(&analysis, &text)
      .into_iter()
      .map(|(code, at)| (code, at.to_owned()))
      .collect();
    let model = analysis.model();
    let value = model.member(member(model, "P", "x")).default();
    (found, value.map(|value: ValueId| shown(model, value)))
  };
  for value in ["[1]", "[]", "[\"a\"]"] {
    let native = run(&format!("= {value}"));
    assert_eq!(run(&format!("@default(value: {value})")), native, "{value}");
  }
}

/// What an analysis of `text` within `limits` says, and the default it gives `Query.f`.
fn outcome(text: &str, limits: &Limits) -> (Vec<(&'static str, String)>, Option<String>) {
  let analysis = within(text, limits);
  let model = analysis.model();
  (
    codes(&analysis, text)
      .into_iter()
      .map(|(code, at)| (code, at.to_owned()))
      .collect(),
    default(model).map(|value: ValueId| shown(model, value)),
  )
}

#[test]
fn it_costs_what_the_native_form_costs() {
  for (ty, value) in [
    ("[Int!]!", "[1, 2, 3]"),
    ("[Int!]!", "5"),
    ("Int!", "const { LIMIT + 2 }"),
    ("Circle!", "{ name: \"unit\" }"),
    ("HashMap<string, Int>!", "map!{ \"a\" => 1 }"),
  ] {
    let [native, directive] = both(ty, value);
    let spent = test_support::spent(&stated(&native));
    for most in 0..=spent.values {
      let limits = Limits::new().with_max_values(most);
      assert_eq!(
        outcome(&directive, &limits),
        outcome(&native, &limits),
        "{most} values: {value}"
      );
    }
    for most in 0..=spent.value_steps {
      let limits = Limits::new().with_max_value_steps(most);
      assert_eq!(
        outcome(&directive, &limits),
        outcome(&native, &limits),
        "{most} steps: {value}"
      );
    }
  }
}

#[test]
fn another_application_first_changes_nothing() {
  let tag = "directive @tag(x: [Int!]  y: u8) on FIELD_DEFINITION\n";
  for (ty, value) in [("Int", "1"), ("Circle!", "Circle { name: \"unit\" }")] {
    let program = |applications: &str| format!("{tag}{}", field(ty, applications));
    let first = program(&format!(
      "@tag(x: [1, 2, 3], y: u8(4)) @default(value: {value})"
    ));
    let last = program(&format!(
      "@default(value: {value}) @tag(x: [1, 2, 3], y: u8(4))"
    ));
    let free = outcome(&first, &Limits::new());
    assert!(free.0.is_empty(), "{first}: {:?}", free.0);
    assert_eq!(outcome(&last, &Limits::new()), free, "{last}");
  }
}
