use smear_compiler::graphqlx::{Analysis, Def, DefId, MemberId, Model, Namespace, schema};
use syn::parse_quote;
use tokora::diagnostic::{Diagnose, Location};

use crate::{
  ArgumentOptions, Base, CodegenOptions, DiagnosticKind, GenCx, Generator, HeldType, Item, Items,
  Output, Plan,
  steps::counted,
  test_support::{analyze, analyze_with_base, begin_run, generate, run_with},
  tree,
  types::size::MAX_TYPES,
};

fn waive_query_root() -> CodegenOptions {
  CodegenOptions::new().with_waived([schema::MISSING_QUERY_ROOT_OPERATION_TYPE])
}

fn one(text: &str) -> Analysis {
  analyze(&[("schema.graphqlx", text)])
}

fn def(model: &Model, name: &str) -> DefId {
  model
    .lookup(Namespace::Type, format!("^::app::{name}"))
    .unwrap_or_else(|| panic!("no type `{name}`"))
}

/// The member `path` names: `Owner.member`, or `Owner.field.argument`.
fn member(model: &Model, path: &str) -> MemberId {
  let named = |ids: Vec<MemberId>, name: &str| {
    ids
      .into_iter()
      .find(|&id| model.member(id).name() == name)
      .unwrap_or_else(|| panic!("no member `{path}`"))
  };
  let mut parts = path.split('.');
  let owner = model.def(def(model, parts.next().expect("an owner")));
  let members = owner
    .fields()
    .into_iter()
    .chain(owner.input_fields())
    .chain(owner.enum_values())
    .collect();
  let found = named(members, parts.next().expect("a member"));
  parts.next().map_or(found, |argument| {
    named(
      model.member(found).arguments().into_iter().collect(),
      argument,
    )
  })
}

/// The run of the base over `analysis` that skips `skipped` and leaves `left_out` out.
fn planned(analysis: &Analysis, skipped: &[&str], left_out: &[&str]) -> Output {
  let model = analysis.model();
  let mut plan = Plan::new(analysis);
  for name in skipped {
    plan.skip(def(model, name));
  }
  for path in left_out {
    plan.leave_out(member(model, path));
  }
  run_with(&Base::new(waive_query_root()), plan, &[], analysis)
}

/// `output`'s file, which was written with nothing reported.
fn silent(output: &Output) -> &str {
  assert!(
    output.diagnostics().is_empty(),
    "{:#?}",
    output.diagnostics()
  );
  output.file().expect("a file")
}

/// Each report's code, place and message.
fn reports(output: &Output) -> Vec<(DiagnosticKind, Location, String)> {
  output
    .diagnostics()
    .iter()
    .map(|report| {
      let kind = DiagnosticKind::ALL
        .iter()
        .copied()
        .find(|kind| kind.code() == report.code())
        .expect("a code of the family");
      (kind, report.primary(), report.to_string())
    })
    .collect()
}

#[test]
fn a_member_left_out_is_nowhere_in_its_item() {
  let analysis = one("type Post { id: ID!  posts: Page }\nunion Page = Post\n");
  let output = planned(&analysis, &["Page"], &["Post.posts"]);
  let file = silent(&output);
  assert!(file.contains("pub struct Post"), "{file}");
  assert!(!file.contains("posts"), "{file}");
  assert!(!file.contains("Page"), "{file}");

  let output = planned(&analysis, &[], &[]);
  let file = silent(&output);
  assert!(
    file.contains("posts") && file.contains("pub enum Page"),
    "{file}"
  );
}

#[test]
fn a_member_left_out_claims_no_name() {
  let analysis = one("type T { a_b: Int  aB: Int }\n");
  assert_eq!(
    reports(&planned(&analysis, &[], &[]))[0].0,
    DiagnosticKind::NameCollision
  );
  silent(&planned(&analysis, &[], &["T.aB"]));
}

#[test]
fn a_member_left_out_closes_no_cycle() {
  let analysis = one("type A { b: B! }\ntype B { a: A! }\n");
  assert!(silent(&planned(&analysis, &[], &[])).contains("Box<"));
  assert!(!silent(&planned(&analysis, &[], &["B.a"])).contains("Box<"));
}

#[test]
fn a_member_left_out_bounds_no_parameter() {
  let analysis = one("type P<T> { a: T!  b: T }\n");
  let model = analysis.model();
  let mut plan = Plan::new(&analysis);
  plan.leave_out(member(model, "P.a"));
  let (tables, reported) = begin_run(&analysis, &waive_query_root(), &plan);
  assert!(reported.is_empty(), "{reported:#?}");
  assert!(tables.generics().bounded(def(model, "P")).is_empty());

  let output = planned(&analysis, &[], &["P.a"]);
  let file = silent(&output);
  assert!(!file.contains("Nullness<super::Scope>"), "{file}");
  assert!(file.contains("PhantomData<fn() -> (T,)>"), "{file}");
}

#[test]
fn every_member_left_out_is_a_struct_with_no_field() {
  let analysis = one("type T { a: Int!  b: Int }\n");
  let output = planned(&analysis, &[], &["T.a", "T.b"]);
  let file = silent(&output);
  assert!(file.contains("pub const fn new() -> Self"), "{file}");
}

#[test]
fn what_a_request_writes_cannot_be_left_out() {
  let analysis = one(
    "input Filter { limit: Int }\n\
     input Pick @oneOf { a: Int  b: Int }\n\
     enum Color { RED }\n\
     type Post { n(first: Int): Int }\n",
  );
  let model = analysis.model();
  let rows = [
    ("Filter.limit", "`limit` is left out of `Filter`"),
    ("Pick.a", "`a` is left out of `Pick`"),
    ("Color.RED", "would have no Rust value"),
    ("Post.n.first", "`first` is left out of `Post.n`"),
  ];
  let output = planned(&analysis, &[], &rows.map(|(path, _)| path));
  assert!(output.file().is_none());
  let reported = reports(&output);
  assert_eq!(reported.len(), rows.len(), "{reported:#?}");
  for (path, message) in rows {
    let at = model.member(member(model, path)).location();
    assert!(
      reported.iter().any(|(kind, place, text)| {
        *kind == DiagnosticKind::ModelError && *place == at && text.contains(message)
      }),
      "{path}: {reported:#?}"
    );
  }
}

#[test]
fn a_skipped_definition_is_silent_until_it_is_named() {
  let analysis = one("type Post { id: ID!  author: Author! }\ntype Author { id: ID! }\n");
  let output = planned(&analysis, &["Author"], &["Post.author"]);
  assert!(!silent(&output).contains("Author"));

  let output = planned(&analysis, &["Author"], &[]);
  let reported = reports(&output);
  let [(kind, at, message)] = reported.as_slice() else {
    panic!("not one report: {reported:#?}");
  };
  let model = analysis.model();
  let written = model
    .member(member(model, "Post.author"))
    .ty()
    .expect("a type");
  assert_eq!(*kind, DiagnosticKind::Unsupported);
  assert_eq!(*at, model.type_expr(written).location());
  assert!(message.contains("plan gives it no item"), "{message}");
}

/// The base, which adds what holds an `Author` beside it.
struct Refs(CodegenOptions);

impl Generator for Refs {
  type Options = CodegenOptions;

  fn options(&self) -> &CodegenOptions {
    &self.0
  }

  fn extra_items(&self, _cx: &mut GenCx<'_, '_>, def: Def<'_>) -> Items {
    if def.name() != "Author" {
      return Items::new();
    }
    let item = parse_quote!(
      #[derive(Debug, Clone)]
      pub struct AuthorRef;
    );
    Items::new().with(Item::syn(def.location(), item))
  }
}

#[test]
fn a_skipped_definition_has_what_stands_beside_it() {
  let analysis = one("type Post { id: ID!  author: Author! }\ntype Author { id: ID! }\n");
  let author = def(analysis.model(), "Author");
  let mut plan = Plan::new(&analysis);
  plan
    .skip(author)
    .hold_as(author, HeldType::beside(parse_quote!(AuthorRef)));
  let output = run_with(&Refs(waive_query_root()), plan, &[], &analysis);
  let file = silent(&output);
  assert_eq!(file.matches("pub struct AuthorRef;").count(), 1, "{file}");
  assert!(file.contains("author: super::app::AuthorRef"), "{file}");
  assert!(!file.contains("struct Author "), "{file}");
}

#[test]
fn an_interface_that_is_skipped_has_no_trait_to_implement() {
  let analysis = one("interface Node { id: ID! }\ntype Post implements Node { id: ID! }\n");
  let output = planned(&analysis, &["Node"], &[]);
  assert!(!silent(&output).contains("trait"));
  assert!(silent(&planned(&analysis, &[], &[])).contains("pub trait Node"));
}

#[test]
fn a_plan_of_another_analysis_is_refused() {
  // The first analysis has an error of the walk's own, which nothing reads.
  let text = "type T { a_b: Int  aB: Int }\n";
  let (analysis, other) = (one(text), one(text));
  let output = run_with(
    &Base::new(waive_query_root()),
    Plan::new(&other),
    &[],
    &analysis,
  );
  assert!(output.file().is_none());
  let model = analysis.model();
  let reported = reports(&output);
  let [(kind, at, message)] = reported.as_slice() else {
    panic!("not one report: {reported:#?}");
  };
  assert_eq!(*kind, DiagnosticKind::ModelError);
  assert_eq!(*at, tree::package_source(model, model.root_package()));
  assert!(message.contains("another analysis"), "{message}");
}

#[test]
fn an_empty_run_changes_nothing() {
  let directory = concat!(env!("CARGO_MANIFEST_DIR"), "/tests/golden");
  let options = waive_query_root();
  let mut read = 0;
  for entry in std::fs::read_dir(directory).expect("the goldens") {
    let path = entry.expect("an entry").path();
    if path
      .extension()
      .is_none_or(|extension| extension != "graphqlx")
    {
      continue;
    }
    let text = std::fs::read_to_string(&path).expect("a schema");
    let analysis = analyze_with_base(&[("schema.graphqlx", &text)], &options);
    let planned = run_with(
      &Base::new(options.clone()),
      Plan::new(&analysis),
      &[],
      &analysis,
    );
    assert_eq!(planned, generate(&analysis, &options), "{}", path.display());
    read += 1;
  }
  assert!(read > 0);
}

#[test]
fn a_left_out_member_past_the_ceiling_is_no_error() {
  let analysis = one(&format!(
    "type F<T, A = T, B = T> {{ v: T }}\ntype Q {{ id: ID!  v: {}Int{} }}\n",
    "F<".repeat(8),
    ">".repeat(8)
  ));
  assert_eq!(
    reports(&planned(&analysis, &[], &[]))[0].0,
    DiagnosticKind::Unsupported
  );
  let (output, steps) = counted(|| planned(&analysis, &[], &["Q.v"]));
  silent(&output);
  assert!(steps < 16 * MAX_TYPES as usize, "{steps} steps");
}

/// The run of the base over `analysis` with a struct for the arguments of each field, that skips `skipped`
/// and leaves `left_out` out.
fn with_arguments(analysis: &Analysis, skipped: &[&str], left_out: &[&str]) -> Output {
  let model = analysis.model();
  let mut plan = Plan::new(analysis);
  for name in skipped {
    plan.skip(def(model, name));
  }
  for path in left_out {
    plan.leave_out(member(model, path));
  }
  let options = waive_query_root().with_arguments(Some(ArgumentOptions::new()));
  run_with(&Base::new(options), plan, &[], analysis)
}

#[test]
fn a_field_left_out_keeps_its_arguments() {
  let analysis = one("type User { id: ID!  URLPath(first: Int! = 10): Int! }\n");
  let whole = with_arguments(&analysis, &[], &[]);
  let left = with_arguments(&analysis, &[], &["User.URLPath"]);
  // The struct of the arguments is behind the type's items, and the last of the file.
  let docs = "/// The arguments of `User.URLPath`.";
  let (user, arguments) = silent(&left).split_once(docs).expect("the struct");
  assert!(!user.contains("url_path"), "{user}");
  let (whole_user, whole_arguments) = silent(&whole).split_once(docs).expect("the struct");
  assert!(whole_user.contains("url_path"), "{whole_user}");
  assert!(
    arguments.contains("pub struct UserURLPathArgs"),
    "{arguments}"
  );
  assert_eq!(arguments, whole_arguments);
}

#[test]
fn a_skipped_type_has_no_arguments() {
  let analysis = one("type User { id: ID!  URLPath(first: Int! = 10): Int! }\n");
  let output = with_arguments(&analysis, &["User"], &[]);
  assert!(!silent(&output).contains("UserURLPathArgs"));
}
