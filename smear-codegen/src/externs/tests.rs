use core::cell::RefCell;
use std::panic::{AssertUnwindSafe, catch_unwind};

use quote::ToTokens;
use smear_compiler::graphqlx::{Def, DefId, Member, MemberId, Model, Namespace};
use syn::{Path, Type, parse_quote};
use tokora::diagnostic::{Diagnose, Location};
use vitrina_codegen::{FieldModel, VariantModel};

use super::ExternPackage;
use crate::{
  Base, CodegenOptions, DiagnosticKind, GenCx, Generator, HeldType, Items, Output, Place, Plan,
  driver::Tables,
  test_support::{analyze_all, begin, generate, generate_with, run_with, stating},
  tree,
  types::compact,
};

fn def(model: &Model, canonical: &str) -> DefId {
  model
    .lookup(Namespace::Type, canonical)
    .unwrap_or_else(|| panic!("no type `{canonical}`"))
}

fn field(model: &Model, owner: &str, name: &str) -> MemberId {
  let owner = model.def(def(model, owner));
  owner
    .fields()
    .into_iter()
    .chain(owner.input_fields())
    .find(|&id| model.member(id).name() == name)
    .unwrap_or_else(|| panic!("no field `{name}`"))
}

fn assert_field(tables: &Tables, model: &Model, name: &str, expected: Type) {
  let ty = tables
    .field_type(field(model, "^::app::Filter", name))
    .unwrap_or_else(|| panic!("no type for `{name}`"));
  assert_eq!(
    ty.ty().to_token_stream().to_string(),
    expected.to_token_stream().to_string(),
    "{name}"
  );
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

/// Asserts that `output` holds one report, of `kind`, whose text holds `message`, and no file; and
/// answers where it stands.
fn refused(output: &Output, kind: DiagnosticKind, message: &str) -> Location {
  assert!(output.file().is_none(), "{message}");
  let [report] = output.diagnostics().iter().collect::<Vec<_>>()[..] else {
    panic!("{message}: not one report: {:#?}", output.diagnostics());
  };
  assert_eq!(report.code(), kind.code(), "{message}");
  assert!(report.to_string().contains(message), "{report}");
  report.primary()
}

#[test]
fn who_may_say_where_a_packages_items_are() {
  let analysis = analyze_all(&[
    ("app", "input Filter { m: ^::ops::Mark }\n"),
    ("ops", "input Mark { n: Int }\n"),
  ]);
  let model = analysis.model();
  let mark = def(model, "^::ops::Mark");
  let filter = def(model, "^::app::Filter");

  // A supplied package is elsewhere, and stating it twice at one path says one thing.
  let options = stating(&[("ops", "::ops_items"), ("ops", "::ops_items")]);
  let (tables, reported) = begin(&analysis, &options);
  assert!(reported.is_empty(), "{reported:#?}");
  assert_eq!(tables.outline().place(mark), Place::OtherCrate);
  let path = tables.tree().path_to(model, None, mark).expect("a path");
  assert_eq!(
    compact(&path.to_token_stream().to_string()),
    "::ops_items::Mark"
  );

  // The root's items are written all the same, and named by relative paths.
  let options = stating(&[("app", "::app_items"), ("ops", "::ops_items")]);
  let (tables, reported) = begin(&analysis, &options);
  assert!(reported.is_empty(), "{reported:#?}");
  assert_eq!(tables.outline().place(filter), Place::Here);
  let path = tables.tree().path_to(model, None, filter).expect("a path");
  assert_eq!(
    compact(&path.to_token_stream().to_string()),
    "self::app::Filter"
  );

  let root = tree::package_source(model, model.root_package());
  let ops = model
    .packages()
    .into_iter()
    .find(|&package| model.package(package).name() == "ops")
    .expect("`ops`");
  for (packages, message, at) in [
    (
      &[("opz", "::ops_items")][..],
      "this program has no such package",
      root,
    ),
    (
      &[("core", "::core")][..],
      "this program has no such package",
      root,
    ),
    (
      &[("ops", "::a"), ("ops", "::b")][..],
      "are at `::a`, and at `::b`",
      tree::package_source(model, ops),
    ),
  ] {
    let output = generate(&analysis, &stating(packages));
    assert_eq!(refused(&output, DiagnosticKind::ModelError, message), at);
  }
}

#[test]
fn a_path_the_tree_cannot_name_everywhere_panics() {
  let stated = |path: &str| {
    let path: Path = syn::parse_str(path).expect("a path");
    catch_unwind(AssertUnwindSafe(|| ExternPackage::new("ops", path)))
  };
  for path in ["ops::items", "self::ops", "super::ops", "::ops<u8>"] {
    assert!(stated(path).is_err(), "{path}");
  }
  let taken = stated("crate::ops").expect("a path from the crate");
  assert_eq!(taken.package(), "ops");
  let path: Path = parse_quote!(crate::ops);
  assert_eq!(taken.path(), path);
}

/// A generator that records the package and the name of each definition a hook is called for, and
/// what the context answers for `Mark` at the end.
struct Recorder {
  options: CodegenOptions,
  called: RefCell<Vec<String>>,
  answered: RefCell<Vec<String>>,
}

impl Recorder {
  fn record(&self, model: &Model, def: Def<'_>) {
    let package = model.package(super::package_of(model, def)).name();
    self
      .called
      .borrow_mut()
      .push(format!("{package}::{}", def.name()));
  }
}

impl Generator for Recorder {
  type Options = CodegenOptions;

  fn options(&self) -> &CodegenOptions {
    &self.options
  }

  fn input_object(&self, cx: &mut GenCx<'_, '_>, def: Def<'_>) -> Items {
    self.record(cx.model(), def);
    cx.default_input_object(self, def)
  }

  fn union(&self, cx: &mut GenCx<'_, '_>, def: Def<'_>) -> Items {
    self.record(cx.model(), def);
    cx.default_union(self, def)
  }

  fn enumeration(&self, cx: &mut GenCx<'_, '_>, def: Def<'_>) -> Items {
    self.record(cx.model(), def);
    cx.default_enum(self, def)
  }

  fn field(&self, cx: &mut GenCx<'_, '_>, owner: Def<'_>, field: Member<'_>) -> Option<FieldModel> {
    self.record(cx.model(), owner);
    cx.default_field(self, owner, field)
  }

  fn enum_value(
    &self,
    cx: &mut GenCx<'_, '_>,
    owner: Def<'_>,
    value: Member<'_>,
  ) -> Option<VariantModel> {
    self.record(cx.model(), owner);
    cx.default_enum_value(self, owner, value)
  }

  fn extra_items(&self, cx: &mut GenCx<'_, '_>, def: Def<'_>) -> Items {
    self.record(cx.model(), def);
    Items::new()
  }

  fn program(&self, cx: &mut GenCx<'_, '_>, model: &Model) -> Items {
    let mark = def(model, "^::ops::Mark");
    let path = cx.path_to(mark).expect("a path");
    *self.answered.borrow_mut() = vec![
      compact(&path.to_token_stream().to_string()),
      cx.rust_name(mark).expect("a name").to_string(),
      cx.members(mark).len().to_string(),
      format!("{:?}", cx.place(mark)),
    ];
    Items::new()
  }
}

#[test]
fn no_hook_sees_a_definition_of_a_stated_package() {
  let analysis = analyze_all(&[
    ("app", "input Filter { m: ^::ops::Mark }\n"),
    (
      "ops",
      "input Mark { n: Int  s: Stamp }\n\
       enum Order { ASC }\n\
       union Either<A, B> = A | B\n\
       scalar Stamp @extern(lang: \"rust\", type: \"::t::Stamp\")\n",
    ),
  ]);
  let recorder = Recorder {
    options: stating(&[("ops", "::ops_items")]),
    called: RefCell::default(),
    answered: RefCell::default(),
  };
  silent(&generate_with(&recorder, &analysis));
  let called = recorder.called.borrow();
  assert!(called.iter().any(|name| name == "app::Filter"));
  assert!(
    !called.iter().any(|name| name.starts_with("ops::")),
    "{called:?}"
  );
  assert_eq!(
    *recorder.answered.borrow(),
    ["::ops_items::Mark", "Mark", "2", "OtherCrate"]
  );
}

#[test]
fn a_stated_package_claims_no_module() {
  let analysis = analyze_all(&[
    ("app", "input Filter { a: ^::ops::A  b: ^::Ops::B }\n"),
    ("ops", "input A { n: Int }\n"),
    ("Ops", "input B { n: Int }\n"),
  ]);
  refused(
    &generate(&analysis, &stating(&[])),
    DiagnosticKind::NameCollision,
    "`ops`",
  );
  silent(&generate(&analysis, &stating(&[("ops", "::ops_items")])));
}

#[test]
fn a_shipped_item_names_only_items_that_are_held() {
  let shop = (
    "shop",
    "input Cart { a: ^::money::Amount<Int>  b: ^::money::Amount<Int> }\n",
  );
  let money = ("money", "input Amount<T> { v: T! }\n");
  let consumer = analyze_all(&[("app", "input Filter { c: ^::shop::Cart }\n"), shop, money]);
  let named = "`Cart`, whose items other crates name at `::shop_items`, names `Amount`";
  let at = refused(
    &generate(&consumer, &stating(&[("shop", "::shop_items")])),
    DiagnosticKind::ModelError,
    named,
  );
  let model = consumer.model();
  let written = model
    .member(field(model, "^::shop::Cart", "a"))
    .ty()
    .expect("a type");
  assert_eq!(at, model.type_expr(written).location());

  let root = analyze_all(&[shop, money]);
  refused(
    &generate(&root, &stating(&[("shop", "::shop_items")])),
    DiagnosticKind::ModelError,
    named,
  );

  let both = stating(&[("shop", "::shop_items"), ("money", "::money_items")]);
  for analysis in [consumer, root] {
    silent(&generate(&analysis, &both));
  }
}

#[test]
fn a_shipped_scalar_is_spelled_from_outside() {
  let scalar = |ty: &str| {
    format!("scalar Stamp @extern(lang: \"rust\", type: \"{ty}\")\ninput Mark {{ n: Int }}\n")
  };
  let filter = "input Filter { at: ^::ops::Stamp }\n";
  let outside = "::ops_items";
  for (ty, path, message) in [
    (
      "Vec<crate::Stamp>",
      outside,
      "there `crate` is another crate",
    ),
    ("StampImpl", outside, "read from another module"),
    ("super::Stamp", outside, "read from another module"),
    ("super::Stamp", "crate::ops", "read from another module"),
  ] {
    let ops = scalar(ty);
    let ops = ops.as_str();
    let consumer = analyze_all(&[("app", filter), ("ops", ops)]);
    let root = analyze_all(&[("ops", ops)]);
    for analysis in [consumer, root] {
      let at = refused(
        &generate(&analysis, &stating(&[("ops", path)])),
        DiagnosticKind::InvalidRustType,
        message,
      );
      assert_eq!(
        at.span().map(|span| span.start()),
        ops.find("type: "),
        "{ty}"
      );
    }
  }

  for (ty, statement) in [
    ("::ops_items::Stamp", Some(outside)),
    ("::std::vec::Vec<jiff::Timestamp>", Some(outside)),
    ("crate::Stamp", Some("crate::ops")),
    ("crate::Stamp", None),
  ] {
    let ops = scalar(ty);
    let ops = ops.as_str();
    let analysis = analyze_all(&[("app", filter), ("ops", ops)]);
    let stated: Vec<_> = statement.map(|path| ("ops", path)).into_iter().collect();
    silent(&generate(&analysis, &stating(&stated)));
  }

  // The schema of this run maps it, so its own type stands nowhere in the file.
  let ops = scalar("crate::Stamp");
  let ops = ops.as_str();
  let analysis = analyze_all(&[
    (
      "app",
      "use ^::ops::Stamp\n\
       schema @repr(for: Stamp, lang: \"rust\", type: \"crate::Mine\") { query: Query }\n\
       type Query { at: Stamp }\n",
    ),
    ("ops", ops),
  ]);
  silent(&generate(&analysis, &stating(&[("ops", outside)])));
}

/// The base, but for the field `like`, which it drops.
struct NoLike(CodegenOptions);

impl Generator for NoLike {
  type Options = CodegenOptions;

  fn options(&self) -> &CodegenOptions {
    &self.0
  }

  fn field(&self, cx: &mut GenCx<'_, '_>, owner: Def<'_>, field: Member<'_>) -> Option<FieldModel> {
    if field.name() == "like" {
      return None;
    }
    cx.default_field(self, owner, field)
  }
}

#[test]
fn a_default_builds_no_struct_that_is_elsewhere() {
  let ops = ("ops", "mod text { input Like { pattern: String! } }\n");
  let app = "input Filter { like: ^::ops::text::Like = { pattern: \"a\" } }\n";
  let analysis = analyze_all(&[("app", app), ops]);
  let options = stating(&[("ops", "::ops_items")]);
  let at = refused(
    &generate(&analysis, &options),
    DiagnosticKind::UnloweredValue,
    "whose item is elsewhere, at `::ops_items::text::Like`",
  );
  assert_eq!(at.span().map(|span| span.start()), app.find("{ pattern"));
  silent(&generate_with(&NoLike(options.clone()), &analysis));

  let analysis = analyze_all(&[
    ("app", "input Filter { like: ^::ops::text::Like = null }\n"),
    ops,
  ]);
  silent(&generate(&analysis, &options));
}

#[test]
fn a_deprecated_value_of_an_extern_enum_is_allowed() {
  let analysis = analyze_all(&[
    ("app", "input Filter { order: ^::ops::Order = ASC }\n"),
    ("ops", "enum Order { ASC @deprecated  DESC }\n"),
  ]);
  let output = generate(&analysis, &stating(&[("ops", "::ops_items")]));
  let file = silent(&output);
  assert!(file.contains("::ops_items::Order::Asc"), "{file}");
  assert!(file.contains("#[allow(deprecated)]"), "{file}");
}

#[test]
fn an_enum_keyed_through_an_extern_item_is_ordered() {
  let analysis = analyze_all(&[
    (
      "app",
      "enum Color implements MapKey { RED }\ninput Filter { i: ^::ops::Index<Color!> }\n",
    ),
    (
      "ops",
      "input Index<T> where T: MapKey { by: BTreeMap<T, Int>! }\n",
    ),
  ]);
  let (tables, reported) = begin(&analysis, &stating(&[("ops", "::ops_items")]));
  assert!(reported.is_empty(), "{reported:#?}");
  assert!(tables.ordered_enum(def(analysis.model(), "^::app::Color")));
}

#[test]
fn a_list_in_an_extern_item_needs_no_box() {
  let analysis = analyze_all(&[
    ("app", "input Node { page: ^::ops::Page<Node> }\n"),
    ("ops", "input Page<T> { items: [T!]! }\n"),
  ]);
  let output = generate(&analysis, &stating(&[("ops", "::ops_items")]));
  let file = silent(&output);
  assert!(!file.contains("Box<"), "{file}");
}

#[test]
fn a_member_past_the_ceiling_in_a_stated_root_is_refused_left_out_or_not() {
  let analysis = analyze_all(&[(
    "app",
    "type F<T, A = T, B = T> { v: T }\n\
     type Filter { id: ID!  v: F<F<F<F<F<F<F<F<Int>>>>>>>> }\n",
  )]);
  let base = Base::new(stating(&[("app", "::app_items")]));
  let mut plan = Plan::new(&analysis);
  plan.leave_out(field(analysis.model(), "^::app::Filter", "v"));
  for plan in [Plan::new(&analysis), plan] {
    refused(
      &run_with(&base, plan, &[], &analysis),
      DiagnosticKind::Unsupported,
      "more than 1024 Rust types",
    );
  }
}

#[test]
fn a_stated_package_is_named_and_not_written() {
  let app = "input Filter {\n\
               name: ^::ops::Equal<String>\n\
               like: ^::ops::text::Like!\n\
               slot: ^::ops::Slot<Int>!\n\
               order: ^::ops::Order = DESC\n\
               all: ^::ops::Each<Filter>\n\
             }\n";
  let ops = "use ^::codegen::rust\n\
             enum Order { ASC  DESC @rust(name: \"Down\") }\n\
             input Equal<T> { eq: T!  any: [T!] }\n\
             input Slot<T> { value: T }\n\
             input Each<F> { all: F! }\n\
             mod text { input Like { pattern: String! } }\n";
  let analysis = analyze_all(&[("app", app), ("ops", ops)]);
  let model = analysis.model();
  let options = stating(&[("ops", "::ops_items")]);
  let (tables, reported) = begin(&analysis, &options);
  assert!(reported.is_empty(), "{reported:#?}");
  for (name, expected) in [
    (
      "name",
      parse_quote!(::core::option::Option<::ops_items::Equal<::packvec::Utf8Bytes>>),
    ),
    ("like", parse_quote!(::ops_items::text::Like)),
    (
      "slot",
      parse_quote!(::ops_items::Slot<::core::option::Option<::core::primitive::i32>>),
    ),
    (
      "order",
      parse_quote!(::core::option::Option<::ops_items::Order>),
    ),
    (
      "all",
      parse_quote!(
        ::core::option::Option<::std::boxed::Box<::ops_items::Each<super::app::Filter>>>
      ),
    ),
  ] {
    assert_field(&tables, model, name, expected);
  }
  let output = generate(&analysis, &options);
  let file = silent(&output);
  assert!(!file.contains("mod ops"), "{file}");
  assert!(file.contains("::ops_items::Order::Down"), "{file}");
  assert!(file.contains("pub const fn new("), "{file}");

  let options = stating(&[]);
  let (tables, reported) = begin(&analysis, &options);
  assert!(reported.is_empty(), "{reported:#?}");
  assert_field(
    &tables,
    model,
    "name",
    parse_quote!(
      ::core::option::Option<super::ops::Equal<::core::option::Option<::packvec::Utf8Bytes>>>
    ),
  );
  assert!(silent(&generate(&analysis, &options)).contains("pub mod ops"));
}

#[test]
fn a_route_of_ours_says_nothing_inside_a_stated_package() {
  let analysis = analyze_all(&[
    (
      "app",
      "use ^::ops::Wrapper\n\
       schema @repr(for: Wrapper, lang: \"rust\", type: \"crate::W\") { query: Query }\n\
       type Query { ok: Int }\n\
       input Filter { u: ^::ops::Uses<String>! }\n",
    ),
    (
      "ops",
      "input Wrapper<T> { v: T! }\ninput Uses<T> { w: Wrapper<T> }\n",
    ),
  ]);
  let (tables, reported) = begin(&analysis, &stating(&[("ops", "::ops_items")]));
  assert!(reported.is_empty(), "{reported:#?}");
  assert_field(
    &tables,
    analysis.model(),
    "u",
    parse_quote!(::ops_items::Uses<::packvec::Utf8Bytes>),
  );
}

#[test]
fn a_presence_in_a_stated_package_asks_for_a_nullable_argument() {
  let ops = (
    "ops",
    "use ^::codegen::rust\ninput D<T> { x: T @rust(presence: true) }\n",
  );
  let options = stating(&[("ops", "::ops_items")]);
  let analysis = analyze_all(&[("app", "input Filter { d: ^::ops::D<Int> }\n"), ops]);
  let (tables, reported) = begin(&analysis, &options);
  assert!(reported.is_empty(), "{reported:#?}");
  assert_field(
    &tables,
    analysis.model(),
    "d",
    parse_quote!(::core::option::Option<::ops_items::D<::core::primitive::i32>>),
  );

  let app = "input Filter { d: ^::ops::D<Int!> }\n";
  let at = refused(
    &generate(&analyze_all(&[("app", app), ops]), &options),
    DiagnosticKind::Unsupported,
    "this argument is non-null",
  );
  assert_eq!(at.span().map(|span| span.start()), app.find("Int!"));
}

#[test]
fn a_struct_that_holds_another_crates_union_has_no_default() {
  let shapes =
    "type Circle { r: Int }\ntype Square { a: Int }\nunion Shape = Circle | Square = Circle\n";
  let analysis = analyze_all(&[
    ("app", "type Canvas { shape: ^::shapes::Shape! }\n"),
    ("shapes", shapes),
  ]);
  let options = stating(&[("shapes", "::shapes")]).with_default_impls(true);
  let output = generate(&analysis, &options);
  assert!(
    output.diagnostics().is_empty(),
    "{:#?}",
    output.diagnostics()
  );
  assert!(!output.file().expect("a file").contains("Default for"));
}

#[test]
fn a_union_of_a_stated_package_is_named_and_judged_as_an_object_is() {
  let analysis = analyze_all(&[
    (
      "app",
      "type User { a: Int }\ntype Repo { a: Int }\n\
       type Filter { e: ^::ops::Either<User, Repo>! }\n",
    ),
    ("ops", "union Either<A, B> = A | B\n"),
  ]);
  let (tables, reported) = begin(&analysis, &stating(&[("ops", "::ops_items")]));
  assert!(reported.is_empty(), "{reported:#?}");
  assert_field(
    &tables,
    analysis.model(),
    "e",
    parse_quote!(::ops_items::Either<super::app::User, super::app::Repo>),
  );

  let consumer = analyze_all(&[
    ("app", "type Filter { c: ^::shop::Any }\n"),
    ("shop", "union Any = ^::money::Coin\n"),
    ("money", "type Coin { n: Int }\n"),
  ]);
  let at = refused(
    &generate(&consumer, &stating(&[("shop", "::shop_items")])),
    DiagnosticKind::ModelError,
    "`Any`, whose items other crates name at `::shop_items`, names `Coin`",
  );
  let model = consumer.model();
  let member = model.def(def(model, "^::shop::Any")).union_members()[0];
  assert_eq!(at, model.type_expr(member).location());
}

/// `text` with no white space.
fn dense(text: &str) -> String {
  text.chars().filter(|char| !char.is_whitespace()).collect()
}

#[test]
fn what_a_stated_package_may_hold() {
  let ops = (
    "ops",
    "interface Priced { cents: Int! }\n\
     interface Taxed implements Priced { cents: Int!  rate: Int! }\n\
     type Money implements Priced { cents: Int! }\n\
     type Fee implements Priced & Taxed { cents: Int!  rate: Int! }\n\
     union Charge = Money | Fee\ninterface Mark @marker\n\
     type Wrap<T> where T: Mark { v: T! }\n",
  );
  let options = stating(&[("ops", "::ops_items")]);
  let app = "type Order { c: ^::ops::Charge! }\n\
             type Tag implements ^::ops::Mark { a: Int }\n\
             type Held { w: ^::ops::Wrap<Tag> }\n\
             union U = ^::ops::Money | Order\n";
  let text = dense(silent(&generate(
    &analyze_all(&[("app", app), ops]),
    &options,
  )));
  for part in [
    "c:::ops_items::Charge,",
    "impl::ops_items::Markforsuper::app::Tag{}",
    "w:::core::option::Option<::ops_items::Wrap<super::app::Tag>>",
    "Money(::ops_items::Money)",
  ] {
    assert!(text.contains(part), "no `{part}`: {text}");
  }

  let said = "`Priced` is held by another crate, at `::ops_items::Priced`, whose value enum holds that \
              crate's own types alone";
  for (app, at) in [
    ("type Order { p: ^::ops::Priced }\n", "^::ops::Priced"),
    (
      "type Mine implements ^::ops::Priced { cents: Int! }\n",
      "^::ops::Priced",
    ),
    (
      "type Row<T> where T: ^::ops::Priced { v: T! }\n",
      "T: ^::ops::Priced",
    ),
  ] {
    let analysis = analyze_all(&[("app", app), ops]);
    let found = refused(
      &generate(&analysis, &options),
      DiagnosticKind::Unsupported,
      said,
    );
    assert_eq!(found.span().map(|span| span.start()), app.find(at), "{app}");
  }

  let analysis = analyze_all(&[("app", "type Order { p: ^::ops::Priced }\n"), ops]);
  let mut plan = Plan::new(&analysis);
  plan.hold_as(
    def(analysis.model(), "^::ops::Priced"),
    HeldType::new(parse_quote!(::t::Price)),
  );
  let output = run_with(&Base::new(options), plan, &[], &analysis);
  assert!(dense(silent(&output)).contains("p:::core::option::Option<::t::Price>"));
}

#[test]
fn a_scalar_and_a_marker_of_another_crate() {
  let run = |ty: &str, at: &str| {
    let app = format!("scalar S implements ^::ops::Mark @extern(lang: \"rust\", type: \"{ty}\")\n");
    let analysis = analyze_all(&[("app", &app), ("ops", "interface Mark @marker\n")]);
    (app, generate(&analysis, &stating(&[("ops", at)])))
  };
  let types = ["::t::Stamp", "::std::vec::Vec<crate::Tag>", "crate::Stamp"];
  for ty in types {
    let (app, output) = run(ty, "::ops_items");
    if ty == "crate::Stamp" {
      let text = dense(silent(&output));
      assert!(
        text.contains("impl::ops_items::Markforcrate::Stamp{}"),
        "{text}"
      );
      continue;
    }
    let at = refused(
      &output,
      DiagnosticKind::Unsupported,
      "only the crate that holds `Mark` could implement it for that type",
    );
    assert_eq!(at.span().map(|span| span.start()), app.find("^::ops::Mark"));

    let (_, output) = run(ty, "crate::ops");
    let text = dense(silent(&output));
    assert!(
      text.contains(&format!("implcrate::ops::Markfor{ty}{{}}")),
      "{text}"
    );
  }
}

#[test]
fn a_stated_object_that_lists_an_interface_of_ours_is_refused() {
  for money in [
    "interface Priced { cents: Int! }\n",
    "interface Priced @marker\n",
  ] {
    let shop = "type Item implements ^::money::Priced { cents: Int! }\n";
    let analysis = analyze_all(&[
      ("app", "type Q { i: ^::shop::Item }\n"),
      ("shop", shop),
      ("money", money),
    ]);
    let at = refused(
      &generate(&analysis, &stating(&[("shop", "::shop_items")])),
      DiagnosticKind::ModelError,
      "`Item`, whose items other crates name at `::shop_items`, names `Priced`",
    );
    assert_eq!(at.span().map(|span| span.start()), shop.find("^::money"));
    let both = stating(&[("shop", "::shop_items"), ("money", "::money_items")]);
    silent(&generate(&analysis, &both));
  }
}

#[test]
fn a_marker_with_parameters_of_another_crate() {
  let ops = ("ops", "interface Tag<X> @marker\n");
  let options = stating(&[("ops", "::ops_items")]);
  let app = "type Own implements ^::ops::Tag<Int> { n: Int }\n\
             scalar Cents implements ^::ops::Tag<Int!> @extern(lang: \"rust\", type: \"crate::Cents\")\n";
  let text = dense(silent(&generate(
    &analyze_all(&[("app", app), ops]),
    &options,
  )));
  for part in [
    "impl::ops_items::Tag<::core::option::Option<::core::primitive::i32>>forsuper::app::Own{}",
    "impl::ops_items::Tag<::core::primitive::i32>forcrate::Cents{}",
  ] {
    assert!(text.contains(part), "no `{part}`: {text}");
  }
}
