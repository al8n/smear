use quote::ToTokens;
use smear_compiler::graphqlx::{
  Analysis, Def, Layout, Namespace, Package, SourceFile, Tier, TypeExpr, schema,
};
use syn::{Item, ItemEnum, parse_quote};
use tokora::diagnostic::Diagnose;
use vitrina_codegen::{ItemModel, VariantModel};

use crate::{
  Base, CodegenOptions, DiagnosticKind, GenCx, Generator, ItemBody, Items, Output, Plan,
  test_support::{analyze, analyze_with_base, begin, generate, generate_with, run_with},
};

/// Waives what a library lacks.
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

/// `analysis` by a plan that says where the tree is.
fn placed(analysis: &Analysis) -> Output {
  let mut plan = Plan::new(analysis);
  plan.at(parse_quote!(crate::rows));
  run_with(&Base::new(options()), plan, &[], analysis)
}

/// `tokens` with no space.
fn compact(tokens: &impl ToTokens) -> String {
  tokens.to_token_stream().to_string().replace(' ', "")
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

/// The enum `name` of `app`.
fn item(output: &Output, name: &str) -> ItemEnum {
  let file = output
    .file()
    .unwrap_or_else(|| panic!("no file: {:#?}", output.diagnostics()));
  let file = syn::parse_file(file).expect("the file parses");
  let app = file.items.into_iter().find_map(|item| match item {
    Item::Mod(module) if module.ident == "app" => module.content,
    _ => None,
  });
  let mut items = app.expect("`pub mod app`").1.into_iter();
  items
    .find_map(|item| match item {
      Item::Enum(item) if item.ident == name => Some(item),
      _ => None,
    })
    .unwrap_or_else(|| panic!("no enum `{name}`"))
}

/// The variants of the enum `name` of `app`, each with what it holds.
fn variants(output: &Output, name: &str) -> Vec<String> {
  let item = item(output, name);
  item
    .variants
    .iter()
    .map(|variant| format!("{}{}", variant.ident, compact(&variant.fields)))
    .collect()
}

fn codes(output: &Output) -> Vec<&'static str> {
  output
    .diagnostics()
    .iter()
    .map(|report| report.code().as_str())
    .collect()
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

const TWO: &str = "type User { a: Int }\ntype Repo { a: Int }\n";

#[test]
fn a_union_is_a_value_enum_of_its_members() {
  let output = run(&format!(
    "{TWO}union SearchResult = User | Repo\ntype Q {{ hit: SearchResult }}\n"
  ));
  let file = silent(&output);
  assert_eq!(
    variants(&output, "SearchResult"),
    ["User(super::app::User)", "Repo(super::app::Repo)"]
  );
  assert!(file.contains("#[derive(Debug,Clone)]"), "{file}");
  assert!(
    file.contains("#[allow(clippy::large_enum_variant)]"),
    "{file}"
  );
  assert!(
    file.contains("hit:::core::option::Option<super::app::SearchResult>"),
    "{file}"
  );
  for method in [
    "is_user",
    "unwrap_user",
    "unwrap_user_ref",
    "unwrap_user_mut",
    "try_unwrap_user",
    "try_unwrap_user_ref",
    "try_unwrap_user_mut",
  ] {
    assert!(file.contains(&format!("fn{method}(")), "{method}: {file}");
  }
}

#[test]
fn a_generic_union_takes_its_arguments_non_null() {
  let analysis = one(&format!(
    "{TWO}union Either<A, B> = A | B\ntype Q {{ e: Either<User, Repo>! }}\n"
  ));
  // No variant is null, so the parameter is the non-null type, wherever the tree is.
  for output in [generate(&analysis, &options()), placed(&analysis)] {
    let file = silent(&output);
    assert_eq!(compact(&item(&output, "Either").generics), "<A,B>");
    assert_eq!(variants(&output, "Either"), ["A(A)", "B(B)"]);
    assert!(
      file.contains("e:super::app::Either<super::app::User,super::app::Repo>"),
      "{file}"
    );
    // The docs of the scope marker name `vitrina::Nullness` too, with no `::` before it.
    assert!(!file.contains("::vitrina::Nullness<"), "{file}");
  }
}

#[test]
fn a_union_that_reads_a_parameter_both_ways_holds_its_projection() {
  let output = run(&format!(
    "{TWO}type Page<T> {{ first: T!  maybe: T }}\n\
     union E<A> = A | Page<A>\n\
     type Q {{ e: E<User>! }}\n"
  ));
  let file = silent(&output);
  assert_eq!(
    compact(&item(&output, "E").generics),
    "<A:::vitrina::Nullness<super::Scope>>"
  );
  assert_eq!(
    variants(&output, "E"),
    ["A(A::NonNull)", "PageA(super::app::Page<A>)"]
  );
  assert!(
    file.contains("e:super::app::E<::core::option::Option<super::app::User>>"),
    "{file}"
  );
  assert_eq!(
    file.matches("Nullness<self::Scope>for").count(),
    1,
    "{file}"
  );
}

#[test]
fn a_union_that_only_passes_its_parameter_takes_it_as_the_other_does() {
  let slot =
    format!("{TWO}type Slot<T> {{ v: T }}\nunion S<A> = Slot<A>\ntype Q {{ s: S<User>! }}\n");
  let output = run(&slot);
  assert_eq!(compact(&item(&output, "S").generics), "<A>");
  let held = "s:super::app::S<::core::option::Option<super::app::User>>";
  assert!(silent(&output).contains(held));

  let conn = format!(
    "{TWO}type Conn<T> {{ items: [T!]! }}\nunion C<A> = Conn<A>\ntype Q {{ c: C<User>! }}\n"
  );
  let output = run(&conn);
  assert_eq!(compact(&item(&output, "C").generics), "<A>");
  assert!(silent(&output).contains("c:super::app::C<super::app::User>"));

  // `Page`'s derives ask for `T::NonNull: Debug`, and no variant of `C` names the projection.
  let page = format!(
    "{TWO}type Page<T> {{ first: T!  maybe: T }}\nunion C<A> = Page<A>\ntype Q {{ c: C<User>! }}\n"
  );
  let analysis = one(&page);
  for output in [generate(&analysis, &options()), placed(&analysis)] {
    let (at, message, help, _) = refused(&output, DiagnosticKind::Unsupported);
    assert_eq!(at, page.find("A> = Page"));
    assert!(message.contains("generic union `C`"), "{message}");
    assert!(help.contains("no type parameter"), "{help}");
  }
}

#[test]
fn a_member_is_named_as_it_is_written() {
  let user = "type User { a: Int }\n";
  let page = "type User { a: Int }\ntype Page<T> { v: T }\n";
  let rows = [
    (user, "User", "User(super::app::User)"),
    (
      "type user_row { a: Int }\n",
      "user_row",
      "UserRow(super::app::user_row)",
    ),
    (
      "type Order @rust(name: \"Purchase\") { a: Int }\n",
      "Order",
      "Purchase(super::app::Purchase)",
    ),
    (
      page,
      "Page<User>",
      "PageUser(super::app::Page<::core::option::Option<super::app::User>>)",
    ),
    (
      page,
      "Page<User!>",
      "PageUser(super::app::Page<super::app::User>)",
    ),
    (
      page,
      "Page<Page<User>>",
      "PagePageUser(super::app::Page<::core::option::Option<super::app::Page<\
       ::core::option::Option<super::app::User>>>>)",
    ),
    (
      "use ~::geo::User as Member\nmod geo { type User { a: Int } }\n",
      "Member",
      "Member(super::app::geo::User)",
    ),
    (
      "use ~::geo::User as Member\nmod geo { use ^::codegen::rust\n\
       type User @rust(name: \"Person\") { a: Int } }\n",
      "Member",
      "Member(super::app::geo::Person)",
    ),
    ("", "Int", "Int(::core::primitive::i32)"),
    ("", "i32", "Int(::core::primitive::i32)"),
    ("", "^::core::i32", "Int(::core::primitive::i32)"),
    ("", "Float", "Float(::core::primitive::f64)"),
    ("", "f64", "Float(::core::primitive::f64)"),
    ("", "Boolean", "Boolean(::core::primitive::bool)"),
    ("", "bool", "Boolean(::core::primitive::bool)"),
    ("", "String", "String(::packvec::Utf8Bytes)"),
    ("", "string", "String(::packvec::Utf8Bytes)"),
    ("", "ID", "Id(::packvec::Utf8Bytes)"),
    ("", "id", "Id(::packvec::Utf8Bytes)"),
    ("", "u8", "U8(::core::primitive::u8)"),
    ("type Key = i32\n", "Key", "Key(::core::primitive::i32)"),
    (
      "use ^::core::i32 as Count\n",
      "Count",
      "Count(::core::primitive::i32)",
    ),
    (
      "",
      "[Int!]",
      "IntList(::std::vec::Vec<::core::primitive::i32>)",
    ),
    (
      "",
      "[[Int]]",
      "IntListList(::std::vec::Vec<::core::option::Option<::std::vec::Vec<\
       ::core::option::Option<::core::primitive::i32>>>>)",
    ),
    (
      page,
      "Page<[User]>",
      "PageUserList(super::app::Page<::core::option::Option<::std::vec::Vec<\
       ::core::option::Option<super::app::User>>>>)",
    ),
    (
      "interface Node { a: Int }\ntype A implements Node { a: Int }\n",
      "Node",
      "Node(super::app::NodeValue)",
    ),
    (
      "type User { a: Int }\nunion Inner = User\n",
      "Inner",
      "Inner(super::app::Inner)",
    ),
    (
      "schema @repr(for: User, lang: \"rust\", type: \"crate::MyUser\") { query: Query }\n\
       type Query { ok: Int }\ntype User { a: Int }\n",
      "User",
      "User(crate::MyUser)",
    ),
  ];
  for (definitions, member, expected) in rows {
    let output = run(&format!("{definitions}union U = {member}\n"));
    silent(&output);
    assert_eq!(variants(&output, "U"), [expected], "{member}");
  }

  let text = "scalar Money\nunion U = Money\n";
  let (at, ..) = refused(&run(text), DiagnosticKind::UnmappedType);
  assert_eq!(at, text.rfind("Money"));
}

/// The base, but for what a function makes of each member, by its place, and for a variant that the
/// union's hook adds.
struct Hooks {
  options: CodegenOptions,
  member: fn(usize, VariantModel) -> Option<VariantModel>,
  added: Option<&'static str>,
}

impl Generator for Hooks {
  type Options = CodegenOptions;

  fn options(&self) -> &CodegenOptions {
    &self.options
  }

  fn union(&self, cx: &mut GenCx<'_, '_>, def: Def<'_>) -> Items {
    let mut items = cx.default_union(self, def);
    if let Some(name) = self.added {
      for item in items.iter_mut() {
        if let ItemBody::Model(ItemModel::Enum(item)) = item.body_mut() {
          item.push_variant(VariantModel::new(quote::format_ident!("{name}")));
        }
      }
    }
    items
  }

  fn union_member(
    &self,
    cx: &mut GenCx<'_, '_>,
    owner: Def<'_>,
    member: TypeExpr<'_>,
  ) -> Option<VariantModel> {
    let mut members = owner.union_members().iter();
    let index = members.position(|&id| id == member.id())?;
    let variant = cx.default_union_member(self, owner, member)?;
    (self.member)(index, variant)
  }
}

#[test]
fn two_members_of_one_name_collide() {
  let two = "mod a { type User { x: Int } }\nmod b { type User { y: Int } }\n";
  let text = format!("{two}union U = ~::a::User | ~::b::User\n");
  let (at, _, help, labelled) = refused(&run(&text), DiagnosticKind::NameCollision);
  assert_eq!((at, labelled), (text.find("~::b::User"), true));
  assert!(help.contains("as GeoUser"), "{help}");

  let imported = format!("use ~::b::User as Other\n{two}union U = ~::a::User | Other\n");
  let output = run(&imported);
  silent(&output);
  assert_eq!(
    variants(&output, "U"),
    ["User(super::app::a::User)", "Other(super::app::b::User)"]
  );

  let renames = Hooks {
    options: options(),
    member: |index, variant| {
      Some(if index == 1 {
        variant.with_ident(quote::format_ident!("Second"))
      } else {
        variant
      })
    },
    added: None,
  };
  let output = generate_with(&renames, &one(&text));
  let file = silent(&output);
  assert!(file.contains("fnis_second(") && file.contains("fnunwrap_second("));

  let text = "type User { a: Int }\ntype Page<T> { v: T }\nunion U = Page<User> | Page<User!>\n";
  let (at, _, help, _) = refused(&run(text), DiagnosticKind::NameCollision);
  assert_eq!(at, text.find("Page<User!>"));
  for part in ["type Users = Page<User>", "`union_member` hook"] {
    assert!(help.contains(part), "{help}");
  }
}

/// A module's own scalar of one of GraphQL's names, or of what Rust writes for one, is another
/// definition with the same variant.
#[test]
fn a_built_in_and_a_scalar_of_its_name_collide() {
  let geo = "mod geo { scalar Float @extern(lang: \"rust\", type: \"crate::Float\")\n\
             scalar Id @extern(lang: \"rust\", type: \"crate::Id\") }\n";
  for (built_in, own, name) in [("f64", "Float", "Float"), ("ID", "Id", "Id")] {
    let text = format!("{geo}union U = {built_in} | ~::geo::{own}\n");
    let (at, message, help, labelled) = refused(&run(&text), DiagnosticKind::NameCollision);
    assert_eq!((at, labelled), (text.rfind("~::geo::"), true), "{text}");
    assert!(message.contains(&format!("named `{name}`")), "{message}");
    assert!(
      help.contains("as GeoUser") && help.contains("@rust(name:"),
      "{help}"
    );

    let text = format!("use ~::geo::{own} as Geo\n{geo}union U = {built_in} | Geo\n");
    let output = run(&text);
    silent(&output);
    let [first, second] = &variants(&output, "U")[..] else {
      panic!("not two variants");
    };
    assert!(first.starts_with(&format!("{name}(")), "{first}");
    assert!(second.starts_with("Geo("), "{second}");
  }
}

#[test]
fn a_parameter_no_variant_names_is_refused() {
  let text = "union U<A, B> = A\n";
  let (at, message, ..) = refused(&run(text), DiagnosticKind::Unsupported);
  assert_eq!(at, text.find('B'));
  assert!(
    message.contains("generic union `U` has type parameter `B` used by no variant"),
    "{message}"
  );
}

#[test]
fn a_union_lists_a_marker() {
  let output = run("interface Mark @marker\nunion U implements Mark = A\ntype A { a: Int }\n");
  let file = silent(&output);
  assert_eq!(
    file
      .matches("implsuper::app::Markforsuper::app::U{}")
      .count(),
    1,
    "{file}"
  );
}

#[test]
fn a_union_that_holds_itself_is_refused() {
  let pair = "type Pair<T> { left: T  right: T }\ntype Leaf { n: Int }\n\
              union Tree = Leaf | Pair<Tree>\n";
  let (at, found, help, _) = refused(&run(pair), DiagnosticKind::Unsupported);
  assert_eq!(at, pair.find("Pair<Tree>"));
  assert!(
    found.contains("`Tree` holds itself by value through `Pair<Tree>`"),
    "{found}"
  );
  assert!(help.contains("`@heap`"), "{help}");
}

#[test]
fn a_hook_adds_and_drops_a_member() {
  let analysis = one(&format!("{TWO}union U = User | Repo\n"));
  let mut hooks = Hooks {
    options: options(),
    member: |index, variant| (index == 1).then_some(variant),
    added: None,
  };
  let output = generate_with(&hooks, &analysis);
  silent(&output);
  assert_eq!(variants(&output, "U"), ["Repo(super::app::Repo)"]);

  hooks.member = |_, variant| Some(variant);
  hooks.added = Some("Unknown");
  let output = generate_with(&hooks, &analysis);
  silent(&output);
  assert_eq!(variants(&output, "U").last().unwrap(), "Unknown");

  // One of a member's name has no member of its own, so it is judged at the union.
  hooks.added = Some("User");
  let (at, _, _, labelled) = refused(
    &generate_with(&hooks, &analysis),
    DiagnosticKind::NameCollision,
  );
  let def = analysis.model().lookup(Namespace::Type, "^::app::U");
  let union = analysis.model().def(def.expect("`U`")).location();
  assert_eq!(at, union.span().map(|span| span.start()));
  assert!(labelled);
}

#[test]
fn extensions_add_members_in_order() {
  let output = run("type A { n: Int }\ntype B { n: Int }\nunion U = A\nextend union U = B\n");
  assert_eq!(codes(&output), [""; 0]);
  assert_eq!(
    variants(&output, "U"),
    ["A(super::app::A)", "B(super::app::B)"]
  );
}

#[test]
fn an_enum_that_a_member_keys_a_b_tree_on_is_ordered() {
  let analysis = one(
    "enum Color implements MapKey { RED }\n\
     type Ranked<K, V> where K: MapKey { m: BTreeMap<K, V>! }\n\
     union U<V> = V | Ranked<Color!, V>\n",
  );
  let (tables, reported) = begin(&analysis, &options());
  assert!(reported.is_empty(), "{reported:#?}");
  let color = analysis.model().lookup(Namespace::Type, "^::app::Color");
  assert!(tables.ordered_enum(color.expect("`Color`")));
}

#[test]
fn each_variant_stands_where_its_member_is_written() {
  let text = format!("{TWO}union U = User | Repo\n");
  let analysis = one(&text);
  let package: Package<&str> = Package::new("app", Layout::Flat, Tier::Std)
    .with_files([SourceFile::new("schema.graphqlx", text.as_str())]);
  let texts = analysis.sources().bind(&package, &[]);
  let output = crate::generate(&Base::new(options()), &analysis, &texts);
  let file = output.file().expect("a file");
  let from = file.find("pub enum U").expect("the enum");
  let table = output.spans().expect("a table");
  for name in ["User", "Repo"] {
    let entry = table
      .entries()
      .iter()
      .find(|entry| entry.from > from && entry.name == name)
      .unwrap_or_else(|| panic!("no `{name}`"));
    let at = entry.place.as_ref().map(|place| place.start);
    assert_eq!(at, text.rfind(name), "{name}");
  }
}

#[test]
fn a_union_has_its_schemas_default() {
  let two = "type A { a: Int }\ntype B { x: Int! }\n";
  for (union, expected) in [
    (
      "union U = A | B = A\n",
      Some("super::app::U::A(<super::app::Aas::core::default::Default>::default())"),
    ),
    (
      "union U = A | B = const { B { x: 1 } }\n",
      Some("super::app::U::B(super::app::B::new(1i32))"),
    ),
    ("union U = A | B\n", None),
    ("union U<A, B> = A | B = A\n", None),
  ] {
    let options = options().with_default_impls(true);
    let output = generate(&one(&format!("{two}{union}")), &options);
    let file = silent(&output);
    let found = file.contains("impl::core::default::Defaultforsuper::app::U{");
    assert_eq!(found, expected.is_some(), "{union}: {file}");
    if let Some(expected) = expected {
      assert!(file.contains(expected), "{union}: {file}");
    }
  }
}
