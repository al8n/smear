use quote::ToTokens;
use smear_compiler::graphqlx::{
  Analysis, Def, Layout, Limits, Member, Options, Package, SourceFile, Tier, analyze as packages,
  schema,
};
use syn::{ImplItem, Item, TraitItem, parse_quote};
use tokora::diagnostic::Diagnose;
use vitrina_codegen::{FieldIdent, FieldModel, PinnedView, ViewSpec};

use crate::{
  Base, CodegenOptions, DiagnosticKind, GenCx, Generator, InterfaceOptions, Output, Plan, Position,
  Role, RoleView, RustType,
  test_support::{analyze, analyze_with_base, generate, generate_with, run_with},
};

const SECTION: &str = "interface Node { id: ID!  name: String }\n\
                       type User implements Node { id: ID!  name: String! }\n\
                       type Repo implements Node { id: ID!  name: String  owner: Node }\n";

fn waive_query_root() -> CodegenOptions {
  CodegenOptions::new().with_waived([schema::MISSING_QUERY_ROOT_OPERATION_TYPE])
}

fn one(text: &str) -> Analysis {
  if text.contains("@rust") {
    let text = format!("use ^::codegen::rust\n{text}");
    return analyze_with_base(&[("schema.graphqlx", &text)], &waive_query_root());
  }
  analyze(&[("schema.graphqlx", text)])
}

fn run(text: &str) -> Output {
  generate(&one(text), &waive_query_root())
}

/// `tokens` with no space, and no doc attribute.
fn compact(tokens: &impl ToTokens) -> String {
  tokens.to_token_stream().to_string().replace(' ', "")
}

/// `output`'s file, parsed: the items of the root and those of `app`.
fn parsed(output: &Output) -> (Vec<Item>, Vec<Item>) {
  let file = output
    .file()
    .unwrap_or_else(|| panic!("no file: {:#?}", output.diagnostics()));
  let mut root = syn::parse_file(file).expect("the file parses").items;
  let at = root
    .iter()
    .position(|item| matches!(item, Item::Mod(module) if module.ident == "app"))
    .expect("`pub mod app`");
  let Item::Mod(module) = root.remove(at) else {
    unreachable!("it is the module");
  };
  (root, module.content.expect("a body").1)
}

/// The codes of `output`'s reports, in order.
fn codes(output: &Output) -> Vec<&'static str> {
  output
    .diagnostics()
    .iter()
    .map(|report| report.code().as_str())
    .collect()
}

/// The start of the first report of `kind`, and whether it has a label.
fn report(output: &Output, kind: DiagnosticKind) -> (Option<usize>, bool, String) {
  let found = output
    .diagnostics()
    .iter()
    .find(|report| report.code() == kind.code())
    .unwrap_or_else(|| panic!("no {kind:?}: {:#?}", output.diagnostics()));
  (
    found.primary().span().map(|span| span.start()),
    found.labels() > 0,
    found.to_string(),
  )
}

/// The getters of the trait `name`, each as `fn name(&self) -> ty`.
fn getters(items: &[Item], name: &str) -> Vec<String> {
  items
    .iter()
    .find_map(|item| match item {
      Item::Trait(item) if item.ident == name => Some(&item.items),
      _ => None,
    })
    .unwrap_or_else(|| panic!("no trait `{name}`"))
    .iter()
    .filter_map(|item| match item {
      TraitItem::Fn(item) => Some(compact(&item.sig)),
      _ => None,
    })
    .collect()
}

/// The impl `header`, spaces aside, among `items`.
fn implementation<'i>(items: &'i [Item], header: &str) -> &'i syn::ItemImpl {
  items
    .iter()
    .find_map(|item| match item {
      Item::Impl(item) => {
        let head = syn::ItemImpl {
          attrs: Vec::new(),
          items: Vec::new(),
          ..item.clone()
        };
        (compact(&head) == format!("{header}{{}}")).then_some(item)
      }
      _ => None,
    })
    .unwrap_or_else(|| panic!("no `{header}`"))
}

/// The body of the method `name` of the impl `header`.
fn body(items: &[Item], header: &str, name: &str) -> String {
  implementation(items, header)
    .items
    .iter()
    .find_map(|item| match item {
      ImplItem::Fn(item) if item.sig.ident == name => {
        let [statement] = item.block.stmts.as_slice() else {
          panic!("not one statement in `{name}`");
        };
        Some(compact(statement))
      }
      _ => None,
    })
    .unwrap_or_else(|| panic!("no `{name}` in `{header}`"))
}

#[test]
fn an_interface_is_a_trait_an_extension_and_a_value_enum() {
  let output = run(SECTION);
  assert!(codes(&output).is_empty(), "{:#?}", output.diagnostics());
  let (root, app) = parsed(&output);
  assert!(matches!(&root[0], Item::Enum(scope) if scope.ident == "Scope"));
  assert!(matches!(&root[1], Item::Trait(item) if item.ident == "Typename"));

  let names: Vec<String> = app
    .iter()
    .filter_map(|item| match item {
      Item::Trait(item) => Some(format!("trait {}", item.ident)),
      Item::Enum(item) => Some(format!("enum {}", item.ident)),
      Item::Struct(item) => Some(format!("struct {}", item.ident)),
      Item::Impl(item) => {
        let (path, _) = item.trait_.as_ref()?;
        let own = compact(path);
        own
          .starts_with("super::")
          .then(|| format!("{own} for {}", compact(&item.self_ty)))
      }
      _ => None,
    })
    .collect();
  assert_eq!(
    names,
    [
      "trait Node",
      "trait NodeExt",
      "enum NodeValue",
      "super::Typename for super::app::NodeValue",
      "super::app::Node for super::app::NodeValue",
      "struct User",
      "super::Typename for super::app::User",
      "super::app::Node for super::app::User",
      "super::app::NodeExt for super::app::User",
      "struct Repo",
      "super::Typename for super::app::Repo",
      "super::app::Node for super::app::Repo",
      "super::app::NodeExt for super::app::Repo",
    ]
  );
  assert_eq!(
    getters(&app, "Node"),
    [
      "fnid(&self)->&::core::primitive::str",
      "fnname(&self)->::core::option::Option<&::core::primitive::str>",
    ]
  );
  assert_eq!(
    body(&app, "implsuper::app::Nodeforsuper::app::NodeValue", "id"),
    "matchself{super::app::NodeValue::User(__value)=>super::app::Node::id(__value),\
     super::app::NodeValue::Repo(__value)=>super::app::Node::id(__value),}"
  );
  assert_eq!(
    body(
      &app,
      "implsuper::app::NodeExtforsuper::app::User",
      "into_value"
    ),
    "super::app::NodeValue::User(self)"
  );
  let file = output.file().expect("a file").replace(' ', "");
  assert!(
    file.contains("owner:::core::option::Option<::std::boxed::Box<super::app::NodeValue>>"),
    "{file}"
  );
}

#[test]
fn a_getter_answers_from_each_storage() {
  let some = "::core::option::Option::Some";
  let none = "::core::option::Option::None=>::core::option::Option::None,}";
  let matched = |lent: &str| format!("match&self.x{{{some}(__value)=>{some}({lent}),{none}");
  let as_str = "<::packvec::Utf8Bytes>::as_str";
  let slice = "::std::vec::Vec::as_slice(&self.x)";
  let node = "&dynsuper::app::Node";
  let option = |ty: &str| format!("::core::option::Option<{ty}>");
  let int = "::core::primitive::i32";
  let str_ref = "&::core::primitive::str";
  let routed = "[String!]! @repr(lang: \"rust\", type: \"Vec<::packvec::Utf8Bytes>\")";
  // The interface's field, the object's, the answer, and the body; no answer for one left out.
  let rows: [(&str, &str, String, String); 19] = [
    ("Int!", "Int!", int.into(), "self.x".into()),
    ("Int", "Int", option(int), "self.x".into()),
    ("Int", "Int!", option(int), format!("{some}(self.x)")),
    ("Int!", "Int! @heap", int.into(), "*self.x".into()),
    ("Int! @heap", "Int!", int.into(), "self.x".into()),
    ("Int", "Int @heap", option(int), matched("**__value")),
    (
      "String",
      "String!",
      option(str_ref),
      format!("{some}({as_str}(&self.x))"),
    ),
    (
      "String",
      "String",
      option(str_ref),
      matched(&format!("{as_str}(__value)")),
    ),
    ("[Int!]!", "[Int!]!", format!("&[{int}]"), slice.into()),
    (
      "[String!]!",
      routed,
      "&[::packvec::Utf8Bytes]".into(),
      slice.into(),
    ),
    (
      "Obj",
      "Obj",
      option("&super::app::Obj"),
      "::core::option::Option::as_ref(&self.x)".into(),
    ),
    ("Node!", "U!", node.into(), "&self.x".into()),
    ("Node", "U", option(node), matched("__value")),
    ("Node", "Res", option(node), matched("__value")),
    ("Node!", "Page<Int>!", node.into(), "&self.x".into()),
    (
      "T",
      "T",
      option("&super::app::T"),
      "::core::option::Option::as_deref(&self.x)".into(),
    ),
    ("I", "I", option("&dynsuper::app::I"), matched("&**__value")),
    ("[Node!]!", "[U!]!", String::new(), String::new()),
    (
      "Int!",
      "Int! @repr(lang: \"rust\", type: \"i64\")",
      String::new(),
      String::new(),
    ),
  ];
  for (asked, held, answer, expected) in rows {
    let output = run(
      &format!(
        "interface Node {{ id: ID! }}\n\
       interface Res implements Node {{ id: ID! }}\n\
       type U implements Node {{ id: ID! }}\n\
       type R implements Node & Res {{ id: ID! }}\n\
       type Obj {{ a: Int }}\n\
       interface I {{ x: {asked} }}\n\
       type T implements I {{ x: {held} }}\n\
       type Page<X> {{ v: X }}\n"
      )
      .replace(
        "type Page<X> { v: X }",
        if held.contains("Page") {
          "type Page<X> implements Node { id: ID!  v: X }"
        } else {
          "type Page<X> { v: X }"
        },
      ),
    );
    let (_, app) = parsed(&output);
    if answer.is_empty() {
      assert_eq!(
        codes(&output),
        ["smear::codegen::getter-left-out"],
        "{asked}, {held}"
      );
      assert!(getters(&app, "I").is_empty(), "{asked}, {held}");
      continue;
    }
    assert!(
      codes(&output).is_empty(),
      "{asked}, {held}: {:#?}",
      output.diagnostics()
    );
    assert_eq!(
      getters(&app, "I"),
      [format!("fnx(&self)->{answer}")],
      "{asked}, {held}"
    );
    assert_eq!(
      body(&app, "implsuper::app::Iforsuper::app::T", "x"),
      expected,
      "{asked}, {held}"
    );
  }
}

#[test]
fn a_field_held_as_another_type_lends_no_trait_object() {
  let text = "schema @repr(for: U, lang: \"rust\", type: \"crate::U\") { query: Query }\n\
              type Query { ok: Int }\n\
              interface Node { id: ID! }\n\
              type U implements Node { id: ID! }\n\
              interface I { x: Node! }\n\
              type T implements I { x: U! }\n";
  let output = run(text);
  assert_eq!(codes(&output), ["smear::codegen::getter-left-out"]);
  let (at, labelled, _) = report(&output, DiagnosticKind::GetterLeftOut);
  assert_eq!((at, labelled), (text.find("x: Node!"), true));
}

#[test]
fn an_interface_nothing_implements_has_an_empty_enum() {
  let output = run("interface Lonely { n: Int! }\ntype Q { l: Lonely }\n");
  let (_, app) = parsed(&output);
  assert!(
    app.iter().any(|item| matches!(
      item,
      Item::Enum(item) if item.ident == "LonelyValue" && item.variants.is_empty()
    )),
    "{:?}",
    output.file()
  );
  assert_eq!(
    body(
      &app,
      "implsuper::app::Lonelyforsuper::app::LonelyValue",
      "n"
    ),
    "match*self{}"
  );
}

#[test]
fn a_child_trait_declares_only_what_is_new() {
  let output = run(
    "interface Node { id: ID! }\n\
     interface Res implements Node { id: ID!  url: String! }\n\
     type R implements Node & Res { id: ID!  url: String! }\n",
  );
  assert!(codes(&output).is_empty(), "{:#?}", output.diagnostics());
  let (_, app) = parsed(&output);
  let supers = app.iter().find_map(|item| match item {
    Item::Trait(item) if item.ident == "Res" => Some(compact(&item.supertraits)),
    _ => None,
  });
  assert_eq!(supers.as_deref(), Some("super::Typename+super::app::Node"));
  assert_eq!(
    getters(&app, "Res"),
    ["fnurl(&self)->&::core::primitive::str"]
  );
  let own = implementation(&app, "implsuper::app::Resforsuper::app::R");
  assert_eq!(own.items.len(), 1);
}

#[test]
fn a_narrower_field_of_a_child_is_left_out() {
  let text = "interface Actor { n: Int }\n\
              interface Node { owner: Actor }\n\
              interface Res implements Node { owner: U! }\n\
              type U implements Actor { n: Int }\n";
  let output = run(text);
  assert_eq!(codes(&output), ["smear::codegen::getter-left-out"]);
  let (at, _, _) = report(&output, DiagnosticKind::GetterLeftOut);
  assert_eq!(at, text.find("owner: U!"));
  assert!(output.file().is_some());
}

#[test]
fn typename_is_the_traits_own() {
  let text = "interface Node { typename: String!  id: ID! }\n\
              type T implements Node { typename: String!  id: ID! }\n";
  let output = run(text);
  assert_eq!(codes(&output), ["smear::codegen::method-dropped"]);
  let (at, _, _) = report(&output, DiagnosticKind::MethodDropped);
  assert_eq!(at, text.find("typename"));
  let (_, app) = parsed(&output);
  assert_eq!(getters(&app, "Node").len(), 1);
}

#[test]
fn a_getter_that_meets_an_inherited_name_is_dropped() {
  let parent = "interface A { x: Int! @rust(name: \"key\") }\n";
  let child = "interface B implements A { x: Int!  key: Int! }\n";
  for text in [format!("{parent}{child}"), format!("{child}{parent}")] {
    let output = run(&text);
    assert_eq!(codes(&output), ["smear::codegen::method-dropped"], "{text}");
    let (_, _, message) = report(&output, DiagnosticKind::MethodDropped);
    assert!(message.contains("the trait `A`"), "{message}");
  }
}

#[test]
fn a_keywords_getter_ends_in_an_underscore() {
  let output = run("interface N { type: String }\ntype T implements N { type: String }\n");
  assert!(codes(&output).is_empty(), "{:#?}", output.diagnostics());
  let (_, app) = parsed(&output);
  assert!(getters(&app, "N")[0].starts_with("fntype_(&self)"));
  let read = body(&app, "implsuper::app::Nforsuper::app::T", "type_");
  assert!(read.contains("self.r#type"), "{read}");
}

type FieldHook = fn(Member<'_>, FieldModel) -> Option<FieldModel>;

/// The base, but for what a function makes of each field.
struct Fields(CodegenOptions, FieldHook);

impl Generator for Fields {
  type Options = CodegenOptions;

  fn options(&self) -> &CodegenOptions {
    &self.0
  }

  fn field(&self, cx: &mut GenCx<'_, '_>, owner: Def<'_>, field: Member<'_>) -> Option<FieldModel> {
    let model = cx.default_field(self, owner, field)?;
    (self.1)(field, model)
  }
}

#[test]
fn a_hook_renames_drops_or_retypes_a_field_a_trait_reads() {
  let text = "interface Node { id: ID! }\ntype User implements Node { id: ID! }\n";
  let analysis = one(text);
  let renamed = Fields(waive_query_root(), |_, field| {
    Some(field.with_ident(FieldIdent::Named(parse_quote!(ident))))
  });
  let output = generate_with(&renamed, &analysis);
  let (_, app) = parsed(&output);
  assert_eq!(
    body(&app, "implsuper::app::Nodeforsuper::app::User", "id"),
    "<::packvec::Utf8Bytes>::as_str(&self.ident)"
  );

  let hooks: [FieldHook; 2] = [
    |_, _| None,
    |_, field| Some(field.with_ty(parse_quote!(::std::string::String))),
  ];
  for hook in hooks {
    let output = generate_with(&Fields(waive_query_root(), hook), &analysis);
    assert!(output.file().is_none());
    assert_eq!(codes(&output), ["smear::codegen::model-error"]);
    let (at, _, message) = report(&output, DiagnosticKind::ModelError);
    assert_eq!(at, text.rfind("id: ID!"));
    assert!(message.contains("`Node`"), "{message}");
  }
}

/// The base, but for the view of each field `items`, which is a hook's.
struct Viewed(CodegenOptions);

impl Generator for Viewed {
  type Options = CodegenOptions;

  fn options(&self) -> &CodegenOptions {
    &self.0
  }

  fn rust_type(&self, cx: &mut GenCx<'_, '_>, at: Position<'_>) -> Option<RustType> {
    let items = matches!(&at, Position::Member(member) if member.name() == "items");
    let mut ty = cx.default_rust_type(self, at)?;
    if items {
      let view = PinnedView::new(
        parse_quote!(&[super::app::User]),
        parse_quote!(crate::items),
      );
      ty.set_view(Role::Get, RoleView::new(ViewSpec::Pinned(view), false));
    }
    Some(ty)
  }
}

#[test]
fn a_hooks_view_stays_in_its_module() {
  let root = "interface Node { items: [User!]! }\n\
              type User { a: Int }\n\
              type Here implements Node { items: [User!]! }\n";
  let object = "type There implements ~::Node { items: [~::User!]! }\n";
  // Its value enum answers for `Node` in this module, and no object does.
  let interface = "interface There implements ~::Node { items: [~::User!]! }\n";
  for elsewhere in [None, Some((object, true)), Some((interface, false))] {
    let mut files = vec![SourceFile::new("schema.graphqlx", root)];
    if let Some((models, _)) = elsewhere {
      files.push(SourceFile::new("models/there.graphqlx", models));
    }
    let package: Package<&str> =
      Package::new("app", Layout::Directory, Tier::Std).with_files(files);
    let analysis = packages(&package, &[], &Limits::new(), &Options::new());
    let output = generate_with(&Viewed(waive_query_root()), &analysis);
    let (_, app) = parsed(&output);
    if let Some((models, of_object)) = elsewhere {
      assert_eq!(
        codes(&output),
        ["smear::codegen::getter-left-out"],
        "{models}"
      );
      let (at, labelled, _) = report(&output, DiagnosticKind::GetterLeftOut);
      assert_eq!((at, labelled), (root.find("items"), of_object), "{models}");
    } else {
      assert!(codes(&output).is_empty(), "{:#?}", output.diagnostics());
      assert_eq!(
        body(&app, "implsuper::app::Nodeforsuper::app::Here", "items"),
        "crate::items(&self.items)"
      );
    }
  }
}

#[test]
fn a_getter_of_a_map_with_packvec_keys_answers_clippy() {
  for (key, allowed) in [("string", true), ("Int", false)] {
    let output = run(&format!(
      "interface Counted {{ counts: HashMap<{key}, Int>! }}\n"
    ));
    let file = output.file().expect("a file").replace(' ', "");
    let allow = "#[allow(clippy::mutable_key_type)]\n";
    assert_eq!(file.contains(allow), allowed, "{file}");
  }
}

#[test]
fn a_deprecated_getter_is_carried() {
  let output = run(
    "interface Node { old: Int @deprecated(reason: \"gone\") }\n\
     type T implements Node { old: Int @deprecated }\n",
  );
  let (_, app) = parsed(&output);
  let file = output.file().expect("a file");
  assert!(file.contains("#[deprecated(note = \"gone\")]"), "{file}");
  for of in ["NodeValue", "T"] {
    let item = implementation(&app, &format!("implsuper::app::Nodeforsuper::app::{of}"));
    assert!(
      item
        .attrs
        .iter()
        .any(|attr| compact(attr) == "#[allow(deprecated)]"),
      "{of}"
    );
  }
}

#[test]
fn an_implementor_may_leave_an_interface_with_no_value_enum() {
  let generic =
    "interface Node { id: ID! }\ntype Page<T> implements Node { id: ID!  v: T!  w: T }\n";
  let held = "schema @repr(for: User, lang: \"rust\", type: \"crate::MyUser\") { query: Query }\n\
              type Query { ok: Int }\n\
              interface Node { id: ID! }\n\
              type User implements Node { id: ID! }\n";
  for (text, header, reason) in [
    (
      generic,
      "impl<T:::vitrina::Nullness<super::Scope>>super::app::Nodeforsuper::app::Page<T>",
      "`Page`",
    ),
    (
      held,
      "implsuper::app::Nodeforsuper::app::User",
      "`User` implements it, and is held as `crate::MyUser`",
    ),
  ] {
    let output = run(text);
    assert!(codes(&output).is_empty(), "{:#?}", output.diagnostics());
    let (_, app) = parsed(&output);
    implementation(&app, header);
    let ext = header.replace("Nodefor", "NodeExtfor");
    assert_eq!(
      implementation(&app, &ext).items.len(),
      1,
      "`TYPENAME` alone"
    );
    assert!(!output.file().is_some_and(|file| file.contains("NodeValue")));

    let text = format!("{text}type Q {{ n: Node }}\n");
    let output = run(&text);
    assert_eq!(codes(&output), ["smear::codegen::value-enum-required"]);
    let (at, _, message) = report(&output, DiagnosticKind::ValueEnumRequired);
    assert_eq!(at, text.rfind("Node }"));
    assert!(message.contains(reason), "{message}");
  }
}

#[test]
fn a_getter_lends_an_interface_that_has_no_enum() {
  let text = "interface Node { id: ID! }\n\
              type Page<T> implements Node { id: ID!  v: T }\n\
              interface Edge { node: Node }\n\
              type U implements Node { id: ID! }\n\
              type E implements Edge { node: U }\n";
  let output = run(text);
  assert!(codes(&output).is_empty(), "{:#?}", output.diagnostics());
  let (_, app) = parsed(&output);
  assert_eq!(
    getters(&app, "Edge"),
    ["fnnode(&self)->::core::option::Option<&dynsuper::app::Node>"]
  );

  let output = run(&format!("{text}interface Shelf {{ all: [Node!] }}\n"));
  assert_eq!(codes(&output), ["smear::codegen::value-enum-required"]);
}

#[test]
fn the_value_enum_can_be_turned_off() {
  let options = waive_query_root().with_interfaces(InterfaceOptions::new().with_value_enum(false));
  let without = SECTION.replace("  owner: Node }", " }");
  let output = generate(&one(&without), &options);
  assert!(codes(&output).is_empty(), "{:#?}", output.diagnostics());
  assert!(!output.file().is_some_and(|file| file.contains("NodeValue")));
  assert_eq!(
    codes(&generate(&one(SECTION), &options)),
    ["smear::codegen::value-enum-required"]
  );
}

#[test]
fn derived_names_follow_and_collide() {
  let output = run("interface Node @rust(name: \"N\") { id: ID! }\n");
  let file = output.file().expect("a file");
  assert!(file.contains("pub trait NExt") && file.contains("pub enum NValue"));

  let text = "interface Node { id: ID! }\ntype NodeValue { a: Int }\n";
  let output = run(text);
  assert_eq!(codes(&output), ["smear::codegen::name-collision"]);
  let (at, labelled, message) = report(&output, DiagnosticKind::NameCollision);
  assert_eq!((at, labelled), (text.find("Node"), true));
  assert!(message.contains("`NodeValue`"), "{message}");

  let text = "interface Node { id: ID! }\n\
              type User implements Node { id: ID! }\n\
              mod m { type User implements ~::Node { id: ID! } }\n";
  let output = run(text);
  assert_eq!(codes(&output), ["smear::codegen::name-collision"]);
  let (at, labelled, _) = report(&output, DiagnosticKind::NameCollision);
  assert_eq!((at, labelled), (text.find("~::Node"), true));
}

#[test]
fn each_part_of_an_interface_has_its_place() {
  let analysis = analyze(&[("schema.graphqlx", SECTION)]);
  let package: Package<&str> = Package::new("app", Layout::Flat, Tier::Std)
    .with_files([SourceFile::new("schema.graphqlx", SECTION)]);
  let texts = analysis.sources().bind(&package, &[]);
  let base = crate::Base::new(waive_query_root());
  let output = crate::generate(&base, &analysis, &texts);
  let file = output.file().expect("a file");
  let table = output.spans().expect("a table");
  let start = |after: &str, part: &str| {
    let from = file.find(after).unwrap_or_else(|| panic!("no `{after}`"));
    let entry = table
      .entries()
      .iter()
      .find(|entry| entry.from >= from && entry.name == part)
      .unwrap_or_else(|| panic!("no `{part}` after `{after}`"));
    entry.place.as_ref().map(|place| place.start)
  };
  assert_eq!(start("pub trait Node:", "id"), SECTION.find("id: ID!"));
  let user = SECTION.find("type User").expect("`User`");
  let at = |text: &str| SECTION[user..].find(text).map(|at| at + user);
  assert_eq!(
    start("impl super::app::Node for super::app::User", "id"),
    at("id: ID!")
  );
  assert_eq!(start("pub enum NodeValue", "User"), at("Node"));
}

/// The self type of each impl of the trait `trait_`, among `items`, in order.
fn implementors(items: &[Item], trait_: &str) -> Vec<String> {
  items
    .iter()
    .filter_map(|item| match item {
      Item::Impl(item) if compact(&item.trait_.as_ref()?.0) == trait_ => {
        assert!(item.items.is_empty());
        Some(compact(&item.self_ty))
      }
      _ => None,
    })
    .collect()
}

#[test]
fn an_interface_has_its_markers_as_supertraits() {
  let output = run(
    "interface Mark @marker\n\
     interface Node implements Mark { id: ID! }\n\
     type T implements Mark & Node { id: ID! }\n",
  );
  assert!(codes(&output).is_empty(), "{:#?}", output.diagnostics());
  let (_, app) = parsed(&output);
  let supers = app.iter().find_map(|item| match item {
    Item::Trait(item) if item.ident == "Node" => Some(compact(&item.supertraits)),
    _ => None,
  });
  assert_eq!(supers.as_deref(), Some("super::Typename+super::app::Mark"));
  assert_eq!(
    implementors(&app, "super::app::Mark"),
    ["super::app::NodeValue", "super::app::T"]
  );
}

#[test]
fn a_marker_is_implemented_once_for_each_rust_type() {
  let output = run(
    "interface Mark @marker\n\
     scalar A implements Mark @extern(lang: \"rust\", type: \"String\")\n\
     scalar B implements Mark @extern(lang: \"rust\", type: \"std::string::String\")\n\
     enum E implements Mark { X }\n\
     type O implements Mark { a: Int }\n\
     scalar Lost implements Mark\n",
  );
  assert!(codes(&output).is_empty(), "{:#?}", output.diagnostics());
  let (_, app) = parsed(&output);
  assert_eq!(
    implementors(&app, "super::app::Mark"),
    ["::std::string::String", "super::app::E", "super::app::O"]
  );
}

#[test]
fn a_marker_is_for_the_type_the_schema_names() {
  let output = run(
    "schema @repr(for: User, lang: \"rust\", type: \"crate::MyUser\") { query: Query }\n\
     type Query { ok: Int }\n\
     interface Mark @marker\n\
     scalar Ints implements Mark @extern(lang: \"rust\", type: \"Vec<i32>\")\n\
     type User implements Mark { a: Int }\n",
  );
  assert!(codes(&output).is_empty(), "{:#?}", output.diagnostics());
  let (_, app) = parsed(&output);
  assert_eq!(
    implementors(&app, "super::app::Mark"),
    [
      "::std::vec::Vec<::core::primitive::i32>",
      "super::app::User",
      "crate::MyUser",
    ]
  );

  // The package's own `String` stands in the built-in's place, and is the built-in still. An extension
  // of the built-in that lists a marker is the analysis's to refuse.
  let text = "interface Mark @marker\nscalar String implements Mark\n";
  let output = run(text);
  assert_eq!(codes(&output), ["smear::codegen::unsupported"]);
  let (at, ..) = report(&output, DiagnosticKind::Unsupported);
  assert_eq!(at, text.rfind("Mark"));
}

/// The schema of a generic interface of each form, and what implements them.
const GENERIC: &str = "interface Node { id: ID! }\n\
  interface Edge<T> { node: T! }\n\
  interface Holder<T> { item: T!  maybe: T  items: [T!]! }\n\
  type User implements Node { id: ID! }\n\
  type UserEdge implements Edge<User> { node: User! }\n\
  type Users implements Holder<User> { item: User!  maybe: User  items: [User!]! }\n\
  type Row<T> implements Holder<T> where T: Node { item: T!  maybe: T  items: [T!]! }\n";

/// The trait `name`, without its methods and docs.
fn trait_head(items: &[Item], name: &str) -> String {
  items
    .iter()
    .find_map(|item| match item {
      Item::Trait(item) if item.ident == name => Some(compact(&syn::ItemTrait {
        attrs: Vec::new(),
        items: Vec::new(),
        ..item.clone()
      })),
      _ => None,
    })
    .unwrap_or_else(|| panic!("no trait `{name}`"))
}

/// Whether `item` is for a value enum, which implements what the objects it holds do.
fn is_for_an_enum(item: &syn::ItemImpl) -> bool {
  compact(&item.self_ty).ends_with("Value")
}

/// The headers of the objects' impls of the trait `name` among `items`.
fn impls_of(items: &[Item], name: &str) -> Vec<String> {
  items
    .iter()
    .filter_map(|item| match item {
      Item::Impl(item) if !is_for_an_enum(item) => {
        let (path, _) = item.trait_.as_ref()?;
        (path.segments.last()?.ident == name).then(|| compact(path))
      }
      _ => None,
    })
    .collect()
}

/// The method `name` of the first object's impl of `trait_`: its return type and its body.
fn answered(items: &[Item], trait_: &str, name: &str) -> Option<(String, String)> {
  items.iter().find_map(|item| {
    let Item::Impl(item) = item else {
      return None;
    };
    if compact(&item.trait_.as_ref()?.0) != trait_ || is_for_an_enum(item) {
      return None;
    }
    item.items.iter().find_map(|item| match item {
      ImplItem::Fn(item) if item.sig.ident == name => {
        let ty = compact(&item.sig.output);
        let body = item.block.stmts.iter().map(compact).collect();
        Some((ty, body))
      }
      _ => None,
    })
  })
}

#[test]
fn a_generic_interface_is_a_generic_trait() {
  let output = run(GENERIC);
  assert!(codes(&output).is_empty(), "{:#?}", output.diagnostics());
  let (_, app) = parsed(&output);
  let nullness = "::vitrina::Nullness<super::Scope>";
  assert_eq!(
    trait_head(&app, "Edge"),
    "pubtraitEdge<T>:super::Typename{}"
  );
  assert_eq!(getters(&app, "Edge"), ["fnnode(&self)->&T"]);
  assert_eq!(
    trait_head(&app, "Holder"),
    format!("pubtraitHolder<T:{nullness}>:super::Typename{{}}")
  );
  assert_eq!(
    getters(&app, "Holder"),
    [
      "fnitem(&self)->&T::NonNull",
      "fnmaybe(&self)->&T",
      "fnitems(&self)->&[T::NonNull]",
    ]
  );
  assert_eq!(
    trait_head(&app, "HolderExt"),
    format!("pubtraitHolderExt<T:{nullness}>:super::app::Holder<T>{{}}")
  );
  let user = "&super::app::User";
  assert_eq!(
    answered(&app, "super::app::Edge<super::app::User>", "node"),
    Some((format!("->{user}"), String::from("&self.node")))
  );
  let holder = "super::app::Holder<::core::option::Option<super::app::User>>";
  assert_eq!(
    answered(&app, holder, "item"),
    Some((format!("->{user}"), String::from("&self.item")))
  );
  assert_eq!(
    answered(&app, holder, "maybe"),
    Some((
      String::from("->&::core::option::Option<super::app::User>"),
      String::from("&self.maybe")
    ))
  );
  let text = output.file().expect("a file");
  let text: String = text.chars().filter(|char| !char.is_whitespace()).collect();
  let clause = "whereT::NonNull:super::app::Node{";
  assert!(
    text.contains(&format!(
      "impl<T:{nullness}>super::app::Holder<T>forsuper::app::Row<T>{clause}"
    )),
    "{text}"
  );
  assert!(
    text.contains(&format!("pubstructRow<T:{nullness}>{clause}")),
    "{text}"
  );
  assert!(!text.contains("HolderValue"), "{text}");
}

#[test]
fn each_implementor_implements_its_own_instantiation() {
  for (entry, expected) in [
    (
      "Same<U>",
      "super::app::Same<::core::option::Option<super::app::U>>",
    ),
    ("Same<U!>", "super::app::Same<super::app::U>"),
  ] {
    let output = run(&format!(
      "interface Same<T> {{ same: Boolean! }}\ntype U implements {entry} {{ same: Boolean! }}\n"
    ));
    assert!(codes(&output).is_empty(), "{:#?}", output.diagnostics());
    let (_, app) = parsed(&output);
    assert_eq!(impls_of(&app, "Same"), [expected]);
  }
}

/// An interface's field; an object with its entry; the trait it implements; and what the method
/// answers and does, or none for one left out.
struct Row(
  &'static str,
  &'static str,
  &'static str,
  Option<(&'static str, &'static str)>,
);

#[test]
fn a_getter_under_arguments() {
  let some = "::core::option::Option";
  // The interface's field, the object with its entry, the trait it implements, and what the method
  // answers and does; none for one left out.
  let rows = &[
    Row(
      "v: T!",
      "type O implements H<User> { v: User! }",
      "H<super::app::User>",
      Some(("&super::app::User", "&self.v")),
    ),
    Row(
      "v: T!",
      "type O implements H<User!> { v: User! }",
      "H<super::app::User>",
      Some(("&super::app::User", "&self.v")),
    ),
    Row(
      "v: T!",
      "type O implements H<User> { v: User! @heap }",
      "H<super::app::User>",
      Some(("&super::app::User", "&*self.v")),
    ),
    Row(
      "v: T",
      "type O implements H<User> { v: User }",
      "H<OPTION<super::app::User>>",
      Some(("&OPTION<super::app::User>", "&self.v")),
    ),
    Row(
      "v: T",
      "type O implements H<User> { v: User! }",
      "H<OPTION<super::app::User>>",
      None,
    ),
    Row(
      "v: T",
      "type O implements H<User!> { v: User! }",
      "H<super::app::User>",
      Some(("&super::app::User", "&self.v")),
    ),
    Row(
      "v: T",
      "type O implements H<Int> { v: Int }",
      "H<OPTION<::core::primitive::i32>>",
      Some(("&OPTION<::core::primitive::i32>", "&self.v")),
    ),
    Row(
      "v: [T!]!",
      "type O implements H<User> { v: [User!]! }",
      "H<super::app::User>",
      Some(("&[super::app::User]", "::std::vec::Vec::as_slice(&self.v)")),
    ),
    Row(
      "v: [T]",
      "type O implements H<User> { v: [User]! }",
      "H<OPTION<super::app::User>>",
      Some((
        "OPTION<&[OPTION<super::app::User>]>",
        "OPTION::Some(::std::vec::Vec::as_slice(&self.v))",
      )),
    ),
    Row(
      "v: T!",
      "type O<P> implements H<P> { v: P! }",
      "H<P>",
      Some(("&P", "&self.v")),
    ),
    Row(
      "v: T!  w: T",
      "type O<P> implements H<P> { v: P!  w: P }",
      "H<P>",
      Some(("&P::NonNull", "&self.v")),
    ),
    Row(
      "v: T!  w: T",
      "type O<P> implements H<P!> { v: P!  w: P! }",
      "H<P::NonNull>",
      Some(("&P::NonNull", "&self.v")),
    ),
    Row(
      "v: Int! @repr(lang: \"rust\", type: \"crate::W<T>\")",
      "type O<T> implements H<[T!]!> { v: Int! @repr(lang: \"rust\", type: \"crate::W<T>\") }",
      "H<::std::vec::Vec<T::NonNull>>",
      None,
    ),
  ];
  for &Row(field, object, trait_, expected) in rows {
    let output = run(&format!(
      "type User {{ a: Int }}\ninterface H<T> {{ {field} }}\n{object}\n"
    ));
    let (_, app) = parsed(&output);
    let trait_ = format!("super::app::{}", trait_.replace("OPTION", some));
    assert_eq!(impls_of(&app, "H"), [trait_.as_str()], "{field}, {object}");
    let found = answered(&app, &trait_, "v");
    let expected = expected.map(|(ty, body)| {
      (
        format!("->{}", ty.replace("OPTION", some)),
        body.replace("OPTION", some),
      )
    });
    assert_eq!(found, expected, "{field}, {object}");
    let left_out: &[&str] = if expected.is_none() {
      &["smear::codegen::getter-left-out"]
    } else {
      &[]
    };
    assert_eq!(codes(&output), left_out, "{field}, {object}");
  }

  // Each argument is put in the place of its own parameter, in one pass.
  let output =
    run("interface H<A, B> { a: A!  b: B! }\ntype O<A, B> implements H<B, A> { a: B!  b: A! }\n");
  let (_, app) = parsed(&output);
  for (name, ty) in [("a", "->&B"), ("b", "->&A")] {
    let found = answered(&app, "super::app::H<B,A>", name).expect("the getter");
    assert_eq!(found.0, ty, "{name}");
  }
}

#[test]
fn two_entries_of_one_interface() {
  // How many impls the object has of the interface; none for a refusal.
  let rows: &[(&str, Option<&[&str]>)] = &[
    (
      "type P implements H<Int> & H<Int!>",
      Some(&["H<OPTION<INT>>", "H<INT>"]),
    ),
    ("type P implements G<Int> & G<Int!>", Some(&["G<INT>"])),
    (
      "type P implements H<string> & H<id>",
      Some(&["H<OPTION<::packvec::Utf8Bytes>>"]),
    ),
    (
      "type P implements H<Ints!> & H<[Int!]!>",
      Some(&["H<::std::vec::Vec<INT>>"]),
    ),
    ("type P<A> implements G<A> & G<A!>", Some(&["G<A>"])),
    ("type P<A> implements H<Ints!> & H<[A]!>", None),
    ("type P<A, B> implements H<A> & H<B>", None),
    ("type P<A> implements H<A> & H<Int>", None),
    ("type P<A> implements H<A> & H<A!>", None),
    ("type P<A> implements H<A!> & H<[A]>", None),
    ("type P<A> implements H<A!> & H<Int>", None),
    ("type P<A> implements H<[A]> & H<[Int]>", None),
    ("type P<u8> implements H<u8> & H<Octet!>", None),
    (
      "type P<A> implements H<A> & H<[A]>",
      Some(&["H<A>", "H<OPTION<::std::vec::Vec<A>>>"]),
    ),
    (
      "type P<A> implements H<A> & H<[A!]>",
      Some(&["H<A>", "H<OPTION<::std::vec::Vec<A::NonNull>>>"]),
    ),
  ];
  for &(object, expected) in rows {
    let field = if object.contains(" G<") {
      let of = if object.contains("<A>") { "A" } else { "Int" };
      format!("v: {of}!")
    } else {
      String::from("n: Int")
    };
    let text = format!(
      "interface H<T> {{ n: Int }}\ninterface G<T> {{ v: T! }}\n\
       scalar Ints @extern(lang: \"rust\", type: \"Vec<i32>\")\n\
       scalar Octet @extern(lang: \"rust\", type: \"u8\")\n{object} {{ {field} }}\n"
    );
    let output = run(&text);
    let Some(expected) = expected else {
      assert_eq!(codes(&output), ["smear::codegen::unsupported"], "{object}");
      let (at, labelled, _) = report(&output, DiagnosticKind::Unsupported);
      let second = text.find(" & H<").map(|at| at + " & ".len());
      assert_eq!((at, labelled), (second, true), "{object}");
      continue;
    };
    assert!(
      codes(&output).is_empty(),
      "{object}: {:#?}",
      output.diagnostics()
    );
    let (_, app) = parsed(&output);
    let expected: Vec<String> = expected
      .iter()
      .map(|one| {
        let one = one.replace("OPTION", "::core::option::Option");
        format!(
          "super::app::{}",
          one.replace("INT", "::core::primitive::i32")
        )
      })
      .collect();
    let name = if object.contains(" G<") { "G" } else { "H" };
    assert_eq!(impls_of(&app, name), expected, "{object}");
  }

  // On an interface they are supertraits, of which one Rust trait is written once.
  for (child, expected) in [
    (
      "interface C<T> implements H<T> & H<Int> { n: Int }",
      "super::Typename+super::app::H<T>+\
       super::app::H<::core::option::Option<::core::primitive::i32>>{}",
    ),
    (
      "interface C implements G<Int> & G<Int!> { v: Int! }",
      "super::Typename+super::app::G<::core::primitive::i32>{}",
    ),
  ] {
    let output = run(&format!(
      "interface H<T> {{ n: Int }}\ninterface G<T> {{ v: T! }}\n{child}\n"
    ));
    let (_, app) = parsed(&output);
    let head = trait_head(&app, "C");
    assert!(head.ends_with(expected), "{child}: {head}");
  }
}

#[test]
fn an_object_with_two_traits_is_called_by_the_trait() {
  let output = run(
    "interface H<T> { n: Int }\ninterface Named implements H<Int> { n: Int }\n\
     type P implements Named & H<Int> & H<Int!> { n: Int }\ntype Q { x: Named }\n",
  );
  assert!(codes(&output).is_empty(), "{:#?}", output.diagnostics());
  let (_, app) = parsed(&output);
  let trait_ = "super::app::H<::core::option::Option<::core::primitive::i32>>";
  let found = body(&app, &format!("impl{trait_}forsuper::app::NamedValue"), "n");
  assert_eq!(
    found.replace(",}", "}"),
    format!(
      "matchself{{super::app::NamedValue::P(__value)=><super::app::Pas{trait_}>::n(__value)}}"
    )
  );
}

#[test]
fn a_position_that_names_a_generic_interface() {
  let interface = "interface H<T> { n: Int }\n";
  let output = run(&format!("{interface}type Q {{ h: H<Int> }}\n"));
  assert!(codes(&output).is_empty(), "{:#?}", output.diagnostics());
  assert!(dense(&output).contains("h:::core::option::Option<super::app::HIntValue>"));

  let output = run(&format!(
    "{interface}interface Rack {{ h: H<Int> }}\ntype A implements H<Int> {{ n: Int }}\n\
     type R implements Rack {{ h: A }}\n"
  ));
  assert!(codes(&output).is_empty(), "{:#?}", output.diagnostics());
  let (_, app) = parsed(&output);
  let int = "::core::option::Option<::core::primitive::i32>";
  let lent = format!("::core::option::Option<&dynsuper::app::H<{int}>>");
  assert_eq!(getters(&app, "Rack"), [format!("fnh(&self)->{lent}")]);
  let (ty, body) = answered(&app, "super::app::Rack", "h").expect("the getter");
  assert_eq!(ty, format!("->{lent}"));
  assert!(body.starts_with("match&self.h{"), "{body}");
}

#[test]
fn a_getter_reads_what_the_arguments_make_of_it() {
  let object = |storage: &str| {
    format!(
      "interface H<T> {{ v: Int! @repr(lang: \"rust\", type: \"crate::W<T>\") }}\n\
       type O<T> implements H<[T!]!> {{ v: Int! @repr(lang: \"rust\", type: \"{storage}\") }}\n"
    )
  };
  let output = run(&object("crate::W<::std::vec::Vec<T::NonNull>>"));
  assert!(codes(&output).is_empty(), "{:#?}", output.diagnostics());
  let (_, app) = parsed(&output);
  let held = "::std::vec::Vec<T::NonNull>";
  assert_eq!(
    answered(&app, &format!("super::app::H<{held}>"), "v"),
    Some((format!("->&crate::W<{held}>"), String::from("&self.v")))
  );

  for (entry, w, trait_, expected) in [
    ("P", "P", "super::app::H<P>", "->&P"),
    ("P!", "P!", "super::app::H<P::NonNull>", "->&P::NonNull"),
  ] {
    let output = run(&format!(
      "interface H<T> {{ v: T!  w: T }}\ntype O<P> implements H<{entry}> {{ v: P!  w: {w} }}\n"
    ));
    let (_, app) = parsed(&output);
    assert_eq!(
      answered(&app, trait_, "w"),
      Some((String::from(expected), String::from("&self.w"))),
      "{entry}"
    );
  }
}

/// `output`'s file with no white space, which was written with nothing reported.
fn dense(output: &Output) -> String {
  assert!(codes(output).is_empty(), "{:#?}", output.diagnostics());
  let file = output.file().expect("a file");
  file.chars().filter(|char| !char.is_whitespace()).collect()
}

/// The interfaces that the schemas below are over: `S` shows an argument's `!`, `G` does not, and `H` shows
/// it and never names its parameter.
const INSTANTIATED: &str = "interface S<T> { v: T }\ninterface G<T> { v: T! }\n\
                            interface H<T> { n: Int }\n";

fn instantiated(types: &str) -> Output {
  run(&format!("{INSTANTIATED}{types}\n"))
}

/// The value enums among `items`, each with its variants.
fn value_enums(items: &[Item]) -> Vec<String> {
  let enums = items.iter().filter_map(|item| match item {
    Item::Enum(item) if item.ident.to_string().ends_with("Value") => {
      let variants: Vec<String> = item
        .variants
        .iter()
        .map(|variant| format!("{}{}", variant.ident, compact(&variant.fields)))
        .collect();
      Some(format!("{} {}", item.ident, variants.join(" ")))
    }
    _ => None,
  });
  enums
    .map(|text| text.trim_end().replace("super::app::", ""))
    .collect()
}

const I32: &str = "::core::option::Option<::core::primitive::i32>";

#[test]
fn an_instantiation_has_its_own_enum() {
  let output = instantiated(
    "type A implements S<Int> { v: Int }\ntype B implements S<Int!> { v: Int! }\n\
     type Q { x: S<Int>  y: S<Int!> }",
  );
  let text = dense(&output);
  for field in [
    "x:::core::option::Option<super::app::SIntValue>",
    "y:::core::option::Option<super::app::SIntNonNullValue>",
  ] {
    assert!(text.contains(field), "no `{field}`: {text}");
  }
  let (_, app) = parsed(&output);
  assert_eq!(
    value_enums(&app),
    ["SIntValue A(A)", "SIntNonNullValue B(B)"]
  );
}

#[test]
fn two_types_that_rust_does_not_tell_apart_have_one() {
  let output = instantiated(
    "type A implements G<Int> { v: Int! }\ntype B implements G<Int!> { v: Int! }\n\
     type Q { x: G<Int>  y: G<Int!> }",
  );
  let text = dense(&output);
  assert!(
    text.contains(
      "pubstructQ{x:::core::option::Option<super::app::GIntValue>,\
       y:::core::option::Option<super::app::GIntValue>,}"
    ),
    "{text}"
  );
  assert_eq!(value_enums(&parsed(&output).1), ["GIntValue A(A) B(B)"]);

  let output = instantiated(
    "type User { a: Int }\ntype Conn<T> { items: [T!]! }\n\
     type C implements G<Conn<User>> { v: Conn<User>! }\ntype Q { x: G<Conn<User!>> }",
  );
  assert!(codes(&output).is_empty(), "{:#?}", output.diagnostics());
  assert_eq!(value_enums(&parsed(&output).1), ["GConnUserValue C(C)"]);
}

#[test]
fn each_name_says_what_rust_shows() {
  for (position, name) in [
    ("G<[Int]>", "GIntListValue"),
    ("G<[Int!]!>", "GIntNonNullListValue"),
    ("S<[Int!]!>", "SIntNonNullListNonNullValue"),
    ("G<^::std::HashMap<String!, Int>>", "GHashMapStringIntValue"),
    ("G<user_row>", "GUserRowValue"),
    ("G<Float>", "GFloatValue"),
    ("G<Boolean>", "GBooleanValue"),
    ("G<ID>", "GIdValue"),
    ("G<string>", "GStringValue"),
    ("G<u8>", "GU8Value"),
    ("G<[ID!]>", "GIdNonNullListValue"),
  ] {
    let output = instantiated(&format!(
      "type user_row {{ a: Int }}\ntype Q {{ x: {position} }}"
    ));
    assert!(codes(&output).is_empty(), "{:#?}", output.diagnostics());
    assert_eq!(value_enums(&parsed(&output).1), [name], "{position}");
  }

  // One scalar by two names is one type, and has one enum.
  let output = instantiated("type Q { x: G<i32>  y: G<Int> }");
  assert_eq!(value_enums(&parsed(&output).1), ["GIntValue"]);

  // An alias of the schema's names no enum.
  let output = instantiated(
    "type User { a: Int }\ninterface Edge<T> { of: T }\n\
     type UserEdge = Edge<User>\ntype Q { x: UserEdge }",
  );
  assert!(codes(&output).is_empty(), "{:#?}", output.diagnostics());
  assert_eq!(value_enums(&parsed(&output).1), ["EdgeUserValue"]);
}

#[test]
fn two_scalars_of_one_rust_type_have_two() {
  let output = instantiated(
    "scalar Email @extern(lang: \"rust\", type: \"String\")\n\
     scalar Url @extern(lang: \"rust\", type: \"String\")\n\
     type A implements H<Email> { n: Int }\ntype B implements H<Url> { n: Int }\n\
     type P implements H<Email> & H<Url> { n: Int }\ntype Q { x: H<Email>  y: H<Url> }",
  );
  let (_, app) = parsed(&output);
  assert_eq!(
    value_enums(&app),
    ["HEmailValue A(A) P(P)", "HUrlValue B(B) P(P)"]
  );
  let text = dense(&output);
  let string = "<::core::option::Option<::std::string::String>>forsuper::app::P{";
  assert_eq!(text.matches(&format!("::H{string}")).count(), 1, "{text}");
  assert_eq!(
    text.matches(&format!("::HExt{string}")).count(),
    1,
    "{text}"
  );
  let ext = text.split(&format!("::HExt{string}")).nth(1).expect("it");
  let value = ext.find("typeValue=super::app::HEmailValue;");
  assert!(value.is_some_and(|at| at < 120), "{ext}");
}

#[test]
fn an_object_in_two_enums_is_called_by_its_trait() {
  let output =
    instantiated("type P implements H<Int> & H<Int!> { n: Int }\ntype Q { x: H<Int>  y: H<Int!> }");
  assert!(codes(&output).is_empty(), "{:#?}", output.diagnostics());
  let (_, app) = parsed(&output);
  assert_eq!(
    value_enums(&app),
    ["HIntValue P(P)", "HIntNonNullValue P(P)"]
  );
  for (name, arg) in [
    ("HIntValue", I32),
    ("HIntNonNullValue", "::core::primitive::i32"),
  ] {
    let trait_ = format!("super::app::H<{arg}>");
    let found = body(&app, &format!("impl{trait_}forsuper::app::{name}"), "n");
    assert!(
      found.contains(&format!("=><super::app::Pas{trait_}>::n(__value)")),
      "{found}"
    );
  }
}

#[test]
fn an_enum_implements_what_its_interface_lists() {
  let output = instantiated(
    "interface Mark @marker\ninterface N implements Mark { id: ID! }\n\
     interface S2<T> implements S<T> & N & Mark { v: T  id: ID! }\n\
     type A implements S2<Int> & S<Int> & N & Mark { v: Int  id: ID! }\ntype Q { x: S2<Int> }",
  );
  let text = dense(&output);
  for trait_ in [
    String::from("super::Typename"),
    format!("super::app::S2<{I32}>"),
    format!("super::app::S<{I32}>"),
    String::from("super::app::N"),
    String::from("super::app::Mark"),
  ] {
    let header = format!("impl{trait_}forsuper::app::S2IntValue{{");
    assert_eq!(text.matches(&header).count(), 1, "{header}: {text}");
  }
}

#[test]
fn two_traits_of_an_enum_can_be_one() {
  let output = instantiated(
    "interface S3<T> implements H<T> & H<string> { n: Int }\n\
     type A implements S3<id> & H<id> & H<string> { n: Int }\ntype Q { x: S3<id> }",
  );
  let text = dense(&output);
  let bytes = "::core::option::Option<::packvec::Utf8Bytes>";
  let (_, app) = parsed(&output);
  assert_eq!(
    trait_head(&app, "S3"),
    format!("pubtraitS3<T>:super::Typename+super::app::H<T>+super::app::H<{bytes}>{{}}")
  );
  for of in ["S3IdValue", "A"] {
    let header = format!("implsuper::app::H<{bytes}>forsuper::app::{of}{{");
    assert_eq!(text.matches(&header).count(), 1, "{header}: {text}");
  }
}

#[test]
fn an_instantiation_nothing_implements_has_an_empty_enum() {
  let output = instantiated("type Q { x: S<Int> }");
  assert!(codes(&output).is_empty(), "{:#?}", output.diagnostics());
  let (_, app) = parsed(&output);
  assert_eq!(value_enums(&app), ["SIntValue"]);
  let header = format!("implsuper::app::S<{I32}>forsuper::app::SIntValue");
  assert_eq!(body(&app, &header, "v"), "match*self{}");
}

#[test]
fn a_position_that_can_have_none_says_why() {
  let off = InterfaceOptions::new().with_value_enum(false);
  for (types, at, reason, options) in [
    (
      "type Box<T> { s: S<T> }",
      "S<T> }",
      "`S<T>` has a value enum for each type the schema writes, and none for a parameter",
      waive_query_root(),
    ),
    (
      "type Row<T> implements S<T> { v: T }\ntype Q { x: S<Int> }",
      "S<Int> }",
      "the generic object `Row` implements it",
      waive_query_root(),
    ),
    (
      "type Q { x: S<Int> }",
      "S<Int> }",
      "`InterfaceOptions::with_value_enum` turns it off",
      waive_query_root().with_interfaces(off),
    ),
  ] {
    let text = format!("{INSTANTIATED}{types}\n");
    let output = generate(&one(&text), &options);
    assert_eq!(
      codes(&output),
      ["smear::codegen::value-enum-required"],
      "{types}"
    );
    let (found, _, message) = report(&output, DiagnosticKind::ValueEnumRequired);
    assert_eq!(found, text.rfind(at), "{types}");
    assert!(message.contains(reason), "{message}");
  }
}

#[test]
fn a_held_implementor_speaks_for_its_own_instance() {
  let text = |fields: &str| {
    format!(
      "schema @repr(for: A, lang: \"rust\", type: \"crate::A\") {{ query: Q }}\n{INSTANTIATED}\
       type A implements H<Int> {{ n: Int }}\ntype B implements H<String> {{ n: Int }}\n\
       type Q {{ {fields}y: H<String> }}\n"
    )
  };
  let whole = text("x: H<Int>  ");
  let output = run(&whole);
  assert_eq!(codes(&output), ["smear::codegen::value-enum-required"]);
  let (at, _, message) = report(&output, DiagnosticKind::ValueEnumRequired);
  assert_eq!(at, whole.find("x: H").map(|at| at + 3));
  assert!(
    message.contains("`A` implements it, and is held as `crate::A`"),
    "{message}"
  );

  let output = run(&text(""));
  assert!(codes(&output).is_empty(), "{:#?}", output.diagnostics());
  let (_, app) = parsed(&output);
  assert_eq!(value_enums(&app), ["HStringValue B(B)"]);
  // Every implementor would give the type, and `A` has none.
  let text = dense(&output);
  let ext = text.split("pubtraitHExt<T>").nth(1).expect("the trait");
  let ext = ext.split_once('}').expect("its end").0;
  assert!(
    ext.contains("TYPENAME") && !ext.contains("typeValue"),
    "{ext}"
  );
}

#[test]
fn only_what_the_run_maps_has_one() {
  let text = format!(
    "{INSTANTIATED}type Secret {{ n: Int }}\ntype S1 implements G<Secret> {{ v: Secret! }}\n\
     type Q {{ x: G<Secret>  y: Int }}\n"
  );
  let analysis = one(&text);
  let model = analysis.model();
  let def = |name: &str| {
    let mut defs = model.defs().into_iter();
    defs
      .find(|&id| model.def(id).name() == name)
      .unwrap_or_else(|| panic!("no `{name}`"))
  };
  let mut plan = Plan::new(&analysis);
  let field = model.def(def("Q")).fields().into_iter().next();
  plan
    .leave_out(field.expect("`x`"))
    .skip(def("Secret"))
    .skip(def("S1"));
  let base = Base::new(waive_query_root());
  let output = run_with(&base, plan, &[], &analysis);
  assert!(codes(&output).is_empty(), "{:#?}", output.diagnostics());
  assert!(value_enums(&parsed(&output).1).is_empty());
}

#[test]
fn two_enums_of_one_name_collide() {
  let output = run(
    "interface Holder<T> { v: T }\ninterface HolderInt { n: Int }\ntype Q { x: Holder<Int> }\n",
  );
  assert_eq!(codes(&output), ["smear::codegen::name-collision"]);
  let (.., message) = report(&output, DiagnosticKind::NameCollision);
  for part in ["the value enum of `Holder<Int>`", "`HolderIntValue`"] {
    assert!(message.contains(part), "{message}");
  }
}

#[test]
fn two_scalars_that_share_a_name_collide() {
  let output = run(
    "mod geo { scalar Float @extern(lang: \"rust\", type: \"crate::Float\") }\n\
     interface Edge<T> { v: T }\ntype Q { x: Edge<f64>  y: Edge<~::geo::Float> }\n",
  );
  assert_eq!(codes(&output), ["smear::codegen::name-collision"]);
  let (.., message) = report(&output, DiagnosticKind::NameCollision);
  assert!(message.contains("`EdgeFloatValue`"), "{message}");
}

#[test]
fn a_field_of_an_instantiation_lends_its_trait_object() {
  let output = instantiated(
    "interface Rack { h: H<Int> }\ntype A implements H<Int> { n: Int }\n\
     type R implements Rack { h: H<Int> }",
  );
  assert!(codes(&output).is_empty(), "{:#?}", output.diagnostics());
  let (_, app) = parsed(&output);
  assert!(answered(&app, "super::app::Rack", "h").is_some());
}

#[test]
fn an_instantiation_has_the_default_that_is_one_of_its_values() {
  let text = "interface S<T> { v: T } = A\ntype A implements S<Int> { v: Int }\n\
              type Q { x: S<Int>! }\n";
  let options = waive_query_root().with_default_impls(true);
  let text = dense(&generate(&one(text), &options));
  let header = "impl::core::default::Defaultforsuper::app::SIntValue{";
  assert!(text.contains(header), "{text}");
}

/// The impls of the marker `Tag` among `items`, each as it is written but for `super::app::`, sorted.
fn tags(items: &[Item]) -> Vec<String> {
  let impls = items.iter().filter_map(|item| match item {
    Item::Impl(item) => {
      let (path, _) = item.trait_.as_ref()?;
      let head = syn::ItemImpl {
        attrs: Vec::new(),
        ..item.clone()
      };
      let is_tag = path.segments.last()?.ident == "Tag";
      is_tag.then(|| compact(&head).replace("super::app::", ""))
    }
    _ => None,
  });
  let mut impls: Vec<String> = impls.collect();
  impls.sort_unstable();
  impls
}

/// A scalar of the Rust type `ty`, with what stands before its directive.
fn scalar(head: &str, ty: &str) -> String {
  format!("scalar {head} @extern(lang: \"rust\", type: \"{ty}\")\n")
}

#[test]
fn a_marker_with_parameters_is_implemented_once() {
  let small = "smallvec::SmallVec";
  let some = |ty: &str| format!("::core::option::Option<{ty}>");
  let int = "::core::primitive::i32";
  let bytes = "::packvec::Utf8Bytes";
  let string = "::std::string::String";
  let array = "[::core::primitive::u8;32]";
  let one = |arg: &str, of: &str| format!("implTag<{arg}>for{of}{{}}");
  let nullness = "::vitrina::Nullness<super::Scope>";
  let bag = scalar("Bag<T> implements Tag<T>", small);
  let rows: Vec<(String, Vec<String>)> = vec![
    (
      scalar("C implements Tag<Int> & Tag<String>", "crate::C"),
      vec![one(&some(int), "crate::C"), one(&some(bytes), "crate::C")],
    ),
    (
      scalar("A implements Tag<Int>", "String") + &scalar("B implements Tag<Int>", "String"),
      vec![one(&some(int), string)],
    ),
    (
      scalar("A implements Tag<Int>", "String") + &scalar("B implements Tag<Int!>", "String"),
      vec![one(&some(int), string), one(int, string)],
    ),
    (
      format!("{bag}{}", scalar("Sack<X> implements Tag<X>", small)),
      vec![String::from("impl<A0>Tag<A0>forsmallvec::SmallVec<A0>{}")],
    ),
    (
      scalar("Bag<T> implements Tag<T!>", small),
      vec![format!(
        "impl<A0:{nullness}>Tag<A0::NonNull>forsmallvec::SmallVec<A0>{{}}"
      )],
    ),
    (
      scalar("A implements Tag<Int>", "[u8; 32]") + &scalar("B implements Tag<Int>", "[u8; 32]"),
      vec![one(&some(int), array)],
    ),
    (
      scalar("A implements Tag<Int>", "[u8; 32]") + &scalar("B implements Tag<Int!>", "[u8; 32]"),
      vec![one(&some(int), array), one(int, array)],
    ),
    (
      format!(
        "{bag}{}",
        scalar("Raw implements Tag<String>", "smallvec::SmallVec<u8>")
      ),
      vec![
        String::from("impl<A0>Tag<A0>forsmallvec::SmallVec<A0>{}"),
        one(&some(bytes), "smallvec::SmallVec<::core::primitive::u8>"),
      ],
    ),
    (
      String::from("enum E implements Tag<E!> { X }\n"),
      vec![one("E", "E")],
    ),
  ];
  for (types, mut expected) in rows {
    let output = run(&format!("interface Tag<X> @marker\n{types}"));
    assert!(
      codes(&output).is_empty(),
      "{types}: {:#?}",
      output.diagnostics()
    );
    expected.sort_unstable();
    assert_eq!(tags(&parsed(&output).1), expected, "{types}");
  }

  // An impl that reads the non-null form carries the bound that the scalar states on it.
  let output = run(
    "interface Mark @marker\ninterface Tag<X> @marker\n\
     scalar Bag<T> implements Tag<T!> @extern(lang: \"rust\", type: \"smallvec::SmallVec\") \
     where T: Mark\n",
  );
  let (_, app) = parsed(&output);
  let found = tags(&app);
  let [found] = found.as_slice() else {
    panic!("not one: {found:?}");
  };
  assert_eq!(
    found.replace(",{}", "{}"),
    format!(
      "impl<A0:{nullness}>Tag<A0::NonNull>forsmallvec::SmallVec<A0>whereA0::NonNull:Mark{{}}"
    )
  );
}

#[test]
fn two_impls_of_a_marker_that_can_be_one_are_refused() {
  let small = "smallvec::SmallVec";
  let bag = scalar("Bag<T> implements Tag<T>", small);
  for (types, at, names) in [
    (
      format!(
        "{bag}{}",
        scalar("Raw implements Tag<u8!>", "smallvec::SmallVec<u8>")
      ),
      "Tag<u8!>",
      "`Raw` and `Bag<T>` are one Rust type for some arguments",
    ),
    // `Two<Vec<X>, X>` has both.
    (
      scalar("M<A, B> implements Tag<[B]!>", "::t::Two")
        + &scalar("N<B, A> implements Tag<B>", "::t::Two"),
      "Tag<B>",
      "`N<B, A>` and `M<A, B>` are one Rust type for some arguments",
    ),
    (
      String::from("type P<A> implements Tag<A> & Tag<Int> { a: A }\n"),
      "Tag<Int>",
      "`P<A>` and `P<A>` are one Rust type for some arguments",
    ),
  ] {
    let text = format!("interface Tag<X> @marker\n{types}");
    let output = run(&text);
    assert_eq!(codes(&output), ["smear::codegen::unsupported"], "{types}");
    let (found, labelled, message) = report(&output, DiagnosticKind::Unsupported);
    assert_eq!((found, labelled), (text.find(at), true), "{types}");
    assert!(message.contains(names), "{message}");
  }
}

#[test]
fn a_bound_names_a_marker_with_parameters() {
  let output = run("interface Tag<X> @marker\ntype W<T> where T: Tag<Int> { v: T! }\n");
  let text = dense(&output);
  assert!(
    text.contains(&format!("structW<T>whereT:super::app::Tag<{I32}>")),
    "{text}"
  );
}

#[test]
fn a_value_enum_has_the_markers_of_its_own_arguments() {
  let output = run(
    "interface Tag<X> @marker\ninterface S<T> implements Tag<T> { v: T }\n\
     type A implements S<Int> & Tag<Int> { v: Int }\ntype Q { x: S<Int> }\n",
  );
  assert!(codes(&output).is_empty(), "{:#?}", output.diagnostics());
  assert_eq!(
    tags(&parsed(&output).1),
    [
      format!("implTag<{I32}>forA{{}}"),
      format!("implTag<{I32}>forSIntValue{{}}"),
    ]
  );
}
