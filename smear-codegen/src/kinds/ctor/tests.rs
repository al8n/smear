use quote::ToTokens;
use smear_compiler::graphqlx::{Def, Member, schema};
use syn::{FnArg, ImplItem, ImplItemFn, Item, Meta, parse_quote};
use tokora::diagnostic::Diagnose;
use vitrina_codegen::FieldModel;

use crate::{
  Base, CodegenOptions, Derives, DiagnosticKind, GenCx, Generator, Position, RustType, Shape,
  kinds::ctor::ORDER_HAZARD_DOC,
  test_support::{analyze_with_base, generate_with},
};

fn waive_query_root() -> CodegenOptions {
  CodegenOptions::new().with_waived([schema::MISSING_QUERY_ROOT_OPERATION_TYPE])
}

fn generate_parsed(text: &str) -> syn::File {
  generate_parsed_with(&Base::new(waive_query_root()), text)
}

fn generate_parsed_with<G: Generator + ?Sized>(generator: &G, text: &str) -> syn::File {
  let analysis = analyze_with_base(&[("schema.graphqlx", text)], generator.options().as_ref());
  let output = generate_with(generator, &analysis);
  let file = output
    .file()
    .unwrap_or_else(|| panic!("expected file, got {:#?}", output.diagnostics()));
  syn::parse_file(file).expect("generated Rust parses")
}

fn app_items(file: &syn::File) -> &[Item] {
  file
    .items
    .iter()
    .find_map(|item| match item {
      Item::Mod(m) if m.ident == "app" => m.content.as_ref().map(|(_, items)| items.as_slice()),
      _ => None,
    })
    .expect("`pub mod app`")
}

fn find_new<'a>(items: &'a [Item], struct_name: &str) -> &'a ImplItemFn {
  items
    .iter()
    .filter_map(|item| match item {
      Item::Impl(imp)
        if imp.trait_.is_none() && imp.self_ty.to_token_stream().to_string() == struct_name =>
      {
        Some(imp.items.iter().filter_map(|m| match m {
          ImplItem::Fn(f) if f.sig.ident == "new" => Some(f),
          _ => None,
        }))
      }
      _ => None,
    })
    .flatten()
    .next()
    .unwrap_or_else(|| panic!("`{struct_name}::new` not found"))
}

fn param_names(func: &ImplItemFn) -> Vec<String> {
  func
    .sig
    .inputs
    .iter()
    .filter_map(|arg| match arg {
      FnArg::Typed(pat) => Some(pat.pat.to_token_stream().to_string()),
      FnArg::Receiver(_) => None,
    })
    .collect()
}

fn doc_text(func: &ImplItemFn) -> String {
  func
    .attrs
    .iter()
    .filter_map(|attr| {
      if !attr.path().is_ident("doc") {
        return None;
      }
      let Meta::NameValue(nv) = &attr.meta else {
        return None;
      };
      if let syn::Expr::Lit(syn::ExprLit {
        lit: syn::Lit::Str(lit),
        ..
      }) = &nv.value
      {
        Some(lit.value())
      } else {
        None
      }
    })
    .collect::<Vec<_>>()
    .join("\n")
}

#[test]
fn new_takes_the_non_null_fields_with_no_default_in_member_order() {
  let file = generate_parsed(
    "input Req {\n\
       a: Int = 3\n\
       first: ID!\n\
       opt: String\n\
       second: Boolean!\n\
       withDef: Int! = 9\n\
     }\n",
  );
  let new = find_new(app_items(&file), "Req");
  assert_eq!(param_names(new), ["first", "second"]);
}

#[test]
fn a_nullable_field_starts_at_none_or_at_some_default() {
  let file = generate_parsed(
    "input Opts {\n\
       empty: Int\n\
       preset: Int = 42\n\
     }\n",
  );
  let tokens = file.to_token_stream().to_string();
  let new = find_new(app_items(&file), "Opts");
  assert!(param_names(new).is_empty());
  assert!(
    tokens.contains(":: core :: option :: Option :: None"),
    "{tokens}"
  );
  assert!(
    tokens.contains(":: core :: option :: Option :: Some (42i32)"),
    "{tokens}"
  );
}

#[test]
fn a_rust_default_is_the_whole_value_and_makes_new_non_const() {
  let file = generate_parsed(
    "use ^::codegen::rust\n\
     input Opts {\n\
       a: Int @rust(default: \"::core::option::Option::Some(7i32)\")\n\
     }\n",
  );
  let items = app_items(&file);
  let new = find_new(items, "Opts");
  assert!(param_names(new).is_empty());
  assert!(new.sig.constness.is_none());
  assert!(doc_text(new).contains("`a`"), "{}", doc_text(new));
  let tokens = file.to_token_stream().to_string();
  assert!(
    tokens.contains(":: core :: option :: Option :: Some (7i32)"),
    "{tokens}"
  );
}

#[test]
fn new_is_const_when_every_initialiser_is() {
  let file = generate_parsed(
    "input ConstOne { a: Int = 3  b: String }\n\
     input NonConst { a: Int = 3  xs: [Int!] = [1] }\n",
  );
  let items = app_items(&file);
  let const_one = find_new(items, "ConstOne");
  assert!(const_one.sig.constness.is_some());

  let non_const = find_new(items, "NonConst");
  assert!(non_const.sig.constness.is_none());
  let docs = doc_text(non_const);
  assert!(docs.contains("`xs`"), "{docs}");
}

#[test]
fn new_carries_its_two_allows() {
  let file = generate_parsed(
    "input Eight {\n\
       a: Int!  b: Int!  c: Int!  d: Int!\n\
       e: Int!  f: Int!  g: Int!  h: Int!\n\
     }\n\
     input Zero { a: Int }\n",
  );
  let items = app_items(&file);
  let eight = find_new(items, "Eight");
  assert!(eight.attrs.iter().any(|a| {
    a.to_token_stream()
      .to_string()
      .contains("too_many_arguments")
  }));
  assert!(!eight.attrs.iter().any(|a| {
    a.to_token_stream()
      .to_string()
      .contains("new_without_default")
  }));

  let zero = find_new(items, "Zero");
  assert!(zero.attrs.iter().any(|a| {
    a.to_token_stream()
      .to_string()
      .contains("new_without_default")
  }));
  assert!(!zero.attrs.iter().any(|a| {
    a.to_token_stream()
      .to_string()
      .contains("too_many_arguments")
  }));
}

#[test]
fn new_states_the_order_hazard() {
  let file = generate_parsed("type Pair { first: Int!  second: Int! }\n");
  let new = find_new(app_items(&file), "Pair");
  assert!(
    doc_text(new).contains(ORDER_HAZARD_DOC),
    "{}",
    doc_text(new)
  );
}

#[test]
fn new_with_over_seven_params_and_an_init_value_puts_allow_on_the_item() {
  let file = generate_parsed(
    "input EightPlusOpt {\n\
       a: Int!  b: Int!  c: Int!  d: Int!\n\
       e: Int!  f: Int!  g: Int!  h: Int!\n\
       opt: Int\n\
     }\n",
  );
  let items = app_items(&file);
  let def = items
    .iter()
    .find_map(|item| match item {
      Item::Struct(s) if s.ident == "EightPlusOpt" => Some(s),
      _ => None,
    })
    .expect("`EightPlusOpt` struct");
  assert!(def.attrs.iter().any(|a| {
    a.to_token_stream()
      .to_string()
      .contains("too_many_arguments")
  }));

  // Vitrina's hidden helper must carry `too_many_arguments` at most once (no duplicated_attributes).
  let helper = items
    .iter()
    .filter_map(|item| match item {
      Item::Impl(imp)
        if imp.trait_.is_none() && imp.self_ty.to_token_stream().to_string() == "EightPlusOpt" =>
      {
        Some(imp.items.iter().filter_map(|m| match m {
          ImplItem::Fn(f) if f.sig.ident == "__vitrina_ctor_0" => Some(f),
          _ => None,
        }))
      }
      _ => None,
    })
    .flatten()
    .next()
    .expect("`__vitrina_ctor_0` helper");
  let allow_count = helper
    .attrs
    .iter()
    .filter(|a| {
      a.to_token_stream()
        .to_string()
        .contains("too_many_arguments")
    })
    .count();
  assert_eq!(allow_count, 1, "attrs: {:#?}", helper.attrs);
}

/// Drops each field named `xs`.
struct WithoutXs(CodegenOptions);

impl Generator for WithoutXs {
  type Options = CodegenOptions;

  fn options(&self) -> &CodegenOptions {
    &self.0
  }

  fn field(&self, cx: &mut GenCx<'_, '_>, owner: Def<'_>, field: Member<'_>) -> Option<FieldModel> {
    if field.name() == "xs" {
      return None;
    }
    cx.default_field(self, owner, field)
  }
}

/// Asserts that `owner`'s `new` is `const` when `not_const` is `None`, and otherwise that it is not
/// and that its docs name the field `not_const` gives.
fn assert_constness(items: &[Item], owner: &str, not_const: Option<&str>) {
  let new = find_new(items, owner);
  let docs = doc_text(new);
  assert_eq!(
    new.sig.constness.is_none(),
    not_const.is_some(),
    "{owner}: {docs}"
  );
  match not_const {
    Some(field) => assert!(
      docs.contains(&format!(
        "Not `const`, because the default of `{field}` is not `const`."
      )),
      "{owner}: {docs}"
    ),
    None => assert!(!docs.contains("Not `const`"), "{owner}: {docs}"),
  }
}

#[test]
fn new_is_judged_over_the_fields_it_has() {
  let schema = "input P { xs: [Int!]! = [1]  n: Int = 1 }\n\
     input H { p: P = {} }\n";

  let base = generate_parsed(schema);
  assert_constness(app_items(&base), "P", Some("xs"));
  assert_constness(app_items(&base), "H", Some("p"));

  // A default elsewhere is lowered before a hook drops a field, so it is judged by the schema's.
  let dropped = generate_parsed_with(&WithoutXs(waive_query_root()), schema);
  assert_constness(app_items(&dropped), "P", None);
  assert_constness(app_items(&dropped), "H", Some("p"));
}

#[test]
fn a_const_new_calls_only_const_news() {
  /// A schema, and each struct with the field that makes its `new` not `const`.
  type Row = (
    &'static str,
    &'static [(&'static str, Option<&'static str>)],
  );
  const ROWS: &[Row] = &[
    (
      "input C { n: Int = 1 }  input B { c: C = {} }  input A { b: B = {} }",
      &[("A", None), ("B", None), ("C", None)],
    ),
    (
      "input C { xs: [Int!]! = [1] }  input B { c: C = {} }  input A { b: B = {} }",
      &[("A", Some("b")), ("B", Some("c")), ("C", Some("xs"))],
    ),
    (
      "input C { n: Int = 1 }  input Pick @oneOf { c: C  n: Int }  input A { p: Pick! = { c: {} } }",
      &[("A", None), ("C", None)],
    ),
    (
      "input C { xs: [Int!]! = [1] }  input Pick @oneOf { c: C  n: Int }  \
       input A { p: Pick! = { c: {} } }",
      &[("A", Some("p")), ("C", Some("xs"))],
    ),
    (
      "input P { a: Int = 3  s: String }  input Q { p: P = { a: 4 } }",
      &[("P", None), ("Q", None)],
    ),
    (
      "input P { a: Int = 3  s: String }  input Q { p: P = { s: \"x\" } }",
      &[("P", None), ("Q", Some("p"))],
    ),
  ];
  for (schema, structs) in ROWS {
    let file = generate_parsed(schema);
    for &(owner, not_const) in *structs {
      assert_constness(app_items(&file), owner, not_const);
    }
  }
}

/// Answers a `Presence` of its own for every position.
struct OwnPresence(CodegenOptions);

impl Generator for OwnPresence {
  type Options = CodegenOptions;

  fn options(&self) -> &CodegenOptions {
    &self.0
  }

  fn rust_type(&self, _cx: &mut GenCx<'_, '_>, _at: Position<'_>) -> Option<RustType> {
    Some(RustType::new(
      parse_quote!(::vitrina::Presence<::core::primitive::i32>),
      Shape::Presence {
        inner: parse_quote!(::core::primitive::i32),
      },
    ))
  }
}

#[test]
fn an_owners_own_presence_starts_absent() {
  let derives = Derives::new().with_structs([
    parse_quote!(::serde::Serialize),
    parse_quote!(::serde::Deserialize),
  ]);
  let file = generate_parsed_with(
    &OwnPresence(waive_query_root().with_derives(derives)),
    "input I { n: Int }\n",
  );
  let items = app_items(&file);
  assert!(param_names(find_new(items, "I")).is_empty());
  let text = file.to_token_stream().to_string().replace(' ', "");
  assert!(text.contains("::vitrina::Presence::Absent"), "{text}");
  let attrs: Vec<String> = items
    .iter()
    .find_map(|item| match item {
      Item::Struct(item) if item.ident == "I" => item.fields.iter().next(),
      _ => None,
    })
    .expect("the field `n`")
    .attrs
    .iter()
    .map(|attr| attr.to_token_stream().to_string().replace(' ', ""))
    .collect();
  assert_eq!(
    attrs,
    [r#"#[serde(default,skip_serializing_if="::vitrina::Presence::is_absent")]"#]
  );
}

/// The names of the types that `items` implement `Default` for.
fn defaulted(items: &[Item]) -> Vec<String> {
  items
    .iter()
    .filter_map(|item| match item {
      Item::Impl(imp)
        if imp.trait_.as_ref().is_some_and(|(path, ..)| {
          path
            .segments
            .last()
            .is_some_and(|segment| segment.ident == "Default")
        }) =>
      {
        match imp.self_ty.as_ref() {
          syn::Type::Path(ty) => ty
            .path
            .segments
            .last()
            .map(|segment| segment.ident.to_string()),
          _ => None,
        }
      }
      _ => None,
    })
    .collect()
}

/// A generator that drops the field `a`.
struct DropsA(CodegenOptions);

impl Generator for DropsA {
  type Options = CodegenOptions;

  fn options(&self) -> &CodegenOptions {
    &self.0
  }

  fn field(&self, cx: &mut GenCx<'_, '_>, owner: Def<'_>, field: Member<'_>) -> Option<FieldModel> {
    if field.name() == "a" {
      return None;
    }
    cx.default_field(self, owner, field)
  }
}

#[test]
fn a_struct_that_starts_by_itself_has_a_default() {
  let options = waive_query_root().with_default_impls(true);
  let base = Base::new(options.clone());
  for (text, expected) in [
    ("type T { a: Int  b: String }\n", &["T"][..]),
    ("type T { a: ID! }\n", &[]),
    ("input I { a: Int! = 1 }\n", &["I"]),
    (
      "use ^::codegen::rust\ninput I { a: Int! @rust(default: \"1i32\") }\n",
      &["I"],
    ),
    ("type P<T> { a: T }\n", &[]),
    ("type P<T> { a: [T!]  b: Int }\n", &["P"]),
    ("input I { a: J! }\ninput J { b: Int }\n", &["I", "J"]),
  ] {
    let file = generate_parsed_with(&base, text);
    assert_eq!(defaulted(app_items(&file)), expected, "{text}");
  }

  // The table is read before the hooks, so a dropped parameter makes no impl.
  let file = generate_parsed_with(&DropsA(options), "type T { a: ID!  b: Int }\n");
  assert!(defaulted(app_items(&file)).is_empty());

  // With the switch off there is none.
  let file = generate_parsed("type T { a: Int }\n");
  assert!(defaulted(app_items(&file)).is_empty());
}

/// A schema, each type of it that implements `Default`, and what the file holds of their values.
type DefaultRow<'a> = (&'a str, &'a [&'a str], &'a [&'a str]);

#[test]
fn the_schemas_default_is_rusts() {
  let base = Base::new(waive_query_root().with_default_impls(true));
  let timed = "use ^::codegen::rust\n\
               scalar Duration @extern(lang: \"rust\", type: \"crate::Duration\") \
               @rust(literal: \"crate::seconds\") = 30\n\
               type T { d: Duration! }\n";
  let own = "use ^::codegen::rust\n\
             type T { n: Int! @rust(default: \"7i32\")  id: ID! @rust(default: \"crate::id()\") }\n";
  let rows: &[DefaultRow<'_>] = &[
    (
      "enum Color { RED GREEN } = GREEN\n",
      &["Color"],
      &["fndefault()->Self{super::app::Color::Green}"],
    ),
    ("enum Color { RED GREEN }\n", &[], &[]),
    (
      "enum Color { RED GREEN } = GREEN\ntype T { n: Int!  s: String!  c: Color! }\n",
      &["Color", "T"],
      &["0i32", "from_static(\"\")"],
    ),
    (
      "enum Color { RED GREEN }\ntype T { n: Int!  c: Color! }\n",
      &[],
      &[],
    ),
    ("type T { id: ID! }\n", &[], &[]),
    (timed, &["T"], &["crate::seconds(\"30\")"]),
    // Nothing asks for a default that Rust cannot state when the struct has none whatever it is.
    (
      "scalar D @extern(lang: \"rust\", type: \"crate::D\") = 30\ntype T { d: D!  id: ID! }\n",
      &[],
      &[],
    ),
    // A type that stands in for the schema's has no default that anyone wrote.
    (
      "enum Color { RED GREEN } = GREEN\n\
       type T { c: Color! @repr(lang: \"rust\", type: \"crate::Rgb\") }\n",
      &["Color"],
      &[],
    ),
    (
      "schema @repr(for: P, lang: \"rust\", type: \"crate::P\") { query: Root }\n\
       type Root { ok: Int }\ntype P { n: Int! }\ntype Q { p: P! }\n",
      &["Root", "P"],
      &["0i32"],
    ),
    (
      "schema @repr(for: string, lang: \"rust\", type: \"crate::Text\") { query: Root }\n\
       type Root { ok: Int }\ntype T { s: string! }\n",
      &["Root"],
      &[],
    ),
    (
      "schema @repr(for: string, lang: \"rust\", type: \"String\") { query: Root }\n\
       type Root { ok: Int }\ntype T { s: string! }\n",
      &["Root", "T"],
      &["::std::string::String::from(\"\")"],
    ),
    (
      "type User { p: Profile! }\ntype Profile { u: User! }\n",
      &[],
      &[],
    ),
    ("type P<T> { xs: [T!]! }\ntype Q { p: P<Int>! }\n", &[], &[]),
    ("type P<T> { xs: [T!]  n: Int! }\n", &[], &[]),
    (own, &["T"], &["7i32", "crate::id()"]),
  ];
  for (text, names, parts) in rows {
    let file = generate_parsed_with(&base, text);
    let written = file.to_token_stream().to_string().replace(' ', "");
    assert_eq!(defaulted(app_items(&file)), *names, "{text}");
    for part in *parts {
      assert!(written.contains(part), "{text}: no `{part}` in {written}");
    }
  }
}

#[test]
fn a_scalars_default_that_rust_cannot_state_is_told_once() {
  let options = waive_query_root().with_default_impls(true);
  let text = "scalar D @extern(lang: \"rust\", type: \"crate::D\") = 30\n\
              type T { d: D!  e: D! }\ntype U { d: D! }\n";
  let analysis = analyze_with_base(&[("schema.graphqlx", text)], &options);
  let output = generate_with(&Base::new(options), &analysis);
  assert!(output.file().is_none());
  let [report] = output.diagnostics().iter().collect::<Vec<_>>()[..] else {
    panic!("not one report: {:#?}", output.diagnostics());
  };
  assert_eq!(report.code(), DiagnosticKind::UnloweredValue.code());
  assert_eq!(
    report.primary().span().map(|span| span.start()),
    text.find("30")
  );
}

#[test]
fn a_types_default_takes_no_parameter_away() {
  let text = "enum Color { RED GREEN } = RED\n\
              type Circle { name: String!  radius: Float! = 1.0  fill: Color! }\n";
  for switch in [false, true] {
    let options = waive_query_root().with_default_impls(switch);
    let file = generate_parsed_with(&Base::new(options), text);
    let new = find_new(app_items(&file), "Circle");
    assert_eq!(param_names(new), ["name", "fill"], "{switch}");
  }
}
