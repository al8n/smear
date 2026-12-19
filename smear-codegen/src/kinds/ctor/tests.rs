use quote::ToTokens;
use smear_compiler::graphqlx::schema;
use syn::{FnArg, ImplItem, ImplItemFn, Item, Meta};

use crate::{
  CodegenOptions,
  kinds::ctor::ORDER_HAZARD_DOC,
  test_support::{analyze_with_base, generate},
};

fn waive_query_root() -> CodegenOptions {
  CodegenOptions::new().with_waived([schema::MISSING_QUERY_ROOT_OPERATION_TYPE])
}

fn generate_parsed(text: &str) -> syn::File {
  let options = waive_query_root();
  let analysis = analyze_with_base(&[("schema.graphqlx", text)], &options);
  let output = generate(&analysis, &options);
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
