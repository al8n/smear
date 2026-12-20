use quote::ToTokens;
use smear_compiler::graphqlx::schema;
use syn::{Fields, ImplItem, ImplItemFn, Item, ItemEnum, Type, parse_quote};
use tokora::diagnostic::Diagnose;

use crate::{
  CodegenOptions, DiagnosticKind,
  test_support::{analyze, generate},
};

fn waive_query_root() -> CodegenOptions {
  CodegenOptions::new().with_waived([schema::MISSING_QUERY_ROOT_OPERATION_TYPE])
}

fn generate_parsed(text: &str) -> syn::File {
  let analysis = analyze(&[("schema.graphqlx", text)]);
  let output = generate(&analysis, &waive_query_root());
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

fn find_enum<'a>(items: &'a [Item], name: &str) -> &'a ItemEnum {
  items
    .iter()
    .find_map(|item| match item {
      Item::Enum(e) if e.ident == name => Some(e),
      _ => None,
    })
    .unwrap_or_else(|| panic!("enum `{name}` not found"))
}

fn methods_of<'a>(items: &'a [Item], name: &str) -> Vec<&'a ImplItemFn> {
  items
    .iter()
    .filter_map(|item| match item {
      Item::Impl(imp)
        if imp.trait_.is_none() && imp.self_ty.to_token_stream().to_string() == name =>
      {
        Some(imp.items.iter().filter_map(|m| match m {
          ImplItem::Fn(f) => Some(f),
          _ => None,
        }))
      }
      _ => None,
    })
    .flatten()
    .collect()
}

fn payload_ty(variant: &syn::Variant) -> String {
  let Fields::Unnamed(fields) = &variant.fields else {
    panic!("expected newtype variant `{}`", variant.ident);
  };
  assert_eq!(fields.unnamed.len(), 1);
  fields.unnamed[0].ty.to_token_stream().to_string()
}

fn ty_str(ty: Type) -> String {
  ty.to_token_stream().to_string()
}

#[test]
fn a_one_of_is_a_value_enum_of_newtypes() {
  let file = generate_parsed("input Pick @oneOf { id: ID  name: String }\n");
  let items = app_items(&file);
  let pick = find_enum(items, "Pick");

  assert!(pick.attrs.iter().any(|a| {
    a.to_token_stream()
      .to_string()
      .contains("large_enum_variant")
  }));
  let variants: Vec<_> = pick.variants.iter().collect();
  assert_eq!(variants.len(), 2);
  assert_eq!(variants[0].ident, "Id");
  assert_eq!(
    payload_ty(variants[0]),
    ty_str(parse_quote!(::packvec::Utf8Bytes))
  );
  assert_eq!(variants[1].ident, "Name");
  assert_eq!(
    payload_ty(variants[1]),
    ty_str(parse_quote!(::packvec::Utf8Bytes))
  );
}

#[test]
fn the_drafts_one_of_holds_its_back_edge_in_a_box() {
  let file = generate_parsed("input Filter @oneOf { not: Filter  eq: String }\n");
  let filter = find_enum(app_items(&file), "Filter");
  let not = filter
    .variants
    .iter()
    .find(|v| v.ident == "Not")
    .expect("Not");
  let eq = filter
    .variants
    .iter()
    .find(|v| v.ident == "Eq")
    .expect("Eq");

  assert_eq!(
    payload_ty(not),
    ty_str(parse_quote!(::std::boxed::Box<super::app::Filter>))
  );
  assert_eq!(payload_ty(eq), ty_str(parse_quote!(::packvec::Utf8Bytes)));
}

#[test]
fn every_variant_family_is_on() {
  let file = generate_parsed("input Pick @oneOf { id: ID  name: String }\n");
  let names: Vec<_> = methods_of(app_items(&file), "Pick")
    .into_iter()
    .map(|f| f.sig.ident.to_string())
    .collect();

  for expected in [
    "is_id",
    "unwrap_id",
    "unwrap_id_ref",
    "unwrap_id_mut",
    "try_unwrap_id",
    "try_unwrap_id_ref",
    "try_unwrap_id_mut",
    "is_name",
    "unwrap_name",
    "unwrap_name_ref",
    "unwrap_name_mut",
    "try_unwrap_name",
    "try_unwrap_name_ref",
    "try_unwrap_name_mut",
  ] {
    assert!(
      names.contains(&String::from(expected)),
      "{expected}: {names:?}"
    );
  }
}

#[test]
fn a_one_of_has_no_new() {
  let file = generate_parsed("input Pick @oneOf { id: ID  name: String }\n");
  let methods = methods_of(app_items(&file), "Pick");
  assert!(!methods.iter().any(|f| f.sig.ident == "new"));
}

#[test]
fn a_one_of_that_implements_map_key_is_unsupported() {
  let analysis = analyze(&[(
    "schema.graphqlx",
    "input Pick implements MapKey @oneOf { id: ID  name: String }\n",
  )]);
  let output = generate(&analysis, &waive_query_root());
  assert!(output.file().is_none());
  assert!(
    output
      .diagnostics()
      .iter()
      .any(|d| d.code() == DiagnosticKind::Unsupported.code()),
    "{:#?}",
    output.diagnostics()
  );
}

#[test]
fn a_waived_non_null_one_of_field_is_unsupported() {
  let analysis = analyze(&[(
    "schema.graphqlx",
    "input Bad @oneOf { id: ID!  name: String }\n",
  )]);
  let options = CodegenOptions::new().with_waived([
    schema::MISSING_QUERY_ROOT_OPERATION_TYPE,
    schema::ONE_OF_FIELD_NOT_NULLABLE,
  ]);
  let output = generate(&analysis, &options);
  assert!(output.file().is_none());
  let unsupported: Vec<_> = output
    .diagnostics()
    .iter()
    .filter(|d| d.code() == DiagnosticKind::Unsupported.code())
    .collect();
  assert_eq!(unsupported.len(), 1, "{:#?}", output.diagnostics());
}

#[test]
fn mutually_recursive_generic_one_of_enums_are_rejected_and_well_founded_chain_passes() {
  // Mutually recursive generic `@oneOf` enums where neither uses its parameter outside the cycle.
  let bad = analyze(&[(
    "schema.graphqlx",
    "input A<T> @oneOf { b: B<T>  x: Int }\n\
     input B<U> @oneOf { a: A<U>  y: Int }\n",
  )]);
  let bad_out = generate(&bad, &waive_query_root());
  assert!(bad_out.file().is_none());
  let unsupported: Vec<_> = bad_out
    .diagnostics()
    .iter()
    .filter(|d| d.code() == DiagnosticKind::Unsupported.code())
    .collect();
  assert_eq!(
    unsupported.len(),
    2,
    "both A<T> and B<U> must be rejected: {:#?}",
    bad_out.diagnostics()
  );

  // When B<U> has a direct non-recursive variant using U without bounding U on `Nullness`,
  // both A<T> and B<U> are well-founded across the mutual recursion.
  let good = analyze(&[(
    "schema.graphqlx",
    "input A<T> @oneOf { b: B<T>  x: Int }\n\
     input B<U> @oneOf { a: A<U>  vals: [U] }\n",
  )]);
  let good_out = generate(&good, &waive_query_root());
  assert!(
    good_out.file().is_some(),
    "well-founded chain must succeed: {:#?}",
    good_out.diagnostics()
  );
}

#[test]
fn reverse_order_generic_one_of_chain_converges_linearly() {
  const N: usize = 300;
  let mut schema = String::new();
  for i in 0..N - 1 {
    schema.push_str(&format!(
      "input A{i}<T> @oneOf {{ next: A{}<T>  stop: Int }}\n",
      i + 1
    ));
  }
  schema.push_str(&format!("input A{}<T> @oneOf {{ vals: [T] }}\n", N - 1));

  let analysis = analyze(&[("schema.graphqlx", &schema)]);
  let output = generate(&analysis, &waive_query_root());
  assert!(
    output.file().is_some(),
    "300-deep reverse generic @oneOf chain must succeed linearly: {:#?}",
    output.diagnostics()
  );
}
