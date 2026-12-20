use quote::ToTokens;
use smear_compiler::graphqlx::schema;
use syn::{ImplItem, Item, Meta, parse_quote};
use tokora::diagnostic::Diagnose;

use crate::{
  CodegenOptions, DiagnosticKind,
  test_support::{analyze, analyze_with_base, generate},
};

fn waive_query_root() -> CodegenOptions {
  CodegenOptions::new().with_waived([schema::MISSING_QUERY_ROOT_OPERATION_TYPE])
}

fn generate_text(text: &str, options: &CodegenOptions) -> String {
  let analysis = analyze_with_base(&[("schema.graphqlx", text)], options);
  let output = generate(&analysis, options);
  output
    .file()
    .unwrap_or_else(|| panic!("expected file, got {:#?}", output.diagnostics()))
    .to_owned()
}

/// Extracts all root-module `impl ... Nullness<Scope> for <SelfTy>` self types, in emitted order,
/// after verifying `Scope` precedes them and package modules follow them.
fn identity_self_types(file: &syn::File) -> Vec<String> {
  let mut saw_scope = false;
  let mut saw_mod = false;
  let mut out = Vec::new();
  for item in &file.items {
    match item {
      Item::Enum(e) if e.ident == "Scope" => {
        assert!(!saw_mod);
        saw_scope = true;
      }
      Item::Impl(imp) => {
        assert!(saw_scope, "identity impl must follow Scope");
        assert!(!saw_mod, "identity impl must precede package modules");
        let trait_str = imp
          .trait_
          .as_ref()
          .map(|(path, _)| path.to_token_stream().to_string().replace(' ', ""))
          .unwrap_or_default();
        assert!(
          trait_str.contains("Nullness<self::Scope>"),
          "unexpected root impl: {trait_str}"
        );
        out.push(imp.self_ty.to_token_stream().to_string().replace(' ', ""));
      }
      Item::Mod(_) => {
        saw_mod = true;
      }
      _ => {}
    }
  }
  out
}

fn compact(text: &str) -> String {
  let file: syn::File = syn::parse_file(text).expect("valid Rust");
  file.to_token_stream().to_string().replace(' ', "")
}

fn compact_expr(expr: syn::Expr) -> String {
  expr.to_token_stream().to_string().replace(' ', "")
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

#[test]
fn what_reaches_a_bounded_parameter_gets_one_identity_impl() {
  let text = generate_text(
    "extend schema @repr(for: string, lang: \"rust\", type: \"String\")\n\
     type User { id: ID! }\n\
     enum Color { RED }\n\
     type Page<T> { first: T!  maybe: T }\n\
     type Wrap<T> { value: T }\n\
     type Query {\n\
       a: Page<User>!\n\
       b: Page<User!>!\n\
       c: Page<Color>!\n\
       d: Page<Int>!\n\
       e: Page<String>!\n\
       f: Page<Page<User>>!\n\
       h: Page<Wrap<User>>!\n\
       i: Page<[User]!>!\n\
       l: Page<HashMap<string, Int>>!\n\
     }\n",
    &CodegenOptions::new(),
  );
  let parsed = syn::parse_file(&text).unwrap();
  assert_eq!(
    identity_self_types(&parsed),
    [
      "self::app::User",
      "self::app::Color",
      "::core::primitive::i32",
      "::std::string::String",
      "self::app::Page<T>",
      "self::app::Wrap<T>",
      "::std::vec::Vec<A0>",
      "::std::collections::HashMap<A0,A1>",
    ]
  );
}

#[test]
fn p_and_p_bang_reach_no_key_and_a_list_of_p_reaches_vec() {
  let text = generate_text(
    "type Page<T> { first: T! }\n\
     type Forward<P> { a: Page<P>  b: Page<P!> }\n\
     type Listed<P> { c: Page<[P]!> }\n",
    &waive_query_root(),
  );
  let parsed = syn::parse_file(&text).unwrap();
  assert_eq!(identity_self_types(&parsed), ["::std::vec::Vec<A0>"]);
}

#[test]
fn keys_are_canonical() {
  let text = generate_text(
    "scalar Millis @extern(lang: \"rust\", type: \"u64\")\n\
     scalar Raw @extern(lang: \"rust\", type: \"Vec<u8>\")\n\
     type Page<T> { first: T! }\n\
     type Query {\n\
       a: Page<Millis>!\n\
       b: Page<u64>!\n\
       c: Page<ID>!\n\
       d: Page<String>!\n\
       e: Page<Raw>!\n\
       f: Page<[Int]!>!\n\
     }\n",
    &CodegenOptions::new(),
  );
  let parsed = syn::parse_file(&text).unwrap();
  assert_eq!(
    identity_self_types(&parsed),
    [
      "::core::primitive::u64",
      "::packvec::Utf8Bytes",
      "::std::vec::Vec<A0>",
    ]
  );
}

#[test]
fn an_extern_generic_key_is_its_path() {
  let text = generate_text(
    "scalar IndexMap<K, V> @map @extern(lang: \"rust\", type: \"indexmap::IndexMap\")\n\
     type Page<T> { first: T! }\n\
     type Query { m: Page<IndexMap<string, Int>>! }\n",
    &CodegenOptions::new(),
  );
  let parsed = syn::parse_file(&text).unwrap();
  assert_eq!(identity_self_types(&parsed), ["indexmap::IndexMap<A0,A1>"]);
}

#[test]
fn a_nullable_argument_reaches_its_inner_type() {
  let text = generate_text(
    "type Item { id: ID! }\n\
     type Page<T> { first: T! }\n\
     type Query { a: Page<Item>! }\n",
    &CodegenOptions::new(),
  );
  let parsed = syn::parse_file(&text).unwrap();
  assert_eq!(identity_self_types(&parsed), ["self::app::Item"]);
  assert!(!text.contains("for ::core::option::Option"), "{text}");
}

#[test]
fn a_bounded_parameters_default_reaches_it() {
  let text = generate_text(
    "type Item { id: ID! }\n\
     type Page<T = Item> { first: T! }\n",
    &waive_query_root(),
  );
  let parsed = syn::parse_file(&text).unwrap();
  assert_eq!(identity_self_types(&parsed), ["self::app::Item"]);
}

#[test]
fn a_bare_t_default_is_named_in_new_and_not_lowered() {
  let text = generate_text(
    "input Range<T = Int> { max: T = 10 }\n",
    &waive_query_root(),
  );
  let parsed = syn::parse_file(&text).unwrap();
  let new = app_items(&parsed)
    .iter()
    .filter_map(|item| match item {
      Item::Impl(imp) if imp.trait_.is_none() => Some(imp.items.iter().filter_map(|m| match m {
        ImplItem::Fn(f) if f.sig.ident == "new" => Some(f),
        _ => None,
      })),
      _ => None,
    })
    .flatten()
    .next()
    .expect("Range::new");
  assert_eq!(new.sig.inputs.len(), 1);
  let docs: String = new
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
    .join("\n");
  assert!(
    docs.contains("`max`: the schema's default is `10`."),
    "{docs}"
  );
}

#[test]
fn a_rust_default_on_a_bare_t_is_misuse() {
  let options = waive_query_root();
  let analysis = analyze_with_base(
    &[(
      "schema.graphqlx",
      "use ^::codegen::rust\n\
       input Range<T> { max: T @rust(default: \"0\") }\n",
    )],
    &options,
  );
  let output = generate(&analysis, &options);
  assert!(output.file().is_none());
  assert!(
    output
      .diagnostics()
      .iter()
      .any(|d| d.code() == DiagnosticKind::RustMisuse.code()),
    "{:#?}",
    output.diagnostics()
  );
}

#[test]
fn cg2s_fixture_lowers_its_filled_entry() {
  let text = generate_text(
    "input Range<T = Int> { max: T = 10 }\n\
     input Q { r: Range<Int> = {} }\n",
    &waive_query_root(),
  );
  assert!(
    compact(&text).contains(&compact_expr(parse_quote!(::core::option::Option::Some(
      super::app::Range::<::core::option::Option<::core::primitive::i32>>::new(
        ::core::option::Option::Some(10i32)
      )
    )))),
    "{text}"
  );
}

#[test]
fn a_parameter_with_no_entry_takes_none() {
  let text = generate_text(
    "input I<T> { x: T }\n\
     input Q { i: I<Int> = {} }\n",
    &waive_query_root(),
  );
  assert!(
    compact(&text).contains(&compact_expr(parse_quote!(::core::option::Option::Some(
      super::app::I::<::core::option::Option<::core::primitive::i32>>::new(
        ::core::option::Option::None
      )
    )))),
    "{text}"
  );
}

#[test]
fn a_filled_entry_under_a_rust_default_is_applied() {
  let text = generate_text(
    "use ^::codegen::rust\n\
     input I<T> { l: [T] = [1] @rust(default: \"::core::option::Option::None\") }\n\
     input Q { i: I<Int> = {} }\n",
    &waive_query_root(),
  );
  assert!(
    compact(&text).contains(&compact_expr(parse_quote!(
      super::app::I::<::core::option::Option<::core::primitive::i32>>::new()
        .with_l(::std::vec![::core::option::Option::Some(1i32)])
    ))),
    "{text}"
  );
}

#[test]
fn the_second_population_lowers_null_and_refuses_the_rest() {
  // `l: [T] = null` lowers to `::core::option::Option::None`.
  let ok_text = generate_text("input I<T> { l: [T] = null }\n", &waive_query_root());
  assert!(
    compact(&ok_text).contains(&compact_expr(parse_quote!(::core::option::Option::None))),
    "{ok_text}"
  );

  // `l: [T] = [1]` is `unlowered-value`, with help naming ONLY `@rust(default: …)`.
  for default in ["[1]", "[]"] {
    let schema = format!("input I<T> {{ l: [T] = {default} }}\n");
    let analysis = analyze(&[("schema.graphqlx", &schema)]);
    let output = generate(&analysis, &waive_query_root());
    assert!(output.file().is_none(), "default `{default}` must fail");
    let unlowered: Vec<_> = output
      .diagnostics()
      .iter()
      .filter(|d| d.code() == DiagnosticKind::UnloweredValue.code())
      .collect();
    assert_eq!(unlowered.len(), 1, "{:#?}", output.diagnostics());
    let help = unlowered[0].help().expect("help");
    assert!(help.contains("@rust(default:"), "{help}");
    assert!(!help.contains("@rust(literal:"), "{help}");
  }
}

#[test]
fn scope_marker_is_qualified_against_shadowing_params() {
  // Parameter named `Scope` must not shadow the root tree marker in identity impls.
  let text = generate_text(
    "type Wrap<Scope> { value: Scope }\n\
     type Page<T> { first: T! }\n\
     type Query { a: Page<Wrap<Int>>! }\n",
    &CodegenOptions::new(),
  );
  let c = compact(&text);
  assert!(
    c.contains("impl<Scope>::vitrina::Nullness<self::Scope>forself::app::Wrap<Scope>"),
    "{text}"
  );

  // Scope marker configured as `A0` must not be shadowed by synthetic `A0` on `Vec<A0>`.
  let a0_options = CodegenOptions::new().with_scope(parse_quote!(A0));
  let a0_text = generate_text(
    "type Page<T> { first: T! }\n\
     type Query { a: Page<[Int]!>! }\n",
    &a0_options,
  );
  let a0_c = compact(&a0_text);
  assert!(
    a0_c.contains("impl<A0>::vitrina::Nullness<self::A0>for::std::vec::Vec<A0>"),
    "{a0_text}"
  );
}

#[test]
fn opaque_nullable_default_records_its_inner_identity_impl() {
  struct OpaqueOptionDefault(CodegenOptions);
  impl crate::Generator for OpaqueOptionDefault {
    type Options = CodegenOptions;
    fn options(&self) -> &Self::Options {
      &self.0
    }
    fn rust_type(
      &self,
      cx: &mut crate::GenCx<'_, '_>,
      at: crate::Position<'_>,
    ) -> Option<crate::RustType> {
      if matches!(at, crate::Position::TypeParamDefault { .. }) {
        return Some(crate::RustType::new(
          parse_quote!(::core::option::Option<::core::primitive::i32>),
          crate::Shape::Option {
            inner: parse_quote!(::core::primitive::i32),
          },
        ));
      }
      crate::types::default_rust_type(cx, self, at)
    }
  }

  let options = waive_query_root();
  let analysis = analyze(&[("schema.graphqlx", "type Page<T = Int> { first: T! }\n")]);
  let output = crate::test_support::generate_with(&OpaqueOptionDefault(options), &analysis);
  let text = output
    .file()
    .unwrap_or_else(|| panic!("expected file, got {:#?}", output.diagnostics()));
  let parsed = syn::parse_file(text).expect("valid Rust");
  assert_eq!(identity_self_types(&parsed), ["::core::primitive::i32"]);
  assert!(!text.contains("for ::core::option::Option"), "{text}");
}
