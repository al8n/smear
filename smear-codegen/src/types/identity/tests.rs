use quote::ToTokens;
use smear_compiler::graphqlx::{Def, Tier, schema};
use syn::{ImplItem, Item, Meta, parse_quote};
use tokora::diagnostic::Diagnose;

use crate::{
  ArgumentOptions, CodegenOptions, DiagnosticKind, GenCx, Generator, Items,
  test_support::{analyze, analyze_with_base, generate, generate_with},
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
    "type Page<T> { first: T!  maybe: T }\n\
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
     type Page<T> { first: T!  maybe: T }\n\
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
fn a_path_reached_at_two_counts_of_arguments_takes_one_impl() {
  // Two impls would overlap: a map with the default hasher is a map with a hasher.
  let text = generate_text(
    "scalar Hashed<K, V, S> @extern(lang: \"rust\", type: \"::std::collections::HashMap\")\n\
     scalar Pair<A, B> @extern(lang: \"rust\", type: \"crate::Pair\")\n\
     scalar One @extern(lang: \"rust\", type: \"crate::Pair<u8>\")\n\
     type Page<T> { first: T!  maybe: T }\n\
     type Query {\n\
       a: Page<HashMap<string, Int>>!\n\
       b: Page<One>!\n\
       c: Page<Hashed<string, Int, Int>>!\n\
       d: Page<Pair<Int, Int>>!\n\
     }\n",
    &CodegenOptions::new(),
  );
  let parsed = syn::parse_file(&text).unwrap();
  assert_eq!(
    identity_self_types(&parsed),
    [
      "::std::collections::HashMap<A0,A1,A2>",
      "crate::Pair<A0,A1>",
    ]
  );
}

#[test]
fn an_extern_generic_key_is_its_path() {
  let text = generate_text(
    "scalar IndexMap<K, V> @map @extern(lang: \"rust\", type: \"indexmap::IndexMap\")\n\
     type Page<T> { first: T!  maybe: T }\n\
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
     type Page<T> { first: T!  maybe: T }\n\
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
     type Page<T = Item> { first: T!  maybe: T }\n",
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
    docs.contains("`max`: its default in the schema is `10`."),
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
     input I<T = Int> { l: [T] = [1] @rust(default: \"::core::option::Option::None\") }\n\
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
  let analysis = analyze(&[("schema.graphqlx", "input I<T = Int> { l: [T] = [1] }\n")]);
  let output = generate(&analysis, &waive_query_root());
  assert!(output.file().is_none());
  let unlowered: Vec<_> = output
    .diagnostics()
    .iter()
    .filter(|d| d.code() == DiagnosticKind::UnloweredValue.code())
    .collect();
  assert_eq!(unlowered.len(), 1, "{:#?}", output.diagnostics());
  let help = unlowered[0].help().expect("help");
  assert!(help.contains("@rust(default:"), "{help}");
  assert!(!help.contains("@rust(literal:"), "{help}");

  // `[]` is an empty list whatever `T` is.
  let empty = generate_text("input I<T> { l: [T] = [] }\n", &waive_query_root());
  assert!(
    compact(&empty).contains(&compact_expr(parse_quote!(::std::vec::Vec::new()))),
    "{empty}"
  );
}

#[test]
fn scope_marker_is_qualified_against_shadowing_params() {
  // Parameter named `Scope` must not shadow the root tree marker in identity impls.
  let text = generate_text(
    "type Wrap<Scope> { value: Scope }\n\
     type Page<T> { first: T!  maybe: T }\n\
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
    "type Page<T> { first: T!  maybe: T }\n\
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
  let analysis = analyze(&[(
    "schema.graphqlx",
    "type Page<T = Int> { first: T!  maybe: T }\n",
  )]);
  let output = crate::test_support::generate_with(&OpaqueOptionDefault(options), &analysis);
  let text = output
    .file()
    .unwrap_or_else(|| panic!("expected file, got {:#?}", output.diagnostics()));
  let parsed = syn::parse_file(text).expect("valid Rust");
  assert_eq!(identity_self_types(&parsed), ["::core::primitive::i32"]);
  assert!(!text.contains("for ::core::option::Option"), "{text}");
}

#[test]
fn bare_t_multiline_fence_default_is_encoded_safely_in_new_doc() {
  let text = generate_text(
    "input Boxed<T = String> {\n\
       x: T = \"\"\"\n\
       ```rust\n\
       compile_error!(\"boom\");\n\
       ```\n\
       \"\"\"\n\
     }\n",
    &waive_query_root(),
  );
  let parsed = syn::parse_file(&text).expect("valid Rust");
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
    .expect("Boxed::new");
  let docs: Vec<String> = new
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
    .collect();
  let joined = docs.join("\n");
  assert!(
    joined.contains("`x`: its default in the schema is ````"),
    "multiline backtick fence default must use a safe multi-backtick single-line span: {joined}"
  );
  assert!(
    !docs.iter().any(|line| line.trim_start().starts_with("```")),
    "constructor doc must never emit a standalone fence line: {docs:#?}"
  );
}

#[test]
fn unavailable_tier_standard_identity_impls_are_unsupported() {
  // Core tier cannot spell `Vec` for a routed `::std::vec::Vec<u8>` reaching a bounded parameter.
  let core_vec = analyze(&[(
    "schema.graphqlx",
    "scalar Raw @extern(lang: \"rust\", type: \"::std::vec::Vec<u8>\")\n\
     type Page<T> { first: T!  maybe: T }\n\
     type Query { a: Page<Raw>! }\n",
  )]);
  let core_opts = CodegenOptions::new().with_tier(Some(Tier::Core));
  let out = generate(&core_vec, &core_opts);
  assert!(out.file().is_none());
  assert!(
    out
      .diagnostics()
      .iter()
      .any(|d| d.code() == DiagnosticKind::Unsupported.code()),
    "Core + routed Vec<u8> must report unsupported: {:#?}",
    out.diagnostics()
  );

  // Core tier cannot spell `String` for a routed `::std::string::String` reaching a bounded param.
  let core_str = analyze(&[(
    "schema.graphqlx",
    "scalar StdStr @extern(lang: \"rust\", type: \"::std::string::String\")\n\
     type Page<T> { first: T!  maybe: T }\n\
     type Query { a: Page<StdStr>! }\n",
  )]);
  let out_str = generate(&core_str, &core_opts);
  assert!(out_str.file().is_none());
  assert!(
    out_str
      .diagnostics()
      .iter()
      .any(|d| d.code() == DiagnosticKind::Unsupported.code()),
    "Core + routed String must report unsupported: {:#?}",
    out_str.diagnostics()
  );

  // Alloc tier cannot spell `HashMap` for a routed `HashMap` reaching a bounded parameter.
  let alloc_map = analyze(&[(
    "schema.graphqlx",
    "scalar RawMap @extern(lang: \"rust\", type: \"::std::collections::HashMap<i32, i32>\")\n\
     type Page<T> { first: T!  maybe: T }\n\
     type Query { a: Page<RawMap>! }\n",
  )]);
  let alloc_opts = CodegenOptions::new().with_tier(Some(Tier::Alloc));
  let out_map = generate(&alloc_map, &alloc_opts);
  assert!(out_map.file().is_none());
  assert!(
    out_map
      .diagnostics()
      .iter()
      .any(|d| d.code() == DiagnosticKind::Unsupported.code()),
    "Alloc + routed HashMap must report unsupported: {:#?}",
    out_map.diagnostics()
  );
}

#[test]
fn chained_emitted_defaults_emit_required_identity_impl() {
  let text = generate_text(
    "enum Color { RED }\n\
     type Duo<T = Color, U = T> { value: U!  maybe: U }\n",
    &waive_query_root(),
  );
  let parsed = syn::parse_file(&text).expect("valid Rust");
  assert_eq!(identity_self_types(&parsed), ["self::app::Color"]);

  let trio = generate_text(
    "enum Shade { LIGHT }\n\
     type Trio<A = Shade, B = A, C = B> { value: C!  maybe: C }\n",
    &waive_query_root(),
  );
  let parsed_trio = syn::parse_file(&trio).expect("valid Rust");
  assert_eq!(identity_self_types(&parsed_trio), ["self::app::Shade"]);
}

struct IdentityOnly(CodegenOptions);

impl Generator for IdentityOnly {
  type Options = CodegenOptions;

  fn options(&self) -> &CodegenOptions {
    &self.0
  }

  fn object(&self, _cx: &mut GenCx<'_, '_>, _def: Def<'_>) -> Items {
    Items::new()
  }
}

#[test]
fn long_chained_default_resolves_linearly_for_nullness() {
  const N: usize = 500;
  let mut schema = String::from("enum Color { RED }\ntype Chain<T0 = Color");
  for i in 1..N {
    schema.push_str(&format!(", T{i} = T{}", i - 1));
  }
  schema.push_str("> {\n");
  for i in 0..N {
    schema.push_str(&format!("  f{i}: T{i}!\n  g{i}: T{i}\n"));
  }
  schema.push_str("}\n");

  let analysis = analyze(&[("schema.graphqlx", &schema)]);
  let output = generate_with(&IdentityOnly(waive_query_root()), &analysis);
  let text = output
    .file()
    .unwrap_or_else(|| panic!("expected file, got {:#?}", output.diagnostics()));
  let parsed = syn::parse_file(text).expect("valid Rust");
  assert_eq!(identity_self_types(&parsed), ["self::app::Color"]);
}

#[test]
fn an_identity_impl_carries_the_clause() {
  let text = generate_text(
    "interface Node { id: ID! }\ntype User implements Node { id: ID! }\n\
     type W<T> where T: Node { v: T }\ntype Page<T> { a: T!  b: T }\n\
     type Q { p: Page<W<User>> }\n",
    &waive_query_root(),
  );
  let expected = "impl<T:::vitrina::Nullness<self::Scope>>::vitrina::Nullness<self::Scope>for\
                  self::app::W<T>whereT::NonNull:self::app::Node,{";
  assert!(compact(&text).contains(expected), "{text}");
}

#[test]
fn what_a_bound_and_an_entry_pass_reaches_the_parameter() {
  let both = "interface Both<T> { a: T!  b: T }\ntype User { id: ID }\n";
  for more in [
    "type W implements Both<User> { a: User!  b: User }\n",
    "type W<X> where X: Both<User> { x: X! }\n",
  ] {
    let text = generate_text(&format!("{both}{more}"), &waive_query_root());
    let parsed = syn::parse_file(&text).expect("valid Rust");
    assert_eq!(identity_self_types(&parsed), ["self::app::User"], "{more}");
  }
}

#[test]
fn an_argument_reaches_a_bounded_parameter() {
  let text = "input Pair<T> { a: T!  b: T }\ntype Q { f(p: Pair<Int>): Int }\n";
  let on = waive_query_root().with_arguments(Some(ArgumentOptions::new()));
  for (options, expected) in [
    (on, &["::core::primitive::i32"][..]),
    (waive_query_root(), &[][..]),
  ] {
    let parsed = syn::parse_file(&generate_text(text, &options)).unwrap();
    assert_eq!(identity_self_types(&parsed), expected);
  }
}
