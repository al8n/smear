use quote::ToTokens;
use smear_compiler::graphqlx::{Def, DefId, Member, MemberId, Model, Namespace, schema};
use syn::{Expr, ImplItem, Item, parse_quote};
use tokora::diagnostic::Diagnose;
use vitrina_codegen::FieldModel;

use crate::{
  Base, CodegenOptions, DiagnosticKind, GenCx, Generator, Items, Plan, Position, RustType, Shape,
  test_support::{analyze, analyze_with_base, generate, generate_with, run_with, walk},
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

fn compact(text: &str) -> String {
  let file: syn::File = syn::parse_file(text).expect("valid Rust");
  file.to_token_stream().to_string().replace(' ', "")
}

fn compact_expr(expr: Expr) -> String {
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

fn new_is_const(items: &[Item], name: &str) -> bool {
  items
    .iter()
    .filter_map(|item| match item {
      Item::Impl(imp)
        if imp.trait_.is_none() && imp.self_ty.to_token_stream().to_string() == name =>
      {
        Some(imp.items.iter().filter_map(|m| match m {
          ImplItem::Fn(f) if f.sig.ident == "new" => Some(f.sig.constness.is_some()),
          _ => None,
        }))
      }
      _ => None,
    })
    .flatten()
    .next()
    .unwrap_or_else(|| panic!("`{name}::new` not found"))
}

fn field_default_loc(model: &Model, owner: &str, name: &str) -> tokora::diagnostic::Location {
  let def: DefId = model
    .lookup(Namespace::Type, owner)
    .unwrap_or_else(|| panic!("no `{owner}`"));
  let member: MemberId = model
    .def(def)
    .input_fields()
    .into_iter()
    .find(|&id| model.member(id).name() == name)
    .unwrap_or_else(|| panic!("no `{owner}.{name}`"));
  model
    .value(model.member(member).default().expect("default"))
    .location()
}

#[test]
fn null_is_none() {
  let out = generate_text("input A { x: Int = null }\n", &waive_query_root());
  assert!(
    compact(&out).contains(&compact_expr(parse_quote!(::core::option::Option::None))),
    "{out}"
  );
  let parsed = syn::parse_file(&out).unwrap();
  assert!(new_is_const(app_items(&parsed), "A"));
}

#[test]
fn an_id_integer_becomes_its_digits() {
  let out = generate_text("input A { id: ID! = 7 }\n", &waive_query_root());
  assert!(
    compact(&out).contains(&compact_expr(parse_quote!(
      <::packvec::Utf8Bytes>::from_static("7")
    ))),
    "{out}"
  );
  let parsed = syn::parse_file(&out).unwrap();
  assert!(new_is_const(app_items(&parsed), "A"));
}

#[test]
fn strings_and_bytes_are_static() {
  let out = generate_text(
    "input A {\n\
       s: String! = \"a\\\"b\"\n\
       b: bytes! = [0, 255]\n\
     }\n",
    &waive_query_root(),
  );
  let c = compact(&out);
  assert!(
    c.contains(&compact_expr(parse_quote!(
      <::packvec::Utf8Bytes>::from_static("a\"b")
    ))),
    "{out}"
  );
  assert!(
    c.contains(&compact_expr(parse_quote!(
      <::packvec::Bytes>::from_static(b"\0\xFF")
    ))),
    "{out}"
  );
  let parsed = syn::parse_file(&out).unwrap();
  assert!(new_is_const(app_items(&parsed), "A"));
}

#[test]
fn an_enum_value_is_its_variant_path_and_a_deprecated_one_is_allowed() {
  let out = generate_text(
    "enum Color {\n\
       RED\n\
       OLD @deprecated(reason: \"use RED\")\n\
     }\n\
     input Paint {\n\
       fresh: Color! = RED\n\
       legacy: Color! = OLD\n\
     }\n",
    &waive_query_root(),
  );
  let c = compact(&out);
  assert!(
    c.contains(&compact_expr(parse_quote!(super::app::Color::Red))),
    "{out}"
  );
  assert!(
    c.contains(&compact_expr(parse_quote!({
      #[allow(deprecated)]
      let value = super::app::Color::Old;
      value
    }))),
    "{out}"
  );
  let parsed = syn::parse_file(&out).unwrap();
  assert!(new_is_const(app_items(&parsed), "Paint"));
}

#[test]
fn lists_sets_and_maps() {
  let out = generate_text(
    "input EmptyConst {\n\
       xs: [Int!]! = []\n\
       s: BTreeSet<string>! = set!{}\n\
       m: BTreeMap<string, Int>! = map!{}\n\
     }\n\
     input NonConst {\n\
       xs: [Int!]! = [1]\n\
       hs: HashSet<string>! = set!{}\n\
       hm: HashMap<string, Int>! = map!{\"a\" => null}\n\
     }\n",
    &waive_query_root(),
  );
  let c = compact(&out);
  assert!(c.contains(&compact_expr(parse_quote!(::std::vec::Vec::new()))));
  assert!(c.contains(&compact_expr(parse_quote!(
    ::std::collections::BTreeSet::new()
  ))));
  assert!(c.contains(&compact_expr(parse_quote!(
    ::std::collections::BTreeMap::new()
  ))));
  assert!(c.contains(&compact_expr(parse_quote!(::std::vec![1i32]))));
  assert!(c.contains(&compact_expr(parse_quote!(
    ::core::default::Default::default()
  ))));
  assert!(
    c.contains(&compact_expr(parse_quote!(
      ::core::iter::FromIterator::from_iter([(
        <::packvec::Utf8Bytes>::from_static("a"),
        ::core::option::Option::None
      )])
    ))),
    "{out}"
  );

  let parsed = syn::parse_file(&out).unwrap();
  let items = app_items(&parsed);
  assert!(new_is_const(items, "EmptyConst"));
  assert!(!new_is_const(items, "NonConst"));
}

#[test]
fn an_input_object_is_new_then_builders() {
  let out = generate_text(
    "use ^::codegen::rust\n\
     input P {\n\
       a: Int = 3\n\
       b: Int!\n\
       c: Int\n\
       e: Int = 5 @rust(default: \"::core::option::Option::Some(7i32)\")\n\
       old: Int @deprecated(reason: \"old\")\n\
     }\n\
     input Q {\n\
       p: P! = { b: 1, c: null }\n\
       q: P! = { b: 2, old: 9 }\n\
     }\n",
    &waive_query_root(),
  );
  let c = compact(&out);
  assert!(
    c.contains(&compact_expr(parse_quote!(
      super::app::P::new(1i32)
        .maybe_with_c(::core::option::Option::None)
        .with_e(5i32)
    ))),
    "{out}"
  );
  // Setting a deprecated field via `with_old` wraps the call in `#[allow(deprecated)]`.
  assert!(
    c.contains(&compact_expr(parse_quote!({
      #[allow(deprecated)]
      let value = super::app::P::new(2i32).with_e(5i32).with_old(9i32);
      value
    }))),
    "{out}"
  );
}

#[test]
fn a_one_of_value_is_its_variant_and_a_boxed_one_is_not_const() {
  let out = generate_text(
    "input Pick @oneOf { id: ID  name: String }\n\
     input Filter @oneOf { not: Filter  eq: String }\n\
     input A { p: Pick! = { id: \"7\" } }\n\
     input B { f: Filter! = { not: { eq: \"x\" } } }\n",
    &waive_query_root(),
  );
  let c = compact(&out);
  assert!(
    c.contains(&compact_expr(parse_quote!(super::app::Pick::Id(
      <::packvec::Utf8Bytes>::from_static("7")
    )))),
    "{out}"
  );
  assert!(
    c.contains(&compact_expr(parse_quote!(super::app::Filter::Not(
      ::std::boxed::Box::new(super::app::Filter::Eq(<::packvec::Utf8Bytes>::from_static(
        "x"
      )))
    )))),
    "{out}"
  );
  let parsed = syn::parse_file(&out).unwrap();
  let items = app_items(&parsed);
  assert!(new_is_const(items, "A"));
  assert!(!new_is_const(items, "B"));
}

#[test]
fn a_value_needing_a_dropped_builder_is_unlowered() {
  let analysis = analyze(&[(
    "schema.graphqlx",
    "input P {\n\
       a: Int\n\
       with_a: Int\n\
     }\n\
     input Q { p: P! = { a: 1 } }\n",
  )]);
  let output = generate(&analysis, &waive_query_root());
  assert!(output.file().is_none());
  assert!(
    output
      .diagnostics()
      .iter()
      .any(|d| d.code() == DiagnosticKind::UnloweredValue.code()),
    "{:#?}",
    output.diagnostics()
  );
}

#[test]
fn a_custom_scalars_literal_needs_a_constructor() {
  let analysis = analyze(&[(
    "schema.graphqlx",
    "scalar Date @extern(lang: \"rust\", type: \"crate::Date\")\n\
     input Q { d: Date! = \"2026-01-01\" }\n",
  )]);
  let output = generate(&analysis, &waive_query_root());
  assert!(output.file().is_none());
  let unlowered: Vec<_> = output
    .diagnostics()
    .iter()
    .filter(|d| d.code() == DiagnosticKind::UnloweredValue.code())
    .collect();
  assert_eq!(unlowered.len(), 1, "{:#?}", output.diagnostics());
  let help = unlowered[0].help().expect("help");
  assert!(help.contains("@rust(literal:"), "{help}");
  assert!(help.contains("@rust(default:"), "{help}");

  let out = generate_text(
    "use ^::codegen::rust\n\
     scalar Date @extern(lang: \"rust\", type: \"crate::Date\") @rust(literal: \"crate::date\")\n\
     input Q { d: Date! = \"2026-01-01\" }\n",
    &waive_query_root(),
  );
  assert!(
    compact(&out).contains(&compact_expr(parse_quote!(crate::date("2026-01-01")))),
    "{out}"
  );
}

#[test]
fn a_literal_lowers_through_its_constructor() {
  let scalar =
    |said: &str| format!("scalar D @extern(lang: \"rust\", type: \"crate::D\") @rust({said})\n");
  let plain = scalar("literal: \"crate::d\"");
  let generic = "scalar G<T> @extern(lang: \"rust\", type: \"crate::G\") \
                 @rust(literal: \"crate::g\")\n";
  let id = "schema @repr(for: id, lang: \"rust\", type: \"String\") { query: Query }\n\
            type Query { ok: Int }\n";
  let lowered = |types: &str, body: &str| {
    generate_text(
      &format!("use ^::codegen::rust\n{types}{body}\n"),
      &waive_query_root(),
    )
  };
  let cases: [(&str, &str, Expr); 11] = [
    (
      &plain,
      "input I { d: D! = \"a\\n\\\"b\\\"\" }",
      parse_quote!(crate::d("a\n\"b\"")),
    ),
    (
      &plain,
      "input I { d: D! = \"\"\"\n    a\n      b\n    \"\"\" }",
      parse_quote!(crate::d("a\n  b")),
    ),
    (
      &plain,
      "input I { d: D! = 1e3 }",
      parse_quote!(crate::d("1e3")),
    ),
    (
      &plain,
      "input I { d: D! = true }",
      parse_quote!(crate::d("true")),
    ),
    (
      &plain,
      "input I { d: D! = [1, { a: \"x\" }] }",
      parse_quote!(crate::d("[1, { a: \"x\" }]")),
    ),
    (
      &plain,
      "input I { d: D = null }",
      parse_quote!(::core::option::Option::None),
    ),
    (
      &plain,
      "input I { d: D = 5 }",
      parse_quote!(::core::option::Option::Some(crate::d("5"))),
    ),
    (
      &plain,
      "input I { d: [D!]! = [1, 2] }",
      parse_quote!(::std::vec![crate::d("1"), crate::d("2")]),
    ),
    (
      id,
      "input I { d: ID! = 0x10 }",
      parse_quote!(::std::string::String::from("16")),
    ),
    (
      generic,
      "input I { d: G<Int!>! = 1 }",
      parse_quote!(crate::g("1")),
    ),
    (
      generic,
      "input I<T = Int> { x: G<T> = 1 }",
      parse_quote!(::core::option::Option::Some(crate::g("1"))),
    ),
  ];
  for (types, body, expected) in cases {
    let out = lowered(types, body);
    assert!(
      compact(&out).contains(&compact_expr(expected)),
      "{body}:\n{out}"
    );
  }

  // A `const fn` constructor leaves `new` `const`, and another does not.
  let constant = scalar("literal: \"crate::d\", literalConst: true");
  let out = lowered(&constant, "input I { d: D! = 5 }");
  assert!(
    compact(&out).contains(&compact_expr(parse_quote!(const { crate::d("5") }))),
    "{out}"
  );
  let parsed = syn::parse_file(&out).unwrap();
  assert!(new_is_const(app_items(&parsed), "I"));
  let out = lowered(&plain, "input I { d: D! = 5 }");
  let parsed = syn::parse_file(&out).unwrap();
  assert!(!new_is_const(app_items(&parsed), "I"));

  // A bare parameter is a parameter of `new`, and no constructor is asked.
  let out = lowered(generic, "input I<T = Int> { x: T = 1 }");
  assert!(!compact(&out).contains("crate::g"), "{out}");
}

#[test]
fn a_route_types_literal_constructor_lowers_the_text() {
  let out = generate_text(
    "enum Color { RED }\n\
     schema @repr(for: string, lang: \"rust\", type: \"String\")\n\
            @repr(for: Color, lang: \"rust\", type: \"String\") {\n\
       query: Query\n\
     }\n\
     type Query { ok: Int }\n\
     input Opts {\n\
       text: String! = \"x\"\n\
       color: Color! = RED\n\
     }\n",
    &CodegenOptions::new(),
  );
  let c = compact(&out);
  assert!(
    c.contains(&compact_expr(parse_quote!(::std::string::String::from(
      "x"
    )))),
    "{out}"
  );
  assert!(
    c.contains(&compact_expr(parse_quote!(::std::string::String::from(
      "RED"
    )))),
    "{out}"
  );
  let parsed = syn::parse_file(&out).unwrap();
  assert!(!new_is_const(app_items(&parsed), "Opts"));
}

#[test]
fn a_value_its_primitive_cannot_hold_is_unlowered() {
  let analysis = analyze(&[(
    "schema.graphqlx",
    "input Bad {\n\
       a: Int! = 300 @repr(lang: \"rust\", type: \"u8\")\n\
       b: Int! = -1 @repr(lang: \"rust\", type: \"u32\")\n\
       c: Float! = 1e300 @repr(lang: \"rust\", type: \"f32\")\n\
     }\n",
  )]);
  let output = generate(&analysis, &waive_query_root());
  assert!(output.file().is_none());
  let model = analysis.model();
  for field in ["a", "b", "c"] {
    let loc = field_default_loc(model, "^::app::Bad", field);
    assert!(
      output
        .diagnostics()
        .iter()
        .any(|d| d.code() == DiagnosticKind::UnloweredValue.code() && d.primary() == loc),
      "expected unlowered-value for {field}: {:#?}",
      output.diagnostics()
    );
  }
}

struct ArcStrOverride {
  options: CodegenOptions,
}

impl Generator for ArcStrOverride {
  type Options = CodegenOptions;

  fn options(&self) -> &CodegenOptions {
    &self.options
  }

  fn rust_type(&self, cx: &mut GenCx<'_, '_>, at: Position<'_>) -> Option<RustType> {
    let mut rt = cx.default_rust_type(self, at)?;
    rt.set_ty(parse_quote!(::std::sync::Arc<str>));
    Some(rt)
  }
}

#[test]
fn a_default_at_an_overrides_type_is_unlowered() {
  let analysis = analyze(&[("schema.graphqlx", "input Q { s: String! = \"x\" }\n")]);
  let output = generate_with(
    &ArcStrOverride {
      options: waive_query_root(),
    },
    &analysis,
  );
  assert!(output.file().is_none());
  assert!(
    output
      .diagnostics()
      .iter()
      .any(|d| d.code() == DiagnosticKind::UnloweredValue.code()),
    "{:#?}",
    output.diagnostics()
  );
}

#[test]
fn a_waived_invalid_default_value_is_unresolved() {
  // `invalid-default-value` is denied as a precondition; walk directly to verify that
  // the lowering reports `unresolved` without panicking on `ValueKind::Unresolved`.
  let analysis = analyze(&[("schema.graphqlx", "input Q { n: Int = \"not_an_int\" }\n")]);
  let reported = walk(&analysis, &waive_query_root());
  assert!(
    reported
      .iter()
      .any(|d| d.code() == DiagnosticKind::Unresolved.code()),
    "{reported:#?}"
  );
}

#[test]
fn a_deep_chain_of_filled_defaults_lowers_in_constant_depth() {
  const DEPTH: usize = 1_000;
  let mut schema = String::new();
  for level in 0..DEPTH - 1 {
    schema.push_str(&format!(
      "input I{level} {{ next: I{} = {{}} }}\n",
      level + 1
    ));
  }
  schema.push_str(&format!("input I{} {{ x: Int = 1 }}\n", DEPTH - 1));

  // Analyzed on the test's own thread, generated on a 512 KiB stack (half of Windows' 1 MiB main
  // thread stack). A 256 KiB thread overflows in x86_64 debug even at
  // DEPTH = 2 because `syn` uses ~45 KiB per generic nesting level (`fragment::FRAME`) when
  // parsing vitrina's emitted `impl` items, whereas O(DEPTH) recursion over 1,000 levels overflows
  // 512 KiB by an order of magnitude.
  let analysis = analyze(&[("schema.graphqlx", &schema)]);
  let options = waive_query_root();
  let file_text = std::thread::Builder::new()
    .name(String::from("deep-chain-lowering"))
    .stack_size(512 * 1024)
    .spawn(move || {
      let output = generate(&analysis, &options);
      output
        .file()
        .unwrap_or_else(|| panic!("expected file, got {:#?}", output.diagnostics()))
        .to_owned()
    })
    .expect("spawn 512 KiB stack thread")
    .join()
    .expect("deep chain lowered without stack overflow");

  let c = compact(&file_text);
  assert!(
    c.contains(&compact_expr(parse_quote!(::core::option::Option::Some(
      super::app::I1::new()
    )))),
    "I0::new must call I1::new() without nesting"
  );
  let parsed = syn::parse_file(&file_text).expect("valid Rust");
  let items = app_items(&parsed);
  let i0_new_body: String = items
    .iter()
    .filter_map(|item| match item {
      Item::Impl(imp)
        if imp.trait_.is_none() && imp.self_ty.to_token_stream().to_string() == "I0" =>
      {
        Some(imp.items.iter().filter_map(|m| match m {
          ImplItem::Fn(f)
            if f.sig.ident == "new" || f.sig.ident.to_string().starts_with("__vitrina_ctor") =>
          {
            Some(f.to_token_stream().to_string())
          }
          _ => None,
        }))
      }
      _ => None,
    })
    .flatten()
    .collect();
  assert!(
    !i0_new_body.contains("with_next"),
    "filled defaults must not emit nested `with_next` chains: {i0_new_body}"
  );
  for level in [0, 1, DEPTH / 2, DEPTH - 2, DEPTH - 1] {
    assert!(
      new_is_const(items, &format!("I{level}")),
      "I{level}::new must be const"
    );
  }
}

#[test]
fn cross_module_generic_defaults_rebuild_paths_for_the_emitting_module() {
  use smear_compiler::graphqlx::{
    Layout, Limits, Options, Package, SourceFile, Tier, analyze as analyze_packages,
  };

  let root: Package<&str> = Package::new("app", Layout::Directory, Tier::Std).with_files([
    SourceFile::new(
      "sub/types.graphqlx",
      "enum Color { RED }\n\
       input Inner<T> { val: T }\n\
       input Choice<T> @oneOf { val: T  fallback: Int }\n\
       input Container {\n\
         child: Inner<Color> = {}\n\
         choice: Choice<Color> = { fallback: 1 }\n\
       }\n",
    ),
    SourceFile::new(
      "schema.graphqlx",
      "input Root {\n\
         c: sub::Container = { child: {}, choice: { fallback: 2 } }\n\
         pick: sub::Choice<sub::Color> = { fallback: 3 }\n\
       }\n",
    ),
  ]);
  let analysis = analyze_packages(&root, &[], &Limits::new(), &Options::new());
  let output = generate(&analysis, &waive_query_root());
  let text = output
    .file()
    .unwrap_or_else(|| panic!("expected file, got {:#?}", output.diagnostics()));
  let parsed = syn::parse_file(text).expect("valid Rust");
  let root_impl = app_items(&parsed)
    .iter()
    .filter_map(|item| match item {
      Item::Impl(imp)
        if imp.trait_.is_none() && imp.self_ty.to_token_stream().to_string() == "Root" =>
      {
        Some(imp.to_token_stream().to_string().replace(' ', ""))
      }
      _ => None,
    })
    .collect::<String>();
  assert!(
    root_impl.contains("super::app::sub::Inner<::core::option::Option<super::app::sub::Color>>")
      || root_impl
        .contains("super::app::sub::Inner::<::core::option::Option<super::app::sub::Color>>"),
    "Root in `app` must spell `Color` as `super::app::sub::Color`: {root_impl}"
  );
  assert!(
    root_impl.contains("super::app::sub::Choice::<super::app::sub::Color>"),
    "Root in `app` must spell generic @oneOf arg relative to `app`: {root_impl}"
  );
  assert!(
    !root_impl.contains("super::super::app::sub::Color"),
    "Root in `app` must not leak `sub`'s extra `super::` level: {root_impl}"
  );
}

#[test]
fn overridden_filled_defaults_and_wide_literals_lower_with_bounded_depth() {
  const DEPTH: usize = 120;
  let mut chain = String::from("use ^::codegen::rust\n");
  chain.push_str("input I0 { next: I1 = {} }\n");
  for level in 1..DEPTH - 1 {
    chain.push_str(&format!(
      "input I{level} {{ next: I{} = {{}} @rust(default: \"::core::option::Option::None\") }}\n",
      level + 1
    ));
  }
  chain.push_str(&format!("input I{} {{ x: Int = 1 }}\n", DEPTH - 1));

  let options = waive_query_root();
  let analysis = analyze_with_base(&[("schema.graphqlx", &chain)], &options);
  let file_text = std::thread::Builder::new()
    .name(String::from("overridden-deep-chain"))
    .stack_size(512 * 1024)
    .spawn(move || {
      let output = generate(&analysis, &options);
      output
        .file()
        .unwrap_or_else(|| panic!("expected file, got {:#?}", output.diagnostics()))
        .to_owned()
    })
    .expect("spawn thread")
    .join()
    .expect("overridden deep chain lowered without stack overflow");
  assert!(
    file_text.contains("let __smear_v0 ="),
    "deep overridden chain must hoist shallow ordered bindings"
  );
  syn::parse_file(&file_text).expect("valid Rust");

  // Wide literal with 80 written fields hoists builder chunks into shallow ordered bindings.
  const WIDTH: usize = 80;
  let mut wide = String::from("input Wide {\n");
  for i in 0..WIDTH {
    wide.push_str(&format!("  f{i}: Int = 0\n"));
  }
  wide.push_str("}\ninput Holder { w: Wide = { ");
  for i in 0..WIDTH {
    if i > 0 {
      wide.push_str(", ");
    }
    wide.push_str(&format!("f{i}: {}", i + 1));
  }
  wide.push_str(" } }\n");
  let wide_analysis = analyze(&[("schema.graphqlx", &wide)]);
  let wide_out = generate(&wide_analysis, &waive_query_root());
  let wide_text = wide_out
    .file()
    .unwrap_or_else(|| panic!("expected file, got {:#?}", wide_out.diagnostics()));
  assert!(
    wide_text.contains("let __smear_v0 ="),
    "wide literal must hoist builder chunks"
  );
  syn::parse_file(wide_text).expect("valid Rust");
}

#[test]
fn omitted_heap_generic_field_boxes_none_and_is_not_const() {
  let text = generate_text(
    "input I<T> { x: T @heap }\n\
     input Q { i: I<Int> = {} }\n",
    &waive_query_root(),
  );
  let parsed = syn::parse_file(&text).expect("valid Rust");
  let expected_arg: syn::Type = parse_quote!(::core::option::Option<::core::primitive::i32>);
  let expected_val: Expr = parse_quote!(::std::boxed::Box::new(::core::option::Option::None));
  let expected: Expr = parse_quote!(super::app::I::<#expected_arg>::new(#expected_val));
  assert!(
    compact(&text).contains(&compact_expr(expected)),
    "omitted heap bare parameter must box Option::None: {text}"
  );
  let q_new = app_items(&parsed)
    .iter()
    .filter_map(|item| match item {
      Item::Impl(imp)
        if imp.trait_.is_none() && imp.self_ty.to_token_stream().to_string() == "Q" =>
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
    .expect("Q::new");
  assert!(
    q_new.sig.constness.is_none(),
    "Q::new allocates a Box for omitted `x: T @heap` and must not be const"
  );
}

#[test]
fn routed_btree_collections_lower_empty_literals_with_const_new() {
  let text = generate_text(
    "extend schema @repr(for: HashSet, lang: \"rust\", type: \"::std::collections::BTreeSet\")\n\
                   @repr(for: HashMap, lang: \"rust\", type: \"::std::collections::BTreeMap\")\n\
     input Q {\n\
       s: HashSet<String>! = set!{}\n\
       m: HashMap<String, Int>! = map!{}\n\
     }\n\
     type Query { ok: Int }\n",
    &waive_query_root(),
  );
  let parsed = syn::parse_file(&text).expect("valid Rust");
  let c = compact(&text);
  assert!(c.contains("::std::collections::BTreeSet::new()"), "{text}");
  assert!(c.contains("::std::collections::BTreeMap::new()"), "{text}");
  let q_new = app_items(&parsed)
    .iter()
    .filter_map(|item| match item {
      Item::Impl(imp)
        if imp.trait_.is_none() && imp.self_ty.to_token_stream().to_string() == "Q" =>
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
    .expect("Q::new");
  assert!(
    q_new.sig.constness.is_some(),
    "routed BTreeSet/BTreeMap empty defaults must keep Q::new const"
  );
}

#[test]
fn hoisting_preserves_left_to_right_evaluation_order_for_args_and_receivers() {
  let mut schema = String::from("use ^::codegen::rust\ninput Rec {\n");
  schema.push_str("  tag: Int @rust(default: \"Some(crate::next())\")\n");
  for i in 0..17 {
    schema.push_str(&format!("  f{i}: Int = 0\n"));
  }
  schema.push_str("}\ninput Pair { first: Rec!  second: Rec! }\n");
  schema.push_str("input Outer { a: Rec  b: Rec }\n");
  let mut deep_fields = String::new();
  for i in 0..17 {
    if i > 0 {
      deep_fields.push_str(", ");
    }
    deep_fields.push_str(&format!("f{i}: {}", i + 1));
  }
  schema.push_str(&format!(
    "input Holder {{\n\
       pair: Pair = {{ first: {{}}, second: {{ {deep_fields} }} }}\n\
       outer: Outer = {{ a: {{}}, b: {{ {deep_fields} }} }}\n\
     }}\n"
  ));

  let text = generate_text(&schema, &waive_query_root());
  syn::parse_file(&text).expect("valid Rust");
  let c = compact(&text);

  // In `pair`: `first` (`Rec::new()`) MUST be bound to `__smear_v0` before `second`'s hoisted
  // builder chain (`__smear_v1`), preserving strict left-to-right Rust argument order.
  assert!(
    c.contains(
      "let__smear_v0=super::app::Rec::new();let__smear_v1=super::app::Rec::new().with_f0("
    ),
    "earlier `new` argument must be hoisted before later deep argument: {text}"
  );
  // In `outer`: receiver `Outer::new().with_a(Rec::new())` MUST be bound to `__smear_v0` before
  // `b`'s hoisted builder chain (`__smear_v1`), preserving receiver-before-argument order.
  assert!(
    c.contains(
      "let__smear_v0=super::app::Outer::new().with_a(super::app::Rec::new());\
       let__smear_v1=super::app::Rec::new().with_f0("
    ),
    "builder receiver must be hoisted before later deep builder argument: {text}"
  );
}

#[test]
fn cyclic_constructor_defaults_are_rejected_while_acyclic_and_broken_cycles_succeed() {
  let options = waive_query_root();

  for (label, schema_text) in [
    (
      "direct boxed self-cycle",
      "input Node { child: Node = { child: null } }\ntype Query { ok: Int }\n",
    ),
    (
      "direct list self-cycle",
      "input Node { children: [Node!]! = [{ children: [] }] }\ntype Query { ok: Int }\n",
    ),
    (
      "direct map self-cycle",
      "input Node { m: BTreeMap<String, Node!>! = map!{ \"k\" => { m: map!{} } } }\ntype Query { ok: Int }\n",
    ),
    (
      "self-cycle through @oneOf",
      "input Choice @oneOf { node: Node }\n\
       input Node { c: Choice = { node: { c: null } } }\n\
       type Query { ok: Int }\n",
    ),
    (
      "mutual two-struct cycle",
      "input A { b: B = { a: null } }\n\
       input B { a: A = { b: null } }\n\
       type Query { ok: Int }\n",
    ),
    (
      "nested indirect cycle",
      "input A { x: B = { c: { a: null } } }\n\
       input B { c: C = null }\n\
       input C { a: A = { x: null } }\n\
       type Query { ok: Int }\n",
    ),
  ] {
    let analysis = analyze(&[("schema.graphqlx", schema_text)]);
    assert!(analysis.is_ok(), "{label}: {:#?}", analysis.diagnostics());
    let output = generate(&analysis, &options);
    assert!(output.file().is_none(), "{label} must fail generation");
    assert!(
      output
        .diagnostics()
        .iter()
        .any(|d| d.code() == DiagnosticKind::UnloweredValue.code()),
      "{label} must report unlowered-value, got {:#?}",
      output.diagnostics()
    );
  }

  // Acyclic defaults on recursive types and cycles broken by `@rust(default:)` succeed.
  let acyclic = generate_text(
    "use ^::codegen::rust\n\
     input Node { child: Node = null  children: [Node!]! = [] }\n\
     input A { b: B = { c: { a: null } } }\n\
     input B { c: C = null }\n\
     input C { a: A = null }\n\
     input BrokenA { b: BrokenB = { a: null } @rust(default: \"::core::option::Option::None\") }\n\
     input BrokenB { a: BrokenA = { b: null } }\n",
    &options,
  );
  syn::parse_file(&acyclic).expect("valid Rust");
}

#[test]
fn wide_deeply_typed_nullable_collections_lower_without_recipe_amplification() {
  const DEPTH: usize = 15;
  const LIST_WIDTH: usize = 2_000;
  const MAP_WIDTH: usize = 500;

  let mut nested_ty = String::from("Int");
  for _ in 0..DEPTH {
    nested_ty = format!("[{nested_ty}]");
  }
  let mut list_lit = String::from("[");
  for i in 0..LIST_WIDTH {
    if i > 0 {
      list_lit.push_str(", ");
    }
    list_lit.push_str("null");
  }
  list_lit.push(']');

  let mut map_lit = String::from("map!{");
  for i in 0..MAP_WIDTH {
    if i > 0 {
      map_lit.push_str(", ");
    }
    map_lit.push_str(&format!("\"k{i}\" => null"));
  }
  map_lit.push('}');

  let schema = format!(
    "input Wide {{\n\
       xs: {nested_ty}! = {list_lit}\n\
       m: BTreeMap<String, {nested_ty}>! = {map_lit}\n\
     }}\n"
  );
  std::thread::Builder::new()
    .stack_size(crate::build::STACK)
    .spawn(move || {
      let text = generate_text(&schema, &waive_query_root());
      syn::parse_file(&text).expect("valid Rust");
    })
    .expect("the thread starts")
    .join()
    .expect("the checks pass");
}

struct OnlyHolder(CodegenOptions);

impl Generator for OnlyHolder {
  type Options = CodegenOptions;

  fn options(&self) -> &CodegenOptions {
    &self.0
  }

  fn input_object(&self, cx: &mut GenCx<'_, '_>, def: Def<'_>) -> Items {
    if def.name() == "Holder" {
      cx.default_input_object(self, def)
    } else {
      Items::new()
    }
  }
}

#[test]
fn sparse_object_literals_reuse_cached_new_params() {
  const FIELDS: usize = 500;
  const OBJECTS: usize = 1_000;

  let mut schema = String::from("input Sparse {\n");
  for i in 0..FIELDS {
    schema.push_str(&format!("  f{i}: Int\n"));
  }
  schema.push_str("}\ninput Holder {\n  items: [Sparse!]! = [");
  for i in 0..OBJECTS {
    if i > 0 {
      schema.push_str(", ");
    }
    schema.push_str("{}");
  }
  schema.push_str("]\n}\ntype Query { ok: Int }\n");

  let analysis = analyze(&[("schema.graphqlx", &schema)]);
  assert!(analysis.is_ok(), "{:#?}", analysis.diagnostics());
  let output = generate_with(&OnlyHolder(waive_query_root()), &analysis);
  let text = output
    .file()
    .unwrap_or_else(|| panic!("expected file, got {:#?}", output.diagnostics()));
  assert!(
    compact(text).contains("super::app::Sparse::new()"),
    "{text}"
  );
}

/// Drops each field named `d`.
struct WithoutD(CodegenOptions);

impl Generator for WithoutD {
  type Options = CodegenOptions;

  fn options(&self) -> &CodegenOptions {
    &self.0
  }

  fn field(&self, cx: &mut GenCx<'_, '_>, owner: Def<'_>, field: Member<'_>) -> Option<FieldModel> {
    if field.name() == "d" {
      return None;
    }
    cx.default_field(self, owner, field)
  }
}

#[test]
fn a_default_no_hook_asks_for_is_no_error() {
  let analysis = analyze(&[(
    "schema.graphqlx",
    "scalar Date @extern(lang: \"rust\", type: \"crate::Date\")\n\
     input Q { d: Date! = \"2026-01-01\"  n: Int = 1 }\n",
  )]);

  let asked = generate(&analysis, &waive_query_root());
  assert!(asked.file().is_none());
  let reported: Vec<_> = asked
    .diagnostics()
    .iter()
    .map(|d| (d.code(), d.primary()))
    .collect();
  let at = field_default_loc(analysis.model(), "^::app::Q", "d");
  assert_eq!(reported, [(DiagnosticKind::UnloweredValue.code(), at)]);

  let unasked = generate_with(&WithoutD(waive_query_root()), &analysis);
  assert!(
    unasked.diagnostics().is_empty(),
    "{:#?}",
    unasked.diagnostics()
  );
  let file = syn::parse_file(unasked.file().expect("a file")).expect("valid Rust");
  let fields: Vec<String> = app_items(&file)
    .iter()
    .find_map(|item| match item {
      Item::Struct(item) if item.ident == "Q" => Some(&item.fields),
      _ => None,
    })
    .expect("`Q`")
    .iter()
    .filter_map(|field| field.ident.as_ref().map(ToString::to_string))
    .collect();
  assert_eq!(fields, ["n"]);
}

/// Answers `Option<i32>` for each field named `x`, whatever the schema says of its nullness.
struct OptionalX(CodegenOptions);

impl Generator for OptionalX {
  type Options = CodegenOptions;

  fn options(&self) -> &CodegenOptions {
    &self.0
  }

  fn rust_type(&self, cx: &mut GenCx<'_, '_>, at: Position<'_>) -> Option<RustType> {
    if matches!(&at, Position::Member(member) if member.name() == "x") {
      return Some(RustType::new(
        parse_quote!(::core::option::Option<::core::primitive::i32>),
        Shape::Option {
          inner: parse_quote!(::core::primitive::i32),
        },
      ));
    }
    cx.default_rust_type(self, at)
  }
}

#[test]
fn a_hooks_type_starts_as_its_shape_says() {
  let analysis = analyze(&[(
    "schema.graphqlx",
    "input A { x: Int!  y: Int! }\ninput H { a: A! = { x: 1, y: 2 } }\n",
  )]);
  let output = generate_with(&OptionalX(waive_query_root()), &analysis);
  let text = output
    .file()
    .unwrap_or_else(|| panic!("expected file, got {:#?}", output.diagnostics()));
  let c = compact(text);
  assert!(
    c.contains("fnnew(y:::core::primitive::i32)->Self"),
    "{text}"
  );
  assert!(
    c.contains(&compact_expr(parse_quote!(
      super::app::A::new(2i32).with_x(1i32)
    ))),
    "{text}"
  );
}

/// Each `.rs` file under `dir`, with its path from there.
fn rust_files(dir: &std::path::Path) -> Vec<(String, String)> {
  let mut files = Vec::new();
  let mut pending = vec![dir.to_path_buf()];
  while let Some(at) = pending.pop() {
    for entry in std::fs::read_dir(&at).expect("a directory of the crate") {
      let path = entry.expect("an entry").path();
      if path.is_dir() {
        pending.push(path);
      } else if path.extension().is_some_and(|extension| extension == "rs") {
        let name = path
          .strip_prefix(dir)
          .expect("a path under `dir`")
          .components()
          .map(|part| part.as_os_str().to_string_lossy())
          .collect::<Vec<_>>()
          .join("/");
        files.push((name, std::fs::read_to_string(&path).expect("UTF-8")));
      }
    }
  }
  files
}

#[test]
fn one_place_reads_a_value_at_a_type() {
  let files = rust_files(&std::path::Path::new(env!("CARGO_MANIFEST_DIR")).join("src"));
  let mut lowering = 0;
  for (name, text) in &files {
    let holds: Vec<&str> = ["List", "Object", "Map", "Set", "Variant"]
      .into_iter()
      .filter(|kind| text.contains(&format!("ValueKind::{kind}(")))
      .collect();
    if name == "values/mod.rs" {
      lowering = holds.len();
    }
    // `base/rust_attr.rs` reads the arguments of `@rust`, which stand at no Rust type.
    let excluded = name.starts_with("values/")
      || name.ends_with("tests.rs")
      || name == "test_support.rs"
      || name == "base/rust_attr.rs";
    assert!(
      excluded || holds.is_empty(),
      "`{name}` reads a value of the kinds {holds:?}: ask `values::lower`"
    );
  }
  assert_eq!(lowering, 5, "the lowering reads each of the five kinds");
}

#[test]
fn a_literal_says_which_of_the_three() {
  for (literal, expected, constness) in [
    ("{}", parse_quote!(super::app::P::new()), true),
    (
      "{ a: 3 }",
      parse_quote!(super::app::P::new().with_a(3i32)),
      true,
    ),
    (
      "{ a: null }",
      parse_quote!(super::app::P::new().maybe_with_a(::vitrina::Presence::Null)),
      true,
    ),
    (
      "{ s: null }",
      parse_quote!(super::app::P::new().maybe_with_s(::vitrina::Presence::Null)),
      false,
    ),
  ] {
    let text = generate_text(
      &format!(
        "use ^::codegen::rust\n\
         input P {{ a: Int @rust(presence: true)  s: String @rust(presence: true) }}\n\
         input Q {{ p: P! = {literal} }}\n"
      ),
      &waive_query_root(),
    );
    let file = syn::parse_file(&text).expect("valid Rust");
    let items = app_items(&file);
    // vitrina writes a field's default as the body of a function of its own.
    let written = items
      .iter()
      .filter_map(|item| match item {
        Item::Impl(imp)
          if imp.trait_.is_none() && imp.self_ty.to_token_stream().to_string() == "Q" =>
        {
          Some(&imp.items)
        }
        _ => None,
      })
      .flatten()
      .find_map(|item| match item {
        ImplItem::Fn(func) if func.sig.ident == "__vitrina_ctor_0_0" => Some(&func.block.stmts),
        _ => None,
      })
      .unwrap_or_else(|| panic!("{literal}: no default in `Q`:\n{text}"));
    assert_eq!(
      quote::quote!(#(#written)*).to_string().replace(' ', ""),
      compact_expr(expected),
      "{literal}"
    );
    assert_eq!(new_is_const(items, "Q"), constness, "{literal}");
    assert!(new_is_const(items, "P"));
  }
}

#[test]
fn a_computed_number_reaches_a_constructor_as_its_digits() {
  let out = generate_text(
    "use ^::codegen::rust\n\
     schema @repr(for: id, lang: \"rust\", type: \"String\") { query: Query }\n\
     type Query { ok: Int }\ninput I { d: ID! = 0x10 }\n",
    &waive_query_root(),
  );
  assert!(out.contains("\"16\""), "{out}");
  // The text of a computed value is its expression, and a constant's copy has the constant's.
  for (text, one) in [
    ("5", true),
    ("-128", true),
    ("0x1F", true),
    ("1_000u32", true),
    ("1.5e-3", true),
    ("1 << 10", false),
    ("1<<10", false),
    ("1-2", false),
    ("-KB", false),
    ("const { 1 }", false),
    ("(1)", false),
  ] {
    assert_eq!(super::one_number(text).is_some(), one, "{text}");
  }
}

/// Where each `unlowered-value` of `text` stands, and its help: nothing else is reported.
fn refused(text: &str, options: &CodegenOptions) -> Vec<(usize, String)> {
  let analysis = analyze_with_base(&[("schema.graphqlx", text)], options);
  let output = generate(&analysis, options);
  assert!(output.file().is_none(), "{text}");
  let mut out = Vec::new();
  for report in output.diagnostics().iter() {
    assert_eq!(
      report.code(),
      DiagnosticKind::UnloweredValue.code(),
      "{report:#?}"
    );
    let at = report.primary().span().expect("a span").start();
    out.push((at, report.help().unwrap_or_default().to_owned()));
  }
  out
}

/// `text` generated under `options`, which holds each of `parts`, all without spaces and without the
/// comma that a list laid out over lines ends with.
fn holds(text: &str, options: &CodegenOptions, parts: &[&str]) -> String {
  let plain = |text: &str| {
    text
      .replace(' ', "")
      .replace(",)", ")")
      .replace(",]", "]")
      .replace(",>", ">")
  };
  let out = plain(&compact(&generate_text(text, options)));
  for part in parts {
    let part = plain(part);
    assert!(out.contains(&part), "{text}: no `{part}` in {out}");
  }
  out
}

/// The schema of a shape and what leans on its types' defaults.
const SHAPES: &str = "enum Color { RED GREEN } = RED\n\
  type Circle implements Shape { name: String!  radius: Float! = 1.0  fill: Color! }\n";

#[test]
fn each_type_has_its_default() {
  let text = "enum Color { RED GREEN } = GREEN\n\
              type Item { a: Int }\n\
              type T {\n\
                b: bool!  i: u8!  f: f32!  s: string!  y: bytes!  c: char!\n\
                xs: [Int!]!  e: Color!  o: Item!\n\
              }\n";
  let options = waive_query_root().with_default_impls(true);
  holds(
    text,
    &options,
    &[
      "false",
      "0u8",
      "0.0f32",
      "<::packvec::Utf8Bytes>::from_static(\"\")",
      "<::packvec::Bytes>::from_static(b\"\")",
      "'\\0'",
      "::std::vec::Vec::new()",
      "super::app::Color::Green",
      "<super::app::Item as ::core::default::Default>::default()",
    ],
  );
}

#[test]
fn a_literal_leaves_fields_out() {
  let text = format!(
    "interface Shape {{ name: String! }}\n{SHAPES}\
     type Settings {{\n\
       last: Circle! = Circle {{ name: \"unit\" }}\n\
       many: [Circle!]! = [{{ name: \"one\" }}]\n\
       pair: Pair! = {{ left: {{ name: \"left\" }} }}\n\
     }}\n\
     type Pair {{ left: Circle!  right: Color! }}\n"
  );
  let circle = |name: &str| {
    format!(
      "super::app::Circle::new(<::packvec::Utf8Bytes>::from_static(\"{name}\"), \
       super::app::Color::Red)"
    )
  };
  let pair = format!(
    "super::app::Pair::new({}, super::app::Color::Red)",
    circle("left")
  );
  holds(
    &text,
    &waive_query_root(),
    &[&circle("unit"), &format!("vec![{}]", circle("one")), &pair],
  );
}

#[test]
fn a_named_default_is_the_types_own() {
  let options = waive_query_root().with_default_impls(true);
  for (default, expected) in [
    (
      "Circle",
      "super::app::ShapeValue::Circle(<super::app::Circle as \
       ::core::default::Default>::default())",
    ),
    (
      "const { Circle { name: \"x\" } }",
      "super::app::ShapeValue::Circle(super::app::Circle::new(\
       <::packvec::Utf8Bytes>::from_static(\"x\"), super::app::Color::Red))",
    ),
  ] {
    let text = format!("interface Shape {{ name: String! }} = {default}\n{SHAPES}");
    holds(
      &text,
      &options,
      &[expected, "Default for super::app::ShapeValue"],
    );
  }

  // With no `impl`, the literal stands where the default is asked for.
  let text = format!(
    "interface Shape {{ name: String! }} = const {{ Circle {{ name: \"x\" }} }}\n{SHAPES}\
     type P {{ shape: Shape! }}\ntype Q {{ p: P! = {{}} }}\n"
  );
  holds(
    &text,
    &waive_query_root(),
    &["super::app::P::new(super::app::ShapeValue::Circle(super::app::Circle::new("],
  );
}

#[test]
fn an_objects_default_needs_its_impl() {
  let text = "type P { n: Int! }\ntype Q { p: P! }\ntype R { q: Q! = {} }\n";
  let at = text.find("{}").expect("the literal");
  let off = waive_query_root();
  let on = waive_query_root().with_default_impls(true);

  let reports = refused(text, &off);
  let [(found, help)] = reports.as_slice() else {
    panic!("not one report: {reports:#?}");
  };
  assert_eq!(*found, at);
  assert!(help.contains("with_default_impls"), "{help}");

  holds(
    text,
    &on,
    &["super::app::Q::new(<super::app::P as ::core::default::Default>::default())"],
  );

  let text = "type P<T> { xs: [T!]! }\ntype Q { p: P<Int>! }\ntype R { q: Q! = {} }\n";
  let reports = refused(text, &on);
  let [(found, help)] = reports.as_slice() else {
    panic!("not one report: {reports:#?}");
  };
  assert_eq!(Some(*found), text.find("{}"));
  assert!(help.contains("a default of its own"), "{help}");
  assert!(!help.contains("with_default_impls"), "{help}");
}

#[test]
fn a_parameter_left_out_is_at_its_arguments_default() {
  for argument in ["Int", "Int!"] {
    holds(
      &format!("type Holder<T> {{ v: T! }}\ntype Q {{ h: Holder<{argument}>! = {{}} }}\n"),
      &waive_query_root(),
      &["::new(0i32)"],
    );
  }
}

#[test]
fn a_field_left_out_is_the_schemas() {
  let text = "use ^::codegen::rust\n\
              type C {\n\
                n: Int! = 5 @rust(default: \"7i32\")\n\
                m: Int! @rust(default: \"8i32\")\n\
                o: Int = 3\n\
              }\n\
              type R { c: C! = {} }\n";
  let out = holds(
    text,
    &waive_query_root(),
    &["super::app::C::new().with_n(5i32)"],
  );
  assert!(!out.contains(".with_m("), "{out}");
  assert!(!out.contains(".with_o("), "{out}");
}

#[test]
fn an_entry_for_a_member_left_out_is_refused() {
  for (literal, written) in [
    ("Circle { name: \"unit\" }", false),
    ("Circle { name: \"unit\"  radius: 2.0 }", true),
  ] {
    let text = format!(
      "interface Shape {{ name: String! }}\n{SHAPES}type Settings {{ last: Circle! = {literal} }}\n"
    );
    let analysis = analyze(&[("schema.graphqlx", &text)]);
    let model = analysis.model();
    let circle = model
      .lookup(Namespace::Type, "^::app::Circle")
      .expect("the object");
    let radius = model
      .def(circle)
      .fields()
      .into_iter()
      .find(|&field| model.member(field).name() == "radius")
      .expect("the field");
    let mut plan = Plan::new(&analysis);
    plan.leave_out(radius);
    let output = run_with(&Base::new(waive_query_root()), plan, &[], &analysis);
    assert_eq!(
      output.file().is_none(),
      written,
      "{:#?}",
      output.diagnostics()
    );
    if written {
      let [report] = output.diagnostics().iter().collect::<Vec<_>>()[..] else {
        panic!("not one report: {:#?}", output.diagnostics());
      };
      assert_eq!(report.code(), DiagnosticKind::UnloweredValue.code());
      assert_eq!(
        report.primary().span().map(|span| span.start()),
        text.find("2.0")
      );
      assert!(report.to_string().contains("leaves `Circle.radius` out"));
    }
  }
}

#[test]
fn defaults_that_name_the_next_twice_are_bounded() {
  // Each interface's default leaves out two fields of the next, so with no `impl` to call, the
  // expression would double at each.
  let mut text = String::from("type R { r: C0! = {} }\n");
  for i in 0..24 {
    let next = i + 1;
    text.push_str(&format!(
      "interface I{i} {{ k: Int }} = const {{ C{i} {{}} }}\n\
       type C{i} implements I{i} {{ k: Int  a: I{next}!  b: I{next}! }}\n"
    ));
  }
  text
    .push_str("interface I24 { k: Int } = const { C24 {} }\ntype C24 implements I24 { k: Int }\n");
  assert_eq!(refused(&text, &waive_query_root()).len(), 1);
  holds(
    &text,
    &waive_query_root().with_default_impls(true),
    &["super::app::C0::new(<super::app::I1Value as ::core::default::Default>::default()"],
  );
}

#[test]
fn a_unions_value_is_its_members_variant() {
  let text = "use ^::codegen::rust\n\
              input ByName { name: String! }\n\
              enum Color { RED }\n\
              scalar Day @extern(lang: \"rust\", type: \"crate::Day\") @rust(literal: \"crate::day\")\n\
              union Filter = Int | ByName | [Int!]\n\
              union Half = f64\n\
              union Either = Color | ByName\n\
              union When = Day | ByName\n\
              input Search {\n\
                filter: Filter! = ByName { name: \"a\" }\n\
                limit: Filter = 5\n\
                many: [Filter!]! = [1]\n\
                list: Filter! = [1, 2]\n\
                half: Half! = 5\n\
                color: Either! = RED\n\
                day: When! = Day(\"monday\")\n\
              }\n";
  holds(
    text,
    &waive_query_root(),
    &[
      "super::app::Filter::ByName(super::app::ByName::new(\
       <::packvec::Utf8Bytes>::from_static(\"a\")))",
      "::core::option::Option::Some(super::app::Filter::Int(5i32))",
      "vec![super::app::Filter::Int(1i32)]",
      "super::app::Filter::IntList(::std::vec![1i32, 2i32])",
      "super::app::Half::Float(5.0f64)",
      "super::app::Either::Color(super::app::Color::Red)",
      "super::app::When::Day(crate::day(\"monday\"))",
    ],
  );
}

#[test]
fn the_member_smear_chose_is_the_variant() {
  // Both are lists, and what the literal holds says which.
  holds(
    "union L = [Int!] | [String!]\ninput I { l: L! = [\"a\"]  n: L! = [1] }\n",
    &waive_query_root(),
    &[
      "super::app::L::StringList(::std::vec![<::packvec::Utf8Bytes>::from_static(\"a\")])",
      "super::app::L::IntList(::std::vec![1i32])",
    ],
  );
}

#[test]
fn a_nested_union_nests() {
  holds(
    "input ByName { name: String! }\nunion In = Int | String\nunion Out = In | ByName\n\
     input I { o: Out! = 5 }\n",
    &waive_query_root(),
    &["super::app::Out::In(super::app::In::Int(5i32))"],
  );
}

#[test]
fn an_input_objects_literal_leaves_fields_out_of_a_types_default() {
  let options = waive_query_root().with_default_impls(true);
  // `new` starts the field at Rust's default, and the schema's is 10.
  holds(
    "use ^::codegen::rust\n\
     input Both { n: Int = 10 @rust(default: \"::core::option::Option::Some(7i32)\") }\n\
     input Other { x: Int }\nunion In = Both | Other = const { Both {} }\n",
    &options,
    &["super::app::In::Both(super::app::Both::new().with_n(10i32))"],
  );
  // The default of a parameter's type is not the field's own, and that one has no value at `Int`.
  let text = "input Range<T = Int> { max: T = 10  min: T }\ninput Open { all: Boolean }\n\
              union Bound = Range<Int> | Open = const { Range<Int> {} }\n";
  assert!(!refused(text, &options).is_empty());
}

#[test]
fn a_generic_unions_value() {
  holds(
    "input ByName { name: String! }\nunion E<A, B> = A | B\n\
     input I { e: E<ByName, Int>! = ByName { name: \"a\" } }\n",
    &waive_query_root(),
    &["super::app::E::<super::app::ByName, ::core::primitive::i32>::A(super::app::ByName::new("],
  );
}

#[test]
fn a_generic_unions_own_default() {
  holds(
    "union E<A, B> = A | B = A\ntype T { e: E<Int, String>! }\ntype Q { t: T! = {} }\n",
    &waive_query_root().with_default_impls(true),
    &["::A(0i32)", "Default for T"],
  );
}

#[test]
fn closed_and_open_nested_generic_types_check_closure_in_constant_time() {
  let nested = |leaf: &str, depth: usize| -> String {
    let mut ty = String::from(leaf);
    for _ in 0..depth {
      ty = format!("Fan<{ty}>");
    }
    ty
  };

  // Twelve nested 8-way default-argument layers expand to 8^12 paths if walked as a tree,
  // whereas checking `Ty::is_closed()` finishes in O(1).
  let closed_ty = nested("Int", 12);
  let closed = format!(
    "scalar Fan<T, A = T, B = T, C = T, D = T, E = T, F = T, G = T>\n\
     type Query {{\n\
       probe: {closed_ty} = 0 @repr(lang: \"rust\", type: \"i32\")\n\
     }}\n"
  );
  let reports = refused(&closed, &CodegenOptions::new());
  let [(_, help)] = reports.as_slice() else {
    panic!("expected one unlowered-value report, got {reports:#?}");
  };
  assert!(help.contains("@rust(literal:"), "{help}");

  let open_ty = nested("U", 12);
  let open = format!(
    "scalar Fan<T, A = T, B = T, C = T, D = T, E = T, F = T, G = T>\n\
     type Holder<U> {{\n\
       keep: U\n\
       probe: {open_ty} = 0 @repr(lang: \"rust\", type: \"i32\")\n\
     }}\n\
     type Query {{ h: Holder<Int> }}\n"
  );
  let reports = refused(&open, &CodegenOptions::new());
  let [(_, help)] = reports.as_slice() else {
    panic!("expected one unlowered-value report, got {reports:#?}");
  };
  assert!(help.contains("every type argument"), "{help}");

  // Verify `holds_literal_at_param` agrees directly on both closed and open deep types.
  for (source, owner, expected) in [
    (&closed, "^::app::Query", false),
    (&open, "^::app::Holder", true),
  ] {
    let analysis = analyze_with_base(&[("schema.graphqlx", source)], &CodegenOptions::new());
    let model = analysis.model();
    let def = model.lookup(Namespace::Type, owner).expect("owner def");
    let probe = model
      .def(def)
      .fields()
      .into_iter()
      .find(|&id| model.member(id).name() == "probe")
      .expect("probe field");
    let default = model.member(probe).default().expect("probe default");
    assert_eq!(super::holds_literal_at_param(model, default), expected);
  }
}

#[test]
fn repeated_written_input_fields_are_refused_with_label_on_first() {
  for (text, first_needle, second_needle) in [
    (
      "input Point { x: Int! }\n\
       input Request { point: Point! = { x: 1, x: 2 } }\n\
       type Query { f(request: Request): Int }\n",
      "x: 1",
      "x: 2",
    ),
    (
      "input Opts { a: Int = 1 }\n\
       input Holder { opts: Opts! = { a: 2, a: 3 } }\n\
       type Query { f(holder: Holder): Int }\n",
      "a: 2",
      "a: 3",
    ),
  ] {
    let analysis = analyze_with_base(&[("schema.graphqlx", text)], &CodegenOptions::new());
    assert!(analysis.is_ok(), "{text}: {:?}", analysis.diagnostics());
    let output = generate(&analysis, &CodegenOptions::new());
    assert!(output.file().is_none(), "{text}");
    let [report] = output.diagnostics().iter().collect::<Vec<_>>()[..] else {
      panic!("expected one report, got {:#?}", output.diagnostics());
    };
    assert_eq!(report.code(), DiagnosticKind::UnloweredValue.code());
    assert_eq!(
      report.primary().span().map(|span| span.start()),
      text.find(second_needle),
      "{report:#?}"
    );
    assert_eq!(report.labels(), 1, "{report:#?}");
    let label = report.label(0).expect("label on first field");
    assert_eq!(
      label.location().span().map(|span| span.start()),
      text.find(first_needle),
      "{report:#?}"
    );
  }
}

#[test]
fn shared_constant_with_long_duplicate_field_deduplicates_and_bounds_message() {
  let field = format!("f_{}", "x".repeat(4096));
  let mut text = format!(
    "input Wide {{ {field}: Int! }}\n\
     const BAD: Wide = {{ {field}: 1, {field}: 2 }}\n\
     input Holder {{\n"
  );
  for index in 0..64 {
    text.push_str(&format!("  r{index}: Wide! = BAD\n"));
  }
  text.push_str("}\ntype Query { f(holder: Holder): Int }\n");

  let analysis = analyze_with_base(&[("schema.graphqlx", &text)], &CodegenOptions::new());
  assert!(analysis.is_ok(), "{:?}", analysis.diagnostics());
  let output = generate(&analysis, &CodegenOptions::new());
  assert!(output.file().is_none());
  let [report] = output.diagnostics().iter().collect::<Vec<_>>()[..] else {
    panic!(
      "expected one deduplicated report, got {}",
      output.diagnostics().len()
    );
  };
  assert_eq!(report.code(), DiagnosticKind::UnloweredValue.code());
  assert_eq!(
    report.primary().span().map(|span| span.start()),
    text.find(&format!("{field}: 2")),
    "{report:#?}"
  );
  assert_eq!(report.labels(), 1);
  assert_eq!(
    report
      .label(0)
      .expect("label on first field")
      .location()
      .span()
      .map(|span| span.start()),
    text.find(&format!("{field}: 1")),
    "{report:#?}"
  );
  let rendered = report.to_string();
  assert!(rendered.contains('…'), "{rendered}");
  assert!(rendered.len() < 512, "len={}: {rendered}", rendered.len());
}
