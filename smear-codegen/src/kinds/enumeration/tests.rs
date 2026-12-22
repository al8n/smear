use quote::ToTokens;
use smear_compiler::graphqlx::{Def, Namespace, schema};
use syn::{ImplItem, Item, ItemEnum, ItemImpl, Meta, parse_quote};

use crate::{
  CodegenOptions, Derives, GenCx, Generator, HeldType, Items, Plan,
  kinds::enumeration::ORDERED_DOC,
  test_support::{analyze, begin_run, generate_with},
};

fn waive_query_root() -> CodegenOptions {
  CodegenOptions::new().with_waived([schema::MISSING_QUERY_ROOT_OPERATION_TYPE])
}

/// Emits enums while leaving objects empty so B-tree keying tests run independently of object
/// emission.
struct EnumsOnly(CodegenOptions);

impl Generator for EnumsOnly {
  type Options = CodegenOptions;

  fn options(&self) -> &CodegenOptions {
    &self.0
  }

  fn object(&self, _cx: &mut GenCx<'_, '_>, _def: Def<'_>) -> Items {
    Items::new()
  }
}

fn generate_parsed<G: Generator>(generator: &G, text: &str) -> syn::File {
  let analysis = analyze(&[("schema.graphqlx", text)]);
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

fn find_enum<'a>(items: &'a [Item], name: &str) -> &'a ItemEnum {
  items
    .iter()
    .find_map(|item| match item {
      Item::Enum(e) if e.ident == name => Some(e),
      _ => None,
    })
    .unwrap_or_else(|| panic!("enum `{name}` not found"))
}

fn inherent_impls<'a>(items: &'a [Item], name: &str) -> Vec<&'a ItemImpl> {
  items
    .iter()
    .filter_map(|item| match item {
      Item::Impl(imp)
        if imp.trait_.is_none() && imp.self_ty.to_token_stream().to_string() == name =>
      {
        Some(imp)
      }
      _ => None,
    })
    .collect()
}

fn derive_names(item: &ItemEnum) -> Vec<String> {
  let mut out = Vec::new();
  for attr in &item.attrs {
    if !attr.path().is_ident("derive") {
      continue;
    }
    let _ = attr.parse_nested_meta(|meta| {
      if let Some(last) = meta.path.segments.last() {
        out.push(last.ident.to_string());
      }
      Ok(())
    });
  }
  out
}

fn doc_lines(attrs: &[syn::Attribute]) -> Vec<String> {
  attrs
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
    .collect()
}

#[test]
fn an_enum_is_unit_variants_with_six_derives() {
  let file = generate_parsed(
    &crate::Base::new(waive_query_root()),
    "enum Status { IN_PROGRESS  DONE }\n",
  );
  let items = app_items(&file);
  let status = find_enum(items, "Status");

  assert!(matches!(status.vis, syn::Visibility::Public(_)));
  let names: Vec<_> = status
    .variants
    .iter()
    .map(|v| v.ident.to_string())
    .collect();
  assert_eq!(names, ["InProgress", "Done"]);
  assert!(
    status
      .variants
      .iter()
      .all(|v| matches!(v.fields, syn::Fields::Unit))
  );
  assert_eq!(
    derive_names(status),
    ["Debug", "Clone", "Copy", "PartialEq", "Eq", "Hash"]
  );
}

#[test]
fn as_str_answers_the_graphql_value_name() {
  let file = generate_parsed(
    &crate::Base::new(waive_query_root()),
    "enum Status { IN_PROGRESS  DONE }\n",
  );
  let items = app_items(&file);
  let as_str = inherent_impls(items, "Status")
    .into_iter()
    .flat_map(|imp| imp.items.iter())
    .find_map(|item| match item {
      ImplItem::Fn(f) if f.sig.ident == "as_str" => Some(f),
      _ => None,
    })
    .expect("`as_str` method");

  assert!(as_str.sig.constness.is_some(), "as_str must be const");
  let body = as_str.block.to_token_stream().to_string();
  assert!(body.contains("\"IN_PROGRESS\""), "{body}");
  assert!(body.contains("\"DONE\""), "{body}");
}

#[test]
fn the_predicates_are_const() {
  let file = generate_parsed(
    &crate::Base::new(waive_query_root()),
    "enum Status { IN_PROGRESS  DONE }\n",
  );
  let items = app_items(&file);
  let fns: Vec<_> = inherent_impls(items, "Status")
    .into_iter()
    .flat_map(|imp| imp.items.iter())
    .filter_map(|item| match item {
      ImplItem::Fn(f) if f.sig.ident.to_string().starts_with("is_") => Some(f),
      _ => None,
    })
    .collect();

  let names: Vec<_> = fns.iter().map(|f| f.sig.ident.to_string()).collect();
  assert_eq!(names, ["is_in_progress", "is_done"]);
  assert!(fns.iter().all(|f| f.sig.constness.is_some()));
}

#[test]
fn an_enum_a_btree_keys_on_orders_by_declaration() {
  let file = generate_parsed(
    &EnumsOnly(CodegenOptions::new()),
    "\"Primary palette.\" enum Color { RED  BLUE }\n\
     enum Shade { LIGHT  DARK }\n\
     enum Hue { WARM  COOL }\n\
     type Query {\n\
       a: BTreeMap<Color, Int>!\n\
       b: BTreeSet<Shade>!\n\
       c: HashMap<Hue, Int>!\n\
     }\n",
  );
  let items = app_items(&file);
  let color = find_enum(items, "Color");
  let shade = find_enum(items, "Shade");
  let hue = find_enum(items, "Hue");

  assert_eq!(
    derive_names(color),
    [
      "Debug",
      "Clone",
      "Copy",
      "PartialEq",
      "Eq",
      "Hash",
      "PartialOrd",
      "Ord"
    ]
  );
  assert!(
    doc_lines(&color.attrs)
      .iter()
      .any(|line| line.contains(ORDERED_DOC)),
    "{:?}",
    doc_lines(&color.attrs)
  );
  assert_eq!(
    derive_names(shade),
    [
      "Debug",
      "Clone",
      "Copy",
      "PartialEq",
      "Eq",
      "Hash",
      "PartialOrd",
      "Ord"
    ]
  );
  assert!(
    doc_lines(&shade.attrs)
      .iter()
      .any(|line| line.contains(ORDERED_DOC))
  );
  assert_eq!(
    derive_names(hue),
    ["Debug", "Clone", "Copy", "PartialEq", "Eq", "Hash"]
  );
  assert!(
    !doc_lines(&hue.attrs)
      .iter()
      .any(|line| line.contains(ORDERED_DOC))
  );

  // Already-configured PartialOrd/Ord derives are merged by last segment without duplication.
  let with_ord = CodegenOptions::new().with_derives(Derives::new().with_unit_enums([
    parse_quote!(Debug),
    parse_quote!(Clone),
    parse_quote!(Copy),
    parse_quote!(PartialEq),
    parse_quote!(Eq),
    parse_quote!(core::cmp::PartialOrd),
    parse_quote!(core::cmp::Ord),
  ]));
  let merged_file = generate_parsed(
    &EnumsOnly(with_ord),
    "enum Color { RED }\ntype Query { a: BTreeMap<Color, Int>! }\n",
  );
  let merged_color = find_enum(app_items(&merged_file), "Color");
  assert_eq!(
    derive_names(merged_color)
      .iter()
      .filter(|d| d.as_str() == "Ord")
      .count(),
    1
  );
  assert_eq!(
    derive_names(merged_color)
      .iter()
      .filter(|d| d.as_str() == "PartialOrd")
      .count(),
    1
  );
}

#[test]
fn a_downstreams_derives_replace_the_six_and_copy_decides_the_view() {
  let options = waive_query_root()
    .with_derives(Derives::new().with_unit_enums([parse_quote!(Debug), parse_quote!(Clone)]));
  let file = generate_parsed(&crate::Base::new(options), "enum Color { RED }\n");
  let items = app_items(&file);
  let color = find_enum(items, "Color");

  assert_eq!(derive_names(color), ["Debug", "Clone"]);
  let text = file.to_token_stream().to_string();
  assert!(text.contains("RefViewer < Self >"), "{text}");
  assert!(!text.contains("CopyViewer"), "{text}");
}

#[test]
fn a_deprecated_value_is_a_deprecated_variant() {
  let file = generate_parsed(
    &crate::Base::new(waive_query_root()),
    "enum Status {\n\
       ACTIVE\n\
       OLD @deprecated(reason: \"use ACTIVE\")\n\
     }\n",
  );
  let items = app_items(&file);
  let status = find_enum(items, "Status");
  let old = status
    .variants
    .iter()
    .find(|v| v.ident == "Old")
    .expect("Old variant");
  let dep = old
    .attrs
    .iter()
    .find(|a| a.path().is_ident("deprecated"))
    .expect("#[deprecated] attribute");
  assert!(dep.to_token_stream().to_string().contains("use ACTIVE"));
}

#[test]
fn routed_btree_collections_order_enums_directly_and_through_generics() {
  let file = generate_parsed(
    &crate::Base::new(CodegenOptions::new()),
    "scalar Ordered<K, V> @map @extern(lang: \"rust\", type: \"::std::collections::BTreeMap\")\n\
     scalar OrderedSet<T> @set @extern(lang: \"rust\", type: \"alloc::collections::BTreeSet\")\n\
     enum DirectColor { RED }\n\
     enum SetColor { GREEN }\n\
     enum ForwardedColor { BLUE }\n\
     enum PlainColor { BLACK }\n\
     type Holder<K> { m: Ordered<K, Int>! }\n\
     type Query {\n\
       a: Ordered<DirectColor, Int>!\n\
       b: OrderedSet<SetColor>!\n\
       c: Holder<ForwardedColor>!\n\
       d: PlainColor!\n\
     }\n",
  );
  let items = app_items(&file);
  for ordered_name in ["DirectColor", "SetColor", "ForwardedColor"] {
    let e = find_enum(items, ordered_name);
    let derives = derive_names(e);
    assert!(
      derives.iter().any(|d| d == "Ord") && derives.iter().any(|d| d == "PartialOrd"),
      "{ordered_name} must derive PartialOrd and Ord: {derives:?}"
    );
  }
  let plain = find_enum(items, "PlainColor");
  assert!(
    !derive_names(plain).iter().any(|d| d == "Ord"),
    "PlainColor should not derive Ord"
  );
}

#[test]
fn btree_keyed_parameter_defaults_order_enums_directly_and_transitively() {
  let file = generate_parsed(
    &crate::Base::new(waive_query_root()),
    "enum Direct { A }\n\
     enum Chained { B }\n\
     enum Unused { C }\n\
     type Ranked<K = Direct> where K: MapKey { keys: BTreeSet<K>! }\n\
     type DuoRank<A = Chained, K = A> where A: MapKey, K: MapKey { keys: BTreeSet<K>! }\n",
  );
  let items = app_items(&file);
  for name in ["Direct", "Chained"] {
    let e = find_enum(items, name);
    let derives = derive_names(e);
    assert!(
      derives.iter().any(|d| d == "Ord") && derives.iter().any(|d| d == "PartialOrd"),
      "{name} must derive PartialOrd and Ord: {derives:?}"
    );
  }
  let unused = find_enum(items, "Unused");
  assert!(
    !derive_names(unused).iter().any(|d| d == "Ord"),
    "Unused should not derive Ord"
  );
}

#[test]
fn long_chained_default_resolves_linearly_for_btree_ordering() {
  const N: usize = 500;
  let mut schema = String::from("enum Color { RED }\ntype Chain<T0 = Color");
  for i in 1..N {
    schema.push_str(&format!(", T{i} = T{}", i - 1));
  }
  schema.push_str("> where ");
  for i in 0..N {
    if i > 0 {
      schema.push_str(", ");
    }
    schema.push_str(&format!("T{i}: MapKey"));
  }
  schema.push_str(" {\n");
  for i in 0..N {
    schema.push_str(&format!("  s{i}: BTreeSet<T{i}>!\n"));
  }
  schema.push_str("}\n");

  let file = generate_parsed(&EnumsOnly(waive_query_root()), &schema);
  let color = find_enum(app_items(&file), "Color");
  let derives = derive_names(color);
  assert!(
    derives.iter().any(|d| d == "Ord") && derives.iter().any(|d| d == "PartialOrd"),
    "Color must derive PartialOrd and Ord: {derives:?}"
  );
}

#[test]
fn an_enum_is_ordered_for_every_run_of_the_program() {
  let analysis = analyze(&[(
    "schema.graphqlx",
    "enum Color implements MapKey { RED GREEN }\n\
     type Palette<K> where K: MapKey { by: BTreeMap<K, Int>! }\n\
     type Theme { p: Palette<Color!>! }\n",
  )]);
  let model = analysis.model();
  let def = |name: &str| {
    model
      .lookup(Namespace::Type, format!("^::app::{name}"))
      .unwrap_or_else(|| panic!("no type `{name}`"))
  };
  let mut skipped = Plan::new(&analysis);
  skipped.skip(def("Palette")).skip(def("Theme"));
  let mut left_out = Plan::new(&analysis);
  let by = model.def(def("Palette")).fields().into_iter().next();
  left_out.leave_out(by.expect("`Palette.by`"));
  let mut held = Plan::new(&analysis);
  held.hold_as(def("Palette"), HeldType::new(parse_quote!(crate::P)));
  for plan in [Plan::new(&analysis), skipped, left_out, held] {
    let (tables, reported) = begin_run(&analysis, &waive_query_root(), &plan);
    assert!(reported.is_empty(), "{reported:#?}");
    assert!(tables.ordered_enum(def("Color")));
  }
}

#[test]
fn an_enum_is_read_from_its_value_names() {
  let options = waive_query_root().with_display(true);
  let analysis = analyze(&[(
    "schema.graphqlx",
    "enum Color { RED old_red @deprecated }\n",
  )]);
  let output = generate_with(&crate::Base::new(options), &analysis);
  let file = output
    .file()
    .unwrap_or_else(|| panic!("expected file, got {:#?}", output.diagnostics()));
  let compact: String = file.split_whitespace().collect();
  for written in [
    "::core::fmt::DisplayforColor",
    "::core::str::FromStrforColor",
    "::core::convert::TryFrom<&'__vitrina::core::primitive::str>forColor",
    "fntry_from_str",
    "structParseColorError",
    "Self::OldRed=>\"old_red\"",
  ] {
    assert!(compact.contains(written), "{written}:\n{file}");
  }
}
