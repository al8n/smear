use quote::ToTokens;
use smear_compiler::graphqlx::{
  Layout, Limits, Options, Package, SourceFile, Tier, analyze as analyze_packages, schema,
};
use syn::{Item, Type};

use crate::{CodegenOptions, test_support::generate};

/// The modules of the schema below.
const APP: &[&str] = &["app"];
const GEO: &[&str] = &["app", "geo"];
const SHOP: &[&str] = &["app", "shop"];

/// The items of the module `path` leads to under `items`.
fn module<'f>(items: &'f [Item], path: &[&str]) -> &'f [Item] {
  let Some((name, rest)) = path.split_first() else {
    return items;
  };
  let inner = items
    .iter()
    .find_map(|item| match item {
      Item::Mod(module) if module.ident == name => module.content.as_ref(),
      _ => None,
    })
    .unwrap_or_else(|| panic!("no module `{name}`"));
  module(&inner.1, rest)
}

/// The type of the field `name` of the struct `owner` among `items`, without spaces.
fn field_type(items: &[Item], owner: &str, name: &str) -> String {
  items
    .iter()
    .find_map(|item| match item {
      Item::Struct(item) if item.ident == owner => Some(&item.fields),
      _ => None,
    })
    .unwrap_or_else(|| panic!("no struct `{owner}`"))
    .iter()
    .find(|field| field.ident.as_ref().is_some_and(|ident| ident == name))
    .map(|field| compact(&field.ty))
    .unwrap_or_else(|| panic!("no field `{owner}.{name}`"))
}

/// `tokens`' text without spaces.
fn compact(tokens: &impl ToTokens) -> String {
  tokens.to_token_stream().to_string().replace(' ', "")
}

/// `text`, a type, as [`compact`] writes it.
fn spelled(text: &str) -> String {
  let ty: Type = syn::parse_str(text).expect("a type");
  compact(&ty)
}

#[test]
fn a_type_is_spelled_for_the_module_it_stands_in() {
  let root: Package<&str> = Package::new("app", Layout::Directory, Tier::Std).with_files([
    SourceFile::new(
      "geo/types.graphqlx",
      "enum Color { RED }\n\
       input Pin<T> { val: T }\n\
       input Own { pin: Pin<Color> = {} }\n",
    ),
    SourceFile::new(
      "shop/types.graphqlx",
      "input Wrap<T> { inner: T }\n\
       input Stop {\n\
         field: ^::app::geo::Pin<Int>\n\
         argument: Wrap<^::app::geo::Pin<Int>>\n\
         literal: ^::app::geo::Pin<^::app::geo::Color> = {}\n\
       }\n",
    ),
    SourceFile::new(
      "schema.graphqlx",
      "input Root {\n\
         argument: shop::Wrap<geo::Pin<Int>>\n\
         literal: geo::Pin<geo::Color> = {}\n\
       }\n",
    ),
  ]);
  let analysis = analyze_packages(&root, &[], &Limits::new(), &Options::new());
  let options = CodegenOptions::new().with_waived([schema::MISSING_QUERY_ROOT_OPERATION_TYPE]);
  let output = generate(&analysis, &options);
  let file = output
    .file()
    .unwrap_or_else(|| panic!("no file: {:#?}", output.diagnostics()));
  let file = syn::parse_file(file).expect("the file parses");

  for (path, owner, name, expected) in [
    (
      SHOP,
      "Stop",
      "field",
      "::core::option::Option<super::super::app::geo::Pin<::core::option::Option<::core::primitive::i32>>>",
    ),
    (
      SHOP,
      "Stop",
      "argument",
      "::core::option::Option<super::super::app::shop::Wrap<::core::option::Option<\
       super::super::app::geo::Pin<::core::option::Option<::core::primitive::i32>>>>>",
    ),
    (
      APP,
      "Root",
      "argument",
      "::core::option::Option<super::app::shop::Wrap<::core::option::Option<\
       super::app::geo::Pin<::core::option::Option<::core::primitive::i32>>>>>",
    ),
  ] {
    assert_eq!(
      field_type(module(&file.items, path), owner, name),
      spelled(expected),
      "{path:?} {owner}.{name}"
    );
  }

  // The same literal, at the same type, in three modules.
  for (path, owner, climb) in [
    (GEO, "Own", "super::super"),
    (SHOP, "Stop", "super::super"),
    (APP, "Root", "super"),
  ] {
    let text: String = module(&file.items, path)
      .iter()
      .filter(|item| {
        matches!(item, Item::Impl(item) if item.trait_.is_none() && compact(&item.self_ty) == owner)
      })
      .map(compact)
      .collect();
    let expected =
      format!("{climb}::app::geo::Pin::<::core::option::Option<{climb}::app::geo::Color>>::new(");
    assert!(text.contains(&expected), "{path:?} {owner}: {text}");
    // One `super` more or less leads to no module.
    assert_eq!(
      text.contains("super::super::"),
      climb == "super::super",
      "{path:?} {owner}: {text}"
    );
    assert!(
      !text.contains("super::super::super::"),
      "{path:?} {owner}: {text}"
    );
  }
}
