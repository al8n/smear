use quote::ToTokens;
use smear_compiler::graphqlx::{Def, DefId, Model, Namespace, schema};
use syn::{
  Fields, ImplItem, ImplItemFn, Item, ItemStruct, ReturnType, Type, Visibility, parse_quote,
};
use tokora::diagnostic::Diagnose;
use vitrina_codegen::{FieldIdent, FieldModel, ItemModel};

use crate::{
  CodegenOptions, Derives, DiagnosticKind, GenCx, Generator, ItemBody, Items, SerdeOptions,
  test_support::{analyze, analyze_with_base, generate, generate_with},
};

fn waive_query_root() -> CodegenOptions {
  CodegenOptions::new().with_waived([schema::MISSING_QUERY_ROOT_OPERATION_TYPE])
}

fn generate_parsed(text: &str, options: &CodegenOptions) -> syn::File {
  let analysis = analyze_with_base(&[("schema.graphqlx", text)], options);
  let output = generate(&analysis, options);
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

fn find_struct<'a>(items: &'a [Item], name: &str) -> &'a ItemStruct {
  items
    .iter()
    .find_map(|item| match item {
      Item::Struct(s) if s.ident == name => Some(s),
      _ => None,
    })
    .unwrap_or_else(|| panic!("struct `{name}` not found"))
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

fn def_id(model: &Model, canonical: &str) -> DefId {
  model
    .lookup(Namespace::Type, canonical)
    .unwrap_or_else(|| panic!("no type `{canonical}`"))
}

#[test]
fn a_struct_has_private_fields_in_member_order_with_its_extensions() {
  let file = generate_parsed(
    "type User { id: ID!  firstName: String }\n\
     extend type User { age: Int }\n",
    &waive_query_root(),
  );
  let user = find_struct(app_items(&file), "User");
  assert!(matches!(user.vis, Visibility::Public(_)));
  let Fields::Named(fields) = &user.fields else {
    panic!("expected named fields");
  };
  let names: Vec<_> = fields
    .named
    .iter()
    .map(|f| f.ident.as_ref().unwrap().to_string())
    .collect();
  assert_eq!(names, ["id", "first_name", "age"]);
  assert!(
    fields
      .named
      .iter()
      .all(|f| matches!(f.vis, Visibility::Inherited))
  );
}

#[test]
fn field_arguments_are_not_emitted() {
  let file = generate_parsed(
    "type Series { points(first: Int = 10): [Int] }\n",
    &waive_query_root(),
  );
  let items = app_items(&file);
  let series = find_struct(items, "Series");
  let Fields::Named(fields) = &series.fields else {
    panic!("expected named fields");
  };
  assert_eq!(fields.named.len(), 1);
  assert_eq!(fields.named[0].ident.as_ref().unwrap(), "points");
  let method = methods_of(items, "Series")
    .into_iter()
    .find(|f| f.sig.ident == "points")
    .expect("points getter");
  // Receiver `&self` alone; no `first` argument.
  assert_eq!(method.sig.inputs.len(), 1);
}

#[test]
fn root_operation_types_are_ordinary_structs() {
  let file = generate_parsed(
    "type Query { ok: Boolean! }\n\
     type Mutation { reset: Boolean! }\n\
     type Subscription { tick: Int! }\n",
    &CodegenOptions::new(),
  );
  let items = app_items(&file);
  for name in ["Query", "Mutation", "Subscription"] {
    let item = find_struct(items, name);
    assert!(matches!(item.vis, Visibility::Public(_)), "{name}");
  }
}

#[test]
fn every_planned_family_is_emitted_and_every_dropped_one_skipped() {
  let file = generate_parsed(
    "use ^::codegen::rust\n\
     type Sample {\n\
       name: String!\n\
       set_name: String!\n\
       active: Boolean!\n\
       tags: [String!]! @rust(item: \"tag\")\n\
       items: [Int!]!\n\
       items_len: Int!\n\
     }\n",
    &waive_query_root(),
  );
  let items = app_items(&file);
  let names: Vec<_> = methods_of(items, "Sample")
    .into_iter()
    .map(|f| f.sig.ident.to_string())
    .collect();

  // `set_name` getter exists; `name`'s `set` was dropped and skipped cleanly.
  assert_eq!(names.iter().filter(|n| n.as_str() == "set_name").count(), 1);
  // `items_len` getter exists; `items`' `len` row was dropped and skipped cleanly.
  assert_eq!(
    names.iter().filter(|n| n.as_str() == "items_len").count(),
    1
  );
  // Bool families emitted on `active`.
  for method in ["toggle_active", "set_active_if", "with_active_if"] {
    assert!(names.contains(&String::from(method)), "{method}: {names:?}");
  }
  // Vec rows emitted on `tags` with singular `tag`, plus `with_tags`.
  for method in [
    "push_tag",
    "with_tag",
    "with_tags",
    "tags_len",
    "tag_at",
    "contains_tag",
    "tags_iter",
  ] {
    assert!(names.contains(&String::from(method)), "{method}: {names:?}");
  }
}

#[test]
fn implements_entries_go_by_kind() {
  // `MapKey` on an object and on an input object is `unsupported` at the entry.
  let bad = analyze(&[(
    "schema.graphqlx",
    "type C implements MapKey { x: Int }\n\
     input D implements MapKey { x: Int }\n",
  )]);
  let output = generate(&bad, &waive_query_root());
  assert!(output.file().is_none());
  let model = bad.model();
  for owner in ["^::app::C", "^::app::D"] {
    let entry_loc = model
      .type_expr(model.def(def_id(model, owner)).implements()[0])
      .location();
    assert!(
      output
        .diagnostics()
        .iter()
        .any(|d| d.code() == DiagnosticKind::Unsupported.code() && d.primary() == entry_loc),
      "expected unsupported at implements entry of {owner}: {:#?}",
      output.diagnostics()
    );
  }

  // `MapKey` on an enum or a scalar emits nothing and succeeds.
  let good = analyze(&[(
    "schema.graphqlx",
    "scalar Key implements MapKey @extern(lang: \"rust\", type: \"u64\")\n\
     enum Color implements MapKey { RED }\n",
  )]);
  let output = generate(&good, &waive_query_root());
  assert!(
    output.diagnostics().is_empty(),
    "{:#?}",
    output.diagnostics()
  );
  assert!(output.file().is_some());
}

#[test]
fn a_deprecated_field_is_deprecated_with_its_methods() {
  let file = generate_parsed(
    "type Item { old: Int @deprecated(reason: \"use new_field\") }\n",
    &waive_query_root(),
  );
  let items = app_items(&file);
  let item = find_struct(items, "Item");
  let Fields::Named(fields) = &item.fields else {
    panic!("expected named fields");
  };
  let field_dep = fields.named[0]
    .attrs
    .iter()
    .find(|a| a.path().is_ident("deprecated"))
    .expect("field #[deprecated]");
  assert!(
    field_dep
      .to_token_stream()
      .to_string()
      .contains("use new_field")
  );

  let getter = methods_of(items, "Item")
    .into_iter()
    .find(|f| f.sig.ident == "old")
    .expect("getter `old`");
  assert!(
    getter.attrs.iter().any(|a| a.path().is_ident("deprecated")),
    "getter must carry #[deprecated]"
  );
}

#[test]
fn a_nullable_list_is_option_shaped() {
  let file = generate_parsed("type Post { tags: [String] }\n", &waive_query_root());
  let items = app_items(&file);
  let post = find_struct(items, "Post");
  let Fields::Named(fields) = &post.fields else {
    panic!("expected named fields");
  };
  let field_ty = fields.named[0].ty.to_token_stream().to_string();
  let expected_field: Type = parse_quote!(
    ::core::option::Option<::std::vec::Vec<::core::option::Option<::packvec::Utf8Bytes>>>
  );
  assert_eq!(field_ty, expected_field.to_token_stream().to_string());

  let methods = methods_of(items, "Post");
  let getter = methods
    .iter()
    .find(|f| f.sig.ident == "tags")
    .expect("tags getter");
  let ret = getter.sig.output.to_token_stream().to_string();
  let expected_ret: ReturnType =
    parse_quote!(-> ::core::option::Option<&[::core::option::Option<::packvec::Utf8Bytes>]>);
  assert_eq!(ret, expected_ret.to_token_stream().to_string());
  let setter = methods
    .iter()
    .find(|f| f.sig.ident == "set_tags")
    .expect("set_tags");
  let expected_vec: Type =
    parse_quote!(::std::vec::Vec<::core::option::Option<::packvec::Utf8Bytes>>);
  let sig = setter.sig.to_token_stream().to_string();
  assert!(
    sig.contains(&expected_vec.to_token_stream().to_string()),
    "{sig}"
  );
  // Nullable list has no `push` row.
  assert!(!methods.iter().any(|f| f.sig.ident == "tags_push"));
}

#[test]
fn routed_packvec_keys_and_whole_position_collections_carry_mutable_key_allow() {
  let file = generate_parsed(
    "scalar IdKey implements MapKey @extern(lang: \"rust\", type: \"::packvec::Utf8Bytes\")\n\
     type RoutedKey { s: HashSet<IdKey>! }\n\
     type WholeRoute {\n\
       s: HashSet<String>! @repr(lang: \"rust\", type: \"::std::collections::HashSet<::packvec::Utf8Bytes>\")\n\
     }\n\
     type PlainInt { s: HashSet<Int>! }\n",
    &waive_query_root(),
  );
  let items = app_items(&file);
  for name in ["RoutedKey", "WholeRoute"] {
    let s = find_struct(items, name);
    let has_allow = s.attrs.iter().any(|attr| {
      attr
        .to_token_stream()
        .to_string()
        .contains("mutable_key_type")
    });
    assert!(
      has_allow,
      "{name} must carry #[allow(clippy::mutable_key_type)]: {:?}",
      s.attrs
    );
  }
  let plain = find_struct(items, "PlainInt");
  let plain_allow = plain.attrs.iter().any(|attr| {
    attr
      .to_token_stream()
      .to_string()
      .contains("mutable_key_type")
  });
  assert!(
    !plain_allow,
    "PlainInt must not carry #[allow(clippy::mutable_key_type)]"
  );
}

#[test]
fn the_serde_attribute_stands_on_presence_fields_alone() {
  let schema = "use ^::codegen::rust\n\
     input I @rust(presence: true) { id: ID!  a: Int  b: String  c: Int = 1 }\n\
     input Plain { a: Int }\n";
  // The fields that carry a `serde` attribute, each with it, and the whole text.
  let generated = |options: CodegenOptions| {
    let file = generate_parsed(schema, &options);
    let items = app_items(&file);
    let mut found = Vec::new();
    for owner in ["I", "Plain"] {
      for field in &find_struct(items, owner).fields {
        for attr in &field.attrs {
          if attr.path().is_ident("serde") {
            let name = field.ident.as_ref().expect("a named field");
            found.push(format!(
              "{owner}.{name} {}",
              attr.to_token_stream().to_string().replace(' ', "")
            ));
          }
        }
      }
    }
    (found, file.to_token_stream().to_string())
  };
  let derived = |path: syn::Path| {
    waive_query_root().with_derives(Derives::new().with_structs([parse_quote!(Debug), path]))
  };

  for path in [
    parse_quote!(::serde::Serialize),
    parse_quote!(serde_derive::Deserialize),
    parse_quote!(crate::serde::Serialize),
    parse_quote!(Serialize),
  ] {
    let (found, _) = generated(derived(path));
    assert_eq!(
      found,
      [
        r#"I.a #[serde(default,skip_serializing_if="::vitrina::Presence::is_absent")]"#,
        r#"I.b #[serde(default,skip_serializing_if="::vitrina::Presence::is_absent")]"#,
      ]
    );
  }

  let (found, text) = generated(waive_query_root());
  assert!(found.is_empty(), "{found:?}");
  assert!(!text.contains("serde"), "{text}");

  let (found, _) = generated(derived(parse_quote!(::rkyv::Serialize)));
  assert!(found.is_empty(), "{found:?}");

  let (found, _) = generated(
    derived(parse_quote!(::serde::Serialize)).with_vitrina(parse_quote!(crate::rt::vitrina)),
  );
  assert_eq!(
    found,
    [
      r#"I.a #[serde(default,skip_serializing_if="crate::rt::vitrina::Presence::is_absent")]"#,
      r#"I.b #[serde(default,skip_serializing_if="crate::rt::vitrina::Presence::is_absent")]"#,
    ]
  );
}

#[test]
fn renamed_serde_path_preserves_presence_attributes() {
  let schema = "use ^::codegen::rust\n\
     input Patch { value: Int @rust(presence: true) }\n";
  let run = |serde: SerdeOptions| -> String {
    let options = waive_query_root().with_serde(Some(serde));
    generate_parsed(schema, &options)
      .to_token_stream()
      .to_string()
      .replace(' ', "")
  };

  let renamed = run(SerdeOptions::new().with_path(parse_quote!(::wire)));
  assert!(renamed.contains("::wire::Serialize"), "{renamed}");
  assert!(renamed.contains("::wire::Deserialize"), "{renamed}");
  assert!(
    renamed.contains(r#"#[serde(default,skip_serializing_if="::vitrina::Presence::is_absent")]"#),
    "{renamed}"
  );

  let serialize_only = run(
    SerdeOptions::new()
      .with_path(parse_quote!(::wire))
      .with_deserialize(false),
  );
  assert!(
    serialize_only
      .contains(r#"#[serde(default,skip_serializing_if="::vitrina::Presence::is_absent")]"#),
    "{serialize_only}"
  );

  let disabled = run(
    SerdeOptions::new()
      .with_path(parse_quote!(::wire))
      .with_serialize(false)
      .with_deserialize(false),
  );
  assert!(!disabled.contains("Presence::is_absent"), "{disabled}");
}

/// Each `default_*` function of `name`, and whether it is `const`, and each associated constant.
fn defaults_of(items: &[Item], name: &str) -> (Vec<(String, bool)>, Vec<String>) {
  let functions = methods_of(items, name)
    .iter()
    .filter(|function| function.sig.ident.to_string().starts_with("default_"))
    .map(|function| {
      (
        function.sig.ident.to_string(),
        function.sig.constness.is_some(),
      )
    })
    .collect();
  let constants = items
    .iter()
    .filter_map(|item| match item {
      Item::Impl(imp)
        if imp.trait_.is_none() && imp.self_ty.to_token_stream().to_string() == name =>
      {
        Some(&imp.items)
      }
      _ => None,
    })
    .flatten()
    .filter_map(|item| match item {
      ImplItem::Const(constant) => Some(constant.ident.to_string()),
      _ => None,
    })
    .collect();
  (functions, constants)
}

/// The file of `text` under `options`, parsed, and the messages of the `method-dropped`s.
fn dropped(text: &str, options: &CodegenOptions) -> (syn::File, Vec<String>) {
  let analysis = analyze_with_base(&[("schema.graphqlx", text)], options);
  let output = generate(&analysis, options);
  let messages = output
    .diagnostics()
    .iter()
    .filter(|report| report.code() == DiagnosticKind::MethodDropped.code())
    .map(ToString::to_string)
    .collect();
  let file = output
    .file()
    .unwrap_or_else(|| panic!("expected file, got {:#?}", output.diagnostics()));
  (
    syn::parse_file(file).expect("generated Rust parses"),
    messages,
  )
}

#[test]
fn each_default_has_a_function() {
  let options = waive_query_root().with_schema_defaults(true);
  let file = generate_parsed(
    "use ^::codegen::rust\n\
     enum Color { RED GREEN }\n\
     input Opts {\n\
       limit: Int! = 10\n\
       color: Color! = RED\n\
       tags: [String!]! = [\"a\"]\n\
       s: String! = \"hi\"\n\
       d: Int = 5 @rust(default: \"Some(7i32)\")\n\
       x: Int\n\
     }\n\
     input Query { opts: Opts! = {}  after: String }\n",
    &options,
  );
  let items = app_items(&file);
  let named = |names: &[(&str, bool)]| -> Vec<(String, bool)> {
    names
      .iter()
      .map(|&(name, is_const)| (name.to_owned(), is_const))
      .collect()
  };
  let (functions, constants) = defaults_of(items, "Opts");
  assert_eq!(
    functions,
    named(&[
      ("default_limit", true),
      ("default_color", true),
      ("default_tags", false),
      ("default_s", true),
      ("default_d", false),
    ])
  );
  assert_eq!(constants, ["DEFAULT_LIMIT", "DEFAULT_COLOR", "DEFAULT_S"]);
  // A constant of a packvec handle alone carries the allow its type asks for.
  let allowed: Vec<String> = items
    .iter()
    .filter_map(|item| match item {
      Item::Impl(imp) => Some(&imp.items),
      _ => None,
    })
    .flatten()
    .filter_map(|item| match item {
      ImplItem::Const(constant)
        if constant.attrs.iter().any(|attr| {
          attr
            .to_token_stream()
            .to_string()
            .contains("declare_interior_mutable_const")
        }) =>
      {
        Some(constant.ident.to_string())
      }
      _ => None,
    })
    .collect();
  assert_eq!(allowed, ["DEFAULT_S"]);
  let (functions, constants) = defaults_of(items, "Query");
  assert_eq!(functions, named(&[("default_opts", false)]));
  assert!(constants.is_empty(), "{constants:?}");
}

#[test]
fn a_default_names_meet() {
  let options = waive_query_root().with_schema_defaults(true);

  // The getter of the field `default_limit` is claimed first.
  let (file, messages) = dropped(
    "input O { limit: Int! = 1  default_limit: Int }\n",
    &options,
  );
  let [message] = messages.as_slice() else {
    panic!("not one: {messages:#?}");
  };
  assert!(message.contains("`default_limit`"), "{message}");
  let (_, constants) = defaults_of(app_items(&file), "O");
  assert_eq!(constants, ["DEFAULT_LIMIT"]);

  // `a` and `A` make two functions and one constant.
  let (file, messages) = dropped(
    "use ^::codegen::rust\ninput O { a: Int! = 1  b: Int! = 2 @rust(name: \"A\") }\n",
    &options,
  );
  let [message] = messages.as_slice() else {
    panic!("not one: {messages:#?}");
  };
  assert!(message.contains("`DEFAULT_A`"), "{message}");
  let (functions, constants) = defaults_of(app_items(&file), "O");
  assert_eq!(functions.len(), 2, "{functions:?}");
  assert_eq!(constants, ["DEFAULT_A"]);
}

#[test]
fn a_constant_meets_a_getter() {
  let options = waive_query_root().with_schema_defaults(true);
  let (file, messages) = dropped(
    "use ^::codegen::rust\ninput O { a: Int! = 1  x: Int @rust(name: \"DEFAULT_A\") }\n",
    &options,
  );
  let [message] = messages.as_slice() else {
    panic!("not one: {messages:#?}");
  };
  assert!(message.contains("`DEFAULT_A`"), "{message}");
  let items = app_items(&file);
  let (_, constants) = defaults_of(items, "O");
  assert!(constants.is_empty(), "{constants:?}");
  assert!(
    methods_of(items, "O")
      .iter()
      .any(|function| function.sig.ident == "DEFAULT_A")
  );
}

#[test]
fn a_derived_default_is_not_written_twice() {
  let derives = Derives::new().with_structs([
    parse_quote!(Debug),
    parse_quote!(Clone),
    parse_quote!(Default),
  ]);
  let options = waive_query_root()
    .with_default_impls(true)
    .with_derives(derives);
  let file = generate_parsed("type T { a: Int }\n", &options);
  let written = app_items(&file).iter().any(|item| match item {
    Item::Impl(imp) => imp.trait_.as_ref().is_some_and(|(path, ..)| {
      path
        .segments
        .last()
        .is_some_and(|segment| segment.ident == "Default")
    }),
    _ => false,
  });
  assert!(!written);
  let derived = find_struct(app_items(&file), "T")
    .attrs
    .iter()
    .any(|attr| attr.to_token_stream().to_string().contains("Default"));
  assert!(derived);
}

/// A generator that adds to each struct a field that nothing starts.
struct AddsAField(CodegenOptions);

impl Generator for AddsAField {
  type Options = CodegenOptions;

  fn options(&self) -> &CodegenOptions {
    &self.0
  }

  fn object(&self, cx: &mut GenCx<'_, '_>, def: Def<'_>) -> Items {
    let mut items = cx.default_object(self, def);
    for item in items.iter_mut() {
      if let ItemBody::Model(ItemModel::Struct(model)) = item.body_mut() {
        let name = FieldIdent::Named(parse_quote!(added));
        model.push_field(FieldModel::new(name, parse_quote!(u8)));
      }
    }
    items
  }
}

#[test]
fn a_hook_that_adds_a_parameter_is_told() {
  let options = waive_query_root().with_default_impls(true);
  let analysis = analyze_with_base(&[("schema.graphqlx", "type T { a: Int }\n")], &options);
  let output = generate_with(&AddsAField(options), &analysis);
  assert!(output.file().is_none());
  assert!(
    output.diagnostics().iter().any(|report| {
      report.code() == DiagnosticKind::ModelError.code()
        && report.to_string().contains("vitrina refused")
    }),
    "{:#?}",
    output.diagnostics()
  );
}
