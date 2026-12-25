use quote::ToTokens;
use smear_compiler::graphqlx::{Def, Namespace, TypeExpr, schema};
use syn::{Attribute, Fields, Item, parse_quote};
use tokora::diagnostic::Diagnose;
use vitrina_codegen::VariantModel;

use crate::{
  ArgumentOptions, CodegenOptions, Derives, DiagnosticKind, ExternPackage, GenCx, Generator, Plan,
  SerdeOptions,
  test_support::{analyze_with_base, generate, generate_with, run_with},
};

/// The options that waive the query root a library has not, with the switch `serde`.
fn switched(serde: SerdeOptions) -> CodegenOptions {
  CodegenOptions::new()
    .with_waived([schema::MISSING_QUERY_ROOT_OPERATION_TYPE])
    .with_serde(Some(serde))
}

fn plain() -> CodegenOptions {
  switched(SerdeOptions::new())
}

/// `tokens` with no space.
fn tight(tokens: &impl ToTokens) -> String {
  tokens.to_token_stream().to_string().replace(' ', "")
}

/// The items of the file generated for `text` under `options`, those of each module among them.
fn items(text: &str, options: &CodegenOptions) -> Vec<Item> {
  let text = format!("use ^::codegen::rust\n{text}");
  let analysis = analyze_with_base(&[("schema.graphqlx", &text)], options);
  let output = generate(&analysis, options);
  let file = output
    .file()
    .unwrap_or_else(|| panic!("no file: {:#?}", output.diagnostics()));
  flatten(syn::parse_file(file).expect("the output parses").items)
}

fn flatten(items: Vec<Item>) -> Vec<Item> {
  let mut out = Vec::new();
  for item in items {
    match item {
      Item::Mod(module) => {
        if let Some((_, items)) = module.content {
          out.extend(flatten(items));
        }
      }
      item => out.push(item),
    }
  }
  out
}

/// The attributes of serde among `attrs`, and the derives of a list, each with no space.
fn serde(attrs: &[Attribute]) -> Vec<String> {
  attrs
    .iter()
    .filter(|attr| attr.path().is_ident("serde"))
    .map(tight)
    .collect()
}

fn derives(attrs: &[Attribute]) -> String {
  attrs
    .iter()
    .filter(|attr| attr.path().is_ident("derive"))
    .map(tight)
    .collect()
}

/// The attributes and the derives of the struct or enum `name`.
fn item(items: &[Item], name: &str) -> (Vec<String>, String) {
  items
    .iter()
    .find_map(|item| match item {
      Item::Struct(item) if item.ident == name => Some((serde(&item.attrs), derives(&item.attrs))),
      Item::Enum(item) if item.ident == name => Some((serde(&item.attrs), derives(&item.attrs))),
      _ => None,
    })
    .unwrap_or_else(|| panic!("no item `{name}`"))
}

/// The attributes of serde of the field or variant `member` of the item `name`.
fn part(items: &[Item], name: &str, member: &str) -> Vec<String> {
  items
    .iter()
    .find_map(|item| match item {
      Item::Struct(item) if item.ident == name => match &item.fields {
        Fields::Named(fields) => fields
          .named
          .iter()
          .find(|field| field.ident.as_ref().is_some_and(|ident| ident == member))
          .map(|field| serde(&field.attrs)),
        _ => None,
      },
      Item::Enum(item) if item.ident == name => item
        .variants
        .iter()
        .find(|variant| variant.ident == member)
        .map(|variant| serde(&variant.attrs)),
      _ => None,
    })
    .unwrap_or_else(|| panic!("no `{name}.{member}`"))
}

#[test]
fn each_name_is_the_schemas() {
  let items = items(
    "type T { userID: ID!  name: String }\n\
     enum E { IN_PROGRESS }\n\
     input P @oneOf { byName: String }\n",
    &plain(),
  );
  assert_eq!(
    part(&items, "T", "user_id"),
    ["#[serde(rename=\"userID\")]"]
  );
  assert!(part(&items, "T", "name").is_empty());
  assert_eq!(
    part(&items, "E", "InProgress"),
    ["#[serde(rename=\"IN_PROGRESS\")]"]
  );
  assert_eq!(part(&items, "P", "ByName"), ["#[serde(rename=\"byName\")]"]);
}

#[test]
fn a_missing_field_reads_as_its_default() {
  let text = "input O { limit: Int! = 10  after: String  d: Int @rust(default: \"Some(7i32)\") }\n";
  for (options, limit, d) in [
    (
      plain().with_schema_defaults(true),
      "default_limit",
      "default_d",
    ),
    (plain(), "__default_limit", "__default_d"),
  ] {
    let items = items(text, &options);
    assert_eq!(
      part(&items, "O", "limit"),
      [format!("#[serde(default=\"super::app::O::{limit}\")]")]
    );
    assert_eq!(
      part(&items, "O", "d"),
      [format!("#[serde(default=\"super::app::O::{d}\")]")]
    );
    assert!(part(&items, "O", "after").is_empty());
  }
}

#[test]
fn a_default_whose_name_is_taken_is_kept() {
  let items = items(
    "input O { limit: Int = 10  default_limit: Int }\n",
    &plain().with_schema_defaults(true),
  );
  assert_eq!(
    part(&items, "O", "limit"),
    ["#[serde(default=\"super::app::O::__default_limit\")]"]
  );
}

#[test]
fn an_objects_default_is_not_serdes() {
  let items = items(
    "type T { limit: Int! @rust(default: \"10i32\")  after: Int @rust(default: \"Some(1i32)\") }\n",
    &plain(),
  );
  assert!(part(&items, "T", "limit").is_empty());
  assert!(part(&items, "T", "after").is_empty());
}

#[test]
fn another_serializers_derive_does_not_hide_the_switch() {
  let derives_ =
    Derives::new().with_structs([parse_quote!(Debug), parse_quote!(::rkyv::Serialize)]);
  let items = items(
    "type T<V> { userID: V! }\n",
    &plain().with_derives(derives_),
  );
  let (attrs, derived) = item(&items, "T");
  assert!(derived.contains("::rkyv::Serialize"), "{derived}");
  assert!(derived.contains("::serde::Serialize"), "{derived}");
  assert!(derived.contains("::serde::Deserialize"), "{derived}");
  assert!(!attrs.is_empty());
  assert_eq!(
    part(&items, "T", "user_id"),
    ["#[serde(rename=\"userID\")]"]
  );
}

#[test]
fn a_default_without_an_expression_is_not_lost() {
  let items = items(
    "input Range<T = Int> { max: T = 10  min: T }\n\
     input I<T = Int> { l: [T] = [1] @rust(default: \"::core::option::Option::None\") }\n",
    &plain(),
  );
  let with = ["#[serde(deserialize_with=\"::serde::Deserialize::deserialize\")]"];
  assert_eq!(part(&items, "Range", "max"), with);
  assert!(part(&items, "Range", "min").is_empty());
  assert_eq!(part(&items, "I", "l"), with);
}

/// The bound of `deserialize` on a parameter `of`, with the key traits `keys`.
fn de(of: &str, keys: &str) -> String {
  format!("{of}:::serde::Deserialize<'de>{keys}")
}

const HASHED: &str = "+::core::cmp::Eq+::core::hash::Hash";
const ORDERED: &str = "+::core::cmp::Ord";

/// The predicates of the `deserialize` bound of the item `name`.
fn bound(items: &[Item], name: &str) -> String {
  let (attrs, _) = item(items, name);
  let attr = attrs
    .iter()
    .find(|attr| attr.starts_with("#[serde(bound("))
    .unwrap_or_else(|| panic!("no bound on `{name}`: {attrs:?}"));
  let (_, after) = attr.split_once("deserialize=\"").expect("a half");
  after.split_once('"').expect("a string").0.to_owned()
}

#[test]
fn the_bounds_are_the_parameters_own() {
  let both = |of: &str| [de(of, ""), de(&format!("{of}::NonNull"), "")].join(",");
  let keyed = |of: &str, keys: &str| [de(of, keys), de(&format!("{of}::NonNull"), keys)].join(",");
  let rows: Vec<(&str, &str, String)> = vec![
    ("type P<T> { a: T }", "P", de("T", "")),
    ("type P<T> { a: T!  b: T }", "P", both("T")),
    (
      "type P<T> { a: T!  b: T }\ntype S<U> { p: P<U> }",
      "S",
      both("U"),
    ),
    (
      "type I<K, V> where K: MapKey { m: HashMap<K, V>!  k: K }",
      "I",
      format!("{},{}", keyed("K", HASHED), de("V", "")),
    ),
    (
      "type I<K, V> where K: MapKey { m: HashMap<K, V>!  k: K }\n\
       type J<K> where K: MapKey { i: I<K, Int>! }",
      "J",
      keyed("K", HASHED),
    ),
    (
      "type B<K> where K: MapKey { s: BTreeSet<K>!  k: K }",
      "B",
      keyed("K", ORDERED),
    ),
    (
      "type R<T> { v: T!  w: T  children: [R<T>!]! }",
      "R",
      both("T"),
    ),
    ("type N<T> { id: ID! }", "N", de("T", "")),
    (
      "scalar M<K, V> @extern(lang: \"rust\", type: \"::std::collections::HashMap\")\n\
       type X<K> { m: M<K, Int>! }",
      "X",
      de("K", HASHED),
    ),
    (
      "scalar M<K, V> @extern(lang: \"rust\", type: \"::std::collections::BTreeMap\")\n\
       type X<K> { m: M<K, Int>!  k: K! }",
      "X",
      keyed("K", ORDERED),
    ),
  ];
  for (text, name, expected) in rows {
    let items = items(&format!("{text}\n"), &plain());
    assert_eq!(bound(&items, name), expected, "{text}");
  }
}

#[test]
fn a_key_that_no_run_writes_is_not_asked() {
  let options = plain();
  let text = "use ^::codegen::rust\ntype L<K> where K: MapKey { s: BTreeSet<K>!  k: K }\n";
  let analysis = analyze_with_base(&[("schema.graphqlx", text)], &options);
  let model = analysis.model();
  let def = model.lookup(Namespace::Type, "^::app::L").expect("`L`");
  let left = model
    .def(def)
    .fields()
    .into_iter()
    .find(|&field| model.member(field).name() == "s")
    .expect("`L.s`");
  let mut plan = Plan::new(&analysis);
  plan.leave_out(left);
  let generator = crate::Base::new(options);
  let output = run_with(&generator, plan, &[], &analysis);
  let file = output
    .file()
    .unwrap_or_else(|| panic!("no file: {:#?}", output.diagnostics()));
  let items = flatten(syn::parse_file(file).expect("the output parses").items);
  assert_eq!(bound(&items, "L"), de("K", ""));
}

#[test]
fn a_tree_that_others_name_bounds_the_plain_parameter_alone() {
  let options =
    plain().with_extern_packages([ExternPackage::new("app", parse_quote!(::app_items))]);
  let items = items(
    "type C<T> { a: T! }\ntype H<K> where K: MapKey { m: HashMap<K, Int>! }\n",
    &options,
  );
  assert_eq!(bound(&items, "C"), de("T", ""));
  assert_eq!(bound(&items, "H"), de("K", HASHED));
}

#[test]
fn two_members_of_one_name_are_refused_at_the_later() {
  let text = "use ^::codegen::rust\n\
    mod geo { type Pin { a: Int } }\n\
    mod shop { use ^::codegen::rust\n\
      type Pin @rust(name: \"ShopPin\") { a: Int } }\n\
    union Spot = geo::Pin | shop::Pin\n";
  let options = plain();
  let analysis = analyze_with_base(&[("schema.graphqlx", text)], &options);
  let output = generate(&analysis, &options);
  assert!(output.file().is_none());
  let [report] = output.diagnostics().iter().collect::<Vec<_>>()[..] else {
    panic!("not one report: {:#?}", output.diagnostics());
  };
  assert_eq!(report.code(), DiagnosticKind::Unsupported.code());
  assert_eq!(
    report.primary().span().map(|span| span.start()),
    text.rfind("shop::Pin")
  );

  let off = options.with_serde(None);
  let analysis = analyze_with_base(&[("schema.graphqlx", text)], &off);
  let output = generate(&analysis, &off);
  assert!(output.file().is_some(), "{:#?}", output.diagnostics());
}

#[test]
fn a_union_is_tagged_by_its_types_names() {
  let items = items(
    "type User { a: Int }\ntype user_row { a: Int }\nunion U = User | user_row\n",
    &plain(),
  );
  let (attrs, _) = item(&items, "U");
  assert_eq!(attrs, ["#[serde(tag=\"__typename\")]"]);
  assert!(part(&items, "U", "User").is_empty());
  assert_eq!(
    part(&items, "U", "UserRow"),
    ["#[serde(rename=\"user_row\")]"]
  );
}

#[test]
fn an_instances_enum_has_no_bound_of_its_interface() {
  let text = "interface Edge<T> { node: T! }\ntype User { id: ID! }\n\
              type UserEdge implements Edge<User> { node: User! }\n";
  let tag = "#[serde(tag=\"__typename\")]";
  let elsewhere = SerdeOptions::new().with_path(parse_quote!(crate::serde));
  for (options, expected) in [
    (plain(), &[tag][..]),
    (
      switched(elsewhere),
      &["#[serde(crate=\"crate::serde\")]", tag],
    ),
  ] {
    let (attrs, _) = item(&items(text, &options), "EdgeUserValue");
    assert_eq!(attrs, expected);
  }
}

#[test]
fn a_member_with_no_map_is_refused() {
  for text in [
    "union E<A> = A\n",
    "type Page<T> { a: T }\ntype User { a: Int }\ntype Repo { a: Int }\n\
     union U = Page<User> | Repo\n",
    "scalar S\nunion U = S\n",
    "interface N { a: Int }\ntype T implements N { a: Int }\nunion U = N | T\n",
  ] {
    let source = format!("use ^::codegen::rust\n{text}");
    let options = plain();
    let analysis = analyze_with_base(&[("schema.graphqlx", &source)], &options);
    let output = generate(&analysis, &options);
    assert!(output.file().is_none(), "{text}");
    assert!(
      output
        .diagnostics()
        .iter()
        .any(|report| report.code() == DiagnosticKind::Unsupported.code()),
      "{text}: {:#?}",
      output.diagnostics()
    );
    let off = options.with_serde(None);
    let analysis = analyze_with_base(&[("schema.graphqlx", &source)], &off);
    let output = generate(&analysis, &off);
    assert!(
      !output
        .diagnostics()
        .iter()
        .any(|report| report.to_string().contains("__typename")),
      "{text}: {:#?}",
      output.diagnostics()
    );
  }
}

/// Each report of `text` under the switch, all `unsupported`: where it starts, and its message.
fn unwritten(text: &str) -> Vec<(usize, String)> {
  let options = plain();
  let analysis = analyze_with_base(&[("schema.graphqlx", text)], &options);
  let output = generate(&analysis, &options);
  assert!(output.file().is_none(), "{text}");
  let mut out = Vec::new();
  for report in output.diagnostics().iter() {
    assert_eq!(
      report.code(),
      DiagnosticKind::Unsupported.code(),
      "{report:#?}"
    );
    let at = report.primary().span().expect("a span").start();
    out.push((at, report.to_string()));
  }
  out
}

#[test]
fn an_input_union_is_one_key() {
  let by_name = "input ByName { name: String! }\n";
  let items = items(
    &format!("{by_name}union Filter = Int | ByName | [Int!]\n"),
    &plain(),
  );
  assert!(item(&items, "Filter").0.is_empty());
  for (variant, key) in [("Int", "int"), ("ByName", "byName"), ("IntList", "intList")] {
    assert_eq!(
      part(&items, "Filter", variant),
      [format!("#[serde(rename=\"{key}\")]")]
    );
  }

  // A scalar by Rust's name has the key and the variant that it has by GraphQL's.
  let items = self::items(
    &format!("{by_name}union Filter = i32 | f64 | bool | ByName\n"),
    &plain(),
  );
  for (variant, key) in [("Int", "int"), ("Float", "float"), ("Boolean", "boolean")] {
    assert_eq!(
      part(&items, "Filter", variant),
      [format!("#[serde(rename=\"{key}\")]")]
    );
  }

  let alone = "union IdOrSlug = ID | String\n";
  let nested =
    format!("{by_name}input ById {{ id: ID! }}\nunion In = Int | ById\nunion Out = In | ByName\n");
  for (text, at, part) in [
    (alone.to_owned(), "IdOrSlug", "nothing in `IdOrSlug` says"),
    (
      format!("{alone}input Find {{ by: IdOrSlug }}\n"),
      "IdOrSlug",
      "nothing in `IdOrSlug` says",
    ),
    (nested, "In | ByName", "form is flat"),
    (
      String::from("type User { a: Int }\nunion U = User | Int\n"),
      "Int\n",
      "`__typename`",
    ),
  ] {
    let reports = unwritten(&text);
    let [(found, message)] = reports.as_slice() else {
      panic!("{text}: not one report: {reports:#?}");
    };
    let expected = if at == "Int\n" {
      text.rfind(at)
    } else {
      text.find(at)
    };
    assert_eq!(Some(*found), expected, "{text}");
    assert!(message.contains(part), "{text}: {message}");
  }
}

/// The base, but for the variant `Int`, which is named `Whole`.
struct Whole(CodegenOptions);

impl Generator for Whole {
  type Options = CodegenOptions;

  fn options(&self) -> &CodegenOptions {
    &self.0
  }

  fn union_member(
    &self,
    cx: &mut GenCx<'_, '_>,
    owner: Def<'_>,
    member: TypeExpr<'_>,
  ) -> Option<VariantModel> {
    let mut variant = cx.default_union_member(self, owner, member)?;
    if variant.ident() == "Int" {
      variant.set_ident(parse_quote!(Whole));
    }
    Some(variant)
  }
}

#[test]
fn a_key_is_the_schemas_name() {
  let text = "use ^::codegen::rust\n\
              input ByName @rust(name: \"NameFilter\") { name: String! }\n\
              union Filter = Int | ByName\n";
  let analysis = analyze_with_base(&[("schema.graphqlx", text)], &plain());
  let output = generate_with(&Whole(plain()), &analysis);
  let file = output
    .file()
    .unwrap_or_else(|| panic!("no file: {:#?}", output.diagnostics()));
  let items = flatten(syn::parse_file(file).expect("the output parses").items);
  assert_eq!(
    part(&items, "Filter", "Whole"),
    ["#[serde(rename=\"int\")]"]
  );
  assert_eq!(
    part(&items, "Filter", "NameFilter"),
    ["#[serde(rename=\"byName\")]"]
  );
}

#[test]
fn one_half_can_be_turned_off() {
  let items = items(
    "type P<T> { a: T }\n",
    &switched(SerdeOptions::new().with_deserialize(false)),
  );
  let (attrs, derived) = item(&items, "P");
  assert!(derived.contains("::serde::Serialize"), "{derived}");
  assert!(!derived.contains("Deserialize"), "{derived}");
  assert_eq!(
    attrs,
    ["#[serde(bound(serialize=\"T:::serde::Serialize\"))]"]
  );
}

#[test]
fn another_path_is_written_everywhere() {
  let items = items(
    "input Range<T = Int> { max: T = 10 }\n",
    &switched(SerdeOptions::new().with_path(parse_quote!(::my::serde))),
  );
  let (attrs, derived) = item(&items, "Range");
  assert!(derived.contains("::my::serde::Serialize"), "{derived}");
  assert!(
    attrs.contains(&String::from("#[serde(crate=\"::my::serde\")]")),
    "{attrs:?}"
  );
  assert!(bound(&items, "Range").starts_with("T:::my::serde::Deserialize<'de>"));
  assert_eq!(
    part(&items, "Range", "max"),
    ["#[serde(deserialize_with=\"::my::serde::Deserialize::deserialize\")]"]
  );
}

#[test]
fn a_downstreams_own_derives_get_no_names_or_bounds() {
  let derives_ = Derives::new().with_structs([
    parse_quote!(::serde::Serialize),
    parse_quote!(::serde::Deserialize),
  ]);
  let options = CodegenOptions::new()
    .with_waived([schema::MISSING_QUERY_ROOT_OPERATION_TYPE])
    .with_derives(derives_);
  let items = items("type T<V> { userID: V! }\n", &options);
  assert!(item(&items, "T").0.is_empty());
  assert!(part(&items, "T", "user_id").is_empty());
}

#[test]
fn two_implementors_of_one_name_are_refused() {
  let text = "use ^::codegen::rust\n\
    interface Node { a: Int }\n\
    mod geo { type Pin implements ~::Node { a: Int } }\n\
    mod shop { use ^::codegen::rust\n\
      type Pin implements ~::Node @rust(name: \"ShopPin\") { a: Int } }\n";
  let options = plain();
  let analysis = analyze_with_base(&[("schema.graphqlx", text)], &options);
  let output = generate(&analysis, &options);
  assert!(output.file().is_none());
  let report = output
    .diagnostics()
    .iter()
    .find(|report| report.to_string().contains("are tagged `Pin`"))
    .unwrap_or_else(|| panic!("{:#?}", output.diagnostics()));
  assert_eq!(report.code(), DiagnosticKind::Unsupported.code());
  assert!(report.primary().span().map(|span| span.start()) >= text.find("mod shop"));

  let off = options.with_serde(None);
  let analysis = analyze_with_base(&[("schema.graphqlx", text)], &off);
  let output = generate(&analysis, &off);
  assert!(output.file().is_some(), "{:#?}", output.diagnostics());
}

#[test]
fn the_declaring_types_bounds_are_not_its_arguments() {
  let options = plain().with_arguments(Some(ArgumentOptions::new()));
  let items = items(
    "type Page<T> { v: T  n(a: Int, inOrder: Int! = 1): Int }\n",
    &options,
  );
  bound(&items, "Page");
  let (attrs, derives) = item(&items, "PageNArgs");
  assert!(attrs.is_empty(), "{attrs:?}");
  assert!(
    derives.contains("::serde::Serialize") && derives.contains("::serde::Deserialize"),
    "{derives}"
  );
  // The schema's name, and the default that a missing value reads as.
  let attrs = part(&items, "PageNArgs", "in_order").concat();
  assert!(attrs.contains("rename=\"inOrder\""), "{attrs}");
  assert!(
    attrs.contains("default=\"super::app::PageNArgs::__default_in_order\""),
    "{attrs}"
  );
}
