use quote::ToTokens;
use smear_compiler::graphqlx::{
  Def, Layout, Limits, Member, MemberKind, Options, Package, Resolution, SourceFile, Tier,
  ValueKind, schema,
};
use syn::{FnArg, ImplItem, ImplItemFn, Item, ItemStruct, LitInt, parse_quote};
use tokora::diagnostic::Diagnose;
use vitrina_codegen::FieldModel;

use crate::{
  ArgumentOptions, Base, CodegenOptions, DiagnosticKind, GenCx, Generator, Output, Position,
  RustType, SerdeOptions, SpanKind,
  build::Schema,
  test_support::{analyze, analyze_with_base, generate, generate_with},
};

fn waive_query_root() -> CodegenOptions {
  CodegenOptions::new().with_waived([schema::MISSING_QUERY_ROOT_OPERATION_TYPE])
}

/// The options that write a struct for the arguments of each field.
fn on() -> CodegenOptions {
  waive_query_root().with_arguments(Some(ArgumentOptions::new()))
}

/// What the base writes for `text` under `options`.
fn output(text: &str, options: &CodegenOptions) -> Output {
  generate(&analyze(&[("schema.graphqlx", text)]), options)
}

/// The file of `output`, which was written with nothing reported.
fn silent(output: &Output) -> &str {
  let reported = output.diagnostics();
  assert!(reported.is_empty(), "{reported:#?}");
  output.file().expect("a file")
}

/// The items of the module `app` of the file `text`.
fn app(text: &str) -> Vec<Item> {
  let file = syn::parse_file(text).expect("the file parses");
  let module = file.items.into_iter().find_map(|item| match item {
    Item::Mod(item) if item.ident == "app" => item.content,
    _ => None,
  });
  module.expect("`pub mod app`").1
}

fn struct_named<'a>(items: &'a [Item], name: &str) -> &'a ItemStruct {
  let found = items.iter().find_map(|item| match item {
    Item::Struct(item) if item.ident == name => Some(item),
    _ => None,
  });
  found.unwrap_or_else(|| panic!("no struct `{name}`"))
}

fn new_of<'a>(items: &'a [Item], name: &str) -> &'a ImplItemFn {
  let methods = items.iter().filter_map(|item| match item {
    Item::Impl(item)
      if item.trait_.is_none() && item.self_ty.to_token_stream().to_string() == name =>
    {
      Some(&item.items)
    }
    _ => None,
  });
  let found = methods.flatten().find_map(|item| match item {
    ImplItem::Fn(item) if item.sig.ident == "new" => Some(item),
    _ => None,
  });
  found.unwrap_or_else(|| panic!("no `{name}::new`"))
}

/// The type of the field `field` of `item`, with no space.
fn type_of(item: &ItemStruct, field: &str) -> String {
  let found = item
    .fields
    .iter()
    .find(|one| one.ident.as_ref().is_some_and(|name| name == field));
  let field = found.unwrap_or_else(|| panic!("no field `{field}`"));
  field.ty.to_token_stream().to_string().replace(' ', "")
}

/// Asserts that `output` holds one report, of `kind`, for each of `places`, in their order, and no file.
fn refused(output: &Output, kind: DiagnosticKind, places: &[usize]) {
  assert!(output.file().is_none());
  let found: Vec<_> = output
    .diagnostics()
    .iter()
    .map(|report| {
      let start = report.primary().span().map(|span| span.start());
      (report.code(), start)
    })
    .collect();
  let expected: Vec<_> = places.iter().map(|&at| (kind.code(), Some(at))).collect();
  assert_eq!(found, expected, "{:#?}", output.diagnostics());
}

const ALIKE: &str = "\
enum Order { NEWEST OLDEST }
input Range { from: Int  to: Int! = 100 }
input Same { first: Int! = 10  after: ID  by: Order! = NEWEST  tags: [String!]! = [\"a\"]
             within: Range! = { from: 1 }  of: HashMap<string, Int>!
             old: Boolean @deprecated(reason: \"x\") }
type Query { f(first: Int! = 10  after: ID  by: Order! = NEWEST  tags: [String!]! = [\"a\"]
               within: Range! = { from: 1 }  of: HashMap<string, Int>!
               old: Boolean @deprecated(reason: \"x\")): Int }
";

/// The struct `name` of `items` and each of its impls, with the name read as `Same` and the struct's docs
/// aside.
fn read_as_same(items: &[Item], name: &str) -> Vec<String> {
  let own = |ty: &syn::Type| match ty {
    syn::Type::Path(ty) => ty
      .path
      .segments
      .last()
      .is_some_and(|last| last.ident == name),
    _ => false,
  };
  let of_it = items.iter().filter_map(|item| match item {
    Item::Struct(item) if item.ident == name => {
      let mut item = item.clone();
      item.attrs.retain(|attr| !attr.path().is_ident("doc"));
      Some(item.to_token_stream())
    }
    Item::Impl(item) if own(&item.self_ty) => Some(item.to_token_stream()),
    _ => None,
  });
  of_it
    .map(|tokens| tokens.to_string().replace(name, "Same"))
    .collect()
}

#[test]
fn it_is_built_as_an_input_object_is() {
  let switches = on().with_default_impls(true).with_schema_defaults(true);
  for options in [on(), switches] {
    let items = app(silent(&output(ALIKE, &options)));
    let (same, arguments) = (
      read_as_same(&items, "Same"),
      read_as_same(&items, "QueryFArgs"),
    );
    // The struct and its methods, at least.
    assert!(same.len() >= 2, "{same:#?}");
    assert_eq!(arguments, same);
  }
}

#[test]
fn new_takes_what_has_no_default() {
  let text = "type Q { f(a: Int!, b: Int, c: Int! = 3, d: [Int!]!): Int }\n";
  let items = app(silent(&output(text, &on())));
  let new = new_of(&items, "QFArgs");
  assert!(new.sig.constness.is_some());
  let params: Vec<String> = new
    .sig
    .inputs
    .iter()
    .map(|param| match param {
      FnArg::Typed(param) => param.pat.to_token_stream().to_string(),
      FnArg::Receiver(_) => panic!("`new` takes `self`"),
    })
    .collect();
  assert_eq!(params, ["a", "d"]);
}

#[test]
fn a_default_does_not_reach_the_owners_new() {
  let text = "type User { id: ID!  n(like: [String!]! = [\"a\"]): Int! }\n";
  let items = app(silent(&output(text, &on())));
  assert!(new_of(&items, "User").sig.constness.is_some());
  let new = new_of(&items, "UserNArgs");
  assert!(new.sig.constness.is_none());
  let told = "Not `const`, because the default of `like` is not `const`.";
  assert!(
    new.to_token_stream().to_string().contains(told),
    "{}",
    new.to_token_stream()
  );
}

#[test]
fn a_default_with_no_expression_is_told_at_the_argument() {
  let text = "scalar Cursor @extern(lang: \"rust\", type: \"crate::Cursor\")\n\
              type Q { f(after: Cursor! = \"x\"): Int }\n";
  let at = text.find("\"x\"").expect("the default");
  refused(&output(text, &on()), DiagnosticKind::UnloweredValue, &[at]);
  silent(&output(text, &waive_query_root()));
}

#[test]
fn a_scalar_that_only_an_argument_names() {
  let text = "scalar Cursor\ntype Q { f(after: Cursor): Int }\n";
  let at = text.rfind("Cursor").expect("the argument's type");
  refused(&output(text, &on()), DiagnosticKind::UnmappedType, &[at]);
  silent(&output(text, &waive_query_root()));
}

#[test]
fn an_argument_and_a_field_of_one_name() {
  let text = "type User { id: ID!  orders(id: ID): Int! }\n";
  let output = output(text, &on());
  let file = silent(&output);
  let entries = output.spans().expect("a table").entries();
  // Where in the schema each part `name` of `kind` stands that is in an item whose text holds `marker`.
  let places = |marker: &str, kind: SpanKind, name: &str| -> Vec<usize> {
    let items = entries
      .iter()
      .filter(|item| item.kind == SpanKind::Item && file[item.from..item.to].contains(marker));
    items
      .flat_map(|item| {
        entries.iter().filter(|part| {
          part.kind == kind && part.name == name && item.from <= part.from && part.to <= item.to
        })
      })
      .map(|part| part.place.expect("a place").start)
      .collect()
  };
  let field = text.find("id:").expect("the field");
  let argument = text.rfind("id:").expect("the argument");
  let orders = text.find("orders").expect("the field with arguments");
  for (name, id) in [("User", field), ("UserOrdersArgs", argument)] {
    let (item, methods) = (format!("pub struct {name} {{"), format!("impl {name} {{"));
    assert_eq!(places(&item, SpanKind::Field, "id"), [id], "{name}");
    assert_eq!(places(&methods, SpanKind::Method, "set_id"), [id], "{name}");
  }
  let item = "pub struct UserOrdersArgs {";
  assert_eq!(places(item, SpanKind::Item, "UserOrdersArgs"), [orders]);
}

#[test]
fn an_argument_of_an_interfaces_field_is_stored() {
  let text = "input Range { a: Int }\n\
              interface Node { near(in: Range @heap): Int }\n\
              type User implements Node { near(in: Range @heap, n: Int): Int }\n";
  let items = app(silent(&output(text, &on())));
  for name in ["NodeNearArgs", "UserNearArgs"] {
    assert_eq!(
      type_of(struct_named(&items, name), "r#in"),
      "::core::option::Option<::std::boxed::Box<super::app::Range>>",
      "{name}"
    );
  }
}

#[test]
fn an_argument_that_names_a_type_parameter_is_refused() {
  let text = "type Page<T> {\n\
                a(x: T): Int\n\
                b(x: [T!]): Int\n\
                c(x: Int @repr(lang: \"rust\", type: \"::std::vec::Vec<T>\")): Int\n\
                d(x: Int): Int\n\
              }\n";
  let at = |field: &str| text.find(field).expect("the field") + field.len() - 1;
  refused(
    &output(text, &on()),
    DiagnosticKind::Unsupported,
    &[at("a(x"), at("b(x"), at("c(x")],
  );
  silent(&output(text, &waive_query_root()));
}

#[test]
fn serde_beside_it_is_refused() {
  let text = "type Q { f(a: Int): Int  g: Int }\n";
  let at = text.find("f(").expect("the field");
  let serde = Some(SerdeOptions::new());
  let options = on().with_serde(serde.clone());
  refused(&output(text, &options), DiagnosticKind::Unsupported, &[at]);
  silent(&output(text, &waive_query_root().with_serde(serde)));
}

#[test]
fn a_deprecated_argument_marks_its_field() {
  let text = "type Q { f(a: Int @deprecated(reason: \"x\"), b: Int): Int @deprecated }\n";
  let items = app(silent(&output(text, &on())));
  let item = struct_named(&items, "QFArgs");
  let deprecated = |attrs: &[syn::Attribute]| -> Vec<String> {
    let attrs = attrs.iter();
    attrs
      .filter(|attr| attr.path().is_ident("deprecated"))
      .map(|attr| attr.meta.to_token_stream().to_string().replace(' ', ""))
      .collect()
  };
  assert!(deprecated(&item.attrs).is_empty());
  let fields: Vec<_> = item
    .fields
    .iter()
    .map(|field| deprecated(&field.attrs))
    .collect();
  assert_eq!(
    fields,
    [vec![String::from("deprecated(note=\"x\")")], Vec::new()]
  );
}

/// The base, but for the type of an argument, for which it answers nothing and says nothing.
struct Silent(CodegenOptions);

impl Generator for Silent {
  type Options = CodegenOptions;

  fn options(&self) -> &CodegenOptions {
    &self.0
  }

  fn rust_type(&self, cx: &mut GenCx<'_, '_>, at: Position<'_>) -> Option<RustType> {
    if matches!(&at, Position::Member(member) if member.kind() == MemberKind::Argument) {
      return None;
    }
    cx.default_rust_type(self, at)
  }
}

#[test]
fn a_hooks_silence_is_told_at_the_argument() {
  let text = "type Q { f(a: Int): Int }\n";
  let analysis = analyze(&[("schema.graphqlx", text)]);
  let at = text.find("a:").expect("the argument");
  let output = generate_with(&Silent(on()), &analysis);
  refused(&output, DiagnosticKind::ModelError, &[at]);
}

#[test]
fn it_says_whose_arguments_it_holds_and_where_the_field_is() {
  let text = "type User {\n  \"A field.\"\n  orders(\"How many.\" first: Int): Int!\n}\n";
  // Where a field is defined is read from the schema's text, which a build binds.
  let root: Package<&str> = Package::new("app", Layout::Flat, Tier::Std)
    .with_files([SourceFile::new("schema.graphqlx", text)]);
  let generator = Base::new(on());
  let built = Schema::new(&generator, &root, &[]);
  let written = built.generate(&built.analyze(&Limits::new(), &Options::new()));
  let file = silent(&written);
  assert!(
    file.contains(
      "/// The arguments of `User.orders`.\n    ///\n    /// Defined at `schema.graphqlx:3:3`.\n"
    ),
    "{file}"
  );
  let struct_ = file.split("pub struct UserOrdersArgs {").nth(1);
  assert!(
    struct_.is_some_and(|rest| rest.trim_start().starts_with("/// How many.\n")),
    "{file}"
  );
}

/// Marks each field of an object with `#[column]`, and each argument whose schema says `@tag(n: …)` with
/// `#[tag(…)]`.
struct Marks(CodegenOptions);

impl Generator for Marks {
  type Options = CodegenOptions;

  fn options(&self) -> &CodegenOptions {
    &self.0
  }

  fn field(&self, cx: &mut GenCx<'_, '_>, owner: Def<'_>, field: Member<'_>) -> Option<FieldModel> {
    let mut model = cx.default_field(self, owner, field)?;
    model.push_attr(parse_quote!(#[column]));
    Some(model)
  }

  fn argument(
    &self,
    cx: &mut GenCx<'_, '_>,
    owner: Def<'_>,
    argument: Member<'_>,
  ) -> Option<FieldModel> {
    let mut model = cx.default_argument(self, owner, argument)?;
    let schema = cx.model();
    for &application in argument.applications() {
      let application = schema.application(application);
      let Resolution::Resolved(directive) = application.directive() else {
        continue;
      };
      if schema.def(directive).name() == "tag" {
        let value = schema.value(application.arguments()[0].value());
        let ValueKind::Int(n) = value.kind() else {
          panic!("`n` is an integer");
        };
        let n: LitInt = syn::parse_str(n.text()).expect("a literal");
        model.push_attr(parse_quote!(#[tag(#n)]));
      }
    }
    Some(model)
  }
}

/// The attributes of the fields of `item` that are no doc, each with its field and no space.
fn marks_of(item: &ItemStruct) -> Vec<String> {
  let fields = item.fields.iter();
  fields
    .flat_map(|field| {
      let name = field.ident.to_token_stream();
      let attrs = field
        .attrs
        .iter()
        .filter(|attr| !attr.path().is_ident("doc"));
      attrs.map(move |attr| {
        let mark = attr.meta.to_token_stream().to_string().replace(' ', "");
        format!("{name} {mark}")
      })
    })
    .collect()
}

#[test]
fn an_argument_has_a_hook_of_its_own() {
  let text = "directive @tag(n: Int!) on ARGUMENT_DEFINITION\n\
              type User { orders(first: Int @tag(n: 3), by: Int): Int }\n";
  let analysis = analyze(&[("schema.graphqlx", text)]);
  let output = generate_with(&Marks(on()), &analysis);
  let items = app(silent(&output));
  // What marks a field marks no argument, and the words on an argument are at its own field.
  assert_eq!(marks_of(struct_named(&items, "User")), ["orders column"]);
  assert_eq!(
    marks_of(struct_named(&items, "UserOrdersArgs")),
    ["first tag(3)"]
  );
}

/// What the base writes for `text`, with its directive `@rust` in scope, under `options`.
fn with_base(text: &str, options: &CodegenOptions) -> Output {
  let text = format!("use ^::codegen::rust\n{text}");
  generate(
    &analyze_with_base(&[("schema.graphqlx", &text)], options),
    options,
  )
}

#[test]
fn a_presence_among_the_arguments() {
  let text = "type Q { f(a: Int @rust(presence: true)): Int }\n";
  let items = app(silent(&with_base(text, &on())));
  assert_eq!(
    type_of(struct_named(&items, "QFArgs"), "a"),
    "::vitrina::Presence<::core::primitive::i32>"
  );
  let new = new_of(&items, "QFArgs");
  assert!(new.sig.inputs.is_empty());
  let body = new.to_token_stream().to_string().replace(' ', "");
  assert!(body.contains("::vitrina::Presence::Absent"), "{body}");
  silent(&with_base(text, &waive_query_root()));
}

#[test]
fn the_words_on_an_argument_are_those_of_an_input_field() {
  let text = "type Q {\n\
                f(a: Int @rust(name: \"kind\", default: \"Some(3)\"), b: [Int!]! @rust(item: \"one\")): Int\n\
              }\n";
  let items = app(silent(&with_base(text, &on())));
  let item = struct_named(&items, "QFArgs");
  let fields: Vec<String> = item
    .fields
    .iter()
    .map(|field| field.ident.to_token_stream().to_string())
    .collect();
  assert_eq!(fields, ["kind", "b"]);
  let new = new_of(&items, "QFArgs");
  assert!(new.sig.constness.is_none());
  assert_eq!(new.sig.inputs.len(), 1);
  let methods = items.iter().filter_map(|item| match item {
    Item::Impl(item) if item.self_ty.to_token_stream().to_string() == "QFArgs" => {
      Some(item.to_token_stream().to_string())
    }
    _ => None,
  });
  let methods: String = methods.collect();
  assert!(methods.contains("fn push_one"), "{methods}");
}

#[test]
fn a_default_that_names_a_type_parameter_is_refused() {
  let text = "type Page<T> { v: T  n(a: Int! @rust(default: \"size_of::<T>() as i32\")): Int }\n";
  let at = text.find("a: Int!").expect("the argument") + "use ^::codegen::rust\n".len();
  refused(&with_base(text, &on()), DiagnosticKind::Unsupported, &[at]);
  silent(&with_base(text, &waive_query_root()));
}
