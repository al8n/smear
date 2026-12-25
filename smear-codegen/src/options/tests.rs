use std::panic::catch_unwind;

use proc_macro2::Span;
use quote::format_ident;
use smear_compiler::graphqlx::{Tier, schema};
use syn::{Ident, Path, parse_quote};

use super::{
  ArgumentOptions, BaseForm, BaseNames, CodegenOptions, Derives, InterfaceOptions, TypeFacts, fill,
};
use crate::{
  Base, Generator,
  test_support::{analyze_with_base, generate},
};

/// `names` as paths, each parsed from its text.
fn paths(names: &[&str]) -> Vec<Path> {
  names
    .iter()
    .map(|name| syn::parse_str(name).expect("a path"))
    .collect()
}

#[test]
fn defaults_are_the_designs() {
  let options = CodegenOptions::new();
  assert_eq!(options.base_form(), BaseForm::Package);
  assert_eq!(options.scope(), Ident::new("Scope", Span::call_site()));
  let vitrina: Path = parse_quote!(::vitrina);
  assert_eq!(options.vitrina(), vitrina);
  assert_eq!(options.tier(), None);
  assert_eq!(options.arguments(), None);
  assert!(options.waived().is_empty());

  let names = options.base_names();
  assert_eq!(names.package(), "codegen");
  assert_eq!(names.file(), "codegen.graphqlx");
  assert_eq!(names.rust(), "rust");
  assert_eq!(names.default_directive(), "default");
  assert_eq!(names.default_literal(), "DefaultLiteral");

  let derives = options.derives();
  assert_eq!(derives.structs(), paths(&["Debug", "Clone"]));
  assert_eq!(
    derives.unit_enums(),
    paths(&["Debug", "Clone", "Copy", "PartialEq", "Eq", "Hash"])
  );
  assert_eq!(derives.value_enums(), paths(&["Debug", "Clone"]));

  // `Default` is `new` in every type that has both.
  assert_eq!(
    format!("{:?}", CodegenOptions::default()),
    format!("{options:?}")
  );
  assert_eq!(BaseNames::default(), BaseNames::new());
  assert_eq!(Derives::default(), Derives::new());
  assert_eq!(BaseForm::default(), BaseForm::Package);
}

#[test]
fn each_with_sets_its_own_option() {
  let names = BaseNames::new()
    .with_package("cg")
    .with_file("cg.graphqlx")
    .with_rust("rs")
    .with_default_directive("dflt")
    .with_default_literal("Lit");
  assert_eq!(
    [
      names.package(),
      names.file(),
      names.rust(),
      names.default_directive(),
      names.default_literal(),
    ],
    ["cg", "cg.graphqlx", "rs", "dflt", "Lit"]
  );

  let derives = Derives::new()
    .with_structs(paths(&["Debug"]))
    .with_unit_enums(paths(&["Copy", "Clone"]))
    .with_value_enums(paths(&["::serde::Serialize"]));
  assert_eq!(derives.structs(), paths(&["Debug"]));
  assert_eq!(derives.unit_enums(), paths(&["Copy", "Clone"]));
  assert_eq!(derives.value_enums(), paths(&["::serde::Serialize"]));

  let vitrina: Path = parse_quote!(crate::runtime::vitrina);
  let options = CodegenOptions::new()
    .with_base_form(BaseForm::File)
    .with_base_names(names.clone())
    .with_scope(format_ident!("Universe"))
    .with_vitrina(vitrina.clone())
    .with_tier(Some(Tier::Alloc))
    .with_waived([schema::MISSING_QUERY_ROOT_OPERATION_TYPE])
    .with_derives(derives.clone());
  assert_eq!(options.base_form(), BaseForm::File);
  assert_eq!(options.base_names(), &names);
  assert_eq!(options.scope(), "Universe");
  assert_eq!(options.vitrina(), vitrina);
  assert_eq!(options.tier(), Some(Tier::Alloc));
  assert_eq!(
    options.waived(),
    [schema::MISSING_QUERY_ROOT_OPERATION_TYPE]
  );
  assert_eq!(options.derives(), &derives);

  // A second list of waived codes takes the first one's place.
  let options = options.with_waived([schema::UNDEFINED_TYPE]);
  assert_eq!(options.waived(), [schema::UNDEFINED_TYPE]);
}

#[test]
fn options_are_their_own_as_ref() {
  let options = CodegenOptions::new().with_scope(format_ident!("Tree"));
  let as_ref: &CodegenOptions = options.as_ref();
  assert!(core::ptr::eq(as_ref, &options));

  let base = Base::new(options);
  assert_eq!(base.options().as_ref().scope(), "Tree");
}

#[test]
fn options_and_base_are_send_and_sync() {
  fn assert<T: Send + Sync>() {}
  assert::<CodegenOptions>();
  assert::<BaseNames>();
  assert::<Derives>();
  assert::<Base>();
}

#[test]
fn a_raw_identifier_survives_its_text() {
  let raw: Ident = parse_quote!(r#type);
  let options = CodegenOptions::new().with_scope(raw.clone());
  assert_eq!(options.scope(), raw);
  assert_eq!(options.scope().to_string(), "r#type");

  let path: Path = parse_quote!(::r#type::vitrina);
  assert_eq!(
    CodegenOptions::new().with_vitrina(path.clone()).vitrina(),
    path
  );
}

#[test]
#[should_panic(expected = "does not parse back")]
fn an_identifier_rust_cannot_name_an_item_with_is_refused_where_it_is_given() {
  // `Ident::new` accepts a keyword, which no item can be named.
  let _ = CodegenOptions::new().with_scope(Ident::new("type", Span::call_site()));
}

#[test]
#[should_panic(expected = "write it raw")]
fn gen_is_refused_as_the_scope_marker() {
  // `gen` is a keyword of Rust 2024, the output's edition, and syn 3 reads it as an identifier.
  let _ = CodegenOptions::new().with_scope(Ident::new("gen", Span::call_site()));
}

#[test]
#[should_panic(expected = "write it raw")]
fn gen_is_refused_in_a_path() {
  let mut path: Path = parse_quote!(::runtime::vitrina);
  path.segments[0].ident = Ident::new("gen", Span::call_site());
  let _ = CodegenOptions::new().with_vitrina(path);
}

#[test]
fn raw_gen_is_accepted() {
  let raw: Ident = parse_quote!(r#gen);
  let options = CodegenOptions::new().with_scope(raw.clone());
  assert_eq!(options.scope(), raw);
  assert_eq!(options.scope().to_string(), "r#gen");
}

/// A setter of `BaseNames`, given a name.
type Setter = fn(&str) -> BaseNames;

#[test]
fn a_configured_name_is_one_graphql_name() {
  // What comes before or after a Name, a Name's first letter, and a character no Name holds. Each
  // is refused before the reserved names are, so that `skip ` is no way around them.
  let refused = [
    "rust ",
    " rust",
    "deprecated ",
    "String ",
    "",
    "1rust",
    "ru-st",
    "ru st",
    "rust\n",
    "ruşt",
    "$RUST$",
  ];
  for name in refused {
    let setters: [(&str, Setter); 4] = [
      ("with_package", |name| BaseNames::new().with_package(name)),
      ("with_rust", |name| BaseNames::new().with_rust(name)),
      ("with_default_directive", |name| {
        BaseNames::new().with_default_directive(name)
      }),
      ("with_default_literal", |name| {
        BaseNames::new().with_default_literal(name)
      }),
    ];
    for (setter, set) in setters {
      assert!(
        catch_unwind(|| set(name)).is_err(),
        "`{setter}({name:?})` is accepted"
      );
    }
  }
  let names = BaseNames::new()
    .with_package("_cg1")
    .with_rust("rs_2")
    .with_default_directive("_")
    .with_default_literal("Lit9");
  assert_eq!(
    [
      names.package(),
      names.rust(),
      names.default_directive(),
      names.default_literal()
    ],
    ["_cg1", "rs_2", "_", "Lit9"]
  );
}

#[test]
fn the_template_is_filled_in_one_pass() {
  // A value is never read as a placeholder, whatever it holds.
  assert_eq!(
    fill("$A$ and $B$ and $C$", &[("A", "$B$"), ("B", "b")]),
    "$B$ and b and $C$"
  );
}

#[test]
#[should_panic(expected = "write it raw")]
fn gen_is_refused_in_a_derive() {
  let mut path: Path = parse_quote!(serde::Serialize);
  path.segments[0].ident = Ident::new("gen", Span::call_site());
  let _ = Derives::new().with_structs([path]);
}

#[test]
fn the_bases_file_is_a_graphqlx_file() {
  // smear reads a `.graphql` file as GraphQLx all the same, but the base's text is GraphQLx, and a
  // file's name says what it holds.
  for path in [
    "codegen.graphql",
    "codegen",
    ".graphqlx",
    "sub/.graphqlx",
    "codegen.graphqlx.bak",
    "codegen.GRAPHQLX",
    "",
  ] {
    assert!(
      catch_unwind(|| BaseNames::new().with_file(path)).is_err(),
      "`with_file({path:?})` is accepted"
    );
  }
  for path in ["codegen.graphqlx", "sub/codegen.graphqlx", "a.b.graphqlx"] {
    assert_eq!(BaseNames::new().with_file(path).file(), path);
  }
}

#[test]
fn a_suffix_ends_a_rust_name() {
  let interfaces = InterfaceOptions::new()
    .with_ext_suffix("_ext")
    .with_value_suffix("2");
  assert_eq!(interfaces.ext_suffix(), "_ext");
  assert_eq!(interfaces.value_suffix(), "2");
  for suffix in ["", "a b", "é", "-"] {
    assert!(
      catch_unwind(|| InterfaceOptions::new().with_ext_suffix(suffix)).is_err(),
      "{suffix:?}"
    );
    assert!(
      catch_unwind(|| ArgumentOptions::new().with_suffix(suffix)).is_err(),
      "{suffix:?}"
    );
  }
  assert_eq!(ArgumentOptions::new().suffix(), "Args");
  let arguments = ArgumentOptions::new().with_suffix("Input");
  assert_eq!(arguments.suffix(), "Input");
}

/// The file `schema` generates under `options`.
fn file_of(schema_text: &str, options: &CodegenOptions) -> String {
  let analysis = analyze_with_base(&[("schema.graphqlx", schema_text)], options);
  let output = generate(&analysis, options);
  output
    .file()
    .unwrap_or_else(|| panic!("no file: {:#?}", output.diagnostics()))
    .to_owned()
}

/// The options that waive the query root a library has not.
fn waive_query_root() -> CodegenOptions {
  CodegenOptions::new().with_waived([schema::MISSING_QUERY_ROOT_OPERATION_TYPE])
}

#[test]
fn the_rust_api_records_the_same_facts() {
  let page = "input Page { home: Url! = \"https://a.example\" }\n";
  let directive = format!(
    "use ^::codegen::rust\n\
     scalar Url @extern(lang: \"rust\", type: \"url::Url\") \
     @rust(view: \"&str\", via: \"url::Url::as_str\", literal: \"crate::url\")\n{page}"
  );
  let bare = format!("scalar Url @extern(lang: \"rust\", type: \"url::Url\")\n{page}");
  let api = waive_query_root().with_type_facts([TypeFacts::of("url::Url")
    .with_view("&str", "url::Url::as_str")
    .with_literal("crate::url")]);
  assert_eq!(
    file_of(&bare, &api),
    file_of(&directive, &waive_query_root())
  );
}

#[test]
fn the_rust_api_states_default_and_attributes() {
  let options = waive_query_root().with_type_facts([TypeFacts::of("crate::Cents")
    .with_default()
    .with_field_attr("#[doc(hidden)]")]);
  let file = file_of(
    "scalar Cents @extern(lang: \"rust\", type: \"crate::Cents\")\n\
     input P { a: Cents!  b: Cents  c: [Cents!]! }\n",
    &options,
  );
  let compact: String = file.split_whitespace().collect();
  assert!(compact.contains("fnclear_a("), "{file}");

  let parsed = syn::parse_file(&file).expect("the file parses");
  let hidden: Vec<std::string::String> = parsed
    .items
    .iter()
    .filter_map(|item| match item {
      syn::Item::Mod(module) => module.content.as_ref(),
      _ => None,
    })
    .flat_map(|(_, items)| items)
    .filter_map(|item| match item {
      syn::Item::Struct(item) if item.ident == "P" => Some(&item.fields),
      _ => None,
    })
    .flatten()
    .filter(|field| {
      field
        .attrs
        .iter()
        .any(|attr| attr.path().is_ident("doc") && matches!(attr.meta, syn::Meta::List(_)))
    })
    .filter_map(|field| field.ident.as_ref().map(ToString::to_string))
    .collect();
  assert_eq!(hidden, ["a", "b"], "{file}");
}

#[test]
fn bad_text_panics_at_the_setter() {
  /// A setter that takes one text.
  type Setter = fn(&str);
  let setters: [(&str, Setter, &str, &str); 7] = [
    ("of", |text| drop(TypeFacts::of(text)), "gen::T", "a"),
    (
      "of_generic",
      |text| drop(TypeFacts::of_generic(text, 1)),
      "gen::T",
      "a",
    ),
    (
      "with_view",
      |text| drop(TypeFacts::of("a::B").with_view(text, "a::b")),
      "&gen",
      "a",
    ),
    (
      "with_const_view",
      |text| drop(TypeFacts::of("a::B").with_const_view("&str", text)),
      "gen::f",
      "a",
    ),
    (
      "with_literal",
      |text| drop(TypeFacts::of("a::B").with_literal(text)),
      "gen::f",
      "a",
    ),
    (
      "with_const_literal",
      |text| drop(TypeFacts::of("a::B").with_const_literal(text)),
      "gen::f",
      "a",
    ),
    (
      "with_field_attr",
      |text| drop(TypeFacts::of("a::B").with_field_attr(text)),
      "#[gen]",
      "#[a]",
    ),
  ];
  let panics = |setter: Setter, text: &str| -> std::string::String {
    let payload = catch_unwind(|| setter(text)).expect_err("a panic");
    payload
      .downcast_ref::<std::string::String>()
      .expect("a message")
      .clone()
  };
  for (name, setter, bare, shape) in setters {
    // Text that does not parse, a bare `gen`, and a fragment that would parse but for its length.
    for text in ["a b", bare] {
      let message = panics(setter, text);
      assert!(message.contains(text), "{name}: {message}");
    }
    let long = if shape == "#[a]" {
      format!("#[a{}]", "::a".repeat(86))
    } else {
      format!("a{}", "::a".repeat(86))
    };
    let message = panics(setter, &long);
    assert!(
      message.contains(&long.len().to_string()),
      "{name}: {message}"
    );
  }

  let generic = catch_unwind(|| TypeFacts::of_generic("a::B", 1).with_view("&str", "a::b"));
  assert!(generic.is_err());
}
