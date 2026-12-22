use quote::ToTokens;
use smear_compiler::graphqlx::{DefId, Diagnostic, MemberId, Model, Namespace, Tier, schema};
use syn::{ImplItem, Item, Path, Type, parse_quote};
use tokora::diagnostic::{Diagnose, Location};

use super::{Route, Target};
use crate::{
  CodegenOptions, DiagnosticKind,
  driver::Tables,
  test_support::{analyze, analyze_with_base, begin, generate},
  tree::Heap,
};

fn waive_query_root() -> CodegenOptions {
  CodegenOptions::new().with_waived([schema::MISSING_QUERY_ROOT_OPERATION_TYPE])
}

/// The tables of a schema with nothing to emit, whose tree has the tier `tier`.
fn tables_of(tier: Tier) -> Tables {
  let analysis = analyze(&[("schema.graphqlx", "scalar S\n")]);
  begin(&analysis, &waive_query_root().with_tier(Some(tier))).0
}

/// `text` read with no type parameter in scope, in a `Std` tree: a whole type, or a bare path when
/// `generic`.
fn read(text: &str, at: Location, generic: bool) -> Result<Route, Box<Diagnostic>> {
  Route::read(
    text,
    at,
    generic.then_some(1),
    &[],
    tables_of(Tier::Std).tree(),
  )
}

/// The Rust type `route` writes, as its tokens' text.
fn written(route: &Route) -> String {
  match route.target() {
    Target::Type(ty) => ty.to_token_stream().to_string(),
    Target::Path(path) => path.to_token_stream().to_string(),
    Target::Beside { name, .. } => name.to_string(),
  }
}

/// `text`'s tokens' text, read as a type or a path.
fn spelled(text: &str, generic: bool) -> String {
  if generic {
    let path: Path = syn::parse_str(text).expect("a path");
    path.to_token_stream().to_string()
  } else {
    let ty: Type = syn::parse_str(text).expect("a type");
    ty.to_token_stream().to_string()
  }
}

#[test]
fn a_string_that_does_not_parse_is_invalid_rust_type() {
  let at = Location::entire(0);
  let err = read("not a::type!", at, false).expect_err("invalid type");
  assert_eq!(err.code(), DiagnosticKind::InvalidRustType.code());
  assert_eq!(err.primary(), at);

  // Bare `gen` is refused in Rust 2024 through `fragment::parse`.
  let err = read("gen::Thing", at, false).expect_err("bare gen");
  assert_eq!(err.code(), DiagnosticKind::InvalidRustType.code());

  // At a schema `@extern`, the diagnostic stands at the `type` argument.
  let text = "scalar Bad @extern(lang: \"rust\", type: \"not a::type!\")\n";
  let analysis = analyze(&[("schema.graphqlx", text)]);
  let (_, reported) = begin(&analysis, &waive_query_root());
  let invalid: Vec<_> = reported
    .iter()
    .filter(|d| d.code() == DiagnosticKind::InvalidRustType.code())
    .collect();
  assert_eq!(invalid.len(), 1, "{reported:#?}");
  let type_arg = text.find("type:").expect("type arg");
  assert_eq!(
    invalid[0].primary().span().map(|s| s.start()),
    Some(type_arg),
    "{invalid:#?}"
  );
}

#[test]
fn an_outer_option_is_invalid_rust_type_at_any_route() {
  let at = Location::entire(0);
  for bad in [
    "Option<u64>",
    "core::option::Option<u64>",
    "::std::option::Option<u64>",
    "r#Option<u64>",
    "(Option<u64>)",
  ] {
    let err = read(bad, at, false).expect_err(bad);
    assert_eq!(err.code(), DiagnosticKind::InvalidRustType.code(), "{bad}");
  }
  // An `Option` inside a wrapper or from another crate is allowed.
  assert!(matches!(
    read("Vec<Option<u64>>", at, false),
    Ok(route) if route.path().is_none()
  ));
  assert!(matches!(
    read("my_crate::Option<u64>", at, false),
    Ok(route) if route.path().is_none()
  ));

  // Through all three schema routes: `@extern`, position `@repr`, and schema `@repr(for:)`.
  for (label, schema_text) in [
    (
      "extern",
      "scalar Bad @extern(lang: \"rust\", type: \"Option<u64>\")\n",
    ),
    (
      "position @repr",
      "type Query { a: Int @repr(lang: \"rust\", type: \"core::option::Option<u64>\") }\n",
    ),
    (
      "schema @repr(for:)",
      "scalar Money\n\
       schema @repr(for: Money, lang: \"rust\", type: \"::std::option::Option<u64>\") { query: Query }\n\
       type Query { m: Money }\n",
    ),
  ] {
    let analysis = analyze(&[("schema.graphqlx", schema_text)]);
    let (_, reported) = begin(&analysis, &waive_query_root());
    let invalid: Vec<_> = reported
      .iter()
      .filter(|d| d.code() == DiagnosticKind::InvalidRustType.code())
      .collect();
    assert_eq!(invalid.len(), 1, "{label}: {reported:#?}");
  }
}

#[test]
fn a_generic_scalars_string_is_a_bare_path() {
  let at = Location::entire(0);
  assert!(matches!(
    read("indexmap::IndexMap", at, true),
    Ok(route) if route.path().is_some()
  ));
  let err = read("indexmap::IndexMap<K, V>", at, true)
    .expect_err("generic path may not carry type arguments");
  assert_eq!(err.code(), DiagnosticKind::InvalidRustType.code());

  let err = read("core::option::Option", at, true).expect_err("generic path may not be Option");
  assert_eq!(err.code(), DiagnosticKind::InvalidRustType.code());
}

/// One name the base knows, and what a tree of each tier writes of it.
struct Name {
  /// How many type parameters the routed definition has; `None` for a whole type.
  arity: Option<usize>,
  spellings: &'static [&'static str],
  std: &'static str,
  /// `None` where `Alloc` has no path for the type `core` names.
  alloc: Option<&'static str>,
  /// What `Core` writes, or the type it has no path for.
  core: Result<&'static str, Heap>,
}

const NAMES: &[Name] = &[
  Name {
    arity: None,
    spellings: &[
      "u8",
      "core::primitive::u8",
      "std::primitive::u8",
      "::core::primitive::u8",
      "::std::primitive::u8",
    ],
    std: "::core::primitive::u8",
    alloc: Some("::core::primitive::u8"),
    core: Ok("::core::primitive::u8"),
  },
  Name {
    arity: None,
    spellings: &[
      "String",
      "std::string::String",
      "alloc::string::String",
      "::std::string::String",
      "::alloc::string::String",
    ],
    std: "::std::string::String",
    alloc: Some("::alloc::string::String"),
    core: Err(Heap::String),
  },
  Name {
    arity: None,
    spellings: &[
      "Vec<u8>",
      "std::vec::Vec<u8>",
      "alloc::vec::Vec<u8>",
      "::std::vec::Vec<u8>",
      "::alloc::vec::Vec<u8>",
    ],
    std: "::std::vec::Vec<::core::primitive::u8>",
    alloc: Some("::alloc::vec::Vec<::core::primitive::u8>"),
    core: Err(Heap::Vec),
  },
  Name {
    arity: None,
    spellings: &[
      "Box<u8>",
      "std::boxed::Box<u8>",
      "alloc::boxed::Box<u8>",
      "::std::boxed::Box<u8>",
      "::alloc::boxed::Box<u8>",
    ],
    std: "::std::boxed::Box<::core::primitive::u8>",
    alloc: Some("::alloc::boxed::Box<::core::primitive::u8>"),
    core: Err(Heap::Box),
  },
  Name {
    arity: Some(2),
    spellings: &[
      "BTreeMap",
      "std::collections::BTreeMap",
      "alloc::collections::btree_map::BTreeMap",
      "::std::collections::BTreeMap",
      "::alloc::collections::BTreeMap",
    ],
    std: "::std::collections::BTreeMap",
    alloc: Some("::alloc::collections::BTreeMap"),
    core: Err(Heap::BTreeMap),
  },
  Name {
    arity: Some(2),
    spellings: &[
      "HashMap",
      "std::collections::HashMap",
      "std::collections::hash_map::HashMap",
      "::std::collections::HashMap",
    ],
    std: "::std::collections::HashMap",
    alloc: None,
    core: Err(Heap::HashMap),
  },
  Name {
    arity: Some(1),
    spellings: &[
      "BTreeSet",
      "std::collections::BTreeSet",
      "alloc::collections::BTreeSet",
      "::std::collections::btree_set::BTreeSet",
      "::alloc::collections::BTreeSet",
    ],
    std: "::std::collections::BTreeSet",
    alloc: Some("::alloc::collections::BTreeSet"),
    core: Err(Heap::BTreeSet),
  },
  Name {
    arity: Some(1),
    spellings: &[
      "HashSet",
      "std::collections::HashSet",
      "::std::collections::hash_set::HashSet",
    ],
    std: "::std::collections::HashSet",
    alloc: None,
    core: Err(Heap::HashSet),
  },
  Name {
    arity: None,
    spellings: &[
      "NonZero<u8>",
      "core::num::NonZero<u8>",
      "std::num::NonZero<u8>",
      "::core::num::NonZero<u8>",
      "::std::num::NonZero<u8>",
    ],
    std: "::core::num::NonZero<::core::primitive::u8>",
    alloc: Some("::core::num::NonZero<::core::primitive::u8>"),
    core: Ok("::core::num::NonZero<::core::primitive::u8>"),
  },
  Name {
    arity: None,
    spellings: &[
      "Vec<Option<u8>>",
      "std::vec::Vec<core::option::Option<u8>>",
      "::alloc::vec::Vec<::std::option::Option<u8>>",
    ],
    std: "::std::vec::Vec<::core::option::Option<::core::primitive::u8>>",
    alloc: Some("::alloc::vec::Vec<::core::option::Option<::core::primitive::u8>>"),
    core: Err(Heap::Vec),
  },
];

#[test]
fn every_spelling_is_read_by_one_rule() {
  let at = Location::entire(0);
  for tier in [Tier::Std, Tier::Alloc, Tier::Core] {
    let tables = tables_of(tier);
    for name in NAMES {
      let generic = name.arity.is_some();
      let expected: Result<&str, Heap> = match tier {
        Tier::Std => Ok(name.std),
        Tier::Alloc => name
          .alloc
          .ok_or_else(|| name.core.expect_err("a heap type")),
        _ => name.core,
      };
      for text in name.spellings {
        let read = |scope: &[String]| {
          Route::read(text, at, name.arity, scope, tables.tree())
            .unwrap_or_else(|error| panic!("`{text}`: {error}"))
        };
        let known = |route: &Route| {
          assert!(!route.is_open(), "{tier:?} `{text}`");
          match expected {
            Ok(absolute) => {
              assert_eq!(route.missing(), None, "{tier:?} `{text}`");
              assert_eq!(
                written(route),
                spelled(absolute, generic),
                "{tier:?} `{text}`"
              );
            }
            Err(heap) => assert_eq!(route.missing(), Some(heap), "{tier:?} `{text}`"),
          }
        };
        known(&read(&[]));

        // A parameter with the name of the path's first segment captures it, whatever follows,
        // unless the path is absolute.
        let first = text
          .trim_start_matches("::")
          .split([':', '<'])
          .next()
          .expect("a segment");
        let route = read(&[String::from("Other"), String::from(first)]);
        if text.starts_with("::") {
          known(&route);
          continue;
        }
        assert!(route.is_open(), "{tier:?} `{text}`");
        assert_eq!(route.missing(), None, "{tier:?} `{text}`");
        assert_eq!(route.path_key(), None, "{tier:?} `{text}`");
        assert_eq!(route.primitive(), None, "{tier:?} `{text}`");
        assert!(
          written(&route).starts_with(first),
          "{tier:?} `{text}`: {}",
          written(&route)
        );
      }
    }
  }
}

#[test]
fn a_parameter_inside_a_known_path_opens_the_route() {
  let tables = tables_of(Tier::Std);
  let at = Location::entire(0);
  let scope = [String::from("u8"), String::from("T")];
  for (text, expected) in [
    ("Vec<u8>", "::std::vec::Vec<u8>"),
    ("Vec<r#u8>", "::std::vec::Vec<r#u8>"),
    (
      "HashMap<String, T::NonNull>",
      "::std::collections::HashMap<::std::string::String, T::NonNull>",
    ),
    ("[T; 4]", "[T; 4]"),
    ("<T as Tr>::Out", "<T as Tr>::Out"),
    ("crate::Array<{ T::LEN }>", "crate::Array<{ T::LEN }>"),
  ] {
    let route = Route::read(text, at, None, &scope, tables.tree()).expect(text);
    assert!(route.is_open(), "{text}");
    assert_eq!(written(&route), spelled(expected, false), "{text}");
    // `Vec<u8>` of a parameter is not the byte vector the facts record.
    assert!(
      route
        .info(tables.facts())
        .is_none_or(|info| info.view().is_none()),
      "{text}"
    );
  }
  // An absolute path names no parameter.
  let route =
    Route::read("::core::primitive::u8", at, None, &scope, tables.tree()).expect("a type");
  assert!(!route.is_open());
  assert!(route.primitive().is_some());
  // What the base does not know stays as written.
  let route = Route::read("jiff::Timestamp", at, None, &scope, tables.tree()).expect("a type");
  assert!(!route.is_open());
  assert_eq!(written(&route), "jiff :: Timestamp");
}

fn field(model: &Model, owner: &str, name: &str) -> MemberId {
  let owner: DefId = model
    .lookup(Namespace::Type, owner)
    .unwrap_or_else(|| panic!("no type `{owner}`"));
  let def = model.def(owner);
  def
    .fields()
    .into_iter()
    .chain(def.input_fields())
    .find(|&id| model.member(id).name() == name)
    .unwrap_or_else(|| panic!("no field `{name}`"))
}

/// The Rust type of the field `name` of `app`'s `owner`.
fn field_type(tables: &Tables, model: &Model, owner: &str, name: &str) -> String {
  tables
    .field_type(field(model, &format!("^::app::{owner}"), name))
    .unwrap_or_else(|| panic!("no Rust type for `{owner}.{name}`"))
    .ty()
    .to_token_stream()
    .to_string()
}

#[test]
fn each_form_of_a_route_is_written_absolutely() {
  let analysis = analyze(&[(
    "schema.graphqlx",
    "scalar Text\n\
     scalar Label @extern(lang: \"rust\", type: \"String\")\n\
     scalar Bag<T> @extern(lang: \"rust\", type: \"Vec\")\n\
     extend schema @repr(for: Text, lang: \"rust\", type: \"Box<str>\")\n\
     type Query {\n\
       position: Int! @repr(lang: \"rust\", type: \"NonZero<u8>\")\n\
       schema: Text!\n\
       scalar: Label!\n\
       generic: Bag<Int!>!\n\
     }\n",
  )]);
  assert!(analysis.is_ok(), "{:#?}", analysis.diagnostics());
  let (tables, reported) = begin(&analysis, &CodegenOptions::new());
  assert!(reported.is_empty(), "{reported:#?}");
  for (name, expected) in [
    ("position", "::core::num::NonZero<::core::primitive::u8>"),
    ("schema", "::std::boxed::Box<::core::primitive::str>"),
    ("scalar", "::std::string::String"),
    ("generic", "::std::vec::Vec<::core::primitive::i32>"),
  ] {
    assert_eq!(
      field_type(&tables, analysis.model(), "Query", name),
      spelled(expected, false),
      "{name}"
    );
  }
}

#[test]
fn a_parameter_named_as_a_primitive_does_not_select_its_facts() {
  let analysis = analyze(&[(
    "schema.graphqlx",
    "type Buf<u8> { payload: [u8]! @repr(lang: \"rust\", type: \"::std::vec::Vec<u8>\") }\n",
  )]);
  let output = generate(&analysis, &waive_query_root());
  let file = output
    .file()
    .unwrap_or_else(|| panic!("no file: {:#?}", output.diagnostics()));
  let file = syn::parse_file(file).expect("the file parses");
  let getter = file
    .items
    .iter()
    .filter_map(|item| match item {
      Item::Mod(module) => module.content.as_ref(),
      _ => None,
    })
    .flat_map(|(_, items)| items)
    .filter_map(|item| match item {
      Item::Impl(item) if item.trait_.is_none() => Some(&item.items),
      _ => None,
    })
    .flatten()
    .find_map(|item| match item {
      ImplItem::Fn(method) if method.sig.ident == "payload" => Some(method),
      _ => None,
    })
    .expect("the getter `payload`");
  let expected: syn::ReturnType = parse_quote!(-> &::std::vec::Vec<u8>);
  assert_eq!(
    getter.sig.output.to_token_stream().to_string(),
    expected.to_token_stream().to_string()
  );
}

#[test]
fn an_item_of_the_module_captures_no_route() {
  let options = waive_query_root();
  let analysis = analyze_with_base(
    &[(
      "schema.graphqlx",
      "use ^::codegen::rust\n\
       type Byte @rust(name: \"u8\") { n: Int }\n\
       type Word @rust(name: \"String\") { n: Int }\n\
       scalar Octet @extern(lang: \"rust\", type: \"u8\")\n\
       scalar Label @extern(lang: \"rust\", type: \"String\")\n\
       type Shadowed { octet: Octet!  label: Label! }\n",
    )],
    &options,
  );
  let (tables, reported) = begin(&analysis, &options);
  assert!(reported.is_empty(), "{reported:#?}");
  let model = analysis.model();
  assert_eq!(
    field_type(&tables, model, "Shadowed", "octet"),
    spelled("::core::primitive::u8", false)
  );
  assert_eq!(
    field_type(&tables, model, "Shadowed", "label"),
    spelled("::std::string::String", false)
  );
}

#[test]
fn a_tier_with_no_path_refuses_the_positions_that_use_a_route() {
  let ordered = "scalar Ordered<K, V> @map \
                 @extern(lang: \"rust\", type: \"::std::collections::BTreeMap\")\n";
  let options = waive_query_root().with_tier(Some(Tier::Core));
  for used in [
    "type Query { m: Ordered<Int, Int>! }\n",
    "input Q { m: Ordered<Int, Int>! = map!{} }\n",
  ] {
    let text = format!("{ordered}{used}");
    let analysis = analyze(&[("schema.graphqlx", &text)]);
    let output = generate(&analysis, &options);
    assert!(output.file().is_none(), "{used}");
    let position = text.find("m: ").expect("the field") + 3;
    assert!(
      output.diagnostics().iter().any(|diagnostic| {
        diagnostic.code() == DiagnosticKind::Unsupported.code()
          && diagnostic
            .primary()
            .span()
            .is_some_and(|span| span.start() == position)
          && diagnostic.to_string().contains("BTreeMap")
          && diagnostic
            .help()
            .is_some_and(|help| help.contains("CodegenOptions::with_tier"))
      }),
      "{used}: {:#?}",
      output.diagnostics()
    );
  }

  // Unused, it blocks nothing.
  let text = format!("{ordered}type Query {{ ok: Int }}\n");
  let analysis = analyze(&[("schema.graphqlx", &text)]);
  let output = generate(&analysis, &options);
  assert!(output.file().is_some(), "{:#?}", output.diagnostics());
}
