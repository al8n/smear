//! The golden cases: a schema in, the file smear-codegen writes for it out (plan §3.5).
//!
//! A case is `tests/golden/<case>.graphqlx`, the one file of the root package `app` (`Flat`,
//! `Std`), and its output, `tests/golden/<case>.rs`. Cargo builds no target from that directory,
//! and rustfmt never reaches it.
//!
//! Each case asserts its design values on the output parsed with syn, in this file and apart from
//! the golden, before the golden is compared or blessed: a bless never writes an output that
//! breaks one. Bless with `UPDATE_GOLDEN=1`, read the diff against the schema, and run again
//! without the variable: an update run writes the file and still fails.

use std::path::PathBuf;

use smear_codegen::{
  ArgumentOptions, Base, CodegenOptions, SerdeOptions,
  build::Schema,
  graphqlx::{Layout, Limits, Options, Package, SourceFile, Tier, schema},
  quote::ToTokens,
  syn,
};

// The helper is shared by every golden test of this crate, and this one uses `check` alone.
#[allow(dead_code)]
#[path = "support/golden.rs"]
mod golden;

/// The directory of the cases and their goldens.
fn cases() -> PathBuf {
  PathBuf::from(env!("CARGO_MANIFEST_DIR"))
    .join("tests")
    .join("golden")
}

/// Generates the case `name` under `options`, asserts its design values with `check` on the
/// output parsed with syn, and then compares the output with its golden. No item says where it is
/// defined: every line of a schema would move the golden.
fn case(name: &str, options: CodegenOptions, check: impl FnOnce(&syn::File)) {
  case_as_given(name, options.with_defined_at(false), check);
}

/// [`case`], under `options` as they are.
fn case_as_given(name: &str, options: CodegenOptions, check: impl FnOnce(&syn::File)) {
  let path = format!("{name}.graphqlx");
  let schema = std::fs::read_to_string(cases().join(&path))
    .unwrap_or_else(|error| panic!("the case `{name}` could not be read: {error}"));
  let root: Package<&str> = Package::new("app", Layout::Flat, Tier::Std)
    .with_files([SourceFile::new(path.as_str(), schema.as_str())]);
  let generator = Base::new(options);
  let built = Schema::new(&generator, &root, &[]);
  let analysis = built.analyze(&Limits::new(), &Options::new());
  let output = built.generate(&analysis);
  let file = output.file().unwrap_or_else(|| {
    panic!(
      "the case `{name}` wrote no file: {:#?}",
      output.diagnostics()
    )
  });

  let parsed = syn::parse_file(file).expect("the output parses");
  check(&parsed);
  laid_out_over_lines(name, file);
  if let Err(report) = golden::check(&cases().join(format!("{name}.rs")), file) {
    panic!("{report}");
  }
}

/// The most characters a line of a golden may hold. The widest is one type with nowhere to break.
const WIDEST: usize = 300;

/// Asserts that no item of `file`, the output of the case `name`, is written on one long line: a
/// line that begins an `impl` closes no braces but empty ones, and none passes [`WIDEST`].
fn laid_out_over_lines(name: &str, file: &str) {
  for (number, line) in (1..).zip(file.lines()) {
    let width = line.chars().count();
    assert!(
      width <= WIDEST,
      "line {number} of the case `{name}` holds {width} characters: {line}"
    );
    assert!(
      !line.trim_start().starts_with("impl") || !line.replace("{}", "").contains('}'),
      "line {number} of the case `{name}` holds a whole `impl`: {line}"
    );
  }
}

#[test]
fn empty() {
  // A library of one scalar: no item, so the tree is its scope marker alone (design §10.1).
  let options = CodegenOptions::new().with_waived([schema::MISSING_QUERY_ROOT_OPERATION_TYPE]);
  case("empty", options, |file| {
    let [syn::Item::Enum(scope)] = file.items.as_slice() else {
      panic!("the tree is not one enum: {:#?}", file.items);
    };
    assert_eq!(scope.ident, "Scope");
    assert!(matches!(scope.vis, syn::Visibility::Public(_)));
    assert!(scope.generics.params.is_empty());
    assert!(scope.variants.is_empty(), "the marker is uninhabited");
  });
}

fn app_module(file: &syn::File) -> &[syn::Item] {
  file
    .items
    .iter()
    .find_map(|item| match item {
      syn::Item::Mod(m) if m.ident == "app" => {
        m.content.as_ref().map(|(_, items)| items.as_slice())
      }
      _ => None,
    })
    .expect("`pub mod app`")
}

#[test]
fn enums() {
  let options = CodegenOptions::new().with_waived([schema::MISSING_QUERY_ROOT_OPERATION_TYPE]);
  case("enums", options, |file| {
    let items = app_module(file);
    let status = items
      .iter()
      .find_map(|item| match item {
        syn::Item::Enum(e) if e.ident == "Status" => Some(e),
        _ => None,
      })
      .expect("`Status` enum");
    let variants: Vec<_> = status
      .variants
      .iter()
      .map(|v| v.ident.to_string())
      .collect();
    assert_eq!(variants, ["InProgress", "Done", "Old"]);

    let legacy = items
      .iter()
      .find_map(|item| match item {
        syn::Item::Enum(e) if e.ident == "legacy_kind" => Some(e),
        _ => None,
      })
      .expect("`legacy_kind` enum");
    assert!(legacy.attrs.iter().any(|a| a.path().is_ident("allow")));
  });
}

#[test]
fn objects() {
  let options = CodegenOptions::new().with_waived([schema::MISSING_QUERY_ROOT_OPERATION_TYPE]);
  case("objects", options, |file| {
    let items = app_module(file);
    let user = items
      .iter()
      .find_map(|item| match item {
        syn::Item::Struct(s) if s.ident == "User" => Some(s),
        _ => None,
      })
      .expect("`User` struct");
    let syn::Fields::Named(fields) = &user.fields else {
      panic!("expected named fields");
    };
    let names: Vec<_> = fields
      .named
      .iter()
      .map(|f| f.ident.as_ref().unwrap().to_string())
      .collect();
    assert_eq!(names, ["id", "first_name", "old_name", "scores", "age"]);
  });
}

#[test]
fn families() {
  let options = CodegenOptions::new().with_waived([schema::MISSING_QUERY_ROOT_OPERATION_TYPE]);
  case("families", options, |file| {
    let items = app_module(file);
    let methods: Vec<&syn::ImplItemFn> = items
      .iter()
      .filter_map(|item| match item {
        syn::Item::Impl(imp)
          if imp.trait_.is_none() && imp.self_ty.to_token_stream().to_string() == "Families" =>
        {
          Some(imp.items.iter().filter_map(|m| match m {
            syn::ImplItem::Fn(f) => Some(f),
            _ => None,
          }))
        }
        _ => None,
      })
      .flatten()
      .collect();
    let find = |name: &str| {
      methods
        .iter()
        .find(|f| f.sig.ident == name)
        .unwrap_or_else(|| panic!("missing method `{name}`"))
    };
    assert!(find("count").sig.constness.is_some());
    assert!(find("set_count").sig.constness.is_some());
    assert!(find("clear_count").sig.constness.is_none());
    assert!(find("toggle_active").sig.constness.is_some());
    assert!(find("clear_opt_count").sig.constness.is_some());
    assert!(find("opt_text").sig.constness.is_none());
    assert!(find("push_tag").sig.constness.is_none());
    assert!(find("with_tag").sig.constness.is_none());
    assert!(find("with_tags").sig.constness.is_none());
    assert!(find("tags_len").sig.constness.is_none());
  });
}

#[test]
fn claims() {
  let options = CodegenOptions::new().with_waived([schema::MISSING_QUERY_ROOT_OPERATION_TYPE]);
  case("claims", options, |file| {
    let items = app_module(file);
    let methods: Vec<String> = items
      .iter()
      .filter_map(|item| match item {
        syn::Item::Impl(imp) if imp.trait_.is_none() => {
          Some(imp.items.iter().filter_map(|m| match m {
            syn::ImplItem::Fn(f) => Some(f.sig.ident.to_string()),
            _ => None,
          }))
        }
        _ => None,
      })
      .flatten()
      .collect();
    assert_eq!(
      methods.iter().filter(|m| m.as_str() == "set_name").count(),
      1
    );
    assert_eq!(
      methods.iter().filter(|m| m.as_str() == "items_len").count(),
      1
    );
  });
}

#[test]
fn one_of() {
  let options = CodegenOptions::new().with_waived([schema::MISSING_QUERY_ROOT_OPERATION_TYPE]);
  case("one_of", options, |file| {
    let items = app_module(file);
    let filter = items
      .iter()
      .find_map(|item| match item {
        syn::Item::Enum(e) if e.ident == "Filter" => Some(e),
        _ => None,
      })
      .expect("`Filter` enum");
    let variants: Vec<_> = filter
      .variants
      .iter()
      .map(|v| v.ident.to_string())
      .collect();
    assert_eq!(variants, ["Not", "Eq"]);
  });
}

#[test]
fn defaults() {
  let options = CodegenOptions::new().with_waived([schema::MISSING_QUERY_ROOT_OPERATION_TYPE]);
  case("defaults", options, |file| {
    let items = app_module(file);
    let find_new = |struct_name: &str| {
      items
        .iter()
        .filter_map(|item| match item {
          syn::Item::Impl(imp)
            if imp.trait_.is_none() && imp.self_ty.to_token_stream().to_string() == struct_name =>
          {
            Some(imp.items.iter().filter_map(|m| match m {
              syn::ImplItem::Fn(f) if f.sig.ident == "new" => Some(f),
              _ => None,
            }))
          }
          _ => None,
        })
        .flatten()
        .next()
        .unwrap_or_else(|| panic!("`{struct_name}::new`"))
    };
    assert!(find_new("ConstDefaults").sig.constness.is_some());
    assert!(find_new("NonConstDefaults").sig.constness.is_none());
    assert!(find_new("P").sig.constness.is_none());
  });
}

#[test]
fn generics() {
  case("generics", CodegenOptions::new(), |file| {
    let items = app_module(file);
    let page = items
      .iter()
      .find_map(|item| match item {
        syn::Item::Struct(s) if s.ident == "Page" => Some(s),
        _ => None,
      })
      .expect("`Page` struct");
    assert_eq!(page.generics.params.len(), 1);
    let choice = items
      .iter()
      .find_map(|item| match item {
        syn::Item::Enum(e) if e.ident == "Choice" => Some(e),
        _ => None,
      })
      .expect("`Choice` enum");
    assert_eq!(choice.generics.params.len(), 1);
  });
}

#[test]
fn identity() {
  case("identity", CodegenOptions::new(), |file| {
    let impls: Vec<String> = file
      .items
      .iter()
      .filter_map(|item| match item {
        syn::Item::Impl(imp) => Some(imp.self_ty.to_token_stream().to_string().replace(' ', "")),
        _ => None,
      })
      .collect();
    assert_eq!(
      impls,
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
  });
}

#[test]
fn collections() {
  case("collections", CodegenOptions::new(), |file| {
    let items = app_module(file);
    let doc_methods: Vec<String> = items
      .iter()
      .filter_map(|item| match item {
        syn::Item::Impl(imp)
          if imp.trait_.is_none() && imp.self_ty.to_token_stream().to_string() == "Doc" =>
        {
          Some(imp.items.iter().filter_map(|m| match m {
            syn::ImplItem::Fn(f) => Some(f.sig.ident.to_string()),
            _ => None,
          }))
        }
        _ => None,
      })
      .flatten()
      .collect();
    for expected in [
      "insert_score",
      "get_score",
      "get_score_mut",
      "contains_score",
      "remove_score",
      "with_score",
      "scores_len",
      "insert_tag",
      "contains_tag",
      "remove_tag",
      "with_tag",
      "tags_len",
      "counts_insert",
      "flags_insert",
    ] {
      assert!(
        doc_methods.iter().any(|n| n == expected),
        "missing `{expected}` in {doc_methods:?}"
      );
    }
    assert!(!doc_methods.iter().any(|n| n == "maybe_scores_insert"));
    assert!(!doc_methods.iter().any(|n| n == "maybe_tags_insert"));
  });
}

#[test]
fn presence() {
  let options = CodegenOptions::new().with_waived([schema::MISSING_QUERY_ROOT_OPERATION_TYPE]);
  case("presence", options, |file| {
    let items = app_module(file);
    let types = |owner: &str| {
      let item = items
        .iter()
        .find_map(|item| match item {
          syn::Item::Struct(item) if item.ident == owner => Some(item),
          _ => None,
        })
        .unwrap_or_else(|| panic!("no struct `{owner}`"));
      item
        .fields
        .iter()
        .map(|field| {
          let name = field.ident.as_ref().expect("a named field").to_string();
          let ty = field.ty.to_token_stream().to_string().replace(' ', "");
          (name, ty)
        })
        .collect::<Vec<_>>()
    };
    let expected = |rows: &[(&str, &str)]| {
      rows
        .iter()
        .map(|&(name, ty)| (name.to_owned(), ty.to_owned()))
        .collect::<Vec<_>>()
    };
    assert_eq!(
      types("Patch"),
      expected(&[
        ("id", "::packvec::Utf8Bytes"),
        ("bio", "::vitrina::Presence<::packvec::Utf8Bytes>"),
        ("count", "::vitrina::Presence<::core::primitive::i32>"),
        ("data", "::vitrina::Presence<::packvec::Bytes>"),
        (
          "tags",
          "::vitrina::Presence<::std::vec::Vec<::packvec::Utf8Bytes>>"
        ),
        ("color", "::vitrina::Presence<super::app::Color>"),
        (
          "parent",
          "::vitrina::Presence<::std::boxed::Box<super::app::Patch>>"
        ),
        (
          "boxed",
          "::vitrina::Presence<::std::boxed::Box<super::app::Color>>"
        ),
        ("text", "::vitrina::Presence<::std::string::String>"),
        ("limit", "::core::option::Option<::core::primitive::i32>"),
        ("note", "::core::option::Option<::packvec::Utf8Bytes>"),
      ])
    );
    assert_eq!(
      types("Comparison")[..2],
      expected(&[
        ("eq", "::vitrina::Presence<T>"),
        ("any", "::vitrina::Presence<::std::vec::Vec<T>>"),
      ])
    );
  });
}

#[test]
fn defined_at() {
  let options = CodegenOptions::new().with_waived([schema::MISSING_QUERY_ROOT_OPERATION_TYPE]);
  case_as_given("defined_at", options, |file| {
    let items = app_module(file);
    let docs: Vec<String> = items
      .iter()
      .filter_map(|item| match item {
        syn::Item::Enum(item) => item.attrs.iter().rfind(|attr| attr.path().is_ident("doc")),
        _ => None,
      })
      .map(|attr| attr.to_token_stream().to_string())
      .collect();
    assert_eq!(docs.len(), 2, "{docs:?}");
    assert!(
      docs[0].contains("Defined at `defined_at.graphqlx:4:6`."),
      "{docs:?}"
    );
    assert!(
      docs[1].contains("Defined at `defined_at.graphqlx:10:6`."),
      "{docs:?}"
    );
  });
}

#[test]
fn interfaces() {
  let options = CodegenOptions::new().with_waived([schema::MISSING_QUERY_ROOT_OPERATION_TYPE]);
  case("interfaces", options, |file| {
    let traits = |items: &[syn::Item]| -> Vec<String> {
      items
        .iter()
        .filter_map(|item| match item {
          syn::Item::Trait(item) => Some(item.ident.to_string()),
          _ => None,
        })
        .collect()
    };
    assert_eq!(traits(&file.items), ["Typename"]);
    assert_eq!(
      traits(app_module(file)),
      [
        "Node",
        "NodeExt",
        "Resource",
        "ResourceExt",
        "Lonely",
        "LonelyExt"
      ]
    );
  });
}

#[test]
fn markers() {
  let options = CodegenOptions::new().with_waived([schema::MISSING_QUERY_ROOT_OPERATION_TYPE]);
  case("markers", options, |file| {
    let items = app_module(file);
    let count = |name: &str| {
      items
        .iter()
        .filter(|item| match item {
          syn::Item::Impl(item) => item.trait_.as_ref().is_some_and(|(path, ..)| {
            path
              .segments
              .last()
              .is_some_and(|segment| segment.ident == name)
          }),
          _ => false,
        })
        .count()
    };
    // The value enum, `Here`, `Page`, `Level`, `Search`, `u64` and `inner`'s `There`.
    assert_eq!(count("Kept"), 7);
    assert_eq!(count("Sealed"), 1);
  });
}

#[test]
fn unions() {
  let options = CodegenOptions::new().with_waived([schema::MISSING_QUERY_ROOT_OPERATION_TYPE]);
  case("unions", options, |file| {
    let variants = |name: &str| -> Vec<String> {
      let item = app_module(file).iter().find_map(|item| match item {
        syn::Item::Enum(item) if item.ident == name => Some(item),
        _ => None,
      });
      let item = item.unwrap_or_else(|| panic!("no enum `{name}`"));
      item
        .variants
        .iter()
        .map(|variant| variant.ident.to_string())
        .collect()
    };
    assert_eq!(variants("SearchResult"), ["User", "Repo", "Comment"]);
    assert_eq!(variants("Either"), ["A", "B"]);
    assert_eq!(variants("Edge"), ["A", "PageA"]);
  });
}

#[test]
fn facts() {
  let options = CodegenOptions::new().with_waived([schema::MISSING_QUERY_ROOT_OPERATION_TYPE]);
  case("facts", options, |file| {
    let items = app_module(file);
    let news: Vec<bool> = items
      .iter()
      .filter_map(|item| match item {
        syn::Item::Impl(imp) if imp.trait_.is_none() => Some(&imp.items),
        _ => None,
      })
      .flatten()
      .filter_map(|item| match item {
        syn::ImplItem::Fn(f) if f.sig.ident == "new" => Some(f.sig.constness.is_some()),
        _ => None,
      })
      .collect();
    // `Price::new` calls a `const fn` alone, and `Page::new` does not.
    assert_eq!(news, [true, false]);
  });
}

#[test]
fn switches() {
  let options = CodegenOptions::new()
    .with_waived([schema::MISSING_QUERY_ROOT_OPERATION_TYPE])
    .with_default_impls(true)
    .with_schema_defaults(true)
    .with_display(true);
  case("switches", options, |file| {
    let implemented: Vec<String> = app_module(file)
      .iter()
      .filter_map(|item| match item {
        syn::Item::Impl(imp) => {
          let (path, ..) = imp.trait_.as_ref()?;
          let name = path.segments.last()?.ident.to_string();
          let of = imp.self_ty.to_token_stream().to_string();
          ["Default", "Display"]
            .contains(&name.as_str())
            .then(|| format!("{name} for {of}"))
        }
        _ => None,
      })
      .collect();
    for expected in ["Default for Opts", "Default for Query", "Display for Color"] {
      assert!(
        implemented.iter().any(|found| found == expected),
        "{expected}: {implemented:?}"
      );
    }
  });
}

#[test]
fn type_defaults() {
  let options = CodegenOptions::new()
    .with_waived([schema::MISSING_QUERY_ROOT_OPERATION_TYPE])
    .with_default_impls(true);
  case("type_defaults", options, |file| {
    let implemented: Vec<String> = app_module(file)
      .iter()
      .filter_map(|item| match item {
        syn::Item::Impl(imp) => {
          let (path, ..) = imp.trait_.as_ref()?;
          let of = imp.self_ty.to_token_stream().to_string();
          let of = of.rsplit(' ').next()?.to_owned();
          (path.segments.last()?.ident == "Default").then_some(of)
        }
        _ => None,
      })
      .collect();
    assert_eq!(
      implemented,
      [
        "Color",
        "ShapeValue",
        "NamedValue",
        "Circle",
        "Page",
        "Settings"
      ]
    );
  });
}

#[test]
fn generic_interfaces() {
  let options = CodegenOptions::new().with_waived([schema::MISSING_QUERY_ROOT_OPERATION_TYPE]);
  case("generic_interfaces", options, |file| {
    let traits: Vec<(String, usize)> = app_module(file)
      .iter()
      .filter_map(|item| match item {
        syn::Item::Trait(item) => Some((item.ident.to_string(), item.generics.params.len())),
        _ => None,
      })
      .filter(|(name, _)| !name.ends_with("Ext"))
      .collect();
    let expected = [
      ("Node", 0),
      ("Edge", 1),
      ("Holder", 1),
      ("Shelf", 1),
      ("Count", 1),
      ("Named", 0),
      ("Rack", 0),
      ("Tag", 1),
    ];
    assert_eq!(
      traits,
      expected.map(|(name, params)| (String::from(name), params))
    );
  });
}

#[test]
fn arguments() {
  let options = CodegenOptions::new().with_arguments(Some(ArgumentOptions::new()));
  case("arguments", options, |file| {
    let structs: Vec<String> = app_module(file)
      .iter()
      .filter_map(|item| match item {
        syn::Item::Struct(item) => Some(item.ident.to_string()),
        _ => None,
      })
      .collect();
    assert_eq!(
      structs,
      [
        "Range",
        "NodeRelatedArgs",
        "User",
        "UserRelatedArgs",
        "UserOrdersArgs",
        "Query",
        "QueryUserArgs"
      ]
    );
  });
}

#[test]
fn arguments_serde() {
  let options = CodegenOptions::new()
    .with_arguments(Some(ArgumentOptions::new()))
    .with_serde(Some(SerdeOptions::new()));
  case("arguments_serde", options, |file| {
    let item = app_module(file).iter().find_map(|item| match item {
      syn::Item::Struct(item) if item.ident == "QuerySearchArgs" => Some(item),
      _ => None,
    });
    let attrs = item.expect("`QuerySearchArgs`").fields.iter();
    let attrs: Vec<bool> = attrs
      .map(|field| field.attrs.iter().any(|attr| attr.path().is_ident("serde")))
      .collect();
    // A required one, one with a default, and one whose name Rust writes otherwise.
    assert_eq!(attrs, [false, true, true]);
  });
}

#[test]
fn aliases() {
  case("aliases", CodegenOptions::new(), |file| {
    let aliases: Vec<String> = app_module(file)
      .iter()
      .filter_map(|item| match item {
        syn::Item::Type(item) => Some(item.ident.to_string()),
        _ => None,
      })
      .collect();
    assert_eq!(
      aliases,
      [
        "Ids",
        "Dict",
        "Both",
        "Same",
        "Named",
        "color_map",
        "Users",
        "Q"
      ]
    );
  });
}

#[test]
fn serde() {
  let options = CodegenOptions::new()
    .with_waived([schema::MISSING_QUERY_ROOT_OPERATION_TYPE])
    .with_serde(Some(SerdeOptions::new()));
  case("serde", options, |file| {
    let tagged = app_module(file)
      .iter()
      .filter_map(|item| match item {
        syn::Item::Enum(item) => Some(&item.attrs),
        _ => None,
      })
      .flatten()
      .filter(|attr| attr.to_token_stream().to_string().contains("__typename"))
      .count();
    // The union's enum and the interface's value enum.
    assert_eq!(tagged, 2);
  });
}

#[test]
fn constants() {
  let options = CodegenOptions::new().with_waived([schema::MISSING_QUERY_ROOT_OPERATION_TYPE]);
  case("constants", options, |file| {
    let (mut items, mut functions) = (Vec::new(), Vec::new());
    for item in app_module(file) {
      match item {
        syn::Item::Const(item) => items.push(item.ident.to_string()),
        syn::Item::Fn(item) => functions.push(item.sig.ident.to_string()),
        _ => {}
      }
    }
    assert_eq!(
      items,
      [
        "LIMIT",
        "REGION",
        "NONE",
        "EMPTY",
        "RATE",
        "TYPE",
        "FAVOURITE",
        "FIRST"
      ]
    );
    assert_eq!(
      functions,
      [
        "limit",
        "region",
        "none",
        "empty",
        "sizes",
        "rate",
        "r#type",
        "favourite",
        "first"
      ]
    );
  });
}
