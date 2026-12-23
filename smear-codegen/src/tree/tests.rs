use core::cell::RefCell;

use quote::format_ident;
use smear_compiler::graphqlx::{
  Analysis, Def, DefId, Layout, Limits, Model, Namespace, Options, Package, SourceFile, Tier,
  analyze as analyze_packages, schema,
};
use syn::{Attribute, Expr, Lit, Meta, Visibility, parse_quote};

use tokora::diagnostic::Diagnose;

use crate::{
  CodegenOptions, DiagnosticKind, GenCx, Generator, Items, Output,
  outline::Whose,
  test_support::{Markers, analyze, analyze_all, begin, generate, generate_with},
};

/// The options that waive the query root a library has not.
fn waive_query_root() -> CodegenOptions {
  CodegenOptions::new().with_waived([schema::MISSING_QUERY_ROOT_OPERATION_TYPE])
}

/// `output`'s file, which must have been written, parsed.
fn parsed(output: &Output) -> syn::File {
  let file = output
    .file()
    .unwrap_or_else(|| panic!("no file: {:#?}", output.diagnostics()));
  syn::parse_file(file).expect("the file parses")
}

/// The `pub mod` among `items` named `name`.
fn module<'f>(items: &'f [syn::Item], name: &str) -> &'f syn::ItemMod {
  items
    .iter()
    .find_map(|item| match item {
      syn::Item::Mod(module) if module.ident == name => Some(module),
      _ => None,
    })
    .unwrap_or_else(|| panic!("no `pub mod {name}`"))
}

/// What a module holds.
fn content(module: &syn::ItemMod) -> &[syn::Item] {
  module
    .content
    .as_ref()
    .map_or(&[], |(_, items)| items.as_slice())
}

/// What each of `items` is, as `kind name`.
fn shapes(items: &[syn::Item]) -> Vec<String> {
  items
    .iter()
    .map(|item| match item {
      syn::Item::Enum(item) => format!("enum {}", item.ident),
      syn::Item::Mod(item) => format!("mod {}", item.ident),
      syn::Item::Struct(item) => format!("struct {}", item.ident),
      other => panic!("an unexpected item: {other:?}"),
    })
    .collect()
}

/// The doc lines of `attrs`, each as its attribute holds it.
fn docs(attrs: &[Attribute]) -> Vec<String> {
  attrs
    .iter()
    .filter_map(|attr| match &attr.meta {
      Meta::NameValue(pair) if pair.path.is_ident("doc") => match &pair.value {
        Expr::Lit(literal) => match &literal.lit {
          Lit::Str(text) => Some(text.value()),
          _ => None,
        },
        _ => None,
      },
      _ => None,
    })
    .collect()
}

/// The docs of `attrs` as prose: the words of every line, one space apart.
fn prose(attrs: &[Attribute]) -> String {
  docs(attrs)
    .iter()
    .flat_map(|line| line.split_whitespace())
    .collect::<Vec<_>>()
    .join(" ")
}

/// The docs of the scope marker named `scope`, as prose: design §10.1's text.
fn scope_docs(scope: &str) -> String {
  format!(
    "The scope of this tree's `vitrina::Nullness` impls. A type that Rust code passes to a \
     parameter bounded by `vitrina::Nullness`, and that this tree does not implement, takes \
     `impl vitrina::Nullness<{scope}> for MyType {{ type NonNull = Self; }}` in this crate, or in \
     the crate that defines `MyType`."
  )
}

#[test]
fn scope_opens_every_tree() {
  let analysis = analyze(&[("schema.graphqlx", "scalar Money\n")]);
  for (options, name) in [
    (waive_query_root(), "Scope"),
    (
      waive_query_root().with_scope(format_ident!("Universe")),
      "Universe",
    ),
  ] {
    let file = parsed(&generate(&analysis, &options));
    let Some(syn::Item::Enum(scope)) = file.items.first() else {
      panic!("the tree does not open with an enum: {:#?}", file.items);
    };
    assert_eq!(scope.ident, name);
    assert!(matches!(scope.vis, Visibility::Public(_)));
    assert!(scope.variants.is_empty(), "the marker is uninhabited");
    assert!(scope.generics.params.is_empty());
    assert_eq!(prose(&scope.attrs), scope_docs(name));
    // `vitrina::Nullness` is in code font, never an intra-doc link.
    assert!(
      docs(&scope.attrs).iter().all(|line| !line.contains('[')),
      "{:#?}",
      docs(&scope.attrs)
    );
  }
}

#[test]
fn a_package_or_module_with_no_item_is_not_written() {
  let app: Package<&str> = Package::new("app", Layout::Directory, Tier::Std)
    .with_files([
      SourceFile::new("a/x.graphqlx", "scalar X\n"),
      SourceFile::new("b/y.graphqlx", "scalar Y\n"),
    ])
    .with_dependencies(["geo"]);
  let geo: Package<&str> = Package::new("geo", Layout::Flat, Tier::Std)
    .with_files([SourceFile::new("geo.graphqlx", "scalar G\n")]);
  let analysis = analyze_packages(&app, &[geo], &Limits::new(), &Options::new());
  let markers = Markers::marking(waive_query_root(), |def: Def<'_>| def.name() == "X");
  let file = parsed(&generate_with(&markers, &analysis));

  // `app` holds no item of its own, and is written for `a`, below it.
  assert_eq!(shapes(&file.items), ["enum Scope", "mod app"]);
  let app = module(&file.items, "app");
  assert_eq!(shapes(content(app)), ["mod a"]);
  assert_eq!(
    shapes(content(module(content(app), "a"))),
    ["struct XMarker"]
  );
}

/// What one hook asked of the context: where it stood, and the paths it was answered.
#[derive(Debug, PartialEq)]
struct Asked {
  hook: String,
  module: Option<String>,
  paths: Vec<Option<syn::Path>>,
  scope: syn::Path,
}

/// A generator that emits nothing, reports nothing, and asks the context for paths: from the root
/// module in `program`, and from each object's module in `object`.
struct Paths {
  options: CodegenOptions,
  asked: RefCell<Vec<Asked>>,
}

impl Paths {
  /// The definitions each hook asks for: by canonical name, each in the type namespace.
  fn targets(hook: &str) -> &'static [&'static str] {
    match hook {
      "program" => &["^::app::User", "^::app::Probe"],
      "User" => &["^::app::User"],
      "Order" => &["^::geo::Point", "^::app::models::Order"],
      "Point" => &["^::app::models::Order"],
      _ => &[],
    }
  }

  /// Records what the hook `hook` is answered for its targets, at `cx`'s module.
  fn ask(&self, cx: &GenCx<'_, '_>, hook: &str) {
    let model = cx.model();
    let def = |canonical: &str| -> DefId {
      model
        .lookup(Namespace::Type, canonical)
        .unwrap_or_else(|| panic!("no type `{canonical}`"))
    };
    // The module as a path from its package: `app`, `app::models`.
    let module = cx.module().map(|module| {
      let module = model.module(module);
      let mut named = model.package(module.package()).name().to_owned();
      for segment in module.path() {
        named.push_str("::");
        named.push_str(model.name(*segment));
      }
      named
    });
    self.asked.borrow_mut().push(Asked {
      hook: hook.to_owned(),
      module,
      paths: Self::targets(hook)
        .iter()
        .map(|canonical| cx.path_to(def(canonical)))
        .collect(),
      scope: cx.scope_path(),
    });
  }
}

impl Generator for Paths {
  type Options = CodegenOptions;

  fn options(&self) -> &CodegenOptions {
    &self.options
  }

  fn object(&self, cx: &mut GenCx<'_, '_>, def: Def<'_>) -> Items {
    self.ask(cx, def.name());
    Items::new()
  }

  fn program(&self, cx: &mut GenCx<'_, '_>, _model: &Model) -> Items {
    self.ask(cx, "program");
    Items::new()
  }
}

#[test]
fn paths_climb_to_the_root_and_go_down() {
  let app: Package<&str> = Package::new("app", Layout::Directory, Tier::Std)
    .with_files([
      SourceFile::new("schema.graphqlx", "type User { id: ID }\nscalar Probe\n"),
      SourceFile::new("models/order.graphqlx", "type Order { id: ID }\n"),
    ])
    .with_dependencies(["geo"]);
  let geo: Package<&str> = Package::new("geo", Layout::Flat, Tier::Std)
    .with_files([SourceFile::new("geo.graphqlx", "type Point { x: Float }\n")]);
  let analysis: Analysis = analyze_packages(&app, &[geo], &Limits::new(), &Options::new());
  let generator = Paths {
    options: waive_query_root(),
    asked: RefCell::new(Vec::new()),
  };
  let output = generate_with(&generator, &analysis);
  assert!(
    output.diagnostics().is_empty(),
    "{:#?}",
    output.diagnostics()
  );

  // Each object in id order, the root's first and then each dependency's, then `program`.
  let asked = generator.asked.into_inner();
  let expected = [
    Asked {
      hook: "User".into(),
      module: Some("app".into()),
      paths: vec![Some(parse_quote!(super::app::User))],
      scope: parse_quote!(super::Scope),
    },
    Asked {
      hook: "Order".into(),
      module: Some("app::models".into()),
      paths: vec![
        Some(parse_quote!(super::super::geo::Point)),
        Some(parse_quote!(super::super::app::models::Order)),
      ],
      scope: parse_quote!(super::super::Scope),
    },
    Asked {
      hook: "Point".into(),
      module: Some("geo".into()),
      paths: vec![Some(parse_quote!(super::app::models::Order))],
      scope: parse_quote!(super::Scope),
    },
    Asked {
      hook: "program".into(),
      module: None,
      // A scalar has no Rust item, so no path reaches one.
      paths: vec![Some(parse_quote!(self::app::User)), None],
      scope: parse_quote!(self::Scope),
    },
  ];
  assert_eq!(asked, expected);
}

#[test]
fn a_modules_description_is_its_docs() {
  let analysis = analyze(&[(
    "schema.graphqlx",
    "\"\"\"\nMoney things.\nAnd more.\n\"\"\"\nmod money {\n  scalar Money\n}\n",
  )]);
  let file = parsed(&generate_with(&Markers::new(waive_query_root()), &analysis));
  let app = module(&file.items, "app");
  let money = module(content(app), "money");
  assert_eq!(docs(&money.attrs), [" Money things.", " And more."]);
  assert_eq!(shapes(content(money)), ["struct MoneyMarker"]);
  // A package's module, and a module no `mod` declares, has no description.
  assert!(docs(&app.attrs).is_empty());
}

#[test]
fn a_description_that_holds_a_control_stays_an_escaped_attribute() {
  // rustc refuses a bidi control written out in a comment: a description line that holds one is
  // `#[doc = "…"]`, escaped, as one that holds a carriage return is.
  let analysis = analyze(&[(
    "schema.graphqlx",
    concat!(
      "\"\"\"\nsafe\u{202e}unsafe\nan \u{2066}isolate\u{2069}\nplain\n\"\"\"\n",
      "mod money {\n  scalar Money\n}\n",
    ),
  )]);
  let output = generate_with(&Markers::new(waive_query_root()), &analysis);
  let text = output.file().expect("a file");
  assert!(
    text.contains("    #[doc = \" safe\\u{202e}unsafe\"]\n"),
    "{text}"
  );
  assert!(
    text.contains("    #[doc = \" an \\u{2066}isolate\\u{2069}\"]\n"),
    "{text}"
  );
  assert!(text.contains("    /// plain\n"), "{text}");
  assert!(crate::print::lexer::lex(text).is_some(), "{text}");
  let file = parsed(&output);
  let money = module(content(module(&file.items, "app")), "money");
  assert_eq!(
    docs(&money.attrs),
    [
      " safe\u{202e}unsafe",
      " an \u{2066}isolate\u{2069}",
      " plain"
    ]
  );
}

#[test]
fn a_keyword_of_rust_2024_is_written_raw() {
  // syn reads `gen` as an identifier, and Rust 2024, the output's edition, reserves it.
  let analysis = analyze(&[("schema.graphqlx", "mod gen {\n  scalar Money\n}\n")]);
  let output = generate_with(&Markers::new(waive_query_root()), &analysis);
  let file = parsed(&output);
  let app = module(&file.items, "app");
  assert_eq!(shapes(content(app)), ["mod r#gen"]);
  let text = output.file().expect("a file");
  assert!(text.contains("pub mod r#gen {"), "{text}");
}

#[test]
fn the_scope_marker_is_published_as_prettyplease_prints_it() {
  // smear-codegen's own item carries the punctuation and the escaped literals prettyplease writes,
  // so prettyplease's text lexes back to its tokens exactly: it keeps its formatting, under any
  // scope name.
  for options in [
    CodegenOptions::new(),
    CodegenOptions::new().with_scope(format_ident!("Nullness")),
  ] {
    let scope = syn::Item::Enum(super::scope_item(&options));
    let tokens = quote::ToTokens::to_token_stream(&scope);
    assert_eq!(
      crate::print::item(&scope, &tokens, 0),
      crate::print::pretty(&scope, 0),
      "{tokens}"
    );
  }
}

#[test]
fn a_name_no_raw_identifier_spells_is_renamed_not_refused() {
  // A package named so that no identifier, raw or not, spells it was refused ("this release writes
  // no Rust name for this module"): it is written with a `_` after it now.
  for (name, spelled) in [
    ("crate", "crate_"),
    ("self", "self_"),
    ("super", "super_"),
    ("_", "__"),
    ("Self", "self_"),
    ("type", "r#type"),
  ] {
    let root: Package<&str> = Package::new(name, Layout::Flat, Tier::Std)
      .with_files([SourceFile::new("schema.graphqlx", "scalar A\n")]);
    let analysis = analyze_packages(&root, &[], &Limits::new(), &Options::new());
    let output = generate_with(&Markers::new(waive_query_root()), &analysis);
    let file = output
      .file()
      .unwrap_or_else(|| panic!("{name}: {:#?}", output.diagnostics()));
    assert!(file.contains(&format!("pub mod {spelled} {{")), "{file}");
    syn::parse_file(file).expect("the file parses");
  }

  // A type's item, on the paths to it: `Self` is `Self_`.
  let analysis = analyze(&[("schema.graphqlx", "type Self { a: Int }\n")]);
  let (tables, _) = begin(&analysis, &waive_query_root());
  let model = analysis.model();
  let def = model
    .lookup(Namespace::Type, "^::app::Self")
    .expect("the type");
  let path = tables.tree().path_to(model, None, def).expect("a path");
  assert_eq!(
    quote::ToTokens::to_token_stream(&path).to_string(),
    "self :: app :: Self_"
  );
}

#[test]
fn two_names_one_spelling_reaches_are_refused() {
  // A renamed `self` meets a sibling `self_`, and `FooBar` and `foo_bar` are one module in
  // snake_case, which the file would write twice.
  for (one, other, spelled) in [("self", "self_", "self_"), ("FooBar", "foo_bar", "foo_bar")] {
    let root: Package<&str> = Package::new("app", Layout::Flat, Tier::Std)
      .with_files([SourceFile::new("schema.graphqlx", "scalar A\n")])
      .with_dependencies([one, other]);
    let packages: Vec<Package<&str>> = [one, other]
      .into_iter()
      .map(|name| {
        Package::new(name, Layout::Flat, Tier::Std)
          .with_files([SourceFile::new("lib.graphqlx", "scalar B\n")])
      })
      .collect();
    let analysis = analyze_packages(&root, &packages, &Limits::new(), &Options::new());
    let output = generate_with(&Markers::new(waive_query_root()), &analysis);
    let refused: Vec<String> = output
      .diagnostics()
      .iter()
      .filter(|diagnostic| diagnostic.code() == DiagnosticKind::NameCollision.code())
      .map(ToString::to_string)
      .collect();
    assert_eq!(refused.len(), 1, "{:#?}", output.diagnostics());
    assert!(
      refused[0].contains(&format!("is spelled `{spelled}` in Rust")),
      "{}",
      refused[0]
    );
    assert!(output.file().is_none());
  }

  // A module's child module and its item share Rust's namespace: a directory `foo` beside a type
  // `foo`.
  let root: Package<&str> = Package::new("app", Layout::Directory, Tier::Std).with_files([
    SourceFile::new("schema.graphqlx", "type foo { a: Int }\n"),
    SourceFile::new("foo/a.graphqlx", "scalar A\n"),
  ]);
  let analysis = analyze_packages(&root, &[], &Limits::new(), &Options::new());
  let (_, reported) = begin(&analysis, &waive_query_root());
  let refused: Vec<String> = reported
    .iter()
    .filter(|diagnostic| diagnostic.code() == DiagnosticKind::NameCollision.code())
    .map(ToString::to_string)
    .collect();
  assert_eq!(refused.len(), 1, "{reported:#?}");
  assert!(
    refused[0].contains("is spelled `foo` in Rust"),
    "{}",
    refused[0]
  );

  // Codex's case: a raw spelling is the name it spells, a scope `r#foo` beside the package `foo`.
  let root: Package<&str> = Package::new("foo", Layout::Flat, Tier::Std)
    .with_files([SourceFile::new("schema.graphqlx", "scalar A\n")]);
  let analysis = analyze_packages(&root, &[], &Limits::new(), &Options::new());
  let (_, reported) = begin(
    &analysis,
    &waive_query_root().with_scope(syn::parse_quote!(r#foo)),
  );
  let refused: Vec<String> = reported
    .iter()
    .filter(|diagnostic| diagnostic.code() == DiagnosticKind::ModelError.code())
    .map(ToString::to_string)
    .collect();
  assert_eq!(refused.len(), 1, "{reported:#?}");
  assert!(
    refused[0].contains("which the scope marker is spelled"),
    "{}",
    refused[0]
  );

  // The scope marker holds its name at the file's root, beside each package's module.
  let analysis = analyze(&[("schema.graphqlx", "scalar A\n")]);
  let (_, reported) = begin(
    &analysis,
    &waive_query_root().with_scope(format_ident!("app")),
  );
  let refused: Vec<String> = reported
    .iter()
    .filter(|diagnostic| diagnostic.code() == DiagnosticKind::ModelError.code())
    .map(ToString::to_string)
    .collect();
  assert_eq!(refused.len(), 1, "{reported:#?}");
  assert!(
    refused[0].contains("which the scope marker is spelled"),
    "{}",
    refused[0]
  );
}

#[test]
fn a_scope_marker_not_in_nfc_is_refused_at_the_root_package() {
  use proc_macro2::{Ident, Span};
  let analysis = analyze(&[("schema.graphqlx", "scalar Money\n")]);
  let root = super::package_source(analysis.model(), analysis.model().root_package());
  let name = |text: &str, raw: bool| {
    if raw {
      Ident::new_raw(text, Span::call_site())
    } else {
      Ident::new(text, Span::call_site())
    }
  };
  for raw in [false, true] {
    // Decomposed: rustc hands a macro the NFC name, so the marker cannot be published as named.
    let output = generate(
      &analysis,
      &waive_query_root().with_scope(name("cafe\u{301}", raw)),
    );
    assert!(
      output.diagnostics().iter().any(|diagnostic| {
        diagnostic.code() == DiagnosticKind::ModelError.code()
          && diagnostic.primary() == root
          && diagnostic
            .to_string()
            .contains("not in Unicode normalization form C")
      }),
      "raw {raw}: {:#?}",
      output.diagnostics()
    );
    assert!(output.file().is_none(), "raw {raw}");

    // Composed: published, as the marker's name.
    let output = generate(
      &analysis,
      &waive_query_root().with_scope(name("caf\u{e9}", raw)),
    );
    let file = parsed(&output);
    let Some(syn::Item::Enum(scope)) = file.items.first() else {
      panic!("raw {raw}: no scope marker: {:#?}", file.items);
    };
    assert_eq!(
      scope.ident.to_string(),
      if raw { "r#caf\u{e9}" } else { "caf\u{e9}" },
      "raw {raw}"
    );
  }
}

#[test]
fn whose_at_reads_back_each_path() {
  let analysis = analyze_all(&[
    (
      "app",
      "type User { n: Int }\nmod a { mod b { type User { n: Int } } }\n",
    ),
    (
      "geo",
      "type Point { n: Int }\nmod a { type Point { n: Int } }\n",
    ),
  ]);
  let model = analysis.model();
  let (tables, _) = begin(&analysis, &waive_query_root());
  let tree = tables.tree();
  let index = tree.index(model, tables.names());

  let modules: Vec<_> = model
    .modules()
    .into_iter()
    .filter(|&module| tree.module_name(module).is_some())
    .map(Some)
    .chain([None])
    .collect();
  let mut read = 0;
  for def in model.defs() {
    let Some(name) = tables.rust_name(def) else {
      continue;
    };
    for &from in &modules {
      let path = tree.path_to(model, from, def).expect("a path");
      assert_eq!(
        index.whose_at(model, from, &path),
        Some((Whose::Def(def), 0)),
        "{path:?}"
      );
      read += 1;
    }
    let own = Some(model.def(def).module());
    assert_eq!(
      index.whose_at(model, own, &parse_quote!(#name)),
      Some((Whose::Def(def), 0))
    );
    assert_eq!(
      index.whose_at(model, own, &parse_quote!(#name<u8>)),
      Some((Whose::Def(def), 0))
    );
    assert_eq!(index.whose_at(model, None, &parse_quote!(#name)), None);
  }
  assert_eq!(read, 4 * modules.len());

  let app = Some(model.package(model.root_package()).root_module());
  for path in [
    parse_quote!(crate::app::User),
    parse_quote!(::app::User),
    parse_quote!(super::super::app::User),
    parse_quote!(super::app),
    parse_quote!(User::User),
  ] {
    assert_eq!(index.whose_at(model, app, &path), None, "{path:?}");
  }
}
