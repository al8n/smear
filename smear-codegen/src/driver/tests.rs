use quote::format_ident;
use smear_compiler::graphqlx::{
  Analysis, Def, Diagnostic, DiagnosticKind as SmearKind, Layout, Limits, Namespace, Options,
  Package, SourceFile, Tier, analyze as analyze_packages, schema,
};
use syn::parse_quote;
use tokora::diagnostic::{Code, Diagnose, Location, Severity};
use vitrina_codegen::{FieldIdent, FieldModel, ItemModel, StructModel, StructShape};

use crate::{
  Base, BaseNames, CodegenOptions, DiagnosticKind, GenCx, Generator, Item, Items, Output, Position,
  RustType,
  build::Schema,
  test_support::{Markers, analyze, analyze_with_base, begin, generate, generate_with, walk},
  walk::{Disposition, Kind},
};

/// The options that waive the query root a library has not.
fn waive_query_root() -> CodegenOptions {
  CodegenOptions::new().with_waived([schema::MISSING_QUERY_ROOT_OPERATION_TYPE])
}

/// The whole of the root package's package source: where `analysis-not-ok` stands.
fn root_package_source(analysis: &Analysis) -> Location {
  let model = analysis.model();
  let source = model
    .package(model.root_package())
    .sources()
    .into_iter()
    .next()
    .expect("every package has its package source");
  Location::entire(source.get())
}

/// The location of the root package's type `name`.
fn type_location(analysis: &Analysis, name: &str) -> Location {
  let model = analysis.model();
  let def = model
    .lookup(Namespace::Type, format!("^::app::{name}"))
    .unwrap_or_else(|| panic!("no type `{name}`"));
  model.def(def).location()
}

/// The one diagnostic `output` holds, which must be `analysis-not-ok` at the root package's
/// package source, with no file: its help.
fn refused(analysis: &Analysis, output: &Output) -> String {
  assert!(output.file().is_none(), "a file was written");
  let listed: Vec<_> = output.diagnostics().iter().collect();
  assert_eq!(listed.len(), 1, "{listed:#?}");
  let diagnostic = listed[0];
  assert_eq!(diagnostic.code(), DiagnosticKind::AnalysisNotOk.code());
  assert_eq!(diagnostic.severity(), Severity::Error);
  assert_eq!(diagnostic.primary(), root_package_source(analysis));
  diagnostic.help().expect("a help").to_owned()
}

/// Whether `output` holds a diagnostic of `code` at `at`.
fn reports(output: &Output, code: Code, at: Location) -> bool {
  output
    .diagnostics()
    .iter()
    .any(|diagnostic| diagnostic.code() == code && diagnostic.primary() == at)
}

#[test]
fn an_unwaived_error_is_analysis_not_ok_and_writes_nothing() {
  // A code outside the class: the help says to correct the schema.
  let analysis = analyze(&[("schema.graphqlx", "type Query { a: Missing }\n")]);
  let help = refused(&analysis, &generate(&analysis, &CodegenOptions::new()));
  assert!(help.contains("smear::schema::undefined-type"), "{help}");
  assert!(help.contains("correct the schema"), "{help}");
  assert!(!help.contains("CodegenOptions::with_waived"), "{help}");
}

#[test]
fn a_library_without_a_query_root_generates_once_the_code_is_waived() {
  let analysis = analyze(&[("schema.graphqlx", "scalar Money\n")]);
  let help = refused(&analysis, &generate(&analysis, &CodegenOptions::new()));
  assert!(
    help.contains("smear::schema::missing-query-root-operation-type"),
    "{help}"
  );
  assert!(help.contains("CodegenOptions::with_waived"), "{help}");

  let output = generate(&analysis, &waive_query_root());
  assert!(
    output.diagnostics().is_empty(),
    "{:#?}",
    output.diagnostics()
  );
  assert!(output.file().is_some());
}

#[test]
fn a_generator_runs_as_a_trait_object() {
  // The trait has no generic method, so a downstream may hold its generator as `dyn Generator`.
  let analysis = analyze(&[("schema.graphqlx", "scalar Money\n")]);
  let base = crate::Base::new(waive_query_root());
  let generator: &dyn Generator<Options = CodegenOptions> = &base;
  assert!(generate_with(generator, &analysis).file().is_some());
}

#[test]
fn a_union_member_of_any_kind_is_a_variant() {
  let analysis = analyze(&[("schema.graphqlx", "input In { a: Int }\nunion U = In\n")]);
  let output = generate(&analysis, &waive_query_root());
  assert!(
    output.diagnostics().is_empty(),
    "{:#?}",
    output.diagnostics()
  );
  let file = output.file().expect("a file");
  assert!(
    file.contains("pub enum U") && file.contains("In(super::app::In)"),
    "{file}"
  );
}

#[test]
fn a_truncated_list_is_analysis_not_ok_whatever_is_waived() {
  let root: Package<&str> = Package::new("app", Layout::Flat, Tier::Std)
    .with_files([SourceFile::new("schema.graphqlx", "scalar Money\n")]);
  let limits = Limits::new().with_max_diagnostics(0);
  let analysis = analyze_packages(&root, &[], &limits, &Options::new());
  assert!(analysis.diagnostics().truncated());
  assert!(analysis.diagnostics().is_empty());

  // Every code of smear's catalogue waived, the dropped one among them.
  let every = SmearKind::ALL
    .iter()
    .map(SmearKind::code)
    .chain(schema::ALL.iter().copied());
  let options = CodegenOptions::new().with_waived(every);
  let help = refused(&analysis, &generate(&analysis, &options));
  assert!(help.contains("Limits::max_diagnostics"), "{help}");
}

/// Waives every code `analysis` reports, generates, and asserts that the waiver of `code` was not
/// honoured.
fn not_honoured(analysis: &Analysis, code: Code) {
  assert!(
    analysis
      .diagnostics()
      .iter()
      .any(|diagnostic| diagnostic.code() == code),
    "the analysis does not report `{code}`: {:#?}",
    analysis.diagnostics()
  );
  let options =
    CodegenOptions::new().with_waived(analysis.diagnostics().iter().map(Diagnose::code));
  let help = refused(analysis, &generate(analysis, &options));
  assert!(help.contains(code.as_str()), "{help}");
  assert!(help.contains("honours no waiver"), "{help}");
}

#[test]
fn a_code_outside_the_waivable_class_cannot_be_waived() {
  // A syntax error: the parser's family, whatever its rule.
  let analysis = analyze(&[("schema.graphqlx", "type Query {\n")]);
  let syntax = analysis
    .diagnostics()
    .iter()
    .map(Diagnose::code)
    .find(|code| code.as_str().starts_with("smear::syntax::"))
    .expect("a syntax error");
  not_honoured(&analysis, syntax);

  // A directory that is no Name: what its files declare is not collected.
  let root: Package<&str> = Package::new("app", Layout::Directory, Tier::Std)
    .with_files([SourceFile::new("my-dir/a.graphqlx", "scalar A\n")]);
  let analysis = analyze_packages(&root, &[], &Limits::new(), &Options::new());
  not_honoured(&analysis, SmearKind::InvalidDirectoryName.code());

  // A bound passed: nothing after the first definition past it is collected.
  let root: Package<&str> = Package::new("app", Layout::Flat, Tier::Std)
    .with_files([SourceFile::new("schema.graphqlx", "scalar A\nscalar B\n")]);
  let limits = Limits::new().with_max_definitions(1);
  let analysis = analyze_packages(&root, &[], &limits, &Options::new());
  not_honoured(&analysis, SmearKind::ResourceLimit.code());

  // A where-predicate whose left side names nothing: name resolution drops it whole, and keeps no
  // occurrence of it, so the generic scalar would generate as if it had no bound.
  let analysis = analyze(&[("schema.graphqlx", "scalar Token<T> where Missing: MapKey\n")]);
  not_honoured(&analysis, schema::UNDEFINED_TYPE);

  // A default an instantiation does not fit: it keeps no unresolved value, so a metadata input
  // object and a directive would generate as if nothing were refused.
  let analysis = analyze(&[(
    "schema.graphqlx",
    "input Range<T = Int> { max: T = 10 }\ndirective @d(r: Range<String>) on OBJECT\n",
  )]);
  not_honoured(&analysis, schema::INVALID_DEFAULT_VALUE);

  // A construct of Z the analyzer gives no meaning yet, an object field's default: nothing of it
  // is declared.
  let analysis = analyze(&[("schema.graphqlx", "type Query { a: Int = 1 }\n")]);
  not_honoured(&analysis, SmearKind::UnknownItem.code());

  // What the model keeps and the generator has no item for: an enum with a type parameter, and a `@oneOf`
  // field that is non-null, as written and as an instantiation gives it.
  let analysis = analyze(&[("schema.graphqlx", "enum E<T> { A }\n")]);
  not_honoured(&analysis, SmearKind::GenericEnum.code());
  let analysis = analyze(&[("schema.graphqlx", "input C @oneOf { x: Int! }\n")]);
  not_honoured(&analysis, schema::ONE_OF_FIELD_NOT_NULLABLE);
  let analysis = analyze(&[(
    "schema.graphqlx",
    "input Choice<T> @oneOf { x: T }\ninput Holder { pick: Choice<Int!> }\n",
  )]);
  not_honoured(&analysis, schema::ONE_OF_FIELD_NOT_NULLABLE);
}

#[test]
fn generation_is_deterministic() {
  let app: Package<&str> = Package::new("app", Layout::Flat, Tier::Std)
    .with_files([SourceFile::new("schema.graphqlx", "scalar App\n")])
    .with_dependencies(["geo", "units"]);
  let geo: Package<&str> = Package::new("geo", Layout::Flat, Tier::Std)
    .with_files([SourceFile::new("geo.graphqlx", "scalar Point\n")]);
  let units: Package<&str> = Package::new("units", Layout::Flat, Tier::Std)
    .with_files([SourceFile::new("units.graphqlx", "scalar Meter\n")]);
  let markers = Markers::new(waive_query_root());

  let file = |dependencies: &[Package<&str>]| -> String {
    let analysis = analyze_packages(&app, dependencies, &Limits::new(), &Options::new());
    let output = generate_with(&markers, &analysis);
    output
      .file()
      .unwrap_or_else(|| panic!("no file: {:#?}", output.diagnostics()))
      .to_owned()
  };
  let first = file(&[geo.clone(), units.clone()]);
  assert_eq!(file(&[geo.clone(), units.clone()]), first, "a second run");
  assert_eq!(file(&[units, geo]), first, "the dependencies permuted");
  for module in ["pub mod app", "pub mod geo", "pub mod units"] {
    assert!(first.contains(module), "no `{module}` in:\n{first}");
  }
}

#[test]
fn an_error_anywhere_writes_no_file() {
  let analysis = analyze(&[("schema.graphqlx", "interface Node<T> { v: T }\n")]);
  let output = generate(&analysis, &waive_query_root());
  assert!(
    reports(
      &output,
      DiagnosticKind::Unsupported.code(),
      type_location(&analysis, "Node")
    ),
    "{:#?}",
    output.diagnostics()
  );
  assert!(output.file().is_none());
}

#[test]
fn a_type_with_no_item_is_unsupported_where_it_is_named() {
  // Each names, at a position, a definition the output does not hold: an input object left out for
  // the `TypeRef` it can hold, or one of `core`'s own.
  let phantom = "input Binding { t: TypeRef }\n\
                 directive @tag<T> on INPUT_OBJECT\n\
                 input Empty<T> @tag<T> { n: Int }\n";
  let cases: [(String, &[&str]); 4] = [
    (
      String::from(
        "input WithRef { t: TypeRef }\n\
         scalar Ref<T> @extern(lang: \"rust\", type: \"::std::vec::Vec\")\n\
         type Query { ok: Int  lost: Ref<WithRef>! }\n",
      ),
      &["lost: Ref<WithRef>!"],
    ),
    (
      format!("{phantom}input Phantom {{ ok: Int  e: Empty<Binding> }}\n"),
      &["e: Empty<Binding>"],
    ),
    (
      String::from("type Query { t: Tier  m: __Type }\n"),
      &["t: Tier", "m: __Type"],
    ),
    (
      format!("{phantom}input Page<A = Int, T = Empty<Binding>> {{ n: Int }}\n"),
      &["T = Empty<Binding>"],
    ),
  ];
  for (text, lost) in cases {
    let analysis = analyze(&[("schema.graphqlx", &text)]);
    assert!(
      analysis
        .diagnostics()
        .iter()
        .all(|diagnostic| diagnostic.code() == schema::MISSING_QUERY_ROOT_OPERATION_TYPE),
      "{text}: {:#?}",
      analysis.diagnostics()
    );
    let output = generate(&analysis, &waive_query_root());
    assert!(output.file().is_none(), "{text}");
    let errors: Vec<_> = output
      .diagnostics()
      .iter()
      .filter(|diagnostic| diagnostic.severity() == Severity::Error)
      .collect();
    assert_eq!(errors.len(), lost.len(), "{text}: {errors:#?}");
    for position in lost {
      let start = text.find(position).expect("in the schema");
      let within = start..start + position.len();
      assert!(
        errors.iter().any(|error| {
          error.code() == DiagnosticKind::Unsupported.code()
            && error
              .primary()
              .span()
              .is_some_and(|span| within.contains(&span.start()))
            && error.help().is_some_and(|help| help.contains("@repr("))
        }),
        "`{position}` in {text}: {errors:#?}"
      );
    }
  }
}

/// A generator whose `rust_type` answers `None` for the field `lost`, after an error of its own when
/// it is `loud`.
struct Losing {
  options: CodegenOptions,
  loud: bool,
}

impl Generator for Losing {
  type Options = CodegenOptions;

  fn options(&self) -> &CodegenOptions {
    &self.options
  }

  fn rust_type(&self, cx: &mut GenCx<'_, '_>, at: Position<'_>) -> Option<RustType> {
    if let Position::Member(member) = &at
      && member.name() == "lost"
    {
      if self.loud {
        let kind = DiagnosticKind::UnmappedType;
        cx.report(
          Diagnostic::builder(kind.code(), member.location())
            .severity(kind.severity())
            .message("the generator's own error")
            .build(),
        );
      }
      return None;
    }
    cx.default_rust_type(self, at)
  }
}

#[test]
fn a_type_a_hook_drops_in_silence_is_a_model_error_at_the_field() {
  let text = "type Point { x: Int  lost: Int  also: Int }\n";
  let analysis = analyze(&[("schema.graphqlx", text)]);
  let field = {
    let model = analysis.model();
    let point = model
      .lookup(Namespace::Type, "^::app::Point")
      .expect("`Point` is defined");
    model
      .def(point)
      .fields()
      .into_iter()
      .map(|id| model.member(id))
      .find(|member| member.name() == "lost")
      .expect("the field `lost`")
      .location()
  };
  for (loud, kind) in [
    (false, DiagnosticKind::ModelError),
    // The generator's own error explains what is missing, and stands alone.
    (true, DiagnosticKind::UnmappedType),
  ] {
    let generator = Losing {
      options: waive_query_root(),
      loud,
    };
    let output = generate_with(&generator, &analysis);
    assert!(output.file().is_none(), "loud {loud}");
    assert_eq!(output.diagnostics().len(), 1, "{:#?}", output.diagnostics());
    assert!(
      reports(&output, kind.code(), field),
      "loud {loud}: {:#?}",
      output.diagnostics()
    );
  }
}

#[test]
fn every_struct_of_the_goldens_has_a_field_for_each_member() {
  let directory = std::path::Path::new(env!("CARGO_MANIFEST_DIR")).join("tests/golden");
  let mut structs = 0;
  for entry in std::fs::read_dir(directory).expect("the goldens' directory") {
    let path = entry.expect("an entry").path();
    if path
      .extension()
      .is_none_or(|extension| extension != "graphqlx")
    {
      continue;
    }
    let text = std::fs::read_to_string(&path).expect("a schema");
    let options = waive_query_root();
    let analysis = analyze_with_base(&[("schema.graphqlx", &text)], &options);
    let output = generate(&analysis, &options);
    let file = output
      .file()
      .unwrap_or_else(|| panic!("{}: {:#?}", path.display(), output.diagnostics()));
    let file = syn::parse_file(file).expect("the file parses");

    let model = analysis.model();
    let (tables, _) = begin(&analysis, &options);
    for id in model.defs() {
      let def = model.def(id);
      let members = match tables.disposition(id) {
        Disposition::Emit(Kind::Object) => def.fields().into_iter().count(),
        Disposition::Emit(Kind::InputObject { one_of: false }) => {
          def.input_fields().into_iter().count()
        }
        _ => continue,
      };
      let name = tables.rust_name(id).expect("a Rust name");
      // The items of the definition's own module.
      let below = model.module(def.module()).path().iter();
      let below = below.map(|&segment| model.name(segment));
      let module = ["app"]
        .into_iter()
        .chain(below)
        .fold(file.items.as_slice(), |items, name| {
          let found = items.iter().find_map(|item| match item {
            syn::Item::Mod(module) if module.ident == name => module.content.as_ref(),
            _ => None,
          });
          found.map_or(&[][..], |(_, items)| items.as_slice())
        });
      let item = module
        .iter()
        .find_map(|item| match item {
          syn::Item::Struct(item) if item.ident == *name => Some(item),
          _ => None,
        })
        .unwrap_or_else(|| panic!("{}: no struct `{name}`", path.display()));
      // A generic struct holds its parameters in one field more.
      let marker = usize::from(def.type_params().next().is_some());
      assert_eq!(
        item.fields.len(),
        members + marker,
        "{}: `{name}`",
        path.display()
      );
      structs += 1;
    }
  }
  assert!(structs > 0, "the goldens hold structs");
}

/// A generator whose `extra_items` returns, for each scalar, a struct with a field vitrina
/// reserves the name of.
struct Reserved {
  options: CodegenOptions,
}

impl Generator for Reserved {
  type Options = CodegenOptions;

  fn options(&self) -> &CodegenOptions {
    &self.options
  }

  fn extra_items(&self, _cx: &mut GenCx<'_, '_>, def: Def<'_>) -> Items {
    let model = StructModel::new(format_ident!("{}Extra", def.name()), StructShape::Named)
      .with_field(FieldModel::new(
        FieldIdent::Named(format_ident!("__vitrina_x")),
        parse_quote!(u8),
      ));
    Items::new().with(Item::model(def.location(), ItemModel::Struct(model)))
  }
}

#[test]
fn a_model_error_is_reported_at_the_definition() {
  let analysis = analyze(&[("schema.graphqlx", "scalar S\n")]);
  let generator = Reserved {
    options: waive_query_root(),
  };
  let output = generate_with(&generator, &analysis);
  assert!(
    reports(
      &output,
      DiagnosticKind::ModelError.code(),
      type_location(&analysis, "S")
    ),
    "{:#?}",
    output.diagnostics()
  );
  assert!(output.file().is_none());
}

#[test]
fn every_unresolved_shape_is_reported_where_it_stands() {
  // An analysis that is not ok, walked as a waiver that let it through would leave it: each
  // unresolved type, value and directive is `unresolved`, on a scalar and on a directive definition
  // too, which emit no item and reach no hook of the base; a tree that holds an unresolved type is
  // reported at that type alone.
  let text = "type Query { ok: Int }\n\
              scalar Token<T = [Missing]>\n\
              directive @tag(x: Int = \"bad\") on OBJECT\n\
              scalar Tagged @nowhere\n";
  let analysis = analyze(&[("schema.graphqlx", text)]);
  let reported = walk(&analysis, &waive_query_root());
  let spots: Vec<usize> = reported
    .iter()
    .filter(|diagnostic| diagnostic.code() == DiagnosticKind::Unresolved.code())
    .map(|diagnostic| {
      diagnostic
        .primary()
        .span()
        .map_or(usize::MAX, |span| span.start())
    })
    .collect();
  let at = |needle: &str| text.find(needle).expect("in the schema");
  assert_eq!(
    spots,
    [at("Missing"), at("\"bad\""), at("nowhere")],
    "{reported:#?}"
  );
}

/// A generator whose `extra_items` returns, for each scalar, the item `item` makes.
struct Hooked {
  options: CodegenOptions,
  item: fn() -> syn::Item,
}

impl Generator for Hooked {
  type Options = CodegenOptions;

  fn options(&self) -> &CodegenOptions {
    &self.options
  }

  fn extra_items(&self, _cx: &mut GenCx<'_, '_>, def: Def<'_>) -> Items {
    Items::new().with(Item::syn(def.location(), (self.item)()))
  }
}

/// The items of the `pub mod app` of `output`'s file, which must have been written, each as its
/// tokens' text.
fn app_items(output: &Output) -> Vec<String> {
  let file = output
    .file()
    .unwrap_or_else(|| panic!("no file: {:#?}", output.diagnostics()));
  let parsed = syn::parse_file(file).expect("the file parses");
  parsed
    .items
    .iter()
    .find_map(|item| match item {
      syn::Item::Mod(module) if module.ident == "app" => module.content.as_ref(),
      _ => None,
    })
    .expect("a `pub mod app`")
    .1
    .iter()
    .map(|item| quote::ToTokens::to_token_stream(item).to_string())
    .collect()
}

#[test]
fn an_item_syn_holds_as_verbatim_is_kept_as_written() {
  // syn 3 keeps a grouped import of absolute paths as `Item::Verbatim`: the item is laid out from
  // its tokens, and the file holds it whole.
  let item = || -> syn::Item {
    parse_quote!(
      use {::core::fmt, ::core::mem};
    )
  };
  assert!(matches!(item(), syn::Item::Verbatim(_)), "{:?}", item());
  let analysis = analyze(&[("schema.graphqlx", "scalar S\n")]);
  let generator = Hooked {
    options: waive_query_root(),
    item,
  };
  let output = generate_with(&generator, &analysis);
  let written = quote::ToTokens::to_token_stream(&item()).to_string();
  assert_eq!(app_items(&output), std::slice::from_ref(&written));
  let file = output.file().expect("a file");
  assert!(
    file.contains("\n    use { ::core::fmt, ::core::mem };\n"),
    "{file}"
  );
}

#[test]
fn a_type_syn_holds_as_verbatim_is_kept_as_written() {
  // `unsafe<'a> &'a u8` is a `Type::Verbatim`, which prettyplease 0.3.0 panics on, in a hook's
  // item and in a vitrina model's field alike.
  let analysis = analyze(&[("schema.graphqlx", "scalar S\n")]);
  let generator = Hooked {
    options: waive_query_root(),
    item: || {
      parse_quote!(
        type T = unsafe<'a> &'a u8;
      )
    },
  };
  let output = generate_with(&generator, &analysis);
  assert_eq!(app_items(&output).len(), 1, "{:#?}", output.diagnostics());
  let file = output.file().expect("a file");
  assert!(
    file.contains("\n    type T = unsafe<'a> &'a u8;\n"),
    "{file}"
  );

  // vitrina's struct, and each item that names the field's type, are laid out from their tokens;
  // its impls that do not name it are printed, and prettyplease's `<'a` and `&'a` stand, a mark
  // before a lifetime being `Alone` for rustc and `quote!` alike.
  let output = generate_with(
    &Modelled {
      options: waive_query_root(),
    },
    &analysis,
  );
  let file = output.file().expect("a file");
  assert!(
    file.contains("\n    struct SHeld { held: unsafe<'a> &'a u8, }\n"),
    "{file}"
  );
  for printed in [
    concat!(
      "\n    impl ::vitrina::Viewable for SHeld {\n",
      "        type View<'a> = &'a Self where Self: 'a;\n",
    ),
    "\n    impl ::vitrina::ViewableMut for SHeld {\n",
    "\n    impl ::vitrina::ConstViewable for SHeld {\n",
  ] {
    assert!(file.contains(printed), "{file}");
  }
  syn::parse_file(file).expect("the file parses");
}

/// A generator whose `extra_items` returns, for each scalar, a vitrina struct with a field of a
/// type syn keeps as `Verbatim`.
struct Modelled {
  options: CodegenOptions,
}

impl Generator for Modelled {
  type Options = CodegenOptions;

  fn options(&self) -> &CodegenOptions {
    &self.options
  }

  fn extra_items(&self, _cx: &mut GenCx<'_, '_>, def: Def<'_>) -> Items {
    let model = StructModel::new(format_ident!("{}Held", def.name()), StructShape::Named)
      .with_field(FieldModel::new(
        FieldIdent::Named(format_ident!("held")),
        syn::parse_str("unsafe<'a> &'a u8").expect("a type"),
      ));
    Items::new().with(Item::model(def.location(), ItemModel::Struct(model)))
  }
}

#[test]
fn an_item_whose_tokens_do_not_parse_is_refused_at_its_definition() {
  // A hook may build a `Verbatim` node of any tokens, which prettyplease would panic on: it is
  // refused before the file is printed.
  let analysis = analyze(&[("schema.graphqlx", "scalar S\n")]);
  let generator = Hooked {
    options: waive_query_root(),
    item: || syn::Item::Verbatim(quote::quote!(this is not an item)),
  };
  let output = generate_with(&generator, &analysis);
  assert!(
    reports(
      &output,
      DiagnosticKind::ModelError.code(),
      type_location(&analysis, "S")
    ),
    "{:#?}",
    output.diagnostics()
  );
  assert!(output.file().is_none());
}

#[test]
fn an_item_prettyplease_panics_on_is_kept_as_written() {
  // No node of the item is `Verbatim`, since syn keeps a macro's body as tokens, and prettyplease
  // reads `vec!`'s body again, meets rules it cannot print, and panics. The panic is
  // caught, and the item kept as written; so is a `macro_rules!` whose rules prettyplease cannot
  // read, at any depth.
  let analysis = analyze(&[("schema.graphqlx", "scalar S\n")]);
  for item in [
    (|| {
      parse_quote!(
        fn f() -> Vec<i32> {
          vec![{
            macro_rules! bad { oops }
            0
          }]
        }
      )
    }) as fn() -> syn::Item,
    || {
      parse_quote!(
        mod nested {
          fn f() {
            macro_rules! m { x }
          }
        }
      )
    },
  ] {
    let output = generate_with(
      &Hooked {
        options: waive_query_root(),
        item,
      },
      &analysis,
    );
    let written = quote::ToTokens::to_token_stream(&item()).to_string();
    assert_eq!(app_items(&output), [written]);
  }
}

#[test]
fn an_item_prettyplease_prints_unfaithfully_is_kept_as_written() {
  // prettyplease drops a `thread_local!`'s last declaration when it has no `;`, so the text it
  // prints parses back to other tokens, and the item is kept as written, `K` with it.
  let analysis = analyze(&[("schema.graphqlx", "scalar S\n")]);
  let item = || -> syn::Item { parse_quote!(std::thread_local! { pub static K: u32 = 1 }) };
  let output = generate_with(
    &Hooked {
      options: waive_query_root(),
      item,
    },
    &analysis,
  );
  let written = quote::ToTokens::to_token_stream(&item()).to_string();
  assert_eq!(app_items(&output), [written]);
  assert!(output.file().expect("a file").contains("static K"));
}

#[test]
fn an_item_prettyplease_prints_faithfully_is_printed_at_its_depth() {
  let analysis = analyze(&[("schema.graphqlx", "scalar S\n")]);
  let output = generate_with(
    &Hooked {
      options: waive_query_root(),
      item: || {
        parse_quote!(
          pub struct Pair {
            pub a: u8,
            pub b: &'static str,
          }
        )
      },
    },
    &analysis,
  );
  let file = output.file().expect("a file");
  assert!(
    file.contains(concat!(
      "pub mod app {\n",
      "    pub struct Pair {\n",
      "        pub a: u8,\n",
      "        pub b: &'static str,\n",
      "    }\n",
      "}\n",
    )),
    "{file}"
  );
}

#[test]
fn growth_is_refused_under_its_own_code() {
  let analysis = analyze(&[(
    "schema.graphqlx",
    "type Nest<T> { v: T\n  deeper: Nest<[T]> }\n",
  )]);
  let output = generate(&analysis, &waive_query_root());
  assert!(
    output
      .diagnostics()
      .iter()
      .any(|diagnostic| diagnostic.code() == SmearKind::UnboundedInstantiation.code()),
    "{:#?}",
    output.diagnostics()
  );
  assert!(output.file().is_none());
}

#[test]
fn a_group_with_no_delimiter_is_refused_at_its_definition() {
  // What a macro's `$e:expr` leaves: syn reads it grouped, and no source spells it. Parentheses in
  // its place are right or wrong by the grammar around them, so each item is refused, not
  // rewritten.
  let analysis = analyze(&[("schema.graphqlx", "scalar S\n")]);
  for item in [
    // An expression's: `4 * (1 + 2)`, or `4 * 1 + 2`.
    (|| {
      let group = proc_macro2::Group::new(proc_macro2::Delimiter::None, quote::quote!(1 + 2));
      parse_quote!(
        const X: u32 = 4 * #group;
      )
    }) as fn() -> syn::Item,
    // A type argument's, where `Array<(N)>` names no const parameter.
    || {
      let group = proc_macro2::Group::new(proc_macro2::Delimiter::None, quote::quote!(N));
      parse_quote!(
        pub type T = Array<#group>;
      )
    },
    // An attribute's value, where `#[doc = (concat!("x"))]` is no attribute.
    || {
      let group =
        proc_macro2::Group::new(proc_macro2::Delimiter::None, quote::quote!(concat!("x")));
      parse_quote!(
        #[doc = #group]
        pub struct D;
      )
    },
    // A macro's tokens.
    || {
      let group = proc_macro2::Group::new(proc_macro2::Delimiter::None, quote::quote!(1 + 2));
      parse_quote!(
        const Y: u32 = m!(4 * #group);
      )
    },
    // Codex's case: an item syn keeps as tokens, the name a derive reads wrapped in the group.
    // syn's cursor looks through it, so the items syn parses back hold no group: the tokens are
    // read before syn parses them.
    || {
      let group = proc_macro2::Group::new(proc_macro2::Delimiter::None, quote::quote!(S));
      syn::Item::Verbatim(quote::quote!(#[derive(Check)] struct #group;))
    },
  ] {
    let output = generate_with(
      &Hooked {
        options: waive_query_root(),
        item,
      },
      &analysis,
    );
    let at = type_location(&analysis, "S");
    assert!(
      output.diagnostics().iter().any(|diagnostic| {
        diagnostic.code() == DiagnosticKind::ModelError.code()
          && diagnostic.primary() == at
          && diagnostic
            .to_string()
            .contains("hold a group with no delimiter")
      }),
      "{:#?}",
      output.diagnostics()
    );
    assert!(output.file().is_none());
  }
}

#[test]
fn proc_macro2s_error_literal_is_refused_at_its_definition() {
  // Codex's case: proc-macro2 reads `(/*ERROR*/)` as a literal, which rustc reads as an empty
  // group. The tokens are read for it before syn parses them, a macro's body among them.
  let analysis = analyze(&[("schema.graphqlx", "scalar S\n")]);
  let output = generate_with(
    &Hooked {
      options: waive_query_root(),
      item: || syn::parse_str("m!((/*ERROR*/));").expect("an item"),
    },
    &analysis,
  );
  let at = type_location(&analysis, "S");
  assert!(
    output.diagnostics().iter().any(|diagnostic| {
      diagnostic.code() == DiagnosticKind::ModelError.code()
        && diagnostic.primary() == at
        && diagnostic
          .to_string()
          .contains("proc-macro2's error literal `(/*ERROR*/)`")
    }),
    "{:#?}",
    output.diagnostics()
  );
  assert!(output.file().is_none());
}

#[test]
fn an_item_no_text_reads_back_as_is_refused_at_its_definition() {
  let analysis = analyze(&[("schema.graphqlx", "scalar S\n")]);
  for item in [
    // Codex's case: a `/` joint to what follows, before `*`, which `Display` writes as `/*`, the
    // start of a comment that rustc refuses, or that swallows a macro's input up to a `*/`.
    (|| {
      let slash = quote::quote!(/=).into_iter().next().expect("a slash");
      parse_quote!(
        probe!(#slash *);
      )
    }) as fn() -> syn::Item,
    // A doc attribute whose raw string, as `quote!` writes a doc comment, holds a bidi control
    // written out, which rustc refuses in the attribute as in a comment.
    || {
      let doc: proc_macro2::Literal = format!("r\"safe{}unsafe\"", '\u{202e}')
        .parse()
        .expect("a literal");
      parse_quote!(
        #[doc = #doc]
        pub struct D;
      )
    },
  ] {
    let output = generate_with(
      &Hooked {
        options: waive_query_root(),
        item,
      },
      &analysis,
    );
    let at = type_location(&analysis, "S");
    assert!(
      output.diagnostics().iter().any(|diagnostic| {
        diagnostic.code() == DiagnosticKind::ModelError.code()
          && diagnostic.primary() == at
          && diagnostic
            .to_string()
            .contains("no text of this item reads back")
      }),
      "{:#?}",
      output.diagnostics()
    );
    assert!(output.file().is_none());
  }
}

#[test]
fn an_item_ending_in_a_joint_mark_is_published() {
  // Codex's reproduction: `struct A` and a `;` held `Joint` with no token after it.
  let item = || {
    let mut tokens = quote::quote!(struct A);
    tokens.extend([proc_macro2::TokenTree::Punct(proc_macro2::Punct::new(
      ';',
      proc_macro2::Spacing::Joint,
    ))]);
    syn::Item::Verbatim(tokens)
  };
  let analysis = analyze(&[("schema.graphqlx", "scalar S\n")]);
  let output = generate_with(
    &Hooked {
      options: waive_query_root(),
      item,
    },
    &analysis,
  );
  assert_eq!(
    app_items(&output),
    ["struct A ;"],
    "{:#?}",
    output.diagnostics()
  );
}

#[test]
fn an_identifier_not_in_nfc_is_refused_at_its_definition() {
  // Codex's case: `inspect!(café, café)` with the two spellings of the `é`, which rustc hands a
  // macro as one name. The raw identifier's name and a lifetime's are identifiers too.
  let analysis = analyze(&[("schema.graphqlx", "scalar S\n")]);
  for item in [
    (|| syn::parse_str("inspect!(cafe\u{301}, caf\u{e9});").expect("an item")) as fn() -> syn::Item,
    || syn::parse_str("inspect!(r#cafe\u{301});").expect("an item"),
    || syn::parse_str("inspect!(&'cafe\u{301} T);").expect("an item"),
    || syn::parse_str("struct cafe\u{301};").expect("an item"),
  ] {
    let output = generate_with(
      &Hooked {
        options: waive_query_root(),
        item,
      },
      &analysis,
    );
    let at = type_location(&analysis, "S");
    assert!(
      output.diagnostics().iter().any(|diagnostic| {
        diagnostic.code() == DiagnosticKind::ModelError.code()
          && diagnostic.primary() == at
          && diagnostic
            .to_string()
            .contains("not in Unicode normalization form C")
          && diagnostic.to_string().contains("cafe\\u{301}")
      }),
      "{:#?}",
      output.diagnostics()
    );
    assert!(output.file().is_none());
  }
}

#[test]
fn an_identifier_in_nfc_is_published() {
  // `café` with U+00E9, in a macro's tokens, a raw identifier and a lifetime.
  let analysis = analyze(&[("schema.graphqlx", "scalar S\n")]);
  for item in [
    (|| syn::parse_str("inspect!(caf\u{e9}, caf\u{e9});").expect("an item")) as fn() -> syn::Item,
    || syn::parse_str("inspect!(r#caf\u{e9}, &'caf\u{e9} T);").expect("an item"),
  ] {
    let output = generate_with(
      &Hooked {
        options: waive_query_root(),
        item,
      },
      &analysis,
    );
    assert_eq!(app_items(&output).len(), 1, "{:#?}", output.diagnostics());
    assert!(
      output.file().is_some_and(|file| file.contains("caf\u{e9}")),
      "{:#?}",
      output.diagnostics()
    );
  }
}

#[test]
fn runs_whose_options_were_made_apart_read_one_base() {
  for names in [BaseNames::new as fn() -> BaseNames, || {
    BaseNames::new().with_rust("native")
  }] {
    let options = || waive_query_root().with_base_names(names());
    let text = format!(
      "use ^::codegen::{0}\ninput UserPatch {{ bio: String @{0}(name: \"about\") }}\n",
      names().rust()
    );
    let root: Package<&str> = Package::new("app", Layout::Flat, Tier::Std)
      .with_files([SourceFile::new("schema.graphqlx", text.as_str())]);
    let generator = Base::new(options());
    let schema = Schema::new(&generator, &root, &[]);
    let analysis = schema.analyze(&Limits::new(), &Options::new());
    let own = schema.generate(&analysis);
    let apart = crate::generate(&Base::new(options()), &analysis, &schema.bind(&analysis));
    assert_eq!(own, apart);
    let file = apart
      .file()
      .unwrap_or_else(|| panic!("no file: {:#?}", apart.diagnostics()));
    assert!(file.contains("about: "), "{file}");
  }
}

#[test]
fn a_type_with_a_default_of_its_own_is_unsupported() {
  // Each kind that writes one, a scalar among them, which has no item.
  for (text, default) in [
    ("enum Color { RED } = RED\n", "RED\n"),
    (
      "scalar Money @extern(lang: \"rust\", type: \"u64\") = 7\n",
      "7\n",
    ),
    ("type A { a: Int }\nunion U = A = A\n", "A\n"),
    (
      "interface I { a: Int } = A\ntype A implements I { a: Int }\n",
      "A\ntype",
    ),
  ] {
    let analysis = analyze(&[("schema.graphqlx", text)]);
    let output = generate(&analysis, &waive_query_root());
    assert!(output.file().is_none(), "{text}");
    let [report] = output.diagnostics().iter().collect::<Vec<_>>()[..] else {
      panic!("{text}: not one report: {:#?}", output.diagnostics());
    };
    assert_eq!(report.code(), DiagnosticKind::Unsupported.code(), "{text}");
    assert_eq!(
      report.primary().span().map(|span| span.start()),
      text.rfind(default),
      "{text}"
    );
  }
}

#[test]
fn a_constant_and_an_alias_are_unsupported_where_they_are_defined() {
  let text = "const LIMIT: Int = 5\ntype Count = Int\ninput I { n: Count = LIMIT }\n";
  let analysis = analyze(&[("schema.graphqlx", text)]);
  let output = generate(&analysis, &waive_query_root());
  assert!(output.file().is_none());
  let found: Vec<_> = output
    .diagnostics()
    .iter()
    .map(|report| {
      (
        report.code(),
        report.primary().span().map(|span| span.start()),
      )
    })
    .collect();
  let unsupported = DiagnosticKind::Unsupported.code();
  assert_eq!(
    found,
    [
      (unsupported, text.find("LIMIT")),
      (unsupported, text.find("Count"))
    ]
  );
}
