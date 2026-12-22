use quote::ToTokens;
use smear_compiler::graphqlx::{
  DefId, IntegerProvider, Layout, Limits, MemberId, Model, Namespace, Options, Package, SourceFile,
  Tier, analyze as analyze_packages, schema,
};
use syn::{ImplItem, Item, Type, parse_quote};
use tokora::diagnostic::Diagnose;

use crate::{
  CodegenOptions, DiagnosticKind, GenCx, Generator, Position, RustType, Shape,
  test_support::{analyze, analyze_with_base, begin, generate, generate_with},
};

fn waive_query_root() -> CodegenOptions {
  CodegenOptions::new().with_waived([schema::MISSING_QUERY_ROOT_OPERATION_TYPE])
}

fn def_id(model: &Model, canonical: &str) -> DefId {
  model
    .lookup(Namespace::Type, canonical)
    .unwrap_or_else(|| panic!("no type `{canonical}`"))
}

fn field_id(model: &Model, owner: &str, name: &str) -> MemberId {
  let def = model.def(def_id(model, owner));
  def
    .fields()
    .into_iter()
    .chain(def.input_fields())
    .find(|&id| model.member(id).name() == name)
    .unwrap_or_else(|| panic!("no field `{owner}.{name}`"))
}

fn ty_str(ty: &Type) -> String {
  ty.to_token_stream().to_string()
}

fn assert_field_ty(
  tables: &crate::driver::Tables,
  model: &Model,
  owner: &str,
  name: &str,
  expected: Type,
) {
  let id = field_id(model, owner, name);
  let actual = tables
    .field_type(id)
    .unwrap_or_else(|| panic!("no RustType for `{owner}.{name}`"))
    .ty();
  assert_eq!(ty_str(actual), ty_str(&expected), "{owner}.{name}");
}

#[test]
fn the_precedence_is_position_schema_extern_table_item() {
  let analysis = analyze(&[(
    "schema.graphqlx",
    "scalar Money @extern(lang: \"rust\", type: \"crate::Money\")\n\
     scalar Weight @extern(lang: \"rust\", type: \"crate::Weight\")\n\
     schema @repr(for: Money, lang: \"rust\", type: \"crate::Cents\") { query: Query }\n\
     type User { id: ID }\n\
     type Query {\n\
       pos: Money! @repr(lang: \"rust\", type: \"u64\")\n\
       sch: Money!\n\
       ext: Weight!\n\
       tbl: Int!\n\
       itm: User!\n\
     }\n",
  )]);
  assert!(analysis.is_ok(), "{:#?}", analysis.diagnostics());
  let (tables, reported) = begin(&analysis, &CodegenOptions::new());
  assert!(reported.is_empty(), "{reported:#?}");
  let model = analysis.model();

  assert_field_ty(
    &tables,
    model,
    "^::app::Query",
    "pos",
    parse_quote!(::core::primitive::u64),
  );
  assert_field_ty(
    &tables,
    model,
    "^::app::Query",
    "sch",
    parse_quote!(crate::Cents),
  );
  assert_field_ty(
    &tables,
    model,
    "^::app::Query",
    "ext",
    parse_quote!(crate::Weight),
  );
  assert_field_ty(
    &tables,
    model,
    "^::app::Query",
    "tbl",
    parse_quote!(::core::primitive::i32),
  );
  assert_field_ty(
    &tables,
    model,
    "^::app::Query",
    "itm",
    parse_quote!(super::app::User),
  );
}

#[test]
fn a_positions_string_replaces_the_whole_value_and_nullness_stays() {
  let analysis = analyze(&[(
    "schema.graphqlx",
    "type Query {\n\
       opt: [Int] @repr(lang: \"rust\", type: \"Vec<i64>\")\n\
       req: [Int]! @repr(lang: \"rust\", type: \"Vec<i64>\")\n\
     }\n",
  )]);
  assert!(analysis.is_ok(), "{:#?}", analysis.diagnostics());
  let (tables, reported) = begin(&analysis, &CodegenOptions::new());
  assert!(reported.is_empty(), "{reported:#?}");
  let model = analysis.model();

  assert_field_ty(
    &tables,
    model,
    "^::app::Query",
    "opt",
    parse_quote!(::core::option::Option<::std::vec::Vec<::core::primitive::i64>>),
  );
  assert_field_ty(
    &tables,
    model,
    "^::app::Query",
    "req",
    parse_quote!(::std::vec::Vec<::core::primitive::i64>),
  );
}

#[test]
fn an_extern_generic_appends_its_mapped_arguments() {
  let analysis = analyze(&[(
    "schema.graphqlx",
    "scalar IndexMap<K, V> @map @extern(lang: \"rust\", type: \"indexmap::IndexMap\")\n\
     type Query { m: IndexMap<string, i32>! }\n",
  )]);
  assert!(analysis.is_ok(), "{:#?}", analysis.diagnostics());
  let (tables, reported) = begin(&analysis, &CodegenOptions::new());
  assert!(reported.is_empty(), "{reported:#?}");
  let model = analysis.model();

  assert_field_ty(
    &tables,
    model,
    "^::app::Query",
    "m",
    parse_quote!(indexmap::IndexMap<::packvec::Utf8Bytes, ::core::option::Option<::core::primitive::i32>>),
  );
}

#[test]
fn a_collections_key_is_non_null_and_its_value_keeps_its_nullness() {
  let analysis = analyze(&[(
    "schema.graphqlx",
    "type Query {\n\
       nullableVal: HashMap<string, Int>!\n\
       nonNullVal: HashMap<string, Int!>!\n\
       tags: BTreeSet<string>!\n\
     }\n",
  )]);
  assert!(analysis.is_ok(), "{:#?}", analysis.diagnostics());
  let (tables, reported) = begin(&analysis, &CodegenOptions::new());
  assert!(reported.is_empty(), "{reported:#?}");
  let model = analysis.model();

  assert_field_ty(
    &tables,
    model,
    "^::app::Query",
    "nullableVal",
    parse_quote!(::std::collections::HashMap<::packvec::Utf8Bytes, ::core::option::Option<::core::primitive::i32>>),
  );
  assert_field_ty(
    &tables,
    model,
    "^::app::Query",
    "nonNullVal",
    parse_quote!(::std::collections::HashMap<::packvec::Utf8Bytes, ::core::primitive::i32>),
  );
  assert_field_ty(
    &tables,
    model,
    "^::app::Query",
    "tags",
    parse_quote!(::std::collections::BTreeSet<::packvec::Utf8Bytes>),
  );
}

#[test]
fn primitives_and_nonzero_are_written_absolute() {
  let analysis = analyze(&[(
    "schema.graphqlx",
    "type Query {\n\
       nz: NonZeroU32!\n\
       flag: Boolean!\n\
       ratio: Float!\n\
       count: u128!\n\
     }\n",
  )]);
  assert!(analysis.is_ok(), "{:#?}", analysis.diagnostics());
  let (tables, reported) = begin(&analysis, &CodegenOptions::new());
  assert!(reported.is_empty(), "{reported:#?}");
  let model = analysis.model();

  assert_field_ty(
    &tables,
    model,
    "^::app::Query",
    "nz",
    parse_quote!(::core::num::NonZero<::core::primitive::u32>),
  );
  assert_field_ty(
    &tables,
    model,
    "^::app::Query",
    "flag",
    parse_quote!(::core::primitive::bool),
  );
  assert_field_ty(
    &tables,
    model,
    "^::app::Query",
    "ratio",
    parse_quote!(::core::primitive::f64),
  );
  assert_field_ty(
    &tables,
    model,
    "^::app::Query",
    "count",
    parse_quote!(::core::primitive::u128),
  );
}

#[test]
fn a_custom_scalar_with_no_rust_type_is_unmapped() {
  let analysis = analyze(&[("schema.graphqlx", "scalar Money\ntype Query { m: Money }\n")]);
  assert!(analysis.is_ok(), "{:#?}", analysis.diagnostics());
  let (_, reported) = begin(&analysis, &CodegenOptions::new());
  let unmapped: Vec<_> = reported
    .iter()
    .filter(|d| d.code() == DiagnosticKind::UnmappedType.code())
    .collect();
  assert_eq!(unmapped.len(), 1, "{reported:#?}");
  let help = unmapped[0].help().expect("help");
  assert!(help.contains("@extern(lang: \"rust\", type:"), "{help}");
  assert!(help.contains("@repr(for:"), "{help}");
  assert!(help.contains("@repr(lang: \"rust\""), "{help}");
  assert!(help.contains("Rust API"), "{help}");
}

#[test]
fn a_width_core_lacks_is_unmapped_until_numo_is_released() {
  let root: Package<&str> = Package::new("app", Layout::Flat, Tier::Std)
    .with_integers(IntegerProvider::numo())
    .with_files([SourceFile::new(
      "schema.graphqlx",
      "type Query { big: i256 }\n",
    )]);
  let analysis = analyze_packages(&root, &[], &Limits::new(), &Options::new());
  assert!(analysis.is_ok(), "{:#?}", analysis.diagnostics());
  let (_, reported) = begin(&analysis, &CodegenOptions::new());
  let unmapped: Vec<_> = reported
    .iter()
    .filter(|d| d.code() == DiagnosticKind::UnmappedType.code())
    .collect();
  assert_eq!(unmapped.len(), 1, "{reported:#?}");
  assert!(unmapped[0].to_string().contains("i256"), "{}", unmapped[0]);
}

#[test]
fn a_position_that_names_an_interface_union_or_marker_is_unsupported() {
  let analysis = analyze(&[(
    "schema.graphqlx",
    "interface Node { id: ID }\n\
     interface Mark @marker\n\
     type A { id: ID }\n\
     union U = A\n\
     type Query { i: Node  u: U  m: Mark }\n",
  )]);
  let (_, reported) = begin(&analysis, &waive_query_root());
  let unsupported: Vec<_> = reported
    .iter()
    .filter(|d| d.code() == DiagnosticKind::Unsupported.code())
    .collect();
  assert_eq!(unsupported.len(), 3, "{reported:#?}");
}

#[test]
fn a_waived_undefined_type_is_unresolved_not_a_panic() {
  let analysis = analyze(&[("schema.graphqlx", "type Query { a: Missing }\n")]);
  let (_, reported) = begin(&analysis, &CodegenOptions::new());
  let unresolved: Vec<_> = reported
    .iter()
    .filter(|d| d.code() == DiagnosticKind::Unresolved.code())
    .collect();
  assert_eq!(unresolved.len(), 1, "{reported:#?}");
}

#[test]
fn the_trees_tier_is_the_greatest_emitted_tier() {
  // Root `Alloc` + dependency `Std` with a `HashMap` field -> `::std::` paths.
  let root: Package<&str> = Package::new("app", Layout::Flat, Tier::Alloc)
    .with_files([SourceFile::new(
      "schema.graphqlx",
      "type Query { ok: Int }\n",
    )])
    .with_dependencies(["dep"]);
  let dep: Package<&str> =
    Package::new("dep", Layout::Flat, Tier::Std).with_files([SourceFile::new(
      "dep.graphqlx",
      "type Cache { items: HashMap<string, Int>! }\n",
    )]);
  let analysis = analyze_packages(&root, &[dep], &Limits::new(), &Options::new());
  assert!(analysis.is_ok(), "{:#?}", analysis.diagnostics());
  let (tables, reported) = begin(&analysis, &CodegenOptions::new());
  assert!(reported.is_empty(), "{reported:#?}");
  assert_eq!(tables.tree().tier(), Tier::Std);
  assert_field_ty(
    &tables,
    analysis.model(),
    "^::dep::Cache",
    "items",
    parse_quote!(::std::collections::HashMap<::packvec::Utf8Bytes, ::core::option::Option<::core::primitive::i32>>),
  );

  // Alloc-only tree -> `::alloc::vec::Vec`.
  let alloc_root: Package<&str> =
    Package::new("app", Layout::Flat, Tier::Alloc).with_files([SourceFile::new(
      "schema.graphqlx",
      "type Query { xs: [Int!]! }\n",
    )]);
  let analysis = analyze_packages(&alloc_root, &[], &Limits::new(), &Options::new());
  assert!(analysis.is_ok(), "{:#?}", analysis.diagnostics());
  let (tables, reported) = begin(&analysis, &CodegenOptions::new());
  assert!(reported.is_empty(), "{reported:#?}");
  assert_eq!(tables.tree().tier(), Tier::Alloc);
  assert_field_ty(
    &tables,
    analysis.model(),
    "^::app::Query",
    "xs",
    parse_quote!(::alloc::vec::Vec<::core::primitive::i32>),
  );

  // Tier override to `Alloc` on a `Std` package without hash collections.
  let std_root: Package<&str> =
    Package::new("app", Layout::Flat, Tier::Std).with_files([SourceFile::new(
      "schema.graphqlx",
      "type Query { xs: [Int!]! }\n",
    )]);
  let analysis = analyze_packages(&std_root, &[], &Limits::new(), &Options::new());
  let (tables, reported) = begin(
    &analysis,
    &CodegenOptions::new().with_tier(Some(Tier::Alloc)),
  );
  assert!(reported.is_empty(), "{reported:#?}");
  assert_eq!(tables.tree().tier(), Tier::Alloc);
  assert_field_ty(
    &tables,
    analysis.model(),
    "^::app::Query",
    "xs",
    parse_quote!(::alloc::vec::Vec<::core::primitive::i32>),
  );
}

#[test]
fn a_core_override_with_a_heap_type_is_unsupported() {
  let analysis = analyze(&[("schema.graphqlx", "type Query { xs: [Int!]! }\n")]);
  let (_, reported) = begin(
    &analysis,
    &CodegenOptions::new().with_tier(Some(Tier::Core)),
  );
  let unsupported: Vec<_> = reported
    .iter()
    .filter(|d| d.code() == DiagnosticKind::Unsupported.code())
    .collect();
  assert_eq!(unsupported.len(), 1, "{reported:#?}");
}

#[test]
fn an_alloc_override_with_a_hash_collection_is_unsupported() {
  let analysis = analyze(&[(
    "schema.graphqlx",
    "type Query { m: HashMap<string, Int>!  s: HashSet<string>! }\n",
  )]);
  let (_, reported) = begin(
    &analysis,
    &CodegenOptions::new().with_tier(Some(Tier::Alloc)),
  );
  let unsupported: Vec<_> = reported
    .iter()
    .filter(|d| d.code() == DiagnosticKind::Unsupported.code())
    .collect();
  assert_eq!(unsupported.len(), 2, "{reported:#?}");
}

#[test]
fn two_packages_with_one_type_name_are_two_paths() {
  let api: Package<&str> = Package::new("api", Layout::Flat, Tier::Std)
    .with_files([SourceFile::new(
      "schema.graphqlx",
      "type Query { a: ^::app::User!  g: ^::geo::User! }\n",
    )])
    .with_dependencies(["app", "geo"]);
  let app: Package<&str> = Package::new("app", Layout::Flat, Tier::Std)
    .with_files([SourceFile::new("app.graphqlx", "type User { id: ID }\n")]);
  let geo: Package<&str> = Package::new("geo", Layout::Flat, Tier::Std)
    .with_files([SourceFile::new("geo.graphqlx", "type User { id: ID }\n")]);
  let analysis = analyze_packages(&api, &[app, geo], &Limits::new(), &Options::new());
  assert!(analysis.is_ok(), "{:#?}", analysis.diagnostics());
  let (tables, reported) = begin(&analysis, &CodegenOptions::new());
  assert!(reported.is_empty(), "{reported:#?}");
  let model = analysis.model();

  assert_field_ty(
    &tables,
    model,
    "^::api::Query",
    "a",
    parse_quote!(super::app::User),
  );
  assert_field_ty(
    &tables,
    model,
    "^::api::Query",
    "g",
    parse_quote!(super::geo::User),
  );
}

#[test]
fn root_package_tier_floors_the_trees_tier_for_core_and_alloc() {
  // Core root with a recursive cycle refuses `Box` as unsupported.
  let core_root: Package<&str> =
    Package::new("app", Layout::Flat, Tier::Core).with_files([SourceFile::new(
      "schema.graphqlx",
      "type Query { next: Query }\n",
    )]);
  let analysis = analyze_packages(&core_root, &[], &Limits::new(), &Options::new());
  assert!(analysis.is_ok(), "{:#?}", analysis.diagnostics());
  let (_, reported) = begin(&analysis, &CodegenOptions::new());
  assert!(
    reported
      .iter()
      .any(|d| d.code() == DiagnosticKind::Unsupported.code()),
    "expected Unsupported for Core cycle box, got {reported:#?}"
  );

  // Alloc root with a Std dependency that emits only Core-tier fields stays Alloc.
  let alloc_root: Package<&str> = Package::new("app", Layout::Flat, Tier::Alloc)
    .with_files([SourceFile::new(
      "schema.graphqlx",
      "type Query { xs: [Int!]! }\n",
    )])
    .with_dependencies(["dep"]);
  let std_dep: Package<&str> =
    Package::new("dep", Layout::Flat, Tier::Std).with_files([SourceFile::new(
      "dep.graphqlx",
      "type Counter { n: Int! }\n",
    )]);
  let analysis = analyze_packages(&alloc_root, &[std_dep], &Limits::new(), &Options::new());
  assert!(analysis.is_ok(), "{:#?}", analysis.diagnostics());
  let (tables, reported) = begin(&analysis, &CodegenOptions::new());
  assert!(reported.is_empty(), "{reported:#?}");
  assert_eq!(tables.tree().tier(), Tier::Alloc);
}

#[test]
fn core_tier_rejects_routed_string_and_vec_u8_without_std_paths() {
  let core_opts = waive_query_root().with_tier(Some(Tier::Core));

  for (label, schema_text) in [
    (
      "position @repr String",
      "type Q { s: String! @repr(lang: \"rust\", type: \"::alloc::string::String\") }\n",
    ),
    (
      "position @repr String with default",
      "input Q { s: String! = \"hi\" @repr(lang: \"rust\", type: \"::alloc::string::String\") }\n",
    ),
    (
      "schema @repr(for: string) String",
      "extend schema @repr(for: string, lang: \"rust\", type: \"::alloc::string::String\")\n\
       type Query { s: String! }\n",
    ),
    (
      "position @repr Vec<u8>",
      "type Q { b: bytes! @repr(lang: \"rust\", type: \"::alloc::vec::Vec<u8>\") }\n",
    ),
    (
      "extern generic Vec<u8>",
      "scalar Bag<T> @extern(lang: \"rust\", type: \"::alloc::vec::Vec\")\n\
       type Q { b: Bag<u8!>! }\n",
    ),
  ] {
    let analysis = analyze(&[("schema.graphqlx", schema_text)]);
    let output = generate(&analysis, &core_opts);
    assert!(output.file().is_none(), "{label} must fail on Core tier");
    assert!(
      output
        .diagnostics()
        .iter()
        .any(|d| d.code() == DiagnosticKind::Unsupported.code()),
      "{label} must report PG7 unsupported, got {:#?}",
      output.diagnostics()
    );
  }
}

/// Answers `Option<u8>` for every position, its shape set after it is built.
struct ShapedLater(CodegenOptions);

impl Generator for ShapedLater {
  type Options = CodegenOptions;

  fn options(&self) -> &CodegenOptions {
    &self.0
  }

  fn rust_type(&self, _cx: &mut GenCx<'_, '_>, _at: Position<'_>) -> Option<RustType> {
    let mut ty = RustType::new(
      parse_quote!(::core::option::Option<::core::primitive::u8>),
      Shape::Plain,
    );
    ty.set_shape(Shape::Option {
      inner: parse_quote!(::core::primitive::u8),
    });
    Some(ty)
  }
}

#[test]
fn a_hooks_shape_makes_its_recipe() {
  let analysis = analyze(&[(
    "schema.graphqlx",
    "input Three { x: Int = 3 }\ninput Null { x: Int = null }\n",
  )]);
  let output = generate_with(&ShapedLater(waive_query_root()), &analysis);
  let text = output
    .file()
    .unwrap_or_else(|| panic!("expected file, got {:#?}", output.diagnostics()));
  let file = syn::parse_file(text).expect("valid Rust");
  let items = file
    .items
    .iter()
    .find_map(|item| match item {
      Item::Mod(module) if module.ident == "app" => module.content.as_ref(),
      _ => None,
    })
    .map(|(_, items)| items)
    .expect("`pub mod app`");
  for (owner, expected) in [
    ("Three", "::core::option::Option::Some(3u8)"),
    ("Null", "::core::option::Option::None"),
  ] {
    // vitrina writes a field's default as the body of a function of its own.
    let body = items
      .iter()
      .filter_map(|item| match item {
        Item::Impl(block)
          if block.trait_.is_none() && block.self_ty.to_token_stream().to_string() == owner =>
        {
          Some(&block.items)
        }
        _ => None,
      })
      .flatten()
      .find_map(|item| match item {
        ImplItem::Fn(func) if func.sig.ident == "__vitrina_ctor_0_0" => Some(&func.block.stmts),
        _ => None,
      })
      .unwrap_or_else(|| panic!("no default in `{owner}`:\n{text}"));
    assert_eq!(
      quote::quote!(#(#body)*).to_string().replace(' ', ""),
      expected
    );
  }
}

#[test]
fn a_presence_stands_outside_everything_but_null() {
  let options = waive_query_root();
  let analysis = analyze_with_base(
    &[(
      "schema.graphqlx",
      "use ^::codegen::rust\n\
       input I @rust(presence: true) {\n\
         a: Int\n\
         b: [Int]\n\
         c: Int @heap\n\
         d: String @repr(lang: \"rust\", type: \"crate::Text\")\n\
         e: I\n\
       }\n\
       input D<T> { f: T @rust(presence: true) }\n",
    )],
    &options,
  );
  let (tables, reported) = begin(&analysis, &options);
  assert!(reported.is_empty(), "{reported:#?}");
  let model = analysis.model();
  let rows: [(&str, &str, Type); 6] = [
    (
      "^::app::I",
      "a",
      parse_quote!(::vitrina::Presence<::core::primitive::i32>),
    ),
    (
      "^::app::I",
      "b",
      parse_quote!(
        ::vitrina::Presence<::std::vec::Vec<::core::option::Option<::core::primitive::i32>>>
      ),
    ),
    (
      "^::app::I",
      "c",
      parse_quote!(::vitrina::Presence<::std::boxed::Box<::core::primitive::i32>>),
    ),
    (
      "^::app::I",
      "d",
      parse_quote!(::vitrina::Presence<crate::Text>),
    ),
    (
      "^::app::I",
      "e",
      parse_quote!(::vitrina::Presence<::std::boxed::Box<super::app::I>>),
    ),
    (
      "^::app::D",
      "f",
      parse_quote!(::vitrina::Presence<T::NonNull>),
    ),
  ];
  for (owner, name, expected) in rows {
    assert_field_ty(&tables, model, owner, name, expected);
  }
  assert_eq!(
    tables.generics().bounded(def_id(model, "^::app::D")),
    &[0],
    "`T` is read as `T!`"
  );
}
