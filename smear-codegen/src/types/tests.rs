use quote::ToTokens;
use smear_compiler::graphqlx::{
  Analysis, DefId, IntegerProvider, Layout, Limits, MemberId, Model, Namespace, Options, Package,
  SourceFile, Tier, analyze as analyze_packages, schema,
};
use syn::{ImplItem, Item, Type, parse_quote};
use tokora::diagnostic::{Diagnose, Location};
use vitrina_codegen::ViewSpec;

use crate::{
  Base, CodegenOptions, DiagnosticKind, GenCx, Generator, HeldType, Output, Plan, Position, Role,
  RustType, Shape, TypeInfo,
  test_support::{analyze, analyze_with_base, begin, begin_run, generate, generate_with, run_with},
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
fn a_position_that_names_a_generic_interface_a_union_or_a_marker_is_unsupported() {
  let analysis = analyze(&[(
    "schema.graphqlx",
    "interface Node<T> { id: ID  v: T }\n\
     interface Mark @marker\n\
     type A { id: ID }\n\
     union U = A\n\
     type Query { i: Node<Int>  u: U  m: Mark }\n",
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

/// The run of the base over `text` whose plan holds each definition of `app` that `held` names as
/// the type beside it, with the analysis.
fn run_holding(text: &str, held: Vec<(&str, HeldType)>) -> (Analysis, Output) {
  let analysis = analyze(&[("schema.graphqlx", text)]);
  let mut plan = Plan::new(&analysis);
  for (name, ty) in held {
    plan.hold_as(def_id(analysis.model(), name), ty);
  }
  let output = run_with(&Base::new(waive_query_root()), plan, &[], &analysis);
  (analysis, output)
}

/// The code and the place of each of `output`'s reports, and whether it has a label.
fn placed(output: &Output) -> Vec<(DiagnosticKind, Location, bool)> {
  output
    .diagnostics()
    .iter()
    .map(|report| {
      let kind = DiagnosticKind::ALL
        .iter()
        .copied()
        .find(|kind| kind.code() == report.code())
        .expect("a code of the family");
      (kind, report.primary(), report.labels() > 0)
    })
    .collect()
}

#[test]
fn a_position_holds_what_the_first_of_these_says() {
  let analysis = analyze(&[(
    "schema.graphqlx",
    "type Author { id: ID! }\n\
     type Pair<T> { x: T }\n\
     scalar Stamp @extern(lang: \"rust\", type: \"crate::Stamp\")\n\
     type Post {\n\
       a: Author!\n\
       b: Author\n\
       c: [Author!]!\n\
       d: Pair<Author>\n\
       e: Author! @repr(lang: \"rust\", type: \"crate::Own\")\n\
       s: Stamp!\n\
     }\n\
     mod m { type Inner { f: ~::Author! } }\n",
  )]);
  let model = analysis.model();
  let rows: [(&str, &str, Type); 7] = [
    ("^::app::Post", "a", parse_quote!(super::app::AuthorRef)),
    (
      "^::app::Post",
      "b",
      parse_quote!(::core::option::Option<super::app::AuthorRef>),
    ),
    (
      "^::app::Post",
      "c",
      parse_quote!(::std::vec::Vec<super::app::AuthorRef>),
    ),
    (
      "^::app::Post",
      "d",
      parse_quote!(
        ::core::option::Option<super::app::Pair<::core::option::Option<super::app::AuthorRef>>>
      ),
    ),
    ("^::app::Post", "e", parse_quote!(crate::Own)),
    ("^::app::Post", "s", parse_quote!(::t::Time)),
    (
      "^::app::m::Inner",
      "f",
      parse_quote!(super::super::app::AuthorRef),
    ),
  ];
  for skipped in [false, true] {
    let author = def_id(model, "^::app::Author");
    let mut plan = Plan::new(&analysis);
    plan
      .hold_as(author, HeldType::beside(parse_quote!(AuthorRef)))
      .hold_as(
        def_id(model, "^::app::Stamp"),
        HeldType::new(parse_quote!(::t::Time)),
      );
    if skipped {
      plan.skip(author);
    }
    let (tables, reported) = begin_run(&analysis, &waive_query_root(), &plan);
    assert!(reported.is_empty(), "{reported:#?}");
    for (owner, name, expected) in &rows {
      assert_field_ty(&tables, model, owner, name, expected.clone());
    }
  }
}

#[test]
fn the_schema_and_the_plan_may_not_map_a_definition_to_two_types() {
  let text = "schema @repr(for: Author, lang: \"rust\", type: \"crate::Id\") { query: Query }\n\
              type Author { id: ID! }\n\
              type Query { a: Author }\n";
  let (_, output) = run_holding(
    text,
    vec![(
      "^::app::Author",
      HeldType::new(parse_quote!(crate::AuthorRef)),
    )],
  );
  assert!(output.file().is_none());
  let [(kind, at, _)] = placed(&output)[..] else {
    panic!("not one report: {:#?}", output.diagnostics());
  };
  assert_eq!(kind, DiagnosticKind::ModelError);
  assert_eq!(
    at.span().map(|span| span.start()),
    text.find("type: \"crate::Id\"")
  );

  let (_, output) = run_holding(
    text,
    vec![("^::app::Author", HeldType::new(parse_quote!(crate::Id)))],
  );
  assert!(output.file().is_some(), "{:#?}", output.diagnostics());
}

#[test]
fn a_type_that_cannot_be_held_is_refused() {
  let text = "type Author { id: ID! }\ntype Post { author: Author  name: String }\n";
  for (name, held, expected) in [
    (
      "^::app::Author",
      HeldType::new(parse_quote!(Option<u8>)),
      DiagnosticKind::InvalidRustType,
    ),
    (
      "^::app::Author",
      HeldType::new(parse_quote!(super::Key)),
      DiagnosticKind::InvalidRustType,
    ),
    (
      "^::app::Author",
      HeldType::new(parse_quote!(Vec<Key>)),
      DiagnosticKind::InvalidRustType,
    ),
    (
      "^::alloc::string",
      HeldType::beside(parse_quote!(Text)),
      DiagnosticKind::ModelError,
    ),
  ] {
    let (analysis, output) = run_holding(text, vec![(name, held)]);
    let model = analysis.model();
    assert_eq!(
      placed(&output),
      [(expected, model.def(def_id(model, name)).location(), false)],
      "{:#?}",
      output.diagnostics()
    );
  }
}

#[test]
fn what_the_plan_knows_of_a_type_follows_it() {
  let text = "type Author { id: ID! }\ntype Tag { id: ID! }\ntype Post { a: Author!  t: Tag! }\n";
  let copy = || TypeInfo::new().with_copy(true);
  let time = || HeldType::new(parse_quote!(::t::Time));
  let beside = || HeldType::beside(parse_quote!(AuthorRef));

  for (held, copied) in [
    (beside(), false),
    (beside().with_info(copy()), true),
    (time(), false),
    (time().with_info(copy()), true),
  ] {
    let analysis = analyze(&[("schema.graphqlx", text)]);
    let model = analysis.model();
    let mut plan = Plan::new(&analysis);
    plan.hold_as(def_id(model, "^::app::Author"), held);
    let (tables, reported) = begin_run(&analysis, &waive_query_root(), &plan);
    assert!(reported.is_empty(), "{reported:#?}");
    let ty = tables
      .field_type(field_id(model, "^::app::Post", "a"))
      .expect("a type");
    assert_eq!(ty.is_copy(), copied);
    assert_eq!(
      matches!(ty.view(Role::Get).spec(), ViewSpec::ByCopy),
      copied
    );
  }

  let (analysis, output) = run_holding(
    text,
    vec![
      ("^::app::Author", time().with_info(copy())),
      ("^::app::Tag", time().with_info(TypeInfo::new())),
    ],
  );
  let model = analysis.model();
  let at = |name: &str| model.def(def_id(model, name)).location();
  assert_eq!(
    placed(&output),
    [(DiagnosticKind::FactConflict, at("^::app::Tag"), true)]
  );

  let (analysis, output) = run_holding(
    text,
    vec![(
      "^::app::Author",
      HeldType::new(parse_quote!(String)).with_info(copy()),
    )],
  );
  let model = analysis.model();
  assert_eq!(
    placed(&output),
    [(
      DiagnosticKind::FactConflict,
      model.def(def_id(model, "^::app::Author")).location(),
      false
    )]
  );
}

#[test]
fn a_held_type_takes_no_literal_and_closes_no_cycle() {
  let held = || vec![("^::app::Key", HeldType::new(parse_quote!(crate::KeyRef)))];
  let text = "input Key { id: Int }\ninput Filter { key: Key = { id: 1 } }\n";
  let (_, output) = run_holding(text, held());
  let [(kind, at, _)] = placed(&output)[..] else {
    panic!("not one report: {:#?}", output.diagnostics());
  };
  assert_eq!(kind, DiagnosticKind::UnloweredValue);
  assert_eq!(at.span().map(|span| span.start()), text.find("{ id: 1 }"));

  let (_, output) = run_holding(
    "input Key { id: Int }\ninput Filter { key: Key = null }\n",
    held(),
  );
  assert!(output.file().is_some(), "{:#?}", output.diagnostics());

  let cycle = "type Key { post: Post! }\ntype Post { key: Key! }\n";
  let (_, output) = run_holding(cycle, held());
  let file = output.file().expect("a file");
  assert!(!file.contains("Box<"), "{file}");
}
