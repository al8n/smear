//! Constants (§4.4, §6.5, §6.6, §7.3): definitions, namespace & C2 path resolution,
//! `constant-enum-collision`, matching by value with `Options::rounded_float_constants` (and 2M4's
//! integer exactness), custom scalars, structural aggregate copies, cycles including through
//! omitted input-object defaults (gate S5), cost/memory reuse (gate M4), generics & D11, visitor
//! sites, layer agreement, and permutation determinism.
#![cfg(all(any(feature = "std", feature = "alloc"), feature = "analysis"))]

use smear::{
  analysis::graphqlx::{
    Analysis, Cx, DefId, DefKind, Diagnostic, DiagnosticKind, Expr, IntegerProvider, Layout,
    Limits, LiteralKind, Model, Namespace, Options, Package, PackageId, Packages, PathRoot, Site,
    SourceFile, SourceId, Tier, TypeExprId, ValueId, ValueKind, Visitor, analyze, test_support,
    visit,
  },
  diagnostic::{Diagnose, Location, Severity},
  lexer::tokora::SimpleSpan,
};

const NO_QUERY_ROOT: &str = "smear::schema::missing-query-root-operation-type";
const DEFAULT: &str = "smear::schema::invalid-default-value";
const ARGUMENT: &str = "smear::schema::invalid-directive-argument-value";
const MISSING_ARG: &str = "smear::schema::missing-required-directive-argument";
const MISSING_FIELD: &str = "smear::schema::missing-required-input-object-field";
const DEFAULT_CYCLE: &str = "smear::schema::input-object-default-value-cycle";
const DUPLICATE_TYPE: &str = "smear::schema::duplicate-type-name";
const UNDEFINED_TYPE: &str = "smear::schema::undefined-type";
const UNDEFINED_EXT: &str = "smear::schema::undefined-extension-target";
const UNDEFINED_IFACE: &str = "smear::schema::undefined-implements-interface";
const UNDEFINED_UNION: &str = "smear::schema::undefined-union-member";
const UNDEFINED_ROOT: &str = "smear::schema::undefined-root-operation-type";

const CONST_TYPE_NOT_INPUT: &str = DiagnosticKind::ConstantTypeNotInputType.code().as_str();
const INVALID_CONST: &str = DiagnosticKind::InvalidConstantValue.code().as_str();
const CONST_CYCLE: &str = DiagnosticKind::ConstantCycle.code().as_str();
const CONST_ENUM_COLLISION: &str = DiagnosticKind::ConstantEnumCollision.code().as_str();
const WIDTH: &str = DiagnosticKind::WidthOverflow.code().as_str();
const ZERO: &str = DiagnosticKind::NonZeroZero.code().as_str();
const COLLECTION: &str = DiagnosticKind::CollectionLiteral.code().as_str();
const TYPEREF_MISUSE: &str = DiagnosticKind::TypeRefMisuse.code().as_str();
const MARKER_MISUSE: &str = DiagnosticKind::MarkerMisuse.code().as_str();
const TIER: &str = DiagnosticKind::Tier.code().as_str();
const UNRESOLVED_PATH: &str = DiagnosticKind::UnresolvedPath.code().as_str();
const UNKNOWN_PACKAGE: &str = DiagnosticKind::UnknownPackage.code().as_str();
const AMBIGUOUS_GLOB: &str = DiagnosticKind::AmbiguousGlob.code().as_str();
const MODULE_COLLISION: &str = DiagnosticKind::ModuleTypeCollision.code().as_str();
const SHADOWED_PRIMITIVE: &str = DiagnosticKind::ShadowedPrimitive.code().as_str();
const LIMIT: &str = DiagnosticKind::ResourceLimit.code().as_str();

/// The analysis of `text` under the default limits. A short program is held to
/// [`whole_or_limited`] as it is analyzed, but not under Miri, where each analysis is slow.
fn analyze_text(text: &str) -> Analysis {
  let free = analyze_free(text);
  if text.len() <= 2048 && !cfg!(miri) {
    whole_or_limited(text, &free, 64);
  }
  free
}

fn analyze_free(text: &str) -> Analysis {
  analyze_with_opts(text, &Limits::new(), &Options::new())
}

/// The bounds each program is swept over: how each is set, with what `spent` says of it.
type Bound = (fn(Limits, u32) -> Limits, fn(test_support::Spent) -> u32);

/// What `Limits` calls a budget of steps or of values, each with what an analysis spent of it.
const BOUNDS: [Bound; 3] = [
  (
    |limits: Limits, most: u32| limits.with_max_value_steps(most),
    |spent: test_support::Spent| spent.value_steps,
  ),
  (
    |limits: Limits, most: u32| limits.with_max_expression_steps(most),
    |spent: test_support::Spent| spent.expression_steps,
  ),
  (
    |limits: Limits, most: u32| limits.with_max_values(most),
    |spent: test_support::Spent| spent.values,
  ),
];

/// Each code `analysis` reports, with where.
fn places(analysis: &Analysis) -> Vec<(&'static str, Location)> {
  reported(analysis)
    .into_iter()
    .map(|d: &Diagnostic| (d.code().as_str(), d.primary()))
    .collect()
}

/// Holds `text`, whose analysis under the default limits is `free`, to be whole or to say a limit
/// at each bound, `first` below it and then doubling, and where the free one stopped spending: the
/// same reports and the same model, or `resource-limit`.
fn whole_or_limited(text: &str, free: &Analysis, first: u32) {
  let expected = places(free);
  let spent = test_support::spent(free);
  for (set, spent_of) in BOUNDS {
    let most = spent_of(spent);
    let mut bounds: Vec<u32> = (0..=first).collect();
    let mut bound = first.max(1);
    while bound < most.saturating_mul(2) {
      bound *= 2;
      bounds.push(bound);
    }
    bounds.extend([most.saturating_sub(1), most]);
    for bound in bounds {
      let run = analyze_with_opts(text, &set(Limits::new(), bound), &Options::new());
      let found = places(&run);
      if found
        .iter()
        .any(|&(code, _): &(&'static str, Location)| code == LIMIT)
      {
        continue;
      }
      assert_eq!(found, expected, "at {bound} of {spent:?}: {text}");
      assert_eq!(run.model(), free.model(), "at {bound} of {spent:?}: {text}");
    }
  }
}

fn analyze_with_opts(text: &str, limits: &Limits, options: &Options) -> Analysis {
  let root: Package<&str> = Package::new("app", Layout::Flat, Tier::Std)
    .with_files([SourceFile::new("schema.graphqlx", text)]);
  let analysis = analyze(&root, &[], limits, options);
  assert!(
    !analysis
      .diagnostics()
      .iter()
      .any(|d: &Diagnostic| d.code() == DiagnosticKind::UnknownItem.code()),
    "every form of the language has its meaning: {text}"
  );
  analysis
}

fn analyze_wide(text: &str, limits: &Limits, options: &Options) -> Analysis {
  let root: Package<&str> = Package::new("app", Layout::Flat, Tier::Std)
    .with_files([SourceFile::new("schema.graphqlx", text)])
    .with_integers(IntegerProvider::numo());
  analyze(&root, &[], limits, options)
}

fn schema_file(analysis: &Analysis) -> SourceId {
  let sources = analysis.sources();
  analysis
    .model()
    .package(PackageId::new(3))
    .sources()
    .into_iter()
    .find(|id: &SourceId| sources.source(*id).path() == "schema.graphqlx")
    .expect("schema.graphqlx")
}

fn reported(analysis: &Analysis) -> Vec<&Diagnostic> {
  analysis
    .diagnostics()
    .iter()
    .filter(|d: &&Diagnostic| d.code().as_str() != NO_QUERY_ROOT)
    .collect()
}

fn codes(analysis: &Analysis) -> Vec<&'static str> {
  reported(analysis)
    .into_iter()
    .map(|d: &Diagnostic| d.code().as_str())
    .collect()
}

fn clean(analysis: &Analysis) -> bool {
  reported(analysis).is_empty()
}

fn at(source: SourceId, text: &str, needle: &str, occurrence: usize) -> Location {
  let start = text
    .match_indices(needle)
    .nth(occurrence)
    .unwrap_or_else(|| panic!("`{needle}` occurrence {occurrence} not found"))
    .0;
  Location::new(source.get(), SimpleSpan::new(start, start + needle.len()))
}

fn lookup_def(model: &Model, canonical: &str) -> DefId {
  model
    .lookup(Namespace::Type, canonical)
    .unwrap_or_else(|| panic!("definition `{canonical}` not found"))
}

fn default_of(model: &Model, owner: &str, field: &str) -> ValueId {
  let def = lookup_def(model, &format!("^::app::{owner}"));
  let member = model
    .def(def)
    .input_fields()
    .into_iter()
    .find(|m| model.member(*m).name() == field)
    .unwrap_or_else(|| panic!("input field `{owner}.{field}` not found"));
  model
    .member(member)
    .default()
    .unwrap_or_else(|| panic!("default of `{owner}.{field}` not found"))
}

// ---------------------------------------------------------------------------------------------
// Model surface, namespace, visibility, and Visitor sites
// ---------------------------------------------------------------------------------------------

#[test]
fn constant_definition_model_and_visitor_sites() {
  let text = "\"Kilobyte\"\nconst KB: u32 = 1024\n\
              input Config {\n  size: u64 = KB\n}\n\
              type Query {\n  ok: Int\n}\n";
  let analysis = analyze_text(text);
  assert!(clean(&analysis), "{:#?}", analysis.diagnostics());
  let model = analysis.model();
  let kb = lookup_def(model, "^::app::KB");
  let def = model.def(kb);
  assert_eq!(def.kind(), DefKind::Constant);
  assert_eq!(def.name(), "KB");
  assert_eq!(def.description().map(|d| d.text()), Some("Kilobyte"));
  assert_eq!(model.canonical_name(kb).to_string(), "^::app::KB");
  let constant = def.constant().expect("Def::constant() for Constant");
  assert_eq!(constant.def(), kb);
  let ValueKind::Int(int) = model.value(constant.value()).kind() else {
    panic!("expected Int value on KB");
  };
  assert_eq!(int.to_u128(), Some(1024));
  assert!(model.value(constant.value()).expr().is_none());

  // Use on Config.size carries Expr::Constant(KB) and path "KB".
  let used = default_of(model, "Config", "size");
  let used_val = model.value(used);
  assert!(used_val.written());
  let Some(Expr::Constant(cuse)) = used_val.expr() else {
    panic!("expected Expr::Constant on Config.size");
  };
  assert_eq!(cuse.def(), kb);
  let path = used_val.path().expect("written path on constant use");
  assert_eq!(path.root(), PathRoot::Relative);
  assert_eq!(path.segments().len(), 1);
  assert_eq!(model.name(path.segments()[0]), "KB");
  let ValueKind::Int(copied_int) = used_val.kind() else {
    panic!("expected Int on Config.size");
  };
  assert_eq!(copied_int.to_u128(), Some(1024));

  // Non-constant definitions return None from Def::constant().
  assert!(
    model
      .def(lookup_def(model, "^::app::Query"))
      .constant()
      .is_none()
  );

  // Visitor reaches Site::ConstantType and Site::ConstantValue.
  #[derive(Default)]
  struct Sites {
    const_types: Vec<(DefId, TypeExprId)>,
    const_values: Vec<(DefId, ValueId)>,
  }
  impl Visitor for Sites {
    fn type_expr(&mut self, cx: &mut Cx<'_>, ty: TypeExprId) {
      if cx.site() == Some(Site::ConstantType) {
        self.const_types.push((cx.def().expect("def"), ty));
      }
    }
    fn value(&mut self, cx: &mut Cx<'_>, value: ValueId) {
      if cx.site() == Some(Site::ConstantValue) {
        self.const_values.push((cx.def().expect("def"), value));
      }
    }
  }
  let mut sites = Sites::default();
  let diags = visit(&analysis, Packages::Root, &mut sites);
  assert!(diags.is_empty());
  assert_eq!(sites.const_types, [(kb, constant.ty())]);
  assert_eq!(sites.const_values, [(kb, constant.value())]);
}

#[test]
fn cross_module_and_cross_package_constant_visibility() {
  let dep = Package::new("shared", Layout::Flat, Tier::Std).with_files([SourceFile::new(
    "shared.graphqlx",
    "const LIMIT: u32 = 500\n",
  )]);
  let root = Package::new("app", Layout::Directory, Tier::Std)
    .with_dependencies(["shared"])
    .with_files([
      SourceFile::new(
        "schema.graphqlx",
        "use net::PORT\n\
         use net::TIMEOUT as T_MS\n\
         use ~::net::*\n\
         use ^::shared::LIMIT\n\
         const ROOT_VAL: i32 = 7\n\
         input I {\n\
           a: u32 = PORT\n\
           b: u32 = T_MS\n\
           c: u32 = RETRIES\n\
           d: u32 = LIMIT\n\
           e: u32 = ^::shared::LIMIT\n\
           f: u32 = net::PORT\n\
           g: i32 = ~::ROOT_VAL\n\
         }\n\
         type Query { ok: Int }\n",
      ),
      SourceFile::new(
        "net/mod.graphqlx",
        "const PORT: u16 = 8080\n\
         const TIMEOUT: u32 = 3000\n\
         const RETRIES: u8 = 3\n\
         input NetCfg {\n\
           r: i32 = ..::ROOT_VAL\n\
         }\n",
      ),
    ]);
  let analysis = analyze(&root, &[dep], &Limits::new(), &Options::new());
  assert!(clean(&analysis), "{:#?}", analysis.diagnostics());
  let model = analysis.model();
  for (field, want) in [
    ("a", 8080u128),
    ("b", 3000),
    ("c", 3),
    ("d", 500),
    ("e", 500),
    ("f", 8080),
    ("g", 7),
  ] {
    let ValueKind::Int(v) = model.value(default_of(model, "I", field)).kind() else {
      panic!("expected int for {field}");
    };
    assert_eq!(v.to_u128(), Some(want), "field {field}");
  }
  let net_cfg = lookup_def(model, "^::app::net::NetCfg");
  let r_member = model
    .def(net_cfg)
    .input_fields()
    .into_iter()
    .next()
    .unwrap();
  let ValueKind::Int(r_val) = model
    .value(model.member(r_member).default().unwrap())
    .kind()
  else {
    panic!("expected int for NetCfg.r");
  };
  assert_eq!(r_val.to_u128(), Some(7));
}

#[test]
fn constants_share_type_namespace_and_are_refused_in_type_positions() {
  // Duplicate with another constant or a type.
  let dup = analyze_text("const X: i32 = 1\nconst X: i32 = 2\n");
  assert_eq!(codes(&dup), [DUPLICATE_TYPE]);

  let dup_type = analyze_text("const Foo: i32 = 1\ntype Foo { a: Int }\n");
  assert_eq!(codes(&dup_type), [DUPLICATE_TYPE]);

  // Collision with a submodule.
  let mod_col = analyze_text("const m: i32 = 1\nmod m { type T { a: Int } }\n");
  assert_eq!(codes(&mod_col), [MODULE_COLLISION]);

  // Shadowing a primitive warns `shadowed-primitive` naming "constant".
  let shadow = analyze_text("const bool: i32 = 1\ntype Query { ok: Int }\n");
  let diags = reported(&shadow);
  assert_eq!(diags.len(), 1);
  assert_eq!(diags[0].code().as_str(), SHADOWED_PRIMITIVE);
  assert_eq!(diags[0].severity(), Severity::Warning);
  let msg = diags[0].to_string();
  assert!(msg.contains("constant"), "{msg}");

  // Refused in every type position.
  for (text, expected_code) in [
    (
      "const KB: u32 = 1024\ntype Query { a: KB }\n",
      UNDEFINED_TYPE,
    ),
    (
      "const KB: u32 = 1024\nextend type KB { x: Int }\n",
      UNDEFINED_EXT,
    ),
    ("const KB: u32 = 1024\ntype A = KB\n", UNDEFINED_TYPE),
    (
      "const KB: u32 = 1024\ntype G<T> where T: KB { a: T }\n",
      UNDEFINED_TYPE,
    ),
    ("const KB: u32 = 1024\nunion U = KB\n", UNDEFINED_UNION),
    (
      "const KB: u32 = 1024\ntype T implements KB { a: Int }\n",
      UNDEFINED_IFACE,
    ),
    (
      "const KB: u32 = 1024\nschema { query: KB }\n",
      UNDEFINED_ROOT,
    ),
    (
      "mod m { const KB: u32 = 1024 }\ntype Query { a: m::KB }\n",
      UNRESOLVED_PATH,
    ),
  ] {
    let analysis = analyze_text(text);
    assert!(
      codes(&analysis).contains(&expected_code),
      "{text}: expected `{expected_code}`, got {:?}",
      codes(&analysis)
    );
  }
}

#[test]
fn type_parameter_shadows_module_constant() {
  let text = "const T: i32 = 1\n\
              input Box<T> {\n  v: i32 = T\n}\n";
  let analysis = analyze_text(text);
  // `T` in `Box<T>` is shadowed by the type parameter, so it is NOT the constant `T`.
  assert_eq!(codes(&analysis), [DEFAULT]);
}

// ---------------------------------------------------------------------------------------------
// Constant type rules: input type, TypeRef, marker, tier, metadata
// ---------------------------------------------------------------------------------------------

#[test]
fn constant_type_must_be_input_type_no_typeref_no_marker() {
  for text in [
    "type User { id: Int }\nconst U: User = 1\n",
    "type User { id: Int }\nconst US: [User] = [1]\n",
    "interface Node { id: Int }\nconst N: Node = 1\n",
    "type A { a: Int }\nunion U = A\nconst X: U = 1\n",
    "type User { id: Int }\nconst M: HashMap<string, User> = map!{}\n",
    "type User { id: Int }\ntype UAlias = User\nconst U: UAlias = 1\n",
  ] {
    let analysis = analyze_text(text);
    assert_eq!(codes(&analysis), [CONST_TYPE_NOT_INPUT], "{text}");
  }

  // Direct and indirect `TypeRef` are refused with `typeref-misuse`.
  let direct = analyze_text("const R: TypeRef = Int\n");
  assert_eq!(codes(&direct), [TYPEREF_MISUSE]);

  let list_ref = analyze_text("const R: [TypeRef] = [Int]\n");
  assert_eq!(codes(&list_ref), [TYPEREF_MISUSE]);

  let indirect = analyze_text("input Binding { t: TypeRef }\nconst B: Binding = { t: Int }\n");
  assert_eq!(codes(&indirect), [TYPEREF_MISUSE]);

  // Marker interface is refused by both `constant-type-not-input-type` and `marker-misuse`.
  let marker = analyze_text("interface Mark @marker\nconst M: Mark = 1\n");
  let c = codes(&marker);
  assert!(c.contains(&CONST_TYPE_NOT_INPUT), "{c:?}");
  assert!(c.contains(&MARKER_MISUSE), "{c:?}");

  // Constant's tier is its type's tier (`string` needs `alloc` in a `core` package).
  let core_pkg = Package::new("app", Layout::Flat, Tier::Core).with_files([SourceFile::new(
    "schema.graphqlx",
    "const S: string = \"hi\"\ntype Query { ok: i32 }\n",
  )]);
  let tier_analysis = analyze(&core_pkg, &[], &Limits::new(), &Options::new());
  assert_eq!(codes(&tier_analysis), [TIER]);

  // A constant using an input object also reached by a type-system directive makes it runtime.
  let meta_pkg = Package::new("app", Layout::Flat, Tier::Core).with_files([SourceFile::new(
    "schema.graphqlx",
    "directive @tag(m: Meta) on OBJECT\n\
     input Meta { s: string }\n\
     const M: Meta = { s: \"x\" }\n\
     type Query @tag(m: M) { ok: i32 }\n",
  )]);
  let meta_analysis = analyze(&meta_pkg, &[], &Limits::new(), &Options::new());
  assert!(
    codes(&meta_analysis).contains(&TIER),
    "{:?}",
    codes(&meta_analysis)
  );
}

#[test]
fn invalid_constant_value_fires_on_constant_definition() {
  let analysis = analyze_text("const X: i32 = \"not an int\"\n");
  assert_eq!(codes(&analysis), [INVALID_CONST]);

  let overflow_i32 = analyze_text("const X: i32 = 3000000000\n");
  assert_eq!(codes(&overflow_i32), [INVALID_CONST]);

  let overflow_u8 = analyze_text("const X: u8 = 300\n");
  assert_eq!(codes(&overflow_u8), [WIDTH]);

  let zero_nz = analyze_text("const X: NonZeroU32 = 0\n");
  assert_eq!(codes(&zero_nz), [ZERO]);
}

// ---------------------------------------------------------------------------------------------
// C2: constant-enum-collision, qualified paths, ambiguous globs, nearest constant help
// ---------------------------------------------------------------------------------------------

#[test]
fn constant_enum_collision_rules() {
  let text = "enum Color { RED GREEN }\n\
              const RED: Color = Color::RED\n\
              const GREEN: i32 = 1\n\
              use ~::RED as MY_RED\n\
              input I {\n\
                collide_same: Color = RED\n\
                collide_other: Color = GREEN\n\
                collide_list: [Color] = RED\n\
                ok_enum: Color = Color::RED\n\
                collide_rooted: Color = ~::RED\n\
                ok_renamed: Color = MY_RED\n\
              }\n";
  let analysis = analyze_text(text);
  let schema = schema_file(&analysis);
  let diags = reported(&analysis);
  assert_eq!(
    diags
      .iter()
      .map(|d| (d.code().as_str(), d.primary()))
      .collect::<Vec<_>>(),
    [
      (CONST_ENUM_COLLISION, at(schema, text, "RED", 5)),
      (CONST_ENUM_COLLISION, at(schema, text, "GREEN", 2)),
      (CONST_ENUM_COLLISION, at(schema, text, "RED", 6)),
      (CONST_ENUM_COLLISION, at(schema, text, "~::RED", 1)),
    ]
  );
  // Check labels point to constant definition and enum value, and help offers both fixes.
  let first = diags[0];
  assert_eq!(first.labels(), 2);
  let help = first.help().expect("help on collision");
  assert!(help.contains("Color::RED"), "{help}");
  assert!(help.contains("use"), "{help}");

  let model = analysis.model();
  let color_def = lookup_def(model, "^::app::Color");
  for field in ["ok_enum", "ok_renamed"] {
    let val = model.value(default_of(model, "I", field));
    let ValueKind::Enum(ev) = val.kind() else {
      panic!("expected Enum value on `I.{field}`, got {:?}", val.kind());
    };
    assert_eq!(ev.def(), color_def);
    assert_eq!(model.member(ev.value()).name(), "RED");
  }

  // Renaming another constant TO an enum value name collides as well.
  let renamed_into = analyze_text(
    "enum Color { RED }\n\
     mod m { const OTHER: ~::Color = ~::Color::RED }\n\
     use m::OTHER as RED\n\
     input I { c: Color = RED }\n",
  );
  assert_eq!(codes(&renamed_into), [CONST_ENUM_COLLISION]);
}

#[test]
fn a_collision_is_told_by_the_last_segment() {
  let text = "mod m { const RED: i32 = 1 }\n\
              enum Color { RED }\n\
              input I { a: Color = m::RED  b: Color = Color::RED }\n\
              type Query { ok: Int }\n";
  let analysis = analyze_text(text);
  assert_eq!(codes(&analysis), [CONST_ENUM_COLLISION]);
  assert_eq!(
    reported(&analysis)[0].primary(),
    at(schema_file(&analysis), text, "m::RED", 0)
  );
}

#[test]
fn qualified_unknown_paths_ambiguous_globs_and_nearest_constant() {
  let text = "mod m { const KB: u32 = 1024 }\n\
              input I {\n\
                a: u32 = m::NOPE\n\
                b: u32 = ^::missing::X\n\
              }\n";
  let analysis = analyze_text(text);
  assert_eq!(codes(&analysis), [UNRESOLVED_PATH, UNKNOWN_PACKAGE]);

  // Ambiguous glob constant reports once.
  let ambig = analyze_text(
    "mod a { const X: i32 = 1 }\n\
     mod b { const X: i32 = 2 }\n\
     use a::*\n\
     use b::*\n\
     input I { v: i32 = X }\n",
  );
  assert_eq!(codes(&ambig), [AMBIGUOUS_GLOB]);

  // Bare unknown name keeps site code and suggests nearest constant.
  let near = analyze_text(
    "const MAX_ITEMS: u32 = 100\n\
     input I { n: u32 = MAX_ITEM }\n",
  );
  let diags = reported(&near);
  assert_eq!(diags.len(), 1);
  assert_eq!(diags[0].code().as_str(), DEFAULT);
  assert!(
    diags[0].help().is_some_and(|h| h.contains("MAX_ITEMS")),
    "{:?}",
    diags[0].help()
  );

  // Constant of non-TypeRef type used at TypeRef is refused (C2 resolves constant first).
  let const_at_typeref = analyze_text(
    "const KB: u32 = 1024\n\
     directive @tag(t: TypeRef) on OBJECT\n\
     type Query @tag(t: KB) { ok: Int }\n",
  );
  assert_eq!(codes(&const_at_typeref), [ARGUMENT]);
}

// ---------------------------------------------------------------------------------------------
// Matching by value, float rounding switch, 2M4 integer exactness, custom scalars
// ---------------------------------------------------------------------------------------------

#[test]
fn constants_match_by_value_across_scalar_types() {
  let text = "const KB: u32 = 1024\n\
              const ZERO: i32 = 0\n\
              const BIG_ID: i64 = 3000000000\n\
              const MSG: string = \"hi\"\n\
              const ONE_CH: string = \"a\"\n\
              const RAW: bytes = [1, 2]\n\
              const B: u8 = 42\n\
              const BS_WITH_CONST: bytes = [B, 7]\n\
              const FLAG: bool = true\n\
              const CH: char = 'z'\n\
              const NOTHING: i32 = null\n\
              input Ok {\n\
                as_u64: u64 = KB\n\
                as_f64: f64 = KB\n\
                as_f32: f32 = KB\n\
                as_id: id = KB\n\
                as_nz: NonZeroU32 = KB\n\
                s_id: id = MSG\n\
                s_bytes: bytes = MSG\n\
                b_bytes: bytes = RAW\n\
                b_list: bytes = BS_WITH_CONST\n\
                flag: bool = FLAG\n\
                ch: char = CH\n\
                opt: [i32] = NOTHING\n\
              }\n\
              input Bad {\n\
                narrow: u8 = KB\n\
                nz_zero: NonZeroU32 = ZERO\n\
                wide_id: id = BIG_ID\n\
                non_null: i32! = NOTHING\n\
              }\n";
  let analysis = analyze_text(text);
  let diags = reported(&analysis);
  assert_eq!(
    diags.iter().map(|d| d.code().as_str()).collect::<Vec<_>>(),
    [WIDTH, ZERO, DEFAULT, DEFAULT]
  );
  // Every constant mismatch is labelled at the constant's definition.
  for d in &diags {
    assert!(
      d.labels() > 0,
      "expected constant-definition label on {d:?}"
    );
  }
  let model = analysis.model();
  let ValueKind::Float(f64_v) = model.value(default_of(model, "Ok", "as_f64")).kind() else {
    panic!("expected float");
  };
  assert_eq!(f64_v.to_f64(), 1024.0);
  let ValueKind::Bytes(b_from_str) = model.value(default_of(model, "Ok", "s_bytes")).kind() else {
    panic!("expected bytes");
  };
  assert_eq!(b_from_str, b"hi");
  let ValueKind::Bytes(b_list) = model.value(default_of(model, "Ok", "b_list")).kind() else {
    panic!("expected bytes");
  };
  assert_eq!(b_list, &[42, 7]);
  assert!(matches!(
    model.value(default_of(model, "Ok", "opt")).kind(),
    ValueKind::Null
  ));

  // String constant to `char` respects `Options::char_from_string`.
  let ch_text = "const A: string = \"a\"\ninput I { c: char = A }\n";
  assert_eq!(codes(&analyze_text(ch_text)), [DEFAULT]);
  let ch_ok = analyze_with_opts(
    ch_text,
    &Limits::new(),
    &Options::new().with_char_from_string(true),
  );
  assert!(clean(&ch_ok), "{:#?}", ch_ok.diagnostics());
}

#[test]
fn float_constants_exact_by_default_and_2m4_integers_stay_exact() {
  let pi_text = "const PI: f64 = 3.141592653589793\n\
                 const HALF: f64 = 0.5\n\
                 const HUGE: f64 = 1e40\n\
                 input I {\n\
                   exact: f32 = HALF\n\
                   inexact: f32 = PI\n\
                   overflow: f32 = HUGE\n\
                 }\n";
  // Default (rounded_float_constants = false): HALF ok, PI site error with exact value + switch help, HUGE width-overflow.
  let off = analyze_text(pi_text);
  let diags_off = reported(&off);
  assert_eq!(
    diags_off
      .iter()
      .map(|d| d.code().as_str())
      .collect::<Vec<_>>(),
    [DEFAULT, WIDTH]
  );
  let pi_help = diags_off[0].help().expect("PI help");
  assert!(pi_help.contains("3.141592653589793"), "{pi_help}");
  assert!(pi_help.contains("rounded_float_constants"), "{pi_help}");

  // With rounded_float_constants = true: HALF ok, PI rounds to nearest f32, HUGE still width-overflow!
  let on = analyze_with_opts(
    pi_text,
    &Limits::new(),
    &Options::new().with_rounded_float_constants(true),
  );
  assert_eq!(codes(&on), [WIDTH]);
  let ValueKind::Float(pi_f32) = on
    .model()
    .value(default_of(on.model(), "I", "inexact"))
    .kind()
  else {
    panic!("expected rounded f32 for PI");
  };
  assert_eq!(pi_f32.to_f64(), f64::from(core::f64::consts::PI as f32));

  // Ruling 2 (2M4): integer constants past 2^53 (for f64) or 2^24 (for f32) stay exact even
  // with `rounded_float_constants` enabled!
  let int_text = "const EXACT53: u64 = 9007199254740992\n\
                  const INEXACT53: u64 = 9007199254740993\n\
                  const EXACT24: u32 = 16777216\n\
                  const INEXACT24: u32 = 16777217\n\
                  input I {\n\
                    ok64: f64 = EXACT53\n\
                    bad64: f64 = INEXACT53\n\
                    ok32: f32 = EXACT24\n\
                    bad32: f32 = INEXACT24\n\
                  }\n";
  for rounded in [false, true] {
    let analysis = analyze_with_opts(
      int_text,
      &Limits::new(),
      &Options::new().with_rounded_float_constants(rounded),
    );
    let diags = reported(&analysis);
    assert_eq!(
      diags.iter().map(|d| d.code().as_str()).collect::<Vec<_>>(),
      [DEFAULT, DEFAULT],
      "rounded={rounded}"
    );
    assert!(
      diags[0]
        .help()
        .is_some_and(|h| h.contains("9007199254740993") && !h.contains("rounded_float_constants")),
      "rounded={rounded}: {:?}",
      diags[0].help()
    );
  }
}

#[test]
fn custom_scalar_constant_fits_own_scalar_only() {
  let text = "scalar Json\n\
              scalar Url\n\
              const J: Json = { a: 1 }\n\
              const N: i32 = 1\n\
              input I {\n\
                ok: Json = J\n\
                wrong_custom: Url = J\n\
                wrong_prim: string = J\n\
                prim_to_custom: Json = N\n\
              }\n";
  let analysis = analyze_text(text);
  assert_eq!(codes(&analysis), [DEFAULT, DEFAULT, DEFAULT]);
  let model = analysis.model();
  let ValueKind::Literal(lit) = model.value(default_of(model, "I", "ok")).kind() else {
    panic!("expected Literal for custom scalar copy");
  };
  assert_eq!(lit.text(), "{ a: 1 }");
}

// ---------------------------------------------------------------------------------------------
// Aggregates, lone-value list wraps, locations/written flags, uniqueness, generic objects
// ---------------------------------------------------------------------------------------------

#[test]
fn aggregate_constants_copy_structurally_with_locations_and_written_flags() {
  let text = "const ONE: i32 = 1\n\
              const XS: [i32] = [10, 20]\n\
              input Point { x: i32, y: i32 = 2 }\n\
              const ORIGIN: Point = { x: 0 }\n\
              const SET_C: HashSet<i32> = set!{ 1, 2 }\n\
              const MAP_C: HashMap<string, i32> = map!{ \"a\" => 1 }\n\
              input I {\n\
                lone: [i32] = ONE\n\
                list: [i32] = XS\n\
                nested: [[i32]] = XS\n\
                pt: Point = ORIGIN\n\
                s: HashSet<u64> = SET_C\n\
                m: HashMap<string, u64> = MAP_C\n\
              }\n";
  let analysis = analyze_text(text);
  assert!(clean(&analysis), "{:#?}", analysis.diagnostics());
  let model = analysis.model();
  let one_def = lookup_def(model, "^::app::ONE");
  let xs_def = lookup_def(model, "^::app::XS");
  let origin_def = lookup_def(model, "^::app::ORIGIN");

  // `lone: [i32] = ONE` wraps ONE in a written List whose single child has Expr::Constant(ONE).
  let lone = model.value(default_of(model, "I", "lone"));
  assert!(lone.written());
  assert!(lone.expr().is_none());
  assert!(lone.path().is_none());
  let ValueKind::List(&[lone_inner]) = lone.kind() else {
    panic!("expected List");
  };
  let lone_inner_val = model.value(lone_inner);
  assert!(lone_inner_val.written());
  assert!(matches!(lone_inner_val.expr(), Some(Expr::Constant(c)) if c.def() == one_def));

  // `list: [i32] = XS` has written root with Expr::Constant(XS), non-written children inside XS.
  let list = model.value(default_of(model, "I", "list"));
  assert!(list.written());
  assert!(matches!(list.expr(), Some(Expr::Constant(c)) if c.def() == xs_def));
  let ValueKind::List(&[e0, e1]) = list.kind() else {
    panic!("expected List of 2");
  };
  assert!(!model.value(e0).written());
  assert!(!model.value(e1).written());
  assert!(model.value(e0).expr().is_none());
  assert!(model.value(e1).expr().is_none());

  // `nested: [[i32]] = XS` wraps each element in a non-written single-element list.
  let ValueKind::List(&[n0, n1]) = model.value(default_of(model, "I", "nested")).kind() else {
    panic!("expected nested List of 2");
  };
  assert!(matches!(model.value(n0).kind(), ValueKind::List(&[_])));
  assert!(matches!(model.value(n1).kind(), ValueKind::List(&[_])));

  // `pt: Point = ORIGIN` carries both `x` (written in ORIGIN) and `y` (default-filled in ORIGIN).
  let pt = model.value(default_of(model, "I", "pt"));
  assert!(pt.written());
  assert!(matches!(pt.expr(), Some(Expr::Constant(c)) if c.def() == origin_def));
  let ValueKind::Object(entries) = pt.kind() else {
    panic!("expected Object");
  };
  assert_eq!(entries.len(), 2);
  assert!(entries[0].name().is_some());
  assert!(entries[1].name().is_none());
}

#[test]
fn set_and_map_uniqueness_with_constants_and_generic_objects() {
  // Literal + constant with same value in one set -> duplicate detected.
  let dup = analyze_text(
    "const KB: u32 = 1024\n\
     input I { s: HashSet<u32> = set!{ KB, 1024 } }\n",
  );
  assert_eq!(codes(&dup), [COLLECTION]);

  // Float set constant whose elements collide when rounded to f32.
  let rounded_dup = analyze_with_opts(
    "scalar FloatSet<T> @set\n\
     const S: FloatSet<f64> = set!{ 1.0, 1.00000001 }\n\
     input I { s: FloatSet<f32> = S }\n",
    &Limits::new(),
    &Options::new().with_rounded_float_constants(true),
  );
  assert_eq!(codes(&rounded_dup), [COLLECTION]);

  // Generic input object constant copied to a compatible and an incompatible instantiation.
  let gen_obj = analyze_text(
    "input Box<T> { v: T }\n\
     const SMALL: Box<u8> = { v: 10 }\n\
     const EMPTY: Box<u8> = {}\n\
     input Use {\n\
       ok: Box<u32> = SMALL\n\
       missing_req: Box<u8!> = EMPTY\n\
     }\n",
  );
  assert_eq!(codes(&gen_obj), [MISSING_FIELD]);
}

// ---------------------------------------------------------------------------------------------
// Cycles: direct, mutual, through omitted input-object default fills (gate S5), pure default cycle
// ---------------------------------------------------------------------------------------------

#[test]
fn constant_cycles_direct_mutual_and_through_default_fill() {
  // Direct self-cycle.
  let direct = analyze_text("const A: i32 = A\ninput I { x: i32 = A }\n");
  assert_eq!(codes(&direct), [CONST_CYCLE]);

  // Mutual cycle reports once at the least constant (`A`), with labels along the cycle.
  let mutual = analyze_text(
    "const A: i32 = B\n\
     const B: i32 = C\n\
     const C: i32 = A\n\
     const D: i32 = A\n",
  );
  let diags = reported(&mutual);
  assert_eq!(diags.len(), 1);
  assert_eq!(diags[0].code().as_str(), CONST_CYCLE);
  assert_eq!(diags[0].labels(), 3);

  // Gate S5: cycle through omitted input-object default fill reports `constant-cycle` once at
  // `ROOTS`, and NEITHER `resource-limit` NOR `input-object-default-value-cycle`.
  let fill_cycle = analyze_text(
    "const ROOTS: [Node] = [{}]\n\
     input Node {\n  next: [Node] = ROOTS\n}\n",
  );
  assert_eq!(codes(&fill_cycle), [CONST_CYCLE]);

  // Reverse declaration order gives the same single `constant-cycle`.
  let fill_cycle_rev = analyze_text(
    "input Node {\n  next: [Node] = ROOTS\n}\n\
     const ROOTS: [Node] = [{}]\n",
  );
  assert_eq!(codes(&fill_cycle_rev), [CONST_CYCLE]);

  // Gate S5 through a generic input object whose field type is rebuilt under the fill's arguments.
  let generic_fill_cycle = analyze_text(
    "input Wrap<T = Wrap<Wrap<i32>>> {\n  next: [T] = ROOTS\n}\n\
     const ROOTS: [Wrap<Wrap<i32>>] = [{}]\n",
  );
  assert_eq!(codes(&generic_fill_cycle), [CONST_CYCLE]);

  // Pure default cycle (no constant on the cycle) still reports `input-object-default-value-cycle`.
  let pure_default = analyze_text(
    "input Loop { next: Loop = {} }\n\
     const X: Loop = {}\n",
  );
  assert_eq!(codes(&pure_default), [DEFAULT_CYCLE]);
}

// ---------------------------------------------------------------------------------------------
// Generics (written & D11 derived instantiations)
// ---------------------------------------------------------------------------------------------

#[test]
fn constants_in_generic_and_derived_instantiations() {
  let text = "const KB: u32 = 1024\n\
              enum Color { RED }\n\
              const RED: Color = Color::RED\n\
              input Box<T = u32> { v: T = KB }\n\
              input EnumBox<T = Color> { v: T = RED }\n\
              input Wrap<T> { b: Box<T> }\n\
              type Query {\n\
                ok(b: Box<u32>): Int\n\
                bad(b: Box<u8>): Int\n\
                derived_bad(w: Wrap<i8>): Int\n\
                collide(e: EnumBox<Color>): Int\n\
              }\n";
  let analysis = analyze_text(text);
  // `RED` is refused where `EnumBox` writes it, under its default type, and at no occurrence.
  assert_eq!(codes(&analysis), [DEFAULT, DEFAULT, DEFAULT]);
}

// ---------------------------------------------------------------------------------------------
// Cost and memory reuse (gate M4)
// ---------------------------------------------------------------------------------------------

#[test]
fn constant_copies_reuse_int_row_and_cap_at_max_values() {
  // Wide u1024 constant copied 100 times adds zero extra IntRows and zero extra magnitude bytes!
  let mut one_use = String::from(
    "const BIG: u1024 = 0x123456789ABCDEF0123456789ABCDEF0123456789ABCDEF0123456789ABCDEF0\n\
     input One {\n  f0: u1024 = BIG\n}\n\
     type Query { ok: Int }\n",
  );
  let a1 = analyze_wide(&one_use, &Limits::new(), &Options::new());
  assert!(clean(&a1), "{:#?}", a1.diagnostics());
  let ints_1 = test_support::int_count(a1.model());
  let mags_1 = test_support::magnitudes_len(a1.model());
  assert_eq!(ints_1, 1);
  assert!(mags_1 > 0);

  one_use.push_str("input Many {\n");
  for i in 0..100 {
    one_use.push_str(&format!("  f{i}: u1024 = BIG\n"));
  }
  one_use.push_str("}\n");
  let a100 = analyze_wide(&one_use, &Limits::new(), &Options::new());
  assert!(clean(&a100), "{:#?}", a100.diagnostics());
  assert_eq!(test_support::int_count(a100.model()), ints_1);
  assert_eq!(test_support::magnitudes_len(a100.model()), mags_1);

  // Copying a list constant past `Limits::max_values` stops with `resource-limit`.
  let mut list_text =
    String::from("const XS: [i32] = [1, 2, 3, 4, 5, 6, 7, 8, 9, 10]\ninput I {\n");
  for i in 0..10 {
    list_text.push_str(&format!("  f{i}: [i32] = XS\n"));
  }
  list_text.push_str("}\ntype Query { ok: Int }\n");
  let capped = analyze_with_opts(
    &list_text,
    &Limits::new().with_max_values(50),
    &Options::new(),
  );
  assert!(codes(&capped).contains(&LIMIT), "{:?}", codes(&capped));
}

// ---------------------------------------------------------------------------------------------
// Both parser layers agree & permutation determinism
// ---------------------------------------------------------------------------------------------

#[cfg(all(feature = "rowan_0_17", feature = "std"))]
#[test]
fn syntactic_and_lossless_agree_on_constants() {
  use smear::{analysis::graphqlx::analyze_with, parser::graphqlx::Lossless};

  for text in [
    "const KB: u32 = 1024\ninput I { a: u64 = KB b: u8 = KB }\n",
    "const ROOTS: [Node] = [{}]\ninput Node { next: [Node] = ROOTS }\n",
    "enum Color { RED }\nconst RED: Color = Color::RED\ninput I { c: Color = RED }\n",
    "type User { id: Int }\nconst U: User = 1\n",
  ] {
    let syn = analyze_text(text);
    let root: Package<&str> = Package::new("app", Layout::Flat, Tier::Std)
      .with_files([SourceFile::new("schema.graphqlx", text)]);
    let (lossless, _) = analyze_with(
      &Lossless::new(),
      &root,
      &[],
      &Limits::new(),
      &Options::new(),
    );
    assert_eq!(codes(&lossless), codes(&syn), "{text}");
  }
}

#[test]
fn permuting_files_keeps_constant_ids_and_diagnostics_identical() {
  let f1 = SourceFile::new("a.graphqlx", "const B: u32 = A\ntype Query { ok: Int }\n");
  let f2 = SourceFile::new("b.graphqlx", "const A: u32 = 42\ninput I { x: u64 = B }\n");
  let p1 = Package::new("app", Layout::Flat, Tier::Std).with_files([f1, f2]);
  let f1b = SourceFile::new("a.graphqlx", "const B: u32 = A\ntype Query { ok: Int }\n");
  let f2b = SourceFile::new("b.graphqlx", "const A: u32 = 42\ninput I { x: u64 = B }\n");
  let p2 = Package::new("app", Layout::Flat, Tier::Std).with_files([f2b, f1b]);

  let a1 = analyze(&p1, &[], &Limits::new(), &Options::new());
  let a2 = analyze(&p2, &[], &Limits::new(), &Options::new());
  assert!(clean(&a1) && clean(&a2));
  assert_eq!(
    lookup_def(a1.model(), "^::app::A"),
    lookup_def(a2.model(), "^::app::A")
  );
  assert_eq!(
    lookup_def(a1.model(), "^::app::B"),
    lookup_def(a2.model(), "^::app::B")
  );
  assert_eq!(
    default_of(a1.model(), "I", "x"),
    default_of(a2.model(), "I", "x")
  );
}

// ---------------------------------------------------------------------------------------------
// Codex R1 regressions (nested defaults, pre-eval limits, sharing, OneOf, custom scalar
// generics, string-to-bytes dedup, set duplicate scratch, independent cycles, near-miss budget)
// ---------------------------------------------------------------------------------------------

fn const_value(model: &Model, name: &str) -> ValueId {
  let def = lookup_def(model, &format!("^::app::{name}"));
  model
    .def(def)
    .constant()
    .unwrap_or_else(|| panic!("`{name}` is not a constant"))
    .value()
}

fn object_field_value(model: &Model, obj: ValueId, field: &str) -> Option<ValueId> {
  let ValueKind::Object(fields) = model.value(obj).kind() else {
    panic!("expected Object value");
  };
  fields
    .iter()
    .find(|f| model.member(f.field()).name() == field)
    .map(|f| f.value())
}

fn read_int_i128(model: &Model, id: ValueId) -> Option<i128> {
  match model.value(id).kind() {
    ValueKind::Int(int) => int.to_i128(),
    _ => None,
  }
}

#[test]
fn nested_defaults_preserved_in_constant_copy_and_recursive_default_stops() {
  let text = "\
    input N { child: N x: Int = 7 }\n\
    const A: N = { child: {} }\n\
    const B: N = A\n\
    type Query { ok: Int }\n";
  let r = analyze_text(text);
  assert!(clean(&r), "{:#?}", r.diagnostics());
  let m = r.model();
  for name in ["A", "B"] {
    let root = const_value(m, name);
    let x = object_field_value(m, root, "x").expect("outer x default filled");
    assert_eq!(read_int_i128(m, x), Some(7), "{name}.x");
    let child = object_field_value(m, root, "child").expect("child present");
    let cx = object_field_value(m, child, "x").expect("nested child.x default filled");
    assert_eq!(read_int_i128(m, cx), Some(7), "{name}.child.x");
  }

  // A default that needs a copy of itself is reported, and its field is absent.
  let rec = "\
    input Loop { next: Loop = {} }\n\
    const C: Loop = {}\n\
    type Query { ok: Int }\n";
  let r = analyze_text(rec);
  assert_eq!(codes(&r), [DEFAULT_CYCLE]);
  let m = r.model();
  assert!(object_field_value(m, const_value(m, "C"), "next").is_none());
}

#[test]
fn pre_eval_budget_exhaustion_never_leaves_silent_unresolved_constant() {
  let text = "\
    const L: [Int] = [1]\n\
    const M: [Int] = L\n\
    type Query { ok: Int }\n";
  for steps in 0..=20u32 {
    let r = analyze_with_opts(
      text,
      &Limits::new().with_max_value_steps(steps),
      &Options::new(),
    );
    if clean(&r) {
      let m = r.model();
      for name in ["L", "M"] {
        let ValueKind::List(items) = m.value(const_value(m, name)).kind() else {
          panic!("steps={steps}: expected List for {name}");
        };
        assert_eq!(items.len(), 1, "steps={steps}: {name}");
        assert_eq!(
          read_int_i128(m, items[0]),
          Some(1),
          "steps={steps}: {name}[0] must not be Unresolved"
        );
      }
    } else {
      assert!(
        codes(&r).contains(&LIMIT),
        "steps={steps}: expected resource-limit, got {:?}",
        codes(&r)
      );
    }
  }
}

#[test]
fn aggregate_aliases_share_subtrees_and_dag_expansion_caps_at_max_values() {
  use std::fmt::Write as _;

  // 200 aliases of a 200-element list (and 50 cross-type copies) succeed under default limits
  // without quadratic ConstVal expansion.
  let mut src = String::from("const A0: [i32] = [");
  for i in 0..200 {
    if i > 0 {
      src.push_str(", ");
    }
    let _ = write!(src, "{i}");
  }
  src.push_str("]\n");
  for i in 1..200 {
    let _ = writeln!(src, "const A{i}: [i32] = A{}", i - 1);
  }
  for i in 0..50 {
    let _ = writeln!(src, "const B{i}: [i64] = A199");
  }
  src.push_str("type Query { ok: Int }\n");
  let r = analyze_with_opts(
    &src,
    &Limits::new().with_max_values(100_000),
    &Options::new(),
  );
  assert!(clean(&r), "{:#?}", r.diagnostics());

  // Exponential DAG of input-object constants caps cleanly at `max_values`.
  let mut dag = String::from("input Pair { a: Pair b: Pair }\nconst P0: Pair = {}\n");
  for i in 1..=25 {
    let _ = writeln!(dag, "const P{i}: Pair = {{ a: P{} b: P{} }}", i - 1, i - 1);
  }
  dag.push_str("type Query { ok: Int }\n");
  let capped = analyze_with_opts(&dag, &Limits::new().with_max_values(500), &Options::new());
  assert!(
    codes(&capped).contains(&LIMIT),
    "expected resource-limit on exponential DAG, got {:?}",
    codes(&capped)
  );
}

#[test]
fn omitted_defaults_dependency_graph_charges_max_value_steps() {
  use std::fmt::Write as _;

  let mut src = String::from("input Big {\n");
  for i in 0..50 {
    let _ = writeln!(src, "  f{i}: Int = {i}");
  }
  src.push_str("}\n");
  for i in 0..50 {
    let _ = writeln!(src, "const C{i}: Big = {{}}");
  }
  src.push_str("type Query { ok: Int }\n");
  let r = analyze_with_opts(
    &src,
    &Limits::new().with_max_value_steps(100),
    &Options::new(),
  );
  assert!(
    codes(&r).contains(&LIMIT),
    "expected resource-limit when omitted defaults graph exceeds step budget, got {:?}",
    codes(&r)
  );
}

#[test]
fn oneof_refuses_null_constants_and_keeps_enum_collision_precedence() {
  let oneof_null = "smear::schema::oneof-input-object-field-null";
  for src in [
    "input Pick @oneOf { n: Int }\nconst NIL: Int = null\nconst BAD: Pick = { n: NIL }\ntype Query { ok: Int }\n",
    "input Pick @oneOf { n: Int }\nconst NIL: Int = null\nconst NIL2: Int = NIL\nconst BAD: Pick = { n: NIL2 }\ntype Query { ok: Int }\n",
    "input Pick @oneOf { n: Int }\nconst NIL: Int = null\ninput U { p: Pick = { n: NIL } }\ntype Query { ok: Int }\n",
    "input Pick @oneOf { n: Int }\nconst NIL: Int = null\ninput G<T = Pick> { p: T = { n: NIL } }\ntype Query { ok(g: G<Pick>): Int }\n",
  ] {
    let r = analyze_text(src);
    let found = codes(&r);
    assert!(
      found.contains(&oneof_null) || found.contains(&INVALID_CONST) || found.contains(&DEFAULT),
      "expected OneOf null rejection for {src}, got {found:?}"
    );
    assert!(
      !clean(&r),
      "OneOf null constant must not pass cleanly: {src}"
    );
  }

  // Enum value takes precedence over constant of the same name (`constant-enum-collision` warning),
  // so `{ e: NIL }` resolves to enum member `E::NIL`, not null constant `NIL`.
  let collide = "\
    enum E { NIL }\n\
    const NIL: Int = null\n\
    input PickE @oneOf { e: E }\n\
    const OK: PickE = { e: NIL }\n\
    type Query { ok: Int }\n";
  let r = analyze_text(collide);
  assert_eq!(codes(&r), [CONST_ENUM_COLLISION]);
}

#[test]
fn string_to_bytes_conversion_deduplicates_shared_payloads() {
  let payload = "x".repeat(256);
  let refs = vec!["S"; 32].join(", ");
  let src = format!(
    "const S: String = \"{payload}\"\n\
     const XS: [String] = [{refs}]\n\
     const Y: [bytes] = XS\n\
     type Query {{ ok: Int }}\n"
  );
  let r = analyze_text(&src);
  assert!(clean(&r), "{:#?}", r.diagnostics());
  assert_eq!(
    test_support::magnitudes_len(r.model()),
    256,
    "shared String-to-bytes conversion must store the payload once, not once per element"
  );
}

#[test]
fn custom_scalar_constants_do_not_cross_generic_instantiations() {
  let bad = "\
    scalar Box<T>\n\
    const A: Box<Int> = 7\n\
    const B: Box<String> = A\n\
    type Query { ok: Int }\n";
  assert_eq!(codes(&analyze_text(bad)), [INVALID_CONST]);

  let ok = "\
    scalar Box<T>\n\
    const A: Box<Int> = 7\n\
    const C: Box<Int>! = A\n\
    type Query { ok: Int }\n";
  let r = analyze_text(ok);
  assert!(clean(&r), "{:#?}", r.diagnostics());
}

#[test]
fn repeated_large_string_constant_in_set_reports_duplicate_without_scratch_bloat() {
  let payload = "s".repeat(4096);
  let refs = vec!["BIG"; 512].join(", ");
  let src = format!(
    "const BIG: String = \"{payload}\"\n\
     const S: HashSet<String> = set!{{ {refs} }}\n\
     input I {{ s: HashSet<String> = set!{{ {refs} }} }}\n\
     type Query {{ ok: Int }}\n"
  );
  let r = analyze_text(&src);
  let found = codes(&r);
  assert!(
    found.iter().filter(|&&c| c == COLLECTION).count() >= 2,
    "expected duplicate-element diagnostics on both constant and field set, got {found:?}"
  );
}

#[test]
fn many_independent_constant_cycles_scale_linearly() {
  use std::fmt::Write as _;

  let mut src = String::new();
  for i in 0..200 {
    let _ = writeln!(src, "const C{i}: Int = C{i}");
  }
  src.push_str("type Query { ok: Int }\n");
  let r = analyze_with_opts(
    &src,
    &Limits::new().with_max_diagnostics(300),
    &Options::new(),
  );
  let found = codes(&r);
  assert_eq!(
    found.iter().filter(|&&c| c == CONST_CYCLE).count(),
    200,
    "expected 200 constant-cycle diagnostics, got {:?}",
    found.len()
  );
}

#[test]
fn near_miss_constant_search_respects_budget_amid_many_types() {
  use std::fmt::Write as _;

  let mut src = String::from("const ALPHA: Int = 1\n");
  for i in 0..1000 {
    let _ = writeln!(src, "type T{i} {{ a: Int }}");
  }
  src.push_str("const BAD: Int = ALPHB\ntype Query { ok: Int }\n");
  let full = analyze_text(&src);
  assert_eq!(codes(&full), [INVALID_CONST]);
  assert!(
    reported(&full)[0]
      .help()
      .is_some_and(|h| h.contains("ALPHA")),
    "expected near-miss constant suggestion with full budget, got {:?}",
    reported(&full)[0].help()
  );

  // With only 50 near-miss visits allowed, the 1,000 non-constant type bindings must exhaust the
  // budget instead of being scanned for free.
  let tight = analyze_with_opts(
    &src,
    &Limits::new().with_max_near_miss_comparisons(50),
    &Options::new(),
  );
  assert_eq!(codes(&tight), [INVALID_CONST]);
  assert_eq!(
    reported(&tight)[0].help(),
    None,
    "tight near-miss budget must stop on non-constant bindings"
  );
}

#[test]
fn null_constant_coerced_to_non_null_does_not_poison_nullable_sibling() {
  let text = "\
    const A: i32 = null\n\
    const B: i64! = A\n\
    const C: i64 = A\n\
    type Query { ok: Int }\n";
  let r = analyze_text(text);
  assert_eq!(codes(&r), [INVALID_CONST]);
  assert!(matches!(
    r.model().value(const_value(r.model(), "C")).kind(),
    ValueKind::Null
  ));
}

#[test]
fn extern_collection_kept_literal_constant_copies_at_own_type_only() {
  let opts = Options::new().with_extern_collections_as_written(true);
  let decls = "\
    scalar IndexSet<T> @set @extern(lang: \"rust\", type: \"indexmap::IndexSet\")\n\
    scalar IndexMap<K, V> @map @extern(lang: \"rust\", type: \"indexmap::IndexMap\")\n\
    const A: IndexSet<i32> = \"a,b\"\n\
    const L: IndexSet<i32> = [1, 2]\n\
    const M1: IndexMap<String, i32> = \"k=1\"\n";

  // Same canonical closed type works across direct aliases, non-null, lists, objects, and generics.
  let ok = format!(
    "{decls}\
     const B: IndexSet<i32> = A\n\
     const C: IndexSet<i32>! = A\n\
     const L2: IndexSet<i32>! = L\n\
     const D: [IndexSet<i32>] = A\n\
     const E: [IndexSet<i32>] = [A]\n\
     const M2: IndexMap<String, i32>! = M1\n\
     input Box<T> {{ x: T }}\n\
     const BOX1: Box<IndexSet<i32>> = {{ x: A }}\n\
     const BOX2: Box<IndexSet<i32>!> = BOX1\n\
     input G<T = IndexSet<i32>> {{ x: T = A }}\n\
     type Query {{ ok(g: G<IndexSet<i32>>): Int }}\n"
  );
  let r = analyze_with_opts(&ok, &Limits::new(), &opts);
  assert!(clean(&r), "{:#?}", r.diagnostics());
  let m = r.model();
  let a_def = lookup_def(m, "^::app::A");
  let l_def = lookup_def(m, "^::app::L");
  let m1_def = lookup_def(m, "^::app::M1");
  for (name, expected_def, expected_kind, expected_text) in [
    ("B", a_def, LiteralKind::String, "\"a,b\""),
    ("C", a_def, LiteralKind::String, "\"a,b\""),
    ("L2", l_def, LiteralKind::List, "[1, 2]"),
    ("M2", m1_def, LiteralKind::String, "\"k=1\""),
  ] {
    let val = m.value(const_value(m, name));
    match val.kind() {
      ValueKind::Literal(lit) => {
        assert_eq!(lit.kind(), expected_kind, "{name}");
        assert_eq!(lit.text(), expected_text, "{name}");
      }
      other => panic!("{name}: expected Literal, got {other:?}"),
    }
    assert!(
      matches!(val.expr(), Some(Expr::Constant(c)) if c.def() == expected_def),
      "{name}: expected Expr::Constant"
    );
  }
  let ValueKind::List(d_items) = m.value(const_value(m, "D")).kind() else {
    panic!("D must be a lone-value wrapped list");
  };
  assert_eq!(d_items.len(), 1);
  assert!(matches!(
    m.value(d_items[0]).kind(),
    ValueKind::Literal(lit) if lit.text() == "\"a,b\""
  ));
  let ValueKind::Object(box2_fields) = m.value(const_value(m, "BOX2")).kind() else {
    panic!("BOX2 must be an object");
  };
  assert_eq!(box2_fields.len(), 1);
  assert!(matches!(
    m.value(box2_fields[0].value()).kind(),
    ValueKind::Literal(lit) if lit.text() == "\"a,b\""
  ));

  // Mismatched type arguments, distinct extern collections, non-extern collections, and mismatched
  // generic instantiations must all be refused.
  for (bad, want) in [
    (
      format!("{decls}const BAD: IndexSet<i64> = A\ntype Query {{ ok: Int }}\n"),
      INVALID_CONST,
    ),
    (
      format!("{decls}const BAD: IndexMap<String, i64> = M1\ntype Query {{ ok: Int }}\n"),
      INVALID_CONST,
    ),
    (
      format!("{decls}const BAD: IndexMap<String, i32> = A\ntype Query {{ ok: Int }}\n"),
      INVALID_CONST,
    ),
    (
      format!("{decls}const BAD: HashSet<i32> = A\ntype Query {{ ok: Int }}\n"),
      COLLECTION,
    ),
    (
      format!(
        "{decls}input G<T = IndexSet<i32>> {{ x: T = A }}\ntype Query {{ ok(g: G<IndexSet<i64>>): Int }}\n"
      ),
      DEFAULT,
    ),
  ] {
    let res = analyze_with_opts(&bad, &Limits::new(), &opts);
    assert_eq!(codes(&res), [want], "{bad}");
  }
}

#[test]
fn null_constant_at_required_directive_argument_and_input_field() {
  let has_const_label = |diag: &Diagnostic| {
    (0..diag.labels())
      .filter_map(|i: usize| diag.label(i))
      .any(|l| l.text() == "constant defined here")
  };

  // Direct and chained null constants at required directive arguments report
  // `missing-required-directive-argument` at the constant use, labelled at the constant definition,
  // and retain `Expr::Constant`.
  for (use_name, def_name) in [("NIL", "^::app::NIL"), ("NIL2", "^::app::NIL2")] {
    let dir_src = format!(
      "const NIL: Int = null\n\
       const NIL2: Int = NIL\n\
       directive @req(x: Int!) on OBJECT\n\
       type Query @req(x: {use_name}) {{ ok: Int }}\n"
    );
    let r = analyze_text(&dir_src);
    assert_eq!(codes(&r), [MISSING_ARG], "{dir_src}");
    let schema = schema_file(&r);
    let diag = reported(&r)[0];
    let want_use = at(schema, &dir_src, &format!("x: {use_name}"), 0);
    let want_span = want_use.span().expect("span");
    let want_use = Location::new(
      schema.get(),
      SimpleSpan::new(want_span.start() + 3, want_span.end()),
    );
    assert_eq!(diag.primary(), want_use, "{dir_src}");
    assert!(
      has_const_label(diag),
      "expected constant definition label on {diag:#?}"
    );
    let m = r.model();
    let app = m.def(lookup_def(m, "^::app::Query")).applications()[0];
    let arg_val = m.value(m.application(app).arguments()[0].value());
    let expected_def = lookup_def(m, def_name);
    assert!(
      matches!(arg_val.expr(), Some(Expr::Constant(c)) if c.def() == expected_def),
      "expected Expr::Constant({def_name}) on required directive argument"
    );

    // Required input object field reports `missing-required-input-object-field` at the use,
    // labelled at the constant definition, and retains `Expr::Constant`.
    let field_src = format!(
      "const NIL: Int = null\n\
       const NIL2: Int = NIL\n\
       input Req {{ x: Int! }}\n\
       const BAD: Req = {{ x: {use_name} }}\n\
       type Query {{ ok: Int }}\n"
    );
    let rf = analyze_text(&field_src);
    assert_eq!(codes(&rf), [MISSING_FIELD], "{field_src}");
    let schema_f = schema_file(&rf);
    let diag_f = reported(&rf)[0];
    let want_f = at(schema_f, &field_src, &format!("x: {use_name}"), 0);
    let want_f_span = want_f.span().expect("span");
    let want_f = Location::new(
      schema_f.get(),
      SimpleSpan::new(want_f_span.start() + 3, want_f_span.end()),
    );
    assert_eq!(diag_f.primary(), want_f, "{field_src}");
    assert!(
      has_const_label(diag_f),
      "expected constant definition label on {diag_f:#?}"
    );
    let mf = rf.model();
    let ValueKind::Object(entries) = mf.value(const_value(mf, "BAD")).kind() else {
      panic!("BAD must be an object");
    };
    let expected_def_f = lookup_def(mf, def_name);
    assert!(
      matches!(mf.value(entries[0].value()).expr(), Some(Expr::Constant(c)) if c.def() == expected_def_f),
      "expected Expr::Constant({def_name}) on required input field"
    );
  }

  // Non-null argument/field with a default is not required and keeps the site invalid-value code.
  let defaulted = "\
    const NIL: Int = null\n\
    directive @opt(x: Int! = 1) on OBJECT\n\
    input Opt { x: Int! = 1 }\n\
    const BAD: Opt = { x: NIL }\n\
    type Query @opt(x: NIL) { ok: Int }\n";
  let rd = analyze_text(defaulted);
  let found_d = codes(&rd);
  assert!(
    found_d.len() == 2 && found_d.contains(&ARGUMENT) && found_d.contains(&INVALID_CONST),
    "defaulted non-null sites must emit site codes, got {found_d:?}"
  );

  // OneOf null constant refusal includes the constant definition label.
  let oneof = "\
    const NIL: Int = null\n\
    input Pick @oneOf { n: Int }\n\
    const BAD: Pick = { n: NIL }\n\
    type Query { ok: Int }\n";
  let ro = analyze_text(oneof);
  assert_eq!(codes(&ro), [INVALID_CONST]);
  assert!(
    has_const_label(reported(&ro)[0]),
    "expected constant definition label on OneOf null constant refusal"
  );

  // Enum-collision precedence still governs at required directive arguments and required fields.
  let collide = "\
    enum Color { NIL }\n\
    const NIL: Int = null\n\
    directive @ec(c: Color!) on OBJECT\n\
    input Ec { c: Color! }\n\
    const BAD: Ec = { c: NIL }\n\
    type Query @ec(c: NIL) { ok: Int }\n";
  let rc = analyze_text(collide);
  assert_eq!(codes(&rc), [CONST_ENUM_COLLISION, CONST_ENUM_COLLISION]);
}

// ---------------------------------------------------------------------------------------------
// What a constant gives a written set is paid for
// ---------------------------------------------------------------------------------------------

/// Eight `String` constants of `len` bytes that differ in their last one, and the literal of a set
/// of the eight, a field's default, which is the last value of the program.
fn set_of_constants(len: usize) -> (String, String) {
  let names: Vec<String> = (0..8).map(|i: usize| format!("T{i}")).collect();
  let mut text = String::new();
  for (i, name) in names.iter().enumerate() {
    text.push_str(&format!(
      "const {name}: String = \"{}{i}\"\n",
      "s".repeat(len - 1)
    ));
  }
  let set = format!("set!{{ {} }}", names.join(", "));
  text.push_str(&format!(
    "type Query {{ ok: Int }}\ninput I {{ s: HashSet<String> = {set} }}\n"
  ));
  (text, set)
}

#[test]
fn a_set_pays_for_what_its_constants_render() {
  let [short, long] = [640, 1280].map(|len: usize| {
    let analysis = analyze_text(&set_of_constants(len).0);
    assert!(clean(&analysis), "{:#?}", analysis.diagnostics());
    test_support::spent(&analysis).value_steps
  });
  // A step for each 64 bytes: ten more for each of the eight.
  assert_eq!(long - short, 80);
}

#[test]
fn a_set_that_cannot_pay_is_a_limit_at_the_set() {
  let (text, set) = set_of_constants(640);
  let spent = test_support::spent(&analyze_text(&text)).value_steps;
  let analysis = analyze_with_opts(
    &text,
    &Limits::new().with_max_value_steps(spent - 1),
    &Options::new(),
  );
  assert_eq!(codes(&analysis), [LIMIT]);
  assert_eq!(
    reported(&analysis)[0].primary(),
    at(schema_file(&analysis), &text, &set, 0)
  );
}

/// Holds the work an analysis of `make(n)` takes to a multiple of `n`: twice the program is no
/// more than about twice the work.
fn linear(make: impl Fn(usize) -> String) {
  let n = 256;
  let small = test_support::work(&analyze_free(&make(n)));
  let large = test_support::work(&analyze_free(&make(2 * n)));
  assert!(small > 0, "nothing was counted");
  assert!(
    large * 10 <= small * 22,
    "{small} turns at {n}, and {large} at twice that"
  );
}

/// `parts` joined, and the same reversed: one program with its definitions, or its fields, in both
/// orders.
fn both_orders(parts: &[&str], separator: &str) -> [String; 2] {
  let mut reversed: Vec<&str> = parts.to_vec();
  reversed.reverse();
  [parts.join(separator), reversed.join(separator)]
}

/// The codes of `analysis`, each once, in order.
fn code_set(analysis: &Analysis) -> Vec<&'static str> {
  let mut found = codes(analysis);
  found.sort_unstable();
  found.dedup();
  found
}

/// Each secondary label of `diagnostic`, its text and where it is.
fn labels_of(diagnostic: &Diagnostic) -> Vec<(String, Location)> {
  (0..diagnostic.labels())
    .filter_map(|index: usize| diagnostic.label(index))
    .map(|label| (label.text().to_string(), label.location()))
    .collect()
}

const PAIR: &str = "input N { l: N  r: N }\ntype Query { ok: Int }\n";

// ---------------------------------------------------------------------------------------------
// Which constants are on a cycle, and how one is reported
// ---------------------------------------------------------------------------------------------

#[test]
fn a_constant_beside_a_cycle_is_not_on_it() {
  let text = "const A: Int = B\nconst B: Int = C\nconst C: Int = B\ntype Query { ok: Int }\n";
  let found = analyze_text(text);
  assert_eq!(codes(&found), [CONST_CYCLE]);
  assert_eq!(
    reported(&found)[0].primary(),
    at(schema_file(&found), text, "B", 1)
  );
}

#[test]
fn a_done_constant_may_be_open() {
  let text = format!(
    "const A: N = {{ l: B  r: C }}\nconst B: N = {{ l: A }}\nconst C: N = {{ l: B }}\n\
     input U {{ c: N = C }}\n{PAIR}"
  );
  let found = analyze_text(&text);
  assert_eq!(codes(&found), [CONST_CYCLE]);
  assert_eq!(
    reported(&found)[0].primary(),
    at(schema_file(&found), &text, "A", 0)
  );
  let model = found.model();
  assert!(matches!(
    model.value(default_of(model, "U", "c")).kind(),
    ValueKind::Unresolved
  ));
}

#[test]
fn the_least_of_a_component_is_named() {
  let text =
    format!("const A: N = {{ l: C }}\nconst B: N = {{ l: C }}\nconst C: N = {{ l: B }}\n{PAIR}");
  let found = analyze_text(&text);
  assert_eq!(codes(&found), [CONST_CYCLE]);
  assert_eq!(
    reported(&found)[0].primary(),
    at(schema_file(&found), &text, "B", 0)
  );
}

#[test]
fn each_label_is_a_step_of_the_cycle() {
  let beside = "const A: Int = B\nconst B: Int = C\nconst C: Int = B\ntype Query { ok: Int }\n";
  let open = format!(
    "const A: N = {{ l: B  r: C }}\nconst B: N = {{ l: A }}\nconst C: N = {{ l: B }}\n{PAIR}"
  );
  let least =
    format!("const A: N = {{ l: C }}\nconst B: N = {{ l: C }}\nconst C: N = {{ l: B }}\n{PAIR}");
  // The names read on the way, each with which of its occurrences the read is.
  for (text, way) in [
    (beside, [("C", 0), ("B", 2)]),
    (open.as_str(), [("B", 0), ("A", 1)]),
    (least.as_str(), [("C", 1), ("B", 1)]),
  ] {
    let found = analyze_text(text);
    let source = schema_file(&found);
    let expected: Vec<(String, Location)> = way
      .iter()
      .map(|&(name, occurrence): &(&str, usize)| {
        (
          format!("references `{name}` here"),
          at(source, text, name, occurrence),
        )
      })
      .collect();
    assert_eq!(labels_of(reported(&found)[0]), expected, "{text}");
  }
}

#[test]
fn a_constant_asked_only_for_null_is_a_need() {
  let sets =
    both_orders(&["const A: I = { f: B }", "const B: Int = A"], "\n").map(|constants: String| {
      code_set(&analyze_text(&format!(
        "type Obj {{ x: Int }}\ninput I {{ f: Obj! }}\n{constants}\ntype Query {{ ok: Int }}\n"
      )))
    });
  assert_eq!(sets[0], sets[1]);
  assert!(sets[0].contains(&CONST_CYCLE), "{sets:?}");
}

#[test]
fn a_collision_asked_for_null_is_no_cycle() {
  let found = code_set(&analyze_text(
    "enum Color { RED }\n\
     input I { c: Color! }\n\
     const RED: I = { c: RED }\n\
     type Query { ok: Int }\n",
  ));
  assert!(found.contains(&CONST_ENUM_COLLISION), "{found:?}");
  assert!(!found.contains(&CONST_CYCLE), "{found:?}");
}

// ---------------------------------------------------------------------------------------------
// Cycles of defaults a constant leaves out
// ---------------------------------------------------------------------------------------------

#[test]
fn each_cycle_a_constant_leaves_out_is_reported() {
  let text = "input A { a: A = {} }\n\
              input B { b: B = {} }\n\
              input P { a: A = {}  b: B = {} }\n\
              const K: P = {}\n\
              type Query { ok: Int }\n";
  let found = analyze_text(text);
  let source = schema_file(&found);
  assert_eq!(
    places(&found),
    [
      (DEFAULT_CYCLE, at(source, text, "a", 0)),
      (DEFAULT_CYCLE, at(source, text, "b", 0)),
    ]
  );
}

#[test]
fn of_two_cycles_under_one_default_one_is_reported() {
  let found = analyze_text(
    "input A { a: A = {} }\n\
     input B { b: B = {} }\n\
     input Z { a: A = {}  b: B = {} }\n\
     input P { z: Z = {} }\n\
     const K: P = {}\n\
     type Query { ok: Int }\n",
  );
  assert_eq!(codes(&found), [DEFAULT_CYCLE]);
}

#[test]
fn a_constant_named_on_the_way_hides_no_cycle() {
  for fields in both_orders(&["a: A = {}", "k: P = C2"], "  ") {
    let found = analyze_text(&format!(
      "input B {{ b: B = {{}} }}\n\
       input P {{ b: B = {{}} }}\n\
       input A {{ {fields} }}\n\
       const C1: A = {{ k: null }}\n\
       const C2: P = {{}}\n\
       type Query {{ ok: Int }}\n"
    ));
    assert_eq!(codes(&found), [DEFAULT_CYCLE, DEFAULT_CYCLE], "{fields}");
  }
}

#[test]
fn a_default_dropped_as_it_closes_is_counted_again() {
  let mut sets: Vec<Vec<&'static str>> = Vec::new();
  for p in both_orders(&["q: Q = {}", "k: R"], "  ") {
    for r in both_orders(&["p: P = { k: C2 }", "c: R"], "  ") {
      let found = analyze_text(&format!(
        "input P {{ {p} }}\n\
         input Q {{ r: R = {{ c: C1 }} }}\n\
         input R {{ {r} }}\n\
         const C0: P = {{}}\n\
         const C1: R = C2\n\
         const C2: R = {{}}\n\
         input U {{ p: P = C0 }}\n\
         type Query {{ ok: Int }}\n"
      ));
      let model = found.model();
      for value in [const_value(model, "C0"), default_of(model, "U", "p")] {
        assert!(
          object_field_value(model, value, "q").is_none(),
          "P {{ {p} }}, R {{ {r} }}"
        );
      }
      sets.push(code_set(&found));
    }
  }
  assert!(
    sets[0].contains(&CONST_CYCLE) && sets[0].contains(&DEFAULT_CYCLE),
    "{sets:?}"
  );
  assert!(
    sets.iter().all(|set: &Vec<&'static str>| *set == sets[0]),
    "{sets:?}"
  );
}

#[test]
fn a_poisoned_default_reads_on() {
  for fields in both_orders(&["a: N = {}", "k: Int = K"], "  ") {
    let found = analyze_text(&format!(
      "input N {{ {fields} }}\nconst K: N = {{ k: 1 }}\ntype Query {{ ok: Int }}\n"
    ));
    let found = codes(&found);
    assert!(found.contains(&CONST_CYCLE), "{fields}: {found:?}");
    assert_eq!(
      found
        .iter()
        .filter(|&&code: &&&str| code == DEFAULT_CYCLE)
        .count(),
      1,
      "{fields}: {found:?}"
    );
  }
}

#[test]
fn a_cycle_of_defaults_met_across_a_constant() {
  for constants in both_orders(&["const J: A = {}", "const K: B = {}"], "\n") {
    let text = format!(
      "input A {{ x: B = K  y: B = {{}} }}\n\
       input B {{ z: A = {{}} }}\n\
       {constants}\n\
       type Query {{ ok: Int }}\n"
    );
    let found = analyze_text(&text);
    let place = at(schema_file(&found), &text, "K: B", 0);
    let cycle = reported(&found)
      .into_iter()
      .find(|d: &&Diagnostic| d.code().as_str() == CONST_CYCLE)
      .unwrap_or_else(|| panic!("no constant-cycle: {:#?}", found.diagnostics()));
    assert_eq!(cycle.primary().source(), place.source());
    assert_eq!(
      cycle.primary().span().map(|span: SimpleSpan| span.start()),
      place.span().map(|span: SimpleSpan| span.start()),
      "{text}"
    );
    assert_eq!(
      codes(&found)
        .iter()
        .filter(|&&code: &&&str| code == DEFAULT_CYCLE)
        .count(),
      1,
      "{text}"
    );
  }
}

// ---------------------------------------------------------------------------------------------
// What a constant's value is, and what a use of it makes
// ---------------------------------------------------------------------------------------------

#[test]
fn a_required_field_is_judged_at_every_budget() {
  let text = "input Box<T> { x: T }\n\
              const E: Box<i32> = {}\n\
              input I { b: Box<i32!> = E }\n\
              type Query { ok: Int }\n";
  for steps in 0..=40 {
    let found = analyze_with_opts(
      text,
      &Limits::new().with_max_value_steps(steps),
      &Options::new(),
    );
    assert!(!clean(&found), "clean at {steps}");
  }
  assert_eq!(codes(&analyze_text(text)), [MISSING_FIELD]);
}

#[test]
fn a_constant_keeps_what_its_cyclic_default_left() {
  let found = analyze_text(
    "input Loop { next: Loop = {}  x: Int = 7 }\n\
     const A: Loop = {}\n\
     const B: Loop = A\n\
     type Query { ok: Int }\n",
  );
  assert_eq!(codes(&found), [DEFAULT_CYCLE]);
  let model = found.model();
  for name in ["A", "B"] {
    let value = const_value(model, name);
    let x = object_field_value(model, value, "x").unwrap_or_else(|| panic!("{name} holds no x"));
    assert_eq!(read_int_i128(model, x), Some(7), "{name}.x");
    assert!(object_field_value(model, value, "next").is_none(), "{name}");
  }
}

#[test]
fn a_null_constant_is_known_before_it_is_forbidden() {
  for constants in both_orders(
    &["const BAD: Req = { x: NIL }", "const NIL: Int = null"],
    "\n",
  ) {
    let found = analyze_text(&format!(
      "input Req {{ x: Int! }}\n{constants}\nconst C: Req = BAD\ntype Query {{ ok: Int }}\n"
    ));
    assert_eq!(codes(&found), [MISSING_FIELD], "{constants}");
    let model = found.model();
    for name in ["BAD", "C"] {
      let x = object_field_value(model, const_value(model, name), "x")
        .unwrap_or_else(|| panic!("{name} holds no x"));
      assert!(
        matches!(model.value(x).kind(), ValueKind::Unresolved),
        "{name}: {constants}"
      );
    }
  }
}

#[test]
fn a_constants_root_has_the_type_of_its_place() {
  let found = analyze_text(
    "const A: Int = 1\n\
     const B: Int! = A\n\
     const C: [Int]! = [1]\n\
     input I { x: Int = B  y: [Int] = C }\n\
     type Query { ok: Int }\n",
  );
  assert!(clean(&found), "{:#?}", found.diagnostics());
}

#[test]
fn a_type_that_grows_stops_one_constant() {
  let found = analyze_text(
    "input Nest<T = i32> { v: T  n: Nest<[T]> = {} }\n\
     const A: Nest<i32> = {}\n\
     const K: Int = 1\n\
     input U { k: Int = K }\n\
     type Query { ok: Int }\n",
  );
  assert_eq!(code_set(&found), [LIMIT]);
  let model = found.model();
  assert_eq!(read_int_i128(model, default_of(model, "U", "k")), Some(1));
}

#[test]
fn a_constants_written_nodes_are_free() {
  let items: Vec<String> = (1..=100).map(|i: u32| i.to_string()).collect();
  let list = format!(
    "const L: [Int] = [{}]\ntype Query {{ ok: Int }}\n",
    items.join(", ")
  );
  let used = format!("{list}input I {{ xs: [Int] = L }}\n");
  for (text, enough) in [(&list, 1), (&used, 101)] {
    let at_steps = |steps: u32| {
      analyze_with_opts(
        text,
        &Limits::new().with_max_value_steps(steps),
        &Options::new(),
      )
    };
    let paid = at_steps(enough);
    assert!(clean(&paid), "at {enough}: {:#?}", paid.diagnostics());
    assert_eq!(codes(&at_steps(enough - 1)), [LIMIT], "below {enough}");
  }
}

#[test]
fn an_error_is_the_definitions() {
  let text = "input Req<T> { x: Int!  y: T }\n\
              const BAD: Req<i32> = {}\n\
              input I { a: Req<i32> = BAD  b: Req<i64> = BAD }\n\
              type Query { ok: Int }\n";
  let found = analyze_text(text);
  assert_eq!(codes(&found), [MISSING_FIELD]);
  assert_eq!(
    reported(&found)[0].primary(),
    at(schema_file(&found), text, "{}", 0)
  );
}

#[test]
fn the_first_misfit_is_named() {
  for (items, code) in [("0, 300", ZERO), ("300, 0", WIDTH)] {
    let found = analyze_text(&format!(
      "const L: [i32] = [{items}]\ninput I {{ a: [NonZeroU8] = L }}\ntype Query {{ ok: Int }}\n"
    ));
    assert_eq!(codes(&found), [code], "[{items}]");
  }
}

// ---------------------------------------------------------------------------------------------
// What is done is held to what is written and paid
// ---------------------------------------------------------------------------------------------

/// `count` items `item` gives, joined by spaces.
fn items(count: usize, item: impl Fn(usize) -> String) -> String {
  (0..count).map(item).collect::<Vec<String>>().join("  ")
}

#[test]
fn a_value_is_judged_once_however_often_it_is_used() {
  linear(|n: usize| {
    format!(
      "input W<T> {{ {} }}\nconst C: W<i32> = {{}}\ninput I {{ {} }}\ntype Query {{ ok: Int }}\n",
      items(n, |i: usize| format!("f{i}: T")),
      items(n, |i: usize| format!("g{i}: W<i64> = C")),
    )
  });
  linear(|n: usize| {
    let directives: String = (0..n)
      .map(|i: usize| format!("directive @d{i}(xs: [i64] = L) on OBJECT\n"))
      .collect();
    format!(
      "const L: [i32] = [{}]\n{directives}type Query {{ ok: Int }}\n",
      items(n, |i: usize| i.to_string()),
    )
  });
}

#[test]
fn frames_are_not_walked_at_each_meeting() {
  // Each of the `n` defaults leaves the `n` out, so the reads are as many as `n` squared, each
  // paid: the work is held to what is paid.
  let measure = |n: usize| {
    let found = analyze_free(&format!(
      "input N {{ {} }}\nconst C: N = {{}}\ntype Query {{ ok: Int }}\n",
      items(n, |i: usize| format!("f{i}: N = {{}}")),
    ));
    let spent = test_support::spent(&found);
    (
      test_support::work(&found),
      u64::from(spent.value_steps) + u64::from(spent.values),
    )
  };
  let (small, small_paid) = measure(128);
  let (large, large_paid) = measure(256);
  assert!(
    large * small_paid * 10 <= small * large_paid * 11,
    "{small} turns for {small_paid} paid, and {large} for {large_paid}"
  );
}

#[test]
fn a_stop_drops_nothing_that_was_done() {
  let make = |n: usize| {
    let constants: String = (0..n)
      .map(|i: usize| format!("const K{i}: Trip = {{}}\n"))
      .collect();
    format!(
      "input Nest<T = i32> {{ v: T  n: Nest<[T]> = {{}} }}\n\
       input Trip {{ n: Nest<i32> = {{}}  d: [[Trip]] = [R, {}] }}\n\
       const R: [Trip] = [{}]\n\
       {constants}type Query {{ ok: Int }}\n",
      vec!["[]"; n].join(", "),
      items(n, |i: usize| format!("K{i}")),
    )
  };
  let text = make(16);
  let found = analyze_free(&text);
  let place = at(schema_file(&found), &text, "R: [Trip]", 0);
  assert!(
    reported(&found).iter().any(|d: &&Diagnostic| {
      d.code().as_str() == CONST_CYCLE
        && d.primary().span().map(|span: SimpleSpan| span.start())
          == place.span().map(|span: SimpleSpan| span.start())
    }),
    "{:#?}",
    found.diagnostics()
  );
  assert!(codes(&found).contains(&LIMIT));
  linear(make);
}
