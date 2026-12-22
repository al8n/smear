//! The GraphQLx analyzer's typed number literals and `char`: suffixed integers and floats, exact
//! typing with no widening, `NonZero`, custom scalars, lists, collections, generic parameters,
//! `width-overflow` at every signed and unsigned edge, `widths` pre-pass suffix discovery and
//! unavailable width refusals, `char` literals and escapes, `MapKey` intrinsic satisfaction,
//! `Options::char_from_string`, `scalar char` shadowing warning (S14), and `DefId` stability.
#![cfg(all(any(feature = "std", feature = "alloc"), feature = "analysis"))]

use smear::{
  analysis::graphqlx::{
    Analysis, DefId, Diagnostic, DiagnosticKind, IntegerProvider, Layout, Limits, LiteralKind,
    MemberId, Model, Namespace, Options, Package, PackageId, Primitive, SourceFile, SourceId, Tier,
    ValueId, ValueKind, analyze,
  },
  diagnostic::{Diagnose, Location, Severity},
  lexer::tokora::SimpleSpan,
};

const DEFAULT: &str = "smear::schema::invalid-default-value";
const ARGUMENT: &str = "smear::schema::invalid-directive-argument-value";
const UNDEFINED_TYPE: &str = "smear::schema::undefined-type";
const SPECIFIED_BY_BUILTIN: &str = "smear::schema::specified-by-on-built-in-scalar";
const WIDTH: &str = "smear::graphqlx::width-overflow";
const ZERO: &str = "smear::graphqlx::nonzero-zero";
const COLLECTION: &str = "smear::graphqlx::collection-literal";
const NON_ZERO_ARG: &str = "smear::graphqlx::nonzero-argument";
const SHADOWED: &str = "smear::graphqlx::shadowed-primitive";
const LIMIT: &str = "smear::graphqlx::resource-limit";
const NO_QUERY_ROOT: &str = "smear::schema::missing-query-root-operation-type";

fn analyze_with_options(text: &str, options: &Options) -> Analysis {
  let root: Package<&str> = Package::new("app", Layout::Flat, Tier::Std)
    .with_files([SourceFile::new("schema.graphqlx", text)]);
  analyze(&root, &[], &Limits::new(), options)
}

fn analyze_text(text: &str) -> Analysis {
  analyze_with_options(text, &Options::new())
}

fn analyze_wide(text: &str) -> Analysis {
  let root: Package<&str> = Package::new("app", Layout::Flat, Tier::Std)
    .with_files([SourceFile::new("schema.graphqlx", text)])
    .with_integers(IntegerProvider::numo());
  analyze(&root, &[], &Limits::new(), &Options::new())
}

fn reported(analysis: &Analysis) -> Vec<&Diagnostic> {
  analysis
    .diagnostics()
    .iter()
    .filter(|diagnostic: &&Diagnostic| diagnostic.code().as_str() != NO_QUERY_ROOT)
    .collect()
}

fn clean(analysis: &Analysis) -> bool {
  let diagnostics = analysis.diagnostics();
  let waived = diagnostics.len() - reported(analysis).len();
  diagnostics.len() == waived && diagnostics.error_count() == waived
}

fn schema_file(analysis: &Analysis) -> SourceId {
  let sources = analysis.sources();
  analysis
    .model()
    .package(PackageId::new(3))
    .sources()
    .into_iter()
    .find(|id: &SourceId| sources.source(*id).path() == "schema.graphqlx")
    .expect("the root package's file")
}

fn after(source: SourceId, text: &str, before: &str, literal: &str) -> Location {
  let written = format!("{before}{literal}");
  let start = text
    .find(written.as_str())
    .unwrap_or_else(|| panic!("`{written}` is not written"))
    + before.len();
  Location::new(source.get(), SimpleSpan::new(start, start + literal.len()))
}

fn found(analysis: &Analysis) -> Vec<(&'static str, Location)> {
  reported(analysis)
    .into_iter()
    .map(|diagnostic: &Diagnostic| (diagnostic.code().as_str(), diagnostic.primary()))
    .collect()
}

fn type_def(model: &Model, name: &str) -> DefId {
  let canonical = format!("^::app::{name}");
  model
    .lookup(Namespace::Type, &canonical)
    .unwrap_or_else(|| panic!("no type `{canonical}`"))
}

fn input_field(model: &Model, owner: &str, name: &str) -> MemberId {
  model
    .def(type_def(model, owner))
    .input_fields()
    .into_iter()
    .find(|id: &MemberId| model.member(*id).name() == name)
    .unwrap_or_else(|| panic!("no input field `{owner}.{name}`"))
}

fn default(model: &Model, owner: &str, name: &str) -> ValueId {
  model
    .member(input_field(model, owner, name))
    .default()
    .unwrap_or_else(|| panic!("`{owner}.{name}` has no default"))
}

/// Every suffixed integer fits its own exact type in every radix and spelling, and `IntValue::text`
/// preserves the literal as written with its suffix included.
#[test]
fn suffixed_integers_fit_their_own_type_and_keep_text() {
  let text = "\
input Core {
  a: i8 = -128i8
  b: i8 = -0i8
  c: u8 = 255u8
  d: u8 = 0xFF_u8
  e: u8 = 0o377u8
  f: u8 = 0b1010_0101_u8
  g: i16 = -32768i16
  h: u16 = 65535_u16
  i: i32 = 42i32
  j: Int = -7i32
  k: u32 = 4294967295u32
  l: i64 = -9223372036854775808i64
  m: u64 = 18446744073709551615u64
  n: i128 = -170141183460469231731687303715884105728i128
  o: u128 = 340282366920938463463374607431768211455u128
}
";
  let analysis = analyze_text(text);
  assert!(clean(&analysis), "{:#?}", reported(&analysis));
  let model = analysis.model();

  for (field, expected_val, expected_text) in [
    ("a", -128i128, "-128i8"),
    ("b", 0, "-0i8"),
    ("c", 255, "255u8"),
    ("d", 255, "0xFF_u8"),
    ("e", 255, "0o377u8"),
    ("f", 0b1010_0101, "0b1010_0101_u8"),
    ("g", -32768, "-32768i16"),
    ("h", 65535, "65535_u16"),
    ("i", 42, "42i32"),
    ("j", -7, "-7i32"),
    ("k", 4_294_967_295, "4294967295u32"),
    ("l", i128::from(i64::MIN), "-9223372036854775808i64"),
    ("m", i128::from(u64::MAX), "18446744073709551615u64"),
    (
      "n",
      i128::MIN,
      "-170141183460469231731687303715884105728i128",
    ),
  ] {
    match model.value(default(model, "Core", field)).kind() {
      ValueKind::Int(int) => {
        assert_eq!(int.to_i128(), Some(expected_val), "{field}");
        assert_eq!(int.text(), expected_text, "{field}");
      }
      other => panic!("{field}: expected Int, got {other:?}"),
    }
  }
  match model.value(default(model, "Core", "o")).kind() {
    ValueKind::Int(int) => {
      assert_eq!(int.to_u128(), Some(u128::MAX));
      assert_eq!(int.text(), "340282366920938463463374607431768211455u128");
    }
    other => panic!("o: expected Int, got {other:?}"),
  }

  let wide = "\
input Wide {
  z0: u0 = 0u0
  s0: i0 = 0i0
  z1: u1 = 1u1
  s1: i1 = -1i1
  u7v: u7 = 127_u7
  big: i256 = -57896044618658097711785492504343953926634992332820282019728792003956564819968i256
}
";
  let analysis = analyze_wide(wide);
  assert!(clean(&analysis), "{:#?}", reported(&analysis));
  let model = analysis.model();
  match model.value(default(model, "Wide", "u7v")).kind() {
    ValueKind::Int(int) => {
      assert_eq!(int.to_u128(), Some(127));
      assert_eq!(int.text(), "127_u7");
    }
    other => panic!("u7v: expected Int, got {other:?}"),
  }
  match model.value(default(model, "Wide", "big")).kind() {
    ValueKind::Int(int) => {
      assert!(int.is_negative());
      assert_eq!(int.magnitude().len(), 32);
      assert_eq!(int.magnitude()[31], 0x80);
      assert!(int.magnitude()[..31].iter().all(|b: &u8| *b == 0));
      assert_eq!(
        int.text(),
        "-57896044618658097711785492504343953926634992332820282019728792003956564819968i256"
      );
    }
    other => panic!("big: expected Int, got {other:?}"),
  }
}

/// Every suffixed float fits its own exact type (`f32`, `f64`/`Float`), including integer-shaped
/// decimal floats and hexadecimal floats, rounds once to `f32`, and preserves `FloatValue::text`.
#[test]
fn suffixed_floats_fit_their_own_type_and_keep_text() {
  let text = "\
input Floats {
  a: f32 = 1.5f32
  b: f32 = 1f32
  c: f32 = -0_f32
  d: f32 = 0x1p3f32
  e: f32 = 1.0000000596046448f32
  f: f64 = -2.25_f64
  g: Float = 42f64
  h: f64 = 1.5e-2f64
  i: f64 = 0x1.8p1_f64
}
";
  let analysis = analyze_text(text);
  assert!(clean(&analysis), "{:#?}", reported(&analysis));
  let model = analysis.model();

  for (field, expected_bits, expected_text) in [
    ("a", 1.5f64.to_bits(), "1.5f32"),
    ("b", 1.0f64.to_bits(), "1f32"),
    ("c", (-0.0f64).to_bits(), "-0_f32"),
    ("d", 8.0f64.to_bits(), "0x1p3f32"),
    (
      "e",
      f64::from(1.0f32 + f32::EPSILON).to_bits(),
      "1.0000000596046448f32",
    ),
    ("f", (-2.25f64).to_bits(), "-2.25_f64"),
    ("g", 42.0f64.to_bits(), "42f64"),
    ("h", 0.015f64.to_bits(), "1.5e-2f64"),
    ("i", 3.0f64.to_bits(), "0x1.8p1_f64"),
  ] {
    match model.value(default(model, "Floats", field)).kind() {
      ValueKind::Float(float) => {
        assert_eq!(float.to_f64().to_bits(), expected_bits, "{field}");
        assert_eq!(float.text(), expected_text, "{field}");
      }
      other => panic!("{field}: expected Float, got {other:?}"),
    }
  }
}

/// Suffixed integers fit `NonZero` of their exact type when in range and non-zero, get
/// `nonzero-zero` on zero, `width-overflow` out of range, and the site code naming both types on a
/// width mismatch (checked before range/zero).
#[test]
fn suffixed_numbers_fit_non_zero_and_refuse_zero_and_wrong_width() {
  let ok = "\
input Ok {
  a: NonZero<u8> = 1u8
  b: NonZeroU8 = 255_u8
  c: NonZero<i8> = -128i8
  d: NonZeroI32 = 7i32
  e: NonZero<u1> = 1u1
  f: NonZero<i1> = -1i1
}
";
  let analysis = analyze_wide(ok);
  assert!(clean(&analysis), "{:#?}", reported(&analysis));
  let model = analysis.model();
  match model.value(default(model, "Ok", "b")).kind() {
    ValueKind::Int(int) => {
      assert_eq!(int.to_u128(), Some(255));
      assert_eq!(int.text(), "255_u8");
    }
    other => panic!("b: expected Int, got {other:?}"),
  }

  for (text, literal, code) in [
    ("input I { a: NonZero<u8> = 0u8 }\n", "0u8", ZERO),
    ("input I { a: NonZero<i8> = -0i8 }\n", "-0i8", ZERO),
    ("input I { a: NonZeroU32 = 0x0_u32 }\n", "0x0_u32", ZERO),
    ("input I { a: NonZero<u16> = 0b0u16 }\n", "0b0u16", ZERO),
    ("input I { a: NonZeroI32 = 0i32 }\n", "0i32", ZERO),
    ("input I { a: NonZero<u8> = 256u8 }\n", "256u8", WIDTH),
    ("input I { a: NonZero<u8> = -1u8 }\n", "-1u8", WIDTH),
    (
      "input I { a: NonZero<i32> = 2147483648i32 }\n",
      "2147483648i32",
      WIDTH,
    ),
  ] {
    let analysis = analyze_text(text);
    let schema = schema_file(&analysis);
    assert_eq!(
      found(&analysis),
      [(code, after(schema, text, " = ", literal))],
      "{text}"
    );
  }

  for (text, literal, actual, expected) in [
    (
      "input I { a: NonZero<u16> = 1u8 }\n",
      "1u8",
      "u8",
      "NonZero<u16>",
    ),
    (
      "input I { a: NonZeroU16 = 0u8 }\n",
      "0u8",
      "u8",
      "NonZero<u16>",
    ),
    (
      "input I { a: NonZero<u16> = 256u8 }\n",
      "256u8",
      "u8",
      "NonZero<u16>",
    ),
    (
      "input I { a: NonZero<i8> = 1u8 }\n",
      "1u8",
      "u8",
      "NonZero<i8>",
    ),
  ] {
    let analysis = analyze_text(text);
    let schema = schema_file(&analysis);
    let list = reported(&analysis);
    assert_eq!(list.len(), 1, "{text}: {list:#?}");
    assert_eq!(list[0].code().as_str(), DEFAULT, "{text}");
    assert_eq!(
      list[0].primary(),
      after(schema, text, " = ", literal),
      "{text}"
    );
    let help = list[0].help().expect("wrong-type help");
    assert!(
      help.contains(actual) && help.contains(expected),
      "{text}: help `{help}` must name `{actual}` and `{expected}`"
    );
  }
}

/// Typed literals never widen or convert: every mismatch reports the site code (`invalid-default-value`
/// or `invalid-directive-argument-value`) with a help naming both the literal's type and the
/// expected type.
#[test]
fn suffixed_numbers_never_widen_or_convert() {
  for (ty, literal, actual, expected) in [
    ("u16", "1u8", "u8", "u16"),
    ("u32", "1u8", "u8", "u32"),
    ("i8", "1u8", "u8", "i8"),
    ("i16", "1u8", "u8", "i16"),
    ("Int", "1u8", "u8", "i32"),
    ("i64", "1i32", "i32", "i64"),
    ("u32", "1i32", "i32", "u32"),
    ("i64", "2147483648i32", "i32", "i64"),
    ("f64", "1.5f32", "f32", "f64"),
    ("Float", "1.5f32", "f32", "f64"),
    ("f32", "1.5f64", "f64", "f32"),
    ("f64", "3.5e38f32", "f32", "f64"),
    ("f32", "1e309f64", "f64", "f32"),
    ("f64", "1u8", "u8", "f64"),
    ("f32", "1i32", "i32", "f32"),
    ("i32", "1f32", "f32", "i32"),
    ("u64", "1f64", "f64", "u64"),
    ("id", "7i32", "i32", "id"),
    ("ID", "7i32", "i32", "id"),
    ("string", "1u8", "u8", "string"),
    ("bool", "1u8", "u8", "bool"),
    ("char", "1u8", "u8", "char"),
    ("bytes", "1u8", "u8", "bytes"),
    ("Color", "1u8", "u8", "Color"),
    ("Other", "1u8", "u8", "Other"),
  ] {
    let default_text = format!(
      "enum Color {{ RED }}\ninput Other {{ k: i32 }}\ninput I {{ x: {ty} = {literal} }}\n"
    );
    let analysis = analyze_text(&default_text);
    let schema = schema_file(&analysis);
    let list = reported(&analysis);
    assert_eq!(list.len(), 1, "{default_text}: {list:#?}");
    assert_eq!(list[0].code().as_str(), DEFAULT, "{default_text}");
    assert_eq!(
      list[0].primary(),
      after(schema, &default_text, " = ", literal),
      "{default_text}"
    );
    let help = list[0].help().expect("wrong-type help on default");
    assert!(
      help.contains(actual) && help.contains(expected),
      "{default_text}: help `{help}` must name `{actual}` and `{expected}`"
    );

    let arg_text = format!(
      "enum Color {{ RED }}\ninput Other {{ k: i32 }}\n\
       directive @d(x: {ty}) on INPUT_OBJECT\ninput I @d(x: {literal}) {{ a: i32 }}\n"
    );
    let analysis = analyze_text(&arg_text);
    let schema = schema_file(&analysis);
    let list = reported(&analysis);
    assert_eq!(list.len(), 1, "{arg_text}: {list:#?}");
    assert_eq!(list[0].code().as_str(), ARGUMENT, "{arg_text}");
    assert_eq!(
      list[0].primary(),
      after(schema, &arg_text, "@d(x: ", literal),
      "{arg_text}"
    );
    let help = list[0].help().expect("wrong-type help on directive arg");
    assert!(
      help.contains(actual) && help.contains(expected),
      "{arg_text}: help `{help}` must name `{actual}` and `{expected}`"
    );
  }

  // Unsuffixed integer at `id` still fits (only suffixed integers are refused).
  let ok = "input I { a: id = 7\nb: f64 = 1 }\n";
  assert!(clean(&analyze_text(ok)));
}

/// A `bytes` list accepts unsuffixed and `u8`-suffixed integers in `0..=255`, gives
/// `width-overflow` for out-of-range `u8`, and refuses any other suffix naming both types.
#[test]
fn suffixed_numbers_in_bytes_lists() {
  let ok = "input I { data: bytes = [1u8, 0xFF_u8, 0, 0b10_u8] }\n";
  let analysis = analyze_text(ok);
  assert!(clean(&analysis), "{:#?}", reported(&analysis));
  match analysis
    .model()
    .value(default(analysis.model(), "I", "data"))
    .kind()
  {
    ValueKind::Bytes(bytes) => assert_eq!(bytes, &[1, 255, 0, 2]),
    other => panic!("expected Bytes, got {other:?}"),
  }

  for (text, literal) in [
    ("input I { data: bytes = [256u8] }\n", "256u8"),
    ("input I { data: bytes = [-1u8] }\n", "-1u8"),
  ] {
    let analysis = analyze_text(text);
    let schema = schema_file(&analysis);
    assert_eq!(
      found(&analysis),
      [(WIDTH, after(schema, text, "[", literal))],
      "{text}"
    );
  }

  for (text, literal, actual) in [
    ("input I { data: bytes = [1u16] }\n", "1u16", "u16"),
    ("input I { data: bytes = [1i8] }\n", "1i8", "i8"),
    ("input I { data: bytes = [1.0f32] }\n", "1.0f32", "f32"),
  ] {
    let analysis = analyze_text(text);
    let schema = schema_file(&analysis);
    let list = reported(&analysis);
    assert_eq!(list.len(), 1, "{text}: {list:#?}");
    assert_eq!(list[0].code().as_str(), DEFAULT, "{text}");
    assert_eq!(
      list[0].primary(),
      after(schema, text, "[", literal),
      "{text}"
    );
    let help = list[0].help().expect("byte mismatch help");
    assert!(
      help.contains(actual) && help.contains("u8"),
      "{text}: help `{help}` must name `{actual}` and `u8`"
    );
  }
}

/// Custom non-collection scalars keep suffixed numbers and `char` literals as written (suffix and
/// quotes included); collections refuse them with `collection-literal`, unless an extern
/// collection runs under `Options::extern_collections_as_written`.
#[test]
fn suffixed_numbers_and_char_in_custom_scalars_and_extern_collections() {
  let text = "\
scalar Json
input I {
  a: Json = 1u8
  b: Json = 256u8
  c: Json = 1.5f32
  d: Json = 'a'
}
";
  let analysis = analyze_text(text);
  assert!(clean(&analysis), "{:#?}", reported(&analysis));
  let model = analysis.model();
  for (field, expected_kind, expected_text) in [
    ("a", LiteralKind::Int, "1u8"),
    ("b", LiteralKind::Int, "256u8"),
    ("c", LiteralKind::Float, "1.5f32"),
    ("d", LiteralKind::Char, "'a'"),
  ] {
    match model.value(default(model, "I", field)).kind() {
      ValueKind::Literal(lit) => {
        assert_eq!(lit.kind(), expected_kind, "{field}");
        assert_eq!(lit.text(), expected_text, "{field}");
      }
      other => panic!("{field}: expected Literal, got {other:?}"),
    }
  }

  let non_extern = "\
input I {
  s_typed: BTreeSet<u8> = 1u8
  s_plain: BTreeSet<u8> = 1
  s_char: HashSet<char> = 'a'
  m_typed: HashMap<u8, i32> = 1u8
  m_plain: HashMap<u8, i32> = 1
}
";
  let analysis = analyze_text(non_extern);
  let schema = schema_file(&analysis);
  assert_eq!(
    found(&analysis),
    [
      (
        COLLECTION,
        after(schema, non_extern, "s_typed: BTreeSet<u8> = ", "1u8")
      ),
      (
        COLLECTION,
        after(schema, non_extern, "s_plain: BTreeSet<u8> = ", "1")
      ),
      (
        COLLECTION,
        after(schema, non_extern, "s_char: HashSet<char> = ", "'a'")
      ),
      (
        COLLECTION,
        after(schema, non_extern, "m_typed: HashMap<u8, i32> = ", "1u8")
      ),
      (
        COLLECTION,
        after(schema, non_extern, "m_plain: HashMap<u8, i32> = ", "1")
      ),
    ]
  );
  let list = reported(&analysis);
  let s_typed_help = list[0].help().expect("typed set help");
  assert!(
    s_typed_help.contains("`u8`")
      && s_typed_help.contains("`BTreeSet<u8>`")
      && s_typed_help.contains("set!{ … }"),
    "unexpected help: `{s_typed_help}`"
  );
  assert_eq!(list[1].help(), Some("a set is written `set!{ … }`"));
  assert_eq!(list[2].help(), Some("a set is written `set!{ … }`"));
  let m_typed_help = list[3].help().expect("typed map help");
  assert!(
    m_typed_help.contains("`u8`")
      && m_typed_help.contains("`HashMap<u8, i32>`")
      && m_typed_help.contains("map!{ key => value }"),
    "unexpected help: `{m_typed_help}`"
  );
  assert_eq!(
    list[4].help(),
    Some("a map is written `map!{ key => value }`")
  );

  // Generic instantiations of strict sets and maps keep the site code and attach the same
  // typed-literal help naming both types beside the collection syntax (while unsuffixed `1` keeps
  // no typed-literal help).
  for (text, actual, expected, syntax) in [
    (
      "directive @d<T = u8>(v: T = 1u8) on OBJECT\ntype Query @d<BTreeSet<u8>> { ok: i32 }\n",
      "`u8`",
      "`BTreeSet<u8>`",
      "set!{ … }",
    ),
    (
      "input Box<T = u8> { v: T = 1u8 }\ninput Use { a: Box<BTreeSet<u8>> }\n",
      "`u8`",
      "`BTreeSet<u8>`",
      "set!{ … }",
    ),
    (
      "directive @d<T = u8>(v: T = 1u8) on OBJECT\ntype Query @d<HashMap<u8, i32>> { ok: i32 }\n",
      "`u8`",
      "`HashMap<u8, i32>`",
      "map!{ key => value }",
    ),
    (
      "input Box<T = u8> { v: T = 1u8 }\ninput Use { a: Box<HashMap<u8, i32>> }\n",
      "`u8`",
      "`HashMap<u8, i32>`",
      "map!{ key => value }",
    ),
  ] {
    let analysis = analyze_text(text);
    let list = reported(&analysis);
    assert_eq!(list.len(), 1, "{text}: {list:#?}");
    assert_eq!(list[0].code().as_str(), DEFAULT, "{text}");
    let help = list[0].help().expect("generic strict collection help");
    assert!(
      help.contains(actual) && help.contains(expected) && help.contains(syntax),
      "{text}: help `{help}` must name `{actual}`, `{expected}`, and `{syntax}`"
    );
  }
  for text in [
    "directive @d<T = i32>(v: T = 1) on OBJECT\ntype Query @d<BTreeSet<u8>> { ok: i32 }\n",
    "input Box<T = i32> { v: T = 1 }\ninput Use { a: Box<HashMap<u8, i32>> }\n",
  ] {
    let analysis = analyze_text(text);
    let list = reported(&analysis);
    assert_eq!(list.len(), 1, "{text}: {list:#?}");
    assert_eq!(list[0].code().as_str(), DEFAULT, "{text}");
    assert_eq!(list[0].help(), None, "{text}");
  }

  let ext = "\
scalar IndexSet<T> @set @extern(lang: \"rust\", type: \"indexmap::IndexSet\")
scalar IndexMap<K, V> @map @extern(lang: \"rust\", type: \"indexmap::IndexMap\")
input I {
  a: IndexSet<u8> = 1u8
  b: IndexSet<u8> = 1
  c: IndexSet<f32> = 1.5f32
  d: IndexSet<char> = 'a'
  e: IndexMap<u8, i32> = 1u8
}
";
  let off = analyze_text(ext);
  let off_list = reported(&off);
  assert_eq!(off_list.len(), 5);
  assert!(
    off_list
      .iter()
      .all(|d: &&Diagnostic| d.code().as_str() == COLLECTION)
  );
  assert!(off_list[0].help().is_some_and(|h: &str| {
    h.contains("`u8`") && h.contains("`IndexSet<u8>`") && h.contains("set!{ … }")
  }));
  assert_eq!(off_list[1].help(), Some("a set is written `set!{ … }`"));
  assert!(off_list[2].help().is_some_and(|h: &str| {
    h.contains("`f32`") && h.contains("`IndexSet<f32>`") && h.contains("set!{ … }")
  }));
  assert_eq!(off_list[3].help(), Some("a set is written `set!{ … }`"));
  assert!(off_list[4].help().is_some_and(|h: &str| {
    h.contains("`u8`") && h.contains("`IndexMap<u8, i32>`") && h.contains("map!{ key => value }")
  }));

  let on = analyze_with_options(
    ext,
    &Options::new().with_extern_collections_as_written(true),
  );
  assert!(clean(&on), "{:#?}", reported(&on));
  let model = on.model();
  for (field, expected_kind, expected_text) in [
    ("a", LiteralKind::Int, "1u8"),
    ("b", LiteralKind::Int, "1"),
    ("c", LiteralKind::Float, "1.5f32"),
    ("d", LiteralKind::Char, "'a'"),
    ("e", LiteralKind::Int, "1u8"),
  ] {
    match model.value(default(model, "I", field)).kind() {
      ValueKind::Literal(lit) => {
        assert_eq!(lit.kind(), expected_kind, "{field}");
        assert_eq!(lit.text(), expected_text, "{field}");
      }
      other => panic!("{field}: expected Literal, got {other:?}"),
    }
  }
}

/// Lists apply the lone-value rule and coerce elements against the element type; sets and maps
/// deduplicate suffixed and unsuffixed values by their coerced identity.
#[test]
fn suffixed_numbers_and_char_in_lists_and_collections() {
  let ok = "\
input I {
  a: [u8] = 1u8
  b: [[f32]] = 1f32
  c: [char] = 'a'
  d: [u8] = [1u8, 2_u8]
}
";
  let analysis = analyze_text(ok);
  assert!(clean(&analysis), "{:#?}", reported(&analysis));
  let model = analysis.model();
  match model.value(default(model, "I", "a")).kind() {
    ValueKind::List(items) => {
      assert_eq!(items.len(), 1);
      match model.value(items[0]).kind() {
        ValueKind::Int(int) => assert_eq!((int.to_u128(), int.text()), (Some(1), "1u8")),
        other => panic!("expected Int, got {other:?}"),
      }
    }
    other => panic!("expected List, got {other:?}"),
  }
  match model.value(default(model, "I", "c")).kind() {
    ValueKind::List(items) => {
      assert_eq!(items.len(), 1);
      assert_eq!(model.value(items[0]).kind(), ValueKind::Char('a'));
    }
    other => panic!("expected List, got {other:?}"),
  }

  let lone_str = "input I { c: [char] = \"a\" }\n";
  assert_eq!(reported(&analyze_text(lone_str)).len(), 1);
  let on = analyze_with_options(lone_str, &Options::new().with_char_from_string(true));
  assert!(clean(&on), "{:#?}", reported(&on));
  match on.model().value(default(on.model(), "I", "c")).kind() {
    ValueKind::List(items) => {
      assert_eq!(items.len(), 1);
      assert_eq!(on.model().value(items[0]).kind(), ValueKind::Char('a'));
    }
    other => panic!("expected List, got {other:?}"),
  }

  let bad_elem = "input I { xs: [u16] = [1u8] }\n";
  let analysis = analyze_text(bad_elem);
  let schema = schema_file(&analysis);
  let list = reported(&analysis);
  assert_eq!(list.len(), 1);
  assert_eq!(list[0].code().as_str(), DEFAULT);
  assert_eq!(list[0].primary(), after(schema, bad_elem, "[", "1u8"));
  let help = list[0].help().expect("help");
  assert!(help.contains("u8") && help.contains("u16"));

  let dup = "\
input I {
  s1: HashSet<u8> = set!{ 1, 1u8 }
  s2: HashSet<i8> = set!{ -0i8, 0i8 }
  m1: HashMap<u8, i32> = map!{ 1u8 => 1, 0x01_u8 => 2 }
}
";
  let analysis = analyze_text(dup);
  let schema = schema_file(&analysis);
  assert_eq!(
    found(&analysis),
    [
      (COLLECTION, after(schema, dup, "1, ", "1u8")),
      (COLLECTION, after(schema, dup, "-0i8, ", "0i8")),
      (COLLECTION, after(schema, dup, "1, ", "0x01_u8")),
    ]
  );
}

/// Under a type parameter, suffixed numbers and `char` stay `Literal` as written and are judged at
/// each closed instantiation.
#[test]
fn suffixed_numbers_and_char_under_type_parameters() {
  let ok = "\
scalar Json
input Box<T = u8> { x: T = 1u8 }
input BoxC<T = char> { c: T = 'a' }
directive @tag<T = u8>(v: T = 1u8) on INPUT_OBJECT
input Use @tag<u8> {
  a: Box<u8>
  b: Box<NonZeroU8>
  c: Box<Json>
  d: BoxC<char>
  e: BoxC<Json>
}
";
  let analysis = analyze_text(ok);
  assert!(clean(&analysis), "{:#?}", reported(&analysis));
  let model = analysis.model();
  match model.value(default(model, "Box", "x")).kind() {
    ValueKind::Literal(lit) => assert_eq!((lit.kind(), lit.text()), (LiteralKind::Int, "1u8")),
    other => panic!("expected Literal, got {other:?}"),
  }
  match model.value(default(model, "BoxC", "c")).kind() {
    ValueKind::Literal(lit) => assert_eq!((lit.kind(), lit.text()), (LiteralKind::Char, "'a'")),
    other => panic!("expected Literal, got {other:?}"),
  }

  for (text, actual, expected) in [
    (
      "input Box<T = u8> { x: T = 1u8 }\ninput Use { a: Box<u16> }\n",
      "u8",
      "u16",
    ),
    (
      "input Box<T = u8> { x: T = 1u8 }\ninput Use { a: Box<f64> }\n",
      "u8",
      "f64",
    ),
    (
      "input Box<T = u8> { x: T = 1u8 }\ninput Use { a: Box<NonZero<u16>> }\n",
      "u8",
      "NonZero<u16>",
    ),
    (
      "scalar Any\ninput Box<T = Any> { xs: [T] = [1u8, 2u32] }\ninput Use { a: Box<u16> }\n",
      "u8",
      "u16",
    ),
    (
      "scalar Any\ninput Box<T = Any> { x: T = [1u8, 2u16] }\ninput Use { a: Box<bytes> }\n",
      "u16",
      "u8",
    ),
    (
      "directive @tag<T = u8>(v: T = 1u8) on INPUT_OBJECT\ninput Use @tag<u16> { a: i32 }\n",
      "u8",
      "u16",
    ),
    (
      "input Box<T = u8> { x: T = 1u8 }\ninput Wrap<U> { b: Box<U> }\ninput Use { w: Wrap<u16> }\n",
      "u8",
      "u16",
    ),
    (
      "input Box<T = u8> { x: T = 1u8 }\ndirective @d<T>(b: Box<T>) on INPUT_OBJECT\n\
       input Use @d<u16>(b: {}) { a: i32 }\n",
      "u8",
      "u16",
    ),
  ] {
    let analysis = analyze_text(text);
    let list = reported(&analysis);
    assert_eq!(list.len(), 1, "{text}: {list:#?}");
    assert_eq!(list[0].code().as_str(), DEFAULT, "{text}");
    let help = list[0].help().expect("generic mismatch help");
    assert!(
      help.contains(actual) && help.contains(expected),
      "{text}: help `{help}` must name `{actual}` and `{expected}`"
    );
  }

  let char_mismatch = "input BoxC<T = char> { c: T = 'a' }\ninput Use { a: BoxC<string> }\n";
  let analysis = analyze_text(char_mismatch);
  let list = reported(&analysis);
  assert_eq!(list.len(), 1);
  assert_eq!(list[0].code().as_str(), DEFAULT);

  // Shadowing enum with a primitive's name qualifies the primitive in the mismatch help.
  let shadowed_enum = "enum u8 { A }\ninput I { x: u8 = 1u8 }\n";
  let analysis = analyze_text(shadowed_enum);
  let list: Vec<&Diagnostic> = reported(&analysis)
    .into_iter()
    .filter(|d: &&Diagnostic| d.severity() == Severity::Error)
    .collect();
  assert_eq!(list.len(), 1, "{list:#?}");
  assert_eq!(list[0].code().as_str(), DEFAULT);
  let help = list[0].help().expect("shadowed primitive help");
  assert!(
    help.contains("^::core::u8") && help.contains("`u8`"),
    "help `{help}` must qualify `^::core::u8`"
  );

  let direct_arg =
    "directive @tag<T = u8>(v: T = 1u8) on INPUT_OBJECT\ninput Use @tag<u8>(v: 2u16) { a: i32 }\n";
  let analysis = analyze_text(direct_arg);
  let list = reported(&analysis);
  assert_eq!(list.len(), 1);
  assert_eq!(list[0].code().as_str(), ARGUMENT);
  let help = list[0].help().expect("help");
  assert!(help.contains("u16") && help.contains("u8"));

  let generic_str = "input BoxS<T = string> { c: T = \"a\" }\ninput Use { a: BoxS<char> }\n";
  assert_eq!(reported(&analyze_text(generic_str)).len(), 1);
  assert!(clean(&analyze_with_options(
    generic_str,
    &Options::new().with_char_from_string(true),
  )));
}

/// `width-overflow` at every signed and unsigned edge (one under, at min, at max, one over), plus
/// `f32` and `f64` overflow edges; suffixed `i32` and `f64` overflow report `width-overflow`,
/// while unsuffixed `i32` and `f64` keep GraphQL's site code.
#[test]
fn width_overflow_at_every_signed_and_unsigned_edge() {
  let core_edges: &[(&str, &str, &str, &str, &str)] = &[
    ("i8", "-129i8", "-128i8", "127i8", "128i8"),
    ("u8", "-1u8", "0u8", "255u8", "256u8"),
    ("i16", "-32769i16", "-32768i16", "32767i16", "32768i16"),
    ("u16", "-1u16", "0u16", "65535u16", "65536u16"),
    (
      "i32",
      "-2147483649i32",
      "-2147483648i32",
      "2147483647i32",
      "2147483648i32",
    ),
    ("u32", "-1u32", "0u32", "4294967295u32", "4294967296u32"),
    (
      "i64",
      "-9223372036854775809i64",
      "-9223372036854775808i64",
      "9223372036854775807i64",
      "9223372036854775808i64",
    ),
    (
      "u64",
      "-1u64",
      "0u64",
      "18446744073709551615u64",
      "18446744073709551616u64",
    ),
    (
      "i128",
      "-170141183460469231731687303715884105729i128",
      "-170141183460469231731687303715884105728i128",
      "170141183460469231731687303715884105727i128",
      "170141183460469231731687303715884105728i128",
    ),
    (
      "u128",
      "-1u128",
      "0u128",
      "340282366920938463463374607431768211455u128",
      "340282366920938463463374607431768211456u128",
    ),
  ];

  for &(ty, under, min, max, over) in core_edges {
    let ok = format!("input I {{ a: {ty} = {min}\nb: {ty} = {max} }}\n");
    let analysis = analyze_text(&ok);
    assert!(
      clean(&analysis),
      "{ty} in-range failed: {:#?}",
      reported(&analysis)
    );

    let bad = format!("input I {{ a: {ty} = {under}\nb: {ty} = {over} }}\n");
    let analysis = analyze_text(&bad);
    let schema = schema_file(&analysis);
    assert_eq!(
      found(&analysis),
      [
        (WIDTH, after(schema, &bad, &format!("a: {ty} = "), under)),
        (WIDTH, after(schema, &bad, &format!("b: {ty} = "), over)),
      ],
      "{ty} out-of-range: {:#?}",
      reported(&analysis)
    );
  }

  let wide_edges: &[(&str, &str, &str, &str, &str)] = &[
    ("u0", "-1u0", "0u0", "0u0", "1u0"),
    ("i0", "-1i0", "0i0", "0i0", "1i0"),
    ("u1", "-1u1", "0u1", "1u1", "2u1"),
    ("i1", "-2i1", "-1i1", "0i1", "1i1"),
    ("u7", "-1u7", "0u7", "127u7", "128u7"),
    (
      "i256",
      "-57896044618658097711785492504343953926634992332820282019728792003956564819969i256",
      "-57896044618658097711785492504343953926634992332820282019728792003956564819968i256",
      "57896044618658097711785492504343953926634992332820282019728792003956564819967i256",
      "57896044618658097711785492504343953926634992332820282019728792003956564819968i256",
    ),
  ];
  for &(ty, under, min, max, over) in wide_edges {
    let ok = format!("input I {{ a: {ty} = {min}\nb: {ty} = {max} }}\n");
    let analysis = analyze_wide(&ok);
    assert!(
      clean(&analysis),
      "{ty} in-range failed: {:#?}",
      reported(&analysis)
    );

    let bad = format!("input I {{ a: {ty} = {under}\nb: {ty} = {over} }}\n");
    let analysis = analyze_wide(&bad);
    let schema = schema_file(&analysis);
    assert_eq!(
      found(&analysis),
      [
        (WIDTH, after(schema, &bad, &format!("a: {ty} = "), under)),
        (WIDTH, after(schema, &bad, &format!("b: {ty} = "), over)),
      ],
      "{ty} out-of-range: {:#?}",
      reported(&analysis)
    );
  }

  let float_ok = "\
input F {
  a: f32 = 3.4028234e38f32
  b: f32 = -3.4028234e38f32
  c: f64 = 1e308f64
  d: f64 = -1e308f64
}
";
  assert!(clean(&analyze_text(float_ok)));

  let float_bad = "\
input F {
  a: f32 = 3.5e38f32
  b: f32 = -3.5e38f32
  c: f64 = 1e309f64
  d: f64 = -1e309f64
}
";
  let analysis = analyze_text(float_bad);
  let schema = schema_file(&analysis);
  assert_eq!(
    found(&analysis),
    [
      (WIDTH, after(schema, float_bad, "a: f32 = ", "3.5e38f32")),
      (WIDTH, after(schema, float_bad, "b: f32 = ", "-3.5e38f32")),
      (WIDTH, after(schema, float_bad, "c: f64 = ", "1e309f64")),
      (WIDTH, after(schema, float_bad, "d: f64 = ", "-1e309f64")),
    ]
  );

  // Unsuffixed `i32` and `f64` overflow keep GraphQL's site code.
  let unsuffixed = "input U { a: i32 = 2147483648\nb: f64 = 1e309 }\n";
  let analysis = analyze_text(unsuffixed);
  let schema = schema_file(&analysis);
  assert_eq!(
    found(&analysis),
    [
      (
        DEFAULT,
        after(schema, unsuffixed, "a: i32 = ", "2147483648")
      ),
      (DEFAULT, after(schema, unsuffixed, "b: f64 = ", "1e309")),
    ]
  );
}

/// The widths pre-pass reads suffixes (DC30): a width written only as a suffix materializes in
/// `core`; a width neither `core` nor the package's provider supplies does not materialize, reports
/// `undefined-type` at the suffix with the unavailable-width help, and emits no cascading refusal.
#[test]
fn widths_prepass_reads_suffixes_and_refuses_unavailable_widths() {
  let suffix_only = "\
scalar Any
input I {
  a: Any = 1u16
  b: Any = 1.5f32
  c: Any = 1.0f64
}
";
  let analysis = analyze_text(suffix_only);
  assert!(clean(&analysis), "{:#?}", reported(&analysis));
  let builtins = analysis.model().builtins();
  assert!(builtins.primitive(Primitive::unsigned(16)).is_some());
  assert!(builtins.primitive(Primitive::F32).is_some());
  assert!(builtins.primitive(Primitive::F64).is_some());
  assert_eq!(builtins.primitive(Primitive::unsigned(8)), None);

  let wide_suffix = "scalar Any\ninput I { a: Any = 1u7 }\n";
  let analysis = analyze_wide(wide_suffix);
  assert!(clean(&analysis), "{:#?}", reported(&analysis));
  assert!(
    analysis
      .model()
      .builtins()
      .primitive(Primitive::unsigned(7))
      .is_some()
  );

  for (text, before, suffix, wide) in [
    ("input I { a: i32 = 1u7 }\n", "1", "u7", false),
    ("scalar Any\ninput I { a: Any = 1_u7 }\n", "1_", "u7", false),
    ("input I { a: bytes = [1u7] }\n", "[1", "u7", false),
    ("input I { a: i32 = 1u65537 }\n", "1", "u65537", true),
  ] {
    let analysis = if wide {
      analyze_wide(text)
    } else {
      analyze_text(text)
    };
    let schema = schema_file(&analysis);
    let list = reported(&analysis);
    assert_eq!(list.len(), 1, "{text}: {list:#?}");
    assert_eq!(list[0].code().as_str(), UNDEFINED_TYPE, "{text}");
    assert_eq!(
      list[0].primary(),
      after(schema, text, before, suffix),
      "{text}"
    );
    assert!(
      list[0]
        .help()
        .is_some_and(|h: &str| h.contains("integer provider")),
      "{text}: unexpected help {:?}",
      list[0].help()
    );
    let width = if wide { 65537 } else { 7 };
    assert_eq!(
      analysis
        .model()
        .builtins()
        .primitive(Primitive::unsigned(width)),
      None,
      "{text}: unavailable width must not materialize"
    );
  }

  // An unavailable width inside a `bytes` list does not mask a subsequent invalid element.
  let mixed = "input I { data: bytes = [1u7, \"bad\"] }\n";
  let analysis = analyze_text(mixed);
  let schema = schema_file(&analysis);
  assert_eq!(
    found(&analysis),
    [
      (UNDEFINED_TYPE, after(schema, mixed, "[1", "u7")),
      (DEFAULT, after(schema, mixed, "1u7, ", "\"bad\"")),
    ]
  );

  // Cross-package: `dep` has `numo` and writes `1u7`, so `u7` materializes in `core`, yet `root`
  // without `numo` still cannot write `1u7`.
  let dep_text = "scalar Any\ninput D { a: Any = 1u7 }\n";
  let root_text = "scalar Any\ninput R { a: Any = 1u7 }\n";
  let dep: Package<&str> = Package::new("dep", Layout::Flat, Tier::Std)
    .with_files([SourceFile::new("dep.graphqlx", dep_text)])
    .with_integers(IntegerProvider::numo());
  let root: Package<&str> = Package::new("app", Layout::Flat, Tier::Std)
    .with_files([SourceFile::new("schema.graphqlx", root_text)])
    .with_dependencies(["dep"]);
  let analysis = analyze(&root, &[dep], &Limits::new(), &Options::new());
  let schema = schema_file(&analysis);
  assert!(
    analysis
      .model()
      .builtins()
      .primitive(Primitive::unsigned(7))
      .is_some()
  );
  assert_eq!(
    found(&analysis),
    [(UNDEFINED_TYPE, after(schema, root_text, "1", "u7"))]
  );

  // Nested suffixes consume `Limits::max_definitions` in source order: with one primitive slot
  // left, `u8` (first) is retained, `u16` (second) is dropped, and `resource-limit` points at
  // `2u16`.
  let base_defs = analyze_text("scalar Any\ninput I { a: Any = 1 }\n")
    .model()
    .defs()
    .len();
  let tight = Limits::new().with_max_definitions(base_defs + 1);
  for (text, before) in [
    ("scalar Any\ninput I { a: Any = [1u8, 2u16] }\n", "1u8, "),
    (
      "scalar Any\ninput I { a: Any = set!{ 1u8, 2u16 } }\n",
      "1u8, ",
    ),
    (
      "scalar Any\ninput I { a: Any = map!{ 1u8 => 2u16 } }\n",
      "1u8 => ",
    ),
    (
      "scalar Any\ninput I { a: Any = { a: 1u8, b: 2u16 } }\n",
      "b: ",
    ),
  ] {
    let root: Package<&str> = Package::new("app", Layout::Flat, Tier::Std)
      .with_files([SourceFile::new("schema.graphqlx", text)]);
    let analysis = analyze(&root, &[], &tight, &Options::new());
    let schema = schema_file(&analysis);
    let builtins = analysis.model().builtins();
    assert!(
      builtins.primitive(Primitive::unsigned(8)).is_some(),
      "{text}: u8 must be retained first"
    );
    assert_eq!(
      builtins.primitive(Primitive::unsigned(16)),
      None,
      "{text}: u16 must be dropped over limit"
    );
    assert_eq!(
      found(&analysis),
      [(LIMIT, after(schema, text, before, "2u16"))],
      "{text}: {:#?}",
      reported(&analysis)
    );
  }
}

/// `char` literals decode escapes and surrogate pairs into `ValueKind::Char`, fit `string` and
/// `id` nowhere, and `char` is refused in `NonZero<char>` and with `@specifiedBy`.
#[test]
fn char_literals_and_escapes() {
  let text = "\
input Chars {
  a: char = 'a'
  b: char = '\\n'
  c: char = '\\''
  d: char = '\"'
  e: char = '\\\\'
  f: char = '\\u{1F600}'
  g: char = '\\uD83D\\uDE00'
}
";
  let analysis = analyze_text(text);
  assert!(clean(&analysis), "{:#?}", reported(&analysis));
  let model = analysis.model();
  for (field, expected) in [
    ("a", 'a'),
    ("b", '\n'),
    ("c", '\''),
    ("d", '"'),
    ("e", '\\'),
    ("f", '\u{1F600}'),
    ("g", '\u{1F600}'),
  ] {
    assert_eq!(
      model.value(default(model, "Chars", field)).kind(),
      ValueKind::Char(expected),
      "{field}"
    );
  }

  // `char` fits `string` and `id` nowhere, whatever `Options::char_from_string` says.
  for allow in [false, true] {
    let options = Options::new().with_char_from_string(allow);
    let bad = "\
directive @d(s: string, i: id) on INPUT_OBJECT
input I @d(s: 'a', i: 'b') {
  s: string = 'c'
  i: id = 'd'
}
";
    let analysis = analyze_with_options(bad, &options);
    let schema = schema_file(&analysis);
    assert_eq!(
      found(&analysis),
      [
        (ARGUMENT, after(schema, bad, "s: ", "'a'")),
        (ARGUMENT, after(schema, bad, "i: ", "'b'")),
        (DEFAULT, after(schema, bad, "s: string = ", "'c'")),
        (DEFAULT, after(schema, bad, "i: id = ", "'d'")),
      ]
    );
  }

  // `NonZero<char>` and `@specifiedBy` on `char` are refused by existing built-in rules.
  let nz = "input I { c: NonZero<char> }\n";
  let analysis = analyze_text(nz);
  let schema = schema_file(&analysis);
  assert_eq!(
    found(&analysis),
    [(NON_ZERO_ARG, after(schema, nz, "c: ", "NonZero<char>"))]
  );

  let spec = "extend scalar char @specifiedBy(url: \"https://example.com\")\n";
  let analysis = analyze_text(spec);
  let schema = schema_file(&analysis);
  assert_eq!(
    found(&analysis),
    [(
      SPECIFIED_BY_BUILTIN,
      after(schema, spec, "extend scalar char @", "specifiedBy")
    )]
  );
}

/// `char` satisfies `MapKey` intrinsically and deduplicates in sets and maps by Unicode scalar
/// value (including across escape spellings and, under `char_from_string`, one-char strings).
#[test]
fn char_satisfies_map_key_and_deduplicates() {
  let ok = "\
input I {
  c: char
  m: HashMap<char, i32> = map!{ 'a' => 1, 'b' => 2 }
  s: BTreeSet<char> = set!{ 'a', 'b' }
}
";
  let analysis = analyze_text(ok);
  assert!(clean(&analysis), "{:#?}", reported(&analysis));
  let model = analysis.model();
  let c_ty = model
    .type_expr(model.member(input_field(model, "I", "c")).ty().expect("ty"))
    .ty();
  assert!(model.satisfies(c_ty, model.builtins().map_key()));

  let dup = "\
input I {
  s: BTreeSet<char> = set!{ 'a', '\\u{61}' }
  m: HashMap<char, i32> = map!{ 'a' => 1, '\\u{61}' => 2 }
}
";
  let analysis = analyze_text(dup);
  let schema = schema_file(&analysis);
  assert_eq!(
    found(&analysis),
    [
      (COLLECTION, after(schema, dup, "'a', ", "'\\u{61}'")),
      (COLLECTION, after(schema, dup, "1, ", "'\\u{61}'")),
    ]
  );

  let cross_dup = "input I { s: BTreeSet<char> = set!{ 'a', \"a\" } }\n";
  let on = analyze_with_options(cross_dup, &Options::new().with_char_from_string(true));
  let schema = schema_file(&on);
  assert_eq!(
    found(&on),
    [(COLLECTION, after(schema, cross_dup, "'a', ", "\"a\""))]
  );
}

/// `Options::char_from_string` defaults to `false`; on, one-character strings (including escapes
/// and block strings) coerce to `ValueKind::Char` where `char` itself is expected, while empty and
/// multi-character strings stay refused.
#[test]
fn char_from_string_option() {
  const DEFAULT_OPTS: Options = Options::new();
  const ALLOW_OPTS: Options = Options::new().with_char_from_string(true);
  assert!(!DEFAULT_OPTS.char_from_string());
  assert!(ALLOW_OPTS.char_from_string());

  let one_char = "\
directive @d(c: char) on INPUT_OBJECT
input I @d(c: \"z\") {
  a: char = \"a\"
  b: char = \"é\"
  c: char = \"\\n\"
  d: char = \"\\u{1F600}\"
  e: char = \"\"\"q\"\"\"
}
";
  let off = analyze_text(one_char);
  let list = reported(&off);
  assert_eq!(list.len(), 6, "{list:#?}");
  assert_eq!(list[0].code().as_str(), ARGUMENT);
  for diag in &list[1..] {
    assert_eq!(diag.code().as_str(), DEFAULT);
  }
  assert!(list.iter().all(|d: &&Diagnostic| {
    d.help()
      .is_some_and(|h: &str| h.contains("char_from_string"))
  }));

  let on = analyze_with_options(one_char, &ALLOW_OPTS);
  assert!(clean(&on), "{:#?}", reported(&on));
  let model = on.model();
  for (field, expected) in [
    ("a", 'a'),
    ("b", 'é'),
    ("c", '\n'),
    ("d", '\u{1F600}'),
    ("e", 'q'),
  ] {
    assert_eq!(
      model.value(default(model, "I", field)).kind(),
      ValueKind::Char(expected),
      "{field}"
    );
  }

  let bad_len = "\
input I {
  empty: char = \"\"
  two: char = \"ab\"
  block: char = \"\"\"ab\"\"\"
}
";
  for opts in [DEFAULT_OPTS, ALLOW_OPTS] {
    let analysis = analyze_with_options(bad_len, &opts);
    let schema = schema_file(&analysis);
    assert_eq!(
      found(&analysis),
      [
        (DEFAULT, after(schema, bad_len, "empty: char = ", "\"\"")),
        (DEFAULT, after(schema, bad_len, "two: char = ", "\"ab\"")),
        (
          DEFAULT,
          after(schema, bad_len, "block: char = ", "\"\"\"ab\"\"\"")
        ),
      ]
    );
  }

  // TODO(Z5, 2N11): once unions enter input positions in Z5, verify that `"a"` against
  // `union U = char | id` chooses `id` both with `Options::char_from_string` off and on (never
  // adds `char` to a union's string-coercible members).
}

/// Gate S14: a GraphQL document declaring `scalar char` keeps its `is_ok()` verdict, gains one
/// `shadowed-primitive` warning whose help points to `^::core::char`, and still resolves
/// `^::core::char` to the intrinsic primitive.
#[test]
fn graphql_scalar_char_warns_shadowed_primitive_s14() {
  let text = "scalar char\ntype Query { a: char\nb: ^::core::char }\n";
  let analysis = analyze_text(text);
  assert!(analysis.is_ok(), "{:#?}", analysis.diagnostics());
  let schema = schema_file(&analysis);
  assert_eq!(analysis.diagnostics().len(), 1);
  let diag = analysis
    .diagnostics()
    .iter()
    .next()
    .expect("shadowed warning");
  assert_eq!(diag.code().as_str(), SHADOWED);
  assert_eq!(diag.code(), DiagnosticKind::ShadowedPrimitive.code());
  assert_eq!(diag.severity(), Severity::Warning);
  assert_eq!(diag.primary(), after(schema, text, "scalar ", "char"));
  assert!(
    diag
      .help()
      .is_some_and(|help: &str| help.contains("^::core::char")),
    "help was {:?}",
    diag.help()
  );

  let model = analysis.model();
  let user_char = type_def(model, "char");
  let core_char = model
    .builtins()
    .primitive(Primitive::Char)
    .expect("core::char materialized");
  assert_ne!(user_char, core_char);

  // Plain GraphQL document (no `^::core::char`) accepted by both `analyze` and `Schema::build`.
  let graphql = "scalar char\ntype Query { c: char }\n";
  let analysis = analyze_text(graphql);
  assert!(analysis.is_ok());
  assert_eq!(analysis.diagnostics().len(), 1);
  let diag = analysis
    .diagnostics()
    .iter()
    .next()
    .expect("shadowed warning");
  assert_eq!(diag.code().as_str(), SHADOWED);
  assert_eq!(diag.severity(), Severity::Warning);

  #[cfg(all(feature = "std", feature = "validator"))]
  {
    use smear::{
      lexer::tokora::{Parse as _, Parser},
      parser::graphql::{
        GraphQL,
        ast::TypeSystemDocument,
        error::GraphqlErrors,
        syntactic::{GraphqlLexer, type_system_document},
      },
      validator::Schema,
    };

    let doc = Parser::with_parser::<
      GraphqlLexer<'_, str>,
      TypeSystemDocument<&str>,
      GraphqlErrors<&str>,
      _,
      GraphQL,
    >(type_system_document)
    .parse_str(graphql)
    .expect("valid GraphQL");
    assert!(Schema::build(&doc).is_ok());
  }
}

/// `Primitive::Char` ranks last among `core`'s materialized primitives (after unsigned widths), so
/// adding `char` to a program moves no existing primitive's `DefId`.
#[test]
fn char_primitive_preserves_existing_def_ids() {
  let base = "\
input Base {
  a: bool
  b: f32
  c: f64
  d: i8
  e: i32
  f: i64
  g: u8
  h: u32
  i: u64
}
";
  let with_char = format!("{base}input Extra {{ ch: char }}\n");

  let without = analyze_text(base);
  let with = analyze_text(&with_char);
  assert!(clean(&without));
  assert!(clean(&with));

  let existing = [
    Primitive::Bool,
    Primitive::F32,
    Primitive::F64,
    Primitive::signed(8),
    Primitive::signed(32),
    Primitive::signed(64),
    Primitive::unsigned(8),
    Primitive::unsigned(32),
    Primitive::unsigned(64),
  ];

  assert_eq!(without.model().builtins().primitive(Primitive::Char), None);
  let mut last_id = DefId::new(0);
  for primitive in existing {
    let before = without
      .model()
      .builtins()
      .primitive(primitive)
      .expect("present without char");
    let after = with
      .model()
      .builtins()
      .primitive(primitive)
      .expect("present with char");
    assert_eq!(before, after, "{primitive:?} DefId moved");
    last_id = after;
  }
  let char_id = with
    .model()
    .builtins()
    .primitive(Primitive::Char)
    .expect("char materialized");
  assert!(char_id.get() > last_id.get());
  assert!(char_id.get() < with.model().builtins().non_zero().get());
}

/// Syntactic and lossless layers produce identical diagnostics and models for suffixed numbers,
/// unavailable widths, `char` literals, `Options::char_from_string` and `scalar char`.
#[cfg(all(feature = "rowan_0_17", feature = "std"))]
#[test]
fn both_layers_agree() {
  use smear::{analysis::graphqlx::analyze_with, parser::graphqlx::Lossless};

  for (text, options) in [
    (
      "input I { a: u8 = 0xFF_u8\nb: f32 = 1.5f32\nc: char = '\\u{1F600}' }\n",
      Options::new(),
    ),
    (
      "input I { a: u16 = 1u8\nb: i32 = 2147483648i32 }\n",
      Options::new(),
    ),
    ("input I { a: i32 = 1u7 }\n", Options::new()),
    (
      "input I { a: char = \"a\"\nb: char = \"ab\" }\n",
      Options::new(),
    ),
    (
      "input I { a: char = \"a\"\nb: char = \"ab\" }\n",
      Options::new().with_char_from_string(true),
    ),
    ("scalar char\ntype Query { c: char }\n", Options::new()),
  ] {
    let root: Package<&str> = Package::new("app", Layout::Flat, Tier::Std)
      .with_files([SourceFile::new("schema.graphqlx", text)]);
    let syntactic = analyze(&root, &[], &Limits::new(), &options);
    let (lossless, _trees) = analyze_with(&Lossless::new(), &root, &[], &Limits::new(), &options);
    assert_eq!(found(&lossless), found(&syntactic), "{text:?}");
    assert_eq!(lossless.model(), syntactic.model(), "{text:?}");
  }
}
