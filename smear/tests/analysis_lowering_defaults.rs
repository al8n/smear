//! What a default is once it is lowered to GraphQL: for each kind of value, and under a type
//! parameter, its text, and what an executor then gives a resolver when a client leaves the argument
//! out. The two tables were written by hand, from what the value is in GraphQLx.
#![cfg(all(
  any(feature = "std", feature = "alloc"),
  feature = "analysis",
  feature = "proto"
))]

use std::collections::BTreeMap;

use smear::{
  analysis::graphqlx::{
    Analysis, Diagnostic, DiagnosticKind, Diagnostics, IntegerProvider, Layout, Limits, Lowered,
    Lowering, Member, Options, Package, SourceFile, Tier, analyze,
  },
  diagnostic::{Diagnose, Label, Location},
  proto::coerce::{Build, Coerced, Input, Literal, LiteralKind, Refusal, coerce_literal},
  validator::{
    Schema,
    schema::{DefaultValue, FieldDef, InputValueDef, PackedType, TypeId},
  },
};

const UNSUPPORTED: &str = DiagnosticKind::UnsupportedInGraphql.code().as_str();

const BY_NAME: &str = "input ByName { name: string! exact: bool! = true }";
const FIND: &str = "type Key = u64 union Find = Key | ByName | [Key!] \
                    input ByName { name: string! exact: bool! = true }";
const NESTED: &str = "union Inner = i32 | string union Outer = bool | Inner";
const COLOR: &str = "enum Color { RED BLUE }";
const COLORS: &str = "enum Color { RED BLUE } enum Shade { GREY RED }";
const DAY: &str = "scalar Day";
const NULLED: &str = "input I { a: Int = 5 }";
const OPTS: &str = "input Opts<U> { limit: Int! = 3 v: U }";
const SETS: &str = "scalar IndexSet<T> @set @extern(lang: \"rust\", type: \"indexmap::IndexSet\")";

/// 2^4100, as Python writes it.
const POWER: &str = "\
  167102221026104401070680433714659901212794279847581404861477357325432625275449193095812289\
  909599609334542417074310282054078011750109726977162117774056218444471353116246993599734457\
  854421501394930308491201896951396220211014303634039307573549495133858799489265392928592651\
  405447798418977458314876445375684641069910236301086045751504900830441750495932712549251755\
  088484271430889444002555583978834274486671013689581646637810918066309519477454049899622319\
  436016030246615841346729868014986933416088165275534123128123197378619105909282434207492133\
  950094693385080195410958855418900088036159728065975165578015307918751138723809040946119297\
  732117093660814017379536453483231631712370107042828481068031277612787461827099245660019965\
  442385145461673597246482143937848287083377092981454493483661484766648775965272691765522730\
  435723049823184958030880339674143310045260631750498561186071307987171688091462780344770611\
  420900967344466581908273334857030516871663995504285034522155715816042760489583967359374527\
  915072283939970834951978792905480028532651275699109306488129210915495451479419727501586051\
  123250793120390548258705739863741612545908768723677097174236423696500173744480208386154750\
  35626771463864178105646732507808534977443900875333446450467045376\
";

/// An analysis of `text`, the root package's one file, with integers of every width.
fn analyzed_with(text: &str, options: &Options) -> Analysis {
  let root: Package<&str> = Package::new("app", Layout::Flat, Tier::Std)
    .with_integers(IntegerProvider::numo())
    .with_files([SourceFile::new("schema.graphqlx", text)]);
  analyze(&root, &[], &Limits::new(), options)
}

/// An analysis of `text` that is ok.
fn analyzed(text: &str) -> Analysis {
  let analysis = analyzed_with(text, &Options::new());
  assert!(analysis.is_ok(), "{text}: {:?}", analysis.diagnostics());
  analysis
}

/// `analysis` in GraphQL, without the fields of `left_out`, such as `ByName.exact`.
fn lower<'a>(analysis: &'a Analysis, left_out: &[&str]) -> Result<Lowered<'a>, Diagnostics> {
  let model = analysis.model();
  Lowering::new()
    .without(|member: Member<'_>| {
      let path = format!("{}.{}", model.def(member.owner()).name(), member.name());
      member.parent().is_none() && left_out.contains(&path.as_str())
    })
    .lower(analysis)
}

/// A report: its code, the text it stands at, and the texts its labels stand at.
#[derive(Debug, PartialEq)]
struct Said<'t> {
  code: &'static str,
  at: &'t str,
  labels: Vec<&'t str>,
}

/// What `at` covers of `text`, the one file.
fn covered(text: &str, at: Location) -> &str {
  let span = at.span().expect("a report stands at a span");
  &text[span.start()..span.end()]
}

/// `reports` over `text`.
fn said<'t>(text: &'t str, reports: &Diagnostics) -> Vec<Said<'t>> {
  reports
    .iter()
    .map(|report: &Diagnostic| Said {
      code: report.code().as_str(),
      at: covered(text, report.primary()),
      labels: (0..report.labels())
        .filter_map(|index: usize| report.label(index))
        .map(|label: Label<'_>| covered(text, label.location()))
        .collect(),
    })
    .collect()
}

/// Asserts that `reports` over `text` are one refusal at `at`, with a label at each of `labels`.
fn is_refused(row: &str, text: &str, reports: &Diagnostics, at: &str, labels: &[&str]) {
  assert_eq!(
    said(text, reports),
    [Said {
      code: UNSUPPORTED,
      at,
      labels: labels.to_vec(),
    }],
    "{row}: {text}: {reports:?}"
  );
}

/// The text behind the `=` of `member` in the definition that begins with `head`, each on a line of
/// its own: `None` when there is no `=`.
fn stated<'s>(sdl: &'s str, head: &str, member: &str) -> Option<&'s str> {
  let from = sdl
    .find(&format!("{head} {{\n"))
    .unwrap_or_else(|| panic!("no `{head}` in {sdl}"));
  let line = sdl[from..]
    .lines()
    .skip(1)
    .take_while(|line: &&str| *line != "}")
    .find_map(|line: &'s str| line.trim_start().strip_prefix(member)?.strip_prefix(": "))
    .unwrap_or_else(|| panic!("no `{member}` in `{head}` of {sdl}"));
  line.split_once(" = ").map(|(_, text): (&str, &str)| text)
}

/// The text of the default of `a`, the one argument of `Query.f`.
fn of_argument(sdl: &str) -> Option<&str> {
  let line = sdl
    .lines()
    .find_map(|line: &str| line.strip_prefix("  f(a: ")?.strip_suffix("): Int"))
    .unwrap_or_else(|| panic!("no `f(a:` in {sdl}"));
  line.split_once(" = ").map(|(_, text): (&str, &str)| text)
}

// ---- What an executor makes of it ---------------------------------------------------------------

/// A value as an executor builds it. A custom scalar's holds the literal that it was given, whose
/// numbers and names are kept as they are spelled.
#[derive(Debug, Clone, PartialEq)]
enum Tree {
  Null,
  Int(i32),
  Float(f64),
  String(String),
  Boolean(bool),
  Name(String),
  Spelled(String),
  List(Vec<Tree>),
  Object(BTreeMap<String, Tree>),
  Scalar(String, Box<Tree>),
}

/// The value on one line, the fields of an object by their names.
impl core::fmt::Display for Tree {
  fn fmt(&self, f: &mut core::fmt::Formatter<'_>) -> core::fmt::Result {
    match self {
      Self::Null => f.write_str("null"),
      Self::Int(int) => write!(f, "{int}"),
      Self::Float(float) => write!(f, "{float:?}"),
      Self::String(text) => write!(f, "{text:?}"),
      Self::Boolean(is) => write!(f, "{is}"),
      Self::Name(text) | Self::Spelled(text) => f.write_str(text),
      Self::List(items) => {
        f.write_str("[")?;
        for (index, item) in items.iter().enumerate() {
          let comma = if index == 0 { "" } else { ", " };
          write!(f, "{comma}{item}")?;
        }
        f.write_str("]")
      }
      Self::Object(fields) => {
        f.write_str("{")?;
        for (index, (name, value)) in fields.iter().enumerate() {
          let comma = if index == 0 { "" } else { ", " };
          write!(f, "{comma}{name}: {value}")?;
        }
        f.write_str("}")
      }
      Self::Scalar(name, literal) => write!(f, "{name}({literal})"),
    }
  }
}

/// `literal` as a custom scalar is given it.
fn as_given<L: Literal>(literal: &L) -> Tree {
  let text = |text: Option<&str>| String::from(text.expect("a literal has its kind's text"));
  match literal.kind() {
    LiteralKind::Null => Tree::Null,
    LiteralKind::Boolean => Tree::Boolean(literal.as_bool().expect("a boolean")),
    LiteralKind::Int => Tree::Spelled(text(literal.as_int())),
    LiteralKind::Float => Tree::Spelled(text(literal.as_float())),
    LiteralKind::Enum => Tree::Name(text(literal.as_enum())),
    LiteralKind::String => Tree::String(literal.as_str().expect("a string").into_owned()),
    LiteralKind::List => Tree::List(
      literal
        .elements()
        .expect("a list")
        .map(|item| as_given(&item))
        .collect(),
    ),
    LiteralKind::Object => Tree::Object(
      literal
        .fields()
        .expect("an object")
        .map(|(name, value)| (String::from(name), as_given(&value)))
        .collect(),
    ),
    other => panic!("a default holds no {other:?}"),
  }
}

/// Builds a [`Tree`].
struct Trees;

impl Build for Trees {
  type Value = Tree;

  fn null(&mut self) -> Tree {
    Tree::Null
  }

  fn int(&mut self, v: i32) -> Tree {
    Tree::Int(v)
  }

  fn float(&mut self, v: f64) -> Tree {
    Tree::Float(v)
  }

  fn string(&mut self, v: &str) -> Tree {
    Tree::String(String::from(v))
  }

  fn boolean(&mut self, v: bool) -> Tree {
    Tree::Boolean(v)
  }

  fn enum_value(&mut self, name: &str) -> Tree {
    Tree::Name(String::from(name))
  }

  fn list(&mut self, items: Vec<Tree>) -> Tree {
    Tree::List(items)
  }

  fn object(&mut self, fields: Vec<(&str, Tree)>) -> Tree {
    Tree::Object(
      fields
        .into_iter()
        .map(|(name, value): (&str, Tree)| (String::from(name), value))
        .collect(),
    )
  }

  fn custom_scalar(&mut self, _: &str, _: &impl Input) -> Result<Tree, Refusal> {
    Err(Refusal::new("a default is no request's value"))
  }

  fn custom_scalar_literal(&mut self, name: &str, literal: &impl Literal) -> Result<Tree, Refusal> {
    Ok(Tree::Scalar(
      String::from(name),
      Box::new(as_given(literal)),
    ))
  }
}

/// What a resolver is given for `default`, a default of the type `ty`.
fn given(schema: &Schema, ty: PackedType, default: DefaultValue<'_>) -> Tree {
  coerce_literal(schema, ty, &default.root(), &Coerced::new(), &mut Trees)
    .unwrap_or_else(|refused| panic!("{default:?}: {refused:?}"))
}

/// The id of the type `name` of `schema`.
fn type_id(schema: &Schema, name: &str) -> TypeId {
  let (id, _) = schema
    .type_by_name(name.as_bytes())
    .unwrap_or_else(|| panic!("no type is `{name}`"));
  id
}

/// What a resolver is given for the argument `argument` of `Query.f` that a client leaves out.
fn given_argument(schema: &Schema, argument: &str) -> Option<Tree> {
  let f: &FieldDef = schema
    .fields_of(type_id(schema, "Query"))
    .iter()
    .find(|field: &&FieldDef| schema.name(field.name()) == "f")
    .expect("`Query.f`");
  let at = schema
    .inputs(f.args())
    .iter()
    .position(|input: &InputValueDef| schema.name(input.name()) == argument)
    .expect("the argument");
  let default = schema.input_default(f.args(), at)?;
  Some(given(schema, schema.inputs(f.args())[at].ty(), default))
}

/// What a value of the input object `name` has for its field `field`, when that is left out.
fn given_field(schema: &Schema, name: &str, field: &str) -> Option<Tree> {
  let id = type_id(schema, name);
  let at = schema
    .input_fields_of(id)
    .iter()
    .position(|input: &InputValueDef| schema.name(input.name()) == field)
    .expect("the field");
  let default = schema.input_field_default(id, at)?;
  Some(given(schema, schema.input_fields_of(id)[at].ty(), default))
}

/// The schema of `lowered`.
fn built(lowered: &Lowered<'_>) -> Schema {
  lowered.schema().unwrap_or_else(|refused: Diagnostics| {
    panic!("{refused:?}\n{}", lowered.sdl());
  })
}

// ---- By kind ------------------------------------------------------------------------------------

/// A default of the argument `a` of `Query.f`.
struct Kind {
  /// Its row.
  row: u32,
  /// What the schema declares beside.
  with: &'static str,
  /// The type.
  ty: &'static str,
  /// The default.
  default: &'static str,
  /// What it is; `None` where it is refused, at the default.
  is: Option<Is>,
}

/// What a default is in GraphQL.
struct Is {
  /// Its text.
  text: &'static str,
  /// What a resolver is given.
  gets: &'static str,
}

/// A row that is written.
const fn kind(
  row: u32,
  with: &'static str,
  ty: &'static str,
  default: &'static str,
  text: &'static str,
  gets: &'static str,
) -> Kind {
  Kind {
    row,
    with,
    ty,
    default,
    is: Some(Is { text, gets }),
  }
}

/// A row that is refused at the default.
const fn refused(row: u32, with: &'static str, ty: &'static str, default: &'static str) -> Kind {
  Kind {
    row,
    with,
    ty,
    default,
    is: None,
  }
}

const KINDS: &[Kind] = &[
  kind(1, "", "bool", "true", "true", "true"),
  kind(2, "", "i32", "0x10", "16", "16"),
  kind(3, "", "i32", "5i32", "5", "5"),
  kind(3, "", "i32", "const { 2 * 3 }", "6", "6"),
  kind(3, "", "i32", "-0", "0", "0"),
  kind(4, "", "u8", "255", "255", "255"),
  kind(5, "", "u32", "4294967295", "4294967295", "U32(4294967295)"),
  kind(6, "", "u64", "5", r#""5""#, r#"U64("5")"#),
  kind(
    6,
    "",
    "u64",
    "18446744073709551615",
    r#""18446744073709551615""#,
    r#"U64("18446744073709551615")"#,
  ),
  kind(6, "", "i64", "-5", r#""-5""#, r#"I64("-5")"#),
  kind(
    7,
    "",
    "u53",
    "9007199254740991",
    "9007199254740991",
    "U53(9007199254740991)",
  ),
  kind(
    7,
    "",
    "i54",
    "9007199254740991",
    "9007199254740991",
    "I54(9007199254740991)",
  ),
  kind(7, "", "u54", "1", r#""1""#, r#"U54("1")"#),
  kind(7, "", "i55", "1", r#""1""#, r#"I55("1")"#),
  kind(8, "", "NonZero<u8>", "1", "1", "1"),
  kind(8, "", "NonZeroU64", "1", r#""1""#, r#"U64("1")"#),
  kind(
    9,
    "",
    "u256",
    "340282366920938463463374607431768211456",
    r#""340282366920938463463374607431768211456""#,
    r#"U256("340282366920938463463374607431768211456")"#,
  ),
  kind(10, "", "f64", "5", "5.0", "5.0"),
  kind(10, "", "f64", "0.1", "0.1", "0.1"),
  kind(10, "", "f64", "1e300", "1e300", "1e300"),
  kind(10, "", "f64", "-0.0", "-0.0", "-0.0"),
  kind(10, "", "f64", "1e16", "1e16", "1e16"),
  kind(11, "", "f32", "0.1", "0.1", "0.1"),
  kind(11, "", "f32", "16777217", "16777216.0", "16777216.0"),
  kind(
    11,
    "",
    "f32",
    "1.0000000596046448",
    "1.0000001",
    "1.0000001",
  ),
  kind(
    12,
    "",
    "string",
    r#""a\"b\nc""#,
    r#""a\"b\nc""#,
    r#""a\"b\nc""#,
  ),
  kind(
    12,
    "",
    "string",
    "\"\"\"\n  a\n  b\n\"\"\"",
    r#""a\nb""#,
    r#""a\nb""#,
  ),
  kind(13, "", "char", "'x'", r#""x""#, r#""x""#),
  kind(13, "", "char", r#"'"'"#, r#""\"""#, r#""\"""#),
  kind(14, "", "id", r#""u1""#, r#""u1""#, r#""u1""#),
  kind(14, "", "id", "7", "7", r#""7""#),
  kind(14, "", "id", r#"const { i"u1" }"#, r#""u1""#, r#""u1""#),
  kind(15, "", "bytes", r#""hi""#, r#""aGk=""#, r#"Bytes("aGk=")"#),
  kind(
    15,
    "",
    "bytes",
    "[104, 105]",
    r#""aGk=""#,
    r#"Bytes("aGk=")"#,
  ),
  kind(
    15,
    "",
    "bytes",
    r#"const { b"\x00\xff" }"#,
    r#""AP8=""#,
    r#"Bytes("AP8=")"#,
  ),
  kind(15, "", "bytes", r#""""#, r#""""#, r#"Bytes("")"#),
  kind(16, COLOR, "Color", "RED", "RED", "RED"),
  kind(16, COLOR, "Color", "Color::BLUE", "BLUE", "BLUE"),
  kind(17, "", "Int", "null", "null", "null"),
  kind(18, "", "[Int]", "[1, null]", "[1, null]", "[1, null]"),
  kind(18, "", "[Int]", "5", "[5]", "[5]"),
  kind(18, "", "[[Int]]", "[1, 2]", "[[1], [2]]", "[[1], [2]]"),
  kind(19, "", "HashSet<i32>", "set!{2, 1}", "[2, 1]", "[2, 1]"),
  kind(
    20,
    "",
    "HashMap<string, i32>",
    r#"map!{"a" => 1, "b" => null}"#,
    r#"[{key: "a", value: 1}, {key: "b", value: null}]"#,
    r#"[{key: "a", value: 1}, {key: "b", value: null}]"#,
  ),
  kind(20, "", "HashMap<string, i32>", "map!{}", "[]", "[]"),
  kind(
    21,
    "",
    "HashMap<u64, u64!>",
    "map!{7 => 8}",
    r#"[{key: "7", value: "8"}]"#,
    r#"[{key: U64("7"), value: U64("8")}]"#,
  ),
  kind(
    22,
    BY_NAME,
    "ByName",
    r#"{ name: "tea" }"#,
    r#"{name: "tea"}"#,
    r#"{exact: true, name: "tea"}"#,
  ),
  kind(
    22,
    BY_NAME,
    "ByName",
    r#"ByName { name: "tea" }"#,
    r#"{name: "tea"}"#,
    r#"{exact: true, name: "tea"}"#,
  ),
  kind(
    23,
    BY_NAME,
    "ByName",
    r#"{ name: "tea", exact: true }"#,
    r#"{name: "tea", exact: true}"#,
    r#"{exact: true, name: "tea"}"#,
  ),
  kind(
    24,
    "input Box { by: ByName = { name: \"a\" } } input ByName { name: string! exact: bool! = true }",
    "Box",
    "{}",
    "{}",
    r#"{by: {exact: true, name: "a"}}"#,
  ),
  kind(
    25,
    "const P: ByName = { name: \"tea\" } input ByName { name: string! exact: bool! = true }",
    "ByName",
    "P",
    r#"{name: "tea"}"#,
    r#"{exact: true, name: "tea"}"#,
  ),
  kind(
    26,
    "const N: i32 = 20",
    "i64",
    "N",
    r#""20""#,
    r#"I64("20")"#,
  ),
  kind(26, "const N: i32 = 20", "[i32]", "[N]", "[20]", "[20]"),
  kind(
    27,
    "input C @oneOf { a: Int b: string }",
    "C",
    r#"{ b: "x" }"#,
    r#"{b: "x"}"#,
    r#"{b: "x"}"#,
  ),
  kind(28, FIND, "Find", "5", r#"{key: "5"}"#, r#"{key: U64("5")}"#),
  kind(
    28,
    FIND,
    "Find",
    r#"ByName { name: "t" }"#,
    r#"{byName: {name: "t"}}"#,
    r#"{byName: {exact: true, name: "t"}}"#,
  ),
  kind(
    28,
    FIND,
    "Find",
    "[1, 2]",
    r#"{keyList: ["1", "2"]}"#,
    r#"{keyList: [U64("1"), U64("2")]}"#,
  ),
  kind(29, NESTED, "Outer", "5", "{int: 5}", "{int: 5}"),
  kind(
    29,
    NESTED,
    "[Outer!]",
    r#"[true, "x"]"#,
    r#"[{boolean: true}, {string: "x"}]"#,
    r#"[{boolean: true}, {string: "x"}]"#,
  ),
  kind(
    30,
    "union Either<A, B> = A | B",
    "Either<u64, [string!]>",
    "5",
    r#"{u64: "5"}"#,
    r#"{u64: U64("5")}"#,
  ),
  kind(
    31,
    DAY,
    "Day",
    r#""monday""#,
    r#""monday""#,
    r#"Day("monday")"#,
  ),
  kind(
    31,
    DAY,
    "Day",
    r#"Day("monday")"#,
    r#""monday""#,
    r#"Day("monday")"#,
  ),
  kind(31, DAY, "Day", "5", "5", "Day(5)"),
  kind(
    31,
    DAY,
    "Day",
    "{a: [1, LATEST]}",
    "{a: [1, LATEST]}",
    "Day({a: [1, LATEST]})",
  ),
  refused(32, DAY, "Day", "1u8"),
  refused(32, DAY, "Day", "'x'"),
  kind(37, "", "i32", "1_000", "1000", "1000"),
  kind(37, "", "i32", "007", "7", "7"),
  kind(37, "", "f64", "1_0.5", "10.5", "10.5"),
  kind(37, "", "id", "007", "7", r#""7""#),
  kind(37, "", "f32", "1_000", "1000.0", "1000.0"),
  refused(38, DAY, "Day", "1_000"),
  refused(38, DAY, "Day", "007"),
  refused(38, DAY, "Day", "00.5"),
  refused(38, DAY, "Day", "1_"),
  refused(38, DAY, "Day", "{a: [1_000]}"),
  refused(38, DAY, "Day", "Day(1_000)"),
  kind(39, DAY, "Day", "1e05", "1e05", "Day(1e05)"),
  kind(39, DAY, "Day", "-0", "-0", "Day(-0)"),
  refused(39, DAY, "Day", "0x10"),
  refused(39, DAY, "Day", "1.5f32"),
  kind(40, NULLED, "I", "{ a: null }", "{a: null}", "{a: null}"),
  kind(40, NULLED, "I", "{}", "{}", "{a: 5}"),
  kind(41, "", "bytes", r#""f""#, r#""Zg==""#, r#"Bytes("Zg==")"#),
  kind(41, "", "bytes", r#""foo""#, r#""Zm9v""#, r#"Bytes("Zm9v")"#),
  kind(
    41,
    "",
    "bytes",
    r#"const { b"\xfb\xff" }"#,
    r#""+/8=""#,
    r#"Bytes("+/8=")"#,
  ),
  kind(41, "", "bytes", r#""é""#, r#""w6k=""#, r#"Bytes("w6k=")"#),
  kind(
    42,
    "",
    "string",
    r#""\u{1F600}\/\u0007""#,
    r#""😀/\u0007""#,
    r#""😀/\u{7}""#,
  ),
  kind(42, "", "string", r#""\uD83D\uDE00""#, r#""😀""#, r#""😀""#),
  kind(42, "", "char", r#"'\''"#, r#""'""#, r#""'""#),
  kind(42, "", "char", r#"'\u{1F600}'"#, r#""😀""#, r#""😀""#),
  kind(42, "", "char", r#"'\n'"#, r#""\n""#, r#""\n""#),
  kind(
    43,
    "",
    "f32",
    "1152921573326323713",
    "1.1529216e18",
    "1.1529216e18",
  ),
  kind(
    44,
    "",
    "f32",
    "7.038531e-26",
    "7.038530691851209e-26",
    "7.038530691851209e-26",
  ),
  kind(
    45,
    "const B: i32 = 20 const A: i32 = B",
    "i32",
    "A",
    "20",
    "20",
  ),
  kind(
    45,
    "const B: i32 = 20 const A: i32 = B",
    "[i32]",
    "A",
    "[20]",
    "[20]",
  ),
  kind(
    45,
    "const XS: [i32] = [1, 2]",
    "[i32]",
    "XS",
    "[1, 2]",
    "[1, 2]",
  ),
  kind(
    45,
    "const K: u64 = 5 type Key = u64 union Find = Key | ByName | [Key!] input ByName { name: string! exact: bool! = true }",
    "Find",
    "K",
    r#"{key: "5"}"#,
    r#"{key: U64("5")}"#,
  ),
  kind(46, DAY, "Day", "1.50", "1.50", "Day(1.50)"),
  kind(
    46,
    DAY,
    "Day",
    "123456789012345678901234567890",
    "123456789012345678901234567890",
    "Day(123456789012345678901234567890)",
  ),
  kind(46, DAY, "Day", "LATEST", "LATEST", "Day(LATEST)"),
  kind(46, DAY, "Day", r#""a\nb""#, r#""a\nb""#, r#"Day("a\nb")"#),
  kind(
    46,
    DAY,
    "Day",
    "{ a: 1 # the first\n  b: 2 }",
    "{a: 1, b: 2}",
    "Day({a: 1, b: 2})",
  ),
  refused(46, DAY, "Day", "~::LATEST"),
  kind(48, "", "[Int]", "[]", "[]", "[]"),
  kind(48, "", "HashSet<i32>", "set!{}", "[]", "[]"),
  kind(
    48,
    COLOR,
    "HashMap<Color, bool>",
    "map!{RED => true}",
    "[{key: RED, value: true}]",
    "[{key: RED, value: true}]",
  ),
  kind(
    48,
    "",
    "i64",
    "-9223372036854775808",
    r#""-9223372036854775808""#,
    r#"I64("-9223372036854775808")"#,
  ),
  kind(
    48,
    "",
    "u64",
    "10000000000000000000",
    r#""10000000000000000000""#,
    r#"U64("10000000000000000000")"#,
  ),
  kind(
    48,
    "union Relay<T> = T | bool union Inner = i32 | string",
    "Relay<Inner>",
    "5",
    "{int: 5}",
    "{int: 5}",
  ),
];

/// The schema of `row`.
fn schema_of(row: &Kind) -> String {
  let Kind {
    with, ty, default, ..
  } = row;
  format!("{with} type Query {{ f(a: {ty} = {default}): Int }}")
}

#[test]
fn a_default_is_the_same_value_in_graphql() {
  for kind in KINDS {
    let text = schema_of(kind);
    let row = format!("row {}, `{}`", kind.row, kind.default);
    let analysis = analyzed(&text);
    let lowered = lower(&analysis, &[]);
    let Some(is) = &kind.is else {
      let refused = lowered.expect_err(&row);
      is_refused(&row, &text, &refused, kind.default, &[]);
      continue;
    };
    let lowered = lowered.unwrap_or_else(|refused: Diagnostics| panic!("{row}: {refused:?}"));
    assert_eq!(of_argument(lowered.sdl()), Some(is.text), "{row}");
    let gets = given_argument(&built(&lowered), "a").expect("a default");
    assert_eq!(gets.to_string(), is.gets, "{row}");
    // A reader makes the very `f32` of the double.
    if let ("f32", Tree::Float(float)) = (kind.ty, &gets) {
      let exact: f32 = kind
        .default
        .replace('_', "")
        .parse()
        .expect("a float of Rust");
      assert_eq!((*float as f32).to_bits(), exact.to_bits(), "{row}");
    }
  }
}

/// Rows 17 and 33: `null` is a default, and neither no default nor the type's own is one.
#[test]
fn no_default_is_written_where_there_is_none() {
  for text in [
    "type Query { f(a: Int): Int }",
    "enum Color { RED } = RED type Query { f(a: Color): Int }",
  ] {
    let analysis = analyzed(text);
    let lowered = lower(&analysis, &[]).expect("nothing is refused");
    assert_eq!(of_argument(lowered.sdl()), None, "{text}");
    assert_eq!(given_argument(&built(&lowered), "a"), None, "{text}");
  }
  // A field of a result has none in GraphQL.
  let analysis = analyzed("type Query { x: Int = 5 }");
  let lowered = lower(&analysis, &[]).expect("nothing is refused");
  assert_eq!(lowered.sdl(), "type Query {\n  x: Int\n}\n");
}

/// Rows 34, 35 and 47: a default may not set a field that is left out, wherever its name is
/// written; one that a default fills is not set.
#[test]
fn a_default_sets_no_field_that_is_left_out() {
  let left_out = &["ByName.exact"];
  let text =
    format!("{BY_NAME} type Query {{ f(a: ByName = {{ name: \"t\", exact: false }}): Int }}");
  let analysis = analyzed(&text);
  let refused = lower(&analysis, left_out).expect_err("row 34");
  is_refused("row 34", &text, &refused, "exact", &[]);

  let text = format!("{BY_NAME} type Query {{ f(a: ByName = {{ name: \"t\" }}): Int }}");
  let analysis = analyzed(&text);
  let lowered = lower(&analysis, left_out).expect("row 35");
  assert_eq!(of_argument(lowered.sdl()), Some("{name: \"t\"}"));
  let gets = given_argument(&built(&lowered), "a").expect("a default");
  assert_eq!(gets.to_string(), "{name: \"t\"}");

  // The constant may be right for every other use, so the use is labelled.
  let text = format!(
    "{BY_NAME} const P: ByName = {{ name: \"t\", exact: false }} \
     type Query {{ f(a: ByName = P): Int }}"
  );
  let analysis = analyzed(&text);
  let refused = lower(&analysis, left_out).expect_err("row 47");
  is_refused("row 47", &text, &refused, "exact", &["P"]);
}

/// Row 47: an extern set that keeps what is written has no elements to write.
#[test]
fn an_extern_collection_kept_as_written_is_refused() {
  let text = format!("{SETS} type Query {{ f(a: IndexSet<Int> = [1, 2]): Int }}");
  let options = Options::new().with_extern_collections_as_written(true);
  let analysis = analyzed_with(&text, &options);
  assert!(analysis.is_ok(), "{:?}", analysis.diagnostics());
  let refused = lower(&analysis, &[]).expect_err("row 47");
  is_refused("row 47", &text, &refused, "[1, 2]", &[]);
}

/// Row 36: a width is written exactly, whatever it is.
#[test]
fn a_very_wide_integer_is_written_whole() {
  let analysis = analyzed("type Query { f(a: u4200 = const { 1 << 4100 }): Int }");
  let lowered = lower(&analysis, &[]).expect("nothing is refused");
  let text = format!("\"{POWER}\"");
  assert_eq!(of_argument(lowered.sdl()), Some(text.as_str()));
  let gets = given_argument(&built(&lowered), "a").expect("a default");
  assert_eq!(gets.to_string(), format!("U4200({text})"));
}

/// Row 27: the input object of the default stays one that takes one of its fields.
#[test]
fn a_default_of_a_one_of_leaves_it_one() {
  let analysis =
    analyzed("input C @oneOf { a: Int b: string } type Query { f(a: C = { b: \"x\" }): Int }");
  let lowered = lower(&analysis, &[]).expect("nothing is refused");
  assert!(lowered.sdl().contains("input C @oneOf {\n"));
}

// ---- Under a type parameter ---------------------------------------------------------------------

/// The field `v` of `input R<T>`.
struct Open {
  /// Its row.
  row: u32,
  /// What the schema declares beside.
  with: &'static str,
  /// What `T` is when nothing says it, which takes the default.
  filled: &'static str,
  /// Whether `T` can be a key.
  key: bool,
  /// The type of `v`.
  ty: &'static str,
  /// Its default.
  default: &'static str,
  /// What `T` is in each instantiation, and the text of the default there; `None` where it is
  /// refused.
  at: Vec<At>,
}

/// An instantiation.
struct At {
  /// The argument.
  argument: &'static str,
  /// The text of the default.
  text: Option<&'static str>,
}

/// An instantiation in which the default is written.
const fn at(argument: &'static str, text: &'static str) -> At {
  At {
    argument,
    text: Some(text),
  }
}

/// An instantiation in which it is refused.
const fn not_at(argument: &'static str) -> At {
  At {
    argument,
    text: None,
  }
}

/// A row whose parameter can be anything.
fn open(
  row: u32,
  with: &'static str,
  filled: &'static str,
  ty: &'static str,
  default: &'static str,
  at: Vec<At>,
) -> Open {
  Open {
    row,
    with,
    filled,
    key: false,
    ty,
    default,
    at,
  }
}

/// A row whose parameter is a key.
fn keyed(
  row: u32,
  filled: &'static str,
  ty: &'static str,
  default: &'static str,
  at: Vec<At>,
) -> Open {
  Open {
    row,
    with: "",
    filled,
    key: true,
    ty,
    default,
    at,
  }
}

/// The rows.
fn opens() -> Vec<Open> {
  vec![
    open(
      1,
      "",
      "i32",
      "T",
      "10",
      vec![
        at("i32", "10"),
        at("u8", "10"),
        at("u64", r#""10""#),
        at("u32", "10"),
        at("f64", "10.0"),
        at("f32", "10.0"),
        at("id", "10"),
        at("NonZero<u64>", r#""10""#),
      ],
    ),
    open(2, "", "i32", "T", "16777217", vec![at("f32", "16777216.0")]),
    open(
      3,
      "",
      "f64",
      "T",
      "1.0000000596046448",
      vec![at("f64", "1.0000000596046448"), at("f32", "1.0000001")],
    ),
    open(
      4,
      DAY,
      "string",
      "T",
      r#""hi""#,
      vec![
        at("string", r#""hi""#),
        at("id", r#""hi""#),
        at("bytes", r#""aGk=""#),
        at("Day", r#""hi""#),
      ],
    ),
    open(
      5,
      DAY,
      "bool",
      "T",
      "true",
      vec![at("bool", "true"), at("Day", "true")],
    ),
    open(6, "", "i32", "T", "null", vec![at("u64", "null")]),
    open(
      7,
      COLORS,
      "Color",
      "T",
      "RED",
      vec![at("Color", "RED"), at("Shade", "RED")],
    ),
    open(
      8,
      COLOR,
      "Color",
      "T",
      "Color::RED",
      vec![at("Color", "RED")],
    ),
    open(
      9,
      "const TEN: i32 = 10",
      "i32",
      "T",
      "TEN",
      vec![not_at("i32"), not_at("u64")],
    ),
    open(10, DAY, "Day", "T", "LATEST", vec![not_at("Day")]),
    open(
      11,
      "",
      "[i32]",
      "T",
      "[1, 2]",
      vec![
        at("[u64]", r#"["1", "2"]"#),
        at("[[i32]]", "[[1], [2]]"),
        not_at("bytes"),
      ],
    ),
    open(12, "", "i32", "[T]", "5", vec![at("u64", r#"["5"]"#)]),
    keyed(13, "i32", "[T]", "[]", vec![at("u64", "[]")]),
    keyed(13, "i32", "HashSet<T>", "set!{}", vec![at("u64", "[]")]),
    keyed(13, "i32", "HashMap<T, T>", "map!{}", vec![at("u64", "[]")]),
    open(
      14,
      OPTS,
      "i32",
      "Opts<T>",
      "{ v: 5 }",
      vec![at("u64", r#"{v: "5"}"#)],
    ),
    open(15, OPTS, "i32", "Opts<T>", "{}", vec![at("u64", "{}")]),
    open(16, "", "u8", "T", "5u8", vec![not_at("u8")]),
    open(16, "", "i32", "T", "0x10", vec![not_at("i32")]),
    open(16, "", "i32", "T", "const { 5 }", vec![not_at("i32")]),
    open(16, "", "char", "T", "'x'", vec![not_at("char")]),
    keyed(16, "i32", "HashSet<T>", "set!{1}", vec![not_at("i32")]),
    open(
      17,
      "union N = i32 | string",
      "i32",
      "T",
      "5",
      vec![not_at("N")],
    ),
    open(
      18,
      "",
      "i32",
      "HashMap<string, T>",
      r#"map!{"a" => 1}"#,
      vec![not_at("i32")],
    ),
    open(
      20,
      DAY,
      "i32",
      "T",
      "1_000",
      vec![
        at("i32", "1000"),
        at("u64", r#""1000""#),
        at("f64", "1000.0"),
        at("id", "1000"),
        not_at("Day"),
      ],
    ),
    open(
      21,
      DAY,
      "i32",
      "T",
      "007",
      vec![at("i32", "7"), not_at("Day")],
    ),
    open(
      21,
      DAY,
      "f64",
      "T",
      "1_0.5",
      vec![at("f64", "10.5"), not_at("Day")],
    ),
    open(
      23,
      "",
      "string",
      "T",
      r#""a\nb""#,
      vec![at("string", r#""a\nb""#), at("bytes", r#""YQpi""#)],
    ),
    open(
      23,
      "",
      "string",
      "T",
      r#""é""#,
      vec![at("bytes", r#""w6k=""#)],
    ),
    open(
      23,
      "",
      "string",
      "T",
      "\"\"\"\n  a\n  b\n\"\"\"",
      vec![at("string", r#""a\nb""#)],
    ),
    open(
      24,
      "",
      "i64",
      "T",
      "1152921573326323713",
      vec![
        at("f32", "1.1529216e18"),
        at("f64", "1.1529215733263237e18"),
      ],
    ),
    open(
      25,
      "",
      "f64",
      "T",
      "7.038531e-26",
      vec![
        at("f32", "7.038530691851209e-26"),
        at("f64", "7.038531e-26"),
      ],
    ),
    open(
      26,
      "",
      "i32",
      "T",
      "-10",
      vec![at("i32", "-10"), at("i64", r#""-10""#), at("f64", "-10.0")],
    ),
    open(26, "", "f64", "T", "1e3", vec![at("f64", "1000.0")]),
    open(
      27,
      "",
      "i32",
      "[T]",
      "[1, null]",
      vec![at("u64", r#"["1", null]"#)],
    ),
  ]
}

/// The definition `R` of `row`.
fn definition_of(row: &Open) -> String {
  let Open {
    filled,
    key,
    ty,
    default,
    ..
  } = row;
  let bound = if *key { " where T: MapKey" } else { "" };
  format!("input R<T = {filled}>{bound} {{ v: {ty} = {default} }}")
}

/// What GraphQL calls the type of the argument `argument` of `Query.f`.
fn instantiation<'s>(sdl: &'s str, argument: &str) -> &'s str {
  let line = sdl
    .lines()
    .find(|line: &&str| line.starts_with("  f("))
    .unwrap_or_else(|| panic!("no `f` in {sdl}"));
  let from = line
    .find(&format!("{argument}: "))
    .unwrap_or_else(|| panic!("no `{argument}` in {line}"));
  let name = &line[from + argument.len() + 2..];
  &name[..name.find([',', ')']).expect("an argument ends")]
}

#[test]
fn a_default_under_a_type_parameter_is_each_instantiation_s() {
  for open in &opens() {
    for At { argument, text } in &open.at {
      let source = format!(
        "{} {} type Query {{ f(r: R<{argument}>): Int }}",
        open.with,
        definition_of(open)
      );
      let row = format!("row {}, `{}` at `{argument}`", open.row, open.default);
      let analysis = analyzed(&source);
      let lowered = lower(&analysis, &[]);
      let Some(text) = text else {
        let refused = lowered.expect_err(&row);
        let at = format!("R<{argument}>");
        is_refused(&row, &source, &refused, open.default, &[&at]);
        continue;
      };
      let lowered = lowered.unwrap_or_else(|refused: Diagnostics| panic!("{row}: {refused:?}"));
      let sdl = lowered.sdl();
      let head = format!("input {}", instantiation(sdl, "r"));
      assert_eq!(stated(sdl, &head, "v"), Some(*text), "{row}: {sdl}");
      built(&lowered);
    }
  }
}

/// Row 14: GraphQL fills what the literal leaves out.
#[test]
fn an_executor_fills_the_rest_of_an_instantiation_s_default() {
  for (default, gets) in [
    ("{ v: 5 }", "{limit: 3, v: U64(\"5\")}"),
    ("{}", "{limit: 3}"),
  ] {
    let analysis = analyzed(&format!(
      "{OPTS} input R<T = i32> {{ v: Opts<T> = {default} }} type Query {{ f(r: R<u64>): Int }}"
    ));
    let lowered = lower(&analysis, &[]).expect("nothing is refused");
    let found = given_field(&built(&lowered), "RU64", "v").expect("a default");
    assert_eq!(found.to_string(), gets);
  }
}

/// Row 19: a default that cannot be told is no error where no root leads to it.
#[test]
fn an_unreached_default_is_not_asked() {
  let analysis = analyzed(
    "const TEN: i32 = 10 input R<T = i32> { v: T = TEN } type Hold { f(r: R<u64>): Int } \
     type Query { x: Int }",
  );
  lower(&analysis, &[]).expect("nothing is refused");
}

/// Row 22: what one instantiation has says nothing of the next, whichever comes first.
#[test]
fn two_instantiations_have_a_default_each() {
  let query = [
    "f(r: R<i32>, s: R<u64>): Int",
    "g(s: R<u64>, r: R<i32>): Int",
  ];
  let mut texts: Vec<[Option<String>; 4]> = Vec::new();
  for [first, second] in [[query[0], query[1]], [query[1], query[0]]] {
    let analysis = analyzed(&format!(
      "input R<T = i32> {{ v: T = 10 limit: Int! = 3 }} type Query {{ {first} {second} }}"
    ));
    let lowered = lower(&analysis, &[]).expect("nothing is refused");
    let sdl = lowered.sdl();
    texts.push(
      [
        ("input RInt", "v"),
        ("input RInt", "limit"),
        ("input RU64", "v"),
        ("input RU64", "limit"),
      ]
      .map(|(head, member): (&str, &str)| stated(sdl, head, member).map(String::from)),
    );
  }
  let expected = ["10", "3", "\"10\"", "3"].map(|text: &str| Some(String::from(text)));
  assert_eq!(texts, [expected.clone(), expected]);
}
