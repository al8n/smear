//! What a default is once it is lowered to GraphQL: for each kind of value, and under a type
//! parameter, its text, and what an executor then gives a resolver when a client leaves the
//! argument out. The two tables were written by hand, from what the value is in GraphQLx.
#![cfg(all(
  any(feature = "std", feature = "alloc"),
  feature = "analysis",
  feature = "proto"
))]

use std::collections::{BTreeMap, BTreeSet};

use smear::{
  analysis::graphqlx::{
    Analysis, DefId, DefKind, Diagnostic, DiagnosticKind, Diagnostics, IntValue, IntegerProvider,
    Layout, Limits, Lowered, Lowering, Member, MemberId, Model, Options, Package, Primitive,
    SourceFile, Stands, Tier, TyId, TyKind, ValueId, ValueKind, analyze, analyze_with,
    union_member_key,
  },
  diagnostic::{Diagnose, Label, Location},
  lexer::{
    limits::{MAX_NESTING_DEPTH, SyntacticLimits},
    tokora::{Parse as _, Parser},
  },
  parser::{
    graphql::{
      GraphQL,
      ast::TypeSystemDocument,
      error::GraphqlErrors,
      syntactic::{GraphqlLexer, type_system_document},
    },
    graphqlx::Syntactic,
  },
  proto::coerce::{Build, Coerced, Input, Literal, LiteralKind, Refusal, coerce_literal},
  validator::{
    Schema,
    schema::{
      DefaultValue, Deprecation, EnumValueMeta, FieldDef, FieldMeta, InputValueDef, InputValueMeta,
      PackedType, RootOperation, SchemaErrors, Sym, TypeDef, TypeId, TypeKind,
    },
  },
};

const UNSUPPORTED: &str = DiagnosticKind::UnsupportedInGraphql.code().as_str();
const RESOURCE_LIMIT: &str = DiagnosticKind::ResourceLimit.code().as_str();
const MARKET: &str = include_str!("goldenlowered/market.graphqlx");
const INPUTS_EXAMPLE: &str = r#"
const PAGE: i32 = 20
type Key = u64
input ByName { name: string!  exact: bool! = true }
union Find = Key | ByName | [Key!]
type Query {
  find(by: Find!, first: i32! = PAGE): Int
  top(like: Find = ByName { name: "tea" }, stock: HashMap<string, u16!> = map!{"tea" => 3}): Int
}
"#;

const BY_NAME: &str = "input ByName { name: string! exact: bool! = true }";
const FIND: &str = "type Key = u64 union Find = Key | ByName | [Key!] \
                    input ByName { name: string! exact: bool! = true }";
const NESTED: &str = "union Inner = i32 | string union Outer = bool | Inner";
const COLOR: &str = "enum Color { RED BLUE }";
const COLORS: &str = "enum Color { RED BLUE } enum Shade { GREY RED }";
const DAY: &str = "scalar Day";
const EITHER: &str = "union N = i32 | string";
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

/// An extern set that keeps what is written has no elements to write.
#[test]
fn an_extern_collection_kept_as_written_is_refused() {
  let text = format!("{SETS} type Query {{ f(a: IndexSet<Int> = [1, 2]): Int }}");
  let options = Options::new().with_extern_collections_as_written(true);
  let analysis = analyzed_with(&text, &options);
  assert!(analysis.is_ok(), "{:?}", analysis.diagnostics());
  let refused = lower(&analysis, &[]).expect_err("row 47");
  is_refused("row 47", &text, &refused, "[1, 2]", &[]);
}

/// A width is written exactly, whatever it is.
#[test]
fn a_very_wide_integer_is_written_whole() {
  let analysis = analyzed("type Query { f(a: u4200 = const { 1 << 4100 }): Int }");
  let lowered = lower(&analysis, &[]).expect("nothing is refused");
  let text = format!("\"{POWER}\"");
  assert_eq!(of_argument(lowered.sdl()), Some(text.as_str()));
  let gets = given_argument(&built(&lowered), "a").expect("a default");
  assert_eq!(gets.to_string(), format!("U4200({text})"));
}

/// The input object of the default stays one that takes one of its fields.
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
    open(17, EITHER, "i32", "T", "5", vec![not_at("N")]),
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

/// GraphQL fills what the literal leaves out.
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

/// A default that cannot be told is no error where no root leads to it.
#[test]
fn an_unreached_default_is_not_asked() {
  let analysis = analyzed(
    "const TEN: i32 = 10 input R<T = i32> { v: T = TEN } type Hold { f(r: R<u64>): Int } \
     type Query { x: Int }",
  );
  lower(&analysis, &[]).expect("nothing is refused");
}

/// What one instantiation has says nothing of the next, whichever comes first.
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

/// The example of a whole schema: what its inputs hold, their defaults and the places of these.
#[test]
fn a_schema_s_inputs_are_written_whole() {
  let source = INPUTS_EXAMPLE;
  let expected = r#"input ByName {
  name: String!
  exact: Boolean! = true
}

input Find @oneOf {
  key: U64
  byName: ByName
  keyList: [U64!]
}

type Query {
  find(by: Find!, first: Int! = 20): Int
  top(like: Find = {byName: {name: "tea"}}, stock: [StringU16NonNullEntryInput!] = [{key: "tea", value: 3}]): Int
}

"""An entry of a map."""
input StringU16NonNullEntryInput {
  key: String!
  value: Int!
}

"""An unsigned integer of 64 bits, written as a string."""
scalar U64
"#;
  let analysis = analyzed(source);
  let lowered = lower(&analysis, &[]).expect("nothing is refused");
  assert_eq!(lowered.sdl(), expected);
  built(&lowered);
  for (default, place) in [
    ("20): Int", "PAGE)"),
    ("true\n", "true }"),
    ("{byName: ", "ByName { name: \"tea\" }"),
    ("[{key: ", "map!{"),
  ] {
    let offset = expected.find(default).expect("written");
    let at = lowered.location(offset).expect("a default has a place");
    let start = at.span().expect("a span").start();
    assert_eq!(Some(start), source.find(place), "{default}");
  }
}

// ---- The executor against the model -------------------------------------------------------------

/// A value of the model as an executor should have it, the fields that defaults filled among the
/// others.
#[derive(Debug)]
enum Held {
  Null,
  Int(i32),
  Float(f64),
  /// An `f32`, which a double stands for.
  Single(f32),
  Text(String),
  Boolean(bool),
  Name(String),
  /// Octets, in Base64.
  Octets(Vec<u8>),
  /// An integer that `Int` does not hold.
  Wide {
    scalar: String,
    digits: String,
    quoted: bool,
  },
  List(Vec<Held>),
  Object(BTreeMap<String, Held>),
  /// A custom scalar's literal, or a value of a member that names a type parameter: the model does
  /// not say what it is.
  Untold,
}

/// How many defaults were compared, how many absent defaults were verified, what they held, and
/// how many items were passed over by reason.
#[derive(Debug, Default)]
struct Met {
  /// Non-open defaults whose coerced executor value matched the model's value.
  compared: usize,
  /// Non-omitted arguments and input fields verified to have no default on either side.
  checked_absent: usize,
  /// Defaults whose written type names a type parameter (presence checked both ways; value
  /// comparison skipped because the model holds only the source literal).
  skipped_open: usize,
  /// Custom scalar literals (`ValueKind::Literal`) passed over in value comparison.
  skipped_custom_scalar: usize,
  /// Union variants whose member occurrence names a type parameter (`union_member_key` is `None`),
  /// passed over in value comparison.
  skipped_open_union_member: usize,
  /// Filled input-object fields skipped because `without` left the field out.
  skipped_omitted_fields: usize,
  /// Omitted input fields and arguments confirmed absent from the lowered schema.
  skipped_omitted_input_members: usize,
  /// Omitted output fields confirmed absent from the lowered schema.
  skipped_omitted_output_fields: usize,
  /// How many values of each kind they held.
  kinds: BTreeMap<&'static str, usize>,
}

impl Met {
  /// Notes a value of `kind`.
  fn note(&mut self, kind: &'static str) {
    *self.kinds.entry(kind).or_default() += 1;
  }
}

/// `int` in decimal.
fn digits(int: IntValue<'_>) -> String {
  // The digits, the last one first.
  let mut found: Vec<u32> = vec![0];
  for &octet in int.magnitude().iter().rev() {
    let mut carry = u32::from(octet);
    for digit in &mut found {
      let value = *digit * 256 + carry;
      *digit = value % 10;
      carry = value / 10;
    }
    while carry != 0 {
      found.push(carry % 10);
      carry /= 10;
    }
  }
  let sign = if int.is_negative() && found != [0] {
    "-"
  } else {
    ""
  };
  let digits: String = found
    .iter()
    .rev()
    .filter_map(|&digit: &u32| char::from_digit(digit, 10))
    .collect();
  format!("{sign}{digits}")
}

/// The octets that `text` is the Base64 of; `None` when it is none.
fn octets(text: &str) -> Option<Vec<u8>> {
  let mut out = Vec::new();
  if !text.len().is_multiple_of(4) {
    return None;
  }
  let letters = text.trim_end_matches('=');
  if text.len() - letters.len() > 2 {
    return None;
  }
  let (mut held, mut bits) = (0u32, 0u32);
  for letter in letters.bytes() {
    let value = match letter {
      b'A'..=b'Z' => letter - b'A',
      b'a'..=b'z' => letter - b'a' + 26,
      b'0'..=b'9' => letter - b'0' + 52,
      b'+' => 62,
      b'/' => 63,
      _ => return None,
    };
    held = (held << 6) | u32::from(value);
    bits += 6;
    if bits >= 8 {
      bits -= 8;
      out.push(((held >> bits) & 0xff) as u8);
    }
  }
  Some(out)
}

/// The definition that a value of `ty` is of: what a `NonZero` holds.
fn definition(model: &Model, mut ty: TyId) -> DefId {
  loop {
    let TyKind::Named(named) = model.ty(ty).kind() else {
      panic!("a leaf has a named type");
    };
    if named.def() != model.builtins().non_zero() {
      return named.def();
    }
    ty = named.args()[0];
  }
}

/// An open container being assembled while reading a model value without recursion.
enum BuildFrame {
  /// A list or set waiting for `remaining` elements.
  List { items: Vec<Held>, remaining: usize },
  /// A map waiting for `remaining_pairs` key-value pairs.
  Map {
    entries: Vec<Held>,
    pending_key: Option<Held>,
    remaining_pairs: usize,
  },
  /// An input object whose remaining field names stand in reverse order so `pop` matches the value
  /// stack.
  Object {
    fields: BTreeMap<String, Held>,
    names: Vec<String>,
  },
  /// A union variant wrapping its inner value under `key`.
  Variant { key: String },
}

/// The value `root`, without the fields that `is_left_out` answers for, walked iteratively.
fn held(
  model: &Model,
  root: ValueId,
  is_left_out: &dyn Fn(MemberId) -> bool,
  met: &mut Met,
) -> Held {
  let mut pending: Vec<ValueId> = vec![root];
  let mut frames: Vec<BuildFrame> = Vec::new();
  while let Some(id) = pending.pop() {
    let value = model.value(id);
    let mut current = match value.kind() {
      ValueKind::Null => {
        met.note("null");
        Held::Null
      }
      ValueKind::Bool(is) => {
        met.note("bool");
        Held::Boolean(is)
      }
      ValueKind::Char(ch) => {
        met.note("char");
        Held::Text(String::from(ch))
      }
      ValueKind::String(text) => {
        met.note("string");
        Held::Text(String::from(text))
      }
      ValueKind::Bytes(octets) => {
        met.note("bytes");
        Held::Octets(octets.to_vec())
      }
      ValueKind::Int(int) => {
        met.note("int");
        let def = definition(model, value.ty());
        if def == model.builtins().id() {
          Held::Text(digits(int))
        } else {
          let Some(Primitive::Int(primitive)) = model.def(def).intrinsic() else {
            panic!("an integer stands at an integer or an `id`");
          };
          let (graphql, double) = if primitive.is_signed() {
            (32, 54)
          } else {
            (31, 53)
          };
          if primitive.width() <= graphql {
            Held::Int(digits(int).parse().expect("`Int` holds it"))
          } else {
            Held::Wide {
              scalar: model.def(def).name().to_uppercase(),
              digits: digits(int),
              quoted: primitive.width() > double,
            }
          }
        }
      }
      ValueKind::Float(float) => {
        met.note("float");
        match model.def(definition(model, value.ty())).intrinsic() {
          Some(Primitive::F32) => Held::Single(float.to_f64() as f32),
          _ => Held::Float(float.to_f64()),
        }
      }
      ValueKind::Enum(of) => {
        met.note("enum");
        Held::Name(String::from(model.member(of.value()).name()))
      }
      ValueKind::List(items) => {
        met.note("list");
        if items.is_empty() {
          Held::List(Vec::new())
        } else {
          frames.push(BuildFrame::List {
            items: Vec::with_capacity(items.len()),
            remaining: items.len(),
          });
          for &item in items.iter().rev() {
            pending.push(item);
          }
          continue;
        }
      }
      ValueKind::Set(items) => {
        met.note("set");
        if items.is_empty() {
          Held::List(Vec::new())
        } else {
          frames.push(BuildFrame::List {
            items: Vec::with_capacity(items.len()),
            remaining: items.len(),
          });
          for &item in items.iter().rev() {
            pending.push(item);
          }
          continue;
        }
      }
      ValueKind::Map(entries) => {
        met.note("map");
        if entries.is_empty() {
          Held::List(Vec::new())
        } else {
          frames.push(BuildFrame::Map {
            entries: Vec::with_capacity(entries.len()),
            pending_key: None,
            remaining_pairs: entries.len(),
          });
          for &(key, val) in entries.iter().rev() {
            pending.push(val);
            pending.push(key);
          }
          continue;
        }
      }
      ValueKind::Object(entries) => {
        met.note("object");
        let mut names: Vec<String> = Vec::new();
        let mut values: Vec<ValueId> = Vec::new();
        for entry in entries {
          if is_left_out(entry.field()) {
            met.skipped_omitted_fields += 1;
            continue;
          }
          names.push(String::from(model.member(entry.field()).name()));
          values.push(entry.value());
        }
        if values.is_empty() {
          Held::Object(BTreeMap::new())
        } else {
          names.reverse();
          for &val in values.iter().rev() {
            pending.push(val);
          }
          frames.push(BuildFrame::Object {
            fields: BTreeMap::new(),
            names,
          });
          continue;
        }
      }
      ValueKind::Variant(variant) => {
        met.note("variant");
        let inner = variant.value().expect("a value of a member");
        if matches!(model.value(inner).kind(), ValueKind::Variant(_)) {
          pending.push(inner);
          continue;
        }
        let at = variant.index().expect("a union's") as usize;
        let member = model
          .def(definition(model, value.ty()))
          .union_members()
          .get(at)
          .copied()
          .expect("one of the members");
        match union_member_key(model, member) {
          Some(key) => {
            frames.push(BuildFrame::Variant { key });
            pending.push(inner);
            continue;
          }
          None => {
            met.skipped_open_union_member += 1;
            Held::Untold
          }
        }
      }
      ValueKind::Literal(_) => {
        met.note("literal");
        met.skipped_custom_scalar += 1;
        Held::Untold
      }
      other => panic!("no input holds {other:?}"),
    };
    loop {
      let Some(frame) = frames.pop() else {
        return current;
      };
      match frame {
        BuildFrame::List {
          mut items,
          remaining,
        } => {
          items.push(current);
          let remaining = remaining - 1;
          if remaining > 0 {
            frames.push(BuildFrame::List { items, remaining });
            break;
          }
          current = Held::List(items);
        }
        BuildFrame::Map {
          mut entries,
          pending_key,
          remaining_pairs,
        } => {
          if let Some(key) = pending_key {
            entries.push(Held::Object(BTreeMap::from([
              (String::from("key"), key),
              (String::from("value"), current),
            ])));
            let remaining_pairs = remaining_pairs - 1;
            if remaining_pairs > 0 {
              frames.push(BuildFrame::Map {
                entries,
                pending_key: None,
                remaining_pairs,
              });
              break;
            }
            current = Held::List(entries);
          } else {
            frames.push(BuildFrame::Map {
              entries,
              pending_key: Some(current),
              remaining_pairs,
            });
            break;
          }
        }
        BuildFrame::Object {
          mut fields,
          mut names,
        } => {
          let name = names.pop().expect("a field name");
          fields.insert(name, current);
          if !names.is_empty() {
            frames.push(BuildFrame::Object { fields, names });
            break;
          }
          current = Held::Object(fields);
        }
        BuildFrame::Variant { key } => {
          current = Held::Object(BTreeMap::from([(key, current)]));
        }
      }
    }
  }
  unreachable!("a root value always resolves to a Held")
}

/// One model value and one coerced executor tree compared iteratively.
struct HeldPair<'a> {
  expected: &'a Held,
  given: &'a Tree,
}

/// Whether `given` is what an executor should have of `expected`, checked iteratively.
fn agrees(expected: &Held, given: &Tree) -> bool {
  let mut pending: Vec<HeldPair<'_>> = vec![HeldPair { expected, given }];
  while let Some(HeldPair { expected, given }) = pending.pop() {
    match (expected, given) {
      (Held::Untold, _) | (Held::Null, Tree::Null) => {}
      (Held::Int(int), Tree::Int(given)) if int == given => {}
      (Held::Float(float), Tree::Float(given)) if float.to_bits() == given.to_bits() => {}
      (Held::Single(float), Tree::Float(given)) if float.to_bits() == (*given as f32).to_bits() => {
      }
      (Held::Text(text), Tree::String(given)) | (Held::Name(text), Tree::Name(given))
        if text == given => {}
      (Held::Boolean(is), Tree::Boolean(given)) if is == given => {}
      (Held::Octets(expected), Tree::Scalar(name, literal))
        if name == "Bytes"
          && matches!(&**literal, Tree::String(text) if octets(text).as_ref() == Some(expected)) => {
      }
      (
        Held::Wide {
          scalar,
          digits,
          quoted,
        },
        Tree::Scalar(name, literal),
      ) if name == scalar
        && match &**literal {
          Tree::String(text) => *quoted && text == digits,
          Tree::Spelled(text) => !quoted && text == digits,
          _ => false,
        } => {}
      (Held::List(items), Tree::List(given)) if items.len() == given.len() => {
        for (item, tree) in items.iter().zip(given.iter()) {
          pending.push(HeldPair {
            expected: item,
            given: tree,
          });
        }
      }
      (Held::Object(fields), Tree::Object(given)) if fields.len() == given.len() => {
        for ((name, item), (given_name, tree)) in fields.iter().zip(given.iter()) {
          if name != given_name {
            return false;
          }
          pending.push(HeldPair {
            expected: item,
            given: tree,
          });
        }
      }
      _ => return false,
    }
  }
  true
}

/// One pair of coerced executor trees compared iteratively.
struct TreePair<'a> {
  left: &'a Tree,
  right: &'a Tree,
}

/// Whether two coerced executor trees represent the same value, comparing floats bit-for-bit.
fn trees_equal(left: &Tree, right: &Tree) -> bool {
  let mut pending: Vec<TreePair<'_>> = vec![TreePair { left, right }];
  while let Some(TreePair { left, right }) = pending.pop() {
    match (left, right) {
      (Tree::Null, Tree::Null) => {}
      (Tree::Int(a), Tree::Int(b)) if a == b => {}
      (Tree::Float(a), Tree::Float(b)) if a.to_bits() == b.to_bits() => {}
      (Tree::String(a), Tree::String(b))
      | (Tree::Name(a), Tree::Name(b))
      | (Tree::Spelled(a), Tree::Spelled(b))
        if a == b => {}
      (Tree::Boolean(a), Tree::Boolean(b)) if a == b => {}
      (Tree::Scalar(na, la), Tree::Scalar(nb, lb)) if na == nb => {
        pending.push(TreePair {
          left: la,
          right: lb,
        });
      }
      (Tree::List(a), Tree::List(b)) if a.len() == b.len() => {
        for (la, lb) in a.iter().zip(b.iter()) {
          pending.push(TreePair {
            left: la,
            right: lb,
          });
        }
      }
      (Tree::Object(a), Tree::Object(b)) if a.len() == b.len() => {
        for ((ka, va), (kb, vb)) in a.iter().zip(b.iter()) {
          if ka != kb {
            return false;
          }
          pending.push(TreePair {
            left: va,
            right: vb,
          });
        }
      }
      _ => return false,
    }
  }
  true
}

/// Compares the default `given` that GraphQL has for `member` with the model's: it has one exactly
/// when the member has, and an executor makes the model's value of it.
fn compare(
  model: &Model,
  member: MemberId,
  given: Option<Tree>,
  is_left_out: &dyn Fn(MemberId) -> bool,
  met: &mut Met,
) {
  let of = model.member(member);
  let name = format!("{}.{}", model.def(of.owner()).name(), of.name());
  assert_eq!(
    of.default().is_some(),
    given.is_some(),
    "`{name}` has a default on one side alone"
  );
  let (Some(default), Some(given)) = (of.default(), given) else {
    met.checked_absent += 1;
    return;
  };
  let written = of.ty().expect("an input has a type");
  if !model.ty(model.type_expr(written).ty()).is_closed() {
    met.skipped_open += 1;
    return;
  }
  let expected = held(model, default, is_left_out, met);
  assert!(
    agrees(&expected, &given),
    "`{name}` is {expected:?}, and an executor has {given}"
  );
  met.compared += 1;
}

/// Holds each argument and each input field of `schema`, built of `lowered`, against its member of
/// the model of `analysis`, checking both directions so neither an extra nor a dropped member or
/// default can pass in silence.
fn hold_defaults(
  analysis: &Analysis,
  lowered: &Lowered<'_>,
  schema: &Schema,
  is_left_out: &dyn Fn(MemberId) -> bool,
  met: &mut Met,
) {
  let model = analysis.model();
  let named = |id: &MemberId, input: &InputValueDef| -> bool {
    model.member(*id).name() == schema.name(input.name())
  };
  for ty in lowered.types() {
    let id = type_id(schema, ty.name());
    let def = match ty.stands_for() {
      Stands::Type(of) => of.def(),
      _ => None,
    };
    let kind = def.map(|def: DefId| model.def(def).kind());
    for (at, input) in schema.input_fields_of(id).iter().enumerate() {
      let default = schema
        .input_field_default(id, at)
        .map(|default: DefaultValue<'_>| given(schema, input.ty(), default));
      if kind == Some(DefKind::InputObject) {
        let field = ty
          .member(schema.name(input.name()))
          .expect("a field of the definition");
        compare(model, field, default, is_left_out, met);
      } else {
        // A union's input form and an entry of a map have none.
        assert_eq!(default, None, "{}", ty.name());
      }
    }
    if let (Some(def), Some(DefKind::InputObject)) = (def, kind) {
      let mut expected_fields: usize = 0;
      for member in model.def(def).input_fields() {
        let name = model.member(member).name();
        let present = schema
          .sym(name.as_bytes())
          .and_then(|sym: Sym| schema.input_field(id, sym))
          .is_some();
        if is_left_out(member) {
          assert!(
            !present,
            "{}.{name} was left out yet appears in schema",
            ty.name()
          );
          met.skipped_omitted_input_members += 1;
        } else {
          assert!(present, "{}.{name} is missing from schema", ty.name());
          expected_fields += 1;
        }
      }
      assert_eq!(
        schema.input_fields_of(id).len(),
        expected_fields,
        "{}",
        ty.name()
      );
    }
    if !matches!(kind, Some(DefKind::Object | DefKind::Interface)) {
      for field in schema.fields_of(id) {
        if schema.name(field.name()).starts_with("__") {
          continue;
        }
        assert!(
          schema.inputs(field.args()).is_empty(),
          "{}.{}",
          ty.name(),
          schema.name(field.name())
        );
      }
      continue;
    }
    for field in schema.fields_of(id) {
      // GraphQL adds what introspection asks.
      if schema.name(field.name()).starts_with("__") {
        continue;
      }
      let member = ty
        .member(schema.name(field.name()))
        .expect("a field of the definition");
      for (at, input) in schema.inputs(field.args()).iter().enumerate() {
        let argument = model
          .member(member)
          .arguments()
          .into_iter()
          .find(|id: &MemberId| named(id, input))
          .expect("an argument of the field");
        let default = schema
          .input_default(field.args(), at)
          .map(|default: DefaultValue<'_>| given(schema, input.ty(), default));
        compare(model, argument, default, is_left_out, met);
      }
    }
    let def = def.expect("object or interface has a definition");
    let mut expected_fields: usize = 0;
    for field_id in model.def(def).fields() {
      let field_name = model.member(field_id).name();
      let found_field = schema
        .sym(field_name.as_bytes())
        .and_then(|sym: Sym| schema.field(id, sym));
      if is_left_out(field_id) {
        assert!(
          found_field.is_none(),
          "{}.{field_name} was left out yet appears in schema",
          ty.name()
        );
        met.skipped_omitted_output_fields += 1;
        continue;
      }
      let schema_field =
        found_field.unwrap_or_else(|| panic!("{}.{field_name} is missing from schema", ty.name()));
      expected_fields += 1;
      let mut expected_args: usize = 0;
      for arg_id in model.member(field_id).arguments() {
        let arg_name = model.member(arg_id).name();
        let arg_present = schema
          .sym(arg_name.as_bytes())
          .and_then(|sym: Sym| schema.input(schema_field.args(), sym))
          .is_some();
        if is_left_out(arg_id) {
          assert!(
            !arg_present,
            "{}.{field_name}({arg_name}) was left out yet appears in schema",
            ty.name()
          );
          met.skipped_omitted_input_members += 1;
        } else {
          assert!(
            arg_present,
            "{}.{field_name}({arg_name}) is missing from schema",
            ty.name()
          );
          expected_args += 1;
        }
      }
      assert_eq!(
        schema.inputs(schema_field.args()).len(),
        expected_args,
        "{}.{field_name}",
        ty.name()
      );
    }
    let actual_fields = schema
      .fields_of(id)
      .iter()
      .filter(|field: &&FieldDef| !schema.name(field.name()).starts_with("__"))
      .count();
    assert_eq!(actual_fields, expected_fields, "{}", ty.name());
  }
}

/// The model fills what a literal leaves out, and so does an executor from the text: two programs
/// that share nothing. Every written row is held to that, every kind of value is met, and every
/// skipped item is counted against a tight ceiling.
#[test]
fn an_executor_has_the_value_of_the_model() {
  let mut met = Met::default();
  let mut sources: Vec<String> = KINDS
    .iter()
    .filter(|kind: &&Kind| kind.is.is_some())
    .map(schema_of)
    .collect();
  sources.push(String::from(INPUTS_EXAMPLE));
  // Adjacent defaulted and non-defaulted arguments and input fields exercise looking back for
  // spurious defaults.
  sources.push(String::from(
    "input Pair { a: Int = 1 b: Int c: String = \"x\" d: String }\n\
     type Query { f(a: Int = 1, b: Int, p: Pair): Int }",
  ));
  let mut expected_open: usize = 0;
  for open in opens() {
    for At { argument, text } in &open.at {
      if text.is_some() {
        expected_open += 1;
        sources.push(format!(
          "{} {} type Query {{ f(r: R<{argument}>): Int }}",
          open.with,
          definition_of(&open)
        ));
      }
    }
  }
  for source in &sources {
    let analysis = analyzed(source);
    let lowered = lower(&analysis, &[]).expect(source);
    let schema = built(&lowered);
    hold_defaults(&analysis, &lowered, &schema, &|_: MemberId| false, &mut met);
  }
  // The golden schema, without `Product.cost`.
  let market = analyzed(MARKET);
  let market_lowered = lower(&market, &["Product.cost"]).expect("market");
  let market_model = market.model();
  let market_left_out = |id: MemberId| {
    let member = market_model.member(id);
    member.parent().is_none()
      && member.name() == "cost"
      && market_model.def(member.owner()).name() == "Product"
  };
  hold_defaults(
    &market,
    &market_lowered,
    &built(&market_lowered),
    &market_left_out,
    &mut met,
  );
  // A field left out is in neither.
  let source = format!("{BY_NAME} type Query {{ f(a: ByName = {{ name: \"t\" }}): Int }}");
  let analysis = analyzed(&source);
  let lowered = lower(&analysis, &["ByName.exact"]).expect(&source);
  let model = analysis.model();
  let is_left_out = |id: MemberId| model.member(id).name() == "exact";
  hold_defaults(
    &analysis,
    &lowered,
    &built(&lowered),
    &is_left_out,
    &mut met,
  );

  println!("{met:?}");
  assert!(met.compared > 0 && met.checked_absent > 0);
  assert_eq!(met.skipped_open, expected_open, "{met:?}");
  assert_eq!(met.skipped_custom_scalar, 11, "{met:?}");
  assert_eq!(met.skipped_open_union_member, 1, "{met:?}");
  assert_eq!(met.skipped_omitted_fields, 1, "{met:?}");
  assert_eq!(met.skipped_omitted_input_members, 1, "{met:?}");
  assert_eq!(met.skipped_omitted_output_fields, 1, "{met:?}");
  for kind in [
    "null", "bool", "int", "float", "char", "string", "bytes", "enum", "list", "set", "map",
    "object", "variant", "literal",
  ] {
    assert!(met.kinds.contains_key(kind), "no default holds a {kind}");
  }
}

// ---- The twin of an instantiation ---------------------------------------------------------------

/// What `T` is in turn.
const ARGUMENTS: &[&str] = &[
  "i32",
  "u8",
  "u64",
  "u32",
  "i64",
  "f64",
  "f32",
  "id",
  "NonZero<u64>",
  "string",
  "char",
  "bytes",
  "bool",
  "Day",
  "Color",
  "Shade",
  "N",
  "[i32]",
  "[u64]",
  "[[i32]]",
];

/// `ty` with `argument` where it names `T`.
fn with_argument(ty: &str, argument: &str) -> String {
  let mut out = String::new();
  let mut last = ' ';
  let mut letters = ty.chars().peekable();
  while let Some(letter) = letters.next() {
    let alone = !last.is_alphanumeric()
      && letters
        .peek()
        .is_none_or(|next: &char| !next.is_alphanumeric());
    if letter == 'T' && alone {
      out.push_str(argument);
    } else {
      out.push(letter);
    }
    last = letter;
  }
  out
}

/// The schema of `open` at each of `arguments`, and for each a definition with no type parameter
/// that has the argument in its place. The analysis holds the value of the latter's default.
fn twins(open: &Open, arguments: &[&str]) -> String {
  let mut text = format!("{COLORS} {DAY} {EITHER} ");
  if ![COLOR, COLORS, DAY, EITHER].contains(&open.with) {
    text.push_str(open.with);
  }
  text.push_str(&format!(" {}", definition_of(open)));
  let mut inputs = String::new();
  for (index, argument) in arguments.iter().enumerate() {
    let ty = with_argument(open.ty, argument);
    text.push_str(&format!(
      " input Twin{index} {{ v: {ty} = {} }}",
      open.default
    ));
    inputs.push_str(&format!(" r{index}: R<{argument}> t{index}: Twin{index}"));
  }
  format!("{text} type Query {{ f({inputs} ): Int }}")
}

/// Asserts that each instantiation of `sdl` among the first `count` has its twin's text.
fn are_twins(sdl: &str, count: usize, source: &str) {
  for index in 0..count {
    let head = format!("input {}", instantiation(sdl, &format!("r{index}")));
    assert_eq!(
      stated(sdl, &head, "v"),
      stated(sdl, &format!("input Twin{index}"), "v"),
      "{index}: {source}\n{sdl}"
    );
  }
}

/// What an instantiation's default is, read off a text, is what it is where the type is written:
/// each default at each argument, one by one and then all in one schema.
#[test]
fn an_instantiation_has_the_default_of_its_twin() {
  assert_eq!(with_argument("HashMap<T, Ts>", "u8"), "HashMap<u8, Ts>");
  let (mut compared, mut refused, mut other) = (0usize, Vec::new(), 0usize);
  for open in &opens() {
    let mut written: Vec<&str> = Vec::new();
    for &argument in ARGUMENTS {
      let source = twins(open, &[argument]);
      let analysis = analyzed_with(&source, &Options::new());
      if !analysis.is_ok() {
        other += 1;
        continue;
      }
      match lower(&analysis, &[]) {
        Ok(lowered) => {
          are_twins(lowered.sdl(), 1, &source);
          written.push(argument);
          compared += 1;
        }
        Err(reports) => {
          // The twin may be refused too, but never alone.
          let twin = source.find(" input Twin0").expect("it is written");
          let starts: Vec<usize> = reports
            .iter()
            .filter_map(|report: &Diagnostic| report.primary().span())
            .map(|span| span.start())
            .collect();
          assert!(
            starts.iter().any(|&start: &usize| start < twin),
            "{source}: {reports:?}"
          );
          assert!(
            reports
              .iter()
              .all(|report: &Diagnostic| report.code().as_str() == UNSUPPORTED)
          );
          refused.push(format!("{} = {} at {argument}", open.ty, open.default));
        }
      }
    }
    if written.is_empty() {
      continue;
    }
    let source = twins(open, &written);
    let analysis = analyzed(&source);
    let lowered = lower(&analysis, &[]).expect(&source);
    are_twins(lowered.sdl(), written.len(), &source);
  }
  println!(
    "{compared} pairs are compared, {other} are no schema, and {} are refused: {refused:#?}",
    refused.len()
  );
  assert!(compared > 100, "{compared}");
}

// ---- Budgets and nesting in defaults ------------------------------------------------------------

/// The text limit cuts cleanly in the middle of a closed, open, or custom-scalar default, passing
/// at the exact length and failing with a resource limit one octet below and inside the default.
#[test]
fn the_text_limit_cuts_a_default() {
  for source in [
    "type Query { f(a: [string] = [\"alpha\", \"beta\", \"gamma\"], b: i64 = 1234567890123456789): Int }",
    "input R<T = i32> { v: [T] = [10, 20, 30] } type Query { f(r: R<u64>): Int }",
    "scalar Day type Query { f(a: Day = { alpha: [1, 2, 3], beta: \"hello\" }): Int }",
  ] {
    let analysis = analyzed(source);
    let full = Lowering::new()
      .lower(&analysis)
      .unwrap_or_else(|refused: Diagnostics| panic!("{source}: {refused:?}"));
    let full_sdl = String::from(full.sdl());
    let length = u32::try_from(full_sdl.len()).expect("test SDL fits u32");
    let at_exact = Lowering::new()
      .with_max_text_bytes(length)
      .lower(&analysis)
      .unwrap_or_else(|refused: Diagnostics| panic!("{source}: {refused:?}"));
    assert_eq!(at_exact.sdl(), full_sdl, "{source}");
    let eq = full_sdl.find(" = ").expect("schema has a default");
    let eq_u32 = u32::try_from(eq).expect("offset fits u32");
    for cut in [length - 1, eq_u32 + 1, eq_u32 + 4, eq_u32 + 8] {
      let reports = Lowering::new()
        .with_max_text_bytes(cut)
        .lower(&analysis)
        .expect_err("cut inside or before end of default must refuse");
      assert_eq!(reports.len(), 1, "{source} at {cut}");
      assert_eq!(
        reports.iter().next().expect("one report").code().as_str(),
        RESOURCE_LIMIT,
        "{source} at {cut}"
      );
    }
  }
}

/// A constant string of 10,000 octets repeated 1,000 times in a list fits under the default text
/// limit and stops at a tighter text limit without exceeding it.
#[test]
fn a_repeated_constant_string_respects_the_text_limit() {
  let piece = "a".repeat(10_000);
  let count: usize = 1_000;
  let items = vec!["BIG"; count].join(", ");
  let source = format!(
    "const BIG: string = \"{piece}\"\n\
     type Query {{ f(a: [string] = [{items}]): Int }}\n"
  );
  let analysis = analyzed(&source);
  let lowered = Lowering::new()
    .lower(&analysis)
    .unwrap_or_else(|refused: Diagnostics| panic!("default limit refused: {refused:?}"));
  let prefix = "type Query {\n  f(a: [String] = [";
  let suffix = "]): Int\n}\n";
  let expected_len = prefix.len() + count * (piece.len() + 2) + (count - 1) * 2 + suffix.len();
  assert_eq!(lowered.sdl().len(), expected_len);
  assert!(lowered.sdl().starts_with(prefix));
  assert!(lowered.sdl().ends_with(suffix));

  let reports = Lowering::new()
    .with_max_text_bytes(100_000)
    .lower(&analysis)
    .expect_err("tighter text limit must refuse");
  assert_eq!(reports.len(), 1);
  assert_eq!(
    reports.iter().next().expect("one report").code().as_str(),
    RESOURCE_LIMIT
  );
}

/// A default nested as deep as the default parser admits lowers, builds as a GraphQL schema, and
/// coerces without stack overflow; a deeper literal accepted under a raised nesting ceiling fails
/// when GraphQL's own parser rejects it, pointing at the GraphQLx default.
#[test]
fn a_default_nested_as_deep_as_the_parser_takes() {
  let field_depth = MAX_NESTING_DEPTH - 1;
  // Nested input objects at the parser's default ceiling (`input I {` opens 1 brace).
  let mut nested_object = String::new();
  for _ in 0..(field_depth - 1) {
    nested_object.push_str("{ next: ");
  }
  nested_object.push_str("{}");
  for _ in 0..(field_depth - 1) {
    nested_object.push_str(" }");
  }
  let obj_source = format!(
    "input Node {{ next: Node }}\n\
     input I {{ root: Node = {nested_object} }}\n\
     type Query {{ f(i: I): Int }}\n"
  );
  let obj_analysis = analyzed(&obj_source);
  let obj_lowered = lower(&obj_analysis, &[]).expect("deep input object lowers");
  let obj_schema = built(&obj_lowered);
  let coerced = given_field(&obj_schema, "I", "root").expect("root has a default");
  let mut cursor = &coerced;
  for _ in 0..(field_depth - 1) {
    let Tree::Object(fields) = cursor else {
      panic!("expected nested object, got {cursor:?}");
    };
    cursor = fields.get("next").expect("next field");
  }
  assert_eq!(cursor, &Tree::Object(BTreeMap::new()));

  // Nested lists at the parser's default ceiling for a custom scalar input field, an open generic
  // input field, and a field argument (where `(` adds one more open delimiter).
  let deep_field = format!("{}1{}", "[".repeat(field_depth), "]".repeat(field_depth));
  let deep_arg = format!(
    "{}1{}",
    "[".repeat(MAX_NESTING_DEPTH - 2),
    "]".repeat(MAX_NESTING_DEPTH - 2)
  );
  for source in [
    format!("scalar Day input I {{ a: Day = {deep_field} }} type Query {{ f(i: I): Int }}"),
    format!(
      "scalar Day input R<T = Day> {{ v: T = {deep_field} }} type Query {{ f(r: R<Day>): Int }}"
    ),
    format!("scalar Day type Query {{ f(a: Day = {deep_arg}): Int }}"),
  ] {
    let analysis = analyzed(&source);
    let lowered = lower(&analysis, &[]).unwrap_or_else(|refused: Diagnostics| {
      panic!("{source}: {refused:?}");
    });
    built(&lowered);
  }

  // One level past the default parser ceiling is refused at parse.
  let too_deep_field = format!(
    "{}1{}",
    "[".repeat(field_depth + 1),
    "]".repeat(field_depth + 1)
  );
  let refused_parse = analyzed_with(
    &format!("scalar Day input I {{ a: Day = {too_deep_field} }} type Query {{ f(i: I): Int }}"),
    &Options::new(),
  );
  assert!(!refused_parse.is_ok());

  // Under a raised nesting ceiling, lowering succeeds and `Lowered::schema` reports GraphQL's
  // default-ceiling parse failure at the GraphQLx default's source span.
  let deep_26 = format!("{}1{}", "[".repeat(26), "]".repeat(26));
  let raised_source = format!("scalar Day type Query {{ f(a: Day = {deep_26}): Int }}");
  let parser = Syntactic::with_limits(SyntacticLimits::with_max_nesting_depth(32));
  let root: Package<&str> = Package::new("app", Layout::Flat, Tier::Std)
    .with_files([SourceFile::new("schema.graphqlx", raised_source.as_str())]);
  let (raised_analysis, _) = analyze_with(&parser, &root, &[], &Limits::new(), &Options::new());
  assert!(
    raised_analysis.is_ok(),
    "{:?}",
    raised_analysis.diagnostics()
  );
  let raised_lowered = Lowering::new()
    .with_max_nesting_depth(32)
    .lower(&raised_analysis)
    .expect("raised nesting ceiling lowers");
  let schema_reports = raised_lowered
    .schema()
    .expect_err("GraphQL default parser ceiling refuses depth 26");
  is_refused(
    "deep schema error",
    &raised_source,
    &schema_reports,
    &deep_26,
    &[],
  );
}

// ---- GraphQL stays GraphQL, and idempotence -----------------------------------------------------

/// Whether `name` is one of GraphQL's five built-in scalars.
fn is_graphql_scalar(name: &str) -> bool {
  matches!(name, "Int" | "Float" | "String" | "Boolean" | "ID")
}

/// Renders `ty` as GraphQL type syntax using `schema` to name its base type.
fn spell_packed(schema: &Schema, ty: PackedType) -> String {
  /// Wrapper implementing `Display` via `PackedType::write`.
  struct Spelled<'s> {
    schema: &'s Schema,
    ty: PackedType,
  }
  impl core::fmt::Display for Spelled<'_> {
    fn fmt(&self, f: &mut core::fmt::Formatter<'_>) -> core::fmt::Result {
      self.ty.write(f, self.schema.name(self.ty.base()))
    }
  }
  format!("{}", Spelled { schema, ty })
}

/// Normalises a `Deprecation` to `None` when not deprecated and `Some(reason)` when deprecated.
fn deprecation_of<'s>(schema: &'s Schema, deprecation: Deprecation) -> Option<Option<&'s str>> {
  match deprecation {
    Deprecation::NotDeprecated => None,
    Deprecation::Deprecated(reason) => Some(schema.text(reason)),
  }
}

/// One step of the iterative reachability walk over a built GraphQL `Schema`.
struct ReachStep {
  id: TypeId,
  named: bool,
}

/// The set of non-built-in user types reachable from the roots of `schema`, matching GraphQLx
/// lowering reachability: an interface brings its implementing objects only when reached as a
/// named position type, not solely through `implements`.
fn reachable_types(schema: &Schema) -> BTreeSet<TypeId> {
  let mut visited: BTreeSet<TypeId> = BTreeSet::new();
  let mut named_interfaces: BTreeSet<TypeId> = BTreeSet::new();
  let mut stack: Vec<ReachStep> = Vec::new();
  for op in RootOperation::ALL {
    if let Some(root) = schema.root(op) {
      stack.push(ReachStep {
        id: root,
        named: true,
      });
    }
  }
  while let Some(ReachStep { id, named }) = stack.pop() {
    let def = schema.type_def(id);
    let name = schema.name(def.name());
    if name.starts_with("__") || is_graphql_scalar(name) {
      continue;
    }
    if named && def.kind() == TypeKind::Interface && named_interfaces.insert(id) {
      for object_id in schema.possible_object_ids(id) {
        stack.push(ReachStep {
          id: object_id,
          named: false,
        });
      }
    }
    if !visited.insert(id) {
      continue;
    }
    match def.kind() {
      TypeKind::Object | TypeKind::Interface => {
        for field in schema.fields_of(id) {
          if schema.name(field.name()).starts_with("__") {
            continue;
          }
          stack.push(ReachStep {
            id: field.ty().base_id(),
            named: true,
          });
          for arg in schema.inputs(field.args()) {
            stack.push(ReachStep {
              id: arg.ty().base_id(),
              named: true,
            });
          }
        }
        for &iface_id in schema.interfaces_of(id) {
          stack.push(ReachStep {
            id: iface_id,
            named: false,
          });
        }
      }
      TypeKind::Union => {
        for &member_id in schema.members_of(id) {
          stack.push(ReachStep {
            id: member_id,
            named: true,
          });
        }
      }
      TypeKind::InputObject => {
        for field in schema.input_fields_of(id) {
          stack.push(ReachStep {
            id: field.ty().base_id(),
            named: true,
          });
        }
      }
      TypeKind::Scalar | TypeKind::Enum => {}
    }
  }
  visited
}

/// Counts gathered while comparing two built GraphQL schemas.
#[derive(Debug, Default)]
struct SchemaDiffStats {
  /// Reachable user types compared across both schemas.
  types_compared: usize,
  /// Defaults coerced and compared across both schemas.
  defaults_compared: usize,
}

/// One side of an input-value comparison between two built GraphQL schemas.
struct InputSide<'a> {
  schema: &'a Schema,
  def: &'a InputValueDef,
  meta: &'a InputValueMeta,
  default: Option<DefaultValue<'a>>,
}

/// Compares one input value (argument or input field) across `original` and `lowered`.
fn compare_input_value(
  label: &str,
  owner: &str,
  original: InputSide<'_>,
  lowered: InputSide<'_>,
  stats: &mut SchemaDiffStats,
) {
  let orig_name = original.schema.name(original.def.name());
  let low_name = lowered.schema.name(lowered.def.name());
  assert_eq!(orig_name, low_name, "{label}: {owner} input name/order");
  assert_eq!(
    spell_packed(original.schema, original.def.ty()),
    spell_packed(lowered.schema, lowered.def.ty()),
    "{label}: {owner}.{orig_name} type"
  );
  assert_eq!(
    original.schema.text(original.meta.description()),
    lowered.schema.text(lowered.meta.description()),
    "{label}: {owner}.{orig_name} description"
  );
  assert_eq!(
    deprecation_of(original.schema, original.meta.deprecation()),
    deprecation_of(lowered.schema, lowered.meta.deprecation()),
    "{label}: {owner}.{orig_name} deprecation"
  );
  let orig_coerced = original
    .default
    .map(|dv: DefaultValue<'_>| given(original.schema, original.def.ty(), dv));
  let low_coerced = lowered
    .default
    .map(|dv: DefaultValue<'_>| given(lowered.schema, lowered.def.ty(), dv));
  match (&orig_coerced, &low_coerced) {
    (None, None) => {}
    (Some(left), Some(right)) => {
      assert!(
        trees_equal(left, right),
        "{label}: {owner}.{orig_name} default mismatch: original {left} != lowered {right}"
      );
      stats.defaults_compared += 1;
    }
    _ => panic!(
      "{label}: {owner}.{orig_name} default presence mismatch: original {orig_coerced:?} != \
       lowered {low_coerced:?}"
    ),
  }
}

/// Compares `original` and `lowered` over every type reachable from a root: schema description,
/// root operations, type names and order, kinds, `@oneOf`, descriptions, `@specifiedBy`,
/// deprecations, member order, types, and coerced defaults.
fn compare_schemas(label: &str, original: &Schema, lowered: &Schema, stats: &mut SchemaDiffStats) {
  assert_eq!(
    original.description(),
    lowered.description(),
    "{label}: schema description"
  );
  for op in RootOperation::ALL {
    let orig_root = original
      .root(op)
      .map(|id: TypeId| original.name(original.type_def(id).name()));
    let low_root = lowered
      .root(op)
      .map(|id: TypeId| lowered.name(lowered.type_def(id).name()));
    assert_eq!(orig_root, low_root, "{label}: root {op}");
  }

  let reached = reachable_types(original);
  let orig_names: Vec<&str> = original
    .types()
    .iter()
    .enumerate()
    .filter_map(|(index, def): (usize, &TypeDef)| {
      let id = TypeId::new(u32::try_from(index).expect("type index fits u32"));
      reached.contains(&id).then(|| original.name(def.name()))
    })
    .collect();
  let low_names: Vec<&str> = lowered
    .types()
    .iter()
    .filter_map(|def: &TypeDef| {
      let name = lowered.name(def.name());
      (!name.starts_with("__") && !is_graphql_scalar(name)).then_some(name)
    })
    .collect();
  assert_eq!(orig_names, low_names, "{label}: reachable types and order");

  for name in orig_names {
    stats.types_compared += 1;
    let (orig_id, orig_def) = original
      .type_by_name(name.as_bytes())
      .unwrap_or_else(|| panic!("{label}: original missing `{name}`"));
    let (low_id, low_def) = lowered
      .type_by_name(name.as_bytes())
      .unwrap_or_else(|| panic!("{label}: lowered missing `{name}`"));
    assert_eq!(orig_def.kind(), low_def.kind(), "{label}: {name} kind");
    assert_eq!(
      orig_def.is_one_of(),
      low_def.is_one_of(),
      "{label}: {name} @oneOf"
    );
    assert_eq!(
      original.text(original.type_meta(orig_id).description()),
      lowered.text(lowered.type_meta(low_id).description()),
      "{label}: {name} description"
    );
    assert_eq!(
      original.specified_by_url(orig_id),
      lowered.specified_by_url(low_id),
      "{label}: {name} @specifiedBy"
    );

    match orig_def.kind() {
      TypeKind::Object | TypeKind::Interface => {
        let orig_ifaces: Vec<&str> = original
          .interfaces_in_order(orig_id)
          .map(|iface: TypeId| original.name(original.type_def(iface).name()))
          .collect();
        let low_ifaces: Vec<&str> = lowered
          .interfaces_in_order(low_id)
          .map(|iface: TypeId| lowered.name(lowered.type_def(iface).name()))
          .collect();
        assert_eq!(orig_ifaces, low_ifaces, "{label}: {name} implements");

        let orig_fields: Vec<(&FieldDef, &FieldMeta)> = original
          .fields_in_order(orig_id)
          .filter(|&(field, _): &(&FieldDef, &FieldMeta)| {
            !original.name(field.name()).starts_with("__")
          })
          .collect();
        let low_fields: Vec<(&FieldDef, &FieldMeta)> = lowered
          .fields_in_order(low_id)
          .filter(|&(field, _): &(&FieldDef, &FieldMeta)| {
            !lowered.name(field.name()).starts_with("__")
          })
          .collect();
        assert_eq!(
          orig_fields.len(),
          low_fields.len(),
          "{label}: {name} field count"
        );
        for ((of, om), (lf, lm)) in orig_fields.into_iter().zip(low_fields.into_iter()) {
          let fname = original.name(of.name());
          assert_eq!(
            fname,
            lowered.name(lf.name()),
            "{label}: {name} field order"
          );
          assert_eq!(
            spell_packed(original, of.ty()),
            spell_packed(lowered, lf.ty()),
            "{label}: {name}.{fname} type"
          );
          assert_eq!(
            original.text(om.description()),
            lowered.text(lm.description()),
            "{label}: {name}.{fname} description"
          );
          assert_eq!(
            deprecation_of(original, om.deprecation()),
            deprecation_of(lowered, lm.deprecation()),
            "{label}: {name}.{fname} deprecation"
          );
          let orig_arg_order = original.input_order(of.args());
          let low_arg_order = lowered.input_order(lf.args());
          assert_eq!(
            orig_arg_order.len(),
            low_arg_order.len(),
            "{label}: {name}.{fname} arg count"
          );
          let orig_args = original.inputs(of.args());
          let orig_arg_meta = original.input_meta(of.args());
          let low_args = lowered.inputs(lf.args());
          let low_arg_meta = lowered.input_meta(lf.args());
          let owner = format!("{name}.{fname}");
          for (&orig_at, &low_at) in orig_arg_order.iter().zip(low_arg_order.iter()) {
            let oa = orig_at as usize;
            let la = low_at as usize;
            compare_input_value(
              label,
              &owner,
              InputSide {
                schema: original,
                def: &orig_args[oa],
                meta: &orig_arg_meta[oa],
                default: original.input_default(of.args(), oa),
              },
              InputSide {
                schema: lowered,
                def: &low_args[la],
                meta: &low_arg_meta[la],
                default: lowered.input_default(lf.args(), la),
              },
              stats,
            );
          }
        }
      }
      TypeKind::InputObject => {
        let orig_order = original.input_field_order_of(orig_id);
        let low_order = lowered.input_field_order_of(low_id);
        assert_eq!(
          orig_order.len(),
          low_order.len(),
          "{label}: {name} input field count"
        );
        let orig_fields = original.input_fields_of(orig_id);
        let orig_meta = original.input_field_meta_of(orig_id);
        let low_fields = lowered.input_fields_of(low_id);
        let low_meta = lowered.input_field_meta_of(low_id);
        for (&orig_at, &low_at) in orig_order.iter().zip(low_order.iter()) {
          let oa = orig_at as usize;
          let la = low_at as usize;
          compare_input_value(
            label,
            name,
            InputSide {
              schema: original,
              def: &orig_fields[oa],
              meta: &orig_meta[oa],
              default: original.input_field_default(orig_id, oa),
            },
            InputSide {
              schema: lowered,
              def: &low_fields[la],
              meta: &low_meta[la],
              default: lowered.input_field_default(low_id, la),
            },
            stats,
          );
        }
      }
      TypeKind::Union => {
        let orig_members: Vec<&str> = original
          .members_of(orig_id)
          .iter()
          .map(|&member: &TypeId| original.name(original.type_def(member).name()))
          .collect();
        let low_members: Vec<&str> = lowered
          .members_of(low_id)
          .iter()
          .map(|&member: &TypeId| lowered.name(lowered.type_def(member).name()))
          .collect();
        assert_eq!(orig_members, low_members, "{label}: {name} union members");
      }
      TypeKind::Enum => {
        let orig_vals: Vec<(Sym, &EnumValueMeta)> =
          original.enum_values_in_order(orig_id).collect();
        let low_vals: Vec<(Sym, &EnumValueMeta)> = lowered.enum_values_in_order(low_id).collect();
        assert_eq!(
          orig_vals.len(),
          low_vals.len(),
          "{label}: {name} enum value count"
        );
        for ((osym, om), (lsym, lm)) in orig_vals.into_iter().zip(low_vals.into_iter()) {
          let vname = original.name(osym);
          assert_eq!(
            vname,
            lowered.name(lsym),
            "{label}: {name} enum value order"
          );
          assert_eq!(
            original.text(om.description()),
            lowered.text(lm.description()),
            "{label}: {name}.{vname} description"
          );
          assert_eq!(
            deprecation_of(original, om.deprecation()),
            deprecation_of(lowered, lm.deprecation()),
            "{label}: {name}.{vname} deprecation"
          );
        }
      }
      TypeKind::Scalar => {}
    }
  }
}

/// Parses `sdl` as a GraphQL type-system document.
fn parse_graphql(sdl: &str) -> Result<TypeSystemDocument<&str>, GraphqlErrors<&str>> {
  Parser::with_parser::<
    GraphqlLexer<'_, str>,
    TypeSystemDocument<&str>,
    GraphqlErrors<&str>,
    _,
    GraphQL,
  >(type_system_document)
  .parse_str(sdl)
}

/// Lowers `sdl` as GraphQLx once, verifies schema equivalence with GraphQL's own builder when
/// `original` is given, and lowers the lowered text a second time asserting byte-for-byte
/// idempotence.
fn check_graphql_roundtrip(label: &str, sdl: &str, original: &Schema, stats: &mut SchemaDiffStats) {
  let analysis = analyzed_with(sdl, &Options::new());
  assert!(
    analysis.is_ok(),
    "{label}: GraphQLx refused a valid GraphQL schema: {:?}",
    analysis.diagnostics()
  );
  let lowered = Lowering::new()
    .lower(&analysis)
    .unwrap_or_else(|refused: Diagnostics| panic!("{label}: lowering refused: {refused:?}"));
  let lowered_schema = built(&lowered);
  compare_schemas(label, original, &lowered_schema, stats);

  let second_analysis = analyzed_with(lowered.sdl(), &Options::new());
  assert!(
    second_analysis.is_ok(),
    "{label}: lowered SDL did not re-analyze as GraphQLx: {:?}\n{}",
    second_analysis.diagnostics(),
    lowered.sdl()
  );
  let second_lowered = Lowering::new()
    .lower(&second_analysis)
    .unwrap_or_else(|refused: Diagnostics| panic!("{label}: second lowering refused: {refused:?}"));
  assert_eq!(
    second_lowered.sdl(),
    lowered.sdl(),
    "{label}: lowering is not idempotent"
  );
}

/// One synthetic GraphQL schema checked for lowering equivalence and idempotence.
struct GraphqlCase {
  label: &'static str,
  sdl: &'static str,
}

/// Plain GraphQL schemas covering every schema construct stay equivalent after lowering and lower
/// idempotently on a second pass.
#[test]
fn graphql_stays_graphql_on_synthetic_schemas() {
  let schemas: &[GraphqlCase] = &[
    GraphqlCase {
      label: "full-constructs",
      sdl: r#"
"""
Schema description with multiple lines.

  Indented line kept intact.
"""
schema {
  query: RootQuery
  mutation: RootMutation
  subscription: RootSubscription
}

"Custom scalar with specifiedBy."
scalar Raw @specifiedBy(url: "https://example.com/raw")

interface Node {
  "Primary identifier."
  id: ID!
}

interface OnlyDeclared {
  tag: String!
}

type UnreachedImpl implements OnlyDeclared {
  tag: String!
}

type UnreachedType {
  x: Int
}

interface Named implements Node {
  id: ID!
  name: String!
}

""
type Item implements Named & Node & OnlyDeclared {
  id: ID!
  name: String!
  tag: String!
  old: Int @deprecated
  older: Int @deprecated(reason: "No longer supported")
  emptyReason: Int @deprecated(reason: "")
  custom: Int @deprecated(reason: "use `name`")
}

type Extra implements Node {
  id: ID!
  note: String
}

union Hit = Extra | Item

enum Order {
  "Ascending."
  ASC
  DESC @deprecated(reason: "use ASC")
  LEGACY @deprecated
}

input Filter {
  limit: Int = 10
  scale: Float = 5
  negZero: Float = -0.0
  tags: [String!] = "one"
  deep: [[Int]] = 7
  idNum: ID = 42
  idStr: ID = "42"
  order: Order = ASC
  raw: Raw = { a: [1, LATEST], b: 1.50, c: 1e05 }
  deprecatedField: String = "x" @deprecated(reason: "removed")
}

input Choice @oneOf {
  byId: ID
  byName: String
}

input Wrapper {
  filter: Filter = { limit: 20 }
  choice: Choice = { byId: "9" }
}

type RootQuery {
  node(id: ID!): Node
  hits(
    "Filter options."
    wrapper: Wrapper = {}
    choice: Choice = { byName: "tea" }
    unusedArg: Int = null @deprecated(reason: "unused")
  ): [Hit!]!
  item: Item
}

type RootMutation {
  ping(text: String = """
    line one
    line two
  """): Boolean!
}

type RootSubscription {
  updated: Item!
}
"#,
    },
    GraphqlCase {
      label: "non-root-mutation-and-extensions",
      sdl: r#"
schema {
  query: Query
}

type Mutation {
  x: Int
}

interface Tagged {
  tag: String!
}

extend interface Tagged {
  weight: Int
}

type Base implements Tagged {
  tag: String!
  weight: Int
  first: Int
}

extend type Base {
  second(a: Int = 1, b: Float = 2): String
}

type Alt {
  id: ID!
}

union Entry = Base

extend union Entry = Alt

enum Status {
  OPEN
}

extend enum Status {
  CLOSED @deprecated(reason: "done")
}

input Opts {
  a: Int = 1
}

extend input Opts {
  b: String = "two"
}

type Query {
  m: Mutation
  base: Base
  entry: Entry
  tagged: Tagged
  status(opts: Opts = {}): Status
}
"#,
    },
  ];

  let mut stats = SchemaDiffStats::default();
  for case in schemas {
    let doc = parse_graphql(case.sdl)
      .unwrap_or_else(|errors: GraphqlErrors<&str>| panic!("{}: {errors:?}", case.label));
    let original = Schema::build(&doc)
      .unwrap_or_else(|errors: SchemaErrors| panic!("{}: {errors:?}", case.label));
    check_graphql_roundtrip(case.label, case.sdl, &original, &mut stats);
  }
  println!("synthetic GraphQL roundtrip: {stats:?}");
  assert!(stats.types_compared >= 15, "{stats:?}");
  assert!(stats.defaults_compared >= 15, "{stats:?}");
}

/// Lowering a GraphQLx schema and lowering the resulting GraphQL text a second time produces
/// byte-for-byte identical SDL.
#[test]
fn lowering_graphqlx_is_idempotent() {
  let check = |label: &str, first_sdl: &str| {
    let second_analysis = analyzed(first_sdl);
    let second_lowered =
      Lowering::new()
        .lower(&second_analysis)
        .unwrap_or_else(|refused: Diagnostics| {
          panic!("{label}: second lowering refused: {refused:?}")
        });
    assert_eq!(
      second_lowered.sdl(),
      first_sdl,
      "{label}: lowering is not idempotent"
    );
  };

  let market = analyzed(MARKET);
  let market_lowered = lower(&market, &["Product.cost"]).expect("market lowers");
  check("market", market_lowered.sdl());

  let example = analyzed(INPUTS_EXAMPLE);
  let example_lowered = lower(&example, &[]).expect("inputs example lowers");
  check("inputs-example", example_lowered.sdl());

  for kind in KINDS {
    if kind.is.is_none() {
      continue;
    }
    let source = schema_of(kind);
    let analysis = analyzed(&source);
    let lowered = lower(&analysis, &[]).expect(&source);
    check(
      &format!("row {}, `{}`", kind.row, kind.default),
      lowered.sdl(),
    );
  }
  for open in &opens() {
    for At { argument, text } in &open.at {
      if text.is_none() {
        continue;
      }
      let source = format!(
        "{} {} type Query {{ f(r: R<{argument}>): Int }}",
        open.with,
        definition_of(open)
      );
      let analysis = analyzed(&source);
      let lowered = lower(&analysis, &[]).expect(&source);
      check(
        &format!("open row {}, `{}` at `{argument}`", open.row, open.default),
        lowered.sdl(),
      );
    }
  }
}

/// Corpora sweeps for the executor-against-model oracle and the GraphQL roundtrip oracle.
#[cfg(feature = "std")]
mod corpora {
  use std::path::{Path, PathBuf};

  use smear::{
    analysis::graphqlx::{Def, Origin, RootOperation as GraphqlxRootOperation},
    validator::schema::{SchemaError, SchemaErrorKind},
  };

  use super::*;

  /// Every file in `directories` under `tests/`, sorted by path.
  fn files_in(directories: &[&[&str]]) -> Vec<PathBuf> {
    let tests = Path::new(env!("CARGO_MANIFEST_DIR")).join("tests");
    let mut paths: Vec<PathBuf> = Vec::new();
    for parts in directories {
      let mut dir = tests.clone();
      for part in *parts {
        dir = dir.join(part);
      }
      for entry in std::fs::read_dir(&dir).expect("a corpus directory") {
        let path = entry.expect("an entry of a corpus").path();
        if path.is_file() {
          paths.push(path);
        }
      }
    }
    paths.sort();
    paths
  }

  /// An analysis of `text`, and of `roots` as a second file when there is one.
  fn analyze_bytes(text: &[u8], roots: Option<&str>) -> Analysis {
    let mut files = vec![SourceFile::new("schema.graphqlx", text)];
    files.extend(roots.map(|roots: &str| SourceFile::new("zz_roots.graphqlx", roots.as_bytes())));
    let root: Package<&[u8]> = Package::new("app", Layout::Flat, Tier::Std).with_files(files);
    analyze(&root, &[], &Limits::new(), &Options::new())
  }

  /// A GraphQLx file that gives `model` a root referencing every non-generic user type.
  fn graphqlx_roots(model: &Model) -> String {
    let mut fields = String::from("ok: Int\n");
    for id in model.defs() {
      let def: Def<'_> = model.def(id);
      if def.origin() != Origin::User
        || def.type_params().next().is_some()
        || def.is_marker()
        || def.name().starts_with("__")
      {
        continue;
      }
      let path = model.canonical_name(id).to_string();
      let path = path.replacen("^::app::", "~::", 1);
      let at = id.get();
      match def.kind() {
        DefKind::Object | DefKind::Interface | DefKind::Union | DefKind::Enum | DefKind::Scalar => {
          fields.push_str(&format!("f{at}: {path}\n"));
        }
        DefKind::InputObject => fields.push_str(&format!("f{at}(x: {path}): Int\n")),
        _ => {}
      }
    }
    format!("schema {{ query: ZzQuery }}\ntype ZzQuery {{\n{fields}}}\n")
  }

  /// A plain GraphQL root referencing every user type of `model`, or `None` when the document
  /// already defines a schema description, another root operation, or `ZzQuery`.
  fn graphql_roots(model: &Model) -> Option<String> {
    let schema = model.schema();
    if schema.description().is_some()
      || schema.root(GraphqlxRootOperation::Mutation).is_some()
      || schema.root(GraphqlxRootOperation::Subscription).is_some()
    {
      return None;
    }
    let mut fields = String::from("ok: Int\n");
    for id in model.defs() {
      let def: Def<'_> = model.def(id);
      if def.origin() != Origin::User || def.name().starts_with("__") {
        continue;
      }
      if def.name() == "ZzQuery" {
        return None;
      }
      let name = def.name();
      let at = id.get();
      match def.kind() {
        DefKind::Object | DefKind::Interface | DefKind::Union | DefKind::Enum | DefKind::Scalar => {
          fields.push_str(&format!("f{at}: {name}\n"));
        }
        DefKind::InputObject => fields.push_str(&format!("f{at}(x: {name}): Int\n")),
        _ => {}
      }
    }
    Some(format!(
      "schema {{\n  query: ZzQuery\n}}\ntype ZzQuery {{\n{fields}}}\n"
    ))
  }

  /// Compares every lowered default against the model's filled value across every ok file of the
  /// GraphQLx corpus and the GraphQL schema fixtures, printing the counts and holding skipped
  /// counts to tight ceilings.
  #[test]
  fn an_executor_has_the_value_of_the_model_over_the_corpora() {
    let mut met = Met::default();
    let mut lowered_files: usize = 0;
    let mut skipped_not_ok: usize = 0;
    for path in files_in(&[&["corpusx"], &["fixtures", "schemas"]]) {
      let text = std::fs::read(&path).expect("a corpus file");
      let mut analysis = analyze_bytes(&text, None);
      if !analysis.is_ok() {
        let roots = graphqlx_roots(analysis.model());
        analysis = analyze_bytes(&text, Some(&roots));
      }
      if !analysis.is_ok() {
        skipped_not_ok += 1;
        continue;
      }
      let lowered = Lowering::new()
        .lower(&analysis)
        .unwrap_or_else(|refused: Diagnostics| panic!("{}: {refused:?}", path.display()));
      let schema = built(&lowered);
      hold_defaults(&analysis, &lowered, &schema, &|_: MemberId| false, &mut met);
      lowered_files += 1;
    }
    println!(
      "corpora executor-vs-model: {lowered_files} files lowered, {skipped_not_ok} not-ok skipped, \
       {met:?}"
    );
    assert!(lowered_files >= 20, "{lowered_files} files lowered");
    assert!(met.compared >= 500, "{met:?}");
    assert!(met.checked_absent >= 1000, "{met:?}");
    assert_eq!(met.skipped_open, 0, "{met:?}");
    assert!(met.skipped_custom_scalar <= 1, "{met:?}");
    assert_eq!(met.skipped_open_union_member, 0, "{met:?}");
    assert_eq!(met.skipped_omitted_fields, 0, "{met:?}");
    assert_eq!(met.skipped_omitted_input_members, 0, "{met:?}");
    assert_eq!(met.skipped_omitted_output_fields, 0, "{met:?}");
    for kind in ["null", "bool", "int", "string", "enum", "list", "object"] {
      assert!(met.kinds.contains_key(kind), "corpora met no {kind}");
    }
  }

  /// Lowers every valid GraphQL schema fixture as GraphQLx, compares the built GraphQL schemas
  /// over all reachable types, and asserts that lowering the lowered SDL again produces identical
  /// text.
  #[test]
  fn graphql_stays_graphql_across_schema_fixtures() {
    let mut stats = SchemaDiffStats::default();
    let mut whole_files: Vec<String> = Vec::new();
    let mut rooted_files: Vec<String> = Vec::new();
    let mut skipped_not_schema: usize = 0;

    for path in files_in(&[&["fixtures", "schemas"]]) {
      let name = path
        .file_name()
        .map(|name: &std::ffi::OsStr| name.to_string_lossy().into_owned())
        .expect("a fixture has a name");
      let bytes = std::fs::read(&path).expect("a fixture file");
      let Ok(sdl) = String::from_utf8(bytes) else {
        skipped_not_schema += 1;
        continue;
      };
      let Ok(document) = parse_graphql(&sdl) else {
        skipped_not_schema += 1;
        continue;
      };
      match Schema::build(&document) {
        Ok(original) => {
          check_graphql_roundtrip(&name, &sdl, &original, &mut stats);
          whole_files.push(name);
        }
        Err(errors)
          if !errors.errors().is_empty()
            && errors.errors().iter().all(|error: &SchemaError| {
              error.kind() == SchemaErrorKind::MissingQueryRootOperationType
            }) =>
        {
          let probe = analyze_bytes(sdl.as_bytes(), None);
          let Some(roots) = graphql_roots(probe.model()) else {
            skipped_not_schema += 1;
            continue;
          };
          let augmented = format!("{sdl}\n{roots}");
          let Ok(aug_doc) = parse_graphql(&augmented) else {
            skipped_not_schema += 1;
            continue;
          };
          let Ok(original) = Schema::build(&aug_doc) else {
            skipped_not_schema += 1;
            continue;
          };
          check_graphql_roundtrip(&name, &augmented, &original, &mut stats);
          rooted_files.push(name);
        }
        Err(_) => {
          skipped_not_schema += 1;
        }
      }
    }

    println!(
      "GraphQL stays GraphQL: {} whole schemas, {} rooted partial schemas, {skipped_not_schema} \
       non-schema fixtures skipped, {stats:?}",
      whole_files.len(),
      rooted_files.len()
    );
    for expected in [
      "apollo-studio.graphql",
      "countries.graphql",
      "github_schema.graphql",
      "gitlab_schema.graphql",
      "introspection_agreement.graphql",
      "mStable-subgraphs-monorepo_thegraph.graphql",
      "pokemon.graphql",
      "rickandmorty.graphql",
      "supergraph.graphql",
    ] {
      assert!(
        whole_files.iter().any(|file: &String| file == expected),
        "whole schema `{expected}` was not checked: {whole_files:?}"
      );
    }
    for expected in ["enum.graphql", "input_type.graphql"] {
      assert!(
        rooted_files.iter().any(|file: &String| file == expected),
        "rooted schema `{expected}` was not checked: {rooted_files:?}"
      );
    }
    assert!(stats.types_compared >= 1000, "{stats:?}");
    assert!(stats.defaults_compared >= 500, "{stats:?}");
  }
}

/// An input-object constant coerced for one generic instantiation and read at another writes out
/// every filled entry so GraphQL does not substitute the destination instantiation's own field
/// defaults, while the same constant read at its coerced instantiation stays compact.
#[test]
fn converted_input_object_constant_writes_filled_entries() {
  let source = "\
input Cell<T = f32> {
  x: T = 16777217.0
  tag: Int
}
input Outer<T = f32> {
  inner: Cell<T> = { tag: 1 }
}
const SEED: Cell<f32> = { tag: 1 }
const WIDENED: Cell<f64> = SEED
const OUT: Outer<f32> = {}
type Query {
  converted(p: Cell<f64> = SEED): Int
  same(p: Cell<f32> = SEED): Int
  transitive(p: Cell<f64> = WIDENED): Int
  nested(o: Outer<f64> = OUT): Int
}
";
  let analysis = analyzed(source);
  let lowered = Lowering::new().lower(&analysis).expect("lowering succeeds");
  let sdl = lowered.sdl();
  let field_line = |prefix: &str| -> &str {
    sdl
      .lines()
      .map(str::trim)
      .find(|line: &&str| line.starts_with(prefix))
      .unwrap_or_else(|| panic!("missing `{prefix}` in:\n{sdl}"))
  };

  // Converted uses write out the filled `x` rounded at `f32` (`16777216.0`), while the
  // same-instantiation use omits `x` so GraphQL fills the `f32` instantiation's `x`.
  assert!(
    field_line("converted(p:").ends_with("= {x: 16777216.0, tag: 1}): Int"),
    "{sdl}"
  );
  assert!(field_line("same(p:").ends_with("= {tag: 1}): Int"), "{sdl}");
  assert!(
    field_line("transitive(p:").ends_with("= {x: 16777216.0, tag: 1}): Int"),
    "{sdl}"
  );
  assert!(
    field_line("nested(o:").ends_with("= {inner: {x: 16777216.0, tag: 1}}): Int"),
    "{sdl}"
  );

  // Executor defaults match the model across every closed argument default.
  let schema = built(&lowered);
  let mut met = Met::default();
  hold_defaults(&analysis, &lowered, &schema, &|_: MemberId| false, &mut met);
  assert_eq!(met.compared, 4, "{met:?}");
  assert!(met.skipped_open >= 2, "{met:?}");

  // A filled field left out by `Lowering::without` is skipped on a converted object rather than
  // emitting a reference to a removed field.
  let left_out_source = "\
input Cell<T = f32> {
  x: T = 16777217.0
  hidden: Int = 9
  tag: Int
}
const SEED: Cell<f32> = { tag: 1 }
type Query {
  converted(p: Cell<f64> = SEED): Int
}
";
  let left_out_analysis = analyzed(left_out_source);
  let left_out_lowered =
    lower(&left_out_analysis, &["Cell.hidden"]).expect("omitted filled field lowers cleanly");
  let left_out_sdl = left_out_lowered.sdl();
  let left_out_line = left_out_sdl
    .lines()
    .map(str::trim)
    .find(|line: &&str| line.starts_with("converted(p:"))
    .unwrap_or_else(|| panic!("missing `converted(p:` in:\n{left_out_sdl}"));
  assert!(
    left_out_line.ends_with("= {x: 16777216.0, tag: 1}): Int"),
    "{left_out_sdl}"
  );
  let left_out_model = left_out_analysis.model();
  let mut left_out_met = Met::default();
  hold_defaults(
    &left_out_analysis,
    &left_out_lowered,
    &built(&left_out_lowered),
    &|id: MemberId| left_out_model.member(id).name() == "hidden",
    &mut left_out_met,
  );
  assert_eq!(left_out_met.compared, 1, "{left_out_met:?}");
}
