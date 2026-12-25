//! The workloads the perf lane reads — peak allocation, wall clock and instruction counts — and
//! the two sizes each of them declares.
//!
//! # Why two sizes, and why the ratio is the number that matters
//!
//! A single peak-bytes reading catches a regression that is *already large*. It cannot catch a
//! complexity change until the constant has grown past a threshold somebody picked, and by then
//! the shape has been in the tree for however long that took.
//!
//! So every workload here is a function of a size `n`, declares `lo` and `hi = 2 * lo`, and is
//! reported at both. `hi / lo` is then an empirical exponent base: **~2 is linear, ~4 is
//! quadratic**, and a workload that moves from one to the other has changed its law whatever the
//! absolute figure says. That reading is what settled every allocation investigation this
//! repository ran: `flatten`'s possible-set table was proved quadratic by 3.97 / 3.99 / 3.93 per
//! doubling and proved repaired by 1.98 / 2.07, at a point where the absolute number at the small
//! size looked unremarkable in both.
//!
//! The two readings are therefore not redundant. The absolute catches a **constant-factor**
//! regression — an `owner_path(…)` put back on a path that runs per item — with the ratio
//! unmoved. The ratio catches a **complexity** regression with the absolute still small. Neither
//! subsumes the other, and the gate fails on either.
//!
//! # What these measure that `benches/` did not
//!
//! The six criterion benches in this package are *parser* benches. Every allocation defect this
//! repository has found lives in [`Schema::build`] or in the rule engine behind it — the refused
//! `compute_closures` population, the field-coverage name rendering, the
//! `MissingInterfaceField` family, `flatten`'s possible-set table — and **not one of them is on a
//! path any of those six enters**. A gate built over the existing suite would have caught none of
//! them, which is the whole reason this corpus exists rather than a comparator over
//! `criterion`'s output.
//!
//! So the schema and validate families below are the subject and the parse family is the control,
//! in the sense `ci/perf/compare.py` reads them: `parse_type_system` and `schema_real` prepare the
//! *same* fixtures and differ only in whether [`Schema::build`] is inside the measured region, so
//! a delta on both is a parser or lexer change and a delta on one is the builder's.
//!
//! The lex and graphqlx families are subjects with no control. A lex row is one dialect's
//! syntactic lexer and nothing else. The graphqlx rows are GraphQLx's syntactic parser over the
//! parse family's fixtures, one row for each of its two roots, kept out of that family so that a
//! change to the dialect cannot move the control.
//!
//! The analyze family is a subject too: the GraphQLx analyzer, from the text of a package to its
//! model and its diagnostics. It reads text, so its parse is inside the region, and
//! `parse_graphqlx_type_system` is what it is read against: that row is the parser alone, over six
//! of the eight schemas `analyze_graphql` reads and two like the others. A change to the parser
//! moves both, and one to the analyzer moves the analyze rows alone.
//!
//! The execute family is not in [`WORKLOADS`]. Its rows run draft §6 execution through
//! `smear::proto`, over a `&str` and over a `bytes::Bytes` source, which needs the `proto` and
//! `bytes_1` features. Only `wall_clock` requires them and reads the rows: they are in
//! `execute.rs`, beside this file, which `wall_clock.rs` declares and `peak_alloc.rs` does not.
//!
//! # Where the ceilings come in
//!
//! Two of the schema workloads are deliberately sized **past** a budget the builder enforces —
//! `MAX_INTERFACE_IMPLEMENTATION_MISMATCHES` and `MAX_MISSING_TRANSITIVE_INTERFACES`, both
//! 16 384. Their SDL is `Θ(n)` and the diagnostics they *owe* are `Θ(n²)`, so with the ceiling in
//! place the reported list is flat and the peak tracks the document: **ratio ~2**. Without it the
//! peak tracks the product: **ratio ~4**. Deleting or widening either ceiling is therefore not a
//! subtle regression here — it is a workload changing law, which is exactly the reading this file
//! is built to produce.
//!
//! # The measured region
//!
//! Every workload builds its inputs, then calls `region` with a closure holding the subject and
//! nothing else. For a schema or a validate row, parsing is outside — that is the methodology
//! `MAX_INTERFACE_IMPLEMENTATION_MISMATCHES`'s own table was taken under ("with the document parsed
//! before the instrument is armed"), and it is what makes a schema row a reading about the builder
//! rather than about the parser in front of it. The closure must be re-runnable, because the wall clock and the count mode call it many
//! times.
//!
//! [`Schema::build`]: smear::validator::Schema::build

#![allow(dead_code)]

use std::{fmt::Write as _, hint::black_box};

use smear::{
  analysis::graphqlx::{Analysis, Layout, Limits, Options, Package, SourceFile, Tier, analyze},
  lexer::{
    graphql::syntactic as graphql_lexer,
    graphqlx::syntactic as graphqlx_lexer,
    tokora::{
      FatalContext, InputRef, Parse as _, Parser, lexer::Lexer as _, utils::IntoComponents as _,
    },
  },
  parser::{
    graphql::{
      self, Parsed, Rejected,
      ast::{ExecutableDocument, TypeSystemDocument},
    },
    graphqlx::{
      self, GraphQLx,
      ast::{
        ExecutableDocument as GraphqlxExecutableDocument,
        TypeSystemDocument as GraphqlxTypeSystemDocument,
      },
      error::GraphqlxErrors,
      syntactic::{GraphqlxLexer, executable_document as graphqlx_executable_document},
    },
  },
  validator::{Budget, Collect, Diagnostic, Schema, Scratch, validate_executable},
};

/// A closure the instrument wraps: it is handed the subject and decides what to read around it.
///
/// The peak-bytes instrument arms its counter and runs it once; the wall-clock instrument runs it
/// many times and keeps the fastest. Neither knows what is inside, and the workload does not know
/// which is calling.
pub type Region<'a> = dyn FnMut(&mut dyn FnMut()) + 'a;

/// What a delta in this workload can be attributed to, and what it rules out.
#[derive(Clone, Copy, PartialEq, Eq)]
pub enum Family {
  /// Inside the region: `Schema::build`. Outside: the parse.
  Schema,
  /// Inside the region: `validate_executable`. Outside: the parse and the schema build.
  Validate,
  /// Inside the region: the parser alone. This is the control — see the module header.
  Parse,
  /// Inside the region: one dialect's syntactic lexer alone, every item it answers written into a
  /// `Vec` reserved for exactly that many. Outside: the run that counts them.
  Lex,
  /// Inside the region: GraphQLx's syntactic parser, with its lexer under it. Not a control.
  Graphqlx,
  /// Inside the region: one `analyze` for each input, which parses the package's text, and the
  /// analyzer's own built-in library's, before it resolves either. Outside: building the inputs,
  /// and one run of each that asserts it finds no error. `parse_graphqlx_type_system`, the parser
  /// alone, is what tells a parser change from an analyzer change here.
  Analyze,
  /// Inside the region: one operation, or one stream of source events, through an executor built
  /// once and started again on every iteration. Outside: the schema build, the parse and the
  /// validation. `wall_clock` alone reads these rows; see `execute.rs`.
  Execute,
}

impl Family {
  pub fn as_str(self) -> &'static str {
    match self {
      Self::Schema => "schema",
      Self::Validate => "validate",
      Self::Parse => "parse",
      Self::Lex => "lex",
      Self::Graphqlx => "graphqlx",
      Self::Analyze => "analyze",
      Self::Execute => "execute",
    }
  }
}

pub struct Workload {
  pub name: &'static str,
  pub family: Family,
  /// The small size. Reported on its own and as the denominator of the ratio.
  pub lo: usize,
  /// The large size. **Always `2 * lo`** — the ratio is read as "per doubling" and stops meaning
  /// that the moment the two stop being a doubling.
  pub hi: usize,
  pub run: fn(usize, &mut Region<'_>),
}

pub const WORKLOADS: &[Workload] = &[
  Workload {
    name: "schema_valid",
    family: Family::Schema,
    lo: 256,
    hi: 512,
    run: schema_valid,
  },
  Workload {
    name: "schema_iface_mismatch",
    family: Family::Schema,
    lo: 192,
    hi: 384,
    run: schema_iface_mismatch,
  },
  Workload {
    name: "schema_transitive",
    family: Family::Schema,
    lo: 160,
    hi: 320,
    run: schema_transitive,
  },
  Workload {
    name: "schema_real",
    family: Family::Schema,
    lo: 4,
    hi: 8,
    run: schema_real,
  },
  Workload {
    name: "validate_abstract",
    family: Family::Validate,
    lo: 64,
    hi: 128,
    run: validate_abstract,
  },
  Workload {
    name: "validate_merge",
    family: Family::Validate,
    lo: 64,
    hi: 128,
    run: validate_merge,
  },
  Workload {
    name: "parse_type_system",
    family: Family::Parse,
    lo: 4,
    hi: 8,
    run: parse_type_system,
  },
  Workload {
    name: "parse_executable",
    family: Family::Parse,
    lo: 64,
    hi: 128,
    run: parse_executable,
  },
  Workload {
    name: "parse_deep_values",
    family: Family::Parse,
    lo: 128,
    hi: 256,
    run: parse_deep_values,
  },
  Workload {
    name: "lex_graphql_syntactic",
    family: Family::Lex,
    lo: 4,
    hi: 8,
    run: lex_graphql_syntactic,
  },
  Workload {
    name: "lex_graphqlx_syntactic",
    family: Family::Lex,
    lo: 4,
    hi: 8,
    run: lex_graphqlx_syntactic,
  },
  Workload {
    name: "parse_graphqlx_type_system",
    family: Family::Graphqlx,
    lo: 4,
    hi: 8,
    run: parse_graphqlx_type_system,
  },
  Workload {
    name: "parse_graphqlx_executable",
    family: Family::Graphqlx,
    lo: 64,
    hi: 128,
    run: parse_graphqlx_executable,
  },
  Workload {
    name: "analyze_graphql",
    family: Family::Analyze,
    lo: 4,
    hi: 8,
    run: analyze_graphql,
  },
  Workload {
    name: "analyze_defaults",
    family: Family::Analyze,
    lo: 256,
    hi: 512,
    run: analyze_defaults,
  },
  Workload {
    name: "analyze_constants",
    family: Family::Analyze,
    lo: 256,
    hi: 512,
    run: analyze_constants,
  },
];

/// How deep each value in `parse_deep_values` nests.
///
/// **The syntactic door's nesting ceiling is a fixed 24** (`smear_lexer::limits::MAX_NESTING_DEPTH`)
/// and, unlike the lossless door's, it takes no `with_max_nesting_depth`. So depth is not a
/// scalable axis on this path and there is deliberately no workload here that doubles it: a
/// two-size reading over 8 and 16 levels would be a law about nothing. The axis that *is* scalable
/// is how many deep values one document holds, which is what this workload doubles, and it is the
/// axis the amplification defect was measured on — a value tree released recursively cost 3.18x
/// the caller's tree against 1.08x for the iterative release, at one depth, for every value.
const VALUE_DEPTH: usize = 16;

// ---------------------------------------------------------------------------------------------
// the real corpus
// ---------------------------------------------------------------------------------------------

/// Eight schemas taken from this package's own fixtures, in the order the two `_real` workloads
/// consume them.
///
/// The order is not size-sorted, and that is deliberate: `lo = 4` and `hi = 8` take a prefix, so
/// alternating a larger fixture with a smaller one keeps the first four close to half the total
/// and the ratio close to the linear 2 that a per-schema cost predicts.
///
/// The ratio's *absolute* value here is informational — it is a property of which eight files
/// these are — while its *movement* is the signal, because both sides of every comparison read the
/// same eight. A shape that made the builder's peak depend on how many schemas are alive at once,
/// rather than on the largest, moves it and nothing else here would.
const REAL_SCHEMAS: &[(&str, &str)] = &[
  (
    "axelar",
    include_str!("../../../tests/fixtures/schemas/axelar_schema.graphql"),
  ),
  (
    "aura-finance",
    include_str!("../../../tests/fixtures/schemas/aura-finance_schema.graphql"),
  ),
  (
    "cbridge",
    include_str!("../../../tests/fixtures/schemas/cbridge_schema.graphql"),
  ),
  (
    "arrakis-finance",
    include_str!("../../../tests/fixtures/schemas/arrakis-finance_schema.graphql"),
  ),
  (
    "compound-forks",
    include_str!("../../../tests/fixtures/schemas/compound-forks_schema.graphql"),
  ),
  (
    "badgerdao",
    include_str!("../../../tests/fixtures/schemas/badgerdao_schema.graphql"),
  ),
  (
    "abracadabra",
    include_str!("../../../tests/fixtures/schemas/abracadabra_schema.graphql"),
  ),
  (
    "beefy-finance",
    include_str!("../../../tests/fixtures/schemas/beefy-finance_schema.graphql"),
  ),
];

/// Eight schemas `analyze_graphql` analyzes, each beside [`SUBGRAPH_PRELUDE`], ordered as
/// [`REAL_SCHEMAS`] is and for its reason.
///
/// Six are [`REAL_SCHEMAS`]' own, in their places there. `axelar` and `cbridge` cannot be accepted:
/// each writes a value of its `enum Network` twice. A schema of the same origin and of about the
/// same size stands in the place of each.
const ANALYZE_SCHEMAS: &[(&str, &str)] = &[
  (
    "uniswap-v3-forks",
    include_str!("../../../tests/fixtures/schemas/uniswap-v3-forks_schema.graphql"),
  ),
  (
    "aura-finance",
    include_str!("../../../tests/fixtures/schemas/aura-finance_schema.graphql"),
  ),
  (
    "multichain",
    include_str!("../../../tests/fixtures/schemas/multichain_schema.graphql"),
  ),
  (
    "arrakis-finance",
    include_str!("../../../tests/fixtures/schemas/arrakis-finance_schema.graphql"),
  ),
  (
    "compound-forks",
    include_str!("../../../tests/fixtures/schemas/compound-forks_schema.graphql"),
  ),
  (
    "badgerdao",
    include_str!("../../../tests/fixtures/schemas/badgerdao_schema.graphql"),
  ),
  (
    "abracadabra",
    include_str!("../../../tests/fixtures/schemas/abracadabra_schema.graphql"),
  ),
  (
    "beefy-finance",
    include_str!("../../../tests/fixtures/schemas/beefy-finance_schema.graphql"),
  ),
];

/// What the schemas of [`ANALYZE_SCHEMAS`] use and do not declare.
///
/// They are subgraph schemas: the scalars and the two directives are their host's, which also
/// writes the query root. Without these, every one of them is refused.
const SUBGRAPH_PRELUDE: &str = "\
scalar BigDecimal
scalar BigInt
scalar Bytes
directive @entity(immutable: Boolean) on OBJECT
directive @derivedFrom(field: String!) on FIELD_DEFINITION
type Query { ok: Int }
";

/// One realistic executable document, repeated with distinct operation names to reach a size.
const EXECUTABLE_UNIT: &str =
  include_str!("../../../tests/fixtures/executables/bench_10_huge_comprehensive.graphql");

// ---------------------------------------------------------------------------------------------
// parsing, outside every measured region
// ---------------------------------------------------------------------------------------------

/// What a syntactic layer answers for a text that it takes: the corpus holds no other.
///
/// The lane lays this file over the merge base and builds it there too, so it reads a text by the
/// layers' doors, which both sides have.
fn document_of<D>(parsed: Result<Parsed<D, ()>, Rejected>) -> D {
  parsed
    .unwrap_or_else(|refused| panic!("a perf corpus text does not parse: {refused}"))
    .into_components()
    .document
}

pub fn parse_sdl(sdl: &str) -> TypeSystemDocument<&str> {
  document_of(graphql::Syntactic::new().type_system_document(sdl, &mut ()))
}

pub fn parse_executable_document(source: &str) -> ExecutableDocument<&str> {
  document_of(graphql::Syntactic::new().executable_document(source, &mut ()))
}

/// `sdl` through GraphQLx's syntactic parser, at the root the analyzer's syntactic layer reads.
pub fn parse_graphqlx_sdl(sdl: &str) -> GraphqlxTypeSystemDocument<&str> {
  document_of(graphqlx::Syntactic::new().type_system_document(sdl, &mut ()))
}

/// `source` through GraphQLx's syntactic parser, at its executable root, for which that dialect's
/// layer has no door.
///
/// A comparison builds its base with this file too. So `parse` is the dialect's own, which the glob
/// brings into the innermost scope, or, in a tree from before that one, the function below.
pub fn parse_graphqlx_executable_document(source: &str) -> GraphqlxExecutableDocument<&str> {
  #[allow(unused_imports)]
  use graphqlx::syntactic::*;

  parse(graphqlx_executable_document, source).unwrap_or_else(|errors| {
    panic!("a perf corpus document does not parse as GraphQLx: {errors:?}")
  })
}

/// Runs `production` over `source` through the input that tokora's `next` replaces.
#[allow(dead_code)]
fn parse<'inp, T>(
  production: impl for<'c> FnMut(
    &mut InputRef<
      'inp,
      'c,
      GraphqlxLexer<'inp, str>,
      FatalContext<'inp, GraphqlxLexer<'inp, str>, GraphqlxErrors<&'inp str>, GraphQLx>,
      GraphQLx,
    >,
  ) -> Result<T, GraphqlxErrors<&'inp str>>,
  source: &'inp str,
) -> Result<T, GraphqlxErrors<&'inp str>> {
  Parser::with_parser::<'inp, GraphqlxLexer<'inp, str>, T, GraphqlxErrors<&'inp str>, _, GraphQLx>(
    production,
  )
  .parse_str(source)
}

// ---------------------------------------------------------------------------------------------
// the schema family
// ---------------------------------------------------------------------------------------------

/// `n` object types that all resolve, so the reading is the accepting path's own cost.
///
/// This is the row an eager copy per merged item shows up on with no diagnostics anywhere near it:
/// the builder reports nothing, and only the allocator notices.
fn schema_valid(n: usize, region: &mut Region<'_>) {
  let mut sdl = String::with_capacity(n * 128);
  sdl.push_str("type Query { root: T0 }\n");
  for i in 0..n {
    let _ = writeln!(
      sdl,
      "type T{i} {{ a: Int b: String c: Boolean d: [ID!]! e: T{next} f(arg: Int = {i}): Float }}",
      next = (i + 1) % n
    );
  }
  let document = parse_sdl(&sdl);
  region(&mut || {
    let built = Schema::build(&document).expect("the generated schema is valid");
    black_box(&built);
  });
}

/// The `IsValidImplementation` shape `MAX_INTERFACE_IMPLEMENTATION_MISMATCHES` is derived over:
/// one interface of `n` fields, `n` types declaring it and covering none of them.
///
/// `Θ(n)` of SDL, `n²` mismatches owed. Both sizes sit above the 16 384 ceiling (`192² = 36 864`,
/// `384² = 147 456`), so with the ceiling in place the reported list is a constant and the peak
/// tracks the document — **ratio ~2**. Remove the ceiling and the peak tracks the product —
/// **ratio ~4** — which is the 6.03 GB reading that constant exists against.
fn schema_iface_mismatch(n: usize, region: &mut Region<'_>) {
  let mut sdl = String::with_capacity(n * 64);
  sdl.push_str("type Query { ok: Int }\ninterface I {\n");
  for i in 0..n {
    let _ = writeln!(sdl, "  f{i}: ID!");
  }
  sdl.push_str("}\n");
  for i in 0..n {
    let _ = writeln!(sdl, "type T{i} implements I {{ z: Int }}");
  }
  let document = parse_sdl(&sdl);
  region(&mut || {
    let refused = Schema::build(&document).expect_err("the mismatch corpus is refused");
    black_box(&refused);
  });
}

/// The transitivity shape `MAX_MISSING_TRANSITIVE_INTERFACES` is derived over: a hub interface
/// implementing `n` parents, and `n` types declaring the hub and none of the parents.
///
/// `Θ(n)` of SDL, `n²` missing-transitive pairs owed, and the same ceiling arithmetic as
/// `schema_iface_mismatch`. It is a separate row because the two lists have separate budgets by
/// design, so a change that merged them would move exactly one of these two.
fn schema_transitive(n: usize, region: &mut Region<'_>) {
  let mut sdl = String::with_capacity(n * 48);
  sdl.push_str("type Query { ok: Int }\n");
  for i in 0..n {
    let _ = writeln!(sdl, "interface P{i} {{ p: Int }}");
  }
  sdl.push_str("interface Hub implements ");
  for i in 0..n {
    if i > 0 {
      sdl.push_str(" & ");
    }
    let _ = write!(sdl, "P{i}");
  }
  sdl.push_str(" { p: Int }\n");
  for i in 0..n {
    let _ = writeln!(sdl, "type T{i} implements Hub {{ p: Int }}");
  }
  let document = parse_sdl(&sdl);
  region(&mut || {
    let refused = Schema::build(&document).expect_err("the transitivity corpus is refused");
    black_box(&refused);
  });
}

/// The first `n` of [`REAL_SCHEMAS`], built and **retained**, so the peak is what holding `n`
/// schemas costs rather than what building the largest one costs.
///
/// Retention is what makes this a law and not a maximum: without it the peak would be the biggest
/// single build and the ratio would be ~1, which says nothing about `n`.
fn schema_real(n: usize, region: &mut Region<'_>) {
  let documents: Vec<_> = REAL_SCHEMAS[..n]
    .iter()
    .map(|(_, sdl)| parse_sdl(sdl))
    .collect();
  region(&mut || {
    let mut built = Vec::with_capacity(n);
    for document in &documents {
      built.push(Schema::build(document));
    }
    black_box(&built);
  });
}

// ---------------------------------------------------------------------------------------------
// the validate family
// ---------------------------------------------------------------------------------------------

/// `n` object types behind one interface, and a document that names every one of them in an inline
/// fragment on that interface.
///
/// This is the possible-set path: each inline fragment's type condition has to be resolved against
/// the parent's possible objects, and the merge engine has to partition the response names over
/// them. `Θ(n)` of document against an `Θ(n)` possible set, so a table rebuilt per fragment is
/// `Θ(n²)` — the `flatten` shape, whose repair took 128 MB to 517 KB and whose signature at the
/// time was a ratio of ~4 per doubling.
fn validate_abstract(n: usize, region: &mut Region<'_>) {
  let mut sdl = String::with_capacity(n * 96);
  sdl.push_str("type Query { node: Node }\ninterface Node { id: ID! name: String }\n");
  for i in 0..n {
    let _ = writeln!(
      sdl,
      "type T{i} implements Node {{ id: ID! name: String only{i}: Int }}"
    );
  }
  let sdl_document = parse_sdl(&sdl);
  let schema = Schema::build(&sdl_document).expect("the abstract corpus is a schema");

  let mut query = String::with_capacity(n * 64);
  query.push_str("query Abstract { node { id\n");
  for i in 0..n {
    let _ = writeln!(query, "    ... on T{i} {{ id name only{i} }}");
  }
  query.push_str("  }\n}\n");
  let document = parse_executable_document(&query);

  let budget = Budget::default();
  let mut scratch = Scratch::new();
  let mut collected: Vec<Diagnostic<&str>> = Vec::new();
  region(&mut || {
    collected.clear();
    let mut sink = Collect::new(&mut collected);
    let outcome = validate_executable(&schema, &document, &mut scratch, &budget, &mut sink);
    black_box(&outcome);
  });
}

/// `n` fragment definitions on one interface, every one of them spread into the same selection
/// set and every one of them writing the same response names.
///
/// This is draft 5.3.2's engine, the only rule with a working set of its own: it has to group the
/// selections by response name, partition them over the parent's possible objects, and compare
/// each pair that lands in one group. `Theta(n)` of document against a rule whose naive form is
/// `Theta(n^2)` in the group size, so this row is where a merge engine that stopped short-circuiting
/// shows up as a ratio rather than as a number somebody has to recognise.
fn validate_merge(n: usize, region: &mut Region<'_>) {
  const SDL: &str = "type Query { node: Node }\n\
    interface Node { id: ID! name: String }\n\
    type A implements Node { id: ID! name: String }\n\
    type B implements Node { id: ID! name: String }\n\
    type C implements Node { id: ID! name: String }\n\
    type D implements Node { id: ID! name: String }\n";
  let sdl_document = parse_sdl(SDL);
  let schema = Schema::build(&sdl_document).expect("the merge corpus is a schema");

  let mut query = String::with_capacity(n * 64);
  query.push_str("query Merging { node { id\n");
  for i in 0..n {
    let _ = writeln!(query, "    ...f{i}");
  }
  query.push_str("  }\n}\n");
  for i in 0..n {
    let _ = writeln!(query, "fragment f{i} on Node {{ id name alias{i}: name }}");
  }
  let document = parse_executable_document(&query);

  let budget = Budget::default();
  let mut scratch = Scratch::new();
  let mut collected: Vec<Diagnostic<&str>> = Vec::new();
  region(&mut || {
    collected.clear();
    let mut sink = Collect::new(&mut collected);
    let outcome = validate_executable(&schema, &document, &mut scratch, &budget, &mut sink);
    black_box(&outcome);
  });
}

// ---------------------------------------------------------------------------------------------
// the parse family — the control
// ---------------------------------------------------------------------------------------------

/// The first `n` of [`REAL_SCHEMAS`], parsed and retained, and **not** built.
///
/// The deliberate twin of `schema_real`: same fixtures, same `n`, same retention, and the only
/// difference is whether `Schema::build` is inside the region. The pair is what tells a builder
/// regression from a parser one without anybody having to guess.
fn parse_type_system(n: usize, region: &mut Region<'_>) {
  let sources: Vec<&str> = REAL_SCHEMAS[..n].iter().map(|(_, sdl)| *sdl).collect();
  region(&mut || {
    let mut parsed = Vec::with_capacity(n);
    for source in &sources {
      parsed.push(parse_sdl(source));
    }
    black_box(&parsed);
  });
}

/// `n` copies of one realistic operation, renamed so the document is well formed, parsed and
/// retained.
///
/// The second control, over the executable grammar rather than the type-system one, because the
/// two do not share a parser entry point and a change can reach one without the other.
fn parse_executable(n: usize, region: &mut Region<'_>) {
  let mut source = String::with_capacity(EXECUTABLE_UNIT.len() * n + n * 32);
  for i in 0..n {
    let _ = write!(source, "query Copy{i} ");
    source.push_str(strip_leading_operation(EXECUTABLE_UNIT));
    source.push('\n');
  }
  region(&mut || {
    let parsed = parse_executable_document(&source);
    black_box(&parsed);
  });
}

/// Everything from the first `{` of the fixture onward, so a fresh operation name can be put in
/// front of it.
///
/// A fixture whose first definition is not an anonymous or named operation would make this a
/// silent corruption rather than a rename, so it is asserted here and not assumed: the copies must
/// parse, and `parse_executable_document` panics if they do not.
fn strip_leading_operation(unit: &str) -> &str {
  let start = unit
    .find('{')
    .expect("the executable fixture has a selection set");
  &unit[start..]
}

// ---------------------------------------------------------------------------------------------
// the lex family, and the GraphQLx parse
// ---------------------------------------------------------------------------------------------

/// One item GraphQL's syntactic lexer answers over `str`: a token, or the errors of one lexeme.
type GraphqlItem<'a> =
  Result<graphql_lexer::SyntacticToken<&'a str>, graphql_lexer::SyntacticLexerErrors>;

/// One item GraphQLx's syntactic lexer answers over `str`: a token, or the errors of one lexeme.
type GraphqlxItem<'a> =
  Result<graphqlx_lexer::SyntacticToken<&'a str>, graphqlx_lexer::SyntacticLexerErrors>;

/// GraphQL's syntactic lexer alone, over the first `n` of [`REAL_SCHEMAS`], every item it answers
/// kept.
///
/// A run before the region counts the items, and the region reserves a `Vec` for exactly that
/// many. So the peak is one item's size times the count, and it moves exactly when an item's size
/// does. The clock reads the lexing and one write for each item.
///
/// The items are kept as `ManuallyDrop`, so that the vector is freed without a walk over its
/// items: that walk is neither lexing nor a write, and what it costs depends on whether the build
/// inlines each item's drop glue. The fixtures lex to no error, so no item owns anything and
/// nothing leaks.
fn lex_graphql_syntactic(n: usize, region: &mut Region<'_>) {
  let sources: Vec<&str> = REAL_SCHEMAS[..n]
    .iter()
    .map(|&(_, sdl): &(&str, &str)| sdl)
    .collect();
  let mut count = 0usize;
  for &source in &sources {
    let mut lexer = graphql_lexer::SyntacticLexer::<str>::new(source);
    while lexer.lex().is_some() {
      count += 1;
    }
  }
  region(&mut || {
    let mut items: Vec<std::mem::ManuallyDrop<GraphqlItem<'_>>> = Vec::with_capacity(count);
    for &source in &sources {
      let mut lexer = graphql_lexer::SyntacticLexer::<str>::new(source);
      while let Some(item) = lexer.lex() {
        items.push(std::mem::ManuallyDrop::new(item));
      }
    }
    black_box(&items);
  });
}

/// `lex_graphql_syntactic`'s twin through GraphQLx's syntactic lexer, over the same schemas.
///
/// They are GraphQL documents, so to this lexer they are documents with no `const` block in them.
fn lex_graphqlx_syntactic(n: usize, region: &mut Region<'_>) {
  let sources: Vec<&str> = REAL_SCHEMAS[..n]
    .iter()
    .map(|&(_, sdl): &(&str, &str)| sdl)
    .collect();
  let mut count = 0usize;
  for &source in &sources {
    let mut lexer = graphqlx_lexer::SyntacticLexer::<str>::new(source);
    while lexer.lex().is_some() {
      count += 1;
    }
  }
  region(&mut || {
    let mut items: Vec<std::mem::ManuallyDrop<GraphqlxItem<'_>>> = Vec::with_capacity(count);
    for &source in &sources {
      let mut lexer = graphqlx_lexer::SyntacticLexer::<str>::new(source);
      while let Some(item) = lexer.lex() {
        items.push(std::mem::ManuallyDrop::new(item));
      }
    }
    black_box(&items);
  });
}

/// `parse_type_system`'s twin through GraphQLx's syntactic parser: the first `n` of
/// [`REAL_SCHEMAS`], parsed and retained.
fn parse_graphqlx_type_system(n: usize, region: &mut Region<'_>) {
  let sources: Vec<&str> = REAL_SCHEMAS[..n]
    .iter()
    .map(|&(_, sdl): &(&str, &str)| sdl)
    .collect();
  region(&mut || {
    let mut parsed: Vec<GraphqlxTypeSystemDocument<&str>> = Vec::with_capacity(n);
    for &source in &sources {
      parsed.push(parse_graphqlx_sdl(source));
    }
    black_box(&parsed);
  });
}

/// `parse_executable`'s twin through GraphQLx's syntactic parser: the same `n` renamed copies of
/// one realistic operation, parsed and retained.
///
/// The executable root is the one a request reaches at run time, so it is timed apart from the
/// type-system one: the two do not share a parser entry point.
fn parse_graphqlx_executable(n: usize, region: &mut Region<'_>) {
  let mut source = String::with_capacity(EXECUTABLE_UNIT.len() * n + n * 32);
  for i in 0..n {
    let _ = write!(source, "query Copy{i} ");
    source.push_str(strip_leading_operation(EXECUTABLE_UNIT));
    source.push('\n');
  }
  region(&mut || {
    let parsed = parse_graphqlx_executable_document(&source);
    black_box(&parsed);
  });
}

// ---------------------------------------------------------------------------------------------
// the analyze family
// ---------------------------------------------------------------------------------------------

/// `package` through the analyzer, with no dependency and every limit and option at its default.
fn analyze_package(package: &Package<&str>) -> Analysis {
  analyze(package, &[], &Limits::new(), &Options::new())
}

/// Panics unless the analyzer accepts `package`, so that a row reads the accepting path and not
/// the cost of rendering refusals.
fn assert_analyzes(name: &str, package: &Package<&str>) {
  let analysis = analyze_package(package);
  assert!(
    analysis.is_ok(),
    "the perf corpus package `{name}` does not analyze: {:#?}",
    analysis.diagnostics()
  );
}

/// The first `n` of [`ANALYZE_SCHEMAS`], each a package of its own, analyzed and retained.
///
/// Every definition is plain GraphQL, so this is what the dialect's analyzer costs a schema that
/// uses nothing of the dialect.
fn analyze_graphql(n: usize, region: &mut Region<'_>) {
  let packages: Vec<Package<&str>> = ANALYZE_SCHEMAS[..n]
    .iter()
    .map(|&(name, sdl): &(&str, &str)| {
      let package = Package::new("app", Layout::Flat, Tier::Std).with_files([
        SourceFile::new("prelude.graphqlx", SUBGRAPH_PRELUDE),
        SourceFile::new("schema.graphqlx", sdl),
      ]);
      assert_analyzes(name, &package);
      package
    })
    .collect();
  region(&mut || {
    let mut analyzed: Vec<Analysis> = Vec::with_capacity(n);
    for package in &packages {
      analyzed.push(analyze_package(package));
    }
    black_box(&analyzed);
  });
}

/// `n` pairs of input objects whose defaults leave other defaults to fill, the second of each pair
/// through its own instantiation of one generic input object.
///
/// `{}` against `Leaf` is three copied defaults, and against `Box<N>` a list and a `Leaf` more, so
/// the row is coercion's: counting a default, copying it, and judging it at each of the `n`
/// instantiations. Each pair costs the same whatever `n` is, so the ratio is the linear 2.
fn analyze_defaults(n: usize, region: &mut Region<'_>) {
  let mut source = String::with_capacity(n * 128 + 256);
  source.push_str(
    "type Query { ok: Int }\n\
     input Leaf { a: Int = 1  b: [Int!]! = [1, 2, 3]  c: String = \"leaf\" }\n\
     input Box<T> { v: [T] = []  leaf: Leaf! = {} }\n",
  );
  for i in 0..n {
    let _ = writeln!(
      source,
      "input N{i} {{ l: Leaf! = {{}}  x: Int = {i}  xs: [Leaf!]! = [{{}}, {{ a: 2 }}] }}\n\
       input U{i} {{ b: Box<N{i}>! = {{}} }}"
    );
  }
  let package = Package::new("app", Layout::Flat, Tier::Std)
    .with_files([SourceFile::new("schema.graphqlx", source.as_str())]);
  assert_analyzes("defaults", &package);
  region(&mut || {
    let analysis = analyze_package(&package);
    black_box(&analysis);
  });
}

/// `n` constants, each one more than the one before it, each used once at a wider type; and one
/// list of `n` integers used at another type by four fields.
///
/// The first is a chain of frames, one opened from another; the second is one value read once at
/// its new type and written four times. Each is linear, so the ratio is 2.
fn analyze_constants(n: usize, region: &mut Region<'_>) {
  let mut source = String::with_capacity(n * 96 + 256);
  source.push_str("type Query { ok: Int }\nconst C0: i32 = 0\n");
  for i in 1..n {
    let _ = writeln!(source, "const C{i}: i32 = const {{ C{} + 1 }}", i - 1);
  }
  source.push_str("input U {\n");
  for i in 0..n {
    let _ = writeln!(source, "  f{i}: i64 = C{i}");
  }
  source.push_str("}\nconst L: [i32] = [");
  for i in 0..n {
    let _ = write!(source, "{i} ");
  }
  source.push_str("]\ninput V { a: [i64] = L  b: [i64] = L  c: [i64] = L  d: [i64] = L }\n");
  let package = Package::new("app", Layout::Flat, Tier::Std)
    .with_files([SourceFile::new("schema.graphqlx", source.as_str())]);
  assert_analyzes("constants", &package);
  region(&mut || {
    let analysis = analyze_package(&package);
    black_box(&analysis);
  });
}

// ---------------------------------------------------------------------------------------------
// the reading, and how it is written down
// ---------------------------------------------------------------------------------------------

/// One workload's pair of readings, in whatever unit the instrument works in.
pub struct Reading {
  pub name: &'static str,
  pub family: Family,
  pub lo_size: usize,
  pub hi_size: usize,
  pub lo: f64,
  pub hi: f64,
}

impl Reading {
  /// `hi / lo`, the per-doubling ratio the gate reads as an exponent base.
  ///
  /// A zero `lo` has no ratio rather than an infinite one; the comparator prints it as `-` and
  /// declines to gate on it, because a workload that allocates nothing at the small size is a
  /// workload whose law this instrument cannot see.
  pub fn ratio(&self) -> Option<f64> {
    (self.lo > 0.0).then(|| self.hi / self.lo)
  }
}

/// Writes the readings as JSON, for `ci/perf/compare.py`.
///
/// Hand-written rather than serialised: this binary installs a counting allocator over its own
/// process, so every dependency it links is a dependency whose allocations the instrument has to
/// stay out of the way of. Sixteen numbers do not need a crate.
pub fn emit_json(instrument: &str, unit: &str, rounds: usize, readings: &[Reading]) -> String {
  let mut out = String::with_capacity(readings.len() * 160 + 128);
  let _ = writeln!(
    out,
    "{{\n  \"instrument\": \"{instrument}\",\n  \"unit\": \"{unit}\",\n  \"rounds\": {rounds},\n  \"workloads\": {{"
  );
  for (index, reading) in readings.iter().enumerate() {
    let comma = if index + 1 == readings.len() { "" } else { "," };
    let _ = writeln!(
      out,
      "    \"{name}\": {{ \"family\": \"{family}\", \"lo_size\": {lo_size}, \"hi_size\": {hi_size}, \"lo\": {lo:.6}, \"hi\": {hi:.6} }}{comma}",
      name = reading.name,
      family = reading.family.as_str(),
      lo_size = reading.lo_size,
      hi_size = reading.hi_size,
      lo = reading.lo,
      hi = reading.hi,
    );
  }
  out.push_str("  }\n}\n");
  out
}

/// Prints the same readings as a table, so a local run says something without a comparator.
pub fn print_table(unit: &str, readings: &[Reading]) {
  let width = readings.iter().map(|r| r.name.len()).max().unwrap_or(8);
  println!(
    "\n{:<width$}  {:>8}  {:>16}  {:>16}  {:>7}",
    "workload",
    "family",
    format!("lo ({unit})"),
    format!("hi ({unit})"),
    "hi/lo",
    width = width
  );
  println!("{}", "-".repeat(width + 56));
  for reading in readings {
    let ratio = match reading.ratio() {
      Some(value) => format!("{value:.3}"),
      None => "-".to_owned(),
    };
    println!(
      "{:<width$}  {:>8}  {:>16.0}  {:>16.0}  {:>7}",
      reading.name,
      reading.family.as_str(),
      reading.lo,
      reading.hi,
      ratio,
      width = width
    );
  }
  println!();
}

/// One of a workload's two sizes, as the count mode names it on its command line.
#[derive(Clone, Copy)]
pub enum Size {
  Lo,
  Hi,
}

impl Size {
  pub fn as_str(self) -> &'static str {
    match self {
      Self::Lo => "lo",
      Self::Hi => "hi",
    }
  }

  /// The `n` this size stands for in `workload`.
  pub fn of(self, workload: &Workload) -> usize {
    match self {
      Self::Lo => workload.lo,
      Self::Hi => workload.hi,
    }
  }
}

/// What one run of a perf binary was asked to do.
pub enum Request {
  /// Every workload at both sizes, read by the binary's own instrument. The JSON goes to `json`
  /// when one is named; `rounds` is the wall clock's batch count.
  Measure {
    json: Option<String>,
    rounds: Option<usize>,
  },
  /// `--list`: every workload, one a line, as `<name> <family> <lo> <hi>`. `ci/perf/icount.py`
  /// takes its rows from here and keeps no list of its own, so a row added to a binary's rows is
  /// counted from the run that adds it.
  List,
  /// `--only <name> --size lo|hi --iterations <n>`: one workload's measured region, run `n` times
  /// at one of its sizes, with nothing timed. The instrument is outside the process: callgrind
  /// reads the run at three values of `n`, and the difference of two totals is the count of the
  /// iterations between them.
  Count {
    workload: &'static Workload,
    size: Size,
    iterations: u64,
  },
}

/// Reads a perf binary's arguments.
///
/// `rows` is the rows the binary offers the count mode over, `--list` and `--only`, or `None`
/// where it offers no count mode. `wall_clock` offers it, over [`WORKLOADS`] and the execute
/// family's rows; `peak_alloc` does not, because its counting allocator would add its own
/// bookkeeping to every count. Where the mode is not offered, its flags are refused like any other
/// unknown one.
///
/// `--bench` is accepted and ignored: `cargo bench` passes it to every `harness = false` target,
/// and a binary that rejected it would fail the moment somebody ran `cargo bench` rather than the
/// gate. Anything else unrecognised is an error, because a mistyped flag that is silently dropped
/// is a run that measured something other than what was asked for. For the same reason a row name
/// the rows do not hold is refused, and so is a count flag without `--only`, or `--only` beside a
/// flag of the measuring mode.
pub fn request(args: &[String], rows: Option<&[&'static Workload]>) -> Request {
  let counting = rows.is_some();
  let mut json = None;
  let mut rounds = None;
  let mut list = false;
  let mut only = None;
  let mut size = None;
  let mut iterations = None;
  let mut index = 0;
  while index < args.len() {
    let flag = args[index].as_str();
    match flag {
      "--json" => json = Some(value(args, &mut index, flag).to_owned()),
      "--rounds" => {
        rounds = Some(
          value(args, &mut index, flag)
            .parse::<usize>()
            .unwrap_or_else(|_| panic!("--rounds needs a positive integer")),
        );
      }
      "--bench" | "--nocapture" => {}
      "--list" if counting => list = true,
      "--only" if counting => only = Some(value(args, &mut index, flag)),
      "--size" if counting => {
        size = Some(match value(args, &mut index, flag) {
          "lo" => Size::Lo,
          "hi" => Size::Hi,
          other => panic!("--size takes `lo` or `hi`, not `{other}`"),
        });
      }
      "--iterations" if counting => {
        iterations = Some(
          value(args, &mut index, flag)
            .parse::<u64>()
            .ok()
            .filter(|&n| n > 0)
            .unwrap_or_else(|| panic!("--iterations needs a positive integer")),
        );
      }
      other => panic!("unrecognised argument: {other}"),
    }
    index += 1;
  }

  let measuring = json.is_some() || rounds.is_some();
  if list {
    assert!(
      !measuring && only.is_none() && size.is_none() && iterations.is_none(),
      "--list takes no other argument"
    );
    return Request::List;
  }
  let Some(name) = only else {
    assert!(
      size.is_none() && iterations.is_none(),
      "--size and --iterations belong to the count mode, which --only <name> selects"
    );
    return Request::Measure { json, rounds };
  };
  assert!(
    !measuring,
    "--only counts one workload; --json and --rounds belong to the measuring mode"
  );
  let workload = rows
    .into_iter()
    .flatten()
    .copied()
    .find(|workload| workload.name == name)
    .unwrap_or_else(|| panic!("--only: no workload is named `{name}`; --list names them"));
  Request::Count {
    workload,
    size: size.unwrap_or_else(|| panic!("--only needs --size lo|hi")),
    iterations: iterations.unwrap_or_else(|| panic!("--only needs --iterations <n>")),
  }
}

/// The value after `args[*index]`, which is `flag`; `index` is left on it.
fn value<'a>(args: &'a [String], index: &mut usize, flag: &str) -> &'a str {
  *index += 1;
  match args.get(*index) {
    Some(value) => value.as_str(),
    None if flag == "--json" => panic!("--json needs a path"),
    None => panic!("{flag} needs a value"),
  }
}

/// Where to write the JSON, read out of `--json <path>`, for a binary with no count mode.
pub fn json_destination(args: &[String]) -> Option<String> {
  match request(args, None) {
    Request::Measure { json, .. } => json,
    Request::List | Request::Count { .. } => {
      unreachable!("`request` refuses the count mode's flags where the mode is not offered")
    }
  }
}

/// Panics unless `workload`'s two sizes are a doubling, which is what makes `hi / lo` a
/// per-doubling ratio.
pub fn assert_doubling(workload: &Workload) {
  assert_eq!(
    workload.hi,
    workload.lo * 2,
    "`{}` declares sizes that are not a doubling, so its ratio would not be a per-doubling \
     reading",
    workload.name
  );
}

/// Prints every one of `rows` for `--list`, one a line: `<name> <family> <lo> <hi>`.
pub fn list(rows: &[&'static Workload]) {
  for &workload in rows {
    assert_doubling(workload);
    println!(
      "{} {} {} {}",
      workload.name,
      workload.family.as_str(),
      workload.lo,
      workload.hi
    );
  }
}

/// Settles the once-per-process work no workload should be charged for.
///
/// `SchemaBuilder`'s built-in SDL is parsed once and cached in a `OnceLock` under `std`, so
/// without this the first schema workload to run would carry that parse and the rest would not —
/// a reading that depends on the order of the table.
pub fn warm_up() {
  let document = parse_sdl("type Query { ok: Int }");
  let schema = Schema::build(&document).expect("the warm-up SDL is a schema");
  black_box(&schema);
}

/// `n` arguments, each holding a list nested [`VALUE_DEPTH`] levels deep, parsed and retained.
///
/// The row for the amplification the iterative value rewrite exists against: what it costs to
/// *hold* a materialised value tree, relative to the source that describes it. A build or a
/// release that walks recursively, or that copies a level per level, moves this absolute without
/// moving its ratio — which is the pair of readings the two-size design is for.
fn parse_deep_values(n: usize, region: &mut Region<'_>) {
  let open = "[".repeat(VALUE_DEPTH);
  let close = "]".repeat(VALUE_DEPTH);
  let mut source = String::with_capacity(n * (VALUE_DEPTH * 2 + 24));
  source.push_str("query Values { f(");
  for i in 0..n {
    let _ = write!(source, "a{i}: {open}{i}{close} ");
  }
  source.push_str(") { x } }\n");
  region(&mut || {
    let parsed = parse_executable_document(&source);
    black_box(&parsed);
  });
}
