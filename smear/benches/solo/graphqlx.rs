//! GraphQLx-only document benchmarks.
//!
//! These fixtures intentionally exercise `use` items, generic headers, rooted
//! paths, `where` clauses, and extensions. They are benchmarked only against
//! smear-parser because standard GraphQL parsers do not accept the same
//! GraphQLx language surface.
//!
//! Two more are generated: input types whose fields default to `const { … }`
//! blocks, and one block holding a long chain of operators, at two sizes, whose
//! ratio says whether a term costs the same wherever it stands.

use std::hint::black_box;

use criterion::{Criterion, Throughput, criterion_group, criterion_main};
use smear::parser::graphqlx::{
  GraphQLx, ast::Document, error::GraphqlxErrors, syntactic::GraphqlxLexer,
};
use tokora::{Parse, Parser};

struct Fixture {
  name: &'static str,
  source: &'static str,
}

const FIXTURES: &[Fixture] = &[
  Fixture {
    name: "graphqlx_01_use_items_and_paths",
    source: include_str!("../../tests/fixtures/parser/graphqlx/ok/0013_complex_use.graphqlx"),
  },
  Fixture {
    name: "graphqlx_02_definitions_and_extensions",
    source: include_str!(
      "../../tests/fixtures/parser/graphqlx/ok/0015_extend_with_generics.graphqlx"
    ),
  },
  Fixture {
    name: "graphqlx_03_operations_and_generics",
    source: include_str!(
      "../../tests/fixtures/parser/graphqlx/ok/0016_operation_with_generics.graphqlx"
    ),
  },
  Fixture {
    name: "graphqlx_04_complex_fragments",
    source: include_str!("../../tests/fixtures/parser/graphqlx/ok/0022_complex_fragments.graphqlx"),
  },
];

fn parse_smear_parser<'inp>(
  source: &'inp str,
) -> Result<Document<&'inp str>, GraphqlxErrors<&'inp str>> {
  Parser::with_parser::<
    'inp,
    GraphqlxLexer<'inp, str>,
    Document<&'inp str>,
    GraphqlxErrors<&'inp str>,
    _,
    GraphQLx,
  >(Document::<&str>::graphqlx)
  .parse_str(source)
}

/// One input type, named `Blocks{copy}`, whose fields default to blocks: every operator, a run of
/// prefix operators, parentheses, a block in a block, and aggregates whose members are expressions.
fn const_block_copy(source: &mut String, copy: usize) {
  source.push_str("input Blocks");
  source.push_str(&copy.to_string());
  source.push_str(
    " {
  mul: Int = const { 6 * 7 }
  div: Int = const { 6 / 7 }
  rem: Int = const { 6 % 7 }
  add: Int = const { 6 + 7 }
  sub: Int = const { 6 - 7 }
  shl: Int = const { 6 << 7 }
  shr: Int = const { 6 >> 7 }
  and: Int = const { 6 & 7 }
  xor: Int = const { 6 ^ 7 }
  or: Int = const { 6 | 7 }
  run: Int = const { - - !1 }
  grouped: Int = const { (1 + 2) * (3 - 4) }
  inner: Int = const { 1 + const { 2 * 3 } }
  list: T = const { [1 + 2, -3, 4 << 1] }
  set: T = const { set!{ 1 | 2, 3 & 4 } }
  map: T = const { map!{ 1 => 2 ^ 3, 4 => -5 } }
  object: T = const { { x: 1 % 2, y: 3 / 4 } }
  typed: T = const { P { k: 1 >> 2 } }
}
",
  );
}

/// `copies` input types of [`const_block_copy`], each renamed.
fn const_blocks(copies: usize) -> String {
  let mut source = String::new();
  for copy in 0..copies {
    const_block_copy(&mut source, copy);
  }
  source
}

/// One block holding a chain of `operators` binary operators, which cycles through the ten in
/// Rust's order, with a run of prefix operators before every eighth operand.
fn expression_chain(operators: usize) -> String {
  const OPERATORS: [&str; 10] = ["*", "/", "%", "+", "-", "<<", ">>", "&", "^", "|"];
  let mut source = String::with_capacity(operators * 10 + 48);
  source.push_str("input Chain { a: Int = const { 1");
  for index in 0..operators {
    source.push(' ');
    source.push_str(OPERATORS[index % OPERATORS.len()]);
    source.push(' ');
    if (index + 1) % 8 == 0 {
      source.push_str("- ! - ");
    }
    source.push('1');
  }
  source.push_str(" } }\n");
  source
}

/// Benchmarks one fixture, after the parser has accepted it once.
fn bench_fixture(c: &mut Criterion, name: &str, source: &str) {
  let preflight = parse_smear_parser(source);
  assert!(
    preflight.is_ok(),
    "smear-parser rejected {name}: {preflight:?}"
  );

  let mut group = c.benchmark_group(name);
  group.throughput(Throughput::Bytes(source.len() as u64));
  group.bench_function("smear-parser", |b| {
    b.iter(|| {
      let document =
        parse_smear_parser(black_box(source)).expect("fixture passed parser preflight");
      drop(black_box(document));
    });
  });
  group.finish();
}

fn bench_graphqlx(c: &mut Criterion) {
  for fixture in FIXTURES {
    bench_fixture(c, fixture.name, fixture.source);
  }
  bench_fixture(c, "graphqlx_05_const_blocks", &const_blocks(64));
  for operators in [4_096, 8_192] {
    bench_fixture(
      c,
      &format!("graphqlx_06_expression_chain_{operators}"),
      &expression_chain(operators),
    );
  }
}

criterion_group!(benches, bench_graphqlx);
criterion_main!(benches);
