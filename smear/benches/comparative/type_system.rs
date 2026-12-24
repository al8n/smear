//! smear's GraphQL parser against the other Rust parsers, over type-system documents.
//!
//! `parsers/mod.rs` has the texts, the parsers and what each of them does and leaves out.

use std::hint::black_box;

use criterion::{Criterion, Throughput, criterion_group, criterion_main};

mod parsers;

fn bench_type_system(c: &mut Criterion) {
  for text in parsers::TYPE_SYSTEMS {
    let mut group = c.benchmark_group(text.name);
    group.throughput(Throughput::Bytes(text.source.len() as u64));

    for (index, subject) in parsers::ast::TYPE_SYSTEM.iter().enumerate() {
      if !(subject.parse)(text.source) {
        assert_ne!(index, 0, "{} rejected {}", subject.name, text.name);
        eprintln!(
          "skipping {} on {}: it refuses the text",
          subject.name, text.name
        );
        continue;
      }
      group.bench_function(subject.name, |b| {
        b.iter(|| (subject.parse)(black_box(text.source)));
      });
    }

    group.finish();
  }
}

criterion_group!(benches, bench_type_system);
criterion_main!(benches);
