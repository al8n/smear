//! Each parser over each text: what the result holds, the most bytes the parse held at once, and
//! how often it asked the allocator.
//!
//! `parsers/mod.rs` has what is compared. A binary of its own, because a counting allocator would
//! add its bookkeeping to every count and time `count.rs` reads. One tab-separated line a pair:
//!
//! * `row <class> <parser> <text> <bytes> <definitions> <fields or -> <peak> <allocations>`
//! * `refused <class> <parser> <text> <why>`

use std::hint::black_box;

// The instrument `peak_alloc` and the allocation tests read with.
#[path = "../../tests/support/counting.rs"]
mod counting;

mod parsers;

use parsers::rows;

fn main() {
  for (class, subject, text) in rows() {
    // The check runs first, so what a parser sets up once a process is not charged to the parse.
    match (subject.check)(text.source) {
      Ok(counts) => {
        let parse = || {
          black_box((subject.parse)(black_box(text.source)));
        };
        let peak = counting::peak_bytes(parse);
        let allocations = counting::allocations(parse);
        let fields = counts
          .fields
          .map_or_else(|| "-".to_string(), |fields| fields.to_string());
        println!(
          "row\t{}\t{}\t{}\t{}\t{}\t{fields}\t{peak}\t{allocations}",
          class.name,
          subject.name,
          text.name,
          text.source.len(),
          counts.definitions,
        );
      }
      Err(why) => {
        let why: String = why.split_whitespace().collect::<Vec<_>>().join(" ");
        let why: String = why.chars().take(160).collect();
        println!(
          "refused\t{}\t{}\t{}\t{why}",
          class.name, subject.name, text.name
        );
      }
    }
  }
}
