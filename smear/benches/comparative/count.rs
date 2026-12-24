//! Each parser over each text, for an instruction count and for time.
//!
//! `parsers/mod.rs` has what is compared. `ci/perf/comparative.py` drives this binary:
//!
//! * `--list` prints `<parser>@<text> <class> <iterations> <bytes>` for every pair the parser
//!   accepts;
//! * `--only <row> --size lo --iterations <n>` parses one pair `n` times, untimed, and prints
//!   `<row> lo <n>`. It is the count mode of `benches/solo/wall_clock.rs`, so `ci/perf/icount.py`'s
//!   callgrind runs read it: the difference of two totals is the cost of the iterations between
//!   them, and everything done once per process cancels;
//! * `--time --rounds <r>` times every pair once a round, `r` rounds over, so that a drift in the
//!   machine's speed falls on every parser alike, and prints `<row> <q1> <median> <q3>` in
//!   nanoseconds per parse.
//!
//! Any other arguments, `cargo bench`'s `--bench` among them, are the time mode.

use std::{
  hint::black_box,
  time::{Duration, Instant},
};

mod parsers;

use parsers::{Subject, Text, row_name, rows};

/// How long one timed batch should take.
const BATCH: Duration = Duration::from_millis(10);

fn main() {
  let args: Vec<String> = std::env::args().skip(1).collect();
  let value = |flag: &str| {
    args
      .iter()
      .position(|arg| arg == flag)
      .and_then(|at| args.get(at + 1))
  };
  if args.iter().any(|arg| arg == "--list") {
    list();
  } else if let Some(row) = value("--only") {
    let iterations = value("--iterations")
      .and_then(|n| n.parse().ok())
      .expect("--only needs --iterations <n>");
    count(row, iterations);
  } else {
    time(value("--rounds").and_then(|r| r.parse().ok()).unwrap_or(11));
  }
}

/// The count of iterations a text of `bytes` is read at: fewer for a text that costs more.
fn iterations(bytes: usize) -> u64 {
  match bytes {
    1_000_000.. => 1,
    100_000.. => 2,
    10_000.. => 5,
    _ => 20,
  }
}

fn accepted() -> impl Iterator<Item = (&'static str, &'static Subject, &'static Text)> {
  rows()
    .filter(|(_, subject, text)| (subject.parse)(text.source))
    .map(|(class, subject, text)| (class.name, subject, text))
}

fn list() {
  for (class, subject, text) in accepted() {
    println!(
      "{} {class} {} {}",
      row_name(subject, text),
      iterations(text.source.len()),
      text.source.len()
    );
  }
}

fn count(row: &str, iterations: u64) {
  let (_, subject, text) = rows()
    .find(|(_, subject, text)| row_name(subject, text) == row)
    .unwrap_or_else(|| panic!("no row is named `{row}`"));
  for _ in 0..iterations {
    assert!((subject.parse)(black_box(text.source)), "{row} was refused");
  }
  println!("{row} lo {iterations}");
}

fn time(rounds: usize) {
  // Each pair with the number of parses that fills one batch.
  let pairs: Vec<_> = accepted()
    .map(|(_, subject, text)| {
      let probe = Instant::now();
      black_box((subject.parse)(black_box(text.source)));
      let single = probe.elapsed().as_nanos().max(1);
      let batch = (BATCH.as_nanos() / single).clamp(1, 100_000) as u32;
      (subject, text, batch)
    })
    .collect();

  let mut samples = vec![Vec::with_capacity(rounds); pairs.len()];
  for round in 0..rounds {
    for step in 0..pairs.len() {
      // A different start each round, so no pair always runs first.
      let at = (step + round * pairs.len() / rounds.max(1)) % pairs.len();
      let (subject, text, batch) = pairs[at];
      let started = Instant::now();
      for _ in 0..batch {
        black_box((subject.parse)(black_box(text.source)));
      }
      samples[at].push(started.elapsed().as_nanos() as f64 / f64::from(batch));
    }
  }

  for ((subject, text, _), mut taken) in pairs.into_iter().zip(samples) {
    taken.sort_by(f64::total_cmp);
    let quantile = |quarter: usize| taken[(taken.len() - 1) * quarter / 4];
    println!(
      "{} {:.1} {:.1} {:.1}",
      row_name(subject, text),
      quantile(1),
      quantile(2),
      quantile(3)
    );
  }
}
