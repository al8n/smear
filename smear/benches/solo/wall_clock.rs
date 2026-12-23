//! **Wall clock**, per workload, at two sizes — the coarse layer over the same corpus.
//!
//! # What this sees that `peak_alloc` cannot
//!
//! Cache locality, branch prediction and data movement. A change that keeps the same allocations
//! and arranges them worse — a hot field pushed past a cache line, a loop whose branch stopped
//! being predictable, a copy that became a copy of the same bytes in a worse order — costs a clock
//! and costs an allocator counter nothing.
//!
//! # And what it cannot see, stated plainly rather than implied
//!
//! **Roughly a 10% regression, and no better.** That is not a property of this harness; it is what
//! a shared CI runner's spread allows. The sibling instrument in `tokora` measured 4.3-4.8%
//! run-to-run on a *dedicated* machine, and one run there moved nine unrelated benches by +82% in
//! lockstep. A threshold under about 10% on a GitHub-hosted runner is a threshold that reds on
//! runner weather, and a gate that reds for reasons nobody caused is a gate that gets switched
//! off.
//!
//! So this gate is deliberately the second layer. `peak_alloc` is the sharp one; this one exists
//! for the class the sharp one is blind to, and its threshold is derived from a self-comparison on
//! the runner that will actually run it — see `ci/perf/run.sh`'s header for the measurement.
//!
//! # Min-of-N, not mean
//!
//! Noise on a shared runner is one-directional: a co-tenant can only make a measurement slower.
//! The fastest observation of an identical computation is therefore the one least contaminated,
//! and averaging mixes the signal with however much of the runner somebody else was using. Each
//! size is timed in `--rounds` batches and the fastest batch is what is reported.
//!
//! `ci/perf/run.sh` adds the other half: it **interleaves** whole invocations of the base and head
//! binaries rather than running all of one and then all of the other, so a drift in the runner's
//! throughput over the job's lifetime lands on both sides instead of on whichever ran second.
//!
//! # The count mode, which times nothing
//!
//! This binary also hosts the instruction-count reading. `--only <name> --size lo|hi
//! --iterations <n>` runs one workload's measured region `n` times at one of its two sizes and
//! never enters `measure`, whose loop is sized from `Instant`: a count that depended on how fast
//! the machine was would not be a count. The instrument is outside the process. `ci/perf/icount.py`
//! runs the mode under callgrind at `n`, `2n` and `3n`, and the difference of two totals is the
//! cost of `n` iterations, so every once-per-process cost — the loader, `warm_up`, building and
//! parsing the corpus — is in both totals and cancels. `--list` prints the rows that script reads.
//!
//! The mode lives here and not in `peak_alloc`, whose counting allocator would add its own
//! bookkeeping to every count, and not in a third bench target, which a merge-base without one
//! could not build: `ci/perf/run.sh` declines to compare two revisions whose instruments differ in
//! their targets.
//!
//! # The executor's rows, which only this binary reads
//!
//! Beside `perf`'s workloads this binary reads the execute family: draft §6 execution through
//! `smear::proto`, in `perf/execute.rs`, each workload over a `&str` and over a `bytes::Bytes`
//! source. That is why this target requires `proto` and `bytes_1` and `peak_alloc` does not. The
//! rows are this binary's for the reason the count mode is: they exist to be counted, and a
//! criterion target beside them would never be.
//!
//! # Usage
//!
//!     cargo bench -p smear --features analysis,proto,bytes_1 --bench wall_clock
//!     cargo bench -p smear --features analysis,proto,bytes_1 --bench wall_clock -- --json o.json
//!     <binary> --list
//!     <binary> --only parse_executable --size hi --iterations 10

mod perf;

// Not `perf::execute`: `perf` is `peak_alloc`'s module too, and that target does not require
// `proto` or `bytes_1`. `ci/perf/sides.py` follows this `#[path]` like any other module.
#[path = "perf/execute.rs"]
mod execute;

use std::{
  hint::black_box,
  time::{Duration, Instant},
};

use perf::{Reading, Request, Size, WORKLOADS, Workload};

/// How long one timed batch should take. Long enough that `Instant`'s own resolution and the
/// call overhead are noise beside it, short enough that the whole binary is a couple of seconds.
const BATCH: Duration = Duration::from_millis(20);

/// The ceiling on the calibrated iteration count, so a workload that turns out to be far cheaper
/// than expected cannot turn one batch into a minute.
const MAX_ITERS: u64 = 100_000;

fn main() {
  // Control anchor for the structural `nm` check in `ci/perf/run.sh`: keeps `perf_marker` live
  // in the release binary so the check can prove the binary is not stripped.
  execute::perf_marker();
  let args: Vec<String> = std::env::args().skip(1).collect();
  // `perf`'s workloads, then the executor's: the order `--list` prints and the tables keep.
  let rows: Vec<&'static Workload> = WORKLOADS.iter().chain(execute::WORKLOADS).collect();
  match perf::request(&args, Some(rows.as_slice())) {
    Request::Measure { json, rounds } => clock(&rows, json, rounds.unwrap_or(5)),
    Request::List => perf::list(&rows),
    Request::Count {
      workload,
      size,
      iterations,
    } => count(workload, size, iterations),
  }
}

/// The count mode: `workload`'s region, `iterations` times at `size`, untimed.
///
/// The last line names what ran, `<name> <lo|hi> <n>`, so the script can refuse a run that did
/// something else. The script reads three values of `n` with one digit count, so the line is as
/// long at each of them, costs the same and cancels with the rest.
fn count(workload: &Workload, size: Size, iterations: u64) {
  perf::assert_doubling(workload);
  perf::warm_up();
  (workload.run)(size.of(workload), &mut |body: &mut dyn FnMut()| {
    for _ in 0..iterations {
      body();
    }
  });
  println!("{} {} {iterations}", workload.name, size.as_str());
}

/// The measuring mode: every one of `rows` at both sizes, by wall clock.
fn clock(rows: &[&'static Workload], destination: Option<String>, rounds: usize) {
  perf::warm_up();

  let readings: Vec<Reading> = rows
    .iter()
    .map(|&workload| {
      perf::assert_doubling(workload);
      Reading {
        name: workload.name,
        family: workload.family,
        lo_size: workload.lo,
        hi_size: workload.hi,
        lo: measure(workload.run, workload.lo, rounds),
        hi: measure(workload.run, workload.hi, rounds),
      }
    })
    .collect();

  perf::print_table("ns/iter", &readings);

  if let Some(path) = destination {
    let json = perf::emit_json("wall_clock", "ns", rounds, &readings);
    std::fs::write(&path, json).unwrap_or_else(|error| panic!("cannot write {path}: {error}"));
    println!("wall_clock: wrote {path}");
  }
}

/// Nanoseconds per run of the measured region: the fastest of `rounds` batches.
///
/// The iteration count is calibrated from one untimed run rather than fixed, because the workloads
/// here span four orders of magnitude and a count that suits the cheapest would take minutes on
/// the dearest. The count is per (workload, size) and is reported per iteration, so the base and
/// head sides remain comparable even where they calibrate to different counts.
fn measure(run: fn(usize, &mut perf::Region<'_>), size: usize, rounds: usize) -> f64 {
  let mut best = f64::INFINITY;
  run(size, &mut |body: &mut dyn FnMut()| {
    let probe = Instant::now();
    body();
    let single = probe.elapsed().as_nanos().max(1) as u64;

    let iters = (BATCH.as_nanos() as u64 / single).clamp(1, MAX_ITERS);

    for _ in 0..rounds {
      let started = Instant::now();
      for _ in 0..iters {
        body();
      }
      let elapsed = started.elapsed();
      black_box(&elapsed);
      let per_iter = elapsed.as_nanos() as f64 / iters as f64;
      if per_iter < best {
        best = per_iter;
      }
    }
  });
  best
}
