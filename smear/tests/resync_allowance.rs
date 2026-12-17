#![cfg(all(
  feature = "rowan_0_17",
  feature = "parser",
  feature = "test-support",
  feature = "std"
))]

//! The recovery scan allowance — smear issue #168.
//!
//! `recover::unexpected`, `recover::resync_to` and `recover::resync_to_closing` each scan through
//! `sync_balanced`, whose no-match exit rewinds the whole scan; the caller then advances one token
//! and asks again, so a tail with no restart point is walked once per token in it.
//! `lossless/recover.rs`'s `scan_allowance_exhausted`, which every recovery call reads through
//! `allowances`, bounds the waste. This file is that guard's gate.
//!
//! # Why the linearity assertions are on `spent` and not on the clock
//!
//! The defect was first measured on a machine at load average 54, where the same parse varied
//! 1.6× between runs — a wall-clock ratio gate would fail for the reason the box was busy rather
//! than for the reason the parser regressed. `scan_allowance::peak_spent` is
//! `TokenBudgetTally::spent` at the last recovery call: the produce-event count the guard is
//! denominated in, deterministic and machine-independent, and the quantity that actually grows
//! quadratically. Times are printed beside it for a human, and asserted on by nothing.
//!
//! # What the identity test does and does not establish
//!
//! The diagnostic counts it pins were recorded **before** the guard existed, from an unfused
//! build, so they are an oracle rather than a photograph of the current implementation. The full
//! `format!("{:#?}", syntax())` A/B — fuse on against fuse off, byte-identical on all five shapes
//! — was run at design time and cannot be re-run from a tree that has only one of those builds in
//! it. What is checkable here is the pre-guard diagnostic count and the lossless text, and that is
//! what is checked.

#[cfg(any(feature = "graphql", feature = "graphqlx"))]
use smear::parser::lossless::recover::scan_allowance;
#[cfg(any(feature = "graphql", feature = "graphqlx"))]
use std::time::Instant;

/// One dialect's row in `every_refusal_commits_at_least_one_item`: a label, its document root, and
/// the junk alphabet that drives recovery there.
///
/// It used to carry a fourth field, an "atom that burns the allowance", with `00` as GraphQLx's.
/// That was wrong — `0000…` coalesces into one number token — and the field is gone because this
/// test does not need one: junk alone drives refusals in both dialects and reads identically.
///
/// # There is no lexer burn to carry any more, in either dialect
///
/// A burn needed `spent` to move while the tally did not. That gap was the success-only charge in
/// `smear-lexer`'s `tt_hook_and_then` family, and smear issue #183 closed it: every lossless rule
/// is charged when it is **attempted**, so an error lexeme moves both counters and no atom of any
/// length opens a gap. The survey this paragraph used to record — GraphQL's `-` reading
/// `spent = 80 001` against `committed = 60 000`, GraphQLx's `-.5` reading 20 040 against 39 — now
/// reads `spent = committed + 1` for every one of them.
///
/// `an_error_run_no_longer_burns_the_scan_allowance` is the pin on that, and it is where those
/// atoms still live: running the ones that *used* to burn is what proves they no longer do. The
/// burn that remains is exception 1, re-lexing, which belongs to `sync_balanced` rather than to a
/// token grammar and is therefore the same in both dialects.
#[cfg(any(feature = "graphql", feature = "graphqlx"))]
type Cell = (
  &'static str,
  fn(&str) -> (usize, usize),
  &'static [&'static str],
);

/// One dialect's row in `an_error_run_no_longer_burns_the_scan_allowance`: a label, its document
/// root, the atom that used to be charged to `spent` and never committed, and the junk that then
/// reaches recovery.
///
/// Unlike [`Cell`] this one carries that atom, because the test it feeds is the one that runs the
/// former burn and measures its absence. GraphQL's is `-`; GraphQLx's is `-.5`, whose
/// missing-integer-part rule routed through `tt_hook_and_then_into_errors` and returned `Err` even
/// when its suffix check passed.
#[cfg(any(feature = "graphql", feature = "graphqlx"))]
type DensityCell = (
  &'static str,
  fn(&str) -> (usize, usize),
  &'static str,
  &'static [(&'static str, usize)],
);

/// A parse reduced to the three facts every test here reads.
#[cfg(any(feature = "graphql", feature = "graphqlx"))]
struct Run {
  diagnostics: usize,
  covered: usize,
  peak_spent: usize,
  peak_committed: usize,
  refusals: usize,
  seconds: f64,
}

#[cfg(any(feature = "graphql", feature = "graphqlx"))]
fn run(root: fn(&str) -> (usize, usize), src: &str) -> Run {
  scan_allowance::reset();
  let started = Instant::now();
  let (diagnostics, covered) = root(src);
  let seconds = started.elapsed().as_secs_f64();
  Run {
    diagnostics,
    covered,
    peak_spent: scan_allowance::peak_spent(),
    peak_committed: scan_allowance::peak_committed(),
    refusals: scan_allowance::refusals(),
    seconds,
  }
}

#[cfg(any(feature = "graphql", feature = "graphqlx"))]
macro_rules! roots {
  ($($name:ident => $path:path),+ $(,)?) => {
    $(
      fn $name(src: &str) -> (usize, usize) {
        let parse = $path(src);
        (
          parse.diagnostics().len(),
          parse.syntax().text().to_string().len(),
        )
      }
    )+
  };
}

#[cfg(feature = "graphql")]
roots! {
  gql_document => smear::parser::graphql::lossless::parse_document,
  gql_type_system => smear::parser::graphql::lossless::parse_type_system_document,
  gql_executable => smear::parser::graphql::lossless::parse_executable_document,
}

#[cfg(feature = "graphqlx")]
roots! {
  gqlx_document => smear::parser::graphqlx::lossless::parse_document,
  gqlx_type_system => smear::parser::graphqlx::lossless::parse_type_system_document,
  gqlx_executable => smear::parser::graphqlx::lossless::parse_executable_document,
}

/// The `*_with_limits` twin of a root, taking the ceiling `the_with_limits_doors_reach_the_same_guard`
/// varies.
#[cfg(any(feature = "graphql", feature = "graphqlx"))]
macro_rules! limited_roots {
  ($($name:ident => $path:path),+ $(,)?) => {
    $(
      fn $name(src: &str, depth: usize) -> (usize, usize) {
        let parse = $path(
          src,
          smear::lexer::limits::LosslessLimits::with_max_nesting_depth(depth),
        );
        (
          parse.diagnostics().len(),
          parse.syntax().text().to_string().len(),
        )
      }
    )+
  };
}

#[cfg(feature = "graphql")]
limited_roots! {
  gql_document_with_limits => smear::parser::graphql::lossless::parse_document_with_limits,
}

#[cfg(feature = "graphqlx")]
limited_roots! {
  gqlx_document_with_limits => smear::parser::graphqlx::lossless::parse_document_with_limits,
}

/// The `*_with_limits` twin of a root that keeps every record its parse makes, with a `roots!`
/// root's signature: for a cell that counts more diagnostics than the default ceiling on kept
/// diagnostics lets a parse keep.
#[cfg(any(feature = "graphql", feature = "graphqlx"))]
macro_rules! every_record_roots {
  ($($name:ident => $path:path),+ $(,)?) => {
    $(
      fn $name(src: &str) -> (usize, usize) {
        let parse = $path(
          src,
          smear::lexer::limits::LosslessLimits::new().with_max_diagnostics(usize::MAX),
        );
        (
          parse.diagnostics().len(),
          parse.syntax().text().to_string().len(),
        )
      }
    )+
  };
}

#[cfg(feature = "graphql")]
every_record_roots! {
  gql_document_keeping_every_record =>
    smear::parser::graphql::lossless::parse_document_with_limits,
}

#[cfg(feature = "graphqlx")]
every_record_roots! {
  gqlx_document_keeping_every_record =>
    smear::parser::graphqlx::lossless::parse_document_with_limits,
}

/// What `max_tokens_does_not_bound_the_work_the_scan_allowance_does` reads off one parse.
///
/// `items` is the token count of the tree the parse produced. Under no ceiling that is the
/// document's own lexical size — a lossless parse keeps every lexeme it cannot understand, so
/// nothing is missing from the tree — and under a ceiling it is where the lex stopped. The test
/// needs both readings of the same document, which is why the door below takes an `Option` rather
/// than a number.
#[cfg(any(feature = "graphql", feature = "graphqlx"))]
struct Budgeted {
  spent: usize,
  committed: usize,
  refusals: usize,
  items: usize,
}

/// A root under a **token** ceiling, or under none: `limited_roots`'s twin on the other axis of
/// `LosslessLimits`.
///
/// It reports `Budgeted` rather than `Run` because the quantity under test is the tree's lexeme
/// count, which no other cell in this file reads, and because the ceiling has to be absent for one
/// of the two parses it drives.
#[cfg(any(feature = "graphql", feature = "graphqlx"))]
macro_rules! budgeted_roots {
  ($($name:ident => $path:path),+ $(,)?) => {
    $(
      fn $name(src: &str, max_tokens: Option<usize>) -> Budgeted {
        let limits = smear::lexer::limits::LosslessLimits::default();
        let limits = match max_tokens {
          Some(max) => limits.with_max_tokens(max),
          None => limits,
        };
        scan_allowance::reset();
        let parse = $path(src, limits);
        Budgeted {
          spent: scan_allowance::peak_spent(),
          committed: scan_allowance::peak_committed(),
          refusals: scan_allowance::refusals(),
          items: parse
            .syntax()
            .descendants_with_tokens()
            .filter(|element| element.as_token().is_some())
            .count(),
        }
      }
    )+
  };
}

#[cfg(feature = "graphql")]
budgeted_roots! {
  gql_document_under_token_budget => smear::parser::graphql::lossless::parse_document_with_limits,
}

#[cfg(feature = "graphqlx")]
budgeted_roots! {
  gqlx_document_under_token_budget => smear::parser::graphqlx::lossless::parse_document_with_limits,
}

/// Every enabled dialect's mixed-document root, labelled.
///
/// The list a test uses when its property needs no measured constant and no per-dialect table —
/// only "run this on whatever dialects are compiled". Empty is impossible in practice and asserted
/// against by each caller, because a row with no dialect would pass every test below vacuously.
#[allow(clippy::vec_init_then_push)]
#[cfg(any(feature = "graphql", feature = "graphqlx"))]
fn document_roots() -> Vec<Root> {
  let mut roots: Vec<Root> = Vec::new();
  #[cfg(feature = "graphql")]
  roots.push(("gql", gql_document));
  #[cfg(feature = "graphqlx")]
  roots.push(("gqlx", gqlx_document));
  roots
}

/// A labelled document root: what [`document_roots`] yields.
#[cfg(any(feature = "graphql", feature = "graphqlx"))]
type Root = (&'static str, fn(&str) -> (usize, usize));

/// One census shape at one root, doubled twice.
///
/// The ratio is `peak_spent(2n) / peak_spent(n)`. Linear is 2; the defect measured 4.0 on every
/// one of these. The gate sits at 2.6, which is where #168's report put it: far enough above 2 to
/// absorb the constant terms a small document carries, far enough below 4 that a reintroduced
/// rescan cannot hide under it.
#[cfg(any(feature = "graphql", feature = "graphqlx"))]
fn assert_linear(root_name: &str, root: fn(&str) -> (usize, usize), unit: &str) {
  const N: usize = 2_000;
  let small = run(root, &unit.repeat(N));
  let large = run(root, &unit.repeat(N * 2));
  assert_eq!(
    small.covered,
    unit.repeat(N).len(),
    "{root_name}/{unit:?}: the lossless guarantee broke, so the number below is not a number for \
     this document"
  );
  assert_eq!(
    large.covered,
    unit.repeat(N * 2).len(),
    "{root_name}/{unit:?}"
  );
  // A ratio over two numbers that are both ~0 is 1.00 and proves nothing. This shape has to
  // actually drive recovery at this root for the gate below to be a gate: the quantity it reads
  // is `spent` at a recovery call, and a root that never calls one reports 0 — or 1, if a single
  // call happened before anything was lexed. The floor is two orders of magnitude under the
  // smallest genuinely-recovering reading (36 047) and two above the vacuous one.
  assert!(
    small.peak_spent > 10_000 && large.peak_spent > 10_000,
    "{root_name}/{unit:?}: peak spend was {} / {}, so recovery barely ran and the ratio below \
     would pass vacuously. Either this shape stopped reaching the helpers at this root, or this \
     root has no resync site and the shape belongs in \
     `the_graphql_executable_root_does_not_resynchronise` instead.",
    small.peak_spent,
    large.peak_spent
  );
  let ratio = large.peak_spent as f64 / small.peak_spent as f64;
  println!(
    "  {root_name:<16} {:<14} spent {:>9} -> {:>9}  x{ratio:.2}   ({:.1}ms -> {:.1}ms, refusals \
     {} -> {})",
    format!("{unit:?}"),
    small.peak_spent,
    large.peak_spent,
    small.seconds * 1e3,
    large.seconds * 1e3,
    small.refusals,
    large.refusals
  );
  assert!(
    ratio < 2.6,
    "{root_name}/{unit:?}: lexer items produced grew x{ratio:.2} for a doubled input \
     ({} -> {}). Recovery is scanning a tail more than a bounded number of times again — see \
     `scan_allowance_exhausted` in smear-parser/src/lossless/recover.rs.",
    small.peak_spent,
    large.peak_spent
  );
}

/// The census from #168: the junk alphabets that defeat each helper's restart predicate.
///
/// `! ` and `@ ( ) ` are `unexpected`'s — punctuation the wide `is_sync_point` set does not name,
/// with `(` the one opener that is not in it. `[ type ] ` is `resync_to`'s alone: `[` **is** a sync
/// point, so `unexpected` stays at a zero-skip while every definition head sits at depth 1.
/// `( type ) ` is both at once. The executable roots take a keyword their own dispatcher accepts.
#[test]
#[cfg(feature = "graphql")]
fn every_graphql_census_shape_stays_linear() {
  println!("\n== GraphQL ==");
  for unit in ["! ", "@ ( ) ", "[ type ] ", "( type ) "] {
    assert_linear("gql/document", gql_document, unit);
    assert_linear("gql/type-system", gql_type_system, unit);
  }
  // Only the two `unexpected`-shaped units. The resync-shaped ones are inert at this root and
  // are pinned as such below.
  for unit in ["! ", "@ ( ) "] {
    assert_linear("gql/executable", gql_executable, unit);
  }
}

/// GraphQL's executable root has no `resync_to_definition` call site, and must not gain one.
///
/// It matches `depth::root_turn`'s verdict like the other five document roots, but returns `Err`
/// on both non-`Parsed` arms instead of calling `resync_to_definition` on the third, so #168's
/// resync-shaped witnesses — a definition head parked at
/// depth 1 — never reach a scan here at all: the `Err` leaves the loop, `drain_unless_stopped`
/// takes the tail in one pass, and the parse reports the two diagnostics it already had.
///
/// That is why the same units put its GraphQLx twin at ×4.1 before the allowance landed and left
/// this root at ×2.0. A change that "makes the two dialects symmetrical" adds a quadratic here;
/// this test is what makes such a change arrive as a failure rather than as a slowdown.
#[test]
#[cfg(feature = "graphql")]
fn the_graphql_executable_root_does_not_resynchronise() {
  println!("\n== the exemption: GraphQL's executable root propagates ==");
  // One unit per head this root accepts, and **only** heads it accepts. `[ type ] ` looks like
  // the same probe and is not: `type` is not an executable definition head, so the dispatcher
  // routes it to `recover::unexpected` and never reaches a failing definition — it measures the
  // other helper, at 23 999 items, and is covered by the linearity test above instead. The
  // property here is that no *resync* runs, so the witness has to be a head that gets far enough
  // to fail.
  for unit in [
    "[ query ] ",
    "[ mutation ] ",
    "[ subscription ] ",
    "[ fragment ] ",
    "( query ) ",
  ] {
    let src = unit.repeat(4_000);
    let got = run(gql_executable, &src);
    assert_eq!(got.covered, src.len(), "{unit:?}");
    assert_eq!(
      got.refusals, 0,
      "{unit:?}: the allowance engaged at a root that is not supposed to scan here"
    );
    assert!(
      got.peak_spent <= 1,
      "{unit:?}: a recovery scan ran with {} items already produced. This root gained a \
       resynchronisation point — see `executable_document` in \
       smear-parser/src/graphql/lossless/executable.rs.",
      got.peak_spent
    );
    println!(
      "  {:<16} bytes={:<7} diagnostics={:<4} peak_spent={} refusals=0",
      format!("{unit:?}"),
      src.len(),
      got.diagnostics,
      got.peak_spent
    );
  }
}

#[test]
#[cfg(feature = "graphqlx")]
fn every_graphqlx_census_shape_stays_linear() {
  println!("\n== GraphQLx — `<`/`>` is the fourth pair, and `<` is not a sync point ==");
  for unit in ["! ", "@ ( ) ", "[ type ] ", "( type ) ", "< type > "] {
    assert_linear("gqlx/document", gqlx_document, unit);
    assert_linear("gqlx/type-system", gqlx_type_system, unit);
  }
  // GraphQLx's executable root *does* resynchronise — `executable.rs:361` — which is the
  // divergence `the_graphql_executable_root_does_not_resynchronise` pins from the other side.
  for unit in ["! ", "@ ( ) ", "[ fragment ] ", "< query > "] {
    assert_linear("gqlx/executable", gqlx_executable, unit);
  }
}

/// A module whose items all fail, where no skip the body makes finds an item to restart at.
///
/// `{ type } ` is the body's own census shape, as `[ type ] ` is the root's. The `{` starts no
/// item and is junk; the `type` names nothing and fails at the `}` behind it. Every skip the body
/// then makes balances braces, so each later `type` stands at depth one where the restart
/// predicate is never asked, and the skip runs to the end of the text, finds nothing and rewinds.
/// That is a walk of the tail for every item in it, which the allowance bounds here as it does at
/// the root: the body's skip reads the same meter through the same guard.
///
/// A prefix opens the module, so this is its own doubling rather than a row of
/// [`assert_linear`]'s, with that function's floor and its gate.
#[test]
#[cfg(feature = "graphqlx")]
fn a_module_whose_items_all_fail_stays_linear() {
  const N: usize = 2_000;
  const UNIT: &str = "{ type } ";
  let module = |items: usize| -> String { format!("mod m {{ {}", UNIT.repeat(items)) };
  let roots: [Root; 2] = [
    ("gqlx/document", gqlx_document),
    ("gqlx/type-system", gqlx_type_system),
  ];
  for (root_name, root) in roots {
    let (small_src, large_src): (String, String) = (module(N), module(N * 2));
    let small = run(root, &small_src);
    let large = run(root, &large_src);
    assert_eq!(small.covered, small_src.len(), "{root_name}");
    assert_eq!(large.covered, large_src.len(), "{root_name}");
    assert!(
      small.peak_spent > 10_000 && large.peak_spent > 10_000,
      "{root_name}: peak spend was {} / {}, so the body's skip barely ran and the ratio below \
       would pass vacuously",
      small.peak_spent,
      large.peak_spent
    );
    let ratio = large.peak_spent as f64 / small.peak_spent as f64;
    println!(
      "  {root_name:<16} mod body       spent {:>9} -> {:>9}  x{ratio:.2}   (refusals {} -> {})",
      small.peak_spent, large.peak_spent, small.refusals, large.refusals
    );
    assert!(
      ratio < 2.6,
      "{root_name}: lexer items produced grew x{ratio:.2} for a module of twice the items \
       ({} -> {}). The body's skip is walking the tail once per failed item.",
      small.peak_spent,
      large.peak_spent
    );
    // The ratio is the guard's work only where the guard engaged: a parse it never refused a scan
    // in would read linear for a reason of its own.
    assert!(
      large.refusals > 0,
      "{root_name}: the allowance refused no scan over {} items",
      N * 2
    );
  }
}

/// Token **length** is an axis, and the first census had one value of it.
///
/// Every shape above is built from one-byte atoms, so all of them hold the parse's bytes and its
/// produce-events in near-lockstep — and a guard that divided one by the other looked sound over
/// the whole census. It was not. A GraphQL comment runs to end of line, so one produce-event can
/// carry as many bytes as the document likes: alternating a one-byte junk atom with an `L`-byte
/// comment grew committed bytes ~`L` per trip while the meter grew ~1, and the allowance outran it
/// by a factor of `L`. Measured on the byte-denominated guard, at `L = 1024`, `k = 4000`: **zero**
/// refusals, and the sqrt-scaled variant ran 64 MB in 106 189 ms, growing ×7.1 in time for every
/// ×4 in bytes.
///
/// So the assertion is not "still linear" — it is that **the meter does not move when only token
/// length moves**. At fixed `k` the parse commits the same number of items whatever the padding,
/// so `peak_spent` must be flat across `pad`; under the byte denominator it read 35 981 at
/// `pad = 0` and 8 011 993 at `pad = 1024`. Flatness is the property; linearity follows from it
/// and is checked too.
#[test]
#[cfg(any(feature = "graphql", feature = "graphqlx"))]
fn token_length_does_not_reopen_the_guard() {
  let roots = document_roots();
  assert!(!roots.is_empty(), "no dialect enabled");
  /// `k` copies of `atom` each followed by a comment carrying `pad` filler bytes.
  fn padded(atom: &str, k: usize, pad: usize) -> String {
    let comment = format!("#{}\n", "x".repeat(pad));
    let mut src = String::with_capacity(k * (atom.len() + comment.len()));
    for _ in 0..k {
      src.push_str(atom);
      src.push_str(&comment);
    }
    src
  }

  println!("\n== token length as an axis ==");
  for (dialect, root) in &roots {
    for atom in ["! ", "@ ( ) ", "[ type ] "] {
      const K: usize = 1_500;
      let mut readings = Vec::new();
      for pad in [0usize, 16, 256, 2_048] {
        let src = padded(atom, K, pad);
        let got = run(*root, &src);
        assert_eq!(got.covered, src.len(), "{dialect} {atom:?}/pad={pad}");
        assert!(
          got.refusals > 0,
          "{atom:?}/pad={pad}: the guard never engaged on a shape built to be quadratic. This is \
         the byte-denominated defect exactly: {} bytes committed against {} items, so a \
         denominator counting bytes would have paid for every scan.",
          src.len(),
          got.peak_committed
        );
        println!(
          "  {dialect:<5} {:<12} pad={pad:5} bytes={:9} spent={:8} committed={:7} refusals={:6} {:7.1}ms",
          format!("{atom:?}"),
          src.len(),
          got.peak_spent,
          got.peak_committed,
          got.refusals,
          got.seconds * 1e3
        );
        readings.push((pad, src.len(), got.peak_spent));
      }

      // Flatness. The committed item count at fixed `k` is the same whatever the padding — one
      // comment and one newline per copy, however long the comment is — so the meter must be too.
      let (_, _, base) = readings[0];
      for &(pad, bytes, spent) in &readings {
        let drift = spent as f64 / base as f64;
        assert!(
          (0.5..2.0).contains(&drift),
          "{atom:?}: padding the comments to {pad} bytes moved the meter x{drift:.2} \
         ({base} -> {spent}) while the committed item count did not move. The guard is being fed \
         a length-sensitive denominator again — it must count produce-events, not bytes. \
         (document was {bytes} bytes)"
        );
      }
    }
  }

  // And the shape the byte denominator made worst: padding scaled with the document, which is
  // where the two arms of `min(trips, factor * bytes_per_event)` cross.
  println!("  -- padding scaled with the document --");
  for (dialect, root) in &roots {
    let mut prev: Option<(usize, usize)> = None;
    for k in [500usize, 1_000, 2_000] {
      let src = padded("! ", k, k);
      let got = run(*root, &src);
      assert_eq!(got.covered, src.len(), "{dialect} k={k}");
      if let Some((pk, ps)) = prev {
        let ratio = got.peak_spent as f64 / ps as f64;
        assert!(
          ratio < 2.6,
          "{dialect}: padding scaled with the document grew the meter x{ratio:.2} for a x{} \
         document ({ps} -> {}). This is the axis the one-byte census could not see.",
          k / pk,
          got.peak_spent
        );
      }
      println!(
        "    {dialect:<5} k={k:5} pad={k:5} bytes={:9} spent={:8} committed={:7} refusals={:6} \
       {:7.1}ms",
        src.len(),
        got.peak_spent,
        got.peak_committed,
        got.refusals,
        got.seconds * 1e3
      );
      prev = Some((k, got.peak_spent));
    }
  }
}

/// Error density used to be the allowance's second exception. It is not one any more, and this is
/// the pin that says so.
///
/// tokora charges `spent` for every item the lexer produces, errors included. smear's tally did
/// not: `tt_hook_and_then` and `tt_hook_and_then_into_errors` incremented through
/// `Result::inspect`, which runs on `Ok` alone, and the rules routed through them include several
/// that never succeed — GraphQL's `-` and `+`, both dialects' `.` and `..`, and GraphQLx's
/// missing-integer-part float. A malformed document moved the numerator and not the denominator,
/// so the ratio inflated without bound — measured at **514** for one `!` per 256 `-`.
///
/// Both hooks now charge when the rule is **attempted** rather than when it succeeds (smear issue
/// #183, which is the same repair `max_tokens` needed to bound anything at all over malformed
/// input). An error run therefore moves both counters by one per lexeme and buys no allowance, and
/// what this test measures is that absence.
///
/// # What it measured before, kept as the contrast
///
/// Refusals continued while `k + c > FACTOR * c + floor`, so they stopped at
/// `c = (k - floor) / (FACTOR - 1)` committed items, and a junk run committing `m` items per
/// refusal took `(k - floor) / ((FACTOR - 1) * m)` of them. `burnt_prediction` below is still that
/// formula, and it is still printed — as the number this document would produce if the success-only
/// charge came back. The gate below is `refusals` staying at its `k = 0` reading while that number
/// climbs past ten thousand, which is a wider separation than the ±10% band the formula was pinned
/// to and fails for exactly one reason.
///
/// The `m` column is kept for the same reason. It is what broke the *previous* pin here — a
/// constant `beyond <= k / 8` derived from `! `, which commits a bang and a space per refusal
/// (`m = 2`), against a dense `!!!!` suffix that commits one and doubles the count at k = 33 000.
/// A future revision that re-derives a burn from one shape would be repeating that.
///
/// # Every record is kept
///
/// The cells read the document root through its `*_with_limits` door under no ceiling on kept
/// diagnostics. At `k` = 33 000 and 80 000 the error run alone is more errors than the default
/// ceiling, 32 768, lets a parse keep, and the gate that the run still reports, `diagnostics >= k`,
/// reads the records the parse kept.
#[test]
#[cfg(any(feature = "graphql", feature = "graphqlx"))]
#[allow(clippy::vec_init_then_push)]
fn an_error_run_no_longer_burns_the_scan_allowance() {
  const JUNK: usize = 120_000;

  /// Every cell below reads exactly **one** refusal more than its junk run does alone, at every
  /// `k` — flat, where the old regime climbed past ten thousand. What is under test is that
  /// scaling, not the last unit of it, so the gate carries room for a constant handful rather than
  /// pinning the 1 as a photograph.
  const REFUSAL_SLACK: usize = 4;

  /// `(k - floor) / ((FACTOR - 1) * m)` — what `k` error lexemes cost while the tally charged only
  /// on success. Nothing should reach it any more.
  fn burnt_prediction(k: usize, m: usize) -> f64 {
    k.saturating_sub(4_096) as f64 / (7.0 * m as f64)
  }

  // `m` is committed items per refusal: dense junk commits one, spaced junk commits two.
  let mut cells: Vec<DensityCell> = Vec::new();
  #[cfg(feature = "graphql")]
  cells.push((
    "gql",
    gql_document_keeping_every_record,
    "-",
    &[("!", 1), ("@", 1), (":", 1), ("! ", 2), ("@ ", 2)],
  ));
  #[cfg(feature = "graphqlx")]
  cells.push((
    "gqlx",
    gqlx_document_keeping_every_record,
    // The atom that used to burn here, kept because running it is how its absence is measured.
    // `-?(?&frac)(?&exp)?` routes through `tt_hook_and_then_into_errors`, whose handler returns
    // `Err` even when its suffix check passes, so it was charged to `spent` and never committed:
    // `spent = 20 040` against `committed = 39`. Both counters move now.
    "-.5",
    // `:` is absent for the reason it is absent in `Cell`: a run of colons lexes as `::` here, not
    // as the `:` the GraphQL cell runs.
    &[("!", 1), ("@", 1), ("=", 1), ("! ", 2), ("@ ", 2)],
  ));
  assert!(
    !cells.is_empty(),
    "no dialect is enabled, so this test would pass without checking anything"
  );

  println!("\n== error density: the exception that is gone ==");
  println!(
    "  {:<6} {:<8} {:>3} {:>8} {:>9} {:>9} {:>10} {:>8}",
    "dial", "junk", "m", "k", "refusals", "if burnt", "beyond", "spent-cmt"
  );
  for (dialect, root, burn, alphabet) in cells {
    for (junk, m) in alphabet {
      let (junk, m) = (*junk, *m);
      for k in [0usize, 1_000, 4_000] {
        // Below the floor the guard must not engage at all. This is the guarantee that matters for
        // a merely-malformed document, and it is an equality rather than a bound.
        let src = format!("{}{}1", burn.repeat(k), junk.repeat(3_000));
        let got = run(root, &src);
        assert_eq!(got.covered, src.len(), "{dialect} {junk:?} k={k}");
        assert_eq!(
          got.refusals, 0,
          "{dialect} {junk:?} k={k}: the guard engaged under SCAN_ALLOWANCE_FLOOR"
        );
        assert_eq!(
          got.diagnostics.saturating_sub(k),
          3,
          "{dialect} {junk:?} k={k}: recovery must be fully intact below the floor"
        );
      }
      // The junk run alone, which is what the error run is charged against. Reading it here rather
      // than assuming zero is what keeps the gate below a statement about the *burn* and not about
      // the junk: a junk alphabet whose own scans start refusing would otherwise read as a burn.
      let baseline = run(root, &format!("{}1", junk.repeat(JUNK)));
      for k in [20_000usize, 33_000, 80_000] {
        let src = format!("{}{}1", burn.repeat(k), junk.repeat(JUNK));
        let got = run(root, &src);
        assert_eq!(got.covered, src.len(), "{dialect} {junk:?} k={k}");
        let burnt = burnt_prediction(k, m);
        println!(
          "  {dialect:<6} {:<8} {m:>3} {k:>8} {:>9} {:>9.0} {:>10} {:>8}",
          format!("{junk:?}"),
          got.refusals,
          burnt,
          got.diagnostics.saturating_sub(k),
          got.peak_spent as i64 - got.peak_committed as i64
        );
        assert!(
          got.refusals <= baseline.refusals + REFUSAL_SLACK,
          "{dialect} {junk:?} k={k}: {} refusals against {} for the junk run on its own. The \
           leading run of {k} {burn:?} bought scan allowance, which means a lossless lexer rule is \
           charging the tally only when it succeeds again — `smear-lexer`'s hooks must charge on \
           the attempt (smear issue #183). The old regime put this at {burnt:.0}.",
          got.refusals,
          baseline.refusals
        );
        assert!(
          got.diagnostics >= k,
          "{dialect} {junk:?} k={k}: the error run stopped reporting, so this document is no \
           longer the error-dense one the gate above is about"
        );
      }
    }
  }
}

/// `m` — committed items per refusal — is at least one, so the guard always re-closes.
///
/// If a refusal could commit nothing the denominator would never move and the guard would latch,
/// which is the difference between a bounded degradation and a permanent one. It cannot:
/// `unexpected`'s no-progress fallback consumes exactly one token through `try_expect`, and a
/// consumed token is one the lexer produced *and* the tally counted, because error lexemes never
/// reach the parser — the scanner absorbs them into diagnostics on the way past.
///
/// The measurement is what says the floor of 1 is reached rather than approached, which is what
/// makes the worst case in `an_error_run_no_longer_burns_the_scan_allowance` the worst case. It
/// reads the **minimum gap between consecutive refusals**, not the average over the run: an
/// average of 1.008
/// is consistent with one zero-commit refusal among six thousand, and one is all it would take to
/// freeze the denominator.
#[test]
#[cfg(any(feature = "graphql", feature = "graphqlx"))]
#[allow(clippy::vec_init_then_push)]
fn every_refusal_commits_at_least_one_item() {
  println!("\n== committed items per refusal ==");
  // `vec![...]` cannot express this: each element is `#[cfg]`-conditional. The lint sees only two
  // consecutive pushes, hence the allow on the function.
  let mut cells: Vec<Cell> = Vec::new();
  #[cfg(feature = "graphql")]
  cells.push((
    "gql",
    gql_document,
    &["!", "! ", "@", ":", "=", "|", "&", "!@:=|&", "()", "( )"],
  ));
  #[cfg(feature = "graphqlx")]
  cells.push((
    "gqlx",
    gqlx_document,
    // `:` is deliberately absent and `*`, `+`, `-`, `=>` deliberately present. A run of colons
    // lexes as `::` in this dialect, a token GraphQL does not have, so it is not the `:` the
    // GraphQL row measures. The four that replace it are junk here and are tokens GraphQL does
    // not have.
    &[
      "!", "! ", "@", "=", "|", "&", "*", "+", "-", "=>", "!@:=|&", "()", "( )",
    ],
  ));
  assert!(
    !cells.is_empty(),
    "no dialect is enabled, so this test would pass without checking anything"
  );
  for (dialect, root, alphabet) in cells {
    for junk in alphabet {
      // Junk alone, with no sync point after it: every scan fails, and once the allowance is gone
      // every call refuses. No prefix of any kind — the failed scans are the whole mechanism, and
      // they belong to `sync_balanced` rather than to either token grammar, which is what lets the
      // two rows read identically. NOT because GraphQLx has no burn to offer: `-.5` is one,
      // `DensityCell` runs on it, and `Cell`'s own note records "GraphQLx has no atom that drives
      // the regime" as a generalisation this file already corrected once.
      let src = junk.repeat(6_000);
      let got = run(root, &src);
      assert_eq!(got.covered, src.len(), "{dialect} {junk:?}");
      assert!(
        got.refusals > 1,
        "{dialect} {junk:?}: {} refusals, so there is no gap to measure and this cell constrains \
         nothing",
        got.refusals
      );
      // The MINIMUM gap between two consecutive refusals, not the average over thousands of them.
      // An average cannot fail on a single zero-commit refusal, which is the only thing that would
      // freeze the denominator, so an average asserts almost nothing here.
      let min_gap = scan_allowance::min_commit_between_refusals()
        .expect("more than one refusal, so a gap exists");
      println!(
        "  {dialect:<5} {:<10} refusals={:6} committed={:7} min gap={min_gap} (avg {:.3})",
        format!("{junk:?}"),
        got.refusals,
        got.peak_committed,
        got.peak_committed as f64 / got.refusals as f64
      );
      assert!(
        min_gap >= 1,
        "{dialect} {junk:?}: two consecutive refusals with {min_gap} committed items between \
         them. At zero the denominator stops moving and the guard latches instead of clearing — \
         the degradation would be permanent rather than proportional to the error run."
      );
    }
  }
}

/// The guard re-opening cannot be turned back into superlinearity.
///
/// Self-clearing is what keeps the error-density cost proportional, and read from the other side it
/// is an invitation: alternate cheap commits with expensive failed scans and the allowance refills
/// on purpose. It cannot win, and the reason is the denominator rather than any property of the
/// shapes below — scanning is permitted only while `spent <= FACTOR * committed + floor`, and
/// `committed` can never exceed the number of items the document contains.
///
/// # Why this doubles instead of reading `spent / committed`
///
/// Because that ratio is not a work bound. The first version of this test asserted `ratio < 12.0`,
/// from 8.91 measured on four **error-free** constructions plus margin. On an error-dense one — the
/// axis this same file already carries — the identical metric read **73 -> 93 -> 109 -> 118**
/// across four doublings *while `spent` doubled at x1.99, x1.99, x2.00*. The work was exactly
/// linear and the metric grew 1.6x over the same range, so the gate would have failed with no
/// defect present: the numerator counted error lexemes the denominator did not.
///
/// That drift is gone — smear issue #183 made the lexer charge its tally on the attempt, so the
/// same four doublings read **8.0 / 8.0 / 8.0 / 8.0** now — and the instrument stays as it is. A
/// ratio parked at `SCAN_ALLOWANCE_FACTOR` restates the guard's own comparison instead of measuring
/// the work, and a threshold on it would again be a constant belonging to whichever shapes it was
/// read on.
///
/// Doubling the construction and watching the **numerator** is the mechanism. It is the same
/// instrument `assert_linear` uses on the census, and it carries no constant belonging to a shape.
#[test]
#[cfg(feature = "graphql")]
fn the_guard_cannot_be_refilled_into_superlinearity() {
  const BASE: usize = 2_000;
  const NAMES: [&str; 5] = [
    "burn then junk",
    "valid definition alternating with a burn unit",
    "20 valid definitions per junk burst",
    "a large commit, then a resync-quadratic tail",
    "error-dense junk (the axis the ratio form missed)",
  ];

  fn build(which: usize, k: usize) -> String {
    match which {
      0 => format!("{}{}1", "[ type ] ".repeat(k), "! ".repeat(k)),
      1 => "type T { f: Int } [ type ] ".repeat(k),
      2 => format!("{}[ type ] ", "type T { f: Int } ".repeat(20)).repeat(k / 20 + 1),
      3 => format!(
        "{}{}",
        "type T { f: Int } ".repeat(k * 4),
        "[ type ] ".repeat(k)
      ),
      // The error-density axis, which is what broke the ratio form.
      _ => format!(
        "{}{}",
        "! ".repeat(300),
        format!("{}!", "-".repeat(64)).repeat(k)
      ),
    }
  }

  println!("\n== alternating progress and scans, by doubling ==");
  for (which, name) in NAMES.iter().enumerate() {
    let small_src = build(which, BASE);
    let large_src = build(which, BASE * 2);
    let small = run(gql_document, &small_src);
    let large = run(gql_document, &large_src);
    assert_eq!(small.covered, small_src.len(), "{name}");
    assert_eq!(large.covered, large_src.len(), "{name}");
    assert!(
      small.peak_spent > 10_000 && large.peak_spent > 10_000,
      "{name}: peak spend {} / {}, too small for the ratio below to mean anything",
      small.peak_spent,
      large.peak_spent
    );
    let ratio = large.peak_spent as f64 / small.peak_spent as f64;
    println!(
      "  {name:<50} spent {:>9} -> {:>9}  x{ratio:.2}  refusals {} -> {}",
      small.peak_spent, large.peak_spent, small.refusals, large.refusals
    );
    assert!(
      ratio < 2.6,
      "{name}: doubling the construction grew the lexing x{ratio:.2} ({} -> {}). An alternating \
       shape is refilling the allowance faster than it costs, which puts the total back above \
       FACTOR * T.",
      small.peak_spent,
      large.peak_spent
    );
  }
}

/// What the guard can do to the output, bounded in **both** directions.
///
/// A refusal replaces one committed hole with the fallback's single `Error` node, trading the
/// hole's skipped-region note for whatever the fallback emits. Which way that nets is a property of
/// the junk run's *length*, not of the guard:
///
/// - a **long** run becomes many one-token `Error` nodes, each with its own report, so the count
///   goes **up**. The pinned falsifier is this case, at `+123`;
/// - a **one-token** run has its skipped-region note suppressed with no second token for a
///   replacement report to attach to, so the count goes **down**. `"[ type ] "xk` then `"! 1 "xn`
///   is this case, at `-242 / -543 / -843`.
///
/// The first version of this test asserted `fused >= unfused` and passed, because no census row was
/// chopped fine. That is the same blindness the numbers in this file were corrected for twice
/// already — here inside the gate written to bound the previous instance — so the assertion is now
/// the two-sided bound `|delta| <= refusals`, which is what the mechanism actually gives.
///
/// The oracle is **derived per unit**, not read off a neighbouring size: `[ type ] ` reports 2 and
/// `! 1 ` reports 3. `refusal_free_sizes_calibrate_the_oracle` is what keeps that honest.
#[test]
#[cfg(feature = "graphql")]
fn the_guard_changes_diagnostics_by_at_most_one_per_refusal() {
  println!("\n== output preservation, two-sided, over the census ==");
  let mut cases: Vec<(String, usize)> = vec![
    ("! ".repeat(2_000), 2_000),
    ("( ) ".repeat(2_000), 4_000),
    ("@ ( ) ".repeat(2_000), 6_000),
    ("[ type ] ".repeat(2_000), 4_000),
    ("( type ) ".repeat(2_000), 4_000),
    ("type T { f: Int } ".repeat(2_000), 0),
    (format!("{} type U {{ f: Int }}", "! ".repeat(3_000)), 2),
    (
      format!("{}{}1", "[ type ] ".repeat(6_000), "! ".repeat(3_000)),
      12_003,
    ),
  ];
  // The fine-chopped family, where the sign flips.
  for kn in [2_000usize, 4_000, 6_000] {
    cases.push((
      format!("{}{}", "[ type ] ".repeat(kn), "! 1 ".repeat(kn)),
      2 * kn + 3 * kn,
    ));
  }
  let mut saw_negative = false;
  for (src, unfused) in &cases {
    let got = run(gql_document, src);
    assert_eq!(
      got.covered,
      src.len(),
      "the lossless text must survive the guard"
    );
    let delta = got.diagnostics as i64 - *unfused as i64;
    saw_negative |= delta < 0;
    assert!(
      delta.unsigned_abs() as usize <= got.refusals,
      "|delta| = {} over {} refusals. Each refusal trades exactly one hole for one fallback node, \
       so the change cannot exceed the refusal count in either direction; more than that means \
       the guard is altering output somewhere other than the scan it declined.",
      delta.unsigned_abs(),
      got.refusals
    );
    if got.refusals == 0 {
      assert_eq!(
        got.diagnostics, *unfused,
        "the guard refused nothing and still changed the answer"
      );
    }
    println!(
      "  unfused={unfused:<7} fused={:<7} delta={delta:<6} refusals={:<7} bytes={}",
      got.diagnostics,
      got.refusals,
      src.len()
    );
  }
  assert!(
    saw_negative,
    "no case reported FEWER diagnostics than the unfused parser, so the fine-chopped family has \
     stopped exercising the direction this test exists to cover and the bound is only being \
     checked on one side again."
  );
}

/// The oracle above is derived, so this is what makes it an oracle.
///
/// `2k + 3n` has to be exact where the guard does not fire; if it is not, the deltas it produces
/// where the guard does fire are measuring the arithmetic rather than the guard.
#[test]
#[cfg(feature = "graphql")]
fn refusal_free_sizes_calibrate_the_oracle() {
  println!("\n== oracle calibration ==");
  for (k, n) in [(0usize, 50usize), (0, 200), (0, 2_000)] {
    let src = format!("{}{}", "[ type ] ".repeat(k), "! 1 ".repeat(n));
    let got = run(gql_document, &src);
    assert_eq!(got.refusals, 0, "k={k} n={n}: not a refusal-free size");
    assert_eq!(
      got.diagnostics,
      2 * k + 3 * n,
      "k={k} n={n}: the derived per-unit counts (2 for `[ type ] `, 3 for `! 1 `) no longer match \
       an unguarded parse, so every delta derived from them is wrong."
    );
    println!(
      "  k={k:5} n={n:5} diagnostics={} = 2k+3n, refusals=0",
      got.diagnostics
    );
  }
}

/// Encoding is an axis too, and the byte-denominated guard would have failed on it.
///
/// Every other shape in this file is pure ASCII, where one token is one byte and the two
/// denominators are indistinguishable. A comment full of 4-byte characters carries four times the
/// bytes for the same number of events — the same lever as the comment-length axis, reached
/// through the character set instead of through the length.
///
/// The assertion is equality, not a bound: the guard counts events, so changing only the encoding
/// must move **nothing**.
#[test]
#[cfg(any(feature = "graphql", feature = "graphqlx"))]
fn the_guard_is_blind_to_encoding() {
  const K: usize = 2_000;
  let roots = document_roots();
  assert!(!roots.is_empty(), "no dialect enabled");
  println!("\n== encoding ==");
  for (dialect, root) in &roots {
    let mut baseline: Option<(usize, usize, usize)> = None;
    // Twelve comment CHARACTERS in each, so the event counts are identical by construction and the
    // byte counts differ 16 / 40 / 52. Making the *bytes* equal instead would vary the character
    // set without varying the lever, and would pass against a byte denominator too.
    for (name, unit) in [
      ("ascii", format!("! #{}\n", "x".repeat(12))),
      ("3-byte chars", format!("! #{}\n", "\u{4E2D}".repeat(12))),
      ("4-byte chars", format!("! #{}\n", "\u{1F600}".repeat(12))),
    ] {
      let src = unit.repeat(K);
      let got = run(*root, &src);
      assert_eq!(got.covered, src.len(), "{dialect} {name}");
      let reading = (got.peak_spent, got.peak_committed, got.refusals);
      println!(
        "  {dialect:<5} {name:<14} bytes={:8} spent={:8} committed={:8} refusals={}",
        src.len(),
        reading.0,
        reading.1,
        reading.2
      );
      match baseline {
        None => baseline = Some(reading),
        Some(want) => assert_eq!(
          reading, want,
          "{dialect} {name}: changing only the character set moved the guard's readings. It counts \
           produce-events, so it must be blind to how many bytes each one spans — a reading that \
           moves here is a byte-denominated denominator returning."
        ),
      }
    }
  }
}

/// The `*_with_limits` doors reach the same guard as the default one.
///
/// #181 on this branch was exactly this omission — a census that covered the default doors and left
/// the `*_with_limits` ones out — so the axis is asserted rather than reasoned about. The ceiling
/// those doors carry is the recursion budget, which has nothing to do with the allowance; the point
/// is that "has nothing to do with" is the sentence #181 was written against.
///
/// # Why this one is dialect-generic where most of this file is not
///
/// Because it needs no measured constant. It compares a `*_with_limits` door against the default
/// door **on the same input**, so the expectation is equality rather than a number taken on
/// GraphQL — which is what lets it run on either dialect's row alone. Most of this file pins
/// GraphQL-measured values and cannot follow.
///
/// It is also this file's only reader of `Run::diagnostics` that is not GraphQL-shaped, which is
/// how the field stays live on the GraphQLx-only row. That row compiles under `-Dwarnings` in CI
/// and `dead_code` is an error there.
#[test]
#[cfg(any(feature = "graphql", feature = "graphqlx"))]
#[allow(clippy::vec_init_then_push)]
fn the_with_limits_doors_reach_the_same_guard() {
  #[allow(clippy::type_complexity)]
  let mut doors: Vec<(
    &str,
    fn(&str) -> (usize, usize),
    fn(&str, usize) -> (usize, usize),
  )> = Vec::new();
  #[cfg(feature = "graphql")]
  doors.push(("gql", gql_document, gql_document_with_limits));
  #[cfg(feature = "graphqlx")]
  doors.push(("gqlx", gqlx_document, gqlx_document_with_limits));
  assert!(
    !doors.is_empty(),
    "no dialect is enabled, so this test would pass without checking anything"
  );

  println!("\n== the `*_with_limits` doors ==");
  let src = "( type ) ".repeat(3_000);
  for (dialect, default_door, limited_door) in doors {
    let base = run(default_door, &src);
    assert!(
      base.refusals > 0,
      "{dialect}: the default door refused nothing, so the comparison below cannot see the guard"
    );
    let want = (
      base.peak_spent,
      base.peak_committed,
      base.refusals,
      base.diagnostics,
    );
    for depth in [8usize, 64, 256, 1_024] {
      scan_allowance::reset();
      let (diagnostics, covered) = limited_door(&src, depth);
      let got = (
        scan_allowance::peak_spent(),
        scan_allowance::peak_committed(),
        scan_allowance::refusals(),
        diagnostics,
      );
      assert_eq!(covered, src.len(), "{dialect} max_nesting_depth={depth}");
      assert_eq!(
        got, want,
        "{dialect} max_nesting_depth={depth} reached the allowance differently from the default \
         door. The recursion ceiling and the scan allowance are separate budgets; if raising one \
         moves the other, one of them is being read through the wrong cell."
      );
      println!(
        "  {dialect:<5} max_nesting_depth={depth:5} spent={} committed={} refusals={} diags={}",
        got.0, got.1, got.2, got.3
      );
    }
  }
}

/// `LosslessLimits::max_tokens` does not bound the work a parse does. This guard does, at eight
/// times the number the caller configured, and that is the pin.
///
/// # Why the ceiling does not hold what it looks like it holds
///
/// The tally it refuses past is a field of `LosslessLimits`, and `LosslessLimits` is
/// `Lexer::State` — the cell `sync_balanced` clones into its `ThroughEntry` and **restores** when
/// its scan finds no sync point. So a failed scan refunds every charge it made, the ceiling is
/// reached only by lexemes that survived, and `with_max_tokens(n)` stops the lex one lexeme past
/// its `n`th survivor while saying nothing about how many attempts produced them. The count a
/// rollback cannot refund is the input layer's `TokenBudgetTally::spent`, which is what
/// `scan_allowance::peak_spent` reads.
///
/// # What bounds the durable count instead
///
/// This guard, and the look-ahead meter beside it: no scan starts once
/// `spent - look_ahead_spent > FACTOR * committed + floor`, no look-ahead once `look_ahead_spent`
/// passes the same figure, and `committed` is that same rewindable tally, so a configured ceiling
/// enters the durable bound as `2 * (FACTOR * max_tokens + floor)`. The shapes below make no
/// look-ahead, since none has a definition header, so `look_ahead_spent` is zero on them and the
/// guard alone bounds them at `FACTOR * max_tokens + floor`. The cells below set `max_tokens` to
/// the document's **own**
/// lexical size — the most generous ceiling that is still a ceiling, and the one under which the
/// parse completes rather than truncating — and read 99 963 produce-events against a configured
/// 12 000.
///
/// # This cell's subject did not move under smear issue #193, and that was the decision
///
/// #193 asked whether `max_tokens` should be re-pointed at tokora's durable input-layer
/// `TokenBudget` or whether a second ceiling should appear beside it, and it named the hazard in
/// the second: two knobs that both sound like ceilings. The answer is the second one anyway,
/// because the two count different quantities — `max_tokens` counts lexemes a rewind kept,
/// `max_produce_events` counts every item the lexer handed back including a re-lex — and on this
/// very document they disagree by three orders of magnitude: 12 000 parses to the end under the
/// first and is refused after **four** committed lexemes under the second, because the first
/// recovery scan alone spends the budget.
///
/// So this pin stands unedited rather than being re-aimed or retired. What it measures —
/// *`max_tokens` is not a work bound, and the scan allowance is what bounds one* — is still true,
/// still the only bound an **unbudgeted** parse has, with the look-ahead meter beside it where a
/// definition header makes look-aheads, and still the default every consumer gets.
/// `smear/tests/durable_token_budget.rs` is the gate on the knob that *is* a work bound.
///
/// # The assertion is two-sided, and each half pins a different thing
///
/// The lower half, `FACTOR * max_tokens < spent`, is the finding: it reds if the durable count
/// ever comes back inside the configured number, which is what that knob's documentation claimed
/// before this cell existed. The upper half, `spent <= FACTOR * max_tokens + floor`, is the bound
/// on a document that makes no look-ahead: it reds if the multiplier grows. Neither is a
/// photograph — both are derived from the two constants, so a change to either in
/// `smear-parser/src/lossless/recover.rs` reds this with a message naming it.
///
/// # The ratio is the constants', not the document's
///
/// `spent / max_tokens` is `FACTOR + floor / max_tokens`, which is a statement about the guard.
///
/// **What the cells below run, and the only readings this file witnesses**: two shapes at two
/// sizes in each enabled dialect — `[ type ] ` at 12 000 and 24 000 lexemes, `! ` at the same two,
/// reaching both recovery helpers. They read **8.330 / 8.164** and **8.337 / 8.169**, identical in
/// GraphQL and GraphQLx. The size axis is what moves the number; the shape axis moves it by 0.1%.
///
/// **Off-gate, and labelled so because nothing here reproduces it.** Widening the shape axis to
/// #168's four census shapes at 12 000 lexemes reads 8.330 (`[ type ] `), 8.334 (`( type ) ` and
/// `@ ( ) `) and 8.337 (`! `); widening the size axis on `[ type ] ` to
/// 3 000 / 6 000 / 12 000 / 24 000 / 48 000 reads 9.320 / 8.655 / 8.330 / 8.164 / 8.082,
/// converging on `FACTOR` as the floor amortises. Both series were taken by hand against this
/// tree, and they are kept rather than deleted because a reader re-deriving the bound wants them —
/// but no cell here runs them, so they are a campaign measurement and not a witness. An earlier
/// revision quoted a fourth 12 000-lexeme value, 8.339, which no census shape in either dialect
/// produces.
///
/// Pinning 8.33 would have been a pin on a document of 12 000 lexemes; the two-sided bound is not.
///
/// # `peak_spent` is this parse's total, and the cell asserts what makes it one
///
/// It is `spent` at the **last recovery call**, so on its own it is blind to whatever is lexed
/// after that call. `committed + SETTLE >= items` closes the gap: the last recovery call landed
/// within a handful of lexemes of end of input, so there is nothing left for the reading to miss.
/// It measures `items - 2` on every cell.
///
/// # The control, because one lexeme of headroom is the whole difference
///
/// At `max_tokens = items - 2` the parse trips the ceiling, and the durable work stops with it:
/// the tree comes back carrying `max_tokens + 1` tokens and nothing beyond them. That is what
/// `control.items == items - 1` asserts, and it is the assertion that witnesses the cliff — a
/// token cannot be in the tree without having been lexed. Measured on `[ type ] ` x2000: **11 999**
/// tree tokens and 3 diagnostics under `max_tokens(11_998)`, against 12 000 tokens and 99 963
/// produce-events one lexeme higher. About 12 000 durable lexemes against 99 963 is a factor of
/// **8.3**, which is the allowance multiplier rather than anything about this shape.
///
/// **`control.spent` is not that number and must not be read as one**, which is the mistake an
/// earlier revision of this paragraph made: it read the 5 below as the work and concluded that the
/// control "refuses nothing and the recovery never runs". `peak_spent` samples `spent` at recovery
/// *decision points* only. The control's first `resync_to` happens at `committed = 4` and records
/// `spent = 5`; that scan is **permitted**, runs until the tally trips, and tokora's `skip_until`
/// takes its `Scan::Tripped` exit — which commits the scanned prefix at the durable frontier. No
/// later recovery call re-samples, so the reading stays at 5 while about 12 000 lexemes were
/// durably produced. `control.spent != 0` is itself the contradiction: only `record()` inside
/// `allowances` writes it. It is not shape-generic either — the `! ` cells read 1.
///
/// What survives from that paragraph is `control.refusals == 0`: a ceiling the parse trips bounds
/// the work outright, where the cells above measure a parse whose ceiling never trips. Without
/// that half the cell would read as "this shape is quadratic" rather than as "this ceiling is not
/// a work bound". `control.spent` is printed beside `control.items` as an instrument reading, and
/// asserted on by nothing.
#[test]
#[cfg(any(feature = "graphql", feature = "graphqlx"))]
#[allow(clippy::vec_init_then_push)]
fn max_tokens_does_not_bound_the_work_the_scan_allowance_does() {
  // `SCAN_ALLOWANCE_FACTOR` and `SCAN_ALLOWANCE_FLOOR`, which are `pub(crate)` in
  // `smear-parser/src/lossless/recover.rs` and cannot be imported from here. Copied rather than
  // approximated, because `LosslessLimits::max_tokens` now tells a caller to size a defence at
  // `8n + 4096` on a document that makes no look-ahead, and at twice that on one that does, and a
  // change to either constant has to red something that quotes it.
  const FACTOR: usize = 8;
  const FLOOR: usize = 4_096;
  // How far short of the document's last lexeme the final recovery call may sit — the slack that
  // makes `peak_spent` the parse's total rather than a sample of it. Measured at 2 everywhere.
  const SETTLE: usize = 4;

  #[allow(clippy::type_complexity)]
  let mut doors: Vec<(&str, fn(&str, Option<usize>) -> Budgeted)> = Vec::new();
  #[cfg(feature = "graphql")]
  doors.push(("gql", gql_document_under_token_budget));
  #[cfg(feature = "graphqlx")]
  doors.push(("gqlx", gqlx_document_under_token_budget));
  assert!(
    !doors.is_empty(),
    "no dialect is enabled, so this test would pass without checking anything"
  );

  // `(atom, repetitions, lexemes per repetition)`. The third field is not decoration: it is what
  // says the tree's token count is the document's own lexical size rather than whatever the parse
  // happened to materialise, which is the number every ceiling below is derived from.
  //
  // `[ type ] ` drives `resync_to` — its `type` is a definition head at depth 1, where the scan
  // never consults its predicate — and `! ` drives `unexpected`, whose wide sync set does not name
  // a bang. Two helpers, one guard, and the ratio does not tell them apart.
  let shapes: [(&str, usize, usize); 4] = [
    ("[ type ] ", 2_000, 6),
    ("[ type ] ", 4_000, 6),
    ("! ", 6_000, 2),
    ("! ", 12_000, 2),
  ];

  println!("\n== a token ceiling against the work it does not bound ==");
  println!(
    "  {:<6} {:<16} {:>7} {:>9} {:>9} {:>7} {:>9} {:>10} {:>10}",
    "dial", "shape", "max", "spent", "ceiling", "ratio", "refusals", "ctl-items", "ctl-spent"
  );
  for (dialect, door) in doors {
    for (atom, reps, per_rep) in shapes {
      let src = atom.repeat(reps);
      let unlimited = door(&src, None);
      let items = unlimited.items;
      assert_eq!(
        items,
        reps * per_rep,
        "{dialect} {atom:?} x{reps}: the unbudgeted tree carries {items} tokens where the document \
         has {} lexemes, so the ceiling below is not the document's own size and every number \
         derived from it is about something else",
        reps * per_rep
      );

      let got = door(&src, Some(items));
      assert_eq!(
        got.items, items,
        "{dialect} {atom:?} x{reps}: a ceiling equal to the document's own lexeme count truncated \
         the parse, so this cell is no longer about a budget the parse ran to completion under"
      );
      assert!(
        got.refusals > 0,
        "{dialect} {atom:?} x{reps}: the guard never engaged, so the readings below belong to a \
         parse that never re-lexed and the ceiling is not being tested at all"
      );
      assert!(
        got.committed + SETTLE >= items,
        "{dialect} {atom:?} x{reps}: the last recovery call sat at committed={} against {items} \
         lexemes, so `peak_spent` is a sample of this parse rather than its total and the bound \
         below is measured on the wrong quantity",
        got.committed
      );
      assert_eq!(
        got.spent, unlimited.spent,
        "{dialect} {atom:?} x{reps}: configuring max_tokens changed the parse's durable work. \
         That knob is the rewindable one and it never bounded this number; the durable ceiling \
         smear issue #193 added is `with_max_produce_events`, which is a second number rather \
         than a re-pointing of this one — so this reading must not move. \
         `smear/tests/durable_token_budget.rs` is the gate on the other knob"
      );
      assert!(
        FACTOR * items < got.spent,
        "{dialect} {atom:?} x{reps}: max_tokens({items}) held the durable count to {}, inside \
         {FACTOR}x its own number. Either the tally stopped being refunded by `sync_balanced`'s \
         rewind — in which case max_tokens IS a work bound now and its docs owe the new sentence — \
         or SCAN_ALLOWANCE_FACTOR fell below {FACTOR}.",
        got.spent
      );
      assert!(
        got.spent <= FACTOR * items + FLOOR,
        "{dialect} {atom:?} x{reps}: max_tokens({items}) let the durable count reach {}, past the \
         `FACTOR * committed + floor` this guard promises ({}). `LosslessLimits::max_tokens` tells \
         a caller to size a defence at 8n + 4096 on a document that makes no look-ahead, and that \
         sentence is now wrong.",
        got.spent,
        FACTOR * items + FLOOR
      );

      // One lexeme of headroom, and none of the above happens.
      let control = door(&src, Some(items - 2));
      assert_eq!(
        control.items,
        items - 1,
        "{dialect} {atom:?} x{reps}: a ceiling of {} did not stop the lex one lexeme past itself. \
         This is the control's durable-work reading and the only one it has: a token cannot be in \
         the tree without having been lexed, so the tree's size under a tripped ceiling IS the \
         work that survived. `control.spent` is not — it is a sample taken at the single recovery \
         call this parse makes, long before the tally trips",
        items - 2
      );
      assert_eq!(
        control.refusals, 0,
        "{dialect} {atom:?} x{reps}: the control refused scans, so a ceiling the parse trips no \
         longer bounds the work outright and the cell above is measuring a difference of degree"
      );

      println!(
        "  {dialect:<6} {:<16} {items:>7} {:>9} {:>9} {:>7.3} {:>9} {:>10} {:>10}",
        format!("{atom:?}x{reps}"),
        got.spent,
        FACTOR * items + FLOOR,
        got.spent as f64 / items as f64,
        got.refusals,
        control.items,
        control.spent
      );
    }
  }
}

/// What a token ceiling *does* bound: the lex stops one lexeme past it, on a rule that can only
/// fail as readily as on one that succeeds.
///
/// This is smear issue #183's acceptance pair. It lives here rather than beside the lexer because
/// the sentence it licenses is written on `LosslessLimits::max_tokens`, next to the durable bound
/// the cell above pins — and an unpinned measurement quoted in product documentation is prose.
///
/// Before #183 the two hooks wrapping a fallible rule charged through `Result::inspect`, which
/// runs on `Ok` alone. GraphQL's `-` is a rule that can only fail, so it charged nothing: 4 000 of
/// them parsed to the end at 4 001 diagnostics under a ceiling of 100, while 4 000 `!` — a rule
/// that succeeds — truncated at 2. The cheaper document to write was the one the ceiling could not
/// see.
///
/// Both truncate now. `-` stops at **101**, which is `max_tokens + 1`, and the check that stops it
/// is not this crate's. Every route charges before the rule runs, so lexeme 101 takes the tally to
/// 101; tokora's logos adapter then runs its **one post-scan `check()`** — placed outside the
/// `Ok`/`Err` split precisely because a callback may mutate `extras` and the item still arrive as
/// a lexer error — reads `tokens() > limitation()` and latches its poison flag, which is what
/// `max_tokens + 1` is counting. `smear-lexer`'s own pre-charge `check()` is belt-and-braces here:
/// starting from an untripped state it would first refuse at lexeme **102**, and the adapter has
/// poisoned one lexeme earlier. `!` is unchanged at 2, which is what makes the first number a
/// change of unit rather than a change of ceiling.
///
/// The `]` row is the witness for that sentence rather than an argument for it:
/// `decrease_recursion_depth_and_increase_token` runs **no check at all**, and it measures the
/// same 101. A refusal performed by the hook's own check could not be reached down that route.
///
/// # The rows are charge routes, not rules, and that distinction is the finding
///
/// #183's census enumerated the lossless **rules** and found every one routed through a charging
/// hook. Two charge sites are not rules, so it could not see them, and this is where they are
/// pinned:
///
/// - `cst_default_error` — the `error(TokenErrors, …)` callback both dialects install for input no
///   rule matches. `%` is the row: `%` x4000 under `max_tokens(100)` goes 101 -> 4001 with the
///   charge planted away, which is the fail-open #183 closed for `-`, `+` and `.`. This row runs
///   the GraphQL `&str` parser, so what it reaches is **that** callback and no other; the charge
///   is one shared line now and the four `the_graphql{,x}_{str,slice}_error_callback_charges_…`
///   cells below are the pin on each copy of it.
/// - `decrease_recursion_depth_and_increase_token` — the closing-bracket handler: `]`, `)` and
///   GraphQLx's `>` name it in their rules, and `}` reaches it through `close_brace`, which
///   counts the brace and then calls it. `]` and `}` are the rows, one for each way in. Unlike the
///   callback this route was already covered incidentally: planting its charge away also reds
///   `max_tokens_does_not_bound_the_work_the_scan_allowance_does` on `committed + SETTLE >= items`
///   (committed 9 999 against 12 000 lexemes) and `every_refusal_commits_at_least_one_item` on a
///   zero gap. Both messages are about where a recovery call sat, and neither names a charge. The
///   row is here so the route has one reading that does.
///
/// The census's first blind spot was durability — a charge a rollback refunds, which is the whole
/// of `max_tokens_does_not_bound_the_work_the_scan_allowance_does`. This is its second:
/// **coverage-of-rules is not coverage-of-routes.** A charge reached through an error callback, or
/// through a `#[token(…)]` attribute's own handler, is not an entry in a census of rules, and the
/// defence that costs least is a row here for each route.
#[test]
#[cfg(feature = "graphql")]
fn a_token_ceiling_stops_the_lex_one_lexeme_past_itself() {
  const CEILING: usize = 100;

  println!("\n== the token ceiling's own unit ==");
  // `(atom, diagnostics under CEILING, diagnostics under no ceiling, what a move here means)`.
  for (atom, capped, uncapped, meaning) in [
    (
      "-",
      CEILING + 1,
      4_001,
      "a lossless rule is charging the tally only when it succeeds again, which is smear issue \
       #183 — `smear-lexer`'s `tt_hook_and_then` family must charge on the attempt",
    ),
    (
      "!",
      2,
      4_000,
      "the reading #183 did NOT move has moved, so this pair is no longer the contrast between a \
       rule that can only fail and one that succeeds",
    ),
    (
      "%",
      CEILING + 1,
      4_001,
      "`cst_default_error` has stopped charging the tally. It is the `error(TokenErrors, …)` \
       callback, not a rule, so #183's rule census never covered it and this row is the only \
       thing that does — `smear-lexer/src/{graphql,graphqlx}/handlers/{str,slice}.rs`, four \
       copies, each calling `lexer.extras.increase_token()`",
    ),
    (
      "]",
      CEILING + 1,
      4_000,
      "`decrease_recursion_depth_and_increase_token` has stopped charging the tally. That route \
       runs no `check()` of its own, which is also why this row reading the same 101 as `-` is \
       what says the refusal is tokora's post-scan check rather than `smear-lexer`'s pre-charge \
       one",
    ),
    (
      "}",
      CEILING + 1,
      4_000,
      "a `}` has stopped being charged. Its rule names `close_brace`, which counts the brace and \
       then calls `decrease_recursion_depth_and_increase_token` for the charge: either \
       `close_brace` has stopped calling it, or the `}` rule names a handler that charges nothing",
    ),
  ] {
    let src = atom.repeat(4_000);
    let limited = smear::parser::graphql::lossless::parse_document_with_limits(
      &src,
      smear::lexer::limits::LosslessLimits::default().with_max_tokens(CEILING),
    );
    let free = smear::parser::graphql::lossless::parse_document(&src);

    assert_eq!(
      limited.syntax().text().to_string().len(),
      src.len(),
      "{atom:?}: a ceiling is not licence to drop text — the lossless guarantee holds under one"
    );
    assert_eq!(
      free.syntax().text().to_string().len(),
      src.len(),
      "{atom:?}: the lossless text must survive"
    );
    assert_eq!(
      limited.diagnostics().len(),
      capped,
      "{atom:?} x4000 under max_tokens({CEILING}) reports {} diagnostics rather than {capped}: \
       {meaning}.",
      limited.diagnostics().len()
    );
    assert_eq!(
      free.diagnostics().len(),
      uncapped,
      "{atom:?} x4000 with no ceiling reports {} diagnostics rather than {uncapped}, so the \
       ceiling above is being compared against a document that is not the one it was measured on",
      free.diagnostics().len()
    );
    println!(
      "  {atom:?} x4000: max_tokens({CEILING}) -> {capped} diagnostics, no ceiling -> {uncapped}"
    );
  }
}

/// Drives one lossless lexer to exhaustion and counts the items it produced.
///
/// tokora's logos adapter **latches**: the one post-scan `check()` that trips returns its error
/// as an item and every later `lex()` answers `None`. So this count is exactly the number of
/// lexemes the ceiling permitted, plus the refusal itself — `max_tokens + 1` when the ceiling is
/// reached, and the document's own lexeme count when it is not.
///
/// The ceiling is an `Option` for the reason [`Budgeted`]'s is: the property is a comparison
/// between the capped and the uncapped reading of the same document, so one of the two lexes must
/// have no ceiling at all.
#[cfg(any(feature = "graphql", feature = "graphqlx"))]
fn lex_items<'a, L>(src: &'a L::Source, max_tokens: Option<usize>) -> usize
where
  L: tokora::Lexer<'a, State: From<smear::lexer::limits::LosslessLimits>>,
{
  let limits = smear::lexer::limits::LosslessLimits::default();
  let limits = match max_tokens {
    Some(max) => limits.with_max_tokens(max),
    None => limits,
  };
  let mut lexer = L::with_state(src, limits.into());
  let mut items = 0usize;
  while lexer.lex().is_some() {
    items += 1;
  }
  items
}

#[cfg(feature = "graphql")]
fn gql_str_lexemes(src: &str, max_tokens: Option<usize>) -> usize {
  lex_items::<smear::lexer::graphql::lossless::LosslessLexer<'_, &str>>(src, max_tokens)
}

#[cfg(feature = "graphql")]
fn gql_slice_lexemes(src: &str, max_tokens: Option<usize>) -> usize {
  lex_items::<smear::lexer::graphql::lossless::LosslessLexer<'_, &[u8]>>(src.as_bytes(), max_tokens)
}

#[cfg(feature = "graphqlx")]
fn gqlx_str_lexemes(src: &str, max_tokens: Option<usize>) -> usize {
  lex_items::<smear::lexer::graphqlx::lossless::LosslessLexer<'_, &str>>(src, max_tokens)
}

#[cfg(feature = "graphqlx")]
fn gqlx_slice_lexemes(src: &str, max_tokens: Option<usize>) -> usize {
  lex_items::<smear::lexer::graphqlx::lossless::LosslessLexer<'_, &[u8]>>(
    src.as_bytes(),
    max_tokens,
  )
}

/// The `%` row above pins ONE copy of `cst_default_error`. The four cells below pin every copy.
///
/// # Why there are four `#[test]`s over this one body and not one `#[test]` over a table
///
/// Because the claim is per-copy, and so the *failure* has to be. The `%` row was added, and
/// planted red, on the claim that it covered the callback. That plant removed the charge from
/// **all four** copies at once, which establishes that the row is sensitive to something in that
/// set and nothing at all about the other three — and the row is `#[cfg(feature = "graphql")]`
/// and calls the GraphQL `&str` parser, so removing the charge from the GraphQL `[u8]` copy, or
/// from either GraphQLx copy, left it green while that public lexer surface processed unmatched
/// input with no regard for `max_tokens`. **A plant that removes N things at once proves
/// sensitivity to the set, not to each member of it.**
///
/// A table inside one `#[test]` would not have fixed that. The first row to trip aborts the test,
/// so a plant on the first copy says nothing about the other three either. Four `#[test]`s over
/// one checker is what makes "this copy stopped charging and the other three did not" a reading
/// the harness prints on its own.
///
/// # There is no `[u8]` parser door, and that is why these are lexer cells
///
/// `smear-parser` ships `parse_document{,_with_limits}` over `&str` and nothing else, in either
/// dialect, so two of the four copies are unreachable from the parser API. They are not
/// unreachable: `LosslessToken<&[u8]>` is public, `LosslessLexer<'_, &[u8]>` is the alias for
/// lexing it, and `max_tokens` is configured through `Lexer::with_state` exactly as the parser
/// doors configure it. Driving all four cells through the lexer keeps them like-for-like rather
/// than pinning two doors at one layer and two at another.
///
/// # What the two numbers are
///
/// Neither is read off the implementation. `4 000` is the document's own lexeme count — each
/// cell's `atom` is a rule of no grammar its dialect has, so each one is one unmatched lexeme — and
/// `CEILING + 1` is the unit
/// `a_token_ceiling_stops_the_lex_one_lexeme_past_itself` establishes and this file's header
/// derives: the charge lands before the check, so lexeme 101 takes the tally past 100 and
/// tokora's post-scan `check()` latches on it.
///
/// # The four independent plants
///
/// The charge is one shared line in `smear-lexer`'s `handlers::cst_default_error` now, and
/// removing it reds all four cells. Each copy was then planted **on its own**, by giving its
/// wrapper the body of its non-charging sibling `default_error` — the exact drift the
/// centralisation defends against — and each time the matching cell read 4 000 rather than 101
/// while the other three stayed green.
#[cfg(any(feature = "graphql", feature = "graphqlx"))]
fn a_copy_of_the_error_callback_charges(
  door: &str,
  atom: &str,
  lex: fn(&str, Option<usize>) -> usize,
) {
  const CEILING: usize = 100;
  const ATOMS: usize = 4_000;

  let src = atom.repeat(ATOMS);

  let uncapped = lex(&src, None);
  assert_eq!(
    uncapped, ATOMS,
    "{door}: {ATOMS} unmatched lexemes lexed to {uncapped} items with no ceiling, so the capped \
     reading below would be compared against a document that is not the one it was measured on"
  );

  let capped = lex(&src, Some(CEILING));
  assert_eq!(
    capped,
    CEILING + 1,
    "{door}: {ATOMS} unmatched lexemes under max_tokens({CEILING}) lexed to {capped} items rather \
     than {}. This copy of `cst_default_error` has stopped charging the tally — it is the \
     `error(TokenErrors, …)` callback rather than a rule, so #183's rule census never covered it, \
     and a copy that does not charge is a public lexer surface an untrusted document walks \
     straight past its own `max_tokens`.",
    CEILING + 1
  );

  println!(
    "\n  {door:<10} x{ATOMS}: max_tokens({CEILING}) -> {capped} items, no ceiling -> {uncapped}"
  );
}

/// `smear-lexer/src/graphql/handlers/str.rs`. See [`a_copy_of_the_error_callback_charges`]. Its atom
/// is `%`, which no GraphQL grammar has a rule for.
#[test]
#[cfg(feature = "graphql")]
fn the_graphql_str_error_callback_charges_the_token_ceiling() {
  a_copy_of_the_error_callback_charges("gql str", "%", gql_str_lexemes);
}

/// `smear-lexer/src/graphql/handlers/slice.rs`. See [`a_copy_of_the_error_callback_charges`]. Its
/// atom is `%`, which no GraphQL grammar has a rule for.
#[test]
#[cfg(feature = "graphql")]
fn the_graphql_slice_error_callback_charges_the_token_ceiling() {
  a_copy_of_the_error_callback_charges("gql slice", "%", gql_slice_lexemes);
}

/// `smear-lexer/src/graphqlx/handlers/str.rs`. See [`a_copy_of_the_error_callback_charges`]. Its
/// atom is `?`, which no GraphQLx grammar has a rule for: `%` is the dialect's remainder operator.
#[test]
#[cfg(feature = "graphqlx")]
fn the_graphqlx_str_error_callback_charges_the_token_ceiling() {
  a_copy_of_the_error_callback_charges("gqlx str", "?", gqlx_str_lexemes);
}

/// `smear-lexer/src/graphqlx/handlers/slice.rs`. See [`a_copy_of_the_error_callback_charges`]. Its
/// atom is `?`, which no GraphQLx grammar has a rule for: `%` is the dialect's remainder operator.
#[test]
#[cfg(feature = "graphqlx")]
fn the_graphqlx_slice_error_callback_charges_the_token_ceiling() {
  a_copy_of_the_error_callback_charges("gqlx slice", "?", gqlx_slice_lexemes);
}

/// The burnt twin of `lossless_document::a_resync_that_lands_on_a_definition_head_does_not_eat_it`.
///
/// `resync_to`'s refusal is four lines rather than one because the `None` arm and a zero-skip
/// `Some` mean different things there: a zero-skip sync says the restart point is the token **at
/// hand**, and taking the `None` arm eats it — `type T { a scalar S }` loses its
/// `ScalarTypeDefinition` that way. So a refused scan still answers the zero-skip question, with
/// `head_satisfies` instead of a walk.
///
/// # Why the unburnt pin does not cover this
///
/// It parses `type T { a scalar S }` on its own, where the allowance is wide open, so it takes the
/// `sync_balanced` path and never reaches `head_satisfies` at all. **A regression flipping that arm
/// to `false` passes the entire suite** — the arm exists only for the burnt regime, and nothing in
/// the suite composed a burn with junk stopping exactly on a definition head.
///
/// This is that composition: a burn that closes the guard, then the pin's own shape while it is
/// still closed. Planted to confirm it is separately covered rather than incidentally — with the
/// arm forced to `false`, this cell reds on the missing `ScalarTypeDefinition` while the unburnt
/// pin stays green, which is the pair that shows the two regimes are distinct.
///
/// # The burn is re-lexing now, and the shape had to change with it
///
/// It used to be `-` repeated: an error lexeme charged to `spent` and never to the tally, which is
/// the asymmetry `smear-lexer`'s hooks no longer have. Every lexeme is charged when the rule is
/// **attempted** now (smear issue #183), so an error run moves both counters and buys nothing —
/// `an_error_run_no_longer_burns_the_scan_allowance` is that property's own pin, and this cell read
/// **0 refusals** on the old construction the moment the repair landed.
///
/// What is left is exception 1, re-lexing, and it does not substitute for the old burn by itself.
/// The guard is a *rate limiter*: a scan that fails adds its whole length to `spent`, the refusals
/// that follow each commit an item, and the guard re-opens as soon as `spent <= FACTOR * committed
/// + floor`. A resync-quadratic prefix therefore sits at that boundary rather than above it —
/// `[ type ] ` repeated 6 000 times ahead of this pin refuses **11 937** scans and still arrives
/// here with the guard open, so the arm is not reached and the cell passes with it forced to
/// `false`. That is measured, and it is why `refusals() > 0` is not this cell's non-vacuity guard.
///
/// # What the construction below actually does
///
/// It puts one big failed scan immediately before the pin, so `spent` is high while `committed` is
/// still near zero:
///
/// 1. the leading bare `type` starts a definition, fails for want of a name, and calls `resync_to`
///    with the allowance untouched;
/// 2. that scan looks for a **depth-0 definition start** and there is none in the document — the
///    pin's own `type` is inside `[ … ]`, and `!` is not one — so it runs to end of input, finds
///    nothing, and rewinds. `spent` is now the whole document; `committed` is about two;
/// 3. that same call's `None` arm — the scan was permitted, it just found nothing — takes the
///    stray `[` as a one-token `Error`, and the loop parses `type T { a scalar S }` at depth 0 on
///    its next turn;
/// 4. `a` fails for want of a `:` and calls `resync_to` again — with `scalar` at hand and the
///    guard still shut, which is the arm.
///
/// The trailing `! ` run is there to make step 2's scan longer than `SCAN_ALLOWANCE_FLOOR`;
/// 6 000 of them is about 12 000 items against a floor of 4 096. Below the floor nothing refuses
/// and the cell goes vacuous — at 1 000 it does, measured.
#[test]
#[cfg(feature = "graphql")]
fn a_burnt_resync_that_lands_on_a_definition_head_still_does_not_eat_it() {
  use smear::parser::graphql::kinds::SyntaxKind as K;

  let tail = "type T { a scalar S }";
  let src = format!("type [ {tail} ] {}", "! ".repeat(6_000));
  scan_allowance::reset();
  let parse = smear::parser::graphql::lossless::parse_document(&src);
  let refusals = scan_allowance::refusals();
  let at_hand = scan_allowance::restart_points_at_hand_under_refusal();

  assert_eq!(
    parse.syntax().text().to_string(),
    src,
    "the lossless text must survive"
  );
  assert!(
    at_hand > 0,
    "`resync_to` never took its refused path with a restart point at hand, so this ran the \
     unburnt pin's path and covers nothing new — {refusals} refusals notwithstanding, which is \
     the reading that made the previous version of this cell vacuous. Either the leading failed \
     scan stopped being long enough to blow SCAN_ALLOWANCE_FLOOR, or something in the document \
     became a depth-0 definition start and let that scan succeed."
  );
  let kinds: Vec<K> = parse.syntax().descendants().map(|n| n.kind()).collect();
  assert!(
    kinds.contains(&K::ScalarTypeDefinition),
    "the definition the resync stopped at was eaten under a closed guard. `resync_to`'s refusal \
     arm must still answer the zero-skip question — `head_satisfies(is_restart_point)` — rather \
     than falling through to the consume-one `None` arm. Kinds: {kinds:?}"
  );
  println!(
    "\n== burnt zero-skip arm ==\n  bytes={} refusals={refusals} at-hand-under-refusal={at_hand} \
     ScalarTypeDefinition survives",
    src.len()
  );
}

/// The burnt zero-skip arm, on GraphQLx — the substrate arm is shared, the kind space is not.
///
/// Same property as the GraphQL twin above, and now the same construction byte for byte. It used
/// to be `-.5` here against `-` there, because the two dialects burnt on different lexemes; the
/// burn is a failed scan now (see the twin for what each part of it does), and a failed scan is a
/// property of `sync_balanced` rather than of a token grammar, so one shape drives both. The kind
/// spaces are still different enums, which is why this is a second test rather than a loop over
/// both.
#[test]
#[cfg(feature = "graphqlx")]
fn a_burnt_resync_on_graphqlx_also_does_not_eat_the_definition() {
  use smear::parser::graphqlx::kinds::SyntaxKind as K;

  let tail = "type T { a scalar S }";
  let src = format!("type [ {tail} ] {}", "! ".repeat(6_000));
  scan_allowance::reset();
  let parse = smear::parser::graphqlx::lossless::parse_document(&src);
  let refusals = scan_allowance::refusals();
  let at_hand = scan_allowance::restart_points_at_hand_under_refusal();

  assert_eq!(
    parse.syntax().text().to_string(),
    src,
    "the lossless text must survive"
  );
  assert!(
    at_hand > 0,
    "`resync_to` never took its refused path with a restart point at hand, so this ran the \
     unburnt path and covers nothing new — {refusals} refusals notwithstanding. See the GraphQL \
     twin for what each part of the construction is doing."
  );
  let kinds: Vec<K> = parse.syntax().descendants().map(|n| n.kind()).collect();
  assert!(
    kinds.contains(&K::ScalarTypeDefinition),
    "the definition the resync stopped at was eaten under a closed guard on GraphQLx. \
     `resync_to`'s refusal arm must still answer the zero-skip question — \
     `head_satisfies(is_restart_point)` — rather than falling through to the consume-one `None` \
     arm. Kinds: {kinds:?}"
  );
  println!(
    "\n== burnt zero-skip arm, graphqlx ==\n  bytes={} refusals={refusals} \
     at-hand-under-refusal={at_hand} ScalarTypeDefinition survives",
    src.len()
  );
}

/// The guard changed nothing on the shapes it governs.
///
/// Each count was measured on the unfused parser while #168 was being investigated, so it is an
/// oracle. They are all "one diagnostic per junk token", which is what these documents got before
/// the guard and what they get after it: a scan that was going to fail is refused, and refusing it
/// is a no-op on the output.
#[test]
#[cfg(feature = "graphql")]
fn the_guard_did_not_change_the_answer() {
  const N: usize = 2_000;
  println!("\n== identity against the pre-guard counts ==");
  for (unit, per_unit) in [
    ("! ", 1),
    ("( ) ", 2),
    ("@ ( ) ", 3),
    ("[ type ] ", 2),
    ("( type ) ", 2),
  ] {
    let src = unit.repeat(N);
    let got = run(gql_document, &src);
    assert_eq!(
      got.covered,
      src.len(),
      "{unit:?}: the tree's text is no longer the source"
    );
    assert_eq!(
      got.diagnostics,
      N * per_unit,
      "{unit:?}: {} diagnostics against the {} this document produced before the allowance \
       existed. The guard is meant to refuse scans that were going to fail, which changes no \
       output; a different count means it refused one that was going to succeed.",
      got.diagnostics,
      N * per_unit
    );
    println!(
      "  {:<12} diagnostics={:<6} covered={:<7} refusals={}",
      format!("{unit:?}"),
      got.diagnostics,
      got.covered,
      got.refusals
    );
  }
}

/// An honest document never reaches the guard.
///
/// The corpus is this repository's own fixtures plus the densest token streams that can be built —
/// every byte its own token, which is where the one-item-per-byte ceiling the factor is calibrated
/// against is actually *reached* rather than approached.
#[test]
#[cfg(feature = "graphql")]
fn an_honest_corpus_never_reaches_the_guard() {
  println!("\n== honest corpus ==");
  let mut checked = 0usize;
  for dir in ["tests/fixtures/executables", "tests/fixtures/schemas"] {
    let listing = std::fs::read_dir(dir)
      .unwrap_or_else(|e| panic!("the fixture corpus is this test's whole population: {dir}: {e}"));
    for entry in listing.flatten() {
      let path = entry.path();
      if path.extension().and_then(|s| s.to_str()) != Some("graphql") {
        continue;
      }
      let Ok(src) = std::fs::read_to_string(&path) else {
        continue;
      };
      if src.is_empty() {
        continue;
      }
      let got = run(gql_document, &src);
      assert_eq!(got.covered, src.len(), "{}", path.display());
      assert_eq!(
        got.refusals,
        0,
        "{}: the allowance refused {} scans on a repository fixture. Either the factor is too low \
         or something in the parser started re-lexing.",
        path.display(),
        got.refusals
      );
      checked += 1;
    }
  }
  assert!(
    checked > 100,
    "only {checked} fixtures were read; the corpus this test asserts over has gone missing"
  );

  for (name, src) in [
    ("dense `1 1 1 ...`", "1 ".repeat(20_000)),
    ("dense `$a $a ...`", "$a ".repeat(20_000)),
    ("dense `,,,,` (all trivia)", ",".repeat(20_000)),
    (
      "alias probe declines",
      format!("{{ {} }}", "a ".repeat(20_000)),
    ),
    (
      "alias probe accepts",
      format!("{{ {} }}", "a: b ".repeat(20_000)),
    ),
    (
      "non-null probe accepts",
      format!("type T {{ {} }}", "f: Int! ".repeat(20_000)),
    ),
    (
      "comment-dense alias",
      format!("{{ {} }}", "a #c\n: b ".repeat(10_000)),
    ),
    (
      "one honest failed scan at the end",
      format!("{} type T {{ f: ", "type A { b: Int } ".repeat(2_000)),
    ),
    (
      "a long junk run before a real definition",
      format!("{} type U {{ f: Int }}", "! ".repeat(5_000)),
    ),
    // The denominator counts produce-events, so a document that is mostly *one* very long token
    // has very few of them. These are the shapes that would fire a guard whose denominator was
    // too small, the mirror of the byte-denominated defect.
    // Both of these end in a junk atom so that recovery actually runs: without it the document
    // parses clean, `peak_spent` reads 0 and the assertion below passes without testing anything.
    (
      "one 1 MB comment, then junk",
      format!("#{}\n{{ a }} !", "x".repeat(1_000_000)),
    ),
    (
      "one 1 MB block string, then junk",
      format!("{{ f(a: \"\"\"{}\"\"\") }} !", "x".repeat(1_000_000)),
    ),
    (
      "100 KB comments between definitions, then junk",
      format!(
        "{} !",
        format!("#{}\ntype T {{ f: Int }}\n", "x".repeat(100_000)).repeat(10)
      ),
    ),
    (
      "long comments between real definitions",
      "#cccccccccccccccccccccccccccccccccccccc\ntype T { f: Int }\n".repeat(2_000),
    ),
    (
      "a long comment run then a truncated definition",
      format!(
        "{} type T {{ f: ",
        "#cccccccccccccccccccccccccccccccccccccc\n".repeat(2_000)
      ),
    ),
  ] {
    let got = run(gql_document, &src);
    assert_eq!(got.covered, src.len(), "{name}");
    assert_eq!(
      got.refusals, 0,
      "{name}: the allowance refused {} scans on a document that is linear without it",
      got.refusals
    );
    println!(
      "  {name:<46} bytes={:<8} spent={:<8} committed={:<8} refusals=0{}",
      src.len(),
      got.peak_spent,
      got.peak_committed,
      if got.peak_spent == 0 {
        "   (parsed clean — reached no recovery call, so it constrains nothing)"
      } else {
        ""
      }
    );
  }
  println!("  {checked} fixtures, none reached the guard");
}

/// The one input the guard *does* answer differently, kept as a fact rather than a footnote.
///
/// It has to compose two predicates at two depths to exist at all: a resync-quadratic prefix
/// (`[ type ] ` — every definition head parked at depth 1, `[` keeping `unexpected` at a zero
/// skip) burns the allowance, and then a junk run whose only sync point is an `Int` — a sync point
/// that is **not** a definition start, so it cannot rescue the earlier resyncs — asks for a scan
/// that would legitimately have succeeded.
///
/// Unfused this document takes 6.3 s and reports 12 003 diagnostics; with the allowance it takes
/// ~40 ms and reports more, because the junk run past the burnt allowance becomes one `Error` node
/// per token instead of one hole. That is the direction `lossless/recover.rs` already prices as
/// the cheap one — *stopping early costs at most one extra `Error` node; stopping late costs a
/// subtree* — and the lossless text is unchanged either way.
///
/// The number below is pinned so that a change which *widens* the difference is visible. It is not
/// a number anything should be optimised toward.
#[test]
#[cfg(feature = "graphql")]
fn the_falsifier_is_a_known_difference() {
  const UNFUSED_DIAGNOSTICS: usize = 12_003;
  let src = format!("{}{}1", "[ type ] ".repeat(6_000), "! ".repeat(3_000));
  let got = run(gql_document, &src);
  assert_eq!(
    got.covered,
    src.len(),
    "the lossless text must survive the guard"
  );
  assert!(
    got.refusals > 0,
    "the falsifier stopped reaching the guard, so it no longer witnesses anything"
  );
  // Signed, because the direction is a property of the junk run's length rather than of the guard
  // — `the_guard_changes_diagnostics_by_at_most_one_per_refusal` carries the family where the same
  // mechanism nets NEGATIVE. This shape's run is long, so it nets positive.
  let delta = got.diagnostics as i64 - UNFUSED_DIAGNOSTICS as i64;
  println!(
    "\n== falsifier ==\n  bytes={} diagnostics={} (unfused {UNFUSED_DIAGNOSTICS}, delta {delta:+}) \
     refusals={} {:.1}ms",
    src.len(),
    got.diagnostics,
    got.refusals,
    got.seconds * 1e3
  );
  assert!(
    delta.unsigned_abs() as usize <= got.refusals,
    "|delta| = {} over {} refusals, which breaks the one-per-refusal bound the whole census is \
     held to.",
    delta.unsigned_abs(),
    got.refusals
  );
  assert!(
    (0..=400).contains(&delta),
    "the guard's divergence on this shape moved to {delta:+}, against the +123 recorded when the \
     event-denominated guard landed. Something made the allowance blow earlier or stay blown \
     longer — check that `scan_allowance_exhausted` is still re-derived per call rather than \
     latched. (An unqualified `>= unfused` used to stand here and was wrong in general: see the \
     two-sided test.)"
  );
}

/// The allowance's three readings at a parse's last recovery call, and the scans it refused.
///
/// Each reading only climbs through a parse, so each peak the instrument keeps is the last call's,
/// and `spent - look_ahead_spent` is the difference the guard read there.
#[cfg(any(feature = "graphql", feature = "graphqlx"))]
#[derive(Debug)]
struct Readings {
  spent: usize,
  look_ahead_spent: usize,
  committed: usize,
  refusals: usize,
}

/// `parse`'s answer, and what it left in the allowance's instrument.
#[cfg(any(feature = "graphql", feature = "graphqlx"))]
fn readings<T>(parse: impl FnOnce() -> T) -> (T, Readings) {
  scan_allowance::reset();
  let answer = parse();
  let readings = Readings {
    spent: scan_allowance::peak_spent(),
    look_ahead_spent: scan_allowance::peak_look_ahead_spent(),
    committed: scan_allowance::peak_committed(),
    refusals: scan_allowance::refusals(),
  };
  (answer, readings)
}

/// A dialect's document root and the label its messages name it by.
#[cfg(any(feature = "graphql", feature = "graphqlx"))]
type LabelledRoot = (&'static str, fn(&str) -> (usize, usize));

/// The type-system root of each dialect this build has, by label.
#[cfg(any(feature = "graphql", feature = "graphqlx"))]
#[allow(clippy::vec_init_then_push)]
fn type_system_roots() -> Vec<LabelledRoot> {
  let mut roots: Vec<LabelledRoot> = Vec::new();
  #[cfg(feature = "graphql")]
  roots.push(("gql", gql_type_system));
  #[cfg(feature = "graphqlx")]
  roots.push(("gqlx", gqlx_type_system));
  assert!(
    !roots.is_empty(),
    "no dialect is enabled, so a test over these roots would pass without checking anything"
  );
  roots
}

/// A look-ahead that finds nothing leaves the guard's two inputs where it found them: the
/// difference it reads, `spent - look_ahead_spent`, and `committed`. `spent` keeps what the
/// look-ahead lexed, which is what `look_ahead_spent` adds.
///
/// A directive definition makes a look-ahead at a location spelled like a keyword a root restarts
/// at, and nowhere else: the control spells the location `tipe`, which is reported and read the
/// same, a location misspelled, with no look-ahead. Behind the name stand a run of lexer errors and
/// a `:`, so the look-ahead lexes the run and finds no definition starting there. The rest of each
/// text is junk at the root, and the last recovery calls stand at the same place in both. The
/// look-ahead puts back the name the cache held, so the read after it lexes nothing again.
///
/// Made as an `attempt`, the look-ahead left all it lexed in the difference, and the name too,
/// which the rollback dropped from the cache and the next read lexed again.
#[test]
#[cfg(any(feature = "graphql", feature = "graphqlx"))]
fn a_look_ahead_that_finds_nothing_leaves_the_guards_inputs_where_it_found_them() {
  let run = "?".repeat(1_000);
  for (dialect, root) in type_system_roots() {
    let looked = format!("directive @d on FIELD | type {run} : x");
    let control = format!("directive @d on FIELD | tipe {run} : x");
    let (_, at) = readings(|| root(&looked));
    let (_, without) = readings(|| root(&control));
    assert_eq!(
      without.look_ahead_spent, 0,
      "{dialect}: the control made a look-ahead, so it is no control: {without:?}"
    );
    assert!(
      at.look_ahead_spent >= 1_000,
      "{dialect}: the look-ahead did not lex the run behind the name, so nothing here is \
       measured: {at:?}"
    );
    assert_eq!(
      at.committed, without.committed,
      "{dialect}: the look-ahead moved `committed`: {at:?} against {without:?}"
    );
    assert_eq!(
      at.spent - at.look_ahead_spent,
      without.spent,
      "{dialect}: the look-ahead moved the difference the guard reads: {at:?} against \
       {without:?}. What it lexed belongs to `look_ahead_spent`, and the read after it lexes \
       nothing the look-ahead found in the cache"
    );
  }
}

/// A location's look-ahead reads no further than its cap where a run of trivia spends the reach
/// (Codex R9, F1): each reader projects a keyword only behind a name `kind_ahead` read within the
/// reach. Here the competing directive definition's `repeatable` stands in front of a run of
/// commas longer than the cap, so the reach is spent inside the run, and the look-ahead lexes the
/// cap's worth of it. A projection behind the spent reach skipped the rest of the run through no
/// meter, and `look_ahead_spent` read the whole run.
#[test]
#[cfg(any(feature = "graphql", feature = "graphqlx"))]
fn a_spent_location_look_ahead_lexes_no_further_than_its_cap() {
  let run = ",".repeat(5_000);
  for (dialect, root) in type_system_roots() {
    let text = format!("directive @d on FIELD | directive @e repeatable{run} on FIELD");
    let (_, at) = readings(|| root(&text));
    assert!(
      at.look_ahead_spent > 0,
      "{dialect}: no look-ahead was made, so nothing here is measured: {at:?}"
    );
    assert!(
      at.look_ahead_spent < 1_000,
      "{dialect}: the look-ahead lexed past its cap behind a spent reach: {at:?}"
    );
  }
}

/// The class E shape with its run of lexer errors in front of the head: the look-ahead leaves the
/// guard's inputs where it found them here too, which it can only do by putting back the token
/// the cache held.
///
/// A list on a type's header makes a look-ahead at a `{` and one on a scalar's does not, so the
/// scalar is the control: the same report at the same `{`, the same skip, and the same reading
/// after it. The peek that found the `{` lexed the run in front of it. A look-ahead that dropped
/// the `{` from the cache would have the skip lex the run and the `{` again, outside every
/// look-ahead, and the difference would read a thousand items high.
///
/// It loses no definition either way: the run's errors enter `committed` when the `{` is taken,
/// so lexing it twice cannot outrun the allowance. This pins the exactness.
#[test]
#[cfg(any(feature = "graphql", feature = "graphqlx"))]
fn a_look_ahead_behind_a_run_of_lexer_errors_lexes_neither_again() {
  let run = "?".repeat(1_000);
  for (dialect, root) in type_system_roots() {
    let looked = format!("type T @d({run}{{(x y)}} )");
    let control = format!("scalar T @d({run}{{(x y)}} )");
    let (_, at) = readings(|| root(&looked));
    let (_, without) = readings(|| root(&control));
    assert_eq!(
      without.look_ahead_spent, 0,
      "{dialect}: a scalar's header made a look-ahead, so it is no control: {without:?}"
    );
    assert!(
      at.look_ahead_spent > 0,
      "{dialect}: the type's header made no look-ahead at its `{{`, so nothing here is measured: \
       {at:?}"
    );
    assert_eq!(
      at.committed, without.committed,
      "{dialect}: the look-ahead moved `committed`: {at:?} against {without:?}"
    );
    assert_eq!(
      at.spent - at.look_ahead_spent,
      without.spent,
      "{dialect}: the look-ahead moved the difference the guard reads: {at:?} against \
       {without:?}. A difference a thousand items high is the run in front of the `{{` lexed \
       again, after a look-ahead that did not put back the cache"
    );
    assert_eq!(
      at.refusals + without.refusals,
      0,
      "{dialect}: {at:?} {without:?}"
    );
  }
}

/// The scalars a dialect's type-system root reads in `src`, each as it is written.
#[cfg(feature = "graphql")]
fn gql_scalars(src: &str) -> Vec<String> {
  use smear::parser::graphql::kinds::SyntaxKind as K;
  smear::parser::graphql::lossless::parse_type_system_document(src)
    .syntax()
    .descendants()
    .filter(|node| node.kind() == K::ScalarTypeDefinition)
    .map(|node| node.text().to_string().trim().to_string())
    .collect()
}

/// `gql_scalars`' GraphQLx twin.
#[cfg(feature = "graphqlx")]
fn gqlx_scalars(src: &str) -> Vec<String> {
  use smear::parser::graphqlx::kinds::SyntaxKind as K;
  smear::parser::graphqlx::lossless::parse_type_system_document(src)
    .syntax()
    .descendants()
    .filter(|node| node.kind() == K::ScalarTypeDefinition)
    .map(|node| node.text().to_string().trim().to_string())
    .collect()
}

/// A dialect's reader of the scalars a text holds, and the label its messages name it by.
#[cfg(any(feature = "graphql", feature = "graphqlx"))]
type LabelledScalars = (&'static str, fn(&str) -> Vec<String>);

/// A type's header whose list makes two look-aheads, `errors` lexer errors in front of what the
/// second would find. The first, at the `{`, reads the body and the string behind it, then the
/// run, and runs out of its 256 tokens in the blanks behind the run; in GraphQLx a run stops it
/// in front of those blanks once it has lexed the run, a lexical error ahead (Codex #323 R8). The
/// second, at the string, is a hundred and three tokens nearer the scalar and reaches it.
#[cfg(any(feature = "graphql", feature = "graphqlx"))]
fn two_look_aheads(errors: usize) -> String {
  [
    "type T @d({",
    &" ".repeat(100),
    "} \"s\" ",
    &"?".repeat(errors),
    &" ".repeat(200),
    "scalar S",
  ]
  .concat()
}

/// Where what the look-aheads have lexed passes `8 * committed + 4096`, the meter is shut and no
/// look-ahead is made: the list reads its head as main reads it.
///
/// The first look-ahead lexes the run and finds nothing. With no run the meter stays open, the
/// second look-ahead finds `scalar S` behind the string, and the list ends in front of it, so the
/// string is the scalar's description; a run of one error behind the string would leave that
/// look-ahead no evidence in GraphQLx, where a look-ahead decides nothing behind a lexical error
/// (Codex #323 R8). With a run of eight thousand, the first look-ahead's share passes the meter's
/// figure while the parse has committed about a hundred and ten items: the guard is open, since the
/// share is left out of it, and the meter is shut. So the string is reported and skipped as main
/// skips it, the list ends at `scalar` by the test of the name, and the scalar has no description.
#[test]
#[cfg(any(feature = "graphql", feature = "graphqlx"))]
#[allow(clippy::vec_init_then_push)]
fn the_look_ahead_meter_shuts_and_the_list_reads_its_head_as_main_does() {
  // `SCAN_ALLOWANCE_FACTOR` and `SCAN_ALLOWANCE_FLOOR`, which the meter shares; see
  // `max_tokens_does_not_bound_the_work_the_scan_allowance_does` for why they are copied.
  const FACTOR: usize = 8;
  const FLOOR: usize = 4_096;

  let mut dialects: Vec<LabelledScalars> = Vec::new();
  #[cfg(feature = "graphql")]
  dialects.push(("gql", gql_scalars));
  #[cfg(feature = "graphqlx")]
  dialects.push(("gqlx", gqlx_scalars));
  assert!(
    !dialects.is_empty(),
    "no dialect is enabled, so this test would pass without checking anything"
  );

  for (dialect, scalars) in dialects {
    let (written, at) = readings(|| scalars(&two_look_aheads(0)));
    assert!(
      at.look_ahead_spent <= FACTOR * at.committed + FLOOR,
      "{dialect}: the meter is shut with no run, so this is no control: {at:?}"
    );
    assert!(
      matches!(written.as_slice(), [scalar] if scalar.starts_with("\"s\"")),
      "{dialect}: with the meter open the second look-ahead finds `scalar S` and the string is its \
       description: {written:?}"
    );

    let (written, at) = readings(|| scalars(&two_look_aheads(8_000)));
    assert!(
      at.look_ahead_spent > FACTOR * at.committed + FLOOR,
      "{dialect}: what the first look-ahead lexed did not pass the meter's figure at the string, \
       so the meter was never asked to shut: {at:?}"
    );
    assert_eq!(
      at.refusals, 0,
      "{dialect}: the guard refused, so it is the guard and not the meter that kept the second \
       look-ahead from being made: {at:?}"
    );
    assert_eq!(
      written,
      ["scalar S"],
      "{dialect}: with the meter shut the string is the list's junk, as main reads it, and the \
       scalar has no description"
    );
  }
}
