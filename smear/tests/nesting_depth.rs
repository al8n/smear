#![cfg(all(any(feature = "std", feature = "alloc"), feature = "parser"))]

//! The nesting ceiling, and the `SIGABRT` it exists to stop — smear issue #61.
//!
//! # What was wrong
//!
//! A **valid** GraphQL document of about a kilobyte — `{ ... on Query { ... on Query { … } } }`
//! nested 58 deep — overflowed the native stack of a 2 MiB thread and killed the process. Nothing
//! rejected it and there was no diagnostic, because there was no return. The only ceiling in the
//! path was tokora's *general-purpose* 500 on the lexer's bracket counter, inherited rather than
//! chosen, and 500 sat an order of magnitude above where the stack actually died, so it could not
//! fire first.
//!
//! A `SIGABRT` is not catchable. `catch_unwind` does not see it, a server cannot turn it into a
//! 400, and one request takes every other request on the process with it.
//!
//! # How this suite can hold that without killing the runner
//!
//! It is the same hazard: a regression here is a process abort, and an abort does not fail a test,
//! it kills the harness. Three things keep this file out of that, and the first is not in this file
//! at all:
//!
//! 1. **`MAX_NESTING_DEPTH` cannot be raised past its own derivation, at compile time.** A `const`
//!    assertion beside the constant fails the *build* if it is. That is not where the check
//!    naturally wants to live, and it is there because the obvious placement was measured and
//!    found not to work: a runtime test asserting the same arithmetic was planted against
//!    `MAX_NESTING_DEPTH = 200`, and the harness died with `SIGABRT` in a *different* test in this
//!    file before the arithmetic one ran. libtest gives no ordering, so no test can guard a
//!    constant that makes its siblings lethal.
//! 2. **Given (1), nothing here is deep.** Every boundary assertion sits at the ceiling and one
//!    past it — a few dozen brackets, which no stack notices — and
//!    [`deep_input_returns_rather_than_aborting`] re-checks the boundary as its own first
//!    statement before handing the parser anything deep.
//! 3. **A syntactic parse that goes past the ceiling on purpose runs in a child process.** A cell
//!    that proves a lower bound by parsing a chain at twice the ceiling hands that one parse to this
//!    binary re-executed on the one test, as `leaf_obligation.rs` runs its payloads, and reads the
//!    child's exit. An overflow there fails that cell with the child's status and the end of its
//!    stderr, and every other cell still reports. A lossless chain through a `const { … }` block
//!    that descends to GraphQLx's wall, `HARD_MAX_GRAPHQLX`, runs in a child too.
//!
//! # The reproduction proper
//!
//! Bisecting a stack overflow needs one parse per *process*, on an explicitly sized thread, with
//! the bisection reading the child's exit status. `MAX_NESTING_DEPTH`'s own documentation carries
//! the resulting table, and most of its rows were bisected out of this suite. The cycles each
//! lossless wall is kept against are bisected here, by [`every_cycle_keeps_its_stack_margin`],
//! each probe a child of its own on a thread it sizes, so the rows they record are re-measured on
//! every run.

#[cfg(any(feature = "graphql", feature = "graphqlx"))]
use smear::lexer::limits::MAX_NESTING_DEPTH;

/// `{ ... on Query { … } }` nested `depth` deep: `depth + 1` simultaneously open braces.
///
/// The shape from the issue, and the most expensive one measured — an inline fragment spends more
/// native stack per level than a plain field selection, a list value or an input object.
#[cfg(any(feature = "graphql", feature = "graphqlx"))]
fn inline_fragments(depth: usize) -> String {
  let mut src = String::with_capacity(depth * 16 + 32);
  src.push('{');
  for _ in 0..depth {
    src.push_str(" ... on Query {");
  }
  src.push_str(" __typename ");
  for _ in 0..depth {
    src.push('}');
  }
  src.push('}');
  src
}

/// The greatest `depth` [`inline_fragments`] may use and stay inside the budget.
#[cfg(any(feature = "graphql", feature = "graphqlx"))]
const DEEPEST_ACCEPTED: usize = MAX_NESTING_DEPTH - 1;

/// The ceiling is [`MAX_NESTING_DEPTH`] open brackets, and it is what an **unconfigured** parse
/// gets.
///
/// "Unconfigured" is the whole point of #61's fix. The number does not arrive through an argument
/// a caller has to remember: it is the `Default` of the lexer's own state type, which is what
/// `Parser::with_parser(…).parse_str(src)` — the form this workspace's README, the validator's
/// docs and the schema builder all use — seeds a parse with. A ceiling that only
/// applied when asked for would have left the abort exactly where it was.
#[cfg(feature = "graphql")]
#[test]
fn the_syntactic_door_reports_at_the_ceiling_instead_of_descending() {
  use smear::{
    lexer::tokora::{Parse as _, Parser},
    parser::graphql::{
      GraphQL,
      ast::Document,
      error::GraphqlErrors,
      syntactic::{GraphqlLexer, document},
    },
  };

  fn parse(src: &str) -> bool {
    Parser::with_parser::<GraphqlLexer<'_, str>, Document<&str>, GraphqlErrors<&str>, _, GraphQL>(
      document,
    )
    .parse_str(src)
    .is_ok()
  }

  assert!(
    parse(&inline_fragments(DEEPEST_ACCEPTED)),
    "{MAX_NESTING_DEPTH} open brackets is inside the budget and must parse"
  );
  assert!(
    !parse(&inline_fragments(DEEPEST_ACCEPTED + 1)),
    "{} open brackets must be refused, and refused by returning",
    MAX_NESTING_DEPTH + 1
  );
}

/// The GraphQLx syntactic door answers identically.
///
/// It is a separate lexer with its own SIMD dispatch loop, and it is the *worse* of the two per
/// level — 53 against GraphQL's 57 on a 2 MiB debug thread — so a ceiling proved only on GraphQL
/// would be proved on the wrong dialect.
#[cfg(feature = "graphqlx")]
#[test]
fn the_graphqlx_syntactic_door_reports_at_the_same_ceiling() {
  use smear::{
    lexer::tokora::{Parse as _, Parser},
    parser::graphqlx::{
      GraphQLx,
      ast::Document,
      error::GraphqlxErrors,
      syntactic::{GraphqlxLexer, document},
    },
  };

  fn parse(src: &str) -> bool {
    Parser::with_parser::<GraphqlxLexer<'_, str>, Document<&str>, GraphqlxErrors<&str>, _, GraphQLx>(
      document,
    )
    .parse_str(src)
    .is_ok()
  }

  assert!(parse(&inline_fragments(DEEPEST_ACCEPTED)));
  assert!(!parse(&inline_fragments(DEEPEST_ACCEPTED + 1)));
}

/// The lossless door reports the trip on the diagnostic channel and still covers every byte.
#[cfg(all(feature = "rowan_0_17", feature = "std", feature = "graphql"))]
#[test]
fn the_lossless_door_reports_at_the_same_ceiling() {
  use smear::parser::graphql::lossless::parse_document;

  let inside = inline_fragments(DEEPEST_ACCEPTED);
  let parse = parse_document(&inside);
  assert!(!parse.has_errors());
  assert!(
    parse.diagnostics().is_empty(),
    "inside the budget the ceiling must be silent, not merely non-fatal"
  );

  let over = inline_fragments(DEEPEST_ACCEPTED + 1);
  let parse = parse_document(&over);
  assert!(parse.has_errors());
  assert_eq!(
    parse.syntax().text().to_string(),
    over,
    "the lossless guarantee survives the trip"
  );
}

/// A caller who wants a different ceiling gets one, in both directions.
///
/// This is the half of #61 that says the number must be a decision a deployment can revisit: a
/// server on an 8 MiB main thread can afford roughly four times the default, and a worker
/// deliberately spawned smaller can afford less. Both directions are asserted because a knob that
/// only loosens is not a knob.
#[cfg(all(feature = "rowan_0_17", feature = "std", feature = "graphql"))]
#[test]
fn the_ceiling_is_configurable_in_both_directions() {
  use smear::{
    lexer::limits::LosslessLimits, parser::graphql::lossless::parse_document_with_limits,
  };

  // Deeper than the default, accepted because the caller raised the ceiling.
  let deeper = inline_fragments(MAX_NESTING_DEPTH * 2);
  assert!(parse_document_with_limits(&deeper, LosslessLimits::default()).has_errors());
  assert!(
    !parse_document_with_limits(
      &deeper,
      LosslessLimits::with_max_nesting_depth(MAX_NESTING_DEPTH * 4)
    )
    .has_errors(),
    "a caller on a larger stack must be able to raise the ceiling"
  );

  // Shallower than the default, refused because the caller lowered it.
  let shallow = inline_fragments(3);
  assert!(!parse_document_with_limits(&shallow, LosslessLimits::default()).has_errors());
  assert!(
    parse_document_with_limits(&shallow, LosslessLimits::with_max_nesting_depth(2)).has_errors(),
    "a caller on a smaller stack must be able to lower the ceiling"
  );
}

/// A raised ceiling is honoured up to the dialect's wall and **clamped** above it: GraphQL's is
/// [`HARD_MAX`], and GraphQLx's its own, lower [`HARD_MAX_GRAPHQLX`].
///
/// # What this pins that [`the_ceiling_is_configurable_in_both_directions`] does not
///
/// That test asks only whether raising works at all, at `MAX_NESTING_DEPTH * 4`. It cannot see
/// the wall, and until `parse_lossless_with_context` existed there was no wall of smear's to see:
/// a lossless parse ran under tokora's own `PARSE_DEFAULT_DEPTH`, a number this workspace does not
/// choose and upstream moved twice inside one unreleased window (64, then 16, then 32) with no
/// compile error anywhere. The effective ceiling was `min(what you asked for, whatever tokora
/// currently defaults to)`, so "how deep can a caller actually go" had no answer this file could
/// assert.
///
/// It does now: the doors install `min(ceiling, wall)` as **the** recursion budget, so the two
/// halves below are the whole contract. Above the wall the refusal's *position* is the evidence —
/// `wall * 4` bytes in, not the requested ceiling's — because a count alone cannot tell a clamp
/// from a coincidence.
///
/// # Why the deep cells here are safe, and why that is not a judgement call
///
/// This file's header says nothing in it is deep, for a reason: past the native boundary a test
/// does not go red, it aborts the harness. These cells reach a wall and one past it, which is
/// deeper than anything else here — and each is bounded by the same `const` assertion that makes
/// its wall shippable at all. `HARD_MAX * 1.9 <= 671` and GraphQLx's own over its worst measured
/// cycle are checked at compile time beside the constants, so a wall raised past what the
/// bisection supports fails to *build* rather than killing this runner. The depth here cannot
/// outrun the constant, and the constant cannot outrun the measurement.
///
/// [`HARD_MAX_GRAPHQLX`]: smear::lexer::limits::HARD_MAX_GRAPHQLX
#[cfg(all(
  feature = "rowan_0_17",
  feature = "std",
  feature = "graphql",
  feature = "graphqlx"
))]
#[test]
fn a_raised_ceiling_is_honoured_to_hard_max_and_clamped_above_it() {
  use smear::lexer::limits::{HARD_MAX, HARD_MAX_GRAPHQLX, LosslessLimits};

  /// One nesting delimiter per level, four bytes per level, so a refusal entering level `n + 1`
  /// reports at byte `n * 4`.
  fn sel(depth: usize) -> String {
    format!("{}{}", "{ f ".repeat(depth), " }".repeat(depth))
  }

  type Door = fn(&str, LosslessLimits) -> (usize, String, Option<core::ops::Range<usize>>);

  fn gql(src: &str, limits: LosslessLimits) -> (usize, String, Option<core::ops::Range<usize>>) {
    let p = smear::parser::graphql::lossless::parse_document_with_limits(src, limits);
    (
      p.diagnostics().len(),
      p.syntax().text().to_string(),
      p.diagnostics().first().map(|d| d.span()),
    )
  }
  fn glx(src: &str, limits: LosslessLimits) -> (usize, String, Option<core::ops::Range<usize>>) {
    let p = smear::parser::graphqlx::lossless::parse_document_with_limits(src, limits);
    (
      p.diagnostics().len(),
      p.syntax().text().to_string(),
      p.diagnostics().first().map(|d| d.span()),
    )
  }

  let mut cells = 0usize;
  for (dialect, door, wall) in [
    ("graphql", gql as Door, HARD_MAX),
    ("graphqlx", glx as Door, HARD_MAX_GRAPHQLX),
  ] {
    // ── HONOURED: a raise below the wall buys exactly the depth it asks for ───────────────────
    //
    // The ceiling is `MAX_NESTING_DEPTH * 4`, which is the raise this crate's own documentation
    // promises an 8 MiB caller. Both halves are asserted because a ceiling that only ever accepts
    // is not a ceiling. GraphQLx's wall is exactly that raise, so for it the honoured cells sit AT
    // the wall and not below it, and the clamped cells below are what tell the wall from the ask.
    let raised = MAX_NESTING_DEPTH * 4;
    assert!(
      raised <= wall,
      "the honoured cells must sit at or below the wall"
    );

    let inside = sel(raised);
    let (count, text, _) = door(&inside, LosslessLimits::with_max_nesting_depth(raised));
    assert_eq!(
      count, 0,
      "{dialect}: {raised} levels under a ceiling of {raised} must be accepted"
    );
    assert_eq!(text, inside, "{dialect}: the lossless guarantee survives");
    cells += 1;

    let over = sel(raised + 1);
    let (count, text, _) = door(&over, LosslessLimits::with_max_nesting_depth(raised));
    assert!(
      count > 0,
      "{dialect}: {} levels under a ceiling of {raised} must be refused",
      raised + 1
    );
    assert_eq!(text, over, "{dialect}: the lossless guarantee survives");
    cells += 1;

    // ── CLAMPED: a raise above the wall buys the wall, and the span says so ───────────────────
    //
    // `HARD_MAX * 8` is far above either wall AND far above the depths below, so the lexer's own
    // tally — which reads the unclamped number and is the cheaper check — cannot fire first. What
    // refuses here is therefore the parse, at the clamped budget.
    let asked = HARD_MAX * 8;
    let limits = LosslessLimits::with_max_nesting_depth(asked);

    let at_wall = sel(wall);
    let (count, text, _) = door(&at_wall, limits);
    assert_eq!(
      count, 0,
      "{dialect}: the wall's {wall} levels must be accepted when the caller asked for {asked}"
    );
    assert_eq!(text, at_wall, "{dialect}: the lossless guarantee survives");
    cells += 1;

    let past_wall = sel(wall + 1);
    let (count, text, first) = door(&past_wall, limits);
    assert_eq!(
      count, 1,
      "{dialect}: one past the wall must be one refusal, not {count}"
    );
    assert_eq!(
      text, past_wall,
      "{dialect}: the lossless guarantee survives"
    );
    // THE CLAMP ITSELF. Four bytes a level, so a refusal entering level `wall + 1` reports at
    // `wall * 4`. A door that honoured the request instead would not refuse at all here, and one
    // that refused at some other number is enforcing something that is not its wall: GraphQLx's
    // door clamping to `HARD_MAX` would accept these `wall + 1` levels.
    assert_eq!(
      first,
      Some(wall * 4..wall * 4),
      "{dialect}: the refusal must land at the clamped ceiling, not at the {asked} asked for"
    );
    cells += 1;
  }

  // A loop whose body never ran exits `ok`, so the cell count is asserted rather than assumed.
  assert_eq!(cells, 2 * 4, "the cell set collapsed");
}

/// A document far deeper than any stack could hold **returns**, at both doors.
///
/// This is issue #61 itself: before the fix this input did not return, it aborted the process. It
/// is safe to run here only because of the ordering stated in this module's header and repeated
/// in the body — the boundary is re-checked first, so a regressed ceiling fails a test instead of
/// killing the harness.
#[cfg(feature = "graphql")]
#[test]
fn deep_input_returns_rather_than_aborting() {
  use smear::{
    lexer::tokora::{Parse as _, Parser},
    parser::graphql::{
      GraphQL,
      ast::Document,
      error::GraphqlErrors,
      syntactic::{GraphqlLexer, document},
    },
  };

  fn parse(src: &str) -> bool {
    Parser::with_parser::<GraphqlLexer<'_, str>, Document<&str>, GraphqlErrors<&str>, _, GraphQL>(
      document,
    )
    .parse_str(src)
    .is_ok()
  }

  // THE GUARD, AND IT MUST STAY FIRST. If the ceiling has regressed upward, this fails and the
  // deep parse below is never reached. Reordering these two turns a red test into a dead runner.
  assert!(
    !parse(&inline_fragments(DEEPEST_ACCEPTED + 1)),
    "the ceiling must hold before anything deep is handed to the parser"
  );

  // The issue's own depth, then far past every stack this could run on. Both were `SIGABRT`.
  for depth in [58, 1_000, 100_000] {
    assert!(
      !parse(&inline_fragments(depth)),
      "depth {depth} must return a refusal rather than overflow the native stack"
    );
  }
}

/// Every document this repository contains stays clear of the ceiling.
///
/// The compile-time assertion beside `MAX_NESTING_DEPTH` holds the constant against the *deepest
/// fixture* as a recorded number (11). This holds that recorded number against the fixtures
/// themselves, so a corpus that grows deeper than the constant assumed cannot pass silently — the
/// two checks together are what make "24 costs a real document nothing" a fact rather than a
/// claim, and neither is sufficient alone.
#[cfg(feature = "graphql")]
#[test]
fn no_fixture_in_the_tree_comes_near_the_ceiling() {
  fn bracket_depth(src: &str) -> usize {
    let (mut depth, mut max) = (0usize, 0usize);
    let bytes = src.as_bytes();
    let mut i = 0;
    while i < bytes.len() {
      match bytes[i] {
        // Block string: skip to its terminator so quoted brackets do not count.
        b'"' if bytes[i..].starts_with(b"\"\"\"") => {
          i = bytes[i + 3..]
            .windows(3)
            .position(|w| w == b"\"\"\"")
            .map_or(bytes.len(), |p| i + 3 + p + 3);
          continue;
        }
        b'"' => {
          i += 1;
          while i < bytes.len() && bytes[i] != b'"' {
            i += if bytes[i] == b'\\' { 2 } else { 1 };
          }
        }
        b'#' => {
          while i < bytes.len() && bytes[i] != b'\n' {
            i += 1;
          }
          continue;
        }
        b'{' | b'[' | b'(' => {
          depth += 1;
          max = max.max(depth);
        }
        b'}' | b']' | b')' => depth = depth.saturating_sub(1),
        _ => {}
      }
      i += 1;
    }
    max
  }

  fn walk(dir: &std::path::Path, worst: &mut (usize, std::path::PathBuf), seen: &mut usize) {
    let Ok(entries) = std::fs::read_dir(dir) else {
      return;
    };
    for entry in entries.flatten() {
      let path = entry.path();
      if path.is_dir() {
        walk(&path, worst, seen);
      } else if path
        .extension()
        .and_then(|e| e.to_str())
        .is_some_and(|e| matches!(e, "graphql" | "graphqls" | "gql"))
      {
        let Ok(src) = std::fs::read_to_string(&path) else {
          continue;
        };
        *seen += 1;
        let depth = bracket_depth(&src);
        if depth > worst.0 {
          *worst = (depth, path);
        }
      }
    }
  }

  // Up from `smear/` to the workspace root, so the sweep covers every member's fixtures.
  let root = std::path::Path::new(env!("CARGO_MANIFEST_DIR"))
    .parent()
    .expect("the workspace root is this package's parent")
    .to_path_buf();
  let mut worst = (0usize, root.clone());
  let mut seen = 0usize;
  walk(&root, &mut worst, &mut seen);

  assert!(
    seen > 100,
    "the sweep found only {seen} GraphQL fixtures, so it is measuring the wrong tree"
  );
  assert!(
    worst.0 * 2 <= MAX_NESTING_DEPTH,
    "{} nests {} brackets deep, which is no longer clear of MAX_NESTING_DEPTH ({}) by 2x. Either \
     the ceiling was re-derived upward, or DEEPEST_DOCUMENT_IN_TREE in smear-lexer's `limits` no \
     longer describes this corpus.",
    worst.1.display(),
    worst.0,
    MAX_NESTING_DEPTH
  );
}

/// `{ ) f { ) f { …` — the shape that walked past the first fix, and the second half of #61.
///
/// # What it does to the lexer's counter
///
/// Every level opens one brace and closes **one bracket the parser never opened**. The lexer's
/// tally is one saturating scalar over every opener and every closer, pair-blind, so the `)`
/// undoes the `{` and the tally oscillates 1, 0, 1, 0 for the whole document — measured maximum
/// **1**, at every depth. Recovery, meanwhile, reports the `)` and consumes it (a closer is a
/// sync point, so the balanced skip crosses nothing and the fallback eats one token), the
/// selection-set loop continues, and the `f {` after it opens **another** selection set.
///
/// So the ceiling could not fire, and at `6f39cb9` this aborted a 2 MiB thread at 702 levels —
/// 3.5 KB of input, from a counter that never exceeded 1. `crate::…` cannot cite it: the
/// bisection lives outside the suite, in `scratchpad/depth-probe`, for the reason this module's
/// header gives.
///
/// # Why the first assertion is the ordering guard
///
/// The same discipline [`deep_input_returns_rather_than_aborting`] uses, and it needs a
/// **discriminating** signal rather than `has_errors`: this input is an error document either
/// way, since every `)` is reported. What separates the two worlds is how deep the parse
/// *recursed*, and the tree records exactly that — one `SelectionSet` node per live frame. The
/// shallow probe below asserts the tree stops nesting at the ceiling; only then is anything deep
/// handed to the parser.
#[cfg(all(feature = "rowan_0_17", feature = "std", feature = "graphql"))]
#[test]
fn the_recovery_bypass_returns_rather_than_aborting() {
  use smear::parser::graphql::{kinds::SyntaxKind as K, lossless::parse_document};

  // One `{` per level, and one closer per level that no opener matched.
  fn bypass(levels: usize) -> String {
    let mut src = String::with_capacity(levels * 5 + 1);
    src.push('{');
    for _ in 0..levels {
      src.push_str(" ) f {");
    }
    src
  }

  // THE GUARD, AND IT MUST STAY FIRST — see this function's docs. A few dozen levels cannot
  // overflow anything, so this assertion is reachable even if the budget has regressed.
  let shallow = parse_document(&bypass(MAX_NESTING_DEPTH + 8));
  let deepest = shallow
    .syntax()
    .descendants()
    .filter(|n| n.kind() == K::SelectionSet)
    .map(|n| {
      n.ancestors()
        .filter(|a| a.kind() == K::SelectionSet)
        .count()
    })
    .max()
    .unwrap_or(0);
  assert!(
    deepest <= MAX_NESTING_DEPTH,
    "the parse nested {deepest} selection sets under a ceiling of {MAX_NESTING_DEPTH}: the budget \
     is being counted on something other than the frames that recurse"
  );

  // Past the native boundary this shape had at `6f39cb9`: 702 levels aborted a 2 MiB thread, so
  // 2 000 is 2.8x beyond it. The depth stops there rather than at 100 000 for a cost reason
  // measured on this branch and recorded in the report: `resync_to_definition`'s scan is
  // quadratic in the length of a run it can find no definition head in — pre-existing, and
  // reproduced on a control shape (`! ! ! …`) that this branch does not touch. 2 000 levels cost
  // 0.44 s; 100 000 cost 407 s, which is a gate nobody would keep.
  for levels in [100, 2_000] {
    let parse = parse_document(&bypass(levels));
    assert!(
      parse.has_errors(),
      "{levels} levels of unmatched closers must be reported"
    );
    assert_eq!(
      parse.syntax().text().to_string(),
      bypass(levels),
      "the lossless guarantee survives the refusal"
    );
  }
}

/// GraphQLx answers identically, **and with its own fourth closer**.
///
/// `>` steps the same tally as `)`, `]` and `}` — that dialect delimits generics with `<` and `>`
/// — and it is a sync point in its recovery, so it is consumed and the loop continues exactly as
/// `)` is. Measured at `6f39cb9`: both families abort a 2 MiB thread at 700 levels. A gate on `)`
/// alone would have proved the dialect and missed the pair that is only GraphQLx's.
#[cfg(all(feature = "rowan_0_17", feature = "std", feature = "graphqlx"))]
#[test]
fn the_graphqlx_recovery_bypass_returns_with_both_closer_families() {
  use smear::parser::graphqlx::{kinds::SyntaxKind as K, lossless::parse_document};

  fn bypass(levels: usize, closer: char) -> String {
    let mut src = String::with_capacity(levels * 5 + 1);
    src.push('{');
    for _ in 0..levels {
      src.push(' ');
      src.push(closer);
      src.push_str(" f {");
    }
    src
  }

  for closer in [')', '>'] {
    // The ordering guard, per closer family.
    let shallow = parse_document(&bypass(MAX_NESTING_DEPTH + 8, closer));
    let deepest = shallow
      .syntax()
      .descendants()
      .filter(|n| n.kind() == K::SelectionSet)
      .map(|n| {
        n.ancestors()
          .filter(|a| a.kind() == K::SelectionSet)
          .count()
      })
      .max()
      .unwrap_or(0);
    assert!(
      deepest <= MAX_NESTING_DEPTH,
      "`{closer}` nested {deepest} selection sets under a ceiling of {MAX_NESTING_DEPTH}"
    );

    for levels in [100, 2_000] {
      let parse = parse_document(&bypass(levels, closer));
      assert!(parse.has_errors());
      assert_eq!(parse.syntax().text().to_string(), bypass(levels, closer));
    }
  }
}

/// `{ ... on Q ... on Q … }`: `fragments` inline fragments inside **one** brace, none of which
/// opens a selection set of its own.
///
/// The shape [`inline_fragments`] is not. There every fragment opens a `{` and the ceiling counts
/// it. Here each fragment's `{` would have to stand where the next `...` stands, so a parser that
/// reads members after a missing opener enters the next fragment from inside the last one: a
/// native frame per fragment, over a source that opens one brace in total.
#[cfg(any(feature = "graphql", feature = "graphqlx"))]
fn braceless_inline_fragments(fragments: usize) -> String {
  let mut src = String::with_capacity(fragments * 9 + 3);
  src.push_str("{ ");
  for _ in 0..fragments {
    src.push_str("... on Q ");
  }
  src.push('}');
  src
}

/// The token a [`braceless_inline_fragments`] chain of two or more is refused at: its second `...`,
/// which stands where the first fragment's `{` belongs. Both dialects name it, at both doors.
#[cfg(any(feature = "graphql", feature = "graphqlx"))]
fn second_spread(src: &str) -> core::ops::Range<usize> {
  let (at, spread) = src
    .match_indices("...")
    .nth(1)
    .expect("the chain holds a second fragment");
  at..at + spread.len()
}

/// How many fragments the deep braceless chains carry.
///
/// Far past any native stack this suite runs on, by `MAX_NESTING_DEPTH`'s measured table: a level
/// of inline fragments costs the syntactic door about 34 KiB of stack in a debug build and 4 KiB
/// optimised, so a parse that recursed once per fragment here would want some 1.7 GB of it, or
/// 200 MB optimised, from a test thread that has 2 MiB.
#[cfg(any(feature = "graphql", feature = "graphqlx"))]
const BRACELESS_CHAIN: usize = 50_000;

/// A recovering GraphQL parse's refusal: where it stands, the token kind found there, and what was
/// expected instead.
#[cfg(feature = "graphql")]
type GraphqlRefusal = (
  core::ops::Range<usize>,
  Option<smear::lexer::graphql::syntactic::SyntacticTokenKind>,
  smear::parser::graphql::error::Expectation,
);

/// The one error GraphQL's syntactic document root returns for `src` under a **recovering**
/// emitter.
///
/// Not a shipped configuration, since the entry points pin `Fatal`, but a reachable one: every
/// production is generic over its context, and `syntactic_span_extent.rs` runs this same wiring
/// over the invalid corpus. It is also the only context the braceless cells mean anything in. A
/// recording emitter is what lets a brace delimiter report a missing opener and read members
/// anyway; under `Fatal` that report is the return.
#[cfg(feature = "graphql")]
fn graphql_recovering_refusal(src: &str, what: &str) -> GraphqlRefusal {
  use smear::parser::graphql::{
    GraphQL,
    ast::Document,
    error::{ErrorData, GraphqlErrors},
    syntactic::{GraphqlLexer, document},
  };
  use tokora::{
    Parse as _, Parser, ParserContext, SimpleSpan, cache::DefaultCache, emitter::Verbose,
  };

  type RecoveringEmitter<'inp> = Verbose<GraphqlErrors<&'inp str>, SimpleSpan, GraphQL>;
  type RecoveringCtx<'inp> = ParserContext<
    'inp,
    GraphqlLexer<'inp, str>,
    RecoveringEmitter<'inp>,
    DefaultCache<'inp, GraphqlLexer<'inp, str>>,
    GraphQL,
  >;

  let parsed: Result<Document<&str>, GraphqlErrors<&str>> =
    Parser::with_parser_and_context::<
      '_,
      GraphqlLexer<'_, str>,
      Document<&str>,
      RecoveringCtx<'_>,
      _,
      GraphQL,
    >(document, ParserContext::of(RecoveringEmitter::default()))
    .parse_str(src);
  let Err(errors) = parsed else {
    panic!(
      "{what}: the recovering parse returned a tree, so a fragment read members it never opened"
    );
  };
  assert_eq!(
    errors.len(),
    1,
    "{what}: a refusal is one error: {errors:?}"
  );
  let error = &errors[0];
  let span = error.span();
  match error.data() {
    ErrorData::UnexpectedToken(token) => (
      span.start()..span.end(),
      token.found().copied(),
      *token.expected(),
    ),
    other => panic!("{what}: refused with {other:?} where an unexpected token belongs"),
  }
}

/// A fragment whose `{` is missing is refused where the `{` belongs, and nothing after it is read.
///
/// Under `Fatal` the brace delimiter's own wrong-opener report ends the parse at `x`, and the
/// production's refusal is that same value: expected `{`, found a name, at `x`. A recording emitter
/// is where the two come apart. Left to the delimiter, it absorbs the report, the delimiter reads
/// `x` as the fragment's only selection and closes the set it never opened on the `}`, and the
/// document comes back as a tree. The production's refusal is *returned*, which no emitter can
/// absorb, so an `Err` holding that one error is the parse stopping at `x` before reading it as a
/// selection.
#[cfg(feature = "graphql")]
#[test]
fn a_fragment_missing_its_brace_is_refused_where_the_brace_belongs() {
  use smear::{lexer::graphql::syntactic::SyntacticTokenKind, parser::graphql::error::Expectation};

  let src = "{ ... on Q x }";
  let x = src.find('x').expect("the witness holds its stray name");
  assert_eq!(
    graphql_recovering_refusal(src, src),
    (
      x..x + 1,
      Some(SyntacticTokenKind::Identifier),
      Expectation::LBrace
    ),
    "the fragment must refuse `x` as its missing opener, not read it as a selection"
  );
}

/// `{ ... on Q ... on Q … }` under a recovering emitter **returns**, refused at its first missing
/// `{`, however long the chain.
///
/// No bracket ceiling can bound this shape. The source opens one brace, so the lexer's tally reads
/// 1 the whole way, and a fragment that entered its selection set without a `{` would read the
/// next fragment as its member: one native frame per fragment with nothing counting, which at
/// [`BRACELESS_CHAIN`] fragments is a `SIGABRT` rather than a red test. What bounds it is the first
/// fragment refusing at the second `...`, the token standing where its `{` belongs, so the parse
/// stops at the fifth token however long the chain.
///
/// # Why the first assertion is the ordering guard
///
/// The discipline [`deep_input_returns_rather_than_aborting`] states, with a discriminating signal:
/// three fragments overflow nothing, so the assertion is reachable whatever the parser does, and a
/// parser that reads on returns a recovered tree there instead of the refusal. Only once it holds
/// is the deep chain handed over.
#[cfg(feature = "graphql")]
#[test]
fn a_braceless_fragment_chain_returns_rather_than_aborting() {
  use smear::{lexer::graphql::syntactic::SyntacticTokenKind, parser::graphql::error::Expectation};

  // THE GUARD, AND IT MUST STAY FIRST — see this function's docs.
  let short = braceless_inline_fragments(3);
  let refusal = (
    second_spread(&short),
    Some(SyntacticTokenKind::Spread),
    Expectation::LBrace,
  );
  assert_eq!(
    graphql_recovering_refusal(&short, "three fragments"),
    refusal,
    "the first fragment must refuse the second `...` before anything deep is parsed"
  );

  let deep = braceless_inline_fragments(BRACELESS_CHAIN);
  assert_eq!(
    graphql_recovering_refusal(&deep, "the deep chain"),
    refusal,
    "{BRACELESS_CHAIN} fragments must return the same refusal rather than overflow the stack"
  );
}

/// A recovering GraphQLx parse's refusal, as [`GraphqlRefusal`] is GraphQL's.
#[cfg(feature = "graphqlx")]
type GraphqlxRefusal = (
  core::ops::Range<usize>,
  Option<smear::lexer::graphqlx::syntactic::SyntacticTokenKind>,
  smear::parser::graphqlx::error::Expectation,
);

/// The one error GraphQLx's syntactic document root returns for `src` under a **recovering**
/// emitter — [`graphql_recovering_refusal`]'s twin, which carries the reasoning.
#[cfg(feature = "graphqlx")]
fn graphqlx_recovering_refusal(src: &str, what: &str) -> GraphqlxRefusal {
  use smear::parser::graphqlx::{
    GraphQLx,
    ast::Document,
    error::{ErrorData, GraphqlxErrors},
    syntactic::{GraphqlxLexer, document},
  };
  use tokora::{
    Parse as _, Parser, ParserContext, SimpleSpan, cache::DefaultCache, emitter::Verbose,
  };

  type RecoveringEmitter<'inp> = Verbose<GraphqlxErrors<&'inp str>, SimpleSpan, GraphQLx>;
  type RecoveringCtx<'inp> = ParserContext<
    'inp,
    GraphqlxLexer<'inp, str>,
    RecoveringEmitter<'inp>,
    DefaultCache<'inp, GraphqlxLexer<'inp, str>>,
    GraphQLx,
  >;

  let parsed: Result<Document<&str>, GraphqlxErrors<&str>> =
    Parser::with_parser_and_context::<
      '_,
      GraphqlxLexer<'_, str>,
      Document<&str>,
      RecoveringCtx<'_>,
      _,
      GraphQLx,
    >(document, ParserContext::of(RecoveringEmitter::default()))
    .parse_str(src);
  let Err(errors) = parsed else {
    panic!(
      "{what}: the recovering parse returned a tree, so a fragment read members it never opened"
    );
  };
  assert_eq!(
    errors.len(),
    1,
    "{what}: a refusal is one error: {errors:?}"
  );
  let error = &errors[0];
  let span = error.span();
  match error.data() {
    ErrorData::UnexpectedToken(token) => (
      span.start()..span.end(),
      token.found().copied(),
      *token.expected(),
    ),
    other => panic!("{what}: refused with {other:?} where an unexpected token belongs"),
  }
}

/// GraphQLx refuses a fragment whose `{` is missing at the same token, with the same expectation.
///
/// The dialect has its own selection productions and its own copy of the fragment's tail, so the
/// GraphQL cell proves nothing about it.
#[cfg(feature = "graphqlx")]
#[test]
fn a_graphqlx_fragment_missing_its_brace_is_refused_where_the_brace_belongs() {
  use smear::{
    lexer::graphqlx::syntactic::SyntacticTokenKind, parser::graphqlx::error::Expectation,
  };

  let src = "{ ... on Q x }";
  let x = src.find('x').expect("the witness holds its stray name");
  assert_eq!(
    graphqlx_recovering_refusal(src, src),
    (
      x..x + 1,
      Some(SyntacticTokenKind::Identifier),
      Expectation::LBrace
    ),
    "the fragment must refuse `x` as its missing opener, not read it as a selection"
  );
}

/// The GraphQLx chain returns too, refused at the same token, behind the same ordering guard.
#[cfg(feature = "graphqlx")]
#[test]
fn a_graphqlx_braceless_fragment_chain_returns_rather_than_aborting() {
  use smear::{
    lexer::graphqlx::syntactic::SyntacticTokenKind, parser::graphqlx::error::Expectation,
  };

  // THE GUARD, AND IT MUST STAY FIRST — see the GraphQL twin's docs.
  let short = braceless_inline_fragments(3);
  let refusal = (
    second_spread(&short),
    Some(SyntacticTokenKind::Spread),
    Expectation::LBrace,
  );
  assert_eq!(
    graphqlx_recovering_refusal(&short, "three fragments"),
    refusal,
    "the first fragment must refuse the second `...` before anything deep is parsed"
  );

  let deep = braceless_inline_fragments(BRACELESS_CHAIN);
  assert_eq!(
    graphqlx_recovering_refusal(&deep, "the deep chain"),
    refusal,
    "{BRACELESS_CHAIN} fragments must return the same refusal rather than overflow the stack"
  );
}

/// The lossless door refuses the same chain at the same token, and returns.
///
/// This door does not recurse on the shape, and the cell repairs nothing in it. Its
/// `selection_set` asks for the `{` before it takes a `depth::descend` frame, and `expect` hands
/// the refusal back rather than recording it and reading on, so the first fragment unwinds to the
/// document root and recovery resumes at the document level. What the cell
/// holds is that the two doors agree: the first diagnostic is an error on the second `...`, the
/// token the syntactic refusal names, and the tree still covers every byte.
#[cfg(all(feature = "rowan_0_17", feature = "std", feature = "graphql"))]
#[test]
fn the_lossless_door_refuses_the_braceless_chain_at_the_same_token() {
  use smear::parser::graphql::{kinds::SyntaxKind as K, lossless::parse_document};
  use tokora::emitter::Severity;

  // THE ORDERING GUARD, on a chain too short to overflow anything: selection sets nest no deeper
  // than the ceiling here, or the deep chain below would not return.
  let shallow = parse_document(&braceless_inline_fragments(MAX_NESTING_DEPTH + 8));
  let deepest = shallow
    .syntax()
    .descendants()
    .filter(|n| n.kind() == K::SelectionSet)
    .map(|n| {
      n.ancestors()
        .filter(|a| a.kind() == K::SelectionSet)
        .count()
    })
    .max()
    .unwrap_or(0);
  assert!(
    deepest <= MAX_NESTING_DEPTH,
    "the chain nested {deepest} selection sets under a ceiling of {MAX_NESTING_DEPTH}"
  );

  for fragments in [3, BRACELESS_CHAIN] {
    let src = braceless_inline_fragments(fragments);
    let parse = parse_document(&src);
    assert_eq!(
      parse
        .diagnostics()
        .first()
        .map(|d| (d.span(), d.severity())),
      Some((second_spread(&src), Severity::Error)),
      "{fragments} fragments: the first report must be the refusal the syntactic door returns"
    );
    assert_eq!(
      parse.syntax().text().to_string(),
      src,
      "{fragments} fragments: the lossless guarantee survives the refusal"
    );
  }
}

/// The GraphQLx lossless door agrees with its syntactic one the same way.
#[cfg(all(feature = "rowan_0_17", feature = "std", feature = "graphqlx"))]
#[test]
fn the_graphqlx_lossless_door_refuses_the_braceless_chain_at_the_same_token() {
  use smear::parser::graphqlx::{kinds::SyntaxKind as K, lossless::parse_document};
  use tokora::emitter::Severity;

  // The ordering guard, as in the GraphQL twin.
  let shallow = parse_document(&braceless_inline_fragments(MAX_NESTING_DEPTH + 8));
  let deepest = shallow
    .syntax()
    .descendants()
    .filter(|n| n.kind() == K::SelectionSet)
    .map(|n| {
      n.ancestors()
        .filter(|a| a.kind() == K::SelectionSet)
        .count()
    })
    .max()
    .unwrap_or(0);
  assert!(
    deepest <= MAX_NESTING_DEPTH,
    "the chain nested {deepest} selection sets under a ceiling of {MAX_NESTING_DEPTH}"
  );

  for fragments in [3, BRACELESS_CHAIN] {
    let src = braceless_inline_fragments(fragments);
    let parse = parse_document(&src);
    assert_eq!(
      parse
        .diagnostics()
        .first()
        .map(|d| (d.span(), d.severity())),
      Some((second_spread(&src), Severity::Error)),
      "{fragments} fragments: the first report must be the refusal the syntactic door returns"
    );
    assert_eq!(
      parse.syntax().text().to_string(),
      src,
      "{fragments} fragments: the lossless guarantee survives the refusal"
    );
  }
}

/// The converse: a document with far **more** delimiters than the ceiling, none of them nested,
/// is still accepted.
///
/// Moving the count from the lexer's tally to the parse's own frames is only safe if it stays a
/// *depth* count. A budget that accumulated instead of releasing — a guard bound to the wrong
/// scope, or one released after the recursion rather than around it — would refuse this document,
/// and every existing gate in this file would stay green, because they are all about depth and
/// this one is about width.
///
/// Both axes are exercised: siblings at the top level, and siblings *inside* a subtree that is
/// itself near the ceiling, which is where a leaked level would show first.
#[cfg(all(feature = "rowan_0_17", feature = "std", feature = "graphql"))]
#[test]
fn width_costs_nothing_because_the_budget_is_a_depth() {
  use smear::parser::graphql::lossless::parse_document;

  // `{ a } { b } …` — 8x the ceiling in delimiters, never more than one open at a time.
  let wide: String = (0..MAX_NESTING_DEPTH * 8)
    .map(|i| format!("{{ f{i} }}\n"))
    .collect();
  let parse = parse_document(&wide);
  assert!(
    !parse.has_errors(),
    "{} sequential selection sets must cost one level, not {}",
    MAX_NESTING_DEPTH * 8,
    MAX_NESTING_DEPTH * 8
  );

  // The same **at** the ceiling: every sibling re-enters the deepest three levels in turn.
  //
  // Each `g(x: [1])` spends three of the budget on its own — the selection set it sits in, its
  // argument list, and its list value — so the outer nesting is sized to put the innermost of
  // those exactly at `MAX_NESTING_DEPTH`. A budget that leaked one level per sibling would refuse
  // the second one; a budget that leaked a fraction would refuse a later one.
  let outer = MAX_NESTING_DEPTH - 3;
  let mut deep_and_wide = String::new();
  for _ in 0..outer {
    deep_and_wide.push_str("{ f ");
  }
  for i in 0..MAX_NESTING_DEPTH * 4 {
    deep_and_wide.push_str(&format!(" g{i}(x: [1]) "));
  }
  for _ in 0..outer {
    deep_and_wide.push('}');
  }
  let parse = parse_document(&deep_and_wide);
  assert!(
    !parse.has_errors(),
    "siblings at the deepest accepted level must each be entered and left, not accumulated: {:?}",
    parse.diagnostics()
  );
}

/// The same bypass, aimed at the **value** cycles rather than the selection-set one.
///
/// Codex's finding named `{ ) f {`, which is `selection_set` recursing through `field`. It is not
/// the only cycle a stray closer can drive: `{ f(a: [ ) [ ) [ …` runs `list_value` into
/// `list_value`, and `{ f(a: { ) k: { ) k: …` runs `object_value` into `object_value`, with the
/// lexer's tally pinned at **3** in both cases because the `)` cancels each `[` or `{`.
///
/// Both were measured to abort a 2 MiB thread at 2 000 levels with only `selection_set` guarded —
/// which is why the budget is taken at *every* production that commits a nesting delimiter rather
/// than at the one shape the finding named. Deriving the fix from the exemplar would have left
/// two live cycles behind it.
#[cfg(all(feature = "rowan_0_17", feature = "std", feature = "graphql"))]
#[test]
fn the_value_cycles_have_the_same_bypass_and_the_same_bound() {
  use smear::parser::graphql::{kinds::SyntaxKind as K, lossless::parse_document};

  // `{ f(a: ` + one opener and one unmatched `)` per level.
  fn bypass(open: &str, levels: usize) -> String {
    let mut src = String::from("{ f(a: ");
    for _ in 0..levels {
      src.push_str(open);
    }
    src
  }

  for (open, kind) in [("[ ) ", K::ListValue), ("{ ) k: ", K::ObjectValue)] {
    // THE ORDERING GUARD, per cycle, on an input too shallow to overflow anything.
    let shallow = parse_document(&bypass(open, MAX_NESTING_DEPTH + 8));
    let deepest = shallow
      .syntax()
      .descendants()
      .filter(|n| n.kind() == kind)
      .map(|n| n.ancestors().filter(|a| a.kind() == kind).count())
      .max()
      .unwrap_or(0);
    assert!(
      deepest <= MAX_NESTING_DEPTH,
      "{kind:?} nested {deepest} deep under a ceiling of {MAX_NESTING_DEPTH}"
    );

    // Past where this cycle aborted with only `selection_set` guarded.
    let deep = bypass(open, 2_000);
    let parse = parse_document(&deep);
    assert!(parse.has_errors());
    assert_eq!(parse.syntax().text().to_string(), deep);
  }
}

/// The four productions that share a collection literal's `!`-then-`{` step — `set!` and `map!`,
/// each in an argument (`Value`) and in a variable's default (`Value[Const]`) — as the text in
/// front of the literal, its keyword, and the text after it.
#[cfg(feature = "graphqlx")]
const BANG_POSITIONS: [(&str, &str, &str); 4] = [
  ("{ f(a: ", "set", ") }"),
  ("{ f(a: ", "map", ") }"),
  ("query Q($v: Int = ", "set", ") { f }"),
  ("query Q($v: Int = ", "map", ") { f }"),
];

/// How many prefixes a deep cell chains. See
/// [`the_recovering_syntactic_door_refuses_a_bang_chain_at_its_first_brace`] for why this many.
#[cfg(feature = "graphqlx")]
const BANG_CHAIN: usize = 50_000;

/// `prefixes` copies of `keyword! `, then `0`, between `before` and `after`.
#[cfg(feature = "graphqlx")]
fn bang_chain(before: &str, keyword: &str, prefixes: usize, after: &str) -> String {
  let mut src =
    String::with_capacity(before.len() + prefixes * (keyword.len() + 2) + 1 + after.len());
  src.push_str(before);
  for _ in 0..prefixes {
    src.push_str(keyword);
    src.push_str("! ");
  }
  src.push('0');
  src.push_str(after);
  src
}

/// `set! set! set! … 0` — a value cycle with no delimiter in it at all, refused at the first `{`
/// it is missing.
///
/// # Why the ceiling cannot see it
///
/// Every bypass above still opens a bracket a level and defeats the *count* of them. This shape
/// opens none. `!` commits a collection, every member of a collection begins with a value, and
/// `set` and `map` start values — so a collection that read its members without first seeing its
/// `{` would let each prefix enter the next collection with nothing lexed for the tally to count,
/// and no syntactic production spends a frame budget of its own beside the tally. The brace
/// delimiter reads on in exactly that way under a **recovering** emitter: it reports the missing
/// opener, the report is recorded rather than raised, and the members follow. So the `{` is
/// refused before the delimiter is entered, by the one step the four productions in
/// [`BANG_POSITIONS`] share.
///
/// # Why a recovering emitter, when the documented entry points pin `Fatal`
///
/// Under `Fatal` the delimiter's report is itself the refusal, so no fail-fast cell can tell that
/// step from its absence. The productions are public and generic over the context, which makes a
/// recovering syntactic parse a reachable configuration — `syntactic_x_span_extent.rs` drives the
/// same door the same way — and it is the only one in which this cycle can form.
///
/// # Why the first assertions are the ordering guard
///
/// [`deep_input_returns_rather_than_aborting`]'s discipline, with the refusal's **position** as the
/// discriminating signal. A parse that reads past a missing `{` still returns an error, but from
/// where the members it read run out, at the far end of the chain. So each cell first pins the
/// refusal on the token straight after the `!` — `{` expected, that token found — over
/// `keyword! 1` and over a two-prefix chain, neither of which can overflow anything, and only then
/// hands the parser the deep chain.
///
/// # Why fifty thousand
///
/// A parser that read on would spend, per prefix, at least a `value` frame, the brace delimiter's
/// driver and its element closure, and `smear-lexer`'s `limits` measures one level of the
/// syntactic door at about 34 KiB of debug stack over inline fragments. At even one kibibyte a
/// prefix, [`BANG_CHAIN`] prefixes is twenty-four times the 2 MiB a test thread is handed, so a
/// regression the guard missed would abort the run rather than pass it.
#[cfg(feature = "graphqlx")]
#[test]
fn the_recovering_syntactic_door_refuses_a_bang_chain_at_its_first_brace() {
  use smear::{
    lexer::{
      graphqlx::syntactic::SyntacticTokenKind,
      tokora::{
        Parse as _, Parser, ParserContext, SimpleSpan, cache::DefaultCache, emitter::Verbose,
      },
    },
    parser::graphqlx::{
      GraphQLx,
      ast::Document,
      error::{ErrorData, Expectation, GraphqlxErrors},
      syntactic::{GraphqlxLexer, document},
    },
  };

  /// The recording emitter, with the grammar brand spelled out: `Emitter<'inp, L, Lang>` is
  /// implemented only where the brand matches.
  type RecoveringEmitter<'inp> = Verbose<GraphqlxErrors<&'inp str>, SimpleSpan, GraphQLx>;
  type RecoveringCtx<'inp> = ParserContext<
    'inp,
    GraphqlxLexer<'inp, str>,
    RecoveringEmitter<'inp>,
    DefaultCache<'inp, GraphqlxLexer<'inp, str>>,
    GraphQLx,
  >;

  /// Parses `src` through the document root with a recovering emitter at the default nesting
  /// ceiling, and asserts that what came back is the missing `{`, refused on `found` at `span`.
  fn assert_brace_refused(src: &str, span: SimpleSpan, found: SyntacticTokenKind, what: &str) {
    let parsed: Result<Document<&str>, GraphqlxErrors<&str>> =
      Parser::with_parser_and_context::<
        '_,
        GraphqlxLexer<'_, str>,
        Document<&str>,
        RecoveringCtx<'_>,
        _,
        GraphQLx,
      >(document, ParserContext::of(RecoveringEmitter::default()))
      .parse_str(src);
    let errors = match parsed {
      Ok(_) => panic!("{what}: parsed to a document, so nothing refused the missing `{{`"),
      Err(errors) => errors,
    };
    let Some(first) = errors.first() else {
      panic!("{what}: the parse returned a refusal holding no error");
    };
    assert_eq!(
      first.span(),
      span,
      "{what}: the refusal is not on the token after the `!`"
    );
    let ErrorData::UnexpectedToken(unexpected) = first.data() else {
      panic!(
        "{what}: the refusal is not an unexpected token: {:?}",
        first.data()
      );
    };
    assert_eq!(unexpected.expected(), &Expectation::LBrace, "{what}");
    assert_eq!(unexpected.found(), Some(&found), "{what}");
  }

  let mut cells = 0usize;
  for (before, keyword, after) in BANG_POSITIONS {
    // The token straight after the first `!`: a chain's second keyword, or the `1` of a pin.
    let at = before.len() + keyword.len() + "! ".len();
    let next_keyword = SimpleSpan::new(at, at + keyword.len());

    // THE GUARD, AND IT MUST STAY FIRST — see this function's docs.
    let pin = format!("{before}{keyword}! 1{after}");
    assert_brace_refused(
      &pin,
      SimpleSpan::new(at, at + 1),
      SyntacticTokenKind::Int,
      &pin,
    );
    cells += 1;
    let short = bang_chain(before, keyword, 2, after);
    assert_brace_refused(&short, next_keyword, SyntacticTokenKind::Identifier, &short);
    cells += 1;

    let deep = bang_chain(before, keyword, BANG_CHAIN, after);
    let what = format!("{BANG_CHAIN} `{keyword}!` prefixes after {before:?}");
    assert_brace_refused(&deep, next_keyword, SyntacticTokenKind::Identifier, &what);
    cells += 1;
  }

  // Four positions, and each is a pin, a guard chain and a deep chain.
  assert_eq!(cells, 4 * 3, "the cell set collapsed");
}

/// The lossless door refuses the same chain on the same token, and is bounded twice over.
///
/// `collection_body` spends a frame-budget level before it reads the `!`, so even a body that read
/// on past a missing `{` would go no deeper than the ceiling; and it does not read on, because its
/// `expect` for the `{` reports the mismatch and returns it, and the document root resynchronises
/// past the rest of the chain instead of descending into it.
///
/// The assertions are on the **first** diagnostic, because the recovery that follows reports the
/// rest of the chain on its own account: an error rather than a recovery hole, on the token
/// straight after the first `!`. `Parse` keeps a span, a severity and a skip count and drops the
/// typed payload, so the `{` expectation itself is the syntactic twin's to pin; position and
/// severity are what this door can be held to. The deep cells are the same [`BANG_CHAIN`]
/// prefixes, so the recovery over their tail is part of what has to return, and the tree has to
/// keep every byte of it.
#[cfg(all(feature = "rowan_0_17", feature = "std", feature = "graphqlx"))]
#[test]
fn the_lossless_door_refuses_a_bang_chain_on_the_same_token() {
  use smear::parser::graphqlx::lossless::parse_document;

  /// Asserts that the first diagnostic of `src`'s parse is an error over `span` rather than a
  /// recovery hole, and that the tree kept every byte.
  fn assert_brace_refused(src: &str, span: core::ops::Range<usize>, what: &str) {
    let parse = parse_document(src);
    let Some(first) = parse.diagnostics().first() else {
      panic!("{what}: the parse reported nothing");
    };
    assert_eq!(
      first.span(),
      span,
      "{what}: the refusal is not on the token after the `!`"
    );
    assert_eq!(first.severity(), tokora::emitter::Severity::Error, "{what}");
    assert!(
      first.skipped_tokens().is_none(),
      "{what}: the first report is a recovery hole, not the refusal"
    );
    let text = parse.syntax().text().to_string();
    assert!(
      text == src,
      "{what}: the tree kept {} of {} bytes, and the lossless guarantee survives a refusal",
      text.len(),
      src.len()
    );
  }

  let mut cells = 0usize;
  for (before, keyword, after) in BANG_POSITIONS {
    let at = before.len() + keyword.len() + "! ".len();

    let pin = format!("{before}{keyword}! 1{after}");
    assert_brace_refused(&pin, at..at + 1, &pin);
    cells += 1;

    let deep = bang_chain(before, keyword, BANG_CHAIN, after);
    let what = format!("{BANG_CHAIN} `{keyword}!` prefixes after {before:?}");
    assert_brace_refused(&deep, at..at + keyword.len(), &what);
    cells += 1;
  }

  // Four positions, and each is a pin and a deep chain.
  assert_eq!(cells, 4 * 2, "the cell set collapsed");
}

/// `use a::{a::{… b …}}`: `depth` groups, one `{` each — the one recursive position a `use` item
/// has.
#[cfg(feature = "graphqlx")]
fn use_groups(depth: usize) -> String {
  let mut src = String::with_capacity(depth * 5 + 8);
  src.push_str("use ");
  for _ in 0..depth {
    src.push_str("a::{");
  }
  src.push('b');
  for _ in 0..depth {
    src.push('}');
  }
  src
}

/// `use a::{ ) a::{ ) … b }…`: the recovery bypass aimed at a group — every `)` undoes the `{` in
/// front of it on the lexer's pair-blind tally, so the tally reads 1 however deep the groups go.
#[cfg(feature = "graphqlx")]
fn use_group_bypass(depth: usize) -> String {
  let mut src = String::with_capacity(depth * 8 + 8);
  src.push_str("use ");
  for _ in 0..depth {
    src.push_str("a::{ ) ");
  }
  src.push('b');
  for _ in 0..depth {
    src.push('}');
  }
  src
}

/// How deep the groups of a syntactic document's `use` items nest: the tree's own record of how
/// far the parse recursed. Walked with a stack, so a deep tree costs this no native frame.
#[cfg(feature = "graphqlx")]
fn syntactic_group_depth(document: &smear::parser::graphqlx::ast::Document<&str>) -> usize {
  use smear::parser::graphqlx::ast::{DocumentItem, UseTree, UseTreeKind};

  let mut pending: Vec<(&UseTree<&str>, usize)> = document
    .definitions()
    .iter()
    .filter_map(|item| match item {
      DocumentItem::Use(definition) => Some((definition.tree(), 0)),
      _ => None,
    })
    .collect();
  let mut deepest = 0;
  while let Some((tree, depth)) = pending.pop() {
    deepest = deepest.max(depth);
    if let UseTreeKind::Group(trees) = tree.kind() {
      pending.extend(trees.iter().map(|member| (member, depth + 1)));
    }
  }
  deepest
}

/// A `use` item's groups are held by the same ceiling, and a chain far past it returns.
///
/// A group is entered only on a `{` it has already peeked, so every level spends one bracket of
/// the lexer's tally exactly as a selection set does. The guard comes first, for the reason
/// [`deep_input_returns_rather_than_aborting`] gives: a regressed ceiling must be a red test, not a
/// dead runner.
#[cfg(feature = "graphqlx")]
#[test]
fn a_use_group_chain_is_refused_at_the_ceiling_and_returns() {
  use smear::{
    lexer::tokora::{Parse as _, Parser},
    parser::graphqlx::{
      GraphQLx,
      ast::Document,
      error::GraphqlxErrors,
      syntactic::{GraphqlxLexer, document},
    },
  };

  fn parse(src: &str) -> bool {
    Parser::with_parser::<GraphqlxLexer<'_, str>, Document<&str>, GraphqlxErrors<&str>, _, GraphQLx>(
      document,
    )
    .parse_str(src)
    .is_ok()
  }

  // THE GUARD, AND IT MUST STAY FIRST.
  assert!(
    parse(&use_groups(MAX_NESTING_DEPTH)),
    "{MAX_NESTING_DEPTH} nested groups are inside the budget and must parse"
  );
  assert!(
    !parse(&use_groups(MAX_NESTING_DEPTH + 1)),
    "{} nested groups must be refused before anything deep is handed to the parser",
    MAX_NESTING_DEPTH + 1
  );

  for depth in [1_000, 100_000] {
    assert!(
      !parse(&use_groups(depth)),
      "{depth} nested groups must return a refusal rather than overflow the native stack"
    );
  }
  // The bypass is refused at its first `)`, which no group may hold, however long the chain.
  for depth in [3, BRACELESS_CHAIN] {
    assert!(
      !parse(&use_group_bypass(depth)),
      "{depth} bypass levels must be refused"
    );
  }
}

/// The same chains under a **recovering** emitter, where the brace delimiter would read members
/// after a missing opener.
///
/// It never gets the chance: a group is entered only on a `{` the tree has already peeked, and a
/// `{` past the ceiling reaches the parser as the lexer's error rather than as a bracket. So the
/// groups stop nesting at the ceiling whatever the emitter records, and the bypass — whose tally
/// reads 1 the whole way — is refused at its first `)`, because a group's member starts with a name
/// and a refusal there is an `Err`, not a report.
#[cfg(feature = "graphqlx")]
#[test]
fn a_use_group_chain_under_a_recovering_emitter_nests_no_deeper_than_the_ceiling() {
  use smear::{
    lexer::{
      graphqlx::syntactic::SyntacticTokenKind,
      tokora::{
        Parse as _, Parser, ParserContext, SimpleSpan, cache::DefaultCache, emitter::Verbose,
      },
    },
    parser::graphqlx::{
      GraphQLx,
      ast::Document,
      error::{Expectation, GraphqlxErrors},
      syntactic::{GraphqlxLexer, document},
    },
  };

  type RecoveringEmitter<'inp> = Verbose<GraphqlxErrors<&'inp str>, SimpleSpan, GraphQLx>;
  type RecoveringCtx<'inp> = ParserContext<
    'inp,
    GraphqlxLexer<'inp, str>,
    RecoveringEmitter<'inp>,
    DefaultCache<'inp, GraphqlxLexer<'inp, str>>,
    GraphQLx,
  >;

  fn recovering(src: &str) -> Result<Document<&str>, GraphqlxErrors<&str>> {
    Parser::with_parser_and_context::<
      '_,
      GraphqlxLexer<'_, str>,
      Document<&str>,
      RecoveringCtx<'_>,
      _,
      GraphQLx,
    >(document, ParserContext::of(RecoveringEmitter::default()))
    .parse_str(src)
  }

  /// A refusal, or a tree whose groups stop at the ceiling.
  fn bounded(src: &str, what: &str) {
    match recovering(src) {
      Err(errors) => assert!(
        !errors.is_empty(),
        "{what}: the parse returned a refusal holding no error"
      ),
      Ok(parsed) => {
        let depth = syntactic_group_depth(&parsed);
        assert!(
          depth <= MAX_NESTING_DEPTH,
          "{what}: the groups nested {depth} deep under a ceiling of {MAX_NESTING_DEPTH}"
        );
      }
    }
  }

  // THE GUARD, AND IT MUST STAY FIRST: inside the ceiling the chain is a clean parse, and one past
  // it — too shallow to overflow anything — is held at the ceiling.
  let inside = use_groups(MAX_NESTING_DEPTH);
  let parsed = recovering(&inside).expect("inside the ceiling it parses");
  assert_eq!(syntactic_group_depth(&parsed), MAX_NESTING_DEPTH);
  bounded(&use_groups(MAX_NESTING_DEPTH + 1), "one past the ceiling");

  for depth in [1_000, 100_000] {
    bounded(&use_groups(depth), &format!("{depth} nested groups"));
  }

  // The bypass: refused at the first `)`, where a group's first tree must start with a name.
  for depth in [3, BRACELESS_CHAIN] {
    let src = use_group_bypass(depth);
    let at = src.find(')').expect("the chain holds a `)`");
    assert_eq!(
      graphqlx_recovering_refusal(&src, &format!("{depth} bypass levels")),
      (
        at..at + 1,
        Some(SyntacticTokenKind::RParen),
        Expectation::Name
      ),
      "{depth} bypass levels: the first group must refuse its `)` rather than read past it"
    );
  }
}

/// The lossless door holds the same chains, and its bound is the parse's own.
///
/// A group opens through `depth::descend` before it reads its `{`, so the bypass — which the
/// lexer's tally cannot see — still spends a frame a level and is refused at the ceiling, where the
/// syntactic door refuses it at its first `)`. Both doors return, and the tree keeps every byte.
#[cfg(all(feature = "rowan_0_17", feature = "std", feature = "graphqlx"))]
#[test]
fn the_lossless_door_refuses_a_use_group_chain_at_the_ceiling_and_returns() {
  use smear::parser::graphqlx::{
    kinds::SyntaxKind as K,
    lossless::{Parse, parse_document},
  };

  /// How many groups enclose the deepest tree: the tree's record of how far the parse recursed.
  fn deepest(parse: &Parse) -> usize {
    parse
      .syntax()
      .descendants()
      .filter(|node| node.kind() == K::UseTree)
      .map(|node| {
        node
          .ancestors()
          .skip(1)
          .filter(|ancestor| ancestor.kind() == K::UseTree)
          .count()
      })
      .max()
      .unwrap_or(0)
  }

  // THE GUARD, AND IT MUST STAY FIRST.
  let inside = parse_document(&use_groups(MAX_NESTING_DEPTH));
  assert!(
    inside.diagnostics().is_empty(),
    "inside the budget the ceiling must be silent"
  );
  assert_eq!(deepest(&inside), MAX_NESTING_DEPTH);
  let over = use_groups(MAX_NESTING_DEPTH + 1);
  let parse = parse_document(&over);
  assert!(parse.has_errors(), "one past the ceiling must be refused");
  assert!(
    deepest(&parse) <= MAX_NESTING_DEPTH,
    "the refusal must come before the parse descends past the ceiling"
  );
  let shallow = parse_document(&use_group_bypass(MAX_NESTING_DEPTH + 8));
  assert!(
    deepest(&shallow) <= MAX_NESTING_DEPTH,
    "the bypass nested {} groups under a ceiling of {MAX_NESTING_DEPTH}",
    deepest(&shallow)
  );

  for src in [
    use_groups(1_000),
    use_groups(100_000),
    use_group_bypass(BRACELESS_CHAIN),
  ] {
    let parse = parse_document(&src);
    assert!(
      parse.has_errors(),
      "{} bytes of nested groups must be refused",
      src.len()
    );
    assert_eq!(
      parse.syntax().text().to_string(),
      src,
      "the lossless guarantee survives the refusal"
    );
  }
}

/// Width costs nothing: a group of a hundred thousand trees and a path of a hundred thousand
/// segments are read in loops, and both doors accept them.
///
/// A group's members are a repetition and a path's `::` continuation is a `while`, so neither
/// spends a level of either budget. A member or a segment that recursed instead would refuse these
/// at the ceiling, which no depth gate above can tell from a correct parse.
#[cfg(feature = "graphqlx")]
#[test]
fn a_flat_use_chain_costs_no_depth() {
  use smear::{
    lexer::tokora::{Parse as _, Parser},
    parser::graphqlx::{
      GraphQLx,
      ast::Document,
      error::GraphqlxErrors,
      syntactic::{GraphqlxLexer, document},
    },
  };

  const WIDTH: usize = 100_000;
  let wide = format!(
    "use a::{{{}}}",
    (0..WIDTH)
      .map(|i| format!("b{i}"))
      .collect::<Vec<_>>()
      .join(" ")
  );
  let long = format!(
    "use a{}",
    (0..WIDTH).map(|i| format!("::b{i}")).collect::<String>()
  );

  for src in [&wide, &long] {
    assert!(
      Parser::with_parser::<
        GraphqlxLexer<'_, str>,
        Document<&str>,
        GraphqlxErrors<&str>,
        _,
        GraphQLx,
      >(document,)
      .parse_str(src)
      .is_ok(),
      "the syntactic door must accept {} bytes of width",
      src.len()
    );
    #[cfg(all(feature = "rowan_0_17", feature = "std"))]
    {
      let parse = smear::parser::graphqlx::lossless::parse_document(src);
      assert!(
        parse.diagnostics().is_empty(),
        "the lossless door must accept {} bytes of width",
        src.len()
      );
      assert_eq!(parse.syntax().text().to_string(), *src);
    }
  }
}

/// Selects a cell's deep syntactic parse in the re-executed child. Absent in the parent.
#[cfg(all(feature = "rowan_0_17", feature = "std", feature = "graphqlx"))]
const CHILD: &str = "SMEAR_NESTING_DEPTH_CHILD";

/// The child's exit code when its parse returned and accepted the chain.
#[cfg(all(feature = "rowan_0_17", feature = "std", feature = "graphqlx"))]
const PARSED: i32 = 70;

/// The child's exit code when its parse returned and refused the chain.
#[cfg(all(feature = "rowan_0_17", feature = "std", feature = "graphqlx"))]
const REFUSED: i32 = 71;

/// How many lines of a dead child's stderr a failure shows: the overflow's own report and the lines
/// in front of it.
#[cfg(all(feature = "rowan_0_17", feature = "std", feature = "graphqlx"))]
const STDERR_TAIL: usize = 20;

/// Runs one cell's deep parse in a child process and returns what the child's exit looked like.
///
/// The child is this test binary re-executed on that one test, with [`CHILD`] set — the mechanism
/// `leaf_obligation.rs` runs its payloads by. A stack overflow aborts the process it happens in,
/// and an abort in this one would end the binary rather than fail a test; in the child it ends only
/// the child.
#[cfg(all(feature = "rowan_0_17", feature = "std", feature = "graphqlx"))]
fn run_child(test: &str) -> std::process::Output {
  run_child_with(test, &[])
}

/// [`run_child`], with `vars` set in the child's environment beside [`CHILD`]: what a cell that
/// runs more than one deep parse tells its child to run.
#[cfg(all(feature = "rowan_0_17", feature = "std", feature = "graphqlx"))]
fn run_child_with(test: &str, vars: &[(&str, String)]) -> std::process::Output {
  let mut command = std::process::Command::new(std::env::current_exe().expect("current_exe"));
  command
    .args(["--exact", test, "--nocapture", "--test-threads=1"])
    .env(CHILD, "deep parse");
  for (key, value) in vars {
    command.env(key, value);
  }
  command.output().expect("spawn the child test binary")
}

/// What the child's parse answered, read off its exit: [`PARSED`] or [`REFUSED`] when the parse
/// returned, and a failure of the calling cell otherwise.
///
/// A stack overflow is the child dying before its parse returned — `signal: 6 (SIGABRT)` on Unix,
/// `0xc00000fd` on Windows — and the failure names the depth, the child's status and the end of its
/// stderr. A clean exit is a filter that selected no test, and libtest's 101 is a panic in it; each
/// is told apart rather than read as a parse.
#[cfg(all(feature = "rowan_0_17", feature = "std", feature = "graphqlx"))]
fn the_child_parsed(output: &std::process::Output, depth: usize, chain: &str) -> bool {
  let tail = || {
    let stderr = String::from_utf8_lossy(&output.stderr);
    let lines: Vec<&str> = stderr.lines().collect();
    lines[lines.len().saturating_sub(STDERR_TAIL)..].join("\n")
  };
  match output.status.code() {
    Some(PARSED) => true,
    Some(REFUSED) => false,
    Some(0) => panic!(
      "the child exited 0 without reaching its parse, so its `--exact` filter selected no test; \
       its stderr ends:\n{}",
      tail()
    ),
    Some(101) => panic!(
      "the syntactic parse of {depth} {chain} panicked in the child that runs it, which exited \
       101; its stderr ends:\n{}",
      tail()
    ),
    _ => panic!(
      "the syntactic parse of {depth} {chain} overflowed the stack libtest gives a test: the \
       child that runs it exited with {}, and its stderr ends:\n{}",
      output.status,
      tail()
    ),
  }
}

/// A `use`-group chain at **twice** the default ceiling returns on the default test thread, in
/// both layers — the lower bound `smear-lexer/src/limits.rs` records for the syntactic cycle. For
/// the lossless one it records a deeper bound, from the `use_group` cell of
/// `a_refusal_is_one_diagnostic_at_every_cycle`.
///
/// The ceiling is raised for this cell only, through the two doors' own knobs, and the guard comes
/// first: at the default ceiling one level past it is refused in both layers, so the raised parses
/// below are the only deep ones this test makes. Nothing bisects the cycle; what this proves is
/// that 48 levels return on the 2 MiB thread libtest hands every test, and nothing above it.
///
/// The syntactic parse at twice the ceiling runs in a child process, through `run_child`, on the
/// thread libtest spawns for the child's one test. std sizes that thread by the rule it sized this
/// one by — `RUST_MIN_STACK`, which the child inherits, or else the platform default of 2 MiB — so
/// the child measures the stack this cell's name means. An overflow there fails this cell instead
/// of aborting the binary. The guard and the lossless parse stay here.
#[cfg(all(feature = "rowan_0_17", feature = "std", feature = "graphqlx"))]
#[test]
fn a_use_group_chain_at_twice_the_ceiling_returns_on_the_default_thread() {
  use smear::{
    lexer::{
      graphqlx::syntactic::SyntacticState,
      limits::{LosslessLimits, SyntacticLimits},
      tokora::{Parse as _, Parser},
    },
    parser::graphqlx::{
      GraphQLx,
      ast::Document,
      error::GraphqlxErrors,
      lossless::{parse_document, parse_document_with_limits},
      syntactic::{GraphqlxLexer, document},
    },
  };

  const TWICE: usize = MAX_NESTING_DEPTH * 2;
  const CELL: &str = "a_use_group_chain_at_twice_the_ceiling_returns_on_the_default_thread";

  fn syntactic(src: &str, limits: SyntacticLimits) -> bool {
    Parser::with_parser::<GraphqlxLexer<'_, str>, Document<&str>, GraphqlxErrors<&str>, _, GraphQLx>(
      document,
    )
    .parse_str_with_state(src, SyntacticState::new(limits))
    .is_ok()
  }

  // THE CHILD: this cell re-executed by `run_child`, after the parent's guard has passed. It runs
  // the one syntactic parse at twice the ceiling, on the thread libtest gave it, and answers through
  // its exit status.
  if std::env::var_os(CHILD).is_some() {
    let parsed = syntactic(
      &use_groups(TWICE),
      SyntacticLimits::with_max_nesting_depth(TWICE),
    );
    std::process::exit(if parsed { PARSED } else { REFUSED });
  }

  // THE GUARD, AND IT MUST STAY FIRST.
  let over = use_groups(MAX_NESTING_DEPTH + 1);
  assert!(
    !syntactic(&over, SyntacticLimits::default()),
    "the syntactic ceiling must hold at its default before anything deeper is parsed"
  );
  assert!(
    parse_document(&over).has_errors(),
    "the lossless ceiling must hold at its default before anything deeper is parsed"
  );

  let src = use_groups(TWICE);
  let parse = parse_document_with_limits(&src, LosslessLimits::with_max_nesting_depth(TWICE));
  assert!(
    parse.diagnostics().is_empty(),
    "{TWICE} nested groups must parse in the lossless layer under a ceiling of {TWICE}"
  );
  assert!(
    the_child_parsed(&run_child(CELL), TWICE, "nested groups"),
    "{TWICE} nested groups must parse in the syntactic layer under a ceiling of {TWICE}"
  );
}

/// `mod a { mod a { … } }`: `depth` modules, one `{` each — the one recursive position a module
/// has.
#[cfg(feature = "graphqlx")]
fn mod_chain(depth: usize) -> String {
  let mut src = String::with_capacity(depth * 9);
  for _ in 0..depth {
    src.push_str("mod a { ");
  }
  for _ in 0..depth {
    src.push('}');
  }
  src
}

/// `mod a { ) mod a { ) … }`: the recovery bypass aimed at a module's body — every `)` undoes the
/// `{` in front of it on the lexer's pair-blind tally, so the tally reads 1 however deep the bodies
/// go.
#[cfg(feature = "graphqlx")]
fn mod_bypass(depth: usize) -> String {
  let mut src = String::with_capacity(depth * 11);
  for _ in 0..depth {
    src.push_str("mod a { ) ");
  }
  for _ in 0..depth {
    src.push('}');
  }
  src
}

/// `mod a mod a mod a …`: `count` modules and no body at all — each `{` stands where the next
/// `mod` is, so a body entered without its `{` would read the next module as its item.
#[cfg(feature = "graphqlx")]
fn braceless_mods(count: usize) -> String {
  "mod a ".repeat(count)
}

/// How deep a syntactic document's modules nest, counting the outermost as one: the tree's own
/// record of how far the parse recursed. Walked with a stack, so a deep tree costs this no native
/// frame.
#[cfg(feature = "graphqlx")]
fn syntactic_mod_depth(document: &smear::parser::graphqlx::ast::Document<&str>) -> usize {
  use smear::parser::graphqlx::ast::{DocumentItem, ModDefinition, TypeSystemItem};

  let mut pending: Vec<(&ModDefinition<&str>, usize)> = document
    .definitions()
    .iter()
    .filter_map(|item| match item {
      DocumentItem::Mod(module) => Some((module, 1)),
      _ => None,
    })
    .collect();
  let mut deepest = 0;
  while let Some((module, depth)) = pending.pop() {
    deepest = deepest.max(depth);
    pending.extend(module.items().iter().filter_map(|item| match item {
      TypeSystemItem::Mod(inner) => Some((inner, depth + 1)),
      _ => None,
    }));
  }
  deepest
}

/// A module chain is held by the same ceiling, and a chain far past it returns.
///
/// A body is entered only on a `{` its module has already peeked, so every level spends one bracket
/// of the lexer's tally exactly as a selection set does. The guard comes first, for the reason
/// [`deep_input_returns_rather_than_aborting`] gives: a regressed ceiling must be a red test, not a
/// dead runner.
#[cfg(feature = "graphqlx")]
#[test]
fn a_mod_chain_is_refused_at_the_ceiling_and_returns() {
  use smear::{
    lexer::tokora::{Parse as _, Parser},
    parser::graphqlx::{
      GraphQLx,
      ast::Document,
      error::GraphqlxErrors,
      syntactic::{GraphqlxLexer, document},
    },
  };

  fn parse(src: &str) -> bool {
    Parser::with_parser::<GraphqlxLexer<'_, str>, Document<&str>, GraphqlxErrors<&str>, _, GraphQLx>(
      document,
    )
    .parse_str(src)
    .is_ok()
  }

  // THE GUARD, AND IT MUST STAY FIRST.
  assert!(
    parse(&mod_chain(MAX_NESTING_DEPTH)),
    "{MAX_NESTING_DEPTH} nested modules are inside the budget and must parse"
  );
  assert!(
    !parse(&mod_chain(MAX_NESTING_DEPTH + 1)),
    "{} nested modules must be refused before anything deep is handed to the parser",
    MAX_NESTING_DEPTH + 1
  );

  for depth in [1_000, 100_000] {
    assert!(
      !parse(&mod_chain(depth)),
      "{depth} nested modules must return a refusal rather than overflow the native stack"
    );
  }
  // The bypass is refused at its first `)`, which starts no item, however long the chain.
  for depth in [3, BRACELESS_CHAIN] {
    assert!(
      !parse(&mod_bypass(depth)),
      "{depth} bypass levels must be refused"
    );
  }
  // And a chain of modules with no body is refused at its second `mod`, where the first one's `{`
  // belongs.
  assert!(
    !parse(&braceless_mods(BRACELESS_CHAIN)),
    "{BRACELESS_CHAIN} body-less modules must be refused"
  );
}

/// The same chains under a **recovering** emitter, where the brace delimiter would read items after
/// a missing opener.
///
/// It never gets the chance: a body is entered only on a `{` the module has already peeked, and a
/// `{` past the ceiling reaches the parser as the lexer's error rather than as a bracket. So the
/// modules stop nesting at the ceiling whatever the emitter records; the bypass — whose tally reads
/// 1 the whole way — is refused at its first `)`, because an item starts with a keyword or a string
/// and a refusal there is an `Err`, not a report; and a module with no `{` is refused at the token
/// standing in its place, so `mod a mod a …` stops at its sixth byte however long it is.
#[cfg(feature = "graphqlx")]
#[test]
fn a_mod_chain_under_a_recovering_emitter_nests_no_deeper_than_the_ceiling() {
  use smear::{
    lexer::{
      graphqlx::syntactic::SyntacticTokenKind,
      tokora::{
        Parse as _, Parser, ParserContext, SimpleSpan, cache::DefaultCache, emitter::Verbose,
      },
    },
    parser::graphqlx::{
      GraphQLx,
      ast::Document,
      error::{Expectation, GraphqlxErrors},
      syntactic::{GraphqlxLexer, document},
    },
  };

  type RecoveringEmitter<'inp> = Verbose<GraphqlxErrors<&'inp str>, SimpleSpan, GraphQLx>;
  type RecoveringCtx<'inp> = ParserContext<
    'inp,
    GraphqlxLexer<'inp, str>,
    RecoveringEmitter<'inp>,
    DefaultCache<'inp, GraphqlxLexer<'inp, str>>,
    GraphQLx,
  >;

  fn recovering(src: &str) -> Result<Document<&str>, GraphqlxErrors<&str>> {
    Parser::with_parser_and_context::<
      '_,
      GraphqlxLexer<'_, str>,
      Document<&str>,
      RecoveringCtx<'_>,
      _,
      GraphQLx,
    >(document, ParserContext::of(RecoveringEmitter::default()))
    .parse_str(src)
  }

  /// A refusal, or a tree whose modules stop at the ceiling.
  fn bounded(src: &str, what: &str) {
    match recovering(src) {
      Err(errors) => assert!(
        !errors.is_empty(),
        "{what}: the parse returned a refusal holding no error"
      ),
      Ok(parsed) => {
        let depth = syntactic_mod_depth(&parsed);
        assert!(
          depth <= MAX_NESTING_DEPTH,
          "{what}: the modules nested {depth} deep under a ceiling of {MAX_NESTING_DEPTH}"
        );
      }
    }
  }

  // THE GUARD, AND IT MUST STAY FIRST: inside the ceiling the chain is a clean parse, and one past
  // it — too shallow to overflow anything — is held at the ceiling.
  let inside = mod_chain(MAX_NESTING_DEPTH);
  let parsed = recovering(&inside).expect("inside the ceiling it parses");
  assert_eq!(syntactic_mod_depth(&parsed), MAX_NESTING_DEPTH);
  bounded(&mod_chain(MAX_NESTING_DEPTH + 1), "one past the ceiling");

  for depth in [1_000, 100_000] {
    bounded(&mod_chain(depth), &format!("{depth} nested modules"));
  }

  // The bypass: refused at the first `)`, where a body's first item must start.
  for depth in [3, BRACELESS_CHAIN] {
    let src = mod_bypass(depth);
    let at = src.find(')').expect("the chain holds a `)`");
    assert_eq!(
      graphqlx_recovering_refusal(&src, &format!("{depth} bypass levels")),
      (
        at..at + 1,
        Some(SyntacticTokenKind::RParen),
        Expectation::Production("a use item, a module, a type-system definition or an extension")
      ),
      "{depth} bypass levels: the first body must refuse its `)` rather than read past it"
    );
  }

  // No braces at all: refused at the second `mod`, which stands where the first module's `{`
  // belongs, and nothing after it is read.
  for count in [2, BRACELESS_CHAIN] {
    let src = braceless_mods(count);
    assert_eq!(
      graphqlx_recovering_refusal(&src, &format!("{count} body-less modules")),
      (
        6..9,
        Some(SyntacticTokenKind::Identifier),
        Expectation::LBrace
      ),
      "{count} body-less modules: the first must refuse the token standing where its `{{` belongs"
    );
  }
}

/// `mod m { schema query: T } mod m { schema query: T } … mod leaf {} } … }`: `count` modules, each
/// holding a schema definition whose root operations have no `{`, then the next module; a
/// `mod leaf {}` and `count` closing braces end it.
///
/// The `}` after each `query: T` is its module's. Root operations entered without their `{` would
/// close on it, the module's body would read on, and the next module would nest inside it: a native
/// frame a level, while the lexer's tally, which each of those `}` brings back to 0, never reads
/// more than 1.
#[cfg(feature = "graphqlx")]
fn braceless_schema_mods(count: usize) -> String {
  let mut src = String::with_capacity(count * 28 + 11);
  for _ in 0..count {
    src.push_str("mod m { schema query: T } ");
  }
  src.push_str("mod leaf {}");
  for _ in 0..count {
    src.push_str(" }");
  }
  src
}

/// A schema missing its `{` inside a module is refused there under a **recovering** emitter, so a
/// [`braceless_schema_mods`] chain stops at its first `query` however long it is.
///
/// Left to the brace delimiter, a recording emitter takes the missing opener as a report and the
/// delimiter reads on: the modules nest a level per module in the source, past the ceiling, and at
/// [`BRACELESS_CHAIN`] modules that is a `SIGABRT` rather than a red test. The schema's refusal is
/// returned, so an `Err` holding that one error is the parse stopping in the first module.
///
/// # Why the first count is the ordering guard
///
/// [`MAX_NESTING_DEPTH`] modules overflow nothing, so the assertion is reachable whatever the parser
/// does, and a parser that reads on returns a tree a level past the ceiling there. Only once it
/// holds is the [`BRACELESS_CHAIN`] chain handed over.
#[cfg(feature = "graphqlx")]
#[test]
fn a_schema_missing_its_brace_in_a_module_chain_is_refused_in_the_first_module() {
  use smear::{
    lexer::{
      graphqlx::syntactic::SyntacticTokenKind,
      tokora::{
        Parse as _, Parser, ParserContext, SimpleSpan, cache::DefaultCache, emitter::Verbose,
      },
    },
    parser::graphqlx::{
      GraphQLx,
      ast::Document,
      error::{ErrorData, Expectation, GraphqlxErrors},
      syntactic::{GraphqlxLexer, document},
    },
  };

  type RecoveringEmitter<'inp> = Verbose<GraphqlxErrors<&'inp str>, SimpleSpan, GraphQLx>;
  type RecoveringCtx<'inp> = ParserContext<
    'inp,
    GraphqlxLexer<'inp, str>,
    RecoveringEmitter<'inp>,
    DefaultCache<'inp, GraphqlxLexer<'inp, str>>,
    GraphQLx,
  >;

  // THE GUARD, AND IT MUST STAY FIRST — see this function's docs.
  for count in [MAX_NESTING_DEPTH, MAX_NESTING_DEPTH + 1, BRACELESS_CHAIN] {
    let src = braceless_schema_mods(count);
    let query = src.find("query").expect("the chain holds a schema");
    let parsed = Parser::with_parser_and_context::<
      '_,
      GraphqlxLexer<'_, str>,
      Document<&str>,
      RecoveringCtx<'_>,
      _,
      GraphQLx,
    >(document, ParserContext::of(RecoveringEmitter::default()))
    .parse_str(&src);
    let errors = match parsed {
      Err(errors) => errors,
      Ok(parsed) => panic!(
        "{count} modules: the recovering parse returned a tree whose modules nest {} deep under a \
         ceiling of {MAX_NESTING_DEPTH}",
        syntactic_mod_depth(&parsed)
      ),
    };
    assert_eq!(
      errors.len(),
      1,
      "{count} modules: a refusal is one error: {errors:?}"
    );
    let error = &errors[0];
    let ErrorData::UnexpectedToken(token) = error.data() else {
      panic!(
        "{count} modules: refused with {:?} where an unexpected token belongs",
        error.data()
      );
    };
    let span = error.span();
    assert_eq!(
      (
        span.start()..span.end(),
        token.found().copied(),
        *token.expected()
      ),
      (
        query..query + "query".len(),
        Some(SyntacticTokenKind::Identifier),
        Expectation::LBrace
      ),
      "{count} modules: the first schema must refuse `query` where its `{{` belongs"
    );
  }
}

/// The lossless door holds the same chains, and its bound is the parse's own.
///
/// A body opens through `depth::descend` before it reads its `{`, so the bypass — which the lexer's
/// tally cannot see — still spends a frame a level and is refused at the ceiling, where the
/// syntactic door refuses it at its first `)`. A module with no `{` is reported and closed without a
/// body, so the braceless chain is a run of sibling modules rather than a nest. Every door returns,
/// and the tree keeps every byte.
///
/// What is counted is **bodies**. A refusal ends the document and every module on the way out
/// still keeps its node, so the module the ceiling refused sits inside the ones around it, a
/// header with no body: one node deeper than the parse ever descended.
#[cfg(all(feature = "rowan_0_17", feature = "std", feature = "graphqlx"))]
#[test]
fn the_lossless_door_refuses_a_mod_chain_at_the_ceiling_and_returns() {
  use smear::parser::graphqlx::{
    kinds::SyntaxKind as K,
    lossless::{Parse, SyntaxNode, parse_document},
  };

  fn is_module(node: &SyntaxNode) -> bool {
    node.kind() == K::ModDefinition
  }

  /// A module whose body the parse entered, which is one that holds its `{`.
  fn has_body(node: &SyntaxNode) -> bool {
    is_module(node)
      && node
        .children_with_tokens()
        .any(|child| child.kind() == K::LBrace)
  }

  /// How many `counted` nodes enclose the deepest one, counting itself. Over [`has_body`] it is
  /// the tree's record of how far the parse recursed.
  fn deepest(parse: &Parse, counted: fn(&SyntaxNode) -> bool) -> usize {
    parse
      .syntax()
      .descendants()
      .filter(counted)
      .map(|node| node.ancestors().filter(counted).count())
      .max()
      .unwrap_or(0)
  }

  // THE GUARD, AND IT MUST STAY FIRST.
  let inside = parse_document(&mod_chain(MAX_NESTING_DEPTH));
  assert!(
    inside.diagnostics().is_empty(),
    "inside the budget the ceiling must be silent"
  );
  assert_eq!(deepest(&inside, has_body), MAX_NESTING_DEPTH);
  let over = mod_chain(MAX_NESTING_DEPTH + 1);
  let parse = parse_document(&over);
  assert!(parse.has_errors(), "one past the ceiling must be refused");
  assert!(
    deepest(&parse, has_body) <= MAX_NESTING_DEPTH,
    "the refusal must come before the parse descends past the ceiling"
  );
  let shallow = parse_document(&mod_bypass(MAX_NESTING_DEPTH + 8));
  assert!(
    deepest(&shallow, has_body) <= MAX_NESTING_DEPTH,
    "the bypass entered {} nested bodies under a ceiling of {MAX_NESTING_DEPTH}",
    deepest(&shallow, has_body)
  );

  for src in [
    mod_chain(1_000),
    mod_chain(100_000),
    mod_bypass(BRACELESS_CHAIN),
  ] {
    let parse = parse_document(&src);
    assert!(
      parse.has_errors(),
      "{} bytes of nested modules must be refused",
      src.len()
    );
    assert_eq!(
      parse.syntax().text().to_string(),
      src,
      "the lossless guarantee survives the refusal"
    );
  }

  let braceless = braceless_mods(BRACELESS_CHAIN);
  let parse = parse_document(&braceless);
  assert!(parse.has_errors(), "body-less modules must be reported");
  assert_eq!(parse.syntax().text().to_string(), braceless);
  assert_eq!(
    deepest(&parse, is_module),
    1,
    "a module with no `{{` holds nothing, so the chain does not nest"
  );
}

/// Width costs nothing: a module of a hundred thousand items is read in a loop, and both doors
/// accept it.
///
/// A body's items are a repetition, so they spend no level of either budget. An item that recursed
/// instead would refuse this at the ceiling, which no depth gate above can tell from a correct
/// parse.
#[cfg(feature = "graphqlx")]
#[test]
fn a_flat_mod_body_costs_no_depth() {
  use smear::{
    lexer::tokora::{Parse as _, Parser},
    parser::graphqlx::{
      GraphQLx,
      ast::Document,
      error::GraphqlxErrors,
      syntactic::{GraphqlxLexer, document},
    },
  };

  const WIDTH: usize = 100_000;
  let wide = format!(
    "mod a {{ {} }}",
    (0..WIDTH)
      .map(|i| format!("scalar S{i}"))
      .collect::<Vec<_>>()
      .join(" ")
  );

  assert!(
    Parser::with_parser::<GraphqlxLexer<'_, str>, Document<&str>, GraphqlxErrors<&str>, _, GraphQLx>(
      document,
    )
    .parse_str(&wide)
    .is_ok(),
    "the syntactic door must accept {} bytes of width",
    wide.len()
  );
  #[cfg(all(feature = "rowan_0_17", feature = "std"))]
  {
    let parse = smear::parser::graphqlx::lossless::parse_document(&wide);
    assert!(
      parse.diagnostics().is_empty(),
      "the lossless door must accept {} bytes of width",
      wide.len()
    );
    assert_eq!(parse.syntax().text().to_string(), wide);
  }
}

/// A module chain at **twice** the default ceiling returns on the default test thread, in both
/// layers — the lower bound `smear-lexer/src/limits.rs` records for the cycle.
///
/// The ceiling is raised for this cell only, through the two doors' own knobs, and the guard comes
/// first: at the default ceiling one level past it is refused in both layers, so the raised parses
/// below are the only deep ones this test makes. Nothing bisects the cycle; what this proves is
/// that 48 levels return on the 2 MiB thread libtest hands every test, and nothing above it.
///
/// The syntactic parse at twice the ceiling runs in a child process, as the `use`-group twin's
/// does and for the same reason: through `run_child`, on the thread libtest spawns for the child's
/// one test, which std sizes as it sized this one. The guard and the lossless parse stay here.
#[cfg(all(feature = "rowan_0_17", feature = "std", feature = "graphqlx"))]
#[test]
fn a_mod_chain_at_twice_the_ceiling_returns_on_the_default_thread() {
  use smear::{
    lexer::{
      graphqlx::syntactic::SyntacticState,
      limits::{LosslessLimits, SyntacticLimits},
      tokora::{Parse as _, Parser},
    },
    parser::graphqlx::{
      GraphQLx,
      ast::Document,
      error::GraphqlxErrors,
      lossless::{parse_document, parse_document_with_limits},
      syntactic::{GraphqlxLexer, document},
    },
  };

  const TWICE: usize = MAX_NESTING_DEPTH * 2;
  const CELL: &str = "a_mod_chain_at_twice_the_ceiling_returns_on_the_default_thread";

  fn syntactic(src: &str, limits: SyntacticLimits) -> bool {
    Parser::with_parser::<GraphqlxLexer<'_, str>, Document<&str>, GraphqlxErrors<&str>, _, GraphQLx>(
      document,
    )
    .parse_str_with_state(src, SyntacticState::new(limits))
    .is_ok()
  }

  // THE CHILD: this cell re-executed by `run_child`, after the parent's guard has passed. It runs
  // the one syntactic parse at twice the ceiling, on the thread libtest gave it, and answers through
  // its exit status.
  if std::env::var_os(CHILD).is_some() {
    let parsed = syntactic(
      &mod_chain(TWICE),
      SyntacticLimits::with_max_nesting_depth(TWICE),
    );
    std::process::exit(if parsed { PARSED } else { REFUSED });
  }

  // THE GUARD, AND IT MUST STAY FIRST.
  let over = mod_chain(MAX_NESTING_DEPTH + 1);
  assert!(
    !syntactic(&over, SyntacticLimits::default()),
    "the syntactic ceiling must hold at its default before anything deeper is parsed"
  );
  assert!(
    parse_document(&over).has_errors(),
    "the lossless ceiling must hold at its default before anything deeper is parsed"
  );

  let src = mod_chain(TWICE);
  let parse = parse_document_with_limits(&src, LosslessLimits::with_max_nesting_depth(TWICE));
  assert!(
    parse.diagnostics().is_empty(),
    "{TWICE} nested modules must parse in the lossless layer under a ceiling of {TWICE}"
  );
  assert!(
    the_child_parsed(&run_child(CELL), TWICE, "nested modules"),
    "{TWICE} nested modules must parse in the syntactic layer under a ceiling of {TWICE}"
  );
}

/// `type T { f: T = U(U(… 1 …)) }`: [`typed_values`] in a field's default, inside the one `{` of
/// the object whose field it defaults — `depth + 1` simultaneously open brackets.
#[cfg(all(feature = "rowan_0_17", feature = "std", feature = "graphqlx"))]
fn typed_values_in_a_field_default(depth: usize) -> String {
  format!(
    "type T {{ f: T = {}1{} }}",
    "U(".repeat(depth),
    ")".repeat(depth)
  )
}

/// `input I { a: T = U(U(… 1 …)) }`: `depth` typed values, one `(` each, inside the one `{` of the
/// input object whose member they default — `depth + 1` simultaneously open brackets.
#[cfg(all(feature = "rowan_0_17", feature = "std", feature = "graphqlx"))]
fn typed_values(depth: usize) -> String {
  let mut src = String::with_capacity(depth * 3 + 24);
  src.push_str("input I { a: T = ");
  for _ in 0..depth {
    src.push_str("U(");
  }
  src.push('1');
  for _ in 0..depth {
    src.push(')');
  }
  src.push_str(" }");
  src
}

/// `input I { a: T = P { k: P { k: … 1 … } } }`: `depth` typed objects, each the value of a field of
/// the one before it, one `{` each, inside the input object's own — `depth + 1` simultaneously open
/// brackets.
#[cfg(all(feature = "rowan_0_17", feature = "std", feature = "graphqlx"))]
fn typed_objects(depth: usize) -> String {
  let mut src = String::with_capacity(depth * 9 + 24);
  src.push_str("input I { a: T = ");
  for _ in 0..depth {
    src.push_str("P { k: ");
  }
  src.push('1');
  for _ in 0..depth {
    src.push_str(" }");
  }
  src.push_str(" }");
  src
}

/// The deep cell both typed forms share: `chain` at the default ceiling and one bracket past it is
/// refused in both layers, and at twice the ceiling it parses in both, the syntactic parse in a
/// child process as the module chain's does. `chain(depth)` opens `depth + 1` brackets, so the
/// chain at twice the ceiling is `chain(TWICE - 1)`.
#[cfg(all(feature = "rowan_0_17", feature = "std", feature = "graphqlx"))]
fn a_typed_chain_at_twice_the_ceiling_returns(cell: &str, chain: fn(usize) -> String, what: &str) {
  use smear::{
    lexer::{
      graphqlx::syntactic::SyntacticState,
      limits::{LosslessLimits, SyntacticLimits},
      tokora::{Parse as _, Parser},
    },
    parser::graphqlx::{
      GraphQLx,
      ast::Document,
      error::GraphqlxErrors,
      lossless::{parse_document, parse_document_with_limits},
      syntactic::{GraphqlxLexer, document},
    },
  };

  const TWICE: usize = MAX_NESTING_DEPTH * 2;

  fn syntactic(src: &str, limits: SyntacticLimits) -> bool {
    Parser::with_parser::<GraphqlxLexer<'_, str>, Document<&str>, GraphqlxErrors<&str>, _, GraphQLx>(
      document,
    )
    .parse_str_with_state(src, SyntacticState::new(limits))
    .is_ok()
  }

  // THE CHILD: the cell re-executed by `run_child`, after the parent's guard has passed.
  if std::env::var_os(CHILD).is_some() {
    let parsed = syntactic(
      &chain(TWICE - 1),
      SyntacticLimits::with_max_nesting_depth(TWICE),
    );
    std::process::exit(if parsed { PARSED } else { REFUSED });
  }

  // THE GUARD, AND IT MUST STAY FIRST: the chain at the ceiling opens one bracket past it.
  let over = chain(MAX_NESTING_DEPTH);
  assert!(
    !syntactic(&over, SyntacticLimits::default()),
    "the syntactic ceiling must hold at its default before anything deeper is parsed"
  );
  assert!(
    parse_document(&over).has_errors(),
    "the lossless ceiling must hold at its default before anything deeper is parsed"
  );

  let src = chain(TWICE - 1);
  let parse = parse_document_with_limits(&src, LosslessLimits::with_max_nesting_depth(TWICE));
  assert!(
    parse.diagnostics().is_empty(),
    "{TWICE} open brackets of {what} must parse in the lossless layer under a ceiling of {TWICE}"
  );
  assert!(
    the_child_parsed(&run_child(cell), TWICE, what),
    "{TWICE} open brackets of {what} must parse in the syntactic layer under a ceiling of {TWICE}"
  );
}

/// A chain of typed values at **twice** the default ceiling returns on the default test thread, in
/// both layers — the lower bound `smear-lexer/src/limits.rs` records for the cycle, which is a
/// schema position's own and passes through the typed form's out-of-line tail at every level.
#[cfg(all(feature = "rowan_0_17", feature = "std", feature = "graphqlx"))]
#[test]
fn a_typed_value_chain_at_twice_the_ceiling_returns_on_the_default_thread() {
  a_typed_chain_at_twice_the_ceiling_returns(
    "a_typed_value_chain_at_twice_the_ceiling_returns_on_the_default_thread",
    typed_values,
    "nested typed values",
  );
}

/// A chain of typed objects, each a field's value in the one before it, at **twice** the default
/// ceiling returns on the default test thread, in both layers — the lower bound
/// `smear-lexer/src/limits.rs` records for the cycle.
#[cfg(all(feature = "rowan_0_17", feature = "std", feature = "graphqlx"))]
#[test]
fn a_typed_object_chain_at_twice_the_ceiling_returns_on_the_default_thread() {
  a_typed_chain_at_twice_the_ceiling_returns(
    "a_typed_object_chain_at_twice_the_ceiling_returns_on_the_default_thread",
    typed_objects,
    "nested typed objects",
  );
}

/// `input I { a: T = const { … } }` around a chain of one shape inside the block: `depth - 1`
/// brackets of `open`, the innermost holding `1`, inside the block's `{` — `depth + 1`
/// simultaneously open brackets, the input object's `{` and the block's among them.
#[cfg(all(feature = "rowan_0_17", feature = "std", feature = "graphqlx"))]
fn in_a_block(open: &str, close: &str, depth: usize) -> String {
  let inner = depth.saturating_sub(1);
  let mut src = String::with_capacity(inner * (open.len() + close.len()) + 32);
  src.push_str("input I { a: T = const { ");
  for _ in 0..inner {
    src.push_str(open);
  }
  src.push('1');
  for _ in 0..inner {
    src.push_str(close);
  }
  src.push_str(" } }");
  src
}

/// `input I { a: T = const { const { … 1 … } } }`: `depth` blocks, the first the one a schema
/// position reads and each other a block inside a block — `depth + 1` simultaneously open
/// brackets, the input object's `{` among them.
#[cfg(all(feature = "rowan_0_17", feature = "std", feature = "graphqlx"))]
fn blocks_in_a_block(depth: usize) -> String {
  let mut src = String::with_capacity(depth * 10 + 24);
  src.push_str("input I { a: T = ");
  for _ in 0..depth {
    src.push_str("const { ");
  }
  src.push('1');
  for _ in 0..depth {
    src.push_str(" }");
  }
  src.push_str(" }");
  src
}

/// Parentheses in a block, `((… 1 …))`, by [`in_a_block`]'s count.
#[cfg(all(feature = "rowan_0_17", feature = "std", feature = "graphqlx"))]
fn parens_in_a_block(depth: usize) -> String {
  in_a_block("(", ")", depth)
}

/// Lists in a block, `[[… 1 …]]`, by [`in_a_block`]'s count.
#[cfg(all(feature = "rowan_0_17", feature = "std", feature = "graphqlx"))]
fn lists_in_a_block(depth: usize) -> String {
  in_a_block("[", "]", depth)
}

/// Sets in a block, `set!{ set!{ … 1 … } }`, by [`in_a_block`]'s count.
#[cfg(all(feature = "rowan_0_17", feature = "std", feature = "graphqlx"))]
fn sets_in_a_block(depth: usize) -> String {
  in_a_block("set!{ ", " }", depth)
}

/// Maps in a block, each the value of an entry of the one before it, `map!{ 1 => map!{ … } }`, by
/// [`in_a_block`]'s count.
#[cfg(all(feature = "rowan_0_17", feature = "std", feature = "graphqlx"))]
fn map_values_in_a_block(depth: usize) -> String {
  in_a_block("map!{ 1 => ", " }", depth)
}

/// Objects in a block, each the value of a field of the one before it, `{ k: { k: … } }`, by
/// [`in_a_block`]'s count.
#[cfg(all(feature = "rowan_0_17", feature = "std", feature = "graphqlx"))]
fn object_fields_in_a_block(depth: usize) -> String {
  in_a_block("{ k: ", " }", depth)
}

/// Typed objects in a block, each the value of a field of the one before it,
/// `P { k: P { k: … } }`, by [`in_a_block`]'s count.
#[cfg(all(feature = "rowan_0_17", feature = "std", feature = "graphqlx"))]
fn typed_object_fields_in_a_block(depth: usize) -> String {
  in_a_block("P { k: ", " }", depth)
}

/// Typed values in a block, `U(U(… 1 …))`, by [`in_a_block`]'s count.
#[cfg(all(feature = "rowan_0_17", feature = "std", feature = "graphqlx"))]
fn typed_values_in_a_block(depth: usize) -> String {
  in_a_block("U(", ")", depth)
}

/// How a chain of a given depth is written.
#[cfg(all(feature = "rowan_0_17", feature = "std", feature = "graphqlx"))]
type Chain = fn(usize) -> String;

/// A cycle through a block: its name, as `smear-lexer/src/limits.rs` names its rows, and how a
/// chain of it is written.
#[cfg(all(feature = "rowan_0_17", feature = "std", feature = "graphqlx"))]
type BlockCycle = (&'static str, Chain);

/// Sums in parentheses in a block, `(1 + (1 + … 1 …))`, by [`in_a_block`]'s count: an operator
/// pending at every level, the expression's own cycle.
#[cfg(all(feature = "rowan_0_17", feature = "std", feature = "graphqlx"))]
fn sums_in_a_block(depth: usize) -> String {
  in_a_block("(1 + ", ")", depth)
}

/// The nine cycles a chain runs through inside a `const { … }` block, each named as
/// `smear-lexer/src/limits.rs` names its rows, and how a chain of a given depth is written.
///
/// Inside a block every member of a container is an expression, so each cycle passes through the
/// block's expression at every level, whether or not its bracket has a production of its own. The
/// last holds an operator pending at every level, which the expression's driver holds while the
/// parenthesis after it is read.
#[cfg(all(feature = "rowan_0_17", feature = "std", feature = "graphqlx"))]
const BLOCK_CYCLES: [BlockCycle; 9] = [
  (
    "blocks in a block `const { const { … } }`",
    blocks_in_a_block,
  ),
  ("parentheses in a block `((…))`", parens_in_a_block),
  ("lists in a block `[[…]]`", lists_in_a_block),
  ("sets in a block `set!{ set!{ … } }`", sets_in_a_block),
  (
    "map values in a block `map!{ 1 => map!{ … } }`",
    map_values_in_a_block,
  ),
  (
    "object fields in a block `{ k: { k: … } }`",
    object_fields_in_a_block,
  ),
  (
    "typed object fields in a block `P { k: P { k: … } }`",
    typed_object_fields_in_a_block,
  ),
  ("typed values in a block `U(U(…))`", typed_values_in_a_block),
  (
    "sums in parentheses in a block `(1 + (1 + …))`",
    sums_in_a_block,
  ),
];

/// Which of [`BLOCK_CYCLES`] a re-executed cell's child runs, by its index. Absent in the parent.
#[cfg(all(feature = "rowan_0_17", feature = "std", feature = "graphqlx"))]
const CYCLE: &str = "SMEAR_NESTING_DEPTH_CYCLE";

/// The block cycle [`CYCLE`] names, in a child that was handed one.
#[cfg(all(feature = "rowan_0_17", feature = "std", feature = "graphqlx"))]
fn the_childs_block_cycle() -> Option<BlockCycle> {
  let index: usize = std::env::var(CYCLE)
    .ok()?
    .parse()
    .expect("the parent names a block cycle by its index");
  Some(BLOCK_CYCLES[index])
}

/// Whether GraphQLx's syntactic door accepts `src` under `limits`, on the thread it is called on.
#[cfg(all(feature = "rowan_0_17", feature = "std", feature = "graphqlx"))]
fn graphqlx_syntactic_accepts(src: &str, limits: smear::lexer::limits::SyntacticLimits) -> bool {
  use smear::{
    lexer::{
      graphqlx::syntactic::SyntacticState,
      tokora::{Parse as _, Parser},
    },
    parser::graphqlx::{
      GraphQLx,
      ast::Document,
      error::GraphqlxErrors,
      syntactic::{GraphqlxLexer, document},
    },
  };

  Parser::with_parser::<GraphqlxLexer<'_, str>, Document<&str>, GraphqlxErrors<&str>, _, GraphQLx>(
    document,
  )
  .parse_str_with_state(src, SyntacticState::new(limits))
  .is_ok()
}

/// A chain through each cycle inside a `const { … }` block at **twice** the default ceiling returns
/// on the default test thread, in both layers — the lower bound `smear-lexer/src/limits.rs` records
/// beside each block cycle's bisected rows, which
/// [`every_cycle_keeps_its_stack_margin`] measures.
///
/// Each cycle as [`a_typed_chain_at_twice_the_ceiling_returns`] runs a typed form's: the chain at
/// the default ceiling, one bracket past it, is refused in both layers first, and at twice the
/// ceiling it parses in both, in a child process, which [`CYCLE`] tells which cycle to run.
#[cfg(all(feature = "rowan_0_17", feature = "std", feature = "graphqlx"))]
#[test]
fn every_block_cycle_at_twice_the_ceiling_returns_on_the_default_thread() {
  use smear::{
    lexer::limits::{LosslessLimits, SyntacticLimits},
    parser::graphqlx::lossless::{parse_document, parse_document_with_limits},
  };

  const TWICE: usize = MAX_NESTING_DEPTH * 2;
  const CELL: &str = "every_block_cycle_at_twice_the_ceiling_returns_on_the_default_thread";

  // THE CHILD: one cycle's parse at twice the ceiling in each layer, on the thread libtest gave
  // it, after the parent's guard for that cycle has passed. Both run here, so an overflow in
  // either fails this cell and names the cycle rather than ending the binary.
  if std::env::var_os(CHILD).is_some() {
    let (_, chain) = the_childs_block_cycle().expect("the parent names the cycle to run");
    let src = chain(TWICE - 1);
    let lossless = parse_document_with_limits(&src, LosslessLimits::with_max_nesting_depth(TWICE))
      .diagnostics()
      .is_empty();
    let parsed =
      lossless && graphqlx_syntactic_accepts(&src, SyntacticLimits::with_max_nesting_depth(TWICE));
    std::process::exit(if parsed { PARSED } else { REFUSED });
  }

  for (index, (what, chain)) in BLOCK_CYCLES.into_iter().enumerate() {
    // THE GUARD, AND IT MUST STAY FIRST: the chain at the ceiling opens one bracket past it.
    let over = chain(MAX_NESTING_DEPTH);
    assert!(
      !graphqlx_syntactic_accepts(&over, SyntacticLimits::default()),
      "{what}: the syntactic ceiling must hold at its default before anything deeper is parsed"
    );
    assert!(
      parse_document(&over).has_errors(),
      "{what}: the lossless ceiling must hold at its default before anything deeper is parsed"
    );

    let output = run_child_with(CELL, &[(CYCLE, index.to_string())]);
    assert!(
      the_child_parsed(&output, TWICE, what),
      "{TWICE} open brackets of {what} must parse in both layers under a ceiling of {TWICE}"
    );
  }
}

/// `input I { a: Int = const { 1 * 1 / 1 … } }`: one block holding a chain of `operators` binary
/// operators, which cycles through the ten.
#[cfg(all(feature = "rowan_0_17", feature = "std", feature = "graphqlx"))]
fn operator_chain(operators: usize) -> String {
  const OPERATORS: [&str; 10] = ["*", "/", "%", "+", "-", "<<", ">>", "&", "^", "|"];
  let mut src = String::with_capacity(operators * 5 + 40);
  src.push_str("input I { a: Int = const { 1");
  for index in 0..operators {
    src.push(' ');
    src.push_str(OPERATORS[index % OPERATORS.len()]);
    src.push_str(" 1");
  }
  src.push_str(" } }");
  src
}

/// `input I { a: Int = const { - ! - … 1 } }`: a run of `prefixes` prefix operators before one
/// operand.
#[cfg(all(feature = "rowan_0_17", feature = "std", feature = "graphqlx"))]
fn prefix_run(prefixes: usize) -> String {
  let mut src = String::with_capacity(prefixes * 2 + 40);
  src.push_str("input I { a: Int = const { ");
  for index in 0..prefixes {
    src.push_str(if index % 2 == 0 { "- " } else { "! " });
  }
  src.push_str("1 } }");
  src
}

/// A chain of 100 000 binary operators in one block, and a run of 100 000 prefix operators before
/// one operand, each return on the default test thread, in both layers: the expression's driver
/// reads both in a loop, with no native frame and no level of the nesting budget for an operator.
/// The syntactic parse runs in a child, as this file's other deep cells do, and the lossless one
/// here. Neither text opens a bracket past the block's, so the default limits read them.
#[cfg(all(feature = "rowan_0_17", feature = "std", feature = "graphqlx"))]
#[test]
fn a_long_chain_and_a_long_run_of_operators_return_on_the_default_thread() {
  use smear::{
    lexer::limits::{LosslessLimits, SyntacticLimits},
    parser::graphqlx::lossless::parse_document_with_limits,
  };

  const LONG: usize = 100_000;
  const CELL: &str = "a_long_chain_and_a_long_run_of_operators_return_on_the_default_thread";

  let texts = [operator_chain(LONG), prefix_run(LONG)];

  // THE CHILD: one text's syntactic parse, on the thread libtest gave it.
  if std::env::var_os(CHILD).is_some() {
    let index: usize = std::env::var(CYCLE)
      .ok()
      .and_then(|index| index.parse().ok())
      .expect("the parent names the text");
    let parsed = graphqlx_syntactic_accepts(&texts[index], SyntacticLimits::default());
    std::process::exit(if parsed { PARSED } else { REFUSED });
  }

  for (index, (what, src)) in ["the chain", "the run"].into_iter().zip(&texts).enumerate() {
    let parse = parse_document_with_limits(src, LosslessLimits::default());
    assert!(
      parse.diagnostics().is_empty(),
      "{what} of {LONG} operators must parse in the lossless layer"
    );
    assert_eq!(parse.syntax().text().to_string(), *src);
    let output = run_child_with(CELL, &[(CYCLE, index.to_string())]);
    assert!(
      the_child_parsed(&output, LONG, what),
      "{what} of {LONG} operators must parse in the syntactic layer"
    );
  }
}

/// A chain of shifts in parentheses, `(1 >> (1 >> (… 1 …)))`, one `(` and one `>>` a level, is
/// refused at the default ceiling with one error in both layers, and read one level short of it:
/// a `>>` is a shift and no closer, so it moves no count of open brackets.
#[cfg(all(feature = "rowan_0_17", feature = "std", feature = "graphqlx"))]
#[test]
fn a_chain_of_shifts_in_parentheses_is_refused_at_the_ceiling_in_both_layers() {
  use smear::{
    lexer::limits::SyntacticLimits,
    parser::graphqlx::{Syntactic, error::GraphqlxError, lossless::parse_document},
  };

  // `in_a_block` opens one bracket more than it is asked, the input object's `{` and the block's
  // among them.
  let at = in_a_block("(1 >> ", ")", MAX_NESTING_DEPTH - 1);
  assert!(
    graphqlx_syntactic_accepts(&at, SyntacticLimits::default()),
    "{MAX_NESTING_DEPTH} open brackets are read in the syntactic layer"
  );
  assert!(
    parse_document(&at).diagnostics().is_empty(),
    "{MAX_NESTING_DEPTH} open brackets are read in the lossless layer"
  );

  let over = in_a_block("(1 >> ", ")", MAX_NESTING_DEPTH);
  let mut lent: Vec<GraphqlxError<&str>> = Vec::new();
  assert!(
    Syntactic::new()
      .type_system_document(over.as_str(), &mut lent)
      .is_err(),
    "one bracket past the ceiling is refused in the syntactic layer"
  );
  assert_eq!(lent.len(), 1, "one error in the syntactic layer: {lent:?}");
  assert_eq!(
    parse_document(&over).diagnostics().len(),
    1,
    "one diagnostic in the lossless layer"
  );
}

/// The least syntactic boundary a cycle may have, with `str`: GraphQLx's worst bisected cycle in
/// `MAX_NESTING_DEPTH`'s table, which that ceiling's derivation reads.
#[cfg(all(
  feature = "rowan_0_17",
  feature = "std",
  feature = "graphql",
  feature = "graphqlx"
))]
const LEAST_SYNTACTIC_BOUNDARY: usize = 53;

/// The thread the syntactic layer is measured on: the stack `MAX_NESTING_DEPTH` is derived against,
/// and the one each lossless wall keeps its 1.9x margin on.
#[cfg(all(
  feature = "rowan_0_17",
  feature = "std",
  feature = "graphql",
  feature = "graphqlx"
))]
const TWO_MIB: usize = 2 * 1024 * 1024;

/// What one probe of [`every_cycle_keeps_its_stack_margin`] parses, in a child: the layer, the open
/// brackets and the thread, as `syntactic|lossless <brackets> <bytes>`.
#[cfg(all(
  feature = "rowan_0_17",
  feature = "std",
  feature = "graphql",
  feature = "graphqlx"
))]
const PROBE: &str = "SMEAR_NESTING_DEPTH_PROBE";

/// The dialect a cycle of [`every_cycle_keeps_its_stack_margin`] is read in.
#[cfg(all(
  feature = "rowan_0_17",
  feature = "std",
  feature = "graphql",
  feature = "graphqlx"
))]
#[derive(Clone, Copy)]
enum Dialect {
  Graphql,
  Graphqlx,
}

#[cfg(all(
  feature = "rowan_0_17",
  feature = "std",
  feature = "graphql",
  feature = "graphqlx"
))]
impl Dialect {
  /// The dialect's name in a report line.
  const fn name(self) -> &'static str {
    match self {
      Self::Graphql => "GraphQL",
      Self::Graphqlx => "GraphQLx",
    }
  }

  /// The ceiling the dialect's lossless doors clamp a raise to: the wall a cycle's margin is read
  /// at.
  const fn wall(self) -> usize {
    match self {
      Self::Graphql => smear::lexer::limits::HARD_MAX,
      Self::Graphqlx => smear::lexer::limits::HARD_MAX_GRAPHQLX,
    }
  }

  /// The most stack a lossless chain at the wall may need: two MiB scaled to the wall from the
  /// least depth that keeps the wall's 1.9x margin, which is the wall's rule that a cycle keeps the
  /// margin only if it returns that deep on two MiB. About 1,075 KiB at either wall.
  const fn most_lossless_stack(self) -> usize {
    let wall = self.wall();
    TWO_MIB * wall / ((19 * wall).div_ceil(10))
  }

  /// Whether the dialect's syntactic door accepts `src` under `limits`, on the thread it is called
  /// on.
  fn syntactic_accepts(self, src: &str, limits: smear::lexer::limits::SyntacticLimits) -> bool {
    match self {
      Self::Graphql => graphql_syntactic_accepts(src, limits),
      Self::Graphqlx => graphqlx_syntactic_accepts(src, limits),
    }
  }

  /// Whether the dialect's lossless door parses `src` with no diagnostic under a ceiling of
  /// `brackets`, on the thread it is called on.
  fn lossless_clean(self, src: &str, brackets: usize) -> bool {
    use smear::lexer::limits::LosslessLimits;

    let limits = LosslessLimits::with_max_nesting_depth(brackets);
    match self {
      Self::Graphql => smear::parser::graphql::lossless::parse_document_with_limits(src, limits)
        .diagnostics()
        .is_empty(),
      Self::Graphqlx => smear::parser::graphqlx::lossless::parse_document_with_limits(src, limits)
        .diagnostics()
        .is_empty(),
    }
  }
}

/// Whether GraphQL's syntactic door accepts `src` under `limits`, on the thread it is called on.
#[cfg(all(
  feature = "rowan_0_17",
  feature = "std",
  feature = "graphql",
  feature = "graphqlx"
))]
fn graphql_syntactic_accepts(src: &str, limits: smear::lexer::limits::SyntacticLimits) -> bool {
  use smear::{
    lexer::tokora::{Parse as _, Parser},
    parser::graphql::{
      GraphQL,
      ast::Document,
      error::GraphqlErrors,
      syntactic::{GraphqlLexer, document},
    },
  };

  Parser::with_parser::<GraphqlLexer<'_, str>, Document<&str>, GraphqlErrors<&str>, _, GraphQL>(
    document,
  )
  .parse_str_with_state(src, limits)
  .is_ok()
}

/// `{ f { f … { f } … } }`: `depth + 1` selection sets, one `{` each.
#[cfg(all(
  feature = "rowan_0_17",
  feature = "std",
  feature = "graphql",
  feature = "graphqlx"
))]
fn selection_sets(depth: usize) -> String {
  format!("{}{}", "{ f ".repeat(depth + 1), "}".repeat(depth + 1))
}

/// `{ f(a: {k: {k: … 1 …}}) }`: `depth - 1` input objects in an argument list in a selection set,
/// `depth + 1` open brackets.
#[cfg(all(
  feature = "rowan_0_17",
  feature = "std",
  feature = "graphql",
  feature = "graphqlx"
))]
fn input_objects(depth: usize) -> String {
  let inner = depth.saturating_sub(1);
  format!("{{ f(a: {}1{}) }}", "{k: ".repeat(inner), "}".repeat(inner))
}

/// `{ f(a: [[… 1 …]]) }`: `depth - 1` lists in an argument list in a selection set, `depth + 1`
/// open brackets.
#[cfg(all(
  feature = "rowan_0_17",
  feature = "std",
  feature = "graphql",
  feature = "graphqlx"
))]
fn list_values(depth: usize) -> String {
  let inner = depth.saturating_sub(1);
  format!("{{ f(a: {}1{}) }}", "[".repeat(inner), "]".repeat(inner))
}

/// `query Q($v: [[… Int …]]) { f }`: `depth` list types in a variables definition, `depth + 1`
/// open brackets.
#[cfg(all(
  feature = "rowan_0_17",
  feature = "std",
  feature = "graphql",
  feature = "graphqlx"
))]
fn list_types(depth: usize) -> String {
  format!(
    "query Q($v: {}Int{}) {{ f }}",
    "[".repeat(depth),
    "]".repeat(depth)
  )
}

/// [`use_groups`] by this cell's count: `depth + 1` groups, one `{` each.
#[cfg(all(
  feature = "rowan_0_17",
  feature = "std",
  feature = "graphql",
  feature = "graphqlx"
))]
fn use_groups_by_brackets(depth: usize) -> String {
  use_groups(depth + 1)
}

/// [`mod_chain`] by this cell's count: `depth + 1` modules, one `{` each.
#[cfg(all(
  feature = "rowan_0_17",
  feature = "std",
  feature = "graphql",
  feature = "graphqlx"
))]
fn mods_by_brackets(depth: usize) -> String {
  mod_chain(depth + 1)
}

/// A cycle [`every_cycle_keeps_its_stack_margin`] reads: its dialect, its name and how a chain of
/// it is written.
#[cfg(all(
  feature = "rowan_0_17",
  feature = "std",
  feature = "graphql",
  feature = "graphqlx"
))]
type MarginCycle = (Dialect, &'static str, Chain);

/// The cycles [`every_cycle_keeps_its_stack_margin`] reads besides the nine through a block in
/// [`BLOCK_CYCLES`]: GraphQL's own, at `HARD_MAX`, and GraphQLx's cycles outside a block that
/// `smear-lexer/src/limits.rs` never bisected, at `HARD_MAX_GRAPHQLX`. Each is named as that file
/// names its rows, and `chain(depth)` opens `depth + 1` brackets.
#[cfg(all(
  feature = "rowan_0_17",
  feature = "std",
  feature = "graphql",
  feature = "graphqlx"
))]
const BLOCK_FREE_CYCLES: [MarginCycle; 9] = [
  (Dialect::Graphql, "selection sets `{ f … }`", selection_sets),
  (Dialect::Graphql, "inline fragments", inline_fragments),
  (Dialect::Graphql, "input objects `{k: … }`", input_objects),
  (Dialect::Graphql, "list values `[ … ]`", list_values),
  (Dialect::Graphql, "list types `[ … ]Int`", list_types),
  (Dialect::Graphqlx, "typed values `U(U( … ))`", typed_values),
  (
    Dialect::Graphqlx,
    "typed objects `P { k: P { k: … } }`",
    typed_objects,
  ),
  (
    Dialect::Graphqlx,
    "`use` groups `a::{ … }`",
    use_groups_by_brackets,
  ),
  (Dialect::Graphqlx, "modules `mod a { … }`", mods_by_brackets),
];

/// How many cycles [`every_cycle_keeps_its_stack_margin`] reads.
#[cfg(all(
  feature = "rowan_0_17",
  feature = "std",
  feature = "graphql",
  feature = "graphqlx"
))]
const MARGIN_CYCLES: usize = BLOCK_FREE_CYCLES.len() + BLOCK_CYCLES.len();

/// The cycle [`every_cycle_keeps_its_stack_margin`] reads at `index`: [`BLOCK_FREE_CYCLES`]
/// first, then [`BLOCK_CYCLES`], each of those GraphQLx's.
#[cfg(all(
  feature = "rowan_0_17",
  feature = "std",
  feature = "graphql",
  feature = "graphqlx"
))]
fn margin_cycle(index: usize) -> MarginCycle {
  match BLOCK_FREE_CYCLES.get(index) {
    Some(&cycle) => cycle,
    None => {
      let (what, chain) = BLOCK_CYCLES[index - BLOCK_FREE_CYCLES.len()];
      (Dialect::Graphqlx, what, chain)
    }
  }
}

/// The native stack each cycle costs, in both layers, bisected with one child process to a probe:
/// GraphQL's cycles against [`HARD_MAX`](smear::lexer::limits::HARD_MAX), and GraphQLx's against
/// its own, lower [`HARD_MAX_GRAPHQLX`](smear::lexer::limits::HARD_MAX_GRAPHQLX). The rows
/// `smear-lexer/src/limits.rs` records for the two walls are this cell's readings.
///
/// # What is measured
///
/// - **Syntactic:** the deepest chain that returns on a two MiB thread, under a ceiling raised to
///   the chain's own depth so that the stack is the only wall: the method of `MAX_NESTING_DEPTH`'s
///   table, a depth being the chain's open brackets.
/// - **Lossless:** the least thread, to a page, on which the chain at its dialect's wall returns
///   clean. A lossless door clamps every ceiling to that wall, so a depth bisection there would
///   read the clamp and not the stack; the stack a cycle needs at the wall is what bounds it.
///   Two MiB times the wall over that thread is the depth a two MiB thread reaches, from below:
///   the thread holds the frames under the chain as well as the chain's own.
///
/// Each probe is one parse in a child, on a thread the child spawns at the size the probe names,
/// and an overflow is the child's abort, read off its exit and its stderr. So a cycle that overflows
/// fails this cell and no other.
///
/// The cycles are GraphQL's five that `HARD_MAX`'s table bisected, the nine through a
/// `const { … }` block, and the four GraphQLx cycles outside one that no table bisected: a schema
/// position's typed values and typed objects, a `use` tree's group and a module's body. GraphQLx's
/// other cycles are `HARD_MAX`'s rows, which return at 671 levels or deeper on aarch64.
///
/// # What is asserted
///
/// The two derivations' own thresholds: a syntactic boundary below [`LEAST_SYNTACTIC_BOUNDARY`],
/// or a lossless chain needing more than its wall's [`Dialect::most_lossless_stack`], fails the
/// cell and names the cycle. The rows are written out first, so a failing run still reports every
/// cycle.
///
/// # How the reading leaves the run
///
/// Through the process's own standard output, which libtest does not capture, each line beginning
/// `cycle stack:`: the rows are the cell's product, read off CI's log. The target's architecture
/// heads them, since a frame's size is a codegen fact of the target.
#[cfg(all(
  feature = "rowan_0_17",
  feature = "std",
  feature = "graphql",
  feature = "graphqlx"
))]
#[test]
fn every_cycle_keeps_its_stack_margin() {
  use std::{fmt::Write as _, io::Write as _};

  use smear::lexer::limits::{HARD_MAX, HARD_MAX_GRAPHQLX, SyntacticLimits};

  const CELL: &str = "every_cycle_keeps_its_stack_margin";
  const PAGE: usize = 4 * 1024;

  // THE CHILD: one probe, one parse on a thread of the probe's size. An overflow aborts this
  // process, which is the reading.
  if std::env::var_os(CHILD).is_some() {
    let index: usize = std::env::var(CYCLE)
      .ok()
      .and_then(|index| index.parse().ok())
      .expect("the parent names the cycle to probe");
    let (dialect, _, chain) = margin_cycle(index);
    let probe = std::env::var(PROBE).expect("the parent names the probe");
    let mut words = probe.split(' ');
    let syntactic = words.next() == Some("syntactic");
    let brackets: usize = words
      .next()
      .and_then(|word| word.parse().ok())
      .expect("the probe's brackets");
    let stack: usize = words
      .next()
      .and_then(|word| word.parse().ok())
      .expect("the probe's thread");
    let src = chain(brackets - 1);
    let returned = std::thread::Builder::new()
      .stack_size(stack)
      .spawn(move || {
        if syntactic {
          dialect.syntactic_accepts(&src, SyntacticLimits::with_max_nesting_depth(brackets))
        } else {
          dialect.lossless_clean(&src, brackets)
        }
      })
      .expect("the probe's thread")
      .join()
      .expect("the probe's thread returned");
    std::process::exit(if returned { PARSED } else { REFUSED });
  }

  // Whether one probe returned. A clean exit of the probe's parse is `PARSED`, an overflow is the
  // child's abort with the runtime's report on its stderr, and anything else is a failure of this
  // cell, not a reading.
  let returns = |index: usize, syntactic: bool, brackets: usize, stack: usize| -> bool {
    let layer = if syntactic { "syntactic" } else { "lossless" };
    let output = run_child_with(
      CELL,
      &[
        (CYCLE, index.to_string()),
        (PROBE, format!("{layer} {brackets} {stack}")),
      ],
    );
    let stderr = String::from_utf8_lossy(&output.stderr);
    match output.status.code() {
      Some(PARSED) => true,
      _ if stderr.contains("overflowed its stack") || stderr.contains("stack overflow") => false,
      _ => {
        let (dialect, what, _) = margin_cycle(index);
        let lines: Vec<&str> = stderr.lines().collect();
        panic!(
          "{} {what}: the {layer} probe of {brackets} open brackets on a thread of {stack} bytes \
           exited with {}, which is neither a clean return nor an overflow; its stderr ends:\n{}",
          dialect.name(),
          output.status,
          lines[lines.len().saturating_sub(STDERR_TAIL)..].join("\n")
        )
      }
    }
  };

  // One row a cycle: the deepest syntactic chain on two MiB, and the least lossless thread for the
  // dialect's wall, in bytes. `None` is a bound the bisection's range did not reach.
  let mut rows: Vec<(Dialect, &str, Option<usize>, Option<usize>)> = Vec::new();
  for index in 0..MARGIN_CYCLES {
    let (dialect, what, _) = margin_cycle(index);
    let name = dialect.name();
    // Syntactic: `good` returns and `bad` does not. Two brackets are a chain of one level in its
    // context, and 512 is past any frame a debug parse spends.
    let (mut good, mut bad) = (2usize, 512usize);
    assert!(
      returns(index, true, good, TWO_MIB),
      "{name} {what}: the syntactic chain of {good} open brackets must return on two MiB"
    );
    let syntactic = if returns(index, true, bad, TWO_MIB) {
      None
    } else {
      while bad - good > 1 {
        let mid = good + (bad - good) / 2;
        if returns(index, true, mid, TWO_MIB) {
          good = mid;
        } else {
          bad = mid;
        }
      }
      Some(good)
    };

    // Lossless, in pages: `good` returns and `bad` does not, from 64 KiB to 8 MiB.
    let wall = dialect.wall();
    let (mut bad, mut good) = (16usize, 2048usize);
    assert!(
      returns(index, false, wall, good * PAGE),
      "{name} {what}: the lossless chain of {wall} open brackets must return on 8 MiB"
    );
    let lossless = if returns(index, false, wall, bad * PAGE) {
      None
    } else {
      while good - bad > 1 {
        let mid = bad + (good - bad) / 2;
        if returns(index, false, wall, mid * PAGE) {
          good = mid;
        } else {
          bad = mid;
        }
      }
      Some(good * PAGE)
    };
    rows.push((dialect, what, syntactic, lossless));
  }

  let build = if cfg!(debug_assertions) {
    "debug"
  } else {
    "release"
  };
  let mut report = format!(
    "\ncycle stack: {}, {build}, `str`; syntactic: the deepest chain that returns on 2 MiB, in \
     open brackets; lossless: the least thread on which a chain at the dialect's wall returns, \
     GraphQL's {HARD_MAX} and GraphQLx's {HARD_MAX_GRAPHQLX}\n",
    std::env::consts::ARCH
  );
  for (dialect, what, syntactic, lossless) in &rows {
    let wall = dialect.wall();
    let syntactic = syntactic.map_or_else(|| "512 or deeper".to_string(), |s| s.to_string());
    let lossless = lossless.map_or_else(
      || "64 KiB or less".to_string(),
      |bytes| {
        format!(
          "{} KiB for {wall} open brackets, {:.2} KiB a level, {} levels on 2 MiB or deeper",
          bytes / 1024,
          bytes as f64 / 1024.0 / wall as f64,
          TWO_MIB * wall / bytes
        )
      },
    );
    let _ = writeln!(
      report,
      "cycle stack: {} {what}: syntactic {syntactic}; lossless {lossless}",
      dialect.name()
    );
  }
  // The least a GraphQLx lossless chain reaches on two MiB at its wall, over every cycle read: this
  // leg's reading of what `smear-lexer/src/limits.rs` records as
  // `WORST_GRAPHQLX_LOSSLESS_BOUNDARY`, for the leg to be read against it.
  let worst_graphqlx = rows
    .iter()
    .filter(|(dialect, ..)| matches!(dialect, Dialect::Graphqlx))
    .filter_map(|(dialect, _, _, lossless)| lossless.map(|bytes| TWO_MIB * dialect.wall() / bytes))
    .min();
  if let Some(worst) = worst_graphqlx {
    let _ = writeln!(
      report,
      "cycle stack: the least a GraphQLx lossless chain reaches on 2 MiB at its wall: {worst} levels"
    );
  }
  let _ = std::io::stdout().lock().write_all(report.as_bytes());

  for (dialect, what, syntactic, lossless) in rows {
    let name = dialect.name();
    if let Some(boundary) = syntactic {
      assert!(
        boundary >= LEAST_SYNTACTIC_BOUNDARY,
        "{name} {what}: the syntactic chain returns on two MiB to {boundary} open brackets, under \
         the {LEAST_SYNTACTIC_BOUNDARY} `MAX_NESTING_DEPTH` is derived from"
      );
    }
    if let Some(bytes) = lossless {
      let (wall, most) = (dialect.wall(), dialect.most_lossless_stack());
      assert!(
        bytes <= most,
        "{name} {what}: the lossless chain of {wall} open brackets needs a thread of {bytes} \
         bytes, past the {most} that keeps the wall's 1.9x margin"
      );
    }
  }

  // THE RECORD IS READ AGAINST THE RUN. `limits.rs` derives `HARD_MAX_GRAPHQLX` from the worst row
  // of its table, and the table is prose until a run reads it: a leg that reaches fewer levels than
  // the record says is a record that was never true of it, and the measured value is the one to
  // write down.
  if let Some(worst) = worst_graphqlx {
    let recorded = recorded_worst_graphqlx_boundary();
    assert!(
      worst >= recorded,
      "the least a GraphQLx lossless chain reaches on two MiB at its wall is {worst} levels on \
       this leg, under the {recorded} `WORST_GRAPHQLX_LOSSLESS_BOUNDARY` in \
       smear-lexer/src/limits.rs records: write {worst} there"
    );
  }
}

/// The `WORST_GRAPHQLX_LOSSLESS_BOUNDARY` that `smear-lexer/src/limits.rs` records, read from that
/// file's text since the constant is private to its crate.
#[cfg(all(
  feature = "rowan_0_17",
  feature = "std",
  feature = "graphql",
  feature = "graphqlx"
))]
fn recorded_worst_graphqlx_boundary() -> usize {
  const NAME: &str = "const WORST_GRAPHQLX_LOSSLESS_BOUNDARY: usize = ";
  let file = std::path::Path::new(env!("CARGO_MANIFEST_DIR")).join("../smear-lexer/src/limits.rs");
  let text = std::fs::read_to_string(&file)
    .unwrap_or_else(|error| panic!("{} is unreadable: {error}", file.display()));
  text
    .split(NAME)
    .nth(1)
    .and_then(|rest| rest.split(';').next())
    .and_then(|number| number.trim().parse().ok())
    .unwrap_or_else(|| panic!("{} holds no `{NAME}<number>;`", file.display()))
}

/// A value at an item's end, a field's default and a type at an item nest under the budget the
/// item leaves them: for each position, with no module and with two around the item, the deepest
/// chain of lists is accepted in both layers with no diagnostic, and one list more is refused, in
/// the lossless layer by one diagnostic over a tree that spells its text.
///
/// `k` modules take `k` brackets of the budget of [`MAX_NESTING_DEPTH`] open brackets, and a
/// field's default stands inside its fields block's `{`, which takes one more. An item's default
/// stands under no bracket of its item.
#[cfg(all(feature = "rowan_0_17", feature = "std", feature = "graphqlx"))]
#[test]
fn a_default_nests_under_the_budget_its_item_leaves() {
  use smear::{
    lexer::tokora::{Parse as _, Parser},
    parser::graphqlx::{
      GraphQLx,
      ast::Document,
      error::GraphqlxErrors,
      lossless::parse_document,
      syntactic::{GraphqlxLexer, document},
    },
  };

  fn syntactic(src: &str) -> bool {
    Parser::with_parser::<GraphqlxLexer<'_, str>, Document<&str>, GraphqlxErrors<&str>, _, GraphQLx>(
      document,
    )
    .parse_str(src)
    .is_ok()
  }

  // Each position: what stands in front of the chain, the token innermost, what stands after it,
  // and the deepest chain of lists accepted with no module around the item, `k = 0`.
  let positions: [(&str, &str, &str, &str, usize); 5] = [
    ("a constant's value", "const X: T = ", "1", "", 24),
    ("an enum's default", "enum E { A } = ", "1", "", 24),
    ("a field's default", "type T { f: T = ", "1", " }", 23),
    ("a union's member", "union U = ", "A", "", 24),
    ("an alias's type", "type A = ", "B", "", 24),
  ];
  for k in [0usize, 2] {
    for (what, before, inner, after, deepest) in positions {
      let deepest = deepest - k;
      let chain = |lists: usize| {
        format!(
          "{}{before}{}{inner}{}{after}{}",
          "mod m { ".repeat(k),
          "[".repeat(lists),
          "]".repeat(lists),
          " }".repeat(k)
        )
      };
      let inside = chain(deepest);
      assert!(
        syntactic(&inside),
        "{what}, k = {k}: {deepest} lists must parse in the syntactic layer"
      );
      let parse = parse_document(&inside);
      assert!(
        parse.diagnostics().is_empty(),
        "{what}, k = {k}: {deepest} lists must parse clean in the lossless layer: {:?}",
        parse.diagnostics()
      );
      let over = chain(deepest + 1);
      assert!(
        !syntactic(&over),
        "{what}, k = {k}: {} lists must be refused in the syntactic layer",
        deepest + 1
      );
      let parse = parse_document(&over);
      assert_eq!(
        parse.diagnostics().len(),
        1,
        "{what}, k = {k}: a refusal is one diagnostic: {:?}",
        parse.diagnostics()
      );
      assert_eq!(
        parse.syntax().text().to_string(),
        over,
        "{what}, k = {k}: the tree spells its text"
      );
    }
  }
}

/// One row of [`a_typed_form_adds_the_green_levels_its_rows_record`]: the chain's name, how a
/// chain of a given depth is written, and the green levels its deepest clean parse measures over
/// `b` open brackets, as `slope * b + offset`.
#[cfg(all(feature = "rowan_0_17", feature = "std", feature = "graphqlx"))]
type GreenRow = (&'static str, fn(usize) -> String, usize, usize);

/// The green levels a typed form, and each cycle inside a `const { … }` block, adds for each of its
/// brackets: the rows of `WORST_DOOR_GREEN_TREE`'s tables in `smear-parser/src/lossless/project.rs`.
/// For each, the deepest chain that parses clean under a ceiling of `HARD_MAX`, which GraphQLx's
/// doors clamp to `HARD_MAX_GRAPHQLX` — that many open brackets, the input object's `{` among them,
/// and the block's for a chain inside one, while one more is refused — and its tree's depth
/// against its brackets.
///
/// The tables were read at `HARD_MAX`'s 256 brackets, before GraphQLx clamped lower: 263 green
/// levels for typed values, 517 for typed objects and for the block's two-a-bracket cycles, and
/// 771 for its three-a-bracket ones. A row's slope is its levels a bracket and its offset the
/// context around the chain, so each row reads the same line at GraphQLx's wall.
///
/// A typed value is one green level a bracket, as a list is: the value it holds is its child. A
/// typed object is two, as an object is, since a field stands between it and the next one; it
/// holds its fields directly, so it costs no `ObjectValue` level on top. Inside a block every
/// member is an `Expression` node, one level more: a block, a parenthesis, a list, a set and a
/// typed value are two a bracket, and an object, a typed object and a map, whose fields and entries
/// stand between, are three. Every row stays under `GREEN_LEVELS_PER_BRACKET`, which is four, and
/// which `MAX_DOOR_BRACKETS` divides `MAX_GREEN_DEPTH` by.
#[cfg(all(feature = "rowan_0_17", feature = "std", feature = "graphqlx"))]
#[test]
fn a_typed_form_adds_the_green_levels_its_rows_record() {
  use smear::{
    lexer::limits::{HARD_MAX, HARD_MAX_GRAPHQLX, LosslessLimits},
    parser::graphqlx::lossless::parse_document_with_limits,
  };

  /// The green tree's depth in nodes, the root counted, as the projection's walks count it.
  fn depth_of(node: &rowan::GreenNodeData) -> usize {
    1 + node
      .children()
      .filter_map(|child| child.into_node().map(depth_of))
      .max()
      .unwrap_or(0)
  }

  // `GREEN_LEVELS_PER_BRACKET`, which the crate keeps private: the coefficient every row stays
  // under.
  const PER_BRACKET: usize = 4;
  const CELL: &str = "a_typed_form_adds_the_green_levels_its_rows_record";

  // The deepest clean chain is the wall's, whatever the ceiling asked above it.
  let wall = HARD_MAX_GRAPHQLX;
  let limits = || LosslessLimits::with_max_nesting_depth(HARD_MAX);
  let rows: [GreenRow; 11] = [
    ("typed values", typed_values, 1, 7),
    // A field's default: its fields block's `{` puts `FieldsDefinition`, `FieldDefinition` and
    // `DefaultValue` above the value, three levels, as an input field's default does.
    (
      "typed values in a field's default",
      typed_values_in_a_field_default,
      1,
      7,
    ),
    ("typed objects", typed_objects, 2, 5),
    ("blocks in a block", blocks_in_a_block, 2, 5),
    ("parentheses in a block", parens_in_a_block, 2, 5),
    ("lists in a block", lists_in_a_block, 2, 5),
    ("sets in a block", sets_in_a_block, 2, 5),
    ("map values in a block", map_values_in_a_block, 3, 3),
    ("object fields in a block", object_fields_in_a_block, 3, 3),
    (
      "typed object fields in a block",
      typed_object_fields_in_a_block,
      3,
      3,
    ),
    ("typed values in a block", typed_values_in_a_block, 2, 5),
  ];

  // THE CHILD: one row, its chain parsed at the wall, on the thread libtest gave it. A chain that
  // overflows fails this cell and names the row rather than ending the binary.
  if std::env::var_os(CHILD).is_some() {
    let index: usize = std::env::var(CYCLE)
      .ok()
      .and_then(|index| index.parse().ok())
      .expect("the parent names the row");
    let (what, chain, slope, offset) = rows[index];
    let src = chain(wall - 1);
    let parse = parse_document_with_limits(&src, limits());
    assert!(
      parse.diagnostics().is_empty(),
      "{what}: {wall} open brackets must parse clean at a ceiling of {HARD_MAX}, clamped to {wall}"
    );
    assert!(
      parse_document_with_limits(&chain(wall), limits()).has_errors(),
      "{what}: one bracket more must be refused, or the chain above is not the deepest"
    );
    let depth = depth_of(parse.green());
    assert_eq!(
      depth,
      slope * wall + offset,
      "{what}: the green levels of the deepest clean chain moved"
    );
    assert!(
      depth <= PER_BRACKET * wall,
      "{what}: {depth} green levels over {wall} brackets is more than {PER_BRACKET} a bracket"
    );
    std::process::exit(PARSED);
  }

  for (index, (what, ..)) in rows.iter().enumerate() {
    let output = run_child_with(CELL, &[(CYCLE, index.to_string())]);
    if output.status.code() != Some(PARSED) {
      let stderr = String::from_utf8_lossy(&output.stderr);
      let lines: Vec<&str> = stderr.lines().collect();
      panic!(
        "{what}: the child that reads the row exited with {}, and its stderr ends:\n{}",
        output.status,
        lines[lines.len().saturating_sub(STDERR_TAIL)..].join("\n")
      );
    }
  }
}

/// A nesting refusal is **one** diagnostic, at every recursive cycle in both dialects — smear
/// issue #169.
///
/// # What this pins that nothing else does
///
/// Before the repair the parse-side refusal reported and *carried on*: the `Err` unwound the nest
/// and landed in a root loop's `if definition(inp).is_err() { resync_to_definition(inp)? }`, which
/// resynchronised and re-read the abandoned tail at the **document** level, where every closer of
/// the nest is an unexpected token with an `Error` of its own. `sel(66)` at a ceiling of 66
/// returned **67** diagnostics — the refusal, then one per remaining significant token — and the
/// count tracked the document: 201 at 200 levels, 402 at 400, 804 at 800.
///
/// Every existing gate in this file stayed green through all of it. They assert `has_errors()`,
/// the tree's text and the tree's *depth*; none of them counts diagnostics, and the amplified
/// parse gets all three right.
///
/// # Why the ceiling is raised rather than left at the default
///
/// The refusal has to come from the **parse's** budget rather than the lexer's tally, because the
/// lexer's trip latches tokora's poison boundary and ends the document on its own — which is
/// exactly the accident that hid this. `parse_document_with_limits` at a ceiling above the door's
/// own clamp puts the parse's ceiling strictly below the lexer's, so the tally cannot fire and the
/// refusal is the parse's. The ceiling here is a multiple of `MAX_NESTING_DEPTH` rather than
/// `HARD_MAX + 1`, and deliberately so: it was written to clear any plausible value of a number
/// upstream owned and kept moving, and it now clears smear's own — which is the same statement
/// with one fewer thing outside this tree's control. `DEPTH` below has to sit **above** the clamp
/// for a refusal to happen at all, so a `HARD_MAX` raised past 300 reds this file rather than
/// quietly making every cell a clean parse.
///
/// # The cycles are derived, not listed
///
/// One shape per recursive cycle in each dialect's productions, enumerated by taking the strongly
/// connected components of the lossless call graph over the productions that descend: GraphQL has
/// three (`selection_set`; `list_value` ↔ `object_value`; `list_type`), GraphQLx has the same
/// three widened (`collection_body`, `typed_object_body` and `typed_value_body` join the value
/// cycle, `type_generics` joins the type cycle) and two of its own, a `use` tree's `group` ↔ `use_tree` and a module's `mod_body` ↔
/// `type_system_item`. The remaining descending
/// productions — every member block, both argument lists, the variables definition, GraphQLx's
/// `angle_name_list` — are in no cycle and cannot reach the ceiling on their own.
///
/// Inside a `const { … }` block the value cycle runs through the block's own productions, and every
/// member there is an expression, so a chain re-enters the expression at every level: nine more
/// cells, one for each production a chain there re-enters, `block_braces`, `paren_value`,
/// `block_list_value`, `block_collection_body`, `block_map_entry`, `block_object_value`,
/// `block_typed_object_body` and `block_typed_value_body`, and a parenthesis after an operator,
/// `paren_expression`, whose operator the expression's driver holds while the parenthesis is read. Each descends GraphQLx's wall,
/// `HARD_MAX_GRAPHQLX`, in a child process of its own, so an overflow fails this cell and names the
/// cycle.
///
/// # The tail is an axis, because the first version of this test had only one value of it
///
/// Every cell here used to end in a **well-formed** tail, and the property held over all of them
/// while being false one character away. The repair as first written drained the remaining tokens
/// from the refusing frame, and tokora emits a diagnostic for every lexer error a drain crosses —
/// so `1 + n` for `n` invalid tail lexemes, measured at 1, 2, 5, 17 and 65 through
/// `parse_document_with_limits` in both dialects, with allocation proportional to the tail. A
/// suite that only ever measured `n = 0` reported one diagnostic and a clean first span, and both
/// readings were true of the cells it had.
///
/// So the tail carries `n ∈ {0, 1, 4, 64}` invalid lexemes, and the assertion is the same at every
/// value: **one** diagnostic, and the *same* first diagnostic — span and severity byte-identical
/// to the `n = 0` cell, which is what says the tail changed nothing rather than merely changed
/// nothing visible. `?` is the lexeme, because no GraphQL or GraphQLx token starts with it.
///
/// # What this still does not cover
///
/// * **A malformed tail the *lexer's* tally trips on.** These cells raise the ceiling so the
///   *parse* refuses; the lexer trip latches a poison boundary and is a different mechanism with
///   its own posture, covered by `deep_input_returns_rather_than_aborting` and by
///   `lossless::runner::finish_root`'s note rather than here.
/// * **Malformed bytes *before* the refusal.** The refusal's position is a function of the prefix,
///   so a prefix lexer error is an ordinary second diagnostic and not this property.
/// * **A refusal below a production that catches.** The six document roots catch, and so does a
///   GraphQLx module's body, which catches the ordinary failure of an item and returns a refusal
///   to its root: the `mod_body` cell below is that one, a refusal under 256 bodies and still one
///   diagnostic. A production added later that catches would need its own cell —
///   `depth::descend`'s note records that as the residual.
/// * **Partial (`Sans-I/O`) input.** Both doors here are `Complete`.
#[cfg(all(
  feature = "rowan_0_17",
  feature = "std",
  feature = "graphqlx",
  feature = "graphql"
))]
#[test]
fn a_refusal_is_one_diagnostic_at_every_cycle() {
  use smear::lexer::limits::LosslessLimits;

  // Above the door's clamp and above every shape's own depth below, so the *parse* refuses at
  // its wall and the lexer's tally — which reads this number unclamped — never fires.
  const CEILING: usize = MAX_NESTING_DEPTH * 64;
  // Deep enough that a per-token tail would be unmistakable, and deep enough to clear the door's
  // clamp: the budget installed is `min(CEILING, wall)`, `HARD_MAX` in GraphQL and the lower
  // `HARD_MAX_GRAPHQLX` in GraphQLx, so the parse refuses at its wall — BELOW this number, which
  // is what makes a refusal happen at all. Shallow enough to stay under `CEILING`, which is the
  // number the lexer's own tally reads unclamped.
  const DEPTH: usize = 300;
  // `0` is the cell the first version of this test had; the rest are the axis it was missing.
  const TAILS: &[usize] = &[0, 1, 4, 64];

  fn nest(open: &str, close: &str, depth: usize, before: &str, after: &str) -> String {
    format!(
      "{before}{}{}{after}",
      open.repeat(depth),
      close.repeat(depth)
    )
  }

  // Every recursive cycle, one shape each. `before`/`after` carry whatever context puts the cycle
  // in a reachable position; the repeated pair is the cycle itself.
  let shapes: &[(&str, String)] = &[
    ("selection_set", nest("{ f ", " }", DEPTH, "", "")),
    ("list_value", nest("[", "]", DEPTH, "{ f(a: ", ") }")),
    ("object_value", nest("{k: ", "}", DEPTH, "{ f(a: ", ") }")),
    (
      "list_type",
      nest("[", "]", DEPTH, "query Q($v: ", ") { f }"),
    ),
  ];
  let graphqlx_only: &[(&str, String)] = &[
    (
      "type_generics",
      nest("A<", ">", DEPTH, "query Q($v: ", ") { f }"),
    ),
    (
      "collection_body",
      nest("set!{", "}", DEPTH, "{ f(a: ", ") }"),
    ),
    ("use_group", nest("a::{", "}", DEPTH, "use ", "")),
    ("mod_body", nest("mod a { ", "}", DEPTH, "", "")),
    // A schema position's own cycles: a typed value in a typed value, and a typed object as the
    // value of a typed object's field.
    (
      "typed_value_body",
      nest("U(", ")", DEPTH, "input I { a: T = ", " }"),
    ),
    (
      "typed_object_body",
      nest("P { k: ", "}", DEPTH, "input I { a: T = ", " }"),
    ),
    // A value at an item's end and a field's default, each a list chain: a constant's value, an
    // enum's default and a field's.
    (
      "item_value_list",
      nest("[", "]", DEPTH, "const X: T = ", ""),
    ),
    (
      "type_default_list",
      nest("[", "]", DEPTH, "enum E { A } = ", ""),
    ),
    (
      "field_default_list",
      nest("[", "]", DEPTH, "type T { f: T = ", " }"),
    ),
    // A list type's chain in a union's member, an alias's type and a constant's type. A list type
    // holds a type, so the type's name stands innermost, written between the openers and the
    // closers rather than after them as `nest` would put it.
    (
      "union_member_list_type",
      format!("union U = {}A{}", "[".repeat(DEPTH), "]".repeat(DEPTH)),
    ),
    (
      "alias_list_type",
      format!("type A = {}B{}", "[".repeat(DEPTH), "]".repeat(DEPTH)),
    ),
    (
      "const_list_type",
      format!("const X: {}T{} = 1", "[".repeat(DEPTH), "]".repeat(DEPTH)),
    ),
  ];
  // The value cycle inside a `const { … }` block, by the production a chain re-enters at every
  // level, in `BLOCK_CYCLES`' order. Each runs in a child of its own, below.
  let block_cycles: &[(&str, String)] = &[
    (
      "block_braces",
      nest("const { ", "}", DEPTH, "input I { a: T = ", " }"),
    ),
    (
      "paren_value",
      nest("(", ")", DEPTH, "input I { a: T = const { ", " } }"),
    ),
    (
      "block_list_value",
      nest("[", "]", DEPTH, "input I { a: T = const { ", " } }"),
    ),
    (
      "block_collection_body",
      nest("set!{", "}", DEPTH, "input I { a: T = const { ", " } }"),
    ),
    (
      "block_map_entry",
      nest(
        "map!{ 1 => ",
        "}",
        DEPTH,
        "input I { a: T = const { ",
        " } }",
      ),
    ),
    (
      "block_object_value",
      nest("{ k: ", "}", DEPTH, "input I { a: T = const { ", " } }"),
    ),
    (
      "block_typed_object_body",
      nest("P { k: ", "}", DEPTH, "input I { a: T = const { ", " } }"),
    ),
    (
      "block_typed_value_body",
      nest("U(", ")", DEPTH, "input I { a: T = const { ", " } }"),
    ),
    (
      "paren_expression",
      nest("(1 + ", ")", DEPTH, "input I { a: T = const { ", " } }"),
    ),
  ];

  // One cycle in one dialect, over every tail: the cells it counted.
  let check = |dialect: &str, cycle: &str, base: &str| -> usize {
    // The `n = 0` reading, held across the whole tail axis below.
    let mut clean_first: Option<(core::ops::Range<usize>, _)> = None;
    for &bad in TAILS {
      let src = format!("{base} {}", "? ".repeat(bad));
      let limits = LosslessLimits::with_max_nesting_depth(CEILING);
      let (diags, text) = if dialect == "graphql" {
        let p = smear::parser::graphql::lossless::parse_document_with_limits(&src, limits);
        (p.diagnostics().to_vec(), p.syntax().text().to_string())
      } else {
        let p = smear::parser::graphqlx::lossless::parse_document_with_limits(&src, limits);
        (p.diagnostics().to_vec(), p.syntax().text().to_string())
      };
      let count = diags.len();
      assert_eq!(
        count,
        1,
        "{dialect} {cycle} tail={bad}: a refusal must be one diagnostic, not {count} over {} \
         bytes — a drain that reads the tail reports every lexer error in it",
        src.len()
      );
      assert_eq!(
        text, src,
        "{dialect} {cycle} tail={bad}: the lossless guarantee survives the refusal"
      );
      let first = (diags[0].span(), diags[0].severity());
      match &clean_first {
        None => clean_first = Some(first),
        Some(expected) => assert_eq!(
          &first, expected,
          "{dialect} {cycle} tail={bad}: the tail moved the refusal's own diagnostic"
        ),
      }
    }
    TAILS.len()
  };

  // THE CHILD: one cycle through a block, re-executed by the loop at the end of this cell.
  if std::env::var_os(CHILD).is_some() {
    let index: usize = std::env::var(CYCLE)
      .ok()
      .and_then(|index| index.parse().ok())
      .expect("the parent names the cycle to run");
    let (cycle, base) = &block_cycles[index];
    check("graphqlx", cycle, base);
    std::process::exit(PARSED);
  }

  let mut cells = 0usize;
  for (cycle, base) in shapes.iter().chain(graphqlx_only) {
    for dialect in ["graphql", "graphqlx"] {
      if dialect == "graphql" && graphqlx_only.iter().any(|(c, _)| c == cycle) {
        continue;
      }
      cells += check(dialect, cycle, base);
    }
  }

  // A cycle through a block descends GraphQLx's wall in a child of its own, as a syntactic parse
  // past the ceiling does in this file's other cells: an overflow there fails this cell and names
  // the cycle, where in this process it would end the binary. Each child runs its cycle over every
  // tail, and exits `PARSED` when every assertion held.
  for (index, (cycle, _)) in block_cycles.iter().enumerate() {
    let output = run_child_with(
      "a_refusal_is_one_diagnostic_at_every_cycle",
      &[(CYCLE, index.to_string())],
    );
    if output.status.code() != Some(PARSED) {
      let stderr = String::from_utf8_lossy(&output.stderr);
      let lines: Vec<&str> = stderr.lines().collect();
      panic!(
        "graphqlx {cycle}: the child that runs the cycle exited with {}, and its stderr ends:\n{}",
        output.status,
        lines[lines.len().saturating_sub(STDERR_TAIL)..].join("\n")
      );
    }
    cells += TAILS.len();
  }

  // A filtered run that selects nothing exits `ok`, and so does a loop whose `continue` swallowed
  // every cell. 29 dialect-cycle pairs (4 shared x 2 dialects, plus 12 GraphQLx-only and 9 through
  // a block) x 4 tails.
  assert_eq!(cells, 29 * TAILS.len(), "the cell set collapsed");
}

/// A refusal ends the document at **every** document root, not only the mixed one — smear issue
/// #169.
///
/// # Why this is a second test and not another axis on the one above
///
/// [`a_refusal_is_one_diagnostic_at_every_cycle`] drives `parse_document` alone, which is one root
/// per dialect. The repair has **six** catch sites — the mixed root in each dialect, the SDL-only
/// root in each, and each dialect's executable-only root (GraphQL's propagates instead of
/// catching, but the one-diagnostic, whole-document guarantee below still has to hold there, so it
/// gets a cell too) — and four of them are unreachable from that entry point. Reverting them was
/// planted with the cycle test in place and it stayed green: a cell set derived over *cycles* is
/// blind to an axis of *roots*, however many cycles it has.
///
/// So the axis here is the entry point, and the shape is whatever reaches the ceiling from it. The
/// cycle coverage stays where it is; this asks only that each root stops.
#[cfg(all(
  feature = "rowan_0_17",
  feature = "std",
  feature = "graphqlx",
  feature = "graphql"
))]
#[test]
fn a_refusal_ends_every_document_root() {
  use smear::lexer::limits::LosslessLimits;

  const CEILING: usize = MAX_NESTING_DEPTH * 64;
  const DEPTH: usize = 300;

  // One shape per root, chosen for reachability from it rather than for its cycle: a bare
  // selection set is an anonymous operation and is refused by both the mixed and the
  // executable-only roots; a nested list type inside a field definition is the deepest thing the
  // SDL-only root will accept, and both dialects spell it the same way.
  let executable = format!("{}{}", "{ f ".repeat(DEPTH), " }".repeat(DEPTH));
  let sdl = format!(
    "type T {{ f: {}Int{} }}",
    "[".repeat(DEPTH),
    "]".repeat(DEPTH)
  );

  type Door = fn(&str, LosslessLimits) -> (usize, String, Option<(core::ops::Range<usize>, bool)>);

  fn gql(
    src: &str,
    limits: LosslessLimits,
  ) -> (usize, String, Option<(core::ops::Range<usize>, bool)>) {
    let p = smear::parser::graphql::lossless::parse_document_with_limits(src, limits);
    project(p.diagnostics(), p.syntax().text().to_string())
  }
  fn gql_sdl(
    src: &str,
    limits: LosslessLimits,
  ) -> (usize, String, Option<(core::ops::Range<usize>, bool)>) {
    let p = smear::parser::graphql::lossless::parse_type_system_document_with_limits(src, limits);
    project(p.diagnostics(), p.syntax().text().to_string())
  }
  fn gql_exec(
    src: &str,
    limits: LosslessLimits,
  ) -> (usize, String, Option<(core::ops::Range<usize>, bool)>) {
    let p = smear::parser::graphql::lossless::parse_executable_document_with_limits(src, limits);
    project(p.diagnostics(), p.syntax().text().to_string())
  }
  fn glx(
    src: &str,
    limits: LosslessLimits,
  ) -> (usize, String, Option<(core::ops::Range<usize>, bool)>) {
    let p = smear::parser::graphqlx::lossless::parse_document_with_limits(src, limits);
    project(p.diagnostics(), p.syntax().text().to_string())
  }
  fn glx_sdl(
    src: &str,
    limits: LosslessLimits,
  ) -> (usize, String, Option<(core::ops::Range<usize>, bool)>) {
    let p = smear::parser::graphqlx::lossless::parse_type_system_document_with_limits(src, limits);
    project(p.diagnostics(), p.syntax().text().to_string())
  }
  fn glx_exec(
    src: &str,
    limits: LosslessLimits,
  ) -> (usize, String, Option<(core::ops::Range<usize>, bool)>) {
    let p = smear::parser::graphqlx::lossless::parse_executable_document_with_limits(src, limits);
    project(p.diagnostics(), p.syntax().text().to_string())
  }
  fn project(
    diags: &[smear::parser::graphql::lossless::runner::Diagnostic],
    text: String,
  ) -> (usize, String, Option<(core::ops::Range<usize>, bool)>) {
    let first = diags
      .first()
      .map(|d| (d.span(), d.severity() == tokora::emitter::Severity::Error));
    (diags.len(), text, first)
  }

  let roots: &[(&str, Door, &String)] = &[
    ("graphql mixed", gql, &executable),
    ("graphql sdl-only", gql_sdl, &sdl),
    ("graphql executable-only", gql_exec, &executable),
    ("graphqlx mixed", glx, &executable),
    ("graphqlx sdl-only", glx_sdl, &sdl),
    ("graphqlx executable-only", glx_exec, &executable),
  ];

  let mut cells = 0usize;
  for (root, door, base) in roots {
    let mut clean_first = None;
    for bad in [0usize, 4] {
      let src = format!("{base} {}", "? ".repeat(bad));
      let (count, text, first) = door(&src, LosslessLimits::with_max_nesting_depth(CEILING));
      assert_eq!(
        count,
        1,
        "{root} tail={bad}: a refusal must be one diagnostic, not {count} over {} bytes",
        src.len()
      );
      assert_eq!(
        text, src,
        "{root} tail={bad}: the lossless guarantee survives"
      );
      match &clean_first {
        None => clean_first = Some(first),
        Some(expected) => assert_eq!(
          &first, expected,
          "{root} tail={bad}: the tail moved the refusal's own diagnostic"
        ),
      }
      cells += 1;
    }
  }
  assert_eq!(cells, roots.len() * 2, "the cell set collapsed");
}

/// tokora's **own** descent trip lands terminal in both dialects, and not on a string.
///
/// # What this pins, and why it is not covered by anything above
///
/// `lossless_error_impls!` generates two conversions onto a dialect's error container that both
/// mean *the frame budget refused*, and only one of them was repaired by smear issue #169.
/// `FromNestingLimit` — the one `depth::descend` calls for the **emitted** diagnostic — moved to
/// `ErrorData::NestingLimitExceeded`, precisely because a `Cow` discriminator is one reword away
/// from answering `false` forever. `From<RecursionLimitReached>` — the one
/// [`InputRef::descend`](tokora::InputRef::descend) carries as a where-clause — was left on
/// `Other("nesting limit exceeded")`, and `Other`'s
/// [`MaybeTerminal`](tokora::error::MaybeTerminal) arm answers **`false`**. A trip arriving
/// through it was therefore classified *recoverable*, and a root loop resynchronised past it: the
/// pre-#169 amplification, on the one carrier #169's repair did not reach. It is on
/// `NestingLimitExceeded` now, and these four cells are what says so.
///
/// # Why it is a value assertion rather than an end-to-end parse
///
/// **Not because nothing shipped reaches the conversion.** An earlier revision of this note said
/// so, on the strength of a pre-check inside `depth::descend` that refused at
/// `min(ceiling, inp.recursion().limitation())` before ever calling `inp.descend()`. That function
/// does not work that way any more, and the guidance was obsolete in the direction that matters:
/// it **probes** — `inp.descend().map(|_| ())` — and the `Err` the probe hands back **is** this
/// impl's output, which `depth::descend` then returns unchanged after emitting the
/// `FromNestingLimit` diagnostic beside it. Every lossless parser-frame refusal in either dialect
/// is a value this impl built, and it is the value the six document roots stop on.
///
/// What a parse still cannot do is **redden** on the arm. `depth::root_turn` ends the document
/// when the entry's error `is_terminal()` **or** when tokora's own resource-trip counter moved
/// during that entry, and a refusal always moves the counter — so the roots stop on the trip term
/// whatever arm the carrier answers. That second term is deliberate (smear PR #189), and it is
/// exactly what makes an end-to-end parse the wrong instrument for this claim: the carrier is the
/// subject, and the parse has a reason to stop that does not consult it.
///
/// So the assertion is on the value. A conversion no test can redden is a conversion that drifts,
/// which is the argument the `MaybeTerminal` censuses in
/// `smear-parser/src/*/error/tests/terminal.rs` already make about their own arms.
///
/// # The plant
///
/// Reverting the conversion body to `Other(Cow::Borrowed("nesting limit exceeded"))` reddens all
/// four cells here: the two `is_terminal()` reads, because `Other`'s arm is `false`, and the two
/// `is_nesting_limit_exceeded()` reads, because the value is on the wrong variant.
#[cfg(all(
  feature = "rowan_0_17",
  feature = "std",
  feature = "graphql",
  feature = "graphqlx"
))]
#[test]
fn tokoras_own_descent_trip_lands_terminal_in_both_dialects() {
  use smear::parser::{
    graphql::lossless::GraphqlLosslessErrors, graphqlx::lossless::GraphqlxLosslessErrors,
  };
  use tokora::{
    error::{MaybeTerminal, RecursionLimitReached},
    state::RecursionLimiter,
  };

  /// tokora's own payload, built the way tokora builds it: a limiter driven past its own
  /// limitation, and the report `check()` hands back. Nothing here invents a value.
  fn trip<Lang: ?Sized>() -> RecursionLimitReached<usize, Lang> {
    let mut limiter = RecursionLimiter::with_limitation(0);
    limiter.increase();
    let exceeded = limiter
      .check()
      .expect_err("depth 1 exceeds a limitation of 0");
    RecursionLimitReached::of(7usize, exceeded)
  }

  let mut cells = 0usize;

  let graphql: GraphqlLosslessErrors<&str> = trip::<smear::parser::graphql::GraphQL>().into();
  assert!(
    graphql.is_terminal(),
    "GraphQL: tokora's own descent trip must end the document — a frame budget is never cleared \
     by more input, so the carrier it arrives on cannot decide the answer"
  );
  cells += 1;

  let graphqlx: GraphqlxLosslessErrors<&str> = trip::<smear::parser::graphqlx::GraphQLx>().into();
  assert!(
    graphqlx.is_terminal(),
    "GraphQLx: tokora's own descent trip must end the document — a frame budget is never cleared \
     by more input, so the carrier it arrives on cannot decide the answer"
  );
  cells += 1;

  // `is_terminal()` alone would also pass on a *different* terminal carrier, and the point of the
  // repair is that both conversions name ONE variant. `IsVariant` is what makes that a
  // compile-checked question rather than a string one — the failure mode the variant replaced.
  assert!(
    graphql[0].data().is_nesting_limit_exceeded(),
    "GraphQL: the backstop must land on the variant `FromNestingLimit` lands on, not on a \
     second carrier that merely happens to answer the same way"
  );
  cells += 1;

  assert!(
    graphqlx[0].data().is_nesting_limit_exceeded(),
    "GraphQLx: the backstop must land on the variant `FromNestingLimit` lands on, not on a \
     second carrier that merely happens to answer the same way"
  );
  cells += 1;

  assert_eq!(cells, 4, "the cell set collapsed");
}

/// Coercion's recursion at [`MAX_COERCION_DEPTH`](smear::proto::coerce::MAX_COERCION_DEPTH) (128)
/// keeps a stack margin under a 2 MiB thread across every recursive coercion path.
///
/// # What is measured
///
/// For each recursive coercion shape at `MAX_COERCION_DEPTH` (128), this cell bisects (to a 4 KiB
/// page, in child processes) the least thread stack size on which the coercion returns `Ok`. Each
/// child parses the SDL, GraphQL document, and JSON input on a 64 MiB setup thread and runs only
/// `coerce_variable_values` or `coerce_literal` on the probe thread, so the reading measures
/// coercion's own native stack without parser recursion.
///
/// # What is asserted
///
/// 1. Boundary guard: every shape returns `Ok` at `MAX_COERCION_DEPTH` (128) and returns a depth
///    refusal at `MAX_COERCION_DEPTH + 1` (129).
/// 2. Margin guard: every shape returns at `MAX_COERCION_DEPTH` on at most `TWO_MIB * 2 / 3`
///    (~1,365 KiB, keeping at least a 1.5x margin under a 2 MiB thread).
#[cfg(all(feature = "proto", feature = "std", feature = "graphql", not(miri)))]
#[test]
fn coercion_depth_keeps_its_stack_margin() {
  use std::{fmt::Write as _, io::Write as _};

  use smear::{
    lexer::{
      limits::SyntacticLimits,
      tokora::{Parse as _, Parser},
    },
    parser::graphql::{
      GraphQL,
      ast::{ExecutableDocument, Selection, TypeSystemDocument},
      error::GraphqlErrors,
      syntactic::{GraphqlLexer, executable_document, type_system_document},
    },
    proto::{
      coerce::{
        Build, Coerced, Input, Literal, MAX_COERCION_DEPTH, Refusal, coerce_literal,
        coerce_variable_values,
      },
      get_operation,
      json::read as read_json,
    },
    validator::{Schema, schema::RootOperation},
  };

  const CELL: &str = "coercion_depth_keeps_its_stack_margin";
  const COERCE_CHILD: &str = "SMEAR_COERCION_STACK_CHILD";
  const COERCE_PROBE: &str = "SMEAR_COERCION_STACK_PROBE";
  const COERCE_OK: i32 = 70;
  const COERCE_REFUSED: i32 = 71;
  const COERCE_TWO_MIB: usize = 2 * 1024 * 1024;
  // Keep at least a 1.5x margin under a 2 MiB thread (~1,365 KiB ceiling, >= 682 KiB headroom).
  const MOST_COERCION_STACK: usize = COERCE_TWO_MIB * 2 / 3;
  const PAGE: usize = 4 * 1024;
  const SETUP_STACK: usize = 64 * 1024 * 1024;
  const TAIL_LINES: usize = 20;

  struct UnitBuild;

  impl Build for UnitBuild {
    type Value = ();
    fn null(&mut self) {}
    fn int(&mut self, _: i32) {}
    fn float(&mut self, _: f64) {}
    fn string(&mut self, _: &str) {}
    fn boolean(&mut self, _: bool) {}
    fn enum_value(&mut self, _: &str) {}
    fn list(&mut self, _: Vec<()>) {}
    fn object(&mut self, _: Vec<(&str, ())>) {}
    fn custom_scalar(&mut self, _: &str, _: &impl Input) -> Result<(), Refusal> {
      Ok(())
    }
    fn custom_scalar_literal(&mut self, _: &str, _: &impl Literal) -> Result<(), Refusal> {
      Ok(())
    }
  }

  #[derive(Clone, Copy)]
  enum Shape {
    JsonObjects,
    JsonDefaultChain,
    LiteralObjects,
    LiteralDefaultChain,
    CustomScalarLiteral,
  }

  const SHAPES: &[(&str, Shape)] = &[
    ("json input objects", Shape::JsonObjects),
    ("json default chain", Shape::JsonDefaultChain),
    ("literal input objects", Shape::LiteralObjects),
    ("literal default chain", Shape::LiteralDefaultChain),
    ("custom scalar literal", Shape::CustomScalarLiteral),
  ];

  fn build_schema(sdl: &str) -> Schema {
    let doc = Parser::with_parser::<
      GraphqlLexer<'_, str>,
      TypeSystemDocument<&str>,
      GraphqlErrors<&str>,
      _,
      GraphQL,
    >(type_system_document)
    .parse_str(sdl)
    .unwrap_or_else(|e| panic!("fixture SDL does not parse: {e:?}"));
    Schema::build(&doc).unwrap_or_else(|e| panic!("fixture SDL does not build: {e:?}"))
  }

  fn parse_query(src: &str, max_depth: usize) -> ExecutableDocument<&str> {
    Parser::with_parser::<
      GraphqlLexer<'_, str>,
      ExecutableDocument<&str>,
      GraphqlErrors<&str>,
      _,
      GraphQL,
    >(executable_document)
    .parse_str_with_state(src, SyntacticLimits::with_max_nesting_depth(max_depth))
    .unwrap_or_else(|e| panic!("fixture query does not parse: {e:?}"))
  }

  fn default_chain_sdl(types: usize) -> String {
    let mut sdl = String::from("type Query { f(v: T0): String }\n");
    for i in 0..types - 1 {
      let _ = writeln!(sdl, "input T{i} {{ next: T{} = {{}} }}", i + 1);
    }
    let _ = writeln!(sdl, "input T{} {{ leaf: Int = 1 }}", types - 1);
    sdl
  }

  fn nested_json_objects(levels: usize) -> String {
    let mut vars = String::from("{\"v\":");
    for _ in 1..levels {
      vars.push_str("{\"next\":");
    }
    vars.push_str("{\"leaf\":1}");
    for _ in 1..levels {
      vars.push('}');
    }
    vars.push('}');
    vars
  }

  fn nested_literal_objects(levels: usize) -> String {
    let mut src = String::from("{ f(v: ");
    for _ in 1..levels {
      src.push_str("{ next: ");
    }
    src.push_str("{ leaf: 1 }");
    for _ in 1..levels {
      src.push_str(" }");
    }
    src.push_str(") }");
    src
  }

  fn run_shape(shape: Shape, levels: usize, probe_stack: usize) -> Result<(), String> {
    std::thread::Builder::new()
      .stack_size(SETUP_STACK)
      .spawn(move || match shape {
        Shape::JsonObjects => {
          let schema = build_schema("input N { next: N leaf: Int } type Query { a: String }");
          let doc = parse_query("query ($v: N) { a }", 64);
          let op = get_operation(&doc, None).expect("one operation");
          let vars = nested_json_objects(levels);
          let tape = read_json(&vars, levels + 16).expect("json");
          std::thread::scope(|scope| {
            std::thread::Builder::new()
              .stack_size(probe_stack)
              .spawn_scoped(scope, || {
                let mut build = UnitBuild;
                coerce_variable_values(&schema, op, &tape.root(), &mut build)
                  .map(|_| ())
                  .map_err(|e| e.to_string())
              })
              .expect("spawn coercion probe")
              .join()
              .expect("join coercion probe")
          })
        }
        Shape::JsonDefaultChain => {
          let sdl = default_chain_sdl(levels);
          let schema = build_schema(&sdl);
          let doc = parse_query("query ($v: T0) { f(v: $v) }", 64);
          let op = get_operation(&doc, None).expect("one operation");
          let tape = read_json("{\"v\":{}}", 64).expect("json");
          std::thread::scope(|scope| {
            std::thread::Builder::new()
              .stack_size(probe_stack)
              .spawn_scoped(scope, || {
                let mut build = UnitBuild;
                coerce_variable_values(&schema, op, &tape.root(), &mut build)
                  .map(|_| ())
                  .map_err(|e| e.to_string())
              })
              .expect("spawn coercion probe")
              .join()
              .expect("join coercion probe")
          })
        }
        Shape::LiteralObjects => {
          let schema = build_schema("input N { next: N leaf: Int } type Query { f(v: N): String }");
          let src = nested_literal_objects(levels);
          let doc = parse_query(&src, levels + 16);
          let op = get_operation(&doc, None).expect("one operation");
          let Selection::Field(field) = &op.unwrap_shorthand_ref().selections()[0] else {
            unreachable!();
          };
          let lit = field.arguments().expect("args").arguments()[0].value();
          let query_id = schema.root(RootOperation::Query).expect("Query");
          let f_def = schema
            .field(query_id, schema.sym(b"f").expect("f"))
            .expect("f");
          let v_arg = schema
            .input(f_def.args(), schema.sym(b"v").expect("v"))
            .expect("v");
          let empty = Coerced::<()>::new();
          std::thread::scope(|scope| {
            std::thread::Builder::new()
              .stack_size(probe_stack)
              .spawn_scoped(scope, || {
                let mut build = UnitBuild;
                coerce_literal(&schema, v_arg.ty(), lit, &empty, &mut build)
                  .map_err(|e| e.to_string())
              })
              .expect("spawn coercion probe")
              .join()
              .expect("join coercion probe")
          })
        }
        Shape::LiteralDefaultChain => {
          let sdl = default_chain_sdl(levels);
          let schema = build_schema(&sdl);
          let doc = parse_query("{ f(v: {}) }", 64);
          let op = get_operation(&doc, None).expect("one operation");
          let Selection::Field(field) = &op.unwrap_shorthand_ref().selections()[0] else {
            unreachable!();
          };
          let lit = field.arguments().expect("args").arguments()[0].value();
          let query_id = schema.root(RootOperation::Query).expect("Query");
          let f_def = schema
            .field(query_id, schema.sym(b"f").expect("f"))
            .expect("f");
          let v_arg = schema
            .input(f_def.args(), schema.sym(b"v").expect("v"))
            .expect("v");
          let empty = Coerced::<()>::new();
          std::thread::scope(|scope| {
            std::thread::Builder::new()
              .stack_size(probe_stack)
              .spawn_scoped(scope, || {
                let mut build = UnitBuild;
                coerce_literal(&schema, v_arg.ty(), lit, &empty, &mut build)
                  .map_err(|e| e.to_string())
              })
              .expect("spawn coercion probe")
              .join()
              .expect("join coercion probe")
          })
        }
        Shape::CustomScalarLiteral => {
          let schema = build_schema("scalar JSON type Query { f(j: JSON): String }");
          let src = format!("{{ f(j: {}1{}) }}", "[".repeat(levels), "]".repeat(levels));
          let doc = parse_query(&src, levels + 16);
          let op = get_operation(&doc, None).expect("one operation");
          let Selection::Field(field) = &op.unwrap_shorthand_ref().selections()[0] else {
            unreachable!();
          };
          let lit = field.arguments().expect("args").arguments()[0].value();
          let query_id = schema.root(RootOperation::Query).expect("Query");
          let f_def = schema
            .field(query_id, schema.sym(b"f").expect("f"))
            .expect("f");
          let j_arg = schema
            .input(f_def.args(), schema.sym(b"j").expect("j"))
            .expect("j");
          let empty = Coerced::<()>::new();
          std::thread::scope(|scope| {
            std::thread::Builder::new()
              .stack_size(probe_stack)
              .spawn_scoped(scope, || {
                let mut build = UnitBuild;
                coerce_literal(&schema, j_arg.ty(), lit, &empty, &mut build)
                  .map_err(|e| e.to_string())
              })
              .expect("spawn coercion probe")
              .join()
              .expect("join coercion probe")
          })
        }
      })
      .expect("spawn setup thread")
      .join()
      .expect("join setup thread")
  }

  // THE CHILD: one coercion probe at `MAX_COERCION_DEPTH` on a thread of `stack` bytes.
  if std::env::var_os(COERCE_CHILD).is_some() {
    let probe = std::env::var(COERCE_PROBE).expect("parent names the coercion probe");
    let mut words = probe.split(' ');
    let index: usize = words
      .next()
      .and_then(|w| w.parse().ok())
      .expect("probe shape index");
    let stack: usize = words
      .next()
      .and_then(|w| w.parse().ok())
      .expect("probe thread stack bytes");
    let (_, shape) = SHAPES[index];
    let ok = run_shape(shape, MAX_COERCION_DEPTH, stack).is_ok();
    std::process::exit(if ok { COERCE_OK } else { COERCE_REFUSED });
  }

  // Boundary guard first: depth 128 succeeds and depth 129 is refused by depth limit.
  for &(name, shape) in SHAPES {
    run_shape(shape, MAX_COERCION_DEPTH, 8 * 1024 * 1024)
      .unwrap_or_else(|e| panic!("{name}: depth {MAX_COERCION_DEPTH} must succeed: {e}"));
    let Err(err) = run_shape(shape, MAX_COERCION_DEPTH + 1, 8 * 1024 * 1024) else {
      panic!("{name}: depth {} must be refused", MAX_COERCION_DEPTH + 1);
    };
    assert!(
      err.contains("depth"),
      "{name}: depth {} refused with unexpected error: {err}",
      MAX_COERCION_DEPTH + 1
    );
  }

  let returns = |index: usize, stack: usize| -> bool {
    let output = std::process::Command::new(std::env::current_exe().expect("current_exe"))
      .args(["--exact", CELL, "--nocapture", "--test-threads=1"])
      .env(COERCE_CHILD, "coercion stack")
      .env(COERCE_PROBE, format!("{index} {stack}"))
      .output()
      .expect("spawn child test binary");
    let stderr = String::from_utf8_lossy(&output.stderr);
    match output.status.code() {
      Some(COERCE_OK) => true,
      _ if stderr.contains("overflowed its stack")
        || stderr.contains("stack overflow")
        || output.status.code() == Some(0xc000_00fd_u32.cast_signed()) =>
      {
        false
      }
      _ => {
        let (name, _) = SHAPES[index];
        let lines: Vec<&str> = stderr.lines().collect();
        panic!(
          "coercion {name}: probe at depth {MAX_COERCION_DEPTH} on {stack} bytes exited with {}, \
           which is neither a clean return nor a stack overflow; stderr ends:\n{}",
          output.status,
          lines[lines.len().saturating_sub(TAIL_LINES)..].join("\n")
        );
      }
    }
  };

  let mut rows: Vec<(&str, Option<usize>)> = Vec::new();
  for (index, &(name, _)) in SHAPES.iter().enumerate() {
    let (mut bad, mut good) = (16usize, 2048usize); // 64 KiB .. 8 MiB in 4 KiB pages
    assert!(
      returns(index, good * PAGE),
      "coercion {name}: depth {MAX_COERCION_DEPTH} must return on 8 MiB"
    );
    let needed = if returns(index, bad * PAGE) {
      None
    } else {
      while good - bad > 1 {
        let mid = bad + (good - bad) / 2;
        if returns(index, mid * PAGE) {
          good = mid;
        } else {
          bad = mid;
        }
      }
      Some(good * PAGE)
    };
    rows.push((name, needed));
  }

  let build = if cfg!(debug_assertions) {
    "debug"
  } else {
    "release"
  };
  let mut report = format!(
    "\ncoercion stack: {}, {build}; least thread on which depth {MAX_COERCION_DEPTH} returns \
     (margin ceiling {} KiB under 2 MiB)\n",
    std::env::consts::ARCH,
    MOST_COERCION_STACK / 1024
  );
  for &(name, needed) in &rows {
    let summary = needed.map_or_else(
      || "64 KiB or less".to_string(),
      |bytes| {
        format!(
          "{} KiB for {MAX_COERCION_DEPTH} levels ({:.2} KiB/level, {} levels on 2 MiB)",
          bytes / 1024,
          bytes as f64 / 1024.0 / MAX_COERCION_DEPTH as f64,
          COERCE_TWO_MIB * MAX_COERCION_DEPTH / bytes
        )
      },
    );
    let _ = writeln!(report, "coercion stack: {name}: {summary}");
  }
  let _ = std::io::stdout().lock().write_all(report.as_bytes());

  for (name, needed) in rows {
    if let Some(bytes) = needed {
      assert!(
        bytes <= MOST_COERCION_STACK,
        "coercion {name}: depth {MAX_COERCION_DEPTH} needs {bytes} bytes ({} KiB), past the \
         {MOST_COERCION_STACK} bytes ({} KiB) margin under a 2 MiB thread",
        bytes / 1024,
        MOST_COERCION_STACK / 1024
      );
    }
  }
}

// FOUR CELLS OF THIS SUITE LIVE IN `smear-parser/src/graphql/lossless/tests.rs` — smear PR #189,
// round 5. They drove `root_turn`, `RootStop` and `drain_unless_stopped`, which that round
// narrowed to `pub(crate)`: this file is an integration test, so it is a separate crate and sees
// `pub` and nothing else. Moving them was the alternative to losing them.
//
// THE ADDRESS IS THE DIALECT'S AND NOT THE SUBSTRATE'S. `smear-parser/src/lossless/depth/tests.rs`
// is where they landed first and gate 6 — `smear/tests/lossless_isolation.rs` — reddened on it:
// every one of those cells pins GraphQL's lexer and its `Lang` marker, which under `lossless/`
// puts a dialect inside the dialect-generic substrate. Recreating that file reddens gate 6 again.
//
// They are `a_refusal_is_the_error_returned_even_under_a_rejecting_emitter`,
// `each_term_of_a_roots_stop_is_alone_on_a_population`,
// `a_caught_trip_does_not_silence_a_later_failures_drain` and
// `a_nested_drains_stop_is_not_reclassified_by_the_drain_above_it`. THE FIRST OF THEM DID NOT COME
// THROUGH THE MOVE UNCHANGED, and an earlier version of this comment said all four did. Round 5
// rewrote its entry cells to reach the drain through `drain_unless_stopped`, whose residual
// reading of the trip witness answers before `drain_unless_terminal` is consulted — so that cell
// measures the witness now and no longer the trait. The trait's own population is carried over
// there by a fifth cell,
// `a_terminal_failure_no_turn_classified_stops_the_drain_on_the_trait_alone`, which was written
// for it in round 6 rather than moved.
//
// Every plant recorded in either file is stated over all nineteen cells, because splitting the
// file did not split the population: `NestingLimitExceeded => false` in both dialects still leaves
// 18 passing with `tokoras_own_descent_trip_lands_terminal_in_both_dialects` the one that reddens,
// and that cell is here.
