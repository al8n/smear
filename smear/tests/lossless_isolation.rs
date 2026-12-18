#![cfg(all(feature = "rowan_0_17", feature = "std", feature = "graphqlx"))]

//! Gate 6 — cross-dialect isolation.
//!
//! **The crate's whole two-dialect design rests on this separation and nothing else enforces it.**
//! `graphqlx/lossless/` reaches into `graphql/` nowhere, `graphql/lossless/` reaches into
//! `graphqlx/` nowhere, and `lossless/` — the substrate both stand on — names no dialect type at
//! all. Every one of those is true today by discipline, and discipline is what a hurried refactor
//! spends first.
//!
//! # This is a source scan, and that is not a compromise
//!
//! The property is about **imports**, and no run-time value carries it: a wrapper typed over the
//! wrong dialect either fails to compile or quietly answers for a tree it should never have seen,
//! and neither shows up as a value some assertion can read. So the assertions read the sources.
//!
//! Two disciplines make a source scan worth running. Every "this pattern does not occur" runs with
//! a **positive control** — the same pattern, counted in a tree where it must occur — because a
//! grep returning zero is not evidence of absence until that pattern has matched something. And
//! [`references`] **panics** on a directory that does not exist or holds no `.rs` file, so a
//! mistyped path can never be the thing that made a count zero.
//!
//! # What this gate does *not* assert, and why
//!
//! The design's §7 lists a "kind-space drift" mitigation for gate 6: assert every common kind holds
//! the same `u16` in both spaces. **That is a B2 artifact and it is deliberately absent.** It
//! presupposes §3a's shared node-kind prefix, which B3 does not build: under B3 the two spaces are
//! derived independently, and Task 8's anti-diff control asserts they *diverge* inside the token
//! block — the exact opposite. Writing both would make the suite self-contradictory.
//!
//! Under B3 the drift mitigation is **Task 8's source census** (`lossless_x_kinds.rs`), which is
//! the stronger instrument for this purpose anyway: a discriminant-equality test notices that two
//! spaces disagree with each other, while the source census notices that a space disagrees with
//! *its own grammar*, which is the failure that actually matters.
//!
//! # The one defect this gate found
//!
//! `graphqlx/lossless/ast/mod.rs` opened with an intra-doc link to
//! `crate::graphql::lossless::ast` — prose, not code, and therefore invisible to every other gate.
//! It is a **compile-time reference across the boundary**: an intra-doc link resolves only when the
//! other dialect's feature is on, so
//! `cargo doc --no-default-features --features rowan_0_17,graphqlx` failed on it under `-D warnings`.
//! That is why [`FORBIDDEN`]'s patterns are counted over **every line** rather than over code
//! alone.

use std::{
  collections::BTreeSet,
  path::{Path, PathBuf},
};

// All three are relative to THIS package and reach into the sibling one, because the source this
// gate scans became the `smear-parser` crate in the split while the gate stayed here. The paths
// are the only thing that moved: the same three directories are read, and `rust_files` still
// panics on a path that is not a directory, which is what stops a mistyped path from reporting
// isolation over nothing.
/// The dialect-generic substrate: the kind-space contract, the trivia atoms, the `Parse` surface,
/// the coverage shims and the typed-wrapper macro.
const SUBSTRATE: &str = "../smear-parser/src/lossless";
/// The GraphQL dialect's lossless layer.
const GRAPHQL: &str = "../smear-parser/src/graphql/lossless";
/// The GraphQLx dialect's lossless layer.
const GRAPHQLX: &str = "../smear-parser/src/graphqlx/lossless";

/// Every `.rs` file under `dir`, recursively, as `(path relative to the crate root, contents)`.
///
/// **Panics if `dir` does not exist or holds no `.rs` file at all.** That is the whole reason this
/// is a function rather than three inline `read_dir`s: a scan over a mistyped path returns zero
/// matches for every pattern, which would make each "does not occur" assertion below pass over
/// nothing. [`the_scanned_directories_are_real`] exercises the panic.
fn rust_files(dir: &str) -> Vec<(String, String)> {
  let root = PathBuf::from(env!("CARGO_MANIFEST_DIR")).join(dir);
  assert!(
    root.is_dir(),
    "{} is not a directory; this gate would otherwise scan nothing and report it as isolation",
    root.display()
  );
  let mut out = Vec::new();
  let mut stack = vec![root.clone()];
  while let Some(at) = stack.pop() {
    for entry in
      std::fs::read_dir(&at).unwrap_or_else(|e| panic!("{} is unreadable: {e}", at.display()))
    {
      let path = entry.expect("a directory entry").path();
      if path.is_dir() {
        stack.push(path);
      } else if path.extension().is_some_and(|ext| ext == "rs") {
        let text = std::fs::read_to_string(&path)
          .unwrap_or_else(|e| panic!("{} is unreadable: {e}", path.display()));
        out.push((relative(&root, &path, dir), text));
      }
    }
  }
  assert!(
    !out.is_empty(),
    "{} holds no .rs file, so every count taken over it is zero for the wrong reason",
    root.display()
  );
  out.sort();
  out
}

/// `<crate>/src/graphqlx/lossless/ast/mod.rs` -> `src/graphqlx/lossless/ast/mod.rs`.
fn relative(root: &Path, path: &Path, dir: &str) -> String {
  let tail = path
    .strip_prefix(root)
    .expect("every scanned path is under its root");
  // ONE SEPARATOR, EVERYWHERE, and it is normalised HERE because this is the one place a path in
  // this file is built. `Path::display` uses the platform's separator, so on Windows every path
  // below read `…/lossless\depth.rs` and every assertion spelled with `/` — a `contains("/graphql/")`
  // among them — silently answered `false`. The Windows test job is what found it.
  let tail: std::vec::Vec<_> = tail
    .components()
    .map(|c| c.as_os_str().to_string_lossy().into_owned())
    .collect();
  format!("{dir}/{}", tail.join("/"))
}

/// Every line under `dir` that contains `pattern`, as `(file, line number, line)`.
///
/// **One function for both sides of every check**, and that is deliberate. An earlier draft counted
/// the forbidden side with one helper and the control side with another; a defect in the forbidden
/// side's helper — a scan that matched nothing — would then have left every control green and every
/// absence assertion vacuous. With one function a broken scan reds on the controls immediately.
///
/// Lines, not files and not occurrences: a line is the unit a failure message can quote.
fn references(dir: &str, pattern: &str) -> Vec<(String, usize, String)> {
  let mut out = Vec::new();
  for (path, text) in rust_files(dir) {
    for (n, line) in text.lines().enumerate() {
      if line.contains(pattern) {
        out.push((path.clone(), n + 1, line.trim().to_string()));
      }
    }
  }
  out
}

/// Print a set one entry per line, for a failure message worth reading.
fn listed<T: core::fmt::Debug>(items: impl IntoIterator<Item = T>) -> String {
  items
    .into_iter()
    .map(|item| format!("\n  {item:?}"))
    .collect::<String>()
}

// ---------------------------------------------------------------------------------------------
// the two dialects
// ---------------------------------------------------------------------------------------------

/// A pattern that names one dialect, the tree it must be absent from, and the tree it must occur
/// in.
///
/// Four spellings per direction rather than the design's one, because they fail differently. A
/// `use` reaches for `crate::graphql::…`; a module path written through `super` chains reaches for
/// `graphql::kinds` or `graphql::lossless` without ever spelling `crate`; and a re-export can bring
/// the `rowan::Language` marker itself into scope under its bare name, which is the single type
/// whose leaking would make a wrapper silently answer for the other dialect's tree.
///
/// The third column is what turns each zero into evidence.
const FORBIDDEN: &[(&str, &str, &str)] = &[
  ("crate::graphql::", GRAPHQLX, GRAPHQL),
  ("graphql::kinds", GRAPHQLX, GRAPHQL),
  ("graphql::lossless", GRAPHQLX, GRAPHQL),
  ("GraphQLLang", GRAPHQLX, GRAPHQL),
  ("crate::graphqlx::", GRAPHQL, GRAPHQLX),
  ("graphqlx::kinds", GRAPHQL, GRAPHQLX),
  ("graphqlx::lossless", GRAPHQL, GRAPHQLX),
  ("GraphQLxLang", GRAPHQL, GRAPHQLX),
];

#[test]
fn the_two_lossless_layers_do_not_reference_each_other() {
  // Note the pattern pairs are not substrings of one another: `crate::graphql::` does not occur
  // inside `crate::graphqlx::` (the character after `graphql` is `x`, not `:`), and `GraphQLLang`
  // does not occur inside `GraphQLxLang`. Were they nested, the graphqlx column would count the
  // graphql pattern on every line and no direction would mean anything.
  for (pattern, absent_from, present_in) in FORBIDDEN {
    let found = references(absent_from, pattern);
    assert!(
      found.is_empty(),
      "`{pattern}` occurs in {absent_from}, which is a reference across the dialect boundary — \
       and an intra-doc link counts, because it resolves only when the other dialect's feature is \
       on:{}",
      listed(found)
    );
    // The control. A grep returning zero is not evidence of absence until that pattern has matched
    // something.
    assert!(
      !references(present_in, pattern).is_empty(),
      "`{pattern}` matches nothing in {present_in} either, so the zero above is about the pattern \
       and not about the tree"
    );
  }
  assert_eq!(FORBIDDEN.len(), 8, "four spellings in each direction");
}

/// The second segment of every `crate::…` path a dialect's lossless tree is allowed to name.
///
/// The totality half of [`the_two_lossless_layers_do_not_reference_each_other`]. That test asks
/// whether four named spellings occur; this one enumerates what *does* occur and compares it to a
/// pinned set, so a fifth spelling nobody thought of shows up as an unpinned root rather than as a
/// pattern that was never written.
///
/// Four roots, and each earns its place: the dialect's own subtree, the substrate it stands on,
/// [`ast_node!`](smear::ast_node) — a `#[macro_export]`ed macro whose expansion names `$crate` and
/// which every wrapper file therefore spells as `crate::ast_node` — and the lexer.
///
/// The lexer entry is `smear_lexer::<dialect>`, and the SPELLING is the load-bearing part. #83
/// merged the crates and it became `crate::lexer`; the split makes it an external crate again and
/// `crate::lexer` stops occurring. An external crate name is invisible to a census that reads
/// `crate::` roots — so had this list simply dropped the entry, the lexer edge would have gone
/// unpinned and this gate would have quietly stopped watching the one boundary it was extended to
/// cover. [`crate_roots`] reads `smear_lexer::` as a root for exactly that reason. What neither
/// spelling does is let a dialect reach the *other* dialect's lexer: [`FORBIDDEN`]'s
/// `graphql::kinds` / `graphql::lossless` entries are substring patterns and match
/// `smear_lexer::graphql::lossless::…` exactly as they matched `crate::lexer::graphql::…`.
///
/// `crate::type_system` and `crate::generic` are #58's entries, one per projection. The
/// projection's **target** is the AST, and the AST's carriers are shared and dialect-free in
/// exactly the way `crate::lossless` is — this census is about a dialect reaching the *other
/// dialect*, which a shared carrier is not.
/// The narrow reason they are needed at all: some carriers a projection constructs have no
/// spelling under the dialect's own `ast` module. On the GraphQL side that is three `Described<…>`
/// aliases and six `…Data` extension enums, all under `crate::type_system`. GraphQLx adds the
/// undescribed cores it builds, but a field's, and three of those six enums — the object, interface
/// and schema ones, its other four being its own under `graphqlx::ast` — and one more root:
/// `crate::generic` holds `Constrained`, the carrier its six `where` sites hold their clause with,
/// and the core of a field definition, which holds a default; neither has a `graphqlx::ast` name of
/// its own. And `crate::ty` holds the three carriers this dialect's `Type` stands behind a `Nest` —
/// the enum names its pointees inline rather than aliasing them, so the projection has to as well.
/// Every other AST type either projection builds is reached through its dialect's `ast` module,
/// which is why this is three roots and not twenty.
const ALLOWED_CRATE_ROOTS: &[(&str, &[&str])] = &[
  (
    GRAPHQL,
    &[
      "crate::ast_node",
      "crate::graphql",
      "crate::lossless",
      "crate::type_system",
      "smear_lexer::graphql",
      "smear_lexer::limits",
    ],
  ),
  (
    GRAPHQLX,
    &[
      "crate::ast_node",
      "crate::generic",
      "crate::graphqlx",
      "crate::lossless",
      "crate::ty",
      "crate::type_system",
      "smear_lexer::graphqlx",
      "smear_lexer::limits",
    ],
  ),
];

/// Every `<root>::<segment>` prefix that occurs under `dir`, for each root this census reads.
///
/// TWO ROOTS, and the second is not decoration. The parser is its own crate again, so the lexer it
/// stands on is an EXTERNAL crate and no `crate::` path names it. A census that read `crate::`
/// alone would have gone from pinning the lexer edge to not seeing it, with every assertion still
/// green — the same shape as the crate merge folding `smear_lexer::` into `crate::lexer` and the
/// root going unpinned until #83 noticed. Reading both spellings is what makes this census survive
/// the boundary moving in either direction.
const ROOT_PREFIXES: &[&str] = &["crate::", "smear_lexer::"];

fn crate_roots(dir: &str) -> BTreeSet<String> {
  let mut out = BTreeSet::new();
  for (_, text) in rust_files(dir) {
    for prefix in ROOT_PREFIXES {
      let mut rest = text.as_str();
      while let Some(at) = rest.find(prefix) {
        rest = &rest[at + prefix.len()..];
        let end = rest
          .find(|c: char| !c.is_ascii_alphanumeric() && c != '_')
          .unwrap_or(rest.len());
        if end > 0 {
          out.insert(format!("{prefix}{}", &rest[..end]));
        }
      }
    }
  }
  out
}

#[test]
fn a_dialects_lossless_tree_names_only_itself_the_substrate_and_the_shared_macro() {
  for (dir, allowed) in ALLOWED_CRATE_ROOTS {
    let found = crate_roots(dir);
    let pinned: BTreeSet<String> = allowed.iter().map(|s| s.to_string()).collect();
    let unexpected: BTreeSet<_> = found.difference(&pinned).collect();
    let vanished: BTreeSet<_> = pinned.difference(&found).collect();
    assert!(
      unexpected.is_empty(),
      "{dir} names crate items outside its own dialect, the substrate and the shared macro:{}",
      listed(unexpected)
    );
    // Two-sided. A root that stopped occurring is not a violation, but it does mean this census is
    // pinning something that is no longer there, and an unmaintained census is how the next real
    // entry gets waved through.
    assert!(
      vanished.is_empty(),
      "{dir} no longer names these pinned roots, so the census is stale:{}",
      listed(vanished)
    );
  }
}

// ---------------------------------------------------------------------------------------------
// the substrate
// ---------------------------------------------------------------------------------------------

/// Dialect **types** the substrate may not name, each with a tree it must occur in.
///
/// The Lego rule, mechanised. `src/lossless/` may name `L: Lexer`, tokora's capability traits, the
/// `Ctx` bundles, the `Lang` marker and `rowan::Language` — and no concrete dialect token type,
/// kind enum, keyword enum or error type. `crate::lexer` is on the list because the substrate is
/// generic over the lexer: the moment it names the concrete lexer module it has picked a token
/// space, and a token space is a dialect.
///
/// The lexer entry is spelled `smear_lexer::` again, which is what it was before #83 merged the
/// crates and is what the split restores. That spelling is the ONLY thing this row can key on now:
/// an external crate is invisible to a census reading `crate::` roots, which is the trap
/// [`ALLOWED_CRATE_ROOTS`] records from the other direction.
const SUBSTRATE_FORBIDDEN: &[(&str, &str)] = &[
  ("crate::graphql", GRAPHQL),
  ("crate::graphqlx", GRAPHQLX),
  ("GraphQLLang", GRAPHQL),
  ("GraphQLxLang", GRAPHQLX),
  ("smear_lexer::", GRAPHQLX),
];

/// Where the crate's `.rs` files live, for the census below.
///
/// Wider than [`SUBSTRATE`] on purpose: what it counts is an INVOCATION, and an invocation may be
/// written anywhere in the crate. That is the whole hazard.
const CRATE_SRC: &str = "../smear-parser/src";

/// **One lossless door per dialect, and the count is the claim** — smear issue #193, round 7.
///
/// # What a second invocation would be
///
/// `lossless_door!` expands a dialect's whole parse door: the context, the driver call, the drain,
/// and a **private `report_token_budget`** over that dialect's concrete `InputRef` type. Generated
/// into the module that invokes it, that report is unreachable from anywhere else — which is the
/// property four rounds of this issue were spent buying. It is also the property a second
/// invocation would hand away: any in-crate module could invoke the macro naming the real dialect,
/// get its own private report function over the real types, and call it from a composed root
/// inside the real parse. That is Codex round 4's forgery with a macro in place of a token.
///
/// # Two instruments, failing differently on purpose
///
/// The compile-time half is coherence: the expansion carries
/// `impl crate::lossless::depth::DoorOwner for <that dialect's brand>`, so a second invocation for
/// the same dialect is **E0119** before any test runs. Measured by planting one and reading the
/// error — the commit body records it.
///
/// This is the standing half, and it catches what coherence cannot: an invocation naming a dialect
/// that does not exist yet, a third dialect arriving with two doors, or the marker impl being
/// quietly dropped from the expansion. It counts, and the count is pinned rather than merely
/// asserted non-zero — a gate that only said "at least one" would pass the very thing it is for.
///
/// # Its own discrimination
///
/// The `!` in the pattern is load-bearing and is checked: `lossless_door! {` is an invocation and
/// `macro_rules! lossless_door {` is not, and the bare name matches strictly more lines than the
/// narrow pattern does — which is what says the narrow one is narrowing rather than matching
/// nothing. And each invocation is required to be in a `runner.rs` under a dialect's `lossless`
/// directory, because "two invocations" in the wrong two files is not the claim.
#[test]
fn there_is_exactly_one_lossless_door_invocation_per_dialect() {
  let invocations = references(CRATE_SRC, "lossless_door! {");

  assert_eq!(
    invocations.len(),
    2,
    "the crate holds {} `lossless_door!` invocations rather than one per dialect. Each one mints a \
     private budget-report function over a dialect's real types in the module that writes it, so \
     the number of invocations IS the number of places that can report — smear issue #193, round \
     7:{}",
    invocations.len(),
    listed(invocations.iter().map(|(p, n, _)| format!("{p}:{n}")))
  );

  for (path, n, _) in &invocations {
    assert!(
      path.ends_with("lossless/runner.rs")
        && (path.contains("/graphql/") || path.contains("/graphqlx/")),
      "a `lossless_door!` invocation at {path}:{n} is not in a dialect's `lossless/runner.rs`. \
       Two invocations in the wrong two files is not the claim: the door has to land in the module \
       whose types it fixes, because that is what keeps its report private to it"
    );
  }

  // THE DISCRIMINATION, two halves. The macro is defined exactly once and the definition is NOT
  // one of the two above — `macro_rules! lossless_door {` has no `!` after the name, which is the
  // character the pattern turns on.
  assert_eq!(
    references(SUBSTRATE, "macro_rules! lossless_door").len(),
    1,
    "the substrate does not define `lossless_door!` exactly once, so the count above is about a \
     pattern rather than about the door"
  );
  // And the narrow pattern is narrower than the bare name — otherwise it could be matching every
  // mention of the macro, doc comments and re-exports included, and two would be a coincidence.
  assert!(
    references(CRATE_SRC, "lossless_door").len() > invocations.len(),
    "`lossless_door! {{` matched as many lines as the bare name, so the pattern is not \
     discriminating an invocation from a mention and the count above means nothing"
  );
}

#[test]
fn the_substrate_names_no_dialect() {
  for (pattern, present_in) in SUBSTRATE_FORBIDDEN {
    let found = references(SUBSTRATE, pattern);
    assert!(
      found.is_empty(),
      "the substrate names `{pattern}`, so it is no longer dialect-generic:{}",
      listed(found)
    );
    assert!(
      !references(present_in, pattern).is_empty(),
      "`{pattern}` matches nothing in {present_in} either, so the zero above is about the pattern"
    );
  }
  // What the substrate *is* allowed to stand on, so the five zeros above are not simply a file it
  // failed to read.
  assert!(!references(SUBSTRATE, "tokora").is_empty());
  assert!(!references(SUBSTRATE, "rowan").is_empty());
}

/// The one `#[cfg]` the substrate writes about dialects, and how many times.
///
/// Every one of them is identical and reads `any(…)` rather than `graphql`: the substrate declining
/// to compile something when **no** dialect is on, never reaching for a particular one. A gate that
/// only forbade dialect *types* would let a `#[cfg(feature = "graphql")]` fork appear here, which
/// is exactly how a generic layer starts having a favourite. The count is pinned so that adding one
/// is a decision rather than a drift.
///
/// Eighteen, in four families, and the last two are why this number moved:
///
/// - **two in `lossless/mod.rs`** — `mod macros` and its `pub(crate) use`. The substrate's macros
///   have no invoker without a dialect assembly, and three uninvoked macros are three
///   `unused_macros` denials.
/// - **five in `lossless/recover.rs`**, all added for smear#168's scan allowance and all the same
///   shape: `SCAN_ALLOWANCE_FACTOR`, `SCAN_ALLOWANCE_FLOOR`, `scan_allowance_exhausted`, and the
///   two `pub(super)` recorders in its test-support telemetry. Their only callers are the
///   dialects' own, the wrappers in each dialect's `recover.rs`, so with no dialect in the crate
///   they are dead and `-Dwarnings` makes `dead_code` an error. `pub` used to hide that — rustc
///   counts a reachable `pub` item as used — and narrowing them to `pub(crate)` is what armed it.
/// - **ten in `lossless/depth.rs`**, nine from smear PR #189's round 5 and one from smear issue
///   #193, and every one of them is the
///   `recover.rs` shape rather than a new one. Seven are the retracted cluster —
///   `drain_unless_terminal`, `RootTurn`, `RootStop`, its `impl`, `root_turn`,
///   `drain_unless_stopped` and `descend` — which went `pub(crate)` when the public generic
///   root-composition capability was withdrawn, and whose only callers are the two dialect
///   assemblies and the driver macro. The remaining two are the `use` blocks those items need:
///   **`unused_imports` fires before `dead_code` does**, so narrowing the items without gating
///   `tokora::{InputRef, Lexer, ParseContext, error::…, input::Descent, span::Spanned}` and
///   `crate::combinator::ErrorOf` alongside them reddens the dialect-less cell on the imports
///   first and never reaches the lint this family is about. The tenth is #193's
///   `report_token_budget`, a **private** helper whose one caller is `drain_unless_stopped` above
///   it — so with no dialect in the crate the caller is gated away and the helper is dead. Same
///   shape, one item along; `FromTokenBudget` beside it is `pub` and takes no gate, exactly as
///   `FromNestingLimit` does not.
///
/// - **two more in `lossless/depth.rs`**, and the pair is what is LEFT of smear issue #193's four
///   rounds rather than what they added. Round 3 split `report_token_budget` in two — the emission,
///   and `token_budget_stop` for the value a frame hands up. Rounds 4 to 6 then moved the emission
///   three times looking for a place a caller could not reach, and round 7 moved it out of this
///   directory altogether: each dialect's door is generated into its own `runner.rs` by
///   `lossless_door!`, and the substrate now has **no** way to emit a budget refusal. What remains
///   gated here is `token_budget_stop`, private with `drain_unless_stopped` as its only caller, and
///   the `DoorOwner` marker the door's coherence pin is an impl of. Both are the `recover.rs` shape
///   above: with no dialect in the crate each is dead and `-D warnings` fails the leg that builds
///   the substrate alone.
///
///   `lossless_context`, `parse_lossless_document`, `report_token_budget` and round 4's
///   `DocumentRoot` were all entries here and are all gone. The count going DOWN is the thing to
///   read: this constant has only ever moved up before.
///
/// - **one in `lossless/runner.rs`**, from al8n/smear#198: `finish_parsed_root`, the panicking
///   companion the fallible `finish_root` gained when a safe public door stopped reporting a
///   refusal it cannot prevent by panicking on it. It is the `recover.rs` shape a fourth time and
///   not a new one — a `pub(crate)` item whose only callers are the two dialect runners, so the
///   `rowan`-alone cell reports `dead_code` and `-D warnings` fails the one leg that builds the
///   substrate without a dialect.
///
/// **Raising this number is the decision, not the bookkeeping.** Nine at once is a large move and
/// it is one narrowing, not nine: the count went from 7 to 16 in a single PR because a whole
/// cluster left the public API together. A future increment of one or two, unaccompanied by a
/// family added above, is the drift this constant exists to catch — which is exactly what the
/// seventeenth was when it arrived, and the eighteenth after it: each reddened this test rather
/// than passing, the increment was
/// read against the classification before the pin moved, and the family above is what records that
/// the added gate is the sanctioned `any(…)` form in a known shape rather than a new fork. The
/// nineteenth and twentieth arrived together and are one item split in two; this test reddened at
/// `left: 20, right: 18` before the pin moved, which is the instrument working. The twenty-first
/// was `lossless_context` going private one round later — a **narrowing** rather than a new item,
/// which is the direction this constant exists to make visible, since a narrowing is exactly what
/// arms `dead_code` on the dialect-less cell.
///
/// And then it went DOWN, from 21 to 19, which had not happened before: round 7 moved the door and
/// its emission out of the substrate entirely and deleted the mint. A drop is as much a decision as
/// a rise — it says an item left this directory, and the family entry above is where a reader
/// finds out whether it went somewhere with a smaller reach or simply stopped being gated.
///
/// Back to 20 in round 8, and the one it gained is worth reading rather than counting:
/// `lossless/runner.rs`'s `finish_parsed_root_with`, the normalising finish. It is gated for the
/// `recover.rs` reason — `pub(crate)` with the two dialect doors as its only callers, so a
/// dialect-less build has it dead — and it is the LAST piece of this issue to arrive in the
/// substrate. It can be here, unlike the door, because it names no dialect: the variant to drop
/// arrives as a predicate and the report to append arrives as a value.
///
/// And **21** when the trunk went red on the merge of #213 — one more, not two, and the arithmetic
/// is the entry. Four CI jobs failed `-Dwarnings` on `dead_code` in cells with a dialect off, over
/// two items this directory had left ungated: `Diagnostic::error_at`, whose one caller is
/// `finish_parsed_root_with`, and `finish_parsed_root`, whose only callers are the two dialects'
/// `finish_root` wrappers. Only the first ADDS an occurrence of the string below.
/// `finish_parsed_root` already carried the sanctioned gate and was counted in the 20; what it
/// gained is a **second, stacked** `#[cfg(feature = "test-support")]`, which this constant does not
/// count and should not — its live set is `test-support AND a dialect`, and an `all(…)` spelling
/// containing `graphql` would be an offender for the cell above, so the conjunction is written as
/// two attributes with each line legal on its own. Exactly one of each: rustc conjoins a repeated
/// attribute silently, and clippy's `duplicated_attributes` does not.
///
/// **And back to 21 after al8n/smear#121, which is the interesting entry in this list.** That
/// issue added two — `refused_non_utf8_source`, a `Parse` a door answered when the source was
/// bytes `rowan` cannot store, and `Parse::from_refusal`, the private constructor it went through
/// — and then deleted both. An external review found that the value they built was
/// **success-shaped**: `syntax()` and `green()` are unconditional, so a formatter reprinting an
/// errorful tree wrote an empty file, and the tree-only verification helpers certified it against
/// `""`. The repair made the refusal unrepresentable — the fallible doors answer
/// `Result<Parse, Refused>` — so the two items have no reason to exist and the count returns to
/// where it was. A number that goes up and comes back down is worth a line, because the next
/// reader would otherwise look for the two gates it names.
///
/// **22 with al8n/smear#217 and #218**: one gate, over a whole module. `lossless/project.rs`'s
/// `walk` is the transcription machinery the GraphQLx projection wrote for al8n/smear#58 — the
/// cursor, its kind-parameterised atoms, the extent fold and the three refusal constructors —
/// hoisted so the GraphQL projection could take the same form rather than a second copy of it. It
/// names no dialect (a dialect's trivia arrives through its `Trivia` impl), everything in it is
/// `pub(crate)`, and its only callers are the two dialect projections: the `recover.rs` shape a
/// fifth time. One gate on the module rather than one per item, which is why a hoist of some
/// thirty items moves this count by one.
///
/// **23 with the module body's recovery**: `lossless/depth.rs`'s `judge_turn`, the verdict
/// `root_turn` records, split out of it so that a block which recovers its own items can ask for
/// the verdict without a root's slot. It is the retracted cluster's shape and belongs to that
/// family: `pub(crate)`, with `root_turn` and two of one dialect's productions, a module's body
/// and a block's expression, as its only callers, so with no dialect in the crate `root_turn` is
/// gated away and it is dead. It names no dialect — the productions that call it are the
/// dialect's — which is why it can be here at all.
///
/// **24 with `JudgedTurn`**: the struct `judge_turn` answers instead of a `(RootTurn, bool)`. It is
/// the same cluster as `judge_turn` and carries the same gate, for the same reason — with no
/// dialect in the crate `root_turn` is gated away, `judge_turn` is gated away with it, and a
/// struct nothing builds would be dead. It names no dialect. It is a struct and not a tuple
/// because a tuple's `RootTurn` element carried `#[must_use]` and a struct does not inherit the
/// attribute from a field, so the struct carries it itself.
///
/// **25 with the look-ahead meter**: `lossless/recover.rs`'s `allowances`, which reads the scan
/// allowance and the look-ahead meter together and is what every allowance read site in both
/// dialects calls, so that no site subtracts readings taken at different moments. It is the
/// `recover.rs` shape a sixth time: `pub(crate)`, with the two dialects' `recover.rs` as its only
/// callers, so with no dialect in the crate it is dead. It names no dialect: the tally it reads is
/// tokora's, and the lexer's tally arrives as a number. `scan_allowance_exhausted` went private
/// behind it and keeps the gate it had, so the count moves by one.
///
/// **26 with `allowances_from`**, `allowances` over its three readings rather than over the tally,
/// so that a test can hand it a `spent` at its sentinel, which no parse reaches and no tally a test
/// can build holds. It is the same family as `allowances`: `pub(crate)`, called by `allowances`
/// and by the GraphQL assembly's own tests, so with no dialect in the crate it is dead. It names no
/// dialect.
const SUBSTRATE_FEATURE_GATE: &str = r#"#[cfg(any(feature = "graphql", feature = "graphqlx"))]"#;
/// How many times [`SUBSTRATE_FEATURE_GATE`] occurs.
const SUBSTRATE_FEATURE_GATES: usize = 26;

#[test]
fn every_dialect_word_in_the_substrate_is_prose_or_the_one_feature_gate() {
  // `the_substrate_names_no_dialect` forbids the dialect *types*. The substrate does still write
  // the words `graphql` and `GraphQLx` — in prose that explains the rule, in a macro's doc example,
  // and in a feature gate — and a rule that forbade the words outright would be a rule the code
  // cannot follow. So each occurrence is classified instead, and anything that is neither a comment
  // nor that one feature gate is a dialect entering the substrate as code.
  let mut gates = 0usize;
  let mut prose = 0usize;
  let mut offenders = Vec::new();
  for (path, text) in rust_files(SUBSTRATE) {
    for (n, line) in text.lines().enumerate() {
      if !line.to_ascii_lowercase().contains("graphql") {
        continue;
      }
      let trimmed = line.trim();
      if trimmed.starts_with("//") {
        prose += 1;
      } else if trimmed == SUBSTRATE_FEATURE_GATE {
        gates += 1;
      } else {
        offenders.push(format!("{path}:{}: {trimmed}", n + 1));
      }
    }
  }
  assert!(
    offenders.is_empty(),
    "the substrate names a dialect somewhere that is neither prose nor its one feature gate:{}",
    listed(offenders)
  );
  assert_eq!(
    gates, SUBSTRATE_FEATURE_GATES,
    "the substrate's dialect-facing cfg count moved; every one of them must read `any(…)`"
  );
  // The control. With no prose the classification above would be satisfied by a substrate that
  // never says the word, which is not the thing being measured.
  assert!(
    prose > 0,
    "no comment in the substrate mentions a dialect, so the classification is about nothing"
  );
}

// ---------------------------------------------------------------------------------------------
// the scan itself
// ---------------------------------------------------------------------------------------------

#[test]
fn the_scanned_directories_are_real() {
  // The failure this closes: `references()` returning 0 for a path that does not exist would make
  // every assertion above pass over nothing at all.
  for (dir, floor) in [(SUBSTRATE, 5), (GRAPHQL, 15), (GRAPHQLX, 20)] {
    let files = rust_files(dir);
    assert!(
      files.len() >= floor,
      "{dir} holds only {} .rs files, fewer than the {floor} this gate was written against — \
       either the layer moved or the scan is looking in the wrong place",
      files.len()
    );
    assert!(
      files.iter().any(|(_, text)| !text.trim().is_empty()),
      "{dir} holds only empty files"
    );
  }

  // And the panic is real, not a comment. Without this the guard inside `rust_files` is itself
  // untested, and an untested guard is the one that turns out to have been `if false`.
  let hook = std::panic::take_hook();
  std::panic::set_hook(Box::new(|_| {}));
  let missing =
    std::panic::catch_unwind(|| rust_files("../smear-parser/src/lossless_that_does_not_exist"));
  std::panic::set_hook(hook);
  assert!(
    missing.is_err(),
    "scanning a directory that does not exist answered instead of panicking, so a mistyped path \
     in this file would read as perfect isolation"
  );
}
