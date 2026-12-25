//! The recovery primitives, generic over the dialect: report an error, make progress, let the
//! sink attribute what was skipped.
//!
//! # What is here and what stayed behind, and why the line is where it is
//!
//! Task 0's classifier put a dialect's `recover.rs` at 266 shared / 8 hooked / 247 forked, and
//! named the forked mass as **tables, not logic** — the head-set constants, the sync predicate,
//! the definition-start predicate, the delimiter classifier. Task 6b measured each remaining
//! function against a stated threshold (a function lifts if it needs **≤ 2** `fn`-pointer
//! parameters) and all eight cleared it, so the *logic* is here and the *tables* are in each
//! dialect's own `recover.rs`, which passes them in.
//!
//! The `'static` blocker Task 0b found does not reach this module, and the distinction is exact:
//! `UnexpectedToken::expected_one_of` demands a `&'static [Kind]` and such a slice cannot be
//! **built** in generic code. [`report_unexpected`] does not build one — it **receives** one, and
//! receiving a `&'static [<L::Token as Token<'inp>>::Kind]` is ordinary.
//!
//! # Built on tokora's sync family, not on hand-rolled skip loops
//!
//! The members behave differently and the differences decide which one each helper uses:
//!
//! - `sync_balanced(classifier, pred)` — **two** args: `classifier` names which kinds open and
//!   close pairs (`Balance`), `pred` is the depth-0 sync predicate. On a **successful** sync that
//!   skipped ≥1 token it reports the region once through `emit_skipped_region`, and the sink wraps
//!   those tokens in the profile's `error_kind` **automatically** — no explicit `node` call.
//!   [`unexpected`] runs it inside an attempt and declines it where what it committed holds a `}`
//!   the scan did not open, then scans again with one stop more: see its docs.
//! - `sync_balanced` **makes no progress in two cases**, and both are reachable here. A no-match
//!   run to end of input "commits nothing and returns `Ok(None)`, leaving no trace"; and a
//!   *successful* sync whose predicate matches the very first token returns
//!   `Some(Hole { skipped: 0 })` — the sync point was already at hand — consuming nothing and
//!   emitting nothing. See [`unexpected`] for why that pair is a termination hazard rather than a
//!   curiosity.
//!
//! # Every helper called from inside a loop must consume at least one token
//!
//! A helper that returns `Ok` without consuming turns its caller's `while` into an infinite loop.
//! [`unexpected`] is in that class and guarantees progress explicitly; [`unclosed`] and
//! [`report_unexpected`] are not, because their call sites `return` out of the loop rather than
//! falling through it. The distinction is not "does it consume" but "does the call site
//! continue".
//!
//! # `sync_balanced` needs no `L::State: Clone` clause here
//!
//! It is stated on tokora's own impl block (`input/input_ref/sync_balanced.rs:153-157`), which
//! makes writing it again look obligatory. It is not: `Lexer::State: State` and
//! `trait State: Debug + Clone`, so `L: Lexer<'inp>` implies it. Task 6's mutation proof measured
//! that — the clause deletes green — so it is absent rather than carried.
//!
//! **Do not write `node(error_kind, |_| Ok(()))`.** It is a no-op: an empty, zero-width `Error`
//! node that consumes nothing, which is the rule above violated in the one place it looks like
//! recovery.
//!
//! # The scan allowance — smear issue #168
//!
//! `sync_balanced`'s no-match exit **rewinds the whole scan**: the position, the lexer state, the
//! dedup watermark and every emission come back off, and the drained cache prefix comes back too,
//! "at the cost of re-lexing those tokens on the next read". Each of the three helpers here that
//! scans then advances by exactly one token and the enclosing loop asks again. A tail containing
//! no restart point is therefore walked once per token in it — **Θ(n²)**, measured at ×4.0 per
//! doubling on twelve shapes across both dialects and all six document roots, 24.6 s for 72 KB.
//!
//! A *matching* scan has none of that shape: it commits, so what it crossed is never re-crossed
//! and the cost is amortised. The defect is exactly the no-match branch repeating, and it repeats
//! in **each** of the three — [`unexpected`] over a tail of punctuation the wide `is_sync_point`
//! set does not name, [`resync_to`] over a tail whose definition heads all sit at depth ≥ 1, where
//! the scan never consults its predicate, and [`resync_to_closing`] over a module's body whose item
//! heads all sit inside a brace the scan has crossed. `[ type ] ` repeated is the second one alone;
//! `( type ) ` is the first two at once; a body of `{ type } ` repeated is the third.
//!
//! ## What is bounded, and why it is not the scan
//!
//! Not the scan, because no constant bounds one: a legitimate resync crosses **20 005 tokens in a
//! single committed hole** on a 28 KB document, and that number grows with the input. Capping a
//! scan shreds that recovery into one `Error` node per token, which is smear issue #169's
//! diagnostic amplification returning. (Capping in *bytes* fails for pql#39's reason as well — one
//! GraphQL block string is a single token spanning the whole document.)
//!
//! What is bounded is **total wasted lexing**, because only the failing scans accumulate. The
//! guard is a rate limiter on the parse's own amplification:
//!
//! ```text
//! spent - look_ahead_spent > SCAN_ALLOWANCE_FACTOR * committed + SCAN_ALLOWANCE_FLOOR
//!   ⇒   do not scan
//! ```
//!
//! and a refused scan takes the `None` arm each helper already has — one token into an `Error`
//! node — so nothing new reaches the tree, the diagnostics or the caller. `look_ahead_spent` is the
//! share of `spent` a header's look-aheads lexed and gave back, which Exception 1 below leaves out
//! of the guard and gives a meter of its own.
//!
//! ## Where the two numbers come from, and why they are the same unit
//!
//! `spent` is [`TokenBudgetTally::spent`](tokora::input::TokenBudgetTally::spent): items the lexer
//! produced for this input, charged at tokora's single lexing chokepoint. It is the one counter in
//! that crate's cell taxonomy a rollback does not touch (`input/lineage.rs`'s table: *"a budget a
//! rollback refunds is not a budget"*), which is what makes it the only reading here that
//! `sync_balanced`'s own internal rewind cannot refund. It is charged even when no ceiling is
//! configured, so reading it costs nothing and configures nothing.
//! [`TokenBudgetTally::look_ahead_spent`](tokora::input::TokenBudgetTally::look_ahead_spent) rides
//! in the same cell and is durable for the same reasons, so a look-ahead's exclusion survives every
//! rewind after it, as its charge does.
//!
//! `committed` is the lexer state's own token tally, which each dialect passes in. It counts the
//! same events `spent` counts and is incremented at the same moment — but it lives in `L::State`,
//! which `sync_balanced` clones into its `ThroughEntry` and **restores** on the no-match exit. So
//! the two readings are a matched pair by construction: `spent` is every item this parse ever
//! lexed, `committed` is the subset that survived, and their ratio *is* the amplification factor.
//! A parse that never re-lexes has `spent == committed` exactly.
//!
//! **Both sides must be in events, and getting that wrong is not a conservative error.** The
//! guard's first form divided produce-events by *committed bytes*, on the reasoning that an
//! item-denominated numerator against a byte denominator only ever makes the guard more generous —
//! the safe direction. Generous without a bound is not a direction. Bytes-per-event is chosen by
//! the document: a GraphQL comment runs to end of line, so one event can carry as many bytes as
//! the attacker likes. Alternating a one-byte junk atom with an `L`-byte comment lets committed
//! bytes grow ~`L` per trip while `spent` grows ~1, so the allowance outran the meter by a factor
//! of `L` and the guard stayed open — measured at 1 024 bytes of padding, `spent/bytes` read
//! **3.90** against a factor of 8 (never refusing) while `spent/committed` read **1 002**. The
//! shape ran 64 MB in 106 s with **zero** refusals, growing ×7.1 in time for every ×4 in bytes.
//! `tests/resync_allowance.rs` carries that axis now; a census of one-byte atoms cannot see it.
//!
//! ## What the factor is a margin over, stated exactly
//!
//! `spent == committed` holds for a parse in which **every produced item both survives and
//! increments the tally**. That is narrower than "an honest parse", and the wording here has been
//! wrong twice already — first as `spent <= source bytes`, then as an unqualified identity — so
//! the exceptions are named rather than left to be discovered a third time. One of the two has
//! since been closed, and it is still written out below, because the arithmetic underneath it is
//! what the gates here are calibrated on.
//!
//! **Exception 1 — re-lexing.** An item lexed twice is charged twice to `spent` and once to the
//! tally, because the tally lives in `L::State` and comes back with the rewind. In this tree the
//! sources are enumerable. smear calls one cache-clearing door, `InputRef::state_mut`, and only
//! from a dialect's `const { … }` block production, at most twice for a block: once to enter the
//! block's mode, right after its `{` with nothing cached, and once to leave it, right after its `}`
//! with nothing cached, or at the end of input. A terminal error writes nothing. The block's own
//! expression catches every error its operand raises that the parse may survive, so under the
//! emitter every door installs, which records a report and goes on, no such error leaves a block,
//! and `spent == committed` holds for a parse in which a block fails too. Only an emitter that
//! refuses a report sends an error out of a block, and the leave in that step's place, with at most
//! one token staged, costs the allowance at most one item. `set_state`, `restore` and `rollback_*`
//! appear nowhere, and the lexer crate's own `state_mut` calls are a lexer touching its own bracket
//! counter. The lossless tree's only speculation is four single-token probes, the attempt
//! [`unexpected`] runs its skip in, and two look-aheads behind a report: the one a list on a
//! definition's header makes at a head no valid list holds, and the one a directive definition
//! makes at a location spelled like a definition's keyword, which reads the head and the header of
//! the definition that keyword begins by that production's steps, and the token behind the name as
//! main would read it. The remainder is the failed scan this guard exists to bound. That attempt is
//! declined only where what the skip committed holds a `}` the skip did not open, and a declined
//! one is a failed scan in all but name: it gives back what the skip crossed, to be lexed again,
//! and the guard charges it as one. This exception is the mechanism, not a leak in it.
//!
//! The look-aheads are not charged to the guard. Each runs through tokora's
//! `InputRef::look_ahead`, which takes back everything the look-ahead did, puts back the tokens
//! the cache held when it began, so that the read after it lexes none of them again, and counts
//! what it lexed in `TokenBudgetTally::look_ahead_spent`. The guard reads `spent`
//! less that count, so a look-ahead leaves the guard where it found it, and a look-ahead that finds
//! nothing costs the recovery behind it nothing. A second comparison of the guard's shape, the
//! look-ahead meter, bounds the look-aheads instead: one is made only where the guard is open and
//! what the look-aheads have lexed is within `FACTOR * committed + floor` too. `allowances` reads
//! both. Each look-ahead takes at most its dialect's `LOOK_AHEAD_CAP` tokens, trivia among
//! them, and the one it stops at, and runs only at a head or a location the parse has just
//! reported, once at each; the runs of lexer errors it crosses, which tokora lexes whole inside
//! one read and the cap cannot count, the meter counts. The durable produce-event budget sees all
//! of it, as the real cost it is.
//!
//! The one leak is in the peek windows a header's list opens: they read no further than the cache
//! retains, but a window that meets the end of input across a run of lexer errors leaves the run
//! behind the newest token tokora retains, and the parse lexes the run a second time, charged twice
//! to `spent`, once a parse. Without a durable ceiling only the test-support counters see it; under
//! a produce-event ceiling within the run's length of what the parse needs, the budget's refusal is
//! lent in front of the report the parse would make at the end of input. It is a known exception,
//! which al8n/tokora#380 tracks: the run is the document's tail and its first lexer error is the
//! first error on both readings, so no definition is lost, and only the reports behind that error
//! can differ.
//!
//! **Exception 2 — lexer errors. Closed, and named here because the arithmetic it drove is still
//! quoted below.** tokora charges `spent` for *every* item the lexer hands back, errors included
//! ("a lexer error is charged. This is the shape the budget exists for"). smear's tally did not:
//! `smear-lexer`'s `tt_hook_and_then` and `tt_hook_and_then_into_errors` incremented through
//! `Result::inspect`, which runs on `Ok` alone, and the rules routed through them include several
//! that **never** succeed — `.` and `..` (unterminated spread), GraphQL's `-` and `+` (unexpected
//! character) — plus every malformed number and unterminated string. So an unbroken error run moved
//! the numerator and not the denominator, and the ratio inflated without bound: **514** over a
//! document of one `!` per 256 unspaced `-`.
//!
//! Both hooks charge when the rule is **attempted** now, which is smear issue #183. The repair was
//! owed on its own terms rather than to this guard — the same asymmetry meant
//! `LosslessLimits::max_tokens` bounded *nothing* over malformed input, truncating 4 000 `!` at 2
//! diagnostics under a budget of 100 while letting 4 000 `-` through at 4 001 — and closing it
//! makes every lossless lexeme charge exactly once, so `spent` and the tally count the same events
//! again. The measured signature: GraphQL's `-` read `spent = 80 001` against `committed = 60 000`
//! and now reads `committed + 1`, and GraphQLx's `-.5` read 20 040 against 39.
//! `an_error_run_no_longer_burns_the_scan_allowance` is the pin, and it runs the atoms that used to
//! burn precisely so that their absence is what gets measured.
//!
//! What that repair did **not** give `max_tokens` is a durable work bound, and the documentation
//! that landed beside it claimed one — "lexemes the scanner attempted", of a tally `committed`
//! above is the other name for, living exactly where a rewind can reach it. The bound on the
//! durable side is this guard, stated in that knob's own terms two sections down.
//!
//! That leaves one exception rather than two, so the identity above is exact for any parse that
//! never re-lexes.
//!
//! ## What error density used to cost, kept because `m` outlives it
//!
//! It was never much, because a run of error lexemes does not become tokens the parser recovers
//! from — the scanner emits a diagnostic per bad lexeme and keeps looking — so a document dense in
//! them reaches **no recovery call at all**: `- + 00 1.` repeated 4 000 times each measure
//! `spent = 0`, `committed = 0`, `refusals = 0`. The reachable cost needed a third thing: an error
//! run of `k` lexemes, long enough to blow the allowance, followed by a junk run whose scan would
//! have **succeeded**.
//!
//! Below `SCAN_ALLOWANCE_FLOOR` nothing happened at all. Above it the guard refused until the
//! denominator caught up, and the rate it caught up at was **not a constant** — it was set by how
//! many items the junk commits per refusal. Refusals continued while `k + c > FACTOR * c + floor`,
//! so they stopped at `c = (k - floor) / (FACTOR - 1)` committed items; a junk run committing `m`
//! items per refusal therefore took
//!
//! ```text
//! refusals ≈ (k - SCAN_ALLOWANCE_FLOOR) / ((SCAN_ALLOWANCE_FACTOR - 1) * m)
//! ```
//!
//! | junk | `m` | `k` = 20 000 | 33 000 | 80 000 |
//! |---|---|---|---|---|
//! | `! ` (bang + space) | 2 | 1 137 | 2 065 | 5 422 |
//! | `!` (dense) | 1 | 2 273 | 4 130 | 10 844 |
//! | formula | | 2 272 / 1 136 | 4 129 / 2 064 | 10 843 / 5 421 |
//!
//! Every cell of it reads **1** now, and the formula is what the gate prints beside that 1: the
//! number a reintroduced success-only charge would restore.
//!
//! **`m` is why the first version of this note was wrong**, and it outlives exception 2 because it
//! is a property of the junk rather than of the lexer. It read `(k - floor) / 16`, which is
//! `m = 2` — a property of the `! ` witness it was measured on, not of the guard. A dense `!!!!`
//! suffix commits one item per refusal instead of two and doubles the count, and the pin written
//! beside it (`beyond <= k / 8`) held for `! ` at every size and **broke for the dense shape at
//! k = 33 000**, exactly where `k/7 - 585 > k/8` predicts.
//!
//! **`m` cannot be zero, which is what makes this self-clearing at all**, and that part the repair
//! did not touch. [`unexpected`]'s no-progress fallback consumes exactly one token through
//! `try_expect`, and a consumed token is by definition one the lexer produced *and* the tally
//! counted — error lexemes never reach the parser, because the scanner absorbs them into
//! diagnostics on the way past. So every refusal moves the denominator by at least one. Measured
//! over every single-token junk alphabet in both dialects, per refusal rather than averaged over
//! the run: the smallest gap between two consecutive refusals is **1** for dense junk and 2 for
//! spaced, and zero never occurs. `every_refusal_commits_at_least_one_item` runs both dialects.
//!
//! **That is a floor on `m`, not a promise that the guard re-closes.** Re-closing needs the local
//! commit rate to outpace the local spend rate, so junk whose scans keep failing holds the guard
//! shut for as long as that regime lasts — it re-opens when the regime ends, not after a bounded
//! number of refusals. What `m >= 1` buys is that the denominator is never *frozen*, which is what
//! keeps the count proportional to the waste rather than unbounded.
//!
//! ## The bound is on the whole parse, and it does not depend on the shape
//!
//! Everything above prices one *episode*. The bound that matters is the total, and it falls out of
//! the denominator rather than out of any shape: the guard permits scanning only while
//! `spent - look_ahead_spent <= FACTOR * committed + floor`, the look-ahead meter permits a
//! look-ahead only while `look_ahead_spent <= FACTOR * committed + floor` as well, and `committed`
//! can never exceed `T`, the number of items the document actually contains. So the total lexing a
//! parse can be made to do is `2 * (FACTOR * T + floor)`, which is `16 * T + 8192`, plus the calls
//! in flight when each closes: one recovery call, which scans once, or in [`unexpected`] at most
//! twice, the second no longer than the first, and one look-ahead, its cap's tokens and the runs
//! of lexer errors it crosses — **linear in the document, whatever order the shape puts its
//! progress, its scans and its look-aheads in**. A document that makes no look-ahead has
//! `look_ahead_spent == 0`, and its total is `FACTOR * T + floor` and the one call in flight. The
//! re-lexing neither comparison meters, the single-token probes and the peek windows a header's
//! list opens, comes on top of both.
//!
//! `16 * T + 8192` leaves out the work in flight, and that work is bounded by the document rather
//! than by a constant. The calls in flight are admitted while the comparisons are open and cost
//! what they cross: a scan, the tail it crosses, and a look-ahead, the runs of lexer errors it
//! crosses as well as its tokens. A look-ahead's cap counts the tokens the parser is handed, and a
//! run of lexer errors hands it none, so one admitted look-ahead can cross a run as long as the
//! input.
//!
//! On a 32-bit target `spent` saturates at `u32::MAX` produce-events, which this total reaches at
//! a document of about 226 million items, where it reached it at about 429 million while the
//! look-aheads were charged to the guard. Past that `spent` stops counting, and a count that has
//! stopped cannot tell what a scan or a look-ahead costs, so the guard closes there for good, and
//! the meter with it: `scan_allowance_exhausted` answers the sentinel before it compares
//! anything.
//!
//! `T` is where a configured `LosslessLimits::max_tokens` enters, and it is the only way that knob
//! reaches the durable count at all: the tally stops the lex one lexeme past its ceiling, so
//! `committed <= min(T, max_tokens + 1)` and the total becomes `2 * (FACTOR * max_tokens + floor)`,
//! or `FACTOR * max_tokens + floor` on a document that makes no look-ahead. **That is the number a
//! caller sizing a defence needs, and it is sixteen times the one they configured, or eight
//! without look-aheads.** Measured on a document that makes none: `[ type ] ` repeated 2 000 times
//! is 12 000 lexical items, and
//! `with_max_tokens(12_000)` — a ceiling equal to the whole document, so it never trips — records
//! **99 963** produce-events against `FACTOR * 12 000 + floor = 100 096`. The ratio is
//! `FACTOR + floor / T` rather than anything about the document.
//!
//! `max_tokens_does_not_bound_the_work_the_scan_allowance_does` is the pin, and `smear-lexer`'s
//! `LosslessLimits::max_tokens` carries the same statement at the door a caller actually reads.
//! What that gate runs is two shapes at two sizes in each dialect, and its four readings —
//! 8.330 / 8.164 for `[ type ] ` at 12 000 and 24 000 items, 8.337 / 8.169 for `! ` at the same
//! two — are the only ones anything here reproduces. Wider than the gate, taken by hand:
//! 8.330 / 8.334 / 8.337 over the four census shapes at 12 000 items in both dialects, and
//! 9.320 / 8.655 / 8.330 / 8.164 / 8.082 over `[ type ] ` at
//! 3 000 / 6 000 / 12 000 / 24 000 / 48 000 as the floor amortises. Those are a campaign
//! measurement rather than a witness, and they are labelled so rather than dropped because a
//! reader re-deriving the bound wants them.
//!
//! That is worth stating because the self-clearing property reads as a liability from the other
//! side: a shape that alternates cheap commits with expensive failed scans re-opens the guard on
//! purpose. It cannot win, because refilling the allowance costs exactly the committed items that
//! bound it — a *successful* scan commits everything it crossed, so it adds equally to both sides
//! and buys back only `FACTOR` times its own cost, out of a total that is already capped at `T`.
//! `the_guard_cannot_be_refilled_into_superlinearity` asserts that, and it asserts it by
//! **doubling** rather than by reading `spent / committed`. That ratio is not a work bound and must
//! not be pinned as one: when this was written it climbed 73 → 93 → 109 → 118 across four doublings
//! of an error-dense construction *while `spent` doubled at ×1.99, ×1.99, ×2.00* — perfectly linear
//! work, a metric that grew 1.6× over the same range, so a threshold on it would have failed with
//! no defect present.
//!
//! Closing exception 2 removed that particular drift — the same four doublings read **8.0, 8.0,
//! 8.0, 8.0** now, because the numerator no longer counts events the denominator misses — and the
//! gate stays on the numerator anyway. A ratio sitting at `FACTOR` is a restatement of the guard's
//! own comparison rather than an independent reading of the work, and any threshold on it carries
//! a constant belonging to the shapes it was read on. Doubling the construction and watching
//! `spent` carries neither.
//!
//! **What that gate cannot see, stated here so it is not rediscovered.** One doubling at one
//! size is blind to superlinearity milder than about `n^1.38` — the gap between the 2.6
//! threshold and the 2.0 a linear shape reads — and blind to a defect whose onset lies past the
//! sizes it runs. Neither is a hole in the bound, because the bound is structural
//! (`spent - look_ahead_spent <= FACTOR * committed + floor`, the same for `look_ahead_spent`, and
//! `committed <= T`) and the gate is a tripwire on it rather than its proof. Covering the milder
//! band means a third size, not a tighter threshold.
//!
//! Its five constructions are also not five witnesses of the same thing: **two run at zero
//! refusals at both sizes**, so they pin alternation with *successful* scans and say nothing
//! about refill. Three carry the refill property. Counting the cases overcounts the evidence by
//! two.
//!
//! ## What the guard costs when it fires
//!
//! On every shape measured, nothing: the tree, the diagnostics and the text are byte-identical,
//! because those documents already take the `None` arm at every call and refusing a scan that was
//! going to fail is a no-op on the output. It is **not** identity-preserving in general, and
//! `tests/resync_allowance.rs` pins the one falsifier — a resync-quadratic prefix that burns the
//! allowance, followed by a junk run whose only sync point is an `Int` (a sync point that is not a
//! definition start, so it cannot rescue the earlier resyncs). There the recovery granularity
//! changes, in the direction this module already prices as the cheap one: *stopping early costs at
//! most one extra `Error` node; stopping late costs a subtree.*
//!
//! The falsifier is one measured instance; the **bound** over all inputs is structural and does
//! not need one. A refusal replaces one committed hole with the fallback's single `Error` node, so
//! it trades the hole's skipped-region note for whatever the fallback emits, and the bound is
//! **two-sided**: `|Δ diagnostics| <= refusals`.
//!
//! **It is not one-sided, and the pinned falsifier is misleading about which way it goes.** That
//! document nets `+123` because its junk run is long: one refused scan becomes many one-token
//! `Error` nodes, each with its own report. Chop the same junk fine — `"[ type ] "×k` then
//! `"! 1 "×n`, where every junk run is a single token ending at an `Int` sync point — and each unit
//! goes from 3 diagnostics to 2, because the skipped-region note is suppressed and there is no
//! second token for a replacement report to attach to. Measured **−242 / −543 / −843** at
//! `k = n = 2 000 / 4 000 / 6 000` against a derived oracle (`2k + 3n`) that is exact on every
//! refusal-free size. So the guard can report *fewer* diagnostics than the unfused parser, and the
//! census that bounded it in one direction had no row of this shape — the same blindness the
//! numbers above were corrected for, inside the gate written to bound the previous instance.
//!
//! What survives: `|Δ| <= refusals`; **every consumed token still carries its own report**, so
//! nothing reaches the tree undiagnosed; refusals are zero on every document that does not blow the
//! allowance, so an honest corpus is byte-identical rather than merely similar; and the lossless
//! text is invariant in every case, because the fallback commits the token it consumes exactly as
//! the scan would have.
//!
//! Emitting a note from the fallback to make the count monotone would be the wrong repair — it
//! would make a refusal observable on documents the guard never refuses on, which is precisely the
//! unguarded equivalence `the_guard_did_not_change_the_answer` exists to hold.

use core::cell::Cell;

use tokora::{
  InputRef, Lexer, ParseContext, SimpleSpan, Token,
  emitter::{CstEmitter, FromUnclosed},
  error::{Unclosed, UnexpectedEot, UnexpectedToken},
  input::Balance,
  lexer::FromLogos,
  span::Spanned,
  utils::DowncastRef,
};

use crate::combinator::old::ErrorOf;

/// The span of the single-byte delimiter an `expect` has just committed, given the input's
/// committed extent.
///
/// `expect` reports only whether it matched, so the opener's own span has to be recovered from
/// the input: its end is the delimiter's end, and every delimiter either suite opens (`[`, `{`,
/// `(`, and GraphQLx's `<`) is exactly one byte. That span is what an unclosed-delimiter
/// diagnostic points at — the opener that was never closed, not the end of input where the
/// absence was noticed.
#[inline]
pub fn opener_span(end: usize) -> SimpleSpan {
  SimpleSpan::new(end.saturating_sub(1), end)
}

/// [`kind_of`](crate::lossless::trivia::kind_of)'s twin for the spelling: `DowncastRef`, reached
/// without letting method resolution pick the wrong `Self`.
///
/// `sync_balanced` hands its predicate a `Spanned<&Token, &Span>`, so the same `&&Token` receiver
/// that costs `kind_of` its own helper applies here. The projection is owned and `Copy`, so
/// nothing borrowed escapes.
///
/// The projection is a type parameter for the reason
/// [`peek_as`](crate::lossless::trivia::peek_as) records: a dialect's contextual-keyword enum is
/// a concrete dialect type and this module may not name one.
#[inline]
pub fn keyword_of<Kw, T: DowncastRef<Kw>>(token: &T) -> Option<Kw> {
  token.downcast_ref()
}

/// A balanced pair ran to end of input before its closer arrived.
///
/// `err` carries the **opener's** span, which is where the diagnostic points — the closer that
/// never came has no position of its own. It is built by the caller rather than here because the
/// delimiter marker (`UnclosedBracket`, `UnclosedBrace`, `UnclosedParen`, …) is the one part of
/// this that differs per pair, and `from_unclosed` is generic over exactly that marker. One
/// function therefore covers every pair a dialect opens, including one this crate has never seen.
///
/// **This helper opens no node and consumes nothing, and that is correct rather than a
/// shortcoming.** Its callers reach it when the atom set reported end of input, so there is no
/// token left to skip, nothing to attribute to an `Error` node, and nothing for `sync_balanced`
/// to settle: at end of input it would commit nothing, wrap nothing and emit no hole diagnostic.
/// Calling it here would be dead code that *reads* as the mechanism.
///
/// **Loop safety does not depend on consuming here.** Every caller's `while` is guarded by an
/// end-of-input test and this helper's result is `return`ed out of that loop rather than
/// continuing it, so there is no iteration to starve. The missing closer's absence is recorded in
/// the diagnostic; the source bytes are already accounted for by the tokens committed before end
/// of input.
pub fn unclosed<'inp, L, Ctx, Lang, Delimiter>(
  inp: &mut InputRef<'inp, '_, L, Ctx, Lang>,
  err: Unclosed<Delimiter, SimpleSpan, Lang>,
) -> Result<(), ErrorOf<'inp, L, Ctx, Lang>>
where
  Lang: ?Sized,
  L: Lexer<'inp, Span = SimpleSpan, Offset = usize>,
  L::Token: FromLogos<'inp>,
  Ctx: ParseContext<'inp, L, Lang>,
  ErrorOf<'inp, L, Ctx, Lang>: FromUnclosed<'inp, L, Lang>,
{
  let open = err.span();
  let err = <ErrorOf<'inp, L, Ctx, Lang> as FromUnclosed<'inp, L, Lang>>::from_unclosed(err);
  inp.emit_error(Spanned::new(open, err))?;
  Ok(())
}

/// Nothing that could start one of `expected` is here. **Report, and consume nothing.**
///
/// # When to reach for this rather than [`unexpected`]
///
/// Whenever the offending token is worth more to the *next* production than it would be inside an
/// `Error` node. Five shapes are in that class, and each one is a bug if it consumes:
///
/// - **A required keyword is absent**, as with a type condition's `on`. The name that *is* there
///   is still the condition's type, so eating it would trade one diagnostic for a lost subtree.
/// - **A delimited shape is empty** where the grammar says `+` — `{}`, `()`. The report points at
///   the closer, which the enclosing loop is about to eat as its own.
/// - **A prefix has no tail**, as with a `...` at the end of a selection set. The `}` after it
///   belongs to the enclosing set; [`unexpected`] would swallow it (a closer *is* a sync point)
///   and the set would then run to end of input looking for a closer it had already consumed.
/// - **A required component is absent in front of a closer**, as with the type after a field's
///   `:` or the value after an argument's. The closer is the enclosing block's, for the reason
///   the shape above gives.
/// - **A list's own closer is absent in front of a `}` of a block around the list.** The brace is
///   that block's: the list reports its closer as missing and stops, where taking the brace as
///   junk would hand the list everything after the block.
///
/// **Consuming nothing makes this unsafe inside a loop that continues.** Every caller must either
/// `return` afterwards or have already made progress on its own — the same distinction
/// [`unclosed`] documents, and the reason [`unexpected`] exists at all.
pub fn report_unexpected<'inp, L, Ctx, Lang>(
  inp: &mut InputRef<'inp, '_, L, Ctx, Lang>,
  expected: &'static [<L::Token as Token<'inp>>::Kind],
) -> Result<(), ErrorOf<'inp, L, Ctx, Lang>>
where
  Lang: ?Sized,
  L: Lexer<'inp, Span = SimpleSpan, Offset = usize>,
  L::Token: FromLogos<'inp> + Clone,
  Ctx: ParseContext<'inp, L, Lang>,
  ErrorOf<'inp, L, Ctx, Lang>: From<UnexpectedEot<usize, Lang>>
    + From<UnexpectedToken<'inp, L::Token, <L::Token as Token<'inp>>::Kind, SimpleSpan, Lang>>,
{
  // `Clone::clone(t.data)`, not `t.data.clone()`: `Spanned<&Token, &Span>`'s `data` field is
  // already a reference, so the method form resolves to `<&Token as Clone>::clone` and hands back
  // another borrow — which then infers `UnexpectedToken`'s `T` as `&Token` and fails the `From`
  // bound a long way from here.
  match inp.peek_head_map(|t| Spanned::new(*t.span, Clone::clone(t.data)))? {
    Some(found) => {
      let span = found.span;
      let err =
        UnexpectedToken::<_, _, _, Lang>::expected_one_of(span, expected).with_found(found.data);
      inp.emit_error(Spanned::new(span, err.into()))?;
    }
    None => {
      let end = inp.span().end();
      let span = SimpleSpan::new(end, end);
      let err = UnexpectedEot::<usize, Lang>::eot_of(end);
      inp.emit_error(Spanned::new(span, err.into()))?;
    }
  }
  Ok(())
}

/// Nothing that could start one of `expected` is here, and there is still input.
///
/// Reports once through [`report_unexpected`], then makes progress through [`skip_unexpected`] — in
/// that order, because the diagnostic names the token that is about to be skipped. The two halves
/// are functions of their own for a caller that reads ahead between them: see
/// [`skip_unexpected`].
///
/// # Why this cannot be `sync_balanced` alone
///
/// The obvious implementation is a bare `inp.sync_balanced(…)`, on the reasoning that a balanced
/// skip both makes progress and reports itself. It does neither reliably, and the two gaps are
/// exactly the inputs a recovery path meets:
///
/// - **A stray closer is itself a sync point.** At depth zero `pred` is consulted *first*, so over
///   `[1 ) 2]` the scan matches the `)` the caller is standing on, returns
///   `Some(Hole { skipped: 0 })` and consumes nothing. The caller's `while` then re-reads that
///   same `)` — forever.
/// - **Garbage running to end of input never matches.** Over `[1 ! ! !` there is no sync point, so
///   the scan rewinds wholesale and returns `Ok(None)`. Same spin.
///
/// So the skip is *attempted first* — it is the good outcome: one hole diagnostic for a whole
/// garbage run, nesting-aware, wrapped by the sink itself — and a fallback consumes exactly one
/// token into an `Error` node when the skip made no progress. Progress is then unconditional
/// whenever input remains, which is the enclosing loop's whole safety argument.
///
/// The fallback node is opened **only once the token is in hand**, by hand rather than through the
/// `node` combinator, so a caller that reaches this at genuine end of input gets no node at all
/// rather than an empty zero-width `Error` one.
///
/// # What the skip keeps
///
/// The skip is the one this helper always ran: one depth over every pair of `delimiters`, blind to
/// which closer answers which opener (an opener adds one, a closer takes one away and never below
/// zero), stopping at a token where the depth is zero and `is_sync_point` says so. A `}` it takes
/// while none of the braces it has taken is open closes a brace it did not open. What this helper
/// keeps, against the skip's own answer:
///
/// - where the skip found no restart point, or found one at the head: the same answer, one token
///   taken by the fallback, whether or not the skip stepped over such a `}`;
/// - where it found one and its hole holds no such `}`: the same hole;
/// - where it found one and its hole holds such a `}`: the prefix of that hole in front of the
///   first of them, which is never empty, unless the produce-event budget below runs out first;
/// - where a limit or an error stopped it: what it committed, a prefix of the text from its first
///   token, if that holds no such `}`; if it holds one, the prefix in front of the first of them,
///   unless the produce-event budget below runs out first, and the parse meets the same stop again
///   where it next reads that far.
///
/// tokora's produce-event budget is the one no rollback refunds, and the second scan below lexes
/// again what the skip lexed, so under that budget the same text is paid for twice. Where the
/// budget runs out before the second scan ends, this helper keeps what the second scan had
/// committed, a part of the prefix or nothing, never such a `}`, and the parse ends at the budget,
/// as it does wherever that budget runs out. The budget's default is none, so only a caller who
/// sets it meets this. It is the price of the look-ahead: to tell a skip that finds no restart
/// point from one that finds one past such a `}`, the helper has to read past the `}`, and a
/// look-ahead that is taken back is lexed, and paid for, again.
///
/// So it keeps something other than the skip's answer only where the skip committed a `}` it had
/// not opened, and nothing it commits holds one, whatever stops it.
///
/// # Two scans and an attempt
///
/// The skip runs inside a tokora attempt, with a classifier that hands tokora each of the dialect's
/// answers unchanged and watches the braces beside them: how many the skip has taken and not
/// closed, and whether it took a `}` while that count was zero. Where that happened and the skip
/// committed something, so that the input's committed end stands past where the skip began, the
/// attempt is declined, which takes back everything the skip did: the position, the lexer state
/// with its tallies, the emissions with the hole's note or a limit's report, the `Error` node the
/// sink wrapped round the hole, the dedup watermark, the poison boundary and the cache. A run that
/// found nothing rewound itself and leaves the committed end where it was, so it is kept. A second
/// scan then runs from the same token, the same depth kept by its own classifier, with one stop
/// more: a `}` met while none of its own braces is open. Up to the first `}` the skip did not open,
/// the two take the same tokens and the second stops nowhere the skip did not, so the second stops
/// at that `}`. The skip had taken that `}`, so neither a limit of the lexer's own, whose tallies
/// come back with the lexer state, nor an error stops the second scan before it: they stand
/// further on. Only the durable produce-event budget, which no rollback refunds, can: where it
/// stopped the skip itself, it refuses the second scan before it takes anything, and after a skip
/// that found a restart point, it may run out anywhere in the second scan, which lexes again what
/// the skip lexed. The prefix in front of a restart point is not empty because a `}` at the head
/// is a restart point in both dialects' tables, where the skip stops before taking anything.
///
/// The allowance flag is read once and governs both scans: an exhausted allowance runs neither. A
/// declined attempt costs what a failed scan costs, and the guard reads it the same way: `spent`
/// keeps every item the skip lexed, `committed` comes back with the lexer state, and the second
/// scan lexes again no more than the skip did.
///
/// The fallback is another matter: a `}` at the head stops the skip before it has taken anything,
/// and the fallback then takes that `}`. A caller that may stand on a `}` closing a brace that was
/// open before the caller began asks before it calls, and leaves that `}` to the production around
/// it.
///
/// The brace pair is the one whose identity in `delimiters` is `b'{'`, as it is in both dialects'
/// tables. A table with no such pair never declines, and its skip is kept as it was.
///
/// # The two `fn` pointers
///
/// `delimiters` is the dialect's pair classifier and `is_sync_point` its restart predicate, which
/// stops the skip where its depth is zero. Both are tables rather than logic, which is why they are
/// arguments and why this function is here: Task 6b's threshold admits a helper needing at most
/// two of them.
pub fn unexpected<'inp, L, Ctx, Lang>(
  inp: &mut InputRef<'inp, '_, L, Ctx, Lang>,
  expected: &'static [<L::Token as Token<'inp>>::Kind],
  delimiters: fn(&<L::Token as Token<'inp>>::Kind) -> Balance<u8>,
  is_sync_point: fn(&L::Token) -> bool,
  error_kind: u16,
  allowance_exhausted: bool,
) -> Result<(), ErrorOf<'inp, L, Ctx, Lang>>
where
  Lang: ?Sized,
  L: Lexer<'inp, Span = SimpleSpan, Offset = usize>,
  L::Token: FromLogos<'inp> + Clone,
  Ctx: ParseContext<'inp, L, Lang>,
  Ctx::Emitter: CstEmitter<'inp, L, Lang>,
  ErrorOf<'inp, L, Ctx, Lang>: From<UnexpectedEot<usize, Lang>>
    + From<UnexpectedToken<'inp, L::Token, <L::Token as Token<'inp>>::Kind, SimpleSpan, Lang>>,
{
  report_unexpected(inp, expected)?;
  skip_unexpected(
    inp,
    delimiters,
    is_sync_point,
    error_kind,
    allowance_exhausted,
  )
}

/// [`unexpected`] behind its report: the skip, its second scan and its one-token fallback, as
/// [`unexpected`]'s docs give them, with the same progress whenever input remains.
///
/// # Why the skip is a function of its own
///
/// A caller that must read ahead before it knows whether the head is junk makes the report first,
/// through [`report_unexpected`], so that nothing its read-ahead spends of a budget can stop the
/// parse in front of that report; it then reads ahead, and where the head is junk after all it
/// calls this, so the head is reported once whichever way the read-ahead went. A list on a
/// definition's header is that caller, in each dialect's lossless layer.
///
/// `allowance_exhausted` is read where [`unexpected`]'s caller reads it: in front of the report,
/// and so in front of anything read ahead behind it, so the skip is allowed what [`unexpected`]'s
/// would be at the same head, whatever the read-ahead lexed.
pub fn skip_unexpected<'inp, L, Ctx, Lang>(
  inp: &mut InputRef<'inp, '_, L, Ctx, Lang>,
  delimiters: fn(&<L::Token as Token<'inp>>::Kind) -> Balance<u8>,
  is_sync_point: fn(&L::Token) -> bool,
  error_kind: u16,
  allowance_exhausted: bool,
) -> Result<(), ErrorOf<'inp, L, Ctx, Lang>>
where
  Lang: ?Sized,
  L: Lexer<'inp, Span = SimpleSpan, Offset = usize>,
  L::Token: FromLogos<'inp> + Clone,
  Ctx: ParseContext<'inp, L, Lang>,
  Ctx::Emitter: CstEmitter<'inp, L, Lang>,
  ErrorOf<'inp, L, Ctx, Lang>: From<UnexpectedEot<usize, Lang>>
    + From<UnexpectedToken<'inp, L::Token, <L::Token as Token<'inp>>::Kind, SimpleSpan, Lang>>,
{
  // #168's guard, computed by the dialect wrapper — see `allowances` for why the number arrives
  // rather than being read here. `None` is safe to substitute *at this site* — unlike in
  // [`resync_to`], which needs a peek in its place — because the test below folds `None` and a
  // zero-skip `Some` into the same arm: this helper's caller has already ruled the token at hand
  // junk, so consuming one is right either way. Progress, which is this helper's whole
  // contract, is therefore unaffected. The flag is read once, here, and governs both scans below.
  let hole = if allowance_exhausted {
    None
  } else {
    // The skip as it always ran: the dialect's pairs handed to tokora as they are, and the restart
    // predicate alone. The classifier passes each answer through and watches the braces beside
    // it: how many the skip has taken and not closed, and whether it took a `}` while none was.
    let open_braces: Cell<usize> = Cell::new(0);
    let foreign: Cell<bool> = Cell::new(false);
    let kept = inp.attempt(|inp| {
      let start = inp.span().end();
      let answer = inp.sync_balanced(
        |kind: &<L::Token as Token<'inp>>::Kind| -> Balance<u8> {
          let class = delimiters(kind);
          match class {
            Balance::Open(b'{') => open_braces.set(open_braces.get().saturating_add(1)),
            Balance::Close(b'{') => {
              if open_braces.get() == 0 {
                foreign.set(true);
              }
              open_braces.set(open_braces.get().saturating_sub(1));
            }
            _ => {}
          }
          class
        },
        |t| is_sync_point(t.data),
      );
      // Nothing the skip commits holds a `}` it did not open, whatever stopped it: where the input
      // stands past where the skip began, at a restart point, a limit or an error, and the skip
      // took such a `}`, the attempt takes back all the skip did.
      if foreign.get() && inp.span().end() > start {
        None
      } else {
        Some(answer)
      }
    });
    match kept {
      Some(answer) => answer?,
      None => {
        // The skip again from the same token, its one depth kept by the classifier, which answers
        // neutral so tokora's own depth stays at zero and the predicate is asked at every token,
        // and one stop more: a `}` met while none of this scan's braces is open, the first `}` the
        // skip did not open. Up to it the two scans take the same tokens, so this one stops there.
        let depth: Cell<usize> = Cell::new(0);
        let braces: Cell<usize> = Cell::new(0);
        inp.sync_balanced(
          |kind: &<L::Token as Token<'inp>>::Kind| -> Balance<u8> {
            match delimiters(kind) {
              Balance::Open(pair) => {
                depth.set(depth.get().saturating_add(1));
                if pair == b'{' {
                  braces.set(braces.get().saturating_add(1));
                }
              }
              Balance::Close(pair) => {
                depth.set(depth.get().saturating_sub(1));
                if pair == b'{' {
                  braces.set(braces.get().saturating_sub(1));
                }
              }
              Balance::Neutral => {}
            }
            Balance::Neutral
          },
          |t| match delimiters(&<L::Token as Token<'inp>>::kind(t.data)) {
            Balance::Close(b'{') if braces.get() == 0 => true,
            _ => depth.get() == 0 && is_sync_point(t.data),
          },
        )?
      }
    }
  };
  if hole.is_some_and(|h| h.skipped() > 0) {
    // The sink wrapped the skipped region in the profile's `error_kind` on its own.
    return Ok(());
  }

  let mark = inp.cst_mark();
  // `_or_stop`: this is the one-token fallback that makes progress the helper's contract, and its
  // `None` is "there is nothing left to eat". `try_expect(|_| true)` never declines against a real
  // token, so its only `Ok(None)` is absence — or a terminal stop folded into it, which would have
  // this helper report progress over a scanner that had already given up. smear issue #177.
  if inp.try_expect_or_stop(|_| true)?.is_some() {
    inp.cst_start_at(mark, error_kind);
    inp.cst_finish(error_kind);
  }
  Ok(())
}

/// Gated on there being a dialect to consume it, exactly as `lossless/mod.rs` gates `mod macros`
/// and for the same reason: `rowan` alone — which is what `cargo hack --each-feature` builds — puts
/// this substrate in the crate with no dialect beside it, and the call sites live in the two
/// dialects' `recover.rs` wrappers. Without the gate all four items are dead there, and
/// `-Dwarnings` makes `dead_code` an error.
///
/// **It was `pub`, and narrowing it to `pub(crate)` is what armed the lint** — rustc treats a
/// reachable `pub` item as used, so the wider visibility was silently satisfying `dead_code` on
/// exactly the configurations where the callers vanish. Widening it back would work and is the
/// wrong repair: it would put parser-internal machinery on the public API to quiet a lint.
///
/// Lexer items a parse may produce per **surviving** item before recovery stops scanning ahead.
///
/// Both sides count produce-events, so a parse whose items all survive *and* all increment the
/// tally sits at exactly 1. The module docs state that condition precisely and name its two
/// exceptions — re-lexing, which is what this bounds, and lexer errors, which inflate the ratio
/// without bound and are pinned as a known cost. The shapes it exists to stop measure 40 to 1 002.
///
/// Raising it does not make recovery better on any document that is not already quadratic; it only
/// buys an attacker a longer run before the guard engages. Lowering it to **1** would start
/// refusing scans on honest input, because 1.0 is the identity rather than a bound approached from
/// below.
///
/// The look-ahead meter in [`allowances`] takes the same factor, by decision rather than by
/// derivation: what a header's look-aheads may lex per surviving item is what the scans may, and
/// the parse's total is twice the guard's.
#[cfg(any(feature = "graphql", feature = "graphqlx"))]
pub(crate) const SCAN_ALLOWANCE_FACTOR: usize = 8;

/// The allowance every parse gets regardless of how few items have survived.
///
/// **Deleting this is the way to get the guard wrong that costs the most and shows the least.**
/// At the first recovery call of a document the denominator is frequently near `0`, and
/// `SCAN_ALLOWANCE_FACTOR * 0` refuses the very first scan of every input — turning the one
/// recovery a truncated document needs into a token-by-token walk. The floor is also the absolute
/// bound on what a *small* document can waste: nothing can spend more than this before its own
/// surviving items start paying for the scans. The look-ahead meter has the same floor.
#[cfg(any(feature = "graphql", feature = "graphqlx"))]
pub(crate) const SCAN_ALLOWANCE_FLOOR: usize = 4_096;

/// The two allowances a recovery call reads, read together: `(exhausted, look_ahead_open)`.
///
/// `tally` is the input's [`TokenBudgetTally`](tokora::input::TokenBudgetTally), and `committed`
/// the lexer state's token tally, which the dialect reads beside it.
///
/// - `exhausted` is [`scan_allowance_exhausted`]'s answer over `spent - look_ahead_spent`: every
///   item the lexer produced, less those a look-ahead lexed and gave back. A look-ahead made
///   through tokora's `InputRef::look_ahead` leaves that difference where it found it, so the
///   scans behind it are allowed what they would be without it.
/// - `look_ahead_open` is the look-ahead meter: the guard is open, and `look_ahead_spent` is within
///   `SCAN_ALLOWANCE_FACTOR * committed + SCAN_ALLOWANCE_FLOOR`. Leaving the look-aheads out of the
///   guard leaves them out of the only bound the shipped default path has, and the meter puts one
///   back, so the parse's total stays within twice the guard's, plus the calls in flight. Where it
///   is shut, no look-ahead is made, and a header's list reads its head as main reads it.
///
/// A look-ahead moves neither `spent - look_ahead_spent` nor `committed`, and a scan does not move
/// `look_ahead_spent`, so the look-aheads cannot starve the scans. The coupling the other way is
/// intended: where the guard is spent, the meter is shut too. So at `spent`'s sentinel, where the
/// guard refuses whatever the rest reads, the answer is `(true, false)`;
/// [`scan_allowance_exhausted`] gives each counter's sentinel.
///
/// # Every allowance read goes through here
///
/// Each read site in both dialects calls this and nothing else, so no site subtracts readings
/// taken at different moments. The two readings that build the durable-budget refusal,
/// `lossless/depth.rs`'s and `lossless/macros.rs`'s, stay on raw `spent`: that refusal is about
/// the work done, look-aheads included. So does the test-support instrument, which records raw
/// `spent` with `look_ahead_spent` beside it: the linearity gates in `tests/resync_allowance.rs`
/// measure total work, and a broken meter must show in them.
///
/// # Why this takes the tally and a number
///
/// `committed` is the lexer state's token tally, and reaching it means naming `smear-lexer` —
/// which this module may not do, and `lossless_isolation.rs` enforces that. The number crosses the
/// line the way [`crate::lossless::depth`]'s ceiling does: as a plain `usize`, read by dialect code
/// that is allowed to know where it lives. Passing a `fn(&L::State) -> usize` instead would put a
/// third `fn` pointer on [`unexpected`], over the threshold this module's header states for
/// lifting a helper into the substrate at all. The tally is tokora's, which this module names.
///
/// Each dialect reads both immediately before the call, and the call decides on what it read.
/// Nothing between the reading and the scan commits a token. What may run between them is the
/// peek [`report_unexpected`] takes, a couple of events against a floor of four thousand, and, at
/// a head on a definition's header, a whole look-ahead: the list makes the report, then the
/// look-ahead, then the skip, on the decision read before both. The look-ahead settles before the
/// skip and leaves `spent - look_ahead_spent` where it found it, so the decision is still the one
/// the guard would take at the skip but for that peek; `look_ahead_spent` has moved, and no scan
/// reads it.
#[inline]
#[must_use]
#[cfg(any(feature = "graphql", feature = "graphqlx"))]
pub(crate) fn allowances(
  tally: &tokora::input::TokenBudgetTally,
  committed: usize,
) -> (bool, bool) {
  let spent = tally.spent();
  let look_ahead_spent = tally.look_ahead_spent();
  #[cfg(all(feature = "test-support", feature = "std"))]
  scan_allowance::record(spent, look_ahead_spent, committed);
  allowances_from(spent, look_ahead_spent, committed)
}

/// [`allowances`] over its three readings rather than over the tally that holds two of them, so
/// that a test can hand it readings no parse reaches: a `spent` at its sentinel, and readings
/// near it.
#[inline]
#[must_use]
#[cfg(any(feature = "graphql", feature = "graphqlx"))]
pub(crate) fn allowances_from(
  spent: usize,
  look_ahead_spent: usize,
  committed: usize,
) -> (bool, bool) {
  let exhausted = scan_allowance_exhausted(spent, look_ahead_spent, committed);
  let meter_open = look_ahead_spent
    <= SCAN_ALLOWANCE_FACTOR
      .saturating_mul(committed)
      .saturating_add(SCAN_ALLOWANCE_FLOOR);
  (exhausted, !exhausted && meter_open)
}

/// Whether this parse has produced more lexer items, outside its look-aheads, than the ones it
/// kept can pay for.
///
/// `spent - look_ahead_spent` is every item the lexer produced less those a look-ahead lexed and
/// gave back, the difference [`allowances`] reads; `committed` is the subset a rewind did not take
/// back. **They must be the same unit.** Dividing events by bytes is what the first version of
/// this did, and the module docs carry the measurement that killed it.
///
/// # Each counter at its sentinel
///
/// - **`spent == usize::MAX` refuses, whatever the rest reads.** `spent` saturates there, which
///   only an unlimited produce-event budget reaches, and on a 64-bit target no parse does. From
///   then on it stops counting: a scan adds nothing to it, and a look-ahead adds nothing to
///   `look_ahead_spent`, since tokora settles the count from `spent`. The difference is then
///   frozen, and where both it and `look_ahead_spent` fit within the allowance, a guard that
///   compared them would stay open while failed scans crossed the same tail again and again. So the
///   sentinel answers first: no scan is made, and since the meter is shut wherever the guard is, no
///   look-ahead either. Recovery takes one token at a time from there, which is linear.
/// - **`look_ahead_spent == usize::MAX`** is never more than `spent`, so it holds only with `spent`
///   at the sentinel too, and the first rule answers.
/// - **`committed` large enough that `SCAN_ALLOWANCE_FACTOR * committed + SCAN_ALLOWANCE_FLOOR`
///   saturates** makes the allowance `usize::MAX`, which no reading can exceed: below the `spent`
///   sentinel, neither the guard nor the meter closes again. The guard before the look-aheads
///   behaved the same, since `spent > usize::MAX` never holds, so this is the guard's own limit and
///   is left as it was. The lexer's tally saturates rather than wraps. A door starts it from the
///   lexer state its caller hands over, and `LosslessLimits::increase_token` is public, so a caller
///   can reach this with a short document on any target; a document alone reaches it only near
///   `usize::MAX / 8` lexemes, about 537 million on a 32-bit target.
///
/// # This is the parse's durable work bound, and `max_tokens` is not
///
/// `smear-lexer`'s `LosslessLimits::max_tokens` reads like the total-work knob and is not one:
/// its tally is `committed` above, which lives in `Lexer::State` and comes back with
/// `sync_balanced`'s rewind, so a failed scan refunds every charge it made and a lexeme crossed
/// eight times is charged once. `spent` is the reading no rollback refunds, and this comparison
/// and the look-ahead meter beside it are the only things standing between it and the document.
/// Rearranged against the ceiling a caller configured, with `committed <= max_tokens + 1`:
///
/// ```text
/// produce-events <= 2 * (SCAN_ALLOWANCE_FACTOR * max_tokens + SCAN_ALLOWANCE_FLOOR)
/// ```
///
/// plus the calls in flight, and half of it on a document that makes no look-ahead. The module
/// header carries the measurement — 99 963 produce-events under a ceiling of 12 000, on a document
/// that makes none — and `max_tokens`'s own docs carry it at the door a caller reads.
///
/// **The durable cell is installed now, and it is a second knob rather than a re-pointing of that
/// one** — smear issue #193. `LosslessLimits::max_produce_events` is tokora's `TokenBudget`,
/// which every lossless door installs through `lossless::depth::lossless_context`, and it is
/// checked in front of the lexer in a cell no rollback reaches. It does not replace this guard and
/// does not weaken it: its default is `usize::MAX`, so **every parse that does not name it is
/// bounded by this comparison and the look-ahead meter and by nothing else**, which is what keeps
/// the two the shipped default path's only work bound.
///
/// Where a caller does name it, the two compose in the safe direction. The durable ceiling is
/// absolute and this one is relative to what survived, so whichever is tighter on a given document
/// is the one that stops it; neither can raise the other.
///
/// The two are also not two spellings of one quantity, which is why `max_tokens` was left where it
/// is: measured on `[ type ] ` x2000, `with_max_tokens(12_000)` parses to the end at 99 963
/// produce-events while `with_max_produce_events(12_000)` refuses after **four** committed
/// lexemes, because the first recovery scan alone spends the budget.
///
/// # Every helper that scans consults it, and each must
///
/// [`unexpected`] carries most of the tree's recovery call sites, [`resync_to`] the document
/// roots' and [`resync_to_closing`] a module body's, and each reaches the quadratic on tails the
/// others' predicates are blind to. Guarding one leaves the others live — which is smear issue
/// #167 round 2's finding on this very subsystem, restated one helper along.
///
/// # It is a rate limiter, not a latch
///
/// The comparison is re-derived per call against a denominator that keeps growing, so a parse that
/// stops wasting recovers its allowance and scans again. That is why the degradation stays local to
/// the pathological region instead of poisoning the rest of the document.
///
/// # If the premise under it ever breaks, it breaks safe
///
/// Both readings are monotone at these call sites because no recovery call is inside a speculative
/// attempt or a look-ahead — the lossless tree's only `attempt`/`try_parse_input` bodies are
/// single-token probes and the skip [`unexpected`] runs, which holds no recovery call and is
/// declined back to its own start, and the look-aheads a list on a definition's header and a
/// directive definition's location make hold none either and leave the difference where they found
/// it: none goes below a reading taken before it. Should that stop being true, a rollback lowers
/// `committed` and never lowers `spent`, and a reading taken inside a look-ahead is the higher one,
/// since `look_ahead_spent` moves only when the look-ahead settles. So the guard engages
/// *earlier*: recovery coarsens, the bound holds, and nothing becomes unsound.
#[inline]
#[cfg(any(feature = "graphql", feature = "graphqlx"))]
fn scan_allowance_exhausted(spent: usize, look_ahead_spent: usize, committed: usize) -> bool {
  let exhausted = spent == usize::MAX
    || spent.saturating_sub(look_ahead_spent)
      > SCAN_ALLOWANCE_FACTOR
        .saturating_mul(committed)
        .saturating_add(SCAN_ALLOWANCE_FLOOR);
  #[cfg(all(feature = "test-support", feature = "std"))]
  if exhausted {
    scan_allowance::record_refusal(committed);
  }
  exhausted
}

/// What `tests/resync_allowance.rs` reads: how often the guard refused, and the three readings
/// `allowances` takes at each recovery call.
///
/// Test-only because the shipped parser has no reason to publish any of it and a `pub` counter is
/// a public surface to keep.
///
/// # Thread-local, and that is not a detail
///
/// The first version of this was a set of process-wide atomics with "serialize with
/// `--test-threads=1`" written next to them. libtest runs test *functions* on their own threads by
/// default, so three assertions in this crate's own suite failed the moment they ran beside
/// anything else — a gate that only holds under a flag nobody passes in CI is not a gate. A
/// thread-local set makes each reading belong to the parse that produced it, and the ordering
/// constraint disappears rather than being documented.
///
/// [`scan_allowance::peak_spent`] and [`scan_allowance::peak_committed`] exist because the
/// property under test is **linearity**,
/// and wall-clock is a bad witness for it: the machine these were first measured on sat at load
/// average 54 and the same parse varied 1.6× between runs. These are the produce-event counts the
/// guard is denominated in — deterministic, machine-independent, and the quantities that actually
/// grow superlinearly. A gate on them fails for the reason the defect exists rather than for the
/// reason the box was busy.
#[cfg(all(feature = "test-support", feature = "std"))]
pub mod scan_allowance {
  use core::cell::Cell;

  std::thread_local! {
    static REFUSALS: Cell<usize> = const { Cell::new(0) };
    static PEAK_SPENT: Cell<usize> = const { Cell::new(0) };
    static PEAK_LOOK_AHEAD_SPENT: Cell<usize> = const { Cell::new(0) };
    static PEAK_COMMITTED: Cell<usize> = const { Cell::new(0) };
    static LAST_REFUSAL_COMMITTED: Cell<usize> = const { Cell::new(0) };
    static MIN_COMMIT_BETWEEN_REFUSALS: Cell<usize> = const { Cell::new(usize::MAX) };
    static RESTART_POINTS_AT_HAND: Cell<usize> = const { Cell::new(0) };
  }

  // The write half is gated where its caller is. `scan_allowance_exhausted` is the only thing
  // that calls either, and it does not exist without a dialect, so without this the `dead_code`
  // denial simply moves one level down — measured on `--features rowan_0_17,test-support`, a cell
  // `cargo hack --each-feature` cannot build because it takes features one at a time. The read
  // half below is `pub` and needs no gate: a reachable `pub` item is never dead.
  #[cfg(any(feature = "graphql", feature = "graphqlx"))]
  #[inline]
  pub(super) fn record_refusal(committed: usize) {
    let n = REFUSALS.with(|c| {
      let n = c.get().saturating_add(1);
      c.set(n);
      n
    });
    // `m` per refusal, not averaged: the gap between this refusal and the previous one. The first
    // refusal has no predecessor to measure against.
    if n > 1 {
      let prev = LAST_REFUSAL_COMMITTED.with(Cell::get);
      MIN_COMMIT_BETWEEN_REFUSALS.with(|c| c.set(c.get().min(committed.saturating_sub(prev))));
    }
    LAST_REFUSAL_COMMITTED.with(|c| c.set(committed));
  }

  /// Ungated, unlike its two neighbours: [`super::resync_to`] and [`super::resync_to_closing`]
  /// are the callers and they exist without a dialect, so there is no `dead_code` to move one
  /// level down.
  #[inline]
  pub(super) fn record_restart_point_at_hand() {
    RESTART_POINTS_AT_HAND.with(|c| c.set(c.get().saturating_add(1)));
  }

  #[cfg(any(feature = "graphql", feature = "graphqlx"))]
  #[inline]
  pub(super) fn record(spent: usize, look_ahead_spent: usize, committed: usize) {
    PEAK_SPENT.with(|c| c.set(c.get().max(spent)));
    PEAK_LOOK_AHEAD_SPENT.with(|c| c.set(c.get().max(look_ahead_spent)));
    PEAK_COMMITTED.with(|c| c.set(c.get().max(committed)));
  }

  /// Zeroes every tally for the calling thread. Call immediately before the parse under test.
  pub fn reset() {
    REFUSALS.with(|c| c.set(0));
    PEAK_SPENT.with(|c| c.set(0));
    PEAK_LOOK_AHEAD_SPENT.with(|c| c.set(0));
    PEAK_COMMITTED.with(|c| c.set(0));
    LAST_REFUSAL_COMMITTED.with(|c| c.set(0));
    MIN_COMMIT_BETWEEN_REFUSALS.with(|c| c.set(usize::MAX));
    RESTART_POINTS_AT_HAND.with(|c| c.set(0));
  }

  /// How many scans this thread has refused since its [`reset`].
  pub fn refusals() -> usize {
    REFUSALS.with(Cell::get)
  }

  /// The largest `spent` this thread saw at a recovery call since [`reset`] — every item lexed,
  /// what the look-aheads lexed included.
  ///
  /// Zero when the parse made no recovery call at all, which is not the same as "spent nothing":
  /// a clean document reaches neither helper.
  pub fn peak_spent() -> usize {
    PEAK_SPENT.with(Cell::get)
  }

  /// The largest `look_ahead_spent` this thread saw at a recovery call since [`reset`]: the share
  /// of [`peak_spent`]'s items a header's look-aheads lexed and gave back.
  ///
  /// The guard reads `spent` less this, and the look-ahead meter reads this against the same
  /// allowance. All three readings only climb through a parse, so the three peaks are the last
  /// recovery call's, and `peak_spent() - peak_look_ahead_spent()` is the difference the guard read
  /// there.
  pub fn peak_look_ahead_spent() -> usize {
    PEAK_LOOK_AHEAD_SPENT.with(Cell::get)
  }

  /// The largest `committed` this thread saw at a recovery call — the items a rewind did not take
  /// back. `peak_spent / peak_committed` is the parse's amplification factor; the guard's subject
  /// is the same ratio with [`peak_look_ahead_spent`] taken out of the numerator.
  pub fn peak_committed() -> usize {
    PEAK_COMMITTED.with(Cell::get)
  }

  /// How many times [`resync_to`](super::resync_to) or
  /// [`resync_to_closing`](super::resync_to_closing) took its **refused** path and found a restart
  /// point already at hand — the `head_satisfies` arm, and the only place it is exercised.
  ///
  /// `refusals() > 0` is not a substitute and the difference is measured, not theoretical. The
  /// guard is a rate limiter that re-opens as committed items accrue, so a document can refuse
  /// twelve thousand scans in a prefix and still arrive at the shape under test with the guard
  /// **open** — `[ type ] ` repeated does exactly that, at 11 937 refusals and zero calls counted
  /// here. A cell that asserts only `refusals() > 0` then measures the unrefused path under a name
  /// that says otherwise, which is what this counter exists to stop.
  pub fn restart_points_at_hand_under_refusal() -> usize {
    RESTART_POINTS_AT_HAND.with(Cell::get)
  }

  /// The **smallest** number of committed items between two consecutive refusals — `m` at its
  /// worst for this parse, not averaged over it.
  ///
  /// `None` when fewer than two refusals happened, because a gap needs two ends. An average over
  /// thousands of refusals cannot see a single zero-commit one; this can.
  pub fn min_commit_between_refusals() -> Option<usize> {
    let v = MIN_COMMIT_BETWEEN_REFUSALS.with(Cell::get);
    (v != usize::MAX).then_some(v)
  }
}

/// A production returned `Err`: skip its wreckage and stop **before** the next restart point.
///
/// # This helper reports nothing, and that is the point
///
/// Its callers are the document loops, and they reach it *because* a production failed — which
/// means `expect` already emitted at the position the failure happened. A second diagnostic here
/// would point at whatever the resync happens to start on, which is not where anything went
/// wrong.
///
/// # The fallback is **not** [`unexpected`]'s, and copying it there was a defect
///
/// [`unexpected`] consumes one token whenever its balanced skip made no progress, because its
/// caller has already ruled the token at hand junk. Here the opposite is true: a scan that stops
/// having skipped **zero** tokens has stopped *on a restart point* — the exact token this helper
/// went looking for — and eating it costs the whole definition. `type T { a scalar S }` loses its
/// `ScalarTypeDefinition` that way.
///
/// So the outcomes are told apart rather than lumped together:
///
/// - **`Some(hole)`** — a restart point is at hand, whether the scan crossed anything to reach it
///   or not. Whatever it crossed is already wrapped in `error_kind` by the sink; return, and the
///   caller's next turn parses the head.
/// - **`None`** — the scan ran to end of input without finding one, rewound, and committed
///   nothing. Everything left is junk, so consuming one token into an `Error` node can eat no
///   definition, and it is the branch that keeps this helper self-sufficient.
///
/// # Termination does not rest on that fallback
///
/// A document loop's dispatcher consumes at least one token before it can fail — a description
/// commits its string, every keyword arm commits its keyword, and the fall-through is
/// [`unexpected`], which guarantees progress on its own — so a resync that consumes nothing cannot
/// starve the loop. Deleting the `None` branch is therefore **not** observable as a hang; it is
/// kept because a helper whose safety depends on a caller's internals is one refactor away from
/// being wrong, and because a token nobody attributes is a token that reaches the tree as a loose
/// child of the root.
///
/// The leading peek is not decoration either. `sync_balanced` counts *every* token into its hole,
/// trivia included, so trivia the failed production left uncrossed would otherwise land inside the
/// `Error` node instead of beside it.
pub fn resync_to<'inp, L, Ctx, Lang>(
  inp: &mut InputRef<'inp, '_, L, Ctx, Lang>,
  delimiters: fn(&<L::Token as Token<'inp>>::Kind) -> Balance<u8>,
  is_restart_point: fn(&L::Token) -> bool,
  error_kind: u16,
  allowance_exhausted: bool,
) -> Result<(), ErrorOf<'inp, L, Ctx, Lang>>
where
  Lang: ?Sized,
  L: Lexer<'inp, Span = SimpleSpan, Offset = usize>,
  L::Token: FromLogos<'inp>,
  Ctx: ParseContext<'inp, L, Lang>,
  Ctx::Emitter: CstEmitter<'inp, L, Lang>,
  ErrorOf<'inp, L, Ctx, Lang>: From<UnexpectedEot<usize, Lang>>,
{
  if crate::lossless::trivia::peek_kind(inp)?.is_none() {
    return Ok(());
  }

  // #168's guard, and this is the site the issue does *not* name. Its witness — `!` repeated —
  // never reaches this function at all (`unexpected.calls = 4000, resync.calls = 0`); what reaches
  // it is a definition head parked at depth 1, where the scan never consults the predicate.
  // `[ type ] ` repeated is that shape with `unexpected` held at a zero-skip, so it isolates this
  // helper's own Θ(n²).
  //
  // A refused scan is **not** a bare `None` here, and that asymmetry with [`unexpected`] is the
  // whole reason this is four lines rather than one. That function treats `None` and a zero-skip
  // `Some` identically — both fall through to its one-token fallback — so substituting `None`
  // there is exactly behaviour-preserving. This one does not: the section above spends its length
  // on why, and the answer is that a zero-skip `Some` means the restart point is the token *at
  // hand*, so taking the `None` arm would eat it. That is the `type T { a scalar S }` loses its
  // `ScalarTypeDefinition` defect, pinned by
  // `a_resync_that_lands_on_a_definition_head_does_not_eat_it`.
  //
  // So a refused scan still answers the zero-skip question — one peek, no scan, no walk. It is
  // written unconditionally rather than on an argument that the two can never co-occur: burning
  // the allowance needs a tail with no restart point, and landing on a restart point needs one, so
  // they look mutually exclusive. Two structural arguments of exactly that shape were already
  // wrong about this subsystem in this issue's own investigation, and a peek is cheaper than being
  // right about it.
  let restart_point_at_hand = if allowance_exhausted {
    let at_hand = inp.head_satisfies(is_restart_point)?;
    #[cfg(all(feature = "test-support", feature = "std"))]
    if at_hand {
      scan_allowance::record_restart_point_at_hand();
    }
    at_hand
  } else {
    inp
      .sync_balanced(delimiters, |t| is_restart_point(t.data))?
      .is_some()
  };
  if restart_point_at_hand {
    return Ok(());
  }

  let mark = inp.cst_mark();
  // `_or_stop`: this is the one-token fallback that makes progress the helper's contract, and its
  // `None` is "there is nothing left to eat". `try_expect(|_| true)` never declines against a real
  // token, so its only `Ok(None)` is absence — or a terminal stop folded into it, which would have
  // this helper report progress over a scanner that had already given up. smear issue #177.
  if inp.try_expect_or_stop(|_| true)?.is_some() {
    inp.cst_start_at(mark, error_kind);
    inp.cst_finish(error_kind);
  }
  Ok(())
}

/// [`resync_to`] for wreckage that left delimiters **open**: skip it, closing them on the way, and
/// stop before the next restart point outside them.
///
/// `left` is how many delimiters of `delimiters`' pairs the wreckage opened and did not close. A
/// scan that began inside them would take the first closer it met for the enclosing shape's own —
/// `sync_balanced` counts from zero and saturates there — so this scan spends its first `left`
/// closers at depth zero on the wreckage. Each is skipped, and **nothing is a restart point until
/// all of them are behind it**: a restart keyword inside the wreckage is crossed, where a looser
/// rule would restart on it and later take the wreckage's own closer for the enclosing shape's.
///
/// # Why it is a function of its own
///
/// The count lives in the predicate, and [`resync_to`] takes its predicate as a `fn` pointer,
/// which captures nothing. Everything else is [`resync_to`]'s, for the reasons its notes give: it
/// reports nothing; it crosses the trivia in front of the wreckage first; a scan that finds no
/// restart point rewinds, and one token goes into an `Error` node; and under an exhausted scan
/// allowance only the head is asked. With `left` above zero the head is no restart point whatever
/// it is, so that case takes the one token as well.
///
/// # The count is the caller's to re-derive
///
/// A scan that finds nothing rewinds, and what it counted is forgotten with it. A caller that
/// derives `left` from state the rewind restores — a lexer's own count of open delimiters — reads
/// the right number again on its next call, less whatever the one consumed token closed.
///
/// # The allowance is the caller's bound
///
/// One call costs at most one scan and one token, and nothing here bounds a loop of calls: a
/// caller that loops on it with `allowance_exhausted` false pays one scan, as far as the end of
/// the text, for every call, so the flag is that caller's bound on the work its loop can buy.
pub fn resync_to_closing<'inp, L, Ctx, Lang>(
  inp: &mut InputRef<'inp, '_, L, Ctx, Lang>,
  delimiters: fn(&<L::Token as Token<'inp>>::Kind) -> Balance<u8>,
  is_restart_point: fn(&L::Token) -> bool,
  left: usize,
  error_kind: u16,
  allowance_exhausted: bool,
) -> Result<(), ErrorOf<'inp, L, Ctx, Lang>>
where
  Lang: ?Sized,
  L: Lexer<'inp, Span = SimpleSpan, Offset = usize>,
  L::Token: FromLogos<'inp>,
  Ctx: ParseContext<'inp, L, Lang>,
  Ctx::Emitter: CstEmitter<'inp, L, Lang>,
  ErrorOf<'inp, L, Ctx, Lang>: From<UnexpectedEot<usize, Lang>>,
{
  if crate::lossless::trivia::peek_kind(inp)?.is_none() {
    return Ok(());
  }

  let restart_point_at_hand = if allowance_exhausted {
    // No scan, so nothing can be closed: with a delimiter still open the head is inside the
    // wreckage, and only `left == 0` can have a restart point at hand.
    let at_hand = left == 0 && inp.head_satisfies(is_restart_point)?;
    #[cfg(all(feature = "test-support", feature = "std"))]
    if at_hand {
      scan_allowance::record_restart_point_at_hand();
    }
    at_hand
  } else {
    let mut left = left;
    inp
      .sync_balanced(delimiters, |t| {
        if left == 0 {
          return is_restart_point(t.data);
        }
        // `sync_balanced` consults this at scan depth zero only, so a closer seen here closes a
        // delimiter the wreckage left open and never one the scan itself crossed.
        if delimiters(&<L::Token as Token<'inp>>::kind(t.data)).is_close() {
          left -= 1;
        }
        false
      })?
      .is_some()
  };
  if restart_point_at_hand {
    return Ok(());
  }

  let mark = inp.cst_mark();
  // `_or_stop`, for the reason [`resync_to`]'s fallback gives.
  if inp.try_expect_or_stop(|_| true)?.is_some() {
    inp.cst_start_at(mark, error_kind);
    inp.cst_finish(error_kind);
  }
  Ok(())
}
