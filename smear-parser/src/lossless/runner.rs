//! The `Parse` surface every dialect's runner hands back, and the materialization step that
//! builds it.
//!
//! What is *not* here is everything that names a concrete lexer, emitter or kind space: the
//! `CstProfile`, the emitter and sink aliases, and `parse_document` itself stay in each dialect's
//! own `runner`, because every one of them has to spell a dialect type to exist at all. What is
//! here is the shape of the answer, which does not.

use tokora::{Lexer, SimpleSpan, cst::Cst, emitter::Severity};

/// One diagnostic a lossless parse recorded, owned and source-independent.
///
/// **Why not the typed payload.** `Verbose::diagnostics()` hands back `Diagnostic<'_, S, Error>`
/// borrowed from the emitter, and a dialect's error is keyed to the *source slice*, so carrying
/// the payload would give [`Parse`] the parse's lifetime. A lifetime-free `Parse` is what lets a
/// consumer cache one per file, so the payload is dropped at this boundary and the two facts that
/// survive are the two an IDE actually routes on.
///
/// It is also why this type needs no parameters at all, and therefore why it is shared rather
/// than duplicated: nothing in it is per-dialect.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct Diagnostic {
  span: core::ops::Range<usize>,
  severity: Severity,
  skipped_tokens: Option<usize>,
}

impl Diagnostic {
  /// The byte range this diagnostic covers.
  pub fn span(&self) -> core::ops::Range<usize> {
    self.span.clone()
  }

  /// Whether this is a hard error or a soft one.
  pub fn severity(&self) -> Severity {
    self.severity
  }

  /// For a recovery hole, how many tokens were skipped; `None` for an error or a warning.
  ///
  /// A hole reports [`Severity::Warning`] like a genuine warning does, so this is the field
  /// that tells the two apart.
  pub fn skipped_tokens(&self) -> Option<usize> {
    self.skipped_tokens
  }

  /// A hard error covering `span`, with no recovery hole — the shape the **door's** budget report
  /// takes when it is appended to a normalised log.
  ///
  /// **Private to this module**, and narrowed to that in round 8's fold: the one caller is
  /// [`finish_parsed_root_with`] two items down, which is handed a *span* rather than a
  /// `Diagnostic`. Nothing anywhere — in this crate or out of it — can construct a `Diagnostic`,
  /// so no code path can put a diagnostic into a `Parse` that no parse produced.
  ///
  /// **Gated with that caller**, which is what `mod.rs`'s note at the top of this directory says a
  /// narrowed item has to be: a private item whose only user is behind a cfg is `dead_code` in
  /// every cell that turns the cfg off, and `-Dwarnings` makes that a build failure. It cost the
  /// trunk four red jobs to relearn.
  #[cfg(any(feature = "graphql", feature = "graphqlx"))]
  const fn error_at(span: core::ops::Range<usize>) -> Self {
    Self {
      span,
      severity: Severity::Error,
      skipped_tokens: None,
    }
  }
}

/// The result of a lossless parse in `L`'s kind space.
///
/// Each dialect re-exports this under an alias with its own language pinned — a **type alias**,
/// not a newtype: a newtype would need every getter re-written per dialect, which is the
/// duplication this module exists to remove, and an alias keeps `parse_document(&str) -> Parse`
/// reading exactly as it did at every call site.
pub struct Parse<L: rowan_0_17::Language> {
  green: rowan_0_17::GreenNode,
  diagnostics: std::vec::Vec<Diagnostic>,
  refused_errors: usize,
  // `PhantomData<fn() -> L>`, not `PhantomData<L>`: the covariant function-pointer form keeps
  // `Parse` `Send`/`Sync` regardless of `L` and imposes no `L`-shaped drop obligation. A bare
  // `PhantomData<L>` would make `Parse` inherit auto-traits from a marker type it never holds.
  language: core::marker::PhantomData<fn() -> L>,
}

impl<L: rowan_0_17::Language> Parse<L> {
  /// The one constructor, and it is **private to this module**.
  ///
  /// Both finishing doors go through it and nothing else can, which is what keeps "a `Parse` is
  /// what some parse produced" a fact about two call sites rather than about a struct with private
  /// fields. Narrowed from `pub(crate)` in round 8's fold, along with
  /// [`Diagnostic::error_at`](Diagnostic::error_at): the dialect doors hand this module a span and
  /// get a `Parse` back, so neither the value nor the type is theirs to assemble.
  const fn from_parts(
    green: rowan_0_17::GreenNode,
    diagnostics: std::vec::Vec<Diagnostic>,
    refused_errors: usize,
  ) -> Self {
    Self {
      green,
      diagnostics,
      refused_errors,
      language: core::marker::PhantomData,
    }
  }

  /// The raw `rowan` tree. Walk this for generic tooling — formatters, highlighters.
  pub fn syntax(&self) -> rowan_0_17::SyntaxNode<L> {
    rowan_0_17::SyntaxNode::new_root(self.green.clone())
  }

  /// The tree's green root, borrowed rather than materialised.
  ///
  /// [`syntax`](Self::syntax) is the surface for a consumer that wants rowan's cursor API —
  /// parents, siblings, absolute offsets — and building one clones the `Arc` and allocates the
  /// root's cursor data. A walk that needs none of that reads the green tree directly, which is
  /// what the projection does and what [`Node`](super::project::Node) is; this is where such a
  /// walk starts, and it costs nothing.
  pub fn green(&self) -> &rowan_0_17::GreenNode {
    &self.green
  }

  /// The diagnostics the parse **kept**, in emission order — errors, warnings and recovery holes
  /// alike: at most the ceiling the parse ran under, and the door's own budget refusal beside
  /// them. An error refused past that ceiling has none; [`refused_errors`](Self::refused_errors)
  /// counts it.
  pub fn diagnostics(&self) -> &[Diagnostic] {
    &self.diagnostics
  }

  /// The errors the parse found past its ceiling on kept diagnostics, and did not keep.
  ///
  /// [`diagnostics`](Self::diagnostics) holds none of them, and [`has_errors`](Self::has_errors)
  /// counts them. A door's ceiling is the `LosslessLimits::max_diagnostics` of the limits it ran
  /// under.
  ///
  /// It counts error emissions, one for each, whatever each held. A refused record's payload is
  /// dropped before anything reads it, so the members it held are unknown; and a record that held
  /// nothing but the door's own budget variant, which the door drops when it is kept, is counted
  /// when it is refused.
  ///
  /// It is 0 unless the parse recorded as many diagnostics as its ceiling allows.
  /// `diagnostics()` can then hold fewer, because the door drops a recorded record that holds
  /// nothing but its own budget variant. A caller that shows a parse's diagnostics shows that the
  /// list is cut when this is not 0.
  pub fn refused_errors(&self) -> usize {
    self.refused_errors
  }

  /// Whether the parse found an **error**: one it kept a diagnostic for, or one it refused past
  /// its ceiling and counted in [`refused_errors`](Self::refused_errors).
  ///
  /// This is the verdict the acceptance-parity gate compares against `syntactic`: both suites
  /// must agree here for every input, though their diagnostic *sets* need not match.
  ///
  /// Note what it does not count. A recovery hole and a warning both report
  /// [`Severity::Warning`], and neither is a rejection — a parse that recovered still accepted
  /// the document. Counting diagnostics instead of errors would make every recovered parse read
  /// as a failure.
  ///
  /// **Every `Parse` is the parse of some text.** A source a green tree cannot be built from never
  /// becomes one: a `_from` sibling answers [`Refused`](super::Refused) instead, and a concrete
  /// `&str` door over an over-length source panics rather than producing a `Parse` — neither
  /// yields a value for this to have to qualify. So there is no state here to report, and no
  /// empty-but-not-empty tree for a consumer to tell apart from a genuine parse of `""`.
  pub fn has_errors(&self) -> bool {
    self.refused_errors > 0
      || self
        .diagnostics
        .iter()
        .any(|d| d.severity == Severity::Error)
  }

  /// The node an extent belongs to: the smallest node whose range covers `span`, or the parent of
  /// the token that covers it.
  ///
  /// `None` for a span that does not lie inside the tree's text, which a span of this parse's own
  /// AST always does.
  pub fn covering_node(&self, span: SimpleSpan) -> Option<rowan_0_17::SyntaxNode<L>> {
    let start = rowan_0_17::TextSize::try_from(span.start()).ok()?;
    let end = rowan_0_17::TextSize::try_from(span.end()).ok()?;
    if start > end {
      return None;
    }
    let range = rowan_0_17::TextRange::new(start, end);
    let root = self.syntax();
    // `covering_element` asserts its precondition rather than answering `None` for it.
    if !root.text_range().contains_range(range) {
      return None;
    }
    match root.covering_element(range) {
      rowan_0_17::NodeOrToken::Node(node) => Some(node),
      rowan_0_17::NodeOrToken::Token(token) => token.parent(),
    }
  }
}

impl<L: rowan_0_17::Language> crate::layer::sealed::SealedTree for Parse<L> {}

/// The lookup a consumer that names no tree type offers through
/// [`SyntaxTree`](crate::layer::SyntaxTree): [`Parse::covering_node`].
impl<L: rowan_0_17::Language> crate::layer::SyntaxTree for Parse<L> {
  type Node = rowan_0_17::SyntaxNode<L>;

  #[inline]
  fn covering_node(&self, span: SimpleSpan) -> Option<Self::Node> {
    Parse::covering_node(self, span)
  }
}

/// Why [`finish_root`] refused to mint a [`Parse`] out of a caller-built [`Cst`].
///
/// # Why this forwards the substrate's refusal instead of re-spelling it
///
/// A refusal here has one of several causes with different remedies, so a caller has to be able to
/// tell them apart. Against tokora 0.11.0 they fall into four classes:
///
/// - **The event stream** broke a law the substrate enforces — for example a finish that closes
///   no open node (`OrphanFinish`) or names a different kind than the node it closes
///   (`MismatchedFinish`), a double demote (`StaleDemote`), a token span past the end of the
///   source (`SpanOutOfBounds`), or structure over a nonempty source with no committed token
///   (`StructureWithoutTokens`). That is a bug in whatever emitted the stream. Two of these are
///   **release-only** here: a debug build of tokora panics at emission on the orphan finish (in
///   `cst_finish`) and on the second demote (in `cst_demote`), so only a release build reaches
///   materialisation and gets `OrphanFinish` or `StaleDemote` back.
/// - **Depth**: the tree would nest deeper than `rowan` can *release* (`FinishError::TooDeep`).
///   The shape has to get shallower; nothing in it is malformed.
/// - **The source** the sink was built over cannot be stored: it is not UTF-8
///   (`FinishError::NonUtf8Source`), or it is longer than
///   [`Refused::MAX_SOURCE_LEN`](super::Refused::MAX_SOURCE_LEN)
///   (`FinishError::OffsetOverflow { index: 0 }`). The remedy is a different buffer.
/// - **The root kind** passed as `root` is the reserved tombstone
///   (`FinishError::ReservedRootKind`) or a kind the profile's validator does not admit
///   (`FinishError::InvalidDialectKind { index: 0, .. }`). That is a wrong argument, not a wrong
///   stream.
///
/// Other variants exist only as upstream backstops, not as refusals a public `Cst` can earn here:
/// `StaleStartAt`, a `StaleDemote` naming a slot at or above itself, `ReservedKind`, and
/// `InvalidDialectKind` at a non-zero index are each preceded by an every-build `assert!` at the
/// emission site, which panics first, and only tokora's crate-private `push_raw_event_for_tests`
/// hook bypasses those asserts.
///
/// That list is a reading of one release, not a contract: the type that classifies is
/// [`FinishError`](tokora::cst::FinishError), it is upstream's, and it is `#[non_exhaustive]`.
///
/// A smear-side enum mirroring it was considered, and it is worse for a reason that is not taste.
/// The requirement is `tokora = "0.13.2"` and the workspace commits no lock, so a build compiles
/// against whichever `0.13` release it resolves, and a later one may add a variant. A mirror would
/// be a smear type asserting a variant set it does not own and cannot keep current.
///
/// So the coupling is real, and it is chosen rather than inherited: [`MintError::refusal`] hands
/// back upstream's own enum and a caller classifies with exactly the precision the tokora it
/// compiled against has.
///
/// What the wrapper adds over returning `FinishError` bare is [`MintError::space`], the kind-space
/// name the caller passed. It is the only thing a runner shared by every dialect can say about
/// *whose* stream it was.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub struct MintError {
  space: &'static str,
  refusal: tokora::cst::FinishError,
}

impl MintError {
  /// The kind-space name passed to [`finish_root`] as `space` — the dialect the caller says
  /// emitted the refused stream.
  #[inline]
  pub const fn space(&self) -> &'static str {
    self.space
  }

  /// The substrate's own refusal, which is what classifies it.
  #[inline]
  pub const fn refusal(&self) -> tokora::cst::FinishError {
    self.refusal
  }
}

impl core::fmt::Display for MintError {
  fn fmt(&self, f: &mut core::fmt::Formatter<'_>) -> core::fmt::Result {
    write!(
      f,
      "the {} lossless event stream was refused: {}",
      self.space, self.refusal
    )
  }
}

// No `source`: that would need `FinishError: core::error::Error` to be true of every revision this
// crate may be compiled against, and the whole point of the type above is that the upstream enum
// moves. `Display` carries the refusal's own message instead, so nothing is lost to a reader.
impl core::error::Error for MintError {}

/// Materialize `cst` at `root` and collect its diagnostics, and the count of errors its emitter
/// refused past a ceiling on what it keeps.
///
/// The public materialiser for a [`Cst`] its caller built, and the fallible contract for one:
/// every refusal comes back as a [`MintError`]. Inside this crate its one caller is
/// `finish_parsed_root`, which the dialects' `test-support` `finish_root` wrappers reach. The
/// shipped doors and the per-production drivers do not come through here: both run the dialect's
/// generated `parse_lossless_document`, which materialises through `finish_parsed_root_with` and
/// returns a bare [`Parse`]. The materialization door names the root kind — it is NOT profile
/// data — and hands back the inner emitter, which is where the diagnostics live.
///
/// `space` is a `&'static str` argument rather than a [`KindSpace::NAME`](super::KindSpace::NAME)
/// lookup so this function needs no `KindSpace` bound at all; the caller already has the name.
/// [`MintError::space`] keeps naming the dialect, which is the one thing that made it useful.
///
/// # Why the partial door
///
/// The door is [`Cst::finish_partial`], not [`Cst::finish`], and the difference is exactly two
/// refusals: `finish` rejects an event stream that leaves a node open (`UnclosedNodes`) or leaves
/// a source byte covered by neither a committed token nor a recorded lexer-error diagnostic
/// (`UncoveredGap`); `finish_partial` closes the one and tiles the other as a `gap_kind` run.
/// **Both of those are reachable from ordinary input**, so under `finish` they were a panic on a
/// public entry point. `finish_parsed_root_with`, where the shipped doors materialise, calls
/// `finish_partial` for the same reason. The history, for context:
///
/// - When #57 was filed the nesting budget was the **lexer's** alone: every `{`, `[` and `(`
///   stepped the budget carried in the Logos `Extras`, nothing in this crate descended through
///   [`InputRef::descend`](tokora::InputRef::descend), and its ceiling was tokora's inherited,
///   general-purpose **500**. Both halves of that have since moved — see issue #61 for why an
///   inherited ceiling was not a ceiling, and [`crate::lossless::depth`] for why a pair-blind
///   lexer tally was not the parse's recursion. The lexer's counter is still there, still steps
///   on every delimiter, and is still what latches the boundary below; what it is no longer is
///   the only thing between a document and the stack.
/// - The bracket **past** the budget therefore fails its lex, and a resource-limit trip *latches a
///   poison boundary*: the scanner refuses to rebuild a lexer past that offset. No token and no
///   diagnostic can ever cover the tail, and the door's `skip_while` drain
///   cannot reach it either — that drain is the mechanism which otherwise guarantees coverage.
/// - So `finish` reported `UncoveredGap` and `parse_document` panicked, at 501 open brackets, for
///   input an IDE produces by typing. That was smear issue #57.
///
/// Under this door the same parse hands back a tree over every byte (`tree.text() == source`
/// still holds, the un-lexable tail tiled as gaps) plus the limit trip already on the diagnostic
/// channel, which is where a consumer routes on it.
///
/// # The trip ends the document, deliberately — smear issue #61's second half
///
/// The latch above is tokora's design and smear **keeps** it, which is a posture and therefore
/// owes a reason. The reason is what the boundary means: a depth trip is a *resource refusal*, not
/// a syntax error, and `poison_boundary` states exactly that — "no amount of further input will
/// fix this". Resuming past it would mean re-entering the same unbounded descent the budget exists
/// to stop, on a document that has already proved it goes there; a ceiling that is re-armed after
/// every trip bounds one region and not the parse.
///
/// The case against it is an IDE, where one over-deep region voiding the rest of the file is close
/// to the worst available behaviour, and #61 is right that lowering the ceiling from 500 to a
/// stack-derived number makes the latch that much easier to reach. Three measured facts are why it
/// is still the right posture:
///
/// - **It is not reachable by typing.** A trip needs more simultaneously open brackets than the
///   ceiling. The deepest GraphQL document in this repository — 472 fixtures, real-world subgraph
///   schemas included — reaches **11**. A file that trips is machine-generated or hostile.
/// - **The alternative is worse for the same consumer.** The tree still covers every byte and the
///   prefix is fully structured; a parse that refused the *whole* document on a depth trip would
///   give an IDE strictly less.
/// - **The syntactic door cannot express the question.** There the whole parse returns `Err`, so
///   there is no partial result for a latch to void. Keeping the two doors' answers the same is
///   what the acceptance-parity gate compares.
///
/// What the latch costs is that a consumer sees the trip as an ordinary error diagnostic on the
/// tripping bracket plus one opaque region, rather than as "this document is too deeply nested".
/// [`Diagnostic`] drops the typed payload at this boundary on purpose — that is what keeps
/// [`Parse`] lifetime-free — so distinguishing the two would be a change to the diagnostic
/// surface rather than to the latch, and it is recorded here as the residual it is.
///
/// # The parse-side budget ends the document too, and reaches the same tail the same way
///
/// The posture above is the *lexer's* trip. `crate::lossless::depth::descend` is the other
/// mechanism the same ceiling feeds, and until smear issue #169 it did not share the posture: it
/// reported and returned, the `Err` unwound the nest, and a root loop resynchronised and re-read
/// the abandoned tail one token at a time — 67 diagnostics for one refusal, growing with the
/// document. It *looked* correct only because the lexer's cheaper check normally trips first on a
/// well-formed document, which is an accident of two numbers being equal rather than a property
/// anything enforces.
///
/// **The refusal's tail arrives here as gaps, exactly as the lexer trip's does**, and for a
/// stronger reason than symmetry: tokora emits a diagnostic for every lexer error a scan crosses,
/// so any drain over an unparsed tail turns one refusal into one-plus-`n`. The lexer trip is
/// spared that by the poison boundary, which makes the tail unreachable; the parse-side refusal is
/// spared it by not reading the tail at all. Both therefore land on the partial door above, and
/// what it costs — an opaque region rather than committed tokens — is the same cost, recorded once
/// in `Why the partial door`. `descend`'s `The refusal ends the document` note carries the repair
/// and where the terminal state lives.
///
/// Nothing else is relaxed. Balance underflow, close identity, retro-wrap integrity, kind
/// hygiene, span discipline and the token-channel wall are enforced identically through both
/// doors, so a stream-class [`MintError`] below still reports a genuine sink bug — and it names
/// the [`FinishError`](tokora::cst::FinishError) it refused, because a message that dropped it made
/// #57 diagnosable only by patching this line.
///
/// The widening costs nothing for input that already worked: gap **placement** differs between
/// the two doors only for a run that trails no committed token, and only when the stream is
/// unbalanced — a shape `finish` refuses outright rather than places differently.
///
/// # What downstream assumes about a [`Parse`], and what this door does not promise
///
/// This is `pub`, and it is the only route to a [`Parse`] that does not go through one of this
/// crate's parsers. That is deliberate — a dialect built on `tokora` outside this crate needs a way
/// to finish its own event stream — but it means **a `Parse` is not evidence that a parser produced
/// it**, and several consumers were written as though it were. al8n/smear#198's twenty-third round
/// found the first of them; the rest are recorded here rather than repaired, because deciding what
/// this door should promise is a design question and not a bug fix.
///
/// - **Bytes do not bound structure.** A balanced pair of zero-width nodes adds elements and no
///   text, so an empty source can carry an arbitrarily large tree. A consumer pricing a walk from
///   `source.len()` charges one unit and does unbounded work. A dialect's verified-pair type now
///   carries its own element count for exactly this reason; anything else that sizes work from a
///   length is making the same assumption.
/// - **Depth is not bounded by the lexer's ceiling.** **Four** green-tree walks in
///   `crate::lossless::project` recursed — `verify_source_at`, `verify_source_counted`,
///   `reject_holes`, and the mutually recursive `node_extent`/`extent_of` pair — and each rested on
///   a comment naming the lexer's `MAX_NESTING_DEPTH` as the bound on the tree's depth. A minted
///   stream honours no such ceiling.
///
///   Each carried a counter and refused at
///   [`MAX_GREEN_DEPTH`](crate::lossless::project::MAX_GREEN_DEPTH), which was called safe on any
///   tree and was not: a counter bounds a depth and the frames were the host's, so a walk on a
///   thread too small to hold the ceiling aborted before reaching the refusal. **None of the four
///   spends a native frame per level now**, so the refusal is reached on any stack. Three halves of
///   the problem were listed here as still open; one of them has since been closed, and each is
///   named below with which:
///
///   - **Construction.** The over-deep tree is built by `finish_partial`, from events already
///     recorded in the `Cst` this function is handed. There is nothing *here* to inspect and no way
///     to refuse before the tree exists — [`Cst`] publishes no depth, no event count and no event
///     access, and `finish_partial` consumes it by value — so the check belongs upstream, in the
///     builder that sees the events as they arrive.
///
///     **Upstream makes it, and this door forwards the refusal as a value.** tokora gates the
///     one replay-walk door that pushes a builder node and answers a typed refusal, which arrives
///     here as [`MintError`]. This function does not assert that a refusal means a malformed
///     stream: a depth refusal is a well-formed tree nobody could dispose of, which is a different
///     mistake with a different remedy, and the caller is the one who can tell them apart.
///
///     **The forwarding is only as good as the release it is compiled against.** The requirement
///     is `tokora = "0.13.2"` and no lock is committed, so the ceiling is whatever the resolved
///     `0.13` release enforces; 0.13.1 refuses past `MAX_TREE_DEPTH` (1024) with
///     `FinishError::TooDeep`. That is the dependency edge's residual rather than this door's.
///   - **Destruction.** `rowan` drops a green tree recursively, so a tree deep enough to overflow
///     is a crash in its own destructor. That is reachable through `rowan`'s public builder without
///     this crate being involved at all, and no guard placed after materialisation can help: the
///     value's mere existence is the hazard. Refusing at the open that would cross the ceiling is
///     what makes the difference — the tree the failing call drops is one at or under it — and
///     that is upstream's to do, for the same reason construction is.
///   - **Projection.** What the four walks above *gate* is the dialect projection's own node
///     dispatch. It was a native recursion with no counter of its own, bounded only by
///     `MAX_GREEN_DEPTH` being small enough — and in an unoptimised build it was not: on a 2 MiB
///     thread it descended 514 green levels and aborted at 516, which is exactly what the doors
///     produce at the lexer's `HARD_MAX`. **That half is closed.** The four cycles it recursed
///     through are worklists now (al8n/smear#201), so the dispatch spends no native frame per
///     level either and the ceiling it inherits from the walks above is a bound on heap rather
///     than a wish about stack.
///
///   So the honest statement of this entry is that **neither the walks nor the projection behind
///   them spends native stack, construction is bounded by whatever substrate revision is resolved,
///   and `rowan`'s own builder — and its destructor — are bounded by nothing this crate can
///   reach**. Of the three halves listed here the first is upstream's, the second is `rowan`'s and
///   the third is closed.
///
///   The first version of this list said *three* walks and did not mention either lifecycle half.
///   That is worth recording where it happened: a general claim written without enumerating what it
///   ranges over is this workspace's most repeated defect, and this is the instance where the
///   incomplete enumeration **was itself the deliverable**. al8n/smear#198.
/// - **`has_errors` and `diagnostics` are whatever the stream said.** A minted parse can report a
///   clean document it did not parse, so a consumer using them as a precondition is trusting the
///   caller.
/// - **Kind placement is checked, not assumed.** A dialect's projection matches on its own kind
///   enum and answers `UnexpectedChild` or `MissingChild` for a shape it does not expect, so an
///   arbitrary tree is *refused* rather than misread. This one is already safe and is listed so the
///   list is not read as "everything here is broken".
///
/// What is **not** in question is memory safety: every walk above is safe Rust over a green tree,
/// and the failure modes are a stack overflow and an unpriced walk, not corruption.
///
/// # Errors
///
/// [`MintError`] when the substrate refuses to materialise the recorded stream — for the stream,
/// depth, source or root-kind reasons [`MintError`]'s own page lists — which its own
/// [`FinishError`](tokora::cst::FinishError) classifies. This function does not panic on a
/// refusal: a safe public function that aborted its caller's process could not be the way a caller
/// learns its own event stream, buffer or root kind was rejected.
pub fn finish_root<'inp, L, Lx, Em>(
  cst: Cst<'inp, Lx, Em>,
  root: u16,
  space: &'static str,
) -> Result<Parse<L>, MintError>
where
  L: rowan_0_17::Language,
  Lx: Lexer<'inp>,
  // The two clauses the materialization door itself carries. Neither is implied by `Lexer<'inp>`:
  // the sink
  // slices the *source* to build green tokens, and it stores offsets as `u32` because a rowan
  // green tree does. They are restated rather than hidden behind a helper trait because they are
  // upstream's requirement, not this module's, and a reader chasing a failure at a dialect's
  // `finish_root` should land on the same two names tokora reports.
  Lx::Source: tokora::cst::CstText,
  Lx::Offset: TryInto<u32>,
  Em: DiagnosticSource,
{
  // `finish_partial`, NOT `finish`. See this function's `Why the partial door` note.
  let (green, emitter) = cst.finish_partial(root);
  // The emitter is dropped on the refusal path on purpose. Its diagnostics describe a parse whose
  // tree does not exist, and there is no `Parse` to hang them on; a caller whose stream was
  // refused has a stream to fix, not diagnostics to route.
  let green = green.map_err(|refusal| MintError { space, refusal })?;

  let refused = emitter.refused_errors();
  let diagnostics = emitter.collect_diagnostics();
  Ok(Parse::from_parts(green, diagnostics, refused))
}

/// [`finish_root`] with the refusal turned into a panic, for a [`Cst`] this crate built itself.
///
/// **The `test_support` probes' path, and nothing else's.** Its only callers are the two dialects'
/// `test-support` `finish_root` wrappers, and theirs are the `test_support` probes. A shipped door
/// and a per-production driver materialise through [`finish_parsed_root_with`] instead, and that
/// function's `# Panics` section is where the refusals a caller's own buffer can still reach are
/// named.
///
/// # Panics
///
/// If the substrate refuses the stream, which no *production* in this crate can make it do — the
/// probes are not productions, and one of them does so on purpose (below). The depth refusal in
/// particular cannot come from a production, and the reason is three numbers rather than a wish:
///
/// - Every lossless door installs `min(requested, HARD_MAX)` as the parse's recursion budget, or
///   GraphQLx's a lower maximum of its own, so no parse this crate performs holds more than the
///   lexer's `HARD_MAX` brackets open.
/// - The deepest **clean** tree a shipped production materialises at that maximum is **771** green
///   levels: an object, a typed object or a map chain inside a GraphQLx `const { … }` block, three
///   levels a bracket since every member there is an expression node, `WORST_DOOR_GREEN_TREE` in
///   `crate::lossless::project`, whose tables record every clean shape at a `HARD_MAX` ceiling.
///   Outside a block a typed-object chain reaches 517, an object-value chain 516 and a selection
///   chain 515. A tree a recovery builds can be deeper: inside a block, a `{` where a type argument
///   should stand is read as an object inside an `Error`, 3.5 levels a bracket, about 900 at
///   `HARD_MAX`'s 256 and about 340 at GraphQLx's own wall (counted from the productions, not run).
///   What bounds a recovered tree is `GREEN_LEVELS_PER_BRACKET`, four a bracket, and not 771.
/// - tokora's tree ceiling, `MAX_TREE_DEPTH`, is 1024 in 0.11.0 — above 771, and above that path's
///   900.
///
/// So the claim is that the deepest tree a door produces clears the substrate's ceiling, not that
/// a refusal "cannot happen". tokora refuses an open when its frame stack already holds the
/// ceiling's worth of frames, so should a substrate ceiling ever drop below 900, or a door stop
/// clamping to `HARD_MAX`, a shipped production's stream could be refused, and it would panic at
/// [`finish_parsed_root_with`], where productions materialise, with the substrate's `TooDeep`
/// message — which names the ceiling — in the panic.
///
/// Other refusals are reachable here, deliberately: a dialect's `test_support` probe severs the
/// token channel to prove the `space` argument is threaded rather than assumed. That is why the
/// message below reports the refusal it got rather than naming a cause.
///
/// `HARD_MAX` is the lexer crate's, and this module does not name it: the substrate is generic
/// over `L: Lexer`, and `crate::lossless::project::MAX_DOOR_BRACKETS` is the affordance it states
/// instead — the crate root asserts the two against each other.
// Gated on having a caller. `rowan` alone compiles this module with neither dialect, and the two
// dialect runners are the only callers, so without this the one configuration that builds the
// substrate without a dialect reports dead code — which `-D warnings` turns into a failure of a
// leg nothing else in this file exercises.
//
// A SECOND ATTRIBUTE ABOVE THE SANCTIONED ONE, and only one of each. This item's only callers are
// the two dialects' `finish_root` wrappers, and those exist only under `test-support` — so its
// live set is `test-support AND a dialect`. That conjunction cannot be written as one
// `all(…)` here: gate 6 admits exactly one dialect-facing cfg spelling in this directory and a
// compound one containing `graphql` is an offender. Stacked `#[cfg]`s are the same conjunction
// with each line legal on its own — and they have to be stacked ONCE each, because rustc quietly
// conjoins a repeated attribute while clippy's `duplicated_attributes` reds the job.
#[cfg(feature = "test-support")]
#[cfg(any(feature = "graphql", feature = "graphqlx"))]
pub(crate) fn finish_parsed_root<'inp, L, Lx, Em>(
  cst: Cst<'inp, Lx, Em>,
  root: u16,
  space: &'static str,
) -> Parse<L>
where
  L: rowan_0_17::Language,
  Lx: Lexer<'inp>,
  Lx::Source: tokora::cst::CstText,
  Lx::Offset: TryInto<u32>,
  Em: DiagnosticSource,
{
  finish_root(cst, root, space).unwrap_or_else(|refused| {
    panic!(
      "{refused}. No production in this crate emits a stream this door refuses, and depth in \
       particular cannot: every lossless door clamps its recursion budget to a bracket ceiling the \
       crate root asserts is at most MAX_DOOR_BRACKETS = {}, and a chain at that maximum \
       materialises fewer green levels than MAX_GREEN_DEPTH = {}",
      crate::lossless::project::MAX_DOOR_BRACKETS,
      crate::lossless::project::MAX_GREEN_DEPTH,
    )
  })
}

/// [`finish_parsed_root`], with the **door's** verdict on the token budget applied to the log.
///
/// # Panics, and this is the one every shipped parse goes through
///
/// Every public door materialises here, and so does every `lossless_drivers!` driver — the dialect
/// `finish_root` wrappers are the `test_support` probes' path, not this one — so the refusal this
/// function unwraps is the refusal a caller can actually meet.
///
/// Its message asserts that no *production* in this crate emits a stream the substrate refuses,
/// and that is true. It is not the same as "this cannot fire". `rowan` addresses text with `u32`,
/// so tokora's replay converts the source length with `u32::try_from` before it walks anything and
/// answers `FinishError::OffsetOverflow { index: 0 }` past
/// [`Refused::MAX_SOURCE_LEN`](super::Refused::MAX_SOURCE_LEN). No production is involved: it is a
/// property of the buffer the caller handed in.
///
/// A `_from` sibling classifies that before it scans and answers
/// [`Refused::SourceTooLong`](super::Refused::SourceTooLong). A concrete `&str` door cannot — it
/// returns a bare `Parse` and has nowhere to put a refusal — so an over-length `&str` reaches this
/// line and panics — the precondition each dialect's `parse_document` page documents for every
/// concrete door.
///
/// # Why a finished parse is normalised rather than trusted — smear issue #193, Codex round 7
///
/// Rounds 4 to 7 each closed one way for in-crate code to obtain the *capability* to report: the
/// token, the emitter, the error container, the door itself. Round 7's finding is a different
/// question and it does not yield to the same answer. The door hands the grammar an
/// [`InputRef`](tokora::InputRef); `InputRef::emit_error` is public; the dialect's error container
/// can construct its own budget variant. So a composed root can catch the terminal value a nested
/// `drain_unless_stopped` handed it and **emit** it while recovering — two surviving reports — or
/// emit one with no refusal at all and mark a complete parse as truncated. Fencing construction
/// has no next fence here, because the grammar is writing the same channel the door writes.
///
/// What ends it is deciding rather than fencing. The budget variant belongs to the **door**: it is
/// the only party that knows whether *this input's* durable tally refused, and it knows it after
/// every root has run. So this function drops every budget diagnostic the log contains — whoever
/// put it there — and appends the door's own if the door has one. The grammar's emissions become
/// **inputs** to the decision rather than peers of it, and there is no further door to widen,
/// because there is nothing left to reach: a root can still call `emit_error`, and what it emits
/// on this channel is simply not what the output says.
///
/// **What is dropped is dropped by design.** A grammar-emitted budget refusal is not a diagnostic
/// the grammar is entitled to make. A root that wants to end the document on one returns the stop
/// value `drain_unless_stopped` handed it; that path is untouched and is how a refusal reaches a
/// caller as an *outcome*. Only the *report* is the door's.
///
/// `retains` recognises the dialect's own variant because that is a dialect fact, and it decides at
/// the **member** rather than at the payload — see
/// [`collect_diagnostics_retaining`](DiagnosticSource::collect_diagnostics_retaining) for the
/// mixed-container defect that granularity closes. What is here is the ordering: classify while the
/// typed payload is still in hand, then append, so the door's report is last and is the only one of
/// its kind.
///
/// **`append_error_at` is a span, not a `Diagnostic`.** Round 8's fold narrowed it: a caller says
/// *there was a refusal, here*, and this module decides what that looks like in a `Parse`. Both
/// constructors it needs are private to this file now, so there is no `Diagnostic` any other module
/// can build and none it can put anywhere.
///
/// # The hand-over
///
/// `visit` is lent the span and the typed payload of each **error** record the finished parse
/// keeps, in emission order, while the emitter that owns the payloads is alive: this function is
/// the only place it is, between `finish_partial` and the projection that drops every payload. It
/// is called by the same pass that projects, for a record `retains` has just kept, so a payload is
/// lent exactly when the `Parse` gets an error-severity diagnostic for it. A warning's payload and
/// a recovery hole, which has none, are never lent. `visit` reads and cannot change what the
/// `Parse` says: it is handed shared borrows, after every root has run.
///
/// It is `pub(crate)` and cannot be less, because its one caller is a macro expansion that lands in
/// a dialect module. What that costs is bounded by the fold above it: the dialect door finishes its
/// own `Cst` and returns a [`Parse`], so no `Cst` of a shipped parse is ever in a caller's hands to
/// finish a second time or to finish with a span the parse did not earn. An in-crate caller can
/// still build its own `Cst` the way the `test_support` probes do, through tokora's
/// `parse_lossless`, and finish it however it likes —
/// and that is a lie about a parse it owns, which is the same answer the door's own
/// `Nesting it is not a forgery` note gives.
#[cfg(any(feature = "graphql", feature = "graphqlx"))]
pub(crate) fn finish_parsed_root_with<'inp, L, Lx, Em>(
  cst: Cst<'inp, Lx, Em>,
  root: u16,
  space: &'static str,
  retains: impl Fn(&Em::Payload) -> bool,
  visit: impl FnMut(SimpleSpan, &Em::Payload),
  append_error_at: Option<core::ops::Range<usize>>,
) -> Parse<L>
where
  L: rowan_0_17::Language,
  Lx: Lexer<'inp>,
  Lx::Source: tokora::cst::CstText,
  Lx::Offset: TryInto<u32>,
  Em: DiagnosticSource,
{
  // `finish_partial`, NOT `finish`, and the refusal path drops the emitter — both for the reasons
  // `finish_root` gives.
  let (green, emitter) = cst.finish_partial(root);
  let green = green.unwrap_or_else(|refusal| {
    panic!(
      "{}. No production in this crate emits a stream this door refuses",
      MintError { space, refusal }
    )
  });

  let mut diagnostics = emitter.collect_diagnostics_retaining(retains, visit);
  diagnostics.extend(append_error_at.map(Diagnostic::error_at));

  Parse::from_parts(green, diagnostics, emitter.refused_errors())
}

/// The emitter half of a lossless context, reduced to what the two finishing functions ask of it:
/// [`finish_root`] the projection, `finish_parsed_root_with` the projection with the door's
/// variant classified out, and both the count of errors the emitter refused past a ceiling on
/// what it keeps.
///
/// # Why a trait rather than naming `Verbose<Err, SimpleSpan, Brand>`
///
/// `Verbose`'s error parameter is the dialect's own error container, and its brand parameter is
/// the dialect's grammar marker, so naming the concrete emitter here would put two dialect types
/// into this module's signature — the Lego rule's exact prohibition. Naming them as *parameters*
/// instead (`Verbose<Err, SimpleSpan, Brand>` with `Err` and `Brand` free) is worse in a subtler
/// way: it pins the emitter's shape, so a dialect that ever needed a different recording emitter
/// could not use the shared runner at all.
///
/// Three methods. Two are the projection `Parse` needs — one of them filtered by a classifier the
/// caller supplies, and lending each error payload it keeps to a visitor on the way — and the
/// third is the count of errors the emitter refused, which no projection holds. The blanket impl
/// below covers `Verbose` for every error and brand, so no dialect writes an impl.
pub trait DiagnosticSource {
  /// The **typed** payload this emitter records, before the projection below throws it away.
  ///
  /// An associated type rather than a parameter on the trait, and that is the distinction the
  /// note above draws: it names no dialect and pins no emitter shape — it says only that an
  /// emitter has one payload type and that a caller who knows which dialect it is standing in may
  /// ask about it. [`collect_diagnostics_retaining`](Self::collect_diagnostics_retaining) is the
  /// one caller, and it exists because the **door** — not the grammar — decides what a finished
  /// parse says about the token budget, and because the door is where a payload can still be lent.
  type Payload;

  /// Project every recorded diagnostic into the owned, source-independent form.
  fn collect_diagnostics(&self) -> std::vec::Vec<Diagnostic>;

  /// The same projection, minus every diagnostic whose payload has nothing left to say once the
  /// door's own variant is taken out of it; and, on the way, the hand-over: `visit` is lent the
  /// span and the payload of each record that is kept at error severity, in emission order.
  ///
  /// # One classification, read once
  ///
  /// `visit` is called by the pass that projects, for a record `retains` has just kept, and for no
  /// other. So "this error is in the finished parse" and "this error was lent" are one decision
  /// and cannot come apart: a payload is lent exactly when a [`Diagnostic`] of
  /// [`Severity::Error`] is projected from it. A record the classifier drops is not lent. A
  /// warning's payload is projected and not lent, and a recovery hole has no payload to lend.
  ///
  /// `retains` is the dialect's, because the variant it recognises is the dialect's: it answers
  /// *does this payload hold any member that is not the door's*. What the substrate contributes is
  /// that the question is asked **while the typed payload is still in hand** — after
  /// [`collect_diagnostics`](Self::collect_diagnostics) there is nothing left to ask, since a
  /// projected [`Diagnostic`] is a span, a severity and a skip count and a budget refusal is not
  /// distinguishable from any other zero-width error by those three.
  ///
  /// # At the MEMBER, not the payload — smear issue #193, Codex round 8
  ///
  /// This took a `drop: impl Fn(&Payload) -> bool` for one round and threw the **whole payload**
  /// away when it answered `true`. Both dialects' payloads are `Vec`-backed multi-error containers,
  /// so one `emit_error` can carry `[TokenBudgetExhausted, FloatOverflow]` — and with no refusal to
  /// replace it, the ordinary error vanished and `Parse::has_errors()` went `false` on a document
  /// that had one. A document with a real error reported as clean is the consequence that matters;
  /// the round that added the filter had already written that it "must remove only that variant",
  /// and payload granularity is not that.
  ///
  /// The granularity is a fact about who owns what. **The container is the grammar's unit of
  /// emission and the variant is the door's** — a root chooses what to put in one `Spanned`, and
  /// only one member of it is the door's to take away. So a payload that is *nothing but* the
  /// door's variant is dropped, and a payload with anything else in it is kept and projected
  /// exactly as before.
  ///
  /// **An EMPTY payload is kept**, and that is round 9's own correction rather than a detail. Both
  /// dialect containers implement `Default`, tokora records whatever payload it is handed, and
  /// `any` over an empty `Vec` is `false` — so `Errors::default()` read as "nothing but the door's
  /// variant" and the record vanished, taking `has_errors()` with it when no refusal replaced it.
  /// An empty container holds no member of the door's, so there is nothing for the door to take
  /// away and the classifier says keep. Every dialect closure spells `is_empty() || any(…)` for
  /// that reason, and it applies to the **warning** channel exactly as to the error one: a payload
  /// is a payload, and [`collect_diagnostics`](Self::collect_diagnostics) projects both.
  ///
  /// # Why a classifier and not a mutating prune
  ///
  /// Measured against tokora 0.10: [`Verbose`](tokora::emitter::Verbose) publishes payloads by
  /// reference only — `diagnostics()`, `errors()`, `warnings()` and `skipped_regions()` all take
  /// `&self`, and there is no owned, draining or `&mut` form. A prune that actually removed the
  /// members would therefore have to clone each payload to have something to mutate, and the
  /// mutation would then be **discarded**: the projection below keeps no payload at all, and
  /// `severity` comes from the emitter's channel rather than from any member, so removing one
  /// cannot change what a [`Diagnostic`] says. A clone whose result nothing reads is a classifier
  /// with a cost, so this is the classifier.
  fn collect_diagnostics_retaining(
    &self,
    retains: impl Fn(&Self::Payload) -> bool,
    visit: impl FnMut(SimpleSpan, &Self::Payload),
  ) -> std::vec::Vec<Diagnostic>;

  /// How many error emissions the emitter refused past a ceiling on what it keeps: counted, and
  /// not kept, so no projection of this trait holds a diagnostic for them.
  ///
  /// Every implementation answers it, and an emitter with no such ceiling answers 0. The two
  /// finishing functions carry it into the [`Parse`] they build, whose
  /// [`refused_errors`](Parse::refused_errors) answers it and whose
  /// [`has_errors`](Parse::has_errors) reads it.
  fn refused_errors(&self) -> usize;
}

impl<Err, Brand: ?Sized> DiagnosticSource
  for tokora::emitter::Verbose<Err, tokora::SimpleSpan, Brand>
{
  type Payload = Err;

  fn collect_diagnostics(&self) -> std::vec::Vec<Diagnostic> {
    self.collect_diagnostics_retaining(|_| true, |_, _| {})
  }

  fn collect_diagnostics_retaining(
    &self,
    retains: impl Fn(&Self::Payload) -> bool,
    mut visit: impl FnMut(SimpleSpan, &Self::Payload),
  ) -> std::vec::Vec<Diagnostic> {
    // `Verbose` exposes `diagnostics()` and nothing else — there is no `errors()` and no
    // `warnings()`. Each item carries `span()`, `labels()`, `kind()`, `severity()`, `payload()`.
    //
    // A RECOVERY HOLE HAS NO PAYLOAD and is therefore never dropped: `payload()` is `None` for
    // `SkippedRegion`, and `is_none_or` keeps it. That is the right answer and not an accident of
    // the combinator — a hole is the sink's own record of skipped tokens, not something a grammar
    // could have forged into the channel this filter is about.
    //
    // THE HAND-OVER SITS BEHIND THE FILTER, so it sees the records the projection below sees and
    // no other; and it matches on the ERROR channel alone, which is what leaves a warning's payload
    // and a hole unlent.
    self
      .diagnostics()
      .filter(|d| d.payload().is_none_or(&retains))
      .inspect(|d| {
        if let tokora::emitter::DiagnosticKind::Error(payload) = d.kind() {
          visit(*d.span(), payload);
        }
      })
      .map(|d| Diagnostic {
        span: d.span().start()..d.span().end(),
        severity: d.severity(),
        skipped_tokens: match d.kind() {
          tokora::emitter::DiagnosticKind::SkippedRegion(n) => Some(n),
          _ => None,
        },
      })
      .collect()
  }

  fn refused_errors(&self) -> usize {
    // The inherent function, named by its path: this trait's method has its name.
    tokora::emitter::Verbose::refused_errors(self)
  }
}
