//! The contract exemptions, as data with a reason on every one of them.
//!
//! Same shape and same guards as `crate::exempt`, and for the same argument: an omission is
//! invisible, so a type that does not answer the contract is *recorded* here — printed on every
//! run, argued for in writing, and failing the run if the argument is missing — rather than
//! quietly absent from a check.
//!
//! # What the four kinds mean
//!
//! [`Kind::Aggregate`] and [`Kind::Verdict`] are the two al8n/smear#126's design names: "never by
//! aggregates or verdicts". An aggregate holds diagnostics and is not one, so it must say which
//! element answers, and the census then requires that element to be a contract row — an aggregate
//! of an exempt type answers nothing, and the chain reads fine one record at a time. A verdict is
//! not a diagnostic either: it says *that* something failed, and the diagnostics that say what
//! went somewhere else, usually to a sink.
//!
//! [`Kind::Unresolved`] is the design's other half — "implemented by the resolved views". A
//! diagnostic whose spans and symbols mean nothing without the schema they index cannot answer on
//! its own; the value that pairs the two can, and this record names it.
//!
//! [`Kind::Tracked`] is a family that has not joined the contract and is expected to. Every one of
//! them today is al8n/smear#126's, and each must name its issue, so it is debt with a home rather
//! than debt with an excuse. One of that issue's phases is represented: **phase D**, the §7 writer
//! and proto's adoption of the contract, which the issue sequences *strictly after*
//! `feat/proto-execute-query` merges. That ordering is not this table's — it records it.
//!
//! **Phase E, the parser and lexer families, closed with one decision.** Every draft §2 refusal,
//! lexical and grammatical, answers under one code family, `smear::syntax`, through one fieldless
//! `SyntaxErrorKind`: draft §2 defines both layers as "the document is not GraphQL", a client
//! cannot act differently on which layer refused, and which one did is an implementation detail a
//! code has to outlive. So each dialect's `LexerError` and parser `Error` are contract rows, and
//! what this table keeps of the phase is their containers, their components, the projections that
//! name them, and four refusals that are about a value the caller built rather than a document.
//!
//! [`Kind::NotDiagnostic`] is a type named like an error that is not one a consumer is handed to
//! explain a document: the name pattern misfiring, a wire entry such as `proto::RequestError`, or a
//! component — a lexer's string or number refusal — that reaches a consumer only inside the
//! contract row that answers for it. It is counted separately in the run's own output, because a
//! component recorded here is a part of the surface that answers through something else, and that
//! is worth a number somebody can read.

use crate::exempt::reason_problems;

#[derive(Clone, Copy, PartialEq, Eq, Debug)]
pub enum Kind {
  /// A collection whose elements are the diagnostics. Must name the element type.
  Aggregate,
  /// An outcome rather than a diagnostic: it reports *that* something failed, and the values that
  /// say what went to a sink or to an accessor.
  Verdict,
  /// A diagnostic that cannot answer alone. Must name the resolved view that can.
  Unresolved,
  /// A family that owes the contract and has not paid yet. Must name its issue.
  Tracked,
  /// The name pattern misfired: not an error a consumer is handed at all.
  NotDiagnostic,
}

/// One type recorded as not answering [`Diagnose`](super::TRAIT).
#[derive(Clone, Copy)]
pub struct Exemption {
  /// The path a consumer names the type by, exactly as the census prints it.
  ///
  /// The path and not the ident: this crate declares `LexerError`, `FloatError`, `Errors` and
  /// `Diagnostic` twice each, and a table keyed by name would record one of every pair and
  /// quietly exempt the other.
  pub path: &'static str,
  pub kind: Kind,
  /// What answers instead, by its own path. Required for [`Kind::Aggregate`] and
  /// [`Kind::Unresolved`], forbidden elsewhere, and required to be a contract row.
  pub element: Option<&'static str>,
  /// The issue that owns it. Required for [`Kind::Tracked`], forbidden elsewhere.
  pub issue: Option<u32>,
  pub reason: &'static str,
}

/// The lexer's components: a string, Unicode-escape or number refusal inside a lexer error.
const LEXER_COMPONENT: &str = "A part of a draft §2 lexical refusal rather than a refusal on its \
   own. It reaches a consumer only inside a dialect's `LexerErrorData`, and that dialect's \
   `LexerError` is the diagnostic that answers for it: a contract row, carrying the span this value \
   does not and the `smear::syntax` code this value's own `kind()` maps to. Answering the contract \
   here as well would give one refusal two primary locations and two diagnostics where a renderer \
   should draw one.";

/// The projections a production names its error by, which are the caller's context's error.
const ERROR_OF_PROJECTION: &str = "An `ErrorOf<…>` projection: the error type of whichever parse \
   context the caller chose, so it names no type of its own and nothing can be asserted of it \
   generically. Over this dialect's own container it is `Errors`, an aggregate of the dialect's \
   `Error`, which is a contract row; over a caller's container it is the caller's type, which this \
   crate cannot make answer. A `Diagnose` claim here would be a claim about every context anyone \
   could write.";

/// Every type the D1 inventory finds that does not answer the contract, each with its argument.
///
/// It is long, and most of it is the draft §2 surface: the containers, components and projections
/// around the contract rows each dialect's syntax errors answer through. The rows it does *not*
/// cover are the contract rows themselves, and D2 proves those with the compiler.
///
/// The counts are deliberately not written out here. The run's own summary line is the first place
/// in the repository that states how many there are, and it recomputes them; a pair copied into a
/// comment goes stale on the next public type anybody adds, as the pair that used to be here had —
/// it read thirty-two where the run printed thirty. `crate::exempt`'s misfire group records the
/// same lesson about the same kind of sentence.
// SPELL A PATH AT THE MODULE THAT DECLARES THE TYPE, not at a re-export of it. `syn` cannot follow
// `pub use crate::schema;` from the `graphql` root into the schema root, which is mounted on its
// own, so since the split the canonical path a mounted root produces is the DECLARING module's —
// `smear::validator::schema::SchemaErrors`, not the `smear::validator::SchemaErrors` that
// `validator/mod.rs` also publishes. Both are real paths for a consumer; only one is the one this
// table matches on. The split moved two entries this way and the table said so on the same run,
// which is what it is for.
pub const EXEMPTIONS: &[Exemption] = &[
  // ── Aggregates: the elements answer ──────────────────────────────────────────────────────────
  Exemption {
    path: "smear::validator::schema::SchemaErrors",
    kind: Kind::Aggregate,
    element: Some("smear::validator::schema::SchemaError"),
    issue: None,
    reason: "The `Vec<SchemaError>` a refused build hands back, with the interning arena those \
             errors' symbols index. A collection is not a diagnostic — it has no code, no primary \
             span and no severity of its own — and the design says so: implemented by the \
             resolved views, never by aggregates. Its elements are `SchemaError`, which is a \
             contract row and which D2 asserts.",
  },
  Exemption {
    path: "smear::analysis::graphqlx::Diagnostics",
    kind: Kind::Aggregate,
    element: Some("smear::analysis::graphqlx::Diagnostic"),
    issue: None,
    reason: "The ordered list of what an analysis or a lowering reports, which a refused lowering \
             hands back. A collection is not a diagnostic — it has no code, no primary span and no \
             severity of its own, and one may be empty — and its elements are `Diagnostic`, which \
             is a contract row and which D2 asserts.",
  },
  // ── Unresolved: the resolved view answers ────────────────────────────────────────────────────
  Exemption {
    path: "smear::validator::Diagnostic",
    kind: Kind::Unresolved,
    element: Some("smear::validator::DiagnosticDisplay"),
    issue: None,
    reason: "A draft §5 diagnostic holds a `Rule`, spans and a `Context` of interned `Sym`s, and a \
             `Sym` is an index into one particular `Schema`. On its own it cannot render its own \
             message, so it cannot satisfy the `Display` supertrait meaningfully and cannot answer \
             `primary_label` at all. `Diagnostic::display(schema)` pairs the two, and that pair is \
             what implements the contract — which is the design's rule, not an exception to it.",
  },
  // ── Verdicts: an outcome, carrying or counting the diagnostics rather than being one ─────────
  Exemption {
    path: "smear::validator::Invalid",
    kind: Kind::Verdict,
    element: None,
    issue: None,
    reason: "The verdict of a failed executable validation: how many diagnostics were emitted, \
             whether the sink stopped early, whether a budget refused the document. The \
             diagnostics themselves went to the sink and never enter this value, so there is no \
             code to answer and no span to point at — asking it for a primary location would mean \
             inventing one for a counter.",
  },
  // ── §7.1.7 `extensions`: two refusals that hand the caller's value back ──────────────────────
  Exemption {
    path: "smear::proto::SetExtensionsError",
    kind: Kind::Verdict,
    element: None,
    issue: None,
    reason: "Why `Executor::set_extensions` refused an `extensions` map, and the map itself, \
             returned through `into_extensions` so a refusal cannot close a handle the driver still \
             owns. It is not a diagnostic about the *document*: all three refusals are properties of \
             the call — no operation is running, the response has already been delivered, or the map \
             is over this executor's ceilings — so there is no source position to point at and no \
             response path to carry. Unlike `proto::StartError` it is not even a draft §6.1 request \
             error; nothing about it ever reaches a §7 response, because the whole point of the \
             refusal is that nothing will.",
  },
  Exemption {
    path: "smear::proto::Full",
    kind: Kind::Verdict,
    element: None,
    issue: None,
    reason: "Which of the two §7.1.7 extension ceilings refused an insert, and the driver's value \
             handed back unconsumed. The same argument as `SetExtensionsError` and one step \
             smaller: a ceiling refusing is an outcome about a container the service is filling, \
             with no document behind it to have a span in. `Ceiling::field` names the `Limits` field \
             that refused, which is the machine-readable part a code would otherwise have carried.",
  },
  Exemption {
    path: "smear::proto::SourceEventError",
    kind: Kind::Verdict,
    element: None,
    issue: None,
    reason: "Why `Executor::handle_source_event` refused a draft §6.2.3.2 source event, and the \
             event itself, returned through `into_value` so a refusal cannot close a handle the \
             driver still owns. The same argument as `SetExtensionsError`, whose two lifecycle \
             variants these two are the subscription's: no response stream is open, or the \
             previous event's execution result has not been taken. Both are properties of the \
             *call* — of where the machine is, not of anything in the document — so there is no \
             source position to point at and no response path to carry, and neither ever reaches a \
             §7 response, because the point of the refusal is that the event does not. \
             `Executor::response_stream` names the state that refused, which is the \
             machine-readable part a code would otherwise have carried, and the remedy: drain the \
             result, or stop pushing.",
  },
  Exemption {
    path: "smear::proto::TooLarge",
    kind: Kind::Verdict,
    element: None,
    issue: None,
    reason: "Which of the two §7.1.7 extension ceilings refused a whole map on its way into a \
             draft §7.1.3 request error result, and the map handed back so a refusal cannot close \
             a handle the driver still owns. Same argument as `Full`, one level up: `Full` is an \
             insert refused and this is an attach refused, and neither has a document behind it to \
             have a span in — the map is the *service's* own, built after execution was declined. \
             The value it is refused by happens to be a §7 response, and that changes nothing: \
             this refusal never reaches one, because the whole point is that the map does not. \
             `Ceiling::field` names the `Limits` field that refused, which is the machine-readable \
             part a code would otherwise have carried.",
  },
  Exemption {
    path: "smear::proto::RefusedEntry",
    kind: Kind::Verdict,
    element: None,
    issue: None,
    reason: "Which ceiling refused a driver's request error entry on its way into a draft §7.1.3 \
             request error result, and the entry handed back so a refusal cannot close a handle \
             its `extensions` map still holds. The same argument as `TooLarge`, one level up: \
             `TooLarge` is a map refused and this is an entry refused, and neither has a document \
             behind it to have a span in — the refusal is about the result's budget, not about \
             the request the entry describes, and the entry's own spans are still in it, \
             untouched. `RequestErrorCeiling::field` names the `Limits` field that refused, which \
             is the machine-readable part a code would otherwise have carried.",
  },
  Exemption {
    path: "smear::proto::RequestErrorCeiling",
    kind: Kind::Verdict,
    element: None,
    issue: None,
    reason: "Which of the request-error ceilings refused, standing alone in the `Err` of \
             `RequestError::new` and `RequestError::from_diagnose` because those two borrowed \
             everything they were handed and took nothing to give back. The same argument as \
             `Full`, which names a `Ceiling` beside the value it returns: a ceiling refusing is an \
             outcome about a budget the service chose, with no document behind it to have a span \
             in. `field` names the `Limits` field that refused, which is the machine-readable part \
             a code would otherwise have carried.",
  },
  Exemption {
    path: "smear::proto::UnattachedExtensions",
    kind: Kind::Verdict,
    element: None,
    issue: None,
    reason: "Why `Executor::handle_field_error_with` did not attach a draft §7.1.6 per-error \
             `extensions` map, and the map itself, returned through `into_extensions` so the \
             outcome cannot close a handle the driver still owns. The same argument as \
             `SetExtensionsError`, whose budget variant this one's `TooLarge` repeats: both \
             variants are properties of the call — the map is over this executor's ceilings, or \
             the request id is stale or names a position draft §6.4.4 already discarded — so there \
             is no source position to point at and no response path to carry. The diagnostic in \
             that call is the field error itself, which a `TooLarge` outcome still records and \
             which reaches the response as an ordinary `proto::Error`; this value is only what \
             became of the map, which by construction does not.",
  },
  Exemption {
    path: "smear::validator::schema::IntrospectionError",
    kind: Kind::Verdict,
    element: None,
    issue: None,
    reason: "The two ways `Schema::from_introspection` can refuse, as a sum: `Response` carries a \
             `ResponseError` and `Schema` carries the whole `SchemaErrors` draft §3 produced. It \
             is the door's return type rather than a diagnostic, and the two arms answer through \
             their own payloads — one a contract row, the other an aggregate of one. A `Diagnose` \
             on the sum would have to invent a primary location for a variant holding a hundred of \
             them.",
  },
  // ── §7.1.3's driver-supplied entry: what a diagnostic becomes, not a diagnostic ──────────────
  Exemption {
    path: "smear::proto::RequestError",
    kind: Kind::NotDiagnostic,
    element: None,
    issue: None,
    reason: "Named for draft §7.1.3's own term — a result's `errors` is a list of \"request \
             errors\" — and not an error any code is handed to explain: it is the WIRE ENTRY a \
             request error becomes, the carrier of an already-rendered message, the spans it \
             points at and the driver's `extensions`, which `smear::json` writes and nothing \
             renders. The contract runs into it rather than out of it: \
             `RequestError::from_diagnose` reads any `Diagnose` and keeps its `Display`, primary \
             and label spans. Answering the contract here would mean inventing a `Code` and a \
             `Severity` for a message the driver may have written itself, which is the one \
             convention the type deliberately leaves to the driver's `extensions`.",
  },
  // ── The lossless tower's caller-built door ───────────────────────────────────────────────────
  Exemption {
    path: "smear::parser::lossless::runner::MintError",
    kind: Kind::Verdict,
    element: None,
    issue: None,
    reason: "Why `finish_root` refused to mint a `Parse` out of a caller-built `Cst`. Its subject \
             is not text this crate parsed: the door takes an event stream a caller's sink \
             emitted, so there is no source behind the refusal and no offset in one. \
             `FinishError::TooDeep` carries a depth, which is a property of the tree the caller \
             assembled rather than a place in a document, and `UnclosedNodes` is a property of \
             the stream that built it. `Diagnose::primary` returns a `Location`, so answering the \
             contract here would mean inventing a position for an error that has none — and a \
             diagnostic that sends a reader somewhere meaningless is worse than one that sends \
             them nowhere. \
             \
             THE ARGUMENT IS THE CLASS'S AND NOT THIS NAME'S: it holds of every refusal whose \
             subject is a value the caller constructed rather than a span of input, which is what \
             `proto::SetExtensionsError`, `proto::Full`, `proto::SourceEventError` and \
             `proto::TooLarge` are already recorded as. `parser::graphql::lossless::Unverified` \
             is this door's sibling — the same tower, refusing a `(parse, source)` pair the \
             caller put together — and its record reaches the same conclusion about `primary`; \
             the two rows should be read together. \
             \
             What the argument does NOT reach is a refusal that has an input and merely no span: \
             `proto::StartError` is refused on a property of a whole document, a whole document \
             IS a `Location`, and `Location::entire` is the spelling for one. `MintError::space` \
             names the kind space whose sink emitted the stream and `MintError::refusal` hands \
             back the substrate's own enum, which is the machine-readable part a code would \
             otherwise have carried.",
  },
  // ── The owned holder's door: a refusal of the source text a caller handed it ────────────────
  Exemption {
    path: "smear::proto::NotUtf8",
    kind: Kind::Verdict,
    element: None,
    issue: None,
    reason: "Why `Owned::new` refused to build a holder: the source text the caller handed it, \
             beside a document the caller had already parsed, is not UTF-8. Its subject is a value \
             the caller assembled rather than a span of a document this crate parsed, which is the \
             class `MintError` records, so `Diagnose::primary` would have to invent a position \
             for a refusal about the whole value. It carries nothing but the refusal, and nothing \
             in this crate puts it in a response.",
  },
  // ── §6 execution — al8n/smear#126 phase D ────────────────────────────────────────────────────
  //
  // The two are recorded separately and for different reasons, because they are different animals:
  // one is a draft §7.1.2 *field* error, which is the shape the contract's response-path axis was
  // added for, and the other is a §6.1 refusal that never reaches a response at all.
  Exemption {
    path: "smear::proto::Error",
    kind: Kind::Tracked,
    element: None,
    issue: Some(126),
    reason: "One entry of a draft §7.1.2 `errors` array, and the only type in this crate that has \
             a response path to answer with — `path_segments` exists on the contract because of \
             this shape, so the axis has exactly one candidate implementor and it is this. \
             al8n/smear#126 sequences it into phase D, the §7 writer together with proto's \
             adoption, *strictly after* `feat/proto-execute-query` merges, and the ordering is \
             load-bearing rather than administrative: phase D decides whether the path is \
             published through `Diagnose::path_segment` — which would make `proto::Segment` and \
             `diagnostic::PathSegment` one type instead of two spellings of the same two \
             variants — or stays behind `Error::path()`. Assigning codes and an accessor shape \
             before that decision would be the guess the phase exists to stop making. Everything \
             else it needs is already here: `Display` renders the specified message, `locations()` \
             is non-empty for every error a driver can observe, and `Path::get` is already an \
             indexed accessor. Recorded, not accepted.",
  },
  Exemption {
    path: "smear::proto::StartError",
    kind: Kind::Tracked,
    element: None,
    issue: Some(126),
    reason: "How `Executor::start` refuses: draft §6.1's `GetOperation` failures — no operation, \
             no operation of that name, more than one and none named — plus a schema missing one \
             of the three root types, and draft §6.2.3.1 `CreateSourceEventStream`'s three request \
             errors, which are request errors in the specification's own words because they are \
             raised before any execution exists. Phase D of al8n/smear#126 owns it \
             with `proto::Error`, and it carries a question of its own that phase has to answer \
             first: unlike every other row here it is a *request* error, refused before execution \
             begins, so it has no response path, and it is refused on a property of the whole \
             document or of the schema rather than at a position in the text, so it has no span \
             either. Its `primary()` would therefore be the second user of `Location::entire`, \
             and `only_the_introspection_door_answers_entire` in \
             `smear/tests/diagnostic_codes.rs` pins that there is exactly one — so joining the \
             contract here means changing a gate deliberately, which is the reviewed decision \
             al8n/smear#126's own first correction asks for. Recorded, not accepted.",
  },
  Exemption {
    path: "smear::proto::json::Error",
    kind: Kind::Tracked,
    element: None,
    issue: Some(126),
    reason: "How the draft §7.2.1 writer refuses: a sink that would not take the bytes, a `Float` \
             that is not finite, a string literal with a malformed escape or no delimiters, and an \
             allocator that would not give a §7.1.2 response path room. Phase D \
             of al8n/smear#126 is *the §7 writer together with proto's adoption*, so this is that \
             phase's third row rather than a new debt beside it — and it has to be decided with \
             the other two instead of before them, because the phase's open question is where a \
             draft §7 position gets published, and giving this type codes and an accessor shape \
             first would settle half of that by accident. It also carries the sharper version of \
             `StartError`'s own problem: a serialisation refusal has no position in ANY input — \
             not a span, not a whole document, not a response path — because it is raised while \
             rendering a response that has already been decided, so its `primary()` would be a \
             *third* user of `Location::entire` against a gate that pins the count at one, and \
             `Location`'s own documentation calls that spelling an exception with a named holder \
             rather than a default. The allocation variant sharpens that again rather than \
             softening it: it is the one refusal with no position even in the RESPONSE, since it \
             is raised because the path could not be assembled. Recorded, not accepted.",
  },
  Exemption {
    path: "smear::proto::json::ReadError",
    kind: Kind::Tracked,
    element: None,
    issue: Some(126),
    reason: "How the RFC 8259 reader refuses a request's JSON: the text ended early, a byte the \
             grammar does not allow, content after the value, a malformed number or escape, an \
             unescaped control character, a lone surrogate, a repeated name, nesting past the \
             caller's depth, or a text whose tape would pass what one allocation holds on the \
             target. It carries a kind and a byte offset, and the offset is into the JSON \
             text, not into a GraphQL document, so the contract's `primary()` has no `Location` to \
             give that means what every other row's means: a span of the document the diagnostic \
             is about. It is the writer's sibling in phase D of al8n/smear#126 — the §7 boundary, \
             decided with `json::Error` and `proto::StartError` — and giving it codes first would \
             settle half of that phase's open question by accident. Recorded, not accepted.",
  },
  Exemption {
    path: "smear::proto::coerce::Refusal",
    kind: Kind::Verdict,
    element: None,
    issue: None,
    reason: "A driver-supplied refusal message returned from `Build::custom_scalar` or \
             `Build::custom_scalar_literal` back into `graphql-proto`'s coercion walk. It carries \
             no source span of its own and never reaches a consumer directly as a diagnostic: \
             `coerce_variable_values` wraps it in a `VariableError` anchored at the variable \
             definition's span, and `coerce_literal` wraps it in a `LiteralError`.",
  },
  Exemption {
    path: "smear::proto::coerce::VariableError",
    kind: Kind::Tracked,
    element: None,
    issue: Some(126),
    reason: "One draft §6.1 variable coercion failure anchored at its variable definition's span, \
             converting into a draft §7.1.3 `RequestErrorResult` entry via \
             `VariableErrors::to_request_error_result`. It belongs to `graphql-proto`'s phase D \
             adoption of the diagnostic contract under al8n/smear#126 alongside `proto::Error` \
             and `proto::StartError`, so assigning diagnostic codes before phase D would settle \
             that phase's open questions prematurely. Recorded, not accepted.",
  },
  Exemption {
    path: "smear::proto::coerce::VariableErrors",
    kind: Kind::Tracked,
    element: None,
    issue: Some(126),
    reason: "The non-empty collection of draft §6.1 `VariableError` entries returned by \
             `coerce_variable_values`. Like `VariableError`, it belongs to phase D of \
             al8n/smear#126; it cannot be recorded as an `Aggregate` until its element type \
             `VariableError` joins the contract in that phase. Recorded, not accepted.",
  },
  Exemption {
    path: "smear::proto::coerce::LiteralError",
    kind: Kind::Tracked,
    element: None,
    issue: Some(126),
    reason: "Why `coerce_literal` refused to coerce a GraphQL AST literal or schema default \
             against a declared input type. It carries no document span of its own because it \
             also covers schema-stored `DefaultNode` literals, and it belongs to `graphql-proto`'s \
             phase D adoption under al8n/smear#126 alongside `proto::StartError` and \
             `proto::coerce::VariableError`. Recorded, not accepted.",
  },
  Exemption {
    path: "smear::proto::cost::CostRefusal",
    kind: Kind::Tracked,
    element: None,
    issue: Some(126),
    reason: "Why `cost::measure` refused an operation before execution: estimated ordinary or \
             introspection complexity over ceiling, selection depth over ceiling, or introspection \
             disabled. Like `proto::StartError`, it is a whole-operation request refusal with no \
             single source span (so `primary()` would need `Location::entire`, which \
             `diagnostic_codes.rs` pins at one user) and belongs to phase D of al8n/smear#126. \
             Recorded, not accepted.",
  },
  Exemption {
    path: "smear::proto::cost::TooManySlicingArguments",
    kind: Kind::Verdict,
    element: None,
    issue: None,
    reason: "Why `CostPolicy::with_slicing_arguments` refused a caller-supplied list of slicing \
             argument names: its length exceeded `MAX_SLICING_ARGUMENTS`. Like \
             `RequestErrorCeiling` and `Full`, it reports a service-configuration ceiling on a \
             value the caller built, with no GraphQL document behind it and no source span to \
             point at; it never reaches a draft §7 response, and its `count()` / `max()` accessors \
             carry the machine-readable fields.",
  },
  // ── Session op-id reservation and open door ──────────────────────────────────────────────────
  Exemption {
    path: "smear::proto::session::ReserveRefusal",
    kind: Kind::Verdict,
    element: None,
    issue: None,
    reason: "Why `Session::reserve` refused to take a slot before anything of the request was \
             parsed: a live operation already holds the key (`Duplicate`), or the session is at \
             `max_ops` or its slab ceiling (`Full`). Like `Full`, it is an outcome about a \
             session limit as a property of the call, with no GraphQL document read yet and no \
             source span to point at.",
  },
  Exemption {
    path: "smear::proto::session::OpenRefusal",
    kind: Kind::Verdict,
    element: None,
    issue: None,
    reason: "The four stages at which `Session::open` can refuse an operation: `Request` \
             (GetOperation or `Executor::start`), `Variables` (draft §6.1 coercion), `Cost` \
             (`cost::measure`), and `KindNotAllowed` (transport operation-kind admission); and \
             `NotReserved`, for a caller whose op id names no reservation. Like \
             `validator::schema::IntrospectionError`, it is a door's return type rather than a \
             diagnostic, and its error arms answer through their own `RequestErrorResult` \
             payloads while `KindNotAllowed` names the disallowed `OperationKind` and \
             `NotReserved` has no request to speak about.",
  },
  Exemption {
    path: "smear::proto::session::FieldError",
    kind: Kind::NotDiagnostic,
    element: None,
    issue: None,
    reason: "The application's own resolver or source error message (plus optional per-error \
             `extensions`) on its way into a `proto::Error` or `RequestErrorResult`, not a \
             diagnostic this crate raised about a GraphQL document. Like `proto::RequestError`, \
             it is a carrier for caller-authored wire text with no source span of its own, so \
             answering `Diagnose` would invent a code and severity for application text.",
  },
  // ── Draft §2 syntax errors: the containers ──────────────────────────────────────────────────
  //
  // Phase E of al8n/smear#126 closed with each dialect's `LexerError` and parser `Error` answering
  // the contract under `smear::syntax`. What follows is everything around those four rows.
  Exemption {
    path: "smear::lexer::graphql::error::LexerErrors",
    kind: Kind::Aggregate,
    element: Some("smear::lexer::graphql::error::LexerError"),
    issue: None,
    reason: "The batch a lexer hands back for one lexeme, with the span of each error in it. A \
             collection is not a diagnostic — it has no code, primary span or severity of its own \
             — and its elements are `LexerError`, which is a contract row and which D2 asserts.",
  },
  Exemption {
    path: "smear::lexer::graphqlx::error::LexerErrors",
    kind: Kind::Aggregate,
    element: Some("smear::lexer::graphqlx::error::LexerError"),
    issue: None,
    reason: "GraphQLx's twin of the GraphQL batch above, and the same argument: a collection of \
             `LexerError`s, each a contract row that D2 asserts, with nothing of its own to answer.",
  },
  Exemption {
    path: "smear::parser::graphql::error::Errors",
    kind: Kind::Aggregate,
    element: Some("smear::parser::graphql::error::Error"),
    issue: None,
    reason: "The `Vec` of parser errors a GraphQL parse context collects. A collection is not a \
             diagnostic, and the design says so: implemented by the resolved views, never by \
             aggregates. Its elements are `Error`, which is a contract row and which D2 asserts.",
  },
  Exemption {
    path: "smear::parser::graphqlx::error::Errors",
    kind: Kind::Aggregate,
    element: Some("smear::parser::graphqlx::error::Error"),
    issue: None,
    reason: "GraphQLx's twin of the GraphQL container above, and the same argument: a collection \
             of `Error`s, each a contract row that D2 asserts.",
  },
  Exemption {
    path: "smear::parser::graphql::lossless::GraphqlLosslessErrors",
    kind: Kind::Aggregate,
    element: Some("smear::parser::graphql::error::Error"),
    issue: None,
    reason: "The container the lossless driver pins: the dialect's `Errors` re-keyed to the \
             lossless token kind and state error. It is spelled through the `DialectErrors` \
             rename, which `resolve_decl` cannot fold into the `Errors` row, so it is a row of its \
             own; its elements are the dialect's `Error`, a contract row.",
  },
  Exemption {
    path: "smear::parser::graphqlx::lossless::GraphqlxLosslessErrors",
    kind: Kind::Aggregate,
    element: Some("smear::parser::graphqlx::error::Error"),
    issue: None,
    reason: "GraphQLx's twin of the lossless container above, spelled through the same rename for \
             the same reason, and with the same element: the dialect's `Error`, a contract row.",
  },
  // ── Draft §2 syntax errors: the projections a production names its error by ──────────────────
  Exemption {
    path: "smear::parser::graphql::syntactic::GraphqlError",
    kind: Kind::NotDiagnostic,
    element: None,
    issue: None,
    reason: ERROR_OF_PROJECTION,
  },
  Exemption {
    path: "smear::parser::graphql::lossless::GraphqlLosslessError",
    kind: Kind::NotDiagnostic,
    element: None,
    issue: None,
    reason: ERROR_OF_PROJECTION,
  },
  Exemption {
    path: "smear::parser::graphqlx::syntactic::GraphqlxError",
    kind: Kind::NotDiagnostic,
    element: None,
    issue: None,
    reason: ERROR_OF_PROJECTION,
  },
  Exemption {
    path: "smear::parser::graphqlx::lossless::GraphqlxLosslessError",
    kind: Kind::NotDiagnostic,
    element: None,
    issue: None,
    reason: ERROR_OF_PROJECTION,
  },
  // ── Draft §2 syntax errors: the lexer's components ───────────────────────────────────────────
  Exemption {
    path: "smear::lexer::error::StringError",
    kind: Kind::NotDiagnostic,
    element: None,
    issue: None,
    reason: LEXER_COMPONENT,
  },
  Exemption {
    path: "smear::lexer::error::StringErrors",
    kind: Kind::NotDiagnostic,
    element: None,
    issue: None,
    reason: "The string refusals of one string literal, inside a lexer error's `String` data. It \
             cannot be recorded as an aggregate of `StringError`, because `StringError` is a \
             component rather than a contract row; like its element it reaches a consumer only \
             inside a dialect's `LexerErrorData`, and the dialect's `LexerError` is the diagnostic \
             that answers for the literal, with the first string refusal's kind as its code.",
  },
  Exemption {
    path: "smear::lexer::error::UnicodeError",
    kind: Kind::NotDiagnostic,
    element: None,
    issue: None,
    reason: LEXER_COMPONENT,
  },
  Exemption {
    path: "smear::lexer::error::BracedUnicodeEscapeError",
    kind: Kind::NotDiagnostic,
    element: None,
    issue: None,
    reason: LEXER_COMPONENT,
  },
  Exemption {
    path: "smear::lexer::error::FixedUnicodeEscapeError",
    kind: Kind::NotDiagnostic,
    element: None,
    issue: None,
    reason: LEXER_COMPONENT,
  },
  Exemption {
    path: "smear::lexer::graphql::error::FloatError",
    kind: Kind::NotDiagnostic,
    element: None,
    issue: None,
    reason: LEXER_COMPONENT,
  },
  Exemption {
    path: "smear::lexer::graphql::error::DecimalError",
    kind: Kind::NotDiagnostic,
    element: None,
    issue: None,
    reason: LEXER_COMPONENT,
  },
  Exemption {
    path: "smear::lexer::graphqlx::error::FloatError",
    kind: Kind::NotDiagnostic,
    element: None,
    issue: None,
    reason: LEXER_COMPONENT,
  },
  Exemption {
    path: "smear::lexer::graphqlx::error::HexFloatError",
    kind: Kind::NotDiagnostic,
    element: None,
    issue: None,
    reason: LEXER_COMPONENT,
  },
  Exemption {
    path: "smear::lexer::graphqlx::error::DecimalError",
    kind: Kind::NotDiagnostic,
    element: None,
    issue: None,
    reason: LEXER_COMPONENT,
  },
  Exemption {
    path: "smear::lexer::graphqlx::error::HexError",
    kind: Kind::NotDiagnostic,
    element: None,
    issue: None,
    reason: LEXER_COMPONENT,
  },
  Exemption {
    path: "smear::lexer::graphqlx::error::OctalError",
    kind: Kind::NotDiagnostic,
    element: None,
    issue: None,
    reason: LEXER_COMPONENT,
  },
  Exemption {
    path: "smear::lexer::graphqlx::error::BinaryError",
    kind: Kind::NotDiagnostic,
    element: None,
    issue: None,
    reason: LEXER_COMPONENT,
  },
  // ── The lexer crate's two conversion refusals ───────────────────────────────────────────────
  Exemption {
    path: "smear::lexer::error::LengthError",
    kind: Kind::Verdict,
    element: None,
    issue: None,
    reason: "Why `StringError::try_from(StringErrors)` refused: the container held no error, or \
             more than one. Its subject is a container the caller handed over, not a span of a \
             document, which is the class `MintError` records — a refusal about a value the \
             caller constructed — and the two variants are the whole of what it has to say.",
  },
  Exemption {
    path: "smear::lexer::error::StringValueError",
    kind: Kind::Verdict,
    element: None,
    issue: None,
    reason: "Why `decode_string_value` and its four siblings refused a `StringValue` spelling a \
             caller handed them, or why the writer a caller handed `decode_string_value`, or the \
             callback it handed a piece walk, stopped taking the value. A decoder \
             outcome rather than a parse position: none of the three refusals of a spelling is \
             reachable from a spelling the parsers lexed — the lexer refuses each first, as a \
             `LexerError` that answers the contract — `Sink` is the caller's own writer or \
             callback failing, and the one offset it carries is into the caller's spelling, not \
             into any document, which is `MintError`'s class.",
  },
  // ── Phase E's four refusals about a value the caller built ──────────────────────────────────
  Exemption {
    path: "smear::parser::lossless::project::ProjectError",
    kind: Kind::Verdict,
    element: None,
    issue: None,
    reason: "The projection's refusal: the caller's buffer does not match the green tree the \
             projection was asked to re-slice it by. Its subject is a pair the caller put together \
             rather than a span of a document this crate parsed — the class `MintError` records — \
             and `ProjectErrorKind` names what refused, which is the machine-readable part a code \
             would otherwise have carried. Phase E of al8n/smear#126 closed on that: \
             `smear::syntax` is draft §2's family, and a caller's mismatched pair is not a draft \
             §2 refusal.",
  },
  Exemption {
    path: "smear::parser::graphql::lossless::Unverified",
    kind: Kind::Verdict,
    element: None,
    issue: None,
    reason: "What a whole-root verification answers: `ProjectError` above with its two outcomes \
             separated — a stale pair, and a tree too deep to descend. Its subject is a `(parse, \
             source)` pair the caller assembled, and 'these are not the same document' is not a \
             fact about a position in either of them, so `Diagnose::primary` would have to invent \
             one. Read with `MintError` and `ProjectError`; phase E of al8n/smear#126 closed with \
             all three as outcomes about a caller's value rather than draft §2 refusals.",
  },
  Exemption {
    path: "smear::parser::lossless::Refused",
    kind: Kind::Verdict,
    element: None,
    issue: None,
    reason: "Why a source is not a document at all — the `Err` of the twelve `parse_*_from` \
             siblings al8n/smear#121 added. A verdict about the whole source, recorded rather than \
             answered because its two variants disagree about position: `NonUtf8Source` has one — \
             `valid_up_to` is the offset of the sequence that failed — and `SourceTooLong` has \
             only the whole source, which is `Location::entire`, whose single user \
             `only_the_introspection_door_answers_entire` in `smear/tests/diagnostic_codes.rs` \
             pins. A sum answers the contract for both variants or for neither, and answering \
             for both means changing that gate deliberately; phase E of al8n/smear#126 closed \
             without doing so.",
  },
  Exemption {
    path: "smear::parser::graphql::Rejected",
    kind: Kind::Verdict,
    element: None,
    issue: None,
    reason: "Why the syntactic layer answers no document for a text: the fail-fast parse found a \
             syntax error. It is the outcome of the parse and not its diagnostic. Every error the \
             parse returned was lent to the caller's sink before this is answered, each one a \
             dialect `Error`, which is a contract row, and this carries only their count. Answering \
             the contract here as well would give one refusal a second primary location and a \
             second code where a renderer should draw the errors it was already handed. Declared \
             in `smear::parser::layer` and re-exported by both dialects; this is the path the \
             census reaches it by first.",
  },
  Exemption {
    path: "smear::parser::lossless::runner::Diagnostic",
    kind: Kind::Verdict,
    element: None,
    issue: None,
    reason: "What a lossless parse recorded: a byte range, a severity, and the token count of a \
             recovery hole. It is deliberately payload-free — carrying the typed error would give \
             `Parse` the parse's lifetime and stop a consumer caching one per file — so it is the \
             parse's record that a diagnostic happened rather than the diagnostic: the typed \
             error that answers, a dialect `Error`, is dropped at materialisation by design. \
             Phase E of al8n/smear#126 closed with that recorded rather than reversed.",
  },
];

/// Refuses a table that would let a type through without an argument.
pub fn validate() -> Vec<String> {
  EXEMPTIONS
    .iter()
    .enumerate()
    .flat_map(|(index, exemption)| check_one(exemption, index))
    .collect()
}

/// The guards, on one record. Public so the selftest can hand it a deliberately broken one.
pub fn check_one(exemption: &Exemption, index: usize) -> Vec<String> {
  let at = format!("contract exemption {index} ({})", exemption.path);
  let mut problems = reason_problems(exemption.reason, &at);

  let delegates = matches!(exemption.kind, Kind::Aggregate | Kind::Unresolved);
  match (delegates, exemption.element) {
    (true, None) => problems.push(format!(
      "{at}: it is recorded as {:?}, which is a claim that something *else* answers the contract, \
       so it must name what. Without one the record claims nothing and cannot be checked",
      exemption.kind
    )),
    (false, Some(element)) => problems.push(format!(
      "{at}: it is recorded as {:?} and yet names `{element}` as what answers instead. Only an \
       aggregate or an unresolved view delegates to one",
      exemption.kind
    )),
    _ => {}
  }

  match (exemption.kind, exemption.issue) {
    (Kind::Tracked, None) => problems.push(format!(
      "{at}: a tracked family must name the issue that owns it, or it is debt with nowhere to be \
       paid"
    )),
    (Kind::Tracked, Some(_)) => {}
    (_, Some(issue)) => problems.push(format!(
      "{at}: it is recorded as {:?} — nothing anyone closes — and yet names issue #{issue}. One \
       of the two is wrong",
      exemption.kind
    )),
    (_, None) => {}
  }

  if exemption.path.is_empty() {
    problems.push(format!("{at}: the type must be named"));
  }
  problems
}

impl Exemption {
  /// Whether this record claims some other type answers on its behalf.
  pub fn delegates(&self) -> bool {
    matches!(self.kind, Kind::Aggregate | Kind::Unresolved)
  }

  pub fn label(&self) -> String {
    match (self.kind, self.element, self.issue) {
      (Kind::Aggregate, Some(element), _) => format!("AGGREGATE of {element}"),
      (Kind::Unresolved, Some(element), _) => format!("RESOLVED BY {element}"),
      (Kind::Aggregate | Kind::Unresolved, None, _) => {
        "DELEGATES (to nothing — invalid)".to_string()
      }
      (Kind::Verdict, ..) => "VERDICT".to_string(),
      (Kind::Tracked, _, Some(issue)) => format!("TRACKED al8n/smear#{issue}"),
      (Kind::Tracked, _, None) => "TRACKED (no issue — invalid)".to_string(),
      (Kind::NotDiagnostic, ..) => "NOT A DIAGNOSTIC — the pattern misfired".to_string(),
    }
  }
}
