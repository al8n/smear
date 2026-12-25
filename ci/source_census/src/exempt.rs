//! The exemptions, as data with a reason on every one of them.
//!
//! # Why the format is what it is
//!
//! An omission is invisible. A line missing from a check looks exactly like a property that holds,
//! which is the whole shape al8n/smear#122 is about, so an exemption here is not permission to
//! skip a site — it is a *record* of a narrowing, printed on every run, that has to be argued for
//! in writing.
//!
//! Four things make an unexplained exemption fail rather than pass:
//!
//! 1. **`reason` is a struct field, not an option.** A [`Exemption`] cannot be constructed without
//!    one; leaving it out is a compile error in this crate, before any census runs.
//! 2. **A reason that says nothing fails the run.** [`validate`] rejects one shorter than
//!    [`MIN_REASON`] bytes, and rejects the placeholder words people reach for when they have not
//!    got a reason (`todo`, `tbd`, `fixme`, `see above`, `n/a`).
//! 3. **`issue` is required for anything not structural.** An exemption whose `kind` is
//!    [`Kind::Tracked`] must name the issue that owns the narrowing, so it is debt with a home
//!    rather than debt with an excuse. [`Kind::Structural`] is for a constraint that no issue will
//!    ever close, and it must say what forces it.
//! 4. **A stale exemption fails.** An entry that matches nothing in the crate is an error, not a
//!    no-op. That is what forces the table to shrink when #121 and #103 widen their doors: the day
//!    #103 has `Schema::from_introspection` stop taking `&str`, this table stops matching and the
//!    census goes red until the line is deleted.
//!
//!    **It has fired, and the twelve rows it took out came back as a different kind.**
//!    al8n/smear#121 widened the twelve public lossless parse doors to a source-generic bound;
//!    their `Tracked` entries matched nothing the same afternoon, the run went red, and the rows
//!    came out. Then an external review measured what a generic parameter costs a call site that
//!    writes `as_ref()`, the doors went back to `&str` **beside** a wide `_from` sibling, and the
//!    twelve rows returned as `Structural` — the narrowing is real, and it is now a shape rather
//!    than a debt. What the clause bought both times is that nobody had to remember.
//!
//! # What is exempt today, and what is not
//!
//! The two `&str` parameters that are *not* narrowings at all — `Executor::start`'s `operation`
//! and `Executor::handle_field_error`'s `message` — are absent from this table on purpose. They
//! are classified by the rule, structurally, and needing an exemption for them would have meant
//! the rule was wrong. See `rule`'s header.
//!
//! `Values::variable`'s `name` is the same module's third `&str` and it *is* recorded, which is
//! the rule working rather than the rule wavering: test 3 acquits the other two on their receiver,
//! `Executor<'a, S, V>`, and `Values` is the **driver's** trait with no source type anywhere in
//! it, so nothing in that signature says the document is already in hand. The three together are
//! the clearest calibration the table has — same module, same concrete type, opposite verdicts,
//! each for a reason read off the signature.
//!
//! It is also the table's one worked example of a conviction being **answered** rather than
//! carried. It sat here as `Tracked` against al8n/smear#139 with a reason that ended "Recorded,
//! not accepted"; #139 read the signature, found that the parameter is not the document's type at
//! all but the *request's* key space, and decided not to widen it. So the entry is `Structural`
//! now and names no issue. What the rule caught was real — the two readers of that key space had
//! drifted apart, and one of them substituted a name — and none of it was the parameter's type.
//! A conviction the table records is a question, and this is what an answer looks like.

/// The shortest reason the census will accept. Long enough that "rowan" or "#121" alone does not
/// clear it, short enough that a genuine one-line reason does.
pub const MIN_REASON: usize = 40;

const PLACEHOLDERS: &[&str] = &["todo", "tbd", "fixme", "see above", "n/a", "xxx", "wip"];

#[derive(Clone, Copy, PartialEq, Eq, Debug)]
pub enum Kind {
  /// A narrowing that is tracked and is expected to go away. Must name its issue.
  Tracked,
  /// A constraint the crate cannot remove, whatever anyone decides. Must say what imposes it.
  Structural,
  /// Not a narrowing at all — the rule's default-convict fired on a parameter that is a datum,
  /// and the record says why. This is the one kind that is evidence AGAINST the rule, so it is
  /// counted separately in the run's own output: if it ever stops being a handful, the rule is
  /// wrong and no amount of recording will fix that.
  NotSource,
}

/// One recorded narrowing.
#[derive(Clone, Copy)]
pub struct Exemption {
  /// The module the entry is declared in, exactly as the census prints it.
  pub module: &'static str,
  /// `parse_document`, or `Schema::from_introspection` for an inherent method.
  pub entry: &'static str,
  /// The parameter. `*` records every narrowed parameter of the entry.
  pub param: &'static str,
  pub kind: Kind,
  /// The issue that owns it. Required for [`Kind::Tracked`].
  pub issue: Option<u32>,
  pub reason: &'static str,
}

const EXTENSION_KEY: &str = "A draft §7.1.7 `extensions` key, which is not source text: it is a \
     string the *service* mints at response time to label its own protocol extension, and §7.1.7 \
     puts the entry's contents under no restriction at all, lexical ones included. Nothing about \
     it comes out of the document, so there is no source representation for it to be generic \
     over — a driver holding its document as `&[u8]` still writes `\"tracing\"` here. Test 3 does \
     not acquit it because `Extensions<V>` is parameterised by the driver's *value* type and has \
     no source type to hold.";

/// A part of a name that an analysis has already read.
const ANALYZED_NAME: &str = "One name, and no document: a definition's, as `Def::name` answers it \
     out of the model's own name arena, or one that an earlier call put together. What comes out \
     is a new name made of it. A caller that holds its document as `&[u8]` has the same `&str` \
     here, since the analysis has read the document and owns every spelling it answers with. Test \
     4 convicts it because neither a part of a name nor a free function over names has a source \
     type to hold.";

/// A key into a lowered schema.
const LOWERED_KEY: &str = "A key to look up, and no document: the GraphQL name of a type or of a \
     member, compared with the names of a schema that was analyzed and named before. The schema \
     owns those as `&str`, whatever type its sources had, and a name that is no UTF-8 is none of \
     them. Test 3 does not acquit it because `Lowered` borrows the model, which has no source type \
     to hold.";

/// `ArgumentSource::Variable`'s payload, whose three name parameters are one key space.
const VARIABLE_NAME: &str = "A variable's name as `ArgumentSource::Variable` carries it: the key \
     the request's `variableValues` are looked up by, which the executor reads out of the \
     document's spelling once, through `proto::variable_key` — the one conversion the \
     `Values::variable` row records — and which a driver building or editing the payload already \
     holds as text. So it is the request's key space and not the document's type, for the reason \
     that row gives. Test 3 does not acquit it because `NamedVariable<'a, V>` is parameterised by \
     the driver's value type and has no source type to hold.";

/// The GraphQL lexer's three whole-slice doors, al8n/smear#218.
const GRAPHQL_WHOLE_SLICE_DOOR: &str = "One token's slice, re-cooked: the GraphQL CST → AST \
     projection hands in the bytes under a single `Name`, `Int` or `Float` token and asks whether \
     the shipped scanner reads exactly one token of that kind over all of them — the question \
     `smear::lexer::graphqlx::identifier` answers for the other dialect, and the reason is the \
     same. It is text by construction — the answer is the same `&str` handed back as the AST's \
     payload — and the document it came from is already verified and sliced by the caller. Test 4 \
     does not acquit it because a free function over one slice has no source type to hold.";

/// GraphQLx's two whole-slice doors for a numeric leaf inside a `const { … }` block.
const GRAPHQLX_BLOCK_WHOLE_SLICE_DOOR: &str = "One token's slice, re-cooked as the scanner reads \
     it inside a `const { … }` block: the GraphQLx CST → AST projection hands in the bytes under a \
     single `Int` or `Float` token of a block and asks whether the shipped scanner, started in the \
     block's mode, reads exactly one token of that kind over all of them — the question \
     `LitInt::try_from` and `LitFloat::try_from` answer outside a block, beside it, and the one \
     `smear::lexer::graphqlx::identifier` answers for a name. It is text by construction — the \
     answer borrows it back as the leaf's payload, the same `&str` in and out — and the document \
     it came from is already verified and sliced by the caller, so a byte door would be surface \
     with no caller. Test 1 does not acquit it because the `LitInt` or `LitFloat` it answers \
     carries a position in that one slice, and a free function over one slice has no source type \
     to hold.";

/// The twelve concrete lossless parse doors, `fn(&str) -> Parse`.
const LOSSLESS_DOOR: &str = "Concrete BY DESIGN, and beside a wide sibling that is not. \
   al8n/smear#121 made all twelve of these generic over the source and Codex measured what that \
   costs at a call site that names no type: `String` implements `AsRef<str>` AND `AsRef<[u8]>`, \
   both targets are a `LosslessSource`, so `parse_document(s.as_ref())` — which compiled against \
   this signature — is E0283 against a generic one, in every consumer that ever wrote it. A \
   generic parameter cannot be inferred where `&str` could be coerced, and the same argument \
   reaches `&String`, `&Box<str>`, `&Cow<str>` and every other deref. So the capability the issue \
   asked for is `<this door>_from`, one per door, taking any `smear::parser::lossless::\
   LosslessSource` — `&[u8]`, `bytes::Bytes`, `bstr::BStr`, `HipStr`, `HipByt`, the packvec \
   forms — and answering byte-identically over the same bytes. This parameter stays `&str` so \
   that every existing call still compiles, which is the one thing widening it in place cannot \
   do. The two signatures also differ in their RETURN type, and that is the same fact stated \
   twice: a green tree stores text as `&str`, so this door's source has already met the only \
   requirement there is and it answers a `Parse`, while the sibling takes bytes and answers \
   `Result<Parse, Refused>`. The narrowing is real and the capability is not narrowed; both \
   halves are the record.";

/// The projections from a rowan tree back to a borrowing AST.
const LOSSLESS_PROJECTION: &str = "A projection re-slices the caller's own buffer by the tree's byte offsets and hands back an \
   AST borrowing it, so the AST's source type is whatever this parameter is — which is why the \
   `&'src str` here forces `Document<&'src str>` on every consumer of the lossless half while \
   the syntactic half is generic. al8n/smear#121 answered where the constraint binds, and it is \
   NOT here: it binds at materialisation, as tokora's `CstText`, and the parse doors above are \
   generic over the source now. What holds this parameter is the OUTPUT — widening it means \
   deciding what a projection hands back over bytes, which is a change to the projection's own \
   contract rather than to a parameter, and the walk underneath it already compares bytes.";

/// Everything the census finds on `main` and does not fail on, each with its argument.
///
/// al8n/smear#122 named three sites as the calibration answer, and two of them are the first two
/// groups. They are recorded rather than fixed because #103 and #121 own them, and because a
/// census whose known answer is invisible in its own output cannot be checked against that answer.
/// The third calibration site is in no crate, because a lossless document comes from
/// `smear-parser`'s `Lossless` layer, whose public entries take their text as `&'src Src`, which
/// the rule acquits before its first test.
///
/// One of those groups has since been answered rather than carried, and the shape of the answer is
/// worth reading off the table. al8n/smear#121 gave the parse doors a wide sibling each and left
/// the projections narrow, because what pins those is the type of what they hand **back** rather
/// than the type of what they take. So the parse-door group is `Structural` beside a door with no
/// narrowing at all, and the projection group is still `Tracked`; they are the same issue
/// answering two different questions, and each reason below says which.
pub const EXEMPTIONS: &[Exemption] = &[
  // ── §4 introspection — al8n/smear#103 ────────────────────────────────────────────────────────
  Exemption {
    module: "smear::validator::schema::introspection",
    entry: "Schema::from_introspection",
    param: "response",
    kind: Kind::Tracked,
    issue: Some(103),
    reason: "An introspection response arrives off a transport, which is where `bytes::Bytes` is \
             most likely to be what the caller already holds, and `&str` makes them validate \
             UTF-8 over the whole body first. #103 replaces the `serde_json` reader with a tokora \
             one and settles the string representation while it is in there.",
  },
  Exemption {
    module: "smear::validator::schema::introspection",
    entry: "to_sdl",
    param: "response",
    kind: Kind::Tracked,
    issue: Some(103),
    reason: "`Schema::from_introspection`'s intermediate form, public in its own right and \
             narrowed at the same parameter for the same reason. Widening one without the other \
             would leave the door a caller reaches for directly still narrow.",
  },
  // ── §5 lossless, the parser doors — al8n/smear#121, ANSWERED and RECORDED ───────────────────
  //
  // Twelve entries, one per public parse door per dialect, and they are not the twelve that stood
  // here before: those were `Kind::Tracked` against #121 as debt to be widened, and these are
  // `Kind::Structural` because the widening happened and produced a PAIR. Each door keeps `&str`
  // so that every call that ever compiled still does — `as_ref()` included, which a generic
  // parameter cannot infer — and each has a `_from` sibling with no narrowing at all. The rule
  // convicts this parameter correctly; what the reason records is that the convict has a twin who
  // is not narrow, which is a shape no `Tracked` entry can express.
  //
  // The `_from` siblings are absent from this table on purpose, and that is the census working:
  // their parameter is `&Src`, which mentions no concrete text type, so the rule acquits them at
  // step 1 and an entry for them would match nothing.
  Exemption {
    module: "smear::parser::graphql::lossless::runner",
    entry: "parse_document",
    param: "src",
    kind: Kind::Structural,
    issue: None,
    reason: LOSSLESS_DOOR,
  },
  Exemption {
    module: "smear::parser::graphql::lossless::runner",
    entry: "parse_document_with_limits",
    param: "src",
    kind: Kind::Structural,
    issue: None,
    reason: LOSSLESS_DOOR,
  },
  Exemption {
    module: "smear::parser::graphql::lossless::runner",
    entry: "parse_executable_document",
    param: "src",
    kind: Kind::Structural,
    issue: None,
    reason: LOSSLESS_DOOR,
  },
  Exemption {
    module: "smear::parser::graphql::lossless::runner",
    entry: "parse_executable_document_with_limits",
    param: "src",
    kind: Kind::Structural,
    issue: None,
    reason: LOSSLESS_DOOR,
  },
  Exemption {
    module: "smear::parser::graphql::lossless::runner",
    entry: "parse_type_system_document",
    param: "src",
    kind: Kind::Structural,
    issue: None,
    reason: LOSSLESS_DOOR,
  },
  Exemption {
    module: "smear::parser::graphql::lossless::runner",
    entry: "parse_type_system_document_with_limits",
    param: "src",
    kind: Kind::Structural,
    issue: None,
    reason: LOSSLESS_DOOR,
  },
  Exemption {
    module: "smear::parser::graphqlx::lossless::runner",
    entry: "parse_document",
    param: "src",
    kind: Kind::Structural,
    issue: None,
    reason: LOSSLESS_DOOR,
  },
  Exemption {
    module: "smear::parser::graphqlx::lossless::runner",
    entry: "parse_document_with_limits",
    param: "src",
    kind: Kind::Structural,
    issue: None,
    reason: LOSSLESS_DOOR,
  },
  Exemption {
    module: "smear::parser::graphqlx::lossless::runner",
    entry: "parse_executable_document",
    param: "src",
    kind: Kind::Structural,
    issue: None,
    reason: LOSSLESS_DOOR,
  },
  Exemption {
    module: "smear::parser::graphqlx::lossless::runner",
    entry: "parse_executable_document_with_limits",
    param: "src",
    kind: Kind::Structural,
    issue: None,
    reason: LOSSLESS_DOOR,
  },
  Exemption {
    module: "smear::parser::graphqlx::lossless::runner",
    entry: "parse_type_system_document",
    param: "src",
    kind: Kind::Structural,
    issue: None,
    reason: LOSSLESS_DOOR,
  },
  Exemption {
    module: "smear::parser::graphqlx::lossless::runner",
    entry: "parse_type_system_document_with_limits",
    param: "src",
    kind: Kind::Structural,
    issue: None,
    reason: LOSSLESS_DOOR,
  },
  Exemption {
    module: "smear::parser::graphql::lossless::project",
    entry: "project",
    param: "source",
    kind: Kind::Tracked,
    issue: Some(121),
    reason: LOSSLESS_PROJECTION,
  },
  Exemption {
    module: "smear::parser::graphql::lossless::project",
    entry: "project_executable_document",
    param: "source",
    kind: Kind::Tracked,
    issue: Some(121),
    reason: LOSSLESS_PROJECTION,
  },
  Exemption {
    module: "smear::parser::graphql::lossless::project",
    entry: "project_executable_document_recovered",
    param: "source",
    kind: Kind::Tracked,
    issue: Some(121),
    reason: LOSSLESS_PROJECTION,
  },
  Exemption {
    module: "smear::parser::graphql::lossless::project",
    entry: "project_type_system_document",
    param: "source",
    kind: Kind::Tracked,
    issue: Some(121),
    reason: LOSSLESS_PROJECTION,
  },
  Exemption {
    module: "smear::parser::graphql::lossless::project",
    entry: "project_type_system_document_recovered",
    param: "source",
    kind: Kind::Tracked,
    issue: Some(121),
    reason: LOSSLESS_PROJECTION,
  },
  Exemption {
    module: "smear::parser::graphql::lossless::project",
    entry: "Document::to_ast",
    param: "source",
    kind: Kind::Tracked,
    issue: Some(121),
    reason: LOSSLESS_PROJECTION,
  },
  Exemption {
    module: "smear::parser::graphql::lossless::project",
    entry: "ExecutableDocument::to_ast",
    param: "source",
    kind: Kind::Tracked,
    issue: Some(121),
    reason: LOSSLESS_PROJECTION,
  },
  Exemption {
    module: "smear::parser::graphql::lossless::project",
    entry: "TypeSystemDocument::to_ast",
    param: "source",
    kind: Kind::Tracked,
    issue: Some(121),
    reason: LOSSLESS_PROJECTION,
  },
  Exemption {
    module: "smear::parser::graphql::lossless::project",
    entry: "Verified::new",
    param: "source",
    kind: Kind::Tracked,
    issue: Some(121),
    reason: "The proof half of the same door the eight `project*` entries above are the walk half \
             of, and this parameter is the one they narrow: `Verified` STORES it, and `project` \
             re-slices what is stored to build a `Document<&'src str>`. So the AST's source type \
             is this signature's, exactly as `LOSSLESS_PROJECTION` says, and widening it means \
             widening the projection's output — which is al8n/smear#121's question and not a \
             change to one parameter. The verification underneath it needs no UTF-8; the door \
             does, because of what it hands back.",
  },
  Exemption {
    module: "smear::parser::graphql::lossless::project",
    entry: "verify_parse",
    param: "source",
    kind: Kind::Tracked,
    issue: Some(121),
    reason: "The check a caller runs to find out whether `Verified::new` will succeed, over the \
             same pair and the same comparison and answering the same `Unverified`, and it \
             borrows nothing back — so unlike the entry above, nothing in its own signature \
             forces the type. It is recorded rather than widened because widening it alone would \
             let a caller prove a pair over `&[u8]` and then be unable to build the `Verified` \
             the proof exists for. It widens when the door it predicts widens, on \
             al8n/smear#121, and it is stale here the day that happens.",
  },
  Exemption {
    module: "smear::parser::graphqlx::lossless::project",
    entry: "project",
    param: "source",
    kind: Kind::Tracked,
    issue: Some(121),
    reason: LOSSLESS_PROJECTION,
  },
  Exemption {
    module: "smear::parser::graphqlx::lossless::project",
    entry: "project_executable_document",
    param: "source",
    kind: Kind::Tracked,
    issue: Some(121),
    reason: LOSSLESS_PROJECTION,
  },
  Exemption {
    module: "smear::parser::graphqlx::lossless::project",
    entry: "project_executable_document_recovered",
    param: "source",
    kind: Kind::Tracked,
    issue: Some(121),
    reason: LOSSLESS_PROJECTION,
  },
  Exemption {
    module: "smear::parser::graphqlx::lossless::project",
    entry: "project_type_system_document",
    param: "source",
    kind: Kind::Tracked,
    issue: Some(121),
    reason: LOSSLESS_PROJECTION,
  },
  Exemption {
    module: "smear::parser::graphqlx::lossless::project",
    entry: "project_type_system_document_recovered",
    param: "source",
    kind: Kind::Tracked,
    issue: Some(121),
    reason: LOSSLESS_PROJECTION,
  },
  Exemption {
    module: "smear::parser::graphqlx::lossless::project",
    entry: "Document::to_ast",
    param: "source",
    kind: Kind::Tracked,
    issue: Some(121),
    reason: LOSSLESS_PROJECTION,
  },
  Exemption {
    module: "smear::parser::graphqlx::lossless::project",
    entry: "ExecutableDocument::to_ast",
    param: "source",
    kind: Kind::Tracked,
    issue: Some(121),
    reason: LOSSLESS_PROJECTION,
  },
  Exemption {
    module: "smear::parser::graphqlx::lossless::project",
    entry: "TypeSystemDocument::to_ast",
    param: "source",
    kind: Kind::Tracked,
    issue: Some(121),
    reason: LOSSLESS_PROJECTION,
  },
  Exemption {
    module: "smear::parser::graphqlx::lossless::project",
    entry: "Verified::new",
    param: "source",
    kind: Kind::Tracked,
    issue: Some(121),
    reason: "The GraphQLx twin of the entry above, narrowed for its reason and not for a reason \
             of its own: `Verified` STORES this parameter and the `project*_verified` doors \
             re-slice what is stored, so the AST's source type is this signature's. Recorded \
             separately because a table that named one dialect's door and not the other's would \
             shrink by half the day one of them widened.",
  },
  Exemption {
    module: "smear::parser::graphqlx::lossless::project",
    entry: "verify_parse",
    param: "source",
    kind: Kind::Tracked,
    issue: Some(121),
    reason: "The GraphQLx twin of the vanilla dialect's `verify_parse`, over this dialect's \
             `Parse` and answering the same substrate `Unverified`. Nothing in its own signature \
             forces the type; it is recorded because widening it alone would let a caller prove a \
             pair over `&[u8]` and then be unable to build the `Verified` the proof exists for.",
  },
  Exemption {
    module: "smear::parser::lossless::project",
    entry: "verify_source_counted",
    param: "source",
    kind: Kind::Tracked,
    issue: Some(121),
    reason: "`verify_source` with the element count the same walk already establishes, added by \
             al8n/smear#198 so a consumer can price a projection by what it will visit instead of \
             by `source.len()`, which does not bound it. Its comparison is byte-wise like its two \
             siblings', so the `&str` is not forced here either — and widening this one alone \
             would buy a caller nothing, because the count exists to price `project`, which takes \
             `&'src str`. Four shapes of one door check, recorded together, and widened together \
             when al8n/smear#121 settles where the projection's source type binds.",
  },
  Exemption {
    module: "smear::parser::lossless::project",
    entry: "verify_slice",
    param: "source",
    kind: Kind::Tracked,
    issue: Some(121),
    reason: "The dialect-independent one-token form of the check the projections above make, and \
             the narrowest place the rowan constraint could bind: it compares the caller's slice \
             against `SyntaxToken::text()`, which rowan returns as `&str`. If al8n/smear#121 \
             concludes that the constraint is genuinely rowan's rather than the door's, this is \
             the entry the conclusion is about, and it becomes STRUCTURAL rather than deleted.",
  },
  Exemption {
    module: "smear::parser::lossless::project",
    entry: "verify_source",
    param: "source",
    kind: Kind::Tracked,
    issue: Some(121),
    reason: "The whole-tree form of `verify_slice`, and the one every projection door above \
             actually calls since al8n/smear#127 hoisted the check out of the per-token path. \
             **Not** for `verify_slice`'s reason, which this entry used to claim: that one \
             compares two `&str`s and hands a `&'src str` back, while this walks the GREEN tree \
             and compares `token.text().as_bytes()` against `source.as_bytes()`, so nothing in \
             its body needs UTF-8 at all. What the `&str` carries is the door's promise — that a \
             caller who has run this may slice `source` by any range in the tree and land on a \
             character boundary — which is what the projections downstream do to build an AST \
             borrowing it. So al8n/smear#121's question here is where the projection's source \
             type binds, not where rowan's does.",
  },
  Exemption {
    module: "smear::parser::lossless::project",
    entry: "verify_source_at",
    param: "source",
    kind: Kind::Tracked,
    issue: Some(121),
    reason: "`verify_source` for a subtree, which the compositional `to_ast` doors and the \
             recovering door's per-definition check call. Its walk is `verify_source`'s and \
             compares bytes for the same reason, so it narrows for the same one: the promise the \
             door makes about slicing, not the comparison it performs. Recorded separately \
             because widening one and not the other would leave half the projection's doors \
             narrow under a table that had stopped naming them.",
  },
  // ── §6 execution, the driver's value trait — al8n/smear#139, DECIDED ─────────────────────────
  Exemption {
    module: "smear::proto::values",
    entry: "Values::variable",
    param: "name",
    kind: Kind::Structural,
    // No issue, and that is the record: al8n/smear#139 asked whether this parameter should widen,
    // and the answer was no. A `Tracked` entry naming a closed issue is the stale exemption this
    // table exists to refuse — debt with a home that nobody lives in any more.
    issue: None,
    reason: "Not a narrowing of the document's type: the two ends of this call are two different \
             key spaces, and only one of them is the document. Draft §6.1's `CoerceVariableValues` \
             runs over the *request's* `variableValues`, whose keys arrive as text and are the \
             driver's own `&str`, while a variable's spelling is a slice of an `S: AsRef<[u8]>`. \
             Widening this parameter would not delete the conversion — it would move it inside \
             every driver, once per implementation, where `from_utf8(..).unwrap_or(\"\")` could be \
             written again and no gate in this repository would see it. #139 decided the opposite \
             direction: the conversion is ONE IMPLEMENTATION — `proto::variable_key`, which is \
             `pub` for this reason — and it refuses rather than substitutes. A spelling that is \
             not a draft §2.1.9 `Name` names no variable the request could have supplied, so \
             draft §6.4.1 step 5.d and draft §6.3's `VariableMissing` are the answer and the \
             driver is not asked. One implementation and NOT one call site, which is the claim an \
             earlier draft of this entry overstated: draft §6.4.1 step 5.j leaves a literal's \
             contents to the driver, so a variable nested in a list or an input object reaches it \
             inside `ArgumentSource::Literal` and the driver resolves that one — with this \
             function, which is what the variant's own documentation now says. \
             `graphql-proto/tests/unreadable_name.rs` pins the executor's two readers taking that \
             same branch, pins the nested case reaching the driver unread, and pins the control \
             where a readable spelling reaches the driver unchanged from both. STRUCTURAL rather \
             than TRACKED because there is nothing left to remove; if the driver's key space ever \
             stops being text, this is the entry that decision is about.",
  },
  // ── Not narrowings: the rule's default-convict misfiring ─────────────────────────────────────
  //
  // A small minority of the narrowed parameters this table records, over a public surface of
  // several hundred entries. The proportion is the evidence for the rule rather than a note about
  // it: a rule needing an exemption for every second entry would be the wrong rule. The counts are
  // deliberately not written here — the run prints them on its own summary line, and a number
  // copied into a comment goes stale on the next public item anyone adds, as this one twice had.
  Exemption {
    module: "smear::validator::schema::repr::location",
    entry: "DirectiveLocation::from_name",
    param: "name",
    kind: Kind::NotSource,
    issue: None,
    reason: "A draft §3 directive-location keyword — `QUERY`, `FIELD_DEFINITION` — matched \
             against a closed, ASCII set this enum defines. It is a key the caller composes, not \
             a document, and every source representation produces one for free. Test 3 does not \
             acquit it only because `DirectiveLocation` is a plain enum with no source type to \
             hold.",
  },
  Exemption {
    module: "smear::validator::schema::repr::ty",
    entry: "PackedType::write",
    param: "name",
    kind: Kind::NotSource,
    issue: None,
    reason: "The already-interned base type name, handed back in so the wrapper can be printed \
             around it — `[Foo!]!`. It comes out of the schema's own name arena, so it is this \
             crate's `&str` and not the caller's buffer. Test 3 does not acquit it because \
             `PackedType` is a `u32` bitfield with no source type to hold.",
  },
  // ── GraphQLx's names for GraphQL, put together from the model's own ─────────────────────────
  Exemption {
    module: "smear::analysis::graphqlx::lowered",
    entry: "NamePart::new",
    param: "name",
    kind: Kind::NotSource,
    issue: None,
    reason: ANALYZED_NAME,
  },
  Exemption {
    module: "smear::analysis::graphqlx::lowered",
    entry: "instance_name",
    param: "definition",
    kind: Kind::NotSource,
    issue: None,
    reason: ANALYZED_NAME,
  },
  Exemption {
    module: "smear::analysis::graphqlx::lowered",
    entry: "Lowered::named",
    param: "name",
    kind: Kind::NotSource,
    issue: None,
    reason: LOWERED_KEY,
  },
  Exemption {
    module: "smear::analysis::graphqlx::lowered",
    entry: "LoweredType::member",
    param: "name",
    kind: Kind::NotSource,
    issue: None,
    reason: LOWERED_KEY,
  },
  // ── The lexer's whole-slice re-cook doors, whose input is one token and not a document ───────
  Exemption {
    module: "smear::lexer::graphql",
    entry: "identifier",
    param: "value",
    kind: Kind::NotSource,
    issue: None,
    reason: GRAPHQL_WHOLE_SLICE_DOOR,
  },
  Exemption {
    module: "smear::lexer::graphql",
    entry: "int_literal",
    param: "value",
    kind: Kind::NotSource,
    issue: None,
    reason: GRAPHQL_WHOLE_SLICE_DOOR,
  },
  Exemption {
    module: "smear::lexer::graphql",
    entry: "float_literal",
    param: "value",
    kind: Kind::NotSource,
    issue: None,
    reason: GRAPHQL_WHOLE_SLICE_DOOR,
  },
  Exemption {
    module: "smear::lexer::graphqlx",
    entry: "identifier",
    param: "value",
    kind: Kind::NotSource,
    issue: None,
    reason: "One token's slice, re-cooked: the CST → AST projection hands in the bytes under a \
             single `Name` token and asks whether the shipped scanner reads exactly one \
             identifier over all of them — the same whole-slice question `LitInt::try_from` and \
             `LitFloat::try_from` answer beside it, which the census does not see only because \
             they are trait impls. It is text by construction — the answer borrows it back as the \
             name's payload, the same `&str` in and out — and the document it came from is already \
             verified and sliced by the caller. Test 4 does not acquit it because a free function \
             over one slice has no source type to hold.",
  },
  Exemption {
    module: "smear::lexer::graphqlx",
    entry: "int_in_block",
    param: "value",
    kind: Kind::NotSource,
    issue: None,
    reason: GRAPHQLX_BLOCK_WHOLE_SLICE_DOOR,
  },
  Exemption {
    module: "smear::lexer::graphqlx",
    entry: "float_in_block",
    param: "value",
    kind: Kind::NotSource,
    issue: None,
    reason: GRAPHQLX_BLOCK_WHOLE_SLICE_DOOR,
  },
  // ── §7.1.7 `extensions`, whose keys are the service's and not the document's ─────────────────
  Exemption {
    module: "smear::proto::extensions",
    entry: "Extensions::insert",
    param: "key",
    kind: Kind::NotSource,
    issue: None,
    reason: EXTENSION_KEY,
  },
  Exemption {
    module: "smear::proto::extensions",
    entry: "Extensions::get",
    param: "key",
    kind: Kind::NotSource,
    issue: None,
    reason: EXTENSION_KEY,
  },
  Exemption {
    module: "smear::proto::extensions",
    entry: "Extensions::remove",
    param: "key",
    kind: Kind::NotSource,
    issue: None,
    reason: EXTENSION_KEY,
  },
  // ── §7.1.3's driver-supplied entry, whose message is the driver's sentence ───────────────────
  Exemption {
    module: "smear::proto::request::error",
    entry: "RequestError::new",
    param: "message",
    kind: Kind::NotSource,
    issue: None,
    reason: "Draft §7.1.6's `message` for a request error the driver raised: a sentence the \
             service composes about the request — a parser's refusal reworded, a coercion \
             failure — and not the request document. It is `Executor::handle_field_error`'s \
             `message` one door over, and that one is acquitted by test 3 on its receiver; this \
             one is an associated function of `RequestError<V>`, which is parameterised by the \
             driver's value type and has no source type to hold, so test 3 has nothing to acquit \
             it on. The document the entry is about is the writer's `document`, recorded below; \
             the entry carries only spans into it, which constrain nobody.",
  },
  // ── §6.4.1's variable payload, whose name is the request's key ───────────────────────────────
  Exemption {
    module: "smear::proto::request",
    entry: "NamedVariable::new",
    param: "name",
    kind: Kind::NotSource,
    issue: None,
    reason: VARIABLE_NAME,
  },
  Exemption {
    module: "smear::proto::request",
    entry: "NamedVariable::set_name",
    param: "name",
    kind: Kind::NotSource,
    issue: None,
    reason: VARIABLE_NAME,
  },
  Exemption {
    module: "smear::proto::request",
    entry: "NamedVariable::with_name",
    param: "name",
    kind: Kind::NotSource,
    issue: None,
    reason: VARIABLE_NAME,
  },
  // ── The draft §7.2.1 writer — two of its `&str`s are output, five are genuinely narrow ───────
  //
  // Worth reading as a group, because the rule gets all seven right in the direction this table's
  // header calls evidence FOR it: `smear::json` writes JSON, and JSON is UTF-8 by definition, so
  // its output-side `&str`s are bytes on the way OUT rather than a caller's document on the way
  // in. The five that really are a document — a literal's source spelling, and the request's text
  // at four doors — are recorded as debt with an issue.
  //
  // The module is `graphql-proto`'s, which `smear` re-exports whole as `smear::json`, so the census
  // reads it where it is declared: under `smear::proto`, the path this table mounts that crate at.
  // The two doors that take a `WriteJson` are `smear`'s own and are read in `smear::json`.
  Exemption {
    module: "smear::proto::json",
    entry: "Json::string",
    param: "value",
    kind: Kind::NotSource,
    issue: None,
    reason: JSON_OUTPUT,
  },
  Exemption {
    module: "smear::proto::json",
    entry: "Object::key",
    param: "key",
    kind: Kind::NotSource,
    issue: None,
    reason: JSON_OUTPUT,
  },
  Exemption {
    module: "smear::proto::json",
    entry: "Json::graphql_string",
    param: "literal",
    kind: Kind::Tracked,
    issue: Some(122),
    reason: "A GraphQL string literal's SOURCE spelling, delimiters included, so the rule is right \
             that this one is a document where `Json::string` beside it is not. What the narrowing \
             costs today is exact and small: the two `WriteJson` implementations require \
             `S: AsRef<str>`, so a materialised value tree parsed over a `[u8]` backing — which \
             `smear-parser`'s own suite drives — has no writer. Widening is not a signature change \
             alone, which is why it is recorded rather than done: the byte lexer refuses a string \
             literal that is not UTF-8 (#246), but no type carries that fact — \
             `LitInlineStr<&[u8]>` reaches `LitInlineStr<&str>` through a `TryFrom` whose error is \
             `Utf8Error` — so an `AsRef<[u8]>` door needs a fifth `Error` variant for a literal \
             that is not UTF-8, and that variant is a public API decision about a case draft §2.1 \
             says a conforming document cannot contain. #122 owns the widening, and this parameter \
             is the whole of what it has to widen here.",
  },
  Exemption {
    module: "smear::json",
    entry: "write_response",
    param: "document",
    kind: Kind::Tracked,
    issue: Some(122),
    reason: WRITER_DOCUMENT,
  },
  Exemption {
    module: "smear::proto::json::response",
    entry: "write_response_with",
    param: "document",
    kind: Kind::Tracked,
    issue: Some(122),
    reason: WRITER_DOCUMENT,
  },
  Exemption {
    module: "smear::json",
    entry: "write_request_error_result",
    param: "document",
    kind: Kind::Tracked,
    issue: Some(122),
    reason: WRITER_DOCUMENT,
  },
  Exemption {
    module: "smear::proto::json::response",
    entry: "write_request_error_result_with",
    param: "document",
    kind: Kind::Tracked,
    issue: Some(122),
    reason: WRITER_DOCUMENT,
  },
  // ── The RFC 8259 reader, the writer's other half ─────────────────────────────────────────────
  Exemption {
    module: "smear::proto::json::reader",
    entry: "read",
    param: "input",
    kind: Kind::Structural,
    issue: None,
    reason: "A JSON text, which RFC 8259 §8.1 requires to be UTF-8 between systems, so the narrow \
             type is the format's and not this crate's: a caller holding the body as bytes runs \
             `core::str::from_utf8` over it once, which is the pass a byte door would have to make \
             before it could hand out a `&str` of anything it read. Nothing the reader returns \
             borrows the input — every string is decoded into the tape's own arena — so widening \
             the parameter would change what is checked where and not what is held. The design \
             takes `&str` (smear I/O design §9.1) and the machine is its caller. Test 3 does not \
             acquit it because a free function with a `usize` beside it has no source type to hold.",
  },
  // ── Draft §6.1 coercion: builder outputs, refusal messages, and variable lookup keys ─────────
  Exemption {
    module: "smear::proto::coerce",
    entry: "Refusal::new",
    param: "message",
    kind: Kind::NotSource,
    issue: None,
    reason: "A custom-scalar refusal message composed by the driver's `Build` implementation \
             about why a value failed coercion, never a GraphQL document. It mirrors \
             `RequestError::new`'s `message` one module over; test 3 does not acquit it because \
             `Refusal` carries no source type parameter.",
  },
  Exemption {
    module: "smear::proto::coerce",
    entry: "Build::string",
    param: "v",
    kind: Kind::NotSource,
    issue: None,
    reason: "A decoded GraphQL `String` or coerced `ID` value passed out to the driver's value \
             builder during coercion, already decoded to UTF-8 text from either RFC 8259 JSON or \
             a GraphQL `StringValue` literal. It is a coerced scalar datum on the way out, not a \
             caller's document on the way in, and `Build` carries no source type parameter.",
  },
  Exemption {
    module: "smear::proto::coerce",
    entry: "Build::enum_value",
    param: "name",
    kind: Kind::NotSource,
    issue: None,
    reason: "A schema-verified GraphQL enum value name borrowed from the schema's ASCII name \
             arena and passed out to the driver's value builder. It is a schema identifier on the \
             way out, not a caller's document, and `Build` carries no source type parameter.",
  },
  Exemption {
    module: "smear::proto::coerce",
    entry: "Build::object",
    param: "fields",
    kind: Kind::NotSource,
    issue: None,
    reason: "The schema-defined field names paired with coerced values passed out to the driver's \
             value builder for an input object. Every field name is borrowed from the schema's \
             ASCII name arena, not from a caller's document, and `Build` carries no source type \
             parameter.",
  },
  Exemption {
    module: "smear::proto::coerce",
    entry: "Build::custom_scalar",
    param: "name",
    kind: Kind::NotSource,
    issue: None,
    reason: "The schema-defined GraphQL scalar type name borrowed from the schema's ASCII name \
             arena so the driver's `Build` implementation can dispatch custom scalar coercion by \
             name. It is a schema identifier, not a document, and `Build` has no source parameter.",
  },
  Exemption {
    module: "smear::proto::coerce",
    entry: "Build::custom_scalar_literal",
    param: "name",
    kind: Kind::NotSource,
    issue: None,
    reason: "The schema-defined GraphQL scalar type name borrowed from the schema's ASCII name \
             arena so the driver's `Build` implementation can dispatch custom scalar literal \
             coercion by name. It is a schema identifier, not a document, and `Build` has no \
             source parameter.",
  },
  Exemption {
    module: "smear::proto::coerce",
    entry: "Coerced::get",
    param: "name",
    kind: Kind::Structural,
    issue: None,
    reason: "A GraphQL variable lookup key in the request's coerced variable map, the same key \
             space as `Values::variable`'s `name`. Variable names are ASCII `Name` tokens \
             admitted through `proto::variable_key` and stored as `Box<str>` keys; `Coerced<V>` \
             is parameterised by the driver's value type and carries no source type parameter.",
  },
  Exemption {
    module: "smear::proto::coerce",
    entry: "Coerced::int",
    param: "name",
    kind: Kind::Structural,
    issue: None,
    reason: "A GraphQL variable lookup key in the request's coerced variable map, identical to \
             `Coerced::get`'s `name` and `Values::variable`'s `name`. Variable names are ASCII \
             `Name` tokens admitted through `proto::variable_key`; `Coerced<V>` is parameterised \
             by the driver's value type and carries no source type parameter.",
  },
  // ── Query cost policy: server-configured argument and field names ───────────────────────────
  Exemption {
    module: "smear::proto::cost",
    entry: "CostPolicy::with_slicing_arguments",
    param: "names",
    kind: Kind::NotSource,
    issue: None,
    reason: "The operator-configured list of GraphQL slicing argument names (such as `first`, \
             `last`, `limit`) stored inside `CostPolicy` and serialised through `serde`. It is \
             deployment configuration, never a request document, and `CostPolicy` carries no \
             source type parameter.",
  },
  Exemption {
    module: "smear::proto::cost",
    entry: "CostPolicy::with_sized_fields",
    param: "names",
    kind: Kind::NotSource,
    issue: None,
    reason: "The operator-configured list of GraphQL sized list-field names (such as `edges`, \
             `nodes`) stored inside `CostPolicy` and serialised through `serde`. It is \
             deployment configuration, never a request document, and `CostPolicy` carries no \
             source type parameter.",
  },
  // ── Session resolver errors: caller-authored error messages ──────────────────────────────────
  Exemption {
    module: "smear::proto::session::resolve",
    entry: "FieldError::new",
    param: "message",
    kind: Kind::NotSource,
    issue: None,
    reason: "Draft §7.1.6's error message composed by the driver's resolver or subscription \
             source, never a GraphQL document. It mirrors `RequestError::new` and \
             `coerce::Refusal::new`; test 3 does not acquit it because `FieldError<V>` is \
             parameterised by the driver's value type and carries no source type parameter.",
  },
];

/// The writer's output-side `&str`s: not a caller's document in either direction.
const JSON_OUTPUT: &str = "Bytes on the way OUT, not a document on the way in. This parameter is content the writer quotes \
   and escapes into a JSON string, and RFC 8259 §8.1 makes a JSON document exchanged between \
   systems UTF-8 — so the narrow type is the format's and not this crate's. The sink is a \
   `core::fmt::Write`, which accepts `&str` and nothing else, so a byte-slice door would have to \
   validate UTF-8 and refuse, adding a failure mode to a call that today cannot fail for a reason \
   of its own. Test 3 does not acquit it because `Json<W>`'s parameter is the SINK and carries no \
   source type, which is right: there is no document here for it to have carried.";

/// Why the four writer doors take the request's document as `&str`.
const WRITER_DOCUMENT: &str = "The source text the request was parsed from, read for exactly one thing: turning the byte \
   spans `graphql-proto` records on a field error, and a driver carries on a request error, into \
   draft §7.1.2's `line` and `column`. It is genuinely a document and the rule is right to convict \
   it. Widening it belongs to #122 and is not free the way the schema doors are: the column is \
   counted in CHARACTERS, so an `AsRef<[u8]>` door either decodes UTF-8 as it walks — and must \
   then decide what a malformed sequence counts as, inside a function whose whole job is to name a \
   position — or silently changes the unit to bytes and reports a different column for the same \
   token. Recorded rather than guessed. One parameter on four doors, two to a body, and all four \
   resolve through the same index.";

/// Refuses a table that would let a narrowing through without an argument.
pub fn validate() -> Vec<String> {
  EXEMPTIONS
    .iter()
    .enumerate()
    .flat_map(|(index, exemption)| check_one(exemption, index))
    .collect()
}

/// The two guards on a written reason, wherever a table records one.
///
/// Shared with the diagnostic census's own table rather than restated there: what makes an
/// exemption an argument is one decision, and a second copy of it is a second threshold that
/// drifts from this one.
pub fn reason_problems(reason: &str, at: &str) -> Vec<String> {
  let mut problems = Vec::new();
  let reason = reason.trim();
  if reason.len() < MIN_REASON {
    problems.push(format!(
      "{at}: the reason is {} bytes and the census requires at least {MIN_REASON}. An exemption \
       is a claim that a narrowing is acceptable; a claim that short is not one",
      reason.len()
    ));
  }
  let lowered = reason.to_ascii_lowercase();
  if let Some(placeholder) = PLACEHOLDERS.iter().find(|p| lowered.contains(**p)) {
    problems.push(format!(
      "{at}: the reason contains the placeholder {placeholder:?}, which is what a missing reason \
       looks like when someone has to fill a required field"
    ));
  }
  problems
}

/// The guards, on one record. Public so the selftest can hand it a deliberately broken one.
pub fn check_one(exemption: &Exemption, index: usize) -> Vec<String> {
  let at = format!(
    "exemption {} ({}::{} / {})",
    index, exemption.module, exemption.entry, exemption.param
  );
  let mut problems = reason_problems(exemption.reason, &at);
  match (exemption.kind, exemption.issue) {
    (Kind::Tracked, None) => problems.push(format!(
      "{at}: a tracked narrowing must name the issue that owns it, or it is debt with nowhere to \
       be paid"
    )),
    (Kind::Structural | Kind::NotSource, Some(issue)) => problems.push(format!(
      "{at}: it is recorded as {:?} — nothing anyone closes — and yet names issue #{issue}. One \
       of the two is wrong",
      exemption.kind
    )),
    _ => {}
  }
  if exemption.module.is_empty() || exemption.entry.is_empty() || exemption.param.is_empty() {
    problems.push(format!("{at}: module, entry and param must all be named"));
  }
  problems
}

impl Exemption {
  pub fn matches(&self, module: &str, entry: &str, param: &str) -> bool {
    self.module == module && self.entry == entry && (self.param == "*" || self.param == param)
  }

  pub fn label(&self) -> String {
    match (self.kind, self.issue) {
      (Kind::Tracked, Some(issue)) => format!("TRACKED al8n/smear#{issue}"),
      (Kind::Tracked, None) => "TRACKED (no issue — invalid)".to_string(),
      (Kind::Structural, _) => "STRUCTURAL".to_string(),
      (Kind::NotSource, _) => "NOT SOURCE — the rule misfired".to_string(),
    }
  }
}
