//! Recovery: a grammar error becomes a diagnostic and, where there is anything to attribute,
//! an `Error` node; the parse then continues. `finish` gap-tiles anything left uncovered, so
//! text fidelity holds regardless.
//!
//! # What is here and what is in the substrate
//!
//! Everything below is **table**: the head sets an "expected one of" diagnostic names,
//! this dialect's three balanced pairs, its restart predicate and its definition-start
//! predicate. The *logic* — report, skip, attribute, guarantee progress — is
//! [`crate::lossless::recover`]'s, shared with every dialect, and its module docs carry the
//! reasoning about `sync_balanced`'s two no-progress cases and the termination rule that follows
//! from them.
//!
//! The wrappers at the bottom exist so a production still writes
//! `unexpected::<Src, Ctx>(inp, VALUE_HEADS)` rather than a five-argument call naming this
//! dialect's tables at every one of ~40 sites. They add no behaviour, exactly as `trivia.rs`'s do.

use smear_lexer::graphql::{
  ContextualKeyword,
  lossless::{LosslessToken, LosslessTokenKind as Kind},
};
use tokora::{
  SimpleSpan,
  cache::{Cache as _, PeekedTokenExt as _},
  error::{UnclosedBrace, UnclosedBracket, UnclosedParen},
  input::Balance,
  span::Spanned,
  utils::{
    DowncastRef,
    typenum::{U2, U3, U4, U5},
  },
};

use crate::graphql::{GraphQL, kinds::SyntaxKind as K};

crate::lossless::directive_location_predicate!(smear_lexer::graphql::ContextualKeyword);

use super::{
  GraphqlLosslessLexer, GraphqlLosslessToken,
  trivia::{kind_of, peek_as, peek_kind},
};

/// The token kinds a `Value` may begin with — what an "expected a value" diagnostic names.
///
/// `true`, `false` and `null` are `Identifier`s to the lexer, so they need no entry of their
/// own; the value dispatcher separates them on their spelling, not on their kind.
pub(crate) const VALUE_HEADS: &[Kind] = &[
  Kind::Dollar,
  Kind::Int,
  Kind::Float,
  Kind::InlineString,
  Kind::BlockString,
  Kind::LBracket,
  Kind::LBrace,
  Kind::Identifier,
];

/// The token kinds a `Value[Const]` may begin with — [`VALUE_HEADS`] without the `$`.
///
/// `Variable` is not a production of `Value[Const]` at all, so a const position expects
/// everything a value position does *except* a variable. The two sets are written out rather
/// than filtered because both are consumed as `&'static [Kind]`, and a `const fn` filter over a
/// slice cannot produce one.
pub(crate) const CONST_VALUE_HEADS: &[Kind] = &[
  Kind::Int,
  Kind::Float,
  Kind::InlineString,
  Kind::BlockString,
  Kind::LBracket,
  Kind::LBrace,
  Kind::Identifier,
];

/// The token kinds an `ObjectField` may begin with.
pub(crate) const OBJECT_FIELD_HEADS: &[Kind] = &[Kind::Identifier];

/// The token kinds a `Type` may begin with: a name, or the `[` of a list type.
///
/// The `!` of a `NonNullType` is not among them — it is a *suffix*, so no type reference ever
/// starts with one, and a `!` in head position is exactly the mistake this set names.
pub(crate) const TYPE_HEADS: &[Kind] = &[Kind::Identifier, Kind::LBracket];

/// The token kinds an `Argument` may begin with.
pub(crate) const ARGUMENT_HEADS: &[Kind] = &[Kind::Identifier];

/// The token kinds a `Selection` may begin with: a field's name, or the `...` of a fragment
/// spread or inline fragment.
pub(crate) const SELECTION_HEADS: &[Kind] = &[Kind::Identifier, Kind::Spread];

/// The token kinds that may follow a `...`: a fragment name or the `on` of a type condition
/// (both `Identifier`s), a directive's `@`, or the `{` of an untyped inline fragment's
/// selection set.
pub(crate) const SPREAD_TAIL_HEADS: &[Kind] = &[Kind::Identifier, Kind::At, Kind::LBrace];

/// The token kinds a type condition may begin with — one, and it stands for two positions.
///
/// `on` and the name after it are both `Identifier`s, and `expectation_of` collapses every
/// token-kind expectation set onto
/// [`Expectation::Unspecified`](crate::graphql::error::Expectation::Unspecified) anyway, so a
/// second set naming the keyword would report the same sentence. The precise
/// "expected the keyword `on`" wording needs the dialect error rather than tokora's
/// token-kind one, and no production here carries the bound that would reach it.
pub(crate) const TYPE_CONDITION_HEADS: &[Kind] = &[Kind::Identifier];

/// The token kinds a `VariableDefinition` may begin with: its `$`, or the leading string of a
/// description — `VariableDefinition : Description? Variable : Type …`, so both string kinds
/// are heads here and the `$` is only the most common one.
pub(crate) const VARIABLE_DEFINITION_HEADS: &[Kind] =
  &[Kind::InlineString, Kind::BlockString, Kind::Dollar];

/// The token kinds an executable definition may begin with: the leading string of a
/// description, the `{` of a shorthand operation, or the
/// `query`/`mutation`/`subscription`/`fragment` keyword — an `Identifier` to the lexer, which
/// is why the set cannot be finer than this.
pub(crate) const EXECUTABLE_DEFINITION_HEADS: &[Kind] = &[
  Kind::InlineString,
  Kind::BlockString,
  Kind::LBrace,
  Kind::Identifier,
];

/// The token kinds that may follow a description on a definition: the keyword that opens the
/// described definition, and nothing else.
///
/// Every alternative that carries a `Description?` opens with a keyword — an `Identifier` to
/// the lexer. The one that does not is the shorthand `OperationDefinition : SelectionSet`, so
/// this set is [`EXECUTABLE_DEFINITION_HEADS`] minus the two string kinds a description cannot
/// follow itself with, and minus the `{` that is the whole point of the exclusion.
pub(crate) const DESCRIBED_DEFINITION_HEADS: &[Kind] = &[Kind::Identifier];

/// The token kinds a described SDL member may begin with: its own name, or the leading string
/// of a description.
///
/// One set for `FieldDefinition`, `InputValueDefinition` and `EnumValueDefinition` — all three
/// are `Description? Name …`, so they open on exactly the same three kinds and a set per
/// production would name the same three kinds three times.
pub(crate) const DESCRIBED_MEMBER_HEADS: &[Kind] =
  &[Kind::InlineString, Kind::BlockString, Kind::Identifier];

/// The token kinds a `NamedType` may begin with — one, and it stands for five positions: an
/// interface in an `implements` clause, a member of a union, a root operation type's target, a
/// directive location, and a `FragmentName`.
///
/// The last two are *spelling* rules — `DirectiveLocation` admits twenty names and
/// `FragmentName` is `Name but not "on"` — which this kind-level set cannot express and does not
/// try to: `lossless/mod.rs`'s `expectation_of` collapses every token-kind expectation onto
/// [`Expectation::Unspecified`](crate::graphql::error::Expectation::Unspecified) anyway, so a finer
/// set here would report the same sentence. The precise wording needs the dialect error rather than
/// tokora's token-kind one, and no production here carries the bound that would reach it — the
/// ruling [`TYPE_CONDITION_HEADS`] already records for the keyword `on`.
pub(crate) const NAME_HEADS: &[Kind] = &[Kind::Identifier];

/// The token kinds a `RootOperationTypeDefinition` may begin with: the `query`, `mutation` or
/// `subscription` keyword, all `Identifier`s to the lexer.
pub(crate) const OPERATION_TYPE_HEADS: &[Kind] = &[Kind::Identifier];

/// The token kinds any definition may begin with — the top-level dispatch's set, and the widest
/// in this file: a description's string, the `{` of a shorthand operation, or a keyword.
pub(crate) const DEFINITION_HEADS: &[Kind] = &[
  Kind::InlineString,
  Kind::BlockString,
  Kind::LBrace,
  Kind::Identifier,
];

/// The token kinds a type-system definition or extension may begin with — [`DEFINITION_HEADS`]
/// without the shorthand operation's `{`, since no type-system definition is anonymous.
pub(crate) const TYPE_SYSTEM_DEFINITION_HEADS: &[Kind] =
  &[Kind::InlineString, Kind::BlockString, Kind::Identifier];

/// The token kinds that may follow an `extend`: the shape keyword, an `Identifier` to the
/// lexer.
pub(crate) const TYPE_EXTENSION_HEADS: &[Kind] = &[Kind::Identifier];

/// The token kinds that may open a `ScalarTypeExtension`'s tail. The grammar gives it exactly
/// one shape — `extend scalar Name Directives` — so its directives are mandatory where every
/// other definition's are optional.
pub(crate) const SCALAR_EXTENSION_TAIL_HEADS: &[Kind] = &[Kind::At];

/// The token kinds that may open a `DirectiveExtension`'s tail. Like a scalar extension, it has
/// exactly one shape — `extend directive @ Name Directives` — so its directives are mandatory.
pub(crate) const DIRECTIVE_EXTENSION_TAIL_HEADS: &[Kind] = &[Kind::At];

/// The token kinds that may open an `ObjectTypeExtension`'s or `InterfaceTypeExtension`'s tail:
/// `implements` (an `Identifier`), a directive's `@`, or a fields definition's `{`.
pub(crate) const OBJECT_EXTENSION_TAIL_HEADS: &[Kind] = &[Kind::Identifier, Kind::At, Kind::LBrace];

/// The token kinds that may open a `UnionTypeExtension`'s tail: a directive's `@` or the `=` of
/// a union member list.
pub(crate) const UNION_EXTENSION_TAIL_HEADS: &[Kind] = &[Kind::At, Kind::Equal];

/// The token kinds that may open an `EnumTypeExtension`'s, `InputObjectTypeExtension`'s or
/// `SchemaExtension`'s tail: a directive's `@` or the `{` of the block that follows.
pub(crate) const BLOCK_EXTENSION_TAIL_HEADS: &[Kind] = &[Kind::At, Kind::LBrace];

/// The token kinds a `SchemaDefinition`'s root-operation block may begin with.
pub(crate) const ROOT_OPERATION_TYPES_HEADS: &[Kind] = &[Kind::LBrace];

/// The `)` a parenthesised list closes with: what such a list reports as expected where it
/// stops short of one, at a `}` that belongs to a block around it. See
/// [`closes_enclosing_block`].
pub(crate) const PARENS_CLOSER_HEADS: &[Kind] = &[Kind::RParen];

/// The `]` a list type or a list value closes with, reported as [`PARENS_CLOSER_HEADS`] is.
pub(crate) const LIST_CLOSER_HEADS: &[Kind] = &[Kind::RBracket];

pub(crate) use crate::lossless::recover::opener_span;

/// Whether `kind` closes one of GraphQL's three delimiter pairs.
///
/// Asked where the grammar requires exactly one component — a type after a `:`, a value after
/// an `=` — and the head starts none. A closer there is the closer of the block the position
/// stands in, so it is reported and left for that block's own loop, where every other head is
/// junk to consume. Consuming it would cost the block its end and everything after the block
/// with it.
#[inline]
pub(crate) const fn is_closer(kind: Kind) -> bool {
  matches!(kind, Kind::RParen | Kind::RBracket | Kind::RBrace)
}

/// Whether a `}` at the head of a list delimited by `(` or `[` belongs to a block around the
/// list, and so is not the list's to consume.
///
/// `open_at` is the lexer's count of open braces right after the list's own opener was read,
/// and `now` is the count at the committed position: the `}` at the head is only peeked, so it
/// is not in `now` yet. The `}` closes a brace that was open before the list began exactly when
/// one was (`open_at > 0`) and the list's own content has left none of its own open
/// (`now <= open_at`). The list then reports its own closer as missing and returns, and the
/// block's loop finds its `}` where it stands. Taking it as junk would cost the block its end,
/// and hand the list everything after the block.
///
/// In the two other cases the `}` stays junk of the list. With no brace open before the list it
/// closes nothing and is a stray; with more open now than then it closes a brace the list's own
/// content opened. A `)` or `]` that is not the list's own is junk too, as it has always been:
/// no count tells a stray one from an enclosing one.
#[inline]
pub(crate) const fn closes_enclosing_block(open_at: usize, now: usize) -> bool {
  open_at > 0 && now <= open_at
}

/// Where a recovery is willing to stop: a token that could start something the caller knows
/// how to parse, or a closer the enclosing shape knows how to consume.
///
/// The closers are in the set even though nothing starts with one — stopping *before* `]` is
/// what lets an enclosing `list_value` close on its own delimiter instead of running to end of
/// input. The skip stops at this only where its depth over every pair is zero, so a `]` inside
/// nesting it opened is crossed rather than mistaken for the enclosing one. No hole
/// [`crate::lossless::recover::unexpected`] keeps holds a `}` met while none of the skip's own
/// braces was open: see its docs.
///
/// # One set, not one per position
///
/// The set is deliberately the **union** of every head this suite can restart at, rather than
/// the caller's own head set. A recovery that stopped only at heads the *current* production
/// accepts would run past the closer that ends it, and past the head of the sibling that
/// follows — so a stray token inside a field would cost the rest of the selection set. Stopping
/// early costs at most one extra `Error` node; stopping late costs a subtree.
///
/// **`Spread` was added in Task 7 and is the only head that is not also a value head.** A
/// `...` starts a selection, so a set that stopped only at names would skip straight over a
/// fragment spread and fold it into the junk before it — pinned by
/// `junk_before_a_spread_does_not_swallow_it`. `At`, `Colon` and `Bang` stay out: none of them
/// begins a production this suite can restart at, so stopping there would only split one
/// `Error` node into two.
#[inline]
fn is_sync_point(kind: Kind) -> bool {
  matches!(
    kind,
    Kind::Dollar
      | Kind::Int
      | Kind::Float
      | Kind::InlineString
      | Kind::BlockString
      | Kind::LBracket
      | Kind::LBrace
      | Kind::Identifier
      | Kind::Spread
      | Kind::RBracket
      | Kind::RBrace
      | Kind::RParen
  )
}

/// Whether `token` begins a top-level definition — the predicate the **catch** arm of
/// [`document`](super::document::document) resynchronises to, and a strictly narrower set than
/// [`is_sync_point`].
///
/// # Why not `is_sync_point`
///
/// The two arms recover from different situations and want different answers. An *unrecognised
/// head* means the parser has not started anything yet, so the widest set that can restart
/// anything at all is right — that is [`unexpected`]'s. A *production `Err`* means a definition
/// was half-parsed and its remaining body is wreckage; stopping at the first name inside that
/// body would hand the document loop a `type`-less field to re-fail on, one token at a time.
/// Skipping to the next keyword costs one `Error` node for the whole wreck.
///
/// # The shorthand `{` is deliberately absent
///
/// `{` opens a shorthand operation and so *is* a definition head — but including it here would
/// make the scan stop on the very brace that usually opens the wreckage (`type { … }`),
/// returning a zero-skip hole and degrading this helper to a consume-one loop. A shorthand
/// operation after junk is still found, by the other arm: [`is_sync_point`] carries `LBrace`.
///
/// A description's string is present, because a string is where a described definition starts
/// and the next loop turn can parse one.
#[inline]
fn is_definition_start(kind: Kind, keyword: Option<ContextualKeyword>) -> bool {
  match kind {
    Kind::InlineString | Kind::BlockString => true,
    Kind::Identifier => restarts_a_root(keyword),
    _ => false,
  }
}

/// Whether `keyword` is one of the thirteen spellings [`is_definition_start`] restarts a root at.
///
/// One table for the two: a list on a header ends in front of no keyword a root would not restart
/// at.
#[inline]
const fn restarts_a_root(keyword: Option<ContextualKeyword>) -> bool {
  matches!(
    keyword,
    Some(
      ContextualKeyword::Query
        | ContextualKeyword::Mutation
        | ContextualKeyword::Subscription
        | ContextualKeyword::Fragment
        | ContextualKeyword::Schema
        | ContextualKeyword::Directive
        | ContextualKeyword::Scalar
        | ContextualKeyword::Type
        | ContextualKeyword::Interface
        | ContextualKeyword::Union
        | ContextualKeyword::Enum
        | ContextualKeyword::Input
        | ContextualKeyword::Extend
    )
  )
}

/// [`crate::lossless::recover::keyword_of`] with this dialect's keyword projection pinned.
///
/// The wrapper exists so the two predicates below read as membership tests over a named enum
/// rather than as turbofished downcasts.
#[inline]
fn keyword_of<T: DowncastRef<ContextualKeyword>>(token: &T) -> Option<ContextualKeyword> {
  crate::lossless::recover::keyword_of(token)
}

/// GraphQL's three delimiter pairs, for the recovery scans' depth counting.
///
/// The pair identity is a `u8` rather than a bespoke enum because a scan asks it one thing:
/// whether it is `b'{'`. Both scans count every pair in one depth, blind to which closer answers
/// which opener; [`crate::lossless::recover::unexpected`] also watches the braces it opens, and
/// keeps no hole holding a `}` it did not open.
#[inline]
fn delimiters(kind: &Kind) -> Balance<u8> {
  match kind {
    Kind::LParen => Balance::Open(b'('),
    Kind::RParen => Balance::Close(b'('),
    Kind::LBracket => Balance::Open(b'['),
    Kind::RBracket => Balance::Close(b'['),
    Kind::LBrace => Balance::Open(b'{'),
    Kind::RBrace => Balance::Close(b'{'),
    _ => Balance::Neutral,
  }
}

// ---------------------------------------------------------------------------------------------
// A list on a definition's header, and what it ends in front of.
//
// GraphQLx's twin, with this dialect's tables: its thirteen restart keywords, its extension
// dispatch, no `where` and no module. A list between parentheses stands in a member where a
// member's production calls it, and on a header where a definition's own production does. A
// header's has no `}` to end at, since no brace of its definition is open, so one that has lost
// its `)` read the definition's body as members and the next definition's keyword as a member's
// name, and lost both definitions at the `:` it then missed: smear issue #295. The header's
// entries, `directive.rs`'s `header_directives` and `definition.rs`'s
// `header_arguments_definition`, take their owner as one of the markers below. Such a list ends,
// unclosed, in front of what its owner reads next and in front of the start of a definition, where
// a test below finds that to be what stands at its head, and it reads as before everywhere else. A
// member's entries are not touched.
//
// A head a valid list can hold, a name or a description's string, is decided through the peek
// window, read no further than the member there would read and no further than the cache retains,
// and a stop reports the `:` that member would miss, the token the window found. Where a window
// meets the end of input across a run of lexer errors, the parse lexes that run a second time and
// charges it twice, a ruled exception al8n/tokora#380 tracks: the run is the document's tail, and
// its first lexer error is the first error either way, so no definition is lost. A head no valid
// list holds is reported first, as `unexpected` reports it, and decided behind that report by a
// look-ahead that is given back. So is a directive definition's location spelled like a keyword a
// root restarts at, which no valid location is: the locations end in front of it only where the
// definition that keyword begins reads its head, and then its header, with no report by its own
// production's steps, and main's reading of the token behind the name builds nothing there, or
// where the head is an operation's with no name at a mixed root or a whole extension's, whose node
// holds main's. Everywhere else the name is a location, as main reads it.
//
// A look-ahead finds its evidence only where every token it crosses on the way passes one step,
// `cross`: no name a root restarts at with anything but a `:` behind it, no `{` but the owner's
// body's, no word the owner's list stops at in a member's place directly inside a directive's
// arguments, and no bracket that closes out of order or nests deeper than the parse has left.
// Behind their own report, main's skip and root rebuild a definition from any part of the text that
// nobody asked, so the step asks every part.
// ---------------------------------------------------------------------------------------------

/// Whether `keyword` names what an `extend` extends: the eight `document.rs`'s
/// `type_system_extension` dispatches on.
#[inline]
const fn is_extendable(keyword: Option<ContextualKeyword>) -> bool {
  matches!(
    keyword,
    Some(
      ContextualKeyword::Schema
        | ContextualKeyword::Directive
        | ContextualKeyword::Scalar
        | ContextualKeyword::Type
        | ContextualKeyword::Interface
        | ContextualKeyword::Union
        | ContextualKeyword::Enum
        | ContextualKeyword::Input
    )
  )
}

/// Whether a definition starts at a name spelled `keyword` that a token of `kind`, spelled
/// `spelled`, stands behind: the name is one a root restarts at, and the token behind it is
/// neither a `:`, which makes the name a member's, nor a second such keyword, at which a root
/// would restart instead. `extend` and the keyword of what it extends are one start.
#[inline]
const fn starts_with(
  keyword: Option<ContextualKeyword>,
  kind: Kind,
  spelled: Option<ContextualKeyword>,
) -> bool {
  if !restarts_a_root(keyword) {
    return false;
  }
  match kind {
    Kind::Colon => false,
    Kind::Identifier if restarts_a_root(spelled) => {
      matches!(keyword, Some(ContextualKeyword::Extend)) && is_extendable(spelled)
    }
    _ => true,
  }
}

/// Whether `repeatable` or `on` is the word its owner reads next where a token of `kind`, spelled
/// `spelled`, stands behind it: [`starts_with`]'s test of what stands behind, a `:` making the
/// word a member's name and a keyword a root restarts at the start of a definition.
#[inline]
const fn word_goes_on(kind: Kind, spelled: Option<ContextualKeyword>) -> bool {
  match kind {
    Kind::Colon => false,
    Kind::Identifier => !restarts_a_root(spelled),
    _ => true,
  }
}

/// Whether a name spelled `keyword`, which a look-ahead crosses on its way to its evidence, may be
/// the keyword of a definition that begins there, `behind` the kind of the token behind it: the
/// keyword is one a root restarts at, and anything but a `:` stands behind it, the end of input
/// included. Main's skip and root, behind their own report, build a definition at such a name, a
/// bare one where nothing names it, so what follows it is no evidence for the owner. Every name
/// crossed is asked so, at every depth: a directive's, a member's, and any inside a directive's
/// arguments or a body. Behind a `:` the name is a member's: a definition main builds from a
/// keyword with a `:` or the end of input behind it is not counted lost, and the end of input
/// refuses all the same, which only removes stops.
#[inline]
const fn may_start(keyword: Option<ContextualKeyword>, behind: Option<Kind>) -> bool {
  restarts_a_root(keyword) && !matches!(behind, Some(Kind::Colon))
}

/// How many brackets a look-ahead's crossing holds open at most. A crossing that would nest
/// deeper finds no evidence, which only removes stops; the bound keeps the crossing's state in a
/// fixed array.
const CROSS_CAP: usize = 32;

/// The brackets a look-ahead's crossing holds open, innermost last, each as the closer that
/// answers it: one stack over both pairs this dialect has, `()` and `[]`, with the opener of what
/// it crosses at its bottom: a body's own `{`, or a directive's arguments' own `(`. Where the
/// location rule crosses a header's argument list, an object value's `{` is held on it too, and
/// its `}` answers it.
#[derive(Debug, Clone, Copy)]
pub(crate) struct Crossing {
  closers: [Kind; CROSS_CAP],
  depth: usize,
  /// Whether the last token crossed puts the next one in no member's place: see
  /// [`Crossing::valued`].
  valued: bool,
}

impl Crossing {
  /// A crossing that holds nothing open.
  const fn new() -> Self {
    Self {
      closers: [Kind::RParen; CROSS_CAP],
      depth: 0,
      valued: false,
    }
  }

  /// Whether the last token crossed puts the next one where no member of a list stands: behind an
  /// argument's or an input value's `:`, a default's `=`, a directive's `@` or a variable's `$`. A
  /// list's production asks its owner's words only where a member stands, so a crossing asks them
  /// nowhere this answers `true`.
  const fn valued(&self) -> bool {
    self.valued
  }

  /// Records a token crossed that neither opens nor closes a bracket, of `kind`.
  const fn passed(&mut self, kind: Kind) {
    self.valued = matches!(kind, Kind::Colon | Kind::Equal | Kind::At | Kind::Dollar);
  }

  /// How many brackets it holds open.
  const fn depth(&self) -> usize {
    self.depth
  }

  /// The closer that answers the innermost bracket it holds open, where it holds one.
  const fn innermost(&self) -> Option<Kind> {
    if self.depth == 0 {
      None
    } else {
      Some(self.closers[self.depth - 1])
    }
  }

  /// Holds open a bracket that `closer` answers: `false` where [`CROSS_CAP`] are open already.
  const fn enter(&mut self, closer: Kind) -> bool {
    if self.depth == CROSS_CAP {
      return false;
    }
    self.closers[self.depth] = closer;
    self.depth += 1;
    self.valued = false;
    true
  }

  /// Closes the innermost bracket it holds open.
  const fn leave(&mut self) {
    self.depth = self.depth.saturating_sub(1);
    self.valued = false;
  }
}

/// Whether the reading that would take a look-ahead's evidence has room for `stack` frames, the
/// brackets the crossing holds open where it asks, the one at hand among them, at a parser depth
/// of `depth` under a ceiling of `limitation`, with two frames kept back. Both numbers are the
/// parser's own, `InputRef::recursion`'s, which every production that reads a bracket descends
/// against; the lexer's tally of open brackets is no measure of them, since a closer that answers
/// nothing lowers it while the frames stay held.
#[inline]
const fn fits(depth: usize, limitation: usize, stack: usize) -> bool {
  stack.saturating_add(2) <= limitation.saturating_sub(depth)
}

/// How many tokens a look-ahead takes at most, trivia among them, from where it starts. One that
/// would take more finds no evidence, and the list reads as main reads it. The bound keeps what a
/// look-ahead lexes, and gives back to be lexed again, to a constant at each head it is made at,
/// however long a run of trivia or of crossed tokens stands there. A run of lexer errors is no
/// token: tokora lexes it whole inside the one read that meets it and hands the parser none of
/// it, so the cap does not count it, and a look-ahead lexes such a run in full where it reaches
/// one. What it lexes there, with everything else it lexes, is left out of the recovery scan
/// allowance and counted by the look-ahead meter instead, which bounds the runs the cap cannot:
/// `crate::lossless::recover::allowances` reads both.
const LOOK_AHEAD_CAP: usize = 256;

/// What a look-ahead may still take of [`LOOK_AHEAD_CAP`], and whether it has met the cap, behind
/// which nothing it reads is evidence.
#[derive(Debug, Clone, Copy)]
pub(crate) struct Reach {
  left: usize,
  spent: bool,
}

impl Reach {
  /// The whole of [`LOOK_AHEAD_CAP`].
  const fn new() -> Self {
    Self {
      left: LOOK_AHEAD_CAP,
      spent: false,
    }
  }

  /// Whether the look-ahead has met the cap.
  const fn spent(&self) -> bool {
    self.spent
  }

  /// One token more: `false` where the cap is met, which spends the reach.
  const fn take(&mut self) -> bool {
    if self.left == 0 {
      self.spent = true;
      return false;
    }
    self.left -= 1;
    true
  }
}

/// The owner of a list on a definition's header, as a type: what the owner's production reads
/// behind the list, in front of which the list ends.
///
/// A marker has no size, so a call passes nothing for one, and each constant is folded into the
/// loop compiled for its owner. Every marker states all three.
pub(crate) trait Header: Copy {
  /// A body, `{ … }`, behind the owner's directives: an object, an interface, an input object, an
  /// enum, a schema, and the extension of each.
  const BODY: bool;
  /// A union's members, `= …`: a union and its extension.
  const MEMBERS: bool;
  /// `repeatable` and `on`: a directive definition, behind its own list and behind its
  /// directives.
  const TAIL: bool;
}

/// An object's, an interface's, an input object's, an enum's and a schema's header, and their
/// extensions': a body.
#[derive(Debug, Clone, Copy)]
pub(crate) struct BodyHeader;

impl Header for BodyHeader {
  const BODY: bool = true;
  const MEMBERS: bool = false;
  const TAIL: bool = false;
}

/// A union's header and its extension's: the members.
#[derive(Debug, Clone, Copy)]
pub(crate) struct UnionHeader;

impl Header for UnionHeader {
  const BODY: bool = false;
  const MEMBERS: bool = true;
  const TAIL: bool = false;
}

/// A directive definition's header, behind its own list and behind its directives: `repeatable`,
/// then `on`.
#[derive(Debug, Clone, Copy)]
pub(crate) struct DirectiveHeader;

impl Header for DirectiveHeader {
  const BODY: bool = false;
  const MEMBERS: bool = false;
  const TAIL: bool = true;
}

/// A scalar's header, a scalar extension's and a directive extension's: nothing behind the
/// directives.
#[derive(Debug, Clone, Copy)]
pub(crate) struct BareHeader;

impl Header for BareHeader {
  const BODY: bool = false;
  const MEMBERS: bool = false;
  const TAIL: bool = false;
}

/// Whether a list on `owner`'s header asks at a head of `kind` that no valid list holds: at a `{`
/// where the owner reads a body, at an `=` where it reads a union's members, and at each other
/// such head its caller hands it.
#[inline]
pub(crate) fn asks<O: Header>(_: O, kind: Kind) -> bool {
  match kind {
    Kind::LBrace => O::BODY,
    Kind::Equal => O::MEMBERS,
    _ => true,
  }
}

/// Whether `keyword` is a word `owner` reads next: `repeatable` and `on` on a directive
/// definition.
#[inline]
fn ends_at_word<O: Header>(_: O, keyword: Option<ContextualKeyword>) -> bool {
  match keyword {
    Some(ContextualKeyword::Repeatable | ContextualKeyword::On) => O::TAIL,
    _ => false,
  }
}

/// Where a directive definition stands, as a type: whether the root around it reads the executable
/// definitions, which decides what main's reading builds behind a location spelled like a keyword.
///
/// A marker has no size, so a call passes nothing for one, and the constant is folded into each
/// instance of the chain that carries it: `definition.rs`'s `type_system_definition`, its
/// `directive_definition`, `directive_locations` and `location_name`, and [`location_ends`].
pub(crate) trait Items: Copy {
  /// `query`, `mutation`, `subscription` and `fragment` start definitions, and a `{` a shorthand
  /// operation: at a mixed root. At a type-system root they are junk.
  const EXECUTABLE: bool;
}

/// A mixed root's items: every definition, the executable ones among them.
#[derive(Debug, Clone, Copy)]
pub(crate) struct MixedItems;

impl Items for MixedItems {
  const EXECUTABLE: bool = true;
}

/// A type-system root's items: the type-system definitions and extensions alone.
#[derive(Debug, Clone, Copy)]
pub(crate) struct SchemaItems;

impl Items for SchemaItems {
  const EXECUTABLE: bool = false;
}

/// Whether `items` reads the executable definitions.
#[inline]
fn executable<I: Items>(_: I) -> bool {
  I::EXECUTABLE
}

/// Whether `keyword` is an executable definition's: `query`, `mutation`, `subscription` and
/// `fragment`.
#[inline]
const fn is_executable_keyword(keyword: Option<ContextualKeyword>) -> bool {
  matches!(
    keyword,
    Some(
      ContextualKeyword::Query
        | ContextualKeyword::Mutation
        | ContextualKeyword::Subscription
        | ContextualKeyword::Fragment
    )
  )
}

/// Whether `keyword` is an operation's type: `query`, `mutation` or `subscription`.
#[inline]
const fn is_operation_keyword(keyword: Option<ContextualKeyword>) -> bool {
  matches!(
    keyword,
    Some(ContextualKeyword::Query | ContextualKeyword::Mutation | ContextualKeyword::Subscription)
  )
}

/// Whether a root that reads the executable definitions where `executable` says so dispatches at
/// a name spelled `keyword`: every keyword a root restarts at at a mixed root, and at a type-system
/// root the eight type-system keywords and `extend`.
#[inline]
const fn dispatches(keyword: Option<ContextualKeyword>, executable: bool) -> bool {
  restarts_a_root(keyword) && (executable || !is_executable_keyword(keyword))
}

/// Lenient(B), the location rule's reading of main at `b`, the first token that is no trivia
/// behind the keyword-spelled location, spelled `spelled`: whether main, which reads the name as a
/// location and goes on at `b`, certainly builds nothing counted there. It reads `b` and, at a
/// keyword the root dispatches, the token behind it, which `ends` says is a `:` or the end of
/// input. It succeeds, and so answers `false`, at a `|`, any `}`, a string, a `{` where the root
/// reads a shorthand operation, and a keyword the root dispatches with a token behind it that is
/// neither; it fails, and so answers `true`, at everything else: junk, such a keyword with a `:`
/// or the end of input behind it, and a `{` where the root reads no shorthand. A selection that
/// raises leaves no shorthand behind, so the success at a `{` is a doubt resolved to main.
#[inline]
const fn main_builds_nothing(
  b: Kind,
  spelled: Option<ContextualKeyword>,
  ends: bool,
  executable: bool,
) -> bool {
  match b {
    Kind::Pipe | Kind::RBrace | Kind::InlineString | Kind::BlockString => false,
    Kind::LBrace => !executable,
    Kind::Identifier if dispatches(spelled, executable) => ends,
    _ => true,
  }
}

/// What the first member of a body is, where the location rule asks for its must step behind the
/// body's `{`.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub(crate) enum First {
  /// A field: its name, then a `(` or a `:`.
  Field,
  /// An input value: its name, then a `:`.
  InputValue,
  /// Not asked: an enum's first value.
  Unasked,
}

/// One token of the peek window, as a header's tests read it.
#[derive(Debug, Clone)]
pub(crate) enum Seen<T> {
  /// Not read: the window would be wider than the cache retains, or it came back short of it,
  /// where the input ends in front of it or the scanner stopped.
  Short,
  /// A trivia token.
  Trivia,
  /// A significant token: its kind, the keyword it spells where it spells one, and the token
  /// itself with its span.
  Token(Kind, Option<ContextualKeyword>, Spanned<T, SimpleSpan>),
}

/// What a header's tests read of `entry`, the window's token and its span where it holds one.
#[inline]
fn seen<S>(entry: Option<(&LosslessToken<S>, &SimpleSpan)>) -> Seen<LosslessToken<S>>
where
  LosslessToken<S>: Clone + DowncastRef<ContextualKeyword>,
{
  match entry {
    None => Seen::Short,
    Some((token, _)) if token.is_trivia() => Seen::Trivia,
    Some((token, span)) => Seen::Token(
      token.kind(),
      keyword_of(token),
      Spanned::new(*span, Clone::clone(token)),
    ),
  }
}

/// The first token that is no trivia behind a name or a description's string, where a header's
/// test decides on it.
#[derive(Debug, Clone)]
pub(crate) struct Behind<T> {
  /// Where it stands in the peek window, the head at 0.
  at: usize,
  /// Its kind.
  kind: Kind,
  /// The keyword it spells, where it spells one.
  spelled: Option<ContextualKeyword>,
  /// The token and its span, as the window read them: what a stop reports in place of the `:`.
  found: Spanned<T, SimpleSpan>,
}

// ---------------------------------------------------------------------------------------------
// The wrappers. Each one binds this dialect's tables to `crate::lossless::recover`'s logic and
// adds nothing else; the `lossless_production!` bundle is what makes them nameable from a
// production without a turbofish per argument.
// ---------------------------------------------------------------------------------------------

// The substrate's two restart predicates take `fn(&L::Token) -> bool`, never `fn(Kind) -> bool`,
// so that it never has to name a kind space. The adapters are non-capturing closures at the two
// call sites below rather than named items: written as `fn`s they would need the token's
// `Token<'a>` and `DowncastRef` bounds restated, because a lossless `Token` impl is generated per
// concrete slice type — and inside a `lossless_production!` body those bounds are already in
// scope.

use crate::lossless::lossless_production;

lossless_production! {
  dialect = graphql::lossless;

  /// A list ran to end of input before its `]` arrived. [`crate::lossless::recover::unclosed`]
  /// with this pair's marker.
  fn unclosed_list<'inp, Src, Ctx>(inp, open: SimpleSpan) {
    crate::lossless::recover::unclosed(
      inp,
      UnclosedBracket::<SimpleSpan, GraphQL>::bracket_of(open),
    )
  }

  /// An object ran to end of input before its `}` arrived.
  fn unclosed_object<'inp, Src, Ctx>(inp, open: SimpleSpan) {
    crate::lossless::recover::unclosed(inp, UnclosedBrace::<SimpleSpan, GraphQL>::brace_of(open))
  }

  /// An argument list ran to end of input before its `)` arrived — and the reason
  /// [`FromUnclosed`] is generic over the delimiter marker: one impl covers `[]`, `{}` and `()`,
  /// so a new pair costs a constructor call and no new bound.
  fn unclosed_parens<'inp, Src, Ctx>(inp, open: SimpleSpan) {
    crate::lossless::recover::unclosed(inp, UnclosedParen::<SimpleSpan, GraphQL>::paren_of(open))
  }

  /// Nothing that could start one of `expected` is here. **Report, and consume nothing.**
  /// [`crate::lossless::recover::report_unexpected`]; that function's docs say when to reach for
  /// it rather than for [`unexpected`], and each of the three shapes is a bug if it consumes.
  fn report_unexpected<'inp, Src, Ctx>(inp, expected: &'static [Kind]) {
    crate::lossless::recover::report_unexpected(inp, expected)
  }

  /// Nothing that could start one of `expected` is here, and there is still input.
  /// [`crate::lossless::recover::unexpected`] with this dialect's pairs and its restart predicate.
  fn unexpected<'inp, Src, Ctx>(inp, expected: &'static [Kind]) {
    // #168's scan allowance. Read here rather than inside the substrate helper because the
    // committed side is `smear-lexer`'s token tally and `crate::lossless::recover` may not name
    // that crate — `lossless_isolation.rs` enforces it. **Both numbers are produce-events**, and
    // the byte count that reads so naturally in this position is the unsound version: one comment
    // token carries arbitrarily many bytes, so bytes grow without the meter growing and the guard
    // stays open. See `allowances`.
    let (exhausted, _) = crate::lossless::recover::allowances(
      inp.token_budget(),
      inp.state().token().tokens(),
    );
    crate::lossless::recover::unexpected(
      inp,
      expected,
      delimiters,
      |t| is_sync_point(kind_of(t)),
      K::Error.raw(),
      exhausted,
    )
  }

  /// A definition returned `Err`: skip its wreckage and stop before the next definition head.
  /// [`crate::lossless::recover::resync_to`] with this dialect's definition-start predicate,
  /// which is deliberately narrower than [`is_sync_point`] — see both predicates' docs.
  fn resync_to_definition<'inp, Src, Ctx>(inp) {
    // #168's scan allowance. Read here rather than inside the substrate helper because the
    // committed side is `smear-lexer`'s token tally and `crate::lossless::recover` may not name
    // that crate — `lossless_isolation.rs` enforces it. **Both numbers are produce-events**, and
    // the byte count that reads so naturally in this position is the unsound version: one comment
    // token carries arbitrarily many bytes, so bytes grow without the meter growing and the guard
    // stays open. See `allowances`.
    let (exhausted, _) = crate::lossless::recover::allowances(
      inp.token_budget(),
      inp.state().token().tokens(),
    );
    crate::lossless::recover::resync_to(
      inp,
      delimiters,
      |t| is_definition_start(kind_of(t), keyword_of(t)),
      K::Error.raw(),
      exhausted,
    )
  }
}

// ---------------------------------------------------------------------------------------------
// What a list on a definition's header reads at its head before it ends there. The window reads
// are for a head a valid list can hold and make no report but the stop's own; the look-ahead is for
// a head no valid list holds, is made behind that head's report, and is given back. A directive
// definition's location spelled like a definition's keyword is decided by one look-ahead of the
// same kind, the location rule's: a head reader per keyword, each the unconditional prefix of that
// definition's production written step by step; Lenient's test of main's reading at the token
// behind the name; and a header reader per kind, which reads the rest of the header by the
// production's steps, crossing each group to its closer, and a body's first member's must step.
//
// Every token a look-ahead crosses on its way to its evidence passes `cross`. A reader takes no
// token itself but the structure it reads, the head, an `@`, an `=`, a `|`, the owner's body's
// `{` and `}` and a directive's own `(` and `)`, and its terminal evidence. Every token it takes,
// trivia among them, it takes through `kind_ahead` and `take_ahead`, within `LOOK_AHEAD_CAP`.
// ---------------------------------------------------------------------------------------------

lossless_production! {
  dialect = graphql::lossless;

  /// The token at `at` of the peek window, the head at 0, read through the narrowest window that
  /// holds it, and only where the active cache retains that window: [`Seen::Short`] where it does
  /// not, and where the window comes back short of the token at the end of input.
  ///
  /// A window the cache retains lexes nothing the parse does not lex next, but for one shape: where
  /// it meets the end of input across a run of lexer errors, tokora retains nothing of the run
  /// behind the newest token it holds, and the parse lexes the run a second time, each error
  /// charged to the produce-event budget twice. That is a ruled exception, which al8n/tokora#380
  /// tracks. The run is the document's tail and its first lexer error is the first error on both
  /// readings, so no definition is lost: only under a produce-event ceiling within the run's
  /// length of what the parse needs can the reports behind that error differ. The read raises a
  /// stop the scanner meets while it fills, and that stop reads as [`Seen::Short`] too: it is no
  /// answer, and the parse's own read meets it where it stands.
  fn window_at<'inp, Src, Ctx>(
    inp,
    at: usize,
    out: &mut Seen<GraphqlLosslessToken<'inp, Src>>,
  ) {
    let cache = inp.cache();
    if at >= cache.len().saturating_add(cache.remaining()) {
      *out = Seen::Short;
      return Ok(());
    }
    let read = match at {
      1 => inp.peek_map::<U2, _, _>(|window| {
        seen(window.get(1).map(|entry| (entry.token(), entry.span())))
      }),
      2 => inp.peek_map::<U3, _, _>(|window| {
        seen(window.get(2).map(|entry| (entry.token(), entry.span())))
      }),
      3 => inp.peek_map::<U4, _, _>(|window| {
        seen(window.get(3).map(|entry| (entry.token(), entry.span())))
      }),
      4 => inp.peek_map::<U5, _, _>(|window| {
        seen(window.get(4).map(|entry| (entry.token(), entry.span())))
      }),
      _ => Ok(Seen::Short),
    };
    *out = match read {
      Ok(token) => token,
      Err(stop) if tokora::error::MaybeTerminal::is_terminal(&stop) => Seen::Short,
      Err(error) => return Err(error),
    };
    Ok(())
  }

  /// The first token behind the peek window's `at` that is no trivia, where at most one trivia
  /// token stands between, each read as [`window_at`] reads it. `None` where a window is not read
  /// or comes back short of it, or where two trivia tokens stand between, since each blank is a
  /// token of its own and the window sees past one.
  fn token_behind<'inp, Src, Ctx>(
    inp,
    at: usize,
    out: &mut Option<Behind<GraphqlLosslessToken<'inp, Src>>>,
  ) {
    let mut behind = at + 1;
    let mut token = Seen::Short;
    window_at::<Src, Ctx>(inp, behind, &mut token)?;
    if matches!(token, Seen::Trivia) {
      behind += 1;
      window_at::<Src, Ctx>(inp, behind, &mut token)?;
    }
    *out = match token {
      Seen::Token(kind, spelled, found) => Some(Behind {
        at: behind,
        kind,
        spelled,
        found,
      }),
      Seen::Short | Seen::Trivia => None,
    };
    Ok(())
  }

  /// The report a member's `expect` makes where `found` stands in place of its `:`: the same
  /// code, the same span and the same token found, built from what the window that made the stop
  /// read. Nothing is read again, so no budget spent since can leave the stop without its report.
  fn colon_missing<'inp, Src, Ctx>(
    inp,
    found: Spanned<GraphqlLosslessToken<'inp, Src>, SimpleSpan>,
  ) {
    inp.emit_error(crate::lossless::trivia::expected_at::<
      GraphqlLosslessLexer<'inp, Src>,
      Ctx,
      GraphQL,
    >(found, Kind::Colon))?;
    Ok(())
  }

  /// At a name at a member position of a list on `owner`'s header: whether the list ends in front
  /// of it, which it does at the start of a definition and at `repeatable` or `on` on a directive
  /// definition, each by what stands behind the name; and where it ends, the report the member
  /// there would make first, the `:` it misses at the token behind the name.
  ///
  /// The spelling is asked first, so a member named like none of those words costs one test of
  /// it. Only behind a spelling that matches are the brace count, which must be what it was behind
  /// the list's `(`, and the peek window read. The window reads no further than that member reads
  /// to its `:`, so every lexer error in front of the report is reported where the member would
  /// report it, and no further than the cache retains: where the cache retains less, no stop is
  /// made and the member reads as it always did. What it lexes twice is a run of lexer errors it
  /// meets the end of input across, as [`window_at`] says.
  ///
  /// What begins at the stop reads on as it reads at a root, and may take in what main reads as a
  /// definition, as a definition that begins in the junk does: at a mixed root,
  /// `type T @d(x: 1 type U { f: Int }` builds `U` where main builds the operation `{ f: Int }`.
  /// It is among the costs of a stop the repair accepts; no look-ahead decides it.
  fn name_ends_header<'inp, Src, Ctx>(inp, open_at: usize, owner: impl Header, ends: &mut bool) {
    let keyword = peek_as::<Src, Ctx, ContextualKeyword>(inp)?;
    let start = restarts_a_root(keyword);
    if !start && !ends_at_word(owner, keyword) {
      return Ok(());
    }
    if inp.state().brace_depth() != open_at {
      return Ok(());
    }
    let mut behind = None;
    token_behind::<Src, Ctx>(inp, 0, &mut behind)?;
    let Some(behind) = behind else {
      return Ok(());
    };
    let stops = if start {
      starts_with(keyword, behind.kind, behind.spelled)
    } else {
      word_goes_on(behind.kind, behind.spelled)
    };
    if stops {
      colon_missing::<Src, Ctx>(inp, behind.found)?;
      *ends = true;
    }
    Ok(())
  }

  /// At a description's string at a member position of a directive definition's own list: whether
  /// the list ends in front of it, the description of a definition that starts behind it; and
  /// where it ends, the report the member there would make first, the `:` its name misses at the
  /// token behind that name.
  ///
  /// The brace count must be what it was behind the list's `(`. The window is then read in two
  /// stages, each as far as the cache retains it. First the string and up to two tokens behind it;
  /// where the first of them that is no trivia is not a name spelled like a keyword a root restarts
  /// at, nothing more is asked. Where it is, the token behind that name. A token past what the
  /// cache retains is not read, so no stop is made there, and the valid
  /// `directive @d("doc" type: Int)` costs no produce event more than it would without this test.
  /// A run of lexer errors a window meets the end of input across is lexed again, as
  /// [`window_at`] says.
  fn description_ends_header<'inp, Src, Ctx>(inp, open_at: usize, ends: &mut bool) {
    if inp.state().brace_depth() != open_at {
      return Ok(());
    }
    let mut name = None;
    token_behind::<Src, Ctx>(inp, 0, &mut name)?;
    let Some(Behind { at, kind: Kind::Identifier, spelled: keyword, .. }) = name else {
      return Ok(());
    };
    if !restarts_a_root(keyword) {
      return Ok(());
    }
    let mut behind = None;
    token_behind::<Src, Ctx>(inp, at, &mut behind)?;
    let Some(behind) = behind else {
      return Ok(());
    };
    if starts_with(keyword, behind.kind, behind.spelled) {
      colon_missing::<Src, Ctx>(inp, behind.found)?;
      *ends = true;
    }
    Ok(())
  }

  /// Behind the report of a name where a directive definition reads a location, a name whose
  /// spelling is no location's: whether the locations end in front of it, which leaves it to the
  /// item loop. They end only at a name spelled like a keyword a root restarts at, and only where
  /// one look-ahead, given back, finds [`competing_ahead`]'s answer: the definition that keyword
  /// begins reads its head by its own production with no report and no part left unread, and then
  /// either one of LG2's two clauses holds or main's reading of the token behind the name builds
  /// nothing there and the definition's header reads clean too. Everywhere else the name is a
  /// location, as main reads it: at a name spelled like no such keyword; at an operation's or a
  /// fragment's keyword where `items` reads no executable definition, without a look-ahead; where
  /// the look-ahead meter is shut; and where the look-ahead meets a stop or an error, or would take
  /// more than [`LOOK_AHEAD_CAP`] tokens.
  ///
  /// No valid location is spelled like such a keyword, so no valid document makes the look-ahead.
  /// What it lexes, at most [`LOOK_AHEAD_CAP`] tokens and any run of lexer errors among them, the
  /// durable produce-event budget sees. The allowance does not: the look-ahead is tokora's
  /// `InputRef::look_ahead`, which counts what it lexed apart and puts back the tokens the cache
  /// held, and the look-ahead meter counts it instead. `crate::lossless::recover::allowances` says
  /// what each is.
  fn location_ends<'inp, Src, Ctx>(
    inp,
    keyword: Option<ContextualKeyword>,
    items: impl Items,
    ends: &mut bool,
  ) {
    if !restarts_a_root(keyword) {
      return Ok(());
    }
    // At a type-system root an operation's or a fragment's keyword starts nothing.
    if is_executable_keyword(keyword) && !executable(items) {
      return Ok(());
    }
    // `unexpected`'s guard and the look-ahead meter; `allowances` says what each is.
    let (_, look_ahead_open) = crate::lossless::recover::allowances(
      inp.token_budget(),
      inp.state().token().tokens(),
    );
    let mut starts = false;
    if look_ahead_open {
      // Taken back always: every token the look-ahead reads, every report a lexer makes inside it
      // and any stop it meets go with it, and what it lexed is left out of the allowance.
      starts = inp.look_ahead(|inp| {
        let mut reach = Reach::new();
        let mut decided = false;
        competing_ahead::<Src, Ctx>(inp, keyword, items, &mut reach, &mut decided).is_ok()
          && decided
          && !reach.spent()
      });
    }
    *ends = starts;
    Ok(())
  }

  /// [`unexpected`] behind its report: [`crate::lossless::recover::skip_unexpected`] with this
  /// dialect's pairs and its restart predicate, under the allowance `exhausted` that its caller
  /// read where [`unexpected`] reads it.
  fn skip_unexpected<'inp, Src, Ctx>(inp, exhausted: bool) {
    crate::lossless::recover::skip_unexpected(
      inp,
      delimiters,
      |t| is_sync_point(kind_of(t)),
      K::Error.raw(),
      exhausted,
    )
  }

  /// [`unexpected`] at a head no valid list holds, at a member position of a list on `owner`'s
  /// header in which nothing the list has read leaves a brace open: its report first, then a
  /// look-ahead, given back, for what the owner reads next, and its skip only where the look-ahead
  /// finds nothing. Where it finds something the list ends in front of the head, which the report
  /// has named.
  ///
  /// The report goes first so that nothing the look-ahead spends of a durable budget can stop the
  /// parse in front of it, and the head is reported once whichever way the look-ahead goes. The
  /// allowance and the look-ahead meter are read where [`unexpected`] reads its allowance, in
  /// front of the report. Where the allowance is spent no look-ahead is made, and the skip takes
  /// what [`unexpected`]'s would; where the meter alone is shut no look-ahead is made either, and
  /// the head reads as [`unexpected`] reads it.
  ///
  /// What the look-ahead costs is what it lexes: at most [`LOOK_AHEAD_CAP`] tokens, trivia among
  /// them, the one it stops at and any run of lexer errors among them, which the cap cannot count,
  /// once at this head. The durable produce-event budget sees all of it, as the real cost it is.
  /// The allowance does not: the look-ahead is tokora's `InputRef::look_ahead`, which counts what
  /// it lexed apart and puts back the tokens the cache held, so the skip behind it lexes none of
  /// them again. The look-ahead meter counts it instead.
  fn unexpected_or_ends<'inp, Src, Ctx>(
    inp,
    expected: &'static [Kind],
    open_at: usize,
    owner: impl Header,
    ends: &mut bool,
  ) {
    // `unexpected`'s guard, read where it reads it, and the look-ahead meter; `allowances` says
    // what each is.
    let (exhausted, look_ahead_open) = crate::lossless::recover::allowances(
      inp.token_budget(),
      inp.state().token().tokens(),
    );
    crate::lossless::recover::report_unexpected(inp, expected)?;
    if look_ahead_open {
      // Taken back always: every token the look-ahead reads, every report a lexer makes inside it
      // and any stop it meets go with it, and what it lexed is left out of the allowance. A stop
      // or an error is no evidence, and the skip below then meets it for real.
      let found = inp.look_ahead(|inp| {
        let mut reach = Reach::new();
        let mut read = false;
        ahead::<Src, Ctx>(inp, open_at, owner, &mut reach, &mut read).is_ok()
          && read
          && !reach.spent()
      });
      if found {
        *ends = true;
        return Ok(());
      }
    }
    skip_unexpected::<Src, Ctx>(inp, exhausted)
  }

  /// What a look-ahead reads at a head no valid list holds, on `owner`'s header: whether what the
  /// owner reads next stands there.
  ///
  /// - **A `{`:** the owner's body, read by [`body_ahead`]. The `}` that answers it is written,
  ///   and behind it stands the end of input, a `}` that closes a block around the list, or the
  ///   start of a definition.
  /// - **An `@`:** the owner's next directive. One or more, each an `@`, its name and its
  ///   arguments where a `(` follows, and behind them what may stand behind a body, or what the
  ///   owner reads next by its own test.
  /// - **An `=`:** a union's members. A `|` or none, names between `|`, and behind them what may
  ///   stand behind a body.
  /// - **A string:** the description of a definition that starts behind it.
  ///
  /// Every token it crosses on the way to what it asks about passes [`cross`], and where that
  /// refuses one it finds nothing. So it finds nothing where a definition may begin in what it
  /// crosses, at any depth, where a `{` but the owner's body's stands there, where a directive's
  /// arguments hold a word the owner's list stops at in a member's place, and where a bracket
  /// closes out of order or nests deeper than the parse has left. Where it meets the end of input
  /// in place of what it asks about, it finds nothing either.
  ///
  /// Every token it takes, trivia among them, it takes within `reach`, through [`kind_ahead`] and
  /// [`take_ahead`], so it takes no more than [`LOOK_AHEAD_CAP`]: where it would, `reach` is spent
  /// and what it read is no evidence, whatever it would have answered.
  fn ahead<'inp, Src, Ctx>(
    inp,
    open_at: usize,
    owner: impl Header,
    reach: &mut Reach,
    found: &mut bool,
  ) {
    let mut head = None;
    kind_ahead::<Src, Ctx>(inp, reach, &mut head)?;
    match head {
      Some(Kind::LBrace) => body_ahead::<Src, Ctx>(inp, open_at, owner, true, reach, found),
      Some(Kind::At) => directives_ahead::<Src, Ctx>(inp, open_at, owner, reach, found),
      Some(Kind::Equal) => members_ahead::<Src, Ctx>(inp, open_at, owner, reach, found),
      Some(Kind::InlineString | Kind::BlockString) => {
        take_ahead::<Src, Ctx>(inp, reach)?;
        starts_ahead::<Src, Ctx>(inp, reach, found)
      }
      _ => Ok(()),
    }
  }

  /// The kind of the next token that is no trivia, ahead, the trivia in front of it taken within
  /// `reach`. `None` at the end of input, and where `reach` is spent: where it is already, and
  /// where the trivia would take the look-ahead past [`LOOK_AHEAD_CAP`], which spends it there.
  ///
  /// A reader projects a keyword, by `peek_as`, only behind a `Some` this answered: behind `None`
  /// a spent reach can leave a run of trivia ahead, which the projection would skip through no
  /// meter and the look-ahead would pay for past its cap.
  fn kind_ahead<'inp, Src, Ctx>(inp, reach: &mut Reach, out: &mut Option<Kind>) {
    *out = None;
    if reach.spent() {
      return Ok(());
    }
    inp.skip_while(|token| token.is_trivia() && reach.take())?;
    if !reach.spent() {
      *out = peek_kind::<Src, Ctx>(inp)?;
    }
    Ok(())
  }

  /// One token ahead taken, within `reach`: where none of it is left, nothing is taken and `reach`
  /// is spent.
  fn take_ahead<'inp, Src, Ctx>(inp, reach: &mut Reach) {
    if reach.take() {
      inp.try_expect_or_stop(|_| true)?;
    }
    Ok(())
  }

  /// A body ahead, at its `{`: the `}` that answers it, every token between crossed by [`cross`]
  /// with the body's `{` at the bottom of what the crossing holds open, and behind it what
  /// [`behind_ahead`] finds. So nothing inside may begin a definition, no `{` stands inside, and
  /// every bracket inside closes in order: the body's `}` ends it only where nothing above its `{`
  /// is open. A bracket the body leaves open would hide what stands behind it from main's scan,
  /// which counts the closers blind to which opener each answers, and main's walk would then read
  /// the body.
  ///
  /// `end_counts` says whether the end of input behind the body is evidence. Behind a body reached
  /// through a directive it is not: at a mixed root main's walk reads that `{` as an operation.
  fn body_ahead<'inp, Src, Ctx>(
    inp,
    open_at: usize,
    owner: impl Header,
    end_counts: bool,
    reach: &mut Reach,
    found: &mut bool,
  ) {
    let mut crossing = Crossing::new();
    let mut refused = false;
    opener::<Src, Ctx>(inp, &mut crossing, Kind::RBrace, reach, &mut refused)?;
    while !refused {
      let mut head = None;
      kind_ahead::<Src, Ctx>(inp, reach, &mut head)?;
      match head {
        None => return Ok(()),
        Some(Kind::RBrace) if crossing.depth() == 1 => {
          take_ahead::<Src, Ctx>(inp, reach)?;
          return behind_ahead::<Src, Ctx>(inp, open_at, end_counts, reach, found);
        }
        Some(_) => {
          cross::<Src, Ctx>(inp, owner, &mut crossing, false, false, reach, &mut refused)?
        }
      }
    }
    Ok(())
  }

  /// A directive's arguments ahead, at their `(`: the `(` taken through [`opener`], so it is held
  /// open at the bottom of the crossing and asked for the nesting the parse has left as every
  /// bracket inside it is, every token behind it crossed by [`cross`] with the owner's words
  /// asked where nothing but that `(` is open, and the `)` that ends them taken. With nothing open
  /// inside, only the `)` ends them, and any other closer refuses. `objects` admits an object
  /// value's `{` inside, held open until its `}`, as [`cross`] says. `written` says whether the
  /// whole of them is, with nothing in them refused.
  fn group_ahead<'inp, Src, Ctx>(
    inp,
    owner: impl Header,
    objects: bool,
    reach: &mut Reach,
    written: &mut bool,
  ) {
    let mut crossing = Crossing::new();
    let mut refused = false;
    opener::<Src, Ctx>(inp, &mut crossing, Kind::RParen, reach, &mut refused)?;
    while !refused {
      let mut head = None;
      kind_ahead::<Src, Ctx>(inp, reach, &mut head)?;
      match head {
        None => return Ok(()),
        Some(Kind::RParen) if crossing.depth() == 1 => {
          take_ahead::<Src, Ctx>(inp, reach)?;
          *written = true;
          return Ok(());
        }
        Some(_) => {
          cross::<Src, Ctx>(inp, owner, &mut crossing, true, objects, reach, &mut refused)?
        }
      }
    }
    Ok(())
  }

  /// An opener ahead, taken and held open on `crossing`, answered by `closer`: `refused` says
  /// where that would nest past [`CROSS_CAP`], or past what [`fits`] finds the parse has left.
  /// Every production the reading that would take the evidence runs at an opener requests a
  /// frame of the parser there, where main scans the brackets flat, and a refusal at the parse's
  /// nesting ceiling would end the document.
  fn opener<'inp, Src, Ctx>(
    inp,
    crossing: &mut Crossing,
    closer: Kind,
    reach: &mut Reach,
    refused: &mut bool,
  ) {
    let (depth, limitation) = (inp.recursion().depth(), inp.recursion().limitation());
    if crossing.enter(closer) && fits(depth, limitation, crossing.depth()) {
      take_ahead::<Src, Ctx>(inp, reach)?;
    } else {
      *refused = true;
    }
    Ok(())
  }

  /// One token a look-ahead crosses on its way to its evidence, taken, and asked: `refused` says
  /// where nothing behind it can be evidence for `owner`, since main's skip and root, behind their
  /// own report, rebuild a definition from any token at any depth. That is so at
  ///
  /// - a name [`may_start`] finds the keyword of a definition;
  /// - a `{`, since only the owner's body opens one, and that one its reader takes itself, unless
  ///   `objects` admits it: the location rule crosses a header's argument list, where a `{` is an
  ///   object value, and holds it open on `crossing` until the `}` that answers it;
  /// - where `words` asks it, with nothing but a directive's arguments' own `(` open, at a member's
  ///   place, which [`Crossing::valued`] tells from a value's, a default's, a directive's name's
  ///   and a variable's: a word the owner's list stops at, by [`ends_at_word`], with a token
  ///   behind it [`word_goes_on`] accepts, since those arguments end there in the reading that
  ///   would take the evidence, as the list's production asks it there and nowhere else;
  /// - a closer that does not answer the innermost bracket `crossing` holds open;
  /// - an opener [`opener`] refuses;
  /// - the end of input.
  ///
  /// Nothing is taken at a `{` or a closer it refuses, nor at the end of input.
  fn cross<'inp, Src, Ctx>(
    inp,
    owner: impl Header,
    crossing: &mut Crossing,
    words: bool,
    objects: bool,
    reach: &mut Reach,
    refused: &mut bool,
  ) {
    let mut head = None;
    kind_ahead::<Src, Ctx>(inp, reach, &mut head)?;
    match head {
      Some(Kind::LBrace) if objects => {
        opener::<Src, Ctx>(inp, crossing, Kind::RBrace, reach, refused)?
      }
      None | Some(Kind::LBrace) => *refused = true,
      Some(Kind::Identifier) => {
        let keyword = peek_as::<Src, Ctx, ContextualKeyword>(inp)?;
        let member = !crossing.valued();
        take_ahead::<Src, Ctx>(inp, reach)?;
        crossing.passed(Kind::Identifier);
        let word = words && member && crossing.depth() == 1 && ends_at_word(owner, keyword);
        if restarts_a_root(keyword) || word {
          let mut behind = None;
          kind_ahead::<Src, Ctx>(inp, reach, &mut behind)?;
          let word_ends = match behind {
            Some(kind) if word => {
              word_goes_on(kind, peek_as::<Src, Ctx, ContextualKeyword>(inp)?)
            }
            _ => false,
          };
          *refused = may_start(keyword, behind) || word_ends;
        }
      }
      Some(Kind::LParen) => opener::<Src, Ctx>(inp, crossing, Kind::RParen, reach, refused)?,
      Some(Kind::LBracket) => opener::<Src, Ctx>(inp, crossing, Kind::RBracket, reach, refused)?,
      Some(closer @ (Kind::RParen | Kind::RBracket | Kind::RBrace)) => {
        if crossing.innermost() == Some(closer) {
          crossing.leave();
          take_ahead::<Src, Ctx>(inp, reach)?;
        } else {
          *refused = true;
        }
      }
      Some(kind) => {
        take_ahead::<Src, Ctx>(inp, reach)?;
        crossing.passed(kind);
      }
    }
    Ok(())
  }

  /// What may stand behind a body, the owner's directives or a union's members, ahead: the end of
  /// input where `end_counts` says so, a `}` that closes a block around the list, by the brace
  /// count at that `}`, or the start of a definition, a description's string in front of it or
  /// not.
  fn behind_ahead<'inp, Src, Ctx>(
    inp,
    open_at: usize,
    end_counts: bool,
    reach: &mut Reach,
    found: &mut bool,
  ) {
    let mut head = None;
    kind_ahead::<Src, Ctx>(inp, reach, &mut head)?;
    match head {
      None => *found = end_counts,
      Some(Kind::RBrace) => *found = closes_enclosing_block(open_at, inp.state().brace_depth()),
      Some(Kind::InlineString | Kind::BlockString) => {
        take_ahead::<Src, Ctx>(inp, reach)?;
        starts_ahead::<Src, Ctx>(inp, reach, found)?;
      }
      Some(Kind::Identifier) => starts_ahead::<Src, Ctx>(inp, reach, found)?,
      Some(_) => {}
    }
    Ok(())
  }

  /// The start of a definition ahead, at a name: [`starts_with`]'s test of it and of the token
  /// behind it, read across any trivia. The end of input behind the name is no evidence.
  fn starts_ahead<'inp, Src, Ctx>(inp, reach: &mut Reach, found: &mut bool) {
    let mut head = None;
    kind_ahead::<Src, Ctx>(inp, reach, &mut head)?;
    if head != Some(Kind::Identifier) {
      return Ok(());
    }
    let keyword = peek_as::<Src, Ctx, ContextualKeyword>(inp)?;
    if !restarts_a_root(keyword) {
      return Ok(());
    }
    take_ahead::<Src, Ctx>(inp, reach)?;
    let mut behind = None;
    kind_ahead::<Src, Ctx>(inp, reach, &mut behind)?;
    if let Some(kind) = behind {
      *found = starts_with(keyword, kind, peek_as::<Src, Ctx, ContextualKeyword>(inp)?);
    }
    Ok(())
  }

  /// The location rule's look-ahead, at a location spelled `keyword`, a keyword a root restarts at:
  /// whether the locations end in front of it, in this order.
  ///
  /// 1. The keyword `K` taken, and the head of the definition it begins read by [`head_ahead`],
  ///    `B` the first token behind `K`. A head that is not clean answers no.
  /// 2. LG2's clause A: an operation's keyword at a mixed root with a `{` at `B` answers yes, since
  ///    the operation's selection set is the shorthand main reads there. Clause B: `extend`
  ///    answers yes, since [`head_ahead`] reads an extension clean only where its tail is its
  ///    definition's.
  /// 3. Lenient(B), [`main_builds_nothing`]: where main's reading at `B` may build something, no.
  ///    Where the head ends at `B` the token behind it is read for the test, across any trivia.
  /// 4. Where `K` is a type kind's or `directive`, the header, [`header_ahead`], answers; every
  ///    other `K` answers yes.
  fn competing_ahead<'inp, Src, Ctx>(
    inp,
    keyword: Option<ContextualKeyword>,
    items: impl Items,
    reach: &mut Reach,
    ends: &mut bool,
  ) {
    take_ahead::<Src, Ctx>(inp, reach)?;
    let mut b = None;
    kind_ahead::<Src, Ctx>(inp, reach, &mut b)?;
    // Step 0: the end of input or a `:` behind the keyword heads nothing.
    let Some(b) = b.filter(|kind| *kind != Kind::Colon) else {
      return Ok(());
    };
    let spelled = peek_as::<Src, Ctx, ContextualKeyword>(inp)?;
    let mut past = false;
    let mut clean = false;
    head_ahead::<Src, Ctx>(inp, keyword, reach, &mut past, &mut clean)?;
    if !clean {
      return Ok(());
    }
    if is_operation_keyword(keyword) && executable(items) && b == Kind::LBrace {
      *ends = true;
      return Ok(());
    }
    if keyword == Some(ContextualKeyword::Extend) {
      *ends = true;
      return Ok(());
    }
    // Where the head read past `B`, what it read behind `B` is neither a `:` nor the end of input.
    let mut behind_ends = false;
    if !past {
      let mut behind = None;
      kind_ahead::<Src, Ctx>(inp, reach, &mut behind)?;
      behind_ends = matches!(behind, None | Some(Kind::Colon));
    }
    if !main_builds_nothing(b, spelled, behind_ends, executable(items)) {
      return Ok(());
    }
    match keyword {
      Some(
        ContextualKeyword::Scalar
        | ContextualKeyword::Type
        | ContextualKeyword::Interface
        | ContextualKeyword::Union
        | ContextualKeyword::Enum
        | ContextualKeyword::Input
        | ContextualKeyword::Directive,
      ) => header_ahead::<Src, Ctx>(inp, keyword, reach, ends),
      _ => {
        *ends = true;
        Ok(())
      }
    }
  }

  /// Strict(K): the head of the definition `keyword` begins, ahead, behind the keyword, read as
  /// that definition's production reads it. `clean` says whether every step of it is there, read
  /// with no report and no `Err`, with every name it takes behind its first token passing
  /// [`may_start`] and room by [`fits`] for every opener it reads. `past` says whether it reads
  /// past its first token, `B`.
  ///
  /// - A type kind's head is its name, `B` itself.
  /// - A directive definition's is its `@` and name.
  /// - A schema's is its directives, then its block's `{` and first mapping, `Op : Name`.
  /// - An operation's is its name, where one stands, and its selection set's `{`: a `(` or an `@`
  ///   there is a part the head does not read.
  /// - A fragment's is its name, not spelled `on`, `on`, its type, and its selection set's `{`.
  /// - An extension's is the kind it extends, which `directive` is not, its name and the first
  ///   part of its tail: an `@` and a name, `implements` and an interface, a union's `=` and a
  ///   member, or a body's `{`, as the kind reads them. A schema's extension reads the schema's
  ///   head, and its directives alone are a whole tail.
  fn head_ahead<'inp, Src, Ctx>(
    inp,
    keyword: Option<ContextualKeyword>,
    reach: &mut Reach,
    past: &mut bool,
    clean: &mut bool,
  ) {
    let mut head = None;
    kind_ahead::<Src, Ctx>(inp, reach, &mut head)?;
    match keyword {
      Some(
        ContextualKeyword::Scalar
        | ContextualKeyword::Type
        | ContextualKeyword::Interface
        | ContextualKeyword::Union
        | ContextualKeyword::Enum
        | ContextualKeyword::Input,
      ) => {
        if head == Some(Kind::Identifier) {
          take_ahead::<Src, Ctx>(inp, reach)?;
          *clean = true;
        }
        Ok(())
      }
      Some(ContextualKeyword::Directive) => {
        *past = true;
        if head == Some(Kind::At) {
          take_ahead::<Src, Ctx>(inp, reach)?;
          name_crossed::<Src, Ctx>(inp, BareHeader, reach, clean)?;
        }
        Ok(())
      }
      Some(ContextualKeyword::Schema) => {
        *past = true;
        schema_head_ahead::<Src, Ctx>(inp, false, reach, clean)
      }
      Some(
        ContextualKeyword::Query | ContextualKeyword::Mutation | ContextualKeyword::Subscription,
      ) => {
        *past = true;
        if head == Some(Kind::Identifier) {
          take_ahead::<Src, Ctx>(inp, reach)?;
          kind_ahead::<Src, Ctx>(inp, reach, &mut head)?;
        }
        if head == Some(Kind::LBrace) {
          *clean = fits(inp.recursion().depth(), inp.recursion().limitation(), 1);
        }
        Ok(())
      }
      Some(ContextualKeyword::Fragment) => {
        *past = true;
        fragment_head_ahead::<Src, Ctx>(inp, reach, clean)
      }
      Some(ContextualKeyword::Extend) => {
        *past = true;
        extension_head_ahead::<Src, Ctx>(inp, reach, clean)
      }
      _ => Ok(()),
    }
  }

  /// A schema's head ahead, behind its keyword, or behind `extend schema` where `extension` says
  /// so: its directives, each an `@` and a name, then its block's `{` and first mapping, read by
  /// [`mapping_ahead`]. A `(` behind a directive's name is a part the head does not read. Where no
  /// `{` stands behind the directives, the head is clean only behind `extend schema` with one
  /// directive or more, whose directives are a whole tail.
  fn schema_head_ahead<'inp, Src, Ctx>(inp, extension: bool, reach: &mut Reach, clean: &mut bool) {
    let mut directives = false;
    loop {
      let mut head = None;
      kind_ahead::<Src, Ctx>(inp, reach, &mut head)?;
      match head {
        Some(Kind::At) => {
          take_ahead::<Src, Ctx>(inp, reach)?;
          let mut named = false;
          name_crossed::<Src, Ctx>(inp, BodyHeader, reach, &mut named)?;
          if !named {
            return Ok(());
          }
          directives = true;
        }
        Some(Kind::LBrace) => return mapping_ahead::<Src, Ctx>(inp, reach, clean),
        Some(Kind::LParen) => return Ok(()),
        _ => {
          *clean = extension && directives;
          return Ok(());
        }
      }
    }
  }

  /// A schema's block ahead, at its `{`, through its first mapping: the `{`, with room for its
  /// frame, an operation's type, a `:` and a name.
  fn mapping_ahead<'inp, Src, Ctx>(inp, reach: &mut Reach, clean: &mut bool) {
    if !fits(inp.recursion().depth(), inp.recursion().limitation(), 1) {
      return Ok(());
    }
    take_ahead::<Src, Ctx>(inp, reach)?;
    let mut head = None;
    kind_ahead::<Src, Ctx>(inp, reach, &mut head)?;
    if head != Some(Kind::Identifier)
      || !is_operation_keyword(peek_as::<Src, Ctx, ContextualKeyword>(inp)?)
    {
      return Ok(());
    }
    take_ahead::<Src, Ctx>(inp, reach)?;
    kind_ahead::<Src, Ctx>(inp, reach, &mut head)?;
    if head != Some(Kind::Colon) {
      return Ok(());
    }
    take_ahead::<Src, Ctx>(inp, reach)?;
    name_crossed::<Src, Ctx>(inp, BodyHeader, reach, clean)
  }

  /// A fragment's head ahead, behind its keyword: its name, which is not spelled `on`, `on`, its
  /// type's name, and its selection set's `{`, with room for its frame. An `@` where the `{` goes is
  /// a part the head does not read.
  fn fragment_head_ahead<'inp, Src, Ctx>(inp, reach: &mut Reach, clean: &mut bool) {
    let mut head = None;
    kind_ahead::<Src, Ctx>(inp, reach, &mut head)?;
    if head != Some(Kind::Identifier)
      || peek_as::<Src, Ctx, ContextualKeyword>(inp)? == Some(ContextualKeyword::On)
    {
      return Ok(());
    }
    take_ahead::<Src, Ctx>(inp, reach)?;
    kind_ahead::<Src, Ctx>(inp, reach, &mut head)?;
    if head != Some(Kind::Identifier)
      || peek_as::<Src, Ctx, ContextualKeyword>(inp)? != Some(ContextualKeyword::On)
    {
      return Ok(());
    }
    take_ahead::<Src, Ctx>(inp, reach)?;
    let mut named = false;
    name_crossed::<Src, Ctx>(inp, BodyHeader, reach, &mut named)?;
    if !named {
      return Ok(());
    }
    kind_ahead::<Src, Ctx>(inp, reach, &mut head)?;
    if head == Some(Kind::LBrace) {
      *clean = fits(inp.recursion().depth(), inp.recursion().limitation(), 1);
    }
    Ok(())
  }

  /// An extension's head ahead, behind `extend`: the keyword of the kind it extends, which is no
  /// `directive`, and then, for a schema, the schema's head, read by [`schema_head_ahead`]; for
  /// every other kind its name, and the first part of its tail as the kind reads it: an `@` and a
  /// name for each; `implements`, an `&` or none, and a name for an object and an interface; an `=`,
  /// a `|` or none, and a name for a union; and a body's `{`, with room for its frame, for an
  /// object, an interface, an enum and an input object. Each of these kinds' tail is its
  /// definition's, call for call, so the extension holds main's definition where that builds.
  fn extension_head_ahead<'inp, Src, Ctx>(inp, reach: &mut Reach, clean: &mut bool) {
    let mut head = None;
    kind_ahead::<Src, Ctx>(inp, reach, &mut head)?;
    // Every keyword is projected only behind a `Some` that `kind_ahead` read within the reach:
    // a projection skips trivia through no meter.
    if head != Some(Kind::Identifier) {
      return Ok(());
    }
    let kind = peek_as::<Src, Ctx, ContextualKeyword>(inp)?;
    if !is_extendable(kind) || kind == Some(ContextualKeyword::Directive) {
      return Ok(());
    }
    take_ahead::<Src, Ctx>(inp, reach)?;
    if kind == Some(ContextualKeyword::Schema) {
      return schema_head_ahead::<Src, Ctx>(inp, true, reach, clean);
    }
    let mut named = false;
    name_crossed::<Src, Ctx>(inp, BodyHeader, reach, &mut named)?;
    if !named {
      return Ok(());
    }
    kind_ahead::<Src, Ctx>(inp, reach, &mut head)?;
    let word = if head == Some(Kind::Identifier) {
      peek_as::<Src, Ctx, ContextualKeyword>(inp)?
    } else {
      None
    };
    let interfaces = matches!(
      kind,
      Some(ContextualKeyword::Type | ContextualKeyword::Interface)
    );
    let body = matches!(
      kind,
      Some(
        ContextualKeyword::Type
          | ContextualKeyword::Interface
          | ContextualKeyword::Enum
          | ContextualKeyword::Input
      )
    );
    match head {
      Some(Kind::At) => {
        take_ahead::<Src, Ctx>(inp, reach)?;
        name_crossed::<Src, Ctx>(inp, BodyHeader, reach, clean)
      }
      Some(Kind::Identifier) if interfaces && word == Some(ContextualKeyword::Implements) => {
        take_ahead::<Src, Ctx>(inp, reach)?;
        separated_name_ahead::<Src, Ctx>(inp, Kind::Ampersand, reach, clean)
      }
      Some(Kind::Equal) if kind == Some(ContextualKeyword::Union) => {
        take_ahead::<Src, Ctx>(inp, reach)?;
        separated_name_ahead::<Src, Ctx>(inp, Kind::Pipe, reach, clean)
      }
      Some(Kind::LBrace) if body => {
        *clean = fits(inp.recursion().depth(), inp.recursion().limitation(), 1);
        Ok(())
      }
      _ => Ok(()),
    }
  }

  /// A `separator` or none, then a name crossed by [`name_crossed`]: the first member of a list that
  /// may lead with its separator, `implements &? Name` and `= |? Name`. `named` says whether the
  /// name stands there and passes.
  fn separated_name_ahead<'inp, Src, Ctx>(
    inp,
    separator: Kind,
    reach: &mut Reach,
    named: &mut bool,
  ) {
    let mut head = None;
    kind_ahead::<Src, Ctx>(inp, reach, &mut head)?;
    if head == Some(separator) {
      take_ahead::<Src, Ctx>(inp, reach)?;
    }
    name_crossed::<Src, Ctx>(inp, BodyHeader, reach, named)
  }

  /// Header(K), N2f: the rest of the header of the definition `keyword` begins, ahead, behind its
  /// head, read by that definition's production's steps. `clean` says whether every step is there,
  /// read with no report and no `Err`, every name taken passing [`may_start`] through
  /// [`name_crossed`], and every directive's arguments, and a directive definition's own, crossed
  /// by [`group_ahead`] to their `)` in order and within [`fits`], an object value's `{` among what
  /// they hold. Each is crossed with the owner marker its production hands its header's lists.
  ///
  /// - A scalar's header is its directives.
  /// - An object's and an interface's is `implements` and its interfaces, where it stands, its
  ///   directives, and a body, where one stands, through its first member's must step.
  /// - An input object's and an enum's is its directives and a body, where one stands.
  /// - A union's is its directives and, behind an `=`, its members.
  /// - A directive definition's is its own arguments, where they stand, its directives,
  ///   `repeatable` where it stands, `on`, and its locations, each spelled as one.
  fn header_ahead<'inp, Src, Ctx>(
    inp,
    keyword: Option<ContextualKeyword>,
    reach: &mut Reach,
    clean: &mut bool,
  ) {
    let mut head = None;
    kind_ahead::<Src, Ctx>(inp, reach, &mut head)?;
    let mut read = false;
    match keyword {
      Some(ContextualKeyword::Scalar) => {
        header_directives_ahead::<Src, Ctx>(inp, BareHeader, reach, clean)
      }
      Some(ContextualKeyword::Type | ContextualKeyword::Interface) => {
        if head == Some(Kind::Identifier)
          && peek_as::<Src, Ctx, ContextualKeyword>(inp)? == Some(ContextualKeyword::Implements)
        {
          take_ahead::<Src, Ctx>(inp, reach)?;
          separated_names_ahead::<Src, Ctx>(inp, BodyHeader, Kind::Ampersand, reach, &mut read)?;
          if !read {
            return Ok(());
          }
          read = false;
        }
        header_directives_ahead::<Src, Ctx>(inp, BodyHeader, reach, &mut read)?;
        if !read {
          return Ok(());
        }
        body_ahead_first::<Src, Ctx>(inp, First::Field, reach, clean)
      }
      Some(ContextualKeyword::Input | ContextualKeyword::Enum) => {
        header_directives_ahead::<Src, Ctx>(inp, BodyHeader, reach, &mut read)?;
        if !read {
          return Ok(());
        }
        let first = if keyword == Some(ContextualKeyword::Input) {
          First::InputValue
        } else {
          First::Unasked
        };
        body_ahead_first::<Src, Ctx>(inp, first, reach, clean)
      }
      Some(ContextualKeyword::Union) => {
        header_directives_ahead::<Src, Ctx>(inp, UnionHeader, reach, &mut read)?;
        if !read {
          return Ok(());
        }
        kind_ahead::<Src, Ctx>(inp, reach, &mut head)?;
        if head != Some(Kind::Equal) {
          *clean = true;
          return Ok(());
        }
        take_ahead::<Src, Ctx>(inp, reach)?;
        separated_names_ahead::<Src, Ctx>(inp, UnionHeader, Kind::Pipe, reach, clean)
      }
      Some(ContextualKeyword::Directive) => {
        if head == Some(Kind::LParen) {
          group_ahead::<Src, Ctx>(inp, DirectiveHeader, true, reach, &mut read)?;
          if !read {
            return Ok(());
          }
          read = false;
        }
        header_directives_ahead::<Src, Ctx>(inp, DirectiveHeader, reach, &mut read)?;
        if !read {
          return Ok(());
        }
        locations_ahead::<Src, Ctx>(inp, reach, clean)
      }
      _ => Ok(()),
    }
  }

  /// A header's directives ahead, each an `@`, a name crossed by [`name_crossed`], and where a `(`
  /// follows the name, its arguments crossed by [`group_ahead`] with `owner`'s words asked and an
  /// object value admitted, as long as an `@` follows. `read` says whether every one of them is
  /// written, with nothing in them refused.
  fn header_directives_ahead<'inp, Src, Ctx>(
    inp,
    owner: impl Header,
    reach: &mut Reach,
    read: &mut bool,
  ) {
    loop {
      let mut head = None;
      kind_ahead::<Src, Ctx>(inp, reach, &mut head)?;
      if head != Some(Kind::At) {
        *read = true;
        return Ok(());
      }
      take_ahead::<Src, Ctx>(inp, reach)?;
      let mut written = false;
      name_crossed::<Src, Ctx>(inp, owner, reach, &mut written)?;
      if !written {
        return Ok(());
      }
      kind_ahead::<Src, Ctx>(inp, reach, &mut head)?;
      if head == Some(Kind::LParen) {
        written = false;
        group_ahead::<Src, Ctx>(inp, owner, true, reach, &mut written)?;
        if !written {
          return Ok(());
        }
      }
    }
  }

  /// A `separator` or none, then names crossed by [`name_crossed`] with a `separator` between each
  /// two: `implements &? Name (& Name)*` behind `implements`, and `= |? Name (| Name)*` behind the
  /// `=`. `read` says whether every name stands there and passes.
  fn separated_names_ahead<'inp, Src, Ctx>(
    inp,
    owner: impl Header,
    separator: Kind,
    reach: &mut Reach,
    read: &mut bool,
  ) {
    let mut head = None;
    kind_ahead::<Src, Ctx>(inp, reach, &mut head)?;
    if head == Some(separator) {
      take_ahead::<Src, Ctx>(inp, reach)?;
    }
    loop {
      let mut named = false;
      name_crossed::<Src, Ctx>(inp, owner, reach, &mut named)?;
      if !named {
        return Ok(());
      }
      kind_ahead::<Src, Ctx>(inp, reach, &mut head)?;
      if head != Some(separator) {
        *read = true;
        return Ok(());
      }
      take_ahead::<Src, Ctx>(inp, reach)?;
    }
  }

  /// A directive definition's tail ahead, behind its directives: `repeatable` where it stands,
  /// `on`, a `|` or none, and locations with a `|` between each two, each a name spelled as a
  /// location.
  fn locations_ahead<'inp, Src, Ctx>(inp, reach: &mut Reach, clean: &mut bool) {
    let mut head = None;
    kind_ahead::<Src, Ctx>(inp, reach, &mut head)?;
    // Each word is projected only behind a name `kind_ahead` read within the reach: a projection
    // skips trivia through no meter, and a spent reach reads `None` with trivia still ahead.
    if head != Some(Kind::Identifier) {
      return Ok(());
    }
    let mut word = peek_as::<Src, Ctx, ContextualKeyword>(inp)?;
    if word == Some(ContextualKeyword::Repeatable) {
      take_ahead::<Src, Ctx>(inp, reach)?;
      kind_ahead::<Src, Ctx>(inp, reach, &mut head)?;
      if head != Some(Kind::Identifier) {
        return Ok(());
      }
      word = peek_as::<Src, Ctx, ContextualKeyword>(inp)?;
    }
    if word != Some(ContextualKeyword::On) {
      return Ok(());
    }
    take_ahead::<Src, Ctx>(inp, reach)?;
    kind_ahead::<Src, Ctx>(inp, reach, &mut head)?;
    if head == Some(Kind::Pipe) {
      take_ahead::<Src, Ctx>(inp, reach)?;
    }
    loop {
      kind_ahead::<Src, Ctx>(inp, reach, &mut head)?;
      if head != Some(Kind::Identifier)
        || !peek_as::<Src, Ctx, ContextualKeyword>(inp)?.is_some_and(is_directive_location)
      {
        return Ok(());
      }
      take_ahead::<Src, Ctx>(inp, reach)?;
      kind_ahead::<Src, Ctx>(inp, reach, &mut head)?;
      if head != Some(Kind::Pipe) {
        *clean = true;
        return Ok(());
      }
      take_ahead::<Src, Ctx>(inp, reach)?;
    }
  }

  /// The end of a header ahead, where a body may stand: nothing more where no `{` stands there;
  /// at a `{`, room for the body's frame, and behind it the step `first`'s production requires
  /// next. A description's string may lead the member, and then its name must stand behind it; a
  /// field's name must have a `(` or a `:` behind it, and an input value's a `:`. Any other first
  /// token decides nothing, since the body's own loop reports it, and an enum's first value is not
  /// asked.
  fn body_ahead_first<'inp, Src, Ctx>(inp, first: First, reach: &mut Reach, clean: &mut bool) {
    let mut head = None;
    kind_ahead::<Src, Ctx>(inp, reach, &mut head)?;
    if head != Some(Kind::LBrace) {
      *clean = true;
      return Ok(());
    }
    if !fits(inp.recursion().depth(), inp.recursion().limitation(), 1) {
      return Ok(());
    }
    if first == First::Unasked {
      *clean = true;
      return Ok(());
    }
    take_ahead::<Src, Ctx>(inp, reach)?;
    kind_ahead::<Src, Ctx>(inp, reach, &mut head)?;
    let described = matches!(head, Some(Kind::InlineString | Kind::BlockString));
    if described {
      take_ahead::<Src, Ctx>(inp, reach)?;
      kind_ahead::<Src, Ctx>(inp, reach, &mut head)?;
    }
    if head != Some(Kind::Identifier) {
      *clean = !described;
      return Ok(());
    }
    take_ahead::<Src, Ctx>(inp, reach)?;
    kind_ahead::<Src, Ctx>(inp, reach, &mut head)?;
    *clean = head == Some(Kind::Colon) || (first == First::Field && head == Some(Kind::LParen));
    Ok(())
  }

  /// The owner's next directive ahead, at its `@`: each `@`, its name, crossed by [`cross`], and
  /// where a `(` follows the name, its arguments, read by [`group_ahead`], again while an `@`
  /// follows; and behind them what [`next_ahead`] finds. Where a name is missing or refused, or
  /// arguments are unwritten, nothing is found.
  fn directives_ahead<'inp, Src, Ctx>(
    inp,
    open_at: usize,
    owner: impl Header,
    reach: &mut Reach,
    found: &mut bool,
  ) {
    loop {
      let mut head = None;
      kind_ahead::<Src, Ctx>(inp, reach, &mut head)?;
      if head != Some(Kind::At) {
        break;
      }
      take_ahead::<Src, Ctx>(inp, reach)?;
      let mut written = false;
      name_crossed::<Src, Ctx>(inp, owner, reach, &mut written)?;
      if written {
        let mut next = None;
        kind_ahead::<Src, Ctx>(inp, reach, &mut next)?;
        if next == Some(Kind::LParen) {
          written = false;
          group_ahead::<Src, Ctx>(inp, owner, false, reach, &mut written)?;
        }
      }
      if !written {
        return Ok(());
      }
    }
    next_ahead::<Src, Ctx>(inp, open_at, owner, reach, found)
  }

  /// What may stand behind the owner's directives, ahead: what [`behind_ahead`] finds, or what the
  /// owner reads next by its own test, a body behind a `{` where it reads one, with no end of
  /// input behind that body as evidence, a union's members behind an `=` where it reads them, and
  /// `repeatable` or `on` on a directive definition.
  fn next_ahead<'inp, Src, Ctx>(
    inp,
    open_at: usize,
    owner: impl Header,
    reach: &mut Reach,
    found: &mut bool,
  ) {
    let mut head = None;
    kind_ahead::<Src, Ctx>(inp, reach, &mut head)?;
    let word = head == Some(Kind::Identifier)
      && ends_at_word(owner, peek_as::<Src, Ctx, ContextualKeyword>(inp)?);
    match head {
      Some(Kind::LBrace) if asks(owner, Kind::LBrace) => {
        body_ahead::<Src, Ctx>(inp, open_at, owner, false, reach, found)
      }
      Some(Kind::Equal) if asks(owner, Kind::Equal) => {
        members_ahead::<Src, Ctx>(inp, open_at, owner, reach, found)
      }
      Some(Kind::Identifier) if word => {
        take_ahead::<Src, Ctx>(inp, reach)?;
        word_ahead::<Src, Ctx>(inp, reach, found)
      }
      _ => behind_ahead::<Src, Ctx>(inp, open_at, true, reach, found),
    }
  }

  /// A union's members ahead, at its `=`: a `|` or none, then names with a `|` between each two,
  /// each crossed by [`cross`]; and behind them what [`behind_ahead`] finds. Where a name is
  /// missing or refused, nothing is found.
  fn members_ahead<'inp, Src, Ctx>(
    inp,
    open_at: usize,
    owner: impl Header,
    reach: &mut Reach,
    found: &mut bool,
  ) {
    take_ahead::<Src, Ctx>(inp, reach)?;
    let mut head = None;
    kind_ahead::<Src, Ctx>(inp, reach, &mut head)?;
    if head == Some(Kind::Pipe) {
      take_ahead::<Src, Ctx>(inp, reach)?;
    }
    loop {
      let mut written = false;
      name_crossed::<Src, Ctx>(inp, owner, reach, &mut written)?;
      if !written {
        return Ok(());
      }
      let mut next = None;
      kind_ahead::<Src, Ctx>(inp, reach, &mut next)?;
      if next != Some(Kind::Pipe) {
        break;
      }
      take_ahead::<Src, Ctx>(inp, reach)?;
    }
    behind_ahead::<Src, Ctx>(inp, open_at, true, reach, found)
  }

  /// The word its owner reads next, ahead, the word taken: [`word_goes_on`]'s test of the token
  /// behind it, read across any trivia. The end of input behind the word is no evidence.
  fn word_ahead<'inp, Src, Ctx>(inp, reach: &mut Reach, found: &mut bool) {
    let mut behind = None;
    kind_ahead::<Src, Ctx>(inp, reach, &mut behind)?;
    if let Some(kind) = behind {
      *found = word_goes_on(kind, peek_as::<Src, Ctx, ContextualKeyword>(inp)?);
    }
    Ok(())
  }

  /// A name ahead, as a directive's name and a union's member are written, crossed by [`cross`]:
  /// `written` says whether one stands there and is not refused.
  fn name_crossed<'inp, Src, Ctx>(inp, owner: impl Header, reach: &mut Reach, written: &mut bool) {
    let mut head = None;
    kind_ahead::<Src, Ctx>(inp, reach, &mut head)?;
    if head != Some(Kind::Identifier) {
      return Ok(());
    }
    let mut crossing = Crossing::new();
    let mut refused = false;
    cross::<Src, Ctx>(inp, owner, &mut crossing, false, false, reach, &mut refused)?;
    *written = !refused;
    Ok(())
  }
}
