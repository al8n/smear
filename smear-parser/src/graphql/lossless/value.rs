//! Value productions. Each opens exactly one node; leaf tokens flow in on their own via the
//! sink's committed-token path, so no production wraps a bare token in a node.
//!
//! # Two kind spaces, deliberately spelled differently
//!
//! The node kinds are [`SyntaxKind`](crate::graphql::kinds::SyntaxKind) (`K::…`), the tree's
//! space; every `expect(…)` argument is a `LosslessTokenKind` (`Kind::…`), the lexer's. They
//! are different enums, and their names disagree on purpose in three places: the node kind for
//! a name is `K::Name` while the *token* kind is `Kind::Identifier`; a single-line string is
//! `K::String` but `Kind::InlineString`; and `=` is `K::Equal` and `Kind::Equal` — the one that
//! agrees. `super::kind_map` is the only module that speaks both.
//!
//! # Where a value's leading trivia lands
//!
//! Every atom commits leading trivia *before* it decides anything, and a committed token lands
//! in the innermost node open at its commit. So the whitespace in `[ 1 ]` between `[` and `1`
//! is inside the `ListValue` (the list node was opened first), while the whitespace before the
//! `[` in `  [1]` is outside it — the dispatcher crossed that trivia before `list_value` ran.
//! That is the placement a formatter wants and it falls out of the sink; nothing here arranges
//! it.
//!
//! # Divergences from `apollo-parser`, decided rather than inherited
//!
//! `apollo-parser`'s `grammar/value.rs` is the closest comparable implementation, and this file
//! agrees with it on the shape of every production. It differs in three places:
//!
//! - **Garbage inside a list is attributed to an `Error` node.** apollo's `err_and_pop` drops
//!   the offending token into whatever node is open, so its tree records that a token was there
//!   but not that it was rejected. A lossless tree can afford the node, and a consumer that
//!   wants to grey out the bad region needs it.
//! - **A garbage *run* is skipped as one region**, nesting-aware, where apollo pops one token
//!   per loop turn. One diagnostic per hole reads better than one per token, and
//!   `sync_balanced` gives it for free.
//! - **A missing `:` in an object field is an error.** apollo's `object_field` parses the name
//!   and then consumes a `:` only `if let Some(T![:])`, so `{a}` parses clean there. The spec
//!   has no such production.
//!
//! It also matches apollo on one point worth stating because it reads like an oversight: `$ x`
//! — a variable with trivia between the `$` and the name — is **accepted**. Ignored tokens may
//! appear between any two lexical tokens, and neither implementation carries the adjacency
//! machinery to forbid it in this one position.
//!
//! # `Value[Const]` is threaded, not duplicated
//!
//! The spec parameterises eight productions on `[Const]` — `Value`, `ListValue`, `ObjectValue`,
//! `ObjectField`, `Argument`, `Arguments`, `Directive`, `Directives` — and in a const position
//! `Variable` is not a production at all. `Constness` carries that parameter through all eight:
//! `value`,
//! `list_value`, `object_value`, `object_field` and — in `directive.rs` — `argument`,
//! `arguments`, `directive` and `directives`. `default_value` takes no argument: `DefaultValue`
//! is const in both positions the grammar puts it in.
//!
//! **`syntactic/` duplicates instead, and its reason does not carry over.** There, `value` and
//! `const_value` return *different types* (`InputValue` versus `ConstInputValue`), so the
//! constness lives in the type system and two productions are what a caller consumes. Here every
//! production returns `()` and writes into one kind space: a `Variable` in a const position
//! builds the same `K::Variable` node it builds anywhere else, so a second set of productions
//! would differ from the first only in which recursive callee it names — eight bodies duplicated
//! for one `if`. Threading is also the idiom this suite already uses for a per-call-site
//! parameter: every retro-wrapping production takes an `EventMark` the same way.
//!
//! # A `Variable` in a const position is reported **and still built**
//!
//! The rejection is a diagnostic, not a refusal to parse: `Constness::Const` makes `value`
//! report before it dispatches, and the `Variable` node is opened regardless. Every byte is
//! kept, `tree.text() == source` still holds, and the node a diagnostic wants to point at is
//! there. That is the ruling Task 8 made twice — `enum_value_definition` and
//! `directive_location` both report a reserved spelling and still build their node — applied to
//! the productions that predate it.

use smear_lexer::graphql::{ContextualKeyword, lossless::LosslessTokenKind as Kind};

use crate::graphql::kinds::SyntaxKind as K;

// `coverage` opens the nodes, and counts them for the gate that wants each kind reached.
use super::coverage::node;

use super::{
  GraphqlLosslessContext, GraphqlLosslessInput, recover,
  recover::{
    CONST_VALUE_HEADS, LIST_CLOSER_HEADS, OBJECT_FIELD_HEADS, VALUE_HEADS, closes_enclosing_block,
    is_closer, opener_span,
  },
  trivia::{eat_if, expect, peek_keyword, peek_kind},
};

/// The spec's `[Const]` grammar parameter, as an argument.
///
/// Threaded through every production that can reach a value, so one set of productions serves
/// both flavours; see the module docs for why this suite threads where `syntactic/` duplicates.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub(crate) enum Constness {
  /// A `Value[Const]` position: `DefaultValue`, and every `Directives[Const]` context — which is
  /// every SDL directive position plus a `VariableDefinition`'s own directives. A `Variable`
  /// here is reported.
  Const,
  /// An ordinary `Value` position: an executable `Directives` context, and a field's
  /// `Arguments`. A `Variable` here is exactly what the grammar is for.
  NonConst,
}

impl Constness {
  /// Whether a `Variable` in this position is a grammar error.
  #[inline]
  pub(crate) const fn forbids_variable(self) -> bool {
    matches!(self, Self::Const)
  }

  /// The head set a diagnostic raised in this position names — `VALUE_HEADS` without the `$`
  /// when a variable is not a production here.
  ///
  /// **Measured, not assumed: this distinction is currently unobservable.** Collapsing both arms
  /// to `VALUE_HEADS` reds nothing (mutation, in-space silent pass), because the set reaches an
  /// error only as `UnexpectedToken::expected_one_of`, and `lossless/mod.rs`'s `expectation_of`
  /// folds every multi-kind expectation onto `Expectation::Unspecified` — after which [`Parse`] drops
  /// the payload entirely and exposes span, severity and skipped-token count alone. There is no
  /// door through which a test could read it.
  ///
  /// It is kept because the *answer* is right and the alternative is a diagnostic that names `$`
  /// as an acceptable head in the one position where it is not. The day the payload survives to
  /// [`Parse`], this becomes observable and gains its test; until then the honest record is that
  /// it has none.
  ///
  /// [`Parse`]: super::Parse
  #[inline]
  pub(crate) const fn value_heads(self) -> &'static [Kind] {
    match self {
      Self::Const => CONST_VALUE_HEADS,
      Self::NonConst => VALUE_HEADS,
    }
  }
}

use crate::lossless::lossless_drivers;
use tokora::PResult;

/// `$ Name`
pub(crate) fn variable<'inp, C: GraphqlLosslessContext<'inp>>(
  inp: &mut GraphqlLosslessInput<'inp, C>,
) -> PResult<'inp, (), C> {
  node(inp, K::Variable, |inp| {
    expect(inp, Kind::Dollar)?;
    expect(inp, Kind::Identifier)
  })
}

/// `IntValue`
pub(crate) fn int_value<'inp, C: GraphqlLosslessContext<'inp>>(
  inp: &mut GraphqlLosslessInput<'inp, C>,
) -> PResult<'inp, (), C> {
  node(inp, K::IntValue, |inp| expect(inp, Kind::Int))
}

/// `FloatValue`
pub(crate) fn float_value<'inp, C: GraphqlLosslessContext<'inp>>(
  inp: &mut GraphqlLosslessInput<'inp, C>,
) -> PResult<'inp, (), C> {
  node(inp, K::FloatValue, |inp| expect(inp, Kind::Float))
}

/// `StringValue` — one node kind over two token kinds.
///
/// The block/inline distinction is the *token*'s, and it survives on the token in the tree;
/// the node above it is `StringValue` either way, because every consumer that cares reads
/// the token, and every consumer that does not would otherwise have to match two node kinds
/// for one grammar production.
pub(crate) fn string_value<'inp, C: GraphqlLosslessContext<'inp>>(
  inp: &mut GraphqlLosslessInput<'inp, C>,
) -> PResult<'inp, (), C> {
  node(inp, K::StringValue, |inp| {
    if eat_if(inp, Kind::InlineString)? {
      return Ok(());
    }
    expect(inp, Kind::BlockString)
  })
}

/// `true` | `false`
///
/// **Precondition: the head is an `Identifier` spelled `true` or `false`.** The spelling is
/// decided once, by `value`, and is not re-checked here — a second `downcast_ref` would read
/// the same token again to reach the same answer. Callers other than `value` owe the same
/// check.
pub(crate) fn boolean_value<'inp, C: GraphqlLosslessContext<'inp>>(
  inp: &mut GraphqlLosslessInput<'inp, C>,
) -> PResult<'inp, (), C> {
  node(inp, K::BooleanValue, |inp| expect(inp, Kind::Identifier))
}

/// `null`
///
/// Precondition as for `boolean_value`: the head is an `Identifier` spelled `null`.
pub(crate) fn null_value<'inp, C: GraphqlLosslessContext<'inp>>(
  inp: &mut GraphqlLosslessInput<'inp, C>,
) -> PResult<'inp, (), C> {
  node(inp, K::NullValue, |inp| expect(inp, Kind::Identifier))
}

/// `Name` *but not* `true`, `false` or `null`
///
/// Precondition as for `boolean_value`, negated: the head is an `Identifier` spelled as none
/// of the three reserved values. `value` routes those away before reaching here, which is
/// why this production carries no rejection of its own — the exclusion is the dispatch, not
/// a check inside the arm dispatched to.
pub(crate) fn enum_value<'inp, C: GraphqlLosslessContext<'inp>>(
  inp: &mut GraphqlLosslessInput<'inp, C>,
) -> PResult<'inp, (), C> {
  node(inp, K::EnumValue, |inp| expect(inp, Kind::Identifier))
}

/// `[ Value* ]` — `[ Value[Const]* ]` when `konst` says so, the parameter riding down to
/// every element.
///
/// A `}` of a block around the list ends it unclosed, by [`closes_enclosing_block`]. The head
/// is asked before `value` is, because `value` would take that `}` as junk.
pub(crate) fn list_value<'inp, C: GraphqlLosslessContext<'inp>>(
  inp: &mut GraphqlLosslessInput<'inp, C>,
  konst: Constness,
) -> PResult<'inp, (), C> {
  inp.descend(|inp| {
    node(inp, K::ListValue, |inp| {
      expect(inp, Kind::LBracket)?;
      let open = opener_span(inp.span().end());
      let open_at: usize = inp.state().brace_depth();
      while !eat_if(inp, Kind::RBracket)? {
        match peek_kind(inp)? {
          // Unterminated at end of input: report and return `Ok`, so the enclosing `node`
          // still closes and the rest of the file keeps its structure. There is nothing left
          // to skip and nothing to wrap — see `recover::unclosed_list` for why this is a
          // diagnostic and no more.
          None => return recover::unclosed_list(inp, open),
          Some(Kind::RBrace) if closes_enclosing_block(open_at, inp.state().brace_depth()) => {
            return recover::report_unexpected(inp, LIST_CLOSER_HEADS);
          }
          // `value` recovers on a head that starts no value, and that recovery is guaranteed
          // to consume. The two arms above return, so every turn returns or consumes — which
          // is this loop's only termination argument.
          Some(_) => value(inp, konst)?,
        }
      }
      Ok(())
    })
  })
}

/// `{ ObjectField* }` — const-parameterised exactly as [`list_value`] is.
pub(crate) fn object_value<'inp, C: GraphqlLosslessContext<'inp>>(
  inp: &mut GraphqlLosslessInput<'inp, C>,
  konst: Constness,
) -> PResult<'inp, (), C> {
  inp.descend(|inp| {
    node(inp, K::ObjectValue, |inp| {
      expect(inp, Kind::LBrace)?;
      let open = opener_span(inp.span().end());
      loop {
        if eat_if(inp, Kind::RBrace)? {
          return Ok(());
        }
        match peek_kind(inp)? {
          None => return recover::unclosed_object(inp, open),
          Some(Kind::Identifier) => object_field(inp, konst)?,
          // The head is checked here rather than left to `object_field`'s own `expect`,
          // because that `expect` would return `Err` and abort the whole value — the list's
          // recovery would then have no counterpart inside an object, and `{a: 1, !, b: 2}`
          // would cost the rest of the parse instead of one token.
          Some(_) => recover::unexpected(inp, OBJECT_FIELD_HEADS)?,
        }
      }
    })
  })
}

/// `Name : Value`
pub(crate) fn object_field<'inp, C: GraphqlLosslessContext<'inp>>(
  inp: &mut GraphqlLosslessInput<'inp, C>,
  konst: Constness,
) -> PResult<'inp, (), C> {
  node(inp, K::ObjectField, |inp| {
    expect(inp, Kind::Identifier)?;
    expect(inp, Kind::Colon)?;
    required_value(inp, konst)
  })
}

/// `= Value[Const]`
///
/// **Takes no [`Constness`] argument, and must not.** `DefaultValue` is const in both
/// positions the grammar puts it in — an `InputValueDefinition`'s and a
/// `VariableDefinition`'s — so the flavour is a property of this production rather than of its
/// call site, and a parameter would be an invitation to pass the wrong one.
pub(crate) fn default_value<'inp, C: GraphqlLosslessContext<'inp>>(
  inp: &mut GraphqlLosslessInput<'inp, C>,
) -> PResult<'inp, (), C> {
  node(inp, K::DefaultValue, |inp| {
    expect(inp, Kind::Equal)?;
    required_value(inp, Constness::Const)
  })
}

/// A value where the grammar requires exactly one: after the `:` of an argument or of an
/// object field, and after a default's `=`. Opens no node of its own.
///
/// A closing delimiter at the head is the closer of the block this position stands in: it is
/// reported and left, and the block closes on it. Every other head is [`value`]'s.
///
/// A list calls [`value`] itself and must: its loop ends only because that recovery consumes,
/// so an element position that left its head would never end.
pub(crate) fn required_value<'inp, C: GraphqlLosslessContext<'inp>>(
  inp: &mut GraphqlLosslessInput<'inp, C>,
  konst: Constness,
) -> PResult<'inp, (), C> {
  if peek_kind(inp)?.is_some_and(is_closer) {
    return recover::report_unexpected(inp, konst.value_heads());
  }
  value(inp, konst)
}

/// Dispatch on the value head. Opens **no** node of its own; the chosen production opens its
/// own.
///
/// The `Identifier` arm is the only one that cannot decide on the kind alone: `true`, `false`
/// and `null` are `Identifier` tokens like any other name, and the three reserved spellings
/// are what separate `BooleanValue`/`NullValue` from `EnumValue`. [`peek_keyword`] reads the
/// spelling and leaves the token, as `syntactic/value` does.
///
/// # The one place `konst` is read
///
/// A `$` in a const position is **reported and then parsed anyway**. The report consumes
/// nothing, so `variable` still opens its `K::Variable` node over the same two tokens and the
/// tree is byte-for-byte what a non-const position would have built — the verdict is the only
/// thing that changes. See the module docs for why that is the right shape for a lossless
/// suite, and `recover::report_unexpected` for why a report that consumes nothing is safe
/// here (the `variable` call after it makes the progress every enclosing loop needs).
pub(crate) fn value<'inp, C: GraphqlLosslessContext<'inp>>(
  inp: &mut GraphqlLosslessInput<'inp, C>,
  konst: Constness,
) -> PResult<'inp, (), C> {
  match peek_kind(inp)? {
    Some(Kind::Dollar) => {
      if konst.forbids_variable() {
        recover::report_unexpected(inp, CONST_VALUE_HEADS)?;
      }
      variable(inp)
    }
    Some(Kind::Int) => int_value(inp),
    Some(Kind::Float) => float_value(inp),
    Some(Kind::InlineString | Kind::BlockString) => string_value(inp),
    Some(Kind::LBracket) => list_value(inp, konst),
    Some(Kind::LBrace) => object_value(inp, konst),
    Some(Kind::Identifier) => match peek_keyword(inp)? {
      Some(ContextualKeyword::True | ContextualKeyword::False) => boolean_value(inp),
      Some(ContextualKeyword::Null) => null_value(inp),
      // Every other spelling — including the SDL keywords and the directive-location
      // spellings `ContextualKeyword` also carries — is a perfectly good enum value.
      _ => enum_value(inp),
    },
    _ => recover::unexpected(inp, konst.value_heads()),
  }
}

lossless_drivers! {
  dialect = graphql::lossless;

  /// Drivers that run one value production over a `&str` and hand back the tree it built, for
  /// `tests/lossless_value.rs`.
  mod test_support;

  /// `super::value` over `src`, in an ordinary (non-const) position.
  fn parse_value => value [Constness::NonConst];

  /// `super::value` over `src`, in a **const** position — the flavour `DefaultValue` and every
  /// SDL directive argument reach, and the only door to the `$` rejection below the document
  /// level.
  fn parse_const_value => value [Constness::Const];

  /// `super::default_value` over `src` — the one value production `value` cannot reach.
  fn parse_default_value => default_value;
}
