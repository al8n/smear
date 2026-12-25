//! Selection productions: `Alias`, `Field`, `TypeCondition`, `FragmentSpread`, `InlineFragment`,
//! `SelectionSet`.
//!
//! The conventions are `value.rs`'s and are not repeated here.
//!
//! # `TypeCondition` **is** a node here, where GraphQL's kind space has none
//!
//! GraphQL's lossless `type_condition` opens nothing and lets the condition surface as the
//! `NamedType` after the keyword, because its space has no image for one. GraphQLx's does —
//! `graphqlx::ast::TypeCondition` is a carrier the census found and admitted — so the `on` and the
//! [`TypePath`](K::TypePath) after it are one region and the keyword is *inside* it. This is a
//! difference the divergence table does not list and the kind space does, and the kind space wins.
//!
//! # The two ambiguities this file exists to resolve, and the two extra arms GraphQLx adds
//!
//! - **`Alias` versus a bare field name.** Both start with an `Identifier` and only the following
//!   `:` tells them apart, which is what `node_at_if` exists for: mint a mark,
//!   commit the name, and hand the mark to a *declining* probe that spends it only if the `:` is
//!   there. An `eat_if` plus an unconditional wrap cannot express this — the `:` would be
//!   committed outside the wrap's parser.
//! - **`FragmentSpread` versus `InlineFragment`,** whose kind is known only after the token *after*
//!   the `...` is read — and, for an `Identifier`, only after its **spelling** is read. The same
//!   mark-plus-`node_at` idiom serves, so the `...` lands inside its node rather than beside it.
//!
//! Divergence 11 gives that dispatch **four** arms against GraphQL's three
//! (`graphqlx/syntactic/selection/mod.rs:424-472`): `on` ⇒ inline fragment, `Identifier` ⇒ spread,
//! **`Tilde | DotDot | Caret` ⇒ rooted spread**, `At | LBrace` ⇒ untyped inline fragment. And a
//! spread's target is a `TypePath`, so `... ns::F<Int>` is one spread rather than a spread
//! followed by junk.
//!
//! # A `Field` ends with its trailing trivia inside it
//!
//! A field's last three components are all optional, so learning that they are absent means
//! crossing whatever follows the field — while the field's node is still open. A node's extent is
//! `[mark, now]`; `cst_finish` has no `_at` form, so a node cannot be ended in the past. Text
//! fidelity is untouched; only the node's own `text_range` is one trivia run longer.
//! `SelectionSet` is immune, its `}` ending the node before anything after it is read.

use smear_lexer::graphqlx::lossless::LosslessTokenKind as Kind;

use crate::graphqlx::kinds::SyntaxKind as K;

// `coverage` opens the nodes, and counts them for the gate that wants each kind reached.
use super::coverage::{node, node_at, node_at_if};

use super::{
  GraphqlxLosslessContext, GraphqlxLosslessInput, Keyword,
  directive::{arguments, directives},
  recover,
  recover::{SELECTION_HEADS, SPREAD_TAIL_HEADS, TYPE_CONDITION_HEADS, opener_span},
  trivia::{eat_if, expect, peek_keyword, peek_kind},
  ty::{TypeAt, type_path},
  value::Constness,
};

use crate::lossless::{
  lossless_drivers,
  tk::{PResult, cst::EventMark},
};

/// `on TypePath` — the type condition of an inline fragment or a fragment definition.
///
/// **Opens its own [`TypeCondition`](K::TypeCondition) node**, unlike GraphQL's twin; see the
/// module docs for why the two dialects differ here.
///
/// Both halves are recovered rather than required, and both recoveries consume nothing: `on`
/// lexes as an ordinary `Identifier`, so a name that is not `on` is far more likely to be the
/// condition's type with the keyword missing than it is to be junk — and eating it would cost
/// the very node a diagnostic wants to point at.
///
/// When *neither* half is here the node is not opened at all. An empty zero-width
/// `TypeCondition` would be a region covering nothing, and the caller — a fragment definition
/// whose `on` is missing entirely — still has its selection set to parse.
pub(crate) fn type_condition<'inp, C: GraphqlxLosslessContext<'inp>>(
  inp: &mut GraphqlxLosslessInput<'inp, C>,
) -> PResult<'inp, (), C> {
  // The peek crosses the leading trivia before any node opens, so the condition starts at its
  // own first token. `peek_as` and `peek_kind` share the one skip and the one cached token.
  let on = peek_keyword(inp)? == Some(Keyword::On);
  if !on
    && !matches!(
      peek_kind(inp)?,
      Some(Kind::Identifier | Kind::Tilde | Kind::DotDot | Kind::Caret)
    )
  {
    return recover::report_unexpected(inp, TYPE_CONDITION_HEADS);
  }
  node(inp, K::TypeCondition, |inp| {
    if on {
      expect(inp, Kind::Identifier)?;
    } else {
      recover::report_unexpected(inp, TYPE_CONDITION_HEADS)?;
    }
    match peek_kind(inp)? {
      // A leading `::` is the path's to refuse, as the syntactic layer's is.
      Some(Kind::Identifier | Kind::Tilde | Kind::DotDot | Kind::Caret | Kind::PathSeparator) => {
        type_path(inp, TypeAt::Executable)
      }
      // `on` with nothing after it. Reported, and again nothing is consumed: whatever is here
      // is the next component's, not this one's.
      _ => recover::report_unexpected(inp, TYPE_CONDITION_HEADS),
    }
  })
}

/// `Alias? Name Arguments? Directives? SelectionSet?`
///
/// **Precondition: the head is an `Identifier`.** [`selection`] decides that, and its peek is
/// what commits the field's leading trivia — so the alias mark and `Field`'s own mark are minted
/// at the same position and nothing sits between them.
pub(crate) fn field<'inp, C: GraphqlxLosslessContext<'inp>>(
  inp: &mut GraphqlxLosslessInput<'inp, C>,
) -> PResult<'inp, (), C> {
  node(inp, K::Field, |inp| {
    // An inert mark — one buffer slot, promising nothing. Unspent, it materializes into
    // nothing, which is precisely what a field with no alias needs.
    let mark = inp.cst_mark();
    expect(inp, Kind::Identifier)?;
    // `eat_if` says whether the mark is spent at all. Its own skip is what lets `a # c\n: b` still
    // be an alias — the `:` is decided long after the name was committed.
    if node_at_if(inp, mark, K::Alias, |inp| eat_if(inp, Kind::Colon))? {
      // The colon was there: the name already committed is retro-wrapped as `Alias` together
      // with the colon, and the real field name follows.
      expect(inp, Kind::Identifier)?;
    }
    // Each optional tail is dispatched on a peek rather than attempted, so its opener is
    // consumed *inside* the node it belongs to and an absent one opens nothing.
    if peek_kind(inp)? == Some(Kind::LParen) {
      arguments(inp, Constness::NonConst)?;
    }
    directives(inp, Constness::NonConst)?;
    if peek_kind(inp)? == Some(Kind::LBrace) {
      open_selection_set(inp)?;
    }
    Ok(())
  })
}

/// `... TypePath Directives?` or `... TypeCondition? Directives? SelectionSet`
///
/// **Precondition: the head is `...`.** [`selection`] decides that, and its peek is what commits
/// the leading trivia — so this mark rides at the `...` itself and the retro-wrap starts at its
/// own first token rather than at the previous selection's trailing whitespace.
///
/// The node kind is not known when the `...` is committed, which is why the `...` is committed
/// first and the mark spent afterwards. On the fall-through arm the mark is simply left unspent:
/// there is no shape to name, so the `...` stays a direct child of the enclosing selection set
/// rather than being wrapped in a node that claims a tail it does not have.
pub(crate) fn spread_selection<'inp, C: GraphqlxLosslessContext<'inp>>(
  inp: &mut GraphqlxLosslessInput<'inp, C>,
) -> PResult<'inp, (), C> {
  let mark = inp.cst_mark();
  expect(inp, Kind::Spread)?;
  match peek_kind(inp)? {
    // A name — and only its spelling separates the two shapes.
    Some(Kind::Identifier) => {
      if peek_keyword(inp)? == Some(Keyword::On) {
        node_at(inp, mark, K::InlineFragment, |inp| {
          type_condition(inp)?;
          directives(inp, Constness::NonConst)?;
          selection_set(inp)
        })
      } else {
        fragment_spread_tail(inp, mark)
      }
    }
    // GraphQLx only: a root's sigil after the `...` opens a rooted fragment name. GraphQL has no
    // such head, so this arm has no counterpart to port and is the one a port would be missing —
    // after which `... ^::ns::F` would report and become an `Error` node that still round-trips.
    Some(Kind::Tilde | Kind::DotDot | Kind::Caret) => fragment_spread_tail(inp, mark),
    // A leading `::` roots nothing: the spread's path refuses it as the syntactic layer's does,
    // `leading-path-separator`, and reads the name behind it.
    Some(Kind::PathSeparator) => fragment_spread_tail(inp, mark),
    // No type condition, but a selection set (with or without directives) — an inline fragment
    // on the enclosing type.
    Some(Kind::At | Kind::LBrace) => node_at(inp, mark, K::InlineFragment, |inp| {
      directives(inp, Constness::NonConst)?;
      selection_set(inp)
    }),
    // Nothing continues this `...`. Report and consume **nothing**: the token here — very often
    // the enclosing set's own `}` — belongs to the caller, and `unexpected` would eat it (a
    // closer is a sync point) and leave the set hunting a closer it had swallowed. Progress is
    // already guaranteed by the `...` this production consumed.
    _ => recover::report_unexpected(inp, SPREAD_TAIL_HEADS),
  }
}

/// The `TypePath Directives?` tail of a named fragment spread, retro-wrapped at `mark`.
///
/// Two of [`spread_selection`]'s four arms reach it, which is the whole reason it is a
/// production and not two copies: an `Identifier` head and a root's sigil differ only in where
/// the path starts, and `type_path` already handles both.
pub(crate) fn fragment_spread_tail<'inp, C: GraphqlxLosslessContext<'inp>>(
  inp: &mut GraphqlxLosslessInput<'inp, C>,
  mark: EventMark,
) -> PResult<'inp, (), C> {
  node_at(inp, mark, K::FragmentSpread, |inp| {
    type_path(inp, TypeAt::Executable)?;
    directives(inp, Constness::NonConst)
  })
}

/// Dispatch on the selection head. Opens **no** node of its own; the chosen production opens its
/// own — and this peek is what commits the leading trivia both of them rely on.
pub(crate) fn selection<'inp, C: GraphqlxLosslessContext<'inp>>(
  inp: &mut GraphqlxLosslessInput<'inp, C>,
) -> PResult<'inp, (), C> {
  match peek_kind(inp)? {
    Some(Kind::Identifier) => field(inp),
    Some(Kind::Spread) => spread_selection(inp),
    _ => recover::unexpected(inp, SELECTION_HEADS),
  }
}

/// `{ Selection+ }`, with the `{` asked for before a level is taken for it.
///
/// An inline fragment's, an operation's and a fragment's body is reached with nothing known of
/// the head, and a head that is no `{` has no body to take a frame for. At the parse's wall a
/// frame taken for it is refused as the nesting limit, which ends the document, where the
/// syntactic layer reports the missing `{` as the unexpected token it is. So the opener is asked
/// first, and a head that is none gets what [`open_selection_set`]'s own `expect` gives it, with
/// no level behind it: the same report, the same `Err`, the same node.
///
/// A caller that has peeked the `{` itself calls [`open_selection_set`], which spares the second
/// peek on a field's body.
pub(crate) fn selection_set<'inp, C: GraphqlxLosslessContext<'inp>>(
  inp: &mut GraphqlxLosslessInput<'inp, C>,
) -> PResult<'inp, (), C> {
  if peek_kind(inp)? == Some(Kind::LBrace) {
    return open_selection_set(inp);
  }
  node(inp, K::SelectionSet, |inp| expect(inp, Kind::LBrace))
}

/// `{ Selection+ }`
///
/// **Precondition: the head is a `{`.** The caller has peeked it, so the level this takes is
/// taken for a body that is there; [`selection_set`] is the door for a head nobody has asked.
///
/// The loop terminates because every arm consumes at least one token whenever input remains:
/// [`selection`] dispatches only on heads its arms consume, and `unexpected` guarantees progress
/// on everything else.
pub(crate) fn open_selection_set<'inp, C: GraphqlxLosslessContext<'inp>>(
  inp: &mut GraphqlxLosslessInput<'inp, C>,
) -> PResult<'inp, (), C> {
  inp.descend(|inp| {
    node(inp, K::SelectionSet, |inp| {
      expect(inp, Kind::LBrace)?;
      let open = opener_span(inp.span().end());
      // `SelectionSet: { Selection+ }` — the empty form is reported, and the report consumes
      // nothing so the `}` is still the loop's to eat. Checked here rather than after the loop,
      // because afterwards the diagnostic would point past the closer it is about.
      if peek_kind(inp)? == Some(Kind::RBrace) {
        recover::report_unexpected(inp, SELECTION_HEADS)?;
      }
      loop {
        if eat_if(inp, Kind::RBrace)? {
          return Ok(());
        }
        match peek_kind(inp)? {
          // Unterminated at end of input: report and return `Ok`, so the enclosing `node` still
          // closes and the rest of the file keeps its structure.
          None => return recover::unclosed_object(inp, open),
          Some(Kind::Identifier | Kind::Spread) => selection(inp)?,
          // The head is checked here rather than left to `selection`'s own dispatch, so the two
          // agree on which heads reach a production at all; `selection`'s fall-through stays as
          // the guard for a caller that is not this loop.
          Some(_) => recover::unexpected(inp, SELECTION_HEADS)?,
        }
      }
    })
  })
}

lossless_drivers! {
  dialect = graphqlx::lossless;

  /// Drivers that run one selection production over a `&str` and hand back the tree it built, for
  /// `tests/lossless_x_selection.rs`.
  mod test_support;

  /// `super::field` over `src`.
  fn parse_field => field;

  /// `super::type_condition` over `src` — the node GraphQL's kind space has no image for.
  fn parse_type_condition => type_condition;

  /// `super::selection` over `src` — the entry `selection_set` uses, and the only door to
  /// `spread_selection` and its four arms.
  fn parse_selection => selection;

  /// `super::selection_set` over `src`.
  fn parse_selection_set => selection_set;
}
