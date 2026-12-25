//! Argument and directive productions: `Argument`, `Arguments`, `Directive`, `Directives`.
//!
//! The conventions are `value.rs`'s and are not repeated here.
//!
//! # The one divergence, and it is in every tree
//!
//! **A directive's name is a [`TypePath`](K::TypePath), not a `Name`** (divergence 10,
//! `graphqlx/syntactic/directive/mod.rs:81-108`). `@ns::cache<Int>` parses, `@^::ns::d` parses, and
//! even `@deprecated` nests `Directive > TypePath > Path`. A port of GraphQL's
//! `expect(Identifier)` would build `Directive` with a bare `Name` token child — a tree that
//! re-prints its source byte for byte and that no consumer can navigate, which is why
//! `a_directive_name_is_a_type_path` asserts the nesting of the *one-segment* spelling and not
//! only of the qualified one.
//!
//! What did **not** widen: an `Argument`'s key is still a plain `Name`
//! (`graphqlx/syntactic/argument/mod.rs`'s `take_argument_name`), exactly as an `ObjectField`'s
//! is. Only the value side and the directive's own name moved.
//!
//! # An absent optional shape leaves no node behind
//!
//! `Directives` is a collection, and a collection with no members must not be a node — a typed
//! `directives()` answering `Some(<empty>)` where the source says nothing is a distinction the
//! layer above cannot undo, and a node opened before the head peek would swallow the whitespace in
//! front of whatever follows it. `Arguments` is not in that class: it is delimited, so `()` is a
//! real, written-down empty list and gets its node. Both rulings are GraphQL's twin's, and
//! GraphQLx's `syntactic/` sibling agrees with each — its `arguments` has no `at_least(1)`
//! (`argument/mod.rs`'s `arguments`) and its `directives` returns a zero-width empty collection
//! without consuming (`directive/mod.rs:267-273`).
//!
//! # An undelimited repetition ends with its trailing trivia inside it
//!
//! `Directives`' terminating peek must cross the trailing trivia to learn that no further `@`
//! follows, and it crosses it while the node is still open. A node's extent is `[mark, now]` and
//! `cst_finish` has no `_at` form, so this is forced rather than chosen. Text fidelity is
//! untouched; only the node's own `text_range` is one trivia run longer.

use smear_lexer::graphqlx::lossless::LosslessTokenKind as Kind;

use crate::graphqlx::kinds::SyntaxKind as K;

// `coverage` opens the nodes, and counts them for the gate that wants each kind reached.
use super::coverage::{node, node_at};

use super::{
  GraphqlxLosslessContext, GraphqlxLosslessInput, recover,
  recover::{
    ARGUMENT_HEADS, Header, PARENS_CLOSER_HEADS, closes_enclosing_block, continues_an_expression,
    is_number, opener_span,
  },
  trivia::{eat_if, expect, peek_kind, peek_signed_number},
  ty::type_path,
  value::{Constness, Member, RunAt, expression_run, required_value},
};

use crate::lossless::{
  lossless_drivers,
  tk::{PResult, cst::EventMark},
};

/// `Name : Value` — `Name : Value[Const]` when `konst` says so.
///
/// One production for both spellings, the flavour riding in as an argument rather than forking
/// the body; `value.rs`'s module docs give the reasoning, and note there that `syntactic/` forks
/// (`argument` vs `const_argument`) because its two productions return different *types*, which
/// is not a difference this suite has.
pub(crate) fn argument<'inp, C: GraphqlxLosslessContext<'inp>>(
  inp: &mut GraphqlxLosslessInput<'inp, C>,
  konst: Constness,
) -> PResult<'inp, (), C> {
  node(inp, K::Argument, |inp| {
    expect(inp, Kind::Identifier)?;
    argument_rest(inp, konst)
  })
}

/// [`argument`] behind its name, which was taken behind `mark` with its `:` seen behind it: the node
/// opens at `mark`.
pub(crate) fn argument_after_name<'inp, C: GraphqlxLosslessContext<'inp>>(
  inp: &mut GraphqlxLosslessInput<'inp, C>,
  mark: EventMark,
  konst: Constness,
) -> PResult<'inp, (), C> {
  node_at(inp, mark, K::Argument, |inp| argument_rest(inp, konst))
}

/// What an argument reads behind its name: `: Value`, a member of a list that closes with `)`.
pub(crate) fn argument_rest<'inp, C: GraphqlxLosslessContext<'inp>>(
  inp: &mut GraphqlxLosslessInput<'inp, C>,
  konst: Constness,
) -> PResult<'inp, (), C> {
  expect(inp, Kind::Colon)?;
  required_value(inp, konst, Member::InParens)
}

/// `( Argument* )`
///
/// `object_value`'s loop with parentheses for braces, and the head check is load-bearing for the
/// same reason: routing a non-`Identifier` head into `argument`'s own `expect` would return
/// `Err` and abort the whole list, so `(a: 1, !, b: 2)` would cost the rest of the parse instead
/// of one token.
///
/// A `}` of a block around the list ends it unclosed: `{ f(a: 1 }` keeps the selection set's
/// brace for the selection set. [`closes_enclosing_block`] is the rule.
pub(crate) fn arguments<'inp, C: GraphqlxLosslessContext<'inp>>(
  inp: &mut GraphqlxLosslessInput<'inp, C>,
  konst: Constness,
) -> PResult<'inp, (), C> {
  inp.descend(|inp| {
    node(inp, K::Arguments, |inp| {
      expect(inp, Kind::LParen)?;
      let open = opener_span(inp.span().end());
      let open_at: usize = inp.state().brace_depth();
      loop {
        if eat_if(inp, Kind::RParen)? {
          return Ok(());
        }
        match peek_kind(inp)? {
          None => return recover::unclosed_parens(inp, open),
          Some(Kind::RBrace) if closes_enclosing_block(open_at, inp.state().brace_depth()) => {
            return recover::report_unexpected(inp, PARENS_CLOSER_HEADS);
          }
          Some(Kind::Identifier) => argument(inp, konst)?,
          // At a schema position's member position, what goes on with an expression offers a
          // block, and the run consumes. The arguments close with `)`.
          Some(head)
            if konst.is_schema()
              && (continues_an_expression(head)
                || (is_number(head) && peek_signed_number(inp)?)) =>
          {
            expression_run(inp, RunAt::AfterMember(Member::InParens))?
          }
          Some(_) => recover::unexpected(inp, ARGUMENT_HEADS)?,
        }
      }
    })
  })
}

/// `@ TypePath Arguments?`
///
/// The name is [`type_path`], which is the whole of divergence 10; the argument list is
/// dispatched on a peek rather than attempted, so its `(` is consumed *inside* the `Arguments`
/// node and an absent list opens nothing.
pub(crate) fn directive<'inp, C: GraphqlxLosslessContext<'inp>>(
  inp: &mut GraphqlxLosslessInput<'inp, C>,
  konst: Constness,
) -> PResult<'inp, (), C> {
  node(inp, K::Directive, |inp| {
    expect(inp, Kind::At)?;
    // The name's type arguments are read where the document it stands in reads a type.
    type_path(inp, konst.type_at())?;
    if peek_kind(inp)? == Some(Kind::LParen) {
      arguments(inp, konst)?;
    }
    Ok(())
  })
}

/// `Directive*` — one node over the whole run, and **no node at all** when the run is empty.
///
/// The loop terminates because every iteration begins with a peek for `@` and [`directive`]
/// consumes that `@` before it can fail; a `directive` that cannot complete returns `Err` rather
/// than looping, since a malformed directive is not something to resynchronise past here — the
/// caller decides that.
///
/// # `konst` is the caller's, and the three flavours are not interchangeable
///
/// A type-system definition's or extension's directives are a schema position's
/// ([`Schema`](Constness::Schema)), as `syntactic/`'s `schema_directives` reads them. A
/// `VariableDefinition`'s directives are const too, in the middle of an executable document,
/// and [`Const`](Constness::Const): `graphqlx/syntactic/executable/mod.rs` calls
/// `const_directives` for them where its operation and fragment definitions call plain
/// `directives`. Each call site names its own flavour and `syntactic/` is the reference for
/// every one of them.
pub(crate) fn directives<'inp, C: GraphqlxLosslessContext<'inp>>(
  inp: &mut GraphqlxLosslessInput<'inp, C>,
  konst: Constness,
) -> PResult<'inp, (), C> {
  // The head peek happens OUTSIDE the node, so the trivia it crosses lands in the enclosing node
  // and a source with no directive at all opens nothing.
  if peek_kind(inp)? != Some(Kind::At) {
    return Ok(());
  }
  node(inp, K::Directives, |inp| {
    while peek_kind(inp)? == Some(Kind::At) {
      directive(inp, konst)?;
    }
    Ok(())
  })
}

/// [`directives`] on a definition's header, `owner`'s: the same run, each directive read by
/// [`header_directive`].
///
/// A member's directives are [`directives`], which is not touched. `owner` is a marker with no
/// size, so this passes nothing [`directives`] does not.
pub(crate) fn header_directives<'inp, C: GraphqlxLosslessContext<'inp>>(
  inp: &mut GraphqlxLosslessInput<'inp, C>,
  konst: Constness,
  owner: impl Header,
) -> PResult<'inp, (), C> {
  if peek_kind(inp)? != Some(Kind::At) {
    return Ok(());
  }
  node(inp, K::Directives, |inp| {
    while peek_kind(inp)? == Some(Kind::At) {
      header_directive(inp, konst, owner)?;
    }
    Ok(())
  })
}

/// [`directive`] on `owner`'s header: the same directive, its arguments read by
/// [`header_arguments`].
pub(crate) fn header_directive<'inp, C: GraphqlxLosslessContext<'inp>>(
  inp: &mut GraphqlxLosslessInput<'inp, C>,
  konst: Constness,
  owner: impl Header,
) -> PResult<'inp, (), C> {
  node(inp, K::Directive, |inp| {
    expect(inp, Kind::At)?;
    type_path(inp, konst.type_at())?;
    if peek_kind(inp)? == Some(Kind::LParen) {
      header_arguments(inp, konst, owner)?;
    }
    Ok(())
  })
}

/// [`arguments`] on `owner`'s header, which ends unclosed in front of what `owner` reads next and
/// in front of the start of a definition, where one stands at a member position and nothing the
/// list has read leaves a brace open: smear issue #295.
///
/// No brace of a header's definition is open, so a `}` of a block around the list cannot bound
/// it as it bounds a member's, and a list that has lost its `)` would read on through the body
/// and the next definition. Each new arm is keyed by its head, and every other arm is
/// [`arguments`]' own, in its order:
///
/// - **A name** is the member's head, so a valid list reaches it: its spelling is asked first,
///   and only a name spelled like a definition's keyword or a word the owner reads is decided
///   by a look-ahead, by [`recover::name_ends_header`].
/// - **A `{`, an `@`, an `=` or a string** stands at no member position of a valid list, and
///   [`arguments`] sends each to `unexpected`. Here each is reported first, as `unexpected`
///   reports it, and the list ends where a look-ahead behind that report finds what the owner
///   reads next: [`recover::unexpected_or_ends`]. A `{` is asked only where the owner reads a
///   body and an `=` only where it reads a union's members.
///
/// Where a test says nothing the list reads its head as [`arguments`] does.
pub(crate) fn header_arguments<'inp, C: GraphqlxLosslessContext<'inp>>(
  inp: &mut GraphqlxLosslessInput<'inp, C>,
  konst: Constness,
  owner: impl Header,
) -> PResult<'inp, (), C> {
  inp.descend(|inp| {
    node(inp, K::Arguments, |inp| {
      expect(inp, Kind::LParen)?;
      let open = opener_span(inp.span().end());
      let open_at: usize = inp.state().brace_depth();
      loop {
        if eat_if(inp, Kind::RParen)? {
          return Ok(());
        }
        match peek_kind(inp)? {
          None => return recover::unclosed_parens(inp, open),
          Some(Kind::RBrace) if closes_enclosing_block(open_at, inp.state().brace_depth()) => {
            return recover::report_unexpected(inp, PARENS_CLOSER_HEADS);
          }
          Some(Kind::Identifier) => {
            if recover::name_asks(inp, open_at, owner, konst.policy())? {
              // Valid input first: a name with a `:` behind it is an argument's. Only where no `:`
              // stands there is it asked whether the list ends at it.
              if let Some(mark) = recover::name_wanted(inp, Kind::Colon)? {
                argument_after_name(inp, mark, konst)?;
                continue;
              }
              if recover::name_ends_header(inp, open_at, owner, konst.policy())? {
                return Ok(());
              }
            }
            argument(inp, konst)?
          }
          Some(head)
            if konst.is_schema()
              && (continues_an_expression(head)
                || (is_number(head) && peek_signed_number(inp)?)) =>
          {
            expression_run(inp, RunAt::AfterMember(Member::InParens))?
          }
          Some(
            head @ (Kind::LBrace | Kind::At | Kind::Equal | Kind::InlineString | Kind::BlockString),
          ) if recover::asks(owner, head) && inp.state().brace_depth() == open_at => {
            let mut ends = false;
            recover::unexpected_or_ends(inp, ARGUMENT_HEADS, open_at, owner, &mut ends)?;
            if ends {
              return Ok(());
            }
          }
          Some(_) => recover::unexpected(inp, ARGUMENT_HEADS)?,
        }
      }
    })
  })
}

lossless_drivers! {
  dialect = graphqlx::lossless;

  /// Drivers that run one argument or directive production over a `&str` and hand back the tree it
  /// built, for `tests/lossless_x_selection.rs`.
  mod test_support;

  /// `super::argument` over `src`, in an ordinary (non-const) position.
  fn parse_argument => argument [Constness::NonConst];

  /// `super::arguments` over `src`, in an ordinary (non-const) position.
  fn parse_arguments => arguments [Constness::NonConst];

  /// `super::directive` over `src`, in an ordinary (non-const) position.
  fn parse_directive => directive [Constness::NonConst];

  /// `super::directives` over `src` — the entry every executable directive position uses.
  fn parse_directives => directives [Constness::NonConst];

  /// `super::directives` over `src` in a **const** position — the entry every SDL directive
  /// position uses, and a `VariableDefinition`'s.
  fn parse_const_directives => directives [Constness::Const];
}
