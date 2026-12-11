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
use tokora::ParseInput as _;

use crate::graphqlx::kinds::SyntaxKind as K;

// `node` comes from `coverage`, not from `tokora::combinator`. Behind
// `feature = "lossless-coverage"` it is that same combinator plus the per-node-kind hit counter
// gate 2 measures its reach with, so a production cannot open a node without being counted;
// without the feature it is tokora's own, re-exported unchanged.
use super::coverage::{node, node_at};

use super::{
  GraphqlxLosslessInput, recover,
  recover::{
    ARGUMENT_HEADS, Header, PARENS_CLOSER_HEADS, closes_enclosing_block, continues_an_expression,
    is_number, opener_span,
  },
  trivia::{eat_if, expect, peek_kind, peek_signed_number},
  ty::type_path,
  value::{Constness, Member, RunAt, expression_run, required_value},
};

use crate::lossless::{lossless_drivers, lossless_production};

lossless_production! {
  dialect = graphqlx::lossless;
  expressions;

  /// `Name : Value` — `Name : Value[Const]` when `konst` says so.
  ///
  /// One production for both spellings, the flavour riding in as an argument rather than forking
  /// the body; `value.rs`'s module docs give the reasoning, and note there that `syntactic/` forks
  /// (`argument` vs `const_argument`) because its two productions return different *types*, which
  /// is not a difference this suite has.
  fn argument<'inp, Src, Ctx>(inp, konst: Constness) {
    node(
      K::Argument.raw(),
      |inp: &mut GraphqlxLosslessInput<'inp, '_, Src, Ctx>| {
        expect::<Src, Ctx>(inp, Kind::Identifier)?;
        argument_rest::<Src, Ctx>(inp, konst)
      },
    )
    .parse_input(inp)
  }

  /// [`argument`] behind its name, which a speculation took in front of `mark` with its `:` seen
  /// behind it: the node opens at `mark`.
  fn argument_after_name<'inp, Src, Ctx>(inp, mark: tokora::cst::EventMark, konst: Constness) {
    node_at(
      mark,
      K::Argument.raw(),
      |inp: &mut GraphqlxLosslessInput<'inp, '_, Src, Ctx>| argument_rest::<Src, Ctx>(inp, konst),
    )
    .parse_input(inp)
  }

  /// What an argument reads behind its name: `: Value`, a member of a list that closes with `)`.
  fn argument_rest<'inp, Src, Ctx>(inp, konst: Constness) {
    expect::<Src, Ctx>(inp, Kind::Colon)?;
    required_value::<Src, Ctx>(inp, konst, Member::InParens)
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
  fn arguments<'inp, Src, Ctx>(inp, konst: Constness) {
    let mut frame = super::descend::<Src, Ctx>(inp)?;
    let inp = &mut *frame;
    node(
      K::Arguments.raw(),
      |inp: &mut GraphqlxLosslessInput<'inp, '_, Src, Ctx>| {
        expect::<Src, Ctx>(inp, Kind::LParen)?;
        let open = opener_span(inp.span().end());
        let open_at: usize = inp.state().brace_depth();
        loop {
          if eat_if::<Src, Ctx>(inp, Kind::RParen)? {
            return Ok(());
          }
          match peek_kind::<Src, Ctx>(inp)? {
            None => return recover::unclosed_parens::<Src, Ctx>(inp, open),
            Some(Kind::RBrace) if closes_enclosing_block(open_at, inp.state().brace_depth()) => {
              return recover::report_unexpected::<Src, Ctx>(inp, PARENS_CLOSER_HEADS);
            }
            Some(Kind::Identifier) => argument::<Src, Ctx>(inp, konst)?,
            // At a schema position's member position, what goes on with an expression offers a
            // block, and the run consumes. The arguments close with `)`.
            Some(head)
              if konst.is_schema()
                && (continues_an_expression(head)
                  || (is_number(head) && peek_signed_number::<Src, Ctx>(inp)?)) =>
            {
              expression_run::<Src, Ctx>(inp, RunAt::AfterMember(Member::InParens))?
            }
            Some(_) => recover::unexpected::<Src, Ctx>(inp, ARGUMENT_HEADS)?,
          }
        }
      },
    )
    .parse_input(inp)
  }

  /// `@ TypePath Arguments?`
  ///
  /// The name is [`type_path`], which is the whole of divergence 10; the argument list is
  /// dispatched on a peek rather than attempted, so its `(` is consumed *inside* the `Arguments`
  /// node and an absent list opens nothing.
  fn directive<'inp, Src, Ctx>(inp, konst: Constness) {
    node(
      K::Directive.raw(),
      |inp: &mut GraphqlxLosslessInput<'inp, '_, Src, Ctx>| {
        expect::<Src, Ctx>(inp, Kind::At)?;
        // The name's type arguments are read where the document it stands in reads a type.
        type_path::<Src, Ctx>(inp, konst.type_at())?;
        if peek_kind::<Src, Ctx>(inp)? == Some(Kind::LParen) {
          arguments::<Src, Ctx>(inp, konst)?;
        }
        Ok(())
      },
    )
    .parse_input(inp)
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
  fn directives<'inp, Src, Ctx>(inp, konst: Constness) {
    // The head peek happens OUTSIDE the node, so the trivia it crosses lands in the enclosing node
    // and a source with no directive at all opens nothing.
    if peek_kind::<Src, Ctx>(inp)? != Some(Kind::At) {
      return Ok(());
    }
    node(
      K::Directives.raw(),
      |inp: &mut GraphqlxLosslessInput<'inp, '_, Src, Ctx>| {
        while peek_kind::<Src, Ctx>(inp)? == Some(Kind::At) {
          directive::<Src, Ctx>(inp, konst)?;
        }
        Ok(())
      },
    )
    .parse_input(inp)
  }

  /// [`directives`] on a definition's header, `owner`'s: the same run, each directive read by
  /// [`header_directive`].
  ///
  /// A member's directives are [`directives`], which is not touched. `owner` is a marker with no
  /// size, so this passes nothing [`directives`] does not.
  fn header_directives<'inp, Src, Ctx>(inp, konst: Constness, owner: impl Header) {
    if peek_kind::<Src, Ctx>(inp)? != Some(Kind::At) {
      return Ok(());
    }
    node(
      K::Directives.raw(),
      |inp: &mut GraphqlxLosslessInput<'inp, '_, Src, Ctx>| {
        while peek_kind::<Src, Ctx>(inp)? == Some(Kind::At) {
          header_directive::<Src, Ctx>(inp, konst, owner)?;
        }
        Ok(())
      },
    )
    .parse_input(inp)
  }

  /// [`directive`] on `owner`'s header: the same directive, its arguments read by
  /// [`header_arguments`].
  fn header_directive<'inp, Src, Ctx>(inp, konst: Constness, owner: impl Header) {
    node(
      K::Directive.raw(),
      |inp: &mut GraphqlxLosslessInput<'inp, '_, Src, Ctx>| {
        expect::<Src, Ctx>(inp, Kind::At)?;
        type_path::<Src, Ctx>(inp, konst.type_at())?;
        if peek_kind::<Src, Ctx>(inp)? == Some(Kind::LParen) {
          header_arguments::<Src, Ctx>(inp, konst, owner)?;
        }
        Ok(())
      },
    )
    .parse_input(inp)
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
  ///   through the peek window, by [`recover::name_ends_header`].
  /// - **A `{`, an `@`, an `=` or a string** stands at no member position of a valid list, and
  ///   [`arguments`] sends each to `unexpected`. Here each is reported first, as `unexpected`
  ///   reports it, and the list ends where a look-ahead behind that report finds what the owner
  ///   reads next: [`recover::unexpected_or_ends`]. A `{` is asked only where the owner reads a
  ///   body and an `=` only where it reads a union's members.
  ///
  /// Where a test says nothing the list reads its head as [`arguments`] does.
  fn header_arguments<'inp, Src, Ctx>(inp, konst: Constness, owner: impl Header) {
    let mut frame = super::descend::<Src, Ctx>(inp)?;
    let inp = &mut *frame;
    node(
      K::Arguments.raw(),
      |inp: &mut GraphqlxLosslessInput<'inp, '_, Src, Ctx>| {
        expect::<Src, Ctx>(inp, Kind::LParen)?;
        let open = opener_span(inp.span().end());
        let open_at: usize = inp.state().brace_depth();
        loop {
          if eat_if::<Src, Ctx>(inp, Kind::RParen)? {
            return Ok(());
          }
          match peek_kind::<Src, Ctx>(inp)? {
            None => return recover::unclosed_parens::<Src, Ctx>(inp, open),
            Some(Kind::RBrace) if closes_enclosing_block(open_at, inp.state().brace_depth()) => {
              return recover::report_unexpected::<Src, Ctx>(inp, PARENS_CLOSER_HEADS);
            }
            Some(Kind::Identifier) => {
              let mut asks = false;
              recover::name_asks::<Src, Ctx>(inp, open_at, owner, konst.policy(), &mut asks)?;
              if asks {
                // Valid input first: an argument whose name has its `:` behind it is read whole
                // by the speculation that sees the `:`, and nothing it read is lexed again. Only
                // where no `:` stands there is the name asked whether the list ends at it.
                let mut mark = None;
                let mut frontier = recover::Frontier::default();
                recover::name_wanted::<Src, Ctx>(inp, Kind::Colon, &mut frontier, &mut mark)?;
                if let Some(mark) = mark {
                  argument_after_name::<Src, Ctx>(inp, mark, konst)?;
                  continue;
                }
                let mut ends = false;
                recover::name_ends_header::<Src, Ctx>(
                  inp,
                  open_at,
                  owner,
                  konst.policy(),
                  &mut frontier,
                  &mut ends,
                )?;
                if ends {
                  return Ok(());
                }
              }
              argument::<Src, Ctx>(inp, konst)?
            }
            Some(head)
              if konst.is_schema()
                && (continues_an_expression(head)
                  || (is_number(head) && peek_signed_number::<Src, Ctx>(inp)?)) =>
            {
              expression_run::<Src, Ctx>(inp, RunAt::AfterMember(Member::InParens))?
            }
            Some(
              head @ (Kind::LBrace
              | Kind::At
              | Kind::Equal
              | Kind::InlineString
              | Kind::BlockString),
            ) if recover::asks(owner, head) && inp.state().brace_depth() == open_at => {
              let mut ends = false;
              recover::unexpected_or_ends::<Src, Ctx>(
                inp,
                ARGUMENT_HEADS,
                open_at,
                owner,
                &mut ends,
              )?;
              if ends {
                return Ok(());
              }
            }
            Some(_) => recover::unexpected::<Src, Ctx>(inp, ARGUMENT_HEADS)?,
          }
        }
      },
    )
    .parse_input(inp)
  }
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
