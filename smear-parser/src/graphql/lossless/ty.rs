//! Type-reference productions: `NamedType`, `ListType` and the retro-wrapped `NonNullType`.
//!
//! The conventions are `value.rs`'s and are not repeated here.
//!
//! # `NonNullType` is the one shape that is not a straight `node(…)`
//!
//! `Type := (NamedType | ListType) "!"?` — the `!` is a **suffix**, so the inner type is
//! already committed to the tree before anyone knows whether a wrapper exists. That is what
//! `node_at_if` is for: mint an inert mark, parse the inner type, and hand the mark to a look for
//! the `!`, which spends it only if that is there. An unspent mark materializes into nothing.
//!
//! # Divergences from `apollo-parser`, decided rather than inherited
//!
//! `apollo-parser`'s `grammar/ty.rs` is the closest comparable implementation and agrees on the
//! retro-wrap (its `checkpoint.wrap_node(NON_NULL_TYPE)` is `node_at` by another name). It
//! differs in three places:
//!
//! - **The mark is minted after the head peek, not before it.** apollo takes its checkpoint
//!   first and skips ignored tokens inside the branch, so leading whitespace lands *inside* the
//!   `NonNullType`. Here the dispatch peek crosses the leading trivia first and the mark is
//!   minted after it, so a `NonNullType` starts at its own first token. Pinned by
//!   `trivia_does_not_change_a_type_reference_shape`, which asserts the node's text.
//! - **A head that starts no type is recovered, not returned as an error.** apollo pops the
//!   offending token and reports; this suite routes it to `recover::unexpected`, which
//!   reports *and* attributes the skipped region to an `Error` node. The one head it leaves
//!   where it stands is a closing delimiter, which is reported and is still the enclosing
//!   block's to close on: `type T { f: }` keeps its `}`, and the definition after it.
//! - **`ListType` keeps looking for its `]`.** apollo parses the inner type and then `expect`s
//!   the bracket, so `[Int Foo]` leaves `Foo]` to the caller. Here junk between the element and
//!   the closer is attributed to an `Error` node and the list still closes on its own
//!   delimiter — the same trade `value.rs` makes inside a list, for the same reason: a
//!   malformed type should cost its own node, not the rest of the file.

use smear_lexer::graphql::lossless::LosslessTokenKind as Kind;

use crate::graphql::kinds::SyntaxKind as K;

// `coverage` opens the nodes, and counts them for the gate that wants each kind reached.
use super::coverage::{node, node_at_if};

use super::{
  GraphqlLosslessContext, GraphqlLosslessInput, recover,
  recover::{LIST_CLOSER_HEADS, TYPE_HEADS, closes_enclosing_block, is_closer, opener_span},
  trivia::{eat_if, expect, peek_kind},
};

use crate::lossless::lossless_drivers;
use tokora::PResult;

/// `Name`
///
/// # The trivia is committed before the node opens, and that is this production's own job
///
/// `node(…)` opens the node and *then* runs the inner parser, so `expect`'s trivia skip would
/// run inside a node that is already open and the leading trivia would land in the node's
/// range — a `NamedType` spanning `" Q"` rather than `"Q"`. The leading [`peek_kind`] crosses
/// it first, at a point where the enclosing node is still the innermost one open, so the
/// trivia attaches beside the `NamedType` instead of inside it. It reads no answer, because
/// there is no dispatch to make here: the skip *is* the point, and [`peek_kind`] is the atom
/// set's only door to it.
///
/// Six of `named_type`'s seven call sites already crossed that trivia at a dispatch peek of
/// their own — [`type_ref`] below, and `implements_interfaces`, `union_member_types` and
/// `type_condition`, each of which peeks for an `Identifier` before it delegates — so for them
/// the skip finds nothing and the peek is served straight out of the cache. The seventh,
/// `root_operation_type_definition`, delegates with no peek in front of it and is where the
/// boundary landed on the wrong side of the space; gate 5 found it by eye and pinned it, and
/// `a_root_operation_type_does_not_start_at_the_trivia_before_it` is the assertion that keeps
/// it fixed.
///
/// **Stated here rather than as a precondition on the callers**, which is the divergence worth
/// naming: `field` and `implements_interfaces` document a head their caller must have peeked,
/// and that is right for a production with one dispatcher. `named_type` has seven call sites
/// across three files and is about to be copied wholesale into `graphqlx`, so the guarantee is
/// cheaper to hold once, here, than to re-establish at every site that will ever reach it.
pub(crate) fn named_type<'inp, C: GraphqlLosslessContext<'inp>>(
  inp: &mut GraphqlLosslessInput<'inp, C>,
) -> PResult<'inp, (), C> {
  peek_kind(inp)?;
  node(inp, K::NamedType, |inp| expect(inp, Kind::Identifier))
}

/// `[ Type ]`
///
/// Exactly one inner type, then the closer. The loop exists only for what may sit *between*
/// them: it consumes nothing on the well-formed path, and on the malformed one it attributes
/// each junk region to an `Error` node until the `]`, a `}` of a block around the list
/// ([`closes_enclosing_block`]) or end of input arrives. Every turn returns or reaches
/// `unexpected`, which consumes at least one token whenever input remains: that is this
/// loop's whole termination argument.
pub(crate) fn list_type<'inp, C: GraphqlLosslessContext<'inp>>(
  inp: &mut GraphqlLosslessInput<'inp, C>,
) -> PResult<'inp, (), C> {
  inp.descend(|inp| {
    node(inp, K::ListType, |inp| {
      expect(inp, Kind::LBracket)?;
      let open = opener_span(inp.span().end());
      let open_at: usize = inp.state().brace_depth();
      // The element type. `type_ref` recovers on a head that starts no type, so this call
      // reports rather than aborting the list. A closer is the one head it leaves, and the
      // loop below takes it: a `]` as this list's own, a `}` of a block around the list as
      // that block's, any other as junk.
      type_ref(inp)?;
      loop {
        if eat_if(inp, Kind::RBracket)? {
          return Ok(());
        }
        match peek_kind(inp)? {
          // Unterminated at end of input: report and return `Ok`, so the enclosing `node`
          // still closes and the rest of the file keeps its structure. There is nothing left
          // to skip and nothing to wrap — see `recover::unclosed_list`.
          None => return recover::unclosed_list(inp, open),
          Some(Kind::RBrace) if closes_enclosing_block(open_at, inp.state().brace_depth()) => {
            return recover::report_unexpected(inp, LIST_CLOSER_HEADS);
          }
          Some(_) => recover::unexpected(inp, TYPE_HEADS)?,
        }
      }
    })
  })
}

/// `(NamedType | ListType) "!"?`
///
/// Opens no node of its own for the inner type — the chosen production opens that — and one
/// `NonNullType` retro-wrap around it if a `!` follows.
pub(crate) fn type_ref<'inp, C: GraphqlLosslessContext<'inp>>(
  inp: &mut GraphqlLosslessInput<'inp, C>,
) -> PResult<'inp, (), C> {
  // The head peek first, so the leading trivia it crosses is committed BEFORE the mark and
  // therefore lands outside any wrap this call makes.
  let head = peek_kind(inp)?;
  let mark = inp.cst_mark();
  match head {
    Some(Kind::LBracket) => list_type(inp)?,
    Some(Kind::Identifier) => named_type(inp)?,
    // No type starts here, and the head closes a block: the block this position stands in.
    // Reported and left, so that block closes on it and what follows the block is still
    // parsed. Every caller has consumed a token of its own before it asks for a type, and goes
    // on to a loop that tests its closer first, so leaving the head costs no progress.
    Some(head) if is_closer(head) => {
      return recover::report_unexpected(inp, TYPE_HEADS);
    }
    // No type starts here. Report and consume, exactly as `value`'s dispatcher does: an `Err`
    // would abort every enclosing production, and the mark is simply left unspent — there is
    // no inner type for a `NonNullType` to wrap, so the `!` probe is skipped too.
    _ => return recover::unexpected(inp, TYPE_HEADS),
  }
  node_at_if(inp, mark, K::NonNullType, |inp| eat_if(inp, Kind::Bang))?;
  Ok(())
}

lossless_drivers! {
  dialect = graphql::lossless;

  /// Drivers that run one type-reference production over a `&str` and hand back the tree it
  /// built, for `tests/lossless_ty_directive.rs`.
  mod test_support;

  /// `super::type_ref` over `src` — the entry every type position uses, and the only door to
  /// `named_type`, `list_type` and the `NonNullType` retro-wrap.
  fn parse_type_ref => type_ref;
}
