//! The three document roots and the entry dispatchers over them.
//!
//! The conventions are `value.rs`'s and are not repeated here.
//!
//! # Divergence 22: a description may precede a **keyworded definition**, and nothing else
//!
//! Behind one, the syntactic `document_item` commits to a *keyworded definition*, executable or
//! type-system, or to a module, and never reaches a `use` item, an extension, or the shorthand
//! operation, so `"doc" use ~::x::*`, `"doc" extend type T @d` and `"doc" { f }` are all grammar
//! errors.
//! The last of the three is the grammar's own: `OperationDefinition : Description? OperationType
//! … | SelectionSet` gives the second alternative no `Description?` slot. All three re-print byte
//! for byte and all three build every node they would have built undescribed, so **only the
//! verdict moves**: no round-trip gate and no golden tree can see the difference, which is why
//! the rule is written out at each dispatcher and tested by verdict.
//!
//! The offending entry is still parsed in full. A lossless consumer needs the nodes to point the
//! diagnostic at, and the alternative — refusing the entry — would cost the rest of the document to
//! a resync.
//!
//! **A module's description is its own**, as a definition's is: the mark the dispatcher minted
//! before the string is spent on the [`ModDefinition`](K::ModDefinition), so the string lands
//! inside it.
//!
//! # A module is an entry of two roots, and the third reports it
//!
//! The mixed and the SDL-only roots take a `mod` as an entry, and a module's body takes the SDL
//! root's entries. The executable root does not: there a `mod` is reported and the module is still
//! built, for the reason above, and the projection refuses it as a child that root has no place
//! for.
//!
//! # What bounds a module's nesting, and what bounds its body
//!
//! A body is the one recursive position here. It opens through `descend` before it reads its `{`,
//! so the parse's own nesting budget counts every level whatever the lexer's tally reads, and it
//! is entered only once its `{` has been peeked.
//!
//! **A body follows the braces as written.** The lossless lexer counts the braces that are open,
//! in the state a rewind takes back, and a body lasts while as many are open as were once its own
//! `{` was read. A `}` at the head with that many open is the body's closer; a `}` with more open
//! closes a brace that junk or a failed item left behind, and is junk itself.
//!
//! **While a brace is open, a closing brace is taken only by the production that owns it**: the
//! production that took its `{`, at its own loop's head or as its closing step; a body's skip,
//! above the body's own count; a list opened by `(`, `[` or `<`, when the brace is one the list's
//! own content opened; and a document root, which owns the braces no other production does. A
//! recovery skip keeps no `}` it did not open, whatever else it has open, and a production that
//! meets one where it wanted something else reports what it wanted and leaves it. So no item
//! takes the `}` of the module it stands in, and the end of a module does not depend on which
//! production consumed the tokens before it, nor on how: `mod_body`'s `What the braces promise`
//! says what that makes impossible.
//!
//! **A body recovers its own items**, as a document root does. An item that fails with an ordinary
//! syntax error is resynchronised past, inside the body, so the module keeps its other items and its
//! node. A stop is never caught here: it is returned, and the module's node is still built around what
//! the body had completed. Junk between two items is reported once and skipped as one run when an
//! item's head or the body's `}` follows it and the scan allowance is open; `recover::skip_mod_junk`
//! says what holds otherwise.
//!
//! # One mark, two branches, and that is what forces the ordering
//!
//! An entry's dispatcher mints its mark **before** anything is committed, because the same mark has
//! to be able to cover a description on the definition branch and the `extend` on the extension
//! branch. That is why `extension.rs`'s own `extension` production — which mints its own mark — is
//! not the door used here.
//!
//! # A document is the whole file
//!
//! Each root is an undelimited repetition, so its terminating peek crosses the trailing trivia
//! while the node is still open. Here that is the right answer rather than a tolerated one: a
//! document *is* the file, leading and trailing trivia included.
//!
//! # What the door does behind a root
//!
//! A root that ends with an error of the text leaves the rest of the source untaken. The door takes it
//! token by token, so all that the lexer refuses in it is told. Behind a stop nothing is read.

use smear_lexer::graphqlx::lossless::LosslessTokenKind as Kind;

use crate::graphqlx::kinds::SyntaxKind as K;

use super::coverage::{node, node_at};

use super::{
  GraphqlxLosslessContext, GraphqlxLosslessInput, Keyword,
  definition::type_system_definition_at,
  executable::{executable_definition_at, starts_executable_keyword},
  extension::type_system_extension,
  recover,
  recover::{
    DEFINITION_HEADS, DESCRIBED_DEFINITION_HEADS, EXECUTABLE_ENTRY_HEADS, MOD_BODY_HEADS,
    MixedItems, NAME_HEADS, SchemaItems, TYPE_SYSTEM_ENTRY_HEADS, opener_span, starts_description,
    starts_mod_item,
  },
  trivia::{expect, peek_keyword, peek_kind},
  use_tree::use_definition,
  value::Constness,
};

use crate::lossless::tk::{Failure, PResult, cst::EventMark};

/// `Description? mod Name { ModItem* }`
///
/// **Precondition: `mark` was minted before the description, which is already committed, and the
/// head is an `Identifier` spelled `mod`.** The entry dispatchers establish both, and spending the
/// mark here is what puts the description inside the module it belongs to.
///
/// A missing name and a missing body are each reported without consuming, so whatever stands
/// there is still the next entry's.
///
/// # The node is built whatever ended the body
///
/// Under the emitter every door installs, which records a report and goes on, a body returns `Err` only
/// for a stop — it catches every error itself. An emitter that refused a report would send that
/// report's `Err` out of the body as well, and it is kept the same way. Letting an `Err` out of the
/// node's closure would leave the node unbuilt, and the items the body had completed would be children
/// of whatever is around the module: of the document, for a top-level module, where they read as
/// top-level definitions. So the failure is kept while the node closes around what was parsed, and
/// given behind it. An enclosing module does the same one level up, so every module on the way out
/// keeps its node and the document still ends.
///
/// # The grammar its definitions read
///
/// `konst` is the grammar the constant positions of the body's definitions read, at every depth:
/// a schema position's in a type-system or a mixed document, and in an executable document, whose
/// root refuses the module and still reads its body, that document's own constant grammar, with
/// types read as it reads them. So no form only a schema position has reaches an executable
/// document's tree.
pub(crate) fn mod_definition<'inp, C: GraphqlxLosslessContext<'inp>>(
  inp: &mut GraphqlxLosslessInput<'inp, C>,
  mark: EventMark,
  konst: Constness,
) -> PResult<'inp, (), C> {
  let mut ended = Ok(());
  node_at(inp, mark, K::ModDefinition, |inp| {
    expect(inp, Kind::Identifier)?;
    if peek_kind(inp)? == Some(Kind::Identifier) {
      expect(inp, Kind::Identifier)?;
    } else {
      recover::report_unexpected(inp, NAME_HEADS)?;
    }
    // The `{` is confirmed here, before the body is entered.
    if peek_kind(inp)? == Some(Kind::LBrace) {
      ended = mod_body(inp, konst);
      return Ok(());
    }
    recover::report_unexpected(inp, MOD_BODY_HEADS)
  })?;
  ended
}

/// `{ ModItem* }` — a module's body. Opens no node: the braces and the items are children of the
/// module that holds them.
///
/// **Precondition: the head is a `{` its caller has peeked.** The frame is taken first, so the
/// nesting budget counts every body before its `{` is read. An empty body is legal — a module
/// with nothing in it is a namespace — so nothing is reported for one.
///
/// # Where the body ends
///
/// `floor` is the lexer's count of open braces once the body's own `{` is read, and every turn
/// asks the count before anything else:
///
/// 1. **Below `floor`:** a guard, which no text reaches. While a brace is open only the
///    production that owns a closing brace takes it, so nothing the body reaches brings the
///    count below `floor`. Were a production ever to take this body's `}`, the guard would end
///    the body there, consuming nothing and reporting nothing, rather than let it adopt what
///    follows; the module's node would then hold no `}` of its own.
/// 2. **A `}` at the head with exactly `floor` open:** the body's closer. The head is only
///    peeked, so it is not in the count yet.
/// 3. **A `}` at the head with more open:** it closes a brace that junk or a failed item left
///    open, and is junk.
/// 4. **End of input:** the body is reported unclosed. A stop is no end of input: the body returns it,
///    and reports nothing of its own.
///
/// The count is asked again right after an item fails and before anything is skipped, the same
/// guard on the same terms: a body that were over would skip nothing, because what stood at the
/// head would no longer be inside it.
///
/// # What the braces promise
///
/// From the commit of the body's `{` until the body returns, the count is never below `floor`.
/// A production the body reaches, entered at a count, never leaves the count below it, and one
/// that took a `{` takes back with its own `}` that one at most; the body's skips take a `}`
/// only above `floor`, and its closer at `floor`. So every module's node is faithful to the
/// braces as written: counting braces alone from the node's `{`, the count first returns to
/// zero at the node's own `}`, which is its last token that is neither trivia nor text the parse
/// never read, and a node with no `}` of its own never returns to zero. `smear`'s
/// `tests/support/braces.rs` states that as a check, and the sweeps that parse broken texts
/// hold every tree they build to it: the one-child mutation law's re-parses, the corpus
/// through every root, and the padded corpus.
///
/// # What a turn does with an item
///
/// An item that parsed is kept. One that failed with an ordinary error has reported itself, and
/// its wreckage is skipped to the next item's head or to the body's `}`. A stop is returned as it is.
///
/// # Termination
///
/// Every turn either returns or leaves the committed end of the input further on than it found
/// it. The end is read before the turn and after it, and a turn that moved nothing is followed
/// by one token taken into an `Error` node. Where no token can be taken, either the input is at
/// its end, and the next turn returns, or the parse is stopped, which the body returns at once. The
/// input is finite, so the loop ends, and nothing in that argument rests on what an item's production
/// or a skip happens to consume.
pub(crate) fn mod_body<'inp, C: GraphqlxLosslessContext<'inp>>(
  inp: &mut GraphqlxLosslessInput<'inp, C>,
  konst: Constness,
) -> PResult<'inp, (), C> {
  inp.descend(|inp| {
    expect(inp, Kind::LBrace)?;
    let open = opener_span(inp.span().end());
    // Read once the body's own `{` is committed, so it is at least one.
    let floor: usize = inp.state().brace_depth();
    loop {
      let before: usize = inp.span().end();
      // Rule 1, the guard, before the head is looked at. See `Where the body ends`.
      if inp.state().brace_depth() < floor {
        return Ok(());
      }
      let head: Option<Kind> = peek_kind(inp)?;
      let starts_item: bool = match head {
        Some(Kind::InlineString | Kind::BlockString) => true,
        Some(Kind::Identifier) => starts_mod_item(peek_keyword(inp)?),
        _ => false,
      };
      match head {
        None => return recover::unclosed_object(inp, open),
        // The state is the committed position's, and this `}` is only peeked: with `floor` braces
        // open it is the one that closes the body.
        Some(Kind::RBrace) if inp.state().brace_depth() == floor => {
          return expect(inp, Kind::RBrace);
        }
        Some(_) if starts_item => {
          match type_system_item(inp, konst) {
            Ok(()) => {}
            // Reported where it failed. Rule 1's guard again, before anything is skipped.
            Err(Failure::Error(_)) => {
              if inp.state().brace_depth() >= floor {
                recover::resync_to_mod_item(inp, floor)?;
              }
            }
            Err(stop) => return Err(stop),
          }
        }
        // A name or a punctuator that starts no item, or a `}` with more than `floor` open.
        Some(_) => recover::skip_mod_junk(inp, floor)?,
      }
      // Progress by position: see `Termination`.
      if inp.span().end() == before {
        recover::skip_one(inp)?;
      }
    }
  })
}

/// One entry of a mixed [`document`]: a `use` item, a module, an extension, or a described
/// definition.
///
/// The `described` flag is what carries divergence 22 into the two arms that must refuse it. It
/// is computed before the description is committed, because afterwards the head peek answers
/// about the keyword rather than about the string.
pub(crate) fn document_entry_item<'inp, C: GraphqlxLosslessContext<'inp>>(
  inp: &mut GraphqlxLosslessInput<'inp, C>,
) -> PResult<'inp, (), C> {
  let head = peek_kind(inp)?;
  let mark = inp.cst_mark();
  let described = starts_description(head);
  if described {
    super::executable::description(inp)?;
  }
  match peek_keyword(inp)? {
    Some(Keyword::Use) => {
      if described {
        recover::report_unexpected(inp, DEFINITION_HEADS)?;
      }
      // The mark is left unspent: a `use` item is never described, so there is nothing for it
      // to wrap, and an unspent mark materializes into nothing.
      use_definition(inp)
    }
    // A module may be described, and the description is its own.
    Some(Keyword::Mod) => mod_definition(inp, mark, Constness::SCHEMA),
    Some(Keyword::Extend) => {
      if described {
        recover::report_unexpected(inp, DEFINITION_HEADS)?;
      }
      // The mark **is** spent here even when a description was refused, so the `extend` lands
      // inside the extension it opens. A described extension therefore leaves its description
      // outside the node, which is the shape the diagnostic describes.
      let extend_mark = inp.cst_mark();
      super::trivia::expect(inp, Kind::Identifier)?;
      type_system_extension(inp, extend_mark, Constness::MIXED)
    }
    _ => definition_after_description(inp, mark, described),
  }
}

/// The definition half of the mixed entry dispatcher: executable or type-system, spending
/// `mark`. Opens no node of its own.
pub(crate) fn definition_after_description<'inp, C: GraphqlxLosslessContext<'inp>>(
  inp: &mut GraphqlxLosslessInput<'inp, C>,
  mark: EventMark,
  described: bool,
) -> PResult<'inp, (), C> {
  if peek_kind(inp)? == Some(Kind::LBrace) {
    // The shorthand operation, which has no keyword at all — and which a description may not
    // precede: `OperationDefinition : SelectionSet` is the one definition alternative with no
    // `Description?` slot, so `syntactic/`'s described path rejects the combination and this
    // one must. The operation is still parsed, for the reason the two arms above record.
    if described {
      recover::report_unexpected(inp, DESCRIBED_DEFINITION_HEADS)?;
    }
    return executable_definition_at(inp, mark);
  }
  let keyword = peek_keyword(inp)?;
  if starts_executable_keyword(keyword) {
    return executable_definition_at(inp, mark);
  }
  if keyword.is_some() {
    return type_system_definition_at(inp, mark, Constness::MIXED, MixedItems);
  }
  // A name that is none of the twelve, or no name at all. Reported and skipped — `unexpected`
  // consumes at least one token whenever input remains, which is the document loops' only
  // termination argument. The mark is left unspent and materializes into nothing.
  recover::unexpected(inp, DEFINITION_HEADS)
}

/// One entry of an [`executable_document`](super::executable::executable_document): a `use` item
/// or a described executable definition.
///
/// A `mod` is not an entry of this root, and it is reported here and still built — see the
/// module docs.
pub(crate) fn use_or_executable_definition<'inp, C: GraphqlxLosslessContext<'inp>>(
  inp: &mut GraphqlxLosslessInput<'inp, C>,
) -> PResult<'inp, (), C> {
  let head = peek_kind(inp)?;
  let mark = inp.cst_mark();
  let described = starts_description(head);
  if described {
    super::executable::description(inp)?;
  }
  match peek_keyword(inp)? {
    Some(Keyword::Use) => {
      if described {
        recover::report_unexpected(inp, EXECUTABLE_ENTRY_HEADS)?;
      }
      return use_definition(inp);
    }
    // The module is refused, and its body is still read: in the grammar an executable
    // document's constant positions read, so its recovery tree is the one this root has always
    // built, with no form only a schema position has.
    Some(Keyword::Mod) => {
      recover::report_unexpected(inp, EXECUTABLE_ENTRY_HEADS)?;
      return mod_definition(inp, mark, Constness::Const);
    }
    _ => {}
  }
  // The shorthand operation carries no `Description?` slot — see
  // [`definition_after_description`], which refuses the same pair from the mixed root.
  if described && peek_kind(inp)? == Some(Kind::LBrace) {
    recover::report_unexpected(inp, DESCRIBED_DEFINITION_HEADS)?;
  }
  executable_definition_at(inp, mark)
}

/// One entry of a [`type_system_document`], and one item of a module's body: a `use` item, a
/// module, an extension, or a described type-system definition. `konst` is
/// [`mod_definition`]'s.
pub(crate) fn type_system_item<'inp, C: GraphqlxLosslessContext<'inp>>(
  inp: &mut GraphqlxLosslessInput<'inp, C>,
  konst: Constness,
) -> PResult<'inp, (), C> {
  let head = peek_kind(inp)?;
  let mark = inp.cst_mark();
  let described = starts_description(head);
  if described {
    super::executable::description(inp)?;
  }
  match peek_keyword(inp)? {
    Some(Keyword::Use) => {
      if described {
        recover::report_unexpected(inp, TYPE_SYSTEM_ENTRY_HEADS)?;
      }
      use_definition(inp)
    }
    Some(Keyword::Mod) => mod_definition(inp, mark, konst),
    Some(Keyword::Extend) => {
      if described {
        recover::report_unexpected(inp, TYPE_SYSTEM_ENTRY_HEADS)?;
      }
      let extend_mark = inp.cst_mark();
      super::trivia::expect(inp, Kind::Identifier)?;
      type_system_extension(inp, extend_mark, konst)
    }
    Some(_) => type_system_definition_at(inp, mark, konst, SchemaItems),
    // After a description, a `}` while a brace is open closes a block this item stands in — a
    // module's body, or a brace junk opened before it — so it is reported and left to the loop
    // around the item, and a module ends where it was written. The description was this turn's
    // progress. Any other head is skipped, as a root's own dispatcher skips it: with no brace
    // open no block is around the item, and a `)`, `]` or `>` closes none an item stands in, so
    // leaving it would only have the loop report it a second time. With nothing consumed the
    // head is skipped whatever it is, because the roots' loops end only if every turn consumes.
    None => match peek_kind(inp)? {
      Some(Kind::RBrace) if described && inp.state().brace_depth() > 0 => {
        recover::report_unexpected(inp, TYPE_SYSTEM_ENTRY_HEADS)
      }
      _ => recover::unexpected(inp, TYPE_SYSTEM_ENTRY_HEADS),
    },
  }
}

/// `DocumentItem+` — the mixed root [`super::parse_document`] parses.
///
/// The empty form is reported: `syntactic/` rejects an empty input, and gate 1 compares verdicts.
/// A failed entry is caught and resynchronised past. A module's body does the same for its own
/// items; every other production below returns `Err` and lets it unwind to the nearest of the
/// two.
///
/// A stop is no error of the text and is given back. To go on behind it would read the abandoned nest
/// once more at the level of the document, and report each closer of it: smear issue #169.
pub(crate) fn document<'inp, C: GraphqlxLosslessContext<'inp>>(
  inp: &mut GraphqlxLosslessInput<'inp, C>,
) -> PResult<'inp, (), C> {
  node(inp, K::Document, |inp| {
    if peek_kind(inp)?.is_none() {
      return recover::report_unexpected(inp, DEFINITION_HEADS);
    }
    // This peek is also what crosses the trailing trivia — see the module docs.
    while peek_kind(inp)?.is_some() {
      match document_entry_item(inp) {
        Ok(()) => {}
        Err(Failure::Error(_)) => recover::resync_to_definition(inp)?,
        Err(stop) => return Err(stop),
      }
    }
    Ok(())
  })
}

/// `TypeSystemItem+` — the SDL-only root.
///
/// [`document`]'s loop over the SDL-only dispatcher, written out rather than shared: a
/// higher-ranked `fn` parameter would be the only way to abstract over the three dispatchers, and
/// it buys eight lines at the cost of a signature no reader can check at a glance.
///
/// The SDL-only root, off [`super::parse_document`]'s mixed-form path.
/// [`super::parse_type_system_document`] is its shipped entry point — the one a schema-only
/// consumer calls so that an executable definition is rejected by the parser, at the parser's
/// own position, rather than by hand afterwards.
pub(crate) fn type_system_document<'inp, C: GraphqlxLosslessContext<'inp>>(
  inp: &mut GraphqlxLosslessInput<'inp, C>,
) -> PResult<'inp, (), C> {
  node(inp, K::TypeSystemDocument, |inp| {
    if peek_kind(inp)?.is_none() {
      return recover::report_unexpected(inp, TYPE_SYSTEM_ENTRY_HEADS);
    }
    while peek_kind(inp)?.is_some() {
      match type_system_item(inp, Constness::SCHEMA) {
        Ok(()) => {}
        Err(Failure::Error(_)) => recover::resync_to_definition(inp)?,
        Err(stop) => return Err(stop),
      }
    }
    Ok(())
  })
}
