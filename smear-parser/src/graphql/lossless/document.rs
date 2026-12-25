//! Document-level productions: the eight type-system extensions, the two document roots, and
//! the dispatchers that choose between everything this suite can parse.
//!
//! The conventions are `value.rs`'s and are not repeated here.
//!
//! # An extension is a retro-wrap, for the same reason a described definition is
//!
//! `extend` says only that *some* extension follows; the keyword after it decides which. The
//! atom set has no two-token peek, so `type_system_extension` mints a mark, commits the
//! `extend`, reads the shape keyword and hands the mark to the production it chose — which
//! spends it, so the `extend` lands **inside** its extension node rather than beside it.
//! `apollo-parser` reaches the same tree with `peek_data_n(2)`; see `definition.rs`'s module
//! docs for why that road is closed here.
//!
//! The mark threads through from the *document* dispatcher rather than being minted by
//! `type_system_extension` itself, so a description written before an `extend` — which
//! `syntactic/` rejects, and which is reported here — still lands inside the extension it was
//! written for instead of orphaned beside it.
//!
//! # This is the suite's only catch-resync-continue point
//!
//! Every other production propagates a genuinely unrecoverable `Err` — `argument`'s missing
//! `:`, `field_definition`'s missing name — because the enclosing shape has nothing left to
//! recover into. The two document loops are where that unwinding stops: they catch the `Err`,
//! call `recover::resync_to_definition`, and carry on with the next definition.
//!
//! Two things had to be true for that to work, and neither was before this task:
//!
//! - **The failure has to have been reported.** `expect` now emits at
//!   the point of failure as well as returning; before, a parse that failed outright recorded
//!   no diagnostic at all and [`Parse::has_errors`](super::Parse::has_errors) read `false` —
//!   which is the verdict the acceptance-parity gate compares against `syntactic/`.
//! - **The remainder has to be committed.** The door's drain lexes whatever an escaping `Err`
//!   left behind and commits its tokens, unless a refusal ended the document. Materialization is
//!   `Cst::finish_partial`, which would otherwise tile that tail as one `gap_kind` token carrying
//!   the tail's original text: no committed token in it, and no lexer errors but those a
//!   lookahead had already raised over it — a truncated, under-reported parse. (The strict
//!   `Cst::finish` refuses such a tail as `FinishError::UncoveredGap` only where neither a token
//!   nor a recorded lexer-error span covers it; that refusal was a panic in materialization
//!   before the partial finish.)
//!
//! # A document ends with its trailing trivia inside it
//!
//! Task 6's law, at the top level: the loop's terminating peek must cross the trailing trivia
//! to learn no further definition follows, and it crosses it while the node is open. Here that
//! is not even a compromise — a document *is* the whole file, leading and trailing trivia
//! included, so the node covering every byte is the right answer rather than a tolerated one.
//!
//! # Divergences from `apollo-parser`, decided rather than inherited
//!
//! `apollo-parser`'s `grammar/document.rs` and `grammar/extensions.rs` agree on the dispatch
//! and on the seven type and schema extension shapes. They differ in three places:
//!
//! - **An extension with no body is reported.** apollo accepts `extend type T` (its optional
//!   components are each independently optional); `syntactic/`'s `extension.rs` errors on every
//!   bare form, and gate 1 compares the two suites' verdicts input by input.
//! - **A description before an `extend` is reported.** `syntactic/`'s
//!   `described_definition_after_string` matches only the eight definition keywords, so the
//!   combination is rejected there. The extension is still parsed, so the tree keeps the nodes a
//!   diagnostic points at.
//! - **A failed definition costs one `Error` node, not the rest of the file.** apollo's
//!   `err_and_pop` drops one token per turn; the resync here skips the whole wreck as one
//!   nesting-aware region and reports it once.

use smear_lexer::graphql::{ContextualKeyword, lossless::LosslessTokenKind as Kind};

use crate::graphql::kinds::SyntaxKind as K;

// `coverage` opens the nodes, and counts them for the gate that wants each kind reached.
use super::coverage::{node, node_at};

use super::{
  GraphqlLosslessContext, GraphqlLosslessInput,
  definition::{
    description, enum_values_definition, fields_definition, implements_interfaces,
    input_fields_definition, root_operation_type_definitions, starts_description,
    type_system_definition, union_member_types,
  },
  directive::header_directives,
  executable::{fragment_definition, operation_definition},
  recover,
  recover::{
    BLOCK_EXTENSION_TAIL_HEADS, BareHeader, BodyHeader, DEFINITION_HEADS,
    DESCRIBED_DEFINITION_HEADS, DIRECTIVE_EXTENSION_TAIL_HEADS, MixedItems,
    OBJECT_EXTENSION_TAIL_HEADS, SCALAR_EXTENSION_TAIL_HEADS, SchemaItems, TYPE_EXTENSION_HEADS,
    TYPE_SYSTEM_DEFINITION_HEADS, UNION_EXTENSION_TAIL_HEADS, UnionHeader,
  },
  trivia::{expect, peek_keyword, peek_kind},
  value::Constness,
};

use crate::lossless::tk::{Failure, PResult, cst::EventMark};

/// `extend scalar Name Directives`
///
/// The one extension whose directives are **mandatory** — the grammar gives it no other
/// tail — so an absent `@` is reported rather than skipped.
///
/// **Precondition: `mark` rides at the `extend`, which is already committed, and the head is
/// an `Identifier` spelled `scalar`.** [`type_system_extension`] establishes both.
pub(crate) fn scalar_type_extension<'inp, C: GraphqlLosslessContext<'inp>>(
  inp: &mut GraphqlLosslessInput<'inp, C>,
  mark: EventMark,
) -> PResult<'inp, (), C> {
  node_at(inp, mark, K::ScalarTypeExtension, |inp| {
    expect_two_names(inp)?;
    if peek_kind(inp)? == Some(Kind::At) {
      header_directives(inp, Constness::Const, BareHeader)
    } else {
      // Reported, and nothing is consumed: whatever is here starts the next definition.
      recover::report_unexpected(inp, SCALAR_EXTENSION_TAIL_HEADS)
    }
  })
}

/// `extend type Name (ImplementsInterfaces? Directives? FieldsDefinition | … | ImplementsInterfaces)`
///
/// The three spec alternatives collapse to "each component is optional, but at least one must
/// be present" — which is exactly what `syntactic/`'s `(None, None, None) => …` arm decides,
/// and it is far easier to read that way than as three sequences sharing a prefix.
pub(crate) fn object_type_extension<'inp, C: GraphqlLosslessContext<'inp>>(
  inp: &mut GraphqlLosslessInput<'inp, C>,
  mark: EventMark,
) -> PResult<'inp, (), C> {
  node_at(inp, mark, K::ObjectTypeExtension, |inp| {
    expect_two_names(inp)?;
    object_extension_body(inp)
  })
}

/// `extend interface Name …` — [`object_type_extension`]'s shape, keyword for keyword.
pub(crate) fn interface_type_extension<'inp, C: GraphqlLosslessContext<'inp>>(
  inp: &mut GraphqlLosslessInput<'inp, C>,
  mark: EventMark,
) -> PResult<'inp, (), C> {
  node_at(inp, mark, K::InterfaceTypeExtension, |inp| {
    expect_two_names(inp)?;
    object_extension_body(inp)
  })
}

/// `ImplementsInterfaces? Directives? FieldsDefinition?`, at least one present. Opens no node.
pub(crate) fn object_extension_body<'inp, C: GraphqlLosslessContext<'inp>>(
  inp: &mut GraphqlLosslessInput<'inp, C>,
) -> PResult<'inp, (), C> {
  let mut present = false;
  if peek_keyword(inp)? == Some(ContextualKeyword::Implements) {
    implements_interfaces(inp)?;
    present = true;
  }
  if peek_kind(inp)? == Some(Kind::At) {
    header_directives(inp, Constness::Const, BodyHeader)?;
    present = true;
  }
  if peek_kind(inp)? == Some(Kind::LBrace) {
    fields_definition(inp)?;
    present = true;
  }
  if !present {
    // Reported, and nothing is consumed: whatever is here starts the next definition.
    recover::report_unexpected(inp, OBJECT_EXTENSION_TAIL_HEADS)?;
  }
  Ok(())
}

/// `extend union Name (Directives? UnionMemberTypes | Directives)`
pub(crate) fn union_type_extension<'inp, C: GraphqlLosslessContext<'inp>>(
  inp: &mut GraphqlLosslessInput<'inp, C>,
  mark: EventMark,
) -> PResult<'inp, (), C> {
  node_at(inp, mark, K::UnionTypeExtension, |inp| {
    expect_two_names(inp)?;
    let mut present = false;
    if peek_kind(inp)? == Some(Kind::At) {
      header_directives(inp, Constness::Const, UnionHeader)?;
      present = true;
    }
    if peek_kind(inp)? == Some(Kind::Equal) {
      union_member_types(inp)?;
      present = true;
    }
    if !present {
      recover::report_unexpected(inp, UNION_EXTENSION_TAIL_HEADS)?;
    }
    Ok(())
  })
}

/// `extend enum Name (Directives? EnumValuesDefinition | Directives)`
pub(crate) fn enum_type_extension<'inp, C: GraphqlLosslessContext<'inp>>(
  inp: &mut GraphqlLosslessInput<'inp, C>,
  mark: EventMark,
) -> PResult<'inp, (), C> {
  node_at(inp, mark, K::EnumTypeExtension, |inp| {
    expect_two_names(inp)?;
    let mut present = false;
    if peek_kind(inp)? == Some(Kind::At) {
      header_directives(inp, Constness::Const, BodyHeader)?;
      present = true;
    }
    if peek_kind(inp)? == Some(Kind::LBrace) {
      enum_values_definition(inp)?;
      present = true;
    }
    if !present {
      recover::report_unexpected(inp, BLOCK_EXTENSION_TAIL_HEADS)?;
    }
    Ok(())
  })
}

/// `extend input Name (Directives? InputFieldsDefinition | Directives)`
pub(crate) fn input_object_type_extension<'inp, C: GraphqlLosslessContext<'inp>>(
  inp: &mut GraphqlLosslessInput<'inp, C>,
  mark: EventMark,
) -> PResult<'inp, (), C> {
  node_at(inp, mark, K::InputObjectTypeExtension, |inp| {
    expect_two_names(inp)?;
    let mut present = false;
    if peek_kind(inp)? == Some(Kind::At) {
      header_directives(inp, Constness::Const, BodyHeader)?;
      present = true;
    }
    if peek_kind(inp)? == Some(Kind::LBrace) {
      input_fields_definition(inp)?;
      present = true;
    }
    if !present {
      recover::report_unexpected(inp, BLOCK_EXTENSION_TAIL_HEADS)?;
    }
    Ok(())
  })
}

/// `extend schema (Directives? RootOperationTypeDefinitions | Directives)`
///
/// The only extension with no name of its own — a schema has nothing to be called.
pub(crate) fn schema_extension<'inp, C: GraphqlLosslessContext<'inp>>(
  inp: &mut GraphqlLosslessInput<'inp, C>,
  mark: EventMark,
) -> PResult<'inp, (), C> {
  node_at(inp, mark, K::SchemaExtension, |inp| {
    expect(inp, Kind::Identifier)?;
    let mut present = false;
    if peek_kind(inp)? == Some(Kind::At) {
      header_directives(inp, Constness::Const, BodyHeader)?;
      present = true;
    }
    if peek_kind(inp)? == Some(Kind::LBrace) {
      root_operation_type_definitions(inp)?;
      present = true;
    }
    if !present {
      recover::report_unexpected(inp, BLOCK_EXTENSION_TAIL_HEADS)?;
    }
    Ok(())
  })
}

/// `extend directive @ Name Directives`
///
/// [`scalar_type_extension`]'s single shape, with the `@` the directive's name is written
/// after: its directives are **mandatory**, so an absent `@` after the name is reported rather
/// than skipped. The `@` before the name is required too, as in a directive definition.
///
/// **Precondition: `mark` rides at the `extend`, which is already committed, and the head is
/// an `Identifier` spelled `directive`.** [`type_system_extension`] establishes both.
pub(crate) fn directive_extension<'inp, C: GraphqlLosslessContext<'inp>>(
  inp: &mut GraphqlLosslessInput<'inp, C>,
  mark: EventMark,
) -> PResult<'inp, (), C> {
  node_at(inp, mark, K::DirectiveExtension, |inp| {
    expect(inp, Kind::Identifier)?;
    expect(inp, Kind::At)?;
    expect(inp, Kind::Identifier)?;
    if peek_kind(inp)? == Some(Kind::At) {
      header_directives(inp, Constness::Const, BareHeader)
    } else {
      // Reported, and nothing is consumed: whatever is here starts the next definition.
      recover::report_unexpected(inp, DIRECTIVE_EXTENSION_TAIL_HEADS)
    }
  })
}

/// The shape keyword and the extended type's name — the two `Identifier`s every extension but
/// [`schema_extension`] and [`directive_extension`] opens with, once the `extend` is behind it.
pub(crate) fn expect_two_names<'inp, C: GraphqlLosslessContext<'inp>>(
  inp: &mut GraphqlLosslessInput<'inp, C>,
) -> PResult<'inp, (), C> {
  expect(inp, Kind::Identifier)?;
  expect(inp, Kind::Identifier)
}

/// `extend …` — consume the keyword, then dispatch on the shape keyword after it, spending
/// `mark` on the node chosen. Opens **no** node of its own.
///
/// **Precondition: the head is an `Identifier` spelled `extend`,** and `mark` was minted at or
/// before it.
pub(crate) fn type_system_extension<'inp, C: GraphqlLosslessContext<'inp>>(
  inp: &mut GraphqlLosslessInput<'inp, C>,
  mark: EventMark,
) -> PResult<'inp, (), C> {
  expect(inp, Kind::Identifier)?;
  match peek_keyword(inp)? {
    Some(ContextualKeyword::Scalar) => scalar_type_extension(inp, mark),
    Some(ContextualKeyword::Type) => object_type_extension(inp, mark),
    Some(ContextualKeyword::Interface) => interface_type_extension(inp, mark),
    Some(ContextualKeyword::Union) => union_type_extension(inp, mark),
    Some(ContextualKeyword::Enum) => enum_type_extension(inp, mark),
    Some(ContextualKeyword::Input) => input_object_type_extension(inp, mark),
    Some(ContextualKeyword::Schema) => schema_extension(inp, mark),
    Some(ContextualKeyword::Directive) => directive_extension(inp, mark),
    // Nothing this `extend` can extend. The mark is left unspent — an unspent mark
    // materializes into nothing — so the `extend` stays a direct child of the document rather
    // than being wrapped in an extension node that names a shape it does not have. Progress is
    // already guaranteed by the keyword this production consumed.
    _ => recover::report_unexpected(inp, TYPE_EXTENSION_HEADS),
  }
}

/// One definition of any kind — executable, type-system, or extension. Opens **no** node of
/// its own, and this is the one place a description is read for the mixed document.
pub(crate) fn definition<'inp, C: GraphqlLosslessContext<'inp>>(
  inp: &mut GraphqlLosslessInput<'inp, C>,
) -> PResult<'inp, (), C> {
  // The head peek first, so the leading trivia it crosses is committed BEFORE the mark and
  // lands outside whatever node the mark anchors — Task 6's ruling for `NonNullType`.
  //
  // **Measured, not assumed: that ordering is currently redundant here.** Every caller is a
  // document loop whose own `peek_kind` condition has already crossed the leading trivia, so
  // swapping these two lines moves nothing and no assertion goes red (mutation, silent-pass
  // mode 3). It is kept because the peek is load-bearing anyway — `starts_description` needs
  // its answer — and because a production whose node placement depends on a caller's internals
  // is one refactor away from being wrong.
  let head = peek_kind(inp)?;
  let mark = inp.cst_mark();
  let described = starts_description(head);
  if described {
    description(inp)?;
  }
  match peek_kind(inp)? {
    // The shorthand operation, which has no keyword at all — and which a description may not
    // precede: `OperationDefinition : SelectionSet` is the one definition alternative with no
    // `Description?` slot, so `syntactic/`'s described path rejects the combination and this
    // one must. The operation is still parsed, for the reason the `extend` arm below records.
    Some(Kind::LBrace) => {
      if described {
        recover::report_unexpected(inp, DESCRIBED_DEFINITION_HEADS)?;
      }
      operation_definition(inp, mark)
    }
    Some(Kind::Identifier) => match peek_keyword(inp)? {
      Some(
        ContextualKeyword::Query | ContextualKeyword::Mutation | ContextualKeyword::Subscription,
      ) => operation_definition(inp, mark),
      Some(ContextualKeyword::Fragment) => fragment_definition(inp, mark),
      Some(ContextualKeyword::Extend) => {
        if described {
          // `syntactic/`'s described path commits to a *definition* and never reaches an
          // extension, so the combination is rejected there and must be here. The extension
          // is still parsed: a lossless consumer needs the nodes to point the diagnostic at.
          recover::report_unexpected(inp, TYPE_SYSTEM_DEFINITION_HEADS)?;
        }
        type_system_extension(inp, mark)
      }
      _ => type_system_definition(inp, mark, MixedItems),
    },
    _ => recover::unexpected(inp, DEFINITION_HEADS),
  }
}

/// One type-system definition or extension. Opens no node of its own.
///
/// [`definition`] without the three executable arms — which is the whole difference between a
/// `TypeSystemDocument` and a `Document`.
pub(crate) fn type_system_definition_or_extension<'inp, C: GraphqlLosslessContext<'inp>>(
  inp: &mut GraphqlLosslessInput<'inp, C>,
) -> PResult<'inp, (), C> {
  let head = peek_kind(inp)?;
  let mark = inp.cst_mark();
  let described = starts_description(head);
  if described {
    description(inp)?;
  }
  match peek_kind(inp)? {
    Some(Kind::Identifier) => {
      if peek_keyword(inp)? == Some(ContextualKeyword::Extend) {
        if described {
          recover::report_unexpected(inp, TYPE_SYSTEM_DEFINITION_HEADS)?;
        }
        type_system_extension(inp, mark)
      } else {
        type_system_definition(inp, mark, SchemaItems)
      }
    }
    _ => recover::unexpected(inp, TYPE_SYSTEM_DEFINITION_HEADS),
  }
}

/// `Definition+` — the root of a mixed executable-plus-type-system document.
///
/// The empty form is reported: `syntactic/`'s `document` is `.at_least(1)` ("nonempty"), and
/// gate 1 compares verdicts. The node is opened either way, so a caller always finds a
/// document to walk.
///
/// # Termination
///
/// Every turn consumes at least one token whenever input remains. [`definition`] either parses
/// one (each opening with a committed keyword, brace or string) or routes an unrecognised head
/// to [`recover::unexpected`], which guarantees progress; and the catch arm goes through
/// [`recover::resync_to_definition`], which guarantees it too. **Deleting either guarantee
/// hangs the suite rather than failing it.**
///
/// # Why the caught error is dropped
///
/// It has already been reported — [`expect`] emits at the point of
/// failure — so the value carries nothing this loop can add, and propagating it would abandon
/// every definition after the first mistake. That is the whole difference between a lossless
/// parser and a recogniser.
///
/// A stop is no error of the text and is given back. To go on behind it would read the abandoned nest
/// once more at the level of the document, and report each closer of it.
pub(crate) fn document<'inp, C: GraphqlLosslessContext<'inp>>(
  inp: &mut GraphqlLosslessInput<'inp, C>,
) -> PResult<'inp, (), C> {
  node(inp, K::Document, |inp| {
    if peek_kind(inp)?.is_none() {
      return recover::report_unexpected(inp, DEFINITION_HEADS);
    }
    // This peek is also what crosses the trailing trivia — see the module docs.
    while peek_kind(inp)?.is_some() {
      match definition(inp) {
        Ok(()) => {}
        Err(Failure::Error(_)) => recover::resync_to_definition(inp)?,
        Err(stop) => return Err(stop),
      }
    }
    Ok(())
  })
}

/// `TypeSystemDefinitionOrExtension+` — the SDL-only root.
///
/// [`document`]'s loop over the SDL-only dispatcher.
///
/// Not reachable from [`parse_document`](super::parse_document), which parses the mixed form.
/// [`parse_type_system_document`](super::parse_type_system_document) is its shipped entry
/// point — the one a schema-only consumer calls so that an executable definition is rejected
/// by the parser, at the parser's own position, rather than by hand afterwards.
pub(crate) fn type_system_document<'inp, C: GraphqlLosslessContext<'inp>>(
  inp: &mut GraphqlLosslessInput<'inp, C>,
) -> PResult<'inp, (), C> {
  node(inp, K::TypeSystemDocument, |inp| {
    if peek_kind(inp)?.is_none() {
      return recover::report_unexpected(inp, TYPE_SYSTEM_DEFINITION_HEADS);
    }
    while peek_kind(inp)?.is_some() {
      match type_system_definition_or_extension(inp) {
        Ok(()) => {}
        Err(Failure::Error(_)) => recover::resync_to_definition(inp)?,
        Err(stop) => return Err(stop),
      }
    }
    Ok(())
  })
}
