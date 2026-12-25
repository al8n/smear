//! The eight type-system extensions, and the `extend` dispatcher over them.
//!
//! The conventions are `value.rs`'s and are not repeated here.
//!
//! # Every extension is a retro-wrap, and the reason is the `extend`, not a description
//!
//! An extension's node kind is decided by the keyword **after** `extend`, so the `extend` is
//! committed before the kind is known and the node is opened at a mark minted in front of it.
//! Definitions retro-wrap for a description; these retro-wrap for a shape keyword, and the
//! mechanism is the same three events either way.
//!
//! **An extension is never described.** Divergence 22: `entry_after_description` commits to a
//! *definition* and never reaches an extension (`graphqlx/syntactic/document.rs:210-221`), so
//! `"doc" extend type T` is a grammar error rather than a described extension. The check is the
//! document's and is written there, because that is the only place the two are adjacent.
//!
//! # Every extension needs at least one component, and each one says so differently
//!
//! `syntactic/`'s seven tails each end in a `(None, None, …) => Err` arm naming its own
//! expectation, and a directive extension goes further: its directives are **mandatory**, not
//! merely one of several alternatives. A scalar extension's are one of two, beside an `implements`
//! clause. A bare `extend type T` re-prints as perfectly valid text, so the verdict is the only
//! witness — which is why the emptiness check is written out at every site rather than left to the
//! components' own optionality.
//!
//! # Divergences 16 and 17 have their extension twins here
//!
//! `constrained_extension_fields` (`extension.rs:88`) and `constrained_extension_input_fields`
//! (`extension.rs:342`) are the two sites the design omitted from divergence 16's list, and
//! `extension.rs:215-217` is divergence 17's twin. All three are the same rules the definitions
//! carry, reached through the same two helpers, so a rule fixed at one site is fixed at both.

use smear_lexer::graphqlx::lossless::LosslessTokenKind as Kind;

use crate::graphqlx::kinds::SyntaxKind as K;

// `coverage` opens the nodes, and counts them for the gate that wants each kind reached.
use super::coverage::node_at;

use super::{
  GraphqlxLosslessContext, GraphqlxLosslessInput, Keyword,
  definition::{
    constrained_fields, constrained_union_members, enum_values_definition, optional_implements,
    root_operation_types_definition,
  },
  directive::header_directives,
  generic::extension_name,
  recover,
  recover::{
    BareHeader, BodyHeader, EXTENSION_TAIL_HEADS, FieldsHeader, TYPE_EXTENSION_HEADS, UnionHeader,
  },
  trivia::{expect, peek_keyword, peek_kind},
  value::Constness,
};

use crate::lossless::{
  lossless_drivers,
  tk::{PResult, cst::EventMark},
};

/// `extend scalar ExtensionName ImplementInterfaces? Directives[Const]?`, at least one of them
/// present.
///
/// **Precondition: `mark` was minted before the `extend`, which is already committed, and the
/// head is an `Identifier` spelled `scalar`.** [`type_system_extension`] establishes both.
pub(crate) fn scalar_type_extension<'inp, C: GraphqlxLosslessContext<'inp>>(
  inp: &mut GraphqlxLosslessInput<'inp, C>,
  mark: EventMark,
  konst: Constness,
) -> PResult<'inp, (), C> {
  node_at(inp, mark, K::ScalarTypeExtension, |inp| {
    expect(inp, Kind::Identifier)?;
    extension_name(inp)?;
    let implements = peek_keyword(inp)? == Some(Keyword::Implements);
    optional_implements(inp, konst)?;
    let has_directives = peek_kind(inp)? == Some(Kind::At);
    header_directives(inp, konst, BareHeader)?;
    if implements || has_directives {
      return Ok(());
    }
    recover::report_unexpected(inp, EXTENSION_TAIL_HEADS)
  })
}

/// `extend directive @ ExtensionName Directives[Const]`
///
/// **Precondition: `mark` was minted before the `extend`, which is already committed, and the
/// head is an `Identifier` spelled `directive`.** [`type_system_extension`] establishes both.
///
/// The one extension whose single tail, its directives, is **required**, behind the `@` a
/// directive's name is written after. The `@` is required too, as in a directive definition.
pub(crate) fn directive_extension<'inp, C: GraphqlxLosslessContext<'inp>>(
  inp: &mut GraphqlxLosslessInput<'inp, C>,
  mark: EventMark,
  konst: Constness,
) -> PResult<'inp, (), C> {
  node_at(inp, mark, K::DirectiveExtension, |inp| {
    expect(inp, Kind::Identifier)?;
    expect(inp, Kind::At)?;
    extension_name(inp)?;
    if peek_kind(inp)? != Some(Kind::At) {
      return recover::report_unexpected(inp, EXTENSION_TAIL_HEADS);
    }
    header_directives(inp, konst, BareHeader)
  })
}

/// `extend type ExtensionName ImplementInterfaces? Directives[Const]? WhereClause?
/// FieldsDefinition?`, at least one of them present.
pub(crate) fn object_type_extension<'inp, C: GraphqlxLosslessContext<'inp>>(
  inp: &mut GraphqlxLosslessInput<'inp, C>,
  mark: EventMark,
  konst: Constness,
) -> PResult<'inp, (), C> {
  node_at(inp, mark, K::ObjectTypeExtension, |inp| {
    expect(inp, Kind::Identifier)?;
    extension_name(inp)?;
    object_extension_body(inp, false, konst)
  })
}

/// The `interface` form of [`object_type_extension`]'s shape, sharing its body.
pub(crate) fn interface_type_extension<'inp, C: GraphqlxLosslessContext<'inp>>(
  inp: &mut GraphqlxLosslessInput<'inp, C>,
  mark: EventMark,
  konst: Constness,
) -> PResult<'inp, (), C> {
  node_at(inp, mark, K::InterfaceTypeExtension, |inp| {
    expect(inp, Kind::Identifier)?;
    extension_name(inp)?;
    object_extension_body(inp, false, konst)
  })
}

/// `extend input ExtensionName ImplementInterfaces? Directives[Const]? WhereClause?
/// InputFieldsDefinition?`
///
/// [`object_type_extension`]'s body with the input-object block.
pub(crate) fn input_object_type_extension<'inp, C: GraphqlxLosslessContext<'inp>>(
  inp: &mut GraphqlxLosslessInput<'inp, C>,
  mark: EventMark,
  konst: Constness,
) -> PResult<'inp, (), C> {
  node_at(inp, mark, K::InputObjectTypeExtension, |inp| {
    expect(inp, Kind::Identifier)?;
    extension_name(inp)?;
    object_extension_body(inp, true, konst)
  })
}

/// The tail an object, interface and input-object extension share. Opens no node of its own.
///
/// `input_object` selects the block, exactly as
/// [`constrained_fields`](super::definition::constrained_fields) does — that helper is the
/// definitions' and is reached here rather than copied, which is what makes divergence 16 hold
/// at all five of its sites by construction instead of by five separate edits.
///
/// The emptiness check is `has_any`, computed from the three peeks rather than from the parse:
/// each component may legitimately be absent and only their *conjunction* is an error, which is
/// the same cross-component shape as the `where` rule and is invisible to the text.
pub(crate) fn object_extension_body<'inp, C: GraphqlxLosslessContext<'inp>>(
  inp: &mut GraphqlxLosslessInput<'inp, C>,
  input_object: bool,
  konst: Constness,
) -> PResult<'inp, (), C> {
  let implements = peek_keyword(inp)? == Some(Keyword::Implements);
  optional_implements(inp, konst)?;
  let has_directives = peek_kind(inp)? == Some(Kind::At);
  header_directives(inp, konst, FieldsHeader)?;
  let constrained = peek_keyword(inp)? == Some(Keyword::Where);
  let has_block = constrained || peek_kind(inp)? == Some(Kind::LBrace);
  constrained_fields(inp, input_object, konst)?;
  if implements || has_directives || has_block {
    return Ok(());
  }
  recover::report_unexpected(inp, EXTENSION_TAIL_HEADS)
}

/// `extend union ExtensionName ImplementInterfaces? Directives[Const]? UnionMemberTypes?
/// WhereClause?`
///
/// Divergence 17's extension twin, reached through the same helper the definition uses.
pub(crate) fn union_type_extension<'inp, C: GraphqlxLosslessContext<'inp>>(
  inp: &mut GraphqlxLosslessInput<'inp, C>,
  mark: EventMark,
  konst: Constness,
) -> PResult<'inp, (), C> {
  node_at(inp, mark, K::UnionTypeExtension, |inp| {
    expect(inp, Kind::Identifier)?;
    extension_name(inp)?;
    let implements = peek_keyword(inp)? == Some(Keyword::Implements);
    optional_implements(inp, konst)?;
    let has_directives = peek_kind(inp)? == Some(Kind::At);
    header_directives(inp, konst, UnionHeader)?;
    let has_members = peek_kind(inp)? == Some(Kind::Equal);
    // A `where` with no members before it is refused at the `where` by the tail, which reads
    // the clause on: the tail is not empty, and the report below would be a second one.
    let has_where = peek_keyword(inp)? == Some(Keyword::Where);
    constrained_union_members(inp, konst)?;
    if implements || has_directives || has_members || has_where {
      return Ok(());
    }
    recover::report_unexpected(inp, EXTENSION_TAIL_HEADS)
  })
}

/// `extend enum ExtensionName ImplementInterfaces? Directives[Const]? EnumValuesDefinition?`
///
/// No `where` clause, exactly as the enum *definition* has none.
pub(crate) fn enum_type_extension<'inp, C: GraphqlxLosslessContext<'inp>>(
  inp: &mut GraphqlxLosslessInput<'inp, C>,
  mark: EventMark,
  konst: Constness,
) -> PResult<'inp, (), C> {
  node_at(inp, mark, K::EnumTypeExtension, |inp| {
    expect(inp, Kind::Identifier)?;
    extension_name(inp)?;
    let implements = peek_keyword(inp)? == Some(Keyword::Implements);
    optional_implements(inp, konst)?;
    let has_directives = peek_kind(inp)? == Some(Kind::At);
    header_directives(inp, konst, BodyHeader)?;
    let has_values = peek_kind(inp)? == Some(Kind::LBrace);
    if has_values {
      enum_values_definition(inp, konst)?;
    }
    if implements || has_directives || has_values {
      return Ok(());
    }
    recover::report_unexpected(inp, EXTENSION_TAIL_HEADS)
  })
}

/// `extend schema Directives[Const]? RootOperationTypesDefinition?`
///
/// The one extension with **no name at all**, and the block is optional here where the schema
/// *definition* requires it.
pub(crate) fn schema_extension<'inp, C: GraphqlxLosslessContext<'inp>>(
  inp: &mut GraphqlxLosslessInput<'inp, C>,
  mark: EventMark,
  konst: Constness,
) -> PResult<'inp, (), C> {
  node_at(inp, mark, K::SchemaExtension, |inp| {
    expect(inp, Kind::Identifier)?;
    let has_directives = peek_kind(inp)? == Some(Kind::At);
    header_directives(inp, konst, BodyHeader)?;
    let has_block = peek_kind(inp)? == Some(Kind::LBrace);
    if has_block {
      root_operation_types_definition(inp, konst)?;
    }
    if has_directives || has_block {
      return Ok(());
    }
    recover::report_unexpected(inp, EXTENSION_TAIL_HEADS)
  })
}

/// Dispatch on the shape keyword after `extend`, spending `mark` on the node it chooses. Opens
/// **no** node of its own.
///
/// **Precondition: `mark` was minted before the `extend`, which is already committed.** Both the
/// driver and the document dispatchers establish that; the keyword is what decides the kind, so
/// the `extend` cannot be inside a node opened before it is read. `konst` is the grammar the
/// extension's directives and members read, as `definition.rs`'s `type_system_definition_at`
/// hands it down.
pub(crate) fn type_system_extension<'inp, C: GraphqlxLosslessContext<'inp>>(
  inp: &mut GraphqlxLosslessInput<'inp, C>,
  mark: EventMark,
  konst: Constness,
) -> PResult<'inp, (), C> {
  match peek_keyword(inp)? {
    Some(Keyword::Scalar) => scalar_type_extension(inp, mark, konst),
    Some(Keyword::Type) => object_type_extension(inp, mark, konst),
    Some(Keyword::Interface) => interface_type_extension(inp, mark, konst),
    Some(Keyword::Union) => union_type_extension(inp, mark, konst),
    Some(Keyword::Enum) => enum_type_extension(inp, mark, konst),
    Some(Keyword::Input) => input_object_type_extension(inp, mark, konst),
    Some(Keyword::Schema) => schema_extension(inp, mark, konst),
    Some(Keyword::Directive) => directive_extension(inp, mark, konst),
    // A name that is none of the eight, or no name at all. Reported and skipped, except a `}`
    // while a brace is open: that closes a block this extension stands in — a module's body,
    // or a brace junk opened before it — so it is reported and left to the loop around the
    // extension, and a module ends where it was written. Every other head is skipped, as a
    // root's own dispatcher skips it: with no brace open no block is around the extension, and
    // a `)`, `]` or `>` closes none an extension stands in, so leaving it would only have the
    // loop report it a second time. No loop's progress rests on this arm, the `extend` being
    // consumed already. The mark is left unspent and materializes into nothing.
    _ => match peek_kind(inp)? {
      Some(Kind::RBrace) if inp.state().brace_depth() > 0 => {
        recover::report_unexpected(inp, TYPE_EXTENSION_HEADS)
      }
      _ => recover::unexpected(inp, TYPE_EXTENSION_HEADS),
    },
  }
}

/// `extend TypeSystemExtension` — the whole shape, from its own keyword.
///
/// The mark is minted here, so a caller that has already read the `extend` uses
/// [`type_system_extension`] instead. Only the drivers and a direct consumer reach this door;
/// `document.rs`'s dispatchers mint their own mark before the `extend`, because the same mark
/// has to be able to cover a description on the *other* branch.
// "Only the drivers and a direct consumer" is one caller, the drivers being `pub(crate)`'s only
// reach — so the gate takes it. See `lossless_drivers!`.
#[cfg_attr(not(feature = "test-support"), allow(dead_code))]
pub(crate) fn extension<'inp, C: GraphqlxLosslessContext<'inp>>(
  inp: &mut GraphqlxLosslessInput<'inp, C>,
  konst: Constness,
) -> PResult<'inp, (), C> {
  peek_kind(inp)?;
  let mark = inp.cst_mark();
  expect(inp, Kind::Identifier)?;
  type_system_extension(inp, mark, konst)
}

lossless_drivers! {
  dialect = graphqlx::lossless;

  /// Drivers that run one extension over a `&str` and hand back the tree it built, for
  /// `tests/lossless_x_document.rs`.
  mod test_support;

  /// `super::extension` over `src` — the entry every extension position uses, and the only door
  /// to the seven `*_type_extension` productions and `directive_extension`.
  fn parse_type_system_extension => extension [Constness::SCHEMA];

  /// `super::extension` over `src` again, under the name divergence 17's test reads.
  fn parse_union_type_extension => extension [Constness::SCHEMA];
}
