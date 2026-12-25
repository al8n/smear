//! SDL definition productions: the twenty-two node kinds a type-system definition is built
//! from, from `Description` down to `SchemaDefinition`.
//!
//! The conventions are `value.rs`'s and are not repeated here.
//!
//! # Every definition here is a retro-wrap, because of the description
//!
//! `Description? TypeSystemDefinition` cannot be dispatched on its head: a leading string says
//! only that *some* definition follows, and the keyword that decides which one is the token
//! after it. The atom set has no two-token peek and deliberately never will — a peek that
//! crossed trivia without committing it would hand the tree's ordering to a second buffering
//! layer beside the sink's own mark/rollback discipline.
//!
//! So the dispatcher does what `node_at_if` exists for: it mints a mark, commits
//! the description, reads the keyword, and hands the mark to the production it chose, which spends
//! it on its own node. The `Description` lands **inside** the definition it describes rather
//! than beside it, and each production takes exactly one extra argument to say so. Pinned by
//! `a_description_lives_inside_the_definition_it_describes`, which asserts the definition
//! node's *text* — a mark minted one token late leaves the kind vector all but unchanged.
//!
//! `apollo-parser` reaches the same tree by a different road: it peeks two tokens
//! (`peek_data_n(2)`) and then opens the node before the description. Two-token lookahead is
//! cheap there because ignored tokens are buffered rather than committed; here it is not
//! available, and the retro-wrap is the idiom that replaces it.
//!
//! # Emptiness is decided per production, against `syntactic/`
//!
//! Every `+` shape in this file — `ArgumentsDefinition`, `FieldsDefinition`,
//! `InputFieldsDefinition`, `EnumValuesDefinition`, `RootOperationTypeDefinitions`,
//! `ImplementsInterfaces`, `UnionMemberTypes`, `DirectiveLocations` — is **reported** when it is
//! empty, because `syntactic/` marks each one "nonempty" and enforces it with `.at_least(1)`,
//! and gate 1 compares the two suites' verdicts input by input. That is the opposite of Task 6's
//! `Arguments`, where `syntactic/` documents the lenient `()` as accepted. There is no house
//! rule to reach for; each production is decided against its sibling.
//!
//! # Divergences from `apollo-parser`, decided rather than inherited
//!
//! `apollo-parser`'s `grammar/{description,field,input,object,interface,union,enum_,scalar,
//! schema,directive}.rs` are the closest comparable implementations and agree on the shape of
//! every production here. They differ in four places:
//!
//! - **`Description` wraps the string token directly**, where apollo nests a `STRING_VALUE`
//!   inside its `DESCRIPTION`. A description *is* a string — `syntactic/`'s `description`
//!   returns a `StringValue` and nothing else — so the extra node would be a wrapper whose
//!   only content is the token the outer node already covers.
//! - **A location that names no directive location is reported and still consumed.** apollo
//!   reports and pops it too; the load-bearing reason here is that `syntactic/`'s `location`
//!   admits only the twenty spellings, and gate 1 compares verdicts. Consuming it keeps the
//!   token in the `DirectiveLocations` node a diagnostic wants to point at.
//! - **`true`, `false` and `null` are reported as enum values**, matching `syntactic/`'s
//!   `take_enum_value`; the `EnumValue` node is still built, for the same reason.
//! - **Junk inside a delimited block is attributed to an `Error` node**, and a garbage *run* is
//!   skipped as one nesting-aware region — the same two divergences `value.rs` records for a
//!   list value, for the same reasons.

use smear_lexer::graphql::{ContextualKeyword, lossless::LosslessTokenKind as Kind};

use crate::graphql::kinds::SyntaxKind as K;

// `coverage` opens the nodes, and counts them for the gate that wants each kind reached.
use super::coverage::{node, node_at};

use super::{
  GraphqlLosslessContext, GraphqlLosslessInput,
  directive::{directives, header_directives},
  recover,
  recover::{
    BareHeader, BodyHeader, DESCRIBED_MEMBER_HEADS, DirectiveHeader, Header, Items, NAME_HEADS,
    OPERATION_TYPE_HEADS, PARENS_CLOSER_HEADS, ROOT_OPERATION_TYPES_HEADS,
    TYPE_SYSTEM_DEFINITION_HEADS, UnionHeader, closes_enclosing_block, opener_span,
  },
  trivia::{eat_if, expect, peek_keyword, peek_kind},
  ty::{named_type, type_ref},
  value::{Constness, default_value, enum_value},
};

crate::lossless::description_head_predicate!(smear_lexer::graphql::lossless::LosslessTokenKind);
crate::lossless::directive_location_predicate!(smear_lexer::graphql::ContextualKeyword);

use crate::lossless::tk::{PResult, cst::EventMark};

/// `StringValue` — a definition's leading documentation string.
///
/// **Precondition: the head is an inline or block string.** Every caller decides that on a
/// peek, because the decision is also what tells a described definition from an undescribed
/// one.
pub(crate) fn description<'inp, C: GraphqlLosslessContext<'inp>>(
  inp: &mut GraphqlLosslessInput<'inp, C>,
) -> PResult<'inp, (), C> {
  node(inp, K::Description, |inp| {
    if eat_if(inp, Kind::InlineString)? {
      return Ok(());
    }
    expect(inp, Kind::BlockString)
  })
}

/// `Description? Name : Type DefaultValue? Directives?`
///
/// The one member shape shared by an argument definition and an input object's field.
pub(crate) fn input_value_definition<'inp, C: GraphqlLosslessContext<'inp>>(
  inp: &mut GraphqlLosslessInput<'inp, C>,
) -> PResult<'inp, (), C> {
  node(inp, K::InputValueDefinition, |inp| {
    if starts_description(peek_kind(inp)?) {
      description(inp)?;
    }
    expect(inp, Kind::Identifier)?;
    expect(inp, Kind::Colon)?;
    type_ref(inp)?;
    // Dispatched on a peek rather than attempted, so the `=` is consumed *inside* the
    // `DefaultValue` node and an absent default opens nothing.
    if peek_kind(inp)? == Some(Kind::Equal) {
      default_value(inp)?;
    }
    directives(inp, Constness::Const)
  })
}

/// `( InputValueDefinition+ )`
///
/// `arguments`' loop with a different member and the opposite emptiness ruling: `syntactic/`
/// accepts the lenient `()` for `Arguments` and rejects it here. It leaves a `}` of a block
/// around it as `arguments` does.
pub(crate) fn arguments_definition<'inp, C: GraphqlLosslessContext<'inp>>(
  inp: &mut GraphqlLosslessInput<'inp, C>,
) -> PResult<'inp, (), C> {
  inp.descend(|inp| {
    node(inp, K::ArgumentsDefinition, |inp| {
      expect(inp, Kind::LParen)?;
      let open = opener_span(inp.span().end());
      let open_at: usize = inp.state().brace_depth();
      // The report consumes nothing, so the `)` is still the loop's to eat; checked here
      // rather than after the loop, where the diagnostic would point past the closer it is
      // about.
      if peek_kind(inp)? == Some(Kind::RParen) {
        recover::report_unexpected(inp, DESCRIBED_MEMBER_HEADS)?;
      }
      loop {
        if eat_if(inp, Kind::RParen)? {
          return Ok(());
        }
        match peek_kind(inp)? {
          None => return recover::unclosed_parens(inp, open),
          Some(Kind::RBrace) if closes_enclosing_block(open_at, inp.state().brace_depth()) => {
            return recover::report_unexpected(inp, PARENS_CLOSER_HEADS);
          }
          Some(Kind::Identifier | Kind::InlineString | Kind::BlockString) => {
            input_value_definition(inp)?
          }
          // The head is checked here rather than left to the member's own `expect`, because
          // that `expect` would return `Err` and abort the whole list — the ruling
          // `arguments` and `object_value` both record.
          Some(_) => recover::unexpected(inp, DESCRIBED_MEMBER_HEADS)?,
        }
      }
    })
  })
}

/// [`arguments_definition`] on `owner`'s header, a directive definition's own list, which ends
/// unclosed in front of what `owner` reads next and in front of the start of a definition:
/// `directive.rs`'s `header_arguments`, with an input value for the member.
///
/// A description's string is that member's head as well as a name, so its question stands in
/// front of the member as the name's does, decided through the peek window by
/// [`recover::description_ends_header`]: the description of a definition that starts behind it
/// ends the list. Every other arm is [`arguments_definition`]'s own, in its order.
pub(crate) fn header_arguments_definition<'inp, C: GraphqlLosslessContext<'inp>>(
  inp: &mut GraphqlLosslessInput<'inp, C>,
  owner: impl Header,
) -> PResult<'inp, (), C> {
  inp.descend(|inp| {
    node(inp, K::ArgumentsDefinition, |inp| {
      expect(inp, Kind::LParen)?;
      let open = opener_span(inp.span().end());
      let open_at: usize = inp.state().brace_depth();
      // The report consumes nothing, so the `)` is still the loop's to eat.
      if peek_kind(inp)? == Some(Kind::RParen) {
        recover::report_unexpected(inp, DESCRIBED_MEMBER_HEADS)?;
      }
      loop {
        if eat_if(inp, Kind::RParen)? {
          return Ok(());
        }
        match peek_kind(inp)? {
          None => return recover::unclosed_parens(inp, open),
          Some(Kind::RBrace) if closes_enclosing_block(open_at, inp.state().brace_depth()) => {
            return recover::report_unexpected(inp, PARENS_CLOSER_HEADS);
          }
          Some(head @ (Kind::Identifier | Kind::InlineString | Kind::BlockString)) => {
            let mut ends = false;
            if head == Kind::Identifier {
              recover::name_ends_header(inp, open_at, owner, &mut ends)?;
            } else {
              recover::description_ends_header(inp, open_at, &mut ends)?;
            }
            if ends {
              return Ok(());
            }
            input_value_definition(inp)?
          }
          Some(head @ (Kind::LBrace | Kind::At | Kind::Equal))
            if recover::asks(owner, head) && inp.state().brace_depth() == open_at =>
          {
            let mut ends = false;
            recover::unexpected_or_ends(inp, DESCRIBED_MEMBER_HEADS, open_at, owner, &mut ends)?;
            if ends {
              return Ok(());
            }
          }
          Some(_) => recover::unexpected(inp, DESCRIBED_MEMBER_HEADS)?,
        }
      }
    })
  })
}

/// `Description? Name ArgumentsDefinition? : Type Directives?`
pub(crate) fn field_definition<'inp, C: GraphqlLosslessContext<'inp>>(
  inp: &mut GraphqlLosslessInput<'inp, C>,
) -> PResult<'inp, (), C> {
  node(inp, K::FieldDefinition, |inp| {
    if starts_description(peek_kind(inp)?) {
      description(inp)?;
    }
    expect(inp, Kind::Identifier)?;
    if peek_kind(inp)? == Some(Kind::LParen) {
      arguments_definition(inp)?;
    }
    expect(inp, Kind::Colon)?;
    type_ref(inp)?;
    directives(inp, Constness::Const)
  })
}

/// `{ FieldDefinition+ }`
pub(crate) fn fields_definition<'inp, C: GraphqlLosslessContext<'inp>>(
  inp: &mut GraphqlLosslessInput<'inp, C>,
) -> PResult<'inp, (), C> {
  inp.descend(|inp| {
    node(inp, K::FieldsDefinition, |inp| {
      expect(inp, Kind::LBrace)?;
      let open = opener_span(inp.span().end());
      if peek_kind(inp)? == Some(Kind::RBrace) {
        recover::report_unexpected(inp, DESCRIBED_MEMBER_HEADS)?;
      }
      loop {
        if eat_if(inp, Kind::RBrace)? {
          return Ok(());
        }
        match peek_kind(inp)? {
          None => return recover::unclosed_object(inp, open),
          Some(Kind::Identifier | Kind::InlineString | Kind::BlockString) => field_definition(inp)?,
          Some(_) => recover::unexpected(inp, DESCRIBED_MEMBER_HEADS)?,
        }
      }
    })
  })
}

/// `{ InputValueDefinition+ }`
///
/// [`fields_definition`]'s loop with the input-object member. A separate node kind rather
/// than a shared one, because the two blocks admit different members and a typed accessor
/// that had to distinguish them at run time would be paying for a difference the grammar
/// already makes.
pub(crate) fn input_fields_definition<'inp, C: GraphqlLosslessContext<'inp>>(
  inp: &mut GraphqlLosslessInput<'inp, C>,
) -> PResult<'inp, (), C> {
  inp.descend(|inp| {
    node(inp, K::InputFieldsDefinition, |inp| {
      expect(inp, Kind::LBrace)?;
      let open = opener_span(inp.span().end());
      if peek_kind(inp)? == Some(Kind::RBrace) {
        recover::report_unexpected(inp, DESCRIBED_MEMBER_HEADS)?;
      }
      loop {
        if eat_if(inp, Kind::RBrace)? {
          return Ok(());
        }
        match peek_kind(inp)? {
          None => return recover::unclosed_object(inp, open),
          Some(Kind::Identifier | Kind::InlineString | Kind::BlockString) => {
            input_value_definition(inp)?
          }
          Some(_) => recover::unexpected(inp, DESCRIBED_MEMBER_HEADS)?,
        }
      }
    })
  })
}

/// `implements &? NamedType (& NamedType)*`
///
/// **Precondition: the head is an `Identifier` spelled `implements`.** Its callers decide
/// that on the spelling, exactly as `value`'s dispatcher decides `true`/`false`/`null`.
///
/// An undelimited repetition, so Task 6's law applies: the loop's terminating `&` peek must
/// cross the trailing trivia to learn no further interface follows, and it crosses it while
/// the node is open. Pinned by `an_undelimited_clause_ends_with_its_trailing_trivia_inside_it`.
pub(crate) fn implements_interfaces<'inp, C: GraphqlLosslessContext<'inp>>(
  inp: &mut GraphqlLosslessInput<'inp, C>,
) -> PResult<'inp, (), C> {
  node(inp, K::ImplementsInterfaces, |inp| {
    expect(inp, Kind::Identifier)?;
    // A leading `&` is accepted — `syntactic/`'s `implements_after_keyword` takes an
    // optional one, and so does the spec's `ImplementsInterfaces`.
    eat_if(inp, Kind::Ampersand)?;
    if peek_kind(inp)? != Some(Kind::Identifier) {
      // `implements` with nothing after it. Reported, and nothing is consumed: whatever is
      // here belongs to the next component, not to this one.
      return recover::report_unexpected(inp, NAME_HEADS);
    }
    named_type(inp)?;
    // Each turn consumes an `&` before it can loop again, which is this loop's whole
    // termination argument.
    while eat_if(inp, Kind::Ampersand)? {
      if peek_kind(inp)? != Some(Kind::Identifier) {
        return recover::report_unexpected(inp, NAME_HEADS);
      }
      named_type(inp)?;
    }
    Ok(())
  })
}

/// `= |? NamedType (| NamedType)*`
///
/// **Precondition: the head is `=`.** [`implements_interfaces`]'s shape with a different
/// opener and separator, and the same trailing-trivia law.
pub(crate) fn union_member_types<'inp, C: GraphqlLosslessContext<'inp>>(
  inp: &mut GraphqlLosslessInput<'inp, C>,
) -> PResult<'inp, (), C> {
  node(inp, K::UnionMemberTypes, |inp| {
    expect(inp, Kind::Equal)?;
    eat_if(inp, Kind::Pipe)?;
    if peek_kind(inp)? != Some(Kind::Identifier) {
      return recover::report_unexpected(inp, NAME_HEADS);
    }
    named_type(inp)?;
    while eat_if(inp, Kind::Pipe)? {
      if peek_kind(inp)? != Some(Kind::Identifier) {
        return recover::report_unexpected(inp, NAME_HEADS);
      }
      named_type(inp)?;
    }
    Ok(())
  })
}

/// At a name where a directive definition reads a location: its report, made at once where its
/// spelling is no location's and so in front of anything read ahead, and whether the locations
/// end in front of it, which [`recover::location_ends`] decides of such a name by the location
/// rule, `items` saying what the root around the definition reads. Nothing is consumed.
///
/// **Precondition: the head is an `Identifier`.** A location is spelled in upper case and every
/// keyword a root restarts at in lower, so a valid location costs one test of its spelling.
pub(crate) fn location_name<'inp, C: GraphqlLosslessContext<'inp>>(
  inp: &mut GraphqlLosslessInput<'inp, C>,
  items: impl Items,
  ends: &mut bool,
) -> PResult<'inp, (), C> {
  let keyword = peek_keyword(inp)?;
  if keyword.is_some_and(is_directive_location) {
    return Ok(());
  }
  recover::report_unexpected(inp, NAME_HEADS)?;
  recover::location_ends(inp, keyword, items, ends)
}

/// One `DirectiveLocation` — **no node**, the kind space having no image for one.
///
/// A location is a bare `Name` token inside the enclosing `DirectiveLocations`, which is the
/// same ruling `type_condition` records for its `on NamedType`: a node kind that does not
/// exist is not invented, and the token survives for a formatter either way.
///
/// **Precondition: the head is a name [`location_name`] has asked, at which the locations do not
/// end.** The spelling is checked there.
pub(crate) fn directive_location<'inp, C: GraphqlLosslessContext<'inp>>(
  inp: &mut GraphqlLosslessInput<'inp, C>,
) -> PResult<'inp, (), C> {
  // Consumed either way. The name that is there is still what the author meant by a
  // location, and eating the diagnostic's own subject would leave nothing to point at.
  expect(inp, Kind::Identifier)
}

/// `|? DirectiveLocation (| DirectiveLocation)*`
///
/// **Precondition: the head is `|`, or a name [`location_name`] has asked, at which the
/// locations do not end.** [`directive_definition`] decides that, so this production never opens
/// a zero-width node — the shape `directive_locations` would otherwise build for `directive @d
/// on` with nothing after it.
///
/// A leading `|` is accepted: `syntactic/`'s `directive_locations` calls `allow_leading()`.
///
/// Behind a `|` each name is asked the same, and where the locations end in front of one, the
/// node ends holding the `|` it read. `items` is [`location_name`]'s.
pub(crate) fn directive_locations<'inp, C: GraphqlLosslessContext<'inp>>(
  inp: &mut GraphqlLosslessInput<'inp, C>,
  items: impl Items,
) -> PResult<'inp, (), C> {
  node(inp, K::DirectiveLocations, |inp| {
    if eat_if(inp, Kind::Pipe)? {
      if peek_kind(inp)? != Some(Kind::Identifier) {
        return recover::report_unexpected(inp, NAME_HEADS);
      }
      let mut ends = false;
      location_name(inp, items, &mut ends)?;
      if ends {
        return Ok(());
      }
    }
    directive_location(inp)?;
    while eat_if(inp, Kind::Pipe)? {
      if peek_kind(inp)? != Some(Kind::Identifier) {
        return recover::report_unexpected(inp, NAME_HEADS);
      }
      let mut ends = false;
      location_name(inp, items, &mut ends)?;
      if ends {
        return Ok(());
      }
      directive_location(inp)?;
    }
    Ok(())
  })
}

/// `Description? EnumValue Directives?`
pub(crate) fn enum_value_definition<'inp, C: GraphqlLosslessContext<'inp>>(
  inp: &mut GraphqlLosslessInput<'inp, C>,
) -> PResult<'inp, (), C> {
  node(inp, K::EnumValueDefinition, |inp| {
    if starts_description(peek_kind(inp)?) {
      description(inp)?;
    }
    // `syntactic/`'s `take_enum_value` refuses the three reserved spellings, and gate 1
    // compares verdicts. The node is still built from them: constness and reservedness are
    // both validation rules over the tree in this suite, and a rejected token that never
    // reached a node is a token no diagnostic can point at.
    if matches!(
      peek_keyword(inp)?,
      Some(ContextualKeyword::True | ContextualKeyword::False | ContextualKeyword::Null)
    ) {
      recover::report_unexpected(inp, NAME_HEADS)?;
    }
    // The same `EnumValue` node a value position builds: an enum value is an enum value
    // wherever it appears, and a typed accessor matching two node kinds for it would be
    // paying for a distinction the grammar does not make.
    enum_value(inp)?;
    directives(inp, Constness::Const)
  })
}

/// `{ EnumValueDefinition+ }`
pub(crate) fn enum_values_definition<'inp, C: GraphqlLosslessContext<'inp>>(
  inp: &mut GraphqlLosslessInput<'inp, C>,
) -> PResult<'inp, (), C> {
  inp.descend(|inp| {
    node(inp, K::EnumValuesDefinition, |inp| {
      expect(inp, Kind::LBrace)?;
      let open = opener_span(inp.span().end());
      if peek_kind(inp)? == Some(Kind::RBrace) {
        recover::report_unexpected(inp, DESCRIBED_MEMBER_HEADS)?;
      }
      loop {
        if eat_if(inp, Kind::RBrace)? {
          return Ok(());
        }
        match peek_kind(inp)? {
          None => return recover::unclosed_object(inp, open),
          Some(Kind::Identifier | Kind::InlineString | Kind::BlockString) => {
            enum_value_definition(inp)?
          }
          Some(_) => recover::unexpected(inp, DESCRIBED_MEMBER_HEADS)?,
        }
      }
    })
  })
}

/// `query` | `mutation` | `subscription`
///
/// **Precondition: the head is an `Identifier` spelled as one of the three.** Both callers
/// decide that on the spelling.
///
/// **This is the production Task 7 deferred.** `operation_definition` consumed its keyword as
/// a bare `Name` because `OperationType` is this task's kind; both positions are unified here,
/// so a formatter or a typed accessor finds the same node whether the keyword introduces an
/// operation or names a root operation type. `apollo-parser` has always wrapped it.
pub(crate) fn operation_type<'inp, C: GraphqlLosslessContext<'inp>>(
  inp: &mut GraphqlLosslessInput<'inp, C>,
) -> PResult<'inp, (), C> {
  node(inp, K::OperationType, |inp| expect(inp, Kind::Identifier))
}

/// `OperationType : NamedType`
///
/// **Precondition: the head is an `Identifier`.** [`root_operation_type_definitions`] decides
/// that; the *spelling* is checked here, because a name that is not an operation type is far
/// more likely to be a misspelling than junk — the same reading `type_condition` gives a
/// missing `on`.
pub(crate) fn root_operation_type_definition<'inp, C: GraphqlLosslessContext<'inp>>(
  inp: &mut GraphqlLosslessInput<'inp, C>,
) -> PResult<'inp, (), C> {
  node(inp, K::RootOperationTypeDefinition, |inp| {
    if !matches!(
      peek_keyword(inp)?,
      Some(
        ContextualKeyword::Query | ContextualKeyword::Mutation | ContextualKeyword::Subscription
      )
    ) {
      recover::report_unexpected(inp, OPERATION_TYPE_HEADS)?;
    }
    operation_type(inp)?;
    expect(inp, Kind::Colon)?;
    named_type(inp)
  })
}

/// `{ RootOperationTypeDefinition+ }`
pub(crate) fn root_operation_type_definitions<'inp, C: GraphqlLosslessContext<'inp>>(
  inp: &mut GraphqlLosslessInput<'inp, C>,
) -> PResult<'inp, (), C> {
  inp.descend(|inp| {
    node(inp, K::RootOperationTypeDefinitions, |inp| {
      expect(inp, Kind::LBrace)?;
      let open = opener_span(inp.span().end());
      if peek_kind(inp)? == Some(Kind::RBrace) {
        recover::report_unexpected(inp, OPERATION_TYPE_HEADS)?;
      }
      loop {
        if eat_if(inp, Kind::RBrace)? {
          return Ok(());
        }
        match peek_kind(inp)? {
          None => return recover::unclosed_object(inp, open),
          Some(Kind::Identifier) => root_operation_type_definition(inp)?,
          Some(_) => recover::unexpected(inp, OPERATION_TYPE_HEADS)?,
        }
      }
    })
  })
}

/// `Description? scalar Name Directives?`
///
/// **Precondition: `mark` was minted before the description, and the head is an `Identifier`
/// spelled `scalar`.** [`type_system_definition`] establishes both; see the module docs for
/// why the mark is a parameter rather than something this production mints.
pub(crate) fn scalar_type_definition<'inp, C: GraphqlLosslessContext<'inp>>(
  inp: &mut GraphqlLosslessInput<'inp, C>,
  mark: EventMark,
) -> PResult<'inp, (), C> {
  node_at(inp, mark, K::ScalarTypeDefinition, |inp| {
    expect(inp, Kind::Identifier)?;
    expect(inp, Kind::Identifier)?;
    header_directives(inp, Constness::Const, BareHeader)
  })
}

/// `Description? type Name ImplementsInterfaces? Directives? FieldsDefinition?`
///
/// Precondition as for [`scalar_type_definition`], with the keyword `type`.
pub(crate) fn object_type_definition<'inp, C: GraphqlLosslessContext<'inp>>(
  inp: &mut GraphqlLosslessInput<'inp, C>,
  mark: EventMark,
) -> PResult<'inp, (), C> {
  node_at(inp, mark, K::ObjectTypeDefinition, |inp| {
    expect(inp, Kind::Identifier)?;
    expect(inp, Kind::Identifier)?;
    object_body(inp)
  })
}

/// `Description? interface Name ImplementsInterfaces? Directives? FieldsDefinition?`
///
/// Precondition as for [`scalar_type_definition`], with the keyword `interface`. The body is
/// [`object_type_definition`]'s, shared rather than copied: the two grammars are identical
/// after their keyword, and `syntactic/`'s `object.rs` and `interface.rs` are the same file
/// twice.
pub(crate) fn interface_type_definition<'inp, C: GraphqlLosslessContext<'inp>>(
  inp: &mut GraphqlLosslessInput<'inp, C>,
  mark: EventMark,
) -> PResult<'inp, (), C> {
  node_at(inp, mark, K::InterfaceTypeDefinition, |inp| {
    expect(inp, Kind::Identifier)?;
    expect(inp, Kind::Identifier)?;
    object_body(inp)
  })
}

/// `ImplementsInterfaces? Directives? FieldsDefinition?` — the tail an object type and an
/// interface type share, verbatim. Opens no node of its own.
pub(crate) fn object_body<'inp, C: GraphqlLosslessContext<'inp>>(
  inp: &mut GraphqlLosslessInput<'inp, C>,
) -> PResult<'inp, (), C> {
  // `implements` is contextual, so the head kind cannot decide this and the spelling must.
  if peek_keyword(inp)? == Some(ContextualKeyword::Implements) {
    implements_interfaces(inp)?;
  }
  header_directives(inp, Constness::Const, BodyHeader)?;
  if peek_kind(inp)? == Some(Kind::LBrace) {
    fields_definition(inp)?;
  }
  Ok(())
}

/// `Description? union Name Directives? UnionMemberTypes?`
pub(crate) fn union_type_definition<'inp, C: GraphqlLosslessContext<'inp>>(
  inp: &mut GraphqlLosslessInput<'inp, C>,
  mark: EventMark,
) -> PResult<'inp, (), C> {
  node_at(inp, mark, K::UnionTypeDefinition, |inp| {
    expect(inp, Kind::Identifier)?;
    expect(inp, Kind::Identifier)?;
    header_directives(inp, Constness::Const, UnionHeader)?;
    if peek_kind(inp)? == Some(Kind::Equal) {
      union_member_types(inp)?;
    }
    Ok(())
  })
}

/// `Description? enum Name Directives? EnumValuesDefinition?`
pub(crate) fn enum_type_definition<'inp, C: GraphqlLosslessContext<'inp>>(
  inp: &mut GraphqlLosslessInput<'inp, C>,
  mark: EventMark,
) -> PResult<'inp, (), C> {
  node_at(inp, mark, K::EnumTypeDefinition, |inp| {
    expect(inp, Kind::Identifier)?;
    expect(inp, Kind::Identifier)?;
    header_directives(inp, Constness::Const, BodyHeader)?;
    if peek_kind(inp)? == Some(Kind::LBrace) {
      enum_values_definition(inp)?;
    }
    Ok(())
  })
}

/// `Description? input Name Directives? InputFieldsDefinition?`
pub(crate) fn input_object_type_definition<'inp, C: GraphqlLosslessContext<'inp>>(
  inp: &mut GraphqlLosslessInput<'inp, C>,
  mark: EventMark,
) -> PResult<'inp, (), C> {
  node_at(inp, mark, K::InputObjectTypeDefinition, |inp| {
    expect(inp, Kind::Identifier)?;
    expect(inp, Kind::Identifier)?;
    header_directives(inp, Constness::Const, BodyHeader)?;
    if peek_kind(inp)? == Some(Kind::LBrace) {
      input_fields_definition(inp)?;
    }
    Ok(())
  })
}

/// `Description? directive @ Name ArgumentsDefinition? Directives? repeatable? on
/// DirectiveLocations`
///
/// The one definition whose tail is mandatory in two places: the `@` before its name, and the
/// `on` before its locations. `syntactic/` requires both, so both are reported here. `items` says
/// what the root around it reads, which the location rule asks.
pub(crate) fn directive_definition<'inp, C: GraphqlLosslessContext<'inp>>(
  inp: &mut GraphqlLosslessInput<'inp, C>,
  mark: EventMark,
  items: impl Items,
) -> PResult<'inp, (), C> {
  node_at(inp, mark, K::DirectiveDefinition, |inp| {
    expect(inp, Kind::Identifier)?;
    expect(inp, Kind::At)?;
    expect(inp, Kind::Identifier)?;
    if peek_kind(inp)? == Some(Kind::LParen) {
      header_arguments_definition(inp, DirectiveHeader)?;
    }
    // The definition's own directives, after its arguments and before `repeatable` (draft
    // §3.13). No `@` opens no node.
    header_directives(inp, Constness::Const, DirectiveHeader)?;
    // `repeatable` is a contextual keyword and a flag, not a node: the token is in the tree
    // and the kind space has no image for it.
    if peek_keyword(inp)? == Some(ContextualKeyword::Repeatable) {
      expect(inp, Kind::Identifier)?;
    }
    if peek_keyword(inp)? == Some(ContextualKeyword::On) {
      expect(inp, Kind::Identifier)?;
    } else {
      // Reported, and nothing is consumed: an absent `on` leaves whatever follows to the
      // locations below, exactly as `type_condition` leaves its type.
      recover::report_unexpected(inp, NAME_HEADS)?;
    }
    // The head check keeps `directive_locations` from opening a zero-width node for
    // `directive @d on` — and it is what makes the empty form report exactly once. A name
    // there is asked first: one whose spelling is no location's is reported at once, and
    // where the locations end in front of it nothing is consumed and the item loop reads the
    // definition that starts there.
    match peek_kind(inp)? {
      Some(Kind::Pipe) => directive_locations(inp, items),
      Some(Kind::Identifier) => {
        let mut ends = false;
        location_name(inp, items, &mut ends)?;
        if ends {
          Ok(())
        } else {
          directive_locations(inp, items)
        }
      }
      _ => recover::report_unexpected(inp, NAME_HEADS),
    }
  })
}

/// `Description? schema Directives? { RootOperationTypeDefinition+ }`
///
/// The block is **not** optional — `syntactic/`'s `schema_after_keyword` calls
/// `root_operation_types_definition` directly rather than through a `try_` wrapper — so an
/// absent one is reported.
pub(crate) fn schema_definition<'inp, C: GraphqlLosslessContext<'inp>>(
  inp: &mut GraphqlLosslessInput<'inp, C>,
  mark: EventMark,
) -> PResult<'inp, (), C> {
  node_at(inp, mark, K::SchemaDefinition, |inp| {
    expect(inp, Kind::Identifier)?;
    header_directives(inp, Constness::Const, BodyHeader)?;
    if peek_kind(inp)? == Some(Kind::LBrace) {
      root_operation_type_definitions(inp)
    } else {
      recover::report_unexpected(inp, ROOT_OPERATION_TYPES_HEADS)
    }
  })
}

/// Dispatch on a type-system definition's keyword, spending `mark` on the node it chooses.
/// Opens **no** node of its own.
///
/// **Precondition: `mark` was minted after the caller's head peek and any description has
/// already been committed.** The caller is [`described_type_system_definition`] or the
/// document-level dispatcher in `document.rs`, which hands in `items`, what its root reads.
pub(crate) fn type_system_definition<'inp, C: GraphqlLosslessContext<'inp>>(
  inp: &mut GraphqlLosslessInput<'inp, C>,
  mark: EventMark,
  items: impl Items,
) -> PResult<'inp, (), C> {
  match peek_keyword(inp)? {
    Some(ContextualKeyword::Scalar) => scalar_type_definition(inp, mark),
    Some(ContextualKeyword::Type) => object_type_definition(inp, mark),
    Some(ContextualKeyword::Interface) => interface_type_definition(inp, mark),
    Some(ContextualKeyword::Union) => union_type_definition(inp, mark),
    Some(ContextualKeyword::Enum) => enum_type_definition(inp, mark),
    Some(ContextualKeyword::Input) => input_object_type_definition(inp, mark),
    Some(ContextualKeyword::Schema) => schema_definition(inp, mark),
    Some(ContextualKeyword::Directive) => directive_definition(inp, mark, items),
    // A name that is none of the eight, or no name at all. Reported and skipped —
    // `unexpected` consumes at least one token whenever input remains, which is the document
    // loops' only termination argument. The mark is left unspent, and an unspent mark
    // materializes into nothing.
    _ => recover::unexpected(inp, TYPE_SYSTEM_DEFINITION_HEADS),
  }
}
