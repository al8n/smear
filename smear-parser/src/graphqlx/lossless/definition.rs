//! SDL definition productions: everything from an `InputValueDefinition` up to the
//! `type_system_definition` dispatcher.
//!
//! The conventions are `value.rs`'s and are not repeated here.
//!
//! # Every definition here is a retro-wrap, because of the description
//!
//! `Description? TypeSystemDefinition` cannot be dispatched on its head: a leading string says
//! only that *some* definition follows, and the keyword that decides which one is the token after
//! it. So this module's `type_system_definition` mints a mark, commits the description, reads the
//! keyword, and hands the mark to the production it chose, which spends it on its own node —
//! putting the description **inside** the definition it describes.
//!
//! The described *members* — an input value, a field, an enum value — need no such thing: nothing
//! dispatches on their description, so each simply parses it as the first thing inside its own
//! `node(…)`.
//!
//! In both cases the description reaches the tree as a **bare string token**, because the kind
//! space has no `Description` kind. That is derived, not chosen: the Task 8 census rejects it under
//! *one token is not a region*, recording that a description is a token child of the definition's
//! own node while every string **value** is a [`StringValue`](K::StringValue) node, "so the two can
//! never be confused". `executable.rs`'s `description` is the one production, first needed by
//! Task 11's variable definitions and reached from here by import rather than by a second copy.
//!
//! # Emptiness is decided per production, against `syntactic/`
//!
//! Every `+` shape here is **reported** when it is empty, because `graphqlx/syntactic/definition/`
//! marks each one `.at_least(1)` and gate 1 compares the two suites' verdicts input by input. The
//! report is always [`crate::lossless::recover::report_unexpected`], which consumes nothing, so the
//! closer stays the loop's — the consuming form eats it, and the only witness is an extra `Error`
//! child that the text cannot show.
//!
//! # What a `where` clause forces at each site, which no per-component port can express
//!
//! Each half is individually optional and the *combination* is not, so a production that parses
//! both and stops is wrong on a verdict rather than on a shape:
//!
//! | site | rule | expectation | anchor |
//! |---|---|---|---|
//! | object, interface, input object | a present `where` makes the **following** block mandatory | `LBrace` | `object.rs:33-34`, `interface.rs:33-34`, `input_object.rs:66-67` |
//! | union | a present `where` requires the **preceding** `= members` | `Equal` | `union.rs:87-95` |
//! | directive definition | a trailing `where` forces **nothing** | — | `definition/directive.rs:133-147` |
//! | scalar definition | a trailing `where` forces **nothing** | — | `definition/scalar.rs` |
//!
//! Two more of the first kind live on extensions and are Task 14's
//! (`extension.rs:88`, `extension.rs:342`); the union rule has an extension twin there too
//! (`extension.rs:215-217`).
//!
//! **The union's order is the code's, not the kind space's prose.** `union_after_keyword` parses
//! `try_union_members` and *then* `try_where_clause`; `kinds.rs`'s doc comment for
//! [`UnionTypeDefinition`](K::UnionTypeDefinition) said the reverse and was corrected here rather
//! than followed.
//!
//! # Divergence 20 has no lossless expression, and that is not a gap
//!
//! GraphQLx spells the directive-location expectation
//! `Expectation::Production("a directive location")` where GraphQL has an
//! `Expectation::DirectiveLocation` variant. Neither reaches this suite: a lossless diagnostic's
//! expectation is derived from the *token kinds* a head set names, through `lossless/mod.rs`'s
//! `expectation_of`, and a multi-kind set falls back to `Expectation::Unspecified`.
//! The two dialects' lossless suites therefore agree here where their syntactic suites differ.
//! Gate 1 compares verdicts and not diagnostic sets, which is the reason that is acceptable and is
//! recorded rather than assumed.

use smear_lexer::graphqlx::lossless::LosslessTokenKind as Kind;
use tokora::{ParseInput as _, cst::EventMark};

use crate::graphqlx::kinds::SyntaxKind as K;

// `node`/`node_at` come from `coverage`, not from `tokora::combinator`. Behind
// `feature = "lossless-coverage"` they are those same combinators plus the per-node-kind hit
// counter gate 2 measures its reach with, so a production cannot open a node without being
// counted; without the feature they are tokora's own, re-exported unchanged.
use super::coverage::{node, node_at};

use super::{
  GraphqlxLosslessInput, Keyword,
  directive::{directives, header_directives},
  executable::{description, operation_type},
  generic::{definition_name, definition_type_generics, optional_where_clause},
  recover,
  recover::{
    BodyHeader, COLON_HEADS, CONSTANT_COLON_HEADS, DERIVED_DEFAULT_HEADS, DESCRIBED_MEMBER_HEADS,
    DirectiveHeader, EQUAL_HEADS, FIELDS_BLOCK_HEADS, FieldsHeader, Goes, Header, Items,
    NAME_HEADS, OPERATION_TYPE_HEADS, PARENS_CLOSER_HEADS, PATH_HEADS, Policy,
    ROOT_OPERATION_TYPES_HEADS, ScalarHeader, Start, TYPE_HEADS, TYPE_SYSTEM_DEFINITION_HEADS,
    UNION_MEMBERS_HEADS, UnionHeader, closes_enclosing_block, continues_an_expression, is_number,
    opener_span, starts_description, starts_type,
  },
  trivia::{eat_if, expect, peek_as, peek_kind, peek_signed_number},
  ty::{type_path, type_ref},
  value::{
    Constness, ItemEnd, Member, RunAt, default_value, expression_run, item_default_value,
    item_end_follows,
  },
};

// The twenty directive-location spellings, from Task 7's macro. Written out per dialect
// it is the second place a dialect could forget one; generated, the two suites cannot disagree.
// This is the invocation that leaves `crate::lossless`'s macro set with no unused member.
crate::lossless::directive_location_predicate!(smear_lexer::graphqlx::ContextualKeyword);

/// The parts of a constant, in the order they are written: see `const_definition`.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
enum ConstPart {
  /// The name.
  Name,
  /// The `:` behind the name.
  Colon,
  /// The type.
  Type,
  /// The `=` and the value.
  Value,
}

impl ConstPart {
  /// The part after this one; the value is the last, and is read to the constant's end.
  const fn next(self) -> Self {
    match self {
      Self::Name => Self::Colon,
      Self::Colon => Self::Type,
      Self::Type | Self::Value => Self::Value,
    }
  }

  /// The set a report of this part missing names.
  const fn heads(self) -> &'static [Kind] {
    match self {
      Self::Name => NAME_HEADS,
      Self::Colon => COLON_HEADS,
      Self::Type => TYPE_HEADS,
      Self::Value => EQUAL_HEADS,
    }
  }
}

use crate::lossless::{lossless_drivers, lossless_production};

lossless_production! {
  dialect = graphqlx::lossless;
  expressions;

  /// `Description? Name : Type DefaultValue? Directives[Const]?`
  ///
  /// The one member shape shared by an argument definition and an input object's field. The name
  /// is a plain `Name` and **not** a [`DefinitionName`](K::DefinitionName): a member declares no
  /// generics, and `input_value_definition` reaches `take_name` rather than `definition_name`
  /// (`definition/input_value.rs:20`).
  ///
  /// `konst` is the grammar its default and its directives read, and its type is read where
  /// `konst` says: see [`type_system_definition_at`]. Only a schema position's default offers a
  /// block for an expression after it. `member` is what closes the list the member stands in,
  /// which its caller states and a run in or after its default leaves to that list.
  fn input_value_definition<'inp, Src, Ctx>(inp, konst: Constness, member: Member) {
    node(
      K::InputValueDefinition.raw(),
      |inp: &mut GraphqlxLosslessInput<'inp, '_, Src, Ctx>| {
        if starts_description(peek_kind::<Src, Ctx>(inp)?) {
          description::<Src, Ctx>(inp)?;
        }
        input_value_tail::<Src, Ctx>(inp, konst, member)
      },
    )
    .parse_input(inp)
  }

  /// A described member of a directive definition's own list on `owner`'s header, whose `(` the
  /// brace count `open_at` stood at: [`input_value_definition`], with the question
  /// [`recover::name_ends_header`] asks of an undescribed member asked at its name, behind the
  /// description. Where the list ends there, `ends` says so, the `:` the name misses is reported
  /// at the token behind it, and the member holds its description alone (Codex #323 R3, R4).
  ///
  /// The description is the member's either way. Nothing is read ahead of it, so a valid described
  /// member lexes nothing twice, and the run of trivia behind it, of any length, is crossed by the
  /// member's own read before the name is asked of.
  fn described_header_member<'inp, Src, Ctx>(
    inp,
    konst: Constness,
    open_at: usize,
    owner: impl Header,
    ends: &mut bool,
  ) {
    node(
      K::InputValueDefinition.raw(),
      |inp: &mut GraphqlxLosslessInput<'inp, '_, Src, Ctx>| {
        description::<Src, Ctx>(inp)?;
        let mut asks = false;
        if peek_kind::<Src, Ctx>(inp)? == Some(Kind::Identifier) {
          recover::name_asks::<Src, Ctx>(inp, open_at, owner, konst.policy(), &mut asks)?;
        }
        if asks {
          // Valid input first, as at an undescribed member: the name with its `:` behind it is
          // taken by the speculation that sees the `:`, inside this node, and nothing is lexed
          // again.
          let mut mark = None;
          let mut frontier = recover::Frontier::default();
          recover::name_wanted::<Src, Ctx>(inp, Kind::Colon, &mut frontier, &mut mark)?;
          if mark.is_some() {
            return input_value_rest::<Src, Ctx>(inp, konst, Member::InParens);
          }
          recover::name_ends_header::<Src, Ctx>(
            inp,
            open_at,
            owner,
            konst.policy(),
            &mut frontier,
            ends,
          )?;
          if *ends {
            return Ok(());
          }
        }
        input_value_tail::<Src, Ctx>(inp, konst, Member::InParens)
      },
    )
    .parse_input(inp)
  }

  /// What an input value definition reads behind its description: `Name : Type DefaultValue?
  /// Directives[Const]?`, into the node its caller opened.
  fn input_value_tail<'inp, Src, Ctx>(inp, konst: Constness, member: Member) {
    expect::<Src, Ctx>(inp, Kind::Identifier)?;
    input_value_rest::<Src, Ctx>(inp, konst, member)
  }

  /// [`input_value_definition`] behind its name, which a speculation took in front of `mark` with
  /// its `:` seen behind it: the node opens at `mark`.
  fn input_value_after_name<'inp, Src, Ctx>(
    inp,
    mark: tokora::cst::EventMark,
    konst: Constness,
    member: Member,
  ) {
    node_at(
      mark,
      K::InputValueDefinition.raw(),
      |inp: &mut GraphqlxLosslessInput<'inp, '_, Src, Ctx>| {
        input_value_rest::<Src, Ctx>(inp, konst, member)
      },
    )
    .parse_input(inp)
  }

  /// What an input value definition reads behind its name: `: Type DefaultValue?
  /// Directives[Const]?`.
  fn input_value_rest<'inp, Src, Ctx>(inp, konst: Constness, member: Member) {
    expect::<Src, Ctx>(inp, Kind::Colon)?;
    type_ref::<Src, Ctx>(inp, konst.type_at())?;
    // Dispatched on a peek rather than attempted, so the `=` is consumed *inside* the
    // `DefaultValue` node and an absent default opens nothing.
    if peek_kind::<Src, Ctx>(inp)? == Some(Kind::Equal) {
      default_value::<Src, Ctx>(inp, konst, member)?;
      // After a written default, what goes on with an expression offers a block, and the run
      // reads on beside the `DefaultValue`, in the member's node. The read crosses what the
      // directives' own probe crosses there, in the same node.
      if konst.is_schema()
        && let Some(head) = peek_kind::<Src, Ctx>(inp)?
        && (continues_an_expression(head)
          || (is_number(head) && peek_signed_number::<Src, Ctx>(inp)?))
      {
        expression_run::<Src, Ctx>(inp, RunAt::AfterMember(member))?;
      }
    }
    directives::<Src, Ctx>(inp, konst)
  }

  /// `( InputValueDefinition+ )`
  ///
  /// `arguments`' loop with a different member and the opposite emptiness ruling: `syntactic/`
  /// accepts the lenient `()` for `Arguments` and rejects it here. It leaves a `}` of a block
  /// around it as `arguments` does.
  fn arguments_definition<'inp, Src, Ctx>(inp, konst: Constness) {
    let mut frame = super::descend::<Src, Ctx>(inp)?;
    let inp = &mut *frame;
    node(
      K::ArgumentsDefinition.raw(),
      |inp: &mut GraphqlxLosslessInput<'inp, '_, Src, Ctx>| {
        expect::<Src, Ctx>(inp, Kind::LParen)?;
        let open = opener_span(inp.span().end());
        let open_at: usize = inp.state().brace_depth();
        if peek_kind::<Src, Ctx>(inp)? == Some(Kind::RParen) {
          recover::report_unexpected::<Src, Ctx>(inp, DESCRIBED_MEMBER_HEADS)?;
        }
        loop {
          if eat_if::<Src, Ctx>(inp, Kind::RParen)? {
            return Ok(());
          }
          match peek_kind::<Src, Ctx>(inp)? {
            None => return recover::unclosed_parens::<Src, Ctx>(inp, open),
            Some(Kind::RBrace) if closes_enclosing_block(open_at, inp.state().brace_depth()) => {
              return recover::report_unexpected::<Src, Ctx>(inp, PARENS_CLOSER_HEADS);
            }
            // A member of a list that closes with `)`.
            Some(Kind::Identifier | Kind::InlineString | Kind::BlockString) => {
              input_value_definition::<Src, Ctx>(inp, konst, Member::InParens)?
            }
            // The head is checked here rather than left to the member's own `expect`, because that
            // `expect` would return `Err` and abort the whole list.
            Some(_) => recover::unexpected::<Src, Ctx>(inp, DESCRIBED_MEMBER_HEADS)?,
          }
        }
      },
    )
    .parse_input(inp)
  }

  /// [`arguments_definition`] on `owner`'s header, a directive definition's own list, which ends
  /// unclosed in front of what `owner` reads next and in front of the start of a definition:
  /// `directive.rs`'s `header_arguments`, with an input value for the member.
  ///
  /// A description's string is the head of a described member, which the list reads whole and
  /// asks the name's question of behind it, by [`described_header_member`]: the list ends in front
  /// of a definition that starts at the name, and the description stays the member's. Every
  /// other arm is [`arguments_definition`]'s own, in its order.
  fn header_arguments_definition<'inp, Src, Ctx>(inp, konst: Constness, owner: impl Header) {
    let mut frame = super::descend::<Src, Ctx>(inp)?;
    let inp = &mut *frame;
    node(
      K::ArgumentsDefinition.raw(),
      |inp: &mut GraphqlxLosslessInput<'inp, '_, Src, Ctx>| {
        expect::<Src, Ctx>(inp, Kind::LParen)?;
        let open = opener_span(inp.span().end());
        let open_at: usize = inp.state().brace_depth();
        if peek_kind::<Src, Ctx>(inp)? == Some(Kind::RParen) {
          recover::report_unexpected::<Src, Ctx>(inp, DESCRIBED_MEMBER_HEADS)?;
        }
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
                // Valid input first: a member whose name has its `:` behind it is read whole by
                // the speculation that sees the `:`, and nothing it read is lexed again. Only
                // where no `:` stands there is the name asked whether the list ends at it.
                let mut mark = None;
                let mut frontier = recover::Frontier::default();
                recover::name_wanted::<Src, Ctx>(inp, Kind::Colon, &mut frontier, &mut mark)?;
                if let Some(mark) = mark {
                  input_value_after_name::<Src, Ctx>(inp, mark, konst, Member::InParens)?;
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
              input_value_definition::<Src, Ctx>(inp, konst, Member::InParens)?
            }
            Some(Kind::InlineString | Kind::BlockString) => {
              let mut ends = false;
              described_header_member::<Src, Ctx>(inp, konst, open_at, owner, &mut ends)?;
              if ends {
                return Ok(());
              }
            }
            Some(head @ (Kind::LBrace | Kind::At | Kind::Equal))
              if recover::asks(owner, head) && inp.state().brace_depth() == open_at =>
            {
              let mut ends = false;
              recover::unexpected_or_ends::<Src, Ctx>(
                inp,
                DESCRIBED_MEMBER_HEADS,
                open_at,
                owner,
                &mut ends,
              )?;
              if ends {
                return Ok(());
              }
            }
            Some(_) => recover::unexpected::<Src, Ctx>(inp, DESCRIBED_MEMBER_HEADS)?,
          }
        }
      },
    )
    .parse_input(inp)
  }

  /// `Description? Name ArgumentsDefinition? : Type DefaultValue? Directives[Const]?`
  ///
  /// A field's default is [`input_value_definition`]'s, read by the same three steps after the
  /// type: the default, the run of an expression after it in a schema position, and the
  /// directives. A field stands in a list that closes with `}`.
  fn field_definition<'inp, Src, Ctx>(inp, konst: Constness) {
    node(
      K::FieldDefinition.raw(),
      |inp: &mut GraphqlxLosslessInput<'inp, '_, Src, Ctx>| {
        if starts_description(peek_kind::<Src, Ctx>(inp)?) {
          description::<Src, Ctx>(inp)?;
        }
        expect::<Src, Ctx>(inp, Kind::Identifier)?;
        if peek_kind::<Src, Ctx>(inp)? == Some(Kind::LParen) {
          arguments_definition::<Src, Ctx>(inp, konst)?;
        }
        expect::<Src, Ctx>(inp, Kind::Colon)?;
        type_ref::<Src, Ctx>(inp, konst.type_at())?;
        if peek_kind::<Src, Ctx>(inp)? == Some(Kind::Equal) {
          default_value::<Src, Ctx>(inp, konst, Member::InBraces)?;
          if konst.is_schema()
            && let Some(head) = peek_kind::<Src, Ctx>(inp)?
            && (continues_an_expression(head)
              || (is_number(head) && peek_signed_number::<Src, Ctx>(inp)?))
          {
            expression_run::<Src, Ctx>(inp, RunAt::AfterMember(Member::InBraces))?;
          }
        }
        directives::<Src, Ctx>(inp, konst)
      },
    )
    .parse_input(inp)
  }

  /// `{ FieldDefinition+ }`
  fn fields_definition<'inp, Src, Ctx>(inp, konst: Constness) {
    // The body's loop reads members, a name spelled like a keyword among them: no item starts
    // inside it.
    let konst = konst.in_body();
    let mut frame = super::descend::<Src, Ctx>(inp)?;
    let inp = &mut *frame;
    node(
      K::FieldsDefinition.raw(),
      |inp: &mut GraphqlxLosslessInput<'inp, '_, Src, Ctx>| {
        expect::<Src, Ctx>(inp, Kind::LBrace)?;
        let open = opener_span(inp.span().end());
        if peek_kind::<Src, Ctx>(inp)? == Some(Kind::RBrace) {
          recover::report_unexpected::<Src, Ctx>(inp, DESCRIBED_MEMBER_HEADS)?;
        }
        loop {
          if eat_if::<Src, Ctx>(inp, Kind::RBrace)? {
            return Ok(());
          }
          match peek_kind::<Src, Ctx>(inp)? {
            None => return recover::unclosed_object::<Src, Ctx>(inp, open),
            Some(Kind::Identifier | Kind::InlineString | Kind::BlockString) => {
              field_definition::<Src, Ctx>(inp, konst)?
            }
            Some(_) => recover::unexpected::<Src, Ctx>(inp, DESCRIBED_MEMBER_HEADS)?,
          }
        }
      },
    )
    .parse_input(inp)
  }

  /// `{ InputValueDefinition+ }`
  ///
  /// [`fields_definition`]'s loop with the input-object member. A separate node kind rather than a
  /// shared one, because the two blocks admit different members and a typed accessor that had to
  /// distinguish them at run time would be paying for a difference the grammar already makes.
  fn input_fields_definition<'inp, Src, Ctx>(inp, konst: Constness) {
    // The body's loop reads members, a name spelled like a keyword among them: no item starts
    // inside it.
    let konst = konst.in_body();
    let mut frame = super::descend::<Src, Ctx>(inp)?;
    let inp = &mut *frame;
    node(
      K::InputFieldsDefinition.raw(),
      |inp: &mut GraphqlxLosslessInput<'inp, '_, Src, Ctx>| {
        expect::<Src, Ctx>(inp, Kind::LBrace)?;
        let open = opener_span(inp.span().end());
        if peek_kind::<Src, Ctx>(inp)? == Some(Kind::RBrace) {
          recover::report_unexpected::<Src, Ctx>(inp, DESCRIBED_MEMBER_HEADS)?;
        }
        loop {
          if eat_if::<Src, Ctx>(inp, Kind::RBrace)? {
            return Ok(());
          }
          match peek_kind::<Src, Ctx>(inp)? {
            None => return recover::unclosed_object::<Src, Ctx>(inp, open),
            // A member of a list that closes with `}`.
            Some(Kind::Identifier | Kind::InlineString | Kind::BlockString) => {
              input_value_definition::<Src, Ctx>(inp, konst, Member::InBraces)?
            }
            Some(_) => recover::unexpected::<Src, Ctx>(inp, DESCRIBED_MEMBER_HEADS)?,
          }
        }
      },
    )
    .parse_input(inp)
  }

  /// `implements &? TypePath (& TypePath)*`
  ///
  /// **Precondition: the head is an `Identifier` spelled `implements`.** Its callers decide that on
  /// the spelling.
  ///
  /// The members are [`TypePath`](K::TypePath)s, not bare names — `implements_after_keyword` calls
  /// `type_path` (`definition/implements.rs:21`) — so `implements ns::Node<Int>` is one interface.
  ///
  /// An undelimited repetition, so the trailing-trivia law applies: the loop's terminating `&` peek
  /// crosses whatever follows while the node is still open.
  fn implements_interfaces<'inp, Src, Ctx>(inp, konst: Constness) {
    node(
      K::ImplementInterfaces.raw(),
      |inp: &mut GraphqlxLosslessInput<'inp, '_, Src, Ctx>| {
        expect::<Src, Ctx>(inp, Kind::Identifier)?;
        // A leading `&` is accepted — `implements_after_keyword` opens with `try_ampersand`.
        eat_if::<Src, Ctx>(inp, Kind::Ampersand)?;
        loop {
          if !matches!(
            peek_kind::<Src, Ctx>(inp)?,
            Some(Kind::Identifier | Kind::Tilde | Kind::DotDot | Kind::Caret | Kind::PathSeparator)
          ) {
            // `implements` or an `&` with nothing after it. Reported, and nothing is consumed:
            // whatever is here belongs to the next component. A leading `::` is the path's to
            // refuse, as the syntactic layer's is.
            return recover::report_unexpected::<Src, Ctx>(inp, PATH_HEADS);
          }
          type_path::<Src, Ctx>(inp, konst.type_at())?;
          // Each turn consumes an `&` before it can loop again, which is the termination argument.
          if !eat_if::<Src, Ctx>(inp, Kind::Ampersand)? {
            return Ok(());
          }
        }
      },
    )
    .parse_input(inp)
  }

  /// `= |? Type (| Type)*`
  ///
  /// **Precondition: the head is `=`.** [`implements_interfaces`]'s shape with a different opener
  /// and separator, and the same trailing-trivia law. Each member is a type, a path or a list, and
  /// either with its `!`.
  fn union_member_types<'inp, Src, Ctx>(inp, konst: Constness) {
    node(
      K::UnionMemberTypes.raw(),
      |inp: &mut GraphqlxLosslessInput<'inp, '_, Src, Ctx>| {
        expect::<Src, Ctx>(inp, Kind::Equal)?;
        eat_if::<Src, Ctx>(inp, Kind::Pipe)?;
        loop {
          if !peek_kind::<Src, Ctx>(inp)?.is_some_and(starts_type) {
            return recover::report_unexpected::<Src, Ctx>(inp, TYPE_HEADS);
          }
          type_ref::<Src, Ctx>(inp, konst.type_at())?;
          if !eat_if::<Src, Ctx>(inp, Kind::Pipe)? {
            return Ok(());
          }
        }
      },
    )
    .parse_input(inp)
  }

  /// At a name where a directive definition reads a location: its report, made at once where its
  /// spelling is no location's and so in front of anything read ahead, and whether the locations
  /// end in front of it, which [`recover::location_ends`] decides of such a name by the location
  /// rule, `items` saying what the root around the definition reads. Nothing is consumed.
  ///
  /// **Precondition: the head is an `Identifier`.** A location is spelled in upper case and every
  /// keyword a root restarts at in lower, so a valid location costs one test of its spelling.
  fn location_name<'inp, Src, Ctx>(inp, items: impl Items, ends: &mut bool) {
    let keyword = peek_as::<Src, Ctx, Keyword>(inp)?;
    if keyword.is_some_and(is_directive_location) {
      return Ok(());
    }
    recover::report_unexpected::<Src, Ctx>(inp, NAME_HEADS)?;
    recover::location_ends::<Src, Ctx>(inp, keyword, items, ends)
  }

  /// One directive location — **no node**, the kind space having no image for one.
  ///
  /// A location is a bare `Name` token inside the enclosing
  /// [`DirectiveLocations`](K::DirectiveLocations); the census gives `Location` no kind under *one
  /// token is not a region*.
  ///
  /// **Precondition: the head is a name [`location_name`] has asked, at which the locations do not
  /// end.** The spelling is checked there, and the token is consumed here either way — the name
  /// that is there is still what the author meant by a location, and eating the diagnostic's own
  /// subject would leave nothing to point at.
  fn directive_location<'inp, Src, Ctx>(inp) {
    expect::<Src, Ctx>(inp, Kind::Identifier)
  }

  /// `|? DirectiveLocation (| DirectiveLocation)*`
  ///
  /// **Precondition: the head is `|`, or a name [`location_name`] has asked, at which the
  /// locations do not end.** [`directive_definition`] decides that, so this production never opens
  /// a zero-width node — the shape it would otherwise build for `directive @d on` with nothing
  /// after it.
  ///
  /// Behind a `|` each name is asked the same, and where the locations end in front of one, the
  /// node ends holding the `|` it read. `items` is [`location_name`]'s.
  fn directive_locations<'inp, Src, Ctx>(inp, items: impl Items) {
    node(
      K::DirectiveLocations.raw(),
      |inp: &mut GraphqlxLosslessInput<'inp, '_, Src, Ctx>| {
        let mut behind_a_pipe = eat_if::<Src, Ctx>(inp, Kind::Pipe)?;
        loop {
          if behind_a_pipe {
            if peek_kind::<Src, Ctx>(inp)? != Some(Kind::Identifier) {
              return recover::report_unexpected::<Src, Ctx>(inp, NAME_HEADS);
            }
            let mut ends = false;
            location_name::<Src, Ctx>(inp, items, &mut ends)?;
            if ends {
              return Ok(());
            }
          }
          directive_location::<Src, Ctx>(inp)?;
          if !eat_if::<Src, Ctx>(inp, Kind::Pipe)? {
            return Ok(());
          }
          behind_a_pipe = true;
        }
      },
    )
    .parse_input(inp)
  }

  /// `Description? Name Directives[Const]?`
  ///
  /// # Divergence 9, the SDL half: the value is a **plain `Name` token**
  ///
  /// In a value position an enum value is a whole [`EnumValue`](K::EnumValue) over a
  /// [`Path`](K::Path); here it is one identifier and nothing more
  /// (`definition/enum_type.rs:5-28`'s `take_enum_value` returns a `Name`). GraphQL routes both
  /// through one production and GraphQLx cannot — porting the shared route nests
  /// `EnumValueDefinition > EnumValue > Path`, which re-prints identically and tells the typed
  /// layer that an SDL enum value may be qualified, which it may not.
  ///
  /// `true`, `false` and `null` are refused, and the token is still consumed for the reason
  /// [`directive_location`] records.
  fn enum_value_definition<'inp, Src, Ctx>(inp, konst: Constness) {
    node(
      K::EnumValueDefinition.raw(),
      |inp: &mut GraphqlxLosslessInput<'inp, '_, Src, Ctx>| {
        if starts_description(peek_kind::<Src, Ctx>(inp)?) {
          description::<Src, Ctx>(inp)?;
        }
        if matches!(
          peek_as::<Src, Ctx, Keyword>(inp)?,
          Some(Keyword::True | Keyword::False | Keyword::Null)
        ) {
          recover::report_unexpected::<Src, Ctx>(inp, NAME_HEADS)?;
        }
        expect::<Src, Ctx>(inp, Kind::Identifier)?;
        directives::<Src, Ctx>(inp, konst)
      },
    )
    .parse_input(inp)
  }

  /// `{ EnumValueDefinition+ }`
  fn enum_values_definition<'inp, Src, Ctx>(inp, konst: Constness) {
    // The body's loop reads members, a name spelled like a keyword among them: no item starts
    // inside it.
    let konst = konst.in_body();
    let mut frame = super::descend::<Src, Ctx>(inp)?;
    let inp = &mut *frame;
    node(
      K::EnumValuesDefinition.raw(),
      |inp: &mut GraphqlxLosslessInput<'inp, '_, Src, Ctx>| {
        expect::<Src, Ctx>(inp, Kind::LBrace)?;
        let open = opener_span(inp.span().end());
        if peek_kind::<Src, Ctx>(inp)? == Some(Kind::RBrace) {
          recover::report_unexpected::<Src, Ctx>(inp, DESCRIBED_MEMBER_HEADS)?;
        }
        loop {
          if eat_if::<Src, Ctx>(inp, Kind::RBrace)? {
            return Ok(());
          }
          match peek_kind::<Src, Ctx>(inp)? {
            None => return recover::unclosed_object::<Src, Ctx>(inp, open),
            Some(Kind::Identifier | Kind::InlineString | Kind::BlockString) => {
              enum_value_definition::<Src, Ctx>(inp, konst)?
            }
            Some(_) => recover::unexpected::<Src, Ctx>(inp, DESCRIBED_MEMBER_HEADS)?,
          }
        }
      },
    )
    .parse_input(inp)
  }

  /// `OperationType : TypePath`
  ///
  /// **Precondition: the head is an `Identifier`.** [`root_operation_types_definition`] decides
  /// that; the *spelling* is checked here, because a name that is not an operation type is far
  /// more likely to be a misspelling than junk.
  ///
  /// The target is a [`TypePath`](K::TypePath), not a bare name — `schema.rs:53` calls
  /// `type_path` — so `query: ns::Q` is one root operation type.
  fn root_operation_type_definition<'inp, Src, Ctx>(inp, konst: Constness) {
    node(
      K::RootOperationTypeDefinition.raw(),
      |inp: &mut GraphqlxLosslessInput<'inp, '_, Src, Ctx>| {
        if !matches!(
          peek_as::<Src, Ctx, Keyword>(inp)?,
          Some(Keyword::Query | Keyword::Mutation | Keyword::Subscription)
        ) {
          recover::report_unexpected::<Src, Ctx>(inp, OPERATION_TYPE_HEADS)?;
        }
        operation_type::<Src, Ctx>(inp)?;
        expect::<Src, Ctx>(inp, Kind::Colon)?;
        type_path::<Src, Ctx>(inp, konst.type_at())
      },
    )
    .parse_input(inp)
  }

  /// `{ RootOperationTypeDefinition+ }`
  fn root_operation_types_definition<'inp, Src, Ctx>(inp, konst: Constness) {
    // The body's loop reads members, a name spelled like a keyword among them: no item starts
    // inside it.
    let konst = konst.in_body();
    let mut frame = super::descend::<Src, Ctx>(inp)?;
    let inp = &mut *frame;
    node(
      K::RootOperationTypesDefinition.raw(),
      |inp: &mut GraphqlxLosslessInput<'inp, '_, Src, Ctx>| {
        expect::<Src, Ctx>(inp, Kind::LBrace)?;
        let open = opener_span(inp.span().end());
        if peek_kind::<Src, Ctx>(inp)? == Some(Kind::RBrace) {
          recover::report_unexpected::<Src, Ctx>(inp, OPERATION_TYPE_HEADS)?;
        }
        loop {
          if eat_if::<Src, Ctx>(inp, Kind::RBrace)? {
            return Ok(());
          }
          match peek_kind::<Src, Ctx>(inp)? {
            None => return recover::unclosed_object::<Src, Ctx>(inp, open),
            Some(Kind::Identifier) => root_operation_type_definition::<Src, Ctx>(inp, konst)?,
            Some(_) => recover::unexpected::<Src, Ctx>(inp, OPERATION_TYPE_HEADS)?,
          }
        }
      },
    )
    .parse_input(inp)
  }

  /// `WhereClause? FieldsDefinition?`, where a present clause makes the block **mandatory** —
  /// divergence 16, at the two sites that spell their block with fields.
  ///
  /// Written once and called by [`object_type_definition`] and [`interface_type_definition`],
  /// because a rule stated at N sites is a rule that holds at N-1 of them after the next edit.
  /// The parameter says which block production closes it; the *constraint* is the same either way,
  /// which is why the two share this function rather than a copy each.
  fn constrained_fields<'inp, Src, Ctx>(inp, input_object: bool, konst: Constness) {
    let constrained = peek_as::<Src, Ctx, Keyword>(inp)? == Some(Keyword::Where);
    optional_where_clause::<Src, Ctx>(inp, konst.type_at())?;
    if peek_kind::<Src, Ctx>(inp)? == Some(Kind::LBrace) {
      return if input_object {
        input_fields_definition::<Src, Ctx>(inp, konst)
      } else {
        fields_definition::<Src, Ctx>(inp, konst)
      };
    }
    if constrained {
      // The block is absent and a `where` made it mandatory: `(Some(_), Decline) =>
      // Expectation::LBrace`. Reported without consuming, so whatever is here is still the next
      // definition's — the caller is a document loop, not a delimited block.
      return recover::report_unexpected::<Src, Ctx>(inp, FIELDS_BLOCK_HEADS);
    }
    Ok(())
  }

  /// `Description? scalar DefinitionName ImplementInterfaces? Directives[Const]? WhereClause?
  /// DefaultValue?`
  ///
  /// **Precondition: `mark` was minted before the description, which is already committed, and the
  /// head is an `Identifier` spelled `scalar`.** [`type_system_definition`] establishes both.
  ///
  /// The `where` forces nothing after it, as a directive definition's does, so the next entry's
  /// head, or the default's `=`, is what the clause's continuation test must decline on. The
  /// default ends the definition, read at an item's end, `items` saying what the root around it
  /// reads.
  fn scalar_type_definition<'inp, Src, Ctx>(
    inp,
    mark: EventMark,
    konst: Constness,
    items: impl Items,
  ) {
    node_at(
      mark,
      K::ScalarTypeDefinition.raw(),
      |inp: &mut GraphqlxLosslessInput<'inp, '_, Src, Ctx>| {
        expect::<Src, Ctx>(inp, Kind::Identifier)?;
        definition_name::<Src, Ctx>(inp, konst.type_at())?;
        optional_implements::<Src, Ctx>(inp, konst)?;
        header_directives::<Src, Ctx>(inp, konst, ScalarHeader)?;
        optional_where_clause::<Src, Ctx>(inp, konst.type_at())?;
        optional_item_default::<Src, Ctx>(inp, konst, items)
      },
    )
    .parse_input(inp)
  }

  /// `Description? type DefinitionName ImplementInterfaces? Directives[Const]? WhereClause?
  /// FieldsDefinition?`, or `Description? type DefinitionName = Type WhereClause?`, an alias.
  ///
  /// One token decides, the one after the name and its parameters: an `=` there makes the
  /// definition an alias, and anything else an object. So the node is the mark's, opened once the
  /// name is read, as a collection's or an enum value's is. An object's default after its body is
  /// refused by [`refused_default`] and read all the same, `items` saying what the root around the
  /// definition reads.
  fn type_definition<'inp, Src, Ctx>(inp, mark: EventMark, konst: Constness, items: impl Items) {
    expect::<Src, Ctx>(inp, Kind::Identifier)?;
    definition_name::<Src, Ctx>(inp, konst.type_at())?;
    if peek_kind::<Src, Ctx>(inp)? == Some(Kind::Equal) {
      return node_at(
        mark,
        K::TypeAliasDefinition.raw(),
        |inp: &mut GraphqlxLosslessInput<'inp, '_, Src, Ctx>| {
          expect::<Src, Ctx>(inp, Kind::Equal)?;
          if peek_kind::<Src, Ctx>(inp)?.is_some_and(starts_type) {
            type_ref::<Src, Ctx>(inp, konst.type_at())?;
            optional_where_clause::<Src, Ctx>(inp, konst.type_at())
          } else {
            // No later part: the alias ends here, as a constant's missing part ends it.
            recover::report_unexpected::<Src, Ctx>(inp, TYPE_HEADS)?;
            recover::leave_or_skip::<Src, Ctx>(inp, items)
          }
        },
      )
      .parse_input(inp);
    }
    node_at(
      mark,
      K::ObjectTypeDefinition.raw(),
      |inp: &mut GraphqlxLosslessInput<'inp, '_, Src, Ctx>| {
        object_body::<Src, Ctx>(inp, konst)?;
        refused_default::<Src, Ctx>(inp, konst, items)
      },
    )
    .parse_input(inp)
  }

  /// `Description? const DefinitionName : Type = ItemValue`, a constant, `items` saying what the
  /// root around it reads. Its value is read at an item's end, by [`item_default_value`].
  ///
  /// # One report for a missing part, and one at a token
  ///
  /// A part missing at the head is reported once, through its own set, and where that head begins
  /// a later part the constant goes on from there, the parts between passed over with no report:
  /// the name's place and the `:`'s begin the type's at a type's head, as the one type-head
  /// predicate, [`starts_type`](recover::starts_type), names one, a root's sigil and a leading `::`
  /// among them, but at a name an item starts with, which [`recover::item_start`] decides and
  /// which ends the constant; the name's place begins the `:`'s at a `:`; and each of the three
  /// begins the value's at an `=`. At any other head the constant ends, and the head is left or
  /// skipped by [`recover::leave_or_skip`], so the loop around the constant does not report it a
  /// second time. A part whose head this constant has reported already is passed over: a `::` it
  /// reported as the `:` it misses is taken into an `Error` node with no second report, and the
  /// type read behind it.
  ///
  /// A `{` in the name's place fails the constant as an entry: the name is `expect`ed, which
  /// reports once at the `{`, and the loop's resync takes the braces and what follows in silence.
  ///
  /// The lexer's count of open brackets is read in front of the type and behind it, and in front of
  /// the name and behind it: where it stands higher behind, the type's own production, or the
  /// refused generics', reported a truncated bracket, and the constant ends there with no report of
  /// its own. A truncated `<` of refused generics is so reported twice, once refused and once
  /// unclosed, at the one opener.
  fn const_definition<'inp, Src, Ctx>(inp, mark: EventMark, konst: Constness, items: impl Items) {
    node_at(
      mark,
      K::ConstDefinition.raw(),
      |inp: &mut GraphqlxLosslessInput<'inp, '_, Src, Ctx>| {
        expect::<Src, Ctx>(inp, Kind::Identifier)?;
        let mut reported: Option<usize> = None;
        let mut part = ConstPart::Name;
        loop {
          let head = peek_kind::<Src, Ctx>(inp)?;
          let at = inp.span().end();
          let present = match (part, head) {
            (ConstPart::Name, Some(Kind::Identifier)) => {
              let open = inp.state().depth();
              constant_name::<Src, Ctx>(inp, konst, &mut reported)?;
              if inp.state().depth() > open {
                // The refused generics' own production reported a truncated `<`.
                return Ok(());
              }
              true
            }
            // A `{` in the name's place fails the entry, and the resync takes the braces.
            (ConstPart::Name, Some(Kind::LBrace)) => {
              expect::<Src, Ctx>(inp, Kind::Identifier)?;
              true
            }
            (ConstPart::Colon, Some(Kind::Colon)) => {
              expect::<Src, Ctx>(inp, Kind::Colon)?;
              true
            }
            // A `::` this constant reported as the `:` it misses is passed over, and the type is
            // read behind it.
            (ConstPart::Type, Some(Kind::PathSeparator)) if reported == Some(at) => {
              recover::skip_one::<Src, Ctx>(inp)?;
              continue;
            }
            (ConstPart::Type, head) if head.is_some_and(starts_type) => {
              let open = inp.state().depth();
              type_ref::<Src, Ctx>(inp, konst.type_at())?;
              if inp.state().depth() > open {
                // The type's own production reported a truncated bracket.
                return Ok(());
              }
              true
            }
            (ConstPart::Value, Some(Kind::Equal)) => {
              return item_default_value::<Src, Ctx>(inp, konst, items);
            }
            _ => false,
          };
          if present {
            part = part.next();
            continue;
          }
          if reported != Some(at) {
            recover::report_unexpected::<Src, Ctx>(inp, part.heads())?;
            reported = Some(at);
          }
          // Where the head begins a later part, the constant goes on from it: a type's head, as
          // the type-head predicate names one, begins the type's part, but for a name an item
          // starts with, which ends the constant.
          let later = match (part, head) {
            (ConstPart::Name, Some(Kind::Colon)) => Some(ConstPart::Colon),
            (ConstPart::Name | ConstPart::Colon | ConstPart::Type, Some(Kind::Equal)) => {
              Some(ConstPart::Value)
            }
            (ConstPart::Name | ConstPart::Colon, Some(Kind::Identifier)) => {
              let mut start = Start::No;
              recover::item_start::<Src, Ctx>(
                inp,
                Policy::of(items),
                Goes::Closer,
                true,
                &mut recover::Frontier::default(),
                &mut start,
              )?;
              // An item starts at the head: the constant ends here and leaves it to the loop
              // around, which reads it as this probe did. `leave_or_skip` would ask again, with a
              // frontier of its own, what this answered (Codex #323 R9).
              if matches!(start, Start::At { .. }) {
                return Ok(());
              }
              Some(ConstPart::Type)
            }
            (ConstPart::Name | ConstPart::Colon, Some(head)) if starts_type(head) => {
              Some(ConstPart::Type)
            }
            _ => None,
          };
          match later {
            Some(later) => part = later,
            None => return recover::leave_or_skip::<Src, Ctx>(inp, items),
          }
        }
      },
    )
    .parse_input(inp)
  }

  /// A constant's name: a [`DefinitionName`](K::DefinitionName) whose generics a constant may not
  /// write. They are refused once, at the `<`, against a `:`, and read whole, so a written list
  /// is one report, and `reported` records where it stands.
  fn constant_name<'inp, Src, Ctx>(inp, konst: Constness, reported: &mut Option<usize>) {
    node(
      K::DefinitionName.raw(),
      |inp: &mut GraphqlxLosslessInput<'inp, '_, Src, Ctx>| {
        expect::<Src, Ctx>(inp, Kind::Identifier)?;
        if peek_kind::<Src, Ctx>(inp)? == Some(Kind::LAngle) {
          *reported = Some(inp.span().end());
          recover::report_unexpected::<Src, Ctx>(inp, CONSTANT_COLON_HEADS)?;
          definition_type_generics::<Src, Ctx>(inp, konst.type_at())?;
        }
        Ok(())
      },
    )
    .parse_input(inp)
  }

  /// The `interface` form of [`object_type_definition`]'s shape, and a default after the body,
  /// read at an item's end, which ends the definition.
  ///
  /// The body is shared rather than copied: the two grammars are identical after their keyword up
  /// to the default, and `syntactic/`'s `object.rs` and `interface.rs` are the same file twice up
  /// to it too.
  fn interface_type_definition<'inp, Src, Ctx>(
    inp,
    mark: EventMark,
    konst: Constness,
    items: impl Items,
  ) {
    node_at(
      mark,
      K::InterfaceTypeDefinition.raw(),
      |inp: &mut GraphqlxLosslessInput<'inp, '_, Src, Ctx>| {
        expect::<Src, Ctx>(inp, Kind::Identifier)?;
        definition_name::<Src, Ctx>(inp, konst.type_at())?;
        object_body::<Src, Ctx>(inp, konst)?;
        optional_item_default::<Src, Ctx>(inp, konst, items)
      },
    )
    .parse_input(inp)
  }

  /// `DefaultValue?` at an item's end: the default a scalar, an enum, an interface and a union
  /// write after their last part, read where an `=` stands at the head, and nothing opened where
  /// none does. `items` is what the root around the definition reads. [`item_end_follows`] decides
  /// it.
  fn optional_item_default<'inp, Src, Ctx>(inp, konst: Constness, items: impl Items) {
    let mut follows = false;
    item_end_follows::<Src, Ctx>(inp, ItemEnd::Default, &mut follows)?;
    if follows {
      item_default_value::<Src, Ctx>(inp, konst, items)?;
    }
    Ok(())
  }

  /// An `=` after an object's or an input object's body, where no default of theirs is written:
  /// the default of either is derived from its fields. It is reported once, at the `=`, against
  /// the next item, and the default is read all the same into a `DefaultValue` as the
  /// definition's last child, so nothing behind the `=` is reported a second time.
  /// [`item_end_follows`] decides it.
  fn refused_default<'inp, Src, Ctx>(inp, konst: Constness, items: impl Items) {
    let mut follows = false;
    item_end_follows::<Src, Ctx>(inp, ItemEnd::Default, &mut follows)?;
    if follows {
      recover::report_unexpected::<Src, Ctx>(inp, DERIVED_DEFAULT_HEADS)?;
      item_default_value::<Src, Ctx>(inp, konst, items)?;
    }
    Ok(())
  }

  /// `ImplementInterfaces?` — the clause every type definition and every type extension may write
  /// after its name and generics. Opens no node when the clause is absent.
  fn optional_implements<'inp, Src, Ctx>(inp, konst: Constness) {
    // `implements` is contextual, so the head kind cannot decide this and the spelling must.
    if peek_as::<Src, Ctx, Keyword>(inp)? == Some(Keyword::Implements) {
      implements_interfaces::<Src, Ctx>(inp, konst)?;
    }
    Ok(())
  }

  /// `ImplementInterfaces? Directives[Const]? WhereClause? FieldsDefinition?` — the tail an object
  /// type and an interface type share, verbatim. Opens no node of its own.
  fn object_body<'inp, Src, Ctx>(inp, konst: Constness) {
    optional_implements::<Src, Ctx>(inp, konst)?;
    header_directives::<Src, Ctx>(inp, konst, FieldsHeader)?;
    constrained_fields::<Src, Ctx>(inp, false, konst)
  }

  /// `Description? union DefinitionName ImplementInterfaces? Directives[Const]? UnionMemberTypes?
  /// WhereClause?`
  ///
  /// # Divergence 17: the clause **follows** the members and requires them
  ///
  /// The mirror image of divergence 16 in both respects. `union_after_keyword` parses
  /// `try_union_members` and *then* `try_where_clause` (`definition/union.rs:87-95`), and a clause
  /// with no members ahead of it is `Expectation::Equal` rather than `LBrace` — the syntactic
  /// parser guards the impossible fourth combination with an
  /// `unreachable!("a where clause requires union members")`, which is the tell that the
  /// constraint is real and not a tidy-up.
  ///
  /// # A default after the members, and only there
  ///
  /// A union with members may write a default after them and their clause, read at an item's end,
  /// which ends the definition: its `=` is the second, the first having opened the members. A union
  /// with no members has none, since an `=` after its directives opens its members.
  fn union_type_definition<'inp, Src, Ctx>(
    inp,
    mark: EventMark,
    konst: Constness,
    items: impl Items,
  ) {
    node_at(
      mark,
      K::UnionTypeDefinition.raw(),
      |inp: &mut GraphqlxLosslessInput<'inp, '_, Src, Ctx>| {
        expect::<Src, Ctx>(inp, Kind::Identifier)?;
        definition_name::<Src, Ctx>(inp, konst.type_at())?;
        optional_implements::<Src, Ctx>(inp, konst)?;
        header_directives::<Src, Ctx>(inp, konst, UnionHeader)?;
        constrained_union_members::<Src, Ctx>(inp, konst)?;
        optional_item_default::<Src, Ctx>(inp, konst, items)
      },
    )
    .parse_input(inp)
  }

  /// `UnionMemberTypes? WhereClause?`, where a present clause requires the **members before it** —
  /// divergence 17, at both the definition site and Task 14's extension twin.
  ///
  /// The mirror image of [`constrained_fields`] in both respects: the clause comes *after* what it
  /// constrains rather than before it, and the expectation is `Equal` rather than `LBrace`. The
  /// syntactic parser guards the impossible fourth combination with an
  /// `unreachable!("a where clause requires union members")` (`definition/union.rs:107`), which is
  /// the tell that the constraint is real and not a tidy-up.
  ///
  /// Written once and reached by both sites for the reason [`constrained_fields`] records.
  fn constrained_union_members<'inp, Src, Ctx>(inp, konst: Constness) {
    let members = peek_kind::<Src, Ctx>(inp)? == Some(Kind::Equal);
    if members {
      union_member_types::<Src, Ctx>(inp, konst)?;
    }
    if peek_as::<Src, Ctx, Keyword>(inp)? == Some(Keyword::Where) {
      if !members {
        recover::report_unexpected::<Src, Ctx>(inp, UNION_MEMBERS_HEADS)?;
      }
      optional_where_clause::<Src, Ctx>(inp, konst.type_at())?;
    }
    Ok(())
  }

  /// `Description? enum DefinitionName ImplementInterfaces? Directives[Const]? EnumValuesDefinition?
  /// DefaultValue?`
  ///
  /// The one type definition with **no** `where` clause at all — `enum_after_keyword` does not call
  /// `try_where_clause`. The default ends the definition, read at an item's end.
  fn enum_type_definition<'inp, Src, Ctx>(
    inp,
    mark: EventMark,
    konst: Constness,
    items: impl Items,
  ) {
    node_at(
      mark,
      K::EnumTypeDefinition.raw(),
      |inp: &mut GraphqlxLosslessInput<'inp, '_, Src, Ctx>| {
        expect::<Src, Ctx>(inp, Kind::Identifier)?;
        definition_name::<Src, Ctx>(inp, konst.type_at())?;
        optional_implements::<Src, Ctx>(inp, konst)?;
        header_directives::<Src, Ctx>(inp, konst, BodyHeader)?;
        if peek_kind::<Src, Ctx>(inp)? == Some(Kind::LBrace) {
          enum_values_definition::<Src, Ctx>(inp, konst)?;
        }
        optional_item_default::<Src, Ctx>(inp, konst, items)
      },
    )
    .parse_input(inp)
  }

  /// `Description? input DefinitionName ImplementInterfaces? Directives[Const]? WhereClause?
  /// InputFieldsDefinition?`
  ///
  /// The third of divergence 16's five sites; the constraint is [`constrained_fields`]'s, with the
  /// input-object block. A default after the body is refused by [`refused_default`] and read all
  /// the same.
  fn input_object_type_definition<'inp, Src, Ctx>(
    inp,
    mark: EventMark,
    konst: Constness,
    items: impl Items,
  ) {
    node_at(
      mark,
      K::InputObjectTypeDefinition.raw(),
      |inp: &mut GraphqlxLosslessInput<'inp, '_, Src, Ctx>| {
        expect::<Src, Ctx>(inp, Kind::Identifier)?;
        definition_name::<Src, Ctx>(inp, konst.type_at())?;
        optional_implements::<Src, Ctx>(inp, konst)?;
        header_directives::<Src, Ctx>(inp, konst, FieldsHeader)?;
        constrained_fields::<Src, Ctx>(inp, true, konst)?;
        refused_default::<Src, Ctx>(inp, konst, items)
      },
    )
    .parse_input(inp)
  }

  /// `Description? directive @ DefinitionName ArgumentsDefinition? Directives[Const]? repeatable?
  /// on DirectiveLocations WhereClause?`
  ///
  /// The one definition whose tail is mandatory in two places: the `@` before its name, and the
  /// `on` before its locations.
  ///
  /// # Divergence 18: the `where` is a trailing suffix and forces nothing
  ///
  /// It is also the position that makes the `where` continuation's *second* lookahead token
  /// load-bearing — see [`super::generic`]'s module docs. Nothing follows the clause inside this
  /// definition, so the next top-level keyword is what the continuation test must decline on.
  ///
  /// `items` says what the root around it reads, which the location rule asks.
  fn directive_definition<'inp, Src, Ctx>(
    inp,
    mark: EventMark,
    konst: Constness,
    items: impl Items,
  ) {
    node_at(
      mark,
      K::DirectiveDefinition.raw(),
      |inp: &mut GraphqlxLosslessInput<'inp, '_, Src, Ctx>| {
        expect::<Src, Ctx>(inp, Kind::Identifier)?;
        expect::<Src, Ctx>(inp, Kind::At)?;
        definition_name::<Src, Ctx>(inp, konst.type_at())?;
        if peek_kind::<Src, Ctx>(inp)? == Some(Kind::LParen) {
          header_arguments_definition::<Src, Ctx>(inp, konst, DirectiveHeader)?;
        }
        // The definition's own directives, after its arguments and before `repeatable` (draft
        // §3.13). No `@` opens no node.
        header_directives::<Src, Ctx>(inp, konst, DirectiveHeader)?;
        // `repeatable` is a contextual keyword and a flag, not a node: the token is in the tree and
        // the kind space has no image for it.
        if peek_as::<Src, Ctx, Keyword>(inp)? == Some(Keyword::Repeatable) {
          expect::<Src, Ctx>(inp, Kind::Identifier)?;
        }
        if peek_as::<Src, Ctx, Keyword>(inp)? == Some(Keyword::On) {
          expect::<Src, Ctx>(inp, Kind::Identifier)?;
        } else {
          // Reported, and nothing is consumed: an absent `on` leaves whatever follows to the
          // locations below.
          recover::report_unexpected::<Src, Ctx>(inp, NAME_HEADS)?;
        }
        // The head check keeps `directive_locations` from opening a zero-width node for
        // `directive @d on`, and it is what makes the empty form report exactly once. A name there
        // is asked first: one whose spelling is no location's is reported at once, and where the
        // locations end in front of it nothing is consumed and the item loop reads the definition
        // that starts there.
        match peek_kind::<Src, Ctx>(inp)? {
          Some(Kind::Pipe) => directive_locations::<Src, Ctx>(inp, items)?,
          Some(Kind::Identifier) => {
            let mut ends = false;
            location_name::<Src, Ctx>(inp, items, &mut ends)?;
            if !ends {
              directive_locations::<Src, Ctx>(inp, items)?;
            }
          }
          _ => recover::report_unexpected::<Src, Ctx>(inp, NAME_HEADS)?,
        }
        optional_where_clause::<Src, Ctx>(inp, konst.type_at())
      },
    )
    .parse_input(inp)
  }

  /// `Description? schema Directives[Const]? { RootOperationTypeDefinition+ }`
  ///
  /// The block is **not** optional — `schema_after_keyword` calls `root_operation_types_definition`
  /// directly rather than through a `try_` wrapper — so an absent one is reported. There is no
  /// `where` clause on a schema.
  fn schema_definition<'inp, Src, Ctx>(inp, mark: EventMark, konst: Constness) {
    node_at(
      mark,
      K::SchemaDefinition.raw(),
      |inp: &mut GraphqlxLosslessInput<'inp, '_, Src, Ctx>| {
        expect::<Src, Ctx>(inp, Kind::Identifier)?;
        header_directives::<Src, Ctx>(inp, konst, BodyHeader)?;
        if peek_kind::<Src, Ctx>(inp)? == Some(Kind::LBrace) {
          root_operation_types_definition::<Src, Ctx>(inp, konst)
        } else {
          recover::report_unexpected::<Src, Ctx>(inp, ROOT_OPERATION_TYPES_HEADS)
        }
      },
    )
    .parse_input(inp)
  }

  /// Dispatch on a type-system definition's keyword, reading an optional leading description
  /// first. Opens **no** node of its own; the chosen production spends the mark on its own.
  // The document dispatchers all enter at `type_system_definition_at` with a mark they already
  // minted; this description-reading wrapper is reached only from a driver — see
  // `lossless_drivers!` on why the allow is narrowed to the gate rather than written bare.
  #[cfg_attr(not(feature = "test-support"), allow(dead_code))]
  fn type_system_definition<'inp, Src, Ctx>(inp, konst: Constness, items: impl Items) {
    // The head peek first, so the leading trivia it crosses is committed before the mark is minted
    // and therefore lands outside whatever the mark eventually wraps.
    let head = peek_kind::<Src, Ctx>(inp)?;
    let mark = inp.cst_mark();
    if starts_description(head) {
      description::<Src, Ctx>(inp)?;
    }
    type_system_definition_at::<Src, Ctx>(inp, mark, konst, items)
  }

  /// [`type_system_definition`]'s keyword dispatch, with the description already committed and its
  /// `mark` handed in.
  ///
  /// The split is what lets `document.rs`'s three entry dispatchers share this: each of them has
  /// already read the description — it is the thing divergence 22 makes them branch on — and each
  /// minted its own mark before it.
  ///
  /// `konst` is the grammar every definition here hands down to its constant positions and its
  /// types: [`Schema`](Constness::Schema) wherever a definition stands in its own document, and
  /// [`Const`](Constness::Const) in a module an executable document refuses, which reads as that
  /// document's own constant positions read. See `document.rs`'s `mod_definition`. `items` is what
  /// the root around the definition reads, which the location rule asks.
  fn type_system_definition_at<'inp, Src, Ctx>(
    inp,
    mark: EventMark,
    konst: Constness,
    items: impl Items,
  ) {
    match peek_as::<Src, Ctx, Keyword>(inp)? {
      Some(Keyword::Scalar) => scalar_type_definition::<Src, Ctx>(inp, mark, konst, items),
      Some(Keyword::Type) => type_definition::<Src, Ctx>(inp, mark, konst, items),
      Some(Keyword::Interface) => interface_type_definition::<Src, Ctx>(inp, mark, konst, items),
      Some(Keyword::Union) => union_type_definition::<Src, Ctx>(inp, mark, konst, items),
      Some(Keyword::Enum) => enum_type_definition::<Src, Ctx>(inp, mark, konst, items),
      Some(Keyword::Input) => {
        input_object_type_definition::<Src, Ctx>(inp, mark, konst, items)
      }
      Some(Keyword::Schema) => schema_definition::<Src, Ctx>(inp, mark, konst),
      Some(Keyword::Directive) => directive_definition::<Src, Ctx>(inp, mark, konst, items),
      Some(Keyword::Const) => const_definition::<Src, Ctx>(inp, mark, konst, items),
      // A name that is none of the nine, or no name at all. Reported and skipped — `unexpected`
      // consumes at least one token whenever input remains, which is the document loops' only
      // termination argument. The mark is left unspent, and an unspent mark materializes into
      // nothing.
      _ => recover::unexpected::<Src, Ctx>(inp, TYPE_SYSTEM_DEFINITION_HEADS),
    }
  }
}

lossless_drivers! {
  dialect = graphqlx::lossless;

  /// Drivers that run one SDL definition production over a `&str` and hand back the tree it built,
  /// for `tests/lossless_x_definition.rs`.
  mod test_support;

  /// `super::input_value_definition` over `src`, as an input object's field, whose list closes
  /// with `}`.
  fn parse_input_value_definition => input_value_definition [
    Constness::SCHEMA,
    crate::graphqlx::lossless::value::Member::InBraces,
  ];

  /// `super::arguments_definition` over `src`.
  fn parse_arguments_definition => arguments_definition [Constness::SCHEMA];

  /// `super::field_definition` over `src`.
  fn parse_field_definition => field_definition [Constness::SCHEMA];

  /// `super::fields_definition` over `src`.
  fn parse_fields_definition => fields_definition [Constness::SCHEMA];

  /// `super::input_fields_definition` over `src` — the block whose members are input values.
  fn parse_input_fields_definition => input_fields_definition [Constness::SCHEMA];

  /// `super::implements_interfaces` over `src`.
  fn parse_implements_interfaces => implements_interfaces [Constness::SCHEMA];

  /// `super::union_member_types` over `src`.
  fn parse_union_member_types => union_member_types [Constness::SCHEMA];

  /// `super::directive_locations` over `src` — the only door to `directive_location`. A name at
  /// the head of `src` is the caller's to ask, as `directive_definition` asks it, so a `src` that
  /// leads with no `|` leads with a valid location. Behind a `|`, at a type-system root's items.
  fn parse_directive_locations => directive_locations [super::super::recover::SchemaItems];

  /// `super::enum_values_definition` over `src` — the only door to `enum_value_definition`.
  fn parse_enum_values_definition => enum_values_definition [Constness::SCHEMA];

  /// `super::root_operation_types_definition` over `src` — the only door to
  /// `root_operation_type_definition`.
  fn parse_root_operation_types_definition => root_operation_types_definition [Constness::SCHEMA];

  /// `super::schema_definition` over `src`.
  fn parse_schema_definition => schema_definition (mark) [Constness::SCHEMA];

  /// `super::directive_definition` over `src`.
  fn parse_directive_definition => directive_definition (mark) [
    Constness::SCHEMA,
    super::super::recover::SchemaItems,
  ];

  /// `super::type_system_definition` over `src` — the entry every SDL definition position uses,
  /// and the only door to the six `*_type_definition` productions.
  fn parse_type_system_definition => type_system_definition [
    Constness::SCHEMA,
    super::super::recover::SchemaItems,
  ];
}
