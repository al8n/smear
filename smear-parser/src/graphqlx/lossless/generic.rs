//! The generic-parameter and `where`-clause productions an executable definition reaches:
//! `DefinitionTypeParam`, `DefinitionTypeGenerics`, `DefinitionName`,
//! `ExecutableDefinitionTypeGenerics`, `ExecutableDefinitionName`, `WherePredicate` and
//! `WhereClause`.
//!
//! The conventions are `value.rs`'s and are not repeated here.
//!
//! # Nothing in this file is a port
//!
//! GraphQL has no generic parameters, no `where` clause and no definition-name node. Every
//! production below is written against `graphqlx/syntactic/generic/mod.rs` directly, and the habit
//! the previous tasks build — fork the GraphQL production and edit it — has nothing to fork.
//!
//! # Why these seven are here and not in Task 13's file
//!
//! The plan lists the whole generic family under Task 13, and Task 11's own production list
//! depends on seven of them: divergence 13 needs both executable generic lists, divergence 19
//! needs the `where` clause, and an operation's name is a
//! [`DefinitionName`](K::DefinitionName) — `named_operation_after_head` calls
//! `try_definition_name`, not the executable one (`graphqlx/syntactic/executable/mod.rs:469`), so
//! `query Q<T = Int>` is grammatical and the parameter-with-default shape is reachable from here.
//! Writing them twice, or writing a narrower stand-in for Task 13 to replace, both cost more than
//! writing them once in the file they belong to. Task 13 added the extension family below them.
//!
//! # The three generic lists are three node kinds, and the difference is their members
//!
//! | node | member | reached from |
//! |---|---|---|
//! | [`DefinitionTypeGenerics`](K::DefinitionTypeGenerics) | `Name ('=' Type)?` — a node | a definition's name |
//! | [`ExtensionTypeGenerics`](K::ExtensionTypeGenerics) | a bare `Name` token | an extension's target |
//! | [`ExecutableDefinitionTypeGenerics`](K::ExecutableDefinitionTypeGenerics) | a bare `Name` token | a fragment's header and its name |
//!
//! Only the first has a member node, because only its member can carry something —
//! `ExtensionTypeParam` is excluded from the kind space by the census's *one token is not a
//! region* rule and the executable list's members were never a production at all. The lower two
//! rows are one production under two kinds; see `angle_name_list`.
//!
//! # The `where` continuation test needs **two** significant tokens, and one position proves it
//!
//! `graphqlx/syntactic/generic/mod.rs`'s `where_clause_after_where` decides whether another
//! predicate follows with a two-token window: `(Identifier, Colon | PathSeparator | LAngle)` or
//! `(Tilde | Caret | DotDot, PathSeparator)`, and behind an operation's or a fragment's keyword
//! with a `<` behind it, the token behind the arguments. A one-token test — *does a `TypePath`
//! start here?* — is exact wherever the clause is followed by a token that cannot start one, which
//! covers divergence 19's two executable sites and divergence 16's five block sites, because a `{`
//! follows all seven.
//!
//! It is **wrong** at the eighth. Divergence 18 puts a `where` at the *end* of a directive
//! definition, forcing nothing after it, so `directive @d on FIELD where A: B` followed by
//! `type X { f: Int }` presents an ordinary `Identifier` that belongs to the next definition. A
//! one-token test consumes `type` as another predicate's bounded type, fails on the missing `:`,
//! and costs the whole `ObjectTypeDefinition` — on **valid** input. A scalar definition's `where`
//! ends the definition the same way, and the same question decides where it stops.
//!
//! So this module's `where_clause` asks the two-token question, and behind an item's keyword the
//! question of the token behind its arguments, in one look-ahead at each head, `where_goes_on`,
//! which is given back: the trivia it crosses is lexed once by it and once by the read behind it,
//! and no other read crosses it (Codex #323 R6). A fixed `peek::<U2>()` cannot serve, for the
//! reason `peek_second_kind` gives: the second significant token may stand behind any number of
//! trivia tokens.

use smear_lexer::graphqlx::lossless::LosslessTokenKind as Kind;
use tokora::ParseInput as _;

use crate::graphqlx::kinds::SyntaxKind as K;

use super::coverage::node;

use super::{
  GraphqlxLosslessInput, Keyword, recover,
  recover::{
    ANGLE_CLOSER_HEADS, Goes, NAME_HEADS, Of, PATH_HEADS, closes_enclosing_block, opener_span,
  },
  trivia::{eat_if, expect, peek_as, peek_kind},
  ty::{TypeAt, path, type_path, type_ref},
};

use crate::lossless::{lossless_drivers, lossless_production};

/// What a `where` clause reads at a head behind a predicate, as `where_goes_on` decides it.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub(crate) enum WhereGoes {
  /// The clause ends in front of the head.
  End,
  /// Another predicate stands at the head.
  Predicate,
  /// Another predicate, whose type is a name an item's head may stand at, with arguments the
  /// look-ahead read whole and a `:` behind them: no item starts inside them.
  Read,
  /// The look-ahead met a stop at the head or at the token behind it, which the clause meets
  /// again for real.
  Stop,
}

lossless_production! {
  dialect = graphqlx::lossless;
  expressions;

  /// `Name ('=' Type)?` — one declared generic parameter.
  ///
  /// **Precondition: the head is an `Identifier`.** Its two callers both check, so the `expect`
  /// below can only fail on a stream that changed under it.
  ///
  /// The default is `= Type`, **not** a [`DefaultValue`](K::DefaultValue): the `=` here introduces
  /// a type reference, and reusing `default_value` would put a value node where a type belongs.
  /// The two spell the same token and mean different things. `at` is where the type is read: an
  /// operation's parameter is an executable document's, a definition's a schema's.
  fn definition_type_param<'inp, Src, Ctx>(inp, at: TypeAt) {
    node(
      K::DefinitionTypeParam.raw(),
      |inp: &mut GraphqlxLosslessInput<'inp, '_, Src, Ctx>| {
        expect::<Src, Ctx>(inp, Kind::Identifier)?;
        if eat_if::<Src, Ctx>(inp, Kind::Equal)? {
          type_ref::<Src, Ctx>(inp, at)?;
        }
        Ok(())
      },
    )
    .parse_input(inp)
  }

  /// `< DefinitionTypeParam+ >` — the parameters a definition declares.
  ///
  /// Nonempty: the syntactic layer's `refuse_empty_angles` refuses `<>` at its `>`, an unexpected
  /// token, and the empty spelling is reported at the same `>`, with
  /// [`crate::lossless::recover::report_unexpected`] rather than
  /// [`crate::lossless::recover::unexpected`]: the report consumes nothing, so the `>` is still
  /// the loop's to eat and `<>` closes on its own delimiter. Reaching for the consuming form here
  /// would eat that `>` — a closer is a depth-zero sync point — and the list would then run to end
  /// of input hunting a closer it had already swallowed.
  ///
  /// A `}` of a block around the list ends it unclosed, by [`closes_enclosing_block`]: a
  /// definition inside a module leaves the module's brace to the module. `at` is
  /// [`definition_type_param`]'s.
  fn definition_type_generics<'inp, Src, Ctx>(inp, at: TypeAt) {
    let mut frame = super::descend::<Src, Ctx>(inp)?;
    let inp = &mut *frame;
    node(
      K::DefinitionTypeGenerics.raw(),
      |inp: &mut GraphqlxLosslessInput<'inp, '_, Src, Ctx>| {
        expect::<Src, Ctx>(inp, Kind::LAngle)?;
        let open = opener_span(inp.span().end());
        let open_at: usize = inp.state().brace_depth();
        let opened: usize = inp.state().depth();
        // `<>` is reported here rather than after the loop, where the diagnostic would point past
        // the closer it is about.
        if peek_kind::<Src, Ctx>(inp)? == Some(Kind::RAngle) {
          recover::report_unexpected::<Src, Ctx>(inp, NAME_HEADS)?;
        }
        let mut frontier = recover::Frontier::default();
        loop {
          if eat_if::<Src, Ctx>(inp, Kind::RAngle)? {
            return Ok(());
          }
          match peek_kind::<Src, Ctx>(inp)? {
            None => return recover::unclosed_angle::<Src, Ctx>(inp, open),
            Some(Kind::RBrace) if closes_enclosing_block(open_at, inp.state().brace_depth()) => {
              return recover::report_unexpected::<Src, Ctx>(inp, ANGLE_CLOSER_HEADS);
            }
            // In a schema position the parameters end in front of an item's head where they
            // cannot go on, their `>` reported missing where they cannot.
            Some(
              head @ (Kind::Identifier | Kind::InlineString | Kind::BlockString | Kind::LBrace),
            ) if at.policy().is_some() =>
            {
              let mut ends = false;
              if let Some(policy) = at.policy() {
                recover::ends_at_item::<Src, Ctx>(
                  inp,
                  policy,
                  Goes::Run(Of::Params),
                  Kind::RAngle,
                  ANGLE_CLOSER_HEADS,
                  opened,
                  &mut frontier,
                  &mut ends,
                )?;
              }
              if ends {
                return Ok(());
              }
              if head == Kind::Identifier {
                definition_type_param::<Src, Ctx>(inp, at)?
              } else {
                recover::unexpected::<Src, Ctx>(inp, NAME_HEADS)?
              }
            }
            Some(Kind::Identifier) => definition_type_param::<Src, Ctx>(inp, at)?,
            Some(_) => recover::unexpected::<Src, Ctx>(inp, NAME_HEADS)?,
          }
        }
      },
    )
    .parse_input(inp)
  }

  /// `Name DefinitionTypeGenerics?` — a definition's name, and an operation's.
  ///
  /// **Precondition: the head is an `Identifier`.** Every caller dispatches on it, and that peek
  /// is what commits the leading trivia so the node starts at its own first token. `at` is
  /// [`definition_type_param`]'s: an operation's is an executable document's.
  fn definition_name<'inp, Src, Ctx>(inp, at: TypeAt) {
    peek_kind::<Src, Ctx>(inp)?;
    node(
      K::DefinitionName.raw(),
      |inp: &mut GraphqlxLosslessInput<'inp, '_, Src, Ctx>| {
        expect::<Src, Ctx>(inp, Kind::Identifier)?;
        if peek_kind::<Src, Ctx>(inp)? == Some(Kind::LAngle) {
          definition_type_generics::<Src, Ctx>(inp, at)?;
        }
        Ok(())
      },
    )
    .parse_input(inp)
  }

  /// `< Name+ >` under `kind` — the shape **two** of the three generic lists have.
  ///
  /// Their members are **bare `Name` tokens**, not nodes: `generic/mod.rs:279` and `:309` both
  /// repeat `take_name`, and the census gives one identifier token no kind of its own. A port of
  /// [`definition_type_generics`] that kept the member node here would nest a
  /// `DefinitionTypeParam` inside a list that declares no defaults, which re-prints identically.
  ///
  /// The node kind is a parameter rather than the two lists being written out twice: they differ
  /// in nothing else, and the one thing that *must* differ — which kind — is then impossible to
  /// get wrong by editing one copy. It is also what a typed accessor distinguishes them by, since
  /// `< T >` is the same bytes in both positions.
  ///
  /// It leaves a `}` of a block around it as [`definition_type_generics`] does.
  fn angle_name_list<'inp, Src, Ctx>(inp, kind: K) {
    let mut frame = super::descend::<Src, Ctx>(inp)?;
    let inp = &mut *frame;
    node(
      kind.raw(),
      |inp: &mut GraphqlxLosslessInput<'inp, '_, Src, Ctx>| {
        expect::<Src, Ctx>(inp, Kind::LAngle)?;
        let open = opener_span(inp.span().end());
        let open_at: usize = inp.state().brace_depth();
        // `<>` is reported, and the report consumes nothing so the `>` is still the loop's.
        if peek_kind::<Src, Ctx>(inp)? == Some(Kind::RAngle) {
          recover::report_unexpected::<Src, Ctx>(inp, NAME_HEADS)?;
        }
        loop {
          if eat_if::<Src, Ctx>(inp, Kind::RAngle)? {
            return Ok(());
          }
          match peek_kind::<Src, Ctx>(inp)? {
            None => return recover::unclosed_angle::<Src, Ctx>(inp, open),
            Some(Kind::RBrace) if closes_enclosing_block(open_at, inp.state().brace_depth()) => {
              return recover::report_unexpected::<Src, Ctx>(inp, ANGLE_CLOSER_HEADS);
            }
            Some(Kind::Identifier) => {
              expect::<Src, Ctx>(inp, Kind::Identifier)?;
            }
            Some(_) => recover::unexpected::<Src, Ctx>(inp, NAME_HEADS)?,
          }
        }
      },
    )
    .parse_input(inp)
  }

  /// `< Name+ >` — the generic list an executable definition declares.
  fn executable_definition_type_generics<'inp, Src, Ctx>(inp) {
    angle_name_list::<Src, Ctx>(inp, K::ExecutableDefinitionTypeGenerics)
  }

  /// `< Name+ >` — the generic **arguments** a type-system extension applies.
  ///
  /// Divergence 14's third row: a definition *declares* parameters and may default them
  /// ([`definition_type_generics`]), an extension *applies* arguments and may not
  /// (`generic/mod.rs:284-300`). The two are the same bytes for `<T>`, so the node kind is the
  /// only thing that tells a consumer which side of that it is looking at.
  fn extension_type_generics<'inp, Src, Ctx>(inp) {
    angle_name_list::<Src, Ctx>(inp, K::ExtensionTypeGenerics)
  }

  /// `Path ExtensionTypeGenerics?` — a type-system extension's target.
  ///
  /// **A [`Path`](K::Path), where [`definition_name`] takes a bare `Name`** — `extension_name`
  /// calls `path` and `definition_name` calls `take_name` (`generic/mod.rs:363` against `:327`).
  /// `extend type ns::T` names a qualified target and `type ns::T` does not, and the two spell one
  /// identifier for the simple case, so the nesting is the only witness.
  ///
  /// **Precondition: the head starts a path.** Task 14's extension dispatchers decide that, and
  /// their peek is what commits the leading trivia.
  fn extension_name<'inp, Src, Ctx>(inp) {
    peek_kind::<Src, Ctx>(inp)?;
    node(
      K::ExtensionName.raw(),
      |inp: &mut GraphqlxLosslessInput<'inp, '_, Src, Ctx>| {
        path::<Src, Ctx>(inp)?;
        if peek_kind::<Src, Ctx>(inp)? == Some(Kind::LAngle) {
          extension_type_generics::<Src, Ctx>(inp)?;
        }
        Ok(())
      },
    )
    .parse_input(inp)
  }

  /// `Name ExecutableDefinitionTypeGenerics?` — an executable definition's name.
  ///
  /// **Precondition: the head is an `Identifier`**, checked by the caller, whose peek commits the
  /// leading trivia.
  ///
  /// The generics this node may hold are the name's **own**, and they are not the implementation
  /// generics a fragment declares before it — see [`super::executable::fragment_definition`] for
  /// the two-list shape divergence 13 names.
  /// `Name ExecutableDefinitionTypeGenerics?` — **and the name is not `on`**.
  ///
  /// The draft's `FragmentName : Name but not on`, on the lossless side. This node is the
  /// fragment-name production — a fragment is the only executable definition whose name is one of
  /// these, and this is its only caller — so the exclusion has one home here where the vanilla
  /// dialect has to put it in `fragment_definition`, its name being a bare token of the definition.
  ///
  /// The report **consumes nothing**: the `expect` below is what makes the progress the document
  /// loop needs, so the name reaches the tree either way and `text()` still round-trips. That is
  /// the vanilla dialect's arrangement exactly, and it is what keeps gate 1 honest — a document
  /// the syntactic parser rejects now reports here too.
  ///
  /// GraphQLx accepted `fragment on on T { f }` in both suites until al8n/smear#58; see the
  /// syntactic twin's header for why the rule arrived with the projection.
  fn executable_definition_name<'inp, Src, Ctx>(inp) {
    peek_kind::<Src, Ctx>(inp)?;
    node(
      K::ExecutableDefinitionName.raw(),
      |inp: &mut GraphqlxLosslessInput<'inp, '_, Src, Ctx>| {
        if peek_as::<Src, Ctx, Keyword>(inp)? == Some(Keyword::On) {
          recover::report_unexpected::<Src, Ctx>(inp, NAME_HEADS)?;
        }
        expect::<Src, Ctx>(inp, Kind::Identifier)?;
        if peek_kind::<Src, Ctx>(inp)? == Some(Kind::LAngle) {
          executable_definition_type_generics::<Src, Ctx>(inp)?;
        }
        Ok(())
      },
    )
    .parse_input(inp)
  }

  /// `TypePath ':' TypePath ('&' TypePath)*`
  ///
  /// **Precondition: the head starts a path.** [`where_clause`] checks it; the check is also what
  /// keeps the mandatory first bound's `type_path` from returning `Err` and aborting the clause.
  ///
  /// The bounds after the first are gated on the `&`, so a predicate ends the moment one is
  /// absent — which is what lets the clause's own loop see the next predicate's head.
  ///
  /// The loop's `report_unexpected` consumes nothing, which is normally unsafe inside a loop that
  /// continues; here the only path back round is through an `eat_if` that consumed an `&`, so the
  /// iteration cannot starve.
  ///
  /// `at` is where the paths' type arguments are read: an operation's clause is an executable
  /// document's, a definition's a schema's.
  fn where_predicate<'inp, Src, Ctx>(inp, at: TypeAt) {
    node(
      K::WherePredicate.raw(),
      |inp: &mut GraphqlxLosslessInput<'inp, '_, Src, Ctx>| {
        type_path::<Src, Ctx>(inp, at)?;
        where_bounds::<Src, Ctx>(inp, at)
      },
    )
    .parse_input(inp)
  }

  /// A predicate's `:` and its bounds, `TypePath ('&' TypePath)*`, into the node its caller
  /// opened. A bound's leading `::` reaches [`path`], which refuses it as the
  /// syntactic layer's path does, `leading-path-separator`, and reads the bound behind it (Codex
  /// #323 R5).
  fn where_bounds<'inp, Src, Ctx>(inp, at: TypeAt) {
    expect::<Src, Ctx>(inp, Kind::Colon)?;
    loop {
      match peek_kind::<Src, Ctx>(inp)? {
        Some(
          Kind::Identifier | Kind::Tilde | Kind::DotDot | Kind::Caret | Kind::PathSeparator,
        ) => type_path::<Src, Ctx>(inp, at)?,
        // A `:` or an `&` with nothing after it. Reported without consuming: whatever is here
        // belongs to the next component, and `type_path` above already made this production's
        // progress.
        _ => recover::report_unexpected::<Src, Ctx>(inp, PATH_HEADS)?,
      }
      if !eat_if::<Src, Ctx>(inp, Kind::Ampersand)? {
        return Ok(());
      }
    }
  }

  /// A predicate whose type is a name an item's head may stand at, with type arguments that
  /// [`where_goes_on`] read whole and a `:` behind them: `fragment<U>: C`. The type is read where
  /// no item starts, since none starts inside arguments that close with their `:` behind them,
  /// and no recovery inside them asks, or reads ahead again what the look-ahead read. The bounds
  /// are read as every predicate's are.
  fn read_where_predicate<'inp, Src, Ctx>(inp, at: TypeAt) {
    node(
      K::WherePredicate.raw(),
      |inp: &mut GraphqlxLosslessInput<'inp, '_, Src, Ctx>| {
        type_path::<Src, Ctx>(inp, at.without_items())?;
        where_bounds::<Src, Ctx>(inp, at)
      },
    )
    .parse_input(inp)
  }

  /// What the clause reads at the head behind a predicate, decided as the syntactic layer's clause
  /// decides it, by ONE look-ahead that is given back (Codex #323 R6): it takes the head and reads
  /// the token behind it, and behind a name an item's head may stand at with a `<` behind it, the
  /// arguments to the `>` that closes them and the token behind that.
  ///
  /// - A name with a `:` or a `::` behind it, or a root's sigil with its `::`, heads a predicate.
  /// - A name with a `<` behind it heads a predicate, but for an operation's keyword and a
  ///   fragment's, which may head the item behind the clause, `fragment<U> F`, where `executable`
  ///   says an executable definition may start behind the definition: there the token behind the
  ///   arguments decides, and a `:` heads a predicate, [`WhereGoes::Read`], as
  ///   [`crate::graphqlx::heads_an_item_with_angles`] says for both layers. The arguments are read
  ///   by [`angles_ahead`] as tokens, which every type's arguments are written with alone. Where
  ///   no executable definition may start, at a type-system root and in a module's body, no item
  ///   starts there, and the name heads a predicate, read directly (Codex #323 R8).
  /// - Anything else ends the clause.
  ///
  /// A lexical error behind the head, or inside the arguments, is no token and no end of input:
  /// the head heads a predicate, which meets the error where it stands and reports it first, as
  /// the syntactic layer's clause reads it (Codex #323 R8). Nothing this read lexes is reported
  /// here.
  ///
  /// So the trivia behind the head, and the arguments behind an item's keyword, are lexed by this
  /// look-ahead once and by the read behind it once: no other read crosses them. A stop it meets
  /// is [`WhereGoes::Stop`], which the clause meets again for real.
  fn where_goes_on<'inp, Src, Ctx>(inp, executable: bool, goes: &mut WhereGoes) {
    #[cfg(all(test, feature = "std"))]
    let from = *inp.offset();
    *goes = inp.look_ahead(|inp| {
      let mut reach = recover::Reach::unbounded(inp.span().end(), *inp.offset());
      let mut goes = WhereGoes::Stop;
      if where_goes_ahead::<Src, Ctx>(inp, executable, &mut reach, &mut goes).is_err() {
        goes = WhereGoes::Stop;
      }
      #[cfg(all(test, feature = "std"))]
      super::recover::relex::record("where", from, *inp.offset());
      goes
    });
    Ok(())
  }

  /// [`where_goes_on`]'s read, inside its look-ahead, through `reach`, which says where a lexical
  /// error stands.
  fn where_goes_ahead<'inp, Src, Ctx>(
    inp,
    executable: bool,
    reach: &mut recover::Reach,
    goes: &mut WhereGoes,
  ) {
    let mut head = None;
    recover::next_kind_ahead::<Src, Ctx>(inp, reach, false, &mut head)?;
    let Some(head) = head else {
      *goes = WhereGoes::End;
      return Ok(());
    };
    let keyword = peek_as::<Src, Ctx, Keyword>(inp)?;
    recover::take_ahead::<Src, Ctx>(inp, reach)?;
    let mut second = None;
    recover::next_kind_ahead::<Src, Ctx>(inp, reach, false, &mut second)?;
    *goes = match (head, second) {
      _ if reach.lexical() => WhereGoes::Predicate,
      (Kind::Identifier, Some(Kind::Colon | Kind::PathSeparator))
      | (Kind::Tilde | Kind::Caret | Kind::DotDot, Some(Kind::PathSeparator)) => {
        WhereGoes::Predicate
      }
      (Kind::Identifier, Some(Kind::LAngle))
        if executable && crate::graphqlx::heads_an_item_with_angles(keyword) =>
      {
        let mut colon = false;
        // A stop inside the arguments decides nothing, and the predicate is the reading probed:
        // the syntactic layer's `angles_end_the_clause` answers `false` to a stop, and its
        // predicate meets the stop for real. Committing here makes the lossless one meet it at
        // the same place, so both layers report it first (Codex #323 R9).
        if angles_ahead::<Src, Ctx>(inp, reach, &mut colon).is_err() {
          *goes = WhereGoes::Predicate;
          return Ok(());
        }
        if colon {
          WhereGoes::Read
        } else if reach.lexical() {
          WhereGoes::Predicate
        } else {
          WhereGoes::End
        }
      }
      (Kind::Identifier, Some(Kind::LAngle)) => WhereGoes::Predicate,
      _ => WhereGoes::End,
    };
    Ok(())
  }

  /// Ahead, from the `<` at the head, the `>` that closes it, every `<` opening one more and every
  /// `>` closing one, across the tokens a type's arguments are written with: names, `::`, a root's
  /// sigils, `[`, `]` and `!`. `colon` says that `>` stands there and a `:` behind it. Any other
  /// token, the end of input, or a lexical error, which `reach` then says, stands in no type's
  /// arguments, and the read stops there with `colon` unset, so it never crosses what an item
  /// behind the arguments would read: a `{`, a `(`, a `=`, a `:`, a string or an `@`. Trivia is
  /// crossed as every read crosses it.
  fn angles_ahead<'inp, Src, Ctx>(inp, reach: &mut recover::Reach, colon: &mut bool) {
    *colon = false;
    let mut open = 0usize;
    loop {
      let mut kind = None;
      recover::next_kind_ahead::<Src, Ctx>(inp, reach, false, &mut kind)?;
      let Some(kind) = kind else {
        return Ok(());
      };
      match kind {
        Kind::LAngle => open += 1,
        Kind::RAngle => {
          open = open.saturating_sub(1);
          if open == 0 {
            recover::take_ahead::<Src, Ctx>(inp, reach)?;
            let mut next = None;
            recover::next_kind_ahead::<Src, Ctx>(inp, reach, false, &mut next)?;
            *colon = next == Some(Kind::Colon);
            return Ok(());
          }
        }
        Kind::Identifier
        | Kind::PathSeparator
        | Kind::Tilde
        | Kind::DotDot
        | Kind::Caret
        | Kind::LBracket
        | Kind::RBracket
        | Kind::Bang => {}
        _ => return Ok(()),
      }
      recover::take_ahead::<Src, Ctx>(inp, reach)?;
    }
  }

  /// `where WherePredicate+`
  ///
  /// **Precondition: the head is an `Identifier` spelled `where`**, which every caller reads
  /// through [`peek_as`] before dispatching here; the keyword is consumed with a plain `expect`
  /// and not re-tested, the ruling Task 10 recorded for the reserved value spellings.
  ///
  /// The continuation test is the syntactic parser's, reproduced: its two-token window, the module
  /// docs giving the position that makes the second token load-bearing, and behind an item's
  /// keyword with a `<` behind it the token behind the type's arguments, all read by the one
  /// look-ahead [`where_goes_on`] makes at each head. `at` is [`where_predicate`]'s.
  fn where_clause<'inp, Src, Ctx>(inp, at: TypeAt) {
    peek_kind::<Src, Ctx>(inp)?;
    node(
      K::WhereClause.raw(),
      |inp: &mut GraphqlxLosslessInput<'inp, '_, Src, Ctx>| {
        expect::<Src, Ctx>(inp, Kind::Identifier)?;
        // The mandatory first predicate. Guarded rather than required, so a `where` with nothing
        // after it costs one diagnostic instead of the enclosing definition.
        match peek_kind::<Src, Ctx>(inp)? {
          Some(
            Kind::Identifier | Kind::Tilde | Kind::DotDot | Kind::Caret | Kind::PathSeparator,
          ) => where_predicate::<Src, Ctx>(inp, at)?,
          _ => return recover::report_unexpected::<Src, Ctx>(inp, PATH_HEADS),
        }
        // The syntactic layer's continuation test, reproduced by one look-ahead at each head,
        // which `where_goes_on` makes. Every arm that continues consumes the head, so the loop
        // makes progress on every turn it takes.
        loop {
          if !matches!(
            peek_kind::<Src, Ctx>(inp)?,
            Some(Kind::Identifier | Kind::Tilde | Kind::Caret | Kind::DotDot)
          ) {
            return Ok(());
          }
          let mut goes = WhereGoes::End;
          where_goes_on::<Src, Ctx>(inp, at.executable_follows(), &mut goes)?;
          match goes {
            WhereGoes::Predicate => where_predicate::<Src, Ctx>(inp, at)?,
            WhereGoes::Read => read_where_predicate::<Src, Ctx>(inp, at)?,
            WhereGoes::End => return Ok(()),
            // The stop again, for real, as `peek_second_kind` meets one: taking the head and
            // reading the token behind it is what the look-ahead stopped at.
            WhereGoes::Stop => {
              inp.try_expect_or_stop(|_| true)?;
              peek_kind::<Src, Ctx>(inp)?;
              return Ok(());
            }
          }
        }
      },
    )
    .parse_input(inp)
  }

  /// [`where_clause`] when a `where` is here, and nothing at all when it is not.
  ///
  /// The spelling test is the atom that reads it — `where` is an ordinary identifier token to the
  /// lexer — and it happens **outside** any node this opens, so a definition with no clause keeps
  /// the trivia the peek crossed in its own node rather than in a `WhereClause` that should not
  /// exist. `Directives`' absent-run rule, applied to the other undelimited optional shape. `at`
  /// is [`where_predicate`]'s.
  fn optional_where_clause<'inp, Src, Ctx>(inp, at: TypeAt) {
    if peek_as::<Src, Ctx, Keyword>(inp)? == Some(Keyword::Where) {
      return where_clause::<Src, Ctx>(inp, at);
    }
    Ok(())
  }
}

lossless_drivers! {
  dialect = graphqlx::lossless;

  /// Drivers that run one generic or `where` production over a `&str` and hand back the tree it
  /// built, for `tests/lossless_x_selection.rs`. Each reads a type where an executable document
  /// reads one.
  mod test_support;

  /// `super::definition_type_generics` over `src` — the list whose members are nodes.
  fn parse_definition_type_generics => definition_type_generics [super::TypeAt::Executable];

  /// `super::definition_name` over `src` — the name an operation and (from Task 12) every SDL
  /// definition reaches.
  fn parse_definition_name => definition_name [super::TypeAt::Executable];

  /// `super::executable_definition_type_generics` over `src` — the list whose members are bare
  /// name tokens.
  fn parse_executable_definition_type_generics => executable_definition_type_generics;

  /// `super::extension_type_generics` over `src` — the same shape under the other kind.
  fn parse_extension_type_generics => extension_type_generics;

  /// `super::extension_name` over `src` — the target of every type-system extension.
  fn parse_extension_name => extension_name;

  /// `super::executable_definition_name` over `src`.
  fn parse_executable_definition_name => executable_definition_name;

  /// `super::where_predicate` over `src`, on its own — the production a malformed clause would
  /// otherwise only be observable through.
  fn parse_where_predicate => where_predicate [super::TypeAt::Executable];

  /// `super::where_clause` over `src` — the committed form, whose `where` is already known to be
  /// there.
  fn parse_where_clause => where_clause [super::TypeAt::Executable];
}
