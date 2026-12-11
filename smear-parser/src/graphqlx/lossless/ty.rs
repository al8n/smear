//! Paths and type references: `Path`, `TypeGenerics`, `TypePath`, `DefinitionTypePath` and
//! `ListType`.
//!
//! The conventions are `value.rs`'s and are not repeated here.
//!
//! # `!` is folded into the node it follows — there is no non-null wrapper
//!
//! GraphQL's lossless CST has a `NonNullType` node that wraps the type it modifies. **GraphQLx's
//! kind space has no such kind, and that is a derived fact rather than a preference.**
//! `graphqlx/syntactic/ty.rs:215-229` builds `DefinitionTypePath` and `ListType` each carrying its
//! own `required: bool`; nothing in the GraphQLx grammar or AST names a non-null node, so Task 8's
//! census — which fails on a kind that names nothing in GraphQLx's own sources — could not have
//! admitted one.
//!
//! The consequence for this file is concrete: the `!` is a [`Bang`](K::Bang) **token child of the
//! type node**, so every type production consumes its own optional `!` from *inside* its `node(…)`
//! closure. A production that ate the `!` outside its node would leave it as a sibling, which
//! round-trips identically and is wrong about which type is non-null.
//!
//! # A path commits its leading trivia before its node opens
//!
//! `node(…)` opens the node and *then* runs the inner parser, so an `expect`'s trivia skip would
//! run inside a node that is already open and the leading trivia would land in the node's range — a
//! `Path` spanning `" Q"` rather than `"Q"`. Phase A shipped exactly that bug for `NamedType` and
//! had to re-bless six goldens to fix it. Every production here that can be reached without a
//! dispatch peek in front of it opens with `peek_kind`, which is the atom set's only door to the
//! skip; where the caller has already peeked, the skip finds nothing and the peek is served out of
//! the cache.

use smear_lexer::graphqlx::lossless::LosslessTokenKind as Kind;
use tokora::ParseInput as _;

use crate::graphqlx::kinds::SyntaxKind as K;

use super::coverage::node;

use super::{
  GraphqlxLosslessInput, recover,
  recover::{
    ANGLE_CLOSER_HEADS, Goes, LIST_CLOSER_HEADS, Of, Owners, PATH_HEADS, Policy, TYPE_HEADS,
    closes_enclosing_block, is_closer, opener_span, starts_type,
  },
  trivia::{eat_if, expect, peek_kind},
  value::block_junk,
};

use crate::lossless::{lossless_drivers, lossless_production};

/// Where a type is read. The three readings part in two places only: at the end of input, where an
/// executable document's type arguments still ask for their first type, and inside a block, where
/// what the productions around a typed form read next is left to them.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub(crate) enum TypeAt {
  /// An executable document's type. Its type arguments read as a schema's do at the end of input:
  /// the `<` is reported unclosed first, as the syntactic layer reports it (Codex #323 R11).
  Executable,
  /// A type-system definition's type, or a schema value's typed form outside a block: type
  /// arguments ask for their first type only where a token stands. It carries the items the loop
  /// around its item reads, which a list left open in it may leave to that loop.
  Schema(Policy),
  /// A typed form's type inside a `const { … }` block, as [`Schema`](Self::Schema) reads one, with
  /// what the productions around the form read next.
  Block(Owners),
}

impl TypeAt {
  /// What the productions around a typed form inside a block read next, inside one.
  const fn owners(self) -> Option<Owners> {
    match self {
      Self::Block(owners) => Some(owners),
      Self::Executable | Self::Schema(_) => None,
    }
  }

  /// The items the loop around a schema position's item reads, which a list left open in it may
  /// leave to that loop; at no other position does a list ask.
  pub(crate) const fn policy(self) -> Option<Policy> {
    match self {
      Self::Schema(policy) => Some(policy),
      Self::Executable | Self::Block(_) => None,
    }
  }

  /// This position for what a production reading `kind` next holds: inside a block, the owners
  /// with `kind` beside them.
  const fn with(self, kind: Kind) -> Self {
    match self {
      Self::Block(owners) => Self::Block(owners.with(kind)),
      other => other,
    }
  }

  /// Whether an executable definition may start behind the definition whose type is read here: at
  /// an executable document's root, and at a mixed root outside a module's body. Only there may a
  /// name spelled like an operation's or a fragment's keyword, with a `<` behind it, behind a
  /// `where` clause's predicate, head the item behind the clause (Codex #323 R8).
  pub(crate) const fn executable_follows(self) -> bool {
    match self {
      Self::Executable => true,
      Self::Schema(policy) => policy.executable_follows(),
      Self::Block(_) => false,
    }
  }

  /// This position where no item starts: a schema's, under its policy inside a body, which every
  /// recovery inside it reads as no item's head.
  pub(crate) const fn without_items(self) -> Self {
    match self {
      Self::Schema(policy) => Self::Schema(policy.in_body()),
      other => other,
    }
  }
}

lossless_production! {
  dialect = graphqlx::lossless;
  expressions;

  /// The `:: Name` suffixes of a path, with the first name already consumed.
  ///
  /// Opens no node: it is the tail of whichever node its caller opened. Two callers — [`path`] and
  /// `value.rs`'s `collection_or_enum`, which has to consume a `set`/`map` keyword before it can
  /// know whether a path is being built at all.
  fn path_tail<'inp, Src, Ctx>(inp) {
    while eat_if::<Src, Ctx>(inp, Kind::PathSeparator)? {
      expect::<Src, Ctx>(inp, Kind::Identifier)?;
    }
    Ok(())
  }

  /// A path's root — `~ ::`, `^ ::`, or `.. ::` once per level — or nothing. Opens no node: the
  /// root's tokens are leading token children of the [`path`] that roots them.
  ///
  /// A fixed pair of tokens per sigil, the `.. ::` pairs read in a loop rather than by recursion, so
  /// a long chain costs no stack; their count is bounded by the input, as the `:: Name` suffixes
  /// after them are. A sigil without its `::` is the `expect`'s to refuse.
  fn path_root<'inp, Src, Ctx>(inp) {
    if eat_if::<Src, Ctx>(inp, Kind::Tilde)? || eat_if::<Src, Ctx>(inp, Kind::Caret)? {
      return expect::<Src, Ctx>(inp, Kind::PathSeparator);
    }
    while eat_if::<Src, Ctx>(inp, Kind::DotDot)? {
      expect::<Src, Ctx>(inp, Kind::PathSeparator)?;
    }
    Ok(())
  }

  /// `PathRoot? Name (:: Name)*`
  ///
  /// **The root is part of the path, not a prefix operator on it.** `graphqlx::ast::Path` carries a
  /// `PathRoot`, and the tree records the same fact by keeping the root's tokens as the path's
  /// leading children: a consumer reads which root the path has off whether its first token is a
  /// `Tilde`, a `Caret` or a `DotDot`. That is why there is no separate node for the root — a node
  /// whose entire content is the root's two tokens says nothing the tokens do not.
  ///
  /// **A `::` is not a head.** It only joins two segments, so a path never starts with one. A
  /// caller that dispatches here on a `::` gets it refused as the syntactic layer's `path_root`
  /// refuses it, `leading-path-separator` at the `::`, which is taken alone into an `Error` node in
  /// front of the path, and the path behind it read; with no name or root behind it the path is
  /// not read at all (Codex #323 R5). So every path position, a bound, an interface, a directive's
  /// name, a type condition and an extension's target among them, has one code at a leading `::`.
  fn path<'inp, Src, Ctx>(inp) {
    if peek_kind::<Src, Ctx>(inp)? == Some(Kind::PathSeparator) {
      recover::report_leading_separator::<Src, Ctx>(inp)?;
      recover::skip_one::<Src, Ctx>(inp)?;
      if !matches!(
        peek_kind::<Src, Ctx>(inp)?,
        Some(Kind::Identifier | Kind::Tilde | Kind::DotDot | Kind::Caret)
      ) {
        return Ok(());
      }
    }
    peek_kind::<Src, Ctx>(inp)?;
    node(
      K::Path.raw(),
      |inp: &mut GraphqlxLosslessInput<'inp, '_, Src, Ctx>| {
        // Optional, and its absence is not an error: `Colour` and `^::geo::Colour` are both paths.
        path_root::<Src, Ctx>(inp)?;
        expect::<Src, Ctx>(inp, Kind::Identifier)?;
        path_tail::<Src, Ctx>(inp)
      },
    )
    .parse_input(inp)
  }

  /// `< Type (Type)* >` — the arguments applied to a path.
  ///
  /// Nonempty: the syntactic layer's `refuse_empty_angles` refuses `Foo<>` at its `>`, an unexpected
  /// token against a type, at every depth and in every position a type argument list stands, so
  /// `Foo<>` is an error rather than a path with no arguments. The first element is parsed first
  /// and the loop handles the rest, which is what makes the emptiness a diagnostic instead of a
  /// silently accepted shape, reported at the same `>`.
  ///
  /// The first element is asked for only where a token stands, at every `at`. At the end of input
  /// the loop then meets the end and reports the `<` unclosed, which is what the syntactic driver
  /// reports there, at every depth: a type asked for at the end of input would report the end
  /// first, and the two layers' first errors would part (Codex #323 R11).
  ///
  /// A `}` of a block around the list ends it unclosed, by [`closes_enclosing_block`]:
  /// `type T { f: Box<Int }` keeps the fields' brace for the fields, and the definitions after
  /// `T` with it.
  ///
  /// Inside a `const { … }` block, where `at` is [`TypeAt::Block`], the list is a typed form's, and
  /// `at` names what the productions around the form read next. The list is not delimited by
  /// braces, so it leaves those as it leaves a `}`, with its `>` reported missing, and its junk is
  /// the block's, read by `value.rs`'s `block_junk` with the `>` beside them. Outside a block it is
  /// main's.
  fn type_generics_in<'inp, Src, Ctx>(
    inp,
    at: TypeAt,
    decided: &mut recover::Decided<'inp, Src>,
  ) {
    let mut frame = super::descend::<Src, Ctx>(inp)?;
    let inp = &mut *frame;
    node(
      K::TypeGenerics.raw(),
      |inp: &mut GraphqlxLosslessInput<'inp, '_, Src, Ctx>| {
        expect::<Src, Ctx>(inp, Kind::LAngle)?;
        let open = opener_span(inp.span().end());
        let open_at: usize = inp.state().brace_depth();
        let opened: usize = inp.state().depth();
        let block = at.owners();
        let inside = at.with(Kind::RAngle);
        let mut frontier = recover::Frontier::default();
        // In a schema position the list ends in front of an item's head before its first type as
        // behind any other, where its types cannot go on: `Box<type B = T` keeps the alias `B`.
        if let Some(policy) = at.policy()
          && matches!(
            peek_kind::<Src, Ctx>(inp)?,
            Some(Kind::Identifier | Kind::InlineString | Kind::BlockString | Kind::LBrace)
          )
        {
          let mut ends = false;
          recover::ends_at_item::<Src, Ctx>(
            inp,
            policy,
            Goes::Run(Of::Types),
            Kind::RAngle,
            ANGLE_CLOSER_HEADS,
            opened,
            &mut frontier,
            &mut ends,
          )?;
          if ends {
            return Ok(());
          }
        }
        // The mandatory first argument. `type_ref` reports a closer that stands where a type
        // should and leaves it, so an empty `<>` reports here and the list closes on its own `>`.
        // A `::` is no argument's head: the syntactic layer's repetition finds no type there and
        // refuses the token, so it is junk here, as every head no type starts with is.
        match peek_kind::<Src, Ctx>(inp)? {
          Some(Kind::PathSeparator) => match inside.owners() {
            None => recover::unexpected::<Src, Ctx>(inp, TYPE_HEADS)?,
            Some(owners) => block_junk::<Src, Ctx>(inp, TYPE_HEADS, owners)?,
          },
          Some(_) => {
            type_ref_in::<Src, Ctx>(inp, inside, decided)?;
          }
          None => {}
        }
        loop {
          if eat_if::<Src, Ctx>(inp, Kind::RAngle)? {
            return Ok(());
          }
          match peek_kind::<Src, Ctx>(inp)? {
            None => return recover::unclosed_angle::<Src, Ctx>(inp, open),
            Some(head)
              if (head == Kind::RBrace
                && closes_enclosing_block(open_at, inp.state().brace_depth()))
                || block.is_some_and(|owners| owners.owns(head)) =>
            {
              return recover::report_unexpected::<Src, Ctx>(inp, ANGLE_CLOSER_HEADS);
            }
            Some(head) => {
              // In a schema position the list ends in front of an item's head where its types
              // cannot go on: a description, or a keyword whose head holds what no type does.
              if let Some(policy) = at.policy()
                && matches!(
                  head,
                  Kind::Identifier | Kind::InlineString | Kind::BlockString | Kind::LBrace
                )
              {
                let mut ends = false;
                recover::ends_at_item::<Src, Ctx>(
                  inp,
                  policy,
                  Goes::Run(Of::Types),
                  Kind::RAngle,
                  ANGLE_CLOSER_HEADS,
                  opened,
                  &mut frontier,
                  &mut ends,
                )?;
                if ends {
                  return Ok(());
                }
              }
              // A type argument behind the first is asked by the syntactic layer's repetition,
              // which reads no `::`: there the token is the list's junk.
              if starts_type(head) && head != Kind::PathSeparator {
                type_ref_in::<Src, Ctx>(inp, inside, decided)?;
              } else {
                match inside.owners() {
                  None => recover::unexpected::<Src, Ctx>(inp, TYPE_HEADS)?,
                  Some(inside) => block_junk::<Src, Ctx>(inp, TYPE_HEADS, inside)?,
                }
              }
            }
          }
        }
      },
    )
    .parse_input(inp)
  }

  /// `Path TypeGenerics?` in a **non-type** position.
  ///
  /// A directive's name, an interface, a union member, a type condition, a fragment spread's
  /// target, a `where` bound — every place GraphQL would write a `NamedType`. It carries no `!`,
  /// which is the whole difference from [`definition_type_path`]: none of those positions admits
  /// one, so a `!` after a `TypePath` is left for the caller to recover. `at` is
  /// [`type_generics`]'s, an executable document's or a schema's: no block reads one.
  fn type_path<'inp, Src, Ctx>(inp, at: TypeAt) {
    peek_kind::<Src, Ctx>(inp)?;
    node(
      K::TypePath.raw(),
      |inp: &mut GraphqlxLosslessInput<'inp, '_, Src, Ctx>| {
        path::<Src, Ctx>(inp)?;
        if peek_kind::<Src, Ctx>(inp)? == Some(Kind::LAngle) {
          type_generics::<Src, Ctx>(inp, at)?;
        }
        Ok(())
      },
    )
    .parse_input(inp)
  }

  /// `Path TypeGenerics? '!'?` — a type reference's path head.
  ///
  /// The `!` is consumed **inside** the node, so it is a child of the type it modifies. See the
  /// module docs for why there is no wrapper node to put it under instead. `at` is
  /// [`type_generics`]'s.
  fn definition_type_path_in<'inp, Src, Ctx>(
    inp,
    at: TypeAt,
    decided: &mut recover::Decided<'inp, Src>,
  ) {
    peek_kind::<Src, Ctx>(inp)?;
    node(
      K::DefinitionTypePath.raw(),
      |inp: &mut GraphqlxLosslessInput<'inp, '_, Src, Ctx>| {
        path::<Src, Ctx>(inp)?;
        if peek_kind::<Src, Ctx>(inp)? == Some(Kind::LAngle) {
          type_generics_in::<Src, Ctx>(inp, at, decided)?;
        }
        eat_if::<Src, Ctx>(inp, Kind::Bang)?;
        Ok(())
      },
    )
    .parse_input(inp)
  }

  /// `[ Type ] '!'?`
  ///
  /// Exactly one inner type, then the closer, then the optional `!`. The loop exists only for what
  /// may sit *between* the element and the closer: it consumes nothing on the well-formed path, and
  /// on the malformed one it attributes each junk region to an `Error` node until the `]`, a `}`
  /// of a block around the list ([`closes_enclosing_block`]) or end of input arrives. Every turn
  /// returns or reaches a skip that consumes at least one token whenever input remains: that is
  /// this loop's whole termination argument.
  ///
  /// Inside a block, where `at` is [`TypeAt::Block`], it leaves what the productions `at` names
  /// read next, as [`type_generics`] does, with its `]` reported missing, and its junk is the
  /// block's, with the `]` beside them.
  fn list_type_in<'inp, Src, Ctx>(
    inp,
    at: TypeAt,
    decided: &mut recover::Decided<'inp, Src>,
  ) {
    let mut frame = super::descend::<Src, Ctx>(inp)?;
    let inp = &mut *frame;
    node(
      K::ListType.raw(),
      |inp: &mut GraphqlxLosslessInput<'inp, '_, Src, Ctx>| {
        expect::<Src, Ctx>(inp, Kind::LBracket)?;
        let open = opener_span(inp.span().end());
        let open_at: usize = inp.state().brace_depth();
        let opened: usize = inp.state().depth();
        let block = at.owners();
        let inside = at.with(Kind::RBracket);
        type_ref_in::<Src, Ctx>(inp, inside, decided)?;
        loop {
          if eat_if::<Src, Ctx>(inp, Kind::RBracket)? {
            eat_if::<Src, Ctx>(inp, Kind::Bang)?;
            return Ok(());
          }
          match peek_kind::<Src, Ctx>(inp)? {
            None => return recover::unclosed_list::<Src, Ctx>(inp, open),
            Some(head)
              if (head == Kind::RBrace
                && closes_enclosing_block(open_at, inp.state().brace_depth()))
                || block.is_some_and(|owners| owners.owns(head)) =>
            {
              return recover::report_unexpected::<Src, Ctx>(inp, LIST_CLOSER_HEADS);
            }
            // Behind its one type, a schema position's list ends in front of an item's head, its
            // `]` reported missing there, and the root reads the item: no list that closes holds a
            // second type.
            Some(Kind::Identifier | Kind::InlineString | Kind::BlockString | Kind::LBrace)
              if at.policy().is_some() =>
            {
              let mut ends = false;
              if let Some(policy) = at.policy() {
                // One decision, asked of the head again by each enclosing list as the lists
                // unwind at it: answered once (Codex #323 R11).
                recover::list_ends_at_item::<Src, Ctx>(
                  inp,
                  policy,
                  Kind::RBracket,
                  LIST_CLOSER_HEADS,
                  opened,
                  decided,
                  &mut ends,
                )?;
              }
              if ends {
                return Ok(());
              }
              recover::unexpected::<Src, Ctx>(inp, TYPE_HEADS)?;
            }
            Some(_) => match inside.owners() {
              None => recover::unexpected::<Src, Ctx>(inp, TYPE_HEADS)?,
              Some(inside) => block_junk::<Src, Ctx>(inp, TYPE_HEADS, inside)?,
            },
          }
        }
      },
    )
    .parse_input(inp)
  }

  /// `DefinitionTypePath | ListType`
  ///
  /// **Five heads, against GraphQL's two** (`graphqlx/syntactic/ty.rs:38-49`): a path's name, one of
  /// its three root sigils `~`, `..` and `^`, or a list's `[`. Opens no node of its own — the chosen
  /// production opens, and closes, its own, `!` included.
  ///
  /// `at` says where the type is read: an executable document's, a schema's, or, as
  /// [`TypeAt::Block`], a typed form's arguments inside a `const { … }` block, where what `at`
  /// names is left as a closer is, and junk is the block's.
  fn type_ref_in<'inp, Src, Ctx>(
    inp,
    at: TypeAt,
    decided: &mut recover::Decided<'inp, Src>,
  ) {
    let block = at.owners();
    // The head peek first, so the leading trivia it crosses is committed BEFORE any node opens and
    // therefore lands outside it.
    match peek_kind::<Src, Ctx>(inp)? {
      Some(Kind::Identifier | Kind::Tilde | Kind::DotDot | Kind::Caret) => {
        definition_type_path_in::<Src, Ctx>(inp, at, decided)
      }
      Some(Kind::LBracket) => list_type_in::<Src, Ctx>(inp, at, decided),
      // A `::` roots nothing: the syntactic layer's `ty` refuses it as `leading-path-separator`,
      // and so does this. The `::` is taken into an `Error` node behind its report, and the path
      // behind it is read as the type, so the place keeps the type the text writes there.
      Some(Kind::PathSeparator) => {
        recover::report_leading_separator::<Src, Ctx>(inp)?;
        recover::skip_one::<Src, Ctx>(inp)?;
        match peek_kind::<Src, Ctx>(inp)? {
          Some(Kind::Identifier) => definition_type_path_in::<Src, Ctx>(inp, at, decided),
          _ => Ok(()),
        }
      }
      // No type starts here, and the head closes a block: the block this position stands in.
      // Reported and left, so that block closes on it and what follows the block is still parsed.
      // Every caller has consumed a token of its own before it asks for a type, and goes on to a
      // loop that tests its closer first, so leaving the head costs no progress. Inside a block,
      // a `}` and what the productions around the form read next are left the same way, and any
      // other closer closes nothing, so it is the block's junk below.
      Some(head)
        if match block {
          None => is_closer(head),
          Some(owners) => head == Kind::RBrace || owners.owns(head),
        } =>
      {
        recover::report_unexpected::<Src, Ctx>(inp, TYPE_HEADS)
      }
      // No type starts here. Report and consume, exactly as `value`'s dispatcher does: an `Err`
      // would abort every enclosing production.
      _ => match block {
        None => recover::unexpected::<Src, Ctx>(inp, TYPE_HEADS),
        Some(owners) => block_junk::<Src, Ctx>(inp, TYPE_HEADS, owners),
      },
    }
  }

  /// A type, as [`type_ref_in`] reads one, with no answer kept from a list type read before it.
  fn type_ref<'inp, Src, Ctx>(inp, at: TypeAt) {
    type_ref_in::<Src, Ctx>(inp, at, &mut None)
  }

  /// A type's arguments, as [`type_generics_in`] reads them, with no answer kept from a list type
  /// read before them.
  fn type_generics<'inp, Src, Ctx>(inp, at: TypeAt) {
    type_generics_in::<Src, Ctx>(inp, at, &mut None)
  }

  /// A path where a path — and not a type — is what the grammar wants, with recovery.
  ///
  /// [`path`]'s `expect` returns `Err` on a head that is neither a name nor a root's sigil, which
  /// aborts every enclosing production. This is the door a *list* of paths uses, where one bad member
  /// must cost one `Error` node and not the list.
  // No list production names it yet, so its driver is its only caller and the gate takes it —
  // see `lossless_drivers!` on why the allow is narrowed to the gate rather than written bare.
  #[cfg_attr(not(feature = "test-support"), allow(dead_code))]
  fn path_or_recover<'inp, Src, Ctx>(inp) {
    match peek_kind::<Src, Ctx>(inp)? {
      Some(Kind::Identifier | Kind::Tilde | Kind::DotDot | Kind::Caret) => path::<Src, Ctx>(inp),
      _ => recover::unexpected::<Src, Ctx>(inp, PATH_HEADS),
    }
  }
}

lossless_drivers! {
  dialect = graphqlx::lossless;

  /// Drivers that run one path or type production over a `&str` and hand back the tree it built,
  /// for `tests/lossless_x_value.rs`. Each reads its type where an executable document reads one.
  mod test_support;

  /// `super::type_ref` over `src` — the entry every type position uses, and the only door to
  /// `definition_type_path` and `list_type`.
  fn parse_type_ref => type_ref [super::TypeAt::Executable];

  /// `super::type_path` over `src` — the non-type path position, which carries no `!`.
  fn parse_type_path => type_path [super::TypeAt::Executable];

  /// `super::path` over `src` — the bare path, with no generics and no `!`.
  fn parse_path => path;

  /// `super::type_generics` over `src` — the `<…>` argument list on its own, which no valid
  /// document ever starts with and which therefore has no other entry point.
  fn parse_type_generics => type_generics [super::TypeAt::Executable];

  /// `super::path_or_recover` over `src` — the recovering path door a list of paths uses.
  fn parse_path_or_recover => path_or_recover;
}
