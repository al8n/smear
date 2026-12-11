//! Value productions. Each opens exactly one node; leaf tokens flow in on their own via the sink's
//! committed-token path, so no production wraps a bare token in a node.
//!
//! The conventions are GraphQL's and are not re-derived here: node kinds are
//! [`SyntaxKind`](crate::graphqlx::kinds::SyntaxKind) (`K::…`) while every `expect(…)` argument is
//! a `LosslessTokenKind` (`Kind::…`); every generic call carries `::<Src, Ctx>`, because `Src`
//! reaches the input only through the associated-type projection `Src::Slice<'inp>` and is
//! therefore not inferable; every `node(…)` closure spells its parameter in full; and
//! `Value[Const]` is **threaded** through a private `Constness` argument rather than duplicated
//! into a second set of productions.
//!
//! # The seven places GraphQLx's value grammar is not GraphQL's
//!
//! **1. An enum value is a whole path.** `graphqlx/syntactic/value.rs`'s `enum_after_first` builds
//! `EnumValue::new(span, path)`, so `^::ns::Colour` and `Colour` are both enum values and the node
//! is [`EnumValue`](crate::graphqlx::kinds::SyntaxKind::EnumValue) wrapping a
//! [`Path`](crate::graphqlx::kinds::SyntaxKind::Path). The nesting is not decoration: it is the
//! shape the AST has, so a typed wrapper can ask an enum value for its segments.
//!
//! **2. A root's sigil is a value head.** `~::ns::Colour`, `^::ns::Colour` and `..::Colour` in
//! value position are rooted enum values (the declined arm of `graphqlx/syntactic/value.rs`'s
//! `value`), which is why `recover::VALUE_HEADS` carries `Tilde`, `DotDot` and `Caret` and
//! GraphQL's does not. A `::` is not a head: it only joins, and a value that starts with one is
//! refused.
//!
//! **3. `set` and `map` are contextual, and the test is the *immediately following* token.**
//! `set!{ 1, 2 }` is a [`SetValue`](crate::graphqlx::kinds::SyntaxKind::SetValue); `set` alone and
//! `set::Thing` are ordinary enum values (the `set` and `map` arms of `value` and `const_value` in
//! `graphqlx/syntactic/value.rs`), and so is the `set` of `set { a: 1 }` everywhere but a schema
//! position, where point 6 makes it a typed object's type. See this module's private
//! `collection_or_enum` for why the test needs a retro-wrap rather than a two-token peek.
//!
//! **4. `MapEntry` is `Value => Value`,** with both halves full values — a map key is not
//! restricted to a name.
//!
//! **5. A `char` literal is a value.** `'a'` is one token, and its node is
//! [`CharValue`](crate::graphqlx::kinds::SyntaxKind::CharValue) wherever GraphQL takes a scalar:
//! an executable value, a constant one, and a member of every collection.
//!
//! **6. A schema position reads the typed forms.** A path followed by `{` is a
//! [`TypedObjectValue`](crate::graphqlx::kinds::SyntaxKind::TypedObjectValue), `Point { x: 1 }`, and
//! a path followed by `(` a [`TypedValue`](crate::graphqlx::kinds::SyntaxKind::TypedValue),
//! `Url("x")`, each with type arguments between when `<` follows the path. The next significant
//! token decides, whatever trivia stands before it, so `[RED {a: 1}]` is one typed object there.
//! An executable document reads neither, and there the same texts are a path and an object.
//!
//! **7. A schema position reads a `const { … }` block,** when `const` is followed by `{`. Its
//! production moves the lexer into the block's mode at the `{` and back at the `}`, so a comma
//! between the braces is a [`Separator`](crate::graphqlx::kinds::SyntaxKind::Separator) and a
//! number carries no sign. It holds one
//! [`Expression`](crate::graphqlx::kinds::SyntaxKind::Expression), a lone operand's too, whose
//! leading trivia is its caller's and whose trailing trivia is its own: `PrefixOp* Operand
//! (BinaryOp PrefixOp* Operand)*`, read by tokora's flat driver, each operator one token child of
//! the node in written order. Inside it stand a
//! parenthesis, the prefixed strings `b"…"` and `i"…"`, a block inside the block, which switches
//! nothing, and a list, a set, a map, an object and the typed forms, each of whose members is an
//! `Expression` of its own, with a `Separator` between two.
//!
//! **8. Outside a block, an expression is refused at its first token,** against the block it
//! offers: an operator's token or a `(` at a schema value's head, and an operator's token, a `>`,
//! a `^`, a `(` or a number written with `-` after a value where no second value may follow. One
//! report, and then the run reads on in one forward pass, into the node the refusal stands in. It
//! builds a value only where one read can finish it and cannot be wrong, a scalar, a complete path
//! or a block, and one `Error` for every other operand; it matches its brackets by kind, on a stack
//! of its own; and it leaves the next member's `name :`, a closer it did not open and a map entry's
//! `=>` to the productions that read them. In a list of members that closes with `)` the next
//! member's name ends a `(` of the run only once the run has taken a closer that answers nothing,
//! so a group the text closes is read to its own `)`. Nothing it reads is read again.
//!
//! What did **not** widen: an `ObjectField`'s key is still a plain `Name` (`object_field` in
//! `graphqlx/syntactic/value.rs`, `name then_ignore(colon) then(value)`). Only the value side
//! moved.
//!
//! # A `VariableValue` in a const position is reported **and still built**
//!
//! The rejection is a diagnostic, not a refusal to parse, exactly as in GraphQL: every byte is
//! kept, `tree.text() == source` still holds, and the node a diagnostic wants to point at is there.

use smear_lexer::graphqlx::{
  StrPrefix,
  lossless::{LosslessToken, LosslessTokenKind as Kind},
};
use tokora::{ParseAttempt, ParseInput as _, error::MaybeTerminal as _, pratt::flat};

use crate::graphqlx::{
  expression::{CONST_EXPR, ConstExpr},
  kinds::SyntaxKind as K,
};

// `node`/`node_at` come from `coverage`, not from `tokora::combinator`. Behind
// `feature = "lossless-coverage"` they are those same combinators plus the per-node-kind hit
// counter gate 2 measures its reach with, so a production cannot open a node without being counted;
// without the feature they are tokora's own, re-exported unchanged.
use super::coverage::{node, node_at};

use super::{
  Brand, GraphqlxLosslessError, GraphqlxLosslessInput, GraphqlxLosslessToken, Keyword, recover,
  recover::{
    BLOCK_OPERAND_HEADS, BRACE_CLOSER_HEADS, COLLECTION_BODY_HEADS, COLON_HEADS, CONST_BLOCK_HEADS,
    CONST_VALUE_HEADS, FAT_ARROW_HEADS, Goes, ITEM_END_BLOCK_HEADS, Items, LIST_CLOSER_HEADS,
    OBJECT_FIELD_HEADS, OPERATOR_OR_SEPARATOR_HEADS, Of, Owners, PARENS_CLOSER_HEADS, Policy,
    Start, TYPED_FORM_HEADS, VALUE_HEADS, begins_block_operand, closes_enclosing_block,
    continues_an_expression, executable, is_binary_only, is_closer, is_number, is_operator,
    opener_span, starts_value,
  },
  trivia::{eat_if, expect, peek_as, peek_kind, peek_second_kind, peek_signed_number},
  ty::{TypeAt, path, path_root, path_tail, type_generics},
};

use crate::lossless::depth::{self, JudgedTurn, RootTurn};

/// The spec's `[Const]` grammar parameter, as an argument, and the schema position beside it.
///
/// Threaded through every production that can reach a value, so one set of productions serves
/// every flavour. `lossless_drivers!` imports this by a literal path
/// (`super::super::value::Constness`), which is why the name and the module are fixed rather than
/// free.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub(crate) enum Constness {
  /// A `Value[Const]` position of an executable document: a variable's default and its
  /// directives, and the constant positions of every definition in a module the executable root
  /// refuses and still reads. A `VariableValue` here is reported.
  Const,
  /// An ordinary `Value` position. A `VariableValue` here is exactly what the grammar is for.
  NonConst,
  /// A schema position: a constant position of a type-system definition or extension, which is a
  /// member's default and every directive such a definition applies. It reads every form a
  /// [`Const`](Self::Const) position reads, and a `VariableValue` here is reported as there. It
  /// carries the items the loop around its item reads, which a recovery inside it may leave to that
  /// loop: [`recover::item_start`] reads them.
  Schema(Policy),
}

impl Constness {
  /// A schema position of an item a type-system root or a module's body reads.
  pub(crate) const SCHEMA: Self = Self::Schema(Policy::SCHEMA);
  /// A schema position of an item a mixed root reads, behind which an executable definition may
  /// start.
  pub(crate) const MIXED: Self = Self::Schema(Policy::MIXED);

  /// Whether this is a schema position.
  #[inline]
  pub(crate) const fn is_schema(self) -> bool {
    matches!(self, Self::Schema(_))
  }

  /// The items the loop around this position's item reads: a schema position's own, and a
  /// type-system root's for every other position, where no recovery asks.
  #[inline]
  pub(crate) const fn policy(self) -> Policy {
    match self {
      Self::Schema(policy) => policy,
      Self::Const | Self::NonConst => Policy::SCHEMA,
    }
  }

  /// This flavour inside a definition's body, whose loop reads its members: a schema position
  /// there leaves no head to an item, which the body would read as a member and report again.
  #[inline]
  pub(crate) const fn in_body(self) -> Self {
    match self {
      Self::Schema(policy) => Self::Schema(policy.in_body()),
      Self::Const | Self::NonConst => self,
    }
  }

  /// Whether a variable in this position is a grammar error.
  #[inline]
  pub(crate) const fn forbids_variable(self) -> bool {
    matches!(self, Self::Const | Self::Schema(_))
  }

  /// The head set a diagnostic raised in this position names — [`VALUE_HEADS`] without the `$` when
  /// a variable is not a production here.
  #[inline]
  pub(crate) const fn value_heads(self) -> &'static [Kind] {
    match self {
      Self::Const | Self::Schema(_) => CONST_VALUE_HEADS,
      Self::NonConst => VALUE_HEADS,
    }
  }

  /// Where a type a definition read in this grammar names is read: a schema position's types are a
  /// schema's, and a definition an executable document refused reads its types as that document
  /// reads its own.
  #[inline]
  pub(crate) const fn type_at(self) -> TypeAt {
    match self {
      Self::Schema(policy) => TypeAt::Schema(policy),
      Self::Const | Self::NonConst => TypeAt::Executable,
    }
  }
}

/// Which brace-delimited collection constructor a contextual keyword opens.
///
/// A parameter rather than two near-identical productions: the two differ only in the node kind
/// they wrap with and in whether their members are values or entries, and the *decision* — is the
/// next token a `!`? — is one piece of code either way.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub(crate) enum Collection {
  /// `set!{ Value* }`.
  Set,
  /// `map!{ MapEntry* }`.
  Map,
}

/// The contextual keyword at a schema value's head that opens something when the next token is
/// its own: `set` and `map` before `!`, and `const` before `{`. Before anything else each is a
/// path's first segment.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub(crate) enum Opener {
  /// `set` or `map`, and the collection each opens.
  Collection(Collection),
  /// `const`, which opens a block.
  Block,
}

/// The three anchors `collection_or_enum` mints in front of a value's head, which every answer
/// behind the head opens its node at: the value's own, a typed form's type path, and the path.
#[derive(Debug, Clone, Copy)]
pub(crate) struct NameMarks {
  outer: tokora::cst::EventMark,
  typed: tokora::cst::EventMark,
  inner: tokora::cst::EventMark,
}

/// What `key_head`'s speculation kept of a map's key: the anchor the entry opens at, and for a key
/// that is a name, the anchors its value opens at and what its spelling opens.
#[derive(Debug, Clone, Copy)]
pub(crate) struct KeyHead {
  entry: tokora::cst::EventMark,
  name: Option<(NameMarks, Option<Opener>)>,
}

/// Whether a value is a member's, and what closes the list of members it stands in: what a run of
/// an expression at the value leaves to that list, and where the next member's name ends a `(` the
/// run has open (see `run_group`).
///
/// No variant is a default, and there is no `Default`: every production that reads a value at a
/// member position states what closes its own list, and one that is added has to choose.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub(crate) enum Member {
  /// No member's: a list's element, a set's member, a map entry's key or value, or the one value a
  /// typed value holds.
  No,
  /// A member of a list that closes with `}`: an object's field, an input object's field and its
  /// default, or a field definition's default.
  InBraces,
  /// A member of a list that closes with `)`: a directive's argument, or an argument definition and
  /// its default.
  InParens,
  /// An item's value, at an item's end: a constant's value, or the default a scalar, an enum, an
  /// interface or a union writes. What follows it is the next item, which the loop around the
  /// item reads under the policy it carries.
  Item(Policy),
}

impl Member {
  /// The items the loop around an item's value reads, where this is one.
  #[inline]
  pub(crate) const fn item(self) -> Option<Policy> {
    match self {
      Self::Item(policy) => Some(policy),
      Self::No | Self::InBraces | Self::InParens => None,
    }
  }
}

/// Where a schema position's run of an expression outside a block begins, which decides what the
/// run reads first and what it leaves: see `expression_run`.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub(crate) enum RunAt {
  /// At a value's head, in the value's place.
  Value,
  /// At the head of a member's value, in the value's place: an argument's, an object field's, or a
  /// member's default, in the list of members the [`Member`] names. The next member's name, which
  /// a `:` follows, is the member loop's, and where it ends a `(` of the run is `run_group`'s. At an
  /// item's end, the next item's name, a definition's start, is the item loop's.
  MemberValue(Member),
  /// At a map entry's key, in the key's place.
  Key,
  /// After a map entry's key, from which the run reads on to the entry's `=>`.
  AfterKey,
  /// After a value at a member position: an argument's, an object field's, or a member's default,
  /// in the list of members the [`Member`] names. The next member's name, which a `:` follows, is
  /// the member loop's, and where it ends a `(` of the run is `run_group`'s. At an item's end, the
  /// next item's name, a definition's start, is the item loop's.
  AfterMember(Member),
  /// After the one value a typed value holds, in front of its `)`.
  AfterValue,
}

impl RunAt {
  /// Whether the run's first token directly follows a value.
  const fn after_value(self) -> bool {
    !matches!(self, Self::Value | Self::MemberValue(_) | Self::Key)
  }

  /// Whether the run stands in a map entry's key, whose `=>` is the entry's.
  const fn at_key(self) -> bool {
    matches!(self, Self::Key | Self::AfterKey)
  }

  /// Whether the run stands in a list of members, whose next member's `name :` it leaves, and what
  /// closes that list.
  const fn at_member(self) -> Member {
    match self {
      Self::MemberValue(member) | Self::AfterMember(member) => member,
      Self::Value | Self::Key | Self::AfterKey | Self::AfterValue => Member::No,
    }
  }
}

/// What a look-ahead at an item's end asks of the head behind the trivia in front of it: see
/// `item_end_follows`.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub(crate) enum ItemEnd {
  /// An `=` behind a definition's last part: its default.
  Default,
  /// What goes on with an expression behind an item's value: an operator's token, or a number
  /// whose token begins with `-`.
  Expression,
}

/// What the look-ahead at an item's end lexes, read by this crate's own tests: see
/// `item_end_follows`.
///
/// A test that holds what a parse lexes past its lexemes to one constant subtracts this, and only
/// this: the look-ahead's debug assertion holds it to the trivia in front of the head and the
/// head, so what is subtracted is never a block's text, and every other look-ahead still counts.
/// Thread-local, as `crate::lossless::recover::scan_allowance` is, so that each reading belongs to
/// the parses of the test that made it.
#[cfg(all(test, feature = "std"))]
pub(crate) mod item_end {
  use core::cell::Cell;

  std::thread_local! {
    static SPENT: Cell<usize> = const { Cell::new(0) };
  }

  // The plant's switch, in a debug test build alone: it proves the debug assertion, which no other
  // build has.
  #[cfg(debug_assertions)]
  std::thread_local! {
    static WIDENED: Cell<bool> = const { Cell::new(false) };
  }

  /// Adds what one look-ahead at an item's end lexed.
  pub(crate) fn record(spent: usize) {
    SPENT.with(|c| c.set(c.get().saturating_add(spent)));
  }

  /// What the look-aheads at an item's end lexed on this thread since the last take.
  pub(crate) fn take() -> usize {
    SPENT.with(|c| c.replace(0))
  }

  /// Whether the look-ahead reads one token more than it may: the plant its debug assertion is
  /// proved against.
  #[cfg(debug_assertions)]
  pub(crate) fn widened() -> bool {
    WIDENED.with(Cell::get)
  }

  /// Sets [`widened`] for the parses this thread makes until it is set again.
  #[cfg(debug_assertions)]
  pub(crate) fn widen(on: bool) {
    WIDENED.with(|c| c.set(on));
  }
}

/// What a read of the run stopped in front of: see `expression_run`.
///
/// Each read of the run hands it up, and a frame that is handed anything but
/// [`Nothing`](Self::Nothing) returns without reading the head again, so the run ends there and a
/// name a read asked about is asked once.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub(crate) enum Left {
  /// Nothing: the read ended where its operand ends, and the run goes on.
  Nothing,
  /// The next member's name, which a `:` follows, where it ends the read: outside every brace the
  /// read has open, and inside a `(` of it only where `run_group` says. At an item's end, the next
  /// item's name, outside every brace the read has open.
  Member,
  /// A map entry's `=>`, in its key, outside every brace the read has open.
  Arrow,
  /// A closer the read did not open: a `}` while none of its braces is open, and there a `)` or a
  /// `]` while none of its kind is open.
  Closer,
  /// The end of input.
  End,
}

/// The `(`, `[` and `<` one group of the run has open, innermost last, each with how many of the
/// group's braces were open when it opened, and beside them how many `(` and how many `[` there
/// are: see `run_group`.
///
/// A closer asks the count of its kind and never searches the stack. Where none of its kind is
/// open that is the whole answer; where one is, entries come off the top down to the nearest of its
/// kind, that one included. Every entry goes on once and comes off at most once, so what the group
/// spends on its brackets is linear in the tokens it takes, however its closers fall.
#[derive(Debug, Default)]
struct OpenBrackets {
  /// The `(`, `[` and `<` open, innermost last, each with the braces open when it opened.
  stack: std::vec::Vec<(Kind, usize)>,
  /// How many `(` the stack holds.
  parens: usize,
  /// How many `[` the stack holds.
  brackets: usize,
}

impl OpenBrackets {
  /// Opens `opener`, a `(`, a `[` or a `<`, with `braces` of the group's braces open.
  fn open(&mut self, opener: Kind, braces: usize) {
    match opener {
      Kind::LParen => self.parens += 1,
      Kind::LBracket => self.brackets += 1,
      _ => {}
    }
    self.stack.push((opener, braces));
  }

  /// Closes the innermost entry, and answers its kind.
  fn close_innermost(&mut self) -> Option<Kind> {
    let (opener, _) = self.stack.pop()?;
    match opener {
      Kind::LParen => self.parens -= 1,
      Kind::LBracket => self.brackets -= 1,
      _ => {}
    }
    Some(opener)
  }

  /// Whether `closer`, a `)` or a `]`, has an entry of its kind to close.
  fn answers(&self, closer: Kind) -> bool {
    match closer {
      Kind::RParen => self.parens > 0,
      Kind::RBracket => self.brackets > 0,
      _ => false,
    }
  }

  /// What `closer`, a `)` or a `]`, closes: the nearest open entry of its kind, and every entry
  /// opened after it. Answers whether it closed anything: where none of its kind is open, it closes
  /// nothing.
  fn close(&mut self, closer: Kind) -> bool {
    let opener = match closer {
      Kind::RParen if self.parens > 0 => Kind::LParen,
      Kind::RBracket if self.brackets > 0 => Kind::LBracket,
      _ => return false,
    };
    while let Some(closed) = self.close_innermost() {
      if closed == opener {
        break;
      }
    }
    true
  }

  /// What a `}` that leaves `braces` of the group's braces open closes: every entry opened with
  /// more of them open, which is what was opened inside the brace it closes.
  fn close_inside(&mut self, braces: usize) {
    while self.stack.last().is_some_and(|&(_, at)| at > braces) {
      self.close_innermost();
    }
  }

  /// What a `>` closes: the innermost entry, where it is a `<`, and nothing else. Answers whether
  /// it closed one.
  fn close_angle(&mut self) -> bool {
    let closes = self
      .stack
      .last()
      .is_some_and(|&(opener, _)| opener == Kind::LAngle);
    if closes {
      self.close_innermost();
    }
    closes
  }

  /// Whether nothing is open.
  fn is_empty(&self) -> bool {
    self.stack.is_empty()
  }
}

use crate::lossless::{lossless_drivers, lossless_production};

lossless_production! {
  dialect = graphqlx::lossless;
  expressions;

  /// `$ Name`
  ///
  /// The node kind is [`VariableValue`](K::VariableValue), where GraphQL's is `Variable`: this
  /// space takes its node names from GraphQLx's own AST carriers, and `graphqlx::ast` calls it
  /// `VariableValue`.
  ///
  /// # The head peek is not redundant, and gate 5 is what proved it
  ///
  /// `expect` skips trivia before it matches, so without the peek that skip runs **inside** a node
  /// that is already open and the node's start lands on the wrong side of the space. Every caller in
  /// *value* position dispatches on a peek of its own, which is why the omission survived every
  /// other gate — the trivia was already committed by the time this ran.
  ///
  /// [`super::executable::variable_definition`] is the exception, and the one the golden trees
  /// caught: it parses an optional description and then calls this with nothing in between, so in
  /// `query Q("the id" $id: ID!)` the `VariableValue` spanned `" $id"` rather than `"$id"` and a
  /// consumer renaming through that range took the space with it. Two sites, in one corpus entry.
  ///
  /// The fix is here rather than at that call site, following the ruling Phase A recorded for
  /// `named_type`: the guarantee is the production's own rather than a precondition each caller has
  /// to remember. `path` and `type_ref` in `ty.rs` carry the same leading peek for the same reason.
  fn variable<'inp, Src, Ctx>(inp) {
    peek_kind::<Src, Ctx>(inp)?;
    node(
      K::VariableValue.raw(),
      |inp: &mut GraphqlxLosslessInput<'inp, '_, Src, Ctx>| {
        expect::<Src, Ctx>(inp, Kind::Dollar)?;
        expect::<Src, Ctx>(inp, Kind::Identifier)
      },
    )
    .parse_input(inp)
  }

  /// `IntValue` — one node over all four radices.
  ///
  /// `LitInt<S>` is `Decimal | Hex | Binary | Octal`, and the kind space has a single `Int` image,
  /// so the radix stays readable from the token's text exactly as a line terminator's spelling
  /// does. `kind_map`'s docs carry the ruling.
  fn int_value<'inp, Src, Ctx>(inp) {
    node(
      K::IntValue.raw(),
      |inp: &mut GraphqlxLosslessInput<'inp, '_, Src, Ctx>| expect::<Src, Ctx>(inp, Kind::Int),
    )
    .parse_input(inp)
  }

  /// `FloatValue` — one node over both radices, for the reason [`int_value`] records.
  fn float_value<'inp, Src, Ctx>(inp) {
    node(
      K::FloatValue.raw(),
      |inp: &mut GraphqlxLosslessInput<'inp, '_, Src, Ctx>| expect::<Src, Ctx>(inp, Kind::Float),
    )
    .parse_input(inp)
  }

  /// `StringValue` — one node kind over two token kinds.
  ///
  /// The block/inline distinction is the *token*'s, and it survives on the token in the tree; the
  /// node above it is `StringValue` either way. GraphQLx's AST names `InlineStringValue` and
  /// `BlockStringValue` aliases, and the kind space deliberately gives neither its own kind — the
  /// one position that narrows (a `use` tree's string source) narrows on the token, not on the
  /// node.
  fn string_value<'inp, Src, Ctx>(inp) {
    node(
      K::StringValue.raw(),
      |inp: &mut GraphqlxLosslessInput<'inp, '_, Src, Ctx>| {
        if eat_if::<Src, Ctx>(inp, Kind::InlineString)? {
          return Ok(());
        }
        expect::<Src, Ctx>(inp, Kind::BlockString)
      },
    )
    .parse_input(inp)
  }

  /// `CharValue` — a `'…'` literal, GraphQLx only: one character or one escape.
  fn char_value<'inp, Src, Ctx>(inp) {
    node(
      K::CharValue.raw(),
      |inp: &mut GraphqlxLosslessInput<'inp, '_, Src, Ctx>| expect::<Src, Ctx>(inp, Kind::Char),
    )
    .parse_input(inp)
  }

  /// `true` | `false`
  ///
  /// **Precondition: the head is an `Identifier` spelled `true` or `false`.** The spelling is
  /// decided once, by [`value`], and is not re-checked here.
  fn boolean_value<'inp, Src, Ctx>(inp) {
    node(
      K::BooleanValue.raw(),
      |inp: &mut GraphqlxLosslessInput<'inp, '_, Src, Ctx>| {
        expect::<Src, Ctx>(inp, Kind::Identifier)
      },
    )
    .parse_input(inp)
  }

  /// `null`, with the precondition [`boolean_value`] records.
  fn null_value<'inp, Src, Ctx>(inp) {
    node(
      K::NullValue.raw(),
      |inp: &mut GraphqlxLosslessInput<'inp, '_, Src, Ctx>| {
        expect::<Src, Ctx>(inp, Kind::Identifier)
      },
    )
    .parse_input(inp)
  }

  /// `Path` *but not* `true`, `false` or `null` in its first position.
  ///
  /// **The divergence that shows up in every tree.** GraphQL's `EnumValue` wraps one `Name` token;
  /// this one wraps a whole [`Path`](K::Path) node, so `Colour` is `EnumValue > Path > Name` and
  /// `^::ns::Colour` is `EnumValue > Path > [Caret, PathSeparator, Name, PathSeparator, Name]`. The
  /// extra level is the AST's — `EnumValue::new(span, path)` — and it is what lets a typed wrapper
  /// ask an enum value for its segments instead of re-lexing its text.
  ///
  /// The three reserved spellings are excluded by [`value`]'s dispatch rather than by a check here,
  /// exactly as in GraphQL: the exclusion is the dispatch, not a re-test inside the arm dispatched
  /// to. Their reservation is only over the **first** segment of a path with no root — `x::null`
  /// and `^::null` are perfectly good enum values, and `path` never looks at a spelling.
  fn enum_value<'inp, Src, Ctx>(inp) {
    // The leading trivia is crossed here, before the node opens, so `EnumValue` starts at its own
    // first token rather than at the whitespace in front of it. `path` makes the same guarantee
    // for itself; the peek here is what keeps the *outer* node honest, and it is served straight
    // out of the cache when the caller already peeked.
    peek_kind::<Src, Ctx>(inp)?;
    node(
      K::EnumValue.raw(),
      |inp: &mut GraphqlxLosslessInput<'inp, '_, Src, Ctx>| path::<Src, Ctx>(inp),
    )
    .parse_input(inp)
  }

  /// `[ Value* ]` — `[ Value[Const]* ]` when `konst` says so, the parameter riding down to every
  /// element.
  ///
  /// A `}` of a block around the list ends it unclosed, by [`closes_enclosing_block`]. The head is
  /// asked before `value` is, because `value` would take that `}` as junk.
  fn list_value<'inp, Src, Ctx>(inp, konst: Constness) {
    let mut frame = super::descend::<Src, Ctx>(inp)?;
    let inp = &mut *frame;
    node(
      K::ListValue.raw(),
      |inp: &mut GraphqlxLosslessInput<'inp, '_, Src, Ctx>| {
        expect::<Src, Ctx>(inp, Kind::LBracket)?;
        let open = opener_span(inp.span().end());
        let open_at: usize = inp.state().brace_depth();
        let opened: usize = inp.state().depth();
        let mut frontier = recover::Frontier::default();
        while !eat_if::<Src, Ctx>(inp, Kind::RBracket)? {
          match peek_kind::<Src, Ctx>(inp)? {
            // Unterminated at end of input: report and return `Ok`, so the enclosing `node` still
            // closes and the rest of the file keeps its structure.
            None => return recover::unclosed_list::<Src, Ctx>(inp, open),
            Some(Kind::RBrace) if closes_enclosing_block(open_at, inp.state().brace_depth()) => {
              return recover::report_unexpected::<Src, Ctx>(inp, LIST_CLOSER_HEADS);
            }
            // In a schema position the list ends in front of an item's head where its values
            // cannot go on, its `]` reported missing where they cannot.
            Some(Kind::Identifier | Kind::InlineString | Kind::BlockString) if konst.is_schema() => {
              let mut ends = false;
              recover::ends_at_item::<Src, Ctx>(
                inp,
                konst.policy(),
                Goes::Run(Of::Values),
                Kind::RBracket,
                LIST_CLOSER_HEADS,
                opened,
                &mut frontier,
                &mut ends,
              )?;
              if ends {
                return Ok(());
              }
              value::<Src, Ctx>(inp, konst)?
            }
            // `value` recovers on a head that starts no value, and that recovery is guaranteed to
            // consume. The two arms above return, so every turn returns or consumes — which is
            // this loop's only termination argument.
            Some(_) => value::<Src, Ctx>(inp, konst)?,
          }
        }
        Ok(())
      },
    )
    .parse_input(inp)
  }

  /// `{ ObjectField* }` — const-parameterised exactly as [`list_value`] is.
  fn object_value<'inp, Src, Ctx>(inp, konst: Constness) {
    let mut frame = super::descend::<Src, Ctx>(inp)?;
    let inp = &mut *frame;
    node(
      K::ObjectValue.raw(),
      |inp: &mut GraphqlxLosslessInput<'inp, '_, Src, Ctx>| object_fields::<Src, Ctx>(inp, konst),
    )
    .parse_input(inp)
  }

  /// `{ ObjectField* }` inside whichever node its caller opened: an object value's, and a typed
  /// object's after its type path. Opens no node, and is always inlined, so an object costs the
  /// frames it did when its loop was written in its node's closure.
  ///
  /// In a schema position the fields end in front of an item's head at a member position, where
  /// no field can go on: at a description, reported as a field's head, and at a name an item
  /// starts with and no `:` stands behind, with the `:` reported missing at the token behind the
  /// name, as the field there would report it. The root reads the item.
  #[inline(always)]
  fn object_fields<'inp, Src, Ctx>(inp, konst: Constness) {
    expect::<Src, Ctx>(inp, Kind::LBrace)?;
    let open = opener_span(inp.span().end());
    let opened: usize = inp.state().depth();
    let mut frontier = recover::Frontier::default();
    loop {
      if eat_if::<Src, Ctx>(inp, Kind::RBrace)? {
        return Ok(());
      }
      match peek_kind::<Src, Ctx>(inp)? {
        None => return recover::unclosed_object::<Src, Ctx>(inp, open),
        Some(
          head @ (Kind::Identifier | Kind::InlineString | Kind::BlockString | Kind::LBrace),
        ) if konst.is_schema() =>
        {
          // Valid input first: a field named like an item's keyword whose `:` stands behind its
          // name is read whole by the speculation that sees the `:`, and nothing it read is lexed
          // again (Codex #323 R5). Only where no `:` stands there is the head asked whether an
          // item starts at it.
          let mut asks = false;
          recover::names_an_item::<Src, Ctx>(inp, konst.policy(), &mut asks)?;
          if asks {
            let mut mark = None;
            recover::name_wanted::<Src, Ctx>(inp, Kind::Colon, &mut frontier, &mut mark)?;
            if let Some(mark) = mark {
              object_field_after_name::<Src, Ctx>(inp, mark, konst)?;
              continue;
            }
          }
          let mut ends = false;
          recover::ends_at_item::<Src, Ctx>(
            inp,
            konst.policy(),
            Goes::Member {
              keyed: false,
              wanted: Kind::Colon,
            },
            Kind::Colon,
            OBJECT_FIELD_HEADS,
            opened,
            &mut frontier,
            &mut ends,
          )?;
          if ends {
            return Ok(());
          }
          if head == Kind::Identifier {
            object_field::<Src, Ctx>(inp, konst)?
          } else {
            recover::unexpected::<Src, Ctx>(inp, OBJECT_FIELD_HEADS)?
          }
        }
        Some(Kind::Identifier) => object_field::<Src, Ctx>(inp, konst)?,
        // At a schema position's member position, what goes on with an expression offers a block,
        // and the run consumes, up to the next field's name. The fields close with `}`.
        Some(head)
          if konst.is_schema()
            && (continues_an_expression(head)
              || (is_number(head) && peek_signed_number::<Src, Ctx>(inp)?)) =>
        {
          expression_run::<Src, Ctx>(inp, RunAt::AfterMember(Member::InBraces))?
        }
        // The head is checked here rather than left to `object_field`'s own `expect`, because
        // that `expect` would return `Err` and abort the whole value — the list's recovery
        // would then have no counterpart inside an object.
        Some(_) => recover::unexpected::<Src, Ctx>(inp, OBJECT_FIELD_HEADS)?,
      }
    }
  }

  /// `Name : Value`
  ///
  /// **The key is a `Name`, not a `Path`.** GraphQLx widened the enum *value* to a path and left
  /// the object field's key alone (`graphqlx/syntactic/value.rs`'s `object_field`), so
  /// `{ ns::a: 1 }` is not a field with a qualified key — the `::` ends the field and is
  /// recovered.
  fn object_field<'inp, Src, Ctx>(inp, konst: Constness) {
    node(
      K::ObjectField.raw(),
      |inp: &mut GraphqlxLosslessInput<'inp, '_, Src, Ctx>| {
        expect::<Src, Ctx>(inp, Kind::Identifier)?;
        expect::<Src, Ctx>(inp, Kind::Colon)?;
        required_value::<Src, Ctx>(inp, konst, Member::InBraces)
      },
    )
    .parse_input(inp)
  }

  /// [`object_field`] behind its name, which a speculation took in front of `mark` with its `:`
  /// seen behind it: the node opens at `mark`.
  fn object_field_after_name<'inp, Src, Ctx>(
    inp,
    mark: tokora::cst::EventMark,
    konst: Constness,
  ) {
    node_at(
      mark,
      K::ObjectField.raw(),
      |inp: &mut GraphqlxLosslessInput<'inp, '_, Src, Ctx>| {
        expect::<Src, Ctx>(inp, Kind::Colon)?;
        required_value::<Src, Ctx>(inp, konst, Member::InBraces)
      },
    )
    .parse_input(inp)
  }

  /// `Value => Value` — a map entry, and both halves are full values.
  ///
  /// GraphQLx only; there is no GraphQL production to port. The key is not restricted to a name, so
  /// `map!{ [1] => "a" }` is well-formed.
  ///
  /// # An entry an expression stands in does not raise
  ///
  /// In a schema position a key that begins with an operator's token or a `(`, and a key that an
  /// operator's token follows, is an expression the block is offered for, and its run has reported
  /// it. A `=>` that run does not reach then ends the entry with what it has, rather than returning
  /// `Err` for the `=>` and costing the definition around the map: the refusal is already the
  /// run's, and the map's loop reads on. Any other key whose `=>` is missing returns `Err` from the
  /// `expect`, as main's entry does.
  fn map_entry<'inp, Src, Ctx>(inp, konst: Constness) {
    node(
      K::MapEntry.raw(),
      |inp: &mut GraphqlxLosslessInput<'inp, '_, Src, Ctx>| {
        // A schema key that begins with an operator's token or a `(` is an expression the block is
        // offered for, and its run reads a `(` to its own `)`, so the entry keeps its `=>` and its
        // value.
        let ran = konst.is_schema()
          && peek_kind::<Src, Ctx>(inp)?
            .is_some_and(|head| is_operator(head) || head == Kind::LParen);
        if ran {
          expression_run::<Src, Ctx>(inp, RunAt::Key)?;
        } else {
          value::<Src, Ctx>(inp, konst)?;
        }
        map_entry_behind_key::<Src, Ctx>(inp, konst, ran)
      },
    )
    .parse_input(inp)
  }

  /// [`map_entry`] behind its key, into the entry's node: what goes on with an expression, the
  /// `=>` and the value. `ran` says an expression's run read the key, which then ends the entry
  /// where no `=>` stands.
  #[inline(always)]
  fn map_entry_behind_key<'inp, Src, Ctx>(inp, konst: Constness, ran: bool) {
    let mut ran = ran;
    // After a schema position's key, what goes on with an expression offers a block, and the run
    // reads on to the `=>`. The read is the one `expect` makes, in the same node.
    if konst.is_schema()
      && let Some(head) = peek_kind::<Src, Ctx>(inp)?
      && (continues_an_expression(head)
        || (is_number(head) && peek_signed_number::<Src, Ctx>(inp)?))
    {
      expression_run::<Src, Ctx>(inp, RunAt::AfterKey)?;
      ran = true;
    }
    if ran {
      if !eat_if::<Src, Ctx>(inp, Kind::FatArrow)? {
        return Ok(());
      }
    } else {
      expect::<Src, Ctx>(inp, Kind::FatArrow)?;
    }
    required_value::<Src, Ctx>(inp, konst, Member::No)
  }

  /// The decision prefix of a map's key that an item's head may stand at, a name spelled like an
  /// item's keyword or a string, read by a speculation that covers it alone: the key's first token,
  /// taken, and the token behind it, peeked (Codex #323 R6). Where that token settles the entry,
  /// the `=>` or a token a value goes on with, as [`recover::settles_key`] says, no item starts at
  /// the key, and the speculation keeps what it read: `key` holds the anchors the entry and the
  /// key's value open at, behind which [`map_entry_behind_head`] reads on, committed. Everywhere
  /// else it is given back, `key` is `None`, and the head is asked whether an item starts at it.
  ///
  /// It spans no value. A key's path, its typed form and the body of either are read behind it,
  /// where an error in them is the entry's, as main's is: a speculation that read them would read
  /// them again behind every enclosing key whose own read failed, which is exponential in the
  /// depth. Where it is given back, what it read is handed to the probe at the key through
  /// `frontier`, the map's loop's: the key's first token and the token behind it, and behind a
  /// string, which may be a description, the token behind that one too, all the probe asks of.
  /// So valid input lexes nothing twice here, and invalid input lexes what the speculation read
  /// once more, by the parse, and nothing else again. A lexical error among them is the end of
  /// what is handed over, and its report goes back with the speculation, to be made where the
  /// parse reads it (Codex #323 R8).
  fn key_head<'inp, Src, Ctx>(
    inp,
    frontier: &mut recover::Frontier<GraphqlxLosslessToken<'inp, Src>>,
    key: &mut Option<KeyHead>,
  ) {
    #[cfg(all(test, feature = "std"))]
    let from = *inp.offset();
    *key = inp.attempt(|inp| {
      let entry = inp.cst_mark();
      let mut head = None;
      recover::head_seen::<Src, Ctx>(inp, &mut head).ok()?;
      let name = match peek_kind::<Src, Ctx>(inp).ok()? {
        Some(Kind::InlineString | Kind::BlockString) => {
          string_value::<Src, Ctx>(inp).ok()?;
          None
        }
        Some(Kind::Identifier) => {
          // What `value` opens at the name in a schema position: a block at `const`, and a path
          // at every other spelling an item's keyword has.
          let opener = match peek_as::<Src, Ctx, Keyword>(inp).ok()? {
            Some(Keyword::Const) => Some(Opener::Block),
            _ => None,
          };
          let outer = inp.cst_mark();
          let typed = inp.cst_mark();
          let inner = inp.cst_mark();
          expect::<Src, Ctx>(inp, Kind::Identifier).ok()?;
          Some((
            NameMarks {
              outer,
              typed,
              inner,
            },
            opener,
          ))
        }
        _ => return None,
      };
      let mut behind = None;
      let mut lexical = false;
      let peeked =
        recover::peek_kind_lexed::<Src, Ctx>(inp, &mut behind, &mut lexical).is_ok();
      let settles = peeked && behind.is_some_and(recover::settles_key);
      if !settles {
        let mut first = None;
        let mut second = None;
        let mut ended = if lexical {
          recover::Ended::Lexical
        } else if !peeked
          || recover::head_seen::<Src, Ctx>(inp, &mut first).is_err()
          || first.is_none()
        {
          recover::Ended::Input
        } else {
          recover::Ended::Read
        };
        // Behind a string, which may be a description, the probe asks of the token behind the
        // keyword too.
        if name.is_none() && ended == recover::Ended::Read {
          let mut next = None;
          let mut lexical = false;
          ended = if !matches!(inp.try_expect_or_stop(|_| true), Ok(Some(_)))
            || recover::peek_kind_lexed::<Src, Ctx>(inp, &mut next, &mut lexical).is_err()
          {
            recover::Ended::Input
          } else if lexical {
            recover::Ended::Lexical
          } else if recover::head_seen::<Src, Ctx>(inp, &mut second).is_err() || second.is_none() {
            recover::Ended::Input
          } else {
            recover::Ended::Read
          };
        }
        frontier.hand(&[head, first, second], ended);
        #[cfg(all(test, feature = "std"))]
        super::recover::relex::record("key", from, *inp.offset());
      }
      settles.then_some(KeyHead { entry, name })
    });
    Ok(())
  }

  /// A map's entry behind the first token of its key, which [`key_head`] took and kept: the key
  /// read on from there, a name's path and what goes on with it, and then the entry behind its
  /// key, all into the entry's node, which opens at the anchor in front of the key.
  fn map_entry_behind_head<'inp, Src, Ctx>(inp, key: KeyHead, konst: Constness) {
    node_at(
      key.entry,
      K::MapEntry.raw(),
      |inp: &mut GraphqlxLosslessInput<'inp, '_, Src, Ctx>| {
        if let Some((marks, opener)) = key.name {
          collection_or_enum_behind_name::<Src, Ctx>(inp, marks, konst, opener, None)?;
        }
        map_entry_behind_key::<Src, Ctx>(inp, konst, false)
      },
    )
    .parse_input(inp)
  }

  /// The `! { … }` body of a `set` or `map`, retro-wrapped so the keyword is inside the node.
  ///
  /// `mark` is minted by [`collection_or_enum`] **before** the keyword is consumed, which is what
  /// puts `set` and `map` inside their own node — the AST spans from the keyword
  /// (`Set::new(SimpleSpan::new(start, span.end()), …)` where `start` is the keyword's), and a node
  /// that began at the `{` would lose the only token that says which collection it is. The `!` is
  /// consumed inside the wrap too, so it is a child of the node, and any trivia between the keyword,
  /// the `!` and the `{` lands between the node's own tokens.
  ///
  /// The level of nesting the body costs is taken once its `{` is there, and held through its
  /// members, as the syntactic layer counts it and [`block_collection_body`] takes it (Codex #323
  /// R7): a `set!` or a `map!` with no `{` is refused at the `{` it is missing, whatever the
  /// ceiling, and never at the depth.
  fn collection_body<'inp, Src, Ctx>(
    inp,
    mark: tokora::cst::EventMark,
    konst: Constness,
    collection: Collection,
  ) {
    let kind = match collection {
      Collection::Set => K::SetValue,
      Collection::Map => K::MapValue,
    };
    node_at(
      mark,
      kind.raw(),
      |inp: &mut GraphqlxLosslessInput<'inp, '_, Src, Ctx>| {
        expect::<Src, Ctx>(inp, Kind::Bang)?;
        if peek_kind::<Src, Ctx>(inp)? != Some(Kind::LBrace) {
          return expect::<Src, Ctx>(inp, Kind::LBrace);
        }
        let mut frame = super::descend::<Src, Ctx>(inp)?;
        let inp = &mut *frame;
        expect::<Src, Ctx>(inp, Kind::LBrace)?;
        let open = opener_span(inp.span().end());
        let opened: usize = inp.state().depth();
        let mut frontier = recover::Frontier::default();
        loop {
          if eat_if::<Src, Ctx>(inp, Kind::RBrace)? {
            return Ok(());
          }
          match peek_kind::<Src, Ctx>(inp)? {
            None => return recover::unclosed_object::<Src, Ctx>(inp, open),
            // In a schema position the members end in front of an item's head where they cannot
            // go on: a map's entry, a key and its `=>`, reported missing at the token behind the
            // key, as the entry there would report it; a set's run of values, its `}` reported
            // missing where they cannot go on. A key that goes on as a path, `type::K`, is one.
            Some(Kind::Identifier | Kind::InlineString | Kind::BlockString) if konst.is_schema() => {
              // Valid input first: a map's key the head of an item may stand at, a name spelled
              // like an item's keyword or a string, is read by a speculation over its first token
              // and the token behind it, which keeps them where that token settles the entry, and
              // the entry is read on from there, committed: nothing valid input reads is lexed
              // again, and no speculation spans the key's value (Codex #323 R5, R6). Only where
              // the token settles nothing is the head asked whether an item starts at it.
              if matches!(collection, Collection::Map) {
                let mut asks = false;
                recover::key_asks::<Src, Ctx>(inp, konst.policy(), &mut asks)?;
                if asks {
                  let mut key = None;
                  key_head::<Src, Ctx>(inp, &mut frontier, &mut key)?;
                  if let Some(key) = key {
                    map_entry_behind_head::<Src, Ctx>(inp, key, konst)?;
                    continue;
                  }
                }
              }
              let (goes, wanted) = match collection {
                Collection::Map => (
                  Goes::Member {
                    keyed: true,
                    wanted: Kind::FatArrow,
                  },
                  Kind::FatArrow,
                ),
                Collection::Set => (Goes::Run(Of::Values), Kind::RBrace),
              };
              let mut ends = false;
              recover::ends_at_item::<Src, Ctx>(
                inp,
                konst.policy(),
                goes,
                wanted,
                BRACE_CLOSER_HEADS,
                opened,
                &mut frontier,
                &mut ends,
              )?;
              if ends {
                return Ok(());
              }
              match collection {
                Collection::Set => value::<Src, Ctx>(inp, konst)?,
                Collection::Map => map_entry::<Src, Ctx>(inp, konst)?,
              }
            }
            // A `::` roots nothing: a set's member and a map's key are values, and [`value`]
            // refuses it as at every value's head, `leading-path-separator`, and reads the value
            // behind it (Codex #323 R4).
            Some(Kind::PathSeparator) => match collection {
              Collection::Set => value::<Src, Ctx>(inp, konst)?,
              Collection::Map => map_entry::<Src, Ctx>(inp, konst)?,
            },
            Some(head) if starts_value(head) => match collection {
              Collection::Set => value::<Src, Ctx>(inp, konst)?,
              // A member whose head starts a value but which then has no `=>` returns `Err` from
              // `map_entry`; guarding the head is what keeps a *non-value* member — a stray `)` —
              // from doing the same, which is the same trade `object_value` makes.
              Collection::Map => map_entry::<Src, Ctx>(inp, konst)?,
            },
            // A member in a schema position: an operator's token or a `(` begins an expression,
            // which `value` offers a block for, and its run consumes. A map's member is an entry
            // whose key the expression is, so the entry keeps its `=>` and its value, and a `=>`
            // the run does not reach ends the entry: see `map_entry`.
            Some(head)
              if konst.is_schema() && (is_operator(head) || head == Kind::LParen) =>
            {
              match collection {
                Collection::Set => value::<Src, Ctx>(inp, konst)?,
                Collection::Map => map_entry::<Src, Ctx>(inp, konst)?,
              }
            }
            Some(_) => recover::unexpected::<Src, Ctx>(inp, VALUE_HEADS)?,
          }
        }
      },
    )
    .parse_input(inp)
  }

  /// `set`/`map` as a collection constructor or as an ordinary path segment, and in a schema
  /// position every path at a value's head, which may be the type of a typed form.
  ///
  /// `opener` names the keyword at the head, when the head is `set`, `map` or `const`; with none,
  /// the head is a name or a root's sigil, which the path production reads.
  ///
  /// With `block` the head is an operand's inside a `const { … }` block, which the productions it
  /// names read next, and what it opens is the block's own: a set's and a map's members are
  /// expressions and a `,` separates them, a typed form holds the block's members, and a block
  /// after `const` is a block inside the block, which switches nothing.
  ///
  /// # Why this needs a retro-wrap and not a two-token peek
  ///
  /// The grammar's test is *"is the immediately following token a `!`?"* — and over a
  /// trivia-surfacing stream "immediately following" means the next **significant** token, which
  /// may be any number of trivia tokens away. `set /* c */ ! { 1 }` is a set. A fixed
  /// `peek::<U2>()` sees the raw stream and would answer `Space`, so the only way to ask the
  /// question is to consume the keyword and then peek — after which, if the answer is "no", the
  /// keyword has already been committed outside any node. A typed form is the same question asked
  /// after a whole path: `Point /* c */ { x: 1 }` is one typed object.
  ///
  /// Three marks are minted before anything is committed, so every answer can still open its node
  /// over what came before it: the outer becomes [`SetValue`](K::SetValue)/[`MapValue`](K::MapValue),
  /// [`EnumValue`](K::EnumValue), [`TypedObjectValue`](K::TypedObjectValue) or
  /// [`TypedValue`](K::TypedValue); the middle becomes a typed form's [`TypePath`](K::TypePath); and
  /// the inner becomes the [`Path`](K::Path). `cst_mark` pushes a tombstone, so consecutive calls
  /// name distinct slots and the wraps nest in slot order rather than in the order they were spent.
  /// **An unspent mark materializes into nothing**, so the branch not taken leaves no trace in the
  /// tree.
  ///
  /// # What is read after the path, and what it moves
  ///
  /// The path's own probe for `::` crossed the trivia after the path while the `Path` was open, so
  /// that trivia is the path's, as it is wherever a path ends. The read that decides a typed form
  /// is a second look at the same staged token and crosses nothing: an enum value is the tree it
  /// was before the typed forms existed, and so is every value outside a schema position, which
  /// never asks.
  fn collection_or_enum<'inp, Src, Ctx>(
    inp,
    konst: Constness,
    opener: Option<Opener>,
    block: Option<Owners>,
  ) {
    // Before the head: the enclosing node is still the innermost one open, so the leading trivia
    // the peek in `value` already crossed sits outside whatever this opens.
    let outer = inp.cst_mark();
    let typed = inp.cst_mark();
    let inner = inp.cst_mark();
    let marks = NameMarks {
      outer,
      typed,
      inner,
    };

    match opener {
      Some(_) => {
        expect::<Src, Ctx>(inp, Kind::Identifier)?;
        collection_or_enum_behind_name::<Src, Ctx>(inp, marks, konst, opener, block)
      }
      None => {
        // `path`'s body, under the mark rather than a node of its own.
        node_at(
          inner,
          K::Path.raw(),
          |inp: &mut GraphqlxLosslessInput<'inp, '_, Src, Ctx>| {
            path_root::<Src, Ctx>(inp)?;
            expect::<Src, Ctx>(inp, Kind::Identifier)?;
            path_tail::<Src, Ctx>(inp)
          },
        )
        .parse_input(inp)?;
        enum_or_typed_form::<Src, Ctx>(inp, marks, konst, block)
      }
    }
  }

  /// [`collection_or_enum`] behind its head's name, taken behind the anchors `marks`, which were
  /// minted in front of it: what `opener` opens where its own token stands behind the name, and
  /// everywhere else the path the name begins, `path`'s loop with the first name already
  /// consumed, and what goes on behind it. A map's key named like an item's keyword is read on
  /// from here behind the speculation that took its name, [`key_head`].
  #[inline(always)]
  fn collection_or_enum_behind_name<'inp, Src, Ctx>(
    inp,
    marks: NameMarks,
    konst: Constness,
    opener: Option<Opener>,
    block: Option<Owners>,
  ) {
    if let Some(opener) = opener {
      match (opener, peek_kind::<Src, Ctx>(inp)?) {
        (Opener::Collection(collection), Some(Kind::Bang)) => {
          return if block.is_some() {
            block_collection_body::<Src, Ctx>(inp, marks.outer, collection)
          } else {
            collection_body::<Src, Ctx>(inp, marks.outer, konst, collection)
          };
        }
        // The block's mark is the one before `const`, so the keyword and the trivia the peek
        // just crossed are the block's own first children. Only a block outside a block
        // switches the lexer's mode.
        (Opener::Block, Some(Kind::LBrace)) => {
          return block_braces::<Src, Ctx>(inp, marks.outer, block.is_none());
        }
        _ => {}
      }
    }
    // A path whose first segment is the name: one that happens to spell `set`, `map` or `const`,
    // or a key's. It may continue — `set::Thing` is one path of two segments — and `path_tail` is
    // `path`'s loop with the first name already consumed.
    node_at(
      marks.inner,
      K::Path.raw(),
      |inp: &mut GraphqlxLosslessInput<'inp, '_, Src, Ctx>| path_tail::<Src, Ctx>(inp),
    )
    .parse_input(inp)?;
    enum_or_typed_form::<Src, Ctx>(inp, marks, konst, block)
  }

  /// Behind a schema value's path, read under `marks`: a typed form where its bracket stands, and
  /// everywhere else the enum value the path is.
  #[inline(always)]
  fn enum_or_typed_form<'inp, Src, Ctx>(
    inp,
    marks: NameMarks,
    konst: Constness,
    block: Option<Owners>,
  ) {
    let opens_a_typed_form = match konst {
      Constness::Schema(_) => matches!(
        peek_kind::<Src, Ctx>(inp)?,
        Some(Kind::LAngle | Kind::LBrace | Kind::LParen)
      ),
      Constness::Const | Constness::NonConst => false,
    };
    if opens_a_typed_form {
      return typed_form::<Src, Ctx>(inp, marks.outer, marks.typed, konst, block);
    }
    node_at(
      marks.outer,
      K::EnumValue.raw(),
      |_: &mut GraphqlxLosslessInput<'inp, '_, Src, Ctx>| -> Result<(), GraphqlxLosslessError<'inp, Src, Ctx>> { Ok(()) },
    )
    .parse_input(inp)
  }

  /// A typed form after the path that names its type: `Point { x: 1 }`, `Box<i32> {}` or
  /// `Url("x")`, wrapped from the marks [`collection_or_enum`] minted before the path.
  ///
  /// The [`TypePath`](K::TypePath) is always there, with type arguments or without, since the
  /// form's type is one. `<` and then neither bracket is reported where the bracket should be, and
  /// the form is built as a typed object with no body: the type was written, and what is missing is
  /// the rest. With `block` the form's members are a block's, and its type arguments and its
  /// parenthesis leave what the productions `block` names read next. There a `)`, a `]` or a `>`
  /// in the bracket's place that no production around the form reads is taken behind the form,
  /// reported by no one more, as [`block_operand`] takes one where an operand stands: it closes
  /// nothing, and left, it would be reported again by what reads after the form.
  fn typed_form<'inp, Src, Ctx>(
    inp,
    value: tokora::cst::EventMark,
    ty: tokora::cst::EventMark,
    konst: Constness,
    block: Option<Owners>,
  ) {
    let has_arguments = peek_kind::<Src, Ctx>(inp)? == Some(Kind::LAngle);
    node_at(
      ty,
      K::TypePath.raw(),
      |inp: &mut GraphqlxLosslessInput<'inp, '_, Src, Ctx>| {
        if has_arguments {
          type_generics::<Src, Ctx>(inp, block.map_or(TypeAt::Schema(konst.policy()), TypeAt::Block))
        } else {
          Ok(())
        }
      },
    )
    .parse_input(inp)?;
    match (peek_kind::<Src, Ctx>(inp)?, block) {
      (Some(Kind::LBrace), Some(_)) => block_typed_object_body::<Src, Ctx>(inp, value),
      (Some(Kind::LParen), Some(owners)) => {
        block_typed_value_body::<Src, Ctx>(inp, value, owners)
      }
      (Some(Kind::LBrace), None) => typed_object_body::<Src, Ctx>(inp, value, konst),
      (Some(Kind::LParen), None) => typed_value_body::<Src, Ctx>(inp, value, konst),
      (head, block) => {
        recover::report_unexpected::<Src, Ctx>(inp, TYPED_FORM_HEADS)?;
        node_at(
          value,
          K::TypedObjectValue.raw(),
          |_: &mut GraphqlxLosslessInput<'inp, '_, Src, Ctx>| -> Result<(), GraphqlxLosslessError<'inp, Src, Ctx>> { Ok(()) },
        )
        .parse_input(inp)?;
        match (head, block) {
          (Some(head), Some(owners))
            if is_closer(head) && head != Kind::RBrace && !owners.owns(head) =>
          {
            block_skip::<Src, Ctx>(inp, owners.with_operators())
          }
          _ => Ok(()),
        }
      }
    }
  }

  /// `{ ObjectField* }` after a typed object's type path, its loop [`object_value`]'s.
  fn typed_object_body<'inp, Src, Ctx>(inp, mark: tokora::cst::EventMark, konst: Constness) {
    let mut frame = super::descend::<Src, Ctx>(inp)?;
    let inp = &mut *frame;
    node_at(
      mark,
      K::TypedObjectValue.raw(),
      |inp: &mut GraphqlxLosslessInput<'inp, '_, Src, Ctx>| object_fields::<Src, Ctx>(inp, konst),
    )
    .parse_input(inp)
  }

  /// `( Value )` after a typed value's type path: one value, and its closer tested as a list's is.
  ///
  /// A `}` of a block around the form ends it unclosed, by [`closes_enclosing_block`], and anything
  /// else before the `)` is reported once and skipped, so a second value is one diagnostic and the
  /// form still closes on its own `)`.
  fn typed_value_body<'inp, Src, Ctx>(inp, mark: tokora::cst::EventMark, konst: Constness) {
    let mut frame = super::descend::<Src, Ctx>(inp)?;
    let inp = &mut *frame;
    node_at(
      mark,
      K::TypedValue.raw(),
      |inp: &mut GraphqlxLosslessInput<'inp, '_, Src, Ctx>| {
        expect::<Src, Ctx>(inp, Kind::LParen)?;
        let open = opener_span(inp.span().end());
        let open_at: usize = inp.state().brace_depth();
        let opened: usize = inp.state().depth();
        required_value::<Src, Ctx>(inp, konst, Member::No)?;
        let mut frontier = recover::Frontier::default();
        loop {
          if eat_if::<Src, Ctx>(inp, Kind::RParen)? {
            return Ok(());
          }
          match peek_kind::<Src, Ctx>(inp)? {
            None => return recover::unclosed_parens::<Src, Ctx>(inp, open),
            Some(Kind::RBrace) if closes_enclosing_block(open_at, inp.state().brace_depth()) => {
              return recover::report_unexpected::<Src, Ctx>(inp, PARENS_CLOSER_HEADS);
            }
            // After the one value a schema position's typed value holds, what goes on with an
            // expression offers a block, and the run consumes.
            Some(head)
              if konst.is_schema()
                && (continues_an_expression(head)
                  || (is_number(head) && peek_signed_number::<Src, Ctx>(inp)?)) =>
            {
              expression_run::<Src, Ctx>(inp, RunAt::AfterValue)?
            }
            // Behind its one value, a schema position's form ends in front of an item's head, its
            // `)` reported missing there, and the root reads the item: no form that closes holds a
            // second value.
            Some(Kind::Identifier | Kind::InlineString | Kind::BlockString | Kind::LBrace)
              if konst.is_schema() =>
            {
              let mut ends = false;
              recover::ends_at_item::<Src, Ctx>(
                inp,
                konst.policy(),
                Goes::Closer,
                Kind::RParen,
                PARENS_CLOSER_HEADS,
                opened,
                &mut frontier,
                &mut ends,
              )?;
              if ends {
                return Ok(());
              }
              recover::unexpected::<Src, Ctx>(inp, PARENS_CLOSER_HEADS)?
            }
            // `unexpected` reports and consumes, so every turn returns or consumes.
            Some(_) => recover::unexpected::<Src, Ctx>(inp, PARENS_CLOSER_HEADS)?,
          }
        }
      },
    )
    .parse_input(inp)
  }

  /// `{ Expression }` after a block's `const`, retro-wrapped from the mark minted before the
  /// keyword so the keyword is the block's first child.
  ///
  /// With `switch`, this is the one production that moves the lexer into a block's mode and back:
  /// a schema position's block. Seven steps, written out so that no read crosses a switch. The
  /// caller's peek found the `{` and crossed the trivia after `const`, which is inside the node.
  /// The `{` is taken by `expect`, with nothing cached behind it; the lexer enters the block; the
  /// expression's first peek is the first lex in the mode, so the trivia after the `{` is lexed in
  /// it; the body runs to its `}`; the lexer leaves the block, so the trivia after the `}` is the
  /// first thing lexed out of the mode; and the node is the mark's. A terminal stop writes no
  /// state, so the stop stays one.
  ///
  /// # Whether a stop is latched, not where
  ///
  /// An error is judged a stop by its own mark, by a stop on record at the cursor, or by the
  /// witness: a trip recorded while the body ran with a stop still latched, wherever it latched.
  /// `state_mut` re-keys the input, which drops a latched stop, and `at_scanner_stop` is blind to
  /// one latched ahead of the cursor by a read past the staged head; the witness, its baseline
  /// taken before the body, is not, so a read of any width inside the block can never have its
  /// stop cleared by the leave. Under a rejecting emitter it still answers: the trip is counted
  /// and its boundary latched before the diagnostic is offered.
  ///
  /// Under the emitter every door installs, which records a report and goes on, nothing but a
  /// terminal error leaves the body: its expression catches every recoverable error its operand
  /// raises, and every other recovery inside it reports and reads on. So the mode is left at the
  /// block's `}` or at the end of input, with nothing staged. An emitter that refused a report
  /// would send that report's `Err` out of the body, and the lexer leaves the block before it is
  /// returned, so nothing after it is lexed in the mode.
  ///
  /// Without `switch` it is a block inside a block, whose lexer is in the mode already: it reads
  /// the same tokens and touches no state.
  fn block_braces<'inp, Src, Ctx>(inp, mark: tokora::cst::EventMark, switch: bool) {
    let mut frame = super::descend::<Src, Ctx>(inp)?;
    let inp = &mut *frame;
    node_at(
      mark,
      K::ConstBlock.raw(),
      |inp: &mut GraphqlxLosslessInput<'inp, '_, Src, Ctx>| {
        expect::<Src, Ctx>(inp, Kind::LBrace)?;
        let open = opener_span(inp.span().end());
        // Read once the block's own `{` is committed, so it counts that brace.
        let floor: usize = inp.state().brace_depth();
        if switch {
          inp.state_mut().enter_const_block();
        }
        let scan = inp.scanner_trip_snapshot();
        let body = block_body::<Src, Ctx>(inp, open, floor);
        if switch {
          let stopped = match &body {
            Ok(()) => false,
            Err(error) => {
              error.is_terminal()
                || inp.at_scanner_stop()
                || inp.scanner_stopped_during_attempt(scan)
            }
          };
          if !stopped {
            inp.state_mut().leave_const_block();
          }
        }
        body
      },
    )
    .parse_input(inp)
  }

  /// A block's inside, from the expression to its `}`: an object value's loop around the one
  /// expression.
  ///
  /// # Where the body ends
  ///
  /// `floor` is the lexer's count of open braces once the block's `{` is committed, and a `}` at
  /// the head with exactly `floor` open is the block's own: the head is only peeked, so it is not
  /// in the count yet. That is a module's body's rule, and every production of a block delimited by
  /// braces ends by it, an object, a typed object, a set and a map too: at its own `}` or at the
  /// end of input, and at nothing else. Two arms guard it, and no text reaches either, since inside
  /// a block no production takes a `}` it does not own: a bracket is read by the production that
  /// looks for its closer, and any other junk is a token at a time. With more braces open, a `}`
  /// closes one that something inside left open, and is one junk token; with fewer, the block's
  /// own was taken, and the block ends where it stands.
  ///
  /// The end of input leaves the block unclosed at its `{`. Anything else, what ended the
  /// expression without being the block's, is reported against the `}` and skipped as
  /// [`block_junk`] skips, so every turn returns or consumes.
  #[inline(always)]
  fn block_body<'inp, Src, Ctx>(inp, open: tokora::SimpleSpan, floor: usize) {
    block_expression::<Src, Ctx>(inp, Owners::NONE)?;
    loop {
      match peek_kind::<Src, Ctx>(inp)? {
        None => return recover::unclosed_object::<Src, Ctx>(inp, open),
        Some(Kind::RBrace) => {
          let now: usize = inp.state().brace_depth();
          if now == floor {
            return expect::<Src, Ctx>(inp, Kind::RBrace);
          }
          if now < floor {
            return Ok(());
          }
          block_stray_brace::<Src, Ctx>(inp)?;
        }
        Some(_) => block_junk::<Src, Ctx>(inp, BRACE_CLOSER_HEADS, Owners::NONE)?,
      }
    }
  }

  /// A `}` at the head of a production of a block delimited by braces, with more braces open than
  /// the production's own count: it closes one that something inside left open, and is one junk
  /// token, reported and taken into an `Error`. No text reaches it: see [`block_body`].
  fn block_stray_brace<'inp, Src, Ctx>(inp) {
    // Through the substrate's door, as every skip's report is: what is skipped is a hole.
    crate::lossless::recover::report_unexpected(inp, &[])?;
    recover::skip_one::<Src, Ctx>(inp)
  }

  /// The expression a block, a parenthesis or a block's member holds,
  /// `PrefixOp* Operand (BinaryOp PrefixOp* Operand)*`: one [`Expression`](K::Expression) node
  /// around it, always, a lone operand's too, read by tokora's flat driver.
  ///
  /// Where its trivia lands is the rule, and it is the substrate's own: a committed token lands in
  /// the innermost node open at its commit. The leading trivia is crossed by a peek made before the
  /// node opens, so it is the caller's. Every token after it is committed inside the node: a
  /// prefix operator and a binary one by the driver, each as one token child of the node, and the
  /// trivia in front of an operand by the operand's own peek. The trailing trivia is crossed by
  /// the driver's read after the last operand, the read that finds whether the expression goes on,
  /// so it is the expression's. What ends the expression is judged after the node has closed: a
  /// `,`, a closer, a `=>`, a token `owners` holds or the end of input ends it, and anything else
  /// is reported once, against an operator or a `,`, and skipped as [`block_junk`] skips, beside
  /// the node, in its caller's.
  ///
  /// `owners` names what the productions around the expression read next, as far out as the
  /// nearest one delimited by braces: a missing operand in front of one is reported and leaves it
  /// to that production, as it leaves a closer.
  ///
  /// # The operand is the net
  ///
  /// The driver's operand declines at a `-` or a `!`, which the driver then takes as a prefix
  /// operator. At every other head it reads the operand as a module's body judges an item, through
  /// `depth::judge_turn`. A failure that ends the document is returned, and nothing is written.
  /// Any other has reported itself where it failed, and only the productions a constant position
  /// has raise one: a path's `::` or name, or a variable's name, each under an operand. The operand
  /// then accepts where the failure left the input. So no recoverable error leaves a block, no
  /// definition is lost to a mistake between a block's braces, and the driver's own refusal of a
  /// missing operand is never raised.
  fn block_expression<'inp, Src, Ctx>(inp, owners: Owners) {
    peek_kind::<Src, Ctx>(inp)?;
    node(
      K::Expression.raw(),
      |inp: &mut GraphqlxLosslessInput<'inp, '_, Src, Ctx>| {
        flat::<ConstExpr, u8, _, super::GraphqlxLosslessLexer<'inp, Src>, (), Ctx, Brand>(
          CONST_EXPR,
          |inp: &mut GraphqlxLosslessInput<'inp, '_, Src, Ctx>| -> Result<
            ParseAttempt<()>,
            GraphqlxLosslessError<'inp, Src, Ctx>,
          > {
            // The peek commits the trivia in front of the term into the expression.
            if let Some(Kind::Minus | Kind::Bang) = peek_kind::<Src, Ctx>(inp)? {
              return Ok(ParseAttempt::Decline);
            }
            let JudgedTurn { turn, .. }: JudgedTurn<(), GraphqlxLosslessError<'inp, Src, Ctx>> =
              depth::judge_turn(inp, |inp| block_operand::<Src, Ctx>(inp, owners));
            // A recoverable failure has reported itself, and the operand accepts where it stands.
            if let RootTurn::EndsTheDocument(error) = turn {
              return Err(error);
            }
            Ok(ParseAttempt::Accept(()))
          },
        )
        .bare()
        .parse_into(inp, &mut ())
      },
    )
    .parse_input(inp)?;
    match peek_kind::<Src, Ctx>(inp)? {
      None
      | Some(
        Kind::Separator | Kind::RBrace | Kind::RBracket | Kind::RParen | Kind::FatArrow,
      ) => Ok(()),
      Some(head) if owners.owns(head) => Ok(()),
      Some(_) => block_junk::<Src, Ctx>(inp, OPERATOR_OR_SEPARATOR_HEADS, owners),
    }
  }

  /// One operand inside a block, read wherever it stands and reported through
  /// [`BLOCK_OPERAND_HEADS`] where none begins. An operand has no prefix operator: the expression's
  /// driver reads those before it is asked.
  ///
  /// A `}`, a token `owners` holds, or the end of input is reported and left, as a required value's
  /// is, and nothing is built there: the operand is then empty. So is a token only a binary operator
  /// is, `*`, `/`, `%`, `+`, `<<`, `>>`, `&` or `|`, which the expression's driver then takes as the
  /// operator after the hole: `1 + * 2` is one report and keeps both operators. Any other head that
  /// begins no operand is [`block_junk`]'s, inside the expression, and its run stops in front of an
  /// operator, which the driver reads next. That holds of a `)`, a `]` or a `>` no production
  /// around the operand reads: it closes nothing, so it is junk where the operand stands, and
  /// `1 + ) * 2` is one report and keeps `* 2` in the expression. A `$` is reported and still built,
  /// as in a constant position.
  fn block_operand<'inp, Src, Ctx>(inp, owners: Owners) {
    match peek_kind::<Src, Ctx>(inp)? {
      Some(Kind::Dollar) => {
        recover::report_unexpected::<Src, Ctx>(inp, BLOCK_OPERAND_HEADS)?;
        variable::<Src, Ctx>(inp)
      }
      Some(Kind::Int) => int_value::<Src, Ctx>(inp),
      Some(Kind::Float) => float_value::<Src, Ctx>(inp),
      Some(Kind::InlineString | Kind::BlockString) => string_value::<Src, Ctx>(inp),
      Some(Kind::Char) => char_value::<Src, Ctx>(inp),
      Some(Kind::PrefixedString) => prefixed_string_value::<Src, Ctx>(inp),
      Some(Kind::LParen) => paren_value::<Src, Ctx>(inp, owners),
      Some(Kind::LBracket) => block_list_value::<Src, Ctx>(inp, owners),
      Some(Kind::LBrace) => block_object_value::<Src, Ctx>(inp),
      Some(Kind::Tilde | Kind::DotDot | Kind::Caret) => {
        collection_or_enum::<Src, Ctx>(inp, Constness::SCHEMA, None, Some(owners))
      }
      Some(Kind::Identifier) => block_name::<Src, Ctx>(inp, owners),
      // A `::` at an operand's head, as at a value's: `leading-path-separator`, the `::` alone in
      // an `Error` node, and the operand behind it read in its place.
      Some(Kind::PathSeparator) => {
        recover::report_leading_separator::<Src, Ctx>(inp)?;
        recover::skip_one::<Src, Ctx>(inp)?;
        match peek_kind::<Src, Ctx>(inp)? {
          Some(Kind::Identifier) => block_name::<Src, Ctx>(inp, owners),
          _ => Ok(()),
        }
      }
      None => recover::report_unexpected::<Src, Ctx>(inp, BLOCK_OPERAND_HEADS),
      Some(head) if head == Kind::RBrace || owners.owns(head) || is_binary_only(head) => {
        recover::report_unexpected::<Src, Ctx>(inp, BLOCK_OPERAND_HEADS)
      }
      Some(_) => block_junk::<Src, Ctx>(inp, BLOCK_OPERAND_HEADS, owners.with_operators()),
    }
  }

  /// A name at an operand's head inside a block: `true`, `false`, `null`, a block inside the
  /// block when `const` is followed by `{`, a set or a map when `set` or `map` is followed by `!`,
  /// and otherwise a path, which `<`, `{` or `(` after it makes the type of a typed form. All but
  /// the first three are [`collection_or_enum`]'s, as at a schema value's head, with `owners`.
  fn block_name<'inp, Src, Ctx>(inp, owners: Owners) {
    let opener = match peek_as::<Src, Ctx, Keyword>(inp)? {
      Some(Keyword::True | Keyword::False) => return boolean_value::<Src, Ctx>(inp),
      Some(Keyword::Null) => return null_value::<Src, Ctx>(inp),
      Some(Keyword::Set) => Some(Opener::Collection(Collection::Set)),
      Some(Keyword::Map) => Some(Opener::Collection(Collection::Map)),
      Some(Keyword::Const) => Some(Opener::Block),
      _ => None,
    };
    collection_or_enum::<Src, Ctx>(inp, Constness::SCHEMA, opener, Some(owners))
  }

  /// `b"…"` or `i"…"`: one token, whose node is [`BytesValue`](K::BytesValue) or
  /// [`IdValue`](K::IdValue) by the literal's prefix.
  fn prefixed_string_value<'inp, Src, Ctx>(inp) {
    let prefix = inp.peek_head_map(|token| match token.data {
      LosslessToken::LitPrefixedStr(literal) => Some(literal.prefix()),
      _ => None,
    })?;
    let kind = match prefix.flatten() {
      Some(StrPrefix::Id) => K::IdValue,
      // The lexer makes `b` and `i` alone; every other letter before a string is refused.
      _ => K::BytesValue,
    };
    node(
      kind.raw(),
      |inp: &mut GraphqlxLosslessInput<'inp, '_, Src, Ctx>| {
        expect::<Src, Ctx>(inp, Kind::PrefixedString)
      },
    )
    .parse_input(inp)
  }

  /// `( Expression )` inside a block: one expression, and its closer tested as a list's is. A
  /// separator is not its own, so `(1,)` is one report, at the comma, against the `)`.
  fn paren_value<'inp, Src, Ctx>(inp, owners: Owners) {
    let mut frame = super::descend::<Src, Ctx>(inp)?;
    let inp = &mut *frame;
    node(
      K::ParenValue.raw(),
      |inp: &mut GraphqlxLosslessInput<'inp, '_, Src, Ctx>| {
        parenthesized::<Src, Ctx>(inp, owners)
      },
    )
    .parse_input(inp)
  }

  /// `( Expression )` inside whichever node its caller opened: a parenthesis's, and a typed value's
  /// inside a block. Opens no node, and is always inlined.
  ///
  /// A parenthesis is not delimited by braces, so it leaves what the productions around it read
  /// next: a `}`, which is never a parenthesis's own inside a block, and a token `owners` holds.
  /// In front of either it reports its `)` missing and returns. Anything else before the `)` is
  /// reported once, against the `)`, and skipped as [`block_junk`] skips.
  #[inline(always)]
  fn parenthesized<'inp, Src, Ctx>(inp, owners: Owners) {
    expect::<Src, Ctx>(inp, Kind::LParen)?;
    let open = opener_span(inp.span().end());
    let inside = owners.with(Kind::RParen);
    block_expression::<Src, Ctx>(inp, inside)?;
    loop {
      if eat_if::<Src, Ctx>(inp, Kind::RParen)? {
        return Ok(());
      }
      match peek_kind::<Src, Ctx>(inp)? {
        None => return recover::unclosed_parens::<Src, Ctx>(inp, open),
        Some(head) if head == Kind::RBrace || owners.owns(head) => {
          return recover::report_unexpected::<Src, Ctx>(inp, PARENS_CLOSER_HEADS);
        }
        // The head is none of what the skip leaves, so it consumes, and every turn returns or
        // consumes.
        Some(_) => block_junk::<Src, Ctx>(inp, PARENS_CLOSER_HEADS, inside)?,
      }
    }
  }

  /// `[ Expression (, Expression)* ,? ]` inside a block: each element one expression, and a `,`
  /// between two.
  ///
  /// A list is not delimited by braces: in front of a `}` and of a token `owners` holds it reports
  /// its `]` missing and returns, as a parenthesis does. Its own `,` and `]` are asked first, so a
  /// `,` at an element's head is an element missing, which the operand reports, and the turn after
  /// takes the `,`. After an element a `,` goes on and the `]` ends the list; anything else ended
  /// the element's expression without being the list's own, and is reported once, against the
  /// `]`, and skipped as [`block_junk`] skips. So every turn returns or consumes.
  fn block_list_value<'inp, Src, Ctx>(inp, owners: Owners) {
    let mut frame = super::descend::<Src, Ctx>(inp)?;
    let inp = &mut *frame;
    node(
      K::ListValue.raw(),
      |inp: &mut GraphqlxLosslessInput<'inp, '_, Src, Ctx>| {
        expect::<Src, Ctx>(inp, Kind::LBracket)?;
        let open = opener_span(inp.span().end());
        let inside = owners.with(Kind::Separator).with(Kind::RBracket);
        let mut at_element = true;
        loop {
          if eat_if::<Src, Ctx>(inp, Kind::RBracket)? {
            return Ok(());
          }
          if !at_element && eat_if::<Src, Ctx>(inp, Kind::Separator)? {
            at_element = true;
            continue;
          }
          match peek_kind::<Src, Ctx>(inp)? {
            None => return recover::unclosed_list::<Src, Ctx>(inp, open),
            Some(head)
              if head == Kind::RBrace || (head != Kind::Separator && owners.owns(head)) =>
            {
              return recover::report_unexpected::<Src, Ctx>(inp, LIST_CLOSER_HEADS);
            }
            Some(_) if at_element => {
              block_expression::<Src, Ctx>(inp, inside)?;
              at_element = false;
            }
            Some(_) => {
              block_junk::<Src, Ctx>(inp, LIST_CLOSER_HEADS, inside)?;
              at_element = true;
            }
          }
        }
      },
    )
    .parse_input(inp)
  }

  /// `{ ObjectField (, ObjectField)* ,? }` inside a block: each field's value one expression.
  fn block_object_value<'inp, Src, Ctx>(inp) {
    let mut frame = super::descend::<Src, Ctx>(inp)?;
    let inp = &mut *frame;
    node(
      K::ObjectValue.raw(),
      |inp: &mut GraphqlxLosslessInput<'inp, '_, Src, Ctx>| block_object_fields::<Src, Ctx>(inp),
    )
    .parse_input(inp)
  }

  /// The `{`, the fields and the `}` of an object or a typed object inside a block, inside
  /// whichever node its caller opened. Opens no node, and is always inlined.
  #[inline(always)]
  fn block_object_fields<'inp, Src, Ctx>(inp) {
    expect::<Src, Ctx>(inp, Kind::LBrace)?;
    let open = opener_span(inp.span().end());
    // Read once the object's own `{` is committed, so it counts that brace.
    let floor: usize = inp.state().brace_depth();
    block_brace_members::<Src, Ctx>(inp, open, floor, None)
  }

  /// `Name : Expression` — an object field inside a block, its value an expression.
  ///
  /// The `:` is read, not expected. Where it stands it is taken; elsewhere it is reported once, and
  /// what stands in front of it is skipped as [`block_junk`] skips, with no report more, up to the
  /// `:`, or up to what the object reads next, its `,` or its `}`, or the end of input. There the
  /// field ends with what it has: a `:` that is missing costs the field its value, and never the
  /// object or the definition around it.
  fn block_object_field<'inp, Src, Ctx>(inp) {
    node(
      K::ObjectField.raw(),
      |inp: &mut GraphqlxLosslessInput<'inp, '_, Src, Ctx>| {
        expect::<Src, Ctx>(inp, Kind::Identifier)?;
        if !eat_if::<Src, Ctx>(inp, Kind::Colon)? {
          recover::report_unexpected::<Src, Ctx>(inp, COLON_HEADS)?;
          block_skip_to::<Src, Ctx>(inp, Kind::Colon, Owners::MEMBERS)?;
          if !eat_if::<Src, Ctx>(inp, Kind::Colon)? {
            return Ok(());
          }
        }
        block_expression::<Src, Ctx>(inp, Owners::MEMBERS)
      },
    )
    .parse_input(inp)
  }

  /// `Expression => Expression` — a map entry inside a block, both halves expressions.
  ///
  /// The key leaves the `=>` and the map's `,`. The `=>` is read as a field's `:` is, see
  /// [`block_object_field`]: where it is missing the entry ends with its key.
  fn block_map_entry<'inp, Src, Ctx>(inp) {
    node(
      K::MapEntry.raw(),
      |inp: &mut GraphqlxLosslessInput<'inp, '_, Src, Ctx>| {
        block_expression::<Src, Ctx>(inp, Owners::MEMBERS.with(Kind::FatArrow))?;
        if !eat_if::<Src, Ctx>(inp, Kind::FatArrow)? {
          recover::report_unexpected::<Src, Ctx>(inp, FAT_ARROW_HEADS)?;
          block_skip_to::<Src, Ctx>(inp, Kind::FatArrow, Owners::MEMBERS)?;
          if !eat_if::<Src, Ctx>(inp, Kind::FatArrow)? {
            return Ok(());
          }
        }
        block_expression::<Src, Ctx>(inp, Owners::MEMBERS)
      },
    )
    .parse_input(inp)
  }

  /// What stands in front of a part a production inside a block reads, `part`, skipped as
  /// [`block_junk`] skips and reported by no one: the production has reported the part missing
  /// once. It stops in front of the part, and in front of what it must leave, the end of input, a
  /// `}` and a token `owners` holds, so every turn consumes or returns; a bracket it reads leaves
  /// the part too.
  fn block_skip_to<'inp, Src, Ctx>(inp, part: Kind, owners: Owners) {
    let leaves = owners.with(part);
    loop {
      match peek_kind::<Src, Ctx>(inp)? {
        None => return Ok(()),
        Some(head) if head == Kind::RBrace || leaves.owns(head) => return Ok(()),
        Some(_) => block_skip::<Src, Ctx>(inp, leaves)?,
      }
    }
  }

  /// The `! { … }` body of a `set` or a `map` inside a block, retro-wrapped from the mark
  /// [`collection_or_enum`] minted before the keyword, as [`collection_body`] is: a set's members
  /// are expressions and a map's are entries, and a `,` separates two.
  ///
  /// The `{` is read, not expected: where it is missing it is reported where it should be, and the
  /// form ends with no body.
  ///
  /// The level of nesting the body costs is taken once its `{` is there, and held through its
  /// members, as the syntactic layer counts it: a `set!` or a `map!` with no `{` is refused at the
  /// `{` it is missing, whatever the ceiling, and never at the depth.
  fn block_collection_body<'inp, Src, Ctx>(
    inp,
    mark: tokora::cst::EventMark,
    collection: Collection,
  ) {
    let kind = match collection {
      Collection::Set => K::SetValue,
      Collection::Map => K::MapValue,
    };
    node_at(
      mark,
      kind.raw(),
      |inp: &mut GraphqlxLosslessInput<'inp, '_, Src, Ctx>| {
        // The `!` the caller peeked.
        expect::<Src, Ctx>(inp, Kind::Bang)?;
        if peek_kind::<Src, Ctx>(inp)? != Some(Kind::LBrace) {
          return recover::report_unexpected::<Src, Ctx>(inp, COLLECTION_BODY_HEADS);
        }
        let mut frame = super::descend::<Src, Ctx>(inp)?;
        let inp = &mut *frame;
        expect::<Src, Ctx>(inp, Kind::LBrace)?;
        let open = opener_span(inp.span().end());
        // Read once the form's own `{` is committed, so it counts that brace.
        let floor: usize = inp.state().brace_depth();
        block_brace_members::<Src, Ctx>(inp, open, floor, Some(collection))
      },
    )
    .parse_input(inp)
  }

  /// `{ ObjectField* }` after a typed object's type path inside a block, its fields a block's.
  fn block_typed_object_body<'inp, Src, Ctx>(inp, mark: tokora::cst::EventMark) {
    let mut frame = super::descend::<Src, Ctx>(inp)?;
    let inp = &mut *frame;
    node_at(
      mark,
      K::TypedObjectValue.raw(),
      |inp: &mut GraphqlxLosslessInput<'inp, '_, Src, Ctx>| block_object_fields::<Src, Ctx>(inp),
    )
    .parse_input(inp)
  }

  /// `( Expression )` after a typed value's type path inside a block: one expression, as a
  /// parenthesis holds, and what `owners` holds left as a parenthesis leaves it.
  fn block_typed_value_body<'inp, Src, Ctx>(
    inp,
    mark: tokora::cst::EventMark,
    owners: Owners,
  ) {
    let mut frame = super::descend::<Src, Ctx>(inp)?;
    let inp = &mut *frame;
    node_at(
      mark,
      K::TypedValue.raw(),
      |inp: &mut GraphqlxLosslessInput<'inp, '_, Src, Ctx>| {
        parenthesized::<Src, Ctx>(inp, owners)
      },
    )
    .parse_input(inp)
  }

  /// The members of a set, a map, an object or a typed object inside a block, its `{` consumed and
  /// up to its `}`: a set's expressions or a map's entries, as `collection` names, or with none an
  /// object's fields, and a `,` between two.
  ///
  /// The `}` is the one the lexer's count gives the aggregate, by `floor`, as [`block_body`] reads
  /// the block's. After a member a `,` goes on; anything else ended the member without being the
  /// aggregate's own, and is reported once, against the `}`, and skipped as [`block_junk`] skips.
  /// The end of input leaves the aggregate unclosed at its `{`. A `,` at a member's head is the
  /// aggregate's own: a set's missing member is its operand's report, and a map's or an object's
  /// is reported here, and the `,` is taken, so the next member is read. A field's head is a name
  /// and a map entry's is never a closer: anything else there is skipped, as an object's is outside
  /// a block. So every turn returns or consumes.
  #[inline(always)]
  fn block_brace_members<'inp, Src, Ctx>(
    inp,
    open: tokora::SimpleSpan,
    floor: usize,
    collection: Option<Collection>,
  ) {
    let mut at_member = true;
    loop {
      let Some(head) = peek_kind::<Src, Ctx>(inp)? else {
        return recover::unclosed_object::<Src, Ctx>(inp, open);
      };
      match head {
        Kind::RBrace => {
          let now: usize = inp.state().brace_depth();
          if now == floor {
            return expect::<Src, Ctx>(inp, Kind::RBrace);
          }
          if now < floor {
            return Ok(());
          }
          block_stray_brace::<Src, Ctx>(inp)?;
        }
        Kind::Separator if !at_member => {
          expect::<Src, Ctx>(inp, Kind::Separator)?;
          at_member = true;
        }
        Kind::Separator if collection != Some(Collection::Set) => {
          let heads = match collection {
            Some(_) => BLOCK_OPERAND_HEADS,
            None => OBJECT_FIELD_HEADS,
          };
          recover::report_unexpected::<Src, Ctx>(inp, heads)?;
          expect::<Src, Ctx>(inp, Kind::Separator)?;
        }
        _ if at_member => {
          match collection {
            Some(Collection::Set) => block_expression::<Src, Ctx>(inp, Owners::MEMBERS)?,
            Some(Collection::Map) if is_closer(head) => {
              block_junk::<Src, Ctx>(inp, BRACE_CLOSER_HEADS, Owners::MEMBERS)?;
              continue;
            }
            Some(Collection::Map) => block_map_entry::<Src, Ctx>(inp)?,
            None if head == Kind::Identifier => block_object_field::<Src, Ctx>(inp)?,
            None => {
              block_junk::<Src, Ctx>(inp, OBJECT_FIELD_HEADS, Owners::MEMBERS)?;
              continue;
            }
          }
          at_member = false;
        }
        _ => {
          block_junk::<Src, Ctx>(inp, BRACE_CLOSER_HEADS, Owners::MEMBERS)?;
          at_member = true;
        }
      }
    }
  }

  /// A token nobody asked for, inside a `const { … }` block: the one recovery a production makes
  /// while the lexer is in the block's mode. Reported once, against `expected`, at the first token
  /// of the run, and then skipped as [`block_skip`] skips, with `owners`.
  ///
  /// Every caller has asked about what the skip leaves before it calls, the end of input, a `}`
  /// and a token `owners` holds, so here the skip consumes: a caller's loop turns once for each
  /// run or group it is handed, and returns at what it leaves. Nothing is counted and nothing is
  /// read twice.
  fn block_junk<'inp, Src, Ctx>(inp, expected: &'static [Kind], owners: Owners) {
    // Through the substrate's door, as every skip's report is: what is skipped is a hole.
    crate::lossless::recover::report_unexpected(inp, expected)?;
    block_skip::<Src, Ctx>(inp, owners)
  }

  /// One run of junk inside a block, into an `Error` node, reported by no one.
  ///
  /// It takes nothing at the end of input, at a `}`, or at a token `owners` holds, which a
  /// production around it reads next. A `(`, `[` or `{` is read by that bracket's own production,
  /// [`paren_value`], [`block_list_value`] or [`block_object_value`], with `owners`, so a group is
  /// closed by the production that looks for its closer, and that production leaves an owned token
  /// as every other does. Any other token is taken, and after it every token that neither begins an
  /// operand nor closes or separates anything, nor is held by `owners`: a `:`, a lone `<`, and an
  /// operator where `owners` does not hold the operators. So after an expression has ended a run of
  /// operators is one node and one report, and where an operand stands a run stops in front of the
  /// operator after it.
  ///
  /// The `Error` node may hold a node, a parenthesis, a list or an object read as junk. It is
  /// opened from a mark once the run is in hand, as a skipped token's is.
  fn block_skip<'inp, Src, Ctx>(inp, owners: Owners) {
    let Some(head) = peek_kind::<Src, Ctx>(inp)? else {
      return Ok(());
    };
    if head == Kind::RBrace || owners.owns(head) {
      return Ok(());
    }
    let mark = inp.cst_mark();
    match head {
      Kind::LParen => paren_value::<Src, Ctx>(inp, owners)?,
      Kind::LBracket => block_list_value::<Src, Ctx>(inp, owners)?,
      Kind::LBrace => block_object_value::<Src, Ctx>(inp)?,
      _ => {
        inp.try_expect_or_stop(|_| true)?;
        while let Some(next) = peek_kind::<Src, Ctx>(inp)? {
          if begins_block_operand(next)
            || is_closer(next)
            || matches!(next, Kind::Separator | Kind::FatArrow)
            || owners.owns(next)
          {
            break;
          }
          inp.try_expect_or_stop(|_| true)?;
        }
      }
    }
    inp.cst_start_at(mark, K::Error.raw());
    inp.cst_finish(K::Error.raw());
    Ok(())
  }

  /// `= Value[Const]`, in the flavour `konst` names.
  ///
  /// A default is constant in both positions the grammar puts it in, and the two read different
  /// value grammars: a member's default is a [`Schema`](Constness::Schema) position, and a
  /// variable's an executable document's [`Const`](Constness::Const) one. So the flavour is the
  /// call site's, as every other value position's is, and so is `member`, what closes the list of
  /// members the default's member stands in.
  fn default_value<'inp, Src, Ctx>(inp, konst: Constness, member: Member) {
    node(
      K::DefaultValue.raw(),
      |inp: &mut GraphqlxLosslessInput<'inp, '_, Src, Ctx>| {
        expect::<Src, Ctx>(inp, Kind::Equal)?;
        required_value::<Src, Ctx>(inp, konst, member)
      },
    )
    .parse_input(inp)
  }

  /// A value where the grammar requires exactly one: after the `:` of an argument or of an object
  /// field, after a map entry's `=>`, after a default's `=`. Opens no node of its own.
  ///
  /// A closing delimiter at the head is the closer of the block this position stands in: it is
  /// reported and left, and the block closes on it. Every other head is [`value`]'s, but for one:
  /// where `member` says the value is a member's, an argument's, an object field's or a member's
  /// default, in a schema position the run of an expression at its head stands in a list of
  /// members, so it leaves the next member's `name :` to the member loop, and `member` tells it
  /// what closes that list. Outside a schema position no run reads anything, and `member` changes
  /// nothing.
  ///
  /// A list and a set call [`value`] itself and must: their loops end only because its recovery
  /// consumes, so a member position that left its head would never end.
  fn required_value<'inp, Src, Ctx>(inp, konst: Constness, member: Member) {
    match peek_kind::<Src, Ctx>(inp)? {
      Some(head) if is_closer(head) => {
        recover::report_unexpected::<Src, Ctx>(inp, konst.value_heads())
      }
      Some(head)
        if member != Member::No
          && konst.is_schema()
          && (is_operator(head) || head == Kind::LParen) =>
      {
        expression_run::<Src, Ctx>(inp, RunAt::MemberValue(member))
      }
      _ => value::<Src, Ctx>(inp, konst),
    }
  }

  /// `= ItemValue`: a constant's value or a definition's default, at an item's end, in the
  /// flavour `konst` names, `items` saying what the root around the item reads.
  ///
  /// [`default_value`]'s node around [`item_value`], and then, in a schema position, the run of an
  /// expression after a written value, where what follows goes on with one, beside the node in the
  /// item's own, as an input value's default has it. What follows the run is the next item.
  fn item_default_value<'inp, Src, Ctx>(inp, konst: Constness, items: impl Items) {
    node(
      K::DefaultValue.raw(),
      |inp: &mut GraphqlxLosslessInput<'inp, '_, Src, Ctx>| {
        expect::<Src, Ctx>(inp, Kind::Equal)?;
        item_value::<Src, Ctx>(inp, konst, items)
      },
    )
    .parse_input(inp)?;
    if konst.is_schema() {
      let mut goes_on = false;
      item_end_follows::<Src, Ctx>(inp, ItemEnd::Expression, &mut goes_on)?;
      if goes_on {
        expression_run::<Src, Ctx>(inp, RunAt::AfterMember(Member::Item(konst.policy())))?;
      }
    }
    Ok(())
  }

  /// Whether what `behind` names stands at the head behind the trivia in front of it, decided by a
  /// look-ahead that is given back; where it does, that trivia is committed here, into the item's
  /// node.
  ///
  /// Trivia is committed into an item's node only between two children it separates: a
  /// definition's last part and its default, or an item's value and the run of an expression behind
  /// it. Behind the item's last child it stays outside the node, left to what reads next. A peek
  /// commits the trivia it crosses into the node open around it, and neither a definition's last
  /// part, a `}` above all, nor a value that ends on its own token ends on a probe of its own: a
  /// committing peek there would close the item on its trailing trivia. And a default's node would
  /// take the trivia in front of its `=`, were it left to the default's own read.
  ///
  /// The look-ahead is not metered, unlike recovery's: it crosses the trivia in front of the head
  /// and any run of lexer errors in it, and reads the head, all of which the parse reads next. So
  /// each is lexed at most twice, here and by the read that commits it, which is linear in the
  /// document. What it lexes is still counted in the look-ahead meter, as every look-ahead's is,
  /// and this crate's tests read it apart, through [`item_end`].
  fn item_end_follows<'inp, Src, Ctx>(inp, behind: ItemEnd, follows: &mut bool) {
    #[cfg(all(test, feature = "std"))]
    let before = inp.token_budget().look_ahead_spent();
    #[cfg(all(test, feature = "std"))]
    let from = *inp.offset();
    let (ahead, head, crossed) = inp.look_ahead(|inp| {
      // The plant: a look-ahead that reads one token more than it may, which the assertion below
      // must refuse. A debug test build alone has it.
      #[cfg(all(test, feature = "std", debug_assertions))]
      if item_end::widened() {
        let _ = peek_kind::<Src, Ctx>(inp);
        let _ = inp.try_expect_or_stop(|_| true);
      }
      let head = peek_kind::<Src, Ctx>(inp).ok().flatten();
      let found = match (behind, head) {
        (_, None) => false,
        (ItemEnd::Default, Some(head)) => head == Kind::Equal,
        (ItemEnd::Expression, Some(head)) => {
          continues_an_expression(head)
            || (is_number(head) && matches!(peek_signed_number::<Src, Ctx>(inp), Ok(true)))
        }
      };
      #[cfg(all(test, feature = "std"))]
      super::recover::relex::record("item end", from, *inp.offset());
      (found, head, inp.span().end())
    });
    #[cfg(all(test, feature = "std"))]
    item_end::record(inp.token_budget().look_ahead_spent().saturating_sub(before));
    if ahead {
      let read = peek_kind::<Src, Ctx>(inp)?;
      // The look-ahead crossed the trivia this read crosses and read the head it reads, and
      // nothing else.
      debug_assert!(
        read == head && inp.span().end() == crossed,
        "the look-ahead at an item's end read more than the trivia in front of the head and the \
         head"
      );
    }
    *follows = ahead;
    Ok(())
  }

  /// The value at an item's end, where the grammar requires exactly one: [`required_value`]'s
  /// dispatch, with a path's head in a schema position read by [`item_path_value`], since no typed
  /// object stands at an item's end. Opens no node of its own.
  ///
  /// A `}` at the head while a brace is open closes the module's body the item stands in: it is
  /// reported and left, and the body closes on it. Any other closer closes nothing an item stands
  /// in, so it is reported and skipped, which leaves nothing for the loop around the item to report
  /// a second time. In a schema position an operator's token or a `(` at the head begins an
  /// expression, whose run stops in front of the next item, and a `::` is refused as [`value`]
  /// refuses it, with the value behind it read here again.
  fn item_value<'inp, Src, Ctx>(inp, konst: Constness, items: impl Items) {
    match peek_kind::<Src, Ctx>(inp)? {
      Some(Kind::RBrace) if inp.state().brace_depth() > 0 => {
        recover::report_unexpected::<Src, Ctx>(inp, konst.value_heads())
      }
      Some(head) if is_closer(head) => recover::unexpected::<Src, Ctx>(inp, konst.value_heads()),
      Some(head) if konst.is_schema() && (is_operator(head) || head == Kind::LParen) => {
        expression_run::<Src, Ctx>(inp, RunAt::MemberValue(Member::Item(konst.policy())))
      }
      // `true`, `false` and `null` first, as [`value`] reads them, and then every path.
      Some(Kind::Identifier) if konst.is_schema() => {
        match peek_as::<Src, Ctx, Keyword>(inp)? {
          Some(Keyword::True | Keyword::False | Keyword::Null) => value::<Src, Ctx>(inp, konst),
          _ => item_path_value::<Src, Ctx>(inp, konst, items),
        }
      }
      Some(Kind::Tilde | Kind::DotDot | Kind::Caret) if konst.is_schema() => {
        item_path_value::<Src, Ctx>(inp, konst, items)
      }
      // A `::` roots nothing: refused as [`value`] refuses it, `leading-path-separator` at the
      // `::`, taken alone into an `Error` node, and the value behind it read as an item's end
      // reads one, so a `{` behind its path where `items` reads a shorthand query is the next
      // item's (Codex #323 R4).
      Some(Kind::PathSeparator) if konst.is_schema() => {
        recover::report_leading_separator::<Src, Ctx>(inp)?;
        recover::skip_one::<Src, Ctx>(inp)?;
        match peek_kind::<Src, Ctx>(inp)? {
          Some(Kind::Identifier) => item_value::<Src, Ctx>(inp, konst, items),
          _ => Ok(()),
        }
      }
      _ => value::<Src, Ctx>(inp, konst),
    }
  }

  /// A path at an item's end, in a schema position: [`collection_or_enum`]'s head, written again,
  /// and then what decides it there, since no typed object stands at an item's end.
  ///
  /// The same three marks, `set` and `map` before `!` opening their collection, and `const` before
  /// `{` its block. After the path:
  ///
  /// - a `(`, or type arguments and then a `(`: a typed value, read by [`typed_form`]'s own steps;
  /// - a `{` behind no type arguments where `items` reads a shorthand query: the path is the value,
  ///   an [`EnumValue`](K::EnumValue), and the `{` is the next item's;
  /// - a `{` in front of which type arguments left open ended, where a shorthand query begins: the
  ///   typed object is built with no body, and the `{` is the next item's, reported by the
  ///   arguments alone;
  /// - a `{` anywhere else, behind type arguments or not: reported once, against a block around the
  ///   typed object, and the typed object is read whole;
  /// - type arguments and then neither bracket: reported where the bracket should be, and built as
  ///   a typed object with no body, as [`typed_form`] builds one, the head then left or skipped by
  ///   [`recover::leave_or_skip`];
  /// - anything else: an [`EnumValue`](K::EnumValue).
  ///
  /// Never inlined: an item's end is entered once for each item, and the frame it holds is no frame
  /// of a value's nesting, which [`collection_or_enum`] and [`typed_form`] stand on unchanged.
  #[inline(never)]
  fn item_path_value<'inp, Src, Ctx>(inp, konst: Constness, items: impl Items) {
    let opener = match peek_as::<Src, Ctx, Keyword>(inp)? {
      Some(Keyword::Set) => Some(Opener::Collection(Collection::Set)),
      Some(Keyword::Map) => Some(Opener::Collection(Collection::Map)),
      Some(Keyword::Const) => Some(Opener::Block),
      _ => None,
    };
    let outer = inp.cst_mark();
    let typed = inp.cst_mark();
    let inner = inp.cst_mark();
    match opener {
      Some(opener) => {
        expect::<Src, Ctx>(inp, Kind::Identifier)?;
        match (opener, peek_kind::<Src, Ctx>(inp)?) {
          (Opener::Collection(collection), Some(Kind::Bang)) => {
            return collection_body::<Src, Ctx>(inp, outer, konst, collection);
          }
          (Opener::Block, Some(Kind::LBrace)) => {
            return block_braces::<Src, Ctx>(inp, outer, true);
          }
          _ => {}
        }
        node_at(
          inner,
          K::Path.raw(),
          |inp: &mut GraphqlxLosslessInput<'inp, '_, Src, Ctx>| path_tail::<Src, Ctx>(inp),
        )
        .parse_input(inp)?;
      }
      None => {
        node_at(
          inner,
          K::Path.raw(),
          |inp: &mut GraphqlxLosslessInput<'inp, '_, Src, Ctx>| {
            path_root::<Src, Ctx>(inp)?;
            expect::<Src, Ctx>(inp, Kind::Identifier)?;
            path_tail::<Src, Ctx>(inp)
          },
        )
        .parse_input(inp)?;
      }
    }

    let head = peek_kind::<Src, Ctx>(inp)?;
    let opens_a_form = match head {
      Some(Kind::LBrace) => !executable(items),
      Some(Kind::LAngle | Kind::LParen) => true,
      _ => false,
    };
    if !opens_a_form {
      return node_at(
        outer,
        K::EnumValue.raw(),
        |_: &mut GraphqlxLosslessInput<'inp, '_, Src, Ctx>| -> Result<(), GraphqlxLosslessError<'inp, Src, Ctx>> { Ok(()) },
      )
      .parse_input(inp);
    }
    let has_arguments = head == Some(Kind::LAngle);
    let before: usize = inp.state().depth();
    node_at(
      typed,
      K::TypePath.raw(),
      |inp: &mut GraphqlxLosslessInput<'inp, '_, Src, Ctx>| {
        if has_arguments {
          type_generics::<Src, Ctx>(inp, TypeAt::Schema(konst.policy()))
        } else {
          Ok(())
        }
      },
    )
    .parse_input(inp)?;
    match peek_kind::<Src, Ctx>(inp)? {
      Some(Kind::LParen) => typed_value_body::<Src, Ctx>(inp, outer, konst),
      // Type arguments left open, their `<` still counted, ended in front of this `{` with their
      // own report, where a shorthand query begins: the typed object is built with no body, and
      // the `{` is left to the loop around the item, reported by no one more (Codex #323 R4).
      Some(Kind::LBrace) if has_arguments && inp.state().depth() > before => node_at(
        outer,
        K::TypedObjectValue.raw(),
        |_: &mut GraphqlxLosslessInput<'inp, '_, Src, Ctx>| -> Result<(), GraphqlxLosslessError<'inp, Src, Ctx>> { Ok(()) },
      )
      .parse_input(inp),
      // Reached behind no type arguments only where no query may begin after the item.
      Some(Kind::LBrace) => {
        recover::report_unexpected::<Src, Ctx>(inp, ITEM_END_BLOCK_HEADS)?;
        typed_object_body::<Src, Ctx>(inp, outer, konst)
      }
      // The typed object is built over what was written, and then the head is left for the loop
      // around the item or skipped, outside the node.
      _ => {
        recover::report_unexpected::<Src, Ctx>(inp, TYPED_FORM_HEADS)?;
        node_at(
          outer,
          K::TypedObjectValue.raw(),
          |_: &mut GraphqlxLosslessInput<'inp, '_, Src, Ctx>| -> Result<(), GraphqlxLosslessError<'inp, Src, Ctx>> { Ok(()) },
        )
        .parse_input(inp)?;
        recover::leave_or_skip::<Src, Ctx>(inp, items)
      }
    }
  }

  /// Dispatch on the value head. Opens **no** node of its own; the chosen production opens its own.
  ///
  /// Three arms have no GraphQL counterpart. A `char` literal opens a [`char_value`], a root's
  /// sigil opens a rooted enum value, and the `set`/`map` spellings inside the `Identifier` arm
  /// route to [`collection_or_enum`] rather than straight to [`enum_value`] — everything else
  /// about the identifier arm is GraphQL's, since `true`, `false` and `null` are reserved in both
  /// dialects and reserved only in a path's first segment. In a schema position every path goes
  /// to [`collection_or_enum`], which decides whether it names a typed form's type.
  fn value<'inp, Src, Ctx>(inp, konst: Constness) {
    match peek_kind::<Src, Ctx>(inp)? {
      Some(Kind::Dollar) => {
        if konst.forbids_variable() {
          recover::report_unexpected::<Src, Ctx>(inp, CONST_VALUE_HEADS)?;
        }
        variable::<Src, Ctx>(inp)
      }
      Some(Kind::Int) => int_value::<Src, Ctx>(inp),
      Some(Kind::Float) => float_value::<Src, Ctx>(inp),
      Some(Kind::InlineString | Kind::BlockString) => string_value::<Src, Ctx>(inp),
      Some(Kind::Char) => char_value::<Src, Ctx>(inp),
      Some(Kind::LBracket) => list_value::<Src, Ctx>(inp, konst),
      Some(Kind::LBrace) => object_value::<Src, Ctx>(inp, konst),
      // A `::` roots nothing: refused as the syntactic layer's value refuses it,
      // `leading-path-separator` at the `::`, taken alone into an `Error` node, and the value
      // behind it read in its place.
      Some(Kind::PathSeparator) => {
        recover::report_leading_separator::<Src, Ctx>(inp)?;
        recover::skip_one::<Src, Ctx>(inp)?;
        match peek_kind::<Src, Ctx>(inp)? {
          Some(Kind::Identifier) => value::<Src, Ctx>(inp, konst),
          _ => Ok(()),
        }
      }
      // GraphQLx only: a root's sigil opens a rooted enum value, or in a schema position a typed
      // form's type as well.
      Some(Kind::Tilde | Kind::DotDot | Kind::Caret) => match konst {
        Constness::Schema(_) => collection_or_enum::<Src, Ctx>(inp, konst, None, None),
        Constness::Const | Constness::NonConst => enum_value::<Src, Ctx>(inp),
      },
      Some(Kind::Identifier) => match peek_as::<Src, Ctx, Keyword>(inp)? {
        Some(Keyword::True | Keyword::False) => boolean_value::<Src, Ctx>(inp),
        Some(Keyword::Null) => null_value::<Src, Ctx>(inp),
        Some(Keyword::Set) => collection_or_enum::<Src, Ctx>(
          inp,
          konst,
          Some(Opener::Collection(Collection::Set)),
          None,
        ),
        Some(Keyword::Map) => collection_or_enum::<Src, Ctx>(
          inp,
          konst,
          Some(Opener::Collection(Collection::Map)),
          None,
        ),
        // A schema position's block, before `{`; everywhere else `const` is a name.
        Some(Keyword::Const) => match konst {
          Constness::Schema(_) => {
            collection_or_enum::<Src, Ctx>(inp, konst, Some(Opener::Block), None)
          }
          Constness::Const | Constness::NonConst => enum_value::<Src, Ctx>(inp),
        },
        // Every other spelling — including the SDL keywords and the directive-location spellings
        // `ContextualKeyword` also carries — is a perfectly good first path segment, and in a
        // schema position the type a typed form may name.
        _ => match konst {
          Constness::Schema(_) => collection_or_enum::<Src, Ctx>(inp, konst, None, None),
          Constness::Const | Constness::NonConst => enum_value::<Src, Ctx>(inp),
        },
      },
      // In a schema position an operator's token or a `(` at a value's head begins an expression,
      // which only a `const { … }` block reads: the block is offered, and the run reads on.
      Some(head) if konst.is_schema() && (is_operator(head) || head == Kind::LParen) => {
        expression_run::<Src, Ctx>(inp, RunAt::Value)
      }
      _ => recover::unexpected::<Src, Ctx>(inp, konst.value_heads()),
    }
  }

  /// An expression written outside a block, at the token a schema position's reader found instead
  /// of a value or of what follows one: reported once there, against a `const { … }` block, and read
  /// on in one forward pass, into the node its caller has open, for as long as the text goes on
  /// being an expression. It takes its tokens in order, and gives none back to be read again.
  ///
  /// `at` says where the run began, and whether that token directly follows a value. The run
  /// takes an expression's tokens, an operator's, a `>`, and a `^` after a value, into one `Error`
  /// with no report of its own, and an operand where a value may stand, by [`run_operand`]: a
  /// scalar, a complete path or a block as the value it is, and any other operand as one `Error`
  /// of junk. A number whose token begins with `-` is a value wherever it stands, as in `HOUR-1`.
  /// Any other value that follows a value ends the run, a `(` among them, so in a list it is the
  /// next element, and so does a token that is neither an expression's nor an operand's.
  ///
  /// A `(` that begins the run is read as the position has it. In a map entry's key it is the
  /// run's first operand, read as an operand in brackets is, so the entry keeps its `=>`.
  /// Anywhere else it is the shared balanced skip's, as junk at those positions was taken before
  /// the block was offered, so a member list keeps the members and the `)` that skip leaves it.
  ///
  /// What the run stops in front of is the production's that reads it next, and the run takes none
  /// of it: at a member position, at the head of a member's value or after it, the next member's
  /// name, which a `:` follows, wherever no brace the run opened is open, and inside a `(` it
  /// opened where `run_group` says; a closer it did not open; in a map entry's key, the entry's
  /// `=>`, wherever no brace the run opened is open; and the end of input. `at` says what closes
  /// the list of members, which decides the name inside a `(`: in a list that closes with `)`, a
  /// group the text closes is read to its own `)`, which the list would otherwise take for its
  /// own. Telling the next member's name apart takes a second token, and that read happens only
  /// there, outside a block, in a run that has already reported, once for each name.
  ///
  /// Nothing the run reads fails in a way the parse survives: a scalar's production expects the
  /// kind just peeked, a block ends at its own `}` with every recoverable failure caught inside it,
  /// and junk is tokens. So the run catches nothing, and a failure that ends the document is
  /// returned as it comes. Nor does it begin a run inside itself, since nothing it calls can.
  fn expression_run<'inp, Src, Ctx>(inp, at: RunAt) {
    let (member, at_key) = (at.at_member(), at.at_key());
    let mut after_value = at.after_value();
    let leading_group = peek_kind::<Src, Ctx>(inp)? == Some(Kind::LParen);
    if leading_group && !at_key {
      recover::unexpected::<Src, Ctx>(inp, CONST_BLOCK_HEADS)?;
      after_value = true;
    } else {
      recover::report_unexpected::<Src, Ctx>(inp, CONST_BLOCK_HEADS)?;
      if leading_group {
        let mut left = Left::Nothing;
        run_operand::<Src, Ctx>(inp, member, at_key, &mut left)?;
        if left != Left::Nothing {
          return Ok(());
        }
        after_value = true;
      }
    }
    // Every turn takes a token or returns: the tokens' arm and the number's take the head they
    // peeked, and an operand takes at least its head.
    loop {
      match peek_kind::<Src, Ctx>(inp)? {
        Some(head)
          if is_operator(head) || head == Kind::RAngle || (after_value && head == Kind::Caret) =>
        {
          expression_tokens::<Src, Ctx>(inp)?;
          after_value = false;
        }
        // A number written with a `-` is a value wherever it stands in the run.
        Some(head) if is_number(head) && peek_signed_number::<Src, Ctx>(inp)? => {
          match head {
            Kind::Float => float_value::<Src, Ctx>(inp)?,
            _ => int_value::<Src, Ctx>(inp)?,
          }
          after_value = true;
        }
        // A value that follows a value ends the run.
        Some(_) if after_value => return Ok(()),
        // The next member's name, which a `:` follows, is the member loop's.
        Some(Kind::Identifier)
          if matches!(member, Member::InBraces | Member::InParens)
            && peek_second_kind::<Src, Ctx>(inp)? == Some(Kind::Colon) =>
        {
          return Ok(());
        }
        // At an item's end, the next item's name is the item loop's; any other name is an operand.
        Some(Kind::Identifier) if member.item().is_some() => {
          let mut start = Start::No;
          if let Some(policy) = member.item() {
            recover::item_start::<Src, Ctx>(
              inp,
              policy,
              Goes::Closer,
              true,
              &mut recover::Frontier::default(),
              &mut start,
            )?;
          }
          if matches!(start, Start::At { .. }) {
            return Ok(());
          }
          let mut left = Left::Nothing;
          run_operand::<Src, Ctx>(inp, member, at_key, &mut left)?;
          if left != Left::Nothing {
            return Ok(());
          }
          after_value = true;
        }
        Some(head) if starts_value(head) || head == Kind::LParen => {
          let mut left = Left::Nothing;
          run_operand::<Src, Ctx>(inp, member, at_key, &mut left)?;
          if left != Left::Nothing {
            return Ok(());
          }
          after_value = true;
        }
        _ => return Ok(()),
      }
    }
  }

  /// A run of an expression's tokens at the head, its first token any of them and every later one
  /// an operator's or a `>`, into one `Error` node, built as a skipped token's is and reported by no
  /// one: the run that reads them reported once, at its first token.
  fn expression_tokens<'inp, Src, Ctx>(inp) {
    let mark = inp.cst_mark();
    loop {
      inp.try_expect_or_stop(|_| true)?;
      match peek_kind::<Src, Ctx>(inp)? {
        Some(head) if is_operator(head) || head == Kind::RAngle => {}
        _ => break,
      }
    }
    inp.cst_start_at(mark, K::Error.raw());
    inp.cst_finish(K::Error.raw());
    Ok(())
  }

  /// One operand of the run, at a value's head or a `(`: read as the value it is where one read can
  /// finish it and cannot be wrong, and as junk everywhere else.
  ///
  /// - **A value:** a scalar, by its own production, which expects the kind just peeked; a
  ///   `const { … }` block, by [`block_braces`], which reads it in the block's mode to its own `}`;
  ///   and a complete path that no `<`, `{` or `(` follows, an [`EnumValue`](K::EnumValue) over its
  ///   [`Path`](K::Path), the tree [`collection_or_enum`] builds for one.
  /// - **Junk,** one `Error` from a mark minted before the head, holding tokens alone and reported
  ///   by no one, since the run reported once: a variable, its `$` and its name; a list, an object
  ///   or a parenthesis, read by [`run_group`]; a `set!` or a `map!`, its `{` read the same way
  ///   where it has one; a typed form, its type arguments and its body read the same way; and a
  ///   path that broke, which is still the operand, so the next value ends the run.
  ///
  /// At a member position the next member's name, which a `:` follows, ends the operand, its `left`
  /// [`Left::Member`]: a `$`'s name is asked here, a path's in [`run_path`], and a group's in
  /// [`run_group`], which asks it outside its braces and, inside a `(` in a list that closes with
  /// `)`, only once it has taken a closer that answers nothing. `left` names whatever ended a group
  /// before its own end, and stays [`Left::Nothing`] where the operand ends where it does.
  ///
  /// The order is [`value`]'s, so a well-formed operand has the extent `value` gives it: the three
  /// reserved spellings first, `set` and `map` before their `!`, which is the operand's and not an
  /// operator's, `const` before its `{`, and a path that `<`, `{` or `(` makes a typed form's type.
  /// The head is always taken, so the run makes progress.
  fn run_operand<'inp, Src, Ctx>(inp, member: Member, at_key: bool, left: &mut Left) {
    let Some(head) = peek_kind::<Src, Ctx>(inp)? else {
      *left = Left::End;
      return Ok(());
    };
    let keyword = match head {
      Kind::Int => return int_value::<Src, Ctx>(inp),
      Kind::Float => return float_value::<Src, Ctx>(inp),
      Kind::InlineString | Kind::BlockString => return string_value::<Src, Ctx>(inp),
      Kind::Char => return char_value::<Src, Ctx>(inp),
      Kind::Identifier => match peek_as::<Src, Ctx, Keyword>(inp)? {
        Some(Keyword::True | Keyword::False) => return boolean_value::<Src, Ctx>(inp),
        Some(Keyword::Null) => return null_value::<Src, Ctx>(inp),
        keyword => keyword,
      },
      _ => None,
    };
    // Before the head, whose leading trivia the peek crossed: the outer mark becomes the operand's
    // `Error`, its block or its `EnumValue`, and the inner one the `Path` inside an `EnumValue`. A
    // mark that is not spent is nothing.
    let outer = inp.cst_mark();
    let inner = inp.cst_mark();
    'junk: {
      let mut first_taken = false;
      match (head, keyword) {
        (Kind::Dollar, _) => {
          expect::<Src, Ctx>(inp, Kind::Dollar)?;
          if peek_kind::<Src, Ctx>(inp)? == Some(Kind::Identifier) {
            if matches!(member, Member::InBraces | Member::InParens)
              && peek_second_kind::<Src, Ctx>(inp)? == Some(Kind::Colon)
            {
              *left = Left::Member;
            } else {
              expect::<Src, Ctx>(inp, Kind::Identifier)?;
            }
          }
          break 'junk;
        }
        (Kind::LParen | Kind::LBracket | Kind::LBrace, _) => {
          run_group::<Src, Ctx>(inp, member, at_key, false, left)?;
          break 'junk;
        }
        // The block's mark is the one before `const`, as `collection_or_enum` spends it, and the
        // `{` was only peeked, so nothing behind it is lexed before the block switches the mode.
        (Kind::Identifier, Some(Keyword::Const)) => {
          expect::<Src, Ctx>(inp, Kind::Identifier)?;
          if peek_kind::<Src, Ctx>(inp)? == Some(Kind::LBrace) {
            return block_braces::<Src, Ctx>(inp, outer, true);
          }
          first_taken = true;
        }
        (Kind::Identifier, Some(Keyword::Set | Keyword::Map)) => {
          expect::<Src, Ctx>(inp, Kind::Identifier)?;
          if peek_kind::<Src, Ctx>(inp)? == Some(Kind::Bang) {
            expect::<Src, Ctx>(inp, Kind::Bang)?;
            if peek_kind::<Src, Ctx>(inp)? == Some(Kind::LBrace) {
              run_group::<Src, Ctx>(inp, member, at_key, false, left)?;
            }
            break 'junk;
          }
          first_taken = true;
        }
        (Kind::Identifier | Kind::Tilde | Kind::DotDot | Kind::Caret, _) => {}
        // No caller hands it another head. One would be taken alone, so the head is always taken.
        _ => {
          inp.try_expect_or_stop(|_| true)?;
          break 'junk;
        }
      }
      let mut complete = false;
      run_path::<Src, Ctx>(inp, member, first_taken, &mut complete, left)?;
      if !complete {
        break 'junk;
      }
      match peek_kind::<Src, Ctx>(inp)? {
        Some(Kind::LAngle) => {
          run_group::<Src, Ctx>(inp, member, at_key, true, left)?;
          if *left == Left::Nothing
            && matches!(peek_kind::<Src, Ctx>(inp)?, Some(Kind::LBrace | Kind::LParen))
          {
            run_group::<Src, Ctx>(inp, member, at_key, false, left)?;
          }
        }
        Some(Kind::LBrace | Kind::LParen) => {
          run_group::<Src, Ctx>(inp, member, at_key, false, left)?;
        }
        // The path's own probe for `::` crossed the trivia after it, so that trivia is the path's,
        // as it is wherever a path ends.
        _ => {
          node_at(
            inner,
            K::Path.raw(),
            |_: &mut GraphqlxLosslessInput<'inp, '_, Src, Ctx>| -> Result<(), GraphqlxLosslessError<'inp, Src, Ctx>> { Ok(()) },
          )
          .parse_input(inp)?;
          return node_at(
            outer,
            K::EnumValue.raw(),
            |_: &mut GraphqlxLosslessInput<'inp, '_, Src, Ctx>| -> Result<(), GraphqlxLosslessError<'inp, Src, Ctx>> { Ok(()) },
          )
          .parse_input(inp);
        }
      }
    }
    inp.cst_start_at(outer, K::Error.raw());
    inp.cst_finish(K::Error.raw());
    Ok(())
  }

  /// A path read forward, as [`path_root`], a name and [`path_tail`] read one, with a peek where
  /// they `expect`: it ends complete, or broken where one of them would raise, and it never takes
  /// the next member's name.
  ///
  /// With `first_taken` the first name, a `set`, `map` or `const` that opened nothing, is taken
  /// already, and only the tail is read. Otherwise the root comes first, `~ ::`, `^ ::`, or `.. ::`
  /// once for each level, and then the first name. A relative path's first name was asked about
  /// before the operand was read. A rooted path's, and each name of the tail, is asked about here
  /// with `member`, and one that a `:` follows is never taken: the path breaks in front of it and
  /// `left` is [`Left::Member`]. A path that breaks anywhere else leaves [`Left::Nothing`], as a
  /// complete one does, and `complete` tells the two apart.
  ///
  /// Each probe for a `::` crosses the trivia in front of the next token, so the trivia after a
  /// complete path is read here, inside it.
  fn run_path<'inp, Src, Ctx>(
    inp,
    member: Member,
    first_taken: bool,
    complete: &mut bool,
    left: &mut Left,
  ) {
    if !first_taken {
      let mut rooted = false;
      if eat_if::<Src, Ctx>(inp, Kind::Tilde)? || eat_if::<Src, Ctx>(inp, Kind::Caret)? {
        rooted = true;
        if !eat_if::<Src, Ctx>(inp, Kind::PathSeparator)? {
          return Ok(());
        }
      } else {
        while eat_if::<Src, Ctx>(inp, Kind::DotDot)? {
          rooted = true;
          if !eat_if::<Src, Ctx>(inp, Kind::PathSeparator)? {
            return Ok(());
          }
        }
      }
      if peek_kind::<Src, Ctx>(inp)? != Some(Kind::Identifier) {
        return Ok(());
      }
      if rooted
        && matches!(member, Member::InBraces | Member::InParens)
        && peek_second_kind::<Src, Ctx>(inp)? == Some(Kind::Colon)
      {
        *left = Left::Member;
        return Ok(());
      }
      expect::<Src, Ctx>(inp, Kind::Identifier)?;
    }
    while eat_if::<Src, Ctx>(inp, Kind::PathSeparator)? {
      if peek_kind::<Src, Ctx>(inp)? != Some(Kind::Identifier) {
        return Ok(());
      }
      if matches!(member, Member::InBraces | Member::InParens)
        && peek_second_kind::<Src, Ctx>(inp)? == Some(Kind::Colon)
      {
        *left = Left::Member;
        return Ok(());
      }
      expect::<Src, Ctx>(inp, Kind::Identifier)?;
    }
    *complete = true;
    Ok(())
  }

  /// What the opener at the head opens, read by the kinds of its brackets alone, into the
  /// operand's `Error`: a `(`, a `[` or a `{`, or with `angle` the `<` of type arguments behind a
  /// path's last name. It ends once all it opened is closed, its `left` [`Left::Nothing`], or in
  /// front of what `left` names.
  ///
  /// - **A brace is as written.** A `{` is closed by the `}` that balances it, whatever stands
  ///   between: a name and its `:`, a `=>`, a closer of another kind, each of which is the brace's
  ///   junk. A `}` closes what was opened inside its brace with it, and a `}` while none of its
  ///   braces is open is a closer it did not open.
  /// - **A `(` and a `[` are closed by their own closer:** the nearest open one of its kind,
  ///   through any brace opened after it, and with it everything opened after it. Where none of its
  ///   kind is open such a closer is its brace's junk inside a brace, and outside every brace a
  ///   closer the group did not open.
  /// - **A `<` opens type arguments only behind a name,** and a `>` closes them only where they are
  ///   the innermost thing open. Every other `>`, `<` and operator's token is taken and moves
  ///   nothing.
  /// - **Outside every brace,** with `at_key` a `=>` is the map entry's, and the group ends in
  ///   front of it. At a member position the next member's name, which a `:` follows, is the
  ///   member loop's, and the group ends in front of it too, with one exception, which `member`
  ///   decides. Where the list of members closes with `)`, a name inside a `(` of the group is the
  ///   group's until the group has taken a closer that answers nothing: a `>` that closes no `<`,
  ///   or a `)` or a `]` that is its brace's junk. So a group that is well formed so far is read to
  ///   its own `)`, which the list would otherwise take for its own, ending one `)` early. A closer
  ///   astray is evidence against the group, and once one is taken the name ends the group as
  ///   anywhere else. Where the list closes with `}`, a `)` the group leaves behind is a stray to
  ///   it, and the name ends the group inside a `(` too.
  ///
  /// What it has open is counted by kind beside its stack, [`OpenBrackets`], so no closer searches
  /// the stack and the read is linear in what it takes. It is a loop and not a recursion, so it
  /// takes no level of nesting, and every turn takes a token or returns.
  fn run_group<'inp, Src, Ctx>(
    inp,
    member: Member,
    at_key: bool,
    angle: bool,
    left: &mut Left,
  ) {
    let mut stack = OpenBrackets::default();
    // The `{` this group has taken and not closed, counted by its own tokens.
    let mut braces = 0_usize;
    // Whether the token taken last is a name, behind which a `<` opens type arguments.
    let mut behind_name = angle;
    // Whether the group has taken a closer that answers nothing: a `>` that closes no `<`, or a `)`
    // or a `]` that is its brace's junk. Set by a token the group takes, and never cleared.
    let mut astray = false;
    loop {
      let Some(head) = peek_kind::<Src, Ctx>(inp)? else {
        *left = Left::End;
        return Ok(());
      };
      // Whether the next member's name may end the group here, asked before the probe so that a
      // name that cannot is not probed: outside its braces, at a member position, and inside a
      // `(` only where the list closes with `}` or the group has taken a closer astray.
      let a_name_ends_it = braces == 0
        && match member {
          Member::No => false,
          Member::InBraces | Member::Item(_) => true,
          Member::InParens => astray || !stack.answers(Kind::RParen),
        };
      let stop = match head {
        Kind::RBrace if braces == 0 => Some(Left::Closer),
        Kind::RParen | Kind::RBracket if braces == 0 && !stack.answers(head) => Some(Left::Closer),
        Kind::FatArrow if at_key && braces == 0 => Some(Left::Arrow),
        // At an item's end the next item's name ends the group, where an item starts with it.
        Kind::Identifier if a_name_ends_it && member.item().is_some() => {
          let mut start = Start::No;
          if let Some(policy) = member.item() {
            recover::item_start::<Src, Ctx>(
              inp,
              policy,
              Goes::Closer,
              true,
              &mut recover::Frontier::default(),
              &mut start,
            )?;
          }
          matches!(start, Start::At { .. }).then_some(Left::Member)
        }
        Kind::Identifier
          if a_name_ends_it && peek_second_kind::<Src, Ctx>(inp)? == Some(Kind::Colon) =>
        {
          Some(Left::Member)
        }
        _ => None,
      };
      if let Some(stop) = stop {
        *left = stop;
        return Ok(());
      }
      // The head was peeked, so it is taken; a take that finds nothing is the end of input, and
      // nothing is counted for it.
      if inp.try_expect_or_stop(|_| true)?.is_none() {
        *left = Left::End;
        return Ok(());
      }
      match head {
        Kind::LBrace => braces += 1,
        Kind::RBrace => {
          braces -= 1;
          stack.close_inside(braces);
        }
        Kind::LParen | Kind::LBracket => stack.open(head, braces),
        Kind::LAngle if behind_name => stack.open(head, braces),
        // One that closes nothing came this far only inside a brace of the group: that brace's
        // junk, and a closer astray.
        Kind::RParen | Kind::RBracket => astray |= !stack.close(head),
        Kind::RAngle => astray |= !stack.close_angle(),
        _ => {}
      }
      behind_name = head == Kind::Identifier;
      if braces == 0 && stack.is_empty() {
        *left = Left::Nothing;
        return Ok(());
      }
    }
  }
}

lossless_drivers! {
  dialect = graphqlx::lossless;

  /// Drivers that run one value production over a `&str` and hand back the tree it built, for
  /// `tests/lossless_x_value.rs`.
  mod test_support;

  /// `super::value` over `src`, in an ordinary (non-const) position.
  fn parse_value => value [Constness::NonConst];

  /// `super::value` over `src`, in an executable document's **const** position — the flavour a
  /// variable's default and its directives reach.
  fn parse_const_value => value [Constness::Const];

  /// `super::value` over `src`, in a **schema** position — the flavour a member's default and every
  /// SDL directive argument reach.
  fn parse_schema_value => value [Constness::SCHEMA];

  /// `super::default_value` over `src`, in a const position — the one value production `value`
  /// cannot reach — as a variable's default, whose list of definitions closes with `)`.
  fn parse_default_value => default_value [
    Constness::Const,
    crate::graphqlx::lossless::value::Member::InParens,
  ];

  /// `super::map_entry` over `src`, on its own: the production a malformed `map` body would
  /// otherwise only be observable through.
  fn parse_map_entry => map_entry [Constness::NonConst];
}
