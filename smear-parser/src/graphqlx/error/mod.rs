//! GraphQLx parser errors and the `From` glue that makes them the error of a
//! [`GraphqlxContext`](crate::graphqlx::syntactic::GraphqlxContext).
//!
//! The GraphQLx parser owns its error family so it remains usable with the
//! `graphqlx` feature alone; it deliberately does not depend on the separately
//! feature-gated GraphQL dialect module.

use derive_more::{AsMut, AsRef, Deref, DerefMut, From, Into, IsVariant, TryUnwrap, Unwrap};
use smear_lexer::{
  SyntaxErrorKind,
  graphqlx::{
    error::{LexerErrorData, LexerErrors},
    syntactic::{SyntacticToken, SyntacticTokenKind},
  },
  tk::{
    Halt,
    problem::{Edge, MissingSeparator, Position, UnexpectedSeparator},
  },
};
use tokora::{
  Lexer, SimpleSpan as Span,
  diagnostic::{Code, Diagnose, Label, Location, PathSegment, Severity},
  emitter::FromUnclosed,
  error::{
    FullContainer, MaybeTerminal, MissingSyntax, MissingToken, NonAssociativeChain, PrattStackFull,
    SeparatedError, TooFew, TooMany, Unclosed as TokoraUnclosed, UnexpectedEoLhs, UnexpectedEoRhs,
    UnexpectedEot, UnexpectedToken as TokUnexpectedToken,
  },
  utils::Expected,
};

/// Typed expectations reported by GraphQLx productions.
#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
#[non_exhaustive]
pub enum Expectation {
  /// An inline string literal.
  InlineString,
  /// A block string literal.
  BlockString,
  /// A dollar sign (`$`).
  Dollar,
  /// An opening parenthesis (`(`).
  LParen,
  /// A closing parenthesis (`)`).
  RParen,
  /// A spread (`...`).
  Spread,
  /// A colon (`:`).
  Colon,
  /// An equals sign (`=`).
  Equal,
  /// An at sign (`@`).
  At,
  /// An opening angle bracket (`<`).
  LAngle,
  /// A closing angle bracket (`>`).
  RAngle,
  /// An opening bracket (`[`).
  LBracket,
  /// A closing bracket (`]`).
  RBracket,
  /// An opening brace (`{`).
  LBrace,
  /// A closing brace (`}`).
  RBrace,
  /// An asterisk (`*`).
  Asterisk,
  /// A plus sign (`+`).
  Plus,
  /// A minus sign (`-`).
  Minus,
  /// A path separator (`::`).
  PathSeparator,
  /// A tilde (`~`), the package root's sigil.
  Tilde,
  /// A double dot (`..`), the parent-module root's sigil.
  DotDot,
  /// A caret (`^`), the dependency root's sigil.
  Caret,
  /// A fat arrow (`=>`).
  FatArrow,
  /// A pipe (`|`).
  Pipe,
  /// An exclamation mark (`!`).
  Bang,
  /// An ampersand (`&`).
  Ampersand,
  /// A name.
  Name,
  /// A namespaced path.
  Path,
  /// An integer literal.
  IntValue,
  /// A floating-point literal.
  FloatValue,
  /// A string literal.
  StringValue,
  /// A boolean literal.
  BooleanValue,
  /// The `null` literal.
  NullValue,
  /// An enum path value.
  EnumValue,
  /// A variable reference (`$name`).
  VariableValue,
  /// A GraphQLx type reference.
  Type,
  /// A GraphQLx input value.
  InputValue,
  /// A constant GraphQLx input value.
  ConstInputValue,
  /// A use tree: a root, a name or an inline string.
  UseTree,
  /// What a use tree's `::` continues into: a name, the glob `*`, or a group's `{`.
  NameGlobOrGroup,
  /// The contextual `use` keyword.
  Use,
  /// The contextual `mod` keyword.
  Mod,
  /// The contextual `as` keyword.
  As,
  /// An operation type or the `fragment` keyword.
  ///
  /// The position after a leading description on an executable definition. Only
  /// the keyworded alternatives carry a `Description?` — `OperationDefinition :
  /// Description? OperationType …` and `FragmentDefinition : Description?
  /// fragment …` — so the shorthand `OperationDefinition : SelectionSet` cannot
  /// follow one.
  OperationTypeOrFragment,
  /// A fragment name — a `Name` that is not `on`.
  ///
  /// The vanilla dialect's own [`Expectation`] has carried this since its `fragment_name`
  /// production did; this dialect's exclusion arrived later, on al8n/smear#58, because the
  /// projection's rule set is derived from the grammar and the grammar did not have the rule.
  ///
  /// [`Expectation`]: crate::graphql::error::Expectation
  FragmentName,
  /// A keyword with the given spelling, such as `extend` or `set`.
  Keyword(&'static str),
  /// A production, named by a noun phrase that reads after "expected" — "a type definition",
  /// "a directive location".
  ///
  /// GraphQL's twin carries why this is not a [`Keyword`](Self::Keyword).
  Production(&'static str),
  /// Nothing more specific is known than that the token found is not one the grammar takes here.
  ///
  /// What a conversion lands on when tokora names no expected kind, or several, and what a genuine
  /// end of input names. It renders as nothing, so a message drops its "expected …" clause rather
  /// than naming a guess.
  Unspecified,
  /// An operator or a `,`: what may follow an operand inside a `const { … }` block, where a `,`,
  /// a closer, a `=>` or the end of input ends the expression and an operator continues it.
  ///
  /// Raised at a token that does neither, a second operand written beside the first among them, so
  /// the message names what is missing between the two.
  OperatorOrSeparator,
  /// A `const { … }` block around the expression: what a schema position offers where its value
  /// would be an expression, which only a block reads.
  ///
  /// Raised at the expression's first token: an operator's, or a `(`, at a value's head; and after
  /// a value where no second value may follow, an operator's, a `>`, a `^` or a number written with
  /// its `-`.
  ConstBlock,
  /// A `const { … }` block around a typed object at an item's end: what a constant's value and a
  /// definition's default offer where a `{` follows the path at their top, which no typed object may
  /// stand at.
  ///
  /// Raised at the `{`: behind type arguments wherever the item stands, and behind a bare path where
  /// no query may begin after the item, at a type-system document's root and in a module's body.
  BlockAtItemEnd,
  /// The next item, since the default of an object or an input object is derived from its fields:
  /// what follows an object's or an input object's body in place of a default.
  ///
  /// Raised at the `=`.
  DerivedDefault,
  /// A `:`, since a constant takes no type parameter: what follows a constant's name.
  ///
  /// Raised at a `<` behind the name.
  ConstantColon,
}

/// What a message says was expected, as the object of "expected …": punctuation and keywords in
/// backticks, and every other class as a noun phrase. GraphQL's twin carries the rule;
/// [`Unspecified`](Expectation::Unspecified) renders as nothing.
impl core::fmt::Display for Expectation {
  fn fmt(&self, f: &mut core::fmt::Formatter<'_>) -> core::fmt::Result {
    match self {
      Self::InlineString => f.write_str("a string"),
      Self::BlockString => f.write_str("a block string"),
      Self::Dollar => f.write_str("`$`"),
      Self::LParen => f.write_str("`(`"),
      Self::RParen => f.write_str("`)`"),
      Self::Spread => f.write_str("`...`"),
      Self::Colon => f.write_str("`:`"),
      Self::Equal => f.write_str("`=`"),
      Self::At => f.write_str("`@`"),
      Self::LAngle => f.write_str("`<`"),
      Self::RAngle => f.write_str("`>`"),
      Self::LBracket => f.write_str("`[`"),
      Self::RBracket => f.write_str("`]`"),
      Self::LBrace => f.write_str("`{`"),
      Self::RBrace => f.write_str("`}`"),
      Self::Asterisk => f.write_str("`*`"),
      Self::Plus => f.write_str("`+`"),
      Self::Minus => f.write_str("`-`"),
      Self::PathSeparator => f.write_str("`::`"),
      Self::Tilde => f.write_str("`~`"),
      Self::DotDot => f.write_str("`..`"),
      Self::Caret => f.write_str("`^`"),
      Self::FatArrow => f.write_str("`=>`"),
      Self::Pipe => f.write_str("`|`"),
      Self::Bang => f.write_str("`!`"),
      Self::Ampersand => f.write_str("`&`"),
      Self::Name => f.write_str("a name"),
      Self::Path => f.write_str("a path"),
      Self::IntValue => f.write_str("an integer"),
      Self::FloatValue => f.write_str("a float"),
      Self::StringValue => f.write_str("a string"),
      Self::BooleanValue => f.write_str("a boolean"),
      Self::NullValue => f.write_str("`null`"),
      Self::EnumValue => f.write_str("an enum value"),
      Self::VariableValue => f.write_str("a variable"),
      Self::Type => f.write_str("a type"),
      Self::InputValue => f.write_str("a value"),
      Self::ConstInputValue => f.write_str("a constant value"),
      Self::UseTree => f.write_str("a use tree"),
      Self::NameGlobOrGroup => f.write_str("a name, `*` or `{`"),
      Self::Use => f.write_str("`use`"),
      Self::Mod => f.write_str("`mod`"),
      Self::As => f.write_str("`as`"),
      Self::OperationTypeOrFragment => f.write_str("an operation type or `fragment`"),
      Self::FragmentName => f.write_str("a fragment name"),
      Self::Keyword(keyword) => write!(f, "`{keyword}`"),
      Self::Production(production) => f.write_str(production),
      Self::Unspecified => Ok(()),
      Self::OperatorOrSeparator => f.write_str("an operator or `,`"),
      Self::ConstBlock => f.write_str("a `const { … }` block around the expression"),
      Self::BlockAtItemEnd => {
        f.write_str("a `const { … }` block around a typed object at an item's end")
      }
      Self::DerivedDefault => f.write_str(
        "the next item, since the default of an object or an input object is derived from its \
         fields",
      ),
      Self::ConstantColon => f.write_str("`:`, since a constant takes no type parameter"),
    }
  }
}

/// An unexpected token with the found token kind and typed expectation.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct UnexpectedToken<T, TK> {
  found: Option<T>,
  expected: TK,
}

impl<T, TK> UnexpectedToken<T, TK> {
  /// Creates an unexpected token error without a found token.
  #[inline]
  pub const fn new(expected: TK) -> Self {
    Self::maybe_found(None, expected)
  }

  /// Creates an unexpected token error from an optional found token.
  #[inline]
  pub const fn maybe_found(found: Option<T>, expected: TK) -> Self {
    Self { found, expected }
  }

  /// Creates an unexpected token error with a found token.
  #[inline]
  pub const fn with_found(found: T, expected: TK) -> Self {
    Self::maybe_found(Some(found), expected)
  }

  /// Returns the found token, if any.
  #[inline]
  pub const fn found(&self) -> Option<&T> {
    self.found.as_ref()
  }

  /// Returns the typed expectation.
  #[inline]
  pub const fn expected(&self) -> &TK {
    &self.expected
  }
}

/// The delimiter kind left unclosed by a GraphQLx production.
#[derive(Debug, Copy, Clone, PartialEq, Eq, Hash, IsVariant)]
#[non_exhaustive]
pub enum Unclosed {
  /// Parentheses, missing `)`.
  Parentheses,
  /// A list, missing `]`.
  List,
  /// A brace-delimited object, set, map, or `use` group, missing `}`.
  Object,
  /// An angle-delimited type-argument list, missing `>`.
  Angle,
}

/// The data carried by a GraphQLx parser error.
///
/// `#[non_exhaustive]` under the rule `7b9b293` wrote down and `387dc34` applied to the sibling
/// `graphql::error::ErrorData`: the attribute belongs on vocabulary this crate owns, not on
/// vocabulary a specification enumerates. This list is ours — [`Other`](Self::Other) exists
/// because it is open, [`Source`](Self::Source) exists only to retain `S` and could not appear in
/// a spec-transcribed enum at all, and the `From` impls below already funnel diagnostics into
/// `Other` wherever no dedicated variant fits.
#[derive(Debug, Clone, From, IsVariant, TryUnwrap, Unwrap)]
#[unwrap(ref, ref_mut)]
#[try_unwrap(ref, ref_mut)]
#[non_exhaustive]
pub enum ErrorData<S, T, Char = char, Exp = Expectation, StateError = ()> {
  /// One or more lexer errors.
  Lexer(LexerErrors<Char, StateError>),
  /// A lexer refusal on the syntactic path, by its kind alone.
  ///
  /// GraphQL's twin carries the reasoning: the syntactic container cannot hold the generic batch,
  /// so its `From<LexerErrors>` keeps the first error's span and [`SyntaxErrorKind`] instead of
  /// one shared "lexer error" note. Never terminal: a `State` refusal routes to
  /// [`TerminalEndOfInput`](Self::TerminalEndOfInput) instead.
  #[from(skip)]
  Lexical(SyntaxErrorKind),
  /// A delimiter was not closed.
  Unclosed(Unclosed),
  /// A token did not satisfy its typed expectation.
  UnexpectedToken(UnexpectedToken<T, Exp>),
  /// An end of input that stands in for a **terminal scanner stop** — smear issue #177.
  ///
  /// GraphQL's twin carries the reasoning and the shape: a resource-limit trip, or the poison
  /// boundary it latches, surfaces at a committed leaf as the end-of-input error that leaf would
  /// have raised anyway, and tokora's
  /// [`is_terminal`](tokora::error::UnexpectedEnd::is_terminal) mark is the only thing separating
  /// the two. The dialect difference is which spelling this sits beside: GraphQLx has no
  /// `EndOfInput` variant, deliberately (see [`Error::unexpected_end_of_input`]), so a *genuine*
  /// end of input arrives here as an [`UnexpectedToken`](Self::UnexpectedToken) with no found
  /// token.
  ///
  /// **That deliberate absence is not an argument against this variant, and its own note says
  /// why.** What it refuses is a second spelling of *one* event across two layers of one dialect —
  /// a difference no consumer could act on and every consumer would have to handle. A scanner stop
  /// is a different event: it answers the opposite question about whether the parse may continue,
  /// both layers reach it through the same conversion, and its reader is the parser itself rather
  /// than a consumer. One spelling per event is what that note asks for, and this is the second
  /// event.
  #[from(skip)]
  #[unwrap(ignore)]
  #[try_unwrap(ignore)]
  TerminalEndOfInput,
  /// The parse tried to descend one level past the nesting budget.
  ///
  /// A variant rather than an [`Other`](Self::Other) message for the reason GraphQL's twin
  /// records: smear issue #169's repair makes the **parser itself** ask whether an error is this
  /// one, at every document root that catches, and a string discriminator is one edit away from
  /// answering `false` forever with nothing failing. This enum's [`MaybeTerminal`] arm is the
  /// reader, and it answers off the variant — beside tokora's resource-trip counter, which the
  /// substrate's crate-private `root_turn` reads and no error value can discard (smear issue
  /// #178).
  #[from(skip)]
  #[unwrap(ignore)]
  #[try_unwrap(ignore)]
  NestingLimitExceeded,
  /// The input's durable token budget refused an item, so the parse stopped reading.
  ///
  /// GraphQL's twin carries the reasoning. In short: tokora refuses the item **silently** — the
  /// refusal has no diagnostic channel at all — so without this variant a document that ran out
  /// of `LosslessLimits::max_tokens` comes back indistinguishable from one that parsed.
  #[from(skip)]
  #[unwrap(ignore)]
  #[try_unwrap(ignore)]
  TokenBudgetExhausted,
  /// A path that starts with `::`, where only a root or a name may: `::` joins two segments and
  /// roots none.
  ///
  /// A variant rather than an [`UnexpectedToken`](Self::UnexpectedToken) because the help is the
  /// point of it: the dependency root used to be spelled with a bare leading `::` and is `^::`, and
  /// [`SyntaxErrorKind::LeadingPathSeparator`]'s help says so. The span is the `::`'s.
  #[from(skip)]
  #[unwrap(ignore)]
  #[try_unwrap(ignore)]
  LeadingPathSeparator,
  /// A dialect-specific message not represented by a dedicated variant.
  Other(std::borrow::Cow<'static, str>),
  /// Retains the source type in this generic family even when the current
  /// vertical slice does not need a source-carrying diagnostic.
  #[from(skip)]
  Source(core::marker::PhantomData<S>),
}

/// Which of these errors **end the parse** rather than being something to recover from.
///
/// GraphQL's twin carries the reasoning and the rule each arm came from. This dialect's variant
/// set is narrower and every arm is the same ruling:
/// [`NestingLimitExceeded`](Self::NestingLimitExceeded),
/// [`TokenBudgetExhausted`](Self::TokenBudgetExhausted) and
/// [`TerminalEndOfInput`](Self::TerminalEndOfInput) are always terminal, and
/// [`Lexer`](Self::Lexer) is terminal when it holds a `State` refusal — the arm tokora's rule warns
/// catches people, and the one a scanner trip lands on unmarked when the emitter rejects its
/// diagnostic. That arm answers only for the keying that can hold the batch; the syntactic
/// container pins `StateError = ()`, so its `From<LexerErrors>` reads the same `State` variant and
/// routes to [`TerminalEndOfInput`](Self::TerminalEndOfInput) instead.
///
/// GraphQLx has **no `EndOfInput` variant**, deliberately (see
/// [`Error::unexpected_end_of_input`]): a genuine end of input arrives as `UnexpectedToken` with
/// no found token, which is affirmatively a grammar rejection. The conversions route a stop, which
/// tokora tells apart from it, to the variant of its own.
impl<S, T, Char, Exp, StateError> MaybeTerminal for ErrorData<S, T, Char, Exp, StateError> {
  fn is_terminal(&self) -> bool {
    // Wildcard-free ON PURPOSE: a variant added without an arm is an `E0004` here.
    match self {
      Self::Lexer(errors) => errors
        .iter()
        .any(|e| matches!(e.data(), LexerErrorData::State(_))),
      Self::NestingLimitExceeded => true,
      // A budget the input has already refused against is never cleared by more input: the tally
      // is monotone, no `Checkpoint` carries it and no public mutator lowers it.
      Self::TokenBudgetExhausted => true,
      // Neither is a scanner stop, and this arm is what stops the conversion's routing from being
      // discarded one layer later.
      Self::TerminalEndOfInput => true,
      Self::Unclosed(_)
      | Self::UnexpectedToken(_)
      | Self::LeadingPathSeparator
      | Self::Lexical(_)
      | Self::Other(_)
      | Self::Source(_) => false,
    }
  }
}

/// Delegated to the payload: the span says where, not whether.
impl<S, T, Char, Exp, StateError> MaybeTerminal for Error<S, T, Char, Exp, StateError> {
  fn is_terminal(&self) -> bool {
    self.data.is_terminal()
  }
}

/// `any`, because a container ends the parse if anything in it does.
impl<S, T, Char, Exp, StateError> MaybeTerminal for Errors<S, T, Char, Exp, StateError> {
  fn is_terminal(&self) -> bool {
    self.0.iter().any(MaybeTerminal::is_terminal)
  }
}

/// A single GraphQLx parser error.
#[derive(Debug, Clone)]
pub struct Error<S, T, Char = char, Exp = Expectation, StateError = ()> {
  span: Span,
  data: ErrorData<S, T, Char, Exp, StateError>,
}

impl<S, T, Char, Exp, StateError> Error<S, T, Char, Exp, StateError> {
  /// Creates an error from its span and data.
  #[inline]
  pub const fn new(span: Span, data: ErrorData<S, T, Char, Exp, StateError>) -> Self {
    Self { span, data }
  }

  /// Creates an unexpected-token error with an optional found token.
  #[inline]
  pub const fn maybe_unexpected_token(found: Option<T>, expected: Exp, span: Span) -> Self {
    Self::new(
      span,
      ErrorData::UnexpectedToken(UnexpectedToken::maybe_found(found, expected)),
    )
  }

  /// Creates an unexpected-token error with a found token.
  #[inline]
  pub const fn unexpected_token(found: T, expected: Exp, span: Span) -> Self {
    Self::maybe_unexpected_token(Some(found), expected, span)
  }

  /// Creates a parser-frame nesting refusal.
  ///
  /// `span` is empty and sits at the parse's committed end: a refused frame has consumed nothing
  /// of its own, so there is no lexeme to point at. This is the producer
  /// [`ErrorData::NestingLimitExceeded`] is reached through, generic over every parameter of this
  /// family — unlike `lossless_error_impls!`'s
  /// [`FromNestingLimit`](crate::lossless::depth::FromNestingLimit) impl, which is pinned to the
  /// lossless keying.
  #[inline]
  pub const fn nesting_limit_exceeded(span: Span) -> Self {
    Self::new(span, ErrorData::NestingLimitExceeded)
  }

  /// Creates a durable token-budget refusal.
  ///
  /// `span` is empty and sits at the parse's committed end: tokora drops the refused item where
  /// it stands and publishes no span for it, so there is no lexeme to point at. This is the
  /// producer [`ErrorData::TokenBudgetExhausted`] is reached through, generic over every
  /// parameter of this family — unlike `lossless_error_impls!`'s
  /// [`FromTokenBudget`](crate::lossless::depth::FromTokenBudget) impl, which is pinned to the
  /// lossless keying.
  #[inline]
  pub const fn token_budget_exhausted(span: Span) -> Self {
    Self::new(span, ErrorData::TokenBudgetExhausted)
  }

  /// Creates the end-of-input error that stands in for a **terminal scanner stop** — smear issue
  /// #177.
  ///
  /// The producer [`ErrorData::TerminalEndOfInput`] is reached through: the two
  /// `From<UnexpectedEot>` conversions — this dialect's syntactic one and the one
  /// `lossless_error_impls!` generates — and the variant census, which may not name a variant
  /// directly. Generic over every parameter of this family, unlike
  /// [`unexpected_end_of_input`](Self::unexpected_end_of_input), which names an [`Expectation`]
  /// and therefore cannot be.
  ///
  /// `span` is empty and sits where the ordinary end of input would have been reported: tokora
  /// builds the marked value at the same offset as the plain one, because the stop *is* the leaf's
  /// end of input as far as position goes — what differs is whether more input could ever change
  /// the answer.
  #[inline]
  pub const fn terminal_end_of_input(span: Span) -> Self {
    Self::new(span, ErrorData::TerminalEndOfInput)
  }

  /// Creates the refusal of a path that starts with `::`, at the `::`'s span.
  #[inline]
  pub const fn leading_path_separator(span: Span) -> Self {
    Self::new(span, ErrorData::LeadingPathSeparator)
  }

  /// Creates an unclosed-list error.
  #[inline]
  pub const fn unclosed_list(span: Span) -> Self {
    Self::new(span, ErrorData::Unclosed(Unclosed::List))
  }

  /// Creates an unclosed-parentheses error.
  #[inline]
  pub const fn unclosed_parentheses(span: Span) -> Self {
    Self::new(span, ErrorData::Unclosed(Unclosed::Parentheses))
  }

  /// Creates an unclosed-brace error.
  #[inline]
  pub const fn unclosed_object(span: Span) -> Self {
    Self::new(span, ErrorData::Unclosed(Unclosed::Object))
  }

  /// Creates an unclosed-angle error.
  #[inline]
  pub const fn unclosed_angle(span: Span) -> Self {
    Self::new(span, ErrorData::Unclosed(Unclosed::Angle))
  }

  /// Returns the error span.
  #[inline]
  pub const fn span(&self) -> Span {
    self.span
  }

  /// Returns the error data.
  #[inline]
  pub const fn data(&self) -> &ErrorData<S, T, Char, Exp, StateError> {
    &self.data
  }

  /// Consumes this error and returns its data.
  #[inline]
  pub fn into_data(self) -> ErrorData<S, T, Char, Exp, StateError> {
    self.data
  }

  /// Returns the syntax-error kind this error reports as, which is its data's.
  #[inline]
  pub fn kind(&self) -> SyntaxErrorKind {
    self.data.kind()
  }
}

impl<S, T, Char, Exp, StateError> ErrorData<S, T, Char, Exp, StateError> {
  /// Returns the syntax-error kind this error reports as.
  ///
  /// The one dispatch every [`Diagnose`] accessor on [`Error`] delegates to. A genuine end of
  /// input is an [`UnexpectedToken`](Self::UnexpectedToken) with no found token in this dialect,
  /// and it reports [`UnexpectedEndOfInput`](SyntaxErrorKind::UnexpectedEndOfInput); the end of
  /// input that stands in for a scanner stop reports
  /// [`ResourceLimit`](SyntaxErrorKind::ResourceLimit).
  pub fn kind(&self) -> SyntaxErrorKind {
    match self {
      Self::Lexer(errors) => errors
        .iter()
        .next()
        .map_or(SyntaxErrorKind::InvalidSyntax, |error| error.kind()),
      Self::Lexical(kind) => *kind,
      Self::Unclosed(_) => SyntaxErrorKind::UnclosedDelimiter,
      Self::UnexpectedToken(token) => {
        if token.found().is_some() {
          SyntaxErrorKind::UnexpectedToken
        } else {
          SyntaxErrorKind::UnexpectedEndOfInput
        }
      }
      Self::LeadingPathSeparator => SyntaxErrorKind::LeadingPathSeparator,
      Self::TerminalEndOfInput => SyntaxErrorKind::ResourceLimit,
      Self::NestingLimitExceeded => SyntaxErrorKind::NestingLimit,
      Self::TokenBudgetExhausted => SyntaxErrorKind::TokenBudget,
      Self::Other(_) | Self::Source(_) => SyntaxErrorKind::InvalidSyntax,
    }
  }
}

/// The one document a parse reads, as a [`Location`] numbers it.
const SOURCE: u32 = 0;

/// Writes `, expected {expected}` — or nothing, when the expectation renders as nothing.
///
/// GraphQL's twin carries the reasoning: [`Expectation::Unspecified`] renders empty, and the
/// clause is dropped with it rather than naming a guess.
fn expected_clause<Exp>(f: &mut core::fmt::Formatter<'_>, expected: &Exp) -> core::fmt::Result
where
  Exp: core::fmt::Display,
{
  struct Writes(bool);

  impl core::fmt::Write for Writes {
    fn write_str(&mut self, s: &str) -> core::fmt::Result {
      self.0 |= !s.is_empty();
      Ok(())
    }
  }

  let mut probe = Writes(false);
  let _ = core::fmt::write(&mut probe, format_args!("{expected}"));
  if probe.0 {
    write!(f, ", expected {expected}")
  } else {
    Ok(())
  }
}

/// A syntax error, as a sentence: lowercase, no trailing period, spellings in backticks, and never
/// a position. GraphQL's twin carries the reasoning, and this one renders the same sentences for
/// the same events.
impl<S, T, Char, Exp, StateError> core::fmt::Display for Error<S, T, Char, Exp, StateError>
where
  T: core::fmt::Display,
  Exp: core::fmt::Display,
{
  fn fmt(&self, f: &mut core::fmt::Formatter<'_>) -> core::fmt::Result {
    match &self.data {
      ErrorData::Lexer(errors) => match errors.iter().next() {
        Some(error) => core::fmt::Display::fmt(error, f),
        None => f.write_str(SyntaxErrorKind::InvalidSyntax.message()),
      },
      ErrorData::Lexical(kind) => f.write_str(kind.message()),
      ErrorData::Unclosed(unclosed) => f.write_str(match unclosed {
        Unclosed::Parentheses => "unclosed `(`",
        Unclosed::List => "unclosed `[`",
        Unclosed::Object => "unclosed `{`",
        Unclosed::Angle => "unclosed `<`",
      }),
      ErrorData::UnexpectedToken(token) => {
        match token.found() {
          Some(found) => write!(f, "unexpected {found}")?,
          None => f.write_str("unexpected end of input")?,
        }
        expected_clause(f, token.expected())
      }
      ErrorData::LeadingPathSeparator => {
        f.write_str(SyntaxErrorKind::LeadingPathSeparator.message())
      }
      ErrorData::TerminalEndOfInput => f.write_str(SyntaxErrorKind::ResourceLimit.message()),
      ErrorData::NestingLimitExceeded => f.write_str(SyntaxErrorKind::NestingLimit.message()),
      ErrorData::TokenBudgetExhausted => f.write_str(SyntaxErrorKind::TokenBudget.message()),
      ErrorData::Other(text) => f.write_str(text),
      ErrorData::Source(_) => f.write_str(SyntaxErrorKind::InvalidSyntax.message()),
    }
  }
}

impl<S, T, Char, Exp, StateError> core::error::Error for Error<S, T, Char, Exp, StateError>
where
  S: core::fmt::Debug,
  T: core::fmt::Debug + core::fmt::Display,
  Char: core::fmt::Debug,
  Exp: core::fmt::Debug + core::fmt::Display,
  StateError: core::fmt::Debug,
{
}

/// A GraphQLx syntax error, read as structure, exactly as GraphQL's twin reads one: its
/// [`SyntaxErrorKind`]'s code, severity and help, and the position it refused at — a
/// [`Lexer`](ErrorData::Lexer) batch's first error's, else its own. Never [`Location::entire`],
/// and no labels or path segments.
///
/// The bounds are spelled `core::fmt::Display` for the reason GraphQL's twin records: the census
/// copies them into a crate that imports nothing, and re-spaces them so that a leading `::` would
/// not parse.
impl<S, T, Char, Exp, StateError> Diagnose for Error<S, T, Char, Exp, StateError>
where
  T: core::fmt::Display,
  Exp: core::fmt::Display,
{
  #[inline]
  fn code(&self) -> Code {
    self.kind().code()
  }

  #[inline]
  fn severity(&self) -> Severity {
    self.kind().severity()
  }

  #[inline]
  fn primary(&self) -> Location {
    let span = if let ErrorData::Lexer(errors) = &self.data {
      errors.iter().next().map_or(self.span, |error| error.span())
    } else {
      self.span
    };
    Location::new(SOURCE, span)
  }

  #[inline]
  fn primary_label(&self) -> Option<&'static str> {
    Some(self.kind().message())
  }

  #[inline]
  fn labels(&self) -> usize {
    0
  }

  #[inline]
  fn label(&self, _: usize) -> Option<Label<'_>> {
    None
  }

  #[inline]
  fn path_segments(&self) -> usize {
    0
  }

  #[inline]
  fn path_segment(&self, _: usize) -> Option<PathSegment<'_>> {
    None
  }

  #[inline]
  fn help(&self) -> Option<&'static str> {
    self.kind().help()
  }
}

impl<S, T, Char, StateError> Error<S, T, Char, Expectation, StateError> {
  /// Creates the end-of-input error a production raises when it has no particular expectation
  /// to name.
  ///
  /// # Why this is a second impl block, and why it is an `UnexpectedToken`
  ///
  /// It names an [`Expectation`] value, so it cannot live in the `Exp`-generic block above.
  ///
  /// And it is spelled as an [`UnexpectedToken`] with no found token, because **that is what this
  /// dialect's own `UnexpectedEot` conversion already produces** — the syntactic layer reports the
  /// identical event as
  /// `maybe_unexpected_token(None, Expectation::Unspecified, …)`, and the lossless layer is
  /// compared against the syntactic one, input by input, by the acceptance-parity gate. Two
  /// spellings of one event across two layers of one dialect is a difference no consumer could
  /// act on and every consumer would have to handle.
  ///
  /// GraphQL's error family has a dedicated expectation-free `ErrorData::EndOfInput` and this one
  /// deliberately does not gain a copy: adding a variant here would give GraphQLx two spellings
  /// where it currently has one, and only the *lossless* half would use the new one.
  ///
  /// **[`ErrorData::TerminalEndOfInput`] is not that copy** — smear issue #177. It spells a
  /// different *event*: an end of input that stands in for a terminal scanner stop, which answers
  /// the opposite question about whether the parse may continue. Both layers reach it, through the
  /// same routing on tokora's own mark, so the count this paragraph protects is unchanged — one
  /// spelling per event, in both layers. [`Error::terminal_end_of_input`] is its constructor and
  /// `smear/tests/lossless_x_errors.rs` pins the two layers together on both events.
  #[inline]
  pub const fn unexpected_end_of_input(span: Span) -> Self {
    Self::maybe_unexpected_token(None, Expectation::Unspecified, span)
  }
}

type DefaultErrorsContainer<S, T, Char = char, Exp = Expectation, StateError = ()> =
  std::vec::Vec<Error<S, T, Char, Exp, StateError>>;

/// A collection of GraphQLx parser errors.
#[derive(Debug, Clone, From, Into, Deref, DerefMut, AsMut, AsRef)]
pub struct Errors<S, T, Char = char, Exp = Expectation, StateError = ()>(
  DefaultErrorsContainer<S, T, Char, Exp, StateError>,
);

impl<S, T, Char, Exp, StateError> Default for Errors<S, T, Char, Exp, StateError> {
  #[inline]
  fn default() -> Self {
    Self(DefaultErrorsContainer::default())
  }
}

impl<S, T, Exp, Char, StateError> From<Error<S, T, Char, Exp, StateError>>
  for Errors<S, T, Char, Exp, StateError>
{
  #[inline]
  fn from(error: Error<S, T, Char, Exp, StateError>) -> Self {
    Self(core::iter::once(error).collect())
  }
}

impl<S, T, Char, Exp, StateError> Errors<S, T, Char, Exp, StateError> {
  /// Creates an empty error container with the requested capacity.
  #[inline]
  pub fn with_capacity(capacity: usize) -> Self {
    Self(DefaultErrorsContainer::with_capacity(capacity))
  }
}

impl<S, T, Char, Exp, StateError> IntoIterator for Errors<S, T, Char, Exp, StateError> {
  type Item = Error<S, T, Char, Exp, StateError>;
  type IntoIter = <DefaultErrorsContainer<S, T, Char, Exp, StateError> as IntoIterator>::IntoIter;

  #[inline]
  fn into_iter(self) -> Self::IntoIter {
    self.0.into_iter()
  }
}

impl<S, T, Char, Exp, StateError> Extend<Error<S, T, Char, Exp, StateError>>
  for Errors<S, T, Char, Exp, StateError>
{
  #[inline]
  fn extend<I: IntoIterator<Item = Error<S, T, Char, Exp, StateError>>>(&mut self, iter: I) {
    self.0.extend(iter);
  }
}

/// The GraphQLx dialect error keyed to a source slice and concrete syntactic
/// token kind.
pub type GraphqlxError<S> = Error<S, SyntacticTokenKind, char, Expectation>;

/// The GraphQLx dialect error container — the error type that a context of this crate's own gives a
/// [`GraphqlxContext`](crate::graphqlx::syntactic::GraphqlxContext).
pub type GraphqlxErrors<S> = Errors<S, SyntacticTokenKind, char, Expectation>;

/// What an error calls the token of `kind` where that one is wanted.
#[inline]
pub(crate) fn expectation_from_token_kind(kind: SyntacticTokenKind) -> Expectation {
  match kind {
    SyntacticTokenKind::Identifier => Expectation::Name,
    SyntacticTokenKind::Int => Expectation::InputValue,
    SyntacticTokenKind::Float => Expectation::InputValue,
    SyntacticTokenKind::InlineString => Expectation::InlineString,
    SyntacticTokenKind::BlockString => Expectation::BlockString,
    SyntacticTokenKind::Dollar => Expectation::Dollar,
    SyntacticTokenKind::FatArrow => Expectation::FatArrow,
    SyntacticTokenKind::LAngle => Expectation::LAngle,
    SyntacticTokenKind::RAngle => Expectation::RAngle,
    SyntacticTokenKind::LParen => Expectation::LParen,
    SyntacticTokenKind::RParen => Expectation::RParen,
    SyntacticTokenKind::Spread => Expectation::Spread,
    SyntacticTokenKind::Colon => Expectation::Colon,
    SyntacticTokenKind::Equal => Expectation::Equal,
    SyntacticTokenKind::Asterisk => Expectation::Asterisk,
    SyntacticTokenKind::At => Expectation::At,
    SyntacticTokenKind::LBracket => Expectation::LBracket,
    SyntacticTokenKind::RBracket => Expectation::RBracket,
    SyntacticTokenKind::LBrace => Expectation::LBrace,
    SyntacticTokenKind::RBrace => Expectation::RBrace,
    SyntacticTokenKind::Pipe => Expectation::Pipe,
    SyntacticTokenKind::Bang => Expectation::Bang,
    SyntacticTokenKind::Ampersand => Expectation::Ampersand,
    SyntacticTokenKind::Plus => Expectation::Plus,
    SyntacticTokenKind::Minus => Expectation::Minus,
    SyntacticTokenKind::PathSeparator => Expectation::PathSeparator,
    SyntacticTokenKind::Tilde => Expectation::Tilde,
    SyntacticTokenKind::DotDot => Expectation::DotDot,
    SyntacticTokenKind::Caret => Expectation::Caret,
    // `#[allow]` and not a deletion. `SyntacticTokenKind` is `#[non_exhaustive]`, which forced this
    // arm while the lexer was a separate crate; with the crates merged (#83) the compiler can see
    // every variant from here and calls the arm unreachable whenever every kind has a row. The arm
    // stays because deleting it would turn "a new token kind falls back to `Unspecified`" into "a
    // new token kind fails to compile" — a real change to this function's contract, and this merge
    // is a relocation. Revisiting that choice is follow-up work, not part of the move.
    #[allow(unreachable_patterns)]
    _ => Expectation::Unspecified,
  }
}

#[inline]
fn expectation_from_tokora(expected: Option<Expected<'_, SyntacticTokenKind>>) -> Expectation {
  match expected {
    Some(Expected::One(kind)) => expectation_from_token_kind(kind),
    _ => Expectation::Unspecified,
  }
}

impl<'a, S, Lang: ?Sized>
  From<TokUnexpectedToken<'a, SyntacticToken<S>, SyntacticTokenKind, Span, Lang>>
  for GraphqlxError<S>
{
  #[inline]
  fn from(err: TokUnexpectedToken<'a, SyntacticToken<S>, SyntacticTokenKind, Span, Lang>) -> Self {
    let (span, found, expected) = err.into_components();
    match found {
      Some(token) => {
        GraphqlxError::unexpected_token(token.kind(), expectation_from_tokora(expected), span)
      }
      None => GraphqlxError::maybe_unexpected_token(None, expectation_from_tokora(expected), span),
    }
  }
}

impl<'a, S, Lang: ?Sized>
  From<SeparatedError<'a, SyntacticToken<S>, SyntacticTokenKind, Span, Lang>> for GraphqlxError<S>
{
  #[inline]
  fn from(err: SeparatedError<'a, SyntacticToken<S>, SyntacticTokenKind, Span, Lang>) -> Self {
    Self::from(err.into_inner())
  }
}

impl<'a, S, At: Edge, Lang: ?Sized>
  From<UnexpectedSeparator<'a, SyntacticToken<S>, SyntacticTokenKind, Span, At, Lang>>
  for GraphqlxError<S>
{
  #[inline]
  fn from(
    err: UnexpectedSeparator<'a, SyntacticToken<S>, SyntacticTokenKind, Span, At, Lang>,
  ) -> Self {
    let (_, token) = err.into_components();
    token.into()
  }
}

impl<S, Kind: Clone, At: Position, Lang: ?Sized> From<MissingSeparator<'_, Kind, usize, At, Lang>>
  for GraphqlxError<S>
{
  #[inline]
  fn from(err: MissingSeparator<'_, Kind, usize, At, Lang>) -> Self {
    let (_, token) = err.into_components();
    token.into()
  }
}

impl<S, Kind: Clone, Lang: ?Sized> From<MissingToken<'_, Kind, usize, Lang>> for GraphqlxError<S> {
  #[inline]
  fn from(err: MissingToken<'_, Kind, usize, Lang>) -> Self {
    let offset = err.offset();
    GraphqlxError::new(
      Span::new(offset, offset),
      ErrorData::Other(std::borrow::Cow::Borrowed("missing token")),
    )
  }
}

impl<S, Lang: ?Sized> From<MissingSyntax<usize, Lang>> for GraphqlxError<S> {
  #[inline]
  fn from(err: MissingSyntax<usize, Lang>) -> Self {
    let offset = err.offset();
    GraphqlxError::new(
      Span::new(offset, offset),
      ErrorData::Other(std::borrow::Cow::Borrowed("missing syntax")),
    )
  }
}

impl<S, Lang: ?Sized> From<FullContainer<Span, Lang>> for GraphqlxError<S> {
  #[inline]
  fn from(err: FullContainer<Span, Lang>) -> Self {
    GraphqlxError::new(
      *err.span(),
      ErrorData::Other(std::borrow::Cow::Borrowed("container full")),
    )
  }
}

impl<S, Lang: ?Sized> From<TooFew<Span, Lang>> for GraphqlxError<S> {
  #[inline]
  fn from(err: TooFew<Span, Lang>) -> Self {
    GraphqlxError::new(
      err.span(),
      ErrorData::Other(std::borrow::Cow::Borrowed("too few elements")),
    )
  }
}

impl<S, Lang: ?Sized> From<TooMany<Span, Lang>> for GraphqlxError<S> {
  #[inline]
  fn from(err: TooMany<Span, Lang>) -> Self {
    GraphqlxError::new(
      err.span(),
      ErrorData::Other(std::borrow::Cow::Borrowed("too many elements")),
    )
  }
}

// The end-of-input conversion is written `Set`-generic, so that one impl covers whatever a parser
// says that it expected: a name, a kind, or a table of kinds.
//
// It routes on the flag. `is_terminal()` is the one bit that keeps a scanner stop distinguishable
// from an end of input: the offset is the same either way.
impl<S, Lang: ?Sized, Set: Clone + 'static> From<UnexpectedEot<usize, Lang, Set>>
  for GraphqlxError<S>
{
  #[inline]
  fn from(err: UnexpectedEot<usize, Lang, Set>) -> Self {
    let offset = err.offset();
    let span = Span::new(offset, offset);
    if err.is_terminal() {
      GraphqlxError::terminal_end_of_input(span)
    } else {
      GraphqlxError::maybe_unexpected_token(None, Expectation::Unspecified, span)
    }
  }
}

// THE FOUR REFUSALS OF TOKORA'S FLAT EXPRESSION DRIVER, which a `const { … }` block's expression is
// read through, and whose signature bounds the error by a conversion from each. No parse of this
// dialect raises one: the operand there declines only at a prefix operator, so the driver never
// finds a term missing; the table writes no non-associative operator and no zero-token one; and
// the bare mode stacks nothing. A missing operand routes on its terminal mark as the end of input
// above does, and a full stack is terminal for every value, as tokora classifies it.
impl<S, Lang: ?Sized> From<UnexpectedEoLhs<usize, Lang>> for GraphqlxError<S> {
  #[inline]
  fn from(err: UnexpectedEoLhs<usize, Lang>) -> Self {
    missing_operand(err.offset(), err.is_terminal())
  }
}

impl<S, Lang: ?Sized> From<UnexpectedEoRhs<usize, Lang>> for GraphqlxError<S> {
  #[inline]
  fn from(err: UnexpectedEoRhs<usize, Lang>) -> Self {
    missing_operand(err.offset(), err.is_terminal())
  }
}

impl<S, Lang: ?Sized> From<NonAssociativeChain<usize, Lang>> for GraphqlxError<S> {
  #[inline]
  fn from(err: NonAssociativeChain<usize, Lang>) -> Self {
    let offset = err.offset();
    GraphqlxError::maybe_unexpected_token(None, Expectation::Unspecified, Span::new(offset, offset))
  }
}

impl<S, Lang: ?Sized> From<PrattStackFull<usize, Lang>> for GraphqlxError<S> {
  #[inline]
  fn from(err: PrattStackFull<usize, Lang>) -> Self {
    let offset = err.offset();
    GraphqlxError::terminal_end_of_input(Span::new(offset, offset))
  }
}

/// An operand the expression driver found missing at `offset`: the end of input that stands in
/// for a scanner's stop where `terminal` holds, and otherwise a refusal against a constant value.
#[inline]
fn missing_operand<S>(offset: usize, terminal: bool) -> GraphqlxError<S> {
  let span = Span::new(offset, offset);
  if terminal {
    GraphqlxError::terminal_end_of_input(span)
  } else {
    GraphqlxError::maybe_unexpected_token(None, Expectation::ConstInputValue, span)
  }
}

impl<'inp, S, L, Lang: ?Sized> FromUnclosed<'inp, L, Lang> for GraphqlxErrors<S>
where
  L: Lexer<'inp, Span = Span>,
{
  #[inline]
  fn from_unclosed<Delimiter>(err: TokoraUnclosed<Delimiter, Span, Lang>) -> Self {
    err.into()
  }
}

// One impl absorbs every delimiter pair. `Unclosed` carries the pair's name as data, so
// the pair is discriminated at run time on `name_ref` rather than by a `From` impl per
// pair; `Delimiter` is generic, so the catch-all arm is mandatory. GraphQLx opens all four
// built-in pairs, so the catch-all only covers a user-defined pair the grammar never uses.
impl<S, Delimiter, Lang: ?Sized> From<TokoraUnclosed<Delimiter, Span, Lang>> for GraphqlxError<S> {
  #[inline]
  fn from(err: TokoraUnclosed<Delimiter, Span, Lang>) -> Self {
    let span = err.span();
    match err.name_ref() {
      "[]" => GraphqlxError::unclosed_list(span),
      "()" => GraphqlxError::unclosed_parentheses(span),
      "{}" => GraphqlxError::unclosed_object(span),
      "<>" => GraphqlxError::unclosed_angle(span),
      _ => GraphqlxError::new(
        span,
        ErrorData::Other(std::borrow::Cow::Borrowed("unclosed delimiter")),
      ),
    }
  }
}

// A stop of the input as an error, for a caller that wants one type for both: what a parser failed
// with is a `Failure`, which keeps a stop apart from an error of the text.
//
// `TerminalEndOfInput` is the word for whatever ended the reading and no further text clears: a
// limit of the lexer's, whose own error went to the emitter, a budget of items, memory that was
// refused, a parse that does not advance or that the caller stopped. A budget of levels has a variant
// of its own. Only a source that is not whole goes on with more text, so it ends here as any short
// document does.
impl<S> From<Halt<usize>> for GraphqlxError<S> {
  #[inline]
  fn from(halt: Halt<usize>) -> Self {
    let at = *halt.at();
    let span = Span::new(at, at);
    match halt {
      Halt::Incomplete { .. } => GraphqlxError::unexpected_end_of_input(span),
      Halt::Depth { .. } => GraphqlxError::nesting_limit_exceeded(span),
      _ => GraphqlxError::terminal_end_of_input(span),
    }
  }
}

// THE BATCH IS INSPECTED, NOT ERASED — smear issue #177, Codex round 1.
//
// This is the conversion tokora reaches when an emitter **rejects** a lexer diagnostic: the scan
// propagates the emitter's own error, built from the lexer error, and no `UnexpectedEnd` is
// constructed anywhere on that path — so nothing is marked and there is nothing for the
// end-of-input routing above to keep. Landing the whole batch on `Other`, whose `MaybeTerminal`
// arm is unconditionally `false`, therefore made a rejecting host's `Errors::is_terminal()` answer
// `false` on a tripped `smear_lexer::limits` budget.
//
// `LexerErrorData::State` is the scanner's own stop kind and the only variant that is: every other
// one is built from a lexeme the **grammar** rejected — a malformed literal, an unknown character,
// an unterminated `...`, invalid UTF-8 — or from a slice a whole-slice door refused, and each is
// recoverable. `State` is the tracker refusing, which no further input clears. It is the same
// variant the [`Lexer`](ErrorData::Lexer) arm keys on one layer up, so the two readings of a state
// refusal cannot drift apart.
//
// # Why `TerminalEndOfInput` and not a payload-carrying variant of its own
//
// A `State` refusal means the scanner has stopped and this is the end of what it will hand over.
// That is the event `TerminalEndOfInput` already names, and a consumer reading `is_terminal()`
// must not be able to tell *who built the value* — tokora at a committed leaf when the emitter
// accepted the diagnostic, or smear here when it rejected — because the fact about the document is
// the same.
//
// A variant carrying the batch is not available at this keying anyway: this impl is generic over
// the batch's `Char` and `StateError` while the container pins its own (`char`, `()`), so
// `ErrorData::Lexer` does not typecheck here. The lossless conversion `lossless_error_impls!`
// generates is pinned to `LexerErrors<char, LimitExceeded>` and therefore keeps the payload.
//
// Every other batch becomes `Lexical`, keeping the first error's `SyntaxErrorKind` — GraphQL's
// twin carries why. An **empty** batch has no first error and keeps the `Other("lexer error")`
// note at `0..0`.
//
// The span is the batch's first, on **both** arms. `Span::new(0, 0)` pointed every lexer error at
// byte zero, which is a position the error is not at; a `State` error minted through
// `From<StateError> for LexerErrors` genuinely carries `0..0`, and that is the value's own
// statement rather than this conversion's.
impl<S, Char, StateError> From<LexerErrors<Char, StateError>> for GraphqlxError<S> {
  #[inline]
  fn from(err: LexerErrors<Char, StateError>) -> Self {
    let Some(first) = err.iter().next() else {
      return GraphqlxError::new(
        Span::new(0, 0),
        ErrorData::Other(std::borrow::Cow::Borrowed("lexer error")),
      );
    };
    let span = first.span();
    if err
      .iter()
      .any(|e| matches!(e.data(), LexerErrorData::State(_)))
    {
      return GraphqlxError::terminal_end_of_input(span);
    }
    GraphqlxError::new(span, ErrorData::Lexical(first.kind()))
  }
}

/// Makes a list of one error from each problem that makes an error.
macro_rules! list_from {
  ($([$($generic:tt)*] $problem:ty;)+) => {$(
    impl<$($generic)* S> From<$problem> for GraphqlxErrors<S> {
      #[inline]
      fn from(problem: $problem) -> Self {
        Self::from(GraphqlxError::from(problem))
      }
    }
  )+};
}

list_from! {
  ['a, Lang: ?Sized,] TokUnexpectedToken<'a, SyntacticToken<S>, SyntacticTokenKind, Span, Lang>;
  ['a, Lang: ?Sized,] SeparatedError<'a, SyntacticToken<S>, SyntacticTokenKind, Span, Lang>;
  ['a, At: Edge, Lang: ?Sized,] UnexpectedSeparator<'a, SyntacticToken<S>, SyntacticTokenKind, Span, At, Lang>;
  [Kind: Clone, At: Position, Lang: ?Sized,] MissingSeparator<'_, Kind, usize, At, Lang>;
  [Kind: Clone, Lang: ?Sized,] MissingToken<'_, Kind, usize, Lang>;
  [Lang: ?Sized,] MissingSyntax<usize, Lang>;
  [Lang: ?Sized,] FullContainer<Span, Lang>;
  [Lang: ?Sized,] TooFew<Span, Lang>;
  [Lang: ?Sized,] TooMany<Span, Lang>;
  [Lang: ?Sized, Set: Clone + 'static,] UnexpectedEot<usize, Lang, Set>;
  [Lang: ?Sized,] UnexpectedEoLhs<usize, Lang>;
  [Lang: ?Sized,] UnexpectedEoRhs<usize, Lang>;
  [Lang: ?Sized,] NonAssociativeChain<usize, Lang>;
  [Lang: ?Sized,] PrattStackFull<usize, Lang>;
  [Delimiter, Lang: ?Sized,] TokoraUnclosed<Delimiter, Span, Lang>;
  [] Halt<usize>;
  [Char, StateError,] LexerErrors<Char, StateError>;
}

#[cfg(test)]
mod tests;
