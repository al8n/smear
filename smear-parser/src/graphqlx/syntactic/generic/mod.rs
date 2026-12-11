//! GraphQLx generic-header, type-path, and `where`-constraint productions.
//!
//! These productions assemble the generic AST carriers shared by GraphQLx SDL
//! and executable definitions. Optional suffixes inspect their opener once and
//! commit after it is accepted; `where` continuation uses deterministic
//! non-consuming path-plus-colon lookahead so a following definition remains
//! available to its caller.

use std::vec::Vec;

use tokora::{
  Accumulator, Action, EmitterView, Lexer, ParseAttempt, ParseInput, SimpleSpan, Slice, Source,
  Token, TryParseInput,
  cache::{Peeked, PeekedTokenExt},
  span::Spanned,
  utils::{
    DowncastRef,
    typenum::{U1, U2},
  },
};

use smear_lexer::graphqlx::{ContextualKeyword, syntactic::SyntacticTokenKind};

use super::{
  GraphqlxError, GraphqlxInput, GraphqlxLexer, GraphqlxSlice, GraphqlxToken, keyword_of, path,
  ty::try_type_generics, unexpected_here,
};
use crate::{
  combinator::{ParseCtx, ampersand, colon, try_equal},
  graphqlx::{
    GraphQLx,
    ast::{
      DefinitionName, DefinitionTypeGenerics, DefinitionTypeParam, ExecutableDefinitionName,
      ExecutableDefinitionTypeGenerics, ExtensionName, ExtensionTypeGenerics, ExtensionTypeParam,
      TypePath, WhereClause, WherePredicate,
    },
    error::{Expectation, GraphqlxError as DialectGraphqlxError},
  },
};

macro_rules! generic_parser {
  (
    $(#[$meta:meta])* $visibility:vis $name:ident, $input:ident, $output:ty,
    token_bounds = [$($token_bounds:tt)*];
    $body:block
  ) => {
    $(#[$meta])*
    $visibility fn $name<'inp, Src, Ctx>(
      $input: &mut GraphqlxInput<'inp, '_, Src, Ctx>,
    ) -> Result<$output, GraphqlxError<'inp, Src, Ctx>>
    where
      Src: Source<usize> + ?Sized,
      GraphqlxSlice<'inp, Src>: Slice<'inp> + Clone + 'inp + crate::value::Leaf,
      GraphqlxToken<'inp, Src>: Token<'inp, Kind = SyntacticTokenKind> $($token_bounds)*,
      GraphqlxLexer<'inp, Src>: Lexer<
        'inp,
        Source = Src,
        Token = GraphqlxToken<'inp, Src>,
        Span = SimpleSpan,
        Offset = usize,
        State = smear_lexer::graphqlx::syntactic::SyntacticState,
      >,
      Ctx: ParseCtx<'inp, GraphqlxLexer<'inp, Src>, GraphQLx>,
      GraphqlxError<'inp, Src, Ctx>: From<DialectGraphqlxError<GraphqlxSlice<'inp, Src>>>,
    $body
  };
}

fn expected_generic_phase<'inp, Src, Ctx, Output>(
  inp: &mut GraphqlxInput<'inp, '_, Src, Ctx>,
  expected: Expectation,
) -> Result<Output, GraphqlxError<'inp, Src, Ctx>>
where
  Src: Source<usize> + ?Sized,
  GraphqlxSlice<'inp, Src>: Slice<'inp> + Clone + 'inp + crate::value::Leaf,
  GraphqlxLexer<'inp, Src>: Lexer<
      'inp,
      Source = Src,
      Token = GraphqlxToken<'inp, Src>,
      Span = SimpleSpan,
      Offset = usize,
      State = smear_lexer::graphqlx::syntactic::SyntacticState,
    >,
  Ctx: ParseCtx<'inp, GraphqlxLexer<'inp, Src>, GraphQLx>,
  GraphqlxError<'inp, Src, Ctx>: From<DialectGraphqlxError<GraphqlxSlice<'inp, Src>>>,
{
  unexpected_here(inp, expected)
}

fn take_name<'inp, Src, Ctx>(
  inp: &mut GraphqlxInput<'inp, '_, Src, Ctx>,
) -> Result<super::ast::Name<GraphqlxSlice<'inp, Src>>, GraphqlxError<'inp, Src, Ctx>>
where
  Src: Source<usize> + ?Sized,
  GraphqlxSlice<'inp, Src>: Slice<'inp> + Clone + 'inp + crate::value::Leaf,
  GraphqlxLexer<'inp, Src>: Lexer<
      'inp,
      Source = Src,
      Token = GraphqlxToken<'inp, Src>,
      Span = SimpleSpan,
      Offset = usize,
      State = smear_lexer::graphqlx::syntactic::SyntacticState,
    >,
  Ctx: ParseCtx<'inp, GraphqlxLexer<'inp, Src>, GraphQLx>,
  GraphqlxError<'inp, Src, Ctx>: From<DialectGraphqlxError<GraphqlxSlice<'inp, Src>>>,
{
  match super::try_name(inp)? {
    ParseAttempt::Accept(name) => Ok(name),
    ParseAttempt::Decline => expected_generic_phase(inp, Expectation::Name),
  }
}

pub(crate) fn try_where<'inp, Src, Ctx>(
  inp: &mut GraphqlxInput<'inp, '_, Src, Ctx>,
) -> Result<ParseAttempt<SimpleSpan>, GraphqlxError<'inp, Src, Ctx>>
where
  Src: Source<usize> + ?Sized,
  GraphqlxSlice<'inp, Src>: Slice<'inp> + Clone + 'inp + crate::value::Leaf,
  GraphqlxToken<'inp, Src>: DowncastRef<ContextualKeyword>,
  GraphqlxLexer<'inp, Src>: Lexer<
      'inp,
      Source = Src,
      Token = GraphqlxToken<'inp, Src>,
      Span = SimpleSpan,
      Offset = usize,
      State = smear_lexer::graphqlx::syntactic::SyntacticState,
    >,
  Ctx: ParseCtx<'inp, GraphqlxLexer<'inp, Src>, GraphQLx>,
{
  Ok(
    match inp.try_expect_map_or_stop(|token| {
      (keyword_of(token.data()) == Some(ContextualKeyword::Where)).then_some(())
    })? {
      Some((_, token)) => ParseAttempt::Accept(token.span()),
      None => ParseAttempt::Decline,
    },
  )
}

fn decide_angle_member<'inp, Src, Ctx>(
  mut peeked: Peeked<'_, 'inp, GraphqlxLexer<'inp, Src>, U1>,
  _: EmitterView<'_, 'inp, GraphqlxLexer<'inp, Src>, Ctx::Emitter, GraphQLx>,
) -> Result<Action, GraphqlxError<'inp, Src, Ctx>>
where
  Src: Source<usize> + ?Sized,
  GraphqlxSlice<'inp, Src>: Slice<'inp> + Clone + 'inp + crate::value::Leaf,
  GraphqlxLexer<'inp, Src>: Lexer<
      'inp,
      Source = Src,
      Token = GraphqlxToken<'inp, Src>,
      Span = SimpleSpan,
      Offset = usize,
      State = smear_lexer::graphqlx::syntactic::SyntacticState,
    >,
  Ctx: ParseCtx<'inp, GraphqlxLexer<'inp, Src>, GraphQLx>,
{
  Ok(match peeked.pop_front() {
    Some(token) if matches!(token.token(), GraphqlxToken::<'inp, Src>::RAngle) => Action::Stop,
    Some(_) => Action::Continue,
    None => Action::Stop,
  })
}

fn decide_langle_opener<'inp, Src, Ctx>(
  mut peeked: Peeked<'_, 'inp, GraphqlxLexer<'inp, Src>, U1>,
  _: EmitterView<'_, 'inp, GraphqlxLexer<'inp, Src>, Ctx::Emitter, GraphQLx>,
) -> Result<Action, GraphqlxError<'inp, Src, Ctx>>
where
  Src: Source<usize> + ?Sized,
  GraphqlxSlice<'inp, Src>: Slice<'inp> + Clone + 'inp + crate::value::Leaf,
  GraphqlxLexer<'inp, Src>: Lexer<
      'inp,
      Source = Src,
      Token = GraphqlxToken<'inp, Src>,
      Span = SimpleSpan,
      Offset = usize,
      State = smear_lexer::graphqlx::syntactic::SyntacticState,
    >,
  Ctx: ParseCtx<'inp, GraphqlxLexer<'inp, Src>, GraphQLx>,
{
  Ok(match peeked.pop_front() {
    Some(token) if token.token().is_l_angle() => Action::Continue,
    _ => Action::Stop,
  })
}

fn decide_ampersand_tail<'inp, Src, Ctx>(
  mut peeked: Peeked<'_, 'inp, GraphqlxLexer<'inp, Src>, U1>,
  _: EmitterView<'_, 'inp, GraphqlxLexer<'inp, Src>, Ctx::Emitter, GraphQLx>,
) -> Result<Action, GraphqlxError<'inp, Src, Ctx>>
where
  Src: Source<usize> + ?Sized,
  GraphqlxSlice<'inp, Src>: Slice<'inp> + Clone + 'inp + crate::value::Leaf,
  GraphqlxLexer<'inp, Src>: Lexer<
      'inp,
      Source = Src,
      Token = GraphqlxToken<'inp, Src>,
      Span = SimpleSpan,
      Offset = usize,
      State = smear_lexer::graphqlx::syntactic::SyntacticState,
    >,
  Ctx: ParseCtx<'inp, GraphqlxLexer<'inp, Src>, GraphQLx>,
{
  Ok(match peeked.pop_front() {
    Some(token) if token.token().is_ampersand() => Action::Continue,
    _ => Action::Stop,
  })
}

fn try_definition_type_generics<'inp, Src, Ctx>(
  inp: &mut GraphqlxInput<'inp, '_, Src, Ctx>,
) -> Result<Option<DefinitionTypeGenerics<GraphqlxSlice<'inp, Src>>>, GraphqlxError<'inp, Src, Ctx>>
where
  Src: Source<usize> + ?Sized,
  GraphqlxSlice<'inp, Src>: Slice<'inp> + Clone + 'inp + crate::value::Leaf,
  GraphqlxToken<'inp, Src>: Token<'inp, Kind = SyntacticTokenKind>,
  GraphqlxLexer<'inp, Src>: Lexer<
      'inp,
      Source = Src,
      Token = GraphqlxToken<'inp, Src>,
      Span = SimpleSpan,
      Offset = usize,
      State = smear_lexer::graphqlx::syntactic::SyntacticState,
    >,
  Ctx: ParseCtx<'inp, GraphqlxLexer<'inp, Src>, GraphQLx>,
  GraphqlxError<'inp, Src, Ctx>: From<DialectGraphqlxError<GraphqlxSlice<'inp, Src>>>,
{
  definition_type_generics
    .peek_then_try::<_, U1>(decide_langle_opener::<Src, Ctx>)
    .try_parse_input(inp)
    .map(Into::into)
}

fn try_extension_type_generics<'inp, Src, Ctx>(
  inp: &mut GraphqlxInput<'inp, '_, Src, Ctx>,
) -> Result<Option<ExtensionTypeGenerics<GraphqlxSlice<'inp, Src>>>, GraphqlxError<'inp, Src, Ctx>>
where
  Src: Source<usize> + ?Sized,
  GraphqlxSlice<'inp, Src>: Slice<'inp> + Clone + 'inp + crate::value::Leaf,
  GraphqlxToken<'inp, Src>: Token<'inp, Kind = SyntacticTokenKind>,
  GraphqlxLexer<'inp, Src>: Lexer<
      'inp,
      Source = Src,
      Token = GraphqlxToken<'inp, Src>,
      Span = SimpleSpan,
      Offset = usize,
      State = smear_lexer::graphqlx::syntactic::SyntacticState,
    >,
  Ctx: ParseCtx<'inp, GraphqlxLexer<'inp, Src>, GraphQLx>,
  GraphqlxError<'inp, Src, Ctx>: From<DialectGraphqlxError<GraphqlxSlice<'inp, Src>>>,
{
  extension_type_generics
    .peek_then_try::<_, U1>(decide_langle_opener::<Src, Ctx>)
    .try_parse_input(inp)
    .map(Into::into)
}

pub(crate) fn try_executable_definition_type_generics<'inp, Src, Ctx>(
  inp: &mut GraphqlxInput<'inp, '_, Src, Ctx>,
) -> Result<
  Option<ExecutableDefinitionTypeGenerics<GraphqlxSlice<'inp, Src>>>,
  GraphqlxError<'inp, Src, Ctx>,
>
where
  Src: Source<usize> + ?Sized,
  GraphqlxSlice<'inp, Src>: Slice<'inp> + Clone + 'inp + crate::value::Leaf,
  GraphqlxToken<'inp, Src>: Token<'inp, Kind = SyntacticTokenKind>,
  GraphqlxLexer<'inp, Src>: Lexer<
      'inp,
      Source = Src,
      Token = GraphqlxToken<'inp, Src>,
      Span = SimpleSpan,
      Offset = usize,
      State = smear_lexer::graphqlx::syntactic::SyntacticState,
    >,
  Ctx: ParseCtx<'inp, GraphqlxLexer<'inp, Src>, GraphQLx>,
  GraphqlxError<'inp, Src, Ctx>: From<DialectGraphqlxError<GraphqlxSlice<'inp, Src>>>,
{
  executable_definition_type_generics
    .peek_then_try::<_, U1>(decide_langle_opener::<Src, Ctx>)
    .try_parse_input(inp)
    .map(Into::into)
}

generic_parser!(
  /// Parses one committed GraphQLx definition generic parameter.
  ///
  /// The parameter is a name with an optional `= Type` default.
  pub definition_type_param,
  inp,
  DefinitionTypeParam<GraphqlxSlice<'inp, Src>>,
  token_bounds = [];
  {
    let node_start = inp.cursor_trimmed()?;
    let name = take_name(inp)?;
    let default = match try_equal(inp)? {
      ParseAttempt::Accept(_) => Some(super::ty::ty(inp)?),
      ParseAttempt::Decline => None,
    };
    Ok(DefinitionTypeParam::new(
      inp.span_since_trimmed(&node_start),
      name,
      default,
    ))
  }
);

generic_parser!(
  /// Parses one nonempty angle-delimited GraphQLx definition generic list.
  ///
  /// `<>` is refused at its `>`, against a name, by `ty.rs`'s `refuse_empty_angles`.
  pub definition_type_generics,
  inp,
  DefinitionTypeGenerics<GraphqlxSlice<'inp, Src>>,
  token_bounds = [];
  {
    super::ty::refuse_empty_angles(inp, Expectation::Name)?;
    (|inp: &mut GraphqlxInput<'inp, '_, Src, Ctx>| definition_type_param(inp))
      .repeated_while::<_, U1>(decide_angle_member::<Src, Ctx>)
      .at_least(1)
      .delimited_by_angles()
      .collect_with(Vec::new())
      .spanned_trimmed()
      .parse_input(inp)
      .map(|Spanned { span, data }| DefinitionTypeGenerics::new(span, data))
  }
);

generic_parser!(
  /// Parses one committed GraphQLx extension generic argument.
  pub extension_type_param,
  inp,
  ExtensionTypeParam<GraphqlxSlice<'inp, Src>>,
  token_bounds = [];
  {
    let name = take_name(inp)?;
    Ok(ExtensionTypeParam::new(name.span(), name))
  }
);

generic_parser!(
  /// Parses one nonempty angle-delimited GraphQLx extension generic list.
  ///
  /// `<>` is refused at its `>`, against a name, by `ty.rs`'s `refuse_empty_angles`.
  pub extension_type_generics,
  inp,
  ExtensionTypeGenerics<GraphqlxSlice<'inp, Src>>,
  token_bounds = [];
  {
    super::ty::refuse_empty_angles(inp, Expectation::Name)?;
    (|inp: &mut GraphqlxInput<'inp, '_, Src, Ctx>| extension_type_param(inp))
      .repeated_while::<_, U1>(decide_angle_member::<Src, Ctx>)
      .at_least(1)
      .delimited_by_angles()
      .collect_with(Vec::new())
      .spanned_trimmed()
      .parse_input(inp)
      .map(|Spanned { span, data }| ExtensionTypeGenerics::new(span, data))
  }
);

generic_parser!(
  /// Parses one nonempty angle-delimited GraphQLx executable generic list.
  ///
  /// `<>` is refused at its `>`, against a name, by `ty.rs`'s `refuse_empty_angles`.
  pub executable_definition_type_generics,
  inp,
  ExecutableDefinitionTypeGenerics<GraphqlxSlice<'inp, Src>>,
  token_bounds = [];
  {
    super::ty::refuse_empty_angles(inp, Expectation::Name)?;
    (|inp: &mut GraphqlxInput<'inp, '_, Src, Ctx>| take_name(inp))
      .repeated_while::<_, U1>(decide_angle_member::<Src, Ctx>)
      .at_least(1)
      .delimited_by_angles()
      .collect_with(Vec::new())
      .spanned_trimmed()
      .parse_input(inp)
      .map(|Spanned { span, data }| ExecutableDefinitionTypeGenerics::new(span, data))
  }
);

generic_parser!(
  /// Attempts a GraphQLx definition name without consuming on a non-name head.
  pub(crate) try_definition_name,
  inp,
  ParseAttempt<DefinitionName<GraphqlxSlice<'inp, Src>>>,
  token_bounds = [];
  {
    let name = match super::try_name(inp)? {
      ParseAttempt::Accept(name) => name,
      ParseAttempt::Decline => return Ok(ParseAttempt::Decline),
    };
    let generics = try_definition_type_generics(inp)?;
    let end = generics.as_ref().map_or_else(|| name.span().end(), |generics| generics.span().end());
    Ok(ParseAttempt::Accept(DefinitionName::new(
      SimpleSpan::new(name.span().start(), end),
      name,
      generics,
    )))
  }
);

generic_parser!(
  /// Parses a committed GraphQLx definition name with optional declared generic parameters.
  pub definition_name,
  inp,
  DefinitionName<GraphqlxSlice<'inp, Src>>,
  token_bounds = [];
  {
    match try_definition_name(inp)? {
      ParseAttempt::Accept(name) => Ok(name),
      ParseAttempt::Decline => expected_generic_phase(inp, Expectation::Name),
    }
  }
);

generic_parser!(
  /// Parses a GraphQLx extension path with optional generic arguments.
  pub extension_name,
  inp,
  ExtensionName<GraphqlxSlice<'inp, Src>>,
  token_bounds = [];
  {
    let node_start = inp.cursor_trimmed()?;
    let path = path(inp)?;
    let generics = try_extension_type_generics(inp)?;
    Ok(ExtensionName::new(inp.span_since_trimmed(&node_start), path, generics))
  }
);

/// `FragmentName : Name but not on`, checked without consuming the token.
///
/// The rejection is non-consuming so a surrounding production keeps the token for recovery or
/// dispatch, which is the vanilla dialect's `fragment_name` rule spelled for this grammar's
/// shape — see [`executable_definition_name`] for why the exclusion lives one level lower here.
fn refuse_fragment_name_on<'inp, Src, Ctx>(
  inp: &mut GraphqlxInput<'inp, '_, Src, Ctx>,
) -> Result<(), GraphqlxError<'inp, Src, Ctx>>
where
  Src: Source<usize> + ?Sized,
  GraphqlxSlice<'inp, Src>: Slice<'inp> + Clone + 'inp + crate::value::Leaf,
  GraphqlxToken<'inp, Src>: DowncastRef<ContextualKeyword>,
  GraphqlxLexer<'inp, Src>: Lexer<
      'inp,
      Source = Src,
      Token = GraphqlxToken<'inp, Src>,
      Span = SimpleSpan,
      Offset = usize,
      State = smear_lexer::graphqlx::syntactic::SyntacticState,
    >,
  Ctx: ParseCtx<'inp, GraphqlxLexer<'inp, Src>, GraphQLx>,
  GraphqlxError<'inp, Src, Ctx>: From<DialectGraphqlxError<GraphqlxSlice<'inp, Src>>>,
{
  // `peek_head_map`, not a raw `peek`: a truncated window and a short document are the same bytes,
  // so a raw peek reports a scanner stop as an absent token — smear issue #177.
  let found = inp.peek_head_map(|token| {
    (
      keyword_of(token.data) == Some(ContextualKeyword::On),
      *token.span,
      token.data.kind(),
    )
  })?;
  match found {
    Some((true, span, kind)) => {
      Err(DialectGraphqlxError::unexpected_token(kind, Expectation::FragmentName, span).into())
    }
    _ => Ok(()),
  }
}

generic_parser!(
  /// Parses a GraphQLx executable definition name with optional generic names.
  ///
  /// # `Name` but not `on`, and why the exclusion is here
  ///
  /// This node **is** the fragment-name production: a fragment definition is the only executable
  /// definition whose name is an [`ExecutableDefinitionName`] — an operation's is a
  /// `DefinitionName` — and this is its only caller. So the draft's `FragmentName : Name but not
  /// on` has one home in this dialect, and it is a narrower one than the vanilla dialect's: there
  /// the name is a bare token of the definition and the exclusion has to sit in
  /// `fragment_definition` itself.
  ///
  /// **The rule arrived later than the dialect.** GraphQLx accepted `fragment on on T { f }` in
  /// both suites until al8n/smear#58, which is a parser defect rather than a dialect difference —
  /// found while deriving the projection's rule set from the grammar, because a projection's rules
  /// are the grammar's and the grammar was missing one.
  pub executable_definition_name,
  inp,
  ExecutableDefinitionName<GraphqlxSlice<'inp, Src>>,
  token_bounds = [+ DowncastRef<ContextualKeyword>];
  {
    let node_start = inp.cursor_trimmed()?;
    refuse_fragment_name_on(inp)?;
    let name = take_name(inp)?;
    let generics = try_executable_definition_type_generics(inp)?;
    Ok(ExecutableDefinitionName::new(
      inp.span_since_trimmed(&node_start),
      name,
      generics,
    ))
  }
);

generic_parser!(
  /// Parses a GraphQLx path followed by optional recursive type arguments.
  pub type_path,
  inp,
  TypePath<GraphqlxSlice<'inp, Src>>,
  token_bounds = [];
  {
    let node_start = inp.cursor_trimmed()?;
    let path = path(inp)?;
    let generics = try_type_generics(inp)?;
    Ok(TypePath::new(inp.span_since_trimmed(&node_start), path, generics))
  }
);

generic_parser!(
  /// Parses one committed GraphQLx `where` predicate.
  ///
  /// A predicate is `TypePath ':' TypePath ('&' TypePath)*`.
  pub where_predicate,
  inp,
  WherePredicate<GraphqlxSlice<'inp, Src>>,
  token_bounds = [];
  {
    let bounded_type = type_path(inp)?;
    where_predicate_after_type(bounded_type, inp)
  }
);

/// A `where` predicate behind its bounded type: the `:` and the bounds, `TypePath ('&'
/// TypePath)*`.
fn where_predicate_after_type<'inp, Src, Ctx>(
  bounded_type: TypePath<GraphqlxSlice<'inp, Src>>,
  inp: &mut GraphqlxInput<'inp, '_, Src, Ctx>,
) -> Result<WherePredicate<GraphqlxSlice<'inp, Src>>, GraphqlxError<'inp, Src, Ctx>>
where
  Src: Source<usize> + ?Sized,
  GraphqlxSlice<'inp, Src>: Slice<'inp> + Clone + 'inp + crate::value::Leaf,
  GraphqlxToken<'inp, Src>: Token<'inp, Kind = SyntacticTokenKind>,
  GraphqlxLexer<'inp, Src>: Lexer<
      'inp,
      Source = Src,
      Token = GraphqlxToken<'inp, Src>,
      Span = SimpleSpan,
      Offset = usize,
      State = smear_lexer::graphqlx::syntactic::SyntacticState,
    >,
  Ctx: ParseCtx<'inp, GraphqlxLexer<'inp, Src>, GraphQLx>,
  GraphqlxError<'inp, Src, Ctx>: From<DialectGraphqlxError<GraphqlxSlice<'inp, Src>>>,
{
  colon(inp)?;
  let first = type_path(inp)?;
  let bounds: Vec<TypePath<GraphqlxSlice<'inp, Src>>> = ampersand
    .ignore_then(type_path)
    .repeated_while::<_, U1>(decide_ampersand_tail::<Src, Ctx>)
    .collect_with(Vec::from([first]))
    .parse_input(inp)?;
  let end = bounds
    .last()
    .expect("where predicates contain their first bound")
    .span()
    .end();
  Ok(WherePredicate::new(
    SimpleSpan::new(bounded_type.span().start(), end),
    bounded_type,
    bounds,
  ))
}

/// Whether the `<` behind the name at the head closes, read as tokens, with no `:` behind its
/// `>`, so that the item behind the clause starts at the name: every `<` opens one more and every
/// `>` closes one, across the tokens a type's arguments are written with, names, `::`, a root's
/// sigils, `[`, `]` and `!`. Any other token, or the end of input, stands in no type's arguments,
/// and the item starts there. Read by an attempt that is always given back, so nothing is
/// consumed, and nothing it lexes is reported.
///
/// A lexical error or a stop the read meets is no token and no end of input: it answers `false`,
/// and the predicate read behind meets the error where it stands and reports it, as the read in
/// front of every other predicate does (Codex #323 R8). The lossless layer's `where_goes_on` reads
/// the same tokens the same way, so both layers decide a predicate behind an item's keyword alike,
/// and report the same first error.
fn angles_end_the_clause<'inp, Src, Ctx>(inp: &mut GraphqlxInput<'inp, '_, Src, Ctx>) -> bool
where
  Src: Source<usize> + ?Sized,
  GraphqlxSlice<'inp, Src>: Slice<'inp> + Clone + 'inp + crate::value::Leaf,
  GraphqlxToken<'inp, Src>: Token<'inp, Kind = SyntacticTokenKind>,
  GraphqlxLexer<'inp, Src>: Lexer<
      'inp,
      Source = Src,
      Token = GraphqlxToken<'inp, Src>,
      Span = SimpleSpan,
      Offset = usize,
      State = smear_lexer::graphqlx::syntactic::SyntacticState,
    >,
  Ctx: ParseCtx<'inp, GraphqlxLexer<'inp, Src>, GraphQLx>,
{
  let mut ends = false;
  inp.attempt(|inp| {
    ends = angles_ahead(inp) == Some(false);
    // Always given back: the answer leaves through `ends`.
    None::<()>
  });
  ends
}

/// [`angles_end_the_clause`]'s read, inside its attempt: the name at the head taken, then the
/// arguments from its `<`; `Some(true)` where their `>` has a `:` behind it, `Some(false)` where
/// anything else stands, the end of input among it, and `None` where a lexical error or a stop
/// ends the read.
fn angles_ahead<'inp, Src, Ctx>(inp: &mut GraphqlxInput<'inp, '_, Src, Ctx>) -> Option<bool>
where
  Src: Source<usize> + ?Sized,
  GraphqlxSlice<'inp, Src>: Slice<'inp> + Clone + 'inp + crate::value::Leaf,
  GraphqlxToken<'inp, Src>: Token<'inp, Kind = SyntacticTokenKind>,
  GraphqlxLexer<'inp, Src>: Lexer<
      'inp,
      Source = Src,
      Token = GraphqlxToken<'inp, Src>,
      Span = SimpleSpan,
      Offset = usize,
      State = smear_lexer::graphqlx::syntactic::SyntacticState,
    >,
  Ctx: ParseCtx<'inp, GraphqlxLexer<'inp, Src>, GraphQLx>,
{
  inp.try_expect_or_stop(|_| true).ok()?;
  let mut open = 0usize;
  loop {
    let Some(kind) = super::peek_kind(inp).ok()? else {
      return Some(false);
    };
    match kind {
      SyntacticTokenKind::LAngle => open += 1,
      SyntacticTokenKind::RAngle => {
        open = open.saturating_sub(1);
        if open == 0 {
          inp.try_expect_or_stop(|_| true).ok()??;
          return Some(super::peek_kind(inp).ok()? == Some(SyntacticTokenKind::Colon));
        }
      }
      SyntacticTokenKind::Identifier
      | SyntacticTokenKind::PathSeparator
      | SyntacticTokenKind::Tilde
      | SyntacticTokenKind::DotDot
      | SyntacticTokenKind::Caret
      | SyntacticTokenKind::LBracket
      | SyntacticTokenKind::RBracket
      | SyntacticTokenKind::Bang => {}
      _ => return Some(false),
    }
    inp.try_expect_or_stop(|_| true).ok()?;
  }
}

/// Enters a GraphQLx `where` clause after its keyword has been consumed.
///
/// This tail is shared by committed and optional callers, so accepting
/// `where` never requires a second classification of the same token.
/// `executable` says whether an executable definition may start behind the
/// definition the clause belongs to, which only then may begin at a name
/// spelled like its keyword with a `<` behind it.
pub(crate) fn where_clause_after_where<'inp, Src, Ctx>(
  where_span: SimpleSpan,
  inp: &mut GraphqlxInput<'inp, '_, Src, Ctx>,
  executable: bool,
) -> Result<WhereClause<GraphqlxSlice<'inp, Src>>, GraphqlxError<'inp, Src, Ctx>>
where
  Src: Source<usize> + ?Sized,
  GraphqlxSlice<'inp, Src>: Slice<'inp> + Clone + 'inp + crate::value::Leaf,
  GraphqlxToken<'inp, Src>: Token<'inp, Kind = SyntacticTokenKind> + DowncastRef<ContextualKeyword>,
  GraphqlxLexer<'inp, Src>: Lexer<
      'inp,
      Source = Src,
      Token = GraphqlxToken<'inp, Src>,
      Span = SimpleSpan,
      Offset = usize,
      State = smear_lexer::graphqlx::syntactic::SyntacticState,
    >,
  Ctx: ParseCtx<'inp, GraphqlxLexer<'inp, Src>, GraphQLx>,
  GraphqlxError<'inp, Src, Ctx>: From<DialectGraphqlxError<GraphqlxSlice<'inp, Src>>>,
{
  let mut predicates: Vec<WherePredicate<GraphqlxSlice<'inp, Src>>> =
    Vec::from([where_predicate(inp)?]);
  // Another predicate follows where the next two tokens open one: a name followed by `:` or `::`,
  // or a root's sigil followed by its `::`. A name followed by `<` heads a predicate whose type
  // takes arguments, read committed, so an error inside them is the clause's; but where an
  // executable definition may start behind the clause, an operation's or a fragment's keyword
  // followed by `<` may head it, `fragment<U> F`, and there the token behind the arguments
  // decides, read as tokens by `angles_end_the_clause`: a `:` or a lexical error a predicate's
  // (Codex #323 R5, R6, R8). Any other pair ends the clause, which has no terminator of its own.
  // The first token is read alone, and the second only behind one that may head a predicate, so
  // a token behind the clause's end is read by what reads there (Codex #323 R7).
  loop {
    let (first, keyword) = inp.peek_map::<U1, _, _>(|mut window| {
      window
        .pop_front()
        .map(|token| (token.token().kind(), keyword_of(token.token())))
        .unzip()
    })?;
    if !matches!(
      first,
      Some(
        SyntacticTokenKind::Identifier
          | SyntacticTokenKind::Tilde
          | SyntacticTokenKind::Caret
          | SyntacticTokenKind::DotDot
      )
    ) {
      break;
    }
    let second = inp.peek_map::<U2, _, _>(|mut window| {
      window.pop_front()?;
      window.pop_front().map(|token| token.token().kind())
    })?;
    let keyword = keyword.flatten();
    match (first, second) {
      (
        Some(SyntacticTokenKind::Identifier),
        Some(SyntacticTokenKind::Colon | SyntacticTokenKind::PathSeparator),
      )
      | (
        Some(SyntacticTokenKind::Tilde | SyntacticTokenKind::Caret | SyntacticTokenKind::DotDot),
        Some(SyntacticTokenKind::PathSeparator),
      ) => predicates.push(where_predicate(inp)?),
      (Some(SyntacticTokenKind::Identifier), Some(SyntacticTokenKind::LAngle)) => {
        if executable
          && crate::graphqlx::heads_an_item_with_angles(keyword)
          && angles_end_the_clause(inp)
        {
          break;
        }
        predicates.push(where_predicate(inp)?);
      }
      _ => break,
    }
  }
  let end = predicates
    .last()
    .expect("a GraphQLx where clause has one predicate")
    .span()
    .end();
  Ok(WhereClause::new(
    SimpleSpan::new(where_span.start(), end),
    predicates,
  ))
}

generic_parser!(
  /// Attempts a GraphQLx `where` clause without consuming on a non-`where` head.
  pub(crate) try_where_clause,
  inp,
  ParseAttempt<WhereClause<GraphqlxSlice<'inp, Src>>>,
  token_bounds = [+ DowncastRef<ContextualKeyword>];
  {
    match try_where(inp)? {
      ParseAttempt::Accept(where_span) => {
        where_clause_after_where(where_span, inp, true).map(ParseAttempt::Accept)
      }
      ParseAttempt::Decline => Ok(ParseAttempt::Decline),
    }
  }
);

/// Whether a `where` stands at the head, which nothing consumes: a clause no members precede is
/// refused at its keyword, as the lossless layer refuses it (Codex #323 R10).
pub(crate) fn at_where<'inp, Src, Ctx>(
  inp: &mut GraphqlxInput<'inp, '_, Src, Ctx>,
) -> Result<bool, GraphqlxError<'inp, Src, Ctx>>
where
  Src: Source<usize> + ?Sized,
  GraphqlxSlice<'inp, Src>: Slice<'inp> + Clone + 'inp + crate::value::Leaf,
  GraphqlxToken<'inp, Src>: DowncastRef<ContextualKeyword>,
  GraphqlxLexer<'inp, Src>: Lexer<
      'inp,
      Source = Src,
      Token = GraphqlxToken<'inp, Src>,
      Span = SimpleSpan,
      Offset = usize,
      State = smear_lexer::graphqlx::syntactic::SyntacticState,
    >,
  Ctx: ParseCtx<'inp, GraphqlxLexer<'inp, Src>, GraphQLx>,
  GraphqlxError<'inp, Src, Ctx>: From<DialectGraphqlxError<GraphqlxSlice<'inp, Src>>>,
{
  Ok(
    inp
      .peek_head_map(|token| keyword_of(token.data) == Some(ContextualKeyword::Where))?
      .unwrap_or(false),
  )
}

/// [`try_where_clause`] on a type-system definition, `QUERIES` saying whether an executable
/// definition may start behind it, as it says of a query: at a mixed root outside a module's
/// body. Where none may, a name spelled like an operation's or a fragment's keyword with a `<`
/// behind it heads a predicate, read directly (Codex #323 R8).
pub(crate) fn try_where_clause_before<'inp, Src, Ctx, const QUERIES: bool>(
  inp: &mut GraphqlxInput<'inp, '_, Src, Ctx>,
) -> Result<ParseAttempt<WhereClause<GraphqlxSlice<'inp, Src>>>, GraphqlxError<'inp, Src, Ctx>>
where
  Src: Source<usize> + ?Sized,
  GraphqlxSlice<'inp, Src>: Slice<'inp> + Clone + 'inp + crate::value::Leaf,
  GraphqlxToken<'inp, Src>: Token<'inp, Kind = SyntacticTokenKind> + DowncastRef<ContextualKeyword>,
  GraphqlxLexer<'inp, Src>: Lexer<
      'inp,
      Source = Src,
      Token = GraphqlxToken<'inp, Src>,
      Span = SimpleSpan,
      Offset = usize,
      State = smear_lexer::graphqlx::syntactic::SyntacticState,
    >,
  Ctx: ParseCtx<'inp, GraphqlxLexer<'inp, Src>, GraphQLx>,
  GraphqlxError<'inp, Src, Ctx>: From<DialectGraphqlxError<GraphqlxSlice<'inp, Src>>>,
{
  match try_where(inp)? {
    ParseAttempt::Accept(where_span) => {
      where_clause_after_where(where_span, inp, QUERIES).map(ParseAttempt::Accept)
    }
    ParseAttempt::Decline => Ok(ParseAttempt::Decline),
  }
}

generic_parser!(
  /// Parses a committed GraphQLx `where` clause with one or more predicates.
  ///
  /// Continuation recognizes only a structural type-path prefix before parsing,
  /// leaving the next ordinary definition untouched.
  pub where_clause,
  inp,
  WhereClause<GraphqlxSlice<'inp, Src>>,
  token_bounds = [+ DowncastRef<ContextualKeyword>];
  {
    match try_where_clause(inp)? {
      ParseAttempt::Accept(where_clause) => Ok(where_clause),
      ParseAttempt::Decline => expected_generic_phase(inp, Expectation::Keyword("where")),
    }
  }
);

macro_rules! impl_generic_api {
  (
    $(#[$meta:meta])* $slice:ident, $node:ty, $parser:ident;
    token_bounds = [$($token_bounds:tt)*];
  ) => {
    impl<$slice> $node {
      $(#[$meta])*
      ///
      /// The lexer source is inferred from `inp`.
      pub fn graphqlx<'inp, Src, Ctx>(
        inp: &mut GraphqlxInput<'inp, '_, Src, Ctx>,
      ) -> Result<Self, GraphqlxError<'inp, Src, Ctx>>
      where
        Src: Source<usize, Slice<'inp> = $slice> + ?Sized,
        $slice: Slice<'inp> + Clone + 'inp + $crate::value::Leaf,
        GraphqlxToken<'inp, Src>: Token<'inp, Kind = SyntacticTokenKind> $($token_bounds)*,
        GraphqlxLexer<'inp, Src>: Lexer<
          'inp,
          Source = Src,
          Token = GraphqlxToken<'inp, Src>,
          Span = SimpleSpan,
          Offset = usize,
          State = smear_lexer::graphqlx::syntactic::SyntacticState,
        >,
        Ctx: ParseCtx<'inp, GraphqlxLexer<'inp, Src>, GraphQLx>,
        GraphqlxError<'inp, Src, Ctx>: From<DialectGraphqlxError<$slice>>,
      {
        $parser(inp)
      }
    }
  };
}

impl_generic_api!(
  /// Parses one committed GraphQLx definition generic parameter.
  S,
  DefinitionTypeParam<S>,
  definition_type_param;
  token_bounds = [];
);
impl_generic_api!(
  /// Parses one nonempty angle-delimited GraphQLx definition generic list.
  S,
  DefinitionTypeGenerics<S>,
  definition_type_generics;
  token_bounds = [];
);
impl_generic_api!(
  /// Parses one committed GraphQLx extension generic argument.
  S,
  ExtensionTypeParam<S>,
  extension_type_param;
  token_bounds = [];
);
impl_generic_api!(
  /// Parses one nonempty angle-delimited GraphQLx extension generic list.
  S,
  ExtensionTypeGenerics<S>,
  extension_type_generics;
  token_bounds = [];
);
impl_generic_api!(
  /// Parses one nonempty angle-delimited GraphQLx executable generic list.
  S,
  ExecutableDefinitionTypeGenerics<S>,
  executable_definition_type_generics;
  token_bounds = [];
);
impl_generic_api!(
  /// Parses a GraphQLx definition name with optional declared generic parameters.
  S,
  DefinitionName<S>,
  definition_name;
  token_bounds = [];
);
impl_generic_api!(
  /// Parses a GraphQLx extension path with optional generic arguments.
  S,
  ExtensionName<S>,
  extension_name;
  token_bounds = [];
);
impl_generic_api!(
  /// Parses a GraphQLx executable definition name with optional generic names.
  S,
  ExecutableDefinitionName<S>,
  executable_definition_name;
  token_bounds = [+ DowncastRef<ContextualKeyword>];
);
impl_generic_api!(
  /// Parses a GraphQLx path followed by optional recursive type arguments.
  S,
  TypePath<S>,
  type_path;
  token_bounds = [];
);
impl_generic_api!(
  /// Parses one committed GraphQLx `where` predicate.
  S,
  WherePredicate<S>,
  where_predicate;
  token_bounds = [];
);
impl_generic_api!(
  /// Parses one committed GraphQLx `where` clause.
  S,
  WhereClause<S>,
  where_clause;
  token_bounds = [+ DowncastRef<ContextualKeyword>];
);

#[cfg(test)]
mod tests;
