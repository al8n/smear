//! GraphQLx recursive type-reference productions.
//!
//! GraphQLx extends GraphQL's named/list references with paths and generic
//! type arguments. A trailing `!` is folded into the node it immediately
//! follows.
//!
//! See the [GraphQL Type References specification](https://spec.graphql.org/draft/#sec-Type-References).

use std::vec::Vec;
use tokora::{
  Accumulator, Action, EmitterView, Lexer, ParseAttempt, ParseInput, ParseTokenChoice, SimpleSpan,
  Slice, Source, Token, TryParseInput,
  cache::{Peeked, PeekedTokenExt},
  span::Spanned,
  utils::{
    IntoComponents,
    typenum::{U1, U2},
  },
};

use smear_lexer::graphqlx::syntactic::SyntacticTokenKind;

use super::{
  GraphqlxError, GraphqlxInput, GraphqlxLexer, GraphqlxSlice, GraphqlxToken,
  leading_path_separator, path, path_after_first, peek_kind, unexpected_here,
};
use crate::{
  combinator::{ParseCtx, try_bang},
  graphqlx::{
    GraphQLx,
    ast::{DefinitionTypePath, Nest, Type, TypeGenerics, TypeGenericsComponents},
    error::{Expectation, GraphqlxError as DialectGraphqlxError},
  },
};

enum TypeCore<S> {
  Path(PathCore<S>),
  List(Type<S>),
}

/// A path and the generic arguments after it, before the span and `!` that finish the type:
/// [`TypeCore::Path`]'s payload.
struct PathCore<S> {
  /// The namespaced path.
  path: super::ast::Path<S>,
  /// The optional generic arguments.
  generics: Option<TypeGenerics<S>>,
}

/// A type's heads: a path's name or root sigil, or a list's `[`. A `::` starts no path, so it is
/// not one.
fn type_head_kind(kind: SyntacticTokenKind) -> bool {
  matches!(
    kind,
    SyntacticTokenKind::Identifier
      | SyntacticTokenKind::Tilde
      | SyntacticTokenKind::DotDot
      | SyntacticTokenKind::Caret
      | SyntacticTokenKind::LBracket
  )
}

fn decide_type_head<'inp, Src, Ctx>(
  mut peeked: Peeked<'_, 'inp, GraphqlxLexer<'inp, Src>, U1>,
  _: EmitterView<'_, 'inp, GraphqlxLexer<'inp, Src>, Ctx::Emitter, GraphQLx>,
) -> Result<Action, GraphqlxError<'inp, Src, Ctx>>
where
  Src: Source<usize> + ?Sized,
  GraphqlxSlice<'inp, Src>: Slice<'inp> + Clone + 'inp,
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
    Some(token) if type_head_kind(token.token().kind()) => Action::Continue,
    _ => Action::Stop,
  })
}

/// The delimiters of a list the grammar requires to hold something, for [`refuse_empty_delimited`].
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub(crate) enum Delimiters {
  /// `<` and `>`: the type arguments and the three parameter lists.
  Angles,
  /// `{` and `}`: a selection set, the bodies of the definitions, a use group.
  Braces,
  /// `(` and `)`: an arguments definition and a variables definition.
  Parens,
}

impl Delimiters {
  /// The kind of the token that opens the list.
  const fn opener(self) -> SyntacticTokenKind {
    match self {
      Self::Angles => SyntacticTokenKind::LAngle,
      Self::Braces => SyntacticTokenKind::LBrace,
      Self::Parens => SyntacticTokenKind::LParen,
    }
  }

  /// The kind of the token that closes the list.
  const fn closer(self) -> SyntacticTokenKind {
    match self {
      Self::Angles => SyntacticTokenKind::RAngle,
      Self::Braces => SyntacticTokenKind::RBrace,
      Self::Parens => SyntacticTokenKind::RParen,
    }
  }
}

/// Refuses a delimited list that holds nothing, `<>`, `{}` or `()`, at its closer: the unexpected
/// token against `expected`, which is what the lossless layer reports there, rather than the failed
/// minimum of the list's repetition (Codex #323 R15). Every GraphQLx list the grammar requires to
/// hold something asks it first: the angle lists, type arguments at every depth and the three
/// parameter lists, and the braces and parentheses of the selection sets, the definitions' bodies,
/// the arguments and variables definitions and the use groups. It reads the token at the head alone,
/// and the one behind it only where the head is the opener, the token the list reads next (Codex
/// #323 R7); it consumes nothing.
///
/// `expected` is what the list's first element would have been asked for, so the message is the one
/// a first element that is no element gets.
///
/// Out of line, so that the productions that recurse through it, a selection set and a type's
/// arguments, hold none of its peek windows in their own frames.
#[inline(never)]
pub(crate) fn refuse_empty_delimited<'inp, Src, Ctx>(
  inp: &mut GraphqlxInput<'inp, '_, Src, Ctx>,
  delimiters: Delimiters,
  expected: Expectation,
) -> Result<(), GraphqlxError<'inp, Src, Ctx>>
where
  Src: Source<usize> + ?Sized,
  GraphqlxSlice<'inp, Src>: Slice<'inp> + Clone + 'inp,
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
  let opener = delimiters.opener();
  let closer = delimiters.closer();
  let opens = inp.peek_map::<U1, _, _>(|mut window| {
    window
      .pop_front()
      .is_some_and(|token| token.token().kind() == opener)
  })?;
  if opens
    && let Some(span) = inp.peek_map::<U2, _, _>(|mut window| {
      window.pop_front()?;
      window
        .pop_front()
        .filter(|token| token.token().kind() == closer)
        .map(|token| *token.span())
    })?
  {
    return Err(DialectGraphqlxError::unexpected_token(closer, expected, span).into());
  }
  Ok(())
}

/// Refuses an angle-delimited list that holds nothing, `<>`, at its `>`: the unexpected token
/// against `expected`, which is what the lossless layer reports there, rather than the failed
/// minimum of the list's repetition. Every GraphQLx angle list asks it first, type arguments at
/// every depth and the three parameter lists. [`refuse_empty_delimited`] reads the head and the
/// token behind it; it consumes nothing.
pub(crate) fn refuse_empty_angles<'inp, Src, Ctx>(
  inp: &mut GraphqlxInput<'inp, '_, Src, Ctx>,
  expected: Expectation,
) -> Result<(), GraphqlxError<'inp, Src, Ctx>>
where
  Src: Source<usize> + ?Sized,
  GraphqlxSlice<'inp, Src>: Slice<'inp> + Clone + 'inp,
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
  refuse_empty_delimited(inp, Delimiters::Angles, expected)
}

/// Parses one nonempty angle-delimited GraphQLx type-argument list, refusing `<>` at its `>` by
/// [`refuse_empty_angles`].
///
/// This helper is shared by GraphQLx productions that attach optional type
/// arguments to a path, rather than duplicating recursive type parsing.
pub(crate) fn type_generics<'inp, Src, Ctx>(
  inp: &mut GraphqlxInput<'inp, '_, Src, Ctx>,
) -> Result<TypeGenerics<GraphqlxSlice<'inp, Src>>, GraphqlxError<'inp, Src, Ctx>>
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
  refuse_empty_angles(inp, Expectation::Type)?;
  (|inp: &mut GraphqlxInput<'inp, '_, Src, Ctx>| ty(inp))
    .repeated_while::<_, U1>(decide_type_head::<_, Ctx>)
    .at_least(1)
    .delimited_by_angles()
    .collect_with(Vec::new())
    .spanned_trimmed()
    .parse_input(inp)
    .map(|Spanned { span, data }| TypeGenerics::new(span, data))
}

fn decide_type_generics_opener<'inp, Src, Ctx>(
  mut peeked: Peeked<'_, 'inp, GraphqlxLexer<'inp, Src>, U1>,
  _: EmitterView<'_, 'inp, GraphqlxLexer<'inp, Src>, Ctx::Emitter, GraphQLx>,
) -> Result<Action, GraphqlxError<'inp, Src, Ctx>>
where
  Src: Source<usize> + ?Sized,
  GraphqlxSlice<'inp, Src>: Slice<'inp> + Clone + 'inp,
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
    Some(token) if matches!(token.token(), GraphqlxToken::<'inp, Src>::LAngle) => Action::Continue,
    _ => Action::Stop,
  })
}

/// Attempts an optional GraphQLx type-argument list without consuming when
/// the next token is not an opening angle bracket.
pub(crate) fn try_type_generics<'inp, Src, Ctx>(
  inp: &mut GraphqlxInput<'inp, '_, Src, Ctx>,
) -> Result<Option<TypeGenerics<GraphqlxSlice<'inp, Src>>>, GraphqlxError<'inp, Src, Ctx>>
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
  type_generics
    .peek_then_try::<_, U1>(decide_type_generics_opener::<Src, Ctx>)
    .try_parse_input(inp)
    .map(|attempt| match attempt {
      ParseAttempt::Accept(generics) => Some(generics),
      ParseAttempt::Decline => None,
    })
}

fn path_type_after_path<'inp, Src, Ctx>(
  path: super::ast::Path<GraphqlxSlice<'inp, Src>>,
  inp: &mut GraphqlxInput<'inp, '_, Src, Ctx>,
) -> Result<TypeCore<GraphqlxSlice<'inp, Src>>, GraphqlxError<'inp, Src, Ctx>>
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
  let generics = try_type_generics(inp)?;
  Ok(TypeCore::Path(PathCore { path, generics }))
}

fn list_type_core<'inp, Src, Ctx>(
  inp: &mut GraphqlxInput<'inp, '_, Src, Ctx>,
) -> Result<TypeCore<GraphqlxSlice<'inp, Src>>, GraphqlxError<'inp, Src, Ctx>>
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
  (|inp: &mut GraphqlxInput<'inp, '_, Src, Ctx>| ty(inp))
    .delimited_by_brackets()
    .parse_input(inp)
    .map(|delimited| TypeCore::List(delimited.into_data()))
}

/// Parses a committed recursive GraphQLx type reference.
///
/// GraphQLx retains GraphQL's named/list references and trailing `!`, while
/// extending named types to paths with optional type arguments.
///
/// See the [GraphQL Type References specification](https://spec.graphql.org/draft/#sec-Type-References).
pub fn ty<'inp, Src, Ctx>(
  inp: &mut GraphqlxInput<'inp, '_, Src, Ctx>,
) -> Result<Type<GraphqlxSlice<'inp, Src>>, GraphqlxError<'inp, Src, Ctx>>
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
  let node_start = inp.cursor_trimmed()?;
  let identifier_head =
    |Spanned { span, data: token }: Spanned<GraphqlxToken<'inp, Src>, SimpleSpan>,
     inp: &mut GraphqlxInput<'inp, '_, Src, Ctx>| match token {
      GraphqlxToken::<'inp, Src>::Identifier(source) => {
        let first = super::ast::Name::new(span, source);
        let path = path_after_first(span.start(), first, super::ast::PathRoot::Relative, inp)?;
        path_type_after_path(path, inp)
      }
      _ => unreachable!("fused GraphQLx type dispatch received a non-identifier token"),
    };
  let core = match (identifier_head,)
    .fused_dispatch_on_kind(&[SyntacticTokenKind::Identifier])
    .try_parse_input(inp)?
  {
    ParseAttempt::Accept(core) => core,
    ParseAttempt::Decline => match peek_kind(inp)? {
      Some(SyntacticTokenKind::LBracket) => list_type_core(inp)?,
      // A rooted path: `path` reads the root, then the names.
      Some(SyntacticTokenKind::Tilde | SyntacticTokenKind::DotDot | SyntacticTokenKind::Caret) => {
        path_type_after_path(path(inp)?, inp)?
      }
      Some(SyntacticTokenKind::PathSeparator) => return leading_path_separator(inp),
      _ => return unexpected_here(inp, Expectation::Type),
    },
  };
  let required = matches!(try_bang(inp)?, ParseAttempt::Accept(_));
  let span = inp.span_since_trimmed(&node_start);
  Ok(match core {
    TypeCore::Path(PathCore { path, generics }) => {
      // A path's arguments are the second way a GraphQLx type nests, so the list that closes the
      // cycle is the one `Nested` releases. Every other carrier that holds an argument list holds
      // a flat one, which is why the conversion is here rather than in `try_type_generics`.
      let generics = generics.map(|generics| {
        let TypeGenericsComponents { span, params } = generics.into_components();
        TypeGenerics::new(span, params.into())
      });
      Type::Path(DefinitionTypePath::new(span, path, generics, required))
    }
    TypeCore::List(element) => {
      Type::List(Nest::new(crate::ty::ListType::new(span, element, required)))
    }
  })
}

impl<S> Type<S> {
  /// Parses one committed GraphQLx type reference.
  ///
  /// The parser follows GraphQL's type-reference structure, extended with
  /// GraphQLx paths and generic type arguments.
  ///
  /// See [`ty`] and the [GraphQL Type References specification](https://spec.graphql.org/draft/#sec-Type-References).
  pub fn graphqlx<'inp, Src, Ctx>(
    inp: &mut GraphqlxInput<'inp, '_, Src, Ctx>,
  ) -> Result<Self, GraphqlxError<'inp, Src, Ctx>>
  where
    Src: Source<usize, Slice<'inp> = S> + ?Sized,
    S: Slice<'inp> + Clone + 'inp + crate::value::Leaf,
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
    GraphqlxError<'inp, Src, Ctx>: From<DialectGraphqlxError<S>>,
  {
    ty(inp)
  }
}
