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

/// Parses one nonempty angle-delimited GraphQLx type-argument list.
///
/// This helper is shared by GraphQLx productions that attach optional type
/// arguments to a path, rather than duplicating recursive type parsing.
///
/// Always inlined, as [`try_type_generics`], [`try_typed_form_generics`] and [`ty`] are: each only
/// names an instance of the generic cycle, and a call left in place would cost every type read
/// through it a call and a frame.
#[inline(always)]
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
  type_generics_in::<Src, Ctx, false>(inp)
}

/// [`type_generics`], and with `REFUSE_EMPTY` an argument list that holds no type refused at its
/// `>`, against a type, at this level and at every level its types nest: a typed form's arguments,
/// where the lossless layer refuses it there too. Every other type position reads the list as
/// before, and an empty one there is refused by the count.
fn type_generics_in<'inp, Src, Ctx, const REFUSE_EMPTY: bool>(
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
  if REFUSE_EMPTY
    && let Some(span) = inp.peek_map::<U2, _, _>(|mut window| {
      window
        .pop_front()
        .filter(|token| matches!(token.token(), GraphqlxToken::<'inp, Src>::LAngle))?;
      window
        .pop_front()
        .filter(|token| matches!(token.token(), GraphqlxToken::<'inp, Src>::RAngle))
        .map(|token| *token.span())
    })?
  {
    return Err(
      DialectGraphqlxError::unexpected_token(SyntacticTokenKind::RAngle, Expectation::Type, span)
        .into(),
    );
  }
  (|inp: &mut GraphqlxInput<'inp, '_, Src, Ctx>| ty_in::<Src, Ctx, REFUSE_EMPTY>(inp))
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
#[inline(always)]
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
  try_type_generics_in::<Src, Ctx, false>(inp)
}

/// A typed form's optional type arguments: [`try_type_generics`], with an argument list that holds
/// no type refused at its `>` at every level, as `type_generics_in` refuses it.
#[inline(always)]
pub(crate) fn try_typed_form_generics<'inp, Src, Ctx>(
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
  try_type_generics_in::<Src, Ctx, true>(inp)
}

fn try_type_generics_in<'inp, Src, Ctx, const REFUSE_EMPTY: bool>(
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
  type_generics_in::<Src, Ctx, REFUSE_EMPTY>
    .peek_then_try::<_, U1>(decide_type_generics_opener::<Src, Ctx>)
    .try_parse_input(inp)
    .map(|attempt| match attempt {
      ParseAttempt::Accept(generics) => Some(generics),
      ParseAttempt::Decline => None,
    })
}

fn path_type_after_path<'inp, Src, Ctx, const REFUSE_EMPTY: bool>(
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
  let generics = try_type_generics_in::<Src, Ctx, REFUSE_EMPTY>(inp)?;
  Ok(TypeCore::Path(PathCore { path, generics }))
}

fn list_type_core<'inp, Src, Ctx, const REFUSE_EMPTY: bool>(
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
  (|inp: &mut GraphqlxInput<'inp, '_, Src, Ctx>| ty_in::<Src, Ctx, REFUSE_EMPTY>(inp))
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
#[inline(always)]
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
  ty_in::<Src, Ctx, false>(inp)
}

/// [`ty`], with `REFUSE_EMPTY` handed to every type argument list it reads: see
/// `type_generics_in`.
fn ty_in<'inp, Src, Ctx, const REFUSE_EMPTY: bool>(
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
        path_type_after_path::<Src, Ctx, REFUSE_EMPTY>(path, inp)
      }
      _ => unreachable!("fused GraphQLx type dispatch received a non-identifier token"),
    };
  let core = match (identifier_head,)
    .fused_dispatch_on_kind(&[SyntacticTokenKind::Identifier])
    .try_parse_input(inp)?
  {
    ParseAttempt::Accept(core) => core,
    ParseAttempt::Decline => match peek_kind(inp)? {
      Some(SyntacticTokenKind::LBracket) => list_type_core::<Src, Ctx, REFUSE_EMPTY>(inp)?,
      // A rooted path: `path` reads the root, then the names.
      Some(SyntacticTokenKind::Tilde | SyntacticTokenKind::DotDot | SyntacticTokenKind::Caret) => {
        path_type_after_path::<Src, Ctx, REFUSE_EMPTY>(path(inp)?, inp)?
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
