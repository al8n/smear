//! GraphQLx executable and constant directive productions.
//!
//! Directives commit after `@`; their names are generic-capable GraphQLx type
//! paths. Absent directive runs leave input untouched and return a zero-width
//! empty collection. Empty argument lists are represented as `None` on the
//! containing directive while still contributing to its span.
//! GraphQLx extends the directive name from GraphQL's name to a generic-capable
//! type path and admits GraphQLx input values in arguments.
//!
//! See the [GraphQL Directives specification](https://spec.graphql.org/draft/#sec-Language.Directives).

use std::vec::Vec;

use tokora::{
  Lexer, ParseAttempt, ParseInput, SimpleSpan, Slice, Source, Token, punct::At, span::Spanned,
  utils::DowncastRef,
};

use smear_lexer::graphqlx::{ContextualKeyword, syntactic::SyntacticTokenKind};

use super::{
  GraphqlxError, GraphqlxInput, GraphqlxLexer, GraphqlxSlice, GraphqlxToken,
  argument::{arguments, const_arguments, schema_arguments},
  path_after_first, path_root, try_name,
  ty::try_type_generics,
  unexpected_here,
};
use crate::{
  combinator::old::{FromExpressionRefusals, ParseCtx, try_at},
  graphqlx::{
    GraphQLx,
    ast::{ConstDirective, ConstDirectives, Directive, Directives, TypePath},
    error::{Expectation, GraphqlxError as DialectGraphqlxError},
  },
};

macro_rules! directive_parser {
  (
    $(#[$meta:meta])* $visibility:vis $name:ident, $input:ident, $output:ty;
    $body:block
  ) => {
    directive_parser!(@impl [] $(#[$meta])* $visibility $name, $input, $output; $body);
  };
  // A production that can reach a `const { … }` block, whose expression tokora's flat driver
  // reads: its error converts the driver's four refusals too.
  (
    @expressions $(#[$meta:meta])* $visibility:vis $name:ident, $input:ident, $output:ty;
    $body:block
  ) => {
    directive_parser!(
      @impl [GraphqlxError<'inp, Src, Ctx>: FromExpressionRefusals<GraphQLx>,]
      $(#[$meta])* $visibility $name, $input, $output; $body
    );
  };
  (
    @impl [$($bounds:tt)*]
    $(#[$meta:meta])* $visibility:vis $name:ident, $input:ident, $output:ty;
    $body:block
  ) => {
    $(#[$meta])*
    $visibility fn $name<'inp, Src, Ctx>(
      $input: &mut GraphqlxInput<'inp, '_, Src, Ctx>,
    ) -> Result<$output, GraphqlxError<'inp, Src, Ctx>>
    where
      Src: Source<usize> + ?Sized,
      GraphqlxSlice<'inp, Src>: Slice<'inp> + Clone + 'inp + crate::value::Leaf,
      <GraphqlxSlice<'inp, Src> as Slice<'inp>>::Char: tokora::utils::IsAsciiChar,
      GraphqlxToken<'inp, Src>: Token<'inp, Kind = SyntacticTokenKind>
        + DowncastRef<ContextualKeyword>,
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
      $($bounds)*
    $body
  };
}

fn take_at<'inp, Src, Ctx>(
  inp: &mut GraphqlxInput<'inp, '_, Src, Ctx>,
) -> Result<At<SimpleSpan, (), GraphQLx>, GraphqlxError<'inp, Src, Ctx>>
where
  Src: Source<usize> + ?Sized,
  GraphqlxSlice<'inp, Src>: Slice<'inp> + Clone + 'inp + crate::value::Leaf,
  <GraphqlxSlice<'inp, Src> as Slice<'inp>>::Char: tokora::utils::IsAsciiChar,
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
  match try_at(inp)? {
    ParseAttempt::Accept(at) => Ok(at),
    ParseAttempt::Decline => unexpected_here(inp, Expectation::At),
  }
}

fn take_directive_type_path<'inp, Src, Ctx>(
  inp: &mut GraphqlxInput<'inp, '_, Src, Ctx>,
) -> Result<TypePath<GraphqlxSlice<'inp, Src>>, GraphqlxError<'inp, Src, Ctx>>
where
  Src: Source<usize> + ?Sized,
  GraphqlxSlice<'inp, Src>: Slice<'inp> + Clone + 'inp + crate::value::Leaf,
  <GraphqlxSlice<'inp, Src> as Slice<'inp>>::Char: tokora::utils::IsAsciiChar,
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
  // The root, if one is written; a `::` here is refused, since it roots nothing.
  let root = path_root(inp)?;
  let first = match try_name(inp)? {
    ParseAttempt::Accept(name) => name,
    ParseAttempt::Decline => return unexpected_here(inp, Expectation::Path),
  };
  // Already the first token's start — the root's first token when the path has a root, the
  // leading segment otherwise — so this is tokora's `InputRef::cursor_trimmed` by another route,
  // with no second peek. The span below is `InputRef::span_since_trimmed` from that start, clamp
  // included: the path consumed `first`, so the end never falls behind `start`, and `max` keeps
  // the span from inverting regardless.
  let start = root
    .span()
    .map_or_else(|| first.span().start(), |span| span.start());
  let path = path_after_first(start, first, root, inp)?;
  let generics = try_type_generics(inp)?;
  Ok(TypePath::new(
    SimpleSpan::new(start, inp.span().end().max(start)),
    path,
    generics,
  ))
}

fn directive_after_at<'inp, Src, Ctx>(
  inp: &mut GraphqlxInput<'inp, '_, Src, Ctx>,
  start: usize,
) -> Result<Directive<GraphqlxSlice<'inp, Src>>, GraphqlxError<'inp, Src, Ctx>>
where
  Src: Source<usize> + ?Sized,
  GraphqlxSlice<'inp, Src>: Slice<'inp> + Clone + 'inp + crate::value::Leaf,
  <GraphqlxSlice<'inp, Src> as Slice<'inp>>::Char: tokora::utils::IsAsciiChar,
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
  take_directive_type_path
    .then(arguments)
    .spanned_trimmed()
    .map(
      |Spanned {
         span,
         data: (name, arguments),
       }| {
        Directive::new(
          SimpleSpan::new(start, span.end()),
          name,
          (!arguments.arguments().is_empty()).then_some(arguments),
        )
      },
    )
    .parse_input(inp)
}

/// A constant directive after its `@`, its arguments read by an executable document's constant
/// grammar, or by a schema position's when `SCHEMA` holds.
fn const_directive_after_at<'inp, Src, Ctx, const SCHEMA: bool>(
  inp: &mut GraphqlxInput<'inp, '_, Src, Ctx>,
  start: usize,
) -> Result<ConstDirective<GraphqlxSlice<'inp, Src>>, GraphqlxError<'inp, Src, Ctx>>
where
  Src: Source<usize> + ?Sized,
  GraphqlxSlice<'inp, Src>: Slice<'inp> + Clone + 'inp + crate::value::Leaf,
  <GraphqlxSlice<'inp, Src> as Slice<'inp>>::Char: tokora::utils::IsAsciiChar,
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
  GraphqlxError<'inp, Src, Ctx>: FromExpressionRefusals<GraphQLx>,
{
  take_directive_type_path
    .then(|inp: &mut GraphqlxInput<'inp, '_, Src, Ctx>| {
      if SCHEMA {
        schema_arguments(inp)
      } else {
        const_arguments(inp)
      }
    })
    .spanned_trimmed()
    .map(
      |Spanned {
         span,
         data: (name, arguments),
       }| {
        ConstDirective::new(
          SimpleSpan::new(start, span.end()),
          name,
          (!arguments.arguments().is_empty()).then_some(arguments),
        )
      },
    )
    .parse_input(inp)
}

/// Parses a directive run after its first `@` has already been consumed.
pub(super) fn directives_after_at<'inp, Src, Ctx>(
  inp: &mut GraphqlxInput<'inp, '_, Src, Ctx>,
  first_at: At<SimpleSpan, (), GraphQLx>,
) -> Result<Directives<GraphqlxSlice<'inp, Src>>, GraphqlxError<'inp, Src, Ctx>>
where
  Src: Source<usize> + ?Sized,
  GraphqlxSlice<'inp, Src>: Slice<'inp> + Clone + 'inp + crate::value::Leaf,
  <GraphqlxSlice<'inp, Src> as Slice<'inp>>::Char: tokora::utils::IsAsciiChar,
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
  let start = first_at.span().start();
  let mut parsed = Vec::from([directive_after_at(inp, start)?]);
  while let ParseAttempt::Accept(at) = try_at(inp)? {
    parsed.push(directive_after_at(inp, at.span().start())?);
  }
  let end = parsed
    .last()
    .expect("a directive run always contains its first directive")
    .span()
    .end();
  Ok(Directives::new(SimpleSpan::new(start, end), parsed))
}

/// A constant directive run after its first `@`, each directive read as
/// `const_directive_after_at` reads it under the same `SCHEMA`.
fn const_directives_after_at<'inp, Src, Ctx, const SCHEMA: bool>(
  inp: &mut GraphqlxInput<'inp, '_, Src, Ctx>,
  first_at: At<SimpleSpan, (), GraphQLx>,
) -> Result<ConstDirectives<GraphqlxSlice<'inp, Src>>, GraphqlxError<'inp, Src, Ctx>>
where
  Src: Source<usize> + ?Sized,
  GraphqlxSlice<'inp, Src>: Slice<'inp> + Clone + 'inp + crate::value::Leaf,
  <GraphqlxSlice<'inp, Src> as Slice<'inp>>::Char: tokora::utils::IsAsciiChar,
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
  GraphqlxError<'inp, Src, Ctx>: FromExpressionRefusals<GraphQLx>,
{
  let start = first_at.span().start();
  let mut parsed = Vec::from([const_directive_after_at::<Src, Ctx, SCHEMA>(inp, start)?]);
  while let ParseAttempt::Accept(at) = try_at(inp)? {
    parsed.push(const_directive_after_at::<Src, Ctx, SCHEMA>(
      inp,
      at.span().start(),
    )?);
  }
  let end = parsed
    .last()
    .expect("a directive run always contains its first directive")
    .span()
    .end();
  Ok(ConstDirectives::new(SimpleSpan::new(start, end), parsed))
}

directive_parser!(
  /// Parses one committed executable GraphQLx `Directive` production.
  ///
  /// Its `@` and optional-argument structure follows GraphQL. GraphQLx extends
  /// the directive name to a generic-capable type path and permits GraphQLx
  /// input values in arguments.
  ///
  /// See the [GraphQL Directives specification](https://spec.graphql.org/draft/#sec-Language.Directives).
  pub directive,
  inp,
  Directive<GraphqlxSlice<'inp, Src>>;
  {
    let at = take_at(inp)?;
    directive_after_at(inp, at.span().start())
  }
);

directive_parser!(
  @expressions
  /// Parses one committed constant GraphQLx `Directive` production.
  ///
  /// This has the GraphQL directive shape, with GraphQLx type paths for names
  /// and GraphQLx constant input values in arguments.
  ///
  /// See the [GraphQL Directives specification](https://spec.graphql.org/draft/#sec-Language.Directives).
  pub const_directive,
  inp,
  ConstDirective<GraphqlxSlice<'inp, Src>>;
  {
    let at = take_at(inp)?;
    const_directive_after_at::<Src, Ctx, false>(inp, at.span().start())
  }
);

directive_parser!(
  /// Parses an executable GraphQLx `Directives` collection.
  ///
  /// If `@` is absent, this returns an empty zero-width collection without
  /// consuming input. Once a directive head begins, every following `@` is
  /// committed to a complete directive.
  ///
  /// See the [GraphQL Directives specification](https://spec.graphql.org/draft/#sec-Language.Directives).
  pub directives,
  inp,
  Directives<GraphqlxSlice<'inp, Src>>;
  {
    // The **committed** end, not `inp.offset()`: `offset()` reports the end of the newest *lexed*
    // token, so a caller that left a peek in the cache would anchor this absent collection past
    // the token that follows it. See tokora's `InputRef::span_since_trimmed`.
    let start = inp.span().end();
    match try_at(inp)? {
      ParseAttempt::Accept(at) => directives_after_at(inp, at),
      ParseAttempt::Decline => Ok(Directives::new(SimpleSpan::new(start, start), Vec::new())),
    }
  }
);

directive_parser!(
  @expressions
  /// Parses a constant GraphQLx `Directives` collection.
  ///
  /// If `@` is absent, this returns an empty zero-width collection without
  /// consuming input. Once a directive head begins, every following `@` is
  /// committed to a complete directive and variables are rejected in arguments.
  ///
  /// See the [GraphQL Directives specification](https://spec.graphql.org/draft/#sec-Language.Directives).
  pub const_directives,
  inp,
  ConstDirectives<GraphqlxSlice<'inp, Src>>;
  {
    // The **committed** end, not `inp.offset()`: `offset()` reports the end of the newest *lexed*
    // token, so a caller that left a peek in the cache would anchor this absent collection past
    // the token that follows it. See tokora's `InputRef::span_since_trimmed`.
    let start = inp.span().end();
    match try_at(inp)? {
      ParseAttempt::Accept(at) => const_directives_after_at::<Src, Ctx, false>(inp, at),
      ParseAttempt::Decline => Ok(ConstDirectives::new(
        SimpleSpan::new(start, start),
        Vec::new(),
      )),
    }
  }
);

/// Parses one committed GraphQLx `Directive` production in a schema position: a directive that a
/// type-system definition or extension applies.
///
/// Every directive [`const_directive`] reads is one here, and its arguments are
/// [`schema_arguments`].
pub fn schema_directive<'inp, Src, Ctx>(
  inp: &mut GraphqlxInput<'inp, '_, Src, Ctx>,
) -> Result<ConstDirective<GraphqlxSlice<'inp, Src>>, GraphqlxError<'inp, Src, Ctx>>
where
  Src: Source<usize> + ?Sized,
  GraphqlxSlice<'inp, Src>: Slice<'inp> + Clone + 'inp + crate::value::Leaf,
  <GraphqlxSlice<'inp, Src> as Slice<'inp>>::Char: tokora::utils::IsAsciiChar,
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
  GraphqlxError<'inp, Src, Ctx>: FromExpressionRefusals<GraphQLx>,
{
  let at = take_at(inp)?;
  const_directive_after_at::<Src, Ctx, true>(inp, at.span().start())
}

/// Parses a GraphQLx `Directives` collection in a schema position: the directives a type-system
/// definition or extension applies.
///
/// If `@` is absent, this returns an empty zero-width collection without consuming input. Every
/// collection [`const_directives`] reads is one here, and each directive is a
/// [`schema_directive`].
pub fn schema_directives<'inp, Src, Ctx>(
  inp: &mut GraphqlxInput<'inp, '_, Src, Ctx>,
) -> Result<ConstDirectives<GraphqlxSlice<'inp, Src>>, GraphqlxError<'inp, Src, Ctx>>
where
  Src: Source<usize> + ?Sized,
  GraphqlxSlice<'inp, Src>: Slice<'inp> + Clone + 'inp + crate::value::Leaf,
  <GraphqlxSlice<'inp, Src> as Slice<'inp>>::Char: tokora::utils::IsAsciiChar,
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
  GraphqlxError<'inp, Src, Ctx>: FromExpressionRefusals<GraphQLx>,
{
  // The committed end, as `const_directives` takes it.
  let start = inp.span().end();
  match try_at(inp)? {
    ParseAttempt::Accept(at) => const_directives_after_at::<Src, Ctx, true>(inp, at),
    ParseAttempt::Decline => Ok(ConstDirectives::new(
      SimpleSpan::new(start, start),
      Vec::new(),
    )),
  }
}

macro_rules! impl_directive_api {
  (
    $(#[$meta:meta])* $slice:ident, $node:ty, $parser:ident;
  ) => {
    impl_directive_api!(@impl graphqlx []; $(#[$meta])* $slice, $node, $parser;);
  };
  // A production that can reach a `const { … }` block: its error converts the four refusals of the
  // block's expression driver too.
  (
    @expressions $(#[$meta:meta])* $slice:ident, $node:ty, $parser:ident;
  ) => {
    impl_directive_api!(
      @impl graphqlx [GraphqlxError<'inp, Src, Ctx>: FromExpressionRefusals<GraphQLx>,];
      $(#[$meta])* $slice, $node, $parser;
    );
  };
  // A schema position's twin, under the method name the invocation gives, which can reach a block.
  (
    $(#[$meta:meta])* $slice:ident, $node:ty, $parser:ident as $method:ident;
  ) => {
    impl_directive_api!(
      @impl $method [GraphqlxError<'inp, Src, Ctx>: FromExpressionRefusals<GraphQLx>,];
      $(#[$meta])* $slice, $node, $parser;
    );
  };
  (
    @impl $method:ident [$($bounds:tt)*]; $(#[$meta:meta])* $slice:ident, $node:ty, $parser:ident;
  ) => {
    impl<$slice> $node {
      $(#[$meta])*
      ///
      /// The lexer source is inferred from `inp`.
      pub fn $method<'inp, Src, Ctx>(
        inp: &mut GraphqlxInput<'inp, '_, Src, Ctx>,
      ) -> Result<Self, GraphqlxError<'inp, Src, Ctx>>
      where
        Src: Source<usize, Slice<'inp> = $slice> + ?Sized,
        $slice: Slice<'inp> + Clone + 'inp + $crate::value::Leaf,
        <$slice as Slice<'inp>>::Char: tokora::utils::IsAsciiChar,
        GraphqlxToken<'inp, Src>: Token<'inp, Kind = SyntacticTokenKind>
          + DowncastRef<ContextualKeyword>,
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
        $($bounds)*
      {
        $parser(inp)
      }
    }
  };
}

impl_directive_api!(
  /// Parses one committed executable GraphQLx directive.
  ///
  /// GraphQLx extends directive names to generic-capable type paths and admits
  /// extended input values in arguments.
  ///
  /// See [`directive`] and the [GraphQL Directives specification](https://spec.graphql.org/draft/#sec-Language.Directives).
  S,
  Directive<S>,
  directive;
);
impl_directive_api!(
  @expressions
  /// Parses one committed constant GraphQLx directive.
  ///
  /// GraphQLx extends directive names to generic-capable type paths and admits
  /// extended constant input values in arguments.
  ///
  /// See [`const_directive`] and the [GraphQL Directives specification](https://spec.graphql.org/draft/#sec-Language.Directives).
  S,
  ConstDirective<S>,
  const_directive;
);
impl_directive_api!(
  /// Parses executable GraphQLx directives, returning an empty zero-width list
  /// without consuming input when `@` is absent.
  ///
  /// Each directive uses GraphQLx's generic-capable type-path name.
  ///
  /// See [`directives`] and the [GraphQL Directives specification](https://spec.graphql.org/draft/#sec-Language.Directives).
  S,
  Directives<S>,
  directives;
);
impl_directive_api!(
  @expressions
  /// Parses constant GraphQLx directives, returning an empty zero-width list
  /// without consuming input when `@` is absent.
  ///
  /// Each directive uses GraphQLx's generic-capable type-path name.
  ///
  /// See [`const_directives`] and the [GraphQL Directives specification](https://spec.graphql.org/draft/#sec-Language.Directives).
  S,
  ConstDirectives<S>,
  const_directives;
);
impl_directive_api!(
  /// Parses one committed GraphQLx directive in a schema position.
  ///
  /// See [`schema_directive`] and the [GraphQL Directives specification](https://spec.graphql.org/draft/#sec-Language.Directives).
  S,
  ConstDirective<S>,
  schema_directive as graphqlx_schema;
);
impl_directive_api!(
  /// Parses GraphQLx directives in a schema position, returning an empty zero-width list without
  /// consuming input when `@` is absent.
  ///
  /// See [`schema_directives`] and the [GraphQL Directives specification](https://spec.graphql.org/draft/#sec-Language.Directives).
  S,
  ConstDirectives<S>,
  schema_directives as graphqlx_schema;
);

#[cfg(test)]
mod tests;
