//! Complete GraphQLx document productions.
//!
//! The document dispatcher classifies every top-level head once, then enters
//! the selected committed parser tail.  It combines GraphQL executable and
//! type-system definitions with GraphQLx `use` items, inline modules, generic
//! headers, rooted paths, `where` clauses, and type-system extensions.

use std::vec::Vec;

use smear_lexer::graphqlx::{ContextualKeyword, syntactic::SyntacticTokenKind};
use tokora::{
  Accumulator, Action, EmitterView, Lexer, ParseChoice, ParseInput, SimpleSpan, Slice, Source,
  Token,
  cache::Peeked,
  parse::Branch,
  span::Spanned,
  utils::{DowncastRef, typenum::U1},
};

use super::{
  GraphqlxError, GraphqlxInput, GraphqlxLexer, GraphqlxSlice, GraphqlxToken,
  definition::{
    const_item_after_keyword, mod_definition_after_keyword, type_system_definition_after_keyword,
    type_system_extension_after_extend,
  },
  executable::{ExecutableDefinitionHead, OperationHead, executable_definition_after_head},
  keyword_of, peek_kind, unexpected_here,
  use_tree::use_definition_after_keyword,
};
use crate::{
  combinator::{FromExpressionRefusals, ParseCtx},
  graphqlx::{
    GraphQLx,
    ast::{Definition, Described, Document, DocumentItem, StringValue},
    error::{Expectation, GraphqlxError as DialectGraphqlxError},
  },
};

// Every production of a complete document can reach a `const { … }` block, through a definition's
// constant positions or a variable's default, so each error converts the four refusals of the
// block's expression driver too.
macro_rules! document_parser {
  ($(#[$meta:meta])* $visibility:vis $name:ident, $input:ident, $output:ty, $body:block) => {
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
      GraphqlxError<'inp, Src, Ctx>: FromExpressionRefusals<GraphQLx>,
    $body
  };
}

/// A pre-classified complete GraphQLx document head.
#[derive(Debug, Copy, Clone)]
enum DocumentHead {
  Description,
  Use,
  Mod,
  Const,
  Extension,
  TypeSystem(ContextualKeyword),
  Executable(ExecutableDefinitionHead),
}

#[inline]
fn is_type_system_keyword(keyword: ContextualKeyword) -> bool {
  matches!(
    keyword,
    ContextualKeyword::Schema
      | ContextualKeyword::Directive
      | ContextualKeyword::Scalar
      | ContextualKeyword::Type
      | ContextualKeyword::Interface
      | ContextualKeyword::Union
      | ContextualKeyword::Enum
      | ContextualKeyword::Input
  )
}

/// Classifies one complete document entry without consuming its head.
#[inline]
fn classify_document_head<'inp, Src, Ctx>(
  inp: &mut GraphqlxInput<'inp, '_, Src, Ctx>,
) -> Result<Option<DocumentHead>, GraphqlxError<'inp, Src, Ctx>>
where
  Src: Source<usize> + ?Sized,
  GraphqlxSlice<'inp, Src>: Slice<'inp> + Clone + 'inp + crate::value::Leaf,
  <GraphqlxSlice<'inp, Src> as Slice<'inp>>::Char: tokora::utils::IsAsciiChar,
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
  // `peek_head_map`, not a raw `peek`: this classifier's `None` is its word for "the document ended
  // here", and a window the scanner truncated is byte-for-byte one a short document produces —
  // smear issue #177, Codex round 1.
  Ok(
    inp
      .peek_head_map(|token| match token.data {
        GraphqlxToken::<'inp, Src>::LitInlineStr(_)
        | GraphqlxToken::<'inp, Src>::LitBlockStr(_) => Some(DocumentHead::Description),
        GraphqlxToken::<'inp, Src>::LBrace => Some(DocumentHead::Executable(
          ExecutableDefinitionHead::Shorthand,
        )),
        token => match keyword_of(token) {
          Some(ContextualKeyword::Use) => Some(DocumentHead::Use),
          Some(ContextualKeyword::Mod) => Some(DocumentHead::Mod),
          Some(ContextualKeyword::Const) => Some(DocumentHead::Const),
          Some(ContextualKeyword::Extend) => Some(DocumentHead::Extension),
          Some(keyword) if is_type_system_keyword(keyword) => {
            Some(DocumentHead::TypeSystem(keyword))
          }
          Some(ContextualKeyword::Query) => Some(DocumentHead::Executable(
            ExecutableDefinitionHead::Operation(OperationHead::Query),
          )),
          Some(ContextualKeyword::Mutation) => Some(DocumentHead::Executable(
            ExecutableDefinitionHead::Operation(OperationHead::Mutation),
          )),
          Some(ContextualKeyword::Subscription) => Some(DocumentHead::Executable(
            ExecutableDefinitionHead::Operation(OperationHead::Subscription),
          )),
          Some(ContextualKeyword::Fragment) => {
            Some(DocumentHead::Executable(ExecutableDefinitionHead::Fragment))
          }
          _ => None,
        },
      })?
      .flatten(),
  )
}

/// Consumes a string literal after deterministic document-head dispatch.
#[inline]
fn take_classified_description<'inp, Src, Ctx>(
  inp: &mut GraphqlxInput<'inp, '_, Src, Ctx>,
) -> Result<StringValue<GraphqlxSlice<'inp, Src>>, GraphqlxError<'inp, Src, Ctx>>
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
  match inp.next_or_stop()? {
    Some(Spanned {
      span,
      data: GraphqlxToken::<'inp, Src>::LitInlineStr(value),
    }) => Ok(StringValue::new(span, value.into())),
    Some(Spanned {
      span,
      data: GraphqlxToken::<'inp, Src>::LitBlockStr(value),
    }) => Ok(StringValue::new(span, value.into())),
    Some(Spanned { span, data: token }) => Err(
      DialectGraphqlxError::unexpected_token(token.kind(), Expectation::StringValue, span).into(),
    ),
    None => unexpected_here(inp, Expectation::StringValue),
  }
}

/// Consumes an identifier after deterministic document-head dispatch.
#[inline]
fn take_classified_identifier<'inp, Src, Ctx>(
  inp: &mut GraphqlxInput<'inp, '_, Src, Ctx>,
  expected: Expectation,
) -> Result<SimpleSpan, GraphqlxError<'inp, Src, Ctx>>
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
  match inp.next_or_stop()? {
    Some(Spanned {
      span,
      data: GraphqlxToken::<'inp, Src>::Identifier(_),
    }) => Ok(span),
    Some(Spanned { span, data: token }) => {
      Err(DialectGraphqlxError::unexpected_token(token.kind(), expected, span).into())
    }
    None => unexpected_here(inp, expected),
  }
}

#[inline]
fn described_definition<S>(
  description: Option<StringValue<S>>,
  definition: Definition<S>,
) -> Described<Definition<S>, S> {
  let start = description.as_ref().map_or_else(
    || definition.span().start(),
    |description| description.span().start(),
  );
  let end = definition.span().end();
  Described::new(SimpleSpan::new(start, end), description, definition)
}

/// Enters a complete document entry after a leading description.
///
/// A description can only decorate a *keyworded* executable or type-system
/// definition, or a module, whose description is its own; GraphQLx `use` items and
/// extensions deliberately remain undescribed, and the shorthand
/// `OperationDefinition : SelectionSet` is the one definition alternative the grammar
/// gives no `Description?` slot.
fn entry_after_description<'inp, Src, Ctx>(
  description: StringValue<GraphqlxSlice<'inp, Src>>,
  inp: &mut GraphqlxInput<'inp, '_, Src, Ctx>,
) -> Result<DocumentItem<GraphqlxSlice<'inp, Src>>, GraphqlxError<'inp, Src, Ctx>>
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
  let definition = match classify_document_head(inp)? {
    Some(DocumentHead::Mod) => {
      take_classified_identifier(inp, Expectation::Mod)?;
      let start = description.span().start();
      return mod_definition_after_keyword(inp, start, Some(description)).map(DocumentItem::Mod);
    }
    Some(DocumentHead::Const) => {
      take_classified_identifier(inp, Expectation::Keyword("const"))?;
      let start = description.span().start();
      return const_item_after_keyword::<Src, Ctx, DocumentItem<GraphqlxSlice<'inp, Src>>, true>(
        inp,
        start,
        Some(description),
      );
    }
    Some(DocumentHead::TypeSystem(keyword)) => {
      let span =
        take_classified_identifier(inp, Expectation::Production("a type-system definition"))?;
      type_system_definition_after_keyword::<Src, Ctx, true>(inp, keyword, span.start())
        .map(Definition::TypeSystem)?
    }
    Some(DocumentHead::Executable(
      head @ (ExecutableDefinitionHead::Operation(_) | ExecutableDefinitionHead::Fragment),
    )) => executable_definition_after_head(head, inp).map(Definition::Executable)?,
    _ => {
      return unexpected_here(
        inp,
        Expectation::Production("a definition or a module after a description"),
      );
    }
  };
  Ok(DocumentItem::Definition(described_definition(
    Some(description),
    definition,
  )))
}

document_parser!(
  /// Parses one complete GraphQLx top-level entry with fused head dispatch.
  ///
  /// `use` items, inline modules and type-system extensions are GraphQLx additions.
  /// Definitions retain the standard GraphQL executable or type-system shape, while a
  /// leading description may decorate either definition family or a module.
  ///
  /// See [GraphQL Document](https://spec.graphql.org/draft/#Document),
  /// [Executable Definition](https://spec.graphql.org/draft/#ExecutableDefinition),
  /// and [Type System Definition](https://spec.graphql.org/draft/#TypeSystemDefinition).
  pub document_item,
  inp,
  DocumentItem<GraphqlxSlice<'inp, Src>>,
  {
    let mut type_system_keyword = None;
    let mut executable_head = None;
    let branch: Branch<6> = match classify_document_head(inp)? {
      Some(DocumentHead::Description) => Branch::B0,
      Some(DocumentHead::Use) => Branch::B1,
      Some(DocumentHead::Extension) => Branch::B2,
      Some(DocumentHead::TypeSystem(keyword)) => {
        type_system_keyword = Some(keyword);
        Branch::B3
      }
      Some(DocumentHead::Executable(head)) => {
        executable_head = Some(head);
        Branch::B4
      }
      Some(DocumentHead::Mod) => Branch::B5,
      Some(DocumentHead::Const) => Branch::B6,
      None => return unexpected_here(
        inp,
        Expectation::Production("a use item, a module, a definition or an extension"),
      ),
    };

    let mut tails = (
      |inp: &mut GraphqlxInput<'inp, '_, Src, Ctx>| {
        take_classified_description(inp).and_then(|description| entry_after_description(description, inp))
      },
      |inp: &mut GraphqlxInput<'inp, '_, Src, Ctx>| {
        let span = take_classified_identifier(inp, Expectation::Use)?;
        use_definition_after_keyword(inp, span.start()).map(DocumentItem::Use)
      },
      |inp: &mut GraphqlxInput<'inp, '_, Src, Ctx>| {
        let span = take_classified_identifier(inp, Expectation::Keyword("extend"))?;
        type_system_extension_after_extend::<Src, Ctx, true>(inp, span.start())
          .map(DocumentItem::Extension)
      },
      |inp: &mut GraphqlxInput<'inp, '_, Src, Ctx>| {
        let keyword = type_system_keyword
          .expect("type-system document branch retains its classified keyword");
        let span = take_classified_identifier(inp, Expectation::Production("a type-system definition"))?;
        type_system_definition_after_keyword::<Src, Ctx, true>(inp, keyword, span.start()).map(|definition| {
          DocumentItem::Definition(described_definition(
            None,
            Definition::TypeSystem(definition),
          ))
        })
      },
      |inp: &mut GraphqlxInput<'inp, '_, Src, Ctx>| {
        let head = executable_head.expect("executable document branch retains its classified head");
        executable_definition_after_head(head, inp).map(|definition| {
          DocumentItem::Definition(described_definition(
            None,
            Definition::Executable(definition),
          ))
        })
      },
      |inp: &mut GraphqlxInput<'inp, '_, Src, Ctx>| {
        let span = take_classified_identifier(inp, Expectation::Mod)?;
        mod_definition_after_keyword(inp, span.start(), None).map(DocumentItem::Mod)
      },
      |inp: &mut GraphqlxInput<'inp, '_, Src, Ctx>| {
        let span = take_classified_identifier(inp, Expectation::Keyword("const"))?;
        const_item_after_keyword::<Src, Ctx, DocumentItem<GraphqlxSlice<'inp, Src>>, true>(
          inp,
          span.start(),
          None,
        )
      },
    );
    tails.parse_choice(inp, &branch)
  }
);

fn decide_document_tail<'inp, Src, Ctx>(
  mut peeked: Peeked<'_, 'inp, GraphqlxLexer<'inp, Src>, U1>,
  _: EmitterView<'_, 'inp, GraphqlxLexer<'inp, Src>, Ctx::Emitter, GraphQLx>,
) -> Result<Action, GraphqlxError<'inp, Src, Ctx>>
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
{
  Ok(if peeked.pop_front().is_some() {
    Action::Continue
  } else {
    Action::Stop
  })
}

document_parser!(
  /// Parses a nonempty complete GraphQLx document.
  ///
  /// The root accepts `use` items, inline modules, executable definitions,
  /// type-system definitions, and type-system extensions in source order. `use`
  /// items, modules, generic syntax, rooted paths, and `where` clauses are GraphQLx
  /// extensions; standard definition forms follow GraphQL's document grammar.
  ///
  /// See the [GraphQL Document specification](https://spec.graphql.org/draft/#Document).
  pub document,
  inp,
  Document<GraphqlxSlice<'inp, Src>>,
  {
    // An empty input holds no entry to count against the repetition's minimum: it is refused at
    // the end where the first would stand, as the lossless layer reports it and as `document_item`
    // refuses the end of input behind nothing (Codex #323 R15).
    if peek_kind(inp)?.is_none() {
      return unexpected_here(
        inp,
        Expectation::Production("a use item, a module, a definition or an extension"),
      );
    }
    let Spanned { span, data: entries }: Spanned<
      Vec<DocumentItem<GraphqlxSlice<'inp, Src>>>,
      SimpleSpan,
    > = document_item
      .repeated_while::<_, U1>(decide_document_tail::<Src, Ctx>)
      .at_least(1)
      .collect_with(Vec::new())
      .map(|entries: Vec<DocumentItem<GraphqlxSlice<'inp, Src>>>| entries)
      .spanned_trimmed()
      .parse_input(inp)?;
    Ok(Document::new(span, entries))
  }
);

macro_rules! impl_document_api {
  ($(#[$meta:meta])* $slice:ident, $node:ty, $parser:ident) => {
    impl<$slice> $node {
      $(#[$meta])*
      /// The lexer source is inferred from `inp`.
      pub fn graphqlx<'inp, Src, Ctx>(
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
        GraphqlxError<'inp, Src, Ctx>: FromExpressionRefusals<GraphQLx>,
      {
        $parser(inp)
      }
    }
  };
}

impl_document_api!(
  /// Parses one complete GraphQLx document entry.
  ///
  /// `use` items, inline modules and extensions are GraphQLx-only entries; executable
  /// and type-system definitions retain their corresponding GraphQL grammar.
  ///
  /// See [GraphQL Document](https://spec.graphql.org/draft/#Document),
  /// [Executable Definition](https://spec.graphql.org/draft/#ExecutableDefinition),
  /// and [Type System Definition](https://spec.graphql.org/draft/#TypeSystemDefinition).
  S,
  DocumentItem<S>,
  document_item
);
impl_document_api!(
  /// Parses a nonempty complete GraphQLx document.
  ///
  /// GraphQLx adds `use` items, inline modules, type-system extensions, generic
  /// syntax, rooted paths, and `where` clauses; no separate GraphQL specification
  /// anchor exists for those extensions.
  ///
  /// See the [GraphQL Document specification](https://spec.graphql.org/draft/#Document).
  S,
  Document<S>,
  document
);
