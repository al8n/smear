use smear_lexer::tk::{FatalContext, PResult};
use tokora::ParseAttempt;

use super::*;
use crate::graphql::{GraphQL, ast, error::GraphqlErrors, syntactic};

type StrCtx<'inp> = FatalContext<'inp, GraphqlLexer<'inp, str>, GraphqlErrors<&'inp str>, GraphQL>;
type SliceCtx<'inp> =
  FatalContext<'inp, GraphqlLexer<'inp, [u8]>, GraphqlErrors<&'inp [u8]>, GraphQL>;

fn drive_str<'inp, O>(
  parser: impl FnOnce(&mut GraphqlInput<'inp, StrCtx<'inp>>) -> PResult<'inp, O, StrCtx<'inp>>,
  source: &'inp str,
) -> O {
  syntactic::parse::<str, O>(parser, source).expect("the str parser should accept the fixture")
}

fn drive_slice<'inp, O>(
  parser: impl FnOnce(&mut GraphqlInput<'inp, SliceCtx<'inp>>) -> PResult<'inp, O, SliceCtx<'inp>>,
  source: &'inp [u8],
) -> O {
  syntactic::parse::<[u8], O>(parser, source)
    .expect("the byte-slice parser should accept the fixture")
}

#[test]
fn direct_ast_parsers_infer_sources_and_return_source_slices() {
  let _: ast::Name<&str> = drive_str(ast::Name::<&str>::graphql, "name");
  let _: ast::Name<&[u8]> = drive_slice(ast::Name::<&[u8]>::graphql, b"name");
  let _: ParseAttempt<ast::Name<&str>> = drive_str(ast::Name::<&str>::try_graphql, "name");
  let _: ParseAttempt<ast::Name<&[u8]>> = drive_slice(ast::Name::<&[u8]>::try_graphql, b"name");
  let _: ast::FragmentName<&str> = drive_str(ast::FragmentName::<&str>::graphql, "part");
  let _: ast::FragmentName<&[u8]> = drive_slice(ast::FragmentName::<&[u8]>::graphql, b"part");

  let _: ast::BooleanValue<&str> = drive_str(ast::BooleanValue::<&str>::graphql, "true");
  let _: ast::BooleanValue<&[u8]> = drive_slice(ast::BooleanValue::<&[u8]>::graphql, b"false");

  let _: ast::InputValue<&str> = drive_str(ast::InputValue::<&str>::graphql, "1");
  let _: ast::InputValue<&[u8]> = drive_slice(ast::InputValue::<&[u8]>::graphql, b"1");

  let _: ast::Type<ast::Name<&str>> = drive_str(ast::Type::<ast::Name<&str>>::graphql, "T");
  let _: ast::Type<ast::Name<&[u8]>> = drive_slice(ast::Type::<ast::Name<&[u8]>>::graphql, b"T");

  let _: ast::Argument<&str> = drive_str(ast::Argument::<&str>::graphql, "x: 1");
  let _: ast::Argument<&[u8]> = drive_slice(ast::Argument::<&[u8]>::graphql, b"x: 1");

  let _: ast::Arguments<&str> = drive_str(ast::Arguments::<&str>::graphql, "(x: 1)");
  let _: ast::Arguments<&[u8]> = drive_slice(ast::Arguments::<&[u8]>::graphql, b"(x: 1)");

  let _: ast::Directive<&str> = drive_str(ast::Directive::<&str>::graphql, "@d");
  let _: ast::Directive<&[u8]> = drive_slice(ast::Directive::<&[u8]>::graphql, b"@d");

  let _: ast::Directives<&str> = drive_str(ast::Directives::<&str>::graphql, "@d");
  let _: ast::Directives<&[u8]> = drive_slice(ast::Directives::<&[u8]>::graphql, b"@d");

  let _: ast::ObjectField<&str> = drive_str(ast::ObjectField::<&str>::graphql, "x: 1");
  let _: ast::ObjectField<&[u8]> = drive_slice(ast::ObjectField::<&[u8]>::graphql, b"x: 1");

  let _: Option<ast::DefaultInputValue<&str>> =
    drive_str(ast::DefaultInputValue::<&str>::graphql, "= 1");
  let _: Option<ast::DefaultInputValue<&[u8]>> =
    drive_slice(ast::DefaultInputValue::<&[u8]>::graphql, b"= 1");
  let _: ParseAttempt<ast::DefaultInputValue<&str>> =
    drive_str(ast::DefaultInputValue::<&str>::try_graphql, "= 1");
  let _: ParseAttempt<ast::DefaultInputValue<&[u8]>> =
    drive_slice(ast::DefaultInputValue::<&[u8]>::try_graphql, b"= 1");
}

/// A bracket past the ceiling is told at the bracket itself, whatever the emitter does with it.
#[test]
#[ignore = "tokora tells a lexer's stop at its first border alone, and its `Scan::Halt` is to carry \
            both"]
fn an_emitter_is_told_the_bracket_that_the_lexer_stops_at() {
  use smear_lexer::tk::{Limits, ParserContext, parse::parse_with};
  use tokora::emitter::{DiagnosticKind, Verbose};

  type Collects<'inp> = ParserContext<
    'inp,
    GraphqlLexer<'inp, str>,
    GraphqlErrors<&'inp str>,
    Verbose<GraphqlErrors<&'inp str>, SimpleSpan, GraphQL>,
    GraphQL,
  >;

  let (read, emitter) = parse_with::<Collects<'_>, _>(
    ast::ExecutableDocument::graphql,
    "query { a }",
    SyntacticLimits::with_max_nesting_depth(0),
    Verbose::default(),
    Limits::DEFAULT,
  );
  assert!(read.is_err());
  let told: std::vec::Vec<_> = emitter
    .diagnostics()
    .filter(|told| matches!(told.kind(), DiagnosticKind::Error(_)))
    .map(|told| *told.span())
    .collect();
  assert_eq!(told, [SimpleSpan::new(6, 7)]);
}
