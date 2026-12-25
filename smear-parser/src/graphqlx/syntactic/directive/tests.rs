//! Focused GraphQLx directive-production tests.

use smear_lexer::{
  graphqlx::syntactic::SyntacticTokenKind,
  tk::{FatalContext, PResult},
};
use tokora::{SimpleSpan, utils::Equivalent};

use super::super::{GraphqlxInput, GraphqlxLexer};
use crate::graphqlx::{
  GraphQLx, ast,
  error::{ErrorData, Expectation, GraphqlxErrors, Unclosed},
  syntactic,
};

type StrCtx<'inp> =
  FatalContext<'inp, GraphqlxLexer<'inp, str>, GraphqlxErrors<&'inp str>, GraphQLx>;
type SliceCtx<'inp> =
  FatalContext<'inp, GraphqlxLexer<'inp, [u8]>, GraphqlxErrors<&'inp [u8]>, GraphQLx>;

#[cfg(feature = "bytes_1")]
type BytesCtx<'inp> = FatalContext<
  'inp,
  GraphqlxLexer<'inp, ::bytes_1::Bytes>,
  GraphqlxErrors<::bytes_1::Bytes>,
  GraphQLx,
>;

fn drive_str<'inp, O>(
  f: impl FnOnce(&mut GraphqlxInput<'inp, StrCtx<'inp>>) -> PResult<'inp, O, StrCtx<'inp>>,
  input: &'inp str,
) -> Result<O, GraphqlxErrors<&'inp str>> {
  syntactic::parse::<str, O>(f, input)
}

fn drive_slice<'inp, O>(
  f: impl FnOnce(&mut GraphqlxInput<'inp, SliceCtx<'inp>>) -> PResult<'inp, O, SliceCtx<'inp>>,
  input: &'inp [u8],
) -> Result<O, GraphqlxErrors<&'inp [u8]>> {
  syntactic::parse::<[u8], O>(f, input)
}

#[cfg(feature = "bytes_1")]
fn drive_bytes_as_slice<'inp, O>(
  f: impl FnOnce(&mut GraphqlxInput<'inp, SliceCtx<'inp>>) -> PResult<'inp, O, SliceCtx<'inp>>,
  input: &'inp ::bytes_1::Bytes,
) -> Result<O, GraphqlxErrors<&'inp [u8]>> {
  syntactic::parse::<[u8], O>(f, input)
}

#[cfg(feature = "bytes_1")]
fn drive_owned_bytes<'inp, O>(
  f: impl FnOnce(&mut GraphqlxInput<'inp, BytesCtx<'inp>>) -> PResult<'inp, O, BytesCtx<'inp>>,
  input: &'inp ::bytes_1::Bytes,
) -> Result<O, GraphqlxErrors<::bytes_1::Bytes>> {
  syntactic::parse::<::bytes_1::Bytes, O>(f, input)
}

macro_rules! accept_all {
  ($parser:expr, $src:expr, $check:path) => {{
    $check(drive_str($parser, $src).expect(concat!("str accept: ", $src)));
    $check(drive_slice($parser, $src.as_bytes()).expect(concat!("slice accept: ", $src)));
    #[cfg(feature = "bytes_1")]
    {
      let owned = ::bytes_1::Bytes::from_static($src.as_bytes());
      $check(drive_bytes_as_slice($parser, &owned).expect(concat!("bytes accept: ", $src)));
    }
  }};
}

fn assert_unexpected<'inp>(
  parser: impl FnOnce(&mut GraphqlxInput<'inp, StrCtx<'inp>>) -> PResult<'inp, (), StrCtx<'inp>>,
  input: &'inp str,
  expected: Expectation,
  found: Option<SyntacticTokenKind>,
) {
  let error = drive_str(parser, input)
    .expect_err("input should report a typed parser error")
    .into_iter()
    .next()
    .expect("parser error collection should contain one error");
  assert!(matches!(
    error.into_data(),
    ErrorData::UnexpectedToken(unexpected)
      if unexpected.expected() == &expected && unexpected.found().copied() == found
  ));
}

#[test]
fn direct_directive_apis_accept_standard_graphql_forms_over_every_source() {
  fn check_directive<S: AsRef<[u8]>>(directive: ast::Directive<S>) {
    assert!("skip".equivalent(directive.name().path().segments()[0].source()));
    assert_eq!(
      directive
        .arguments()
        .expect("standard arguments")
        .arguments()
        .len(),
      1
    );
  }
  accept_all!(ast::Directive::graphqlx, "@skip(if: true)", check_directive);

  fn check_const_directive<S: AsRef<[u8]>>(directive: ast::ConstDirective<S>) {
    assert!("include".equivalent(directive.name().path().segments()[0].source()));
    assert_eq!(
      directive
        .arguments()
        .expect("standard arguments")
        .arguments()
        .len(),
      1
    );
  }
  accept_all!(
    ast::ConstDirective::graphqlx,
    "@include(if: false)",
    check_const_directive
  );

  fn check_directives<S: AsRef<[u8]>>(directives: ast::Directives<S>) {
    assert_eq!(directives.directives().len(), 2);
  }
  accept_all!(
    ast::Directives::graphqlx,
    "@skip(if: true) @include(if: false)",
    check_directives
  );

  fn check_const_directives<S: AsRef<[u8]>>(directives: ast::ConstDirectives<S>) {
    assert_eq!(directives.directives().len(), 2);
  }
  accept_all!(
    ast::ConstDirectives::graphqlx,
    "@skip(if: true) @include(if: false)",
    check_const_directives
  );
}

#[test]
fn directives_use_generic_capable_type_paths_and_store_empty_or_absent_arguments_as_none() {
  fn check_generic_path<S: AsRef<[u8]>>(directive: ast::Directive<S>) {
    let name = directive.name();
    assert!(matches!(name.path().root(), ast::PathRoot::Dependency(_)));
    assert_eq!(name.path().segments().len(), 2);
    assert_eq!(
      name.type_generics().expect("type arguments").params().len(),
      1
    );
    assert_eq!(
      directive.arguments().expect("arguments").arguments().len(),
      1
    );
  }
  accept_all!(
    ast::Directive::graphqlx,
    "@^::tool::cache<Key>(ttl: 1)",
    check_generic_path
  );

  fn check_empty_arguments<S: AsRef<[u8]>>(directive: ast::Directive<S>) {
    assert!(directive.arguments().is_none());
    assert_eq!(directive.span(), &SimpleSpan::new(0, 8));
  }
  accept_all!(ast::Directive::graphqlx, "@cache()", check_empty_arguments);

  fn check_absent_arguments<S: AsRef<[u8]>>(directive: ast::Directive<S>) {
    assert!(directive.arguments().is_none());
    assert_eq!(directive.span(), &SimpleSpan::new(0, 6));
  }
  accept_all!(ast::Directive::graphqlx, "@cache", check_absent_arguments);

  let directive = drive_str(ast::ConstDirective::graphqlx, "@cache()")
    .expect("constant directive with empty arguments should parse");
  assert!(directive.arguments().is_none());
  assert_eq!(directive.span(), &SimpleSpan::new(0, 8));
}

#[test]
fn directive_collections_are_absent_without_losing_the_following_token() {
  let (directives, following) = drive_str(
    |inp| {
      let directives = ast::Directives::graphqlx(inp)?;
      let following = super::super::name(inp)?;
      Ok((directives, following))
    },
    "field",
  )
  .expect("absent directives should not consume the following name");
  assert!(directives.directives().is_empty());
  assert_eq!(directives.span(), &SimpleSpan::new(0, 0));
  assert!("field".equivalent(following.source()));

  let directives = drive_str(ast::ConstDirectives::graphqlx, "field")
    .expect("absent constant directives should parse as an empty collection");
  assert!(directives.directives().is_empty());
  assert_eq!(directives.span(), &SimpleSpan::new(0, 0));
}

#[cfg(feature = "bytes_1")]
#[test]
fn direct_directive_api_preserves_owned_bytes_payloads() {
  let source = ::bytes_1::Bytes::from_static(b"@skip(if: true)");
  let directive: ast::Directive<::bytes_1::Bytes> =
    drive_owned_bytes(ast::Directive::graphqlx, &source)
      .expect("owned Bytes directive should parse");
  assert_eq!(
    directive.name().path().segments()[0].source(),
    &::bytes_1::Bytes::from_static(b"skip")
  );
}

#[test]
fn directives_commit_and_report_typed_malformed_or_unclosed_inputs() {
  assert_unexpected(
    |inp| ast::Directive::graphqlx(inp).map(|_| ()),
    "@",
    Expectation::Path,
    None,
  );
  // A `::` where the name begins roots nothing and is refused as such; a root with no name after
  // it is a missing path.
  let error = drive_str(|inp| ast::Directive::graphqlx(inp).map(|_| ()), "@::")
    .expect_err("a leading `::` is refused")
    .into_iter()
    .next()
    .expect("one error");
  assert_eq!(error.span(), SimpleSpan::new(1, 3));
  assert!(matches!(error.into_data(), ErrorData::LeadingPathSeparator));
  assert_unexpected(
    |inp| ast::Directive::graphqlx(inp).map(|_| ()),
    "@^::",
    Expectation::Path,
    None,
  );
  assert_unexpected(
    |inp| ast::Directive::graphqlx(inp).map(|_| ()),
    "@cache(arg: )",
    Expectation::InputValue,
    Some(SyntacticTokenKind::RParen),
  );
  assert_unexpected(
    |inp| ast::ConstDirective::graphqlx(inp).map(|_| ()),
    "@cache(arg: $value)",
    Expectation::ConstInputValue,
    Some(SyntacticTokenKind::Dollar),
  );

  let error = drive_str(ast::Directive::graphqlx, "@cache(")
    .expect_err("unterminated directive arguments should fail")
    .into_iter()
    .next()
    .expect("unterminated arguments should emit an error");
  assert!(matches!(
    error.into_data(),
    ErrorData::Unclosed(Unclosed::Parentheses)
  ));

  let error = drive_str(ast::Directive::graphqlx, "@cache<Thing")
    .expect_err("unterminated directive type arguments should fail")
    .into_iter()
    .next()
    .expect("unterminated type arguments should emit an error");
  assert!(matches!(
    error.into_data(),
    ErrorData::Unclosed(Unclosed::Angle)
  ));
}
