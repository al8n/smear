// Punctuator and keyword atoms need `PunctuatorToken` and `KeywordToken`, which among the dialect
// lexers only GraphQL's `SyntacticToken` supplies today, so their tests drive GraphQL alone.
// Identifier atoms need `IdentifierToken`, which both dialects supply, so the identifier tests
// drive GraphQL and GraphQL-like alike. Every atom runs over the full source matrix (`str`,
// `[u8]`, and `Bytes`).

use smear_lexer::{
  tk::{
    Emitter, Failure, Fatal, Halt, Input, Lexer, Limits, PResult, ParserContext, Verbose,
    parse::parse_with,
  },
  tokora::{
    SimpleSpan,
    error::{UnexpectedEot, UnexpectedToken},
  },
};

use super::{enum_value, ident, try_enum_value, try_ident};

#[cfg(feature = "graphql")]
use super::{at, colon, keyword_exact, lbrace, spread, try_at, try_keyword_exact};
#[cfg(feature = "graphql")]
use smear_lexer::graphql::syntactic::{SyntacticLexer, SyntacticToken};

#[cfg(feature = "graphqlx")]
use smear_lexer::graphqlx::syntactic::SyntacticLexer as GxLexer;

/// An error that keeps nothing: every problem that an atom can meet, a stop, and the lexer errors of
/// either dialect are the same to it.
#[derive(Debug)]
struct TestError;

impl<'a, T, Kind: Clone, S, Lang: ?Sized> From<UnexpectedToken<'a, T, Kind, S, Lang>>
  for TestError
{
  fn from(_: UnexpectedToken<'a, T, Kind, S, Lang>) -> Self {
    Self
  }
}

impl<O, Lang: ?Sized, Set: Clone + 'static> From<UnexpectedEot<O, Lang, Set>> for TestError {
  fn from(_: UnexpectedEot<O, Lang, Set>) -> Self {
    Self
  }
}

impl<O> From<Halt<O>> for TestError {
  fn from(_: Halt<O>) -> Self {
    Self
  }
}

#[cfg(feature = "graphql")]
impl<Char, StateError> From<smear_lexer::graphql::error::LexerErrors<Char, StateError>>
  for TestError
{
  fn from(_: smear_lexer::graphql::error::LexerErrors<Char, StateError>) -> Self {
    Self
  }
}

#[cfg(feature = "graphqlx")]
impl<Char, StateError> From<smear_lexer::graphqlx::error::LexerErrors<Char, StateError>>
  for TestError
{
  fn from(_: smear_lexer::graphqlx::error::LexerErrors<Char, StateError>) -> Self {
    Self
  }
}

/// The context of a test: a lexer, an error and an emitter.
type Cx<'inp, L, Em, E = TestError> = ParserContext<'inp, L, E, Em>;

/// Runs `f` over `input` under `emitter`: a fail-fast [`Fatal`], or a collecting [`Verbose`].
fn drive<'inp, L, Em, E, O>(
  emitter: Em,
  f: impl FnMut(&mut Input<'inp, Cx<'inp, L, Em, E>>) -> PResult<'inp, O, Cx<'inp, L, Em, E>>,
  input: &'inp L::Source,
) -> Result<O, E>
where
  L: Lexer<'inp, State: Default, Offset = usize>,
  E: From<Halt> + 'inp,
  Em: Emitter<'inp, L, E> + 'inp,
{
  parse_with::<Cx<'inp, L, Em, E>, _>(f, input, L::State::default(), emitter, Limits::default())
    .0
    .map_err(Failure::into_error)
}

/// Runs `body` against `src` under `emitter` across every source representation
/// (`str`, `[u8]`, and `Bytes`), applying `assert` to each `Result`.
macro_rules! drive_all_of {
  ($Lexer:ident, $emitter:expr, |$inp:ident| $body:expr, $src:expr, $assert:expr) => {{
    $assert(drive::<$Lexer<'_, str>, _, _, _>(
      $emitter,
      |$inp| $body,
      $src,
    ));
    $assert(drive::<$Lexer<'_, [u8]>, _, _, _>(
      $emitter,
      |$inp| $body,
      $src.as_bytes(),
    ));
    #[cfg(feature = "bytes_1")]
    {
      let owned = ::bytes_1::Bytes::from_static($src.as_bytes());
      $assert(drive::<$Lexer<'_, [u8]>, _, _, _>(
        $emitter,
        |$inp| $body,
        &owned,
      ));
    }
  }};
}

/// [`drive_all_of`] through the GraphQL lexer.
#[cfg(feature = "graphql")]
macro_rules! drive_all {
  ($($arguments:tt)*) => {
    drive_all_of!(SyntacticLexer, $($arguments)*)
  };
}

/// [`drive_all_of`] through the GraphQL-like lexer.
#[cfg(feature = "graphqlx")]
macro_rules! drive_all_gx {
  ($($arguments:tt)*) => {
    drive_all_of!(GxLexer, $($arguments)*)
  };
}

#[cfg(feature = "graphql")]
#[test]
fn at_commits_on_at() {
  drive_all!(
    Fatal,
    |inp| {
      let at = at(inp)?;
      assert_eq!(at.span(), &SimpleSpan::new(0, 1));
      Ok(())
    },
    "@",
    |out: Result<(), TestError>| assert!(out.is_ok())
  );
}

#[cfg(feature = "graphql")]
#[test]
fn at_errors_on_colon() {
  drive_all!(Fatal, |inp| at(inp).map(|_| ()), ":", |out: Result<
    (),
    TestError,
  >| assert!(
    out.is_err()
  ));
  drive_all!(
    Verbose::<TestError>::new(),
    |inp| at(inp).map(|_| ()),
    ":",
    |out: Result<(), TestError>| assert!(out.is_err())
  );
}

#[cfg(feature = "graphql")]
#[test]
fn try_at_declines_on_colon_and_leaves_colon() {
  drive_all!(
    Fatal,
    |inp| {
      let declined = try_at(inp)?.is_decline();
      // The `:` is untouched, so the committed `colon` atom pulls it straight off;
      // its span proves the leftover is the colon and that the decline consumed
      // nothing.
      let col = colon(inp)?;
      assert_eq!(col.span(), &SimpleSpan::new(0, 1));
      Ok(declined)
    },
    ":",
    |out: Result<bool, TestError>| assert!(matches!(out, Ok(true)))
  );
}

#[cfg(feature = "graphql")]
#[test]
fn spread_commits_on_spread() {
  drive_all!(
    Fatal,
    |inp| {
      let spread = spread(inp)?;
      assert_eq!(spread.span(), &SimpleSpan::new(0, 3));
      Ok(())
    },
    "...",
    |out: Result<(), TestError>| assert!(out.is_ok())
  );
}

#[cfg(feature = "graphql")]
#[test]
fn spread_errors_on_partial_spread() {
  drive_all!(Fatal, |inp| spread(inp).map(|_| ()), "..", |out: Result<
    (),
    TestError,
  >| assert!(
    out.is_err()
  ));
  drive_all!(
    Verbose::<TestError>::new(),
    |inp| spread(inp).map(|_| ()),
    "..",
    |out: Result<(), TestError>| assert!(out.is_err())
  );
}

/// Views a lexer slice (`&str` or `&[u8]`) as bytes via `AsRef<[u8]>`, so one
/// assertion body reads the identifier's text across every source representation.
fn as_bytes<S: AsRef<[u8]>>(slice: &S) -> &[u8] {
  slice.as_ref()
}

// Identifier atoms: the accept paths assert the returned identifier's span (and,
// via `AsRef<[u8]>`, its slice) so the same body reads across `str` and byte
// sources; the error paths run under both emitter modes.

#[cfg(feature = "graphql")]
#[test]
fn ident_commits_on_hello() {
  drive_all!(
    Fatal,
    |inp| {
      let id = ident(inp)?;
      assert_eq!(as_bytes(id.source_ref()), b"hello");
      assert_eq!(id.span(), SimpleSpan::new(0, 5));
      Ok(())
    },
    "hello",
    |out: Result<(), TestError>| assert!(out.is_ok())
  );
}

#[cfg(feature = "graphql")]
#[test]
fn try_ident_accepts_hello() {
  drive_all!(
    Fatal,
    |inp| {
      let attempt = try_ident(inp)?;
      assert!(attempt.is_accept());
      let id = attempt.unwrap_accept();
      assert_eq!(as_bytes(id.source_ref()), b"hello");
      assert_eq!(id.span(), SimpleSpan::new(0, 5));
      Ok(())
    },
    "hello",
    |out: Result<(), TestError>| assert!(out.is_ok())
  );
}

#[cfg(feature = "graphql")]
#[test]
fn try_ident_declines_on_lbrace_and_leaves_it() {
  drive_all!(
    Fatal,
    |inp| {
      let declined = try_ident(inp)?.is_decline();
      let lbrace_parsed = lbrace(inp).map(|_| ()).is_ok();
      Ok((declined, lbrace_parsed))
    },
    "{",
    |out: Result<(bool, bool), TestError>| assert!(matches!(out, Ok((true, true))))
  );
}

#[cfg(feature = "graphql")]
#[test]
fn ident_errors_on_lbrace() {
  drive_all!(Fatal, |inp| ident(inp).map(|_| ()), "{", |out: Result<
    (),
    TestError,
  >| assert!(
    out.is_err()
  ));
  drive_all!(
    Verbose::<TestError>::new(),
    |inp| ident(inp).map(|_| ()),
    "{",
    |out: Result<(), TestError>| assert!(out.is_err())
  );
}

#[cfg(feature = "graphql")]
#[test]
fn ident_errors_on_empty_input() {
  drive_all!(Fatal, |inp| ident(inp).map(|_| ()), "", |out: Result<
    (),
    TestError,
  >| assert!(
    out.is_err()
  ));
  drive_all!(
    Verbose::<TestError>::new(),
    |inp| ident(inp).map(|_| ()),
    "",
    |out: Result<(), TestError>| assert!(out.is_err())
  );
}

#[cfg(feature = "graphql")]
#[test]
fn try_ident_declines_on_empty_input() {
  drive_all!(
    Fatal,
    |inp| Ok(try_ident(inp)?.is_decline()),
    "",
    |out: Result<bool, TestError>| assert!(matches!(out, Ok(true)))
  );
}

#[cfg(feature = "graphqlx")]
#[test]
fn ident_commits_on_hello_graphqlx() {
  drive_all_gx!(
    Fatal,
    |inp| {
      let id = ident(inp)?;
      assert_eq!(as_bytes(id.source_ref()), b"hello");
      assert_eq!(id.span(), SimpleSpan::new(0, 5));
      Ok(())
    },
    "hello",
    |out: Result<(), TestError>| assert!(out.is_ok())
  );
}

#[cfg(feature = "graphqlx")]
#[test]
fn try_ident_accepts_hello_graphqlx() {
  drive_all_gx!(
    Fatal,
    |inp| {
      let attempt = try_ident(inp)?;
      assert!(attempt.is_accept());
      let id = attempt.unwrap_accept();
      assert_eq!(as_bytes(id.source_ref()), b"hello");
      assert_eq!(id.span(), SimpleSpan::new(0, 5));
      Ok(())
    },
    "hello",
    |out: Result<(), TestError>| assert!(out.is_ok())
  );
}

#[cfg(feature = "graphqlx")]
#[test]
fn try_ident_declines_on_lbrace_and_leaves_it_graphqlx() {
  // GraphQL-like tokens do not carry `PunctuatorToken`, so the leftover check
  // pulls the untouched brace straight off the input instead of a punct atom.
  drive_all_gx!(
    Fatal,
    |inp| {
      let declined = try_ident(inp)?.is_decline();
      let brace_present = inp.next()?.is_some();
      Ok((declined, brace_present))
    },
    "{",
    |out: Result<(bool, bool), TestError>| assert!(matches!(out, Ok((true, true))))
  );
}

#[cfg(feature = "graphqlx")]
#[test]
fn ident_errors_on_lbrace_graphqlx() {
  drive_all_gx!(Fatal, |inp| ident(inp).map(|_| ()), "{", |out: Result<
    (),
    TestError,
  >| assert!(
    out.is_err()
  ));
  drive_all_gx!(
    Verbose::<TestError>::new(),
    |inp| ident(inp).map(|_| ()),
    "{",
    |out: Result<(), TestError>| assert!(out.is_err())
  );
}

#[cfg(feature = "graphqlx")]
#[test]
fn ident_errors_on_empty_input_graphqlx() {
  drive_all_gx!(Fatal, |inp| ident(inp).map(|_| ()), "", |out: Result<
    (),
    TestError,
  >| assert!(
    out.is_err()
  ));
  drive_all_gx!(
    Verbose::<TestError>::new(),
    |inp| ident(inp).map(|_| ()),
    "",
    |out: Result<(), TestError>| assert!(out.is_err())
  );
}

#[cfg(feature = "graphqlx")]
#[test]
fn try_ident_declines_on_empty_input_graphqlx() {
  drive_all_gx!(
    Fatal,
    |inp| Ok(try_ident(inp)?.is_decline()),
    "",
    |out: Result<bool, TestError>| assert!(matches!(out, Ok(true)))
  );
}

// `EnumValue` atoms: the accept paths mirror `ident`'s (span and, via
// `AsRef<[u8]>`, the source slice); the reject paths additionally cover the
// content-based exclusion `enum_value`/`try_enum_value` enforce on top of
// `ident`'s lexical check. Soft keywords (`enum`, `type`) are pinned as legal
// Names, matching the spec: only `true`, `false`, and `null` are excluded.

#[cfg(feature = "graphql")]
#[test]
fn enum_value_commits_on_hello() {
  drive_all!(
    Fatal,
    |inp| {
      let id = enum_value(inp)?;
      assert_eq!(as_bytes(id.source_ref()), b"hello");
      assert_eq!(id.span(), SimpleSpan::new(0, 5));
      Ok(())
    },
    "hello",
    |out: Result<(), TestError>| assert!(out.is_ok())
  );
}

#[cfg(feature = "graphql")]
#[test]
fn enum_value_commits_on_soft_keywords() {
  // `enum` and `type` are soft keywords: the spec reserves no words for
  // `Name` besides the three `enum_value` excludes, so both parse here.
  for word in ["enum", "type"] {
    drive_all!(
      Fatal,
      |inp| {
        let id = enum_value(inp)?;
        assert_eq!(as_bytes(id.source_ref()), word.as_bytes());
        assert_eq!(id.span(), SimpleSpan::new(0, word.len()));
        Ok(())
      },
      word,
      |out: Result<(), TestError>| assert!(out.is_ok(), "{word} should parse as a Name")
    );
  }
}

#[cfg(feature = "graphql")]
#[test]
fn enum_value_errors_on_reserved_words() {
  for word in ["true", "false", "null"] {
    drive_all!(
      Fatal,
      |inp| enum_value(inp).map(|_| ()),
      word,
      |out: Result<(), TestError>| assert!(out.is_err(), "{word} should be rejected")
    );
    drive_all!(
      Verbose::<TestError>::new(),
      |inp| enum_value(inp).map(|_| ()),
      word,
      |out: Result<(), TestError>| assert!(out.is_err(), "{word} should be rejected")
    );
  }
}

#[cfg(feature = "graphql")]
#[test]
fn enum_value_errors_on_lbrace() {
  drive_all!(
    Fatal,
    |inp| enum_value(inp).map(|_| ()),
    "{",
    |out: Result<(), TestError>| assert!(out.is_err())
  );
  drive_all!(
    Verbose::<TestError>::new(),
    |inp| enum_value(inp).map(|_| ()),
    "{",
    |out: Result<(), TestError>| assert!(out.is_err())
  );
}

#[cfg(feature = "graphql")]
#[test]
fn enum_value_errors_on_empty_input() {
  drive_all!(
    Fatal,
    |inp| enum_value(inp).map(|_| ()),
    "",
    |out: Result<(), TestError>| assert!(out.is_err())
  );
  drive_all!(
    Verbose::<TestError>::new(),
    |inp| enum_value(inp).map(|_| ()),
    "",
    |out: Result<(), TestError>| assert!(out.is_err())
  );
}

/// A test error that keeps an [`UnexpectedToken`]'s span, unlike [`TestError`], which cannot answer
/// "where". The other conversions are there because an atom asks for them, and the single-token
/// inputs of [`enum_value_errors_carry_the_reserved_words_span`] never reach them.
#[cfg(feature = "graphql")]
#[derive(Debug)]
struct SpanOnly(SimpleSpan);

#[cfg(feature = "graphql")]
impl<'a, T, Kind: Clone, Lang: ?Sized> From<UnexpectedToken<'a, T, Kind, SimpleSpan, Lang>>
  for SpanOnly
{
  fn from(err: UnexpectedToken<'a, T, Kind, SimpleSpan, Lang>) -> Self {
    Self(err.span())
  }
}

#[cfg(feature = "graphql")]
impl<O, Lang: ?Sized, Set: Clone + 'static> From<UnexpectedEot<O, Lang, Set>> for SpanOnly {
  fn from(_: UnexpectedEot<O, Lang, Set>) -> Self {
    unreachable!("enum_value span tests never run past end of input")
  }
}

#[cfg(feature = "graphql")]
impl<O> From<Halt<O>> for SpanOnly {
  fn from(_: Halt<O>) -> Self {
    unreachable!("enum_value span tests never stop a parse")
  }
}

#[cfg(feature = "graphql")]
impl<Char, StateError> From<smear_lexer::graphql::error::LexerErrors<Char, StateError>>
  for SpanOnly
{
  fn from(_: smear_lexer::graphql::error::LexerErrors<Char, StateError>) -> Self {
    unreachable!("enum_value span tests never trip a lexer error")
  }
}

/// Runs [`enum_value`] over `src` under the GraphQL lexer with [`SpanOnly`] as
/// the error sink, returning the rejected span. Panics if `enum_value` accepts
/// `src`; every caller passes one of the three excluded spellings.
#[cfg(feature = "graphql")]
fn enum_value_rejection_span(src: &str) -> SimpleSpan {
  match drive::<SyntacticLexer<'_, str>, _, _, _>(Fatal, |inp| enum_value(inp).map(|_| ()), src) {
    Err(SpanOnly(span)) => span,
    Ok(()) => panic!("enum_value accepted the reserved word `{src}`"),
  }
}

#[cfg(feature = "graphql")]
#[test]
fn enum_value_errors_carry_the_reserved_words_span() {
  assert_eq!(enum_value_rejection_span("true"), SimpleSpan::new(0, 4));
  assert_eq!(enum_value_rejection_span("false"), SimpleSpan::new(0, 5));
  assert_eq!(enum_value_rejection_span("null"), SimpleSpan::new(0, 4));
}

#[cfg(feature = "graphql")]
#[test]
fn try_enum_value_accepts_hello() {
  drive_all!(
    Fatal,
    |inp| {
      let attempt = try_enum_value(inp)?;
      assert!(attempt.is_accept());
      let id = attempt.unwrap_accept();
      assert_eq!(as_bytes(id.source_ref()), b"hello");
      assert_eq!(id.span(), SimpleSpan::new(0, 5));
      Ok(())
    },
    "hello",
    |out: Result<(), TestError>| assert!(out.is_ok())
  );
}

#[cfg(feature = "graphql")]
#[test]
fn try_enum_value_accepts_soft_keywords() {
  for word in ["enum", "type"] {
    drive_all!(
      Fatal,
      |inp| {
        let attempt = try_enum_value(inp)?;
        assert!(attempt.is_accept());
        let id = attempt.unwrap_accept();
        assert_eq!(as_bytes(id.source_ref()), word.as_bytes());
        Ok(())
      },
      word,
      |out: Result<(), TestError>| assert!(out.is_ok(), "{word} should parse as a Name")
    );
  }
}

#[cfg(feature = "graphql")]
#[test]
fn try_enum_value_declines_on_reserved_words_and_leaves_them() {
  for word in ["true", "false", "null"] {
    drive_all!(
      Fatal,
      |inp| {
        let declined = try_enum_value(inp)?.is_decline();
        // The reserved word is untouched, so a plain `ident` parse (which has
        // no exclusion of its own) picks it straight back up.
        let leftover = ident(inp)?;
        assert_eq!(as_bytes(leftover.source_ref()), word.as_bytes());
        Ok(declined)
      },
      word,
      |out: Result<bool, TestError>| assert!(matches!(out, Ok(true)), "{word} should decline")
    );
  }
}

#[cfg(feature = "graphql")]
#[test]
fn try_enum_value_declines_on_lbrace_and_leaves_it() {
  drive_all!(
    Fatal,
    |inp| {
      let declined = try_enum_value(inp)?.is_decline();
      let brace_present = inp.next()?.is_some();
      Ok((declined, brace_present))
    },
    "{",
    |out: Result<(bool, bool), TestError>| assert!(matches!(out, Ok((true, true))))
  );
}

#[cfg(feature = "graphql")]
#[test]
fn try_enum_value_declines_on_empty_input() {
  drive_all!(
    Fatal,
    |inp| Ok(try_enum_value(inp)?.is_decline()),
    "",
    |out: Result<bool, TestError>| assert!(matches!(out, Ok(true)))
  );
}

// GraphQL-like mirrors: `enum_value`/`try_enum_value` only need
// `IdentifierToken`, which the GraphQL-like lexer supplies same as GraphQL's,
// so the same exclusion rule and matrix apply.

#[cfg(feature = "graphqlx")]
#[test]
fn enum_value_commits_on_hello_graphqlx() {
  drive_all_gx!(
    Fatal,
    |inp| {
      let id = enum_value(inp)?;
      assert_eq!(as_bytes(id.source_ref()), b"hello");
      assert_eq!(id.span(), SimpleSpan::new(0, 5));
      Ok(())
    },
    "hello",
    |out: Result<(), TestError>| assert!(out.is_ok())
  );
}

#[cfg(feature = "graphqlx")]
#[test]
fn enum_value_errors_on_reserved_words_graphqlx() {
  for word in ["true", "false", "null"] {
    drive_all_gx!(
      Fatal,
      |inp| enum_value(inp).map(|_| ()),
      word,
      |out: Result<(), TestError>| assert!(out.is_err(), "{word} should be rejected")
    );
    drive_all_gx!(
      Verbose::<TestError>::new(),
      |inp| enum_value(inp).map(|_| ()),
      word,
      |out: Result<(), TestError>| assert!(out.is_err(), "{word} should be rejected")
    );
  }
}

#[cfg(feature = "graphqlx")]
#[test]
fn enum_value_errors_on_lbrace_graphqlx() {
  drive_all_gx!(
    Fatal,
    |inp| enum_value(inp).map(|_| ()),
    "{",
    |out: Result<(), TestError>| assert!(out.is_err())
  );
  drive_all_gx!(
    Verbose::<TestError>::new(),
    |inp| enum_value(inp).map(|_| ()),
    "{",
    |out: Result<(), TestError>| assert!(out.is_err())
  );
}

#[cfg(feature = "graphqlx")]
#[test]
fn enum_value_errors_on_empty_input_graphqlx() {
  drive_all_gx!(
    Fatal,
    |inp| enum_value(inp).map(|_| ()),
    "",
    |out: Result<(), TestError>| assert!(out.is_err())
  );
  drive_all_gx!(
    Verbose::<TestError>::new(),
    |inp| enum_value(inp).map(|_| ()),
    "",
    |out: Result<(), TestError>| assert!(out.is_err())
  );
}

#[cfg(feature = "graphqlx")]
#[test]
fn try_enum_value_accepts_hello_graphqlx() {
  drive_all_gx!(
    Fatal,
    |inp| {
      let attempt = try_enum_value(inp)?;
      assert!(attempt.is_accept());
      let id = attempt.unwrap_accept();
      assert_eq!(as_bytes(id.source_ref()), b"hello");
      assert_eq!(id.span(), SimpleSpan::new(0, 5));
      Ok(())
    },
    "hello",
    |out: Result<(), TestError>| assert!(out.is_ok())
  );
}

#[cfg(feature = "graphqlx")]
#[test]
fn try_enum_value_declines_on_reserved_words_and_leaves_them_graphqlx() {
  for word in ["true", "false", "null"] {
    drive_all_gx!(
      Fatal,
      |inp| {
        let declined = try_enum_value(inp)?.is_decline();
        let leftover = ident(inp)?;
        assert_eq!(as_bytes(leftover.source_ref()), word.as_bytes());
        Ok(declined)
      },
      word,
      |out: Result<bool, TestError>| assert!(matches!(out, Ok(true)), "{word} should decline")
    );
  }
}

#[cfg(feature = "graphqlx")]
#[test]
fn try_enum_value_declines_on_lbrace_and_leaves_it_graphqlx() {
  drive_all_gx!(
    Fatal,
    |inp| {
      let declined = try_enum_value(inp)?.is_decline();
      let brace_present = inp.next()?.is_some();
      Ok((declined, brace_present))
    },
    "{",
    |out: Result<(bool, bool), TestError>| assert!(matches!(out, Ok((true, true))))
  );
}

#[cfg(feature = "graphqlx")]
#[test]
fn try_enum_value_declines_on_empty_input_graphqlx() {
  drive_all_gx!(
    Fatal,
    |inp| Ok(try_enum_value(inp)?.is_decline()),
    "",
    |out: Result<bool, TestError>| assert!(matches!(out, Ok(true)))
  );
}

// Keyword atoms: accept paths assert the matched keyword's span and, for the untyped atoms, the
// identifier text carried by the token; error paths run under both emitter modes.

/// Reads the identifier text out of a keyword atom's token payload, so accept
/// paths can assert the matched slice across every source representation.
#[cfg(feature = "graphql")]
fn keyword_text<S: AsRef<[u8]>>(kw: &SyntacticToken<S>) -> &[u8] {
  match kw {
    SyntacticToken::Identifier(s) => as_bytes(s),
    _ => panic!("keyword atom yielded a non-identifier token"),
  }
}

#[cfg(feature = "graphql")]
#[test]
fn keyword_exact_commits_on_on() {
  drive_all!(
    Fatal,
    |inp| {
      let kw = keyword_exact(inp, "on")?;
      assert_eq!(kw.span(), SimpleSpan::new(0, 2));
      assert_eq!(keyword_text(kw.source_ref()), b"on");
      Ok(())
    },
    "on",
    |out: Result<(), TestError>| assert!(out.is_ok())
  );
}

#[cfg(feature = "graphql")]
#[test]
fn keyword_exact_errors_on_wrong_keyword() {
  drive_all!(
    Fatal,
    |inp| keyword_exact(inp, "on").map(|_| ()),
    "type",
    |out: Result<(), TestError>| assert!(out.is_err())
  );
  drive_all!(
    Verbose::<TestError>::new(),
    |inp| keyword_exact(inp, "on").map(|_| ()),
    "type",
    |out: Result<(), TestError>| assert!(out.is_err())
  );
}

#[cfg(feature = "graphql")]
#[test]
fn keyword_exact_errors_on_non_keyword() {
  // A brace is not a keyword, so `keyword()` yields `None` and the committed
  // atom reports an unexpected token rather than a keyword mismatch.
  drive_all!(
    Fatal,
    |inp| keyword_exact(inp, "on").map(|_| ()),
    "{",
    |out: Result<(), TestError>| assert!(out.is_err())
  );
  drive_all!(
    Verbose::<TestError>::new(),
    |inp| keyword_exact(inp, "on").map(|_| ()),
    "{",
    |out: Result<(), TestError>| assert!(out.is_err())
  );
}

#[cfg(feature = "graphql")]
#[test]
fn keyword_exact_errors_on_empty_input() {
  drive_all!(
    Fatal,
    |inp| keyword_exact(inp, "on").map(|_| ()),
    "",
    |out: Result<(), TestError>| assert!(out.is_err())
  );
  drive_all!(
    Verbose::<TestError>::new(),
    |inp| keyword_exact(inp, "on").map(|_| ()),
    "",
    |out: Result<(), TestError>| assert!(out.is_err())
  );
}

/// What an atom refuses stays where it stands, so whoever recovers finds it there: a mark, a reserved
/// word, and another keyword.
#[cfg(feature = "graphql")]
#[test]
fn a_committed_atom_leaves_the_token_that_it_refuses() {
  drive_all!(
    Fatal,
    |inp| {
      let refused = ident(inp).is_err();
      Ok((refused, inp.next()?.map(|token| token.span)))
    },
    "{",
    |out: Result<(bool, Option<SimpleSpan>), TestError>| assert!(matches!(
      out,
      Ok((true, Some(span))) if span == SimpleSpan::new(0, 1)
    ))
  );
  drive_all!(
    Fatal,
    |inp| {
      let refused = enum_value(inp).is_err();
      Ok((refused, inp.next()?.map(|token| token.span)))
    },
    "true",
    |out: Result<(bool, Option<SimpleSpan>), TestError>| assert!(matches!(
      out,
      Ok((true, Some(span))) if span == SimpleSpan::new(0, 4)
    ))
  );
  drive_all!(
    Fatal,
    |inp| {
      let refused = keyword_exact(inp, "on").is_err();
      Ok((refused, inp.next()?.map(|token| token.span)))
    },
    "type",
    |out: Result<(bool, Option<SimpleSpan>), TestError>| assert!(matches!(
      out,
      Ok((true, Some(span))) if span == SimpleSpan::new(0, 4)
    ))
  );
}

#[cfg(feature = "graphql")]
#[test]
fn try_keyword_exact_accepts_on() {
  drive_all!(
    Fatal,
    |inp| {
      let attempt = try_keyword_exact(inp, "on")?;
      assert!(attempt.is_accept());
      let kw = attempt.unwrap_accept();
      assert_eq!(kw.span(), SimpleSpan::new(0, 2));
      assert_eq!(keyword_text(kw.source_ref()), b"on");
      Ok(())
    },
    "on",
    |out: Result<(), TestError>| assert!(out.is_ok())
  );
}

#[cfg(feature = "graphql")]
#[test]
fn try_keyword_exact_declines_on_type_and_leaves_it() {
  drive_all!(
    Fatal,
    |inp| {
      let declined = try_keyword_exact(inp, "on")?.is_decline();
      // The declined `type` keyword is untouched, so the committed atom pulls it
      // straight off the input; its span proves the leftover is the `type`
      // keyword and that the decline consumed nothing.
      let leftover = keyword_exact(inp, "type")?;
      assert_eq!(leftover.span(), SimpleSpan::new(0, 4));
      assert_eq!(keyword_text(leftover.source_ref()), b"type");
      Ok(declined)
    },
    "type",
    |out: Result<bool, TestError>| assert!(matches!(out, Ok(true)))
  );
}

#[cfg(feature = "graphql")]
#[test]
fn try_keyword_exact_declines_on_empty_input() {
  drive_all!(
    Fatal,
    |inp| Ok(try_keyword_exact(inp, "on")?.is_decline()),
    "",
    |out: Result<bool, TestError>| assert!(matches!(out, Ok(true)))
  );
}

// The typed-keyword mapping macro is a consumer surface: the test module invokes
// it (naming dialect keyword nodes is allowed for tests) to prove the generated
// atoms commit, decline, and map onto the concrete `On`/`Type` nodes.
#[cfg(feature = "graphql")]
typed_keyword_atom!(
  kw_on / try_kw_on => "on" => smear_lexer::keywords::On,
  kw_type / try_kw_type => "type" => smear_lexer::keywords::Type,
);

#[cfg(feature = "graphql")]
#[test]
fn kw_on_commits_on_on() {
  drive_all!(
    Fatal,
    |inp| {
      let on = kw_on(inp)?;
      assert_eq!(on.span(), &SimpleSpan::new(0, 2));
      Ok(())
    },
    "on",
    |out: Result<(), TestError>| assert!(out.is_ok())
  );
}

#[cfg(feature = "graphql")]
#[test]
fn kw_on_errors_on_wrong_keyword() {
  drive_all!(
    Fatal,
    |inp| kw_on(inp).map(|_| ()),
    "type",
    |out: Result<(), TestError>| assert!(out.is_err())
  );
  drive_all!(
    Verbose::<TestError>::new(),
    |inp| kw_on(inp).map(|_| ()),
    "type",
    |out: Result<(), TestError>| assert!(out.is_err())
  );
}

#[cfg(feature = "graphql")]
#[test]
fn kw_on_errors_on_empty_input() {
  drive_all!(Fatal, |inp| kw_on(inp).map(|_| ()), "", |out: Result<
    (),
    TestError,
  >| assert!(
    out.is_err()
  ));
  drive_all!(
    Verbose::<TestError>::new(),
    |inp| kw_on(inp).map(|_| ()),
    "",
    |out: Result<(), TestError>| assert!(out.is_err())
  );
}

#[cfg(feature = "graphql")]
#[test]
fn try_kw_on_accepts_on() {
  drive_all!(
    Fatal,
    |inp| {
      let attempt = try_kw_on(inp)?;
      assert!(attempt.is_accept());
      assert_eq!(attempt.unwrap_accept().span(), &SimpleSpan::new(0, 2));
      Ok(())
    },
    "on",
    |out: Result<(), TestError>| assert!(out.is_ok())
  );
}

#[cfg(feature = "graphql")]
#[test]
fn try_kw_on_declines_on_type_and_leaves_it() {
  drive_all!(
    Fatal,
    |inp| {
      let declined = try_kw_on(inp)?.is_decline();
      // The untouched `type` keyword is accepted by its own typed declining atom,
      // asserting the leftover's type rather than mere presence.
      let leftover = try_kw_type(inp)?;
      let accepted_type = leftover.is_accept();
      Ok((declined, accepted_type))
    },
    "type",
    |out: Result<(bool, bool), TestError>| assert!(matches!(out, Ok((true, true))))
  );
}

#[cfg(feature = "graphql")]
#[test]
fn kw_type_commits_on_type() {
  drive_all!(
    Fatal,
    |inp| {
      let ty = kw_type(inp)?;
      assert_eq!(ty.span(), &SimpleSpan::new(0, 4));
      Ok(())
    },
    "type",
    |out: Result<(), TestError>| assert!(out.is_ok())
  );
}
