//! Every resource-limit refusal returned by [`LosslessLexer::lex`](super::LosslessLexer) carries
//! the offending lexeme's span, for both dialects, both limit axes, and both source families.

macro_rules! dialect_tests {
  ($modname:ident, $dialect:ident, $mk_state:expr) => {
    mod $modname {
      use tokora::{Lexer as _, SimpleSpan, state::LimitExceeded};

      use crate::{
        $dialect::{
          error::{LexerErrorData, LexerErrors},
          lossless::LosslessLexer,
        },
        limits::LosslessLimits,
      };

      fn next_error<'a, L, Char>(lexer: &mut L) -> LexerErrors<Char, LimitExceeded>
      where
        L: tokora::Lexer<
            'a,
            Span = SimpleSpan,
            Token: tokora::Token<'a, Error = LexerErrors<Char, LimitExceeded>>,
          >,
        Char: core::fmt::Debug,
      {
        loop {
          match lexer.lex() {
            Some(Ok(_)) => {}
            Some(Err(errors)) => return errors,
            None => panic!("expected an error before end of input"),
          }
        }
      }

      fn assert_limit_trip<'a, L, Char>(
        mut lexer: L,
        expected_span: SimpleSpan,
        is_expected_kind: fn(&LimitExceeded) -> bool,
        label: &str,
      ) where
        L: tokora::Lexer<
            'a,
            Span = SimpleSpan,
            Token: tokora::Token<'a, Error = LexerErrors<Char, LimitExceeded>>,
          >,
        Char: core::fmt::Debug,
      {
        let errors = next_error(&mut lexer);
        assert_eq!(errors.len(), 1, "{label}: {errors:?}");
        assert!(
          matches!(errors[0].data(), LexerErrorData::State(limit) if is_expected_kind(limit)),
          "{label}: unexpected error data: {errors:?}"
        );
        assert_eq!(
          errors[0].span(),
          expected_span,
          "{label}: error span must match the offending lexeme"
        );
        assert_eq!(
          lexer.span(),
          expected_span,
          "{label}: lexer span must match the offending lexeme"
        );
        assert!(lexer.lex().is_none(), "{label}: lexer must latch");
        assert!(lexer.lex().is_none(), "{label}: lexer must stay latched");
      }

      #[test]
      fn depth_limit_trip_carries_the_offending_opener_span() {
        for (src, opener) in [
          ("query { f { a } }", 10..11),
          ("query { [1] }", 8..9),
          ("query { f(a: 1) }", 9..10),
        ] {
          let expected = SimpleSpan::new(opener.start, opener.end);
          let state = ($mk_state)(LosslessLimits::with_max_nesting_depth(1));
          assert_limit_trip(
            LosslessLexer::<&str>::with_state(src, state),
            expected,
            LimitExceeded::is_recursion,
            &std::format!("&str depth trip on {src:?}"),
          );
          assert_limit_trip(
            LosslessLexer::<&[u8]>::with_state(src.as_bytes(), state),
            expected,
            LimitExceeded::is_recursion,
            &std::format!("&[u8] depth trip on {src:?}"),
          );
        }
      }

      #[test]
      fn token_limit_trip_carries_the_offending_lexeme_span() {
        // Covers: max_tokens(0) at offset 0 (not 0..0), trivia space, identifier, closer, and
        // unknown character (`cst_default_error`).
        for (src, ceiling, want) in [
          ("{ a }", 0, 0..1),
          ("{ a b }", 3, 3..4),
          ("{ a b }", 4, 4..5),
          ("{a}", 2, 2..3),
          ("{ ? }", 2, 2..3),
        ] {
          let expected = SimpleSpan::new(want.start, want.end);
          let state = ($mk_state)(LosslessLimits::default().with_max_tokens(ceiling));
          assert_limit_trip(
            LosslessLexer::<&str>::with_state(src, state),
            expected,
            LimitExceeded::is_token,
            &std::format!("&str max_tokens({ceiling}) on {src:?}"),
          );
          assert_limit_trip(
            LosslessLexer::<&[u8]>::with_state(src.as_bytes(), state),
            expected,
            LimitExceeded::is_token,
            &std::format!("&[u8] max_tokens({ceiling}) on {src:?}"),
          );
        }

        // Pre-spent token budget: the first lexeme trips in the rule hook and still carries its
        // full span.
        let mut spent = LosslessLimits::default().with_max_tokens(0);
        spent.increase_token();
        let state = ($mk_state)(spent);
        assert_limit_trip(
          LosslessLexer::<&str>::with_state("query { a }", state),
          SimpleSpan::new(0, 5),
          LimitExceeded::is_token,
          "&str pre-spent token ceiling",
        );
        assert_limit_trip(
          LosslessLexer::<&[u8]>::with_state(b"query { a }", state),
          SimpleSpan::new(0, 5),
          LimitExceeded::is_token,
          "&[u8] pre-spent token ceiling",
        );
      }

      #[test]
      fn ordinary_lexical_errors_pass_through_unchanged() {
        let mut lexer = LosslessLexer::<&str>::new("{ ? }");
        let errors = next_error(&mut lexer);
        assert_eq!(errors.len(), 1, "{errors:?}");
        assert!(
          matches!(errors[0].data(), LexerErrorData::UnknownLexeme(_)),
          "{errors:?}"
        );
        assert_eq!(errors[0].span(), SimpleSpan::new(2, 3));
      }

      #[test]
      fn check_does_not_attribute_a_manual_state_overrun_to_the_prior_token() {
        let state = ($mk_state)(LosslessLimits::with_max_nesting_depth(1));
        let mut lexer = LosslessLexer::<&str>::with_state("query { a }", state);
        assert!(matches!(lexer.lex(), Some(Ok(_))));
        assert_eq!(lexer.span(), SimpleSpan::new(0, 5));

        // Manually push the state past the ceiling without lexing another token.
        *lexer.state_mut() = ($mk_state)({
          let mut limits = LosslessLimits::with_max_nesting_depth(0);
          limits.increase_recursion();
          limits
        });
        let errors = lexer.check().expect_err("state is over the ceiling");
        assert_eq!(errors.len(), 1);
        assert!(matches!(
          errors[0].data(),
          LexerErrorData::State(LimitExceeded::Recursion(_))
        ));
        assert_eq!(
          errors[0].span(),
          SimpleSpan::new(0, 0),
          "check() must not blame the previously lexed valid token"
        );
      }
    }
  };
}

#[cfg(feature = "graphql")]
dialect_tests!(graphql, graphql, |limits: LosslessLimits| limits);

#[cfg(feature = "graphqlx")]
dialect_tests!(
  graphqlx,
  graphqlx,
  crate::graphqlx::lossless::LosslessState::new
);

#[cfg(feature = "graphqlx")]
#[test]
fn graphqlx_angle_bracket_depth_trip_carries_the_offending_angle_span() {
  use tokora::{Lexer as _, SimpleSpan, state::LimitExceeded};

  use crate::{
    graphqlx::{
      error::LexerErrorData,
      lossless::{LosslessLexer, LosslessState},
    },
    limits::LosslessLimits,
  };

  let src = "type T { f: A<B<Int>> }";
  let state = LosslessState::new(LosslessLimits::with_max_nesting_depth(2));
  let expected = SimpleSpan::new(15, 16);

  for (label, result) in [
    ("&str", {
      let mut lexer = LosslessLexer::<&str>::with_state(src, state);
      let err = loop {
        match lexer.lex() {
          Some(Ok(_)) => {}
          Some(Err(err)) => break err,
          None => panic!("expected `<` depth trip"),
        }
      };
      (
        err.len(),
        err[0].span(),
        matches!(
          err[0].data(),
          LexerErrorData::State(LimitExceeded::Recursion(_))
        ),
        lexer.span(),
      )
    }),
    ("&[u8]", {
      let mut lexer = LosslessLexer::<&[u8]>::with_state(src.as_bytes(), state);
      let err = loop {
        match lexer.lex() {
          Some(Ok(_)) => {}
          Some(Err(err)) => break err,
          None => panic!("expected `<` depth trip"),
        }
      };
      (
        err.len(),
        err[0].span(),
        matches!(
          err[0].data(),
          LexerErrorData::State(LimitExceeded::Recursion(_))
        ),
        lexer.span(),
      )
    }),
  ] {
    assert_eq!(result, (1, expected, true, expected), "{label}");
  }
}
