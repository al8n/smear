//! The `MaybeTerminal` arm census: which errors end the parse.

use smear_lexer::{
  SyntaxErrorKind,
  error::BadStateError,
  graphql::{
    error::LexerErrors,
    syntactic::{SyntacticLimits, SyntacticTokenKind},
  },
  tk::{Failure, Limits, PResult, ParserContext, parse},
};
use tokora::{SimpleSpan as Span, emitter::Verbose, error::MaybeTerminal};

use crate::graphql::{
  GraphQL,
  error::{
    Error, ErrorData, Errors, Expectation, GraphqlError, GraphqlErrors, ObjectFieldValueHint,
    UnexpectedEnd,
  },
  syntactic::{self, GraphqlInput, GraphqlLexer},
};

/// An accepting context, so that a budget's test is about the read rather than about the emitter.
type Vx<'inp> = ParserContext<
  'inp,
  GraphqlLexer<'inp, str>,
  GraphqlErrors<&'inp str>,
  Verbose<GraphqlErrors<&'inp str>, Span, GraphQL>,
  GraphQL,
>;

/// Runs `f` over `src`, which may read `budget` tokens and lexer errors together.
fn budgeted<'inp, O>(
  f: impl FnMut(&mut GraphqlInput<'inp, Vx<'inp>>) -> PResult<'inp, O, Vx<'inp>>,
  src: &'inp str,
  budget: usize,
) -> Result<O, GraphqlErrors<&'inp str>> {
  let limits = Limits {
    items: budget,
    ..Limits::DEFAULT
  };
  parse::parse_with::<Vx<'inp>, _>(f, src, SyntacticLimits::new(), Verbose::default(), limits)
    .0
    .map_err(Failure::into_error)
}

/// The error this census is written over, keyed the way the **lossless** door keys it: the state
/// error is a real budget rather than `()`, because that is what makes the `Lexer` arm's question
/// a real one.
type Data = ErrorData<&'static str, SyntacticTokenKind, char, Expectation, StateErr>;
type Err = Error<&'static str, SyntacticTokenKind, char, Expectation, StateErr>;
type Errs = Errors<&'static str, SyntacticTokenKind, char, Expectation, StateErr>;

/// A stand-in for `smear_lexer::limits`'s `LimitExceeded`. The arm asks whether the *variant* is
/// `State`, not what the payload is, so any inhabited type exercises it — and using one of this
/// crate's own keeps the test out of the lexer's feature matrix.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
struct StateErr;

/// Every arm of [`ErrorData`]'s [`MaybeTerminal`] impl, asserted at the value rather than through
/// a parse.
///
/// # Why this is not an end-to-end cell
///
/// Two of the three `true` arms cannot be reached through a shipped door. A `Lexer` error only
/// becomes an `Err` on the parser's channel when the **emitter rejects** its diagnostic, and both
/// lossless doors pin `Verbose`, which never rejects; with an accepting emitter a lexer state trip
/// latches tokora's poison boundary instead, the root loop's peek answers `None`, and the loop
/// exits `Ok` with no error to classify at all. So the arm is live only for a consumer with a
/// fail-fast emitter over this dialect's own container — which is precisely the caller tokora's
/// rule tells to write it, and precisely the caller no in-tree parse is.
///
/// That was measured rather than assumed: flipping the `Lexer` arm to `false` left every cell in
/// `nesting_depth.rs` green, including the rejecting-emitter matrix, whose error type is its own
/// rather than this container. A predicate no test can redden is a predicate that will drift, so
/// the arm is pinned here, at the value.
#[test]
fn the_terminal_arms_answer_for_every_variant() {
  let span = Span::new(0, 1);

  // ── `true`: a limit the runtime refused ──
  assert!(
    Data::NestingLimitExceeded.is_terminal(),
    "a frame budget is never cleared by more input"
  );
  assert!(
    GraphqlError::<&str>::nesting_limit_exceeded(span)
      .into_data()
      .is_terminal(),
    "the constructor `descend` reaches the variant through must agree with the arm"
  );

  assert!(
    Data::TokenBudgetExhausted.is_terminal(),
    "a durable token budget that has refused is never cleared by more input: the tally is \
     monotone, outside every rollback, and has no public mutator"
  );
  assert!(
    GraphqlError::<&str>::token_budget_exhausted(span)
      .into_data()
      .is_terminal(),
    "the constructor `drain_unless_stopped` reaches the variant through must agree with the arm — \
     and this arm carries more weight than the descent one, because tokora refuses the item \
     silently and this value is the only report a refused document has"
  );

  let tripped: LexerErrors<char, StateErr> = LexerErrors::bad_state(span, StateErr);
  assert!(
    Data::Lexer(tripped).is_terminal(),
    "a `State` refusal in the lexer arm is a spent budget: the arm tokora's rule names, and the \
     one a scanner trip lands on unmarked when the emitter rejects its diagnostic"
  );

  // ── `false`: the same arm holding malformed input rather than a refused limit ──
  let malformed: LexerErrors<char, StateErr> = LexerErrors::default();
  assert!(
    !Data::Lexer(malformed).is_terminal(),
    "an empty lexer-error container holds no refusal, so the arm must not answer on the variant \
     alone"
  );

  // ── delegated: the value decides, not the variant ──
  let hint = UnexpectedEnd::with_name(
    0usize,
    tokora::utils::CowStr::from_static("object field value"),
    ObjectFieldValueHint::Value,
  );
  assert!(
    !Data::UnexpectedEndOfObjectFieldValue(hint.clone()).is_terminal(),
    "a production that ran out of input is a grammar rejection"
  );
  assert!(
    Data::UnexpectedEndOfObjectFieldValue(hint.into_terminal()).is_terminal(),
    "the same variant is terminal when the scanner raised the flag on it"
  );

  // ── the two ends of input, and the pair is the whole of smear issue #177 ──
  //
  // One carrier with two readings, split into two variants because tokora builds both at the same
  // offset and only the variant can carry the difference this far. Asserted TOGETHER: the repair
  // the impl's own note refuses — making the terminal case answer `true` by making *every* end of
  // input answer `true` — passes the first of these two cells and fails the third.
  assert!(
    Data::TerminalEndOfInput.is_terminal(),
    "an end of input standing in for a scanner stop is a stop: no input clears a tripped limit"
  );
  assert!(
    GraphqlError::<&str>::terminal_end_of_input(span)
      .into_data()
      .is_terminal(),
    "the constructor both `From<UnexpectedEot>` impls route to on a marked value must agree with \
     the arm"
  );
  assert!(
    !Data::EndOfInput.is_terminal(),
    "a genuine end of input is a grammar rejection and stays recoverable"
  );
  assert!(
    !GraphqlError::<&str>::unexpected_end_of_input(span)
      .into_data()
      .is_terminal(),
    "and so must the constructor the unmarked arm of both conversions reaches"
  );

  // ── `false`, and affirmatively so: built from what the grammar rejected ──
  assert!(!Data::Other(std::borrow::Cow::Borrowed("x")).is_terminal());
  assert!(
    !Data::Lexical(SyntaxErrorKind::UnknownCharacter).is_terminal(),
    "a malformed lexeme kept by its kind is a grammar rejection, as the note it replaced was"
  );
}

/// The container fold is `any`, so a stop recorded beside an ordinary diagnostic is still a stop.
///
/// # Why the census above cannot ask this, and why nothing that parses can either
///
/// [`ErrorData`]'s arms are what the census covers. Two more [`MaybeTerminal`] impls sit above
/// them — [`Error`]'s delegation and [`Errors`]'s fold — and each is hand-written per dialect,
/// with its own way of being wrong. The fold's is `all` where it says `any`, and **no end-to-end
/// cell can see that one.** Every conversion `lossless_error_impls!` generates ends in
/// `…(span).into()`, and `From<Error> for Errors` is `core::iter::once(error).collect()`, so
/// every container the lossless machinery puts on the parser's error channel holds exactly one
/// error — the one length at which `any` and `all` agree.
///
/// [`Error`]'s delegation is **not** in that position and gets no cell of its own: it is on the
/// path every document-root catch site takes, so `nesting_depth.rs` pins it. The two
/// `Error`-level assertions below are this fold's premise rather than a pin — a fold cannot be
/// read without knowing what its elements answer.
///
/// # This is GraphQLx's twin, and the pairing is the point
///
/// `graphqlx/error/tests/terminal.rs`'s cell of this name came first, and reporting it left the
/// GraphQL half knowingly open. That is the exact shape smear issue #169 is a repair for — a fix
/// that lands in one file and dies there — so leaving it open inside the branch that exists to
/// end that shape was not available. The two impls are verbatim twins over disjoint variant sets;
/// the plants below were run against **this** one, because a plant on the sibling proves the
/// sibling.
///
/// # The multi-element container is reachable, so the fold is a contract and not dead code
///
/// [`Errors`] is public, with [`Extend`], `DerefMut<Target = Vec<_>>` and `From<Vec<_>>`, and
/// tokora's `ParseContext` is caller-implemented. An accumulating context is exactly the consumer
/// the fold's own note describes: the one whose real stop `all` would spend the moment one
/// ordinary diagnostic was recorded beside it.
///
/// # Three cells, three plants, because `all` reddens only the first of them
///
/// `all` fails this test at `[ordinary, stop]` and libtest stops there, which says nothing about
/// the two cells after it — so each was planted on its own, with a fold that is `any` everywhere
/// else:
///
/// * `self.0.is_empty() || …any(…)` → *an empty container holds no stop*. This is the shape
///   `all`'s vacuous truth takes, and it is the cell most easily written and never exercised.
/// * `self.0.last().is_some_and(…)` → *and so is one recorded before it*. A fold that reads one
///   position rather than the set passes both `[ordinary, stop]` and the empty case.
#[test]
fn the_container_fold_keeps_a_stop_that_is_not_alone() {
  fn container(errors: impl IntoIterator<Item = Err>) -> Errs {
    let mut collected = Errs::default();
    collected.extend(errors);
    collected
  }

  let span = Span::new(0, 1);
  let stop = Err::nesting_limit_exceeded(span);
  let ordinary = Err::unclosed_list(span);

  // The premise: what each element answers alone, through `Error`'s delegation to its data.
  assert!(
    stop.is_terminal(),
    "the refusal is the stop this fold exists to keep"
  );
  assert!(
    !ordinary.is_terminal(),
    "an unclosed list is a grammar rejection, not a stop"
  );

  // `n = 1` — the only length any in-tree parse reaches, and where `any` and `all` agree. Listed
  // so that the cells below are visibly the ones doing the work.
  assert!(container([stop.clone()]).is_terminal());
  assert!(!container([ordinary.clone()]).is_terminal());

  // `n = 2`, both orders. `all` answers `false` for each of these, and position must not decide.
  assert!(
    container([ordinary.clone(), stop.clone()]).is_terminal(),
    "a stop recorded after an ordinary diagnostic is still a stop"
  );
  assert!(
    container([stop, ordinary.clone()]).is_terminal(),
    "and so is one recorded before it"
  );
  assert!(
    !container([ordinary.clone(), ordinary]).is_terminal(),
    "two grammar rejections do not add up to a stop"
  );

  // `n = 0`. `all` answers `true` here, which would end a parse that had reported nothing.
  assert!(
    !Errs::default().is_terminal(),
    "an empty container holds no stop"
  );
}

/// A **real parse** that the scanner stops ends in the marked variant.
///
/// # Why the census above is not this claim
///
/// It asks what an arm answers for a value. This asks whether the value exists: an input tells a
/// stop of its own as a `Halt`, apart from every error of the grammar, and a conversion that made
/// the plain end of input of it would pass every arm census and be wrong about every document.
///
/// So this drives a parse whose budget of items runs out, over an accepting emitter, and reads what
/// the stop became. The lossless door converts the same way.
#[test]
fn a_scanner_stop_reaches_this_dialect_marked_and_the_split_keeps_the_mark() {
  use tokora::error::UnexpectedEot;

  /// Walks the document a token at a time, looking before each one.
  fn walk(src: &str, budget: usize) -> Result<(), GraphqlErrors<&str>> {
    budgeted(
      |inp| {
        while inp.peek()?.is_some() {
          inp.next()?;
        }
        Ok(())
      },
      src,
      budget,
    )
  }

  let src = "query A { a { b { c } } } query B { d } query C { e }";

  // Every ceiling the document reaches, so the finding is not one arithmetic coincidence. 20 is
  // the last one under the document's own cost; the control below is the first one over it.
  let mut cells = 0usize;
  for budget in [1usize, 2, 3, 4, 8, 12, 20] {
    let errors = walk(src, budget).expect_err("the budget refuses an item well inside the source");
    let error = errors
      .iter()
      .next()
      .expect("the conversion emits exactly one error");
    assert!(
      matches!(error.data(), ErrorData::TerminalEndOfInput),
      "budget={budget}: a scanner stop reached the conversion and came back as {:?} — the mark was \
       discarded",
      error.data(),
    );
    assert!(
      errors.is_terminal(),
      "budget={budget}: the value a document root reads to decide whether to resynchronise"
    );
    cells += 1;
  }
  assert_eq!(cells, 7, "the cell set collapsed");

  // THE CONTROL, and it is the half a blanket `true` would break: a budget nothing reaches leaves
  // the walk to run out of document, and running out of document is not a stop.
  assert!(
    walk(src, 10_000).is_ok(),
    "a budget no parse reaches must not end anything"
  );

  // AND THE PLAIN END OF INPUT, which the marked cells above must not have swallowed.
  let ordinary: GraphqlErrors<&str> = UnexpectedEot::<usize, GraphQL>::eot_of(11).into();
  let ordinary = ordinary
    .iter()
    .next()
    .expect("the conversion emits exactly one error");
  assert!(
    matches!(ordinary.data(), ErrorData::EndOfInput),
    "an unmarked end of input must still be the recoverable variant: {:?}",
    ordinary.data(),
  );
  assert!(
    !ordinary.is_terminal(),
    "and must still answer `false`, or every recovery in the crate ends at the first short read"
  );
}

/// Every committed read, and the lexer error that a rejecting emitter hands back, keep a stop what it
/// is.
///
/// The budget half runs `IntValue::graphql`, `Name::graphql` and `InputValueDefinition::graphql`
/// under a budget of nothing. The lexer half runs under a **rejecting** emitter, which every
/// syntactic production of this crate ships under, with the lexer's own nesting ceiling at zero: the
/// first bracket is a real refusal of the lexer, which reaches the caller as the batch that
/// `From<LexerErrors>` converts, and not as a `Halt`.
#[test]
fn the_marks_smear_has_to_make_itself_reach_the_caller() {
  use crate::graphql::ast::{InputValue, InputValueDefinition, IntValue, Name as AstName};

  // ── the committed read: at a value leaf, at a name, and at a definition's phase guard ──
  let mut cells = 0usize;
  for (what, errors) in [
    (
      "IntValue::graphql",
      budgeted(|inp| IntValue::<_>::graphql(inp).map(|_| ()), "123", 0)
        .expect_err("a budget of zero refuses the first item"),
    ),
    (
      "Name::graphql",
      budgeted(|inp| AstName::<_>::graphql(inp).map(|_| ()), "Foo", 0)
        .expect_err("a budget of zero refuses the first item"),
    ),
    (
      "InputValueDefinition::graphql",
      budgeted(
        |inp| InputValueDefinition::<_>::graphql(inp).map(|_| ()),
        "a: Int",
        0,
      )
      .expect_err("a budget of zero refuses the first item"),
    ),
  ] {
    let data = errors
      .iter()
      .next()
      .expect("the conversion emits exactly one error")
      .data();
    assert!(
      matches!(data, ErrorData::TerminalEndOfInput),
      "{what}: a refused item reached a public production as {data:?} — the read folded the trip \
       into an absence before the end-of-input routing could see it"
    );
    assert!(errors.is_terminal(), "{what}");
    cells += 1;
  }

  // THE CONTROL. A budget the document does not reach must leave the production alone.
  assert!(
    budgeted(|inp| IntValue::<_>::graphql(inp).map(|_| ()), "123", 8).is_ok(),
    "a budget no parse reaches must not refuse anything"
  );

  // ── the rejected lexer error: `From<LexerErrors>` inspects the batch ──
  //
  // A nesting ceiling of zero, so the opening bracket is the lexer's own `State` refusal. Three
  // sources because the refusal is raised by the depth counter rather than by any one pair.
  for src in ["{ a: 1 }", "[1]", "(1)"] {
    let errors = syntactic::parse_with::<str, _>(
      |inp| InputValue::<_>::graphql(inp).map(|_| ()),
      src,
      SyntacticLimits::with_max_nesting_depth(0),
    )
    .expect_err("a nesting ceiling of zero refuses the first bracket");
    let error = errors
      .iter()
      .next()
      .expect("the conversion emits exactly one error");
    assert!(
      matches!(error.data(), ErrorData::TerminalEndOfInput),
      "{src:?}: a rejected `State` refusal reached the caller as {:?}",
      error.data()
    );
    assert!(errors.is_terminal(), "{src:?}");
    assert_eq!(
      (error.span().start(), error.span().end()),
      (0, 1),
      "{src:?}: the batch's first span, not `0..0` — the refusal is at the bracket the lexer \
       refused to open"
    );
    cells += 1;
  }

  // THE CONTROL, and it is the half that says this is an inspection rather than a rewrite: an
  // ordinary lexical error through the same rejecting emitter stays recoverable, keeps its span,
  // and keeps its own kind.
  for (src, end, kind) in [
    ("\u{1}", 1usize, SyntaxErrorKind::UnknownCharacter),
    ("\"unterminated", 13, SyntaxErrorKind::UnterminatedString),
  ] {
    let errors = syntactic::parse_with::<str, _>(
      |inp| InputValue::<_>::graphql(inp).map(|_| ()),
      src,
      SyntacticLimits::default(),
    )
    .expect_err("neither source lexes");
    let error = errors
      .iter()
      .next()
      .expect("the conversion emits exactly one error");
    assert!(
      matches!(error.data(), ErrorData::Lexical(found) if *found == kind),
      "{src:?}: a malformed lexeme is a grammar rejection, not a scanner stop, and it keeps its \
       kind: {:?}",
      error.data()
    );
    assert!(
      !errors.is_terminal(),
      "{src:?}: recovering past a malformed lexeme is the whole point of recovery"
    );
    assert_eq!(
      (error.span().start(), error.span().end()),
      (0, end),
      "{src:?}: the batch's first span. `0..0` pointed every lexer error at byte zero"
    );
    cells += 1;
  }

  assert_eq!(cells, 8, "the cell set collapsed");
}

/// Every attempt and optional probe in this dialect raises the stop instead of declining.
///
/// A decline commits the caller to a different parse, and an optional production that is absent is a
/// success: neither may stand for a scanner that has stopped.
///
/// # The controls are what make this a split rather than a blanket `Err`
///
/// A decline on an ordinary mismatch must still be a decline, and must still **consume nothing** —
/// the committed end is asserted.
#[test]
fn every_attempt_and_optional_read_raises_the_stop_instead_of_declining() {
  use tokora::ParseAttempt;

  use crate::graphql::ast::{
    BooleanValue, EnumValue, FloatValue, IntValue, NullValue, StringValue, VariablesDefinition,
  };

  /// Asserts one door is terminal at every ceiling below the first that lets it through, and
  /// returns that ceiling. The source is chosen so the production consumes all of it, so every
  /// ceiling below is a real refusal inside the parse.
  macro_rules! sweep {
    ($label:literal, $src:literal, $call:expr) => {{
      let mut first_ok = None;
      for budget in 0..48usize {
        match budgeted($call, $src, budget) {
          Ok(_) => {
            first_ok = Some(budget);
            break;
          }
          Err(errors) => {
            let data = errors
              .iter()
              .next()
              .expect("the conversion emits exactly one error")
              .data();
            assert!(
              matches!(data, ErrorData::TerminalEndOfInput),
              "{} at ceiling {budget}: the refusal reached the caller as {data:?}",
              $label,
            );
            assert!(errors.is_terminal(), "{} at ceiling {budget}", $label);
          }
        }
      }
      first_ok.unwrap_or_else(|| panic!("{}: no ceiling under 48 let it through", $label))
    }};
  }

  // ── the optional production, whose absence is a success ──
  let first_ok = sweep!("VariablesDefinition::graphql", "($x: Int)", |inp| {
    VariablesDefinition::<_>::graphql(inp).map(|_| ())
  });
  assert!(
    first_ok >= 2,
    "the variables-definition sweep covered only {first_ok} ceiling(s)"
  );

  // ── the six public `try_graphql` scalars ──
  //
  // Each on input it matches, so a `Decline` can only stand for the stop. Ceiling zero
  // is the whole sweep here: one token is all any of them reads.
  let mut scalars = 0usize;
  macro_rules! scalar {
    ($label:literal, $src:literal, $call:expr) => {
      let errors = budgeted($call, $src, 0).err().unwrap_or_else(|| {
        panic!(
          "{}: a ceiling of zero must refuse the first item, and this \
                                   attempt returned `Ok` — a decline over a stopped scanner",
          $label
        )
      });
      let data = errors
        .iter()
        .next()
        .expect("the conversion emits exactly one error")
        .data();
      assert!(
        matches!(data, ErrorData::TerminalEndOfInput),
        "{}: {data:?}",
        $label
      );
      assert!(errors.is_terminal(), "{}", $label);
      scalars += 1;
    };
  }
  scalar!("IntValue::try_graphql", "123", |inp| {
    IntValue::<_>::try_graphql(inp).map(|_| ())
  });
  scalar!("FloatValue::try_graphql", "1.5", |inp| {
    FloatValue::<_>::try_graphql(inp).map(|_| ())
  });
  scalar!("StringValue::try_graphql", "\"s\"", |inp| {
    StringValue::<_>::try_graphql(inp).map(|_| ())
  });
  scalar!("BooleanValue::try_graphql", "true", |inp| {
    BooleanValue::<_>::try_graphql(inp).map(|_| ())
  });
  scalar!("NullValue::try_graphql", "null", |inp| {
    NullValue::<_>::try_graphql(inp).map(|_| ())
  });
  scalar!("EnumValue::try_graphql", "FOO", |inp| {
    EnumValue::<_>::try_graphql(inp).map(|_| ())
  });
  assert_eq!(scalars, 6, "the scalar set collapsed");

  // ── THE CONTROLS ──
  //
  // An ordinary mismatch still declines, and still commits nothing.
  let (declined, committed) = budgeted(
    |inp| {
      let attempt = IntValue::<_>::try_graphql(inp)?;
      Ok((matches!(attempt, ParseAttempt::Decline), inp.offset()))
    },
    "true",
    64,
  )
  .expect("an ordinary mismatch is not an error");
  assert!(
    declined,
    "`true` is not an int literal, so the attempt declines"
  );
  assert_eq!(
    committed, 0,
    "a decline must leave the token for the next alternative"
  );

  // A genuine end of input still means the optional production is absent, not stopped.
  assert!(
    budgeted(
      |inp| VariablesDefinition::<_>::graphql(inp).map(|_| ()),
      "",
      0
    )
    .is_ok(),
    "an empty document has no variables definition, and that is not a stop"
  );
  // And so does an ordinary head that is not `(`.
  assert!(
    budgeted(
      |inp| VariablesDefinition::<_>::graphql(inp).map(|_| ()),
      "x",
      64
    )
    .is_ok(),
    "a head that is not `(` means the variables definition is absent"
  );
}
