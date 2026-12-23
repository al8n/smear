//! What the lossless door lends for the records a hand-written root emits: one whose payload holds
//! no member, one that holds the door's own variant beside an ordinary error, one that holds
//! nothing but that variant, one on the warning channel, and a recovery hole.
//!
//! And what the parse's ceiling on kept diagnostics makes of those records: a record refused past
//! it counts one error whatever it held, the door's variant alone included; a ceiling of zero
//! keeps no record and the parse still has its errors; a refused warning or hole is counted
//! nowhere; and the door's own budget refusal stands beside a full ceiling.
//!
//! No production emits the records with no member or with the door's variant, nor one on the
//! warning channel, and a production's hole never comes alone, so each root here is written by
//! hand and handed to the door itself, as the cells of the lossless tree's own `tests.rs` are.
//! They stand here because the hand-over is this layer's: the layer counts and forwards exactly
//! what the door lends.

use std::vec::Vec;

use smear_lexer::{SyntaxErrorKind, limits::LosslessLimits};
use tokora::{InputRef, SimpleSpan, cache::DefaultCache, cst::Sink, span::Spanned};

use crate::{
  graphql::{
    GraphQL,
    error::{Error as DialectError, ErrorData},
    lossless::{
      GraphqlLosslessErrorValue, GraphqlLosslessErrors, GraphqlLosslessLexer, Parse,
      runner::{LosslessEmitter, parse_lossless_document},
    },
  },
  lossless::depth::RootStop,
};

type Lx<'inp> = GraphqlLosslessLexer<'inp, str>;
type Ctx<'inp> = (
  Sink<'inp, Lx<'inp>, LosslessEmitter<'inp>>,
  DefaultCache<'inp, Lx<'inp>>,
);
type Errs<'inp> = GraphqlLosslessErrors<&'inp str>;

/// One lent error, as a cell reads it: its kind, and where its span starts and ends.
type Lent = (SyntaxErrorKind, usize, usize);

/// Forty names and the spaces between them, so the small ceiling below is reached well inside
/// the source.
const SRC: &str =
  "a b c d e f g h i j k l m n o p q r s t a b c d e f g h i j k l m n o p q r s t ";

/// What the door lends for [`SRC`] under `root` and a produce-event ceiling, in order, and how
/// many error diagnostics the finished parse holds.
fn lent_by<R>(ceiling: usize, root: R) -> (Vec<Lent>, usize)
where
  R: for<'c> FnOnce(
    &mut InputRef<'static, 'c, Lx<'static>, Ctx<'static>, GraphQL>,
    &mut RootStop,
  ) -> Result<(), Errs<'static>>,
{
  let mut lent: Vec<Lent> = Vec::new();
  let parse = parse_lossless_document(
    SRC,
    LosslessLimits::default().with_max_produce_events(ceiling),
    root,
    |error: &GraphqlLosslessErrorValue<&'static str>| {
      lent.push((error.kind(), error.span().start(), error.span().end()));
    },
  );
  let errors = parse
    .diagnostics()
    .iter()
    .filter(|diagnostic| diagnostic.severity() == tokora::emitter::Severity::Error)
    .count();
  (lent, errors)
}

/// What the door lends for [`SRC`] under `root` and `limits`, in order, and the parse it answers.
fn under<R>(limits: LosslessLimits, root: R) -> (Vec<Lent>, Parse)
where
  R: for<'c> FnOnce(
    &mut InputRef<'static, 'c, Lx<'static>, Ctx<'static>, GraphQL>,
    &mut RootStop,
  ) -> Result<(), Errs<'static>>,
{
  let mut lent: Vec<Lent> = Vec::new();
  let parse = parse_lossless_document(
    SRC,
    limits,
    root,
    |error: &GraphqlLosslessErrorValue<&'static str>| {
      lent.push((error.kind(), error.span().start(), error.span().end()));
    },
  );
  (lent, parse)
}

/// How many of `parse`'s diagnostics are errors.
fn error_diagnostics(parse: &Parse) -> usize {
  parse
    .diagnostics()
    .iter()
    .filter(|diagnostic| diagnostic.severity() == tokora::emitter::Severity::Error)
    .count()
}

/// A root that emits an empty container on the error channel and reads the source to its end.
fn emits_empty<'inp>(
  inp: &mut InputRef<'inp, '_, Lx<'inp>, Ctx<'inp>, GraphQL>,
  _stop: &mut RootStop,
) -> Result<(), Errs<'inp>> {
  let _ = inp.emit_error(Spanned::new(SimpleSpan::new(3, 4), Errs::default()));
  inp.skip_while(|_| true)?;
  Ok(())
}

/// The same on the warning channel.
fn emits_empty_warning<'inp>(
  inp: &mut InputRef<'inp, '_, Lx<'inp>, Ctx<'inp>, GraphQL>,
  _stop: &mut RootStop,
) -> Result<(), Errs<'inp>> {
  let _ = inp.emit_warning(Spanned::new(SimpleSpan::new(5, 6), Errs::default()));
  inp.skip_while(|_| true)?;
  Ok(())
}

/// A root that emits the door's own variant and an ordinary error in one container, at the
/// ordinary error's span, and reads the source to its end.
fn emits_mixed<'inp>(
  inp: &mut InputRef<'inp, '_, Lx<'inp>, Ctx<'inp>, GraphQL>,
  _stop: &mut RootStop,
) -> Result<(), Errs<'inp>> {
  let ordinary = SimpleSpan::new(1, 2);
  let mut mixed = Errs::from(DialectError::new(
    SimpleSpan::new(0, 0),
    ErrorData::TokenBudgetExhausted,
  ));
  mixed.extend(core::iter::once(DialectError::new(
    ordinary,
    ErrorData::FloatOverflow("x"),
  )));
  let _ = inp.emit_error(Spanned::new(ordinary, mixed));
  inp.skip_while(|_| true)?;
  Ok(())
}

/// A root that emits a container holding nothing but the door's own variant, with nothing
/// refused, and reads the source to its end.
fn emits_the_doors_variant_alone<'inp>(
  inp: &mut InputRef<'inp, '_, Lx<'inp>, Ctx<'inp>, GraphQL>,
  _stop: &mut RootStop,
) -> Result<(), Errs<'inp>> {
  let forged = SimpleSpan::new(0, 0);
  let _ = inp.emit_error(Spanned::new(
    forged,
    Errs::from(DialectError::new(forged, ErrorData::TokenBudgetExhausted)),
  ));
  inp.skip_while(|_| true)?;
  Ok(())
}

/// A root that records a recovery hole of no token, which has a span and no payload, and reads
/// the source to its end.
fn emits_a_hole<'inp>(
  inp: &mut InputRef<'inp, '_, Lx<'inp>, Ctx<'inp>, GraphQL>,
  _stop: &mut RootStop,
) -> Result<(), Errs<'inp>> {
  let _ = inp.emit_skipped_region(SimpleSpan::new(1, 2), 0);
  inp.skip_while(|_| true)?;
  Ok(())
}

/// A root that emits two records of two ordinary errors each, at `1..2` and then at `3..4`, and
/// reads the source to its end.
fn emits_two_pairs<'inp>(
  inp: &mut InputRef<'inp, '_, Lx<'inp>, Ctx<'inp>, GraphQL>,
  _stop: &mut RootStop,
) -> Result<(), Errs<'inp>> {
  let first = SimpleSpan::new(1, 2);
  let mut first_pair = Errs::from(DialectError::new(first, ErrorData::FloatOverflow("x")));
  first_pair.extend(core::iter::once(DialectError::new(
    first,
    ErrorData::FloatOverflow("y"),
  )));
  let _ = inp.emit_error(Spanned::new(first, first_pair));
  let second = SimpleSpan::new(3, 4);
  let mut second_pair = Errs::from(DialectError::new(second, ErrorData::FloatOverflow("x")));
  second_pair.extend(core::iter::once(DialectError::new(
    second,
    ErrorData::FloatOverflow("y"),
  )));
  let _ = inp.emit_error(Spanned::new(second, second_pair));
  inp.skip_while(|_| true)?;
  Ok(())
}

/// A root that emits a record of one ordinary error at `1..2`, then a record holding nothing but
/// the door's own variant at `0..0`, with nothing refused, and reads the source to its end.
fn emits_an_error_then_the_doors_variant<'inp>(
  inp: &mut InputRef<'inp, '_, Lx<'inp>, Ctx<'inp>, GraphQL>,
  _stop: &mut RootStop,
) -> Result<(), Errs<'inp>> {
  let ordinary = SimpleSpan::new(1, 2);
  let _ = inp.emit_error(Spanned::new(
    ordinary,
    Errs::from(DialectError::new(ordinary, ErrorData::FloatOverflow("x"))),
  ));
  let forged = SimpleSpan::new(0, 0);
  let _ = inp.emit_error(Spanned::new(
    forged,
    Errs::from(DialectError::new(forged, ErrorData::TokenBudgetExhausted)),
  ));
  inp.skip_while(|_| true)?;
  Ok(())
}

/// A kept record always lends: one whose payload holds no member lends one `invalid-syntax` error
/// at the record's own span, which is the one error diagnostic the parse holds for it.
#[test]
fn a_record_with_no_member_lends_one_invalid_syntax_error_at_its_span() {
  let (lent, errors) = lent_by(usize::MAX, emits_empty);
  assert_eq!(lent, [(SyntaxErrorKind::InvalidSyntax, 3, 4)]);
  assert_eq!(errors, 1);
}

/// The error the door makes for such a record reads as the lexer's own `invalid-syntax` error
/// does. The door spells that message itself, because a lossless tree names no lexer kind, and
/// this is what holds the two spellings together.
#[test]
fn the_error_made_for_a_record_with_no_member_has_its_kinds_message() {
  let mut messages: Vec<std::string::String> = Vec::new();
  let _ = parse_lossless_document(
    SRC,
    LosslessLimits::default(),
    emits_empty,
    |error: &GraphqlLosslessErrorValue<&'static str>| messages.push(error.to_string()),
  );
  assert_eq!(messages, [SyntaxErrorKind::InvalidSyntax.message()]);
}

/// The hand-over is of the error channel: a warning's payload is kept in the parse and not lent.
#[test]
fn a_warning_is_not_lent() {
  let (lent, errors) = lent_by(usize::MAX, emits_empty_warning);
  assert!(lent.is_empty(), "{lent:?}");
  assert_eq!(errors, 0);
}

/// A recovery hole has no payload, so it has nothing to lend: the parse keeps its record, which
/// is no error, and the hand-over passes it by.
#[test]
fn a_recovery_hole_is_kept_in_the_parse_and_not_lent() {
  let mut lent = 0usize;
  let parse = parse_lossless_document(
    SRC,
    LosslessLimits::default(),
    emits_a_hole,
    |_: &GraphqlLosslessErrorValue<&'static str>| lent += 1,
  );
  assert_eq!(lent, 0);
  let holes: Vec<Option<usize>> = parse
    .diagnostics()
    .iter()
    .map(|diagnostic| diagnostic.skipped_tokens())
    .collect();
  assert_eq!(holes, [Some(0)]);
  assert!(!parse.has_errors());
}

/// A grammar-emitted budget member is never lent, even inside a payload the parse keeps for its
/// other member, which is lent.
#[test]
fn a_mixed_payload_lends_its_ordinary_member_and_not_the_budget_member() {
  let (lent, errors) = lent_by(usize::MAX, emits_mixed);
  assert_eq!(lent, [(SyntaxErrorKind::FloatOverflow, 1, 2)]);
  assert_eq!(errors, 1);
}

/// A record the door drops is not lent: with nothing refused, a payload of the door's variant
/// alone leaves no diagnostic and no lent error.
#[test]
fn a_payload_of_the_doors_variant_alone_is_dropped_and_lends_nothing() {
  let (lent, errors) = lent_by(usize::MAX, emits_the_doors_variant_alone);
  assert!(lent.is_empty(), "{lent:?}");
  assert_eq!(errors, 0);
}

/// When the durable budget refuses, the door's own refusal is lent once, last, at the refusal's
/// place, behind what the grammar emitted; and each lent error has its error diagnostic.
#[test]
fn the_doors_refusal_is_lent_once_and_last() {
  let (lent, errors) = lent_by(4, emits_mixed);
  assert_eq!(
    lent,
    [
      (SyntaxErrorKind::FloatOverflow, 1, 2),
      (SyntaxErrorKind::TokenBudget, 4, 4),
    ]
  );
  assert_eq!(errors, 2);

  let (lent, errors) = lent_by(4, emits_the_doors_variant_alone);
  assert_eq!(lent, [(SyntaxErrorKind::TokenBudget, 4, 4)]);
  assert_eq!(errors, 1);
}

/// A record refused past the ceiling on kept diagnostics counts one error, whatever it held: its
/// payload is dropped before the door could lend a member of it. Two records of two errors each
/// lend four under the default; under a ceiling of one record the first record's two are lent and
/// the second is one refused error, so the layer counts three where the uncapped parse counts
/// four.
#[test]
fn a_refused_record_counts_one_whatever_it_held() {
  let (lent, parse) = under(LosslessLimits::default(), emits_two_pairs);
  assert_eq!(
    lent,
    [
      (SyntaxErrorKind::FloatOverflow, 1, 2),
      (SyntaxErrorKind::FloatOverflow, 1, 2),
      (SyntaxErrorKind::FloatOverflow, 3, 4),
      (SyntaxErrorKind::FloatOverflow, 3, 4),
    ]
  );
  assert_eq!(parse.refused_errors(), 0);
  assert_eq!(error_diagnostics(&parse), 2);

  let (lent, parse) = under(
    LosslessLimits::default().with_max_diagnostics(1),
    emits_two_pairs,
  );
  assert_eq!(
    lent,
    [
      (SyntaxErrorKind::FloatOverflow, 1, 2),
      (SyntaxErrorKind::FloatOverflow, 1, 2),
    ]
  );
  assert_eq!(parse.refused_errors(), 1);
  assert_eq!(error_diagnostics(&parse), 1);
  assert_eq!(
    lent.len() + parse.refused_errors(),
    3,
    "the layer's count under the ceiling"
  );
}

/// A record that holds nothing but the door's own variant is dropped when it is kept, and counted
/// when it is refused: the emitter refuses it before the door could classify it. Under the default
/// the one ordinary error is lent and nothing is refused; under a ceiling of one record the same
/// error is lent and the record of the door's variant is one refused error. A ceiling of zero
/// refuses that record alone, and the parse then has an error it does not have under the default.
#[test]
fn a_refused_record_of_the_doors_variant_alone_is_still_counted() {
  let (lent, parse) = under(
    LosslessLimits::default(),
    emits_an_error_then_the_doors_variant,
  );
  assert_eq!(lent, [(SyntaxErrorKind::FloatOverflow, 1, 2)]);
  assert_eq!(parse.refused_errors(), 0);

  let (lent, parse) = under(
    LosslessLimits::default().with_max_diagnostics(1),
    emits_an_error_then_the_doors_variant,
  );
  assert_eq!(lent, [(SyntaxErrorKind::FloatOverflow, 1, 2)]);
  assert_eq!(parse.refused_errors(), 1);

  let (lent, parse) = under(
    LosslessLimits::default().with_max_diagnostics(0),
    emits_the_doors_variant_alone,
  );
  assert!(lent.is_empty(), "{lent:?}");
  assert!(parse.diagnostics().is_empty());
  assert_eq!(parse.refused_errors(), 1);
  assert!(parse.has_errors());

  let (_, parse) = under(LosslessLimits::default(), emits_the_doors_variant_alone);
  assert!(!parse.has_errors());
}

/// A ceiling of zero keeps no record, lends nothing, and still counts the error the parse found,
/// so the parse has an error with no diagnostic.
#[test]
fn a_ceiling_of_zero_keeps_no_record_and_the_parse_still_has_errors() {
  let (lent, parse) = under(
    LosslessLimits::default().with_max_diagnostics(0),
    emits_empty,
  );
  assert!(lent.is_empty(), "{lent:?}");
  assert!(parse.diagnostics().is_empty());
  assert_eq!(parse.refused_errors(), 1);
  assert!(parse.has_errors());
}

/// Past the ceiling only errors are counted: a refused warning and a refused recovery hole leave
/// no diagnostic, no count and no error.
#[test]
fn a_refused_warning_and_a_refused_hole_are_counted_nowhere() {
  let (lent, parse) = under(
    LosslessLimits::default().with_max_diagnostics(0),
    emits_empty_warning,
  );
  assert!(lent.is_empty(), "{lent:?}");
  assert!(parse.diagnostics().is_empty());
  assert_eq!(parse.refused_errors(), 0);
  assert!(!parse.has_errors());

  let (lent, parse) = under(
    LosslessLimits::default().with_max_diagnostics(0),
    emits_a_hole,
  );
  assert!(lent.is_empty(), "{lent:?}");
  assert!(parse.diagnostics().is_empty());
  assert_eq!(parse.refused_errors(), 0);
  assert!(!parse.has_errors());
}

/// The door's own budget refusal is not the emitter's, so no ceiling on kept diagnostics refuses
/// it. Under a produce-event ceiling of 4 and a ceiling of one record, the grammar's record and
/// the door's refusal are both kept and both lent; under a ceiling of zero the grammar's record is
/// refused and counted, and the refusal is still the parse's one diagnostic and its one lent
/// error.
#[test]
fn the_doors_refusal_stands_beside_a_full_ceiling() {
  let budget = LosslessLimits::default().with_max_produce_events(4);

  let (lent, parse) = under(budget.with_max_diagnostics(1), emits_mixed);
  assert_eq!(
    lent,
    [
      (SyntaxErrorKind::FloatOverflow, 1, 2),
      (SyntaxErrorKind::TokenBudget, 4, 4),
    ]
  );
  assert_eq!(parse.diagnostics().len(), 2);
  assert_eq!(parse.refused_errors(), 0);

  let (lent, parse) = under(budget.with_max_diagnostics(0), emits_mixed);
  assert_eq!(lent, [(SyntaxErrorKind::TokenBudget, 4, 4)]);
  assert_eq!(parse.diagnostics().len(), 1);
  assert_eq!(parse.refused_errors(), 1);
  assert!(parse.has_errors());
}

/// The door positions an unspanned (`0..0`) lexer state refusal at the emitter record's non-empty
/// span, leaves an already-positioned state refusal untouched, leaves an empty record span
/// untouched (never synthesizing a span), and leaves ordinary lexical errors untouched.
#[test]
fn state_refusal_positioning_preserves_spans_and_never_synthesizes_empty_ones() {
  use smear_lexer::{
    error::BadStateError as _,
    graphql::error::{LexerError, LexerErrorData, LexerErrors},
  };
  use tokora::diagnostic::Diagnose as _;

  let mut depth_limits = LosslessLimits::with_max_nesting_depth(0);
  depth_limits.increase_recursion();
  let depth_trip = depth_limits.check().expect_err("depth exceeded");

  let mut token_limits = LosslessLimits::default().with_max_tokens(0);
  token_limits.increase_token();
  let token_trip = token_limits.check().expect_err("token exceeded");

  let mut lent: Vec<(SyntaxErrorKind, SimpleSpan, Option<SimpleSpan>)> = Vec::new();
  let _ = parse_lossless_document(
    SRC,
    LosslessLimits::default(),
    |inp: &mut InputRef<'static, '_, Lx<'static>, Ctx<'static>, GraphQL>, _stop: &mut RootStop| {
      // Unspanned depth trip at a non-empty token span -> positioned at 9..10.
      let _ = inp.emit_error(Spanned::new(
        SimpleSpan::new(9, 10),
        Errs::from(LexerErrors::from(depth_trip)),
      ));
      // Unspanned token trip at offset 0 (0..1) -> positioned at 0..1, not 0..0.
      let _ = inp.emit_error(Spanned::new(
        SimpleSpan::new(0, 1),
        Errs::from(LexerErrors::from(token_trip)),
      ));
      // Empty record spans (0..0 and 5..5) -> never synthesized, stay 0..0.
      let _ = inp.emit_error(Spanned::new(
        SimpleSpan::new(0, 0),
        Errs::from(LexerErrors::from(depth_trip)),
      ));
      let _ = inp.emit_error(Spanned::new(
        SimpleSpan::new(5, 5),
        Errs::from(LexerErrors::from(token_trip)),
      ));
      // Pre-positioned state refusal (10..11) at a different record span (20..21) -> preserved.
      let _ = inp.emit_error(Spanned::new(
        SimpleSpan::new(20, 21),
        Errs::from(LexerErrors::bad_state(SimpleSpan::new(10, 11), depth_trip)),
      ));
      // Ordinary lexical error -> untouched.
      let _ = inp.emit_error(Spanned::new(
        SimpleSpan::new(4, 5),
        Errs::from(LexerErrors::from(LexerError::unknown_char(
          SimpleSpan::new(4, 5),
          '?',
          4,
        ))),
      ));
      inp.skip_while(|_| true)?;
      Ok(())
    },
    |error: &GraphqlLosslessErrorValue<&'static str>| {
      if let ErrorData::Lexer(batch) = error.data()
        && let Some(first) = batch.first()
        && matches!(first.data(), LexerErrorData::State(_))
      {
        assert_eq!(error.span(), SimpleSpan::new(0, 0));
      }
      lent.push((error.kind(), error.span(), error.primary().span()));
    },
  );

  assert_eq!(
    lent,
    [
      (
        SyntaxErrorKind::ResourceLimit,
        SimpleSpan::new(0, 0),
        Some(SimpleSpan::new(9, 10)),
      ),
      (
        SyntaxErrorKind::ResourceLimit,
        SimpleSpan::new(0, 0),
        Some(SimpleSpan::new(0, 1)),
      ),
      (
        SyntaxErrorKind::ResourceLimit,
        SimpleSpan::new(0, 0),
        Some(SimpleSpan::new(0, 0)),
      ),
      (
        SyntaxErrorKind::ResourceLimit,
        SimpleSpan::new(0, 0),
        Some(SimpleSpan::new(0, 0)),
      ),
      (
        SyntaxErrorKind::ResourceLimit,
        SimpleSpan::new(0, 0),
        Some(SimpleSpan::new(10, 11)),
      ),
      (
        SyntaxErrorKind::UnknownCharacter,
        SimpleSpan::new(0, 0),
        Some(SimpleSpan::new(4, 5)),
      ),
    ]
  );
}
