//! The block's mode across a rewind and across a stop, and what the doors of this dialect make of a parse
//! that was stopped.
//!
//! No tree shows a mode: a driver hands back what was built, and only a root written by hand holds
//! the input after the production returns. So a cell of the first kind runs its own root through the
//! door, and reads the lexer's state there.

use smear_lexer::limits::LosslessLimits;
use tokora::SimpleSpan;

use super::{
  GraphqlxLosslessErrorValue, Lexer, LexerState, Parse, TokenKind,
  document::{document, type_system_document},
  executable::executable_document,
  runner::{DoorInput, LosslessEmitter, parse_lossless_document, profile},
  value::{Constness, value},
};
use crate::{
  graphqlx::error::ErrorData,
  lossless::tk::{Failure, Halt, Limits, Tokens, cst::Sink},
};

/// Runs `cell` as the one root of a door's parse of `src`, its lexer started in `state`, and hands
/// back what `cell` answered.
fn hold<'inp, O>(
  src: &'inp str,
  state: LexerState,
  cell: impl FnOnce(&mut DoorInput<'inp>) -> O,
) -> O {
  let mut answer = None;
  let _ = parse_lossless_document(
    src,
    state,
    |inp| {
      answer = Some(cell(inp));
      Ok(())
    },
    |_| {},
  );
  answer.expect("the door runs its root once")
}

/// A rewind across a block restores the lexer to its state before the block, so what is read after
/// the rewind is lexed outside the block's mode: the prefixed string the block held is a name and a
/// string again.
#[test]
fn a_rewind_across_a_block_restores_the_lexer_outside_the_block() {
  let (before, after, kinds) = hold("const { b\"x\" }", LexerState::default(), |inp| {
    let before = *inp.state();
    let declined = inp.attempt(|inp| {
      let _ = value(inp, Constness::SCHEMA);
      None::<()>
    });
    assert!(declined.is_none());
    let after = *inp.state();
    let mut kinds: Vec<TokenKind> = Vec::new();
    while let Ok(Some(token)) = inp.next() {
      if !token.data().is_trivia() {
        kinds.push(token.data().kind());
      }
    }
    (before, after, kinds)
  });
  assert_eq!(after, before);
  assert!(!after.in_const_block());
  assert_eq!(
    kinds,
    [
      TokenKind::Identifier,
      TokenKind::LBrace,
      TokenKind::Identifier,
      TokenKind::InlineString,
      TokenKind::RBrace,
    ]
  );
}

/// The same rewind across a block that holds a typed form, whose type arguments close with `>>`
/// and hold a comma, and whose fields a separator divides: lexed again outside the block's mode,
/// the separator is a comma, and trivia.
#[test]
fn a_rewind_across_a_typed_form_in_a_block_restores_the_lexer_outside_the_block() {
  const SRC: &str = "const { Pair<A, Box<u8>> { x: 1, y: 2 } }";
  let (before, after, kinds) = hold(SRC, LexerState::default(), |inp| {
    let before = *inp.state();
    let declined = inp.attempt(|inp| {
      let _ = value(inp, Constness::SCHEMA);
      None::<()>
    });
    assert!(declined.is_none());
    let after = *inp.state();
    let mut kinds: Vec<TokenKind> = Vec::new();
    while let Ok(Some(token)) = inp.next() {
      if !token.data().is_trivia() {
        kinds.push(token.data().kind());
      }
    }
    (before, after, kinds)
  });
  assert_eq!(after, before);
  assert!(!after.in_const_block());
  assert_eq!(
    kinds,
    [
      TokenKind::Identifier,
      TokenKind::LBrace,
      TokenKind::Identifier,
      TokenKind::LAngle,
      TokenKind::Identifier,
      TokenKind::Identifier,
      TokenKind::LAngle,
      TokenKind::Identifier,
      TokenKind::RAngle,
      TokenKind::RAngle,
      TokenKind::LBrace,
      TokenKind::Identifier,
      TokenKind::Colon,
      TokenKind::Int,
      TokenKind::Identifier,
      TokenKind::Colon,
      TokenKind::Int,
      TokenKind::RBrace,
      TokenKind::RBrace,
    ]
  );
}

/// The same rewind across a block that holds operators: once the attempt that read the whole block
/// declines, what the block held is lexed outside the block's mode: `<<` is still a shift, `>>` is
/// two closers of type arguments, and `-4` is one signed number.
#[test]
fn a_rewind_across_an_expression_in_a_block_restores_the_lexer_outside_the_block() {
  const SRC: &str = "const { 1 << 2 >> 3 -4 }";
  let (before, after, kinds) = hold(SRC, LexerState::default(), |inp| {
    let before = *inp.state();
    let declined = inp.attempt(|inp| {
      let _ = value(inp, Constness::SCHEMA);
      None::<()>
    });
    assert!(declined.is_none());
    let after = *inp.state();
    let mut kinds: Vec<TokenKind> = Vec::new();
    while let Ok(Some(token)) = inp.next() {
      if !token.data().is_trivia() {
        kinds.push(token.data().kind());
      }
    }
    (before, after, kinds)
  });
  assert_eq!(after, before);
  assert!(!after.in_const_block());
  assert_eq!(
    kinds,
    [
      TokenKind::Identifier,
      TokenKind::LBrace,
      TokenKind::Int,
      TokenKind::Shl,
      TokenKind::Int,
      TokenKind::RAngle,
      TokenKind::RAngle,
      TokenKind::Int,
      TokenKind::Int,
      TokenKind::RBrace,
    ]
  );
}

/// A stop inside a block leaves the lexer in the block: the production writes no state over one, so it
/// stays one. Each of the parse's two ceilings is a cell: the brackets a state may hold open, and the
/// items the input's budget allows.
#[test]
fn a_stop_inside_a_block_leaves_the_lexer_in_the_block() {
  const SRC: &str = "const { ((((1)))) }";
  for (what, limits) in [
    // The block's `{` opens the first bracket and each `(` one more, so a ceiling of three refuses
    // a bracket inside the block.
    (
      "the nesting ceiling",
      LosslessLimits::with_max_nesting_depth(3),
    ),
    // `const`, a space and the `{` are the three items before the block, so a budget of six refuses
    // an item inside it.
    (
      "the token budget",
      LosslessLimits::new().with_max_produce_events(6),
    ),
  ] {
    let (stopped, in_block) = hold(SRC, LexerState::new(limits), |inp| {
      let read = value(inp, Constness::SCHEMA);
      let stopped = read.is_err_and(|failure| failure.halt().is_some());
      (stopped, inp.state().in_const_block())
    });
    assert!(
      stopped,
      "{what}: the refusal inside the block ends the parse"
    );
    assert!(
      in_block,
      "{what}: the production wrote no state over the stop"
    );
  }
}

/// The syntactic layer's texts whose opener stands right behind a typed form's `<`, at a ceiling
/// the `<` passes and that opener does not. The production returns the stop, the lexer is still in the
/// block, and the next read is refused.
#[test]
fn a_stop_behind_a_typed_forms_angle_inside_a_block_stays_one() {
  for text in [
    "const { Box<[T]>(1) }",
    "const { P<[T]> {} }",
    "const { Box<( }",
    "const { Box<{ }",
  ] {
    let limits = LosslessLimits::with_max_nesting_depth(2);
    let (stopped, in_block, refused) = hold(text, LexerState::new(limits), |inp| {
      let read = value(inp, Constness::SCHEMA);
      let stopped = read.is_err_and(|failure| failure.halt().is_some());
      (stopped, inp.state().in_const_block(), inp.next().is_err())
    });
    assert!(
      stopped,
      "{text}: the opener past the ceiling ends the parse"
    );
    assert!(
      in_block,
      "{text}: the production wrote no state over the stop"
    );
    assert!(refused, "{text}: the next read is refused");
  }
}

/// What an error that ends a parse says.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
enum Stop {
  /// A limit of the lexer's own.
  Lexer,
  /// The items that it may read.
  Items,
  /// Any other.
  Other,
}

fn stop_of(error: &GraphqlxLosslessErrorValue<&str>) -> Option<Stop> {
  match error.data() {
    ErrorData::Lexer(errors) if errors.iter().any(|error| error.data().is_state()) => {
      Some(Stop::Lexer)
    }
    ErrorData::TokenBudgetExhausted => Some(Stop::Items),
    ErrorData::NestingLimitExceeded | ErrorData::TerminalEndOfInput => Some(Stop::Other),
    _ => None,
  }
}

/// The three roots.
#[derive(Debug, Clone, Copy)]
enum Root {
  Mixed,
  Schema,
  Request,
}

/// Runs a root, and gives what each error of it says of a stop, in the order in which they were told.
fn run(root: Root, src: &str, limits: LosslessLimits) -> (Parse, Vec<Option<Stop>>) {
  let mut told = Vec::new();
  let lend = |error: &GraphqlxLosslessErrorValue<&str>| told.push(stop_of(error));
  let state = LexerState::new(limits);
  let parse = match root {
    Root::Mixed => parse_lossless_document(src, state, document, lend),
    Root::Schema => parse_lossless_document(src, state, type_system_document, lend),
    Root::Request => parse_lossless_document(src, state, executable_document, lend),
  };
  (parse, told)
}

/// Where each item of a text begins and ends, as the lexer gives them outside of a block.
fn items(src: &str) -> Vec<SimpleSpan> {
  Tokens::<Lexer<'_, str>>::new(src)
    .map(|item| item.span)
    .collect()
}

/// Broken texts whose recoveries search, look ahead and go back, with no block in them: what stops them
/// may lie inside of any of it.
const BROKEN: &[&str] = &[
  "type T<A @d(x: 1 { f: Int } type U { f: Int }",
  "const C: T = [type scalar S type U { d: Int }",
  "const C: [T = map!{ type: 1 \"k\" => scalar S } enum E { A }",
  "type A<T> where T: B fragment<U> F on Q { f } type U { f: [Int! } }",
  "mod m { type T { a scalar S } ) use a::b:: } extend type U @d(a: 1 = 2 [ } ]",
  "directive @d<T(a: Box<Int on FIELD scalar S where A: B type U { f: Int }",
  "directive @d on type type U implements V & W { f: [Int! } }",
  "input I { a: P = P { x: 1 + 2 type: 3 ( } b: Int = set!{ type 1 } }",
  "union U = A | type V = = 3 use ::x type X @d(type: \"a",
];

/// Each limit of tokens that a text can meet. It is told once, with the token it falls on, and behind
/// all that was told before: wherever a search or a look has met it first.
#[test]
fn a_limit_of_the_lexer_is_met_at_its_own_place() {
  for src in BROKEN {
    let items = items(src);
    for root in [Root::Mixed, Root::Schema] {
      for (limit, refused) in items.iter().enumerate() {
        let (parse, told) = run(root, src, LosslessLimits::new().with_max_tokens(limit));
        let at = format!("{root:?} over {src:?}, {limit} tokens: {told:?}");
        let (last, before) = told.split_last().expect("a stop is told");
        assert_eq!(*last, Some(Stop::Lexer), "{at}");
        assert!(before.iter().all(Option::is_none), "{at}");
        let mut errors = parse.diagnostics().iter();
        let last = errors.rfind(|told| told.skipped_tokens().is_none());
        let last = last.expect("a stop is told").span();
        assert_eq!(last.start, refused.start(), "{at}");
        assert_eq!(parse.syntax().text(), *src, "{at}");
      }
    }
  }
}

/// Each budget of items. One that is too small is told once, behind all else.
///
/// What a search or a look has read is there for the parse when it comes to it, and is paid for once. So
/// a broken text needs as many items as it has, whatever its recoveries do.
#[test]
fn a_broken_text_needs_no_more_items_than_it_has() {
  for src in BROKEN {
    let items = items(src).len();
    for root in [Root::Mixed, Root::Schema] {
      let limits = LosslessLimits::new();
      let (whole, told) = run(root, src, limits);
      assert!(told.iter().all(Option::is_none), "{root:?} over {src:?}");
      assert!(
        !told.is_empty(),
        "{root:?} over {src:?}: nothing is wrong with it"
      );

      let mut enough = 0;
      loop {
        let (parse, told) = run(root, src, limits.with_max_produce_events(enough));
        assert_eq!(parse.syntax().text(), *src);
        let (last, before) = told.split_last().expect("something is told");
        assert!(before.iter().all(Option::is_none), "{src:?}: {told:?}");
        if last.is_none() {
          assert_eq!(parse.diagnostics(), whole.diagnostics(), "{src:?}");
          assert_eq!(parse.green(), whole.green(), "{src:?}");
          break;
        }
        assert_eq!(*last, Some(Stop::Items), "{src:?}, {enough} items");
        enough += 1;
      }
      assert_eq!(enough, items, "{root:?} over {src:?}");
    }
  }
}

/// Whatever stops a parse is its own to the end. The root gives it, each read behind it gives the same
/// one, and nothing is told any more. A look or a search may have met it first, and gone back.
#[test]
fn a_stop_stays_the_one_that_the_root_gives() {
  const BLOCKS: &[&str] = &[
    "const C: T = [const { 1 + [2, } type scalar S",
    "type T @d(x: const { Box<[A> { a: 1, b } } ) { f: Int } const D: = const { (((1)) }",
  ];

  let (limits, bounds) = (LosslessLimits::new(), Limits::DEFAULT);
  let mut met = [0_usize; 4];
  for src in BROKEN.iter().chain(BLOCKS) {
    let items = 0..items(src).len();
    let mut ways = Vec::new();
    ways.extend(items.clone().map(|n| (limits.with_max_tokens(n), bounds)));
    ways.extend(items.map(|n| (limits, bounds.with_items(n))));
    ways.extend((0..4).map(|n| (limits, bounds.with_levels(n))));
    ways.push((limits, bounds.with_is_final(false)));
    for (limits, bounds) in ways {
      for root in [Root::Mixed, Root::Schema, Root::Request] {
        let sink = Sink::new(LosslessEmitter::default(), profile());
        let mut inp = DoorInput::with(src, LexerState::new(limits), sink, bounds);
        let mut out = match root {
          Root::Mixed => document(&mut inp),
          Root::Schema => type_system_document(&mut inp),
          Root::Request => executable_document(&mut inp),
        };
        // As the door does: an executable document ends at the first definition that is broken.
        if !matches!(out, Err(Failure::Halt(_))) {
          out = inp.skip_while(|_| true).map(|_| ());
        }
        let Err(Failure::Halt(stop)) = out else {
          // The text is not nested as deeply as that.
          assert!(bounds.levels < 4, "{root:?} over {src:?}: {bounds:?}");
          continue;
        };
        met[match stop {
          Halt::Lexer { .. } => 0,
          Halt::Budget { .. } => 1,
          Halt::Depth { .. } => 2,
          Halt::Incomplete { .. } => 3,
          _ => panic!("{src:?}: {stop:?}"),
        }] += 1;
        let told = |inp: &DoorInput<'_>| inp.emitter().inner_ref().inner_ref().diagnostics().len();
        let before = (told(&inp), inp.offset());
        for _ in 0..2 {
          let again = inp.next().expect_err("a stop stays");
          assert_eq!(again.halt(), Some(&stop), "{root:?} over {src:?}");
        }
        assert_eq!((told(&inp), inp.offset()), before, "{root:?} over {src:?}");
      }
    }
  }
  assert!(met.iter().all(|&met| met != 0), "{met:?}");
}
