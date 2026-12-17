//! What a recovery's look-ahead takes of an item's head: each run's continuation rules, held
//! against the syntactic layer's production for it (Codex #323 R16).
//!
//! A head is read for at most [`super::HEAD_TOKENS`] tokens, and the token that ends a read is the
//! one that decides, so these tables ask the rules at the places a head can reach and at the ones
//! behind them, which the window never gets to but a longer one would. The end-to-end witnesses
//! are `a_token_a_run_refuses_is_the_first_error_in_both_layers` in
//! `smear/tests/recovery_graphqlx.rs`.

use super::{Flow, Goes, Keyword, Kind, Of, takes};

/// A token's kind and the keyword it spells.
type Token = (Kind, Option<Keyword>);

const NAME: Token = (Kind::Identifier, None);
const fn named(kind: Kind) -> Token {
  (kind, None)
}
const fn spelled(keyword: Keyword) -> Token {
  (Kind::Identifier, Some(keyword))
}

/// What the run `of` answers of the last of `tokens`, read from its head as the loop of
/// `item_start` reads them: every token before the last is taken, and a run that stopped or was
/// left at an earlier one never gets there.
fn answer(of: Of, tokens: &[Token]) -> Option<bool> {
  let goes = Goes::Run(of);
  let mut flow = Flow::start(goes);
  let (last, taken) = tokens.split_last().expect("a head has a token");
  for (at, &(kind, keyword)) in taken.iter().enumerate() {
    assert_eq!(
      takes(goes, at, kind, keyword, &mut flow),
      Some(true),
      "{of:?}: token {at} of {tokens:?} is taken"
    );
  }
  takes(goes, taken.len(), last.0, last.1, &mut flow)
}

/// Asserts that `of` answers `want` of the last token of each row.
#[track_caller]
fn all(of: Of, want: Option<bool>, rows: &[&[Token]]) {
  for row in rows {
    assert_eq!(answer(of, row), want, "{of:?}: {row:?}");
  }
}

const TAKES: Option<bool> = Some(true);
/// The run may end at the token: nothing its production is written with.
const ENDS: Option<bool> = Some(false);
/// The token is one the production is written with and cannot take there, or the run opens a
/// bracket: no item starts at the head.
const LEAVES: Option<bool> = None;

#[test]
fn a_run_of_types_takes_a_path_a_root_and_a_bang_where_a_type_does() {
  let id = NAME;
  let tilde = named(Kind::Tilde);
  let caret = named(Kind::Caret);
  let dots = named(Kind::DotDot);
  let sep = named(Kind::PathSeparator);
  let bang = named(Kind::Bang);
  all(
    Of::Types,
    TAKES,
    &[
      // A name, another type behind it, its `::`, its `!`, a root: `A B`, `A::B`, `A!`, `A ~`.
      &[id, id],
      &[id, sep],
      &[id, bang],
      &[id, tilde],
      &[id, id, sep, id],
      &[id, id, bang, id],
      &[id, id, bang, caret],
      // A root's `::` and the name behind it, and the `..` a `..`'s `::` may be followed by.
      &[id, tilde, sep, id],
      &[id, caret, sep, id],
      &[id, dots, sep, id],
      &[id, dots, sep, dots],
    ],
  );
  all(
    Of::Types,
    LEAVES,
    &[
      // A `!` completes a type once, and a `::` joins a name, so neither follows a `!`.
      &[id, id, bang, bang],
      &[id, id, bang, sep],
      // A root's `::` is the one token behind it.
      &[id, tilde, id],
      &[id, tilde, bang],
      &[id, caret, tilde],
      &[id, dots, dots],
      // A `::` joins a name: a root or a `!` is none, and a `..` follows the `::` of a `..` alone.
      &[id, sep, tilde],
      &[id, sep, bang],
      &[id, sep, sep],
      &[id, sep, dots],
      &[id, tilde, sep, dots],
      &[id, caret, sep, dots],
      // A bracket a type opens or closes.
      &[id, named(Kind::LBracket)],
      &[id, named(Kind::LAngle)],
      &[id, named(Kind::RAngle)],
    ],
  );
  // What no type is written with is where the run may end.
  all(
    Of::Types,
    ENDS,
    &[
      &[id, id, named(Kind::Equal)],
      &[id, id, named(Kind::LBrace)],
      &[id, id, named(Kind::Colon)],
      &[id, id, named(Kind::At)],
      &[id, id, named(Kind::InlineString)],
    ],
  );
}

#[test]
fn a_run_of_parameters_takes_a_name_and_a_default_where_a_parameter_does() {
  let id = NAME;
  let tilde = named(Kind::Tilde);
  let dots = named(Kind::DotDot);
  let sep = named(Kind::PathSeparator);
  let bang = named(Kind::Bang);
  let eq = named(Kind::Equal);
  all(
    Of::Params,
    TAKES,
    &[
      // A name, another behind it, and the `=` of its default.
      &[id, id],
      &[id, eq],
      &[id, id, id],
      &[id, id, eq],
      // The default's type, its path, its `!`, and the next name behind it.
      &[id, eq, id],
      &[id, eq, tilde],
      &[id, eq, id, sep],
      &[id, eq, id, bang],
      &[id, eq, id, id],
      &[id, eq, tilde, sep],
      &[id, eq, dots, sep],
      &[id, eq, id, bang, id],
      &[id, eq, dots, sep, dots],
    ],
  );
  all(
    Of::Params,
    LEAVES,
    &[
      // Behind a name, no `!`, `::` or root: a parameter's name is a name alone (Codex #323 R16).
      &[id, id, bang],
      &[id, id, sep],
      &[id, id, tilde],
      &[id, id, dots],
      &[id, id, named(Kind::Caret)],
      // A default is written once, and behind its `=` a type begins and nothing else.
      &[id, eq, eq],
      &[id, eq, sep],
      &[id, eq, bang],
      &[id, eq, id, eq],
      &[id, eq, id, tilde],
      &[id, eq, id, bang, eq],
      &[id, eq, id, bang, bang],
      &[id, eq, tilde, id],
      &[id, eq, tilde, dots],
    ],
  );
  all(
    Of::Params,
    ENDS,
    &[
      &[id, id, named(Kind::LBrace)],
      &[id, id, named(Kind::Colon)],
      &[id, eq, named(Kind::LBrace)],
      &[id, eq, id, named(Kind::LBrace)],
    ],
  );
}

#[test]
fn a_run_of_values_takes_a_literal_a_path_and_a_collection_where_a_value_does() {
  let id = NAME;
  let tilde = named(Kind::Tilde);
  let sep = named(Kind::PathSeparator);
  let int = named(Kind::Int);
  all(
    Of::Values,
    TAKES,
    &[
      // A value behind a value, whichever kind either is.
      &[id, id],
      &[id, int],
      &[id, named(Kind::InlineString)],
      &[id, named(Kind::Char)],
      &[id, tilde],
      &[id, int, id],
      &[id, int, int],
      // A path's `::`, a root's, and a collection's `!`, behind `set` or `map` alone.
      &[id, id, sep],
      &[id, id, sep, id],
      &[id, tilde, sep],
      &[id, tilde, sep, id],
      &[id, spelled(Keyword::Set), named(Kind::Bang)],
      &[id, spelled(Keyword::Map), named(Kind::Bang)],
      // `null`, `true` and `false` are names behind a `::`, where they are not first.
      &[id, id, sep, spelled(Keyword::Null), sep],
    ],
  );
  all(
    Of::Values,
    LEAVES,
    &[
      // A `::` behind a literal starts a value, which the value refuses (Codex #323 R14).
      &[id, int, sep],
      &[id, spelled(Keyword::True), sep],
      &[id, spelled(Keyword::False), sep],
      &[id, spelled(Keyword::Null), sep],
      &[id, named(Kind::InlineString), sep],
      &[id, sep, sep],
      // An operator is refused outside a block at the token itself, whichever value it follows
      // (Codex #323 R16), and a `!` is an operator but behind `set` or `map`.
      &[id, id, named(Kind::Plus)],
      &[id, id, named(Kind::Minus)],
      &[id, id, named(Kind::Asterisk)],
      &[id, id, named(Kind::Slash)],
      &[id, id, named(Kind::Percent)],
      &[id, id, named(Kind::Shl)],
      &[id, id, named(Kind::Ampersand)],
      &[id, id, named(Kind::Pipe)],
      &[id, id, named(Kind::Bang)],
      &[id, int, named(Kind::Plus)],
      &[id, spelled(Keyword::Set), sep, named(Kind::Bang)],
      // A variable is refused in a schema position, where every run of values stands.
      &[id, id, named(Kind::Dollar)],
      &[id, int, named(Kind::Dollar)],
      // A root's `::` is the one token behind it; a collection's `{` is the one behind its `!`.
      &[id, tilde, id],
      &[id, tilde, int],
      &[id, spelled(Keyword::Set), named(Kind::Bang), id],
      // A bracket a value opens or closes.
      &[id, id, named(Kind::LBrace)],
      &[id, id, named(Kind::LParen)],
      &[id, id, named(Kind::LAngle)],
      &[id, id, named(Kind::RBracket)],
    ],
  );
  all(
    Of::Values,
    ENDS,
    &[
      &[id, id, named(Kind::Colon)],
      &[id, id, named(Kind::Equal)],
      &[id, id, named(Kind::At)],
      &[id, int, named(Kind::FatArrow)],
    ],
  );
}
