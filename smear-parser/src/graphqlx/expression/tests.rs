//! The table's powers and its three mappings, held to Rust's order and to each other.

use smear_lexer::graphqlx::syntactic::SyntacticTokenKind;

use super::{syntactic_binary, syntactic_prefix};
use crate::graphqlx::ast::{BinaryOperatorKind as B, PrefixOperatorKind as P};

/// The ten binary operators, tightest first, each with the syntactic kind that writes it.
const BINARY: [(SyntacticTokenKind, B, u8); 10] = [
  (SyntacticTokenKind::Asterisk, B::Mul, 6),
  (SyntacticTokenKind::Slash, B::Div, 6),
  (SyntacticTokenKind::Percent, B::Rem, 6),
  (SyntacticTokenKind::Plus, B::Add, 5),
  (SyntacticTokenKind::Minus, B::Sub, 5),
  (SyntacticTokenKind::Shl, B::Shl, 4),
  (SyntacticTokenKind::Shr, B::Shr, 4),
  (SyntacticTokenKind::Ampersand, B::BitAnd, 3),
  (SyntacticTokenKind::Caret, B::BitXor, 2),
  (SyntacticTokenKind::Pipe, B::BitOr, 1),
];

/// Kinds that write no operator: what stands around an expression, and an operand's heads.
const NONE: [SyntacticTokenKind; 12] = [
  SyntacticTokenKind::Identifier,
  SyntacticTokenKind::Int,
  SyntacticTokenKind::Float,
  SyntacticTokenKind::LParen,
  SyntacticTokenKind::RParen,
  SyntacticTokenKind::LAngle,
  SyntacticTokenKind::RAngle,
  SyntacticTokenKind::Separator,
  SyntacticTokenKind::FatArrow,
  SyntacticTokenKind::Colon,
  SyntacticTokenKind::Tilde,
  SyntacticTokenKind::PathSeparator,
];

#[test]
fn the_powers_are_rusts_order_and_a_prefix_binds_tightest() {
  for (kind, operator, power) in BINARY {
    assert_eq!(syntactic_binary(kind), Some(operator), "{kind:?}");
    assert_eq!(operator.binding_power(), power, "{operator:?}");
    assert!(P::Neg.binding_power() > power && P::Not.binding_power() > power);
  }
  assert_eq!(P::Neg.binding_power(), 7);
  assert_eq!(P::Not.binding_power(), 7);
}

#[test]
fn a_prefix_operator_is_minus_or_bang_alone() {
  assert_eq!(syntactic_prefix(SyntacticTokenKind::Minus), Some(P::Neg));
  assert_eq!(syntactic_prefix(SyntacticTokenKind::Bang), Some(P::Not));
  for (kind, _, _) in BINARY {
    if kind != SyntacticTokenKind::Minus {
      assert_eq!(syntactic_prefix(kind), None, "{kind:?}");
    }
  }
  for kind in NONE {
    assert_eq!(syntactic_prefix(kind), None, "{kind:?}");
    assert_eq!(syntactic_binary(kind), None, "{kind:?}");
  }
  assert_eq!(syntactic_binary(SyntacticTokenKind::Bang), None);
}

/// The lossless token's mapping and the tree's say what the syntactic token's says, kind for kind.
#[cfg(all(feature = "rowan_0_17", feature = "std"))]
#[test]
fn the_three_mappings_agree() {
  use smear_lexer::graphqlx::lossless::LosslessTokenKind as L;

  use super::lossless::{lossless_binary, lossless_prefix, tree_binary, tree_prefix};
  use crate::graphqlx::kinds::SyntaxKind as K;

  let kinds: [(SyntacticTokenKind, L, K); 11] = [
    (SyntacticTokenKind::Asterisk, L::Asterisk, K::Asterisk),
    (SyntacticTokenKind::Slash, L::Slash, K::Slash),
    (SyntacticTokenKind::Percent, L::Percent, K::Percent),
    (SyntacticTokenKind::Plus, L::Plus, K::Plus),
    (SyntacticTokenKind::Minus, L::Minus, K::Minus),
    (SyntacticTokenKind::Shl, L::Shl, K::Shl),
    (SyntacticTokenKind::Shr, L::Shr, K::Shr),
    (SyntacticTokenKind::Ampersand, L::Ampersand, K::Ampersand),
    (SyntacticTokenKind::Caret, L::Caret, K::Caret),
    (SyntacticTokenKind::Pipe, L::Pipe, K::Pipe),
    (SyntacticTokenKind::Bang, L::Bang, K::Bang),
  ];
  for (syntactic, lossless, tree) in kinds {
    assert_eq!(
      lossless_binary(lossless),
      syntactic_binary(syntactic),
      "{lossless:?}"
    );
    assert_eq!(tree_binary(tree), syntactic_binary(syntactic), "{tree:?}");
    assert_eq!(
      lossless_prefix(lossless),
      syntactic_prefix(syntactic),
      "{lossless:?}"
    );
    assert_eq!(tree_prefix(tree), syntactic_prefix(syntactic), "{tree:?}");
  }
  for (lossless, tree) in [
    (L::Separator, K::Separator),
    (L::Comma, K::Comma),
    (L::Int, K::Int),
    (L::RBrace, K::RBrace),
  ] {
    assert_eq!(lossless_binary(lossless), None, "{lossless:?}");
    assert_eq!(tree_binary(tree), None, "{tree:?}");
    assert_eq!(lossless_prefix(lossless), None, "{lossless:?}");
    assert_eq!(tree_prefix(tree), None, "{tree:?}");
  }
}
