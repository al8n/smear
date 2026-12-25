//! The operator table a `const { … }` block's expression is read by, over both layers' tokens.
//!
//! `Expression ::= Term ( BinaryOp Term )*`, `Term ::= PrefixOp* Operand`. Each layer reads the
//! terms in a loop, with an operand parser of its own, and asks a token two questions: whether it
//! is a prefix operator at a term's head, `-` and `!`, and whether it is a binary operator after an
//! operand, the ten of Rust's order. Every operator is taken, so the powers decide no parse: they are
//! written for whoever evaluates the expression.
//!
//! Each token type has one mapping from its kind to an operator's kind, and the productions of both
//! layers and the projection read the kinds through it, so none of them and the AST can disagree.

use smear_lexer::graphqlx::syntactic::SyntacticTokenKind;

use crate::graphqlx::ast::{BinaryOperatorKind, PrefixOperatorKind};

/// The binary operator a syntactic token of `kind` writes after an operand, and none for every
/// other kind.
#[inline]
pub(crate) const fn syntactic_binary(kind: SyntacticTokenKind) -> Option<BinaryOperatorKind> {
  Some(match kind {
    SyntacticTokenKind::Asterisk => BinaryOperatorKind::Mul,
    SyntacticTokenKind::Slash => BinaryOperatorKind::Div,
    SyntacticTokenKind::Percent => BinaryOperatorKind::Rem,
    SyntacticTokenKind::Plus => BinaryOperatorKind::Add,
    SyntacticTokenKind::Minus => BinaryOperatorKind::Sub,
    SyntacticTokenKind::Shl => BinaryOperatorKind::Shl,
    SyntacticTokenKind::Shr => BinaryOperatorKind::Shr,
    SyntacticTokenKind::Ampersand => BinaryOperatorKind::BitAnd,
    SyntacticTokenKind::Caret => BinaryOperatorKind::BitXor,
    SyntacticTokenKind::Pipe => BinaryOperatorKind::BitOr,
    _ => return None,
  })
}

/// The prefix operator a syntactic token of `kind` writes at a term's head, and none for every
/// other kind.
#[inline]
pub(crate) const fn syntactic_prefix(kind: SyntacticTokenKind) -> Option<PrefixOperatorKind> {
  match kind {
    SyntacticTokenKind::Minus => Some(PrefixOperatorKind::Neg),
    SyntacticTokenKind::Bang => Some(PrefixOperatorKind::Not),
    _ => None,
  }
}

#[cfg(all(feature = "rowan_0_17", feature = "std"))]
pub(crate) use lossless::{lossless_binary, lossless_prefix, tree_binary, tree_prefix};

/// The lossless layer's mappings, for its token and for the tree's token kinds.
#[cfg(all(feature = "rowan_0_17", feature = "std"))]
mod lossless {
  use smear_lexer::graphqlx::lossless::LosslessTokenKind;

  use crate::graphqlx::{
    ast::{BinaryOperatorKind, PrefixOperatorKind},
    kinds::SyntaxKind,
  };

  /// The binary operator a lossless token of `kind` writes after an operand, and none for every
  /// other kind.
  #[inline]
  pub(crate) const fn lossless_binary(kind: LosslessTokenKind) -> Option<BinaryOperatorKind> {
    Some(match kind {
      LosslessTokenKind::Asterisk => BinaryOperatorKind::Mul,
      LosslessTokenKind::Slash => BinaryOperatorKind::Div,
      LosslessTokenKind::Percent => BinaryOperatorKind::Rem,
      LosslessTokenKind::Plus => BinaryOperatorKind::Add,
      LosslessTokenKind::Minus => BinaryOperatorKind::Sub,
      LosslessTokenKind::Shl => BinaryOperatorKind::Shl,
      LosslessTokenKind::Shr => BinaryOperatorKind::Shr,
      LosslessTokenKind::Ampersand => BinaryOperatorKind::BitAnd,
      LosslessTokenKind::Caret => BinaryOperatorKind::BitXor,
      LosslessTokenKind::Pipe => BinaryOperatorKind::BitOr,
      _ => return None,
    })
  }

  /// The prefix operator a lossless token of `kind` writes at a term's head, and none for every
  /// other kind.
  #[inline]
  pub(crate) const fn lossless_prefix(kind: LosslessTokenKind) -> Option<PrefixOperatorKind> {
    match kind {
      LosslessTokenKind::Minus => Some(PrefixOperatorKind::Neg),
      LosslessTokenKind::Bang => Some(PrefixOperatorKind::Not),
      _ => None,
    }
  }

  /// The binary operator a token of the tree's `kind` writes after an operand, and none for every
  /// other kind: [`lossless_binary`] over the kind a lexer token of it enters the tree as.
  #[inline]
  pub(crate) const fn tree_binary(kind: SyntaxKind) -> Option<BinaryOperatorKind> {
    Some(match kind {
      SyntaxKind::Asterisk => BinaryOperatorKind::Mul,
      SyntaxKind::Slash => BinaryOperatorKind::Div,
      SyntaxKind::Percent => BinaryOperatorKind::Rem,
      SyntaxKind::Plus => BinaryOperatorKind::Add,
      SyntaxKind::Minus => BinaryOperatorKind::Sub,
      SyntaxKind::Shl => BinaryOperatorKind::Shl,
      SyntaxKind::Shr => BinaryOperatorKind::Shr,
      SyntaxKind::Ampersand => BinaryOperatorKind::BitAnd,
      SyntaxKind::Caret => BinaryOperatorKind::BitXor,
      SyntaxKind::Pipe => BinaryOperatorKind::BitOr,
      _ => return None,
    })
  }

  /// The prefix operator a token of the tree's `kind` writes at a term's head, and none for every
  /// other kind: [`lossless_prefix`] over the kind a lexer token of it enters the tree as.
  #[inline]
  pub(crate) const fn tree_prefix(kind: SyntaxKind) -> Option<PrefixOperatorKind> {
    match kind {
      SyntaxKind::Minus => Some(PrefixOperatorKind::Neg),
      SyntaxKind::Bang => Some(PrefixOperatorKind::Not),
      _ => None,
    }
  }
}

#[cfg(test)]
mod tests;
