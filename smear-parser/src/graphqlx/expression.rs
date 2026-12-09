//! The operator table a `const { … }` block's expression is read by, over both layers' tokens.
//!
//! `Expression ::= Term ( BinaryOp Term )*`, `Term ::= PrefixOp* Operand`. tokora's flat driver
//! reads it with the operand parser of each layer, and asks a token of this table two questions:
//! whether it is a prefix operator at a term's head, `-` and `!`, and whether it is a binary
//! operator after an operand, the ten of Rust's order. Every binary operator associates to the
//! left. The driver runs in its bare mode, which takes every operator the table names, so the
//! powers decide no parse: they are written for whoever evaluates the expression.
//!
//! Each token type has one mapping from its kind to an operator's kind, and the table, the
//! syntactic handler and the projection read the kinds through it, so the table and the AST
//! cannot disagree.

use smear_lexer::graphqlx::syntactic::{SyntacticToken, SyntacticTokenKind};
use tokora::{
  Token,
  pratt::{PrattInfix, PrattLHS, PrattRHS, PrattTable, Precedenced},
  token::PrattToken,
};

use crate::graphqlx::ast::{BinaryOperatorKind, PrefixOperatorKind};

/// The marker that names the operator table of a `const { … }` block's expression.
pub(crate) struct ConstExpr;

/// The operator table of a `const { … }` block's expression, at `u8` binding powers.
pub(crate) const CONST_EXPR: PrattTable<ConstExpr, u8> = PrattTable::new();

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

/// A syntactic token at a term's head is a prefix operator of the table, or no item of it: the
/// operand there is the operand parser's.
impl<'a, S> PrattToken<'a, ConstExpr, u8> for SyntacticToken<S>
where
  SyntacticToken<S>: Token<'a>,
{
  #[inline]
  fn try_pratt_lhs(&self) -> Option<PrattLHS<(), (), u8>> {
    syntactic_prefix(SyntacticTokenKind::from(self))
      .map(|kind| PrattLHS::Prefix(Precedenced::new((), kind.binding_power())))
  }

  #[inline]
  fn try_pratt_rhs(&self) -> Option<PrattRHS<(), (), (), (), u8>> {
    syntactic_binary(SyntacticTokenKind::from(self))
      .map(|kind| PrattRHS::Infix(Precedenced::new(PrattInfix::Left(()), kind.binding_power())))
  }
}

#[cfg(all(feature = "rowan_0_17", feature = "std"))]
pub(crate) use lossless::{tree_binary, tree_prefix};

/// The lossless layer's mappings, for its token and for the tree's token kinds.
#[cfg(all(feature = "rowan_0_17", feature = "std"))]
mod lossless {
  use smear_lexer::graphqlx::lossless::{LosslessToken, LosslessTokenKind};
  use tokora::{
    Token,
    pratt::{PrattInfix, PrattLHS, PrattRHS, Precedenced},
    token::PrattToken,
  };

  use super::ConstExpr;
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

  /// A lossless token at a term's head is a prefix operator of the table, or no item of it, as the
  /// syntactic token is.
  impl<'a, S> PrattToken<'a, ConstExpr, u8> for LosslessToken<S>
  where
    LosslessToken<S>: Token<'a>,
  {
    #[inline]
    fn try_pratt_lhs(&self) -> Option<PrattLHS<(), (), u8>> {
      lossless_prefix(LosslessTokenKind::from(self))
        .map(|kind| PrattLHS::Prefix(Precedenced::new((), kind.binding_power())))
    }

    #[inline]
    fn try_pratt_rhs(&self) -> Option<PrattRHS<(), (), (), (), u8>> {
      lossless_binary(LosslessTokenKind::from(self))
        .map(|kind| PrattRHS::Infix(Precedenced::new(PrattInfix::Left(()), kind.binding_power())))
    }
  }
}

#[cfg(test)]
mod tests;
