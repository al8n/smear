use crate::limits::SyntacticLimits;

/// The state GraphQLx's syntactic lexer runs under: its [`Lexer::State`](tokora::Lexer::State).
///
///
/// Inside a block a comma is the token `Separator` while no `<` is open, `-` is always `Minus`
/// and no number carries a sign, `>>` is the token `Shr` where no `<` is open, and a name touching
/// a quote is a prefixed string or a reserved prefix. The lexer never enters or leaves a block by
/// what it reads: its parser does, through [`enter_const_block`](Self::enter_const_block) and
/// [`leave_const_block`](Self::leave_const_block).
pub struct SyntacticState {
}
   one."

  /// Whether the lexer is inside a `const { … }` block, where a comma is a token, `-` is always an
  /// operator, `>>` is a shift where no `<` is open, and a name touching a quote is a prefix.
  #[inline(always)]
  pub const fn in_const_block(&self) -> bool {
  }
  /// Enters a block, with no `<` open. A parser calls it right after the block's `{`. It touches
  /// none of the limits.
  #[inline(always)]
  pub const fn enter_const_block(&mut self) {
  }
  /// Leaves the block. A parser calls it right after the block's `}`. It touches none of the
  /// limits.
  #[inline(always)]
  pub const fn leave_const_block(&mut self) {
  }
  /// Counts a `<` that opens, inside a block; nothing outside one.
  #[inline(always)]
  pub(crate) const fn open_angle(&mut self) {
  }
  /// Uncounts a `>` that closes a `<` the block opened; nothing when none is open.
  #[inline(always)]
  pub(crate) const fn close_angle(&mut self) {
  }
  /// A brace's clear: no `<` is open after it. Outside a block this is the identity, so no brace
  /// enters one.
  #[inline(always)]
  pub(crate) const fn clear_angles(&mut self) {
  }
impl From<SyntacticLimits> for SyntacticState {
  #[inline(always)]
  fn from(limits: SyntacticLimits) -> Self {
    Self::new(limits)
  }
}

impl State for SyntacticState {
  type Error = RecursionLimitExceeded;

  /// Whether the brackets open are within the nesting ceiling. A refusal is the one tokora's own
  /// tracker makes at this state's ceiling and depth.
  #[inline(always)]
  fn check(&self) -> Result<(), Self::Error> {
  }
}
