use crate::limits::SyntacticLimits;

/// The state GraphQLx's syntactic lexer runs under: its [`Lexer::State`](tokora::Lexer::State).
///
pub struct SyntacticState {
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
