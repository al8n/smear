//! A lexer's items one at a time, for the tests that ask after each one where it lies, what its
//! text is and which state is behind it.

use tokora::SimpleSpan;

use crate::{
  Tokens,
  tk::{Halt, LexErrorOf, Lexer, SliceOf},
};

pub(crate) struct Steps<'inp, L: Lexer<'inp>> {
  tokens: Tokens<'inp, L>,
  span: SimpleSpan,
}

impl<'inp, L> Steps<'inp, L>
where
  L: Lexer<'inp, Offset = usize, Span = SimpleSpan>,
{
  pub(crate) fn new(src: &'inp L::Source) -> Self
  where
    L::State: Default,
  {
    Self::with_state(src, L::State::default())
  }

  pub(crate) fn with_state(src: &'inp L::Source, state: L::State) -> Self {
    Self {
      tokens: Tokens::resume(src, 0, state),
      span: SimpleSpan::new(0, 0),
    }
  }

  /// The next item: none at the end of the source, nor behind the refusal of a limit.
  pub(crate) fn lex(&mut self) -> Option<Result<L::Token, LexErrorOf<'inp, L>>> {
    let Some(item) = self.tokens.next() else {
      if self.halt().is_none() {
        let end = *self.tokens.offset();
        self.span = SimpleSpan::new(end, end);
      }
      return None;
    };
    self.span = item.span;
    Some(item.data.into())
  }

  /// Where the last item is, a refused text as well as a token. At the end of the source it is
  /// empty.
  pub(crate) fn span(&self) -> SimpleSpan {
    self.span
  }

  /// The text of [`span`](Self::span).
  pub(crate) fn slice(&self) -> SliceOf<'inp, L> {
    self.tokens.text(&self.span)
  }

  /// The state behind the last item. A refusal of a limit leaves it as it was.
  pub(crate) fn state(&self) -> &L::State {
    self.tokens.state()
  }

  /// What ended the items in front of the end of the source.
  pub(crate) fn halt(&self) -> Option<&Halt<usize>> {
    self.tokens.halt()
  }
}
