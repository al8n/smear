//! A packvec source holds a token of any length, in both dialects and for both payloads.
//!
//! The lossless token builds its handle by copying the borrowed text with `into_equivalent`, which
//! is total only for a `SharedSize` budget: a token at the inline capacity stays inline, and a
//! longer one takes shared storage. A budget without the marker is refused at compile time, which
//! the fences on [`LosslessLexer`](super::LosslessLexer) pin.

use packvec_0_2::{
  Utf8Bytes, Utf8Vec, Vec as PackVec,
  typenum::{U0, U64},
};

type PackBytes = PackVec<u8>;
type PackHeapBytes = PackVec<u8, U0>;
type PackWideBytes = PackVec<u8, U64>;
type PackHeapText = Utf8Vec<U0>;
type PackWideText = Utf8Vec<U64>;

/// The lengths of a token around a budget's inline capacity: at it, one past it, and far past it.
/// A token has at least one byte, so a budget with no inline bytes starts at one.
fn lengths(capacity: usize) -> [usize; 3] {
  [capacity.max(1), capacity + 1, 4096]
}

/// An identifier and a comment of each length lex to a handle that holds exactly their bytes.
macro_rules! bytes_keep_any_length {
  ($lexer:ident, $token:ident, $source:ty) => {
    for len in lengths(<$source>::INLINE_CAPACITY) {
      let name = "a".repeat(len);
      let mut lexer = Steps::<$lexer<'_, $source>>::new(name.as_bytes());
      match lexer.lex() {
        Some(Ok($token::Identifier(token))) => assert_eq!(&token[..], name.as_bytes(), "{len}"),
        other => panic!("{len}: expected an identifier, got {other:?}"),
      }
      assert_eq!(lexer.span(), SimpleSpan::new(0, len), "{len}");

      let comment = "#".to_owned() + &name;
      let mut lexer = Steps::<$lexer<'_, $source>>::new(comment.as_bytes());
      match lexer.lex() {
        Some(Ok($token::Comment(token))) => assert_eq!(&token[..], comment.as_bytes(), "{len}"),
        other => panic!("{len}: expected a comment, got {other:?}"),
      }
      assert_eq!(lexer.span(), SimpleSpan::new(0, len + 1), "{len}");
    }
  };
}

macro_rules! text_keeps_any_length {
  ($lexer:ident, $token:ident, $source:ty) => {
    for len in lengths(<$source>::INLINE_CAPACITY) {
      let name = "a".repeat(len);
      let mut lexer = Steps::<$lexer<'_, $source>>::new(name.as_str());
      match lexer.lex() {
        Some(Ok($token::Identifier(token))) => assert_eq!(&token[..], name.as_str(), "{len}"),
        other => panic!("{len}: expected an identifier, got {other:?}"),
      }
      assert_eq!(lexer.span(), SimpleSpan::new(0, len), "{len}");

      let comment = "#".to_owned() + &name;
      let mut lexer = Steps::<$lexer<'_, $source>>::new(comment.as_str());
      match lexer.lex() {
        Some(Ok($token::Comment(token))) => assert_eq!(&token[..], comment.as_str(), "{len}"),
        other => panic!("{len}: expected a comment, got {other:?}"),
      }
      assert_eq!(lexer.span(), SimpleSpan::new(0, len + 1), "{len}");
    }
  };
}

macro_rules! dialect {
  ($dialect:ident) => {
    mod $dialect {
      use tokora::SimpleSpan;

      use super::{
        PackBytes, PackHeapBytes, PackHeapText, PackWideBytes, PackWideText, Utf8Bytes, lengths,
      };
      use crate::{
        steps::Steps,
        $dialect::lossless::{LosslessLexer, LosslessToken},
      };

      /// The default, the empty and a wide budget each lex a byte token of any length.
      #[test]
      fn a_packvec_bytes_lexer_keeps_a_token_of_any_length() {
        bytes_keep_any_length!(LosslessLexer, LosslessToken, PackBytes);
        bytes_keep_any_length!(LosslessLexer, LosslessToken, PackHeapBytes);
        bytes_keep_any_length!(LosslessLexer, LosslessToken, PackWideBytes);
      }

      /// The same for a text token.
      #[test]
      fn a_packvec_text_lexer_keeps_a_token_of_any_length() {
        text_keeps_any_length!(LosslessLexer, LosslessToken, Utf8Bytes);
        text_keeps_any_length!(LosslessLexer, LosslessToken, PackHeapText);
        text_keeps_any_length!(LosslessLexer, LosslessToken, PackWideText);
      }
    }
  };
}

#[cfg(feature = "graphql")]
dialect!(graphql);

#[cfg(feature = "graphqlx")]
dialect!(graphqlx);
