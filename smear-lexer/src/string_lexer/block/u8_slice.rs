use tokora::{
  SimpleSpan,
  lexer::Lexable,
  logos::{Lexer, Logos, Source},
  utils::Lexeme,
};

use crate::{
  error::{LexemeErrors, StringError, StringErrors},
  utf8::IllFormedUtf8,
};

#[cfg(any(feature = "graphql", feature = "graphqlx"))]
use super::super::SkipRefusal;
use super::{super::SealedWrapper, BlockScan, LitBlockStr, find_block_close_simd};

#[derive(Logos, Copy, Clone, Debug, Eq, PartialEq, Ord, PartialOrd, Hash)]
#[logos(crate = tokora::logos, utf8 = false, error(StringError<u8>))]
pub(crate) enum BlockStringToken {
  /// \\"\\"\\" inside block string
  #[token("\\\"\"\"")]
  EscapedTripleQuote,
  /// terminator
  #[token("\"\"\"")]
  TripleQuote,
  /// Runs of any characters except the double quote **and backslash**;
  /// includes newlines and C0 controls.
  #[regex(r#"[^"\\]+"#)]
  Continue,
  /// A lone backslash (not followed by `"""`) is just content.
  #[token("\\")]
  Backslash,
  /// A single quote that is **not** part of `"""` (content)
  #[token("\"")]
  Quote,
}

impl<'a, S, T> Lexable<&mut SealedWrapper<Lexer<'a, T>>, StringErrors<u8>>
  for LitBlockStr<S::Slice<'a>>
where
  T: Logos<'a, Source = S>,
  S: Source + ?Sized + 'a,
  S::Slice<'a>: AsRef<[u8]>,
{
  #[inline]
  fn lex(lexer: &mut SealedWrapper<Lexer<'a, T>>) -> Result<Self, StringErrors<u8>>
  where
    Self: Sized,
  {
    lex_block_str_from_bytes(lexer)
  }
}

/// The Logos-path block-string lexer over a byte source.
///
/// Three callers reach it, all with a byte source: `LitStr::try_from(&[u8])`,
/// the lossless byte lexers through [`Lexable`], and a byte source's delegation,
/// which re-lexes a block literal the fast path refused. A text source reaches
/// the `str` twin instead.
///
/// A terminated literal whose content is not well-formed UTF-8 is refused with
/// one [`StringError::UnsupportedCharacter`] per ill-formed sequence, each at
/// its absolute span, up to the sixteen a record keeps, and then
/// [`StringError::Omitted`] counting the rest. The sequences are
/// [`IllFormedUtf8`]'s, the same walk `skip_block_str_from_bytes::<true>`
/// refuses on, which is what keeps delegation's `expect_err` true for a block
/// literal.
#[inline]
pub(crate) fn lex_block_str_from_bytes<'a, S, T>(
  lexer: &mut SealedWrapper<Lexer<'a, T>>,
) -> Result<LitBlockStr<S::Slice<'a>>, StringErrors<u8>>
where
  T: Logos<'a, Source = S>,
  S: Source + ?Sized + 'a,
  S::Slice<'a>: AsRef<[u8]>,
{
  let remainder = lexer.remainder();
  let remainder_bytes = remainder.as_ref();

  let BlockScan { close, escaped, .. } = find_block_close_simd(remainder_bytes);

  match close {
    Some(start) => {
      // Where the content starts, read before the bump moves the span's end: every caller has
      // consumed exactly the opening `"""` by now.
      let base = lexer.span().end;
      lexer.bump(start + 3);

      let content = &remainder_bytes[..start];

      let mut errs = LexemeErrors::new();
      for bad in IllFormedUtf8::new(content) {
        errs.push(StringError::UnsupportedCharacter(Lexeme::Range(
          SimpleSpan::new(base + bad.start, base + bad.end),
        )));
      }
      if !errs.is_empty() {
        return Err(errs.into_string_errors());
      }

      Ok(LitBlockStr::lexed(lexer.slice(), content, escaped))
    }
    None => {
      lexer.bump(remainder_bytes.len());
      Err(LexemeErrors::new().into_unterminated(StringError::unterminated_block_string()))
    }
  }
}

/// `&[u8]` block-string scanner for the SIMD syntactic fast path, which uses it
/// for every source type, text sources included.
///
/// `src` is the block-string body **after** the opening `"""`. Mirrors
/// [`skip_inline_str_simd`](crate::skip_inline_str_simd)'s convention: on a
/// valid literal the `usize` carried by the returned [`LitBlockStr`] is the
/// number of bytes consumed **after** the opening delimiter — the content plus
/// the always-3-byte closing `"""` — so the caller recovers the full token by
/// adding the 3 opening bytes. Whether the literal is plain comes from the same
/// two questions that [`lex_block_str_from_bytes`] asks, so the emitted token
/// is identical to the Logos-delegated one.
///
/// `CHECK_UTF8` is `true` for a byte source, whose string literals must be
/// well-formed UTF-8 (smear#246), and `false` for a text source, which pays
/// nothing for it. When it is `true`, a terminated body with any ill-formed
/// sequence is refused at the first one [`IllFormedUtf8`] yields; that is the
/// same walk [`lex_block_str_from_bytes`] reports every sequence from, so the
/// delegation that follows refuses too.
///
/// An unterminated or ill-formed body returns `Err`, and the SIMD lexer
/// discards the payload and delegates the whole token to Logos rather than
/// constructing a source-typed error on the fast path. An unterminated body is
/// never checked for UTF-8 here, and the delegated lexer does not check it
/// either: its answer is the unterminated error alone.
#[cfg(any(feature = "graphql", feature = "graphqlx"))]
#[inline]
pub(crate) fn skip_block_str_from_bytes<const CHECK_UTF8: bool>(
  src: &[u8],
) -> Result<LitBlockStr<usize>, SkipRefusal> {
  let BlockScan {
    read,
    close,
    escaped,
  } = find_block_close_simd(src);

  match close {
    Some(start) => {
      let content = &src[..start];

      // The payload is dead, so nothing is built for the refusal.
      if CHECK_UTF8 && IllFormedUtf8::new(content).next().is_some() {
        return Err(SkipRefusal {
          consumed: start + 3,
          errors: StringErrors::default(),
        });
      }

      // Bytes consumed AFTER the opening `"""`: the content length (`start`, the
      // close offset) plus the always-3-byte closing `"""`. This mirrors the
      // Logos path's `lexer.bump(start + 3)` verbatim, so the token span covers
      // the full `"""…"""` including both delimiters.
      Ok(LitBlockStr::lexed(start + 3, content, escaped))
    }
    None => Err(SkipRefusal {
      consumed: read,
      errors: LexemeErrors::new().into_unterminated(StringError::unterminated_block_string()),
    }),
  }
}
