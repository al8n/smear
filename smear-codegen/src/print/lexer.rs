//! rustc's reading of a published text, and of an item's own tokens, as one flat sequence of
//! tokens, which [`print`](super) compares exactly.
//!
//! A text is tokenized by `rustc_lexer`, as rust-analyzer publishes it (`ra-ap-rustc_lexer`
//! 0.174.0, from rust-lang/rust `ea088e0a3dd50c494b4589c3c121d7469dceec8f`, whose `src/lib.rs`
//! is the same as `compiler/rustc_lexer/src/lib.rs` of rustc 1.100.1), and each token is checked
//! as `rustc_parse`'s lexer checks it, `compiler/rustc_parse/src/lexer/mod.rs` of rustc 1.100.1
//! (`20ddd01716a87c0fcf06ae4752d85a4abc15bcdf`), under Rust 2024: a token it refuses refuses the
//! text. A literal's contents are checked by `rustc-literal-escaper` 0.0.8, the version rustc
//! 1.100.1 uses, in the mode rustc uses for its kind.
//!
//! The flat sequence is what a procedural macro reads: a group's delimiters as tokens of their own,
//! identifiers by their spelling, raw ones raw, a lifetime as one token, literals by their source
//! text, and each punctuation mark with its spacing, `Joint` when the next token is a mark with no
//! whitespace and no comment between them, and `Alone` before any other token, a lifetime among them. A doc comment is the attribute rustc
//! hands a procedural macro for it (`compiler/rustc_expand/src/proc_macro_server.rs` of rustc
//! 1.100.1).

use proc_macro2::{Delimiter, Literal, Spacing, TokenStream, TokenTree, token_stream};
use ra_ap_rustc_lexer::{Base, DocStyle, FrontmatterAllowed, LiteralKind, TokenKind, tokenize};
use rustc_literal_escaper::{Mode, check_for_errors};

/// One token of a flat sequence.
#[derive(Clone, Debug, PartialEq, Eq)]
pub(crate) enum Flat {
  /// A group's opening delimiter.
  Open(Delimiter),
  /// A group's closing delimiter.
  Close(Delimiter),
  /// An identifier, by its spelling, `r#` and all.
  Ident(String),
  /// A lifetime or a label: its `'` and its name.
  Lifetime(String),
  /// A literal, by its source text.
  Literal(String),
  /// A punctuation mark, and whether it is `Joint`.
  Punct(char, bool),
}

/// `tokens` flattened, as they were emitted: each group's delimiters as tokens of their own, a
/// joint `'` and the identifier after it as one lifetime, and each mark with its own spacing,
/// read as rustc hands it to a procedural macro: a mark held `Joint` before a token that is no
/// mark is `Alone`.
///
/// rustc spaces a mark `Joint` only before a token that `Token::is_punct` accepts
/// (`compiler/rustc_ast/src/token.rs` of rustc 1.100.1); before an identifier, a literal, a
/// lifetime, a raw lifetime or a delimiter it is `JointHidden`, which the proc-macro conversion
/// (`compiler/rustc_expand/src/proc_macro_server.rs`) hands over as `Alone`. proc-macro2's fallback
/// lexer writes `Joint` there for ordinary text such as `&'a T` and `='x'`, so an item a hook
/// parsed with `syn::parse_str` holds `Joint` where no compiled text could. That `Joint` is read
/// as the `Alone` rustc would hand a macro for the same text; a `Joint` mark before another mark
/// is kept. The stream's last mark is `Alone` too: `tokens` are one item's own, as
/// `driver::parse_items` splits them, and no token follows it in the text that spells the item. Walked with an explicit stack, so that no depth of nesting deepens the call stack.
pub(crate) fn flatten(tokens: &TokenStream) -> Vec<Flat> {
  type Level = (
    std::iter::Peekable<token_stream::IntoIter>,
    Option<Delimiter>,
  );
  let mut out = Vec::new();
  let mut stack: Vec<Level> = vec![(tokens.clone().into_iter().peekable(), None)];
  while let Some((mut trees, close)) = stack.pop() {
    let mut descended = false;
    while let Some(tree) = trees.next() {
      match tree {
        TokenTree::Group(group) => {
          out.push(Flat::Open(group.delimiter()));
          let inner = group.stream().into_iter().peekable();
          stack.push((trees, close));
          stack.push((inner, Some(group.delimiter())));
          descended = true;
          break;
        }
        TokenTree::Ident(ident) => out.push(Flat::Ident(ident.to_string())),
        TokenTree::Literal(literal) => out.push(Flat::Literal(literal.to_string())),
        TokenTree::Punct(mark) => {
          let joint = mark.spacing() == Spacing::Joint;
          if mark.as_char() == '\''
            && joint
            && let Some(TokenTree::Ident(name)) =
              trees.next_if(|tree| matches!(tree, TokenTree::Ident(_)))
          {
            out.push(Flat::Lifetime(format!("'{name}")));
          } else {
            out.push(Flat::Punct(mark.as_char(), joint));
          }
        }
      }
    }
    if !descended && let Some(delimiter) = close {
      out.push(Flat::Close(delimiter));
    }
  }
  for at in 1..out.len() {
    if !matches!(out[at], Flat::Punct(..))
      && let Flat::Punct(_, joint) = &mut out[at - 1]
    {
      *joint = false;
    }
  }
  // No token follows the last mark of the stream, which is `Alone` in the text that spells it: the
  // text's next token, were there one, would be the next item's, and an item is published apart
  // from the next by its newline.
  if let Some(Flat::Punct(_, joint)) = out.last_mut() {
    *joint = false;
  }
  out
}

/// `text`'s tokens as rustc reads them, flattened as [`flatten`] flattens an item's, each with the
/// byte offset where its source ends; `None` where `rustc_parse`'s lexer refuses the text under
/// Rust 2024. Linear, and with no recursion.
pub(crate) fn lex(text: &str) -> Option<Vec<(Flat, usize)>> {
  let mut out: Vec<(Flat, usize)> = Vec::new();
  // Whether whitespace or a comment stands between the last token and the next.
  let mut apart = true;
  let mut at = 0;
  for token in tokenize(text, FrontmatterAllowed::No) {
    let (start, end) = (at, at + token.len as usize);
    at = end;
    let source = text.get(start..end)?;
    let flat = match token.kind {
      TokenKind::Whitespace | TokenKind::LineComment { doc_style: None } => {
        apart = true;
        continue;
      }
      // `report_unterminated_block_comment`.
      TokenKind::BlockComment {
        terminated: false, ..
      } => return None,
      TokenKind::BlockComment {
        doc_style: None, ..
      } => {
        apart = true;
        continue;
      }
      TokenKind::BlockComment {
        doc_style: Some(style),
        ..
      } => {
        doc(&mut out, style, source.get(3..source.len() - 2)?, end);
        apart = true;
        continue;
      }
      TokenKind::LineComment {
        doc_style: Some(style),
      } => {
        doc(&mut out, style, source.get(3..)?, end);
        apart = true;
        continue;
      }
      TokenKind::Ident => Flat::Ident(source.to_owned()),
      // `CannotBeRawIdent`.
      TokenKind::RawIdent if !can_be_raw(source.get(2..)?) => return None,
      TokenKind::RawIdent => Flat::Ident(source.to_owned()),
      // "lifetimes cannot start with a number".
      TokenKind::Lifetime {
        starts_with_number: true,
      } => return None,
      TokenKind::Lifetime {
        starts_with_number: false,
      } => Flat::Lifetime(source.to_owned()),
      // `CannotBeRawLifetime`, and a raw lifetime a `'` follows, which is a character literal
      // of more than one character.
      TokenKind::RawLifetime
        if !can_be_raw(source.get(3..)?)
          || text.get(end..).is_some_and(|rest| rest.starts_with('\'')) =>
      {
        return None;
      }
      TokenKind::RawLifetime => Flat::Lifetime(source.to_owned()),
      TokenKind::Literal { kind, suffix_start } => {
        if !literal(source, kind, suffix_start as usize) {
          return None;
        }
        Flat::Literal(source.to_owned())
      }
      // `report_unknown_prefix`, an error from Rust 2021.
      TokenKind::UnknownPrefix | TokenKind::UnknownPrefixLifetime => return None,
      // `maybe_report_guarded_str`: `#"`, `##` and every longer run of `#`, an error in Rust 2024.
      TokenKind::GuardedStrPrefix => return None,
      // Identifiers cannot contain emoji.
      TokenKind::InvalidIdent => return None,
      // `UnknownTokenStart`.
      TokenKind::Unknown => return None,
      // A frontmatter only opens a file, and the texts lexed here are items.
      TokenKind::Frontmatter { .. } => return None,
      TokenKind::Eof => break,
      TokenKind::OpenParen => Flat::Open(Delimiter::Parenthesis),
      TokenKind::OpenBrace => Flat::Open(Delimiter::Brace),
      TokenKind::OpenBracket => Flat::Open(Delimiter::Bracket),
      TokenKind::CloseParen => Flat::Close(Delimiter::Parenthesis),
      TokenKind::CloseBrace => Flat::Close(Delimiter::Brace),
      TokenKind::CloseBracket => Flat::Close(Delimiter::Bracket),
      TokenKind::Semi => Flat::Punct(';', false),
      TokenKind::Comma => Flat::Punct(',', false),
      TokenKind::Dot => Flat::Punct('.', false),
      TokenKind::At => Flat::Punct('@', false),
      TokenKind::Pound => Flat::Punct('#', false),
      TokenKind::Tilde => Flat::Punct('~', false),
      TokenKind::Question => Flat::Punct('?', false),
      TokenKind::Colon => Flat::Punct(':', false),
      TokenKind::Dollar => Flat::Punct('$', false),
      TokenKind::Eq => Flat::Punct('=', false),
      TokenKind::Bang => Flat::Punct('!', false),
      TokenKind::Lt => Flat::Punct('<', false),
      TokenKind::Gt => Flat::Punct('>', false),
      TokenKind::Minus => Flat::Punct('-', false),
      TokenKind::And => Flat::Punct('&', false),
      TokenKind::Or => Flat::Punct('|', false),
      TokenKind::Plus => Flat::Punct('+', false),
      TokenKind::Star => Flat::Punct('*', false),
      TokenKind::Slash => Flat::Punct('/', false),
      TokenKind::Caret => Flat::Punct('^', false),
      TokenKind::Percent => Flat::Punct('%', false),
    };
    // A mark is `Joint` when the next token is a mark, nothing between them. rustc spaces a mark
    // before a lifetime `JointHidden`, which a macro receives as `Alone`: `Token::is_punct`
    // refuses a lifetime (`compiler/rustc_ast/src/token.rs`, rustc 1.100.1).
    if !apart
      && matches!(flat, Flat::Punct(..))
      && let Some((Flat::Punct(_, joint), _)) = out.last_mut()
    {
      *joint = true;
    }
    out.push((flat, end));
    apart = false;
  }
  Some(out)
}

/// Whether `rustc_parse`'s lexer accepts the literal `source`, of `kind`, whose suffix starts at
/// byte `suffix_start`: `cook_lexer_literal` and `cook_quoted`, and the suffix `_` alone, which
/// `UnderscoreLiteralSuffix` refuses.
fn literal(source: &str, kind: LiteralKind, suffix_start: usize) -> bool {
  let Some((body, suffix)) = source.split_at_checked(suffix_start) else {
    return false;
  };
  if suffix == "_" {
    return false;
  }
  // The contents between `prefix` and `postfix` bytes, which hold no fatal escape error.
  let quoted = |prefix: usize, postfix: usize, mode: Mode| -> bool {
    let Some(contents) = body.get(prefix..body.len().saturating_sub(postfix)) else {
      return false;
    };
    let mut fatal = false;
    check_for_errors(contents, mode, |_, error| fatal |= error.is_fatal());
    !fatal
  };
  match kind {
    LiteralKind::Char { terminated } => terminated && quoted(1, 1, Mode::Char),
    LiteralKind::Byte { terminated } => terminated && quoted(2, 1, Mode::Byte),
    LiteralKind::Str { terminated } => terminated && quoted(1, 1, Mode::Str),
    LiteralKind::ByteStr { terminated } => terminated && quoted(2, 1, Mode::ByteStr),
    LiteralKind::CStr { terminated } => terminated && quoted(2, 1, Mode::CStr),
    LiteralKind::RawStr {
      n_hashes: Some(hashes),
    } => {
      let hashes = usize::from(hashes);
      quoted(2 + hashes, 1 + hashes, Mode::RawStr)
    }
    LiteralKind::RawByteStr {
      n_hashes: Some(hashes),
    } => {
      let hashes = usize::from(hashes);
      quoted(3 + hashes, 1 + hashes, Mode::RawByteStr)
    }
    LiteralKind::RawCStr {
      n_hashes: Some(hashes),
    } => {
      let hashes = usize::from(hashes);
      quoted(3 + hashes, 1 + hashes, Mode::RawCStr)
    }
    // `report_raw_str_error`.
    LiteralKind::RawStr { n_hashes: None }
    | LiteralKind::RawByteStr { n_hashes: None }
    | LiteralKind::RawCStr { n_hashes: None } => false,
    // `NoDigitsLiteral`.
    LiteralKind::Int {
      empty_int: true, ..
    } => false,
    // `InvalidDigitLiteral`.
    LiteralKind::Int {
      base: base @ (Base::Binary | Base::Octal),
      ..
    } => body
      .get(2..)
      .is_some_and(|digits| digits.chars().all(|c| c == '_' || c.is_digit(base as u32))),
    LiteralKind::Int { .. } => true,
    // `EmptyExponentFloat`.
    LiteralKind::Float {
      empty_exponent: true,
      ..
    } => false,
    // `FloatLiteralUnsupportedBase`.
    LiteralKind::Float { base, .. } => base == Base::Decimal,
  }
}

/// Whether `name` can be a raw identifier's or a raw lifetime's: rustc's `Symbol::can_be_raw`,
/// `compiler/rustc_span/src/symbol.rs` of rustc 1.100.1, which refuses the empty name, `_` and the
/// path segment keywords.
fn can_be_raw(name: &str) -> bool {
  !matches!(name, "" | "_" | "super" | "self" | "Self" | "crate")
}

/// Pushes the attribute rustc hands a procedural macro for a doc comment of `style` whose text is
/// `content`, each of its tokens ending at `end`: `#`, `!` for an inner one, and `[doc = "…"]`,
/// all `Alone`, the text escaped as [`doc_literal`] escapes it.
fn doc(out: &mut Vec<(Flat, usize)>, style: DocStyle, content: &str, end: usize) {
  out.push((Flat::Punct('#', false), end));
  if style == DocStyle::Inner {
    out.push((Flat::Punct('!', false), end));
  }
  out.push((Flat::Open(Delimiter::Bracket), end));
  out.push((Flat::Ident(String::from("doc")), end));
  out.push((Flat::Punct('=', false), end));
  out.push((Flat::Literal(doc_text(content)), end));
  out.push((Flat::Close(Delimiter::Bracket), end));
}

/// The source text of the string literal rustc hands a procedural macro for a doc comment whose
/// text is `content`: each character escaped by `char::escape_debug`, between double quotes.
pub(crate) fn doc_text(content: &str) -> String {
  let mut text = String::with_capacity(content.len() + 2);
  text.push('"');
  text.extend(content.chars().flat_map(char::escape_debug));
  text.push('"');
  text
}

/// The literal of a doc attribute that prettyplease prints as the doc comment `///{content}`, and
/// that rustc hands a procedural macro back as it was: [`doc_text`]'s. proc-macro2 reads any such
/// text as a literal; were it not to, the literal is proc-macro2's own escaping of `content`, which
/// is published from its tokens.
pub(crate) fn doc_literal(content: &str) -> Literal {
  doc_text(content)
    .parse()
    .unwrap_or_else(|_| Literal::string(content))
}

#[cfg(test)]
mod tests;
