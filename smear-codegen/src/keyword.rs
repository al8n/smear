//! Rust 2024's keywords: the output's edition reserves each, and syn 3, which holds to the 2021
//! edition's list, reads `gen` as an identifier.
//!
//! A name the base makes is written raw past such a keyword, and a name a caller or a schema gives
//! as text is refused unless it is written raw: `r#gen`.

use proc_macro2::{TokenStream, TokenTree};
use syn::Ident;

/// Rust 2024's strict keywords, then its reserved ones: an identifier is spelled as none of them
/// but raw.
const KEYWORDS: [&str; 52] = [
  "as", "async", "await", "break", "const", "continue", "crate", "dyn", "else", "enum", "extern",
  "false", "fn", "for", "if", "impl", "in", "let", "loop", "match", "mod", "move", "mut", "pub",
  "ref", "return", "self", "Self", "static", "struct", "super", "trait", "true", "type", "unsafe",
  "use", "where", "while", "abstract", "become", "box", "do", "final", "gen", "macro", "override",
  "priv", "try", "typeof", "unsized", "virtual", "yield",
];

/// Whether `word` is a keyword of Rust 2024 that syn reads as an identifier: one rustc refuses
/// where syn accepts it.
pub(crate) fn unread(word: &str) -> bool {
  KEYWORDS.contains(&word) && syn::parse_str::<Ident>(word).is_ok()
}

/// The first identifier `tokens` spell that is such a keyword written bare, at any depth.
///
/// syn parsed `tokens` already, so each such word stands where syn read an identifier: a raw one
/// is spelled with its `r#`, and so is no such word.
pub(crate) fn bare(tokens: TokenStream) -> Option<String> {
  let mut stack: Vec<TokenStream> = vec![tokens];
  while let Some(stream) = stack.pop() {
    for tree in stream {
      match tree {
        TokenTree::Ident(ident) => {
          let word = ident.to_string();
          if unread(&word) {
            return Some(word);
          }
        }
        TokenTree::Group(group) => stack.push(group.stream()),
        TokenTree::Punct(_) | TokenTree::Literal(_) => {}
      }
    }
  }
  None
}
