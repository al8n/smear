//! Rust 2024's keywords: the output's edition reserves each, and syn 3, which holds to the 2021
//! edition's list, reads `gen` as an identifier.
//!
//! A name the base makes is written raw past such a keyword. A name a caller or a schema gives in
//! Rust syntax is refused where its parsed tree holds one bare, in an identifier position or as a
//! lifetime's name, and where syntax syn does not model, which it keeps as tokens, holds one: there
//! every identifier is read as a name. A macro's body and an attribute's tokens are not judged,
//! in a parsed tree or among such tokens: what a macro makes of its tokens is the macro's, and
//! `stringify!(gen)` is valid Rust 2024.

use proc_macro2::{Delimiter, Spacing, TokenStream, TokenTree};
use syn::{Expr, ExprPath, Ident, Lifetime, Macro, MetaList, Path, Type, visit::Visit};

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

/// A keyword of Rust 2024 that syn reads as an identifier, `gen`, written bare where a parsed tree
/// holds a name.
#[derive(Clone, Debug, PartialEq, Eq)]
#[non_exhaustive]
pub enum Bare {
  /// In an identifier position, where its raw form, `r#gen`, names what was meant.
  Ident(String),
  /// As a lifetime's or a label's name, which Rust 2024 refuses.
  Lifetime(String),
}

impl Bare {
  /// The keyword.
  pub fn word(&self) -> &str {
    match self {
      Self::Ident(word) | Self::Lifetime(word) => word,
    }
  }

  /// What to write in its place.
  pub fn advice(&self) -> String {
    match self {
      Self::Ident(word) => format!("write it raw, `r#{word}`"),
      Self::Lifetime(word) => format!("`'{word}` names no lifetime there, so give it another name"),
    }
  }
}

/// A parsed value whose names [`bare`] reads: its syn tree, walked.
pub trait Names {
  /// Walks the value with `finder`.
  fn walk(&self, finder: &mut Finder);
}

impl Names for Ident {
  fn walk(&self, finder: &mut Finder) {
    finder.visit_ident(self);
  }
}

impl Names for Path {
  fn walk(&self, finder: &mut Finder) {
    finder.visit_path(self);
  }
}

impl Names for Type {
  fn walk(&self, finder: &mut Finder) {
    finder.visit_type(self);
  }
}

impl Names for ExprPath {
  fn walk(&self, finder: &mut Finder) {
    finder.visit_expr_path(self);
  }
}

impl Names for Expr {
  fn walk(&self, finder: &mut Finder) {
    finder.visit_expr(self);
  }
}

/// The first keyword of Rust 2024 that syn reads as an identifier that `node`'s tree holds bare
/// where it holds a name: an identifier, a lifetime or a label. A macro's path is read, and its
/// body is not.
pub(crate) fn bare<T: Names + ?Sized>(node: &T) -> Option<Bare> {
  let mut finder = Finder(None);
  node.walk(&mut finder);
  finder.0
}

/// The walk of [`bare`]: syn's own, which visits a macro's path and keeps its body as tokens.
pub struct Finder(Option<Bare>);

impl Finder {
  /// Notes `ident` when it is such a keyword, as a lifetime's name when `lifetime` says so.
  fn name(&mut self, ident: &Ident, lifetime: bool) {
    if self.0.is_none() {
      let word = ident.to_string();
      if unread(&word) {
        self.0 = Some(if lifetime {
          Bare::Lifetime(word)
        } else {
          Bare::Ident(word)
        });
      }
    }
  }
}

impl<'ast> Visit<'ast> for Finder {
  fn visit_ident(&mut self, ident: &'ast Ident) {
    self.name(ident, false);
  }

  fn visit_lifetime(&mut self, lifetime: &'ast Lifetime) {
    self.name(&lifetime.ident, true);
  }

  /// A macro's path is a name, and its body the macro's.
  fn visit_macro(&mut self, node: &'ast Macro) {
    self.visit_path(&node.path);
  }

  /// An attribute's path is a name, and its tokens the attribute's.
  fn visit_meta_list(&mut self, node: &'ast MetaList) {
    self.visit_path(&node.path);
  }

  /// The tokens of syntax syn does not model, a grouped import's among them: each identifier, and
  /// each lifetime's name, but a macro invocation's body and an attribute's tokens, found with an
  /// explicit stack.
  fn visit_token_stream(&mut self, tokens: &'ast TokenStream) {
    let mut stack: Vec<Vec<TokenTree>> = vec![tokens.clone().into_iter().collect()];
    while let Some(trees) = stack.pop() {
      let mut at = 0;
      while let Some(tree) = trees.get(at) {
        at += 1;
        match tree {
          // `'name`: a lifetime.
          TokenTree::Punct(punct)
            if punct.as_char() == '\'' && punct.spacing() == Spacing::Joint =>
          {
            if let Some(TokenTree::Ident(ident)) = trees.get(at) {
              self.name(ident, true);
              at += 1;
            }
          }
          // `#[…]` and `#![…]`: an attribute, whose tokens are its own.
          TokenTree::Punct(punct) if punct.as_char() == '#' => {
            if matches!(trees.get(at), Some(TokenTree::Punct(bang)) if bang.as_char() == '!') {
              at += 1;
            }
            let bracketed = matches!(
              trees.get(at),
              Some(TokenTree::Group(group)) if group.delimiter() == Delimiter::Bracket
            );
            if bracketed {
              at += 1;
            }
          }
          TokenTree::Ident(ident) => {
            self.name(ident, false);
            // `path!(…)`: a macro's body, which is the macro's. A macro's path ends in an
            // identifier no keyword spells, so `if !(x)` is a negation, and its `!` stands apart,
            // so `x != y` is a comparison. Only `macro_rules! name {…}` names what it defines
            // between the `!` and the body.
            let word = ident.to_string();
            let bang = matches!(
              trees.get(at),
              Some(TokenTree::Punct(bang))
                if bang.as_char() == '!' && bang.spacing() == Spacing::Alone
            );
            if bang && !KEYWORDS.contains(&word.as_str()) {
              at += 1;
              if word == "macro_rules"
                && let Some(TokenTree::Ident(defined)) = trees.get(at)
              {
                self.name(defined, false);
                at += 1;
              }
              if matches!(trees.get(at), Some(TokenTree::Group(_))) {
                at += 1;
              }
            }
          }
          TokenTree::Group(group) => stack.push(group.stream().into_iter().collect()),
          _ => {}
        }
      }
    }
  }
}
