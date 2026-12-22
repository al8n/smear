//! Rust 2024's keywords: the output's edition reserves each, and syn 3, which holds to the 2021
//! edition's list, reads `gen` as an identifier.
//!
//! A name the base makes is written raw past such a keyword. A name a caller or a schema gives in
//! Rust syntax is judged early where syn models it as a name, and nowhere else: each identifier,
//! lifetime and label of its parsed tree, a macro's path among them, holding such a keyword bare
//! is refused. What syn keeps as tokens is not judged at all: a macro's body, which is the
//! macro's, so `stringify!(gen)` stays valid Rust 2024; an attribute's tokens; and syntax syn does
//! not model, a grouped import among it. A bare `gen` there reaches the file, and rustc reports
//! it there. The check is finite, by syn's model, and no scan of tokens stands in for it.

use syn::{Attribute, Expr, ExprPath, Ident, Lifetime, Path, Type, visit::Visit};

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

impl Names for Attribute {
  fn walk(&self, finder: &mut Finder) {
    finder.visit_attribute(self);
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

/// The walk of [`bare`]: syn's own, which visits a macro's path and an attribute's, and reads no
/// token it keeps as written.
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
}
