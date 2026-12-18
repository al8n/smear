//! The one printing boundary every item crosses: a hook's, vitrina's and the base's own, each of
//! which can carry a schema's Rust syntax, through `@rust` and `@extern` strings among others.
//!
//! # The invariant
//!
//! An item's published text, whichever printer wrote it, is checked as text:
//!
//! - proc-macro2 lexes it back to the item's tokens, as they were emitted, token for token as rustc
//!   reads them: identifiers by their spelling, literals by their source text, groups by their
//!   delimiter, and punctuation as rustc glues it, `>>`, `>=`, `>>=` and `<<` taken as their marks,
//!   which rustc's parser splits as a generic's brackets ([`same`]); and
//! - a lexical scan finds in it no Rust 2024 guarded string and no reserved prefix, which
//!   proc-macro2's lexer reads where rustc's does not, no bidi control written out, and no carriage
//!   return ([`lexically_sound`]).
//!
//! So what is published is what was emitted, as rustc reads both: a derive or an attribute macro
//! that reads the item reads the same tokens, its punctuation glued as it was. A mark's `Joint`
//! flag where rustc glues nothing, a `>` before `,` or a `&` before a lifetime, is no part of it:
//! rustc reads `&'a` and `& 'a` as the same tokens.
//!
//! # The printers
//!
//! prettyplease prints an item only where it cannot reinterpret it: where a walk of the item's tree
//! finds no macro invocation, of any kind, no node syn keeps as tokens for syntax it does not
//! model, no group with no delimiter, and no attribute but the built-ins syn models as typed
//! syntax, [`TYPED_ATTRIBUTES`]. prettyplease reads a macro by its name, which may be another's,
//! and an opaque attribute's tokens as it likes; `catch_unwind` stays as the last net for a panic.
//! Its text that fails the invariant, a doc comment it writes of a raw string or of a bidi control
//! among them, falls back to the item's tokens written by proc-macro2's `Display`, on one line. A
//! `Display` text that fails it, a joint `/` before `*` that it writes as a comment's start among
//! them, is no source of the item: the item is `smear::codegen::model-error` at its origin.
//!
//! smear-codegen's own items carry the escaped literals prettyplease writes, so they print, and
//! keep their formatting, as does a hook's item built with syn or `quote!`, `&'a`, `<'a>`,
//! `Vec<u8>,`, `x?;`, `::<` and `Vec<Vec<u8>>` among it. An item prettyplease glues two marks of
//! that the item kept apart, `& &x` printed `&&x`, or adds a comma to or drops one from, is written
//! from its tokens.
//!
//! An item is printed at the depth it stands at, inside as many modules, so that prettyplease
//! indents it, a literal's lines and a comment's untouched. Printing recurses once for each of
//! those modules, so an item deeper than [`MAX_DEPTH`], which smear's default limits never place,
//! is written from its tokens. An item written from its tokens is one line, which a literal of more
//! lines continues.
//!
//! The default panic hook writes a caught panic's message to stderr before the fallback runs, and a
//! build that sets `panic = "abort"` loses the fallback with the process.

use std::panic::{self, AssertUnwindSafe};

use proc_macro2::{Delimiter, Spacing, Span, TokenStream, TokenTree};
use smear_compiler::graphqlx::Limits;
use syn::{
  Attribute, Expr, ForeignItem, Ident, ImplItem, Item, ItemMod, Lit, Macro, Pat, TraitItem, Type,
  TypeParamBound, Visibility, visit::Visit,
};
use tokora::diagnostic::Location;

/// The name of the modules an item is printed inside, which no item of the output has.
const WRAPPER: &str = "__smear_codegen_print";

/// One level of indentation, as prettyplease writes it.
pub(crate) const INDENT: &str = "    ";

/// The deepest an item is printed at: smear's default
/// [`max_module_depth`](smear_compiler::graphqlx::Limits::max_module_depth), 64, and one more, for
/// the items of a module that deep. Under limits a caller raised, an item deeper than this is kept
/// as written, at the cost of its formatting and never of the stack.
pub(crate) const MAX_DEPTH: usize = 1 + Limits::new().max_module_depth() as usize;

/// The most stack one module an item is printed inside was measured to cost, in bytes, in the debug
/// profile: prettyplease's printing of the modules and their drop, as the `fragment` module's
/// measurement runs them. The item's text, the modules' lines taken off, is lexed back and compared
/// after, at no cost a module. 256 on aarch64 macOS, rounded up to 1 KiB.
pub(crate) const MODULE_FRAME: usize = 1 << 10;

/// An item a hook or vitrina emitted: its syn tree, the tokens it was emitted as, which its
/// published text must read back as, and where a refusal of it stands.
pub(crate) struct Emitted {
  /// The item, parsed.
  pub(crate) item: Item,
  /// Its tokens as emitted.
  pub(crate) tokens: TokenStream,
  /// Where a refusal of it stands: its definition, or the hook's origin.
  pub(crate) at: Location,
}

/// Whether `tokens` hold a group with no delimiter, `Delimiter::None`, at any depth, found with an
/// explicit stack: what a macro's `$e:expr` leaves, which no source spells. Parentheses in its
/// place are right or wrong by the grammar around them, `Array<(N)>` and `#[doc = (…)]` among the
/// wrong, so tokens that hold one are refused, before syn parses them and drops what it skips.
pub(crate) fn invisible(tokens: &TokenStream) -> bool {
  let mut stack = vec![tokens.clone().into_iter()];
  while let Some(mut trees) = stack.pop() {
    while let Some(tree) = trees.next() {
      if let TokenTree::Group(group) = tree {
        if group.delimiter() == Delimiter::None {
          return true;
        }
        stack.push(trees);
        stack.push(group.stream().into_iter());
        break;
      }
    }
  }
  false
}

/// The published text of `item`, emitted as `tokens`, standing `depth` modules below the file's
/// root: prettyplease's when prettyplease may print it and the text holds the invariant, else
/// `tokens` written by `Display`, on one line indented for `depth`, when that text holds it;
/// `None` when neither does, as the module's docs say. The text ends in a newline.
pub(crate) fn item(item: &Item, tokens: &TokenStream, depth: usize) -> Option<String> {
  if depth <= MAX_DEPTH
    && printable(item)
    && let Some(text) = pretty(item, depth)
    && publishes(&text, tokens)
  {
    return Some(text);
  }
  let text = format!("{}{tokens}\n", INDENT.repeat(depth));
  publishes(&text, tokens).then_some(text)
}

/// Whether `text` publishes `tokens`: it passes the lexical scan, and proc-macro2 lexes it back
/// to exactly `tokens`.
fn publishes(text: &str, tokens: &TokenStream) -> bool {
  lexically_sound(text)
    && text
      .parse::<TokenStream>()
      .is_ok_and(|lexed| same(lexed, tokens.clone()))
}

/// prettyplease's text of `item`, printed inside `depth` modules and those modules' lines taken
/// off; `None` when prettyplease panics, or its text does not open and close with those lines.
pub(crate) fn pretty(item: &Item, depth: usize) -> Option<String> {
  let mut wrapped = item.clone();
  for _ in 0..depth {
    wrapped = Item::Mod(wrapper(wrapped));
  }
  let file = syn::File {
    shebang: None,
    frontmatter: None,
    attrs: Vec::new(),
    items: vec![wrapped],
  };
  let text = panic::catch_unwind(AssertUnwindSafe(|| prettyplease::unparse(&file))).ok()?;

  // The modules' lines off: an opening line at each depth before, and a closing one after.
  let mut start = 0;
  let mut end = text.len();
  for level in 0..depth {
    let open = format!("{}mod {WRAPPER} {{\n", INDENT.repeat(level));
    start += text
      .get(start..)?
      .starts_with(&open)
      .then_some(open.len())?;
    let close = format!("{}}}\n", INDENT.repeat(level));
    end -= text.get(..end)?.ends_with(&close).then_some(close.len())?;
  }
  text.get(start..end).map(str::to_owned)
}

/// The module an item is printed inside: `mod __smear_codegen_print { item }`.
fn wrapper(item: Item) -> ItemMod {
  ItemMod {
    attrs: Vec::new(),
    vis: Visibility::Inherited,
    unsafety: None,
    mod_token: Default::default(),
    ident: Ident::new(WRAPPER, Span::call_site()),
    content: Some((Default::default(), vec![item])),
    semi: None,
  }
}

/// Whether two token streams hold the same tokens as rustc reads them: identifiers by their
/// spelling, lifetimes by theirs, literals by their source text, groups by their delimiter and
/// their tokens, and punctuation as [`rustc_tokens`] glues it. No spacing flag is compared but
/// through the gluing it decides. Compared level by level with an explicit stack, so that no depth
/// of nesting deepens the call stack.
fn same(left: TokenStream, right: TokenStream) -> bool {
  let mut stack = vec![(left, right)];
  while let Some((left, right)) = stack.pop() {
    let (left, right) = (rustc_tokens(left), rustc_tokens(right));
    if left.len() != right.len() {
      return false;
    }
    for pair in left.into_iter().zip(right) {
      match pair {
        (Rustc::Group(one, inner), Rustc::Group(other, other_inner)) => {
          if one != other {
            return false;
          }
          stack.push((inner, other_inner));
        }
        (Rustc::Ident(one), Rustc::Ident(other))
        | (Rustc::Lifetime(one), Rustc::Lifetime(other))
        | (Rustc::Literal(one), Rustc::Literal(other))
        | (Rustc::Punct(one), Rustc::Punct(other))
          if one == other => {}
        _ => return false,
      }
    }
  }
  true
}

/// One token of a level as rustc reads it.
enum Rustc {
  /// An identifier, by its spelling, `r#` and all.
  Ident(String),
  /// A lifetime or a label: its `'` and its name.
  Lifetime(String),
  /// A literal, by its source text.
  Literal(String),
  /// Punctuation, as glued: one token rustc reads, or one mark of a token [`SPLIT`] splits.
  Punct(String),
  /// A group: its delimiter, and its tokens, compared after.
  Group(Delimiter, TokenStream),
}

/// The tokens of one level of `stream` as rustc reads them. A `Joint` mark glues with the mark
/// after it where rustc's [`GLUE`] makes one token, and the glued token with the next where it
/// makes one again, so that `.` `.` `=` is `..=`; a joint `'` glues with the identifier after it
/// into a lifetime. A glued token in [`SPLIT`] is then split back into its marks.
fn rustc_tokens(stream: TokenStream) -> Vec<Rustc> {
  let mut out = Vec::new();
  // The punctuation being glued, and whether its last mark is `Joint`.
  let mut pending: Option<(String, bool)> = None;
  for tree in stream {
    match tree {
      TokenTree::Punct(mark) => {
        let joint = mark.spacing() == Spacing::Joint;
        if let Some((text, true)) = &pending
          && let Some(glued) = glue(text, mark.as_char())
        {
          pending = Some((String::from(glued), joint));
          continue;
        }
        settle(&mut out, pending.take());
        pending = Some((String::from(mark.as_char()), joint));
      }
      TokenTree::Ident(ident) => {
        if let Some((text, true)) = &pending
          && text == "'"
        {
          pending = None;
          out.push(Rustc::Lifetime(format!("'{ident}")));
          continue;
        }
        settle(&mut out, pending.take());
        out.push(Rustc::Ident(ident.to_string()));
      }
      TokenTree::Literal(literal) => {
        settle(&mut out, pending.take());
        out.push(Rustc::Literal(literal.to_string()));
      }
      TokenTree::Group(group) => {
        settle(&mut out, pending.take());
        out.push(Rustc::Group(group.delimiter(), group.stream()));
      }
    }
  }
  settle(&mut out, pending.take());
  out
}

/// Pushes the glued punctuation `pending` onto `out`: as one token, or as its marks when it is in
/// [`SPLIT`].
fn settle(out: &mut Vec<Rustc>, pending: Option<(String, bool)>) {
  let Some((text, _)) = pending else {
    return;
  };
  if SPLIT.contains(&text.as_str()) {
    out.extend(text.chars().map(|mark| Rustc::Punct(String::from(mark))));
  } else {
    out.push(Rustc::Punct(text));
  }
}

/// The token rustc glues `left`, a token, and `next`, the mark after it, into, when `left` is
/// `Joint`.
fn glue(left: &str, next: char) -> Option<&'static str> {
  let mut buffer = [0; 4];
  let next: &str = next.encode_utf8(&mut buffer);
  GLUE
    .iter()
    .find(|&&(one, other, _)| one == left && other == next)
    .map(|&(_, _, glued)| glued)
}

/// rustc's gluing of punctuation: `Token::glue` in `compiler/rustc_ast/src/token.rs` of rustc
/// 1.100.1 (`20ddd01716a87c0fcf06ae4752d85a4abc15bcdf`), the same in the nightly of 2026-12-10
/// (`e25a27c333ec51e8c440bb867f8f2995dcca69c3`). Each row is a token, the token after it, and the
/// token they glue into, in its order, each kind written as its doc comment there spells it. Its
/// one other arm, `SingleQuote` and an identifier into a lifetime, is [`rustc_tokens`]' own. A row
/// whose second token is two marks long, `<` and `<=` among them, glues tokens rustc has glued
/// already; gluing one mark at a time from the left reaches the same tokens through the row before
/// it.
const GLUE: [(&str, &str, &str); 28] = [
  ("=", "=", "=="),
  ("=", ">", "=>"),
  ("<", "=", "<="),
  ("<", "<", "<<"),
  ("<", "<=", "<<="),
  ("<", "-", "<-"),
  (">", "=", ">="),
  (">", ">", ">>"),
  (">", ">=", ">>="),
  ("!", "=", "!="),
  ("+", "=", "+="),
  ("-", "=", "-="),
  ("-", ">", "->"),
  ("*", "=", "*="),
  ("/", "=", "/="),
  ("%", "=", "%="),
  ("^", "=", "^="),
  ("&", "=", "&="),
  ("&", "&", "&&"),
  ("|", "=", "|="),
  ("|", "|", "||"),
  ("<<", "=", "<<="),
  (">>", "=", ">>="),
  (".", ".", ".."),
  (".", "..", "..."),
  ("..", ".", "..."),
  ("..", "=", "..="),
  (":", ":", "::"),
];

/// The glued tokens compared as their marks: rustc's parser splits each where it reads a generic's
/// brackets, so `Vec<Vec<u8>>` printed glued reads as the item's `>` `>`. Where the item held one
/// of them as an operator, a shift or a comparison, the text that holds its marks apart fails to
/// compile; it never compiles to something else.
///
/// ```
/// fn shift(a: u8, b: u32) -> u8 { a >> b }
/// ```
///
/// ```compile_fail
/// fn shift(a: u8, b: u32) -> u8 { a > > b }
/// ```
const SPLIT: [&str; 4] = [">>", ">=", ">>=", "<<"];

/// Whether rustc reads `text` under Rust 2024 as proc-macro2 does: it holds no guarded string, `#`
/// or `##` right before `"`; no reserved prefix, an identifier right before `#`, `"` or `'` that
/// begins no literal and no raw identifier; no unterminated literal or block comment; and no
/// character [`holds_controls`] finds, which is read wherever it stands. Literals and comments are
/// passed over otherwise.
pub(crate) fn lexically_sound(text: &str) -> bool {
  if holds_controls(text) {
    return false;
  }
  let chars: Vec<char> = text.chars().collect();
  let at = |index: usize| chars.get(index).copied();
  let starts_identifier = |c: Option<char>| c.is_some_and(|c| c.is_alphabetic() || c == '_');
  let mut index = 0;
  while let Some(c) = at(index) {
    if c == '/' && at(index + 1) == Some('/') {
      while at(index).is_some_and(|c| c != '\n') {
        index += 1;
      }
    } else if c == '/' && at(index + 1) == Some('*') {
      // Block comments nest.
      let mut depth = 0usize;
      loop {
        match (at(index), at(index + 1)) {
          (Some('/'), Some('*')) => {
            depth += 1;
            index += 2;
          }
          (Some('*'), Some('/')) => {
            depth -= 1;
            index += 2;
            if depth == 0 {
              break;
            }
          }
          (Some(_), _) => index += 1,
          (None, _) => return false,
        }
      }
    } else if c == '"' {
      let Some(end) = string_end(&chars, index, None) else {
        return false;
      };
      index = end;
    } else if c == '\'' {
      // A character literal, or the quote of a lifetime or a label.
      if at(index + 1) == Some('\\') {
        // The quote, the backslash and the character it escapes, then up to the closing quote.
        index += 3;
        while at(index).is_some_and(|c| c != '\'') {
          index += 1;
        }
        if at(index).is_none() {
          return false;
        }
        index += 1;
      } else if at(index + 2) == Some('\'') {
        index += 3;
      } else {
        index += 1;
      }
    } else if c == '#' {
      while at(index) == Some('#') {
        index += 1;
      }
      if at(index) == Some('"') {
        return false;
      }
    } else if starts_identifier(Some(c)) {
      let start = index;
      while at(index).is_some_and(|c| c.is_alphanumeric() || c == '_') {
        index += 1;
      }
      let word: String = chars[start..index].iter().collect();
      let mut hashes = 0;
      while at(index + hashes) == Some('#') {
        hashes += 1;
      }
      match (word.as_str(), at(index)) {
        ("r" | "br" | "cr", Some('#' | '"')) if at(index + hashes) == Some('"') => {
          let Some(end) = string_end(&chars, index + hashes, Some(hashes)) else {
            return false;
          };
          index = end;
        }
        ("r", Some('#')) if hashes == 1 && starts_identifier(at(index + 1)) => index += 1,
        ("b" | "c", Some('"')) => {
          let Some(end) = string_end(&chars, index, None) else {
            return false;
          };
          index = end;
        }
        // A byte literal: its quote is read next.
        ("b", Some('\'')) => {}
        (_, Some('#' | '"' | '\'')) => return false,
        _ => {}
      }
    } else if c.is_ascii_digit() {
      while at(index).is_some_and(|c| c.is_alphanumeric() || c == '_') {
        index += 1;
      }
    } else {
      index += 1;
    }
  }
  true
}

/// Whether `text` holds a character rustc does not read as written: a carriage return, which it
/// reads away before a line feed and refuses alone, or a bidi control, U+202A to U+202E or U+2066
/// to U+2069, which it refuses written out in a literal or a comment.
pub(crate) fn holds_controls(text: &str) -> bool {
  text
    .chars()
    .any(|c| matches!(c, '\r' | '\u{202A}'..='\u{202E}' | '\u{2066}'..='\u{2069}'))
}

/// The index past the string literal whose opening `"` is at `quote` in `chars`: raw, with no
/// escapes, and closed by `"` and that many `#`, when `raw` is `Some`. `None` when it is not
/// closed.
fn string_end(chars: &[char], quote: usize, raw: Option<usize>) -> Option<usize> {
  let hashes = raw.unwrap_or(0);
  let mut index = quote + 1;
  while let Some(&c) = chars.get(index) {
    if raw.is_none() && c == '\\' {
      index += 2;
      continue;
    }
    if c == '"'
      && chars
        .get(index + 1..index + 1 + hashes)
        .is_some_and(|run| run.iter().all(|&c| c == '#'))
    {
      return Some(index + 1 + hashes);
    }
    index += 1;
  }
  None
}

/// The attributes prettyplease may print: built-ins syn models as typed syntax, each written
/// as itself whatever the item. `cfg_attr`, a tool's attribute, and an attribute macro are none of
/// them.
pub(crate) const TYPED_ATTRIBUTES: [&str; 13] = [
  "doc",
  "derive",
  "allow",
  "warn",
  "deny",
  "forbid",
  "expect",
  "cfg",
  "inline",
  "must_use",
  "repr",
  "non_exhaustive",
  "deprecated",
];

/// Whether prettyplease may print `item`, as the module's docs say: a walk of its tree finds no
/// macro invocation, no node syn keeps as tokens, no group with no delimiter, and no attribute but
/// [`TYPED_ATTRIBUTES`].
fn printable(item: &Item) -> bool {
  let mut walk = Printable(true);
  walk.visit_item(item);
  walk.0
}

/// The walk of [`printable`]: `false` once it finds what prettyplease may not print.
struct Printable(bool);

impl<'ast> Visit<'ast> for Printable {
  fn visit_macro(&mut self, _: &'ast Macro) {
    self.0 = false;
  }

  fn visit_attribute(&mut self, node: &'ast Attribute) {
    if !TYPED_ATTRIBUTES
      .iter()
      .any(|name| node.path().is_ident(name))
    {
      self.0 = false;
    }
    syn::visit::visit_attribute(self, node);
  }

  fn visit_item(&mut self, node: &'ast Item) {
    self.0 &= !matches!(node, Item::Verbatim(_));
    syn::visit::visit_item(self, node);
  }

  fn visit_foreign_item(&mut self, node: &'ast ForeignItem) {
    self.0 &= !matches!(node, ForeignItem::Verbatim(_));
    syn::visit::visit_foreign_item(self, node);
  }

  fn visit_trait_item(&mut self, node: &'ast TraitItem) {
    self.0 &= !matches!(node, TraitItem::Verbatim(_));
    syn::visit::visit_trait_item(self, node);
  }

  fn visit_impl_item(&mut self, node: &'ast ImplItem) {
    self.0 &= !matches!(node, ImplItem::Verbatim(_));
    syn::visit::visit_impl_item(self, node);
  }

  fn visit_expr(&mut self, node: &'ast Expr) {
    self.0 &= !matches!(node, Expr::Verbatim(_) | Expr::Group(_));
    syn::visit::visit_expr(self, node);
  }

  fn visit_pat(&mut self, node: &'ast Pat) {
    self.0 &= !matches!(node, Pat::Verbatim(_));
    syn::visit::visit_pat(self, node);
  }

  fn visit_type(&mut self, node: &'ast Type) {
    self.0 &= !matches!(node, Type::Verbatim(_) | Type::Group(_));
    syn::visit::visit_type(self, node);
  }

  fn visit_type_param_bound(&mut self, node: &'ast TypeParamBound) {
    self.0 &= !matches!(node, TypeParamBound::Verbatim(_));
    syn::visit::visit_type_param_bound(self, node);
  }

  fn visit_lit(&mut self, node: &'ast Lit) {
    self.0 &= !matches!(node, Lit::Verbatim(_));
    syn::visit::visit_lit(self, node);
  }
}

#[cfg(test)]
mod tests;
