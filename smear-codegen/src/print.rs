//! The one printing boundary every item crosses: a hook's, vitrina's and the base's own, each of
//! which can carry a schema's Rust syntax, through `@rust` and `@extern` strings among others.
//!
//! # The invariant
//!
//! An item's published text, whichever printer wrote it, reads back as exactly the tokens the item
//! was emitted as, as rustc hands them to a procedural macro ([`lexer`]):
//!
//! - rustc's own lexer tokenizes the text, and a token `rustc_parse`'s lexer refuses under Rust
//!   2024 refuses the text, as does a control character [`holds_controls`] finds;
//! - the text's tokens and the item's, each flattened, are compared exactly: delimiters,
//!   identifiers, lifetimes, literals by their source text, and each punctuation mark with its
//!   spacing.
//!
//! An identifier not in NFC, the name of a raw identifier and of a lifetime among them, cannot hold
//! that: rustc hands a macro its NFC spelling, so the item is refused ([`unspellable`]).
//!
//! So a derive or an attribute macro that reads the item reads what was emitted, its spacing
//! included. No derive is classified, by its name or otherwise.
//!
//! # The printers
//!
//! prettyplease prints an item only where it cannot reinterpret it: where a walk of the item's tree
//! finds no macro invocation, of any kind, no node syn keeps as tokens for syntax it does not
//! model, no group with no delimiter, and no attribute but the built-ins syn models as typed
//! syntax, [`TYPED_ATTRIBUTES`]. prettyplease reads a macro by its name, which may be another's,
//! and an opaque attribute's tokens as it likes; `catch_unwind` stays as the last net for a panic.
//!
//! prettyplease writes marks together that the item holds apart, as in `&'a`, `<'a>`, `Vec<u8>,`,
//! `x?;`, `::<` and `Vec<Vec<u8>>`. Its text is repaired, a space after each mark the item holds
//! `Alone` and the text joins to the next mark, so that `Vec<Vec<u8> >` keeps prettyplease's
//! layout. Its text that fails the invariant still, a mark the item holds `Joint` that the text
//! separates, `.0.0` that rustc reads as a float, a comma prettyplease adds or drops, or a doc
//! comment for a literal rustc would hand back otherwise among them, falls back to the item's own
//! tokens.
//!
//! [`layout`] writes those over lines, whitespace between them and nothing else, so it adds and
//! drops no token; its text is held to the invariant all the same. The last net is the tokens
//! written by proc-macro2's `Display`, on one line. A `Display` text that fails the invariant too,
//! a joint `/` before `*` that it writes as a comment's start, or `##` among them, is no source of
//! the item: the item is `smear::codegen::model-error` at its origin.
//!
//! smear-codegen's own items carry doc literals escaped as rustc hands a doc comment to a
//! procedural macro ([`lexer::doc_literal`]), so they print, and keep their formatting.
//!
//! An item is printed at the depth it stands at, inside as many modules, so that prettyplease
//! indents it, a literal's lines and a comment's untouched. Printing recurses once for each of
//! those modules, so an item deeper than [`MAX_DEPTH`], which smear's default limits never place,
//! is written from its tokens by [`layout`], which does not recurse.
//!
//! The default panic hook writes a caught panic's message to stderr before the fallback runs, and a
//! build that sets `panic = "abort"` loses the fallback with the process.

use std::panic::{self, AssertUnwindSafe};

use proc_macro2::{Delimiter, Span, TokenStream, TokenTree};
use smear_compiler::graphqlx::{DefId, Limits};
use syn::{
  Attribute, Expr, ForeignItem, Ident, ImplItem, Item, ItemMod, Lit, Macro, Pat, TraitItem, Type,
  TypeParamBound, Visibility, visit::Visit,
};
use tokora::diagnostic::Location;

use self::lexer::Flat;
use crate::plugin::By;

mod layout;
pub(crate) mod lexer;
pub(crate) mod parts;

/// The name of the modules an item is printed inside, which no item of the output has.
const WRAPPER: &str = "__smear_codegen_print";

/// One level of indentation, as prettyplease writes it.
pub(crate) const INDENT: &str = "    ";

/// The deepest an item is printed at: smear's default
/// [`max_module_depth`](smear_compiler::graphqlx::Limits::max_module_depth), 64, and one more, for
/// the items of a module that deep. Under limits a caller raised, an item deeper than this is laid
/// out from its tokens, at the cost of prettyplease's formatting and never of the stack.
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
  /// The definition whose hook returned it, `None` for an item of `program`'s and for the base's
  /// own items at the file's root.
  pub(crate) def: Option<DefId>,
  /// Which generator returned it.
  pub(crate) by: By,
}

/// What no source spells, among tokens as they were emitted.
pub(crate) enum Unspellable {
  /// A group with no delimiter, `Delimiter::None`: what a macro's `$e:expr` leaves. Parentheses in
  /// its place are right or wrong by the grammar around them, `Array<(N)>` and `#[doc = (…)]`
  /// among the wrong.
  InvisibleGroup,
  /// proc-macro2's synthetic error literal, `(/*ERROR*/)`, which rustc reads as an empty group.
  ErrorLiteral,
  /// An identifier, as spelled, that is not in Unicode normalization form C: rustc hands a macro
  /// its NFC spelling, so the item cannot be published as emitted. The name of a raw identifier
  /// and of a lifetime are identifiers, and checked as such.
  NotNfc(String),
}

/// proc-macro2's synthetic error literal's source text.
const ERROR_LITERAL: &str = "(/*ERROR*/)";

impl Unspellable {
  /// The report's message for tokens that hold this, `whose` naming the tokens: the one text every
  /// source of published identifiers and tokens refuses them with.
  pub(crate) fn describe(&self, whose: &str) -> String {
    match self {
      Self::InvisibleGroup => format!(
        "{whose} hold a group with no delimiter, which a macro's `$e:expr` leaves and no source \
         spells: build them without one"
      ),
      Self::ErrorLiteral => format!(
        "{whose} hold proc-macro2's error literal `(/*ERROR*/)`, which rustc reads as an empty \
         group and no source spells as a literal: build them without it"
      ),
      Self::NotNfc(identifier) => format!(
        "{whose} hold the identifier `{}`, which is not in Unicode normalization form C: rustc \
         hands a macro its NFC spelling, so no text publishes it as emitted: spell it in NFC",
        identifier.escape_default()
      ),
    }
  }
}

/// Whether rustc keeps the identifier `name`, without its `r#`, as it is: it normalizes an
/// identifier to NFC when it lexes it (`nfc_normalize`, `compiler/rustc_span/src/symbol.rs` of
/// rustc 1.100.1, called by `rustc_parse`'s lexer for an identifier, a raw identifier's name and a
/// lifetime's), so a macro reads an identifier not in NFC as its NFC spelling. An ASCII name is NFC
/// and never reaches the check.
fn is_normalized(name: &str) -> bool {
  if name.is_ascii() {
    return true;
  }
  #[cfg(test)]
  CHECKED.with(|checked| checked.set(checked.get() + 1));
  unicode_normalization::is_nfc(name)
}

// The names `is_normalized` put to the NFC check, on this thread.
#[cfg(test)]
std::thread_local! {
  static CHECKED: std::cell::Cell<usize> = const { std::cell::Cell::new(0) };
}

/// What `tokens` hold that no source spells, at any depth, a macro's body among them, found with
/// an explicit stack before syn parses them and drops what it skips.
pub(crate) fn unspellable(tokens: &TokenStream) -> Option<Unspellable> {
  let mut stack = vec![tokens.clone().into_iter()];
  while let Some(trees) = stack.pop() {
    for tree in trees {
      match tree {
        TokenTree::Group(group) if group.delimiter() == Delimiter::None => {
          return Some(Unspellable::InvisibleGroup);
        }
        TokenTree::Group(group) => stack.push(group.stream().into_iter()),
        TokenTree::Literal(literal) if literal.to_string() == ERROR_LITERAL => {
          return Some(Unspellable::ErrorLiteral);
        }
        TokenTree::Ident(ident) => {
          let spelling = ident.to_string();
          if !is_normalized(spelling.strip_prefix("r#").unwrap_or(&spelling)) {
            return Some(Unspellable::NotNfc(spelling));
          }
        }
        TokenTree::Punct(_) | TokenTree::Literal(_) => {}
      }
    }
  }
  None
}

/// The published text of `item`, emitted as `tokens`, standing `depth` modules below the file's
/// root: prettyplease's, repaired, when prettyplease may print it and the text holds the
/// invariant, else `tokens` laid out over lines by [`layout::write`], when that text holds it, else
/// `tokens` written by `Display`, on one line indented for `depth`, when that text does; `None` when
/// none does, as the module's docs say. The text ends in a newline.
pub(crate) fn item(item: &Item, tokens: &TokenStream, depth: usize) -> Option<String> {
  let emitted = lexer::flatten(tokens);
  if depth <= MAX_DEPTH
    && printable(item)
    && let Some(text) = pretty(item, depth)
    && let Some(text) = respaced(&text, &emitted)
  {
    return Some(text);
  }
  let text = layout::write(&emitted, depth);
  if publishes(&text, &emitted) {
    return Some(text);
  }
  let text = format!("{}{tokens}\n", INDENT.repeat(depth));
  publishes(&text, &emitted).then_some(text)
}

/// Whether `text` publishes `emitted`: it holds no character [`holds_controls`] finds, rustc's
/// lexer accepts it, and its tokens are exactly `emitted`, spacing included.
fn publishes(text: &str, emitted: &[Flat]) -> bool {
  !holds_controls(text)
    && lexer::lex(text).is_some_and(|lexed| {
      lexed.len() == emitted.len()
        && lexed
          .iter()
          .zip(emitted)
          .all(|((flat, _), want)| flat == want)
    })
}

/// prettyplease's `text`, with a space after each mark the item, `emitted`, holds `Alone` and the
/// text joins to the next mark, when the text then publishes `emitted`. `None` when it does not: a
/// mark the item holds `Joint` and the text separates is not repaired, nor is any other token.
fn respaced(text: &str, emitted: &[Flat]) -> Option<String> {
  if holds_controls(text) {
    return None;
  }
  let lexed = lexer::lex(text)?;
  if lexed.len() != emitted.len() {
    return None;
  }
  let mut cuts = Vec::new();
  for ((flat, end), want) in lexed.iter().zip(emitted) {
    match (flat, want) {
      (Flat::Punct(mark, true), Flat::Punct(wanted, false)) if mark == wanted => cuts.push(*end),
      (flat, want) if flat == want => {}
      _ => return None,
    }
  }
  if cuts.is_empty() {
    return Some(text.to_owned());
  }
  let mut respaced = String::with_capacity(text.len() + cuts.len());
  let mut from = 0;
  for cut in cuts {
    respaced.push_str(text.get(from..cut)?);
    respaced.push(' ');
    from = cut;
  }
  respaced.push_str(text.get(from..)?);
  publishes(&respaced, emitted).then_some(respaced)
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

/// Whether `text` holds a character rustc does not read as written: a carriage return, which it
/// reads away before a line feed and refuses alone, or a bidi control, U+202A to U+202E or U+2066
/// to U+2069, which it refuses written out in a literal or a comment.
pub(crate) fn holds_controls(text: &str) -> bool {
  text
    .chars()
    .any(|c| matches!(c, '\r' | '\u{202A}'..='\u{202E}' | '\u{2066}'..='\u{2069}'))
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
