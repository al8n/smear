//! The parts of an item, by its tokens.
//!
//! An item's published text lexes to exactly the tokens it was emitted as, one for one, so a part
//! that begins at the item's n-th token begins where the n-th token of its text does. A part is
//! found here in tokens, counted as [`lexer::flatten`] counts them, and no text is read.

use proc_macro2::{Delimiter, TokenStream, TokenTree};
use syn::{
  Attribute, Field, Fields, ImplItem, Item, Token, TraitItem, Type, Variant,
  buffer::Cursor,
  ext::IdentExt,
  parse::{ParseStream, Parser},
};

use super::lexer;

/// What a part of an item is.
#[derive(Clone, Copy, Debug, PartialEq, Eq, PartialOrd, Ord)]
pub(crate) enum PartKind {
  /// The item itself.
  Item,
  /// A named field of a struct.
  Field,
  /// A variant of an enum.
  Variant,
  /// A function of an `impl` or a trait.
  Method,
}

/// A part of an item: its name, and the flat tokens it is, `first..last`.
#[derive(Clone, Debug, PartialEq, Eq)]
pub(crate) struct Part {
  /// What it is.
  pub(crate) kind: PartKind,
  /// Without `r#`. An impl's own name is its self type's last segment.
  pub(crate) name: String,
  /// Its first flat token.
  pub(crate) first: usize,
  /// The flat token after its last.
  pub(crate) last: usize,
}

/// What the braced body of an item holds.
#[derive(Clone, Copy)]
enum Body {
  Fields,
  Variants,
  Impl,
  Trait,
}

/// The parts of `tokens`, one item's: the item itself, then each field of a struct, each variant of
/// an enum, and each function of an `impl` or a trait, in order. Its attributes and docs are the
/// part's.
///
/// Linear: each token is counted a fixed number of times.
pub(crate) fn parts(tokens: &TokenStream) -> Vec<Part> {
  let whole = count(tokens);
  let item = syn::parse2::<Item>(tokens.clone()).ok();
  let mut out = vec![Part {
    kind: PartKind::Item,
    name: item.as_ref().map(item_name).unwrap_or_default(),
    first: 0,
    last: whole,
  }];
  // A tuple struct's fields and an inline `mod`'s items are no parts.
  let body = match &item {
    Some(Item::Struct(item)) if matches!(item.fields, Fields::Named(_)) => Body::Fields,
    Some(Item::Enum(_)) => Body::Variants,
    Some(Item::Impl(_)) => Body::Impl,
    Some(Item::Trait(_)) => Body::Trait,
    _ => return out,
  };

  // The body is the last braced group at the item's top level.
  let trees: Vec<TokenTree> = tokens.clone().into_iter().collect();
  let found = trees
    .iter()
    .enumerate()
    .rev()
    .find_map(|(index, tree)| match tree {
      TokenTree::Group(group) if group.delimiter() == Delimiter::Brace => {
        Some((index, group.stream()))
      }
      _ => None,
    });
  let Some((index, inner)) = found else {
    return out;
  };
  let head: TokenStream = trees.into_iter().take(index).collect();
  // One more for the opener.
  let at = count(&head) + 1;
  // The item parsed, so each member does; the parts found before one that did not are kept.
  let _ = (|input: ParseStream<'_>| members(input, body, at, &mut out)).parse2(inner);
  out
}

/// The tokens from `begin` to `end`, as they were emitted.
pub(crate) fn between(begin: Cursor<'_>, end: Cursor<'_>) -> TokenStream {
  let mut own = TokenStream::new();
  let mut at = begin;
  while at != end {
    let Some((tree, next)) = at.token_tree() else {
      break;
    };
    own.extend([tree]);
    at = next;
  }
  own
}

/// Appends to `out` the parts among the members of `body`, which `input` holds and whose first
/// token is the item's `at`-th.
fn members(
  input: ParseStream<'_>,
  body: Body,
  mut at: usize,
  out: &mut Vec<Part>,
) -> syn::Result<()> {
  let begin = input.cursor();
  input.call(Attribute::parse_inner)?;
  at += count(&between(begin, input.cursor()));
  while !input.is_empty() {
    let begin = input.cursor();
    let part = match body {
      Body::Fields => Field::parse_named(input)?
        .ident
        .map(|ident| (PartKind::Field, ident)),
      Body::Variants => Some((PartKind::Variant, input.parse::<Variant>()?.ident)),
      Body::Impl => match input.parse::<ImplItem>()? {
        ImplItem::Fn(function) => Some((PartKind::Method, function.sig.ident)),
        _ => None,
      },
      Body::Trait => match input.parse::<TraitItem>()? {
        TraitItem::Fn(function) => Some((PartKind::Method, function.sig.ident)),
        _ => None,
      },
    };
    let length = count(&between(begin, input.cursor()));
    if let Some((kind, ident)) = part {
      out.push(Part {
        kind,
        name: ident.unraw().to_string(),
        first: at,
        last: at + length,
      });
    }
    at += length;
    // A field or a variant ends before its comma, which the last one may not have.
    if matches!(body, Body::Fields | Body::Variants)
      && input.parse::<Option<Token![,]>>()?.is_some()
    {
      at += 1;
    }
  }
  Ok(())
}

/// How many flat tokens `tokens` are.
fn count(tokens: &TokenStream) -> usize {
  let count = lexer::flatten(tokens).len();
  #[cfg(test)]
  for _ in 0..count {
    crate::steps::tick();
  }
  count
}

/// `item`'s name without `r#`: an impl's is its self type's last segment, and empty for a self type
/// that is no path, as is the name of an item that has none.
fn item_name(item: &Item) -> String {
  let ident = match item {
    Item::Const(item) => &item.ident,
    Item::Enum(item) => &item.ident,
    Item::ExternCrate(item) => &item.ident,
    Item::Fn(item) => &item.sig.ident,
    Item::Mod(item) => &item.ident,
    Item::Static(item) => &item.ident,
    Item::Struct(item) => &item.ident,
    Item::Trait(item) => &item.ident,
    Item::TraitAlias(item) => &item.ident,
    Item::Type(item) => &item.ident,
    Item::Union(item) => &item.ident,
    Item::Macro(item) => match &item.ident {
      Some(ident) => ident,
      None => return String::new(),
    },
    Item::Impl(item) => match item.self_ty.as_ref() {
      Type::Path(path) => match path.path.segments.last() {
        Some(segment) => &segment.ident,
        None => return String::new(),
      },
      _ => return String::new(),
    },
    _ => return String::new(),
  };
  ident.unraw().to_string()
}
