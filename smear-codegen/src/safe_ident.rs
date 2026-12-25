//! `SafeIdent`: each Rust identifier smear-codegen makes of a schema's name, spelled for Rust 2024,
//! the output's edition.
//!
//! A name is spelled as it is, but where Rust 2024 does not take it as written:
//!
//! - a strict or reserved keyword a raw identifier may spell, `type` or `gen`, is written raw:
//!   `r#type`;
//! - `self`, `Self`, `super`, `crate` and `_`, which no raw identifier spells, take a `_` after
//!   them: `self_`, `Self_`, `super_`, `crate_` and `__`.
//!
//! The rule is fixed, so the same name is always the same spelling. Two names one scope holds that
//! reach one spelling, a renamed `self` and a sibling `self_` among them, are a collision, which
//! the tree refuses.

use heck::{ToShoutySnakeCase, ToSnakeCase, ToUpperCamelCase};
use proc_macro2::{Ident, TokenStream};
use quote::ToTokens;

use crate::keyword;

/// The names no raw identifier spells, which take a `_` after them.
const UNRAW: [&str; 5] = ["self", "Self", "super", "crate", "_"];

/// A Rust identifier made of a schema's name: the name as the schema writes it, and its spelling.
/// Two are equal when their spellings are.
#[derive(Clone, Debug)]
pub(crate) struct SafeIdent {
  /// The name as the schema writes it.
  original: String,
  /// Its spelling in Rust 2024.
  ident: Ident,
}

impl SafeIdent {
  /// `name` as it is written, but for the module's rules: what a type is named.
  pub(crate) fn as_written(name: &str) -> Option<Self> {
    Self::spell(name, name)
  }

  /// `name` in snake_case, but for the module's rules: what a module, field or input field is
  /// named. Where snake_case leaves no identifier, as it leaves nothing of `_`, the name as it is
  /// written.
  pub(crate) fn snake_case(name: &str) -> Option<Self> {
    Self::spell(name, &name.to_snake_case()).or_else(|| Self::spell(name, name))
  }

  /// `name` in UpperCamelCase, but for the module's rules: what an enum value or a `@oneOf`
  /// field's variant is named. Where UpperCamelCase leaves no identifier, as it leaves nothing of
  /// `_`, the name as it is written.
  pub(crate) fn upper_camel_case(name: &str) -> Option<Self> {
    Self::spell(name, &name.to_upper_camel_case()).or_else(|| Self::spell(name, name))
  }

  /// `name` in SCREAMING_SNAKE_CASE, but for the module's rules: what a constant's item is named.
  /// Where that leaves no identifier, the name as it is written.
  pub(crate) fn shouty_snake_case(name: &str) -> Option<Self> {
    Self::spell(name, &name.to_shouty_snake_case()).or_else(|| Self::spell(name, name))
  }

  /// `original`, spelled explicitly as `ident` (from an `@rust(name:)` escape).
  pub(crate) fn from_override(original: &str, ident: Ident) -> Self {
    Self {
      original: original.to_owned(),
      ident,
    }
  }

  /// `original`, spelled from `text` by the module's rules; `None` when `text` is no identifier,
  /// raw or not.
  fn spell(original: &str, text: &str) -> Option<Self> {
    let parse = |text: &str| syn::parse_str::<Ident>(text).ok();
    let raw = || parse(&format!("r#{text}"));
    let ident = if UNRAW.contains(&text) {
      parse(&format!("{text}_"))
    } else if keyword::unread(text) {
      raw()
    } else {
      parse(text).or_else(raw)
    }?;
    Some(Self {
      original: original.to_owned(),
      ident,
    })
  }

  /// The spelling.
  #[inline]
  pub(crate) fn ident(&self) -> &Ident {
    &self.ident
  }

  /// The spelling, owned.
  #[inline]
  pub(crate) fn into_ident(self) -> Ident {
    self.ident
  }

  /// The name as the schema writes it.
  #[inline]
  pub(crate) fn original(&self) -> &str {
    &self.original
  }
}

impl PartialEq for SafeIdent {
  fn eq(&self, other: &Self) -> bool {
    self.ident == other.ident
  }
}

impl Eq for SafeIdent {}

impl ToTokens for SafeIdent {
  fn to_tokens(&self, tokens: &mut TokenStream) {
    self.ident.to_tokens(tokens);
  }
}

#[cfg(test)]
mod tests;
