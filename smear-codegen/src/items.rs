//! What a hook returns: items, each a vitrina model or a `syn::Item`, with the schema position it
//! came from (design §3.4).

use tokora::diagnostic::Location;
use vitrina_codegen::ItemModel;

/// The items a hook returns, in the order the base prints them.
///
/// The items of a module are printed in the order of its definitions' ids, and a definition's in
/// the order its hooks return them (design §10.1).
#[derive(Clone, Debug, PartialEq, Eq)]
pub struct Items {
  items: Vec<Item>,
}

impl Items {
  /// No item.
  #[inline]
  pub const fn new() -> Self {
    Self { items: Vec::new() }
  }

  /// Appends `item`.
  #[inline]
  pub fn push(&mut self, item: Item) -> &mut Self {
    self.items.push(item);
    self
  }

  /// Appends `item`, and returns `self`.
  #[inline]
  #[must_use]
  pub fn with(mut self, item: Item) -> Self {
    self.items.push(item);
    self
  }

  /// The items, in order.
  #[inline]
  pub fn iter(&self) -> core::slice::Iter<'_, Item> {
    self.items.iter()
  }

  /// The items, in order, each to edit.
  #[inline]
  pub fn iter_mut(&mut self) -> core::slice::IterMut<'_, Item> {
    self.items.iter_mut()
  }

  /// How many items there are.
  #[inline]
  pub const fn len(&self) -> usize {
    self.items.len()
  }

  /// Whether there is no item.
  #[inline]
  pub const fn is_empty(&self) -> bool {
    self.items.is_empty()
  }

  /// Keeps only the items for which `keep` returns `true`, in their order.
  #[inline]
  pub fn retain(&mut self, keep: impl FnMut(&Item) -> bool) -> &mut Self {
    self.items.retain(keep);
    self
  }
}

impl Default for Items {
  #[inline]
  fn default() -> Self {
    Self::new()
  }
}

impl IntoIterator for Items {
  type Item = Item;
  type IntoIter = std::vec::IntoIter<Item>;

  #[inline]
  fn into_iter(self) -> Self::IntoIter {
    self.items.into_iter()
  }
}

impl<'a> IntoIterator for &'a Items {
  type Item = &'a Item;
  type IntoIter = core::slice::Iter<'a, Item>;

  #[inline]
  fn into_iter(self) -> Self::IntoIter {
    self.items.iter()
  }
}

impl<'a> IntoIterator for &'a mut Items {
  type Item = &'a mut Item;
  type IntoIter = core::slice::IterMut<'a, Item>;

  #[inline]
  fn into_iter(self) -> Self::IntoIter {
    self.items.iter_mut()
  }
}

/// One item: the schema position it came from, and what it is.
///
/// The origin is where a report about the item stands when no definition does: an item that
/// [`program`](crate::Generator::program) returned.
#[derive(Clone, Debug, PartialEq, Eq)]
pub struct Item {
  origin: Location,
  body: ItemBody,
}

impl Item {
  /// The item vitrina emits from `model`, a struct or an enum, which came from `origin`.
  #[inline]
  pub const fn model(origin: Location, model: ItemModel) -> Self {
    Self {
      origin,
      body: ItemBody::Model(model),
    }
  }

  /// The item `item`, printed as it is, which came from `origin`: a trait, an impl, an alias or a
  /// constant, what vitrina does not model. It is the build script's own code, whose depth is its
  /// author's to bound; Rust a schema's strings spell is parsed through
  /// [`fragment::parse`](crate::fragment::parse) first. It holds no group with no delimiter, which
  /// is refused.
  #[inline]
  pub const fn syn(origin: Location, item: syn::Item) -> Self {
    Self {
      origin,
      body: ItemBody::Syn(item),
    }
  }

  /// The schema position the item came from.
  #[inline]
  pub const fn origin(&self) -> Location {
    self.origin
  }

  /// What the item is.
  #[inline]
  pub const fn body(&self) -> &ItemBody {
    &self.body
  }

  /// What the item is, to edit.
  #[inline]
  pub const fn body_mut(&mut self) -> &mut ItemBody {
    &mut self.body
  }

  /// What the item is, taken out of it.
  #[inline]
  pub fn into_body(self) -> ItemBody {
    self.body
  }
}

/// What an item is: a vitrina model, or a `syn::Item` for what vitrina does not model.
#[derive(Clone, Debug, PartialEq, Eq)]
#[non_exhaustive]
#[allow(
  clippy::large_enum_variant,
  reason = "a hook's item moves a few times at schema compile time, and a downstream matches the \
            model unboxed"
)]
pub enum ItemBody {
  /// A struct or an enum with vitrina's accessors, which the base emits with `emit_item` once
  /// every hook has run. vitrina may refuse it, which is `smear::codegen::model-error`.
  Model(ItemModel),
  /// An item printed as it is.
  Syn(syn::Item),
}
