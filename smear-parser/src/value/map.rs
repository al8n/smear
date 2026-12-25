use core::{marker::PhantomData, mem::needs_drop};
use std::vec::Vec;
use tokora::{
  SimpleSpan,
  span::{AsSpan, IntoSpan},
  utils::IntoComponents,
};

/// A key-value entry in a GraphQLx map value.
#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
pub struct MapEntry<Key, Value, Span = SimpleSpan> {
  span: Span,
  key: Key,
  value: Value,
}

impl<Key, Value, Span> MapEntry<Key, Value, Span> {
  /// Creates a map entry from its complete span, key, and value.
  #[inline]
  pub const fn new(span: Span, key: Key, value: Value) -> Self
  where
    Span: crate::value::Leaf,
  {
    Self { span, key, value }
  }

  /// Returns the span covering this entry.
  #[inline]
  pub const fn span(&self) -> &Span {
    &self.span
  }

  /// Returns the entry key.
  #[inline]
  pub const fn key(&self) -> &Key {
    &self.key
  }

  /// Returns the entry value.
  #[inline]
  pub const fn value(&self) -> &Value {
    &self.value
  }
}

impl<Key, Value, Span> AsSpan<Span> for MapEntry<Key, Value, Span> {
  #[inline]
  fn as_span(&self) -> &Span {
    self.span()
  }
}

impl<Key, Value, Span> IntoSpan<Span> for MapEntry<Key, Value, Span> {
  #[inline]
  fn into_span(self) -> Span {
    self.span
  }
}

/// An entry nests through **both** halves: in GraphQLx a map's key is an input value too.
impl<Key, Value, Span> crate::value::Sealed for MapEntry<Key, Value, Span>
where
  Key: crate::value::Nestable,
  Value: crate::value::Nestable<Children = Key::Children, Alloc = Key::Alloc>,
{
}

impl<Key, Value, Span> crate::value::Nestable for MapEntry<Key, Value, Span>
where
  Key: crate::value::Nestable,
  Value: crate::value::Nestable<Children = Key::Children, Alloc = Key::Alloc>,
{
  /// An entry is a carrier, not a node: it takes the rank of the halves it wraps, which share one.
  const RANK: u8 = Key::RANK;

  const DROPS_PAYLOADS: bool = Key::DROPS_PAYLOADS || Value::DROPS_PAYLOADS || needs_drop::<Span>();

  type Alloc = Key::Alloc;
  type Children = Key::Children;

  #[inline]
  fn unlink(&mut self) -> Option<Key::Children> {
    // Both halves are `Nestable`, and one gives its children at a time: when the entry is asked again,
    // the value has nothing left. `Span` is released with the entry, which is why `MapEntry::new` makes
    // it a `Leaf` — on the same terms as `ObjectField`'s name and span slots (al8n/smear#176).
    self.value.unlink().or_else(|| self.key.unlink())
  }

  // The value has nothing left to give when the entry is to keep something, and the key may: so it is
  // the value that keeps it.

  #[inline]
  fn relink(&mut self, children: Key::Children) -> Option<Key::Children> {
    self.value.relink(children)
  }

  #[inline]
  fn relinked(&mut self) -> Option<Key::Children> {
    self.value.relinked()
  }

  #[inline]
  fn remade(self, children: Key::Children) -> Self {
    Self {
      span: self.span,
      key: self.key,
      value: self.value.remade(children),
    }
  }
}

/// `MapEntry` taken apart: every field, in the order it is written.
#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
pub struct MapEntryComponents<Key, Value, Span> {
  /// The span covering this entry.
  pub span: Span,
  /// The entry key.
  pub key: Key,
  /// The entry value.
  pub value: Value,
}

impl<Key, Value, Span> IntoComponents for MapEntry<Key, Value, Span> {
  type Components = MapEntryComponents<Key, Value, Span>;

  #[inline]
  fn into_components(self) -> Self::Components {
    MapEntryComponents {
      span: self.span,
      key: self.key,
      value: self.value,
    }
  }
}

/// A GraphQLx map value with its enclosing source span.
#[derive(Debug, PartialEq, Eq, Clone)]
pub struct Map<Key, Value, Span = SimpleSpan, Container = Vec<MapEntry<Key, Value, Span>>> {
  span: Span,
  entries: Container,
  _entry: PhantomData<MapEntry<Key, Value, Span>>,
}

impl<Key, Value, Span, Container> Map<Key, Value, Span, Container> {
  /// Creates a map value from its span and entries.
  #[inline]
  pub const fn new(span: Span, entries: Container) -> Self
  where
    Span: crate::value::Leaf,
  {
    Self::from_parts(span, entries)
  }

  /// The same with a span that comes out of another node, so that its obligation was taken there.
  #[inline]
  pub(crate) const fn from_parts(span: Span, entries: Container) -> Self {
    Self {
      span,
      entries,
      _entry: PhantomData,
    }
  }

  /// Returns the span covering the complete map.
  #[inline]
  pub const fn span(&self) -> &Span {
    &self.span
  }

  /// Returns the parsed map entries as a slice.
  #[inline]
  pub fn entries(&self) -> &[MapEntry<Key, Value, Span>]
  where
    Container: AsRef<[MapEntry<Key, Value, Span>]>,
  {
    self.entries.as_ref()
  }

  /// Consumes this map and returns its entry container.
  #[inline]
  pub fn into_entries(self) -> Container {
    self.entries
  }

  /// The entries, for the release to take out where this node lies.
  #[inline]
  pub(crate) const fn entries_mut(&mut self) -> &mut Container {
    &mut self.entries
  }
}

impl<Key, Value, Span, Container> AsSpan<Span> for Map<Key, Value, Span, Container> {
  #[inline]
  fn as_span(&self) -> &Span {
    self.span()
  }
}

impl<Key, Value, Span, Container> IntoSpan<Span> for Map<Key, Value, Span, Container> {
  #[inline]
  fn into_span(self) -> Span {
    self.span
  }
}

/// `Map` taken apart: every field, in the order it is written.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct MapComponents<Span, Container> {
  /// The span covering the complete map.
  pub span: Span,
  /// The parsed map entries.
  pub entries: Container,
}

impl<Key, Value, Span, Container> IntoComponents for Map<Key, Value, Span, Container> {
  type Components = MapComponents<Span, Container>;

  #[inline]
  fn into_components(self) -> Self::Components {
    MapComponents {
      span: self.span,
      entries: self.entries,
    }
  }
}
