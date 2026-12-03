//! A declared default value, kept as the literal it wrote.
//!
//! Validation reads a default as [`DefaultKind`](super::DefaultKind)'s two bits, present and null,
//! and never its content. Execution needs the content: draft §6.4.1 gives an argument the request
//! did not supply its definition's default, and draft §3.10's input coercion does the same for an
//! input object's field. [`DefaultValue`] is that content, built once by the schema builder from
//! the declaration it prints as canonical text, and owned by the schema beside the row it belongs
//! to.
//!
//! # Flat nodes
//!
//! A literal is a tree whose depth the document chooses, so it is kept as a table rather than as
//! nested allocations: the root inline, and every other value a node of the table, the children of
//! a list or an object one contiguous run placed after the node that holds them. A walk over the
//! children therefore always moves forward, reaches each node once, and needs no native frame per
//! level. A scalar default, which most defaults are, has no node but its root and so no table.
//!
//! # A text of its own
//!
//! Each node names its text by a byte range into the value's own text: the default's canonical
//! text — the text [`InputValueMeta::default_value`](super::InputValueMeta::default_value) names in
//! the schema's arena — followed by the value of every string in it. It is a copy rather than a
//! range of that arena because a `&DefaultValue` is handed to a resolver, and a resolver holds no
//! schema to read an arena through. The literals `null`, `true`, `false`, `[]` and `{}` are the
//! whole of their canonical text, which is static, so they keep it without an allocation.
//!
//! A string's node names its value, decoded once at build, and not its spelling. The canonical
//! text spells every string quoted, with its escapes normalised and a block string rewritten as a
//! quoted one, so a range over that spelling would make every reader unescape it on every read: a
//! small parse at execution, of a value the build has already decoded to print it. Every other
//! node names its canonical spelling.

use std::{borrow::Cow, boxed::Box};

use super::name::Range32;

/// Which of the eight kinds a constant GraphQL value is: draft §2.9's `Value[Const]`, every kind
/// of value but a variable.
#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
pub enum ConstKind {
  /// The `null` literal.
  Null,
  /// An integer literal.
  Int,
  /// A floating-point literal.
  Float,
  /// A string literal, quoted or block.
  String,
  /// `true` or `false`.
  Boolean,
  /// An enum value: a name other than `true`, `false` and `null`.
  Enum,
  /// A list literal.
  List,
  /// An input object literal.
  Object,
}

/// A declared default value: the constant literal an argument's or an input object field's
/// `= value` wrote, as a tree the schema owns.
///
/// Read it from its [`root`](Self::root). It is the literal as written and not a value coerced to
/// the declared type: `[Int] = 1` keeps the integer `1`, which draft §3.11's input coercion reads
/// as `[1]`. It reads without the [`Schema`](super::Schema) that owns it.
#[derive(Clone, PartialEq, Eq)]
pub struct DefaultValue {
  /// The root's kind. The root is kept inline as its kind and two ranges: it is no field's value,
  /// so it has no name.
  pub(crate) kind: ConstKind,
  /// The root's text, as [`DefaultNode::text`] describes it.
  pub(crate) span: Range32,
  /// The root's children, as a run of [`DefaultValue::nodes`].
  pub(crate) children: Range32,
  /// Every value but the root; see the module header for the layout. Empty for a scalar root.
  pub(crate) nodes: Box<[Node]>,
  /// The canonical text, then each string's value, decoded, in the order the canonical text spells
  /// the strings. Static where the canonical text is one of the five fixed spellings.
  pub(crate) text: Cow<'static, str>,
}

impl DefaultValue {
  /// Returns the value the `=` clause wrote: the root of the tree.
  #[inline]
  pub fn root(&self) -> DefaultNode<'_> {
    DefaultNode {
      value: self,
      node: Node {
        kind: self.kind,
        name: Range32::EMPTY,
        span: self.span,
        children: self.children,
      },
    }
  }

  /// The text a node's range names, or `""` for a range that does not name a whole string of it,
  /// which only a node of another value can hold.
  #[inline]
  fn read(&self, range: Range32) -> &str {
    self
      .text
      .get(range.start() as usize..range.end() as usize)
      .unwrap_or("")
  }
}

impl core::fmt::Debug for DefaultValue {
  /// The literal's shape — its root's kind, its node count and its text's length — and not its
  /// contents, which are as wide and as long as the document chose.
  ///
  /// A derived `Debug` printed every node and the whole text, and `SchemaBuilder`'s own `Debug`
  /// reaches each default's literal, so formatting a builder printed every default it held in full.
  fn fmt(&self, f: &mut core::fmt::Formatter<'_>) -> core::fmt::Result {
    f.debug_struct("DefaultValue")
      .field("kind", &self.kind)
      .field("nodes", &(self.nodes.len() + 1))
      .field("bytes", &self.text.len())
      .finish()
  }
}

/// One value of a [`DefaultValue`]: its root, or an item or a field's value inside it at any
/// depth.
#[derive(Clone, Copy)]
pub struct DefaultNode<'a> {
  value: &'a DefaultValue,
  node: Node,
}

impl<'a> DefaultNode<'a> {
  /// Returns which of the eight constant kinds the value is.
  #[inline]
  pub const fn kind(&self) -> ConstKind {
    self.node.kind
  }

  /// Returns the value's text.
  ///
  /// - A `String`'s value, as draft §2.9.4 decodes its spelling: every escape resolved, and a block
  ///   string read as its `BlockStringValue`.
  /// - An `Int`, a `Float` or an `Enum` as the default spelled it: `1.0` stays `1.0`.
  /// - `true` or `false`, and `null`.
  /// - A `List`'s or an `Object`'s canonical text, in graphql-js 16's `print` form, such as
  ///   `[1, 2]` or `{a: "x"}`, whatever spacing the default used and with each string in it quoted
  ///   and escaped.
  #[inline]
  pub fn text(&self) -> &'a str {
    self.value.read(self.node.span)
  }

  /// Returns the name of the object field this value is the value of, and `None` for the root and
  /// for a list's item.
  #[inline]
  pub fn name(&self) -> Option<&'a str> {
    // A field's name is a GraphQL `Name`, which is never empty, so an empty range is no name.
    (!self.node.name.is_empty()).then(|| self.value.read(self.node.name))
  }

  /// Returns a list's items or an object's fields, in the order the default wrote them, and none
  /// for every other kind. An object's field is its value, with the field's [`name`](Self::name).
  #[inline]
  pub fn children(&self) -> DefaultChildren<'a> {
    DefaultChildren {
      value: self.value,
      rest: self.node.children.slice(&self.value.nodes).iter(),
    }
  }
}

impl core::fmt::Debug for DefaultNode<'_> {
  /// The value's kind, name and text, and not the [`DefaultValue`] it is read from, which every
  /// node of it would otherwise print again.
  fn fmt(&self, f: &mut core::fmt::Formatter<'_>) -> core::fmt::Result {
    f.debug_struct("DefaultNode")
      .field("kind", &self.kind())
      .field("name", &self.name())
      .field("text", &self.text())
      .finish()
  }
}

/// A list's items or an object's fields in a [`DefaultValue`], in the order the default wrote
/// them: what [`DefaultNode::children`] returns.
#[derive(Clone)]
pub struct DefaultChildren<'a> {
  value: &'a DefaultValue,
  rest: core::slice::Iter<'a, Node>,
}

impl<'a> Iterator for DefaultChildren<'a> {
  type Item = DefaultNode<'a>;

  #[inline]
  fn next(&mut self) -> Option<Self::Item> {
    let node = *self.rest.next()?;
    Some(DefaultNode {
      value: self.value,
      node,
    })
  }

  #[inline]
  fn size_hint(&self) -> (usize, Option<usize>) {
    self.rest.size_hint()
  }
}

impl DoubleEndedIterator for DefaultChildren<'_> {
  #[inline]
  fn next_back(&mut self) -> Option<Self::Item> {
    let node = *self.rest.next_back()?;
    Some(DefaultNode {
      value: self.value,
      node,
    })
  }
}

impl ExactSizeIterator for DefaultChildren<'_> {}

impl core::iter::FusedIterator for DefaultChildren<'_> {}

impl core::fmt::Debug for DefaultChildren<'_> {
  /// How many children are left, and not the children: each is a [`DefaultNode`] to format on its
  /// own.
  fn fmt(&self, f: &mut core::fmt::Formatter<'_>) -> core::fmt::Result {
    f.debug_struct("DefaultChildren")
      .field("remaining", &self.rest.len())
      .finish()
  }
}

/// One value of a [`DefaultValue`] below its root, as its table stores it. [`DefaultNode`] is how
/// it is read.
///
/// Crate-visible so that the builder, the one place a [`DefaultValue`] is made, can write it.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub(crate) struct Node {
  /// What the value is.
  pub(crate) kind: ConstKind,
  /// The range of the field's name in the canonical text, for an object field's value, and empty
  /// for every other value.
  pub(crate) name: Range32,
  /// The range of the value's text, as [`DefaultNode::text`] describes it: a string's value, in
  /// the tail after the canonical text, and every other kind's canonical spelling.
  pub(crate) span: Range32,
  /// A list's or an object's children, as a run of the table after this node; empty for every
  /// other kind.
  pub(crate) children: Range32,
}
