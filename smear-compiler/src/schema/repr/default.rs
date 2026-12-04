//! A declared default value, read where the schema keeps it.
//!
//! Validation reads a default as [`DefaultKind`](super::DefaultKind)'s two bits, present and null,
//! and never its content. Execution needs the content: draft §6.4.1 gives an argument the request
//! did not supply its definition's default, and draft §3.10's input coercion does the same for an
//! input object's field. [`DefaultValue`] is a view of that content, which the schema keeps for
//! every declared default in two tables beside the row it belongs to.
//!
//! # Flat nodes
//!
//! A literal is a tree whose depth the document chooses, so it is kept as nodes in one table
//! rather than as nested allocations: each default is one contiguous run, its root first, and the
//! children of a list or an object are one run placed after the node that holds them. A walk over
//! the children therefore always moves forward, reaches each node once, and needs no native frame
//! per level.
//!
//! # No text of its own
//!
//! Every node but a string's names its text by a byte range into the schema's text arena: the
//! default's canonical text, the text
//! [`InputValueMeta::default_value`](super::InputValueMeta::default_value) names, which the build
//! writes once and the node ranges into. An object field's name is a range of the same text.
//!
//! A string's node names its value, decoded once at build into a table of string values, and not
//! its spelling. The canonical text spells every string quoted, with its escapes normalised and a
//! block string rewritten as a quoted one, so a range over that spelling would make every reader
//! unescape it on every read: a small parse at execution, of a value the build has already decoded
//! to print it.

use super::{Schema, name::Range32};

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
/// `= value` wrote, read where the [`Schema`] keeps it.
///
/// Read it from its [`root`](Self::root). It is the literal as written and not a value coerced to
/// the declared type: `[Int] = 1` keeps the integer `1`, which draft §3.11's input coercion reads
/// as `[1]`. It borrows the schema, so a driver that keeps what it reads past that borrow copies
/// it, as it copies a variable's value out of a request.
///
/// Two defaults are equal when their roots are of the same kind and have the same text: for a
/// list or an object that text is its whole canonical text, for a string its decoded value, and
/// for every other kind its spelling. Equal texts mean equal trees because every leaf spells its
/// own kind's lexeme: the parsers check each one, and the build refuses a field name that is not a
/// name.
#[derive(Clone, Copy)]
pub struct DefaultValue<'a> {
  pub(crate) schema: &'a Schema,
  pub(crate) root: &'a Node,
}

impl<'a> DefaultValue<'a> {
  /// Returns the value the `=` clause wrote: the root of the tree.
  #[inline]
  pub const fn root(&self) -> DefaultNode<'a> {
    DefaultNode {
      schema: self.schema,
      node: self.root,
    }
  }
}

impl PartialEq for DefaultValue<'_> {
  fn eq(&self, other: &Self) -> bool {
    self.root.kind == other.root.kind && self.root().text() == other.root().text()
  }
}

impl Eq for DefaultValue<'_> {}

impl core::fmt::Debug for DefaultValue<'_> {
  /// The literal's shape — its root's kind, how many values the root holds directly and its text's
  /// length — and not its contents, which are as wide and as long as the document chose.
  fn fmt(&self, f: &mut core::fmt::Formatter<'_>) -> core::fmt::Result {
    let root = self.root();
    f.debug_struct("DefaultValue")
      .field("kind", &root.kind())
      .field("children", &root.children().len())
      .field("bytes", &root.text().len())
      .finish()
  }
}

/// One value of a [`DefaultValue`]: its root, or an item or a field's value inside it at any
/// depth.
#[derive(Clone, Copy)]
pub struct DefaultNode<'a> {
  schema: &'a Schema,
  node: &'a Node,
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
  /// - An `Int`'s, a `Float`'s or an `Enum`'s spelling, as written.
  /// - `true`, `false` or `null`.
  /// - A list's or an object's canonical text, whole.
  #[inline]
  pub fn text(&self) -> &'a str {
    let range = self.node.span;
    let text = match self.node.kind {
      ConstKind::String => &*self.schema.default_strings,
      _ => &*self.schema.text,
    };
    text
      .get(range.start() as usize..range.end() as usize)
      .unwrap_or("")
  }

  /// Returns the field's name when the value is an object field's, and `None` for the root and for
  /// a list's item.
  #[inline]
  pub fn name(&self) -> Option<&'a str> {
    let range = self.node.name;
    (!range.is_empty()).then(|| {
      self
        .schema
        .text
        .get(range.start() as usize..range.end() as usize)
        .unwrap_or("")
    })
  }

  /// Returns a list's items or an object's fields' values, in the order the literal wrote them, and
  /// nothing for a scalar.
  #[inline]
  pub fn children(&self) -> DefaultChildren<'a> {
    DefaultChildren {
      schema: self.schema,
      rest: self.node.children.slice(&self.schema.default_nodes).iter(),
    }
  }
}

impl core::fmt::Debug for DefaultNode<'_> {
  fn fmt(&self, f: &mut core::fmt::Formatter<'_>) -> core::fmt::Result {
    f.debug_struct("DefaultNode")
      .field("kind", &self.kind())
      .field("name", &self.name())
      .field("text", &self.text())
      .finish()
  }
}

/// The children of a [`DefaultNode`]: a list's items, or an object's fields' values, each with its
/// field's [`name`](DefaultNode::name).
#[derive(Clone)]
pub struct DefaultChildren<'a> {
  schema: &'a Schema,
  rest: core::slice::Iter<'a, Node>,
}

impl<'a> Iterator for DefaultChildren<'a> {
  type Item = DefaultNode<'a>;

  #[inline]
  fn next(&mut self) -> Option<Self::Item> {
    let node = self.rest.next()?;
    Some(DefaultNode {
      schema: self.schema,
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
    let node = self.rest.next_back()?;
    Some(DefaultNode {
      schema: self.schema,
      node,
    })
  }
}

impl ExactSizeIterator for DefaultChildren<'_> {}

impl core::iter::FusedIterator for DefaultChildren<'_> {}

impl core::fmt::Debug for DefaultChildren<'_> {
  fn fmt(&self, f: &mut core::fmt::Formatter<'_>) -> core::fmt::Result {
    f.debug_struct("DefaultChildren")
      .field("remaining", &self.rest.len())
      .finish()
  }
}

/// One value of a declared default, as the schema's default table holds it: its kind and three
/// absolute ranges.
///
/// A string's `span` ranges into the schema's string values, and every other kind's into its text
/// arena; `name`, an object field's name, ranges into the text arena and is empty for every other
/// value; and `children` ranges into the default table.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub(crate) struct Node {
  pub(crate) kind: ConstKind,
  pub(crate) name: Range32,
  pub(crate) span: Range32,
  pub(crate) children: Range32,
}
