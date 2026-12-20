//! The values as written: what lowering reads of each written value for coercion, which writes the
//! model's values.
//!
//! Each default and each argument an application writes is a tree: one fixed-size node for each
//! literal it writes, the value itself first and then what it holds, in pre-order, a list's and a
//! set's elements in order, a map's entries each key and then its value, an object's fields'
//! values in written order. An object's node keeps where its fields' names are: one row of the
//! table's fields for each field it writes, in written order, each the name's symbol, found among
//! the names interned and never interned, and where the name is written. The trees, the table of
//! every source's text the literals are read from, which default each tree is and which argument,
//! are the analysis's own: lowering builds them, coercion reads them, and they are dropped when
//! coercion ends. What coercion reads of a node is kept outside the node, in coercion's own tables,
//! which the node's one slot indexes.
//!
//! A value a supplied package writes whose literals are more than `Limits::max_values` had left
//! when lowering came to it is read no further: its tree is one node, a refused one, where the
//! whole value is written. The budget travels with the trees: lowering spends it on the literals it
//! reads, and coercion goes on spending it on the values it makes that no literal writes.

use std::{
  collections::{BTreeMap, BTreeSet},
  vec::Vec,
};

use tokora::{SimpleSpan, diagnostic::Location};

use super::{
  id::{ApplicationId, DefId, MemberId, ModuleId, Sym, dense},
  model::{BinaryOp, PathRoot, Run, Segments, UnaryOp},
  resolve::{Failed, Resolved, Root},
  types::Counter,
};

/// The radix an integer literal is written in.
#[derive(Clone, Copy)]
pub(crate) enum Radix {
  Decimal,
  Hex,
  Octal,
  Binary,
}

/// What a node is, as written.
#[derive(Clone, Copy)]
pub(crate) enum RawKind {
  Null,
  Boolean(bool),
  Char(char),
  Int(IntSpelling),
  /// A float literal, hexadecimal when `hex`, with its optional suffix.
  Float(FloatSpelling),
  String,
  /// A `b"…"` prefixed byte string literal, inside a `const { … }` block.
  Bytes,
  /// An `i"…"` prefixed id string literal, inside a `const { … }` block.
  Id,
  /// A path: its row of the table's paths.
  Path(u32),
  List,
  Set,
  Map,
  /// An object: its first row of the table's fields, the row of its first field, each later field
  /// the next row.
  Object(u32),
  /// A prefix operator application: its row of the table's unaries. Its one operand is the node
  /// directly after it.
  Unary(u32),
  /// A binary operator application: its row of the table's binaries. Its left operand is the node
  /// directly after it, and its right operand starts at the left operand's `after`.
  Binary(u32),
  /// A typed value `T(v)`: its root type node in `raw_types`. Its one child value is the node
  /// directly after it.
  Typed(u32),
  /// A typed object `T { … }`: its row in `typed_objects`. Its children are the field values in
  /// written order.
  TypedObject(u32),
  /// A value lowering did not read: one with its literals past `Limits::max_values`, as the one
  /// node of its tree, where the whole value is written; a suffixed integer whose width the
  /// package may not have, reported as `undefined-type`; or an unknown value form. Coercion makes
  /// it one unresolved row, and says nothing, lowering having said why.
  Refused,
}

impl RawKind {
  /// Whether this node is a number literal with a type suffix.
  pub(crate) const fn is_suffixed(self) -> bool {
    match self {
      Self::Int(IntSpelling { suffix_len, .. }) => suffix_len > 0,
      Self::Float(FloatSpelling { suffix, .. }) => suffix.is_some(),
      _ => false,
    }
  }
}

/// How an integer literal is spelled: [`RawKind::Int`]'s payload. Two bytes, so [`RawKind`] stays
/// within [`RawNode`]'s 32-byte budget.
#[derive(Clone, Copy)]
pub(crate) struct IntSpelling {
  /// The radix it is written in.
  pub(crate) radix: Radix,
  /// How many bytes of its span belong to its suffix, including the one `_` directly before the
  /// letter if present; 0 for an unsuffixed integer.
  pub(crate) suffix_len: u8,
}

/// The float suffix on a float literal.
#[derive(Clone, Copy, PartialEq, Eq)]
pub(crate) enum FloatSuffixKind {
  F32,
  F64,
}

/// How a float literal is spelled: [`RawKind::Float`]'s payload. Three bytes, so [`RawKind`] stays
/// within [`RawNode`]'s 32-byte budget.
#[derive(Clone, Copy)]
pub(crate) struct FloatSpelling {
  /// Whether it is hexadecimal.
  pub(crate) hex: bool,
  /// How many bytes of its span belong to its suffix, including the one `_` directly before `f` if
  /// present; 0 for an unsuffixed float.
  pub(crate) suffix_len: u8,
  /// The suffix, when one is written.
  pub(crate) suffix: Option<FloatSuffixKind>,
}

/// One literal a value writes: 32 bytes at most.
#[derive(Clone, Copy)]
pub(crate) struct RawNode {
  pub(crate) kind: RawKind,
  /// Where it is written, as the parser spans it, in its tree's source.
  pub(crate) span: SimpleSpan,
  /// One past the last node of its subtree: its children are the node after it, the node at that
  /// one's `after`, and so on up to its own.
  pub(crate) after: u32,
  /// Its row of what coercion has read of it: [`UNREAD`] until something is.
  pub(crate) kept: u32,
}

/// A node's `kept` slot before coercion has read anything of it.
pub(crate) const UNREAD: u32 = u32::MAX;

const _: () = assert!(core::mem::size_of::<RawNode>() <= 32);

/// A path a value writes, as written.
#[derive(Clone, Copy)]
pub(crate) struct RawPath {
  /// Its root as the model records it: `None` for a root of a kind lowering does not know, which
  /// lowering reports.
  pub(crate) written: Option<PathRoot>,
  /// Its root as the resolver reads it.
  pub(crate) root: Root,
  /// Its segments, each a symbol and where it is written: where its run of the table's segments
  /// starts, and how long it is.
  pub(crate) segments: Run,
  /// The generic parameter in scope that its first segment names, when it has no root: a
  /// parameter shadows every module name, and only a first segment can be one.
  pub(crate) param: Option<u32>,
  /// Its segments in the model's path pool, once coercion has kept them.
  pub(crate) kept: Option<Segments>,
  /// What its segments but the last name, once coercion has asked.
  pub(crate) prefix: Option<Resolved>,
  /// What the whole path names as a type, once coercion has asked: a `TypeRef` value's.
  pub(crate) named: Option<Resolved>,
  /// Where and why the first of those two readings to fail failed: the other reports a failure
  /// at that place for that reason no second time.
  pub(crate) failed: Option<Failed>,
}

/// One field an object writes: its name, and where the name is written. The object's i-th child
/// is the value of its i-th field.
#[derive(Clone, Copy)]
pub(crate) struct RawField {
  /// The name, when a member's name is spelled so: a name never interned is no member's.
  pub(crate) name: Option<Sym>,
  /// Where the name is written, in its tree's source.
  pub(crate) at: SimpleSpan,
}

/// A prefix operator application: its operator and where the operator token is written.
#[derive(Clone, Copy)]
pub(crate) struct RawUnary {
  pub(crate) op: UnaryOp,
  pub(crate) operator: SimpleSpan,
}

/// A binary operator application: its operator and where the operator token is written.
#[derive(Clone, Copy)]
pub(crate) struct RawBinary {
  pub(crate) op: BinaryOp,
  pub(crate) operator: SimpleSpan,
}

/// What a raw type node written inside a typed form (`T { … }` or `T(…)`) is.
#[derive(Clone, Copy)]
pub(crate) enum RawTypeKind {
  /// A path with optional type arguments (its children in `raw_types`): its row in `paths`.
  Path(u32),
  /// A list `[T]`: its one child is the node directly after it in `raw_types`.
  List,
}

/// One written type occurrence inside a typed form, kept flat in pre-order until coercion decides
/// whether to materialize it into the model's `type_exprs` table.
#[derive(Clone, Copy)]
pub(crate) struct RawType {
  pub(crate) kind: RawTypeKind,
  pub(crate) non_null: bool,
  /// Span of the entire type occurrence.
  pub(crate) span: SimpleSpan,
  /// Span of the path itself for [`RawTypeKind::Path`]; unused for [`RawTypeKind::List`].
  pub(crate) path_span: SimpleSpan,
  /// One past the last node of this type's subtree in `raw_types`.
  pub(crate) after: u32,
}

/// A typed object's head type and its first field row: [`RawKind::TypedObject`]'s payload.
#[derive(Clone, Copy)]
pub(crate) struct RawTypedObject {
  /// Its root type node in `raw_types`.
  pub(crate) ty: u32,
  /// Its first row in `fields`, each later field the next row.
  pub(crate) fields: u32,
}

/// Metadata kept for a node written inside a `const { … }` block.
#[derive(Clone, Copy)]
pub(crate) struct BlockNodeMeta {
  /// Whether this node is directly the top-level value of a `const { … }` block.
  pub(crate) is_block: bool,
  /// Whether a prefix `-` inside a block was folded into this number literal (DC12).
  pub(crate) negated: bool,
  /// The span of the underlying literal token when `node.span` was widened by enclosing
  /// parentheses, a block, or a folded `-`.
  pub(crate) literal_span: Option<SimpleSpan>,
}

/// One written value: its first node, the source and module it is written in, and the owning
/// definition whose type parameters are in scope (if any).
#[derive(Clone, Copy)]
pub(crate) struct RawTree {
  pub(crate) root: u32,
  pub(crate) source: u32,
  pub(crate) module: ModuleId,
  pub(crate) owner: Option<DefId>,
}

/// One argument an application writes that its directive declares.
#[derive(Clone, Copy)]
pub(crate) struct RawArgument {
  pub(crate) application: ApplicationId,
  /// The directive's argument it sets.
  pub(crate) argument: MemberId,
  /// Where its name is written.
  pub(crate) name: Location,
  /// Its value.
  pub(crate) tree: u32,
}

/// Every written value, as lowering reads it.
pub(crate) struct RawValues<'p> {
  /// Every node, each tree's in pre-order.
  pub(crate) nodes: Vec<RawNode>,
  /// Every path a node is.
  pub(crate) paths: Vec<RawPath>,
  /// Every path's segments, each a symbol and where it is written, each path's one run.
  pub(crate) segments: Vec<(Sym, SimpleSpan)>,
  /// Every field an object writes, each object's one run, in written order.
  pub(crate) fields: Vec<RawField>,
  /// Every prefix operator application, indexed by [`RawKind::Unary`].
  pub(crate) unaries: Vec<RawUnary>,
  /// Every binary operator application, indexed by [`RawKind::Binary`].
  pub(crate) binaries: Vec<RawBinary>,
  /// Every written type node inside a typed form (`T { … }` or `T(…)`), flat in pre-order.
  pub(crate) raw_types: Vec<RawType>,
  /// Every typed object's head type and first field row, indexed by [`RawKind::TypedObject`].
  pub(crate) typed_objects: Vec<RawTypedObject>,
  /// Block metadata for nodes inside a `const { … }` block, sorted by node index. Empty (zero
  /// allocations) for programs that write no block.
  pub(crate) block_meta: Vec<(u32, BlockNodeMeta)>,
  /// Every written value.
  pub(crate) trees: Vec<RawTree>,
  /// Each member's default, by the member: what the walk of the members looks a default up by.
  pub(crate) defaults: BTreeMap<MemberId, u32>,
  /// Each definition's own default (scalar, enum, interface), by the definition.
  pub(crate) def_defaults: BTreeMap<DefId, u32>,
  /// Whether any output field (`MemberKind::Field`) wrote a default.
  pub(crate) has_field_defaults: bool,
  /// Whether any typed form (`T { … }` or `T(…)`) was lowered.
  pub(crate) has_typed_forms: bool,
  /// Whether any default (member or definition) was lowered inside a generic definition.
  pub(crate) has_generic_defaults: bool,
  /// Sources for which `unknown-item` has already been reported during collection or lowering.
  pub(crate) reported_unknown: BTreeSet<u32>,
  /// Each constant's value tree, in `DefId` order.
  pub(crate) constants: Vec<(DefId, u32)>,
  /// Every argument the applications write, in the order lowering appends them: application by
  /// application in id order, and each one's in the order of its directive's arguments, an
  /// argument written twice twice, in written order.
  pub(crate) arguments: Vec<RawArgument>,
  /// Each source's text, by `SourceId`: a package source's is empty.
  pub(crate) texts: Vec<&'p [u8]>,
  /// `Limits::max_values`, and what is spent of it: lowering spends a literal for each node it
  /// reads, and coercion a value for each list a lone value stands for and for each value of a
  /// copy.
  pub(crate) budget: Counter,
}

impl<'p> RawValues<'p> {
  /// No value yet, within `max_values`, each written in one of the sources whose texts `texts`
  /// holds.
  pub(crate) fn new(texts: Vec<&'p [u8]>, max_values: u32) -> Self {
    Self {
      nodes: Vec::new(),
      paths: Vec::new(),
      segments: Vec::new(),
      fields: Vec::new(),
      unaries: Vec::new(),
      binaries: Vec::new(),
      raw_types: Vec::new(),
      typed_objects: Vec::new(),
      block_meta: Vec::new(),
      trees: Vec::new(),
      defaults: BTreeMap::new(),
      def_defaults: BTreeMap::new(),
      has_field_defaults: false,
      has_typed_forms: false,
      has_generic_defaults: false,
      reported_unknown: BTreeSet::new(),
      constants: Vec::new(),
      arguments: Vec::new(),
      texts,
      budget: Counter::new(max_values),
    }
  }

  /// Appends the path written from `written`, which the resolver reads as `root`, through
  /// `segments`, whose first names the generic parameter `param` in scope: its row of the paths.
  pub(crate) fn push_path(
    &mut self,
    written: Option<PathRoot>,
    root: Root,
    param: Option<u32>,
    segments: impl Iterator<Item = (Sym, SimpleSpan)>,
  ) -> u32 {
    let row = dense(self.paths.len());
    let start = self.segments.len();
    self.segments.extend(segments);
    self.paths.push(RawPath {
      written,
      root,
      segments: Run {
        start: dense(start),
        len: dense(self.segments.len() - start),
      },
      param,
      kept: None,
      prefix: None,
      named: None,
      failed: None,
    });
    row
  }

  /// Appends a node of `kind`, written at `span`, with nothing under it yet: its index.
  pub(crate) fn push_node(&mut self, kind: RawKind, span: SimpleSpan) -> u32 {
    let at = dense(self.nodes.len());
    self.nodes.push(RawNode {
      kind,
      span,
      after: at.saturating_add(1),
      kept: UNREAD,
    });
    at
  }

  /// Closes the node at `at`: every node appended since it is under it.
  pub(crate) fn close_node(&mut self, at: u32) {
    let after = dense(self.nodes.len());
    if let Some(node) = self.nodes.get_mut(at as usize) {
      node.after = after;
    }
  }

  /// Appends the tree whose first node is `root`, written in the source `source`, in `module`,
  /// under the optional owning definition `owner`: its index.
  pub(crate) fn push_tree(
    &mut self,
    root: u32,
    source: u32,
    module: ModuleId,
    owner: Option<DefId>,
  ) -> u32 {
    let tree = dense(self.trees.len());
    self.trees.push(RawTree {
      root,
      source,
      module,
      owner,
    });
    tree
  }

  /// Appends a value lowering did not read, written at `span` in the source `source` and in
  /// `module` under `owner`: one node of [`RawKind::Refused`], closed, and its tree. Its tree's
  /// index.
  pub(crate) fn push_refused(
    &mut self,
    span: SimpleSpan,
    source: u32,
    module: ModuleId,
    owner: Option<DefId>,
  ) -> u32 {
    let root = self.push_node(RawKind::Refused, span);
    self.push_tree(root, source, module, owner)
  }

  /// Appends a raw type node written inside a typed form, with nothing under it yet: its index.
  pub(crate) fn push_raw_type(
    &mut self,
    kind: RawTypeKind,
    non_null: bool,
    span: SimpleSpan,
    path_span: SimpleSpan,
  ) -> u32 {
    let at = dense(self.raw_types.len());
    self.raw_types.push(RawType {
      kind,
      non_null,
      span,
      path_span,
      after: at.saturating_add(1),
    });
    at
  }

  /// Closes the raw type node at `at`: every raw type appended since it is under it.
  pub(crate) fn close_raw_type(&mut self, at: u32) {
    let after = dense(self.raw_types.len());
    if let Some(node) = self.raw_types.get_mut(at as usize) {
      node.after = after;
    }
  }

  /// Appends a typed object's head type and first field row: its index.
  pub(crate) fn push_typed_object(&mut self, ty: u32, fields: u32) -> u32 {
    let index = dense(self.typed_objects.len());
    self.typed_objects.push(RawTypedObject { ty, fields });
    index
  }

  /// The text written at `span` in the source `source`: none for a span that does not fit its
  /// source, which the parser never makes.
  pub(crate) fn text(&self, source: u32, span: SimpleSpan) -> &'p [u8] {
    let file: &'p [u8] = self.texts.get(source as usize).copied().unwrap_or_default();
    file.get(span.start()..span.end()).unwrap_or_default()
  }

  /// The segments of `path`, each with where it is written: none for a run past the table, which
  /// no path has.
  pub(crate) fn path_segments(&self, path: RawPath) -> &[(Sym, SimpleSpan)] {
    path.segments.of(&self.segments)
  }

  /// Appends a prefix operator application and returns its index.
  pub(crate) fn push_unary(&mut self, op: UnaryOp, operator: SimpleSpan) -> u32 {
    let index = dense(self.unaries.len());
    self.unaries.push(RawUnary { op, operator });
    index
  }

  /// Appends a binary operator application and returns its index.
  pub(crate) fn push_binary(&mut self, op: BinaryOp, operator: SimpleSpan) -> u32 {
    let index = dense(self.binaries.len());
    self.binaries.push(RawBinary { op, operator });
    index
  }

  /// Records block metadata for `node`, called in strictly increasing `node` order.
  pub(crate) fn push_block_meta(&mut self, node: u32, meta: BlockNodeMeta) {
    debug_assert!(
      self
        .block_meta
        .last()
        .is_none_or(|&(last, _): &(u32, BlockNodeMeta)| last < node),
      "block metadata is appended in node order"
    );
    self.block_meta.push((node, meta));
  }

  /// The block metadata for `node`, or `None` when `node` was written outside any `const { … }`
  /// block.
  #[inline]
  pub(crate) fn block_meta(&self, node: u32) -> Option<BlockNodeMeta> {
    if self.block_meta.is_empty() {
      return None;
    }
    let idx = self
      .block_meta
      .binary_search_by_key(&node, |&(n, _): &(u32, BlockNodeMeta)| n)
      .ok()?;
    Some(self.block_meta[idx].1)
  }

  /// Whether `node` was written inside a `const { … }` block.
  #[inline]
  pub(crate) fn in_block(&self, node: u32) -> bool {
    self.block_meta(node).is_some()
  }

  /// First node index within `node..after` that was written inside a `const { … }` block, if any.
  #[inline]
  pub(crate) fn first_block_in(&self, node: u32, after: u32) -> Option<u32> {
    if self.block_meta.is_empty() {
      return None;
    }
    let idx = self
      .block_meta
      .partition_point(|&(n, _): &(u32, BlockNodeMeta)| n < node);
    self
      .block_meta
      .get(idx)
      .copied()
      .filter(|&(n, _)| n < after)
      .map(|(n, _)| n)
  }

  /// Whether `node` is directly the top-level value of a `const { … }` block.
  #[inline]
  pub(crate) fn is_block(&self, node: u32) -> bool {
    self.block_meta(node).is_some_and(|meta| meta.is_block)
  }

  /// Whether a prefix `-` inside a block was folded into `node` (DC12).
  #[inline]
  pub(crate) fn is_negated(&self, node: u32) -> bool {
    self.block_meta(node).is_some_and(|meta| meta.negated)
  }

  /// The span of the underlying literal token for `node`: stripped of enclosing parentheses, a
  /// block, or a folded `-` when `node` is inside a block.
  #[inline]
  pub(crate) fn literal_span(&self, node: u32) -> SimpleSpan {
    self
      .block_meta(node)
      .and_then(|meta| meta.literal_span)
      .unwrap_or_else(|| self.nodes[node as usize].span)
  }
}
