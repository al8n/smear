//! GraphQLx value nodes of the dialect's own: the forms whose payload is a literal this dialect's
//! lexer makes, or this dialect's type path, which the value carriers GraphQL shares cannot name,
//! and the expression a `const { … }` block reads, with its operators.

use core::alloc::Allocator;
use std::{alloc::Global, boxed::Box};

use smear_lexer::{
  LitStr,
  graphqlx::{LitChar, LitPrefixedStr},
};
use tokora::{
  SimpleSpan,
  span::{AsSpan, IntoSpan},
  utils::IntoComponents,
};

use super::{ConstInputValue, ConstObjectField, DefaultVec, Leaf, Nest, Nested, TypePath};
use crate::value::node_traits;

/// A `char` value: `'a'`, one character or one escape between single quotes.
///
/// The literal is the lexer's own, so [`value`](Self::value) answers both its slice, the quotes
/// included, and the one character it spells.
#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
pub struct CharValue<S, Span = SimpleSpan> {
  span: Span,
  value: LitChar<S>,
}

impl<S, Span> CharValue<S, Span> {
  /// Creates a `char` value from its span and the literal the lexer read there.
  #[inline]
  pub(crate) const fn new(span: Span, value: LitChar<S>) -> Self
  where
    S: Leaf,
    Span: Leaf,
  {
    Self { span, value }
  }

  /// Returns the span covering the literal, its quotes included.
  #[inline]
  pub const fn span(&self) -> &Span {
    &self.span
  }

  /// Returns the literal: its slice and the character it spells.
  #[inline]
  pub const fn value(&self) -> &LitChar<S> {
    &self.value
  }
}

impl<S, Span> AsSpan<Span> for CharValue<S, Span> {
  #[inline]
  fn as_span(&self) -> &Span {
    self.span()
  }
}

impl<S, Span> IntoSpan<Span> for CharValue<S, Span> {
  #[inline]
  fn into_span(self) -> Span {
    self.span
  }
}

/// `CharValue` taken apart: every field, in the order it is written.
#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
pub struct CharValueComponents<S, Span> {
  /// The span covering the literal, its quotes included.
  pub span: Span,
  /// The literal, as the lexer read it.
  pub value: LitChar<S>,
}

impl<S, Span> IntoComponents for CharValue<S, Span> {
  type Components = CharValueComponents<S, Span>;

  #[inline]
  fn into_components(self) -> Self::Components {
    CharValueComponents {
      span: self.span,
      value: self.value,
    }
  }
}

/// A typed object: a type path and the fields of an object of that type, `Point { x: 1 }` or
/// `Box<i32> {}`. A schema position's form alone.
///
/// The type ascribes the object, and converts nothing: what the fields mean is the type's.
pub struct TypedObjectValue<
  S,
  Span = SimpleSpan,
  A: Allocator = Global,
  Container = Nested<ConstObjectField<S, Span, A>, A>,
> {
  span: Span,
  ty: TypePath<S, Span, A>,
  fields: Container,
}

node_traits!(
  TypedObjectValue<S, Span, A, Container>,
  [S, Span, Container] in A,
  [Debug, Clone, PartialEq, Eq],
  { struct TypedObjectValue: span, ty, fields }
);

impl<S, Span, A: Allocator, Container> TypedObjectValue<S, Span, A, Container> {
  /// Creates a typed object from its span, the type path it names and its fields.
  ///
  /// The type path holds spans of this `Span` too, so the bound covers them as well.
  #[inline]
  pub const fn new(span: Span, ty: TypePath<S, Span, A>, fields: Container) -> Self
  where
    Span: Leaf,
  {
    Self { span, ty, fields }
  }

  /// Returns the span covering the complete typed object, its type path included.
  #[inline]
  pub const fn span(&self) -> &Span {
    &self.span
  }

  /// Returns the type path the object is of, with its type arguments.
  #[inline]
  pub const fn ty(&self) -> &TypePath<S, Span, A> {
    &self.ty
  }

  /// Returns the object's fields.
  #[inline]
  pub fn fields(&self) -> &[ConstObjectField<S, Span, A>]
  where
    Container: AsRef<[ConstObjectField<S, Span, A>]>,
  {
    self.fields.as_ref()
  }

  /// Consumes this typed object and returns its fields.
  #[inline]
  pub fn into_fields(self) -> Container {
    self.fields
  }

  /// The fields, for the release to take out where this node lies.
  #[inline]
  pub(crate) const fn fields_mut(&mut self) -> &mut Container {
    &mut self.fields
  }
}

impl<S, Span, A: Allocator, Container> AsSpan<Span> for TypedObjectValue<S, Span, A, Container> {
  #[inline]
  fn as_span(&self) -> &Span {
    self.span()
  }
}

impl<S, Span, A: Allocator, Container> IntoSpan<Span> for TypedObjectValue<S, Span, A, Container> {
  #[inline]
  fn into_span(self) -> Span {
    self.span
  }
}

/// `TypedObjectValue` taken apart: every field, in the order it is written.
pub struct TypedObjectValueComponents<S, Span, A: Allocator, Container> {
  /// The span covering the complete typed object.
  pub span: Span,
  /// The type path the object is of.
  pub ty: TypePath<S, Span, A>,
  /// The object's fields.
  pub fields: Container,
}

node_traits!(
  TypedObjectValueComponents<S, Span, A, Container>,
  [S, Span, Container] in A,
  [Debug, Clone, PartialEq, Eq],
  { struct TypedObjectValueComponents: span, ty, fields }
);

impl<S, Span, A: Allocator, Container> IntoComponents for TypedObjectValue<S, Span, A, Container> {
  type Components = TypedObjectValueComponents<S, Span, A, Container>;

  #[inline]
  fn into_components(self) -> Self::Components {
    TypedObjectValueComponents {
      span: self.span,
      ty: self.ty,
      fields: self.fields,
    }
  }
}

/// A typed value: a type path and the one value it ascribes, `Url("x")`. A schema position's form
/// alone.
///
/// The value is held in place, with no pointer of its own: the variant that holds this node holds
/// it behind one already, and that one pointer is what releases the value without a frame for each
/// level. So `Url("x")` costs one allocation for its two nodes.
pub struct TypedValue<S, Span = SimpleSpan, A: Allocator = Global> {
  span: Span,
  ty: TypePath<S, Span, A>,
  value: ConstInputValue<S, Span, A>,
}

node_traits!(
  TypedValue<S, Span, A>,
  [S, Span] in A,
  [Debug, Clone, PartialEq, Eq],
  { struct TypedValue: span, ty, value }
);

impl<S, Span, A: Allocator> TypedValue<S, Span, A> {
  /// Creates a typed value from its span, the type path it names and the value it ascribes.
  ///
  /// The type path holds spans of this `Span` too, so the bound covers them as well.
  #[inline]
  pub const fn new(span: Span, ty: TypePath<S, Span, A>, value: ConstInputValue<S, Span, A>) -> Self
  where
    Span: Leaf,
  {
    Self { span, ty, value }
  }

  /// Returns the span covering the complete typed value, its type path included.
  #[inline]
  pub const fn span(&self) -> &Span {
    &self.span
  }

  /// Returns the type path the value is of, with its type arguments.
  #[inline]
  pub const fn ty(&self) -> &TypePath<S, Span, A> {
    &self.ty
  }

  /// Returns the value the type ascribes.
  #[inline]
  pub const fn value(&self) -> &ConstInputValue<S, Span, A> {
    &self.value
  }

  /// Consumes this typed value and returns the value the type ascribes.
  #[inline]
  pub fn into_value(self) -> ConstInputValue<S, Span, A> {
    self.value
  }

  /// The value, for the release to visit where it lies.
  #[inline]
  pub(crate) const fn value_mut(&mut self) -> &mut ConstInputValue<S, Span, A> {
    &mut self.value
  }
}

impl<S, Span, A: Allocator> AsSpan<Span> for TypedValue<S, Span, A> {
  #[inline]
  fn as_span(&self) -> &Span {
    self.span()
  }
}

impl<S, Span, A: Allocator> IntoSpan<Span> for TypedValue<S, Span, A> {
  #[inline]
  fn into_span(self) -> Span {
    self.span
  }
}

/// `TypedValue` taken apart: every field, in the order it is written.
pub struct TypedValueComponents<S, Span, A: Allocator> {
  /// The span covering the complete typed value.
  pub span: Span,
  /// The type path the value is of.
  pub ty: TypePath<S, Span, A>,
  /// The value the type ascribes.
  pub value: ConstInputValue<S, Span, A>,
}

node_traits!(
  TypedValueComponents<S, Span, A>,
  [S, Span] in A,
  [Debug, Clone, PartialEq, Eq],
  { struct TypedValueComponents: span, ty, value }
);

impl<S, Span, A: Allocator> IntoComponents for TypedValue<S, Span, A> {
  type Components = TypedValueComponents<S, Span, A>;

  #[inline]
  fn into_components(self) -> Self::Components {
    TypedValueComponents {
      span: self.span,
      ty: self.ty,
      value: self.value,
    }
  }
}

/// A `const { … }` block: the one value it holds, read in the block's own grammar.
///
/// The value is the one the block's braces hold: the operand alone where no operator is written,
/// and an [`Expression`](ConstInputValue::Expression) where one is. The tree's `Expression` node
/// around a lone operand has no image here. A block stands in a schema position, and inside another
/// block, where it holds its value as a parenthesis would.
pub struct ConstBlock<S, Span = SimpleSpan, A: Allocator = Global> {
  span: Span,
  value: Nest<Box<ConstInputValue<S, Span, A>, A>>,
}

node_traits!(
  ConstBlock<S, Span, A>,
  [S, Span] in A,
  [Debug, Clone, PartialEq, Eq],
  { struct ConstBlock: span, value }
);

impl<S, Span> ConstBlock<S, Span> {
  /// Creates a block from its span and the value it holds.
  #[inline]
  pub fn new(span: Span, value: ConstInputValue<S, Span>) -> Self
  where
    Span: Leaf,
  {
    Self::from_nest(span, Nest::new(value))
  }
}

impl<S, Span, A: Allocator> ConstBlock<S, Span, A> {
  /// A block from its span and the value it holds, behind its pointer already.
  #[inline]
  pub(crate) const fn from_nest(
    span: Span,
    value: Nest<Box<ConstInputValue<S, Span, A>, A>>,
  ) -> Self {
    Self { span, value }
  }

  /// Returns the span covering the complete block, from `const` to its `}`.
  #[inline]
  pub const fn span(&self) -> &Span {
    &self.span
  }

  /// Returns the value the block holds.
  #[inline]
  pub fn value(&self) -> &ConstInputValue<S, Span, A> {
    self.value.get()
  }

  /// Consumes this block and returns the value it holds.
  #[inline]
  pub fn into_value(self) -> ConstInputValue<S, Span, A> {
    self.value.into_sole()
  }

  /// Takes the value out and leaves the pointer empty, for a release.
  #[inline]
  pub(crate) fn take_value(&mut self) -> Option<ConstInputValue<S, Span, A>> {
    self.value.take()
  }
}

impl<S, Span, A: Allocator> AsSpan<Span> for ConstBlock<S, Span, A> {
  #[inline]
  fn as_span(&self) -> &Span {
    self.span()
  }
}

impl<S, Span, A: Allocator> IntoSpan<Span> for ConstBlock<S, Span, A> {
  #[inline]
  fn into_span(self) -> Span {
    self.span
  }
}

/// `ConstBlock` taken apart: every field, in the order it is written.
pub struct ConstBlockComponents<S, Span, A: Allocator> {
  /// The span covering the complete block.
  pub span: Span,
  /// The value it holds.
  pub value: ConstInputValue<S, Span, A>,
}

node_traits!(
  ConstBlockComponents<S, Span, A>,
  [S, Span] in A,
  [Debug, Clone, PartialEq, Eq],
  { struct ConstBlockComponents: span, value }
);

impl<S, Span, A: Allocator> IntoComponents for ConstBlock<S, Span, A> {
  type Components = ConstBlockComponents<S, Span, A>;

  #[inline]
  fn into_components(self) -> Self::Components {
    ConstBlockComponents {
      span: self.span,
      value: self.value.into_sole(),
    }
  }
}

/// A parenthesis inside a `const { … }` block: the one value it holds.
///
/// It stands only under a block, where it groups an expression; outside one a `(` begins no value.
pub struct ParenValue<S, Span = SimpleSpan, A: Allocator = Global> {
  span: Span,
  value: Nest<Box<ConstInputValue<S, Span, A>, A>>,
}

node_traits!(
  ParenValue<S, Span, A>,
  [S, Span] in A,
  [Debug, Clone, PartialEq, Eq],
  { struct ParenValue: span, value }
);

impl<S, Span> ParenValue<S, Span> {
  /// Creates a parenthesis from its span and the value it holds.
  #[inline]
  pub fn new(span: Span, value: ConstInputValue<S, Span>) -> Self
  where
    Span: Leaf,
  {
    Self::from_nest(span, Nest::new(value))
  }
}

impl<S, Span, A: Allocator> ParenValue<S, Span, A> {
  /// A parenthesis from its span and the value it holds, behind its pointer already.
  #[inline]
  pub(crate) const fn from_nest(
    span: Span,
    value: Nest<Box<ConstInputValue<S, Span, A>, A>>,
  ) -> Self {
    Self { span, value }
  }

  /// Returns the span covering the complete parenthesis, both brackets included.
  #[inline]
  pub const fn span(&self) -> &Span {
    &self.span
  }

  /// Returns the value the parenthesis holds.
  #[inline]
  pub fn value(&self) -> &ConstInputValue<S, Span, A> {
    self.value.get()
  }

  /// Consumes this parenthesis and returns the value it holds.
  #[inline]
  pub fn into_value(self) -> ConstInputValue<S, Span, A> {
    self.value.into_sole()
  }

  /// Takes the value out and leaves the pointer empty, for a release.
  #[inline]
  pub(crate) fn take_value(&mut self) -> Option<ConstInputValue<S, Span, A>> {
    self.value.take()
  }
}

impl<S, Span, A: Allocator> AsSpan<Span> for ParenValue<S, Span, A> {
  #[inline]
  fn as_span(&self) -> &Span {
    self.span()
  }
}

impl<S, Span, A: Allocator> IntoSpan<Span> for ParenValue<S, Span, A> {
  #[inline]
  fn into_span(self) -> Span {
    self.span
  }
}

/// `ParenValue` taken apart: every field, in the order it is written.
pub struct ParenValueComponents<S, Span, A: Allocator> {
  /// The span covering the complete parenthesis.
  pub span: Span,
  /// The value it holds.
  pub value: ConstInputValue<S, Span, A>,
}

node_traits!(
  ParenValueComponents<S, Span, A>,
  [S, Span] in A,
  [Debug, Clone, PartialEq, Eq],
  { struct ParenValueComponents: span, value }
);

impl<S, Span, A: Allocator> IntoComponents for ParenValue<S, Span, A> {
  type Components = ParenValueComponents<S, Span, A>;

  #[inline]
  fn into_components(self) -> Self::Components {
    ParenValueComponents {
      span: self.span,
      value: self.value.into_sole(),
    }
  }
}

/// A bytes value, `b"…"`, inside a `const { … }` block: the prefixed string the lexer read.
///
/// The node holds the token's own literal, and [`literal`](Self::literal) reads the string after
/// the prefix from it. Its constructor is private to this crate, so the literal's prefix is `b`
/// by construction.
#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
pub struct BytesValue<S, Span = SimpleSpan> {
  span: Span,
  value: LitPrefixedStr<S>,
}

impl<S, Span> BytesValue<S, Span> {
  /// Creates a bytes value from its span and the literal the lexer read there.
  #[inline]
  pub(crate) const fn new(span: Span, value: LitPrefixedStr<S>) -> Self
  where
    S: Leaf,
    Span: Leaf,
  {
    Self { span, value }
  }

  /// Returns the span covering the literal, its prefix included.
  #[inline]
  pub const fn span(&self) -> &Span {
    &self.span
  }

  /// Returns the prefixed string the lexer read.
  #[inline]
  pub const fn value(&self) -> &LitPrefixedStr<S> {
    &self.value
  }
}

impl<S: Clone + AsRef<[u8]>, Span> BytesValue<S, Span> {
  /// The string after the prefix, read again from the literal by the readers the lexer reads it
  /// with.
  #[inline]
  pub fn literal(&self) -> LitStr<S> {
    self.value.literal()
  }
}

impl<S, Span> AsSpan<Span> for BytesValue<S, Span> {
  #[inline]
  fn as_span(&self) -> &Span {
    self.span()
  }
}

impl<S, Span> IntoSpan<Span> for BytesValue<S, Span> {
  #[inline]
  fn into_span(self) -> Span {
    self.span
  }
}

/// `BytesValue` taken apart: every field, in the order it is written.
#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
pub struct BytesValueComponents<S, Span> {
  /// The span covering the literal, its prefix included.
  pub span: Span,
  /// The prefixed string the lexer read.
  pub value: LitPrefixedStr<S>,
}

impl<S, Span> IntoComponents for BytesValue<S, Span> {
  type Components = BytesValueComponents<S, Span>;

  #[inline]
  fn into_components(self) -> Self::Components {
    BytesValueComponents {
      span: self.span,
      value: self.value,
    }
  }
}

/// An id value, `i"…"`, inside a `const { … }` block: the prefixed string the lexer read.
///
/// The node holds the token's own literal, and [`literal`](Self::literal) reads the string after
/// the prefix from it. Its constructor is private to this crate, so the literal's prefix is `i`
/// by construction.
#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
pub struct IdValue<S, Span = SimpleSpan> {
  span: Span,
  value: LitPrefixedStr<S>,
}

impl<S, Span> IdValue<S, Span> {
  /// Creates an id value from its span and the literal the lexer read there.
  #[inline]
  pub(crate) const fn new(span: Span, value: LitPrefixedStr<S>) -> Self
  where
    S: Leaf,
    Span: Leaf,
  {
    Self { span, value }
  }

  /// Returns the span covering the literal, its prefix included.
  #[inline]
  pub const fn span(&self) -> &Span {
    &self.span
  }

  /// Returns the prefixed string the lexer read.
  #[inline]
  pub const fn value(&self) -> &LitPrefixedStr<S> {
    &self.value
  }
}

impl<S: Clone + AsRef<[u8]>, Span> IdValue<S, Span> {
  /// The string after the prefix, read again from the literal by the readers the lexer reads it
  /// with.
  #[inline]
  pub fn literal(&self) -> LitStr<S> {
    self.value.literal()
  }
}

impl<S, Span> AsSpan<Span> for IdValue<S, Span> {
  #[inline]
  fn as_span(&self) -> &Span {
    self.span()
  }
}

impl<S, Span> IntoSpan<Span> for IdValue<S, Span> {
  #[inline]
  fn into_span(self) -> Span {
    self.span
  }
}

/// `IdValue` taken apart: every field, in the order it is written.
#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
pub struct IdValueComponents<S, Span> {
  /// The span covering the literal, its prefix included.
  pub span: Span,
  /// The prefixed string the lexer read.
  pub value: LitPrefixedStr<S>,
}

impl<S, Span> IntoComponents for IdValue<S, Span> {
  type Components = IdValueComponents<S, Span>;

  #[inline]
  fn into_components(self) -> Self::Components {
    IdValueComponents {
      span: self.span,
      value: self.value,
    }
  }
}

/// The kind of a binary operator inside a `const { … }` block.
#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash, derive_more::IsVariant)]
#[non_exhaustive]
pub enum BinaryOperatorKind {
  /// `*`, multiplication.
  Mul,
  /// `/`, division.
  Div,
  /// `%`, the remainder.
  Rem,
  /// `+`, addition.
  Add,
  /// `-` after an operand, subtraction.
  Sub,
  /// `<<`, a shift to the left.
  Shl,
  /// `>>`, a shift to the right.
  Shr,
  /// `&`, bitwise and.
  BitAnd,
  /// `^` after an operand, bitwise exclusive or.
  BitXor,
  /// `|`, bitwise or.
  BitOr,
}

impl BinaryOperatorKind {
  /// How tightly the operator binds, a higher power tighter: `*`, `/` and `%` 6, `+` and `-` 5,
  /// `<<` and `>>` 4, `&` 3, `^` 2 and `|` 1, which is Rust's order. Every binary operator
  /// associates to the left.
  ///
  /// The parsers record the operators in written order and apply none of this: a tree and an AST
  /// hold an expression flat, and whoever evaluates it applies the powers.
  #[inline]
  pub const fn binding_power(&self) -> u8 {
    match self {
      Self::Mul | Self::Div | Self::Rem => 6,
      Self::Add | Self::Sub => 5,
      Self::Shl | Self::Shr => 4,
      Self::BitAnd => 3,
      Self::BitXor => 2,
      Self::BitOr => 1,
    }
  }
}

/// The kind of a prefix operator inside a `const { … }` block.
#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash, derive_more::IsVariant)]
#[non_exhaustive]
pub enum PrefixOperatorKind {
  /// `-` at a term's head, negation. A number carries no sign inside a block, so `-1` is this
  /// operator and the number `1`.
  Neg,
  /// `!`, not.
  Not,
}

impl PrefixOperatorKind {
  /// How tightly the operator binds: 7, tighter than every binary operator.
  #[inline]
  pub const fn binding_power(&self) -> u8 {
    match self {
      Self::Neg | Self::Not => 7,
    }
  }
}

/// A binary operator inside a `const { … }` block: its token's span and its kind.
#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
pub struct BinaryOperator<Span = SimpleSpan> {
  span: Span,
  kind: BinaryOperatorKind,
}

impl<Span> BinaryOperator<Span> {
  /// Creates a binary operator from its token's span and its kind.
  #[inline]
  pub const fn new(span: Span, kind: BinaryOperatorKind) -> Self
  where
    Span: Leaf,
  {
    Self { span, kind }
  }

  /// Returns the span of the operator's token.
  #[inline]
  pub const fn span(&self) -> &Span {
    &self.span
  }

  /// Returns the operator's kind.
  #[inline]
  pub const fn kind(&self) -> BinaryOperatorKind {
    self.kind
  }
}

impl<Span> AsSpan<Span> for BinaryOperator<Span> {
  #[inline]
  fn as_span(&self) -> &Span {
    self.span()
  }
}

impl<Span> IntoSpan<Span> for BinaryOperator<Span> {
  #[inline]
  fn into_span(self) -> Span {
    self.span
  }
}

/// `BinaryOperator` taken apart: every field, in the order it is written.
#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
pub struct BinaryOperatorComponents<Span> {
  /// The span of the operator's token.
  pub span: Span,
  /// The operator's kind.
  pub kind: BinaryOperatorKind,
}

impl<Span> IntoComponents for BinaryOperator<Span> {
  type Components = BinaryOperatorComponents<Span>;

  #[inline]
  fn into_components(self) -> Self::Components {
    BinaryOperatorComponents {
      span: self.span,
      kind: self.kind,
    }
  }
}

/// A prefix operator inside a `const { … }` block: its token's span and its kind.
#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
pub struct PrefixOperator<Span = SimpleSpan> {
  span: Span,
  kind: PrefixOperatorKind,
}

impl<Span> PrefixOperator<Span> {
  /// Creates a prefix operator from its token's span and its kind.
  #[inline]
  pub const fn new(span: Span, kind: PrefixOperatorKind) -> Self
  where
    Span: Leaf,
  {
    Self { span, kind }
  }

  /// Returns the span of the operator's token.
  #[inline]
  pub const fn span(&self) -> &Span {
    &self.span
  }

  /// Returns the operator's kind.
  #[inline]
  pub const fn kind(&self) -> PrefixOperatorKind {
    self.kind
  }
}

impl<Span> AsSpan<Span> for PrefixOperator<Span> {
  #[inline]
  fn as_span(&self) -> &Span {
    self.span()
  }
}

impl<Span> IntoSpan<Span> for PrefixOperator<Span> {
  #[inline]
  fn into_span(self) -> Span {
    self.span
  }
}

/// `PrefixOperator` taken apart: every field, in the order it is written.
#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
pub struct PrefixOperatorComponents<Span> {
  /// The span of the operator's token.
  pub span: Span,
  /// The operator's kind.
  pub kind: PrefixOperatorKind,
}

impl<Span> IntoComponents for PrefixOperator<Span> {
  type Components = PrefixOperatorComponents<Span>;

  #[inline]
  fn into_components(self) -> Self::Components {
    PrefixOperatorComponents {
      span: self.span,
      kind: self.kind,
    }
  }
}

/// The operators written before one operand of an [`Expression`]: the binary operator that joins it
/// to the operand before it, which the first operand has none of, and its prefix operators, in
/// written order.
pub struct TermOperators<Span = SimpleSpan, A: Allocator = Global> {
  binary: Option<BinaryOperator<Span>>,
  prefixes: DefaultVec<PrefixOperator<Span>, A>,
}

node_traits!(
  TermOperators<Span, A>,
  [Span] in A,
  [Debug, Clone, PartialEq, Eq, Hash],
  { struct TermOperators: binary, prefixes }
);

#[cfg(all(feature = "rowan_0_17", feature = "std"))]
impl<Span> TermOperators<Span> {
  /// No operator: what the projection gathers a term's operators into while it reads them.
  #[inline]
  pub(crate) const fn none() -> Self {
    Self {
      binary: None,
      prefixes: DefaultVec::new(),
    }
  }

  /// The binary operator before the term, read once its token is.
  #[inline]
  pub(crate) fn set_binary(&mut self, binary: BinaryOperator<Span>) {
    self.binary = Some(binary);
  }

  /// One prefix operator more, after the ones already read.
  #[inline]
  pub(crate) fn push_prefix(&mut self, prefix: PrefixOperator<Span>) {
    self.prefixes.push(prefix);
  }
}

impl<Span, A: Allocator> TermOperators<Span, A> {
  /// Creates the operators of one term from the binary operator before it, if any, and its prefix
  /// operators in written order.
  #[inline]
  pub const fn new(
    binary: Option<BinaryOperator<Span>>,
    prefixes: DefaultVec<PrefixOperator<Span>, A>,
  ) -> Self
  where
    Span: Leaf,
  {
    Self { binary, prefixes }
  }

  /// Returns the binary operator that joins the term to the one before it, which the first term has
  /// none of.
  #[inline]
  pub const fn binary(&self) -> Option<&BinaryOperator<Span>> {
    self.binary.as_ref()
  }

  /// Returns the term's prefix operators, in written order.
  #[inline]
  pub fn prefixes(&self) -> &[PrefixOperator<Span>] {
    &self.prefixes
  }
}

/// `TermOperators` taken apart: every field, in the order it is written.
pub struct TermOperatorsComponents<Span, A: Allocator> {
  /// The binary operator before the term, which the first term has none of.
  pub binary: Option<BinaryOperator<Span>>,
  /// The term's prefix operators, in written order.
  pub prefixes: DefaultVec<PrefixOperator<Span>, A>,
}

node_traits!(
  TermOperatorsComponents<Span, A>,
  [Span] in A,
  [Debug, Clone, PartialEq, Eq, Hash],
  { struct TermOperatorsComponents: binary, prefixes }
);

impl<Span, A: Allocator> IntoComponents for TermOperators<Span, A> {
  type Components = TermOperatorsComponents<Span, A>;

  #[inline]
  fn into_components(self) -> Self::Components {
    TermOperatorsComponents {
      binary: self.binary,
      prefixes: self.prefixes,
    }
  }
}

/// An expression with an operator, inside a `const { … }` block: its operands, and before each the
/// operators written there, in written order. `1 + 2 * -3` is three operands, with no operator
/// before the first, `+` before the second, and `*` and a prefix `-` before the third.
///
/// The expression is flat: the tree holds what was written, and whoever evaluates it applies
/// precedence, by [`BinaryOperatorKind::binding_power`] and [`PrefixOperatorKind::binding_power`]. A
/// parenthesis is the one grouping written in the tree, as the [`Paren`](ConstInputValue::Paren)
/// operand it is. An operand alone, with no operator, is no expression: it is the value itself.
///
/// # The terms' contract
///
/// An expression holds at least one term, the first term has no binary operator, and every later
/// term has one. The parsers and the projection build no other, and a value built otherwise
/// through [`new`](Self::new) is a logic error: nothing in this crate panics on one, and what reads
/// it answers unspecified results.
pub struct Expression<S, Span = SimpleSpan, A: Allocator = Global> {
  span: Span,
  operands: Nested<ConstInputValue<S, Span, A>, A>,
  operators: DefaultVec<TermOperators<Span, A>, A>,
}

node_traits!(
  Expression<S, Span, A>,
  [S, Span] in A,
  [Debug, Clone, PartialEq, Eq],
  { struct Expression: span, operands, operators }
);

impl<S, Span> Expression<S, Span> {
  /// Creates an expression from its span and its terms, each the operators written before an
  /// operand and the operand, in written order. See the type's [contract](Self#the-terms-contract)
  /// for the terms.
  #[inline]
  pub fn new(
    span: Span,
    terms: impl IntoIterator<Item = (TermOperators<Span>, ConstInputValue<S, Span>)>,
  ) -> Self
  where
    Span: Leaf,
  {
    let (operators, operands): (DefaultVec<TermOperators<Span>>, DefaultVec<_>) =
      terms.into_iter().unzip();
    Self {
      span,
      operands: Nested::new(operands),
      operators,
    }
  }
}

impl<S, Span, A: Allocator> Expression<S, Span, A> {
  /// An expression from its span and its terms already split in two, the operators of the term at
  /// each index beside the operand at the same index.
  #[inline]
  pub(crate) const fn from_parts(
    span: Span,
    operands: Nested<ConstInputValue<S, Span, A>, A>,
    operators: DefaultVec<TermOperators<Span, A>, A>,
  ) -> Self {
    Self {
      span,
      operands,
      operators,
    }
  }

  /// Returns the span from the expression's first item, an operator or an operand, to its last
  /// operand.
  #[inline]
  pub const fn span(&self) -> &Span {
    &self.span
  }

  /// Returns the operands, in written order.
  #[inline]
  pub fn operands(&self) -> &[ConstInputValue<S, Span, A>] {
    self.operands.as_slice()
  }

  /// Returns the operators written before each operand, in written order: the entry at an index is
  /// the operand's at the same index.
  #[inline]
  pub fn operators(&self) -> &[TermOperators<Span, A>] {
    &self.operators
  }

  /// Returns each term, the operators written before an operand and the operand, in written order.
  #[inline]
  pub fn terms(
    &self,
  ) -> impl ExactSizeIterator<Item = (&TermOperators<Span, A>, &ConstInputValue<S, Span, A>)> {
    self.operators.iter().zip(self.operands.as_slice())
  }

  /// Consumes this expression and returns its operands.
  #[inline]
  pub fn into_operands(self) -> Nested<ConstInputValue<S, Span, A>, A> {
    self.operands
  }

  /// The operands, for the release to take out where this node lies.
  #[inline]
  pub(crate) const fn operands_mut(&mut self) -> &mut Nested<ConstInputValue<S, Span, A>, A> {
    &mut self.operands
  }
}

impl<S, Span, A: Allocator> AsSpan<Span> for Expression<S, Span, A> {
  #[inline]
  fn as_span(&self) -> &Span {
    self.span()
  }
}

impl<S, Span, A: Allocator> IntoSpan<Span> for Expression<S, Span, A> {
  #[inline]
  fn into_span(self) -> Span {
    self.span
  }
}

/// `Expression` taken apart: every field, in the order it is written.
pub struct ExpressionComponents<S, Span, A: Allocator> {
  /// The span from the expression's first item to its last operand.
  pub span: Span,
  /// The operands, in written order.
  pub operands: Nested<ConstInputValue<S, Span, A>, A>,
  /// The operators written before each operand, in written order.
  pub operators: DefaultVec<TermOperators<Span, A>, A>,
}

node_traits!(
  ExpressionComponents<S, Span, A>,
  [S, Span] in A,
  [Debug, Clone, PartialEq, Eq],
  { struct ExpressionComponents: span, operands, operators }
);

impl<S, Span, A: Allocator> IntoComponents for Expression<S, Span, A> {
  type Components = ExpressionComponents<S, Span, A>;

  #[inline]
  fn into_components(self) -> Self::Components {
    ExpressionComponents {
      span: self.span,
      operands: self.operands,
      operators: self.operators,
    }
  }
}
