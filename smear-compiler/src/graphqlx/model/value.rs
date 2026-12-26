//! Values: defaults, the arguments of applications, and every value nested in them.

use derive_more::{IsVariant, TryUnwrap, Unwrap};
use tokora::diagnostic::Location;

use crate::graphqlx::id::{DefId, MemberId, TyId, TypeExprId, ValueId};

use super::{
  Model,
  table::{
    NO_EXPR, VALUE_BOOL, VALUE_BYTES, VALUE_CHAR, VALUE_ENUM, VALUE_FLOAT, VALUE_INT, VALUE_LIST,
    VALUE_LITERAL, VALUE_MAP, VALUE_NULL, VALUE_OBJECT, VALUE_SET, VALUE_STRING, VALUE_TYPE,
    VALUE_UNRESOLVED, VALUE_VARIANT, ValueRow,
  },
  ty::Path,
};

/// The syntactic kind of a literal kept as written.
#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash, IsVariant)]
#[non_exhaustive]
pub enum LiteralKind {
  /// `true` or `false`.
  Boolean,
  /// A `char` literal, `'…'`.
  Char,
  /// A string or a block string.
  String,
  /// A float literal.
  Float,
  /// An integer literal.
  Int,
  /// A name or a path in value position: an enum value as written.
  Enum,
  /// `null`.
  Null,
  /// A list literal, `[…]`.
  List,
  /// A set literal.
  Set,
  /// A map literal.
  Map,
  /// An input object literal, `{…}`.
  Object,
  /// A `const { … }` block kept whole.
  Block,
}

/// One field of an object or input object value: the field it sets, where the field's name is
/// written, and the field's value.
#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
pub struct ObjectEntry {
  pub(crate) field: MemberId,
  pub(crate) name: Option<Location>,
  pub(crate) value: ValueId,
}

impl ObjectEntry {
  /// Creates the entry: the field `field` set, where its name is written (`None` for a field a
  /// default filled), and its value.
  ///
  /// Public because the model builder's `set_object`, which the test-support door exposes, takes
  /// entries, and a test that builds a model by hand makes them.
  #[inline]
  pub const fn new(field: MemberId, name: Option<Location>, value: ValueId) -> Self {
    Self { field, name, value }
  }

  /// The field it sets.
  #[inline]
  pub const fn field(&self) -> MemberId {
    self.field
  }

  /// Where the field's name is written, or `None` for a field a default filled.
  #[inline]
  pub const fn name(&self) -> Option<Location> {
    self.name
  }

  /// The field's value.
  #[inline]
  pub const fn value(&self) -> ValueId {
    self.value
  }
}

/// What one value is: the shape it was coerced to, by the type expected where it stands.
///
/// Three kinds of value are kept as written, as a [`Literal`] with nothing coerced beyond syntax: a
/// value of a custom scalar that is no collection, an extern one included, but `null`, which is
/// `null` where the scalar is nullable, and, under the switch
/// [`extern_collections_as_written`](crate::graphqlx::Options::extern_collections_as_written), a
/// value of an extern collection that is neither a collection literal nor `null`; a value whose
/// expected type still names a type parameter, inside a generic definition or under a directive
/// application with no complete type arguments, which only an instantiation can check, but a whole
/// `null` that no instantiation takes, its type written non-null or a collection's key or element,
/// which is refused and [`ValueKind::Unresolved`]; and a value whose expected type can take none,
/// an output type or a path that names nothing among them, which is another rule's or phase's to
/// refuse. A value under a generic directive's application with complete type arguments is coerced
/// against its type under them, and so is a field's value of an instantiation of a generic input
/// object, under its type's arguments.
#[derive(Debug, Clone, Copy, PartialEq, IsVariant, Unwrap, TryUnwrap)]
#[unwrap(ref, ref_mut)]
#[try_unwrap(ref, ref_mut)]
#[non_exhaustive]
pub enum ValueKind<'a> {
  /// `null`.
  #[unwrap(ignore)]
  #[try_unwrap(ignore)]
  Null,
  /// `true` or `false`.
  Bool(bool),
  /// A `char`.
  Char(char),
  /// An integer, of any width.
  Int(IntValue<'a>),
  /// A float.
  Float(FloatValue<'a>),
  /// A string, cooked: escapes decoded, and a block string's indentation removed.
  String(&'a str),
  /// A `bytes` value: its bytes, whichever literal spelled them, `b"…"`, the UTF-8 encoding of a
  /// string or a list of integers from 0 to 255, so that two spellings of one sequence are one
  /// value.
  Bytes(&'a [u8]),
  /// A value of an enum.
  Enum(EnumValueRef),
  /// A `TypeRef` value: the definition it names, never an instantiation, of any kind, named by a
  /// path resolved as a type where the value is written; a generic definition is named bare.
  Type(DefId),
  /// A list, of its elements.
  List(&'a [ValueId]),
  /// A set, of its elements, in written order: a set literal where a set is expected, an extern
  /// set among them, each element coerced against the set's element type. An element written
  /// twice is held twice, and reported where it is written.
  Set(&'a [ValueId]),
  /// A map, of its entries, each a key and a value, in written order: a map literal where a map is
  /// expected, each key coerced against the map's key type and each value against its value type.
  /// A key written twice is held twice, and reported where it is written.
  Map(&'a [(ValueId, ValueId)]),
  /// An object's or an input object's value, of its fields, in the definition's order.
  ///
  /// In an output field's default, or a definition's own, at any depth: the fields its literal
  /// writes, and no other. A field left out is its default, its own or else its type's, and is not
  /// copied.
  ///
  /// Anywhere else, as in GraphQL: each field its literal writes and the input object declares, one
  /// written twice twice, in written order, and each one it leaves out that has a default, a copy
  /// of the default; no absent one. A field left out is absent when its default's copy would hold a
  /// copy of itself, or when
  /// [`Limits::max_value_steps`](crate::graphqlx::Limits::max_value_steps) or
  /// [`Limits::max_values`](crate::graphqlx::Limits::max_values) could not pay for it.
  ///
  /// A OneOf input object's fields left out are filled in no position.
  Object(&'a [ObjectEntry]),
  /// A value of a union, of one of its members, and, in an output field's default or a definition's
  /// own, a value of an interface: the type it is of, and a value of that, or nothing for the
  /// type's own default, which only such a default writes. A value of a union among a union's
  /// members is a `Variant` in a `Variant`.
  Variant(VariantValue),
  /// A value kept as written: of a custom scalar that is no collection, but `null`, and, under the
  /// switch
  /// [`extern_collections_as_written`](crate::graphqlx::Options::extern_collections_as_written),
  /// of an extern collection when it is neither a collection literal nor `null`; of a type that
  /// still names a type parameter, but a default made of empty lists, sets and maps alone, which is
  /// one of them, and a value no instantiation takes, which is [`ValueKind::Unresolved`]; or of a type that can take no value.
  Literal(Literal<'a>),
  /// A value that did not coerce or resolve, or that
  /// [`Limits::max_values`](crate::graphqlx::Limits::max_values) kept from being read. Only an
  /// analysis that is not ok has one. It lies within the extent of the error that says why, but
  /// for a copy of a default: its error is where the default is written, or at the application,
  /// the literal or the instantiation's occurrence whose type arguments it does not fit, which may
  /// stand in another definition.
  #[unwrap(ignore)]
  #[try_unwrap(ignore)]
  Unresolved,
}

/// A value of an enum: [`ValueKind::Enum`]'s payload.
#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
pub struct EnumValueRef {
  pub(crate) def: DefId,
  pub(crate) value: MemberId,
}

impl EnumValueRef {
  /// The enum.
  #[inline]
  pub const fn def(&self) -> DefId {
    self.def
  }

  /// The value: one of the enum's members.
  #[inline]
  pub const fn value(&self) -> MemberId {
    self.value
  }
}

/// A value of an interface or of a union: [`ValueKind::Variant`]'s payload.
#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
pub struct VariantValue {
  member: TyId,
  index: Option<u32>,
  value: Option<ValueId>,
}

impl VariantValue {
  /// A value of the type `member`, at `index` among a union's members, `None` for an interface's,
  /// that holds `value`.
  #[inline]
  pub(crate) const fn new(member: TyId, index: Option<u32>, value: Option<ValueId>) -> Self {
    Self {
      member,
      index,
      value,
    }
  }

  /// The type the value is of, nullable: the object type that stands for the interface, with every
  /// type argument it has.
  #[inline]
  pub const fn member(&self) -> TyId {
    self.member
  }

  /// The type's place among the union's
  /// [`Def::union_members`](crate::graphqlx::Def::union_members): `None` for an interface's value.
  #[inline]
  pub const fn index(&self) -> Option<u32> {
    self.index
  }

  /// The value of that type, or `None` when it is the type's own default, as `= Impl` writes it.
  #[inline]
  pub const fn value(&self) -> Option<ValueId> {
    self.value
  }
}

/// An integer value, of any width: its sign, its magnitude and the literal as written.
#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
pub struct IntValue<'a> {
  negative: bool,
  magnitude: &'a [u8],
  text: &'a str,
}

impl<'a> IntValue<'a> {
  /// Whether it is below zero.
  #[inline]
  pub const fn is_negative(&self) -> bool {
    self.negative
  }

  /// Its value, or `None` when it is outside `i128`'s range.
  pub fn to_i128(self) -> Option<i128> {
    let magnitude = small(self.magnitude)?;
    if self.negative {
      0i128.checked_sub_unsigned(magnitude)
    } else {
      i128::try_from(magnitude).ok()
    }
  }

  /// Its value, or `None` when it is negative or outside `u128`'s range.
  pub fn to_u128(self) -> Option<u128> {
    if self.negative {
      return None;
    }
    small(self.magnitude)
  }

  /// Its absolute value, little-endian, with no trailing zero byte: zero is no byte at all. This
  /// is how a width past 128 bits is read.
  #[inline]
  pub const fn magnitude(&self) -> &'a [u8] {
    self.magnitude
  }

  /// The value as it is spelled where it is written: a literal, or, for a computed value, the
  /// expression that computes it, with the parentheses or the block that enclose exactly it. A
  /// constant's copy answers the constant's.
  #[inline]
  pub const fn text(&self) -> &'a str {
    self.text
  }
}

/// A little-endian magnitude as a `u128`, or `None` when it is wider.
fn small(magnitude: &[u8]) -> Option<u128> {
  if magnitude.len() > 16 {
    return None;
  }
  let mut value: u128 = 0;
  for (index, byte) in magnitude.iter().enumerate() {
    value |= u128::from(*byte) << (8 * index);
  }
  Some(value)
}

/// A float value: the literal rounded once to the type it was coerced against, and the literal as
/// written.
#[derive(Debug, Clone, Copy, PartialEq)]
pub struct FloatValue<'a> {
  value: f64,
  text: &'a str,
}

impl<'a> FloatValue<'a> {
  /// Its value as an `f64`: the nearest `f64` to the literal; or, for a value of `f32`, the nearest
  /// `f32` to the literal, widened, which is exact. An `f32` is never the nearest `f64` rounded
  /// again: `1.0000000596046448` is `1 + 2^-23` as an `f32`, though its nearest `f64`,
  /// `1 + 2^-24`, rounds to `1.0`.
  #[inline]
  pub const fn to_f64(self) -> f64 {
    self.value
  }

  /// The value as it is spelled where it is written: a literal, or, for a computed value, the
  /// expression that computes it, with the parentheses or the block that enclose exactly it. A
  /// constant's copy answers the constant's.
  #[inline]
  pub const fn text(&self) -> &'a str {
    self.text
  }
}

/// How a value was written, when it was more than a literal: a constant's name, or an operator.
///
/// An operator's operands are values with expressions of their own, and a chain of operators is as
/// deep as it is long: follow it from a stack, not by recursion, or use the walk.
#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash, IsVariant, Unwrap, TryUnwrap)]
#[unwrap(ref, ref_mut)]
#[try_unwrap(ref, ref_mut)]
#[non_exhaustive]
pub enum Expr {
  /// A constant's name: `KB`. The value is the constant's, copied for this use.
  Constant(ConstantUse),
  /// A prefix operator and its operand.
  Unary(UnaryExpr),
  /// A binary operator and its operands.
  Binary(BinaryExpr),
}

/// A use of a constant: [`Expr::Constant`]'s payload.
#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
pub struct ConstantUse {
  def: DefId,
}

impl ConstantUse {
  /// Creates a use of the constant `def`.
  #[inline]
  pub(crate) const fn new(def: DefId) -> Self {
    Self { def }
  }

  /// The constant.
  #[inline]
  pub const fn def(&self) -> DefId {
    self.def
  }
}

/// A prefix operator application: [`Expr::Unary`]'s payload.
#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
pub struct UnaryExpr {
  op: UnaryOp,
  operator: Location,
  operand: ValueId,
}

impl UnaryExpr {
  /// Creates a prefix application of `op`, written at `operator`, to `operand`.
  #[inline]
  pub(crate) const fn new(op: UnaryOp, operator: Location, operand: ValueId) -> Self {
    Self {
      op,
      operator,
      operand,
    }
  }

  /// The prefix operator.
  #[inline]
  pub const fn op(&self) -> UnaryOp {
    self.op
  }

  /// Where the operator is written.
  #[inline]
  pub const fn operator(&self) -> Location {
    self.operator
  }

  /// The operand value.
  #[inline]
  pub const fn operand(&self) -> ValueId {
    self.operand
  }
}

/// A binary operator application: [`Expr::Binary`]'s payload.
#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
pub struct BinaryExpr {
  op: BinaryOp,
  operator: Location,
  left: ValueId,
  right: ValueId,
}

impl BinaryExpr {
  /// Creates a binary application of `op`, written at `operator`, to `left` and `right`.
  #[inline]
  pub(crate) const fn new(op: BinaryOp, operator: Location, left: ValueId, right: ValueId) -> Self {
    Self {
      op,
      operator,
      left,
      right,
    }
  }

  /// The binary operator.
  #[inline]
  pub const fn op(&self) -> BinaryOp {
    self.op
  }

  /// Where the operator is written.
  #[inline]
  pub const fn operator(&self) -> Location {
    self.operator
  }

  /// The left operand value.
  #[inline]
  pub const fn left(&self) -> ValueId {
    self.left
  }

  /// The right operand value.
  #[inline]
  pub const fn right(&self) -> ValueId {
    self.right
  }
}

/// A prefix operator in a `const { … }` block.
#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash, IsVariant)]
#[non_exhaustive]
pub enum UnaryOp {
  /// Negation, `-`.
  Neg,
  /// Logical not or bitwise complement, `!`.
  Not,
}

/// A binary operator in a `const { … }` block.
#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash, IsVariant)]
#[non_exhaustive]
pub enum BinaryOp {
  /// Multiplication, `*`.
  Mul,
  /// Division, `/`.
  Div,
  /// Remainder, `%`.
  Rem,
  /// Addition, `+`.
  Add,
  /// Subtraction, `-`.
  Sub,
  /// Left shift, `<<`.
  Shl,
  /// Right shift, `>>`.
  Shr,
  /// Bitwise AND, `&`.
  BitAnd,
  /// Bitwise XOR, `^`.
  BitXor,
  /// Bitwise OR, `|`.
  BitOr,
}

/// A value kept as written: its syntactic kind, its text and where it is written.
#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
pub struct Literal<'a> {
  kind: LiteralKind,
  text: &'a str,
  location: Location,
}

impl<'a> Literal<'a> {
  /// Its syntactic kind.
  #[inline]
  pub const fn kind(&self) -> LiteralKind {
    self.kind
  }

  /// The literal as written.
  #[inline]
  pub const fn text(&self) -> &'a str {
    self.text
  }

  /// Where it is written.
  #[inline]
  pub const fn location(&self) -> Location {
    self.location
  }
}

impl Model {
  /// The value `id` names.
  ///
  /// # Panics
  ///
  /// If `id` is not one of this model's values: an id belongs to the analysis that issued it.
  #[inline]
  pub fn value(&self, id: ValueId) -> Value<'_> {
    assert!(
      (id.get() as usize) < self.values.len(),
      "value id {} is past the {} values of this model",
      id.get(),
      self.values.len()
    );
    Value { model: self, id }
  }
}

/// One value occurrence of the model: a default, an argument's value, or a value inside one.
///
/// `Copy`: it holds the model and an id, and everything it answers is borrowed from the model.
#[derive(Clone, Copy)]
pub struct Value<'a> {
  model: &'a Model,
  id: ValueId,
}

impl<'a> Value<'a> {
  /// Its id.
  #[inline]
  pub const fn id(&self) -> ValueId {
    self.id
  }

  /// What it is.
  //
  // Coercion gives a value its shape, each of the kind's.
  pub fn kind(&self) -> ValueKind<'a> {
    let model: &'a Model = self.model;
    let row = self.row();
    match row.shape {
      VALUE_NULL => ValueKind::Null,
      VALUE_BOOL => ValueKind::Bool(row.payload != 0),
      VALUE_CHAR => char::from_u32(row.payload).map_or(ValueKind::Unresolved, ValueKind::Char),
      VALUE_INT => {
        let int = &model.ints[row.payload as usize];
        ValueKind::Int(IntValue {
          negative: int.negative,
          magnitude: int.magnitude.of(&model.magnitudes),
          text: int.text.text(&model.text),
        })
      }
      VALUE_FLOAT => {
        let float = &model.floats[row.payload as usize];
        ValueKind::Float(FloatValue {
          value: float.value,
          text: float.text.text(&model.text),
        })
      }
      VALUE_STRING => ValueKind::String(row.run.text(&model.text)),
      VALUE_BYTES => ValueKind::Bytes(row.run.of(&model.magnitudes)),
      VALUE_ENUM => ValueKind::Enum(EnumValueRef {
        def: row.def,
        value: row.member,
      }),
      VALUE_TYPE => ValueKind::Type(row.def),
      VALUE_LIST => ValueKind::List(row.run.of(&model.value_items)),
      VALUE_SET => ValueKind::Set(row.run.of(&model.value_items)),
      VALUE_MAP => ValueKind::Map(row.run.of(&model.map_entries)),
      VALUE_OBJECT => ValueKind::Object(row.run.of(&model.object_entries)),
      VALUE_LITERAL => {
        let literal = &model.literals[row.payload as usize];
        ValueKind::Literal(Literal {
          kind: literal.kind,
          text: literal.text.text(&model.text),
          location: row.location,
        })
      }
      VALUE_VARIANT => model
        .variants
        .get(row.payload as usize)
        .copied()
        .map_or(ValueKind::Unresolved, ValueKind::Variant),
      VALUE_UNRESOLVED => ValueKind::Unresolved,
      _ => ValueKind::Unresolved,
    }
  }

  /// Where it is written; for a value a default filled, where the default is written.
  #[inline]
  pub fn location(&self) -> Location {
    self.row().location
  }

  /// The type it was coerced against.
  //
  // Coercion gives it the type expected where it stands, with its `!`, the list a lone value
  // stands for included; an unresolved value lowering refused, or whose type could not be built
  // under type arguments, the type its argument or field is written with. A value whose expected
  // type is unknown, which only a type that could not be written has, answers the one unresolved
  // type.
  #[inline]
  pub fn ty(&self) -> TyId {
    self.row().ty
  }

  /// Whether the author wrote it, rather than a default filling it. Every value inside a value a
  /// default filled was filled too.
  #[inline]
  pub fn written(&self) -> bool {
    self.row().written
  }

  /// The path a value written as a path writes, whatever it was coerced to: an enum value's, a type
  /// value's, a constant use's, and a literal's that is one. `None` for every other value, among
  /// them the lists a value written alone where a list is expected stands for.
  #[inline]
  pub fn path(&self) -> Option<Path<'a>> {
    let row = self.row().path?;
    Some(Path::of(self.model, row))
  }

  /// The type the author wrote before the value: the `Url` of `Url("…")`, and the `Circle<f32>` of
  /// `Circle<f32> { r: 1 }`. It says what the value is, and computes nothing: the value is the one
  /// inside, and no value stands for the two together. Where two are written, one in another, it is
  /// the outer; but an interface's value takes the first, and what it holds the second.
  ///
  /// `None` for a copy, a default's where something leaves it out or a constant's where it is used:
  /// the type was written elsewhere. So is it for a value kept as it was written because its type
  /// was not known there, a default under a type parameter among them.
  #[inline]
  pub fn typed(&self) -> Option<TypeExprId> {
    self.row().typed
  }

  /// How the value was written, when it was more than a literal: a constant's name, or an operator.
  ///
  /// An operator's operands are values with expressions of their own, and a chain of operators is
  /// as deep as it is long: follow it from a stack, not by recursion, or use the walk.
  #[inline]
  pub fn expr(&self) -> Option<Expr> {
    let index = self.row().expr;
    if index == NO_EXPR {
      return None;
    }
    self.model.exprs.get(index as usize).copied()
  }

  /// Whether the value is a value of its type. `false` only for an operand of an operator whose
  /// exact value lies outside the type it is computed at, which
  /// [`IntegerArithmetic::FinalValue`](crate::graphqlx::IntegerArithmetic::FinalValue) alone lets
  /// stand.
  #[inline]
  pub fn is_in_range(&self) -> bool {
    !self.row().out_of_range
  }

  /// Whether this input object value was coerced for one instantiation and converted when read at
  /// another.
  #[inline]
  pub(crate) fn is_converted_object(&self) -> bool {
    self.row().converted_object
  }

  /// The shared literal table row index when this value is a literal kept as written.
  #[inline]
  pub(crate) fn literal_row(&self) -> Option<u32> {
    let row = self.row();
    (row.shape == VALUE_LITERAL).then_some(row.payload)
  }

  /// The model's record of this value.
  fn row(&self) -> &'a ValueRow {
    let model: &'a Model = self.model;
    &model.values[self.id.get() as usize]
  }
}

impl core::fmt::Debug for Value<'_> {
  fn fmt(&self, f: &mut core::fmt::Formatter<'_>) -> core::fmt::Result {
    f.debug_struct("Value")
      .field("id", &self.id)
      .field("kind", &self.kind())
      .field("written", &self.written())
      .finish()
  }
}
