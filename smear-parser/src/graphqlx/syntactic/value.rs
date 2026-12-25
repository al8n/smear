//! GraphQLx value productions.
//!
//! A value's first token says which one it is. `set` and `map` remain
//! ordinary path segments unless their immediately following token is `!`, at
//! which point they become collection constructors and a `{` must follow the
//! `!`.
//!
//! GraphQLx retains GraphQL input values while extending enum values to paths
//! and adding `set` and `map` collection values and a `char` literal, `'a'`,
//! which every value grammar reads where GraphQL reads a scalar.
//!
//! A schema position, a constant position of a type-system definition or extension, reads two
//! forms more. A path followed by `{` is a typed object, `Point { x: 1 }`, and a path followed by
//! `(` is a typed value, `Url("x")`, each with type arguments between when `<` follows the path.
//! So in a schema position `set { a: 1 }` is a typed object whose type is named `set`, and
//! `[RED {a: 1}]` is a list of one element. An executable document reads neither form, and there
//! the same texts are a path and then an object.
//!
//! A schema position reads a `const { … }` block too, when `const` is followed by `{`. Its
//! production is the one that switches the lexer into the block's mode, at the `{`, and back, at
//! the `}`; inside, a block holds one expression, `PrefixOp* Operand (BinaryOp PrefixOp*
//! Operand)*`, with no precedence applied. An operand may be a parenthesis, a prefixed string
//! `b"…"` or `i"…"`, a block inside the block, which switches nothing, or a list, make_room, a set, a map, an
//! object or a typed form, whose members a `,` separates and each of which is an expression.
//! Outside a block an expression is refused at its first token, against the block it offers: an
//! operator's token or a `(` at a value's head, and an operator's token, a `>` or a `^` after a
//! value where no second value may follow.
//!
//! See the [GraphQL Input Values specification](https://spec.graphql.org/draft/#sec-Input-Values).

use core::alloc::Allocator;
use smear_lexer::{
  graphqlx::{
    ContextualKeyword, StrPrefix,
    syntactic::{SyntacticToken, SyntacticTokenKind as Kind},
  },
  tk::{Failure, FailureOf, PResult, ParseAttempt},
};
use tokora::{
  SimpleSpan,
  punct::{Brace, Bracket, Paren},
  span::{AsSpan, Spanned},
};

use super::{
  GraphqlxContext, GraphqlxInput, at_the_end, commit_keyword,
  generic::{Place, type_path_after},
  graphqlx_api, leading_path_separator, mark, name, name_at_head, path, peek_keyword, refuse_leaf,
  relative_path, unexpected,
};
use crate::{
  combinator::{Enclosed, enclosed, list, make_room, nest, not_closed},
  graphqlx::{
    ast::{
      BinaryOperator, BooleanValue, BytesValue, CharValue, ConstBlock, ConstInputValue, ConstList,
      ConstMap, ConstMapEntry, ConstObject, ConstObjectField, ConstSet, DefaultInputValue,
      EnumValue, Expression, FloatValue, IdValue, InlineStringValue, InputValue, IntValue, List,
      Map, MapEntry, Name, Nested, NullValue, Object, ObjectField, ParenValue, Path,
      PrefixOperator, Set, StringValue, TermOperators, TypedObjectValue, TypedValue, VariableValue,
    },
    error::{Expectation, GraphqlxError as Error, expectation_from_token_kind},
    expression::{syntactic_binary, syntactic_prefix},
  },
  value::Leaf,
};

// ── the leaves ──────────────────────────────────────────────────────────────────────────────────

/// Refuses `token`, which was taken where `expected` is wanted. `None` is the end of the source.
#[cold]
#[inline(never)]
fn refuse_taken<'inp, C: GraphqlxContext<'inp>>(
  inp: &mut GraphqlxInput<'inp, C>,
  token: Option<Spanned<SyntacticToken<C::Slice>, SimpleSpan>>,
  expected: Expectation,
) -> FailureOf<'inp, C> {
  match token {
    Some(Spanned { span, data: token }) => {
      Failure::new(Error::unexpected_token(token.kind(), expected, span))
    }
    None => unexpected(inp, expected),
  }
}

#[inline]
fn int_value<'inp, C: GraphqlxContext<'inp>>(
  inp: &mut GraphqlxInput<'inp, C>,
) -> PResult<'inp, IntValue<C::Slice>, C> {
  match inp.next()? {
    Some(Spanned {
      span,
      data: SyntacticToken::LitInt(value),
    }) => Ok(IntValue::new(span, value)),
    token => Err(refuse_taken(inp, token, Expectation::IntValue)),
  }
}

#[inline]
fn float_value<'inp, C: GraphqlxContext<'inp>>(
  inp: &mut GraphqlxInput<'inp, C>,
) -> PResult<'inp, FloatValue<C::Slice>, C> {
  match inp.next()? {
    Some(Spanned {
      span,
      data: SyntacticToken::LitFloat(value),
    }) => Ok(FloatValue::new(span, value)),
    token => Err(refuse_taken(inp, token, Expectation::FloatValue)),
  }
}

/// Parses a committed GraphQLx string value.
///
/// GraphQLx retains GraphQL inline and block string forms.
///
/// See the [GraphQL String Value specification](https://spec.graphql.org/draft/#sec-String-Value).
#[inline]
pub fn string_value<'inp, C: GraphqlxContext<'inp>>(
  inp: &mut GraphqlxInput<'inp, C>,
) -> PResult<'inp, StringValue<C::Slice>, C> {
  match inp.next()? {
    Some(Spanned {
      span,
      data: SyntacticToken::LitInlineStr(value),
    }) => Ok(StringValue::new(span, value.into())),
    Some(Spanned {
      span,
      data: SyntacticToken::LitBlockStr(value),
    }) => Ok(StringValue::new(span, value.into())),
    token => Err(refuse_taken(inp, token, Expectation::StringValue)),
  }
}

/// The string at the head, or `None` where none is: a description.
#[inline]
pub(super) fn eat_string<'inp, C: GraphqlxContext<'inp>>(
  inp: &mut GraphqlxInput<'inp, C>,
) -> PResult<'inp, Option<StringValue<C::Slice>>, C> {
  match inp.peek()? {
    Some(Kind::InlineString | Kind::BlockString) => string_value(inp).map(Some),
    _ => Ok(None),
  }
}

/// Parses a committed GraphQLx `char` value: `'a'`, one character or one escape between single
/// quotes.
///
/// A `char` literal is a GraphQLx dialect extension with no corresponding GraphQL draft
/// production.
pub fn char_value<'inp, C: GraphqlxContext<'inp>>(
  inp: &mut GraphqlxInput<'inp, C>,
) -> PResult<'inp, CharValue<C::Slice>, C> {
  match inp.next()? {
    Some(Spanned {
      span,
      data: SyntacticToken::LitChar(value),
    }) => Ok(CharValue::new(span, value)),
    token => Err(refuse_taken(
      inp,
      token,
      Expectation::Production("a character"),
    )),
  }
}

/// Parses a committed inline string, the one that names the source of a `use` item.
pub(super) fn inline_string_value<'inp, C: GraphqlxContext<'inp>>(
  inp: &mut GraphqlxInput<'inp, C>,
) -> PResult<'inp, InlineStringValue<C::Slice>, C> {
  match inp.next()? {
    Some(Spanned {
      span,
      data: SyntacticToken::LitInlineStr(value),
    }) => Ok(InlineStringValue::new(span, value)),
    token => Err(refuse_taken(inp, token, Expectation::InlineString)),
  }
}

fn boolean_value<'inp, C: GraphqlxContext<'inp>>(
  inp: &mut GraphqlxInput<'inp, C>,
) -> PResult<'inp, BooleanValue<C::Slice>, C> {
  match peek_keyword(inp)? {
    Some(ContextualKeyword::True) => Ok(BooleanValue::new(inp.take(), true)),
    Some(ContextualKeyword::False) => Ok(BooleanValue::new(inp.take(), false)),
    _ => Err(refuse_leaf(inp, Expectation::BooleanValue)),
  }
}

fn null_value<'inp, C: GraphqlxContext<'inp>>(
  inp: &mut GraphqlxInput<'inp, C>,
) -> PResult<'inp, NullValue<C::Slice>, C> {
  let span = commit_keyword(inp, ContextualKeyword::Null, Expectation::NullValue)?;
  Ok(NullValue::new(span, inp.text(&span)))
}

/// The enum value that a path is.
#[inline(always)]
fn enum_of<S: Leaf, A: Allocator>(path: Path<S, SimpleSpan, A>) -> EnumValue<S, SimpleSpan, A> {
  EnumValue::new(*path.span(), path)
}

/// Parses a committed GraphQLx enum/path value.
///
/// GraphQLx extends GraphQL's `EnumValue` from a single name to a path under an
/// optional root, while retaining GraphQL's reserved `true`, `false`, and `null`
/// exclusions for a relative path's first segment; `^::null` is a path.
///
/// See the [GraphQL Enum Value specification](https://spec.graphql.org/draft/#sec-Enum-Value).
pub fn enum_value<'inp, C: GraphqlxContext<'inp>>(
  inp: &mut GraphqlxInput<'inp, C>,
) -> PResult<'inp, EnumValue<C::Slice, SimpleSpan, C::Alloc>, C> {
  if let Some(ContextualKeyword::True | ContextualKeyword::False | ContextualKeyword::Null) =
    peek_keyword(inp)?
  {
    return Err(refuse_leaf(inp, Expectation::EnumValue));
  }
  match inp.peek()? {
    Some(Kind::Identifier | Kind::Tilde | Kind::DotDot | Kind::Caret) => path(inp).map(enum_of),
    Some(Kind::PathSeparator) => Err(leading_path_separator(inp)),
    _ => Err(unexpected(inp, Expectation::EnumValue)),
  }
}

fn variable_value<'inp, C: GraphqlxContext<'inp>>(
  inp: &mut GraphqlxInput<'inp, C>,
) -> PResult<'inp, VariableValue<C::Slice>, C> {
  let start = mark(inp, Kind::Dollar)?.start();
  if !inp.at(Kind::Identifier)? {
    return Err(unexpected(inp, Expectation::VariableValue));
  }
  let name = name_at_head(inp);
  Ok(VariableValue::new(inp.since(start), name))
}

// ── the values ──────────────────────────────────────────────────────────────────────────────────

/// What the values of an executable position and the constant ones both make of a literal.
trait Literals<S>: Sized {
  fn int(value: IntValue<S>) -> Self;
  fn float(value: FloatValue<S>) -> Self;
  fn string(value: StringValue<S>) -> Self;
  fn char(value: CharValue<S>) -> Self;
}

macro_rules! literals {
  ($($value:ident)+) => {$(
    impl<S, A: Allocator> Literals<S> for $value<S, SimpleSpan, A> {
      #[inline(always)]
      fn int(value: IntValue<S>) -> Self {
        Self::Int(value)
      }

      #[inline(always)]
      fn float(value: FloatValue<S>) -> Self {
        Self::Float(value)
      }

      #[inline(always)]
      fn string(value: StringValue<S>) -> Self {
        Self::String(value)
      }

      #[inline(always)]
      fn char(value: CharValue<S>) -> Self {
        Self::Char(value)
      }
    }
  )+};
}

literals! { InputValue ConstInputValue }

/// Parses the literal at the head, a token of `kind`. `refuse` says what is wrong where none is.
#[inline(always)]
fn literal_or<'inp, C, V>(
  inp: &mut GraphqlxInput<'inp, C>,
  kind: Option<Kind>,
  refuse: impl FnOnce(&mut GraphqlxInput<'inp, C>, Option<Kind>) -> FailureOf<'inp, C>,
) -> PResult<'inp, V, C>
where
  C: GraphqlxContext<'inp>,
  V: Literals<C::Slice>,
{
  Ok(match kind {
    Some(Kind::Int) => V::int(int_value(inp)?),
    Some(Kind::Float) => V::float(float_value(inp)?),
    Some(Kind::InlineString | Kind::BlockString) => V::string(string_value(inp)?),
    Some(Kind::Char) => V::char(char_value(inp)?),
    // A `::` roots nothing.
    Some(Kind::PathSeparator) => return Err(leading_path_separator(inp)),
    kind => return Err(refuse(inp, kind)),
  })
}

/// Does a value begin at a token of `kind`? A list goes on at a `::` too, which roots nothing: the
/// value refuses it as at every value's head, as the lossless layer does.
#[inline(always)]
const fn begins_value(kind: Kind) -> bool {
  matches!(kind, Kind::Dollar) || begins_const_value(kind)
}

/// As [`begins_value`], for a constant value.
#[inline(always)]
const fn begins_const_value(kind: Kind) -> bool {
  matches!(
    kind,
    Kind::Identifier
      | Kind::Int
      | Kind::Float
      | Kind::InlineString
      | Kind::BlockString
      | Kind::Char
      | Kind::LBracket
      | Kind::LBrace
      | Kind::Tilde
      | Kind::DotDot
      | Kind::Caret
      | Kind::PathSeparator
  )
}

/// Whether `kind` is one of the nine tokens an expression's operator is written with outside a
/// block: `+`, `-`, `*`, `/`, `%`, `<<`, `&`, `|` and `!`.
#[inline(always)]
const fn is_operator(kind: Kind) -> bool {
  matches!(
    kind,
    Kind::Plus
      | Kind::Minus
      | Kind::Asterisk
      | Kind::Slash
      | Kind::Percent
      | Kind::Shl
      | Kind::Ampersand
      | Kind::Pipe
      | Kind::Bang
  )
}

/// Whether `kind`, at a value's head in a schema position, begins an expression: an operator's
/// token, or a `(`.
#[inline(always)]
const fn begins_an_expression(kind: Kind) -> bool {
  is_operator(kind) || matches!(kind, Kind::LParen)
}

/// Whether the head, directly after a value where no second value may follow, can only go on with an
/// expression: an operator's token, a `>`, which closes nothing there, a `^`, a `(`, or a number that
/// begins with `-`, as in `HOUR-1`.
#[inline]
fn goes_on_with_an_expression<'inp, C: GraphqlxContext<'inp>>(
  inp: &mut GraphqlxInput<'inp, C>,
) -> PResult<'inp, bool, C> {
  let Some(head) = inp.head()? else {
    return Ok(false);
  };
  Ok(match head.kind() {
    Kind::RAngle | Kind::Caret => true,
    Kind::Int | Kind::Float => head.text().as_ref().first() == Some(&b'-'),
    kind => begins_an_expression(kind),
  })
}

/// After a value where no second value may follow, in a schema position: what goes on with an
/// expression is refused at the token found, against the block it offers, and anything else is
/// left for the reader that comes next.
#[inline]
pub(super) fn refuse_expression_after<'inp, C: GraphqlxContext<'inp>>(
  inp: &mut GraphqlxInput<'inp, C>,
) -> PResult<'inp, (), C> {
  if goes_on_with_an_expression(inp)? {
    Err(unexpected(inp, Expectation::ConstBlock))
  } else {
    Ok(())
  }
}

/// Parses a committed executable GraphQLx input value.
///
/// This retains GraphQL input values while extending enum values to paths and
/// adding `set` and `map` collection values.
///
/// See the [GraphQL Input Values specification](https://spec.graphql.org/draft/#sec-Input-Values).
#[inline(never)]
pub fn value<'inp, C: GraphqlxContext<'inp>>(
  inp: &mut GraphqlxInput<'inp, C>,
) -> PResult<'inp, InputValue<C::Slice, SimpleSpan, C::Alloc>, C> {
  Ok(match inp.peek()? {
    Some(Kind::Identifier) => {
      let span = inp.take();
      let text = inp.text(&span);
      match text.as_ref() {
        b"true" => InputValue::Boolean(BooleanValue::new(span, true)),
        b"false" => InputValue::Boolean(BooleanValue::new(span, false)),
        b"null" => InputValue::Null(NullValue::new(span, text)),
        b"set" if inp.at(Kind::Bang)? => InputValue::Set(set_after_keyword(inp, span.start())?),
        b"map" if inp.at(Kind::Bang)? => InputValue::Map(map_after_keyword(inp, span.start())?),
        _ => InputValue::Enum(enum_of(relative_path(inp, Name::new(span, text))?)),
      }
    }
    Some(Kind::Dollar) => {
      let start = inp.take().start();
      let name = name(inp)?;
      InputValue::Variable(VariableValue::new(inp.since(start), name))
    }
    Some(Kind::LBracket) => InputValue::List(list_value(inp)?),
    Some(Kind::LBrace) => InputValue::Object(object_value(inp)?),
    Some(Kind::Tilde | Kind::DotDot | Kind::Caret) => InputValue::Enum(enum_of(path(inp)?)),
    kind => {
      return literal_or(inp, kind, |inp, _| unexpected(inp, Expectation::InputValue));
    }
  })
}

/// Parses a committed constant GraphQLx input value.
///
/// This retains GraphQL constant input values while extending enum values to
/// paths and adding constant `set` and `map` collection values.
///
/// See the [GraphQL Input Values specification](https://spec.graphql.org/draft/#sec-Input-Values).
#[inline(never)]
pub fn const_value<'inp, C: GraphqlxContext<'inp>>(
  inp: &mut GraphqlxInput<'inp, C>,
) -> PResult<'inp, ConstInputValue<C::Slice, SimpleSpan, C::Alloc>, C> {
  const_value_body::<C, false, false>(inp, Place::Mixed)
}

/// Parses a committed GraphQLx value in a schema position: a constant position of a type-system
/// definition or extension, which is a member's default and an argument of each directive such a
/// definition applies.
///
/// Every form [`const_value`] reads is a value here, and two more. A path followed by `{` is a typed
/// object, `Point { x: 1 }`, and a path followed by `(` is a typed value, `Url("x")`, each with type
/// arguments between when `<` follows the path, as in `Box<i32> {}`. So `[RED {a: 1}]` is one
/// typed object here, where an executable document reads an enum value and an object. An
/// executable document's constant positions read [`const_value`] alone.
#[inline(never)]
pub fn schema_value<'inp, C: GraphqlxContext<'inp>>(
  inp: &mut GraphqlxInput<'inp, C>,
) -> PResult<'inp, ConstInputValue<C::Slice, SimpleSpan, C::Alloc>, C> {
  const_value_body::<C, true, false>(inp, Place::Mixed)
}

/// Parses a schema value at the end of an item that stands at `place`: a constant's value and a
/// definition's default, which no typed object may stand at the top of.
///
/// It is no frame of a value's nesting: what the value holds is read by [`schema_value`] as every
/// member of a schema position's aggregates is.
#[inline]
pub(super) fn schema_item_value_at<'inp, C: GraphqlxContext<'inp>>(
  inp: &mut GraphqlxInput<'inp, C>,
  place: Place,
) -> PResult<'inp, ConstInputValue<C::Slice, SimpleSpan, C::Alloc>, C> {
  const_value_body::<C, true, true>(inp, place)
}

/// Parses a committed GraphQLx value at an item's end: a constant's value, or the default a
/// scalar, an enum, an interface or a union writes after its last part.
///
/// Every form [`schema_value`] reads is a value here, but for one at the top: no typed object
/// stands at an item's end, since the `{` of a typed object is where the next item may begin. A
/// path followed by `{` is the value, and the `{` is left for what reads next, which a document
/// that may hold a query reads as one; a path with type arguments followed by `{` is refused at
/// the `{`, against a `const { … }` block around the typed object. A typed value, `Url("x")`,
/// stands here as anywhere, and a typed object inside a block or inside an aggregate the value
/// holds is a member's, as in a schema value.
pub fn schema_item_value<'inp, C: GraphqlxContext<'inp>>(
  inp: &mut GraphqlxInput<'inp, C>,
) -> PResult<'inp, ConstInputValue<C::Slice, SimpleSpan, C::Alloc>, C> {
  schema_item_value_at(inp, Place::Mixed)
}

/// What both constant grammars read, written once: an executable document's, and with `SCHEMA` a
/// schema position's.
///
/// The schema's has three outcomes more, each decided after a path by the one token that
/// follows it: a typed object, a typed value, and the refusal of type arguments that open
/// neither. With `ITEM_END` the value stands at the end of an item at `place`, where no typed object
/// may stand at its top. Only the top is the item's end: the members of what it holds are
/// schema values. Always inlined, so each instance is one function and a level of nesting costs
/// one frame.
#[inline(always)]
fn const_value_body<'inp, C, const SCHEMA: bool, const ITEM_END: bool>(
  inp: &mut GraphqlxInput<'inp, C>,
  place: Place,
) -> PResult<'inp, ConstInputValue<C::Slice, SimpleSpan, C::Alloc>, C>
where
  C: GraphqlxContext<'inp>,
{
  let path = match inp.peek()? {
    Some(Kind::Identifier) => {
      let span = inp.take();
      let text = inp.text(&span);
      match text.as_ref() {
        b"true" => return Ok(ConstInputValue::Boolean(BooleanValue::new(span, true))),
        b"false" => return Ok(ConstInputValue::Boolean(BooleanValue::new(span, false))),
        b"null" => return Ok(ConstInputValue::Null(NullValue::new(span, text))),
        b"set" if inp.at(Kind::Bang)? => {
          return const_set_after_keyword::<C, SCHEMA>(inp, span.start()).map(ConstInputValue::Set);
        }
        b"map" if inp.at(Kind::Bang)? => {
          return const_map_after_keyword::<C, SCHEMA>(inp, span.start()).map(ConstInputValue::Map);
        }
        // A schema position's block: `const` before `{`. Anywhere else, and before anything else,
        // `const` is a name.
        b"const" if SCHEMA && inp.at(Kind::LBrace)? => {
          return const_block_after_keyword(inp, span.start()).map(ConstInputValue::Block);
        }
        _ => relative_path(inp, Name::new(span, text))?,
      }
    }
    Some(Kind::Tilde | Kind::DotDot | Kind::Caret) => path(inp)?,
    Some(Kind::LBracket) => {
      return const_list_body::<C, SCHEMA>(inp).map(ConstInputValue::List);
    }
    Some(Kind::LBrace) => {
      return const_object_body::<C, SCHEMA>(inp).map(ConstInputValue::Object);
    }
    kind => {
      return literal_or(inp, kind, |inp, kind| {
        // In a schema position an operator's token or a `(` at a value's head begins an expression,
        // which only a `const { … }` block reads: the block is offered.
        let offers_block = SCHEMA && kind.is_some_and(begins_an_expression);
        let expected = if offers_block {
          Expectation::ConstBlock
        } else {
          Expectation::ConstInputValue
        };
        unexpected(inp, expected)
      });
    }
  };
  if SCHEMA {
    schema_path_value::<C, false, ITEM_END>(inp, path, place)
  } else {
    Ok(ConstInputValue::Enum(enum_of(path)))
  }
}

/// A member of a constant aggregate: a value of the executable constant grammar, or of a schema
/// position's when `SCHEMA` holds.
#[inline(always)]
fn const_member<'inp, C, const SCHEMA: bool>(
  inp: &mut GraphqlxInput<'inp, C>,
) -> PResult<'inp, ConstInputValue<C::Slice, SimpleSpan, C::Alloc>, C>
where
  C: GraphqlxContext<'inp>,
{
  if SCHEMA {
    schema_value(inp)
  } else {
    const_value(inp)
  }
}

/// Parses a committed executable GraphQLx list value.
///
/// The list delimiters follow GraphQL; each element may use GraphQLx input
/// values.
///
/// See the [GraphQL List Value specification](https://spec.graphql.org/draft/#sec-List-Value).
pub fn list_value<'inp, C: GraphqlxContext<'inp>>(
  inp: &mut GraphqlxInput<'inp, C>,
) -> PResult<'inp, List<C::Slice, SimpleSpan, C::Alloc>, C> {
  let Enclosed { span, elements, .. } = enclosed::<C, Bracket, _>(inp, |inp, kind, values| {
    if !begins_value(kind) {
      return Ok(false);
    }
    values.push(value(inp)?);
    Ok(true)
  })?;
  Ok(List::new(span, Nested::new(elements)))
}

/// Parses a committed constant GraphQLx list value.
///
/// The list delimiters follow GraphQL; elements use GraphQLx constant input
/// values and therefore reject variables.
///
/// See the [GraphQL List Value specification](https://spec.graphql.org/draft/#sec-List-Value).
pub fn const_list_value<'inp, C: GraphqlxContext<'inp>>(
  inp: &mut GraphqlxInput<'inp, C>,
) -> PResult<'inp, ConstList<C::Slice, SimpleSpan, C::Alloc>, C> {
  const_list_body::<C, false>(inp)
}

/// The list both constant grammars read, its elements read by the grammar `SCHEMA` names. In a schema
/// position it goes on at an operator's token and at a `(`, which the value then refuses for the block
/// it offers.
#[inline]
fn const_list_body<'inp, C, const SCHEMA: bool>(
  inp: &mut GraphqlxInput<'inp, C>,
) -> PResult<'inp, ConstList<C::Slice, SimpleSpan, C::Alloc>, C>
where
  C: GraphqlxContext<'inp>,
{
  let Enclosed { span, elements, .. } = enclosed::<C, Bracket, _>(inp, |inp, kind, values| {
    if !(begins_const_value(kind) || SCHEMA && begins_an_expression(kind)) {
      return Ok(false);
    }
    values.push(const_member::<C, SCHEMA>(inp)?);
    Ok(true)
  })?;
  Ok(ConstList::new(span, Nested::new(elements)))
}

/// Parses a committed executable GraphQLx input-object field.
///
/// The `Name ':' Value` field shape follows GraphQL; values may use GraphQLx
/// input-value extensions.
///
/// See the [GraphQL Input Object Values specification](https://spec.graphql.org/draft/#sec-Input-Object-Values).
pub fn object_field<'inp, C: GraphqlxContext<'inp>>(
  inp: &mut GraphqlxInput<'inp, C>,
) -> PResult<'inp, ObjectField<C::Slice, SimpleSpan, C::Alloc>, C> {
  let name = name(inp)?;
  mark(inp, Kind::Colon)?;
  let value = value(inp)?;
  let span = SimpleSpan::new(name.span().start(), inp.offset());
  Ok(ObjectField::new(span, name, value))
}

/// Parses a committed constant GraphQLx input-object field.
///
/// The field shape follows GraphQL; its GraphQLx constant input value rejects
/// variables.
///
/// See the [GraphQL Input Object Values specification](https://spec.graphql.org/draft/#sec-Input-Object-Values).
pub fn const_object_field<'inp, C: GraphqlxContext<'inp>>(
  inp: &mut GraphqlxInput<'inp, C>,
) -> PResult<'inp, ConstObjectField<C::Slice, SimpleSpan, C::Alloc>, C> {
  const_object_field_body::<C, false>(inp)
}

/// The object field both constant grammars read, its value read by the grammar `SCHEMA` names.
#[inline]
fn const_object_field_body<'inp, C, const SCHEMA: bool>(
  inp: &mut GraphqlxInput<'inp, C>,
) -> PResult<'inp, ConstObjectField<C::Slice, SimpleSpan, C::Alloc>, C>
where
  C: GraphqlxContext<'inp>,
{
  let name = name(inp)?;
  mark(inp, Kind::Colon)?;
  let value = const_member::<C, SCHEMA>(inp)?;
  let span = SimpleSpan::new(name.span().start(), inp.offset());
  Ok(ConstObjectField::new(span, name, value))
}

/// Parses a committed executable GraphQLx input-object value.
///
/// The object delimiters and fields follow GraphQL; field values may use
/// GraphQLx input-value extensions.
///
/// See the [GraphQL Input Object Values specification](https://spec.graphql.org/draft/#sec-Input-Object-Values).
pub fn object_value<'inp, C: GraphqlxContext<'inp>>(
  inp: &mut GraphqlxInput<'inp, C>,
) -> PResult<'inp, Object<C::Slice, SimpleSpan, C::Alloc>, C> {
  let Enclosed { span, elements, .. } = enclosed::<C, Brace, _>(inp, |inp, _, fields| {
    fields.push(object_field(inp)?);
    Ok(true)
  })?;
  Ok(Object::new(span, Nested::new(elements)))
}

/// Parses a committed constant GraphQLx input-object value.
///
/// The object delimiters and fields follow GraphQL; field values use GraphQLx
/// constant input values and reject variables.
///
/// See the [GraphQL Input Object Values specification](https://spec.graphql.org/draft/#sec-Input-Object-Values).
pub fn const_object_value<'inp, C: GraphqlxContext<'inp>>(
  inp: &mut GraphqlxInput<'inp, C>,
) -> PResult<'inp, ConstObject<C::Slice, SimpleSpan, C::Alloc>, C> {
  const_object_body::<C, false>(inp)
}

/// The object both constant grammars read, its fields read by the grammar `SCHEMA` names.
#[inline]
fn const_object_body<'inp, C, const SCHEMA: bool>(
  inp: &mut GraphqlxInput<'inp, C>,
) -> PResult<'inp, ConstObject<C::Slice, SimpleSpan, C::Alloc>, C>
where
  C: GraphqlxContext<'inp>,
{
  let (span, fields) = const_fields::<C, SCHEMA>(inp)?;
  Ok(ConstObject::new(span, fields))
}

/// The braces of a constant object and of a typed object, and the fields between them, read by the
/// grammar `SCHEMA` names. In a schema position what goes on with an expression where a field may
/// begin is refused there, against the block it offers.
#[inline(always)]
fn const_fields<'inp, C, const SCHEMA: bool>(
  inp: &mut GraphqlxInput<'inp, C>,
) -> PResult<
  'inp,
  (
    SimpleSpan,
    Nested<ConstObjectField<C::Slice, SimpleSpan, C::Alloc>, C::Alloc>,
  ),
  C,
>
where
  C: GraphqlxContext<'inp>,
{
  let Enclosed { span, elements, .. } = enclosed::<C, Brace, _>(inp, |inp, _, fields| {
    if SCHEMA {
      refuse_expression_after(inp)?;
    }
    fields.push(const_object_field_body::<C, SCHEMA>(inp)?);
    Ok(true)
  })?;
  Ok((span, Nested::new(elements)))
}

/// Parses a committed executable GraphQLx map entry (`Value => Value`).
///
/// Map entries are a GraphQLx dialect extension with no corresponding
/// GraphQL draft production.
pub fn map_entry<'inp, C: GraphqlxContext<'inp>>(
  inp: &mut GraphqlxInput<'inp, C>,
) -> PResult<'inp, MapEntry<C::Slice, SimpleSpan, C::Alloc>, C> {
  let start = inp.here()?;
  let key = value(inp)?;
  mark(inp, Kind::FatArrow)?;
  let value = value(inp)?;
  Ok(MapEntry::new(inp.since(start), key, value))
}

/// Parses a committed constant GraphQLx map entry (`ConstValue => ConstValue`).
///
/// Map entries are a GraphQLx dialect extension with no corresponding
/// GraphQL draft production.
pub fn const_map_entry<'inp, C: GraphqlxContext<'inp>>(
  inp: &mut GraphqlxInput<'inp, C>,
) -> PResult<'inp, ConstMapEntry<C::Slice, SimpleSpan, C::Alloc>, C> {
  const_map_entry_body::<C, false>(inp)
}

/// The map entry both constant grammars read, its halves read by the grammar `SCHEMA` names. In a
/// schema position a key that an expression's token follows is refused there, against the block it
/// offers, rather than at the missing `=>`.
#[inline]
fn const_map_entry_body<'inp, C, const SCHEMA: bool>(
  inp: &mut GraphqlxInput<'inp, C>,
) -> PResult<'inp, ConstMapEntry<C::Slice, SimpleSpan, C::Alloc>, C>
where
  C: GraphqlxContext<'inp>,
{
  let start = inp.here()?;
  let key = const_member::<C, SCHEMA>(inp)?;
  if SCHEMA {
    refuse_expression_after(inp)?;
  }
  mark(inp, Kind::FatArrow)?;
  let value = const_member::<C, SCHEMA>(inp)?;
  Ok(ConstMapEntry::new(inp.since(start), key, value))
}

/// The `!` after a `set` or `map` keyword, and the `{` it must be followed by.
///
/// The `!` is committed: the dispatchers come here only once they have seen it, and the
/// standalone productions name it as their expectation when it is missing. The `{` is required
/// before any member is read, so anything else in its place, end of input included, is refused
/// here and left unconsumed rather than handed to what reads the members. Under an emitter that goes
/// on, that one tells of a missing opener and reads members anyway, and every member begins with
/// a value, so `set! set! set! …` would enter one collection per prefix with no brace opened for
/// the nesting limit to count.
fn collection_bang<'inp, C: GraphqlxContext<'inp>>(
  inp: &mut GraphqlxInput<'inp, C>,
) -> PResult<'inp, (), C> {
  mark(inp, Kind::Bang)?;
  if inp.at(Kind::LBrace)? {
    Ok(())
  } else {
    Err(unexpected(inp, Expectation::LBrace))
  }
}

/// The `! { … }` of a set whose `set` is at `start`.
fn set_after_keyword<'inp, C: GraphqlxContext<'inp>>(
  inp: &mut GraphqlxInput<'inp, C>,
  start: usize,
) -> PResult<'inp, Set<C::Slice, SimpleSpan, C::Alloc>, C> {
  collection_bang(inp)?;
  let Enclosed { span, elements, .. } = enclosed::<C, Brace, _>(inp, |inp, _, values| {
    values.push(value(inp)?);
    Ok(true)
  })?;
  let span = SimpleSpan::new(start, span.end());
  Ok(Set::new(span, Nested::new(elements)))
}

/// The `! { … }` of a constant set, its elements read by the grammar `SCHEMA` names.
fn const_set_after_keyword<'inp, C, const SCHEMA: bool>(
  inp: &mut GraphqlxInput<'inp, C>,
  start: usize,
) -> PResult<'inp, ConstSet<C::Slice, SimpleSpan, C::Alloc>, C>
where
  C: GraphqlxContext<'inp>,
{
  collection_bang(inp)?;
  let Enclosed { span, elements, .. } = enclosed::<C, Brace, _>(inp, |inp, _, values| {
    values.push(const_member::<C, SCHEMA>(inp)?);
    Ok(true)
  })?;
  let span = SimpleSpan::new(start, span.end());
  Ok(ConstSet::new(span, Nested::new(elements)))
}

/// The `! { … }` of a map whose `map` is at `start`.
fn map_after_keyword<'inp, C: GraphqlxContext<'inp>>(
  inp: &mut GraphqlxInput<'inp, C>,
  start: usize,
) -> PResult<'inp, Map<C::Slice, SimpleSpan, C::Alloc>, C> {
  collection_bang(inp)?;
  let Enclosed { span, elements, .. } = enclosed::<C, Brace, _>(inp, |inp, _, entries| {
    entries.push(map_entry(inp)?);
    Ok(true)
  })?;
  let span = SimpleSpan::new(start, span.end());
  Ok(Map::new(span, Nested::new(elements)))
}

/// The `! { … }` of a constant map, its entries read by the grammar `SCHEMA` names.
fn const_map_after_keyword<'inp, C, const SCHEMA: bool>(
  inp: &mut GraphqlxInput<'inp, C>,
  start: usize,
) -> PResult<'inp, ConstMap<C::Slice, SimpleSpan, C::Alloc>, C>
where
  C: GraphqlxContext<'inp>,
{
  collection_bang(inp)?;
  let Enclosed { span, elements, .. } = enclosed::<C, Brace, _>(inp, |inp, _, entries| {
    entries.push(const_map_entry_body::<C, SCHEMA>(inp)?);
    Ok(true)
  })?;
  let span = SimpleSpan::new(start, span.end());
  Ok(ConstMap::new(span, Nested::new(elements)))
}

/// Takes the `set` or the `map` of a standalone production, and gives where it starts. At the end of
/// the source behind it the `!` is missing.
fn collection_keyword<'inp, C: GraphqlxContext<'inp>>(
  inp: &mut GraphqlxInput<'inp, C>,
  keyword: ContextualKeyword,
) -> PResult<'inp, usize, C> {
  let start = commit_keyword(inp, keyword, Expectation::Keyword(keyword.as_str()))?.start();
  if inp.is_end()? {
    return Err(unexpected(inp, Expectation::Bang));
  }
  Ok(start)
}

/// Parses a committed executable GraphQLx set value (`set!{ Value* }`).
///
/// Set values are a GraphQLx dialect extension with no corresponding GraphQL
/// draft production.
pub fn set_value<'inp, C: GraphqlxContext<'inp>>(
  inp: &mut GraphqlxInput<'inp, C>,
) -> PResult<'inp, Set<C::Slice, SimpleSpan, C::Alloc>, C> {
  let start = collection_keyword(inp, ContextualKeyword::Set)?;
  set_after_keyword(inp, start)
}

/// Parses a committed constant GraphQLx set value (`set!{ ConstValue* }`).
///
/// Set values are a GraphQLx dialect extension with no corresponding GraphQL
/// draft production.
pub fn const_set_value<'inp, C: GraphqlxContext<'inp>>(
  inp: &mut GraphqlxInput<'inp, C>,
) -> PResult<'inp, ConstSet<C::Slice, SimpleSpan, C::Alloc>, C> {
  let start = collection_keyword(inp, ContextualKeyword::Set)?;
  const_set_after_keyword::<C, false>(inp, start)
}

/// Parses a committed executable GraphQLx map value (`map!{ Value => Value }`).
///
/// Map values are a GraphQLx dialect extension with no corresponding GraphQL
/// draft production.
pub fn map_value<'inp, C: GraphqlxContext<'inp>>(
  inp: &mut GraphqlxInput<'inp, C>,
) -> PResult<'inp, Map<C::Slice, SimpleSpan, C::Alloc>, C> {
  let start = collection_keyword(inp, ContextualKeyword::Map)?;
  map_after_keyword(inp, start)
}

/// Parses a committed constant GraphQLx map value (`map!{ ConstValue => ConstValue }`).
///
/// Map values are a GraphQLx dialect extension with no corresponding GraphQL
/// draft production.
pub fn const_map_value<'inp, C: GraphqlxContext<'inp>>(
  inp: &mut GraphqlxInput<'inp, C>,
) -> PResult<'inp, ConstMap<C::Slice, SimpleSpan, C::Alloc>, C> {
  let start = collection_keyword(inp, ContextualKeyword::Map)?;
  const_map_after_keyword::<C, false>(inp, start)
}

// ── the typed forms ─────────────────────────────────────────────────────────────────────────────

/// What a path is at the head of a schema value, or of an operand inside a block when `IN_BLOCK`
/// holds. The one token after it decides: `<`, `{` and `(` open a typed form, and anything else
/// leaves the path the value.
///
/// At an item's end, when `ITEM_END` holds, a `{` after the path opens no typed object: the path
/// is the value where a query may begin behind the item, by its `place`, and the `{` is that query's,
/// and the `{` is refused where none may, against a block around the typed object.
///
/// The typed forms are out of line, so a schema value that is no typed form carries none of their
/// frame.
#[inline(always)]
fn schema_path_value<'inp, C, const IN_BLOCK: bool, const ITEM_END: bool>(
  inp: &mut GraphqlxInput<'inp, C>,
  path: Path<C::Slice, SimpleSpan, C::Alloc>,
  place: Place,
) -> PResult<'inp, ConstInputValue<C::Slice, SimpleSpan, C::Alloc>, C>
where
  C: GraphqlxContext<'inp>,
{
  match inp.peek()? {
    Some(Kind::LBrace) if ITEM_END => {
      if !place.admits_executable() {
        return Err(unexpected(inp, Expectation::BlockAtItemEnd));
      }
    }
    Some(Kind::LAngle | Kind::LBrace | Kind::LParen) => {
      return typed_form::<C, IN_BLOCK, ITEM_END>(inp, path);
    }
    _ => {}
  }
  Ok(ConstInputValue::Enum(enum_of(path)))
}

/// A typed form, from the path that names its type: `Point { x: 1 }`, `Box<i32> {}` or `Url("x")`.
///
/// Type arguments come first when `<` follows the path, and then `{` or `(` must: anything else is
/// refused at the token found. A typed object's fields and a typed value's value are a schema
/// position's, and inside a block, when `IN_BLOCK` holds, the block's own: each field holds an
/// expression and a `,` separates the fields, and a typed value holds one expression.
///
/// At an item's end, when `ITEM_END` holds, a `{` behind the type arguments is refused, against a
/// block around the typed object, since no typed object may stand at an item's end.
#[inline(never)]
fn typed_form<'inp, C, const IN_BLOCK: bool, const ITEM_END: bool>(
  inp: &mut GraphqlxInput<'inp, C>,
  path: Path<C::Slice, SimpleSpan, C::Alloc>,
) -> PResult<'inp, ConstInputValue<C::Slice, SimpleSpan, C::Alloc>, C>
where
  C: GraphqlxContext<'inp>,
{
  let start = path.span().start();
  let ty = type_path_after(inp, path)?;
  match inp.peek()? {
    Some(Kind::LBrace) if ITEM_END => Err(unexpected(inp, Expectation::BlockAtItemEnd)),
    Some(Kind::LBrace) => {
      let (_, fields) = if IN_BLOCK {
        block_object_fields(inp)?
      } else {
        const_fields::<C, true>(inp)?
      };
      let object = TypedObjectValue::new(inp.since(start), ty, fields);
      inp.boxed(object).map(ConstInputValue::TypedObject)
    }
    Some(Kind::LParen) => {
      let open = inp.take();
      let value = if IN_BLOCK {
        let value = block_expression(inp)?;
        close_in_block(inp, open, Kind::RParen)?;
        value
      } else {
        parenthesized_schema_value(inp, open)?
      };
      let typed = TypedValue::new(inp.since(start), ty, value);
      nest(inp, typed).map(ConstInputValue::Typed)
    }
    kind => {
      let expected = Expectation::Production("`{` or `(` after the type arguments");
      Err(match kind {
        None => at_the_end(inp, expected),
        Some(_) => unexpected(inp, expected),
      })
    }
  }
}

/// The one value of a typed value in a schema position, behind its `(`, which is `open`, and the
/// `)`. What goes on with an expression behind the value is refused where it stands, against the
/// block it offers, rather than at the missing `)`.
#[inline]
fn parenthesized_schema_value<'inp, C: GraphqlxContext<'inp>>(
  inp: &mut GraphqlxInput<'inp, C>,
  open: SimpleSpan,
) -> PResult<'inp, ConstInputValue<C::Slice, SimpleSpan, C::Alloc>, C> {
  // A value missing at the end of input is refused where the input ends.
  if inp.is_end()? {
    return Err(at_the_end(inp, Expectation::ConstInputValue));
  }
  let value = schema_value(inp)?;
  refuse_expression_after(inp)?;
  if inp.eat(Kind::RParen)?.is_none() {
    not_closed::<C, Paren>(inp, open)?;
  }
  Ok(value)
}

// ── the block ───────────────────────────────────────────────────────────────────────────────────

/// A schema position's `const { … }` block, whose `const` is at `start` and whose `{` is the head:
/// the one place the parser switches the lexer into the block's mode, and back.
///
/// The lexer enters the block right behind the `{` and leaves it right behind the `}`, with nothing
/// read behind either. On an error that the parse may go on from, it leaves the block before the
/// error is returned, so nothing after it is lexed in the mode: what was looked at is read again.
/// On a stop it writes no state. A stop of the lexer's comes as an error where the emitter ends the
/// parse with what the lexer told, so the input is asked too. The stop is lifted by that, and stays
/// one: the next read makes it again.
///
/// Never inlined, so a schema value that is no block carries none of this frame.
#[inline(never)]
fn const_block_after_keyword<'inp, C: GraphqlxContext<'inp>>(
  inp: &mut GraphqlxInput<'inp, C>,
  start: usize,
) -> PResult<'inp, ConstBlock<C::Slice, SimpleSpan, C::Alloc>, C> {
  let open = mark(inp, Kind::LBrace)?;
  inp.state_mut().enter_const_block();
  match block_inside(inp, open) {
    Ok(value) => {
      inp.state_mut().leave_const_block();
      let value = nest(inp, value)?;
      Ok(ConstBlock::from_nest(inp.since(start), value))
    }
    Err(failure) => {
      if failure.halt().is_none() && inp.lift_stop().is_none() {
        inp.state_mut().leave_const_block();
      }
      Err(failure)
    }
  }
}

/// A block's expression and its `}`, inside the block whose `{` is `open`.
#[inline]
fn block_inside<'inp, C: GraphqlxContext<'inp>>(
  inp: &mut GraphqlxInput<'inp, C>,
  open: SimpleSpan,
) -> PResult<'inp, ConstInputValue<C::Slice, SimpleSpan, C::Alloc>, C> {
  let value = block_expression(inp)?;
  close_in_block(inp, open, Kind::RBrace)?;
  Ok(value)
}

/// A block inside a block, whose `const` is at `start` and whose `{` is the head. The lexer is in the
/// mode already, so this switches nothing: it reads the `{`, the expression and the `}`, as a
/// parenthesis would.
#[inline(never)]
fn nested_block_after_keyword<'inp, C: GraphqlxContext<'inp>>(
  inp: &mut GraphqlxInput<'inp, C>,
  start: usize,
) -> PResult<'inp, ConstBlock<C::Slice, SimpleSpan, C::Alloc>, C> {
  let open = mark(inp, Kind::LBrace)?;
  let value = block_inside(inp, open)?;
  let value = nest(inp, value)?;
  Ok(ConstBlock::from_nest(inp.since(start), value))
}

/// Parses a committed `const { … }` block in a schema position, switching the lexer into the
/// block's mode at its `{` and back at its `}`.
///
/// **Called outside a block alone.** Inside one it would leave the mode at its own `}` while the
/// block around it still ran; a block inside a block is [`block_operand`]'s.
pub fn const_block<'inp, C: GraphqlxContext<'inp>>(
  inp: &mut GraphqlxInput<'inp, C>,
) -> PResult<'inp, ConstBlock<C::Slice, SimpleSpan, C::Alloc>, C> {
  let expected = Expectation::Keyword(ContextualKeyword::Const.as_str());
  let start = commit_keyword(inp, ContextualKeyword::Const, expected)?.start();
  if !inp.at(Kind::LBrace)? {
    return Err(unexpected(inp, Expectation::LBrace));
  }
  const_block_after_keyword(inp, start)
}

/// Parses the expression a `const { … }` block holds, or a parenthesis, a typed value or a member
/// of a list, a set, a map or an object inside one, `PrefixOp* Operand (BinaryOp PrefixOp*
/// Operand)*`, and then what ends it.
///
/// The prefix operators are `-` and `!`, and the binary operators `*`, `/`, `%`, `+`, `-`, `<<`,
/// `>>`, `&`, `^` and `|`: a `-` is a prefix operator at a term's head and a subtraction after an
/// operand, and a `^` begins a rooted path at an operand's head and is the operator after one.
/// The terms are read in a loop, so a chain of operators and a run of prefix
/// operators cost no native frame each. An operand alone, with no operator, is the value itself
/// and allocates nothing; with an operator the value is an
/// [`Expression`](ConstInputValue::Expression) of the operands and the operators before each,
/// in written order. No precedence is applied, and no sign is folded into a number.
///
/// A `,`, a closer, a `=>` or the end of input ends the expression. Anything else is refused at
/// the token found, against an operator or a `,`: a second operand written beside the first, and
/// a `<` or a `>` that is no operator here.
///
/// **Called inside a block alone:** outside one the lexer hands it another token stream.
pub fn block_expression<'inp, C: GraphqlxContext<'inp>>(
  inp: &mut GraphqlxInput<'inp, C>,
) -> PResult<'inp, ConstInputValue<C::Slice, SimpleSpan, C::Alloc>, C> {
  let value = match inp.peek()? {
    Some(kind) if syntactic_prefix(kind).is_some() => expression(inp, None)?,
    head => {
      let operand = operand_at(inp, head)?;
      match inp.peek()? {
        Some(kind) if syntactic_binary(kind).is_some() => expression(inp, Some(operand))?,
        _ => operand,
      }
    }
  };
  match inp.peek()? {
    None
    | Some(Kind::Separator | Kind::RBrace | Kind::RBracket | Kind::RParen | Kind::FatArrow) => {
      Ok(value)
    }
    Some(_) => Err(unexpected(inp, Expectation::OperatorOrSeparator)),
  }
}

/// Parses an expression that an operator is written in: from its first token, a prefix operator, or
/// from the binary operator behind `first`, its first operand.
#[inline(never)]
fn expression<'inp, C: GraphqlxContext<'inp>>(
  inp: &mut GraphqlxInput<'inp, C>,
  first: Option<ConstInputValue<C::Slice, SimpleSpan, C::Alloc>>,
) -> PResult<'inp, ConstInputValue<C::Slice, SimpleSpan, C::Alloc>, C> {
  let (mut operands, mut operators) = (list(inp), list(inp));
  let mut binary = None;
  let start = match first {
    Some(first) => {
      let start = first.as_span().start();
      let none = list(inp);
      inp.push_into(&mut operators, TermOperators::new(None, none))?;
      inp.push_into(&mut operands, first)?;
      binary = eat_binary(inp)?;
      start
    }
    None => inp.here()?,
  };
  loop {
    let mut prefixes = list(inp);
    while let Some(prefix) = eat_prefix(inp)? {
      inp.push_into(&mut prefixes, prefix)?;
    }
    let head = inp.peek()?;
    make_room(inp, &mut operands)?;
    operands.push(operand_at(inp, head)?);
    inp.push_into(&mut operators, TermOperators::new(binary, prefixes))?;
    binary = eat_binary(inp)?;
    if binary.is_none() {
      break;
    }
  }
  Ok(ConstInputValue::Expression(Expression::from_parts(
    inp.since(start),
    Nested::new(operands),
    operators,
  )))
}

/// Takes a prefix operator if one is there.
#[inline]
fn eat_prefix<'inp, C: GraphqlxContext<'inp>>(
  inp: &mut GraphqlxInput<'inp, C>,
) -> PResult<'inp, Option<PrefixOperator>, C> {
  let operator = inp.peek()?.and_then(syntactic_prefix);
  Ok(operator.map(|operator| PrefixOperator::new(inp.take(), operator)))
}

/// Takes a binary operator if one is there.
#[inline]
fn eat_binary<'inp, C: GraphqlxContext<'inp>>(
  inp: &mut GraphqlxInput<'inp, C>,
) -> PResult<'inp, Option<BinaryOperator>, C> {
  let operator = inp.peek()?.and_then(syntactic_binary);
  Ok(operator.map(|operator| BinaryOperator::new(inp.take(), operator)))
}

/// Parses one operand inside a `const { … }` block: a number, which carries no sign there; a
/// string; a prefixed string, `b"…"` bytes and `i"…"` an id; a `char` literal; `true`, `false`
/// or `null`; a block, when `const` is followed by `{`; a parenthesis; a list, a set, a map or an
/// object, whose members a `,` separates and each of which is an expression; or a path, from a
/// name or a root's sigil, which `<`, `{` or `(` after it makes the type of a typed form.
///
/// An operand has no prefix operator: a `-` or a `!` at its head is refused as every head that
/// begins no operand is, at the token found, against a constant value. [`block_expression`] reads
/// the prefix operators before an operand.
///
/// **Called inside a block alone:** outside one the lexer hands it another token stream.
pub fn block_operand<'inp, C: GraphqlxContext<'inp>>(
  inp: &mut GraphqlxInput<'inp, C>,
) -> PResult<'inp, ConstInputValue<C::Slice, SimpleSpan, C::Alloc>, C> {
  let head = inp.peek()?;
  operand_at(inp, head)
}

/// One operand inside a block, whose head is a token of kind `head`.
#[inline(always)]
fn operand_at<'inp, C: GraphqlxContext<'inp>>(
  inp: &mut GraphqlxInput<'inp, C>,
  head: Option<Kind>,
) -> PResult<'inp, ConstInputValue<C::Slice, SimpleSpan, C::Alloc>, C> {
  match head {
    Some(Kind::Identifier) => block_name(inp),
    Some(Kind::Tilde | Kind::DotDot | Kind::Caret) => {
      let path = path(inp)?;
      schema_path_value::<C, true, false>(inp, path, Place::Mixed)
    }
    Some(Kind::PrefixedString) => prefixed_string_value(inp),
    Some(Kind::LParen) => paren_value(inp).map(ConstInputValue::Paren),
    Some(Kind::LBracket) => block_list_value(inp).map(ConstInputValue::List),
    Some(Kind::LBrace) => {
      let (span, fields) = block_object_fields(inp)?;
      Ok(ConstInputValue::Object(ConstObject::new(span, fields)))
    }
    kind => literal_or(inp, kind, |inp, kind| match kind {
      // A missing operand at the end of input is refused where the input ends.
      None => at_the_end(inp, Expectation::ConstInputValue),
      Some(_) => unexpected(inp, Expectation::ConstInputValue),
    }),
  }
}

/// A name at an operand's head inside a block: `true`, `false` and `null`; a block inside the
/// block, when `const` is followed by `{`; a set or a map, when `set` or `map` is followed by
/// `!`; and otherwise a path, which `<`, `{` or `(` after it makes the type of a typed form.
fn block_name<'inp, C: GraphqlxContext<'inp>>(
  inp: &mut GraphqlxInput<'inp, C>,
) -> PResult<'inp, ConstInputValue<C::Slice, SimpleSpan, C::Alloc>, C> {
  let span = inp.take();
  let text = inp.text(&span);
  let path = match text.as_ref() {
    b"true" => return Ok(ConstInputValue::Boolean(BooleanValue::new(span, true))),
    b"false" => return Ok(ConstInputValue::Boolean(BooleanValue::new(span, false))),
    b"null" => return Ok(ConstInputValue::Null(NullValue::new(span, text))),
    b"const" if inp.at(Kind::LBrace)? => {
      return nested_block_after_keyword(inp, span.start()).map(ConstInputValue::Block);
    }
    b"set" if inp.at(Kind::Bang)? => {
      return block_set_after_keyword(inp, span.start()).map(ConstInputValue::Set);
    }
    b"map" if inp.at(Kind::Bang)? => {
      return block_map_after_keyword(inp, span.start()).map(ConstInputValue::Map);
    }
    _ => relative_path(inp, Name::new(span, text))?,
  };
  schema_path_value::<C, true, false>(inp, path, Place::Mixed)
}

/// A prefixed string inside a block: `b"…"` is bytes and `i"…"` an id, by the literal's prefix.
fn prefixed_string_value<'inp, C: GraphqlxContext<'inp>>(
  inp: &mut GraphqlxInput<'inp, C>,
) -> PResult<'inp, ConstInputValue<C::Slice, SimpleSpan, C::Alloc>, C> {
  match inp.next()? {
    Some(Spanned {
      span,
      data: SyntacticToken::LitPrefixedStr(literal),
    }) => match literal.prefix() {
      StrPrefix::Bytes => Ok(ConstInputValue::Bytes(BytesValue::new(span, literal))),
      StrPrefix::Id => Ok(ConstInputValue::Id(IdValue::new(span, literal))),
      // The lexer makes no other prefix: every other letter before a string is refused as a
      // reserved one before a token is made.
      _ => Err(Failure::new(Error::unexpected_token(
        Kind::PrefixedString,
        Expectation::ConstInputValue,
        span,
      ))),
    },
    token => Err(refuse_taken(inp, token, Expectation::ConstInputValue)),
  }
}

/// A parenthesis inside a block: `(`, one expression, and `)`. A separator is not its own, so
/// `(1,)` is refused at the comma, against the `)`.
fn paren_value<'inp, C: GraphqlxContext<'inp>>(
  inp: &mut GraphqlxInput<'inp, C>,
) -> PResult<'inp, ParenValue<C::Slice, SimpleSpan, C::Alloc>, C> {
  let open = mark(inp, Kind::LParen)?;
  let value = block_expression(inp)?;
  close_in_block(inp, open, Kind::RParen)?;
  let span = inp.since(open.start());
  let value = nest(inp, value)?;
  Ok(ParenValue::from_nest(span, value))
}

/// Takes the closer of kind `closer` that what `open` opened inside a block ends with.
#[inline]
fn close_in_block<'inp, C: GraphqlxContext<'inp>>(
  inp: &mut GraphqlxInput<'inp, C>,
  open: SimpleSpan,
  closer: Kind,
) -> PResult<'inp, (), C> {
  match inp.eat(closer)? {
    Some(_) => Ok(()),
    None => Err(not_closed_in_block(inp, open, closer)),
  }
}

/// Refuses what stands where the closer of kind `closer` is missing inside a block: at the end of
/// input what `open` opened is unclosed, as the lossless layer reports it; any other token is refused
/// itself, against the closer.
#[cold]
#[inline(never)]
fn not_closed_in_block<'inp, C: GraphqlxContext<'inp>>(
  inp: &mut GraphqlxInput<'inp, C>,
  open: SimpleSpan,
  closer: Kind,
) -> FailureOf<'inp, C> {
  match inp.is_end() {
    Ok(true) => Failure::new(match closer {
      Kind::RBracket => Error::unclosed_list(open),
      Kind::RParen => Error::unclosed_parentheses(open),
      _ => Error::unclosed_object(open),
    }),
    Ok(false) => unexpected(inp, expectation_from_token_kind(closer)),
    Err(failure) => failure,
  }
}

/// The members of an aggregate inside a block, behind its opener, which is `open`, and its closer of
/// kind `closer`. `member` reads each.
///
/// After a member a `,` goes on, and the closer may follow it, so one trailing separator is
/// allowed; the closer ends the members. Anything else ended the member's expression without being
/// the aggregate's own, and is refused at the token found, against the closer. A member
/// that no separator follows was refused before this sees it, by the expression's own test of what
/// ends it.
#[inline(always)]
fn block_members<'inp, C: GraphqlxContext<'inp>>(
  inp: &mut GraphqlxInput<'inp, C>,
  open: SimpleSpan,
  closer: Kind,
  mut member: impl FnMut(&mut GraphqlxInput<'inp, C>) -> PResult<'inp, (), C>,
) -> PResult<'inp, (), C> {
  loop {
    if inp.is_end()? || inp.at(closer)? {
      break;
    }
    member(inp)?;
    if inp.eat(Kind::Separator)?.is_none() {
      break;
    }
  }
  close_in_block(inp, open, closer)
}

/// A list inside a block: `[`, its elements, each an expression, and `]`.
fn block_list_value<'inp, C: GraphqlxContext<'inp>>(
  inp: &mut GraphqlxInput<'inp, C>,
) -> PResult<'inp, ConstList<C::Slice, SimpleSpan, C::Alloc>, C> {
  let open = mark(inp, Kind::LBracket)?;
  let mut values = list(inp);
  block_members(inp, open, Kind::RBracket, |inp| {
    make_room(inp, &mut values)?;
    values.push(block_expression(inp)?);
    Ok(())
  })?;
  Ok(ConstList::new(inp.since(open.start()), Nested::new(values)))
}

/// The braces of an object or a typed object inside a block, and the fields between them.
#[inline]
fn block_object_fields<'inp, C: GraphqlxContext<'inp>>(
  inp: &mut GraphqlxInput<'inp, C>,
) -> PResult<
  'inp,
  (
    SimpleSpan,
    Nested<ConstObjectField<C::Slice, SimpleSpan, C::Alloc>, C::Alloc>,
  ),
  C,
> {
  let open = mark(inp, Kind::LBrace)?;
  let mut fields = list(inp);
  block_members(inp, open, Kind::RBrace, |inp| {
    make_room(inp, &mut fields)?;
    fields.push(block_object_field(inp)?);
    Ok(())
  })?;
  Ok((inp.since(open.start()), Nested::new(fields)))
}

/// Parses the mark of `kind` inside a block. The end of input is refused where the input ends, as the
/// lossless layer's read for the mark meets the end.
#[inline]
fn block_mark<'inp, C: GraphqlxContext<'inp>>(
  inp: &mut GraphqlxInput<'inp, C>,
  kind: Kind,
) -> PResult<'inp, (), C> {
  if inp.is_end()? {
    return Err(at_the_end(inp, expectation_from_token_kind(kind)));
  }
  mark(inp, kind)?;
  Ok(())
}

/// A field of an object or a typed object inside a block: a name, `:`, and an expression.
fn block_object_field<'inp, C: GraphqlxContext<'inp>>(
  inp: &mut GraphqlxInput<'inp, C>,
) -> PResult<'inp, ConstObjectField<C::Slice, SimpleSpan, C::Alloc>, C> {
  let name = name(inp)?;
  block_mark(inp, Kind::Colon)?;
  let value = block_expression(inp)?;
  let span = SimpleSpan::new(name.span().start(), inp.offset());
  Ok(ConstObjectField::new(span, name, value))
}

/// The `! { … }` of a set inside a block, its elements each an expression.
fn block_set_after_keyword<'inp, C: GraphqlxContext<'inp>>(
  inp: &mut GraphqlxInput<'inp, C>,
  start: usize,
) -> PResult<'inp, ConstSet<C::Slice, SimpleSpan, C::Alloc>, C> {
  collection_bang(inp)?;
  let open = mark(inp, Kind::LBrace)?;
  let mut values = list(inp);
  block_members(inp, open, Kind::RBrace, |inp| {
    make_room(inp, &mut values)?;
    values.push(block_expression(inp)?);
    Ok(())
  })?;
  Ok(ConstSet::new(inp.since(start), Nested::new(values)))
}

/// The `! { … }` of a map inside a block, its entries each two expressions.
fn block_map_after_keyword<'inp, C: GraphqlxContext<'inp>>(
  inp: &mut GraphqlxInput<'inp, C>,
  start: usize,
) -> PResult<'inp, ConstMap<C::Slice, SimpleSpan, C::Alloc>, C> {
  collection_bang(inp)?;
  let open = mark(inp, Kind::LBrace)?;
  let mut entries = list(inp);
  block_members(inp, open, Kind::RBrace, |inp| {
    make_room(inp, &mut entries)?;
    entries.push(block_map_entry(inp)?);
    Ok(())
  })?;
  Ok(ConstMap::new(inp.since(start), Nested::new(entries)))
}

/// A map entry inside a block: a key, `=>`, and a value, each an expression.
fn block_map_entry<'inp, C: GraphqlxContext<'inp>>(
  inp: &mut GraphqlxInput<'inp, C>,
) -> PResult<'inp, ConstMapEntry<C::Slice, SimpleSpan, C::Alloc>, C> {
  let start = inp.here()?;
  let key = block_expression(inp)?;
  block_mark(inp, Kind::FatArrow)?;
  let value = block_expression(inp)?;
  Ok(ConstMapEntry::new(inp.since(start), key, value))
}

// ── the defaults ────────────────────────────────────────────────────────────────────────────────

/// The default at the head, whose value `value` reads, or `None` where no `=` is.
#[inline(always)]
fn default_by<'inp, C: GraphqlxContext<'inp>>(
  inp: &mut GraphqlxInput<'inp, C>,
  value: impl FnOnce(
    &mut GraphqlxInput<'inp, C>,
  ) -> PResult<'inp, ConstInputValue<C::Slice, SimpleSpan, C::Alloc>, C>,
) -> PResult<'inp, Option<DefaultInputValue<C::Slice, SimpleSpan, C::Alloc>>, C> {
  let Some(equal) = inp.eat(Kind::Equal)? else {
    return Ok(None);
  };
  let value = value(inp)?;
  Ok(Some(DefaultInputValue::new(
    inp.since(equal.start()),
    value,
  )))
}

/// Attempts an optional GraphQLx default assignment without consuming when
/// `=` is absent. Once the assignment opener is present, its constant value is
/// committed and receives the normal constant-value diagnostic.
///
/// GraphQLx follows GraphQL's default-value assignment shape while admitting
/// GraphQLx constant input values.
///
/// See the [GraphQL Input Value Definitions specification](https://spec.graphql.org/draft/#sec-Input-Value-Definitions).
pub fn try_default_value<'inp, C: GraphqlxContext<'inp>>(
  inp: &mut GraphqlxInput<'inp, C>,
) -> PResult<'inp, ParseAttempt<DefaultInputValue<C::Slice, SimpleSpan, C::Alloc>>, C> {
  default_value(inp).map(ParseAttempt::from)
}

/// Parses an optional GraphQLx default assignment.
///
/// GraphQLx follows GraphQL's default-value assignment shape while admitting
/// GraphQLx constant input values.
///
/// See the [GraphQL Input Value Definitions specification](https://spec.graphql.org/draft/#sec-Input-Value-Definitions).
pub fn default_value<'inp, C: GraphqlxContext<'inp>>(
  inp: &mut GraphqlxInput<'inp, C>,
) -> PResult<'inp, Option<DefaultInputValue<C::Slice, SimpleSpan, C::Alloc>>, C> {
  default_by(inp, const_value)
}

/// Attempts an optional GraphQLx default assignment in a schema position, a member's default,
/// without consuming when `=` is absent. Once the `=` is present its value is committed, and read
/// by [`schema_value`].
///
/// See [`try_default_value`] and the [GraphQL Input Value Definitions specification](https://spec.graphql.org/draft/#sec-Input-Value-Definitions).
pub fn try_schema_default_value<'inp, C: GraphqlxContext<'inp>>(
  inp: &mut GraphqlxInput<'inp, C>,
) -> PResult<'inp, ParseAttempt<DefaultInputValue<C::Slice, SimpleSpan, C::Alloc>>, C> {
  schema_default_value(inp).map(ParseAttempt::from)
}

/// Parses an optional GraphQLx default assignment in a schema position, a member's default.
///
/// See [`try_schema_default_value`] and the [GraphQL Input Value Definitions specification](https://spec.graphql.org/draft/#sec-Input-Value-Definitions).
#[inline]
pub fn schema_default_value<'inp, C: GraphqlxContext<'inp>>(
  inp: &mut GraphqlxInput<'inp, C>,
) -> PResult<'inp, Option<DefaultInputValue<C::Slice, SimpleSpan, C::Alloc>>, C> {
  default_by(inp, schema_value)
}

/// Attempts an optional GraphQLx default at an item's end without consuming when `=` is absent.
/// Once the `=` is present its value is committed, and read by [`schema_item_value`].
///
/// See [`try_schema_default_value`], whose value is a schema value.
pub fn try_schema_item_default_value<'inp, C: GraphqlxContext<'inp>>(
  inp: &mut GraphqlxInput<'inp, C>,
) -> PResult<'inp, ParseAttempt<DefaultInputValue<C::Slice, SimpleSpan, C::Alloc>>, C> {
  schema_item_default_value(inp).map(ParseAttempt::from)
}

/// Parses an optional GraphQLx default at an item's end.
///
/// See [`try_schema_item_default_value`].
pub fn schema_item_default_value<'inp, C: GraphqlxContext<'inp>>(
  inp: &mut GraphqlxInput<'inp, C>,
) -> PResult<'inp, Option<DefaultInputValue<C::Slice, SimpleSpan, C::Alloc>>, C> {
  default_by(inp, schema_item_value)
}

graphqlx_api! {
  /// Parses a committed GraphQLx integer value.
  ///
  /// See the [GraphQL Int Value specification](https://spec.graphql.org/draft/#sec-Int-Value).
  S, IntValue<S>, int_value;

  /// Parses a committed GraphQLx floating-point value.
  ///
  /// See the [GraphQL Float Value specification](https://spec.graphql.org/draft/#sec-Float-Value).
  S, FloatValue<S>, float_value;

  /// Parses a committed GraphQLx string value.
  ///
  /// See [`string_value`] and the [GraphQL String Value specification](https://spec.graphql.org/draft/#sec-String-Value).
  S, StringValue<S>, string_value;

  /// Parses a committed GraphQLx `char` value.
  ///
  /// See [`char_value`].
  S, CharValue<S>, char_value;

  /// Parses a committed GraphQLx boolean value.
  ///
  /// See the [GraphQL Boolean Value specification](https://spec.graphql.org/draft/#sec-Boolean-Value).
  S, BooleanValue<S>, boolean_value;

  /// Parses a committed GraphQLx null value.
  ///
  /// See the [GraphQL Null Value specification](https://spec.graphql.org/draft/#sec-Null-Value).
  S, NullValue<S>, null_value;

  /// Parses a committed GraphQLx enum/path value.
  ///
  /// GraphQLx extends GraphQL enum values with qualified paths.
  ///
  /// See [`enum_value`] and the [GraphQL Enum Value specification](https://spec.graphql.org/draft/#sec-Enum-Value).
  S in A, EnumValue<S, SimpleSpan, A>, enum_value;

  /// Parses a committed GraphQLx variable value.
  ///
  /// See the [GraphQL Variables specification](https://spec.graphql.org/draft/#sec-Language.Variables).
  S, VariableValue<S>, variable_value;

  /// Parses a committed executable GraphQLx list value.
  ///
  /// See [`list_value`] and the [GraphQL List Value specification](https://spec.graphql.org/draft/#sec-List-Value).
  S in A, List<S, SimpleSpan, A>, list_value;

  /// Parses a committed constant GraphQLx list value.
  ///
  /// See [`const_list_value`] and the [GraphQL List Value specification](https://spec.graphql.org/draft/#sec-List-Value).
  S in A, ConstList<S, SimpleSpan, A>, const_list_value;

  /// Parses a committed executable GraphQLx set value.
  ///
  /// `set!{ ... }` is a GraphQLx dialect extension with no corresponding
  /// GraphQL draft production.
  S in A, Set<S, SimpleSpan, A>, set_value;

  /// Parses a committed constant GraphQLx set value.
  ///
  /// `set!{ ... }` is a GraphQLx dialect extension with no corresponding
  /// GraphQL draft production.
  S in A, ConstSet<S, SimpleSpan, A>, const_set_value;

  /// Parses a committed executable GraphQLx map entry.
  ///
  /// `Value => Value` is a GraphQLx dialect extension with no corresponding
  /// GraphQL draft production.
  S in A, MapEntry<S, SimpleSpan, A>, map_entry;

  /// Parses a committed constant GraphQLx map entry.
  ///
  /// `ConstValue => ConstValue` is a GraphQLx dialect extension with no
  /// corresponding GraphQL draft production.
  S in A, ConstMapEntry<S, SimpleSpan, A>, const_map_entry;

  /// Parses a committed executable GraphQLx map value.
  ///
  /// `map!{ ... }` is a GraphQLx dialect extension with no corresponding
  /// GraphQL draft production.
  S in A, Map<S, SimpleSpan, A>, map_value;

  /// Parses a committed constant GraphQLx map value.
  ///
  /// `map!{ ... }` is a GraphQLx dialect extension with no corresponding
  /// GraphQL draft production.
  S in A, ConstMap<S, SimpleSpan, A>, const_map_value;

  /// Parses a committed executable GraphQLx input-object field.
  ///
  /// See [`object_field`] and the [GraphQL Input Object Values specification](https://spec.graphql.org/draft/#sec-Input-Object-Values).
  S in A, ObjectField<S, SimpleSpan, A>, object_field;

  /// Parses a committed constant GraphQLx input-object field.
  ///
  /// See [`const_object_field`] and the [GraphQL Input Object Values specification](https://spec.graphql.org/draft/#sec-Input-Object-Values).
  S in A, ConstObjectField<S, SimpleSpan, A>, const_object_field;

  /// Parses a committed executable GraphQLx input-object value.
  ///
  /// See [`object_value`] and the [GraphQL Input Object Values specification](https://spec.graphql.org/draft/#sec-Input-Object-Values).
  S in A, Object<S, SimpleSpan, A>, object_value;

  /// Parses a committed constant GraphQLx input-object value.
  ///
  /// See [`const_object_value`] and the [GraphQL Input Object Values specification](https://spec.graphql.org/draft/#sec-Input-Object-Values).
  S in A, ConstObject<S, SimpleSpan, A>, const_object_value;

  /// Parses a committed executable GraphQLx input value.
  ///
  /// GraphQLx extends GraphQL input values with enum paths and `set`/`map`
  /// collection values.
  ///
  /// See [`value`] and the [GraphQL Input Values specification](https://spec.graphql.org/draft/#sec-Input-Values).
  S in A, InputValue<S, SimpleSpan, A>, value;

  /// Parses a committed constant GraphQLx input value.
  ///
  /// GraphQLx extends GraphQL constant input values with enum paths and
  /// `set`/`map` collection values.
  ///
  /// See [`const_value`] and the [GraphQL Input Values specification](https://spec.graphql.org/draft/#sec-Input-Values).
  S in A, ConstInputValue<S, SimpleSpan, A>, const_value;

  /// Parses a committed GraphQLx value in a schema position: a constant position of a type-system
  /// definition or extension.
  ///
  /// See [`schema_value`] and the [GraphQL Input Values specification](https://spec.graphql.org/draft/#sec-Input-Values).
  S in A, ConstInputValue<S, SimpleSpan, A>, schema_value as graphqlx_schema;

  /// Parses a committed `const { … }` block in a schema position, outside any block.
  ///
  /// See [`const_block`].
  S in A, ConstBlock<S, SimpleSpan, A>, const_block;
}

impl<S, A: Allocator + Clone> DefaultInputValue<S, SimpleSpan, A> {
  /// Parses an optional GraphQLx default assignment.
  ///
  /// The context gives what the node holds: the slice is one of its source, and the memory its
  /// allocator's.
  ///
  /// GraphQLx admits extended constant input values after the `=` opener.
  ///
  /// See [`default_value`] and the [GraphQL Input Value Definitions specification](https://spec.graphql.org/draft/#sec-Input-Value-Definitions).
  #[inline]
  pub fn graphqlx<'inp, C>(inp: &mut GraphqlxInput<'inp, C>) -> PResult<'inp, Option<Self>, C>
  where
    C: GraphqlxContext<'inp, Slice = S, Alloc = A>,
    S: tokora::Slice<'inp> + Clone,
  {
    default_value(inp)
  }

  /// Attempts a GraphQLx default assignment without consuming when `=` is absent.
  ///
  /// GraphQLx admits extended constant input values after the `=` opener.
  ///
  /// See [`try_default_value`] and the [GraphQL Input Value Definitions specification](https://spec.graphql.org/draft/#sec-Input-Value-Definitions).
  #[inline]
  pub fn try_graphqlx<'inp, C>(
    inp: &mut GraphqlxInput<'inp, C>,
  ) -> PResult<'inp, ParseAttempt<Self>, C>
  where
    C: GraphqlxContext<'inp, Slice = S, Alloc = A>,
    S: tokora::Slice<'inp> + Clone,
  {
    try_default_value(inp)
  }

  /// Parses an optional GraphQLx default assignment in a schema position, a member's default.
  ///
  /// The context gives what the node holds: the slice is one of its source, and the memory its
  /// allocator's.
  ///
  /// See [`schema_default_value`] and the [GraphQL Input Value Definitions specification](https://spec.graphql.org/draft/#sec-Input-Value-Definitions).
  #[inline]
  pub fn graphqlx_schema<'inp, C>(
    inp: &mut GraphqlxInput<'inp, C>,
  ) -> PResult<'inp, Option<Self>, C>
  where
    C: GraphqlxContext<'inp, Slice = S, Alloc = A>,
    S: tokora::Slice<'inp> + Clone,
  {
    schema_default_value(inp)
  }

  /// Attempts a GraphQLx default assignment in a schema position without consuming when `=` is
  /// absent.
  ///
  /// See [`try_schema_default_value`] and the [GraphQL Input Value Definitions specification](https://spec.graphql.org/draft/#sec-Input-Value-Definitions).
  #[inline]
  pub fn try_graphqlx_schema<'inp, C>(
    inp: &mut GraphqlxInput<'inp, C>,
  ) -> PResult<'inp, ParseAttempt<Self>, C>
  where
    C: GraphqlxContext<'inp, Slice = S, Alloc = A>,
    S: tokora::Slice<'inp> + Clone,
  {
    try_schema_default_value(inp)
  }
}
