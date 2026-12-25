//! GraphQL value productions over the concrete syntactic lexer.
//!
//! Public associated parsers live directly on the GraphQL AST types, such as
//! [`crate::graphql::ast::IntValue`], [`crate::graphql::ast::VariableValue`], and
//! [`crate::graphql::ast::Object`]. Public free production functions remain available for direct
//! parser composition.
//!
//! Every committed parser reports an unexpected token or end of input after it has
//! committed. Where a `try_` counterpart is available, it declines without
//! consuming when its head does not match. A value's first token says which one it
//! is. The variable parser commits on `$` and leaves a token that is no name.
//! Object field lists stop only at `}` or end of input; each field validates its
//! name, colon, and value without consuming a wrong token. Default values commit on
//! `=` and validate the const-value tail without consuming a wrong token.

use core::alloc::Allocator;
use smear_lexer::{
  graphql::{
    ContextualKeyword,
    keyword::contextual_keyword,
    syntactic::{SyntacticToken, SyntacticTokenKind as Kind},
  },
  tk::{Failure, FailureOf, PResult, ParseAttempt},
};
use tokora::{
  SimpleSpan,
  punct::{Brace, Bracket},
  span::Spanned,
};

use super::{
  GraphqlContext, GraphqlInput, eat_name, graphql_api, take_refused, unexpected, unexpected_or_end,
};
use crate::{
  combinator::{Enclosed, enclosed},
  graphql::{
    ast::{
      BooleanValue, ConstInputValue, ConstList as AstConstList, ConstObject as AstConstObject,
      ConstObjectField, DefaultInputValue, EnumValue, FloatValue, InputValue, IntValue,
      List as AstList, Name, NullValue, Object as AstObject, ObjectField, StringValue,
      VariableValue,
    },
    error::{Expectation, GraphqlError as Error, ObjectFieldValueHint},
  },
  value::Nested,
};

use numbers::{
  ConstValueList, ConstValueObject, ConstValueObjectField, Numbers, SliceNumbers, ValueDefault,
  ValueList, ValueObject, ValueObjectField,
};

use crate::value::{
  DefaultInputValue as DefaultInputValueNode, List as ListNode, Object as ObjectNode,
  ObjectField as ObjectFieldNode,
};

// ── the leaves ──────────────────────────────────────────────────────────────────────────────────

/// Takes and refuses a head that is not the leaf which was asked for.
#[cold]
#[inline(never)]
fn no_leaf<'inp, C: GraphqlContext<'inp>>(
  inp: &mut GraphqlInput<'inp, C>,
  expected: Expectation,
) -> FailureOf<'inp, C> {
  let refused = unexpected_or_end(inp, expected);
  take_refused(inp, refused)
}

/// Takes the string literal at the head, if one is there.
#[inline]
pub(super) fn eat_string<'inp, C: GraphqlContext<'inp>>(
  inp: &mut GraphqlInput<'inp, C>,
) -> PResult<'inp, Option<StringValue<C::Slice>>, C> {
  let Some(Kind::InlineString | Kind::BlockString) = inp.peek()? else {
    return Ok(None);
  };
  Ok(match inp.next()? {
    Some(Spanned {
      span,
      data: SyntacticToken::LitInlineStr(literal),
    }) => Some(StringValue::new(span, literal.into())),
    Some(Spanned {
      span,
      data: SyntacticToken::LitBlockStr(literal),
    }) => Some(StringValue::new(span, literal.into())),
    _ => None,
  })
}

/// Takes the token of `kind` at the head, if one is there: its span and its text.
#[inline(always)]
fn eat_text<'inp, C: GraphqlContext<'inp>>(
  inp: &mut GraphqlInput<'inp, C>,
  kind: Kind,
) -> PResult<'inp, Option<(SimpleSpan, C::Slice)>, C> {
  Ok(match inp.eat(kind)? {
    Some(span) => Some((span, inp.text(&span))),
    None => None,
  })
}

/// Takes the name at the head if `fits` says so of the keyword that it spells, if it spells one.
#[inline]
fn eat_word<'inp, C: GraphqlContext<'inp>, T>(
  inp: &mut GraphqlInput<'inp, C>,
  fits: impl FnOnce(Option<ContextualKeyword>) -> Option<T>,
) -> PResult<'inp, Option<(T, SimpleSpan, C::Slice)>, C> {
  let Some(head) = inp.head()? else {
    return Ok(None);
  };
  if head.kind() != Kind::Identifier {
    return Ok(None);
  }
  let text = head.text();
  Ok(fits(contextual_keyword(text.as_ref())).map(|fit| (fit, inp.take(), text)))
}

#[inline]
fn eat_int<'inp, C: GraphqlContext<'inp>>(
  inp: &mut GraphqlInput<'inp, C>,
) -> PResult<'inp, Option<IntValue<C::Slice>>, C> {
  Ok(eat_text(inp, Kind::Int)?.map(|(span, text)| IntValue::new(span, text)))
}

#[inline]
fn eat_float<'inp, C: GraphqlContext<'inp>>(
  inp: &mut GraphqlInput<'inp, C>,
) -> PResult<'inp, Option<FloatValue<C::Slice>>, C> {
  Ok(eat_text(inp, Kind::Float)?.map(|(span, text)| FloatValue::new(span, text)))
}

#[inline]
fn eat_boolean<'inp, C: GraphqlContext<'inp>>(
  inp: &mut GraphqlInput<'inp, C>,
) -> PResult<'inp, Option<BooleanValue<C::Slice>>, C> {
  let word = eat_word(inp, |keyword| match keyword {
    Some(ContextualKeyword::True) => Some(true),
    Some(ContextualKeyword::False) => Some(false),
    _ => None,
  })?;
  Ok(word.map(|(value, span, _)| BooleanValue::new(span, value)))
}

#[inline]
fn eat_null<'inp, C: GraphqlContext<'inp>>(
  inp: &mut GraphqlInput<'inp, C>,
) -> PResult<'inp, Option<NullValue<C::Slice>>, C> {
  let word = eat_word(inp, |keyword| {
    (keyword == Some(ContextualKeyword::Null)).then_some(())
  })?;
  Ok(word.map(|((), span, text)| NullValue::new(span, text)))
}

#[inline]
fn eat_enum<'inp, C: GraphqlContext<'inp>>(
  inp: &mut GraphqlInput<'inp, C>,
) -> PResult<'inp, Option<EnumValue<C::Slice>>, C> {
  let word = eat_word(inp, |keyword| match keyword {
    Some(ContextualKeyword::True | ContextualKeyword::False | ContextualKeyword::Null) => None,
    _ => Some(()),
  })?;
  Ok(word.map(|((), span, text)| EnumValue::new(span, text)))
}

#[inline]
fn eat_variable<'inp, C: GraphqlContext<'inp>>(
  inp: &mut GraphqlInput<'inp, C>,
) -> PResult<'inp, Option<VariableValue<C::Slice>>, C> {
  match inp.eat(Kind::Dollar)? {
    Some(dollar) => variable_after_dollar(inp, dollar).map(Some),
    None => Ok(None),
  }
}

/// Parses a variable's name behind its `$`, whose span is `dollar`. A token that is no name remains
/// available to the parent.
#[inline]
fn variable_after_dollar<'inp, C: GraphqlContext<'inp>>(
  inp: &mut GraphqlInput<'inp, C>,
  dollar: SimpleSpan,
) -> PResult<'inp, VariableValue<C::Slice>, C> {
  let Some(name) = eat_name(inp)? else {
    return Err(unexpected_or_end(inp, Expectation::Name));
  };
  let span = SimpleSpan::new(dollar.start(), name.span().end());
  Ok(VariableValue::new(span, name))
}

/// Each leaf as a committed production, which takes one token whatever that is, and as one that may
/// decline.
macro_rules! leaves {
  ($($committed:ident $attempt:ident $eat:ident $node:ident;)+) => {$(
    fn $committed<'inp, C: GraphqlContext<'inp>>(
      inp: &mut GraphqlInput<'inp, C>,
    ) -> PResult<'inp, $node<C::Slice>, C> {
      match $eat(inp)? {
        Some(value) => Ok(value),
        None => Err(no_leaf(inp, Expectation::Unspecified)),
      }
    }

    fn $attempt<'inp, C: GraphqlContext<'inp>>(
      inp: &mut GraphqlInput<'inp, C>,
    ) -> PResult<'inp, ParseAttempt<$node<C::Slice>>, C> {
      $eat(inp).map(ParseAttempt::from)
    }
  )+};
}

leaves! {
  int_value try_int_value eat_int IntValue;
  float_value try_float_value eat_float FloatValue;
  string_value try_string_value eat_string StringValue;
  boolean_value try_boolean_value eat_boolean BooleanValue;
  null_value try_null_value eat_null NullValue;
  enum_value try_enum_value eat_enum EnumValue;
}

fn variable_value<'inp, C: GraphqlContext<'inp>>(
  inp: &mut GraphqlInput<'inp, C>,
) -> PResult<'inp, VariableValue<C::Slice>, C> {
  match eat_variable(inp)? {
    Some(value) => Ok(value),
    None => Err(no_leaf(inp, Expectation::Dollar)),
  }
}

fn try_variable_value<'inp, C: GraphqlContext<'inp>>(
  inp: &mut GraphqlInput<'inp, C>,
) -> PResult<'inp, ParseAttempt<VariableValue<C::Slice>>, C> {
  eat_variable(inp).map(ParseAttempt::from)
}

// ── the values, over what their numbers carry ───────────────────────────────────────────────────
//
// Each production that can hold a number is written once, generic in `N`: it says what a numeric
// leaf carries, how one is made, how that fails, and which of the value trees the productions build.
// The slice parser and the materialised ones are then the same parser at every payload.

/// Says what is wrong where a value is wanted and none begins: what is wanted there is not called the
/// same everywhere.
type Refusal<'inp, C> = fn(&mut GraphqlInput<'inp, C>) -> FailureOf<'inp, C>;

/// Parses the value that begins at the head. Where none does, `refuse` says so.
#[inline(never)]
fn value_or<'inp, C, N>(
  inp: &mut GraphqlInput<'inp, C>,
  refuse: Refusal<'inp, C>,
) -> PResult<'inp, N::Value, C>
where
  C: GraphqlContext<'inp>,
  N: Numbers<C::Slice, C::Alloc>,
{
  Ok(match inp.peek()? {
    Some(Kind::Dollar) => {
      let dollar = inp.take();
      variable_after_dollar(inp, dollar)?.into()
    }
    Some(Kind::LBracket) => list_value_with::<C, N>(inp)?.into(),
    Some(Kind::LBrace) => object_value_with::<C, N>(inp)?.into(),
    kind => return scalar_or::<C, N, N::Value>(inp, kind, refuse),
  })
}

/// As [`value_or`], for a constant value.
#[inline(never)]
fn const_value_or<'inp, C, N>(
  inp: &mut GraphqlInput<'inp, C>,
  refuse: Refusal<'inp, C>,
) -> PResult<'inp, N::ConstValue, C>
where
  C: GraphqlContext<'inp>,
  N: Numbers<C::Slice, C::Alloc>,
{
  Ok(match inp.peek()? {
    Some(Kind::LBracket) => const_list_value_with::<C, N>(inp)?.into(),
    Some(Kind::LBrace) => const_object_value_with::<C, N>(inp)?.into(),
    kind => return scalar_or::<C, N, N::ConstValue>(inp, kind, refuse),
  })
}

/// Parses the value of one token that the head is, a token of `kind`: what the two kinds of values
/// have in common.
#[inline(always)]
fn scalar_or<'inp, C, N, V>(
  inp: &mut GraphqlInput<'inp, C>,
  kind: Option<Kind>,
  refuse: Refusal<'inp, C>,
) -> PResult<'inp, V, C>
where
  C: GraphqlContext<'inp>,
  N: Numbers<C::Slice, C::Alloc>,
  V: numbers::Scalars<C::Slice, N::Int, N::Float>,
{
  Ok(match kind {
    Some(Kind::Identifier) => {
      let span = inp.take();
      let text = inp.text(&span);
      match text.as_ref() {
        b"true" => BooleanValue::new(span, true).into(),
        b"false" => BooleanValue::new(span, false).into(),
        b"null" => NullValue::new(span, text).into(),
        _ => EnumValue::new(span, text).into(),
      }
    }
    Some(Kind::Int) => {
      let span = inp.take();
      match N::int(inp.text(&span)) {
        Ok(payload) => IntValue::new(span, payload).into(),
        Err(error) => return Err(Failure::new(N::report(error, span))),
      }
    }
    Some(Kind::Float) => {
      let span = inp.take();
      match N::float(inp.text(&span)) {
        Ok(payload) => FloatValue::new(span, payload).into(),
        Err(error) => return Err(Failure::new(N::report(error, span))),
      }
    }
    Some(Kind::InlineString | Kind::BlockString) => match eat_string(inp)? {
      Some(literal) => literal.into(),
      None => return Err(refuse(inp)),
    },
    _ => return Err(refuse(inp)),
  })
}

fn value_with<'inp, C, N>(inp: &mut GraphqlInput<'inp, C>) -> PResult<'inp, N::Value, C>
where
  C: GraphqlContext<'inp>,
  N: Numbers<C::Slice, C::Alloc>,
{
  value_or::<C, N>(inp, |inp| unexpected_or_end(inp, Expectation::InputValue))
}

fn const_value_with<'inp, C, N>(inp: &mut GraphqlInput<'inp, C>) -> PResult<'inp, N::ConstValue, C>
where
  C: GraphqlContext<'inp>,
  N: Numbers<C::Slice, C::Alloc>,
{
  const_value_or::<C, N>(inp, |inp| {
    unexpected_or_end(inp, Expectation::ConstInputValue)
  })
}

/// Does a value begin at a token of `kind`? A list of constants goes on at a `$` too, which its
/// element then refuses for what it is.
#[inline(always)]
const fn begins_value(kind: Kind) -> bool {
  matches!(
    kind,
    Kind::Identifier
      | Kind::Int
      | Kind::Float
      | Kind::InlineString
      | Kind::BlockString
      | Kind::Dollar
      | Kind::LBracket
      | Kind::LBrace
  )
}

fn list_value_with<'inp, C, N>(
  inp: &mut GraphqlInput<'inp, C>,
) -> PResult<'inp, ValueList<C::Slice, C::Alloc, N>, C>
where
  C: GraphqlContext<'inp>,
  N: Numbers<C::Slice, C::Alloc>,
{
  let Enclosed { span, elements, .. } = enclosed::<C, Bracket, _>(inp, |inp, kind, values| {
    if !begins_value(kind) {
      return Ok(false);
    }
    values.push(value_with::<C, N>(inp)?);
    Ok(true)
  })?;
  Ok(ListNode::new(span, Nested::new(elements)))
}

fn const_list_value_with<'inp, C, N>(
  inp: &mut GraphqlInput<'inp, C>,
) -> PResult<'inp, ConstValueList<C::Slice, C::Alloc, N>, C>
where
  C: GraphqlContext<'inp>,
  N: Numbers<C::Slice, C::Alloc>,
{
  let Enclosed { span, elements, .. } = enclosed::<C, Bracket, _>(inp, |inp, kind, values| {
    if !begins_value(kind) {
      return Ok(false);
    }
    values.push(const_value_with::<C, N>(inp)?);
    Ok(true)
  })?;
  Ok(ListNode::new(span, Nested::new(elements)))
}

/// Refuses the head where a field of an object wants `expected`. Where the source ends there, `part`
/// says which part of the field is missing.
#[cold]
#[inline(never)]
fn unexpected_in_field<'inp, C: GraphqlContext<'inp>>(
  inp: &mut GraphqlInput<'inp, C>,
  expected: Expectation,
  part: ObjectFieldValueHint,
) -> FailureOf<'inp, C> {
  let end = inp.offset();
  match inp.is_end() {
    Ok(true) => Failure::new(Error::unexpected_end_of_object_field_value(
      part,
      SimpleSpan::new(end, end),
    )),
    Ok(false) => unexpected(inp, expected),
    Err(failure) => failure,
  }
}

/// Parses `Name ':'`, what a field of an object begins with.
#[inline(always)]
fn field_name<'inp, C: GraphqlContext<'inp>>(
  inp: &mut GraphqlInput<'inp, C>,
) -> PResult<'inp, Name<C::Slice>, C> {
  let Some((span, text)) = eat_text(inp, Kind::Identifier)? else {
    return Err(unexpected_in_field(
      inp,
      Expectation::Name,
      ObjectFieldValueHint::Name,
    ));
  };
  if inp.eat(Kind::Colon)?.is_none() {
    return Err(unexpected_in_field(
      inp,
      Expectation::Colon,
      ObjectFieldValueHint::Colon,
    ));
  }
  Ok(Name::new(span, text))
}

fn object_field_with<'inp, C, N>(
  inp: &mut GraphqlInput<'inp, C>,
) -> PResult<'inp, ValueObjectField<C::Slice, C::Alloc, N>, C>
where
  C: GraphqlContext<'inp>,
  N: Numbers<C::Slice, C::Alloc>,
{
  let name = field_name(inp)?;
  let value = value_or::<C, N>(inp, |inp| {
    unexpected_in_field(inp, Expectation::InputValue, ObjectFieldValueHint::Value)
  })?;
  let span = SimpleSpan::new(name.span().start(), inp.offset());
  Ok(ObjectFieldNode::new(span, name, value))
}

fn const_object_field_with<'inp, C, N>(
  inp: &mut GraphqlInput<'inp, C>,
) -> PResult<'inp, ConstValueObjectField<C::Slice, C::Alloc, N>, C>
where
  C: GraphqlContext<'inp>,
  N: Numbers<C::Slice, C::Alloc>,
{
  let name = field_name(inp)?;
  let value = const_value_or::<C, N>(inp, |inp| {
    unexpected_in_field(
      inp,
      Expectation::ConstInputValue,
      ObjectFieldValueHint::Value,
    )
  })?;
  let span = SimpleSpan::new(name.span().start(), inp.offset());
  Ok(ObjectFieldNode::new(span, name, value))
}

fn object_value_with<'inp, C, N>(
  inp: &mut GraphqlInput<'inp, C>,
) -> PResult<'inp, ValueObject<C::Slice, C::Alloc, N>, C>
where
  C: GraphqlContext<'inp>,
  N: Numbers<C::Slice, C::Alloc>,
{
  let Enclosed { span, elements, .. } = enclosed::<C, Brace, _>(inp, |inp, _, fields| {
    fields.push(object_field_with::<C, N>(inp)?);
    Ok(true)
  })?;
  Ok(ObjectNode::new(span, Nested::new(elements)))
}

fn const_object_value_with<'inp, C, N>(
  inp: &mut GraphqlInput<'inp, C>,
) -> PResult<'inp, ConstValueObject<C::Slice, C::Alloc, N>, C>
where
  C: GraphqlContext<'inp>,
  N: Numbers<C::Slice, C::Alloc>,
{
  let Enclosed { span, elements, .. } = enclosed::<C, Brace, _>(inp, |inp, _, fields| {
    fields.push(const_object_field_with::<C, N>(inp)?);
    Ok(true)
  })?;
  Ok(ObjectNode::new(span, Nested::new(elements)))
}

/// The default value at the head, or `None` where no `=` is.
fn default_value_with<'inp, C, N>(
  inp: &mut GraphqlInput<'inp, C>,
) -> PResult<'inp, Option<ValueDefault<C::Slice, C::Alloc, N>>, C>
where
  C: GraphqlContext<'inp>,
  N: Numbers<C::Slice, C::Alloc>,
{
  let Some(equal) = inp.eat(Kind::Equal)? else {
    return Ok(None);
  };
  let value = const_value_or::<C, N>(inp, |inp| unexpected(inp, Expectation::ConstInputValue))?;
  let span = SimpleSpan::new(equal.start(), inp.offset());
  Ok(Some(DefaultInputValueNode::new(span, value)))
}

fn try_default_value_with<'inp, C, N>(
  inp: &mut GraphqlInput<'inp, C>,
) -> PResult<'inp, ParseAttempt<ValueDefault<C::Slice, C::Alloc, N>>, C>
where
  C: GraphqlContext<'inp>,
  N: Numbers<C::Slice, C::Alloc>,
{
  default_value_with::<C, N>(inp).map(ParseAttempt::from)
}

// ── the slice parser: the productions over the source's own text ────────────────────────────────

/// Parses any executable value where an argument wants one.
#[inline(always)]
pub(super) fn take_value<'inp, C: GraphqlContext<'inp>>(
  inp: &mut GraphqlInput<'inp, C>,
) -> PResult<'inp, InputValue<C::Slice, C::Alloc>, C> {
  value_or::<C, SliceNumbers>(inp, |inp| unexpected(inp, Expectation::InputValue))
}

/// Parses any constant value where an argument wants one.
#[inline(always)]
pub(super) fn take_const_value<'inp, C: GraphqlContext<'inp>>(
  inp: &mut GraphqlInput<'inp, C>,
) -> PResult<'inp, ConstInputValue<C::Slice, C::Alloc>, C> {
  const_value_or::<C, SliceNumbers>(inp, |inp| unexpected(inp, Expectation::ConstInputValue))
}

macro_rules! over_slices {
  ($($(#[$meta:meta])* $visibility:vis $name:ident => $generic:ident: $output:ty;)+) => {$(
    $(#[$meta])*
    $visibility fn $name<'inp, C: GraphqlContext<'inp>>(
      inp: &mut GraphqlInput<'inp, C>,
    ) -> PResult<'inp, $output, C> {
      $generic::<C, SliceNumbers>(inp)
    }
  )+};
}

over_slices! {
  value => value_with: InputValue<C::Slice, C::Alloc>;
  const_value => const_value_with: ConstInputValue<C::Slice, C::Alloc>;
  /// Parses a committed GraphQL list value.
  pub list_value => list_value_with: AstList<C::Slice, C::Alloc>;
  /// Parses a committed GraphQL list value of constants.
  pub const_list_value => const_list_value_with: AstConstList<C::Slice, C::Alloc>;
  /// Parses one committed field of a GraphQL input object value.
  pub object_field => object_field_with: ObjectField<C::Slice, C::Alloc>;
  /// Parses one committed field of a constant GraphQL input object value.
  pub const_object_field => const_object_field_with: ConstObjectField<C::Slice, C::Alloc>;
  /// Parses a committed GraphQL input object value.
  pub object_value => object_value_with: AstObject<C::Slice, C::Alloc>;
  /// Parses a committed GraphQL input object value of constants.
  pub const_object_value => const_object_value_with: AstConstObject<C::Slice, C::Alloc>;
  /// Attempts a GraphQL default value, declining without consuming when `=` is absent.
  pub try_default_value => try_default_value_with: ParseAttempt<DefaultInputValue<C::Slice, C::Alloc>>;
  /// Parses an optional GraphQL default value: `None`, and nothing consumed, when `=` is absent.
  pub default_value => default_value_with: Option<DefaultInputValue<C::Slice, C::Alloc>>;
}

graphql_api! {
  /// Parses a committed GraphQL int value.
  ///
  /// See the [GraphQL Int Value specification](https://spec.graphql.org/draft/#sec-Int-Value).
  S, IntValue<S>, int_value, try try_int_value;

  /// Parses a committed GraphQL float value.
  ///
  /// See the [GraphQL Float Value specification](https://spec.graphql.org/draft/#sec-Float-Value).
  S, FloatValue<S>, float_value, try try_float_value;

  /// Parses a committed GraphQL string value.
  ///
  /// See the [GraphQL String Value specification](https://spec.graphql.org/draft/#sec-String-Value).
  S, StringValue<S>, string_value, try try_string_value;

  /// Parses a committed GraphQL boolean value.
  ///
  /// See the [GraphQL Boolean Value specification](https://spec.graphql.org/draft/#sec-Boolean-Value).
  S, BooleanValue<S>, boolean_value, try try_boolean_value;

  /// Parses a committed GraphQL null value.
  ///
  /// See the [GraphQL Null Value specification](https://spec.graphql.org/draft/#sec-Null-Value).
  S, NullValue<S>, null_value, try try_null_value;

  /// Parses a committed GraphQL enum value.
  ///
  /// See the [GraphQL Enum Value specification](https://spec.graphql.org/draft/#sec-Enum-Value).
  S, EnumValue<S>, enum_value, try try_enum_value;

  /// Parses a committed GraphQL variable.
  ///
  /// See the [GraphQL Variables specification](https://spec.graphql.org/draft/#sec-Language.Variables).
  S, VariableValue<S>, variable_value, try try_variable_value;

  /// Parses a committed GraphQL list value.
  ///
  /// See the [GraphQL List Value specification](https://spec.graphql.org/draft/#sec-List-Value).
  S in A, AstList<S, A>, list_value;

  /// Parses a committed GraphQL list value of constants.
  ///
  /// See the [GraphQL List Value specification](https://spec.graphql.org/draft/#sec-List-Value).
  S in A, AstConstList<S, A>, const_list_value;

  /// Parses one committed field of a GraphQL input object value.
  ///
  /// See the [GraphQL Input Object Values specification](https://spec.graphql.org/draft/#sec-Input-Object-Values).
  S in A, ObjectField<S, A>, object_field;

  /// Parses one committed field of a constant GraphQL input object value.
  ///
  /// See the [GraphQL Input Object Values specification](https://spec.graphql.org/draft/#sec-Input-Object-Values).
  S in A, ConstObjectField<S, A>, const_object_field;

  /// Parses a committed GraphQL input object value.
  ///
  /// See the [GraphQL Input Object Values specification](https://spec.graphql.org/draft/#sec-Input-Object-Values).
  S in A, AstObject<S, A>, object_value;

  /// Parses a committed GraphQL input object value of constants.
  ///
  /// See the [GraphQL Input Object Values specification](https://spec.graphql.org/draft/#sec-Input-Object-Values).
  S in A, AstConstObject<S, A>, const_object_value;

  /// Parses any committed GraphQL input value.
  ///
  /// See the [GraphQL Input Values specification](https://spec.graphql.org/draft/#sec-Input-Values).
  S in A, InputValue<S, A>, value;

  /// Parses any committed constant GraphQL input value.
  ///
  /// See the [GraphQL Input Values specification](https://spec.graphql.org/draft/#sec-Input-Values).
  S in A, ConstInputValue<S, A>, const_value;
}

impl<S, A: Allocator + Clone> DefaultInputValue<S, A> {
  /// Parses an optional GraphQL default value.
  ///
  /// The context gives what the node holds: the slice is one of its source, and the memory its
  /// allocator's.
  ///
  /// See the [GraphQL Input Value Definitions specification](https://spec.graphql.org/draft/#sec-Input-Value-Definitions).
  #[inline]
  pub fn graphql<'inp, C>(inp: &mut GraphqlInput<'inp, C>) -> PResult<'inp, Option<Self>, C>
  where
    C: GraphqlContext<'inp, Slice = S, Alloc = A>,
    S: tokora::Slice<'inp> + Clone,
  {
    default_value(inp)
  }

  /// Attempts a GraphQL default value without consuming when `=` is absent.
  ///
  /// The context gives what the node holds: the slice is one of its source, and the memory its
  /// allocator's.
  ///
  /// See the [GraphQL Input Value Definitions specification](https://spec.graphql.org/draft/#sec-Input-Value-Definitions).
  #[inline]
  pub fn try_graphql<'inp, C>(
    inp: &mut GraphqlInput<'inp, C>,
  ) -> PResult<'inp, ParseAttempt<Self>, C>
  where
    C: GraphqlContext<'inp, Slice = S, Alloc = A>,
    S: tokora::Slice<'inp> + Clone,
  {
    try_default_value(inp)
  }
}

/// The materialised-number instantiation of every production in this module, at each width its
/// `MaterializedInt` bound admits: [`i32`], which draft §3.5.1 specifies `Int` to be, and [`i64`],
/// the reading that accepts every literal the grammar admits.
///
/// A code span rather than a link because that bound is **not exported**: an out-of-crate caller
/// names the width by writing `i32` or `i64` at the call, never by naming the trait. The comment
/// on that module's import of it has the argument.
#[cfg(feature = "materialized-numbers")]
#[cfg_attr(docsrs, doc(cfg(feature = "materialized-numbers")))]
pub mod materialized;

// `pub(crate)` rather than private for one reason, and it is a correctness one:
// `IntOverflow::checked` in [`graphql::error`](crate::graphql::error) has to decide whether a
// literal really is out of range at the width a caller named, and the only honest decider is the
// reader the productions here already use. A second reader written in `error.rs` could disagree
// with this one, and the constructor's promise would then be about a function nobody calls.
pub(crate) mod numbers;

#[cfg(test)]
mod tests;
