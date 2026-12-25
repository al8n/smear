//! GraphQL selection productions: fields, fragment spreads, inline fragments and the sets that hold
//! them.
//!
//! A selection's first token says what it is, and what may follow a field is told by the token that
//! does. A rejected head stays for the caller. An empty set is refused at its `}`.

use smear_lexer::{
  graphql::syntactic::SyntacticTokenKind as Kind,
  keywords::On,
  tk::{PResult, ParseAttempt},
};
use tokora::{SimpleSpan, punct::Brace};

use super::{
  GraphqlContext, GraphqlInput, argument::committed_arguments, directive::eat_directives,
  fragment_name, graphql_api, refuse_empty, take, take_name, unexpected,
};
use crate::{
  combinator::{Enclosed, enclosed},
  graphql::{
    ast::{
      Alias, Field, FragmentName, FragmentSpread, InlineFragment, Selection, SelectionSet,
      TypeCondition,
    },
    error::Expectation,
  },
  value::Nested,
};

/// Takes `on` if the head is that name.
#[inline]
fn eat_on<'inp, C: GraphqlContext<'inp>>(
  inp: &mut GraphqlInput<'inp, C>,
) -> PResult<'inp, Option<On>, C> {
  Ok(match inp.head()? {
    Some(head) if head.kind() == Kind::Identifier && head.text().as_ref() == b"on" => {
      Some(On::new(inp.take()))
    }
    _ => None,
  })
}

/// Parses the committed name tail of a type condition after `on` is consumed.
#[inline]
fn type_condition_after_on<'inp, C: GraphqlContext<'inp>>(
  inp: &mut GraphqlInput<'inp, C>,
  on: On,
) -> PResult<'inp, TypeCondition<C::Slice>, C> {
  let name = take_name(inp)?;
  let span = SimpleSpan::new(on.span().start(), name.span().end());
  Ok(TypeCondition::new(span, name))
}

/// Parses a committed GraphQL type condition (`on NamedType`).
///
/// The name phase accepts `on` itself, as `NamedType` has no fragment-name
/// exclusion.
///
/// See the [GraphQL Type Condition specification](https://spec.graphql.org/draft/#TypeCondition).
pub fn type_condition<'inp, C: GraphqlContext<'inp>>(
  inp: &mut GraphqlInput<'inp, C>,
) -> PResult<'inp, TypeCondition<C::Slice>, C> {
  match eat_on(inp)? {
    Some(on) => type_condition_after_on(inp, on),
    None => Err(unexpected(inp, Expectation::Keyword("on"))),
  }
}

/// Attempts a GraphQL type condition (`on NamedType`).
///
/// Declines without consuming unless the first token is `on`. Once `on` is
/// present, parsing commits to the named type.
///
/// See the [GraphQL Type Condition specification](https://spec.graphql.org/draft/#TypeCondition).
pub fn try_type_condition<'inp, C: GraphqlContext<'inp>>(
  inp: &mut GraphqlInput<'inp, C>,
) -> PResult<'inp, ParseAttempt<TypeCondition<C::Slice>>, C> {
  match eat_on(inp)? {
    Some(on) => type_condition_after_on(inp, on).map(ParseAttempt::Accept),
    None => Ok(ParseAttempt::Decline),
  }
}

/// Parses a GraphQL field (`Alias? Name Arguments? Directives? SelectionSet?`).
///
/// The first name becomes an alias only after a committed `:`; the second name
/// is then required and receives a local `name` diagnostic if it is absent.
/// Empty arguments and directive collections are represented by `None` on the
/// field node.
///
/// See the [GraphQL Field specification](https://spec.graphql.org/draft/#Field).
#[inline]
pub fn field<'inp, C: GraphqlContext<'inp>>(
  inp: &mut GraphqlInput<'inp, C>,
) -> PResult<'inp, Field<C::Slice>, C> {
  let first = take_name(inp)?;
  let start = first.span().start();
  let (alias, name) = match inp.eat(Kind::Colon)? {
    Some(colon) => {
      let alias = Alias::new(SimpleSpan::new(start, colon.end()), first);
      (Some(alias), take_name(inp)?)
    }
    None => (None, first),
  };
  let arguments = if inp.at(Kind::LParen)? {
    // The lenient `()` belongs to the field's span and is stored as no arguments.
    Some(committed_arguments(inp)?).filter(|all| !all.arguments().is_empty())
  } else {
    None
  };
  let directives = eat_directives(inp)?;
  let selection_set = if inp.at(Kind::LBrace)? {
    Some(selection_set(inp)?)
  } else {
    None
  };
  Ok(Field::new(
    SimpleSpan::new(start, inp.offset()),
    alias,
    name,
    arguments,
    directives,
    selection_set,
  ))
}

/// Parses what follows a `...`, whose span is `spread`: a fragment's name, or an inline fragment.
#[inline(never)]
fn selection_after_spread<'inp, C: GraphqlContext<'inp>>(
  inp: &mut GraphqlInput<'inp, C>,
  spread: SimpleSpan,
) -> PResult<'inp, Selection<C::Slice>, C> {
  match inp.peek()? {
    Some(Kind::Identifier) => {}
    Some(Kind::At | Kind::LBrace) => {
      return inline_fragment_after(inp, spread, None).map(Selection::InlineFragment);
    }
    _ => return Err(unexpected(inp, Expectation::FragmentName)),
  }
  let span = inp.take();
  let text = inp.text(&span);
  if text.as_ref() == b"on" {
    let condition = type_condition_after_on(inp, On::new(span))?;
    return inline_fragment_after(inp, spread, Some(condition)).map(Selection::InlineFragment);
  }
  let name = FragmentName::new(span, text);
  fragment_spread_after_name(inp, spread, name).map(Selection::FragmentSpread)
}

#[inline]
fn fragment_spread_after_name<'inp, C: GraphqlContext<'inp>>(
  inp: &mut GraphqlInput<'inp, C>,
  spread: SimpleSpan,
  name: FragmentName<C::Slice>,
) -> PResult<'inp, FragmentSpread<C::Slice>, C> {
  let directives = eat_directives(inp)?;
  let span = SimpleSpan::new(spread.start(), inp.offset());
  Ok(FragmentSpread::new(span, name, directives))
}

/// Finishes an inline fragment behind its type condition, if it has one.
///
/// The `{` is confirmed before the selection set is entered. Under an emitter that goes on, a set
/// tells of a wrong opener and then reads members anyway, and a member may be another inline
/// fragment, so `{ ... on Q ... on Q …` would recurse once per fragment with no brace opened for the
/// nesting limit to count. The end of the source is left to the set, which reads no member there and
/// reports an end of input rather than an expected `{`.
#[inline]
fn inline_fragment_after<'inp, C: GraphqlContext<'inp>>(
  inp: &mut GraphqlInput<'inp, C>,
  spread: SimpleSpan,
  condition: Option<TypeCondition<C::Slice>>,
) -> PResult<'inp, InlineFragment<C::Slice>, C> {
  let directives = eat_directives(inp)?;
  if !matches!(inp.peek()?, Some(Kind::LBrace) | None) {
    return Err(unexpected(inp, Expectation::LBrace));
  }
  let set = selection_set(inp)?;
  let span = SimpleSpan::new(spread.start(), set.span().end());
  Ok(InlineFragment::new(span, condition, directives, set))
}

/// Parses a GraphQL selection — a field, fragment spread, or inline fragment.
///
/// The first token says which of the three it is, and one that begins none is
/// left available for a parent recovery boundary.
///
/// See the [GraphQL Selection specification](https://spec.graphql.org/draft/#Selection).
#[inline]
pub fn selection<'inp, C: GraphqlContext<'inp>>(
  inp: &mut GraphqlInput<'inp, C>,
) -> PResult<'inp, Selection<C::Slice>, C> {
  match inp.peek()? {
    Some(Kind::Identifier) => field(inp).map(Selection::Field),
    Some(Kind::Spread) => {
      let spread = inp.take();
      selection_after_spread(inp, spread)
    }
    _ => Err(unexpected(inp, Expectation::Selection)),
  }
}

/// Parses a committed named GraphQL fragment spread (`... FragmentName Directives?`).
///
/// Empty directives are represented by `None` on the AST node.
///
/// See the [GraphQL Fragment Spread specification](https://spec.graphql.org/draft/#FragmentSpread).
pub fn fragment_spread<'inp, C: GraphqlContext<'inp>>(
  inp: &mut GraphqlInput<'inp, C>,
) -> PResult<'inp, FragmentSpread<C::Slice>, C> {
  let spread = take(inp, Kind::Spread, Expectation::Spread)?;
  let name = fragment_name(inp)?;
  fragment_spread_after_name(inp, spread, name)
}

/// Parses a committed GraphQL inline fragment (`... TypeCondition? Directives? SelectionSet`).
///
/// See the [GraphQL Inline Fragment specification](https://spec.graphql.org/draft/#InlineFragment).
pub fn inline_fragment<'inp, C: GraphqlContext<'inp>>(
  inp: &mut GraphqlInput<'inp, C>,
) -> PResult<'inp, InlineFragment<C::Slice>, C> {
  let spread = take(inp, Kind::Spread, Expectation::Spread)?;
  let condition = match eat_on(inp)? {
    Some(on) => Some(type_condition_after_on(inp, on)?),
    None => None,
  };
  inline_fragment_after(inp, spread, condition)
}

/// Parses a nonempty GraphQL selection set (`{ Selection+ }`).
///
/// An empty `{}` is refused at its `}` against [`Expectation::Selection`],
/// matching the lossless layer. A `{` that nothing closes is reported as
/// `Unclosed`.
///
/// See the [GraphQL Selection Sets specification](https://spec.graphql.org/draft/#SelectionSet).
#[inline(never)]
pub fn selection_set<'inp, C: GraphqlContext<'inp>>(
  inp: &mut GraphqlInput<'inp, C>,
) -> PResult<'inp, SelectionSet<C::Slice>, C> {
  let Enclosed {
    span,
    elements,
    closer,
  } = enclosed::<C, Brace, _>(inp, |_| true, selection)?;
  if elements.is_empty() {
    refuse_empty::<C, Brace>(inp, closer, Expectation::Selection)?;
  }
  Ok(SelectionSet::new(span, Nested::new(elements)))
}

graphql_api! {
  /// Parses a committed GraphQL field.
  ///
  /// See the [GraphQL Field specification](https://spec.graphql.org/draft/#Field).
  S, Field<S>, field;

  /// Parses a committed GraphQL type condition (`on NamedType`).
  ///
  /// See the [GraphQL Type Condition specification](https://spec.graphql.org/draft/#TypeCondition).
  S, TypeCondition<S>, type_condition, try try_type_condition;

  /// Parses a committed named GraphQL fragment spread.
  ///
  /// See the [GraphQL Fragment Spread specification](https://spec.graphql.org/draft/#FragmentSpread).
  S, FragmentSpread<S>, fragment_spread;

  /// Parses a committed GraphQL inline fragment.
  ///
  /// See the [GraphQL Inline Fragment specification](https://spec.graphql.org/draft/#InlineFragment).
  S, InlineFragment<S>, inline_fragment;

  /// Parses one committed GraphQL selection.
  ///
  /// See the [GraphQL Selection specification](https://spec.graphql.org/draft/#Selection).
  S, Selection<S>, selection;

  /// Parses a nonempty GraphQL selection set.
  ///
  /// See the [GraphQL Selection Sets specification](https://spec.graphql.org/draft/#SelectionSet).
  S, SelectionSet<S>, selection_set;
}

#[cfg(test)]
mod tests;
