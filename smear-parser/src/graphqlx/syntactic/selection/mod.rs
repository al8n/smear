//! GraphQLx selection productions.
//!
//! A selection's first token says whether it is a field or begins with a spread, and the token behind
//! a spread whether that is a named spread, a typed inline fragment, or an untyped one. What may
//! follow a field is told by the token that does.

use smear_lexer::{
  graphqlx::{ContextualKeyword, syntactic::SyntacticTokenKind as Kind},
  tk::{PResult, ParseAttempt},
};
use tokora::{SimpleSpan, punct::Brace};

use super::{
  GraphqlxContext, GraphqlxInput,
  argument::committed_arguments,
  directive::{directives_after_at, eat_directives},
  eat_keyword,
  generic::{relative_type_path, type_path},
  graphqlx_api, leading_path_separator, name_at_head, peek_keyword, refuse_empty, refuse_leaf,
  take, take_keyword, take_name, unexpected,
};
use crate::{
  combinator::{Enclosed, enclosed},
  graphqlx::{
    ast::{
      Alias, Field, FragmentSpread, InlineFragment, Name, Selection, SelectionSet, TypeCondition,
      TypePath,
    },
    error::Expectation,
  },
  value::Nested,
};

/// Parses the type path of a type condition whose `on` is `on`.
#[inline]
fn type_condition_after_on<'inp, C: GraphqlxContext<'inp>>(
  inp: &mut GraphqlxInput<'inp, C>,
  on: SimpleSpan,
) -> PResult<'inp, TypeCondition<C::Slice, SimpleSpan, C::Alloc>, C> {
  let path = type_path(inp)?;
  Ok(TypeCondition::new(inp.since(on.start()), path))
}

/// Parses a committed GraphQLx type condition (`on TypePath`).
///
/// GraphQLx extends the standard named-type position with a qualified,
/// generic-capable [`TypePath`].
///
/// See the [GraphQL Type Condition specification](https://spec.graphql.org/draft/#TypeCondition).
pub fn type_condition<'inp, C: GraphqlxContext<'inp>>(
  inp: &mut GraphqlxInput<'inp, C>,
) -> PResult<'inp, TypeCondition<C::Slice, SimpleSpan, C::Alloc>, C> {
  let on = take_keyword(inp, ContextualKeyword::On)?;
  type_condition_after_on(inp, on)
}

/// Attempts a GraphQLx type condition without consuming a non-`on` head.
///
/// Once `on` is consumed, parsing commits to the GraphQLx [`TypePath`]
/// extension of the standard type-condition grammar.
///
/// See the [GraphQL Type Condition specification](https://spec.graphql.org/draft/#TypeCondition).
pub fn try_type_condition<'inp, C: GraphqlxContext<'inp>>(
  inp: &mut GraphqlxInput<'inp, C>,
) -> PResult<'inp, ParseAttempt<TypeCondition<C::Slice, SimpleSpan, C::Alloc>>, C> {
  match eat_keyword(inp, ContextualKeyword::On)? {
    Some(on) => type_condition_after_on(inp, on).map(ParseAttempt::Accept),
    None => Ok(ParseAttempt::Decline),
  }
}

/// Parses a GraphQLx field (`Alias? Name Arguments? Directives? SelectionSet?`).
///
/// The field structure follows GraphQL; nested arguments, directives, and
/// selection sets use their GraphQLx productions.
///
/// See the [GraphQL Field specification](https://spec.graphql.org/draft/#Field).
pub fn field<'inp, C: GraphqlxContext<'inp>>(
  inp: &mut GraphqlxInput<'inp, C>,
) -> PResult<'inp, Field<C::Slice, SimpleSpan, C::Alloc>, C> {
  let first = take_name(inp)?;
  field_after_name(inp, first, |field| field)
}

// A node of a selection set is large, and a set holds most of what a query is made of. So these
// productions hand it to `put` where it is made: a `Result` of it, and a match whose arms each give
// one, would copy it once more for each.

/// Parses a field behind its first name, and hands it to `put`.
///
/// Most fields are a name, with a selection set or without. For those the parts that are not there are
/// constants where the node is made. As variables each would be moved there whole, the word that says
/// so among others that were never written, and the processor waits for that word before it moves it.
#[inline(always)]
fn field_after_name<'inp, C: GraphqlxContext<'inp>, T>(
  inp: &mut GraphqlxInput<'inp, C>,
  first: Name<C::Slice>,
  put: impl FnOnce(Field<C::Slice, SimpleSpan, C::Alloc>) -> T,
) -> PResult<'inp, T, C> {
  let start = first.span().start();
  match inp.peek()? {
    Some(Kind::Colon | Kind::LParen | Kind::At) => {}
    Some(Kind::LBrace) => {
      let set = selection_set(inp)?;
      let span = SimpleSpan::new(start, inp.offset());
      return Ok(put(Field::new(span, None, first, None, None, Some(set))));
    }
    _ => {
      let span = *first.span();
      return Ok(put(Field::new(span, None, first, None, None, None)));
    }
  }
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
  let directives = match inp.eat(Kind::At)? {
    Some(at) => Some(directives_after_at(inp, at)?),
    None => None,
  };
  let selection_set = if inp.at(Kind::LBrace)? {
    Some(selection_set(inp)?)
  } else {
    None
  };
  let span = SimpleSpan::new(start, inp.offset());
  Ok(put(Field::new(
    span,
    alias,
    name,
    arguments,
    directives,
    selection_set,
  )))
}

/// Parses what follows a `...`, whose span is `spread`: a fragment's path, or an inline fragment. It
/// hands the selection to `put`.
#[inline(never)]
fn selection_after_spread<'inp, C: GraphqlxContext<'inp>, T>(
  inp: &mut GraphqlxInput<'inp, C>,
  spread: SimpleSpan,
  put: impl FnOnce(Selection<C::Slice, SimpleSpan, C::Alloc>) -> T,
) -> PResult<'inp, T, C> {
  let path = match inp.peek()? {
    Some(Kind::Identifier) => {
      let span = inp.take();
      let text = inp.text(&span);
      if text.as_ref() == b"on" {
        let condition = type_condition_after_on(inp, span)?;
        let fragment = inline_fragment_after(inp, spread, Some(condition))?;
        return Ok(put(Selection::InlineFragment(fragment)));
      }
      relative_type_path(inp, Name::new(span, text))?
    }
    // A rooted spread target. Only a relative path's first segment can be the `on` that would
    // open an inline fragment instead, so `...^::on` is a spread.
    Some(Kind::Tilde | Kind::DotDot | Kind::Caret) => type_path(inp)?,
    Some(Kind::PathSeparator) => return Err(leading_path_separator(inp)),
    Some(Kind::At | Kind::LBrace) => {
      let fragment = inline_fragment_after(inp, spread, None)?;
      return Ok(put(Selection::InlineFragment(fragment)));
    }
    _ => return Err(unexpected(inp, Expectation::Path)),
  };
  let spread = fragment_spread_after_path(inp, spread, path)?;
  Ok(put(Selection::FragmentSpread(spread)))
}

#[inline]
fn fragment_spread_after_path<'inp, C: GraphqlxContext<'inp>>(
  inp: &mut GraphqlxInput<'inp, C>,
  spread: SimpleSpan,
  path: TypePath<C::Slice, SimpleSpan, C::Alloc>,
) -> PResult<'inp, FragmentSpread<C::Slice, SimpleSpan, C::Alloc>, C> {
  let directives = eat_directives(inp)?;
  Ok(FragmentSpread::new(
    inp.since(spread.start()),
    path,
    directives,
  ))
}

/// Finishes an inline fragment behind its type condition, if it has one.
///
/// The `{` is confirmed before the selection set is entered, for the reason GraphQL's twin
/// records: under an emitter that goes on, a set tells of a wrong opener and then reads
/// members anyway, so `{ ... on Q ... on Q …` would recurse once per fragment with no brace opened
/// for the nesting limit to count. The end of input is left to the set.
#[inline]
fn inline_fragment_after<'inp, C: GraphqlxContext<'inp>>(
  inp: &mut GraphqlxInput<'inp, C>,
  spread: SimpleSpan,
  condition: Option<TypeCondition<C::Slice, SimpleSpan, C::Alloc>>,
) -> PResult<'inp, InlineFragment<C::Slice, SimpleSpan, C::Alloc>, C> {
  let directives = eat_directives(inp)?;
  if !matches!(inp.peek()?, Some(Kind::LBrace) | None) {
    return Err(unexpected(inp, Expectation::LBrace));
  }
  let set = selection_set(inp)?;
  let span = SimpleSpan::new(spread.start(), set.span().end());
  Ok(InlineFragment::new(span, condition, directives, set))
}

/// Parses the selection that begins at the head, a token of `kind`, and hands it to `put`.
#[inline(always)]
fn selection_at<'inp, C: GraphqlxContext<'inp>, T>(
  inp: &mut GraphqlxInput<'inp, C>,
  kind: Kind,
  put: impl FnOnce(Selection<C::Slice, SimpleSpan, C::Alloc>) -> T,
) -> PResult<'inp, T, C> {
  match kind {
    Kind::Identifier => {
      let name = name_at_head(inp);
      field_after_name(inp, name, |field| put(Selection::Field(field)))
    }
    Kind::Spread => {
      let spread = inp.take();
      selection_after_spread(inp, spread, put)
    }
    _ => Err(unexpected(inp, Expectation::Name)),
  }
}

/// Parses a GraphQLx field, named fragment spread, or inline fragment.
///
/// The first token says which of the three it is. GraphQLx
/// fragment branches additionally support qualified and generic type paths.
///
/// See the [GraphQL Selection specification](https://spec.graphql.org/draft/#Selection).
#[inline]
pub fn selection<'inp, C: GraphqlxContext<'inp>>(
  inp: &mut GraphqlxInput<'inp, C>,
) -> PResult<'inp, Selection<C::Slice, SimpleSpan, C::Alloc>, C> {
  match inp.peek()? {
    Some(kind) => selection_at(inp, kind, |selection| selection),
    None => Err(unexpected(inp, Expectation::Name)),
  }
}

/// Parses a committed GraphQLx named fragment spread.
///
/// GraphQLx extends the fragment-name position to a qualified,
/// generic-capable [`TypePath`].
///
/// See the [GraphQL Fragment Spread specification](https://spec.graphql.org/draft/#FragmentSpread).
pub fn fragment_spread<'inp, C: GraphqlxContext<'inp>>(
  inp: &mut GraphqlxInput<'inp, C>,
) -> PResult<'inp, FragmentSpread<C::Slice, SimpleSpan, C::Alloc>, C> {
  let spread = take(inp, Kind::Spread, Expectation::Spread)?;
  if peek_keyword(inp)? == Some(ContextualKeyword::On) {
    return Err(refuse_leaf(inp, Expectation::Path));
  }
  let path = match inp.peek()? {
    Some(Kind::Identifier | Kind::Tilde | Kind::DotDot | Kind::Caret | Kind::PathSeparator) => {
      type_path(inp)?
    }
    _ => return Err(refuse_leaf(inp, Expectation::Path)),
  };
  fragment_spread_after_path(inp, spread, path)
}

/// Parses a committed GraphQLx inline fragment.
///
/// Its optional type condition uses GraphQLx [`TypePath`] syntax rather
/// than only the standard named type.
///
/// See the [GraphQL Inline Fragment specification](https://spec.graphql.org/draft/#InlineFragment).
pub fn inline_fragment<'inp, C: GraphqlxContext<'inp>>(
  inp: &mut GraphqlxInput<'inp, C>,
) -> PResult<'inp, InlineFragment<C::Slice, SimpleSpan, C::Alloc>, C> {
  let spread = take(inp, Kind::Spread, Expectation::Spread)?;
  let condition = match eat_keyword(inp, ContextualKeyword::On)? {
    Some(on) => Some(type_condition_after_on(inp, on)?),
    None => None,
  };
  inline_fragment_after(inp, spread, condition)
}

/// Parses a nonempty GraphQLx selection set (`{ Selection+ }`).
///
/// An empty `{}` is refused at its `}` against a name, matching the lossless layer. A `{` that
/// nothing closes is reported as `Unclosed`.
///
/// See the [GraphQL Selection Sets specification](https://spec.graphql.org/draft/#SelectionSet).
#[inline(never)]
pub fn selection_set<'inp, C: GraphqlxContext<'inp>>(
  inp: &mut GraphqlxInput<'inp, C>,
) -> PResult<'inp, SelectionSet<C::Slice, SimpleSpan, C::Alloc>, C> {
  let Enclosed {
    span,
    elements,
    closer,
  } = enclosed::<C, Brace, _>(inp, |inp, kind, selections| {
    selection_at(inp, kind, |selection| selections.push(selection))?;
    Ok(true)
  })?;
  if elements.is_empty() {
    refuse_empty::<C, Brace>(inp, closer, Expectation::Name)?;
  }
  Ok(SelectionSet::new(span, Nested::new(elements)))
}

graphqlx_api! {
  /// Parses a committed GraphQLx field.
  ///
  /// See the [GraphQL Field specification](https://spec.graphql.org/draft/#Field).
  S in A, Field<S, SimpleSpan, A>, field;

  /// Parses a committed GraphQLx type condition.
  ///
  /// GraphQLx accepts a qualified, generic-capable type path after `on`.
  ///
  /// See the [GraphQL Type Condition specification](https://spec.graphql.org/draft/#TypeCondition).
  S in A, TypeCondition<S, SimpleSpan, A>, type_condition, try try_type_condition;

  /// Parses a committed GraphQLx fragment spread.
  ///
  /// GraphQLx permits a qualified, generic-capable fragment type path.
  ///
  /// See the [GraphQL Fragment Spread specification](https://spec.graphql.org/draft/#FragmentSpread).
  S in A, FragmentSpread<S, SimpleSpan, A>, fragment_spread;

  /// Parses a committed GraphQLx inline fragment.
  ///
  /// See the [GraphQL Inline Fragment specification](https://spec.graphql.org/draft/#InlineFragment).
  S in A, InlineFragment<S, SimpleSpan, A>, inline_fragment;

  /// Parses a committed GraphQLx selection.
  ///
  /// See the [GraphQL Selection specification](https://spec.graphql.org/draft/#Selection).
  S in A, Selection<S, SimpleSpan, A>, selection;

  /// Parses a nonempty GraphQLx selection set.
  ///
  /// See the [GraphQL Selection Sets specification](https://spec.graphql.org/draft/#SelectionSet).
  S in A, SelectionSet<S, SimpleSpan, A>, selection_set;
}

#[cfg(test)]
mod tests;
