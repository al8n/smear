//! Shared helpers for GraphQLx SDL definition parsers.

use super::*;

/// Parses a nonempty list between the marks of `D`. `expected` is what an empty one is refused
/// against, at the mark that closes it.
#[inline(always)]
pub(super) fn nonempty<'inp, C, D, T>(
  inp: &mut GraphqlxInput<'inp, C>,
  expected: Expectation,
  mut element: impl FnMut(&mut GraphqlxInput<'inp, C>) -> PResult<'inp, T, C>,
) -> PResult<'inp, (SimpleSpan, Vec<T, C::Alloc>), C>
where
  C: GraphqlxContext<'inp>,
  D: Pair<'inp, SyntacticToken<C::Slice>>,
{
  let Enclosed {
    span,
    elements,
    closer,
  } = enclosed::<C, D, _>(inp, |inp, _, elements| {
    elements.push(element(inp)?);
    Ok(true)
  })?;
  if elements.is_empty() {
    refuse_empty::<C, D>(inp, closer, expected)?;
  }
  Ok((span, elements))
}

/// What `production` gives where the head is of `kind`, and `None` where it is not.
#[inline(always)]
pub(super) fn optional<'inp, C: GraphqlxContext<'inp>, T>(
  inp: &mut GraphqlxInput<'inp, C>,
  kind: Kind,
  production: impl FnOnce(&mut GraphqlxInput<'inp, C>) -> PResult<'inp, T, C>,
) -> PResult<'inp, Option<T>, C> {
  if inp.at(kind)? {
    production(inp).map(Some)
  } else {
    Ok(None)
  }
}

/// Parses the optional body of a definition at `place`, which `body` reads from its `{`, with the
/// optional `where` clause in front of it. Behind a clause the body must follow.
#[inline]
pub(super) fn constrained_body<'inp, C, T>(
  inp: &mut GraphqlxInput<'inp, C>,
  place: Place,
  body: impl FnOnce(&mut GraphqlxInput<'inp, C>) -> PResult<'inp, T, C>,
) -> PResult<'inp, Option<Constrained<T, WhereClause<C::Slice, SimpleSpan, C::Alloc>>>, C>
where
  C: GraphqlxContext<'inp>,
  T: AsSpan<SimpleSpan>,
{
  let where_clause = eat_where_clause(inp, place)?;
  if !inp.at(Kind::LBrace)? {
    return match where_clause {
      Some(_) => Err(unexpected(inp, Expectation::LBrace)),
      None => Ok(None),
    };
  }
  let body = body(inp)?;
  let span = match &where_clause {
    Some(clause) => SimpleSpan::new(clause.span().start(), body.as_span().end()),
    None => *body.as_span(),
  };
  Ok(Some(Constrained::new(span, where_clause, body)))
}

/// A definition's default behind its `=`, which `equal` is: the value at the end of an item at
/// `place`, which no typed object stands at the top of, and the refusal of what goes on with an
/// expression behind it, against the block it offers. The default spans from its `=` to its value's
/// end.
#[inline]
pub(super) fn default_after_equal<'inp, C: GraphqlxContext<'inp>>(
  inp: &mut GraphqlxInput<'inp, C>,
  equal: SimpleSpan,
  place: Place,
) -> PResult<'inp, DefaultInputValue<C::Slice, SimpleSpan, C::Alloc>, C> {
  let value = schema_item_value_at(inp, place)?;
  refuse_expression_after(inp)?;
  Ok(DefaultInputValue::new(inp.since(equal.start()), value))
}

/// The default a scalar, an enum, an interface or a union may write after its last part, or `None`
/// where no `=` is.
#[inline]
pub(super) fn eat_definition_default<'inp, C: GraphqlxContext<'inp>>(
  inp: &mut GraphqlxInput<'inp, C>,
  place: Place,
) -> PResult<'inp, Option<Box<DefaultInputValue<C::Slice, SimpleSpan, C::Alloc>, C::Alloc>>, C> {
  /// Out of line, so that a definition with no default holds none of this in its frame.
  #[inline(never)]
  fn boxed_default<'inp, C: GraphqlxContext<'inp>>(
    inp: &mut GraphqlxInput<'inp, C>,
    equal: SimpleSpan,
    place: Place,
  ) -> PResult<'inp, Box<DefaultInputValue<C::Slice, SimpleSpan, C::Alloc>, C::Alloc>, C> {
    let default = default_after_equal(inp, equal, place)?;
    inp.boxed(default)
  }

  match inp.eat(Kind::Equal)? {
    Some(equal) => boxed_default(inp, equal, place).map(Some),
    None => Ok(None),
  }
}

/// After an object's or an input object's body, or where it has none: an `=` there is refused,
/// against the next item, since the default of either is derived from its fields.
#[inline]
pub(super) fn refuse_derived_default<'inp, C: GraphqlxContext<'inp>>(
  inp: &mut GraphqlxInput<'inp, C>,
) -> PResult<'inp, (), C> {
  if inp.at(Kind::Equal)? {
    Err(unexpected(inp, Expectation::DerivedDefault))
  } else {
    Ok(())
  }
}
