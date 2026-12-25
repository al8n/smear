//! Shared helpers for SDL definition parsers.

use super::*;

/// Parses the elements between the marks of `D`, one at least. None is refused at the mark that
/// closes, where `expected` is wanted.
#[inline(always)]
pub(super) fn nonempty<'inp, C, D, T>(
  inp: &mut GraphqlInput<'inp, C>,
  expected: Expectation,
  mut element: impl FnMut(&mut GraphqlInput<'inp, C>) -> PResult<'inp, T, C>,
) -> PResult<'inp, (SimpleSpan, Vec<T, C::Alloc>), C>
where
  C: GraphqlContext<'inp>,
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

/// Parses a list of names, which may begin with `mark` and has one between any two.
#[inline]
pub(super) fn names<'inp, C: GraphqlContext<'inp>>(
  inp: &mut GraphqlInput<'inp, C>,
  mark: Kind,
) -> PResult<'inp, Vec<Name<C::Slice>, C::Alloc>, C> {
  inp.eat(mark)?;
  let mut names = list(inp);
  loop {
    make_room(inp, &mut names)?;
    names.push(take_name(inp)?);
    if inp.eat(mark)?.is_none() {
      return Ok(names);
    }
  }
}

/// `Some` of what `production` parses if the head is a token of `kind`. If not, nothing is
/// consumed.
#[inline(always)]
pub(super) fn optional<'inp, C: GraphqlContext<'inp>, T>(
  inp: &mut GraphqlInput<'inp, C>,
  kind: Kind,
  production: impl FnOnce(&mut GraphqlInput<'inp, C>) -> PResult<'inp, T, C>,
) -> PResult<'inp, Option<T>, C> {
  if inp.at(kind)? {
    production(inp).map(Some)
  } else {
    Ok(None)
  }
}
