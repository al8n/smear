//! GraphQL executable and constant directive productions.
//!
//! Singular directives diagnose their committed `@` and name phases locally.
//! Absent directive runs produce an empty, zero-width collection without consuming;
//! after an `@` they greedily parse every following directive head.
//! Associated entry points are exposed directly on the GraphQL AST directive
//! types.

use smear_lexer::{graphql::syntactic::SyntacticTokenKind as Kind, tk::PResult};
use tokora::SimpleSpan;

use super::{
  GraphqlContext, GraphqlInput,
  argument::{committed_arguments, committed_const_arguments},
  graphql_api, take, take_name,
};
use crate::{
  combinator::{list, make_room},
  graphql::{
    ast::{ConstDirective, ConstDirectives, Directive, Directives},
    error::Expectation,
  },
};

/// Parses a directive after its `@`, which `at` is.
fn directive_after_at<'inp, C: GraphqlContext<'inp>>(
  inp: &mut GraphqlInput<'inp, C>,
  at: SimpleSpan,
) -> PResult<'inp, Directive<C::Slice, C::Alloc>, C> {
  let name = take_name(inp)?;
  // The lenient `()` belongs to the directive's span and is stored as no arguments.
  let arguments = if inp.at(Kind::LParen)? {
    Some(committed_arguments(inp)?).filter(|all| !all.arguments().is_empty())
  } else {
    None
  };
  let span = SimpleSpan::new(at.start(), inp.offset());
  Ok(Directive::new(span, name, arguments))
}

/// Parses a constant directive after its `@`, which `at` is.
fn const_directive_after_at<'inp, C: GraphqlContext<'inp>>(
  inp: &mut GraphqlInput<'inp, C>,
  at: SimpleSpan,
) -> PResult<'inp, ConstDirective<C::Slice, C::Alloc>, C> {
  let name = take_name(inp)?;
  let arguments = if inp.at(Kind::LParen)? {
    Some(committed_const_arguments(inp)?).filter(|all| !all.arguments().is_empty())
  } else {
    None
  };
  let span = SimpleSpan::new(at.start(), inp.offset());
  Ok(ConstDirective::new(span, name, arguments))
}

/// The directives at the head, or `None` where none is.
#[inline]
pub(super) fn eat_directives<'inp, C: GraphqlContext<'inp>>(
  inp: &mut GraphqlInput<'inp, C>,
) -> PResult<'inp, Option<Directives<C::Slice, C::Alloc>>, C> {
  match inp.eat(Kind::At)? {
    Some(at) => directives_after_at(inp, at).map(Some),
    None => Ok(None),
  }
}

/// As [`eat_directives`], for constant ones.
#[inline]
pub(super) fn eat_const_directives<'inp, C: GraphqlContext<'inp>>(
  inp: &mut GraphqlInput<'inp, C>,
) -> PResult<'inp, Option<ConstDirectives<C::Slice, C::Alloc>>, C> {
  match inp.eat(Kind::At)? {
    Some(at) => const_directives_after_at(inp, at).map(Some),
    None => Ok(None),
  }
}

/// Parses a run of directives after its first `@`, which `at` is.
#[inline(never)]
pub(super) fn directives_after_at<'inp, C: GraphqlContext<'inp>>(
  inp: &mut GraphqlInput<'inp, C>,
  at: SimpleSpan,
) -> PResult<'inp, Directives<C::Slice, C::Alloc>, C> {
  let mut directives = list(inp);
  let mut next = Some(at);
  while let Some(at) = next {
    make_room(inp, &mut directives)?;
    directives.push(directive_after_at(inp, at)?);
    next = inp.eat(Kind::At)?;
  }
  let span = SimpleSpan::new(at.start(), inp.offset());
  Ok(Directives::new(span, directives))
}

/// Parses a run of constant directives after its first `@`, which `at` is.
#[inline(never)]
fn const_directives_after_at<'inp, C: GraphqlContext<'inp>>(
  inp: &mut GraphqlInput<'inp, C>,
  at: SimpleSpan,
) -> PResult<'inp, ConstDirectives<C::Slice, C::Alloc>, C> {
  let mut directives = list(inp);
  let mut next = Some(at);
  while let Some(at) = next {
    make_room(inp, &mut directives)?;
    directives.push(const_directive_after_at(inp, at)?);
    next = inp.eat(Kind::At)?;
  }
  let span = SimpleSpan::new(at.start(), inp.offset());
  Ok(ConstDirectives::new(span, directives))
}

/// Parses one executable GraphQL `Directive` production.
///
/// This parser is committed: it requires `@` and a directive name, then parses
/// arguments when `(` follows. An absent or explicitly empty argument collection
/// is stored as `None` on the directive node.
///
/// See the [GraphQL Directives specification](https://spec.graphql.org/draft/#sec-Language.Directives).
pub fn directive<'inp, C: GraphqlContext<'inp>>(
  inp: &mut GraphqlInput<'inp, C>,
) -> PResult<'inp, Directive<C::Slice, C::Alloc>, C> {
  let at = take(inp, Kind::At, Expectation::At)?;
  directive_after_at(inp, at)
}

/// Parses one constant GraphQL `Directive` production.
///
/// This parser has the same committed `@` and name phases as [`directive`], but
/// rejects variables inside directive arguments. Empty arguments are stored as
/// `None` on the directive node.
///
/// See the [GraphQL Directives specification](https://spec.graphql.org/draft/#sec-Language.Directives).
pub fn const_directive<'inp, C: GraphqlContext<'inp>>(
  inp: &mut GraphqlInput<'inp, C>,
) -> PResult<'inp, ConstDirective<C::Slice, C::Alloc>, C> {
  let at = take(inp, Kind::At, Expectation::At)?;
  const_directive_after_at(inp, at)
}

/// Parses an executable GraphQL `Directives` collection.
///
/// If the next token is not `@`, this parser consumes nothing and returns an
/// empty collection with a zero-width span. After `@`, every directive head is
/// committed and a malformed directive reports its phase-specific diagnostic.
///
/// See the [GraphQL Directives specification](https://spec.graphql.org/draft/#sec-Language.Directives).
pub fn directives<'inp, C: GraphqlContext<'inp>>(
  inp: &mut GraphqlInput<'inp, C>,
) -> PResult<'inp, Directives<C::Slice, C::Alloc>, C> {
  Ok(match eat_directives(inp)? {
    Some(directives) => directives,
    None => Directives::new(inp.since(inp.offset()), list(inp)),
  })
}

/// Parses a constant GraphQL `Directives` collection.
///
/// If the next token is not `@`, this parser consumes nothing and returns an
/// empty collection with a zero-width span. After `@`, every directive head is
/// committed, and argument values reject variables.
///
/// See the [GraphQL Directives specification](https://spec.graphql.org/draft/#sec-Language.Directives).
pub fn const_directives<'inp, C: GraphqlContext<'inp>>(
  inp: &mut GraphqlInput<'inp, C>,
) -> PResult<'inp, ConstDirectives<C::Slice, C::Alloc>, C> {
  Ok(match eat_const_directives(inp)? {
    Some(directives) => directives,
    None => ConstDirectives::new(inp.since(inp.offset()), list(inp)),
  })
}

graphql_api! {
  /// Parses one committed executable GraphQL directive.
  ///
  /// See [`directive`] and the [GraphQL Directives specification](https://spec.graphql.org/draft/#sec-Language.Directives).
  S in A, Directive<S, A>, directive;

  /// Parses one committed constant GraphQL directive.
  ///
  /// See [`const_directive`] and the [GraphQL Directives specification](https://spec.graphql.org/draft/#sec-Language.Directives).
  S in A, ConstDirective<S, A>, const_directive;

  /// Parses executable GraphQL directives, returning an empty zero-width collection
  /// without consuming when `@` is absent.
  ///
  /// See [`directives`] and the [GraphQL Directives specification](https://spec.graphql.org/draft/#sec-Language.Directives).
  S in A, Directives<S, A>, directives;

  /// Parses constant GraphQL directives, returning an empty zero-width collection
  /// without consuming when `@` is absent.
  ///
  /// See [`const_directives`] and the [GraphQL Directives specification](https://spec.graphql.org/draft/#sec-Language.Directives).
  S in A, ConstDirectives<S, A>, const_directives;
}

#[cfg(test)]
mod tests;
