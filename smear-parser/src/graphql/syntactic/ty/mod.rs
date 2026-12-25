//! GraphQL type-reference productions over the concrete syntactic lexer.
//!
//! Consumers can parse through the free [`ty`] parser or
//! [`Type::graphql`]. A trailing `!` is folded into the selected node's `required` flag.
//!
//! See the [GraphQL Type References specification](https://spec.graphql.org/draft/#sec-Type-References).

use smear_lexer::{graphql::syntactic::SyntacticTokenKind as Kind, tk::PResult};
use tokora::{SimpleSpan, punct::Bracket};

use super::{GraphqlContext, GraphqlInput, graphql_api, unexpected};
use crate::{
  combinator::{nest, not_closed},
  graphql::{
    ast::{ListType, Name, NamedType, Type},
    error::Expectation,
  },
};

/// Parses a committed GraphQL type reference.
///
/// The parser accepts named and recursively nested list types, folding a trailing
/// `!` into the selected node's required flag. An absent or invalid head is an
/// error expecting a type reference.
///
/// See the [GraphQL Type References specification](https://spec.graphql.org/draft/#sec-Type-References).
pub fn ty<'inp, C: GraphqlContext<'inp>>(
  inp: &mut GraphqlInput<'inp, C>,
) -> PResult<'inp, Type<Name<C::Slice>, C::Alloc>, C> {
  match inp.peek()? {
    Some(Kind::Identifier) => {
      let span = inp.take();
      let name = Name::new(span, inp.text(&span));
      let required = inp.eat(Kind::Bang)?.is_some();
      let span = SimpleSpan::new(span.start(), inp.offset());
      Ok(Type::Name(NamedType::new(span, name, required)))
    }
    Some(Kind::LBracket) => list_type(inp),
    _ => Err(unexpected(inp, Expectation::Type)),
  }
}

/// Parses the list type whose `[` is the head.
#[inline(never)]
fn list_type<'inp, C: GraphqlContext<'inp>>(
  inp: &mut GraphqlInput<'inp, C>,
) -> PResult<'inp, Type<Name<C::Slice>, C::Alloc>, C> {
  let open = inp.take();
  let inner = ty(inp)?;
  if inp.eat(Kind::RBracket)?.is_none() {
    not_closed::<C, Bracket>(inp, open)?;
  }
  let required = inp.eat(Kind::Bang)?.is_some();
  let span = SimpleSpan::new(open.start(), inp.offset());
  let list = ListType::new(span, inner, required);
  nest(inp, list).map(Type::List)
}

graphql_api! {
  /// Parses a committed GraphQL type reference.
  ///
  /// This parser accepts named and recursively nested list types and folds a
  /// trailing `!` into the selected node's required flag.
  ///
  /// See the [GraphQL Type References specification](https://spec.graphql.org/draft/#sec-Type-References).
  S in A, Type<Name<S>, A>, ty;
}

#[cfg(test)]
mod tests;
