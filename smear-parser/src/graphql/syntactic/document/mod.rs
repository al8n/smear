//! Full GraphQL document productions.
//!
//! This root layer combines executable definitions with SDL definitions and
//! extensions. A definition's keyword is read once before its committed tail. The
//! query shorthand leaves its `{` to the selection set, which owns what is wrong
//! with one.

use smear_lexer::{
  graphql::{ContextualKeyword, syntactic::SyntacticTokenKind as Kind},
  keywords::Fragment,
};
use tokora::PResult;

use super::{
  GraphqlContext, GraphqlInput,
  definition::{eat_type_system_definition, type_system_extension_after_extend},
  executable::{fragment_after_keyword, named_operation_after_keyword},
  graphql_api, peek_keyword, refuse_empty_document,
  selection::selection_set,
  unexpected,
  value::eat_string,
};
use crate::{
  combinator::{list, make_room},
  graphql::{
    ast::{
      Definition, DefinitionOrExtension, Described, DescribedDefinition, Document,
      ExecutableDefinition, OperationDefinition,
    },
    error::Expectation,
  },
};

/// Parses a definition, whose place an error calls `expected`.
///
/// `is_described` says that a description stands before it. `OperationDefinition : SelectionSet` is
/// the one alternative that the grammar gives no `Description?` slot: its `{` is then refused where
/// it stands and left unconsumed, so a caller resumes at the selection set rather than inside it.
fn definition_as<'inp, C: GraphqlContext<'inp>>(
  inp: &mut GraphqlInput<'inp, C>,
  is_described: bool,
  expected: Expectation,
) -> PResult<'inp, Definition<C::Slice, C::Alloc>, C> {
  if inp.at(Kind::LBrace)? && !is_described {
    let shorthand = selection_set(inp).map(OperationDefinition::Shorthand)?;
    return Ok(Definition::Executable(ExecutableDefinition::Operation(
      shorthand,
    )));
  }
  match peek_keyword(inp)? {
    Some(
      keyword @ (ContextualKeyword::Query
      | ContextualKeyword::Mutation
      | ContextualKeyword::Subscription),
    ) => {
      let span = inp.take();
      let operation = named_operation_after_keyword(inp, keyword, span)?;
      return Ok(Definition::Executable(ExecutableDefinition::Operation(
        operation,
      )));
    }
    Some(ContextualKeyword::Fragment) => {
      let keyword = Fragment::new(inp.take());
      let fragment = fragment_after_keyword(inp, keyword)?;
      return Ok(Definition::Executable(ExecutableDefinition::Fragment(
        fragment,
      )));
    }
    Some(keyword) => {
      if let Some(definition) = eat_type_system_definition(inp, keyword)? {
        return Ok(Definition::TypeSystem(definition));
      }
    }
    None => {}
  }
  Err(unexpected(inp, expected))
}

/// Parses one full GraphQL definition.
///
/// It is an executable operation or fragment, or a type-system definition.
/// Type-system extensions are excluded; use [`definition_or_extension`] for
/// document entries.
///
/// See the [GraphQL Definition specification](https://spec.graphql.org/draft/#Definition).
pub fn definition<'inp, C: GraphqlContext<'inp>>(
  inp: &mut GraphqlInput<'inp, C>,
) -> PResult<'inp, Definition<C::Slice, C::Alloc>, C> {
  definition_as(inp, false, Expectation::Production("a definition"))
}

/// Parses one full GraphQL definition with an optional leading description.
///
/// A description commits the next production to a *keyworded* definition. It
/// never reaches a type-system extension, and it never reaches the shorthand
/// `OperationDefinition : SelectionSet`, which is the one definition
/// alternative the grammar gives no `Description?` slot.
///
/// See the [GraphQL Description specification](https://spec.graphql.org/draft/#Description)
/// and [Definition specification](https://spec.graphql.org/draft/#Definition).
pub fn described_definition<'inp, C: GraphqlContext<'inp>>(
  inp: &mut GraphqlInput<'inp, C>,
) -> PResult<'inp, DescribedDefinition<C::Slice, C::Alloc>, C> {
  let start = inp.here()?;
  let description = eat_string(inp)?;
  let expected = Expectation::Production("a definition");
  let definition = definition_as(inp, description.is_some(), expected)?;
  Ok(Described::new(inp.since(start), description, definition))
}

/// Parses one full GraphQL definition or type-system extension.
///
/// A string commits its following head to a definition; `extend` enters the
/// extension tail directly.
///
/// See the [GraphQL Definition specification](https://spec.graphql.org/draft/#Definition)
/// and [Type System Extension specification](https://spec.graphql.org/draft/#TypeSystemExtension).
pub fn definition_or_extension<'inp, C: GraphqlContext<'inp>>(
  inp: &mut GraphqlInput<'inp, C>,
) -> PResult<'inp, DefinitionOrExtension<C::Slice, C::Alloc>, C> {
  let start = inp.here()?;
  let description = eat_string(inp)?;
  if description.is_none() && peek_keyword(inp)? == Some(ContextualKeyword::Extend) {
    inp.take();
    return type_system_extension_after_extend(inp, start).map(DefinitionOrExtension::Extension);
  }
  // Behind a description only its `{` is refused as neither: every other head is one that begins no
  // definition.
  let is_shorthand = inp.at(Kind::LBrace)?;
  let expected = if description.is_none() || is_shorthand {
    Expectation::Production("a definition or an extension")
  } else {
    Expectation::Production("a definition")
  };
  let definition = definition_as(inp, description.is_some(), expected)?;
  Ok(DefinitionOrExtension::Definition(Described::new(
    inp.since(start),
    description,
    definition,
  )))
}

/// Parses a nonempty full GraphQL document.
///
/// A document may mix executable definitions, type-system definitions, and
/// type-system extensions. Every keyworded definition may open with its own
/// description; the shorthand operation and the extensions may not.
///
/// See the [GraphQL Document specification](https://spec.graphql.org/draft/#Document).
pub fn document<'inp, C: GraphqlContext<'inp>>(
  inp: &mut GraphqlInput<'inp, C>,
) -> PResult<'inp, Document<C::Slice, C::Alloc>, C> {
  let start = inp.here()?;
  let mut definitions = list(inp);
  while !inp.is_end()? {
    make_room(inp, &mut definitions)?;
    definitions.push(definition_or_extension(inp)?);
  }
  if definitions.is_empty() {
    refuse_empty_document(inp, Expectation::Production("a definition or an extension"))?;
  }
  Ok(Document::new(inp.since(start), definitions))
}

graphql_api! {
  /// Parses one full GraphQL definition.
  ///
  /// See the [GraphQL Definition specification](https://spec.graphql.org/draft/#Definition).
  S in A, Definition<S, A>, definition;

  /// Parses one full GraphQL definition with an optional leading description.
  ///
  /// See the [GraphQL Description specification](https://spec.graphql.org/draft/#Description).
  S in A, DescribedDefinition<S, A>, described_definition;

  /// Parses one full GraphQL definition or type-system extension.
  ///
  /// See the [GraphQL Document specification](https://spec.graphql.org/draft/#Document).
  S in A, DefinitionOrExtension<S, A>, definition_or_extension;

  /// Parses a nonempty full GraphQL document.
  ///
  /// See the [GraphQL Document specification](https://spec.graphql.org/draft/#Document).
  S in A, Document<S, A>, document;
}

#[cfg(test)]
mod tests;
