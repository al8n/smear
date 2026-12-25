//! GraphQL executable-definition productions.
//!
//! An absent collection is an empty one at its own layer, and `None` on a parent
//! where the AST grammar makes that distinction meaningful. A definition's first
//! token says which it is, and one that begins none stays.

use smear_lexer::{
  graphql::{ContextualKeyword, syntactic::SyntacticTokenKind as Kind},
  keywords::{Fragment, Mutation, Query, Subscription},
  tk::PResult,
};
use tokora::{SimpleSpan, punct::Paren};

use super::{
  GraphqlContext, GraphqlInput,
  directive::{eat_const_directives, eat_directives},
  eat_name, fragment_name, graphql_api, peek_keyword, refuse_empty_document,
  selection::{selection_set, type_condition},
  take, take_keyword, take_name,
  ty::ty,
  unexpected,
  value::{default_value, eat_string},
};
use crate::{
  combinator::{list, make_room, not_closed},
  graphql::{
    ast::{
      DescribedExecutableDefinition, DescribedVariableDefinition, ExecutableDefinition,
      ExecutableDocument, FragmentDefinition, NamedOperationDefinition, OperationDefinition,
      OperationType, SelectionSet, VariableDefinition, VariableValue, VariablesDefinition,
    },
    error::Expectation,
  },
};

/// The operation type that `keyword` says, whose span is `span`. It is one of the three that say
/// one.
#[inline]
const fn operation_type_of(keyword: ContextualKeyword, span: SimpleSpan) -> OperationType {
  match keyword {
    ContextualKeyword::Mutation => OperationType::Mutation(Mutation::new(span)),
    ContextualKeyword::Subscription => OperationType::Subscription(Subscription::new(span)),
    _ => OperationType::Query(Query::new(span)),
  }
}

/// Parses the selection set that a definition needs, whose `{` is confirmed first, so that its
/// absence is told for what it is.
#[inline]
fn definition_body<'inp, C: GraphqlContext<'inp>>(
  inp: &mut GraphqlInput<'inp, C>,
) -> PResult<'inp, SelectionSet<C::Slice, C::Alloc>, C> {
  if inp.at(Kind::LBrace)? {
    selection_set(inp)
  } else {
    Err(unexpected(inp, Expectation::LBrace))
  }
}

/// Parses a variable definition behind its description.
fn variable_definition_core<'inp, C: GraphqlContext<'inp>>(
  inp: &mut GraphqlInput<'inp, C>,
) -> PResult<'inp, VariableDefinition<C::Slice, C::Alloc>, C> {
  let start = take(inp, Kind::Dollar, Expectation::Dollar)?.start();
  let name = take_name(inp)?;
  let variable = VariableValue::new(inp.since(start), name);
  take(inp, Kind::Colon, Expectation::Colon)?;
  let ty = ty(inp)?;
  let default_value = default_value(inp)?;
  let directives = eat_const_directives(inp)?;
  Ok(VariableDefinition::new(
    inp.since(start),
    variable,
    ty,
    default_value,
    directives,
  ))
}

/// Parses a described GraphQL variable definition.
///
/// `VariableDefinition : Description? Variable : Type DefaultValue?
/// Directives[Const]?` — the leading string is the production's own optional
/// description. The variable, colon, type, default-value, and directive phases
/// remain committed and receive local diagnostics.
///
/// See the [GraphQL Variables specification](https://spec.graphql.org/draft/#sec-Language.Variables).
pub fn variable_definition<'inp, C: GraphqlContext<'inp>>(
  inp: &mut GraphqlInput<'inp, C>,
) -> PResult<'inp, DescribedVariableDefinition<C::Slice, C::Alloc>, C> {
  let start = inp.here()?;
  let description = eat_string(inp)?;
  let definition = variable_definition_core(inp)?;
  Ok(DescribedVariableDefinition::new(
    inp.since(start),
    description,
    definition,
  ))
}

/// Parses a GraphQL variables collection.
///
/// If `(` is absent, this consumes nothing and returns an empty zero-width
/// collection. Once `(` is present, one or more variable definitions are
/// required and a missing closer is reported as `Unclosed`.
///
/// See the [GraphQL Variables specification](https://spec.graphql.org/draft/#sec-Language.Variables).
pub fn variables_definition<'inp, C: GraphqlContext<'inp>>(
  inp: &mut GraphqlInput<'inp, C>,
) -> PResult<'inp, VariablesDefinition<C::Slice, C::Alloc>, C> {
  Ok(match eat_variables(inp)? {
    Some(variables) => variables,
    None => VariablesDefinition::new(inp.since(inp.offset()), list(inp)),
  })
}

/// The variables collection at the head, or `None` where no `(` is.
#[inline]
fn eat_variables<'inp, C: GraphqlContext<'inp>>(
  inp: &mut GraphqlInput<'inp, C>,
) -> PResult<'inp, Option<VariablesDefinition<C::Slice, C::Alloc>>, C> {
  let Some(open) = inp.eat(Kind::LParen)? else {
    return Ok(None);
  };
  if !matches!(
    inp.peek()?,
    Some(Kind::Dollar | Kind::InlineString | Kind::BlockString)
  ) {
    return Err(unexpected(inp, Expectation::VariableDefinition));
  }
  let mut definitions = list(inp);
  loop {
    make_room(inp, &mut definitions)?;
    definitions.push(variable_definition(inp)?);
    if inp.eat(Kind::RParen)?.is_some() {
      break;
    }
    if inp.is_end()? {
      not_closed::<C, Paren>(inp, open)?;
      break;
    }
  }
  Ok(Some(VariablesDefinition::new(
    inp.since(open.start()),
    definitions,
  )))
}

/// Parses the committed tail of a named operation behind `keyword`, whose span is `span` and which
/// is one of the three that begin one.
#[inline]
pub(super) fn named_operation_after_keyword<'inp, C: GraphqlContext<'inp>>(
  inp: &mut GraphqlInput<'inp, C>,
  keyword: ContextualKeyword,
  span: SimpleSpan,
) -> PResult<'inp, OperationDefinition<C::Slice, C::Alloc>, C> {
  let name = eat_name(inp)?;
  let variables = eat_variables(inp)?;
  let directives = eat_directives(inp)?;
  let selection_set = definition_body(inp)?;
  Ok(OperationDefinition::Named(NamedOperationDefinition::new(
    SimpleSpan::new(span.start(), selection_set.span().end()),
    operation_type_of(keyword, span),
    name,
    variables,
    directives,
    selection_set,
  )))
}

/// Parses a GraphQL operation type.
///
/// See the [GraphQL Operation Type specification](https://spec.graphql.org/draft/#OperationType).
pub fn operation_type<'inp, C: GraphqlContext<'inp>>(
  inp: &mut GraphqlInput<'inp, C>,
) -> PResult<'inp, OperationType, C> {
  match peek_keyword(inp)? {
    Some(
      keyword @ (ContextualKeyword::Query
      | ContextualKeyword::Mutation
      | ContextualKeyword::Subscription),
    ) => Ok(operation_type_of(keyword, inp.take())),
    _ => Err(unexpected(inp, Expectation::OperationType)),
  }
}

/// Parses a GraphQL operation definition.
///
/// The first token says whether it is a shorthand or a named operation. Absent
/// variable and directive collections are stored as `None` on the named
/// operation.
///
/// See the [GraphQL Operation Definition specification](https://spec.graphql.org/draft/#OperationDefinition).
pub fn operation_definition<'inp, C: GraphqlContext<'inp>>(
  inp: &mut GraphqlInput<'inp, C>,
) -> PResult<'inp, OperationDefinition<C::Slice, C::Alloc>, C> {
  if inp.at(Kind::LBrace)? {
    return selection_set(inp).map(OperationDefinition::Shorthand);
  }
  match peek_keyword(inp)? {
    Some(
      keyword @ (ContextualKeyword::Query
      | ContextualKeyword::Mutation
      | ContextualKeyword::Subscription),
    ) => {
      let span = inp.take();
      named_operation_after_keyword(inp, keyword, span)
    }
    _ => Err(unexpected(inp, Expectation::OperationType)),
  }
}

/// Parses the committed tail of a fragment definition behind its keyword.
#[inline]
pub(super) fn fragment_after_keyword<'inp, C: GraphqlContext<'inp>>(
  inp: &mut GraphqlInput<'inp, C>,
  keyword: Fragment,
) -> PResult<'inp, FragmentDefinition<C::Slice, C::Alloc>, C> {
  let name = fragment_name(inp)?;
  let type_condition = type_condition(inp)?;
  let directives = eat_directives(inp)?;
  let selection_set = definition_body(inp)?;
  Ok(FragmentDefinition::new(
    SimpleSpan::new(keyword.span().start(), selection_set.span().end()),
    name,
    type_condition,
    directives,
    selection_set,
  ))
}

/// Parses a named GraphQL fragment definition.
///
/// See the [GraphQL Fragment Definition specification](https://spec.graphql.org/draft/#FragmentDefinition).
pub fn fragment_definition<'inp, C: GraphqlContext<'inp>>(
  inp: &mut GraphqlInput<'inp, C>,
) -> PResult<'inp, FragmentDefinition<C::Slice, C::Alloc>, C> {
  let keyword = take_keyword(inp, ContextualKeyword::Fragment)?;
  fragment_after_keyword(inp, Fragment::new(keyword))
}

/// Parses one GraphQL executable definition.
///
/// Both keyworded alternatives open with an optional description —
/// `OperationDefinition : Description? OperationType …` and
/// `FragmentDefinition : Description? fragment …`. After an accepted
/// description, the following definition head is committed. The next token
/// then says whether it is a shorthand, a named operation, or a fragment; the shorthand
/// `OperationDefinition : SelectionSet` has no `Description?` slot and is
/// refused once one was read. Rejected heads stay unconsumed for recovery.
///
/// See the [GraphQL Executable Definitions specification](https://spec.graphql.org/draft/#ExecutableDefinition)
/// for the wrapped inner definition.
pub fn executable_definition<'inp, C: GraphqlContext<'inp>>(
  inp: &mut GraphqlInput<'inp, C>,
) -> PResult<'inp, DescribedExecutableDefinition<C::Slice, C::Alloc>, C> {
  let start = inp.here()?;
  let description = eat_string(inp)?;
  let definition = if inp.at(Kind::LBrace)? {
    // Only the keyworded alternatives carry a `Description?`. The `{` is reported where it stands
    // and left unconsumed, so a caller resumes at the selection set rather than inside it.
    if description.is_some() {
      return Err(unexpected(inp, Expectation::OperationTypeOrFragment));
    }
    ExecutableDefinition::Operation(selection_set(inp).map(OperationDefinition::Shorthand)?)
  } else {
    match peek_keyword(inp)? {
      Some(ContextualKeyword::Fragment) => {
        let keyword = Fragment::new(inp.take());
        ExecutableDefinition::Fragment(fragment_after_keyword(inp, keyword)?)
      }
      Some(
        keyword @ (ContextualKeyword::Query
        | ContextualKeyword::Mutation
        | ContextualKeyword::Subscription),
      ) => {
        let span = inp.take();
        ExecutableDefinition::Operation(named_operation_after_keyword(inp, keyword, span)?)
      }
      _ => return Err(unexpected(inp, Expectation::ExecutableDefinition)),
    }
  };
  Ok(DescribedExecutableDefinition::new(
    inp.since(start),
    description,
    definition,
  ))
}

/// Parses a nonempty GraphQL executable document.
///
/// A document has no enclosing delimiter. Each definition may open with its own
/// optional description, which the keyworded alternatives carry and the
/// shorthand does not.
///
/// See the [GraphQL Executable Definitions specification](https://spec.graphql.org/draft/#ExecutableDefinition)
/// for each wrapped inner definition.
pub fn executable_document<'inp, C: GraphqlContext<'inp>>(
  inp: &mut GraphqlInput<'inp, C>,
) -> PResult<'inp, ExecutableDocument<C::Slice, C::Alloc>, C> {
  let start = inp.here()?;
  let mut definitions = list(inp);
  while !inp.is_end()? {
    make_room(inp, &mut definitions)?;
    definitions.push(executable_definition(inp)?);
  }
  if definitions.is_empty() {
    refuse_empty_document(inp, Expectation::ExecutableDefinition)?;
  }
  Ok(ExecutableDocument::new(inp.since(start), definitions))
}

graphql_api! {
  /// Parses a variable definition without its optional leading description.
  ///
  /// See the [GraphQL Variables specification](https://spec.graphql.org/draft/#sec-Language.Variables).
  S in A, VariableDefinition<S, A>, variable_definition_core;

  /// Parses a variable definition with its optional leading description.
  ///
  /// See the [GraphQL Variables specification](https://spec.graphql.org/draft/#sec-Language.Variables).
  S in A, DescribedVariableDefinition<S, A>, variable_definition;

  /// Parses a variables collection, returning an empty zero-width collection when `(` is absent.
  ///
  /// See the [GraphQL Variables specification](https://spec.graphql.org/draft/#sec-Language.Variables).
  S in A, VariablesDefinition<S, A>, variables_definition;

  /// Parses an operation definition.
  ///
  /// See the [GraphQL Operation Definition specification](https://spec.graphql.org/draft/#OperationDefinition).
  S in A, OperationDefinition<S, A>, operation_definition;

  /// Parses a fragment definition.
  ///
  /// See the [GraphQL Fragment Definition specification](https://spec.graphql.org/draft/#FragmentDefinition).
  S in A, FragmentDefinition<S, A>, fragment_definition;

  /// Parses an executable definition with its optional leading description.
  ///
  /// The shorthand `OperationDefinition : SelectionSet` has no `Description?`
  /// slot and is refused once one was read.
  ///
  /// See the [GraphQL Executable Definitions specification](https://spec.graphql.org/draft/#ExecutableDefinition)
  /// for the wrapped inner definition.
  S in A, DescribedExecutableDefinition<S, A>, executable_definition;

  /// Parses a nonempty executable document whose definitions may each open with
  /// their own optional description.
  ///
  /// See the [GraphQL Executable Definitions specification](https://spec.graphql.org/draft/#ExecutableDefinition)
  /// for each wrapped inner definition.
  S in A, ExecutableDocument<S, A>, executable_document;
}

impl OperationType {
  /// Parses a GraphQL operation type.
  ///
  /// See the [GraphQL Operation Type specification](https://spec.graphql.org/draft/#OperationType).
  #[inline]
  pub fn graphql<'inp, C: GraphqlContext<'inp>>(
    inp: &mut GraphqlInput<'inp, C>,
  ) -> PResult<'inp, Self, C> {
    operation_type(inp)
  }
}

#[cfg(test)]
mod tests;
