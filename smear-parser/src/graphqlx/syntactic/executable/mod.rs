//! GraphQLx executable-definition productions.
//!
//! A definition's first token says which it is, and one that begins none stays.
//! Operation and fragment tails add GraphQLx generic headers, paths, and
//! optional `where` clauses.

use smear_lexer::{
  graphqlx::{ContextualKeyword, syntactic::SyntacticTokenKind as Kind},
  tk::PResult,
};
use tokora::{SimpleSpan, punct::Paren};

use super::{
  GraphqlxContext, GraphqlxInput,
  directive::{eat_const_directives, eat_directives},
  generic::{
    Place, eat_definition_name, eat_executable_definition_type_generics, eat_where_clause,
    executable_definition_name,
  },
  graphqlx_api, peek_keyword, refuse_empty, refuse_empty_document,
  selection::{selection_set, type_condition},
  take, take_keyword, take_name,
  ty::ty,
  unexpected,
  use_tree::use_definition_after_keyword,
  value::{default_value, eat_string},
};
use crate::{
  combinator::{Enclosed, enclosed, list, make_room},
  graphqlx::{
    ast::{
      Constrained, DescribedExecutableDefinition, DescribedVariableDefinition,
      ExecutableDefinition, ExecutableDefinitionHeader, ExecutableDocument, FragmentDefinition,
      NamedOperationDefinition, OperationDefinition, OperationType, SelectionSet,
      UseOrExecutableDefinition, VariableDefinition, VariableValue, VariablesDefinition,
      WhereClause,
    },
    error::Expectation,
  },
};

/// The operation type that `keyword` says, whose span is `span`, or `None` where it says none.
#[inline(always)]
const fn operation_type_of(keyword: ContextualKeyword, span: SimpleSpan) -> Option<OperationType> {
  Some(match keyword {
    ContextualKeyword::Query => OperationType::Query(span),
    ContextualKeyword::Mutation => OperationType::Mutation(span),
    ContextualKeyword::Subscription => OperationType::Subscription(span),
    _ => return None,
  })
}

/// Takes the keyword of an operation if it is there.
#[inline]
fn eat_operation_type<'inp, C: GraphqlxContext<'inp>>(
  inp: &mut GraphqlxInput<'inp, C>,
) -> PResult<'inp, Option<OperationType>, C> {
  Ok(match peek_keyword(inp)? {
    Some(
      keyword @ (ContextualKeyword::Query
      | ContextualKeyword::Mutation
      | ContextualKeyword::Subscription),
    ) => operation_type_of(keyword, inp.take()),
    _ => None,
  })
}

/// Refuses the shorthand operation in a position a description has already committed to.
///
/// `OperationDefinition : Description? OperationType … | SelectionSet` — the second
/// alternative has no `Description?` slot, so a described definition must open with a
/// keyword. The `{` is reported where it stands and left unconsumed, so a caller resumes
/// at the selection set rather than inside it.
#[inline]
fn refuse_described_shorthand<'inp, C: GraphqlxContext<'inp>>(
  inp: &mut GraphqlxInput<'inp, C>,
) -> PResult<'inp, (), C> {
  if inp.at(Kind::LBrace)? {
    return Err(unexpected(inp, Expectation::OperationTypeOrFragment));
  }
  Ok(())
}

/// Parses a variable definition behind its description.
fn variable_definition_core<'inp, C: GraphqlxContext<'inp>>(
  inp: &mut GraphqlxInput<'inp, C>,
) -> PResult<'inp, VariableDefinition<C::Slice, SimpleSpan, C::Alloc>, C> {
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

/// Parses a GraphQLx variable definition with an optional description.
///
/// GraphQLx permits a leading description and its extended type, value, and
/// directive forms while retaining GraphQL's committed variable phases.
///
/// See the [GraphQL Variables specification](https://spec.graphql.org/draft/#sec-Language.Variables).
pub fn variable_definition<'inp, C: GraphqlxContext<'inp>>(
  inp: &mut GraphqlxInput<'inp, C>,
) -> PResult<'inp, DescribedVariableDefinition<C::Slice, SimpleSpan, C::Alloc>, C> {
  let start = inp.here()?;
  let description = eat_string(inp)?;
  let definition = variable_definition_core(inp)?;
  Ok(DescribedVariableDefinition::new(
    inp.since(start),
    description,
    definition,
  ))
}

/// Parses optional GraphQLx variable definitions.
///
/// An absent `(` yields an empty zero-width collection. Once the opener is
/// present, the collection requires at least one complete definition.
///
/// See the [GraphQL Variables specification](https://spec.graphql.org/draft/#sec-Language.Variables).
pub fn variables_definition<'inp, C: GraphqlxContext<'inp>>(
  inp: &mut GraphqlxInput<'inp, C>,
) -> PResult<'inp, VariablesDefinition<C::Slice, SimpleSpan, C::Alloc>, C> {
  if !inp.at(Kind::LParen)? {
    return Ok(VariablesDefinition::new(inp.since(inp.offset()), list(inp)));
  }
  let Enclosed {
    span,
    elements,
    closer,
  } = enclosed::<C, Paren, _>(inp, |inp, _, definitions| {
    definitions.push(variable_definition(inp)?);
    Ok(true)
  })?;
  if elements.is_empty() {
    refuse_empty::<C, Paren>(inp, closer, Expectation::Dollar)?;
  }
  Ok(VariablesDefinition::new(span, elements))
}

/// Parses the `where` clause and the selection set of a definition.
#[inline]
fn constrained_selection_set<'inp, C: GraphqlxContext<'inp>>(
  inp: &mut GraphqlxInput<'inp, C>,
) -> PResult<
  'inp,
  Constrained<
    SelectionSet<C::Slice, SimpleSpan, C::Alloc>,
    WhereClause<C::Slice, SimpleSpan, C::Alloc>,
  >,
  C,
> {
  let where_clause = eat_where_clause(inp, Place::Mixed)?;
  let set = selection_set(inp)?;
  let start = match &where_clause {
    Some(clause) => clause.span().start(),
    None => set.span().start(),
  };
  let span = SimpleSpan::new(start, set.span().end());
  Ok(Constrained::new(span, where_clause, set))
}

/// Parses the committed tail of a named operation behind its keyword, which `operation_type` is.
fn named_operation_after_keyword<'inp, C: GraphqlxContext<'inp>>(
  inp: &mut GraphqlxInput<'inp, C>,
  operation_type: OperationType,
) -> PResult<'inp, OperationDefinition<C::Slice, SimpleSpan, C::Alloc>, C> {
  let start = operation_type.span().start();
  let name = eat_definition_name(inp)?;
  let variables = if inp.at(Kind::LParen)? {
    Some(variables_definition(inp)?).filter(|all| !all.variable_definitions().is_empty())
  } else {
    None
  };
  let directives = eat_directives(inp)?;
  let selection_set = constrained_selection_set(inp)?;
  Ok(OperationDefinition::Named(NamedOperationDefinition::new(
    SimpleSpan::new(start, selection_set.span().end()),
    operation_type,
    name,
    variables,
    directives,
    selection_set,
  )))
}

/// Parses a GraphQLx operation keyword.
///
/// One-token dispatch recognizes `query`, `mutation`, or `subscription`.
///
/// See the [GraphQL Operation Type specification](https://spec.graphql.org/draft/#OperationType).
pub fn operation_type<'inp, C: GraphqlxContext<'inp>>(
  inp: &mut GraphqlxInput<'inp, C>,
) -> PResult<'inp, OperationType, C> {
  match eat_operation_type(inp)? {
    Some(operation_type) => Ok(operation_type),
    None => Err(unexpected(
      inp,
      Expectation::Production("`query`, `mutation` or `subscription`"),
    )),
  }
}

/// Parses the committed tail of a fragment definition, which begins at `start`, behind its keyword.
fn fragment_definition_after_keyword<'inp, C: GraphqlxContext<'inp>>(
  inp: &mut GraphqlxInput<'inp, C>,
  start: usize,
) -> PResult<'inp, FragmentDefinition<C::Slice, SimpleSpan, C::Alloc>, C> {
  let implementation_generics = eat_executable_definition_type_generics(inp)?;
  let name = executable_definition_name(inp)?;
  let header = ExecutableDefinitionHeader::new(inp.since(start), implementation_generics, name);
  let condition = type_condition(inp)?;
  let directives = eat_directives(inp)?;
  let selection_set = constrained_selection_set(inp)?;
  Ok(FragmentDefinition::new(
    SimpleSpan::new(start, selection_set.span().end()),
    header,
    condition,
    directives,
    selection_set,
  ))
}

/// Parses the executable definition at the head, or gives `None` and takes nothing where none begins
/// there.
#[inline]
pub(super) fn eat_executable_definition<'inp, C: GraphqlxContext<'inp>>(
  inp: &mut GraphqlxInput<'inp, C>,
) -> PResult<'inp, Option<ExecutableDefinition<C::Slice, SimpleSpan, C::Alloc>>, C> {
  Ok(Some(match inp.peek()? {
    Some(Kind::LBrace) => {
      ExecutableDefinition::Operation(OperationDefinition::Shorthand(selection_set(inp)?))
    }
    Some(Kind::Identifier) => match eat_operation_type(inp)? {
      Some(operation_type) => {
        ExecutableDefinition::Operation(named_operation_after_keyword(inp, operation_type)?)
      }
      None if peek_keyword(inp)? == Some(ContextualKeyword::Fragment) => {
        let start = inp.take().start();
        ExecutableDefinition::Fragment(fragment_definition_after_keyword(inp, start)?)
      }
      None => return Ok(None),
    },
    _ => return Ok(None),
  }))
}

/// Parses a GraphQLx operation definition.
///
/// Shorthand operations follow GraphQL. Named operations may use GraphQLx
/// generic definition names and an optional `where` constraint before their
/// selection set.
///
/// See the [GraphQL Operation Definition specification](https://spec.graphql.org/draft/#OperationDefinition).
pub fn operation_definition<'inp, C: GraphqlxContext<'inp>>(
  inp: &mut GraphqlxInput<'inp, C>,
) -> PResult<'inp, OperationDefinition<C::Slice, SimpleSpan, C::Alloc>, C> {
  if inp.at(Kind::LBrace)? {
    return selection_set(inp).map(OperationDefinition::Shorthand);
  }
  match eat_operation_type(inp)? {
    Some(operation_type) => named_operation_after_keyword(inp, operation_type),
    None => Err(unexpected(
      inp,
      Expectation::Production("an operation definition"),
    )),
  }
}

/// Parses a committed GraphQLx fragment definition.
///
/// GraphQLx adds implementation generics, qualified or generic type paths,
/// and optional `where` constraints around the GraphQL fragment structure.
///
/// See the [GraphQL Fragment Definition specification](https://spec.graphql.org/draft/#FragmentDefinition).
pub fn fragment_definition<'inp, C: GraphqlxContext<'inp>>(
  inp: &mut GraphqlxInput<'inp, C>,
) -> PResult<'inp, FragmentDefinition<C::Slice, SimpleSpan, C::Alloc>, C> {
  let start = take_keyword(inp, ContextualKeyword::Fragment)?.start();
  fragment_definition_after_keyword(inp, start)
}

/// Parses one executable definition without a leading description.
fn executable_definition_core<'inp, C: GraphqlxContext<'inp>>(
  inp: &mut GraphqlxInput<'inp, C>,
) -> PResult<'inp, ExecutableDefinition<C::Slice, SimpleSpan, C::Alloc>, C> {
  match eat_executable_definition(inp)? {
    Some(definition) => Ok(definition),
    None => Err(unexpected(
      inp,
      Expectation::Production("an executable definition"),
    )),
  }
}

/// Parses a GraphQLx executable definition with an optional description.
///
/// A description is accepted only as the leading atom; after it is consumed,
/// the definition head is committed to a deterministic executable branch.
/// GraphQLx tracks the GraphQL executable grammar here: the keyworded
/// alternatives carry a `Description?` and the shorthand
/// `OperationDefinition : SelectionSet` does not.
///
/// See the [GraphQL Executable Definitions specification](https://spec.graphql.org/draft/#ExecutableDefinition).
pub fn executable_definition<'inp, C: GraphqlxContext<'inp>>(
  inp: &mut GraphqlxInput<'inp, C>,
) -> PResult<'inp, DescribedExecutableDefinition<C::Slice, SimpleSpan, C::Alloc>, C> {
  let start = inp.here()?;
  let description = eat_string(inp)?;
  if description.is_some() {
    refuse_described_shorthand(inp)?;
  }
  let definition = executable_definition_core(inp)?;
  Ok(DescribedExecutableDefinition::new(
    inp.since(start),
    description,
    definition,
  ))
}

/// Parses an executable definition or a GraphQLx `use` item.
///
/// `use` is a GraphQLx extension; the executable alternative follows the
/// GraphQL executable-definition grammar.
///
/// See the [GraphQL Executable Definitions specification](https://spec.graphql.org/draft/#ExecutableDefinition).
pub fn use_or_executable_definition<'inp, C: GraphqlxContext<'inp>>(
  inp: &mut GraphqlxInput<'inp, C>,
) -> PResult<'inp, UseOrExecutableDefinition<C::Slice, SimpleSpan, C::Alloc>, C> {
  let start = inp.here()?;
  let description = eat_string(inp)?;
  let definition = if description.is_some() {
    refuse_described_shorthand(inp)?;
    executable_definition_core(inp)?
  } else {
    match eat_executable_definition(inp)? {
      Some(definition) => definition,
      None if peek_keyword(inp)? == Some(ContextualKeyword::Use) => {
        inp.take();
        return use_definition_after_keyword(inp, start).map(UseOrExecutableDefinition::Use);
      }
      None => {
        return Err(unexpected(
          inp,
          Expectation::Production("a use item or an executable definition"),
        ));
      }
    }
  };
  Ok(UseOrExecutableDefinition::Definition(
    DescribedExecutableDefinition::new(inp.since(start), description, definition),
  ))
}

/// Parses a nonempty GraphQLx executable document.
///
/// Each entry may be a `use` item or a described executable definition. The
/// document has no enclosing delimiter, so every remaining token continues
/// into the committed entry parser and receives that parser's local error.
/// `use` is the GraphQLx extension; a leading definition description is
/// ordinary GraphQL, and never decorates a `use` item or a shorthand operation.
///
/// See the [GraphQL Executable Definitions specification](https://spec.graphql.org/draft/#ExecutableDefinition).
pub fn executable_document<'inp, C: GraphqlxContext<'inp>>(
  inp: &mut GraphqlxInput<'inp, C>,
) -> PResult<'inp, ExecutableDocument<C::Slice, SimpleSpan, C::Alloc>, C> {
  let start = inp.here()?;
  let mut definitions = list(inp);
  while !inp.is_end()? {
    make_room(inp, &mut definitions)?;
    definitions.push(use_or_executable_definition(inp)?);
  }
  if definitions.is_empty() {
    refuse_empty_document(
      inp,
      Expectation::Production("a use item or an executable definition"),
    )?;
  }
  Ok(ExecutableDocument::new(inp.since(start), definitions))
}

graphqlx_api! {
  /// Parses a GraphQLx variable definition without its optional description.
  ///
  /// See the [GraphQL Variables specification](https://spec.graphql.org/draft/#sec-Language.Variables).
  S in A, VariableDefinition<S, SimpleSpan, A>, variable_definition_core;

  /// Parses a GraphQLx variable definition with its optional description.
  ///
  /// `VariableDefinition : Description? Variable : Type DefaultValue?
  /// Directives[Const]?`.
  ///
  /// See the [GraphQL Variables specification](https://spec.graphql.org/draft/#sec-Language.Variables).
  S in A, DescribedVariableDefinition<S, SimpleSpan, A>, variable_definition;

  /// Parses optional GraphQLx variable definitions.
  ///
  /// An absent `(` yields an empty zero-width collection.
  ///
  /// See the [GraphQL Variables specification](https://spec.graphql.org/draft/#sec-Language.Variables).
  S in A, VariablesDefinition<S, SimpleSpan, A>, variables_definition;

  /// Parses a GraphQLx operation definition.
  ///
  /// Named operations may use GraphQLx generics and `where` constraints.
  ///
  /// See the [GraphQL Operation Definition specification](https://spec.graphql.org/draft/#OperationDefinition).
  S in A, OperationDefinition<S, SimpleSpan, A>, operation_definition;

  /// Parses a GraphQLx fragment definition.
  ///
  /// GraphQLx extends fragment headers and type conditions with its generic
  /// and qualified type-path syntax.
  ///
  /// See the [GraphQL Fragment Definition specification](https://spec.graphql.org/draft/#FragmentDefinition).
  S in A, FragmentDefinition<S, SimpleSpan, A>, fragment_definition;

  /// Parses one GraphQLx executable definition without an optional description.
  ///
  /// See the [GraphQL Executable Definitions specification](https://spec.graphql.org/draft/#ExecutableDefinition).
  S in A, ExecutableDefinition<S, SimpleSpan, A>, executable_definition_core;

  /// Parses one GraphQLx executable definition with an optional description.
  ///
  /// The shorthand `OperationDefinition : SelectionSet` has no `Description?`
  /// slot and is refused once one was read.
  ///
  /// See the [GraphQL Executable Definitions specification](https://spec.graphql.org/draft/#ExecutableDefinition).
  S in A, DescribedExecutableDefinition<S, SimpleSpan, A>, executable_definition;

  /// Parses one GraphQLx executable definition or `use` item.
  ///
  /// `use` is a GraphQLx extension.
  ///
  /// See the [GraphQL Executable Definitions specification](https://spec.graphql.org/draft/#ExecutableDefinition).
  S in A, UseOrExecutableDefinition<S, SimpleSpan, A>, use_or_executable_definition;

  /// Parses a nonempty GraphQLx executable document.
  ///
  /// `use` is the GraphQLx extension; a leading definition description is
  /// ordinary GraphQL.
  ///
  /// See the [GraphQL Executable Definitions specification](https://spec.graphql.org/draft/#ExecutableDefinition).
  S in A, ExecutableDocument<S, SimpleSpan, A>, executable_document;
}

impl OperationType {
  /// Parses a GraphQLx operation keyword.
  ///
  /// See the [GraphQL Operation Type specification](https://spec.graphql.org/draft/#OperationType).
  #[inline]
  pub fn graphqlx<'inp, C: GraphqlxContext<'inp>>(
    inp: &mut GraphqlxInput<'inp, C>,
  ) -> PResult<'inp, Self, C> {
    operation_type(inp)
  }
}

#[cfg(test)]
mod tests;
