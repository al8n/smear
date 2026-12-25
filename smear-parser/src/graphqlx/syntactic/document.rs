//! Complete GraphQLx document productions.
//!
//! An entry's first token says which it is, and its keyword is read once before its committed tail.
//! A document combines GraphQL executable and
//! type-system definitions with GraphQLx `use` items, inline modules, generic
//! headers, rooted paths, `where` clauses, and type-system extensions.

use smear_lexer::{
  graphqlx::{ContextualKeyword, syntactic::SyntacticTokenKind as Kind},
  tk::PResult,
};
use tokora::SimpleSpan;

use super::{
  GraphqlxContext, GraphqlxInput,
  definition::{
    const_after_keyword, eat_type_system_definition, mod_definition_after_keyword,
    type_system_extension_after_extend,
  },
  executable::eat_executable_definition,
  generic::Place,
  graphqlx_api, peek_keyword, refuse_empty_document, unexpected,
  use_tree::use_definition_after_keyword,
  value::eat_string,
};
use crate::{
  combinator::{list, make_room},
  graphqlx::{
    ast::{Definition, Described, Document, DocumentItem},
    error::Expectation,
  },
};

/// What an error calls an entry of a complete document.
const ENTRY: Expectation =
  Expectation::Production("a use item, a module, a definition or an extension");

/// Parses one complete GraphQLx top-level entry, told by its first token.
///
/// `use` items, inline modules and type-system extensions are GraphQLx additions.
/// Definitions retain the standard GraphQL executable or type-system shape, while a
/// leading description may decorate either definition family or a module.
///
/// A description can only decorate a *keyworded* executable or type-system
/// definition, or a module, whose description is its own; GraphQLx `use` items and
/// extensions deliberately remain undescribed, and the shorthand
/// `OperationDefinition : SelectionSet` is the one definition alternative the grammar
/// gives no `Description?` slot.
///
/// See [GraphQL Document](https://spec.graphql.org/draft/#Document),
/// [Executable Definition](https://spec.graphql.org/draft/#ExecutableDefinition),
/// and [Type System Definition](https://spec.graphql.org/draft/#TypeSystemDefinition).
pub fn document_item<'inp, C: GraphqlxContext<'inp>>(
  inp: &mut GraphqlxInput<'inp, C>,
) -> PResult<'inp, DocumentItem<C::Slice, SimpleSpan, C::Alloc>, C> {
  let start = inp.here()?;
  let description = eat_string(inp)?;
  let is_described = description.is_some();
  let mut definition = None;
  match peek_keyword(inp)? {
    Some(ContextualKeyword::Mod) => {
      inp.take();
      return mod_definition_after_keyword(inp, start, description).map(DocumentItem::Mod);
    }
    Some(ContextualKeyword::Const) => {
      inp.take();
      return const_after_keyword(inp, start, description, Place::Mixed).map(DocumentItem::Const);
    }
    Some(ContextualKeyword::Use) if !is_described => {
      inp.take();
      return use_definition_after_keyword(inp, start).map(DocumentItem::Use);
    }
    Some(ContextualKeyword::Extend) if !is_described => {
      inp.take();
      return type_system_extension_after_extend(inp, start, Place::Mixed)
        .map(DocumentItem::Extension);
    }
    Some(keyword) => {
      definition =
        eat_type_system_definition(inp, keyword, Place::Mixed)?.map(Definition::TypeSystem);
    }
    None => {}
  }
  if definition.is_none() && !(is_described && inp.at(Kind::LBrace)?) {
    definition = eat_executable_definition(inp)?.map(Definition::Executable);
  }
  match definition {
    Some(definition) => Ok(DocumentItem::Definition(Described::new(
      inp.since(start),
      description,
      definition,
    ))),
    None if is_described => Err(unexpected(
      inp,
      Expectation::Production("a definition or a module after a description"),
    )),
    None => Err(unexpected(inp, ENTRY)),
  }
}

/// Parses a nonempty complete GraphQLx document.
///
/// The root accepts `use` items, inline modules, executable definitions,
/// type-system definitions, and type-system extensions in source order. `use`
/// items, modules, generic syntax, rooted paths, and `where` clauses are GraphQLx
/// extensions; standard definition forms follow GraphQL's document grammar.
///
/// See the [GraphQL Document specification](https://spec.graphql.org/draft/#Document).
pub fn document<'inp, C: GraphqlxContext<'inp>>(
  inp: &mut GraphqlxInput<'inp, C>,
) -> PResult<'inp, Document<C::Slice, SimpleSpan, C::Alloc>, C> {
  let start = inp.here()?;
  let mut entries = list(inp);
  while !inp.is_end()? {
    make_room(inp, &mut entries)?;
    entries.push(document_item(inp)?);
  }
  if entries.is_empty() {
    refuse_empty_document(inp, ENTRY)?;
  }
  Ok(Document::new(inp.since(start), entries))
}

graphqlx_api! {
  /// Parses one complete GraphQLx document entry.
  ///
  /// `use` items, inline modules and extensions are GraphQLx-only entries; executable
  /// and type-system definitions retain their corresponding GraphQL grammar.
  ///
  /// See [GraphQL Document](https://spec.graphql.org/draft/#Document),
  /// [Executable Definition](https://spec.graphql.org/draft/#ExecutableDefinition),
  /// and [Type System Definition](https://spec.graphql.org/draft/#TypeSystemDefinition).
  S in A, DocumentItem<S, SimpleSpan, A>, document_item;

  /// Parses a nonempty complete GraphQLx document.
  ///
  /// GraphQLx adds `use` items, inline modules, type-system extensions, generic
  /// syntax, rooted paths, and `where` clauses; no separate GraphQL specification
  /// anchor exists for those extensions.
  ///
  /// See the [GraphQL Document specification](https://spec.graphql.org/draft/#Document).
  S in A, Document<S, SimpleSpan, A>, document;
}
