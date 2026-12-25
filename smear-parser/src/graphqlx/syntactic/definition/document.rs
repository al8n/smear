//! GraphQLx type-system definition, inline module and type-system document productions.
//!
//! # What bounds a module's nesting, and what bounds its body
//!
//! A module's body is the one recursive position here: it holds [`type_system_item`]s, and a
//! module is one. The body is entered only once its `{` has been seen, so every nested module
//! consumes a `{` before its items are read — under an emitter that goes on, a list would
//! tell of a missing opener and read items anyway, with nothing counting the level. The lexer counts
//! every such `{` against the nesting ceiling. Each turn of the body's loop runs one item,
//! whose head the item's own dispatch consumes, or refuses with an `Err`, so the body makes
//! progress on every turn it takes.

use super::{
  directive::directive_after_keyword, schema::schema_after_keyword,
  type_definition::eat_type_definition, *,
};
use crate::{
  graphqlx::{
    ast::{ModDefinition, TypeSystemItem},
    syntactic::use_tree::use_definition_after_keyword,
  },
  value::Nested,
};

/// What an error calls an item of a type-system document.
const ITEM: Expectation =
  Expectation::Production("a use item, a module, a type-system definition or an extension");

/// Parses the type-system definition that `keyword`, the head, begins at `place`. `None` says that it
/// begins none, and then nothing was taken.
#[inline]
pub(in crate::graphqlx::syntactic) fn eat_type_system_definition<'inp, C: GraphqlxContext<'inp>>(
  inp: &mut GraphqlxInput<'inp, C>,
  keyword: ContextualKeyword,
  place: Place,
) -> PResult<'inp, Option<TypeSystemDefinition<C::Slice, SimpleSpan, C::Alloc>>, C> {
  Ok(Some(match keyword {
    ContextualKeyword::Schema => {
      let start = inp.take().start();
      TypeSystemDefinition::Schema(schema_after_keyword(inp, start)?)
    }
    ContextualKeyword::Directive => {
      let start = inp.take().start();
      TypeSystemDefinition::Directive(directive_after_keyword(inp, start, place)?)
    }
    keyword => match eat_type_definition(inp, keyword, place)? {
      Some(definition) => TypeSystemDefinition::Type(definition),
      None => return Ok(None),
    },
  }))
}

/// Parses a module's tail behind its `mod`, `Name { ModItem* }`.
///
/// `start` is where the module begins — its description's start when it has one — and the
/// description is the module's own. An empty body is legal: a module with nothing in it is a
/// namespace.
pub(in crate::graphqlx::syntactic) fn mod_definition_after_keyword<
  'inp,
  C: GraphqlxContext<'inp>,
>(
  inp: &mut GraphqlxInput<'inp, C>,
  start: usize,
  description: Option<StringValue<C::Slice>>,
) -> PResult<'inp, ModDefinition<C::Slice, SimpleSpan, C::Alloc>, C> {
  let name = take_name(inp)?;
  // The `{` is confirmed here, before the body is entered: see the module docs.
  if !inp.at(Kind::LBrace)? {
    return Err(unexpected(inp, Expectation::LBrace));
  }
  let Enclosed { span, elements, .. } = enclosed::<C, Brace, _>(inp, |inp, _, items| {
    items.push(type_system_item(inp)?);
    Ok(true)
  })?;
  Ok(ModDefinition::new(
    SimpleSpan::new(start, span.end()),
    description,
    name,
    Nested::new(elements),
  ))
}

/// Parses a GraphQLx inline module, `Description? mod Name { ModItem* }`.
///
/// A module's items are a type-system document's: `use` items, modules, definitions and
/// extensions. This is a GraphQLx dialect production with no corresponding GraphQL draft
/// production.
pub fn mod_definition<'inp, C: GraphqlxContext<'inp>>(
  inp: &mut GraphqlxInput<'inp, C>,
) -> PResult<'inp, ModDefinition<C::Slice, SimpleSpan, C::Alloc>, C> {
  let start = inp.here()?;
  let description = description(inp)?;
  take_keyword(inp, ContextualKeyword::Mod)?;
  mod_definition_after_keyword(inp, start, description)
}

/// Parses one GraphQLx type-system definition, told by its first token.
///
/// GraphQLx extends named definition positions with generic headers,
/// qualified paths, and `where` clauses.
///
/// See the [GraphQL Type System Definition specification](https://spec.graphql.org/draft/#TypeSystemDefinition).
pub fn type_system_definition<'inp, C: GraphqlxContext<'inp>>(
  inp: &mut GraphqlxInput<'inp, C>,
) -> PResult<'inp, TypeSystemDefinition<C::Slice, SimpleSpan, C::Alloc>, C> {
  if let Some(keyword) = peek_keyword(inp)?
    && let Some(definition) = eat_type_system_definition(inp, keyword, Place::Mixed)?
  {
    return Ok(definition);
  }
  Err(unexpected(
    inp,
    Expectation::Production("a type-system definition"),
  ))
}

/// Parses a GraphQLx type-system definition with one optional description.
///
/// See the [GraphQL Type System Definition specification](https://spec.graphql.org/draft/#TypeSystemDefinition).
pub fn described_type_system_definition<'inp, C: GraphqlxContext<'inp>>(
  inp: &mut GraphqlxInput<'inp, C>,
) -> PResult<'inp, DescribedTypeSystemDefinition<C::Slice, SimpleSpan, C::Alloc>, C> {
  let start = inp.here()?;
  let description = description(inp)?;
  let definition = type_system_definition(inp)?;
  Ok(Described::new(inp.since(start), description, definition))
}

/// Parses a GraphQLx type-system definition or extension, told by its first token.
///
/// See the [GraphQL Type System Definition specification](https://spec.graphql.org/draft/#TypeSystemDefinition)
/// and [Type System Extension specification](https://spec.graphql.org/draft/#TypeSystemExtension).
pub fn type_system_definition_or_extension<'inp, C: GraphqlxContext<'inp>>(
  inp: &mut GraphqlxInput<'inp, C>,
) -> PResult<'inp, TypeSystemDefinitionOrExtension<C::Slice, SimpleSpan, C::Alloc>, C> {
  if let Some(Kind::InlineString | Kind::BlockString) = inp.peek()? {
    return described_type_system_definition(inp).map(TypeSystemDefinitionOrExtension::Definition);
  }
  let start = inp.here()?;
  match peek_keyword(inp)? {
    Some(ContextualKeyword::Extend) => {
      inp.take();
      return type_system_extension_after_extend(inp, start, Place::Mixed)
        .map(TypeSystemDefinitionOrExtension::Extension);
    }
    Some(keyword) => {
      if let Some(definition) = eat_type_system_definition(inp, keyword, Place::Mixed)? {
        let definition = Described::new(inp.since(start), None, definition);
        return Ok(TypeSystemDefinitionOrExtension::Definition(definition));
      }
    }
    None => {}
  }
  Err(unexpected(
    inp,
    Expectation::Production("a type-system definition or an extension"),
  ))
}

/// Parses one GraphQLx type-system document entry — a `use` item, an inline module, a type-system
/// definition or an extension — told by its first token. Descriptions can only precede modules and
/// definitions, never `use` items or extensions.
///
/// The same entry is a module's item, so a module's body is a run of these. `use` items and
/// modules are GraphQLx extensions. See the
/// [GraphQL Type System Definition specification](https://spec.graphql.org/draft/#TypeSystemDefinition)
/// and [Type System Extension specification](https://spec.graphql.org/draft/#TypeSystemExtension).
#[inline(never)]
pub fn type_system_item<'inp, C: GraphqlxContext<'inp>>(
  inp: &mut GraphqlxInput<'inp, C>,
) -> PResult<'inp, TypeSystemItem<C::Slice, SimpleSpan, C::Alloc>, C> {
  let start = inp.here()?;
  let description = description(inp)?;
  let is_described = description.is_some();
  match peek_keyword(inp)? {
    Some(ContextualKeyword::Mod) => {
      inp.take();
      return mod_definition_after_keyword(inp, start, description).map(TypeSystemItem::Mod);
    }
    Some(ContextualKeyword::Const) => {
      inp.take();
      return const_after_keyword(inp, start, description, Place::TypeSystem)
        .map(TypeSystemItem::Const);
    }
    Some(ContextualKeyword::Use) if !is_described => {
      inp.take();
      return use_definition_after_keyword(inp, start).map(TypeSystemItem::Use);
    }
    Some(ContextualKeyword::Extend) if !is_described => {
      inp.take();
      return type_system_extension_after_extend(inp, start, Place::TypeSystem)
        .map(TypeSystemItem::Extension);
    }
    Some(keyword) => {
      if let Some(definition) = eat_type_system_definition(inp, keyword, Place::TypeSystem)? {
        let definition = Described::new(inp.since(start), description, definition);
        return Ok(TypeSystemItem::Definition(definition));
      }
    }
    None => {}
  }
  Err(unexpected(
    inp,
    if is_described {
      Expectation::Production("a type-system definition")
    } else {
      ITEM
    },
  ))
}

/// Parses a nonempty GraphQLx type-system document.
///
/// `use` items, inline modules, generic headers, rooted paths, and `where`
/// clauses are GraphQLx extensions.
///
/// See the [GraphQL Document specification](https://spec.graphql.org/draft/#Document).
pub fn type_system_document<'inp, C: GraphqlxContext<'inp>>(
  inp: &mut GraphqlxInput<'inp, C>,
) -> PResult<'inp, TypeSystemDocument<C::Slice, SimpleSpan, C::Alloc>, C> {
  let start = inp.here()?;
  let mut items = list(inp);
  while !inp.is_end()? {
    make_room(inp, &mut items)?;
    items.push(type_system_item(inp)?);
  }
  if items.is_empty() {
    refuse_empty_document(inp, ITEM)?;
  }
  Ok(TypeSystemDocument::new(inp.since(start), items))
}

graphqlx_api! {
  /// Parses one GraphQLx type-system definition.
  ///
  /// GraphQLx extends named definition positions with generic headers,
  /// qualified paths, and `where` clauses.
  ///
  /// See the [GraphQL Type System Definition specification](https://spec.graphql.org/draft/#TypeSystemDefinition).
  S in A, TypeSystemDefinition<S, SimpleSpan, A>, type_system_definition;

  /// Parses a GraphQLx type-system definition with an optional description.
  ///
  /// See the [GraphQL Type System Definition specification](https://spec.graphql.org/draft/#TypeSystemDefinition).
  S in A, DescribedTypeSystemDefinition<S, SimpleSpan, A>, described_type_system_definition;

  /// Parses a GraphQLx type-system definition or extension.
  ///
  /// See the [GraphQL Type System Definition specification](https://spec.graphql.org/draft/#TypeSystemDefinition)
  /// and [Type System Extension specification](https://spec.graphql.org/draft/#TypeSystemExtension).
  S in A, TypeSystemDefinitionOrExtension<S, SimpleSpan, A>, type_system_definition_or_extension;

  /// Parses a nonempty GraphQLx type-system document.
  ///
  /// `use` items, inline modules, generic headers, rooted paths, and `where`
  /// clauses are GraphQLx extensions.
  ///
  /// See the [GraphQL Document specification](https://spec.graphql.org/draft/#Document).
  S in A, TypeSystemDocument<S, SimpleSpan, A>, type_system_document;

  /// Parses one GraphQLx type-system document entry: a `use` item, an inline module, a type-system
  /// definition or an extension.
  ///
  /// `use` items and inline modules are GraphQLx extensions.
  ///
  /// See the [GraphQL Document specification](https://spec.graphql.org/draft/#Document).
  S in A, TypeSystemItem<S, SimpleSpan, A>, type_system_item;

  /// Parses a GraphQLx inline module, `Description? mod Name { ModItem* }`.
  ///
  /// Inline modules are a GraphQLx extension with no GraphQL counterpart.
  S in A, ModDefinition<S, SimpleSpan, A>, mod_definition;
}
