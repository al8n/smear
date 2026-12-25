//! GraphQLx `use` item productions.
//!
//! A `use` item is a GraphQLx dialect production with no GraphQL counterpart. Its grammar is
//! [`crate::graphqlx::ast::use_tree`]'s, and one token decides at every step:
//!
//! - after `use`, a root's sigil (`~`, `..`, `^`) opens a root, a name opens a path, and an inline
//!   string opens a source;
//! - after a root, `*` is a glob, `{` a group, and a name continues the path;
//! - after a complete path, after a source, and after each name that follows a source, `::`
//!   continues, into a name, `*` or `{`;
//! - after a complete path, or a source and its names, `as` takes the alias;
//! - any other token ends the tree, and with it the item: there is no terminator.
//!
//! # What bounds the recursion, and what bounds the loops
//!
//! A group is the one recursive position, and it is entered only once its `{` has been seen, so
//! every nested group consumes a `{` before its members are read: under an emitter that goes on, a
//! list would tell of a missing opener and read members anyway. The lexer counts every
//! such `{` against the nesting ceiling. A path's `::` continuation and a source's names are read
//! in a loop, each turn consuming a `::` and then a name, a `*` or a `{`, so their length is
//! bounded by the input and costs no stack.

use std::vec::Vec;

use smear_lexer::{
  graphqlx::{ContextualKeyword, syntactic::SyntacticTokenKind as Kind},
  tk::PResult,
};
use tokora::{SimpleSpan, punct::Brace};

use super::{
  GraphqlxContext, GraphqlxInput, commit_keyword, eat_keyword, graphqlx_api,
  leading_path_separator, name_at_head, path_root, refuse_empty, take_name, unexpected,
  value::inline_string_value,
};
use crate::{
  combinator::{Enclosed, enclosed, list, list_of},
  graphqlx::{
    ast::{Name, Path, PathRoot, SourcePrefix, UseDefinition, UsePrefix, UseTree, UseTreeKind},
    error::Expectation,
  },
  value::Nested,
};

/// Parses the `*` or the group at the head, which a tree ends with behind a root or a `::`. Anything
/// else is refused against what may stand there.
fn glob_or_group<'inp, C: GraphqlxContext<'inp>>(
  inp: &mut GraphqlxInput<'inp, C>,
) -> PResult<'inp, UseTreeKind<C::Slice, SimpleSpan, C::Alloc>, C> {
  match inp.peek()? {
    Some(Kind::Asterisk) => {
      inp.take();
      Ok(UseTreeKind::Glob)
    }
    Some(Kind::LBrace) => group(inp).map(UseTreeKind::Group),
    _ => Err(unexpected(inp, Expectation::NameGlobOrGroup)),
  }
}

/// Reads `:: Name` pairs onto `segments` for as long as each `::` is followed by a name, and
/// answers the glob or the group the first other `::` leads to — `None` when no `::` follows.
fn segments_then_scope<'inp, C: GraphqlxContext<'inp>>(
  inp: &mut GraphqlxInput<'inp, C>,
  segments: &mut Vec<Name<C::Slice>, C::Alloc>,
) -> PResult<'inp, Option<UseTreeKind<C::Slice, SimpleSpan, C::Alloc>>, C> {
  while inp.eat(Kind::PathSeparator)?.is_some() {
    if inp.at(Kind::Identifier)? {
      let name = name_at_head(inp);
      inp.push_into(segments, name)?;
    } else {
      return glob_or_group(inp).map(Some);
    }
  }
  Ok(None)
}

/// `(as Name)?` after a complete path, or after a source and its names.
///
/// After a complete path `as` is always the keyword, so an item named `as` is written first in its
/// group or straight after a `::`, where a name is what the grammar reads.
fn binding<'inp, C: GraphqlxContext<'inp>>(
  inp: &mut GraphqlxInput<'inp, C>,
) -> PResult<'inp, UseTreeKind<C::Slice, SimpleSpan, C::Alloc>, C> {
  Ok(UseTreeKind::Simple(
    match eat_keyword(inp, ContextualKeyword::As)? {
      Some(_) => Some(take_name(inp)?),
      None => None,
    },
  ))
}

/// A tree whose prefix is a path, from where it starts and behind the path's root and its first name.
fn tree_after_first_name<'inp, C: GraphqlxContext<'inp>>(
  inp: &mut GraphqlxInput<'inp, C>,
  start: usize,
  root: PathRoot,
  first: Name<C::Slice>,
) -> PResult<'inp, UseTree<C::Slice, SimpleSpan, C::Alloc>, C> {
  let mut segments = list_of(inp, first)?;
  let scope = segments_then_scope(inp, &mut segments)?;
  let end = segments
    .last()
    .map_or(start, |segment| segment.span().end());
  let path = Path::new(SimpleSpan::new(start, end), root, segments);
  let kind = match scope {
    Some(scope) => scope,
    None => binding(inp)?,
  };
  Ok(UseTree::new(inp.since(start), UsePrefix::Path(path), kind))
}

/// `{ UseTree+ }`, whose `{` is the head: see the module docs for why the group may not be entered on
/// anything else. Each tree starts with a name and is relative to the group's prefix, so a root and a
/// string source are refused in it.
fn group<'inp, C: GraphqlxContext<'inp>>(
  inp: &mut GraphqlxInput<'inp, C>,
) -> PResult<'inp, Nested<UseTree<C::Slice, SimpleSpan, C::Alloc>, C::Alloc>, C> {
  let Enclosed {
    elements, closer, ..
  } = enclosed::<C, Brace, _>(inp, |inp, _, trees| {
    let first = take_name(inp)?;
    let start = first.span().start();
    trees.push(tree_after_first_name(
      inp,
      start,
      PathRoot::Relative,
      first,
    )?);
    Ok(true)
  })?;
  if elements.is_empty() {
    refuse_empty::<C, Brace>(inp, closer, Expectation::Name)?;
  }
  Ok(Nested::new(elements))
}

/// Parses one committed GraphQLx use tree, the part of a `use` item after its keyword: a root,
/// a path or a string source, then what it binds — one item, a glob, or a group of trees.
///
/// This is a GraphQLx dialect production with no corresponding GraphQL draft
/// production.
pub fn use_tree<'inp, C: GraphqlxContext<'inp>>(
  inp: &mut GraphqlxInput<'inp, C>,
) -> PResult<'inp, UseTree<C::Slice, SimpleSpan, C::Alloc>, C> {
  let start = inp.here()?;
  match inp.peek()? {
    Some(Kind::Identifier) => {
      let first = name_at_head(inp);
      tree_after_first_name(inp, start, PathRoot::Relative, first)
    }
    Some(Kind::Tilde | Kind::DotDot | Kind::Caret) => {
      let root = path_root(inp)?;
      if inp.at(Kind::Identifier)? {
        let first = name_at_head(inp);
        return tree_after_first_name(inp, start, root, first);
      }
      let kind = glob_or_group(inp)?;
      Ok(UseTree::new(inp.since(start), UsePrefix::Root(root), kind))
    }
    Some(Kind::InlineString) => {
      let source = inline_string_value(inp)?;
      let mut segments = list(inp);
      let kind = match segments_then_scope(inp, &mut segments)? {
        Some(scope) => scope,
        None => binding(inp)?,
      };
      let prefix = UsePrefix::Source(SourcePrefix::new(source, segments));
      Ok(UseTree::new(inp.since(start), prefix, kind))
    }
    // A path never starts with `::`, so this one roots nothing; the refusal's help names `^::`.
    Some(Kind::PathSeparator) => Err(leading_path_separator(inp)),
    _ => Err(unexpected(inp, Expectation::UseTree)),
  }
}

/// Parses the tree of a `use` item behind its keyword, which is at `start`.
#[inline]
pub(super) fn use_definition_after_keyword<'inp, C: GraphqlxContext<'inp>>(
  inp: &mut GraphqlxInput<'inp, C>,
  start: usize,
) -> PResult<'inp, UseDefinition<C::Slice, SimpleSpan, C::Alloc>, C> {
  let tree = use_tree(inp)?;
  let span = SimpleSpan::new(start, tree.span().end());
  Ok(UseDefinition::new(span, tree))
}

/// Parses `use UseTree`.
///
/// This is a GraphQLx dialect production with no corresponding GraphQL draft
/// production.
pub fn use_definition<'inp, C: GraphqlxContext<'inp>>(
  inp: &mut GraphqlxInput<'inp, C>,
) -> PResult<'inp, UseDefinition<C::Slice, SimpleSpan, C::Alloc>, C> {
  let start = commit_keyword(inp, ContextualKeyword::Use, Expectation::Use)?.start();
  use_definition_after_keyword(inp, start)
}

graphqlx_api! {
  /// Parses a committed GraphQLx use tree, the part of a `use` item after its keyword.
  ///
  /// See [`use_tree`]. This is a GraphQLx dialect production with no
  /// corresponding GraphQL draft production.
  S in A, UseTree<S, SimpleSpan, A>, use_tree;

  /// Parses a committed GraphQLx `use` item.
  ///
  /// See [`use_definition`]. This is a GraphQLx dialect production with no
  /// corresponding GraphQL draft production.
  S in A, UseDefinition<S, SimpleSpan, A>, use_definition;
}
