//! GraphQLx generic-header, type-path, and `where`-constraint productions.
//!
//! These productions assemble the generic AST carriers shared by GraphQLx SDL
//! and executable definitions. An optional suffix is told by its first token.
//! What ends a `where` clause is told by the next two tokens, which nothing takes, so a following
//! definition remains available to its caller.

use smear_lexer::{
  graphqlx::{
    ContextualKeyword, keyword::contextual_keyword, syntactic::SyntacticTokenKind as Kind,
  },
  tk::{Ahead, Failure, Halt, PResult},
};
use tokora::SimpleSpan;

use super::{
  GraphqlxContext, GraphqlxInput, eat_keyword, eat_name, graphqlx_api, mark, path, peek_keyword,
  relative_path, take_name,
  ty::{angles, eat_type_generics, ty},
  unexpected,
};
use crate::{
  combinator::{list_of, make_room},
  graphqlx::{
    ast::{
      DefinitionName, DefinitionTypeGenerics, DefinitionTypeParam, ExecutableDefinitionName,
      ExecutableDefinitionTypeGenerics, ExtensionName, ExtensionTypeGenerics, ExtensionTypeParam,
      Name, Path, Type, TypePath, WhereClause, WherePredicate,
    },
    error::Expectation,
    heads_an_item_with_angles,
  },
};

/// Where a definition stands, which says what may begin behind it.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub(super) enum Place {
  /// Among executable definitions, at a mixed document's root, or parsed on its own: an executable
  /// definition may begin behind it.
  Mixed,
  /// At a type-system document's root or in a module's body: none may.
  TypeSystem,
}

impl Place {
  /// Whether an executable definition may begin behind what stands here.
  #[inline]
  pub(super) const fn admits_executable(self) -> bool {
    matches!(self, Self::Mixed)
  }
}

/// Parses one committed GraphQLx definition generic parameter.
///
/// The parameter is a name with an optional `= Type` default.
pub fn definition_type_param<'inp, C: GraphqlxContext<'inp>>(
  inp: &mut GraphqlxInput<'inp, C>,
) -> PResult<'inp, DefinitionTypeParam<C::Slice, SimpleSpan, Type<C::Slice, SimpleSpan, C::Alloc>>, C>
{
  let name = take_name(inp)?;
  let default = match inp.eat(Kind::Equal)? {
    Some(_) => Some(ty(inp)?),
    None => None,
  };
  let span = SimpleSpan::new(name.span().start(), inp.offset());
  Ok(DefinitionTypeParam::new(span, name, default))
}

/// Parses one nonempty angle-delimited GraphQLx definition generic list.
///
/// `<>` is refused at its `>`, against a name.
pub fn definition_type_generics<'inp, C: GraphqlxContext<'inp>>(
  inp: &mut GraphqlxInput<'inp, C>,
) -> PResult<'inp, DefinitionTypeGenerics<C::Slice, SimpleSpan, C::Alloc>, C> {
  let (span, params) = angles(inp, Expectation::Name, |inp, _, params| {
    params.push(definition_type_param(inp)?);
    Ok(true)
  })?;
  Ok(DefinitionTypeGenerics::new(span, params))
}

/// Parses one committed GraphQLx extension generic argument.
pub fn extension_type_param<'inp, C: GraphqlxContext<'inp>>(
  inp: &mut GraphqlxInput<'inp, C>,
) -> PResult<'inp, ExtensionTypeParam<C::Slice>, C> {
  let name = take_name(inp)?;
  Ok(ExtensionTypeParam::new(name.span(), name))
}

/// Parses one nonempty angle-delimited GraphQLx extension generic list.
///
/// `<>` is refused at its `>`, against a name.
pub fn extension_type_generics<'inp, C: GraphqlxContext<'inp>>(
  inp: &mut GraphqlxInput<'inp, C>,
) -> PResult<'inp, ExtensionTypeGenerics<C::Slice, SimpleSpan, C::Alloc>, C> {
  let (span, params) = angles(inp, Expectation::Name, |inp, _, params| {
    params.push(extension_type_param(inp)?);
    Ok(true)
  })?;
  Ok(ExtensionTypeGenerics::new(span, params))
}

/// Parses one nonempty angle-delimited GraphQLx executable generic list.
///
/// `<>` is refused at its `>`, against a name.
pub fn executable_definition_type_generics<'inp, C: GraphqlxContext<'inp>>(
  inp: &mut GraphqlxInput<'inp, C>,
) -> PResult<'inp, ExecutableDefinitionTypeGenerics<C::Slice, SimpleSpan, C::Alloc>, C> {
  let (span, names) = angles(inp, Expectation::Name, |inp, _, names| {
    names.push(take_name(inp)?);
    Ok(true)
  })?;
  Ok(ExecutableDefinitionTypeGenerics::new(span, names))
}

/// The executable generic list at the head, or `None` where no `<` is.
#[inline]
pub(super) fn eat_executable_definition_type_generics<'inp, C: GraphqlxContext<'inp>>(
  inp: &mut GraphqlxInput<'inp, C>,
) -> PResult<'inp, Option<ExecutableDefinitionTypeGenerics<C::Slice, SimpleSpan, C::Alloc>>, C> {
  if inp.at(Kind::LAngle)? {
    executable_definition_type_generics(inp).map(Some)
  } else {
    Ok(None)
  }
}

/// Parses what follows a definition's name: its declared generic parameters, if it has any.
#[inline]
fn definition_name_after<'inp, C: GraphqlxContext<'inp>>(
  inp: &mut GraphqlxInput<'inp, C>,
  name: Name<C::Slice>,
) -> PResult<'inp, DefinitionName<C::Slice, SimpleSpan, C::Alloc>, C> {
  let generics = if inp.at(Kind::LAngle)? {
    Some(definition_type_generics(inp)?)
  } else {
    None
  };
  let span = SimpleSpan::new(name.span().start(), inp.offset());
  Ok(DefinitionName::new(span, name, generics))
}

/// The definition name at the head, or `None` where no name is.
#[inline]
pub(super) fn eat_definition_name<'inp, C: GraphqlxContext<'inp>>(
  inp: &mut GraphqlxInput<'inp, C>,
) -> PResult<'inp, Option<DefinitionName<C::Slice, SimpleSpan, C::Alloc>>, C> {
  match eat_name(inp)? {
    Some(name) => definition_name_after(inp, name).map(Some),
    None => Ok(None),
  }
}

/// Parses a committed GraphQLx definition name with optional declared generic parameters.
#[inline]
pub fn definition_name<'inp, C: GraphqlxContext<'inp>>(
  inp: &mut GraphqlxInput<'inp, C>,
) -> PResult<'inp, DefinitionName<C::Slice, SimpleSpan, C::Alloc>, C> {
  let name = take_name(inp)?;
  definition_name_after(inp, name)
}

/// Parses a GraphQLx extension path with optional generic arguments.
pub fn extension_name<'inp, C: GraphqlxContext<'inp>>(
  inp: &mut GraphqlxInput<'inp, C>,
) -> PResult<'inp, ExtensionName<C::Slice, SimpleSpan, C::Alloc>, C> {
  let path = path(inp)?;
  let generics = if inp.at(Kind::LAngle)? {
    Some(extension_type_generics(inp)?)
  } else {
    None
  };
  let span = SimpleSpan::new(path.span().start(), inp.offset());
  Ok(ExtensionName::new(span, path, generics))
}

/// Parses a GraphQLx executable definition name with optional generic names.
///
/// # `Name` but not `on`, and why the exclusion is here
///
/// This node **is** the fragment-name production: a fragment definition is the only executable
/// definition whose name is an [`ExecutableDefinitionName`] — an operation's is a
/// `DefinitionName` — and this is its only caller. So the draft's `FragmentName : Name but not
/// on` has one home in this dialect, and it is a narrower one than the vanilla dialect's: there
/// the name is a bare token of the definition and the exclusion has to sit in
/// `fragment_definition` itself. The `on` stays, so that a surrounding production keeps it for
/// recovery or dispatch.
pub fn executable_definition_name<'inp, C: GraphqlxContext<'inp>>(
  inp: &mut GraphqlxInput<'inp, C>,
) -> PResult<'inp, ExecutableDefinitionName<C::Slice, SimpleSpan, C::Alloc>, C> {
  if peek_keyword(inp)? == Some(ContextualKeyword::On) {
    return Err(unexpected(inp, Expectation::FragmentName));
  }
  let name = take_name(inp)?;
  let generics = eat_executable_definition_type_generics(inp)?;
  let span = SimpleSpan::new(name.span().start(), inp.offset());
  Ok(ExecutableDefinitionName::new(span, name, generics))
}

/// Parses a GraphQLx path followed by optional recursive type arguments.
pub fn type_path<'inp, C: GraphqlxContext<'inp>>(
  inp: &mut GraphqlxInput<'inp, C>,
) -> PResult<'inp, TypePath<C::Slice, SimpleSpan, C::Alloc>, C> {
  let path = path(inp)?;
  type_path_after(inp, path)
}

/// Parses the type path that begins with the name `first`: one with no root.
#[inline]
pub(super) fn relative_type_path<'inp, C: GraphqlxContext<'inp>>(
  inp: &mut GraphqlxInput<'inp, C>,
  first: Name<C::Slice>,
) -> PResult<'inp, TypePath<C::Slice, SimpleSpan, C::Alloc>, C> {
  let path = relative_path(inp, first)?;
  type_path_after(inp, path)
}

/// Parses what follows the path of a type path: its type arguments, if it has any.
#[inline]
pub(super) fn type_path_after<'inp, C: GraphqlxContext<'inp>>(
  inp: &mut GraphqlxInput<'inp, C>,
  path: Path<C::Slice, SimpleSpan, C::Alloc>,
) -> PResult<'inp, TypePath<C::Slice, SimpleSpan, C::Alloc>, C> {
  let generics = eat_type_generics(inp)?;
  let span = SimpleSpan::new(path.span().start(), inp.offset());
  Ok(TypePath::new(span, path, generics))
}

/// Parses one committed GraphQLx `where` predicate.
///
/// A predicate is `TypePath ':' TypePath ('&' TypePath)*`.
pub fn where_predicate<'inp, C: GraphqlxContext<'inp>>(
  inp: &mut GraphqlxInput<'inp, C>,
) -> PResult<'inp, WherePredicate<C::Slice, SimpleSpan, C::Alloc>, C> {
  let bounded_type = type_path(inp)?;
  mark(inp, Kind::Colon)?;
  let first = type_path(inp)?;
  let mut bounds = list_of(inp, first)?;
  while inp.eat(Kind::Ampersand)?.is_some() {
    make_room(inp, &mut bounds)?;
    bounds.push(type_path(inp)?);
  }
  let span = SimpleSpan::new(bounded_type.span().start(), inp.offset());
  Ok(WherePredicate::new(span, bounded_type, bounds))
}

/// Does another predicate follow the last one of a clause that belongs to a definition at `place`?
///
/// It does where the next two tokens open one: a name followed by `:` or `::`, or a root's sigil
/// followed by its `::`. A name followed by `<` heads a predicate whose type takes arguments, so an
/// error inside them is the clause's; but where an executable definition may begin behind the
/// clause, an operation's or a fragment's keyword followed by `<` may head it, `fragment<U> F`, and
/// there [`angles_end_the_clause`] decides. Any other pair ends the clause, which has no terminator
/// of its own.
///
/// The second token is looked at only behind one that may head a predicate. A look tells nothing and
/// takes nothing, so a token behind the clause's end is read by what reads there. For a stop of the
/// lexer's at the second token the answer is yes: the predicate comes to it, and it is told there.
fn goes_on_with_a_predicate<'inp, C: GraphqlxContext<'inp>>(
  inp: &mut GraphqlxInput<'inp, C>,
  place: Place,
) -> PResult<'inp, bool, C> {
  let Some(head) = inp.head()? else {
    return Ok(false);
  };
  let (first, text) = (head.kind(), head.text());
  if !matches!(
    first,
    Kind::Identifier | Kind::Tilde | Kind::Caret | Kind::DotDot
  ) {
    return Ok(false);
  }
  let second = match inp.kinds::<2>() {
    Ok([_, second]) => second,
    Err(Failure::Halt(Halt::Lexer { .. })) => return Ok(true),
    Err(failure) => return Err(failure),
  };
  Ok(match (first, second) {
    (_, Some(Kind::PathSeparator)) | (Kind::Identifier, Some(Kind::Colon)) => true,
    (Kind::Identifier, Some(Kind::LAngle)) => {
      !(place.admits_executable()
        && heads_an_item_with_angles(contextual_keyword(text.as_ref()))
        && angles_end_the_clause(inp)?)
    }
    _ => false,
  })
}

/// Whether the `<` behind the name at the head closes with no `:` behind its `>`, so that the item
/// behind the clause starts at the name.
///
/// Every `<` opens one more and every `>` closes one, across the tokens a type's arguments are
/// written with: names, `::`, a root's sigils, `[`, `]` and `!`. Any other token, or the end of the
/// source, stands in no type's arguments, and the item starts there. The lossless layer's
/// `where_goes_on` reads the same tokens the same way, so both layers decide a predicate behind an
/// item's keyword alike, and report the same first error.
///
/// A stop of the lexer's is no token and no end of the source: the answer is `false`, and the
/// predicate read behind meets the stop where it stands and tells it. Every other stop is the look's
/// answer as well.
fn angles_end_the_clause<'inp, C: GraphqlxContext<'inp>>(
  inp: &mut GraphqlxInput<'inp, C>,
) -> PResult<'inp, bool, C> {
  fn look<'inp, C: GraphqlxContext<'inp>>(mut ahead: Ahead<'_, 'inp, C>) -> PResult<'inp, bool, C> {
    // The name at the head.
    ahead.next()?;
    let mut open = 0usize;
    while let Some(kind) = ahead.next()? {
      match kind {
        Kind::LAngle => open += 1,
        Kind::RAngle => {
          open = open.saturating_sub(1);
          if open == 0 {
            return Ok(ahead.next()? != Some(Kind::Colon));
          }
        }
        Kind::Identifier
        | Kind::PathSeparator
        | Kind::Tilde
        | Kind::DotDot
        | Kind::Caret
        | Kind::LBracket
        | Kind::RBracket
        | Kind::Bang => {}
        _ => break,
      }
    }
    Ok(true)
  }

  match look(inp.ahead()) {
    Err(Failure::Halt(Halt::Lexer { .. })) => Ok(false),
    answer => answer,
  }
}

/// Parses the predicates of a `where` clause whose keyword, taken already, is at `start`. `place`
/// says where the definition stands that the clause belongs to.
fn where_clause_after_keyword<'inp, C: GraphqlxContext<'inp>>(
  inp: &mut GraphqlxInput<'inp, C>,
  start: usize,
  place: Place,
) -> PResult<'inp, WhereClause<C::Slice, SimpleSpan, C::Alloc>, C> {
  let first = where_predicate(inp)?;
  let mut predicates = list_of(inp, first)?;
  while goes_on_with_a_predicate(inp, place)? {
    make_room(inp, &mut predicates)?;
    predicates.push(where_predicate(inp)?);
  }
  Ok(WhereClause::new(inp.since(start), predicates))
}

/// The `where` clause at the head, or `None` where no `where` is. `place` says where the definition
/// stands that the clause belongs to: where no executable definition may begin behind it, a name
/// spelled like an operation's or a fragment's keyword with a `<` behind it heads a predicate.
#[inline]
pub(super) fn eat_where_clause<'inp, C: GraphqlxContext<'inp>>(
  inp: &mut GraphqlxInput<'inp, C>,
  place: Place,
) -> PResult<'inp, Option<WhereClause<C::Slice, SimpleSpan, C::Alloc>>, C> {
  match eat_keyword(inp, ContextualKeyword::Where)? {
    Some(keyword) => where_clause_after_keyword(inp, keyword.start(), place).map(Some),
    None => Ok(None),
  }
}

/// Parses a committed GraphQLx `where` clause with one or more predicates.
///
/// Continuation recognizes only a structural type-path prefix before parsing,
/// leaving the next ordinary definition untouched.
pub fn where_clause<'inp, C: GraphqlxContext<'inp>>(
  inp: &mut GraphqlxInput<'inp, C>,
) -> PResult<'inp, WhereClause<C::Slice, SimpleSpan, C::Alloc>, C> {
  match eat_where_clause(inp, Place::Mixed)? {
    Some(clause) => Ok(clause),
    None => Err(unexpected(inp, Expectation::Keyword("where"))),
  }
}

graphqlx_api! {
  /// Parses one committed GraphQLx definition generic parameter.
  S in A, DefinitionTypeParam<S, SimpleSpan, Type<S, SimpleSpan, A>>, definition_type_param;

  /// Parses one nonempty angle-delimited GraphQLx definition generic list.
  S in A, DefinitionTypeGenerics<S, SimpleSpan, A>, definition_type_generics;

  /// Parses one committed GraphQLx extension generic argument.
  S, ExtensionTypeParam<S>, extension_type_param;

  /// Parses one nonempty angle-delimited GraphQLx extension generic list.
  S in A, ExtensionTypeGenerics<S, SimpleSpan, A>, extension_type_generics;

  /// Parses one nonempty angle-delimited GraphQLx executable generic list.
  S in A, ExecutableDefinitionTypeGenerics<S, SimpleSpan, A>, executable_definition_type_generics;

  /// Parses a GraphQLx definition name with optional declared generic parameters.
  S in A, DefinitionName<S, SimpleSpan, A>, definition_name;

  /// Parses a GraphQLx extension path with optional generic arguments.
  S in A, ExtensionName<S, SimpleSpan, A>, extension_name;

  /// Parses a GraphQLx executable definition name with optional generic names.
  S in A, ExecutableDefinitionName<S, SimpleSpan, A>, executable_definition_name;

  /// Parses a GraphQLx path followed by optional recursive type arguments.
  S in A, TypePath<S, SimpleSpan, A>, type_path;

  /// Parses one committed GraphQLx `where` predicate.
  S in A, WherePredicate<S, SimpleSpan, A>, where_predicate;

  /// Parses one committed GraphQLx `where` clause.
  S in A, WhereClause<S, SimpleSpan, A>, where_clause;
}

#[cfg(test)]
mod tests;
