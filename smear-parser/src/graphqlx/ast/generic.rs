//! GraphQLx bindings for the shared generic-definition carriers.
//!
//! Each list here lies in the allocator `A`. The aliases whose names end in `Of` take the containers
//! themselves, whatever those are.

use std::alloc::Global;
use tokora::SimpleSpan;

use super::{DefaultVec, Name, Path, PathOf, Type};

/// A declared GraphQLx generic type parameter with an optional default type.
pub type DefinitionTypeParam<S, Span = SimpleSpan, Ty = Type<S, Span>> =
  crate::generic::DefinitionTypeParam<Name<S, Span>, Ty, Span>;

/// An angle-delimited list of declared GraphQLx generic type parameters.
pub type DefinitionTypeGenerics<S, Span = SimpleSpan, A = Global, Ty = Type<S, Span, A>> =
  DefinitionTypeGenericsOf<S, Span, Ty, DefaultVec<DefinitionTypeParam<S, Span, Ty>, A>>;

/// [`DefinitionTypeGenerics`] in a container of any kind.
pub type DefinitionTypeGenericsOf<S, Span, Ty, Container> =
  crate::generic::DefinitionTypeGenerics<DefinitionTypeParam<S, Span, Ty>, Span, Container>;

/// A GraphQLx generic argument in a type-system extension.
pub type ExtensionTypeParam<S, Span = SimpleSpan> =
  crate::generic::ExtensionTypeParam<Name<S, Span>, Span>;

/// An angle-delimited list of GraphQLx generic arguments on a type-system extension.
pub type ExtensionTypeGenerics<S, Span = SimpleSpan, A = Global> =
  ExtensionTypeGenericsOf<S, Span, DefaultVec<ExtensionTypeParam<S, Span>, A>>;

/// [`ExtensionTypeGenerics`] in a container of any kind.
pub type ExtensionTypeGenericsOf<S, Span, Container> =
  crate::generic::ExtensionTypeGenerics<ExtensionTypeParam<S, Span>, Span, Container>;

/// An angle-delimited list of GraphQLx generic names in executable syntax.
pub type ExecutableDefinitionTypeGenerics<S, Span = SimpleSpan, A = Global> =
  ExecutableDefinitionTypeGenericsOf<S, Span, DefaultVec<Name<S, Span>, A>>;

/// [`ExecutableDefinitionTypeGenerics`] in a container of any kind.
pub type ExecutableDefinitionTypeGenericsOf<S, Span, Container> =
  crate::generic::ExecutableDefinitionTypeGenerics<Name<S, Span>, Span, Container>;

/// A GraphQLx definition name with optional declared generic parameters.
pub type DefinitionName<S, Span = SimpleSpan, A = Global, Ty = Type<S, Span, A>> =
  DefinitionNameOf<S, Span, Ty, DefaultVec<DefinitionTypeParam<S, Span, Ty>, A>>;

/// [`DefinitionName`] with its parameters in a container of any kind.
pub type DefinitionNameOf<S, Span, Ty, Container> = crate::generic::DefinitionName<
  Name<S, Span>,
  DefinitionTypeGenericsOf<S, Span, Ty, Container>,
  Span,
>;

/// A GraphQLx extension path with optional generic arguments.
pub type ExtensionName<S, Span = SimpleSpan, A = Global> = ExtensionNameOf<
  S,
  Span,
  DefaultVec<Name<S, Span>, A>,
  DefaultVec<ExtensionTypeParam<S, Span>, A>,
>;

/// [`ExtensionName`] with its path and its arguments in containers of any kind.
pub type ExtensionNameOf<S, Span, PathContainer, Container> = crate::generic::ExtensionName<
  PathOf<S, Span, PathContainer>,
  ExtensionTypeGenericsOf<S, Span, Container>,
  Span,
>;

/// A GraphQLx executable definition name with optional generic names.
pub type ExecutableDefinitionName<S, Span = SimpleSpan, A = Global> =
  ExecutableDefinitionNameOf<S, Span, DefaultVec<Name<S, Span>, A>>;

/// [`ExecutableDefinitionName`] with its generic names in a container of any kind.
pub type ExecutableDefinitionNameOf<S, Span, Container> = crate::generic::ExecutableDefinitionName<
  Name<S, Span>,
  ExecutableDefinitionTypeGenericsOf<S, Span, Container>,
  Span,
>;

/// The leading generic declaration and name of a GraphQLx executable definition.
pub type ExecutableDefinitionHeader<ImplementationGenerics, Name, Span = SimpleSpan> =
  crate::generic::ExecutableDefinitionHeader<ImplementationGenerics, Name, Span>;

/// A namespaced GraphQLx path with optional recursive generic type arguments.
///
/// The type arguments lie in a plain `Vec`, unlike those inside
/// [`DefinitionTypePath`](super::DefinitionTypePath), and the difference is which of the two is on
/// a recursion. A [`Type`] holds a `DefinitionTypePath`, so *its* argument list closes a cycle and
/// carries the release. Nothing reachable from a `Type` holds one of these, so dropping this one
/// drops a flat list of types, each of which carries its own release; a container here would buy
/// nothing and would put a `Nestable` bound on every carrier generic over `Ty`.
pub type TypePath<S, Span = SimpleSpan, A = Global, Ty = Type<S, Span, A>> =
  crate::generic::TypePath<
    Path<S, Span, A>,
    crate::ty::TypeGenerics<Ty, Span, DefaultVec<Ty, A>>,
    Span,
  >;

/// [`TypePath`] with its path and its type arguments in containers of any kind.
pub type TypePathOf<S, Span, Ty, PathContainer, TypeContainer> = crate::generic::TypePath<
  PathOf<S, Span, PathContainer>,
  crate::ty::TypeGenerics<Ty, Span, TypeContainer>,
  Span,
>;

/// A GraphQLx fragment-reference path with optional type arguments.
pub type FragmentTypePath<S, Span = SimpleSpan, A = Global, Ty = Type<S, Span, A>> =
  TypePath<S, Span, A, Ty>;

/// A GraphQLx `where` predicate over a bounded type path.
pub type WherePredicate<S, Span = SimpleSpan, A = Global, Ty = Type<S, Span, A>> =
  WherePredicateOf<TypePath<S, Span, A, Ty>, Span, DefaultVec<TypePath<S, Span, A, Ty>, A>>;

/// [`WherePredicate`] over type paths of any kind, with its bounds in a container of any kind.
pub type WherePredicateOf<TypePath, Span, BoundContainer> =
  crate::generic::WherePredicate<TypePath, Span, BoundContainer>;

/// A GraphQLx `where` clause containing one or more predicates.
pub type WhereClause<S, Span = SimpleSpan, A = Global, Ty = Type<S, Span, A>> = WhereClauseOf<
  WherePredicate<S, Span, A, Ty>,
  Span,
  DefaultVec<WherePredicate<S, Span, A, Ty>, A>,
>;

/// [`WhereClause`] over predicates of any kind, in a container of any kind.
pub type WhereClauseOf<Predicate, Span, PredicateContainer> =
  crate::generic::WhereClause<Predicate, Span, PredicateContainer>;

/// A GraphQLx target carrying an optional `where` clause.
pub type Constrained<Target, Clause, Span = SimpleSpan> =
  crate::generic::Constrained<Target, Clause, Span>;
