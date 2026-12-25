//! GraphQLx executable-definition AST aliases and enums.

use core::alloc::Allocator;
use derive_more::{Display, From, IsVariant, TryUnwrap, Unwrap};
use std::alloc::Global;
use tokora::{
  SimpleSpan,
  span::{AsSpan, IntoSpan},
};

use super::{
  ConstDirectives, Constrained, DefaultInputValue, DefaultVec, DefinitionName, Directives,
  ExecutableDefinitionHeader, ExecutableDefinitionName, ExecutableDefinitionTypeGenerics,
  SelectionSet, StringValue, Type, TypeCondition, VariableValue, WhereClause,
};
use crate::value::node_traits;

/// A GraphQLx node with an optional leading string description.
pub type Described<T, S, Span = SimpleSpan> =
  crate::executable::Described<T, StringValue<S, Span>, Span>;

/// A GraphQLx variable definition in an executable operation.
pub type VariableDefinition<S, Span = SimpleSpan, A = Global, Ty = Type<S, Span, A>> =
  crate::executable::VariableDefinition<
    VariableValue<S, Span>,
    Ty,
    DefaultInputValue<S, Span, A>,
    ConstDirectives<S, Span, A>,
    Span,
  >;

/// A described GraphQLx variable definition.
pub type DescribedVariableDefinition<S, Span = SimpleSpan, A = Global, Ty = Type<S, Span, A>> =
  Described<VariableDefinition<S, Span, A, Ty>, S, Span>;

/// A collection of GraphQLx variable definitions.
pub type VariablesDefinition<
  S,
  Span = SimpleSpan,
  A = Global,
  Ty = Type<S, Span, A>,
  Container = DefaultVec<DescribedVariableDefinition<S, Span, A, Ty>, A>,
> = crate::executable::VariablesDefinition<
  DescribedVariableDefinition<S, Span, A, Ty>,
  Span,
  Container,
>;

/// The GraphQLx operation keyword (`query`, `mutation`, or `subscription`).
///
/// # Not a map key reachable through `&str`
///
/// Every variant carries a span and this type derives `Eq` and `Hash` over it, while
/// [`as_str`](Self::as_str) answers a per-variant **constant** — so the `Borrow<str>` impl this
/// type used to carry promised an agreement that does not hold in either direction. Gone, and the
/// map below does not compile:
///
/// ```compile_fail,E0308
/// use std::collections::HashMap;
/// use smear_parser::graphqlx::ast::OperationType;
///
/// let map: HashMap<OperationType, ()> = HashMap::new();
/// let _ = map.get("query");
/// ```
///
/// Use [`as_str`](Self::as_str) or `AsRef<str>` and key a `HashMap<&str, _>` on that.
///
/// Per this repository's convention the error code is checked only under a nightly
/// `cargo test --doc`; on stable the assertion is that the snippet does not compile at all.
#[derive(Debug, Display, Clone, PartialEq, Eq, Hash, IsVariant, TryUnwrap, Unwrap)]
#[unwrap(ref, ref_mut)]
#[try_unwrap(ref, ref_mut)]
#[non_exhaustive]
pub enum OperationType<Span = SimpleSpan> {
  /// A `query` operation.
  #[display("query")]
  Query(Span),
  /// A `mutation` operation.
  #[display("mutation")]
  Mutation(Span),
  /// A `subscription` operation.
  #[display("subscription")]
  Subscription(Span),
}

impl<Span> OperationType<Span> {
  /// Returns the operation-keyword span.
  #[inline]
  pub const fn span(&self) -> &Span {
    match self {
      Self::Query(span) | Self::Mutation(span) | Self::Subscription(span) => span,
    }
  }

  /// Returns the operation keyword spelling.
  #[inline]
  pub const fn as_str(&self) -> &'static str {
    match self {
      Self::Query(_) => "query",
      Self::Mutation(_) => "mutation",
      Self::Subscription(_) => "subscription",
    }
  }
}

impl<Span> AsSpan<Span> for OperationType<Span> {
  #[inline]
  fn as_span(&self) -> &Span {
    self.span()
  }
}

impl<Span> IntoSpan<Span> for OperationType<Span> {
  #[inline]
  fn into_span(self) -> Span {
    match self {
      Self::Query(span) | Self::Mutation(span) | Self::Subscription(span) => span,
    }
  }
}

impl<Span> AsRef<str> for OperationType<Span> {
  #[inline]
  fn as_ref(&self) -> &str {
    self.as_str()
  }
}

/// A named GraphQLx operation with optional definition generics and `where`
/// constraints on its selection set.
pub type NamedOperationDefinition<S, Span = SimpleSpan, A = Global, Ty = Type<S, Span, A>> =
  crate::executable::NamedOperationDefinition<
    DefinitionName<S, Span, A, Ty>,
    OperationType<Span>,
    VariablesDefinition<S, Span, A, Ty>,
    Directives<S, Span, A>,
    Constrained<SelectionSet<S, Span, A>, WhereClause<S, Span, A, Ty>, Span>,
    Span,
  >;

/// A GraphQLx fragment definition with implementation/name generics and an
/// optional `where` clause on its selection set.
pub type FragmentDefinition<S, Span = SimpleSpan, A = Global, Ty = Type<S, Span, A>> =
  crate::executable::FragmentDefinition<
    ExecutableDefinitionHeader<
      ExecutableDefinitionTypeGenerics<S, Span, A>,
      ExecutableDefinitionName<S, Span, A>,
      Span,
    >,
    TypeCondition<S, Span, A, Ty>,
    Directives<S, Span, A>,
    Constrained<SelectionSet<S, Span, A>, WhereClause<S, Span, A, Ty>, Span>,
    Span,
  >;

/// A GraphQLx operation definition, either named or query shorthand.
#[derive(From, IsVariant, TryUnwrap, Unwrap)]
#[unwrap(ref, ref_mut)]
#[try_unwrap(ref, ref_mut)]
#[non_exhaustive]
pub enum OperationDefinition<S, Span = SimpleSpan, A: Allocator = Global, Ty = Type<S, Span, A>> {
  /// A named `query`, `mutation`, or `subscription` operation.
  Named(NamedOperationDefinition<S, Span, A, Ty>),
  /// A query-shorthand selection set.
  Shorthand(SelectionSet<S, Span, A>),
}

node_traits!(
  OperationDefinition<S, Span, A, Ty>,
  [S, Span, Ty] in A,
  [Debug, Clone, PartialEq, Eq],
  { enum Named, Shorthand }
);

impl<S, Span, A: Allocator, Ty> OperationDefinition<S, Span, A, Ty> {
  /// Returns the complete operation span.
  #[inline]
  pub const fn span(&self) -> &Span {
    match self {
      Self::Named(operation) => operation.span(),
      Self::Shorthand(selection_set) => selection_set.span(),
    }
  }
}

impl<S, Span, A: Allocator, Ty> AsSpan<Span> for OperationDefinition<S, Span, A, Ty> {
  #[inline]
  fn as_span(&self) -> &Span {
    self.span()
  }
}

impl<S, Span, A: Allocator, Ty> IntoSpan<Span> for OperationDefinition<S, Span, A, Ty> {
  #[inline]
  fn into_span(self) -> Span {
    match self {
      Self::Named(operation) => operation.into_span(),
      Self::Shorthand(selection_set) => selection_set.into_span(),
    }
  }
}

/// A GraphQLx executable definition, either an operation or a fragment.
#[derive(From, IsVariant, TryUnwrap, Unwrap)]
#[unwrap(ref, ref_mut)]
#[try_unwrap(ref, ref_mut)]
#[non_exhaustive]
pub enum ExecutableDefinition<S, Span = SimpleSpan, A: Allocator = Global, Ty = Type<S, Span, A>> {
  /// An operation definition.
  Operation(OperationDefinition<S, Span, A, Ty>),
  /// A fragment definition.
  Fragment(FragmentDefinition<S, Span, A, Ty>),
}

node_traits!(
  ExecutableDefinition<S, Span, A, Ty>,
  [S, Span, Ty] in A,
  [Debug, Clone, PartialEq, Eq],
  { enum Operation, Fragment }
);

impl<S, Span, A: Allocator, Ty> ExecutableDefinition<S, Span, A, Ty> {
  /// Returns the complete executable-definition span.
  #[inline]
  pub const fn span(&self) -> &Span {
    match self {
      Self::Operation(operation) => operation.span(),
      Self::Fragment(fragment) => fragment.span(),
    }
  }
}

impl<S, Span, A: Allocator, Ty> AsSpan<Span> for ExecutableDefinition<S, Span, A, Ty> {
  #[inline]
  fn as_span(&self) -> &Span {
    self.span()
  }
}

impl<S, Span, A: Allocator, Ty> IntoSpan<Span> for ExecutableDefinition<S, Span, A, Ty> {
  #[inline]
  fn into_span(self) -> Span {
    match self {
      Self::Operation(operation) => operation.into_span(),
      Self::Fragment(fragment) => fragment.into_span(),
    }
  }
}

/// A top-level GraphQLx executable definition with an optional description.
pub type DescribedExecutableDefinition<S, Span = SimpleSpan, A = Global, Ty = Type<S, Span, A>> =
  Described<ExecutableDefinition<S, Span, A, Ty>, S, Span>;
