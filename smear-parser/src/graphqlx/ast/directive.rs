//! GraphQLx directive AST aliases.

use std::alloc::Global;
use tokora::SimpleSpan;

use super::{Arguments, ConstArguments, DefaultVec, TypePath};

/// A GraphQLx directive with executable arguments and a generic-capable path.
pub type Directive<S, Span = SimpleSpan, A = Global> =
  crate::directive::Directive<TypePath<S, Span, A>, Arguments<S, Span, A>, Span>;

/// A GraphQLx directive with constant arguments and a generic-capable path.
pub type ConstDirective<S, Span = SimpleSpan, A = Global> =
  crate::directive::Directive<TypePath<S, Span, A>, ConstArguments<S, Span, A>, Span>;

/// A collection of GraphQLx executable directives.
pub type Directives<
  S,
  Span = SimpleSpan,
  A = Global,
  Container = DefaultVec<Directive<S, Span, A>, A>,
> = crate::directive::Directives<Directive<S, Span, A>, Container, Span>;

/// A collection of GraphQLx constant directives.
pub type ConstDirectives<
  S,
  Span = SimpleSpan,
  A = Global,
  Container = DefaultVec<ConstDirective<S, Span, A>, A>,
> = crate::directive::Directives<ConstDirective<S, Span, A>, Container, Span>;
