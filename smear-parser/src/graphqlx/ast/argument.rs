//! GraphQLx argument AST aliases.

use std::alloc::Global;
use tokora::SimpleSpan;

use super::{ConstInputValue, DefaultVec, InputValue, Name};

/// A GraphQLx argument in an executable context.
pub type Argument<S, Span = SimpleSpan, A = Global> =
  crate::argument::Argument<Name<S, Span>, InputValue<S, Span, A>, Span>;

/// A collection of GraphQLx executable arguments.
pub type Arguments<
  S,
  Span = SimpleSpan,
  A = Global,
  Container = DefaultVec<Argument<S, Span, A>, A>,
> = crate::argument::ArgumentList<Argument<S, Span, A>, Container, Span>;

/// A GraphQLx argument in a constant context.
pub type ConstArgument<S, Span = SimpleSpan, A = Global> =
  crate::argument::Argument<Name<S, Span>, ConstInputValue<S, Span, A>, Span>;

/// A collection of GraphQLx constant arguments.
pub type ConstArguments<
  S,
  Span = SimpleSpan,
  A = Global,
  Container = DefaultVec<ConstArgument<S, Span, A>, A>,
> = crate::argument::ArgumentList<ConstArgument<S, Span, A>, Container, Span>;
