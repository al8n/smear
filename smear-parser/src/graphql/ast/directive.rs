//! GraphQL-specialized `Directive`/`Directives` AST node aliases.
//!
//! The copied carriers are shared by GraphQL-family dialects at crate level. This
//! module binds them to GraphQL names and executable or constant arguments.

use super::{Arguments, ConstArguments, DefaultVec, Name};
use std::alloc::Global;

/// A GraphQL directive with executable arguments.
///
/// Empty argument collections are represented by `None` on this node.
///
/// See the [GraphQL Directives specification](https://spec.graphql.org/draft/#sec-Language.Directives).
pub type Directive<S, A = Global> = crate::directive::Directive<Name<S>, Arguments<S, A>>;

/// Directive with constant arguments (no variables).
///
/// See the [GraphQL Directives specification](https://spec.graphql.org/draft/#sec-Language.Directives).
pub type ConstDirective<S, A = Global> = crate::directive::Directive<Name<S>, ConstArguments<S, A>>;

/// List of directives with executable arguments.
///
/// An absent collection is empty with a zero-width span and consumes no input.
///
/// See the [GraphQL Directives specification](https://spec.graphql.org/draft/#sec-Language.Directives).
pub type Directives<S, A = Global> =
  crate::directive::Directives<Directive<S, A>, DefaultVec<Directive<S, A>, A>>;

/// List of directives with constant arguments.
///
/// An absent collection is empty with a zero-width span and consumes no input.
///
/// See the [GraphQL Directives specification](https://spec.graphql.org/draft/#sec-Language.Directives).
pub type ConstDirectives<S, A = Global> =
  crate::directive::Directives<ConstDirective<S, A>, DefaultVec<ConstDirective<S, A>, A>>;
