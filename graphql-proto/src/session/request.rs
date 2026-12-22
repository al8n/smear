//! Opening requests, operation-kind admission, session limits, and open-time refusals.
//!
//! [`OpRequest`] keeps every field private and exposes a single constructor, [`OpRequest::new`],
//! so transport crates can confine who constructs an opening request by source census.

use core::{fmt, num::NonZeroU32};

use derive_more::{IsVariant, TryUnwrap, Unwrap};

use crate::{Limits, Owned, RequestErrorResult, coerce::Input, cost::PreparedCost};

use super::Space;

/// The default per-operation field-lending quantum for [`SessionLimits`].
const DEFAULT_QUANTUM: NonZeroU32 = NonZeroU32::new(16).expect("16 is non-zero");

/// One of GraphQL's three operation kinds.
#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash, IsVariant)]
pub enum OperationKind {
  /// A GraphQL `query` operation (including shorthand `{ … }` syntax).
  Query,
  /// A GraphQL `mutation` operation.
  Mutation,
  /// A GraphQL `subscription` operation.
  Subscription,
}

impl OperationKind {
  #[inline]
  const fn bit(self) -> u8 {
    match self {
      Self::Query => 1 << 0,
      Self::Mutation => 1 << 1,
      Self::Subscription => 1 << 2,
    }
  }
}

impl fmt::Display for OperationKind {
  fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
    f.write_str(match self {
      Self::Query => "query",
      Self::Mutation => "mutation",
      Self::Subscription => "subscription",
    })
  }
}

/// Bitset of [`OperationKind`]s a transport permits for an opening request.
///
/// Built from the associated constants [`QUERY`](Self::QUERY), [`MUTATION`](Self::MUTATION),
/// [`SUBSCRIPTION`](Self::SUBSCRIPTION) and [`ALL`](Self::ALL), combined with
/// [`union`](Self::union).
#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
pub struct OperationKinds(u8);

impl OperationKinds {
  /// Permits GraphQL `query` operations.
  pub const QUERY: Self = Self(OperationKind::Query.bit());
  /// Permits GraphQL `mutation` operations.
  pub const MUTATION: Self = Self(OperationKind::Mutation.bit());
  /// Permits GraphQL `subscription` operations.
  pub const SUBSCRIPTION: Self = Self(OperationKind::Subscription.bit());
  /// Permits all three GraphQL operation kinds.
  pub const ALL: Self = Self(
    OperationKind::Query.bit() | OperationKind::Mutation.bit() | OperationKind::Subscription.bit(),
  );

  /// Returns the union of `self` and `other`.
  #[inline]
  #[must_use]
  pub const fn union(self, other: Self) -> Self {
    Self(self.0 | other.0)
  }

  /// Returns whether this set permits `kind`.
  #[inline]
  pub const fn contains(self, kind: OperationKind) -> bool {
    (self.0 & kind.bit()) != 0
  }
}

/// Capacity and scheduling limits for a [`Session`](super::Session).
#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
pub struct SessionLimits {
  max_ops: u32,
  quantum: NonZeroU32,
}

impl SessionLimits {
  /// Creates session limits allowing at most `max_ops` live operations (reserved and open
  /// together) and the default per-operation round-robin quantum (`16`).
  #[inline]
  pub const fn new(max_ops: u32) -> Self {
    Self {
      max_ops,
      quantum: DEFAULT_QUANTUM,
    }
  }

  /// Sets the maximum number of resolver calls lent to one operation before round-robin advances
  /// to the next open operation.
  #[inline]
  #[must_use]
  pub const fn with_quantum(mut self, quantum: NonZeroU32) -> Self {
    self.quantum = quantum;
    self
  }

  /// Returns the maximum number of live operations (reserved and open together).
  #[inline]
  pub const fn max_ops(&self) -> u32 {
    self.max_ops
  }

  /// Returns the per-operation round-robin quantum.
  #[inline]
  pub const fn quantum(&self) -> NonZeroU32 {
    self.quantum
  }
}

/// Why [`Session::open`](super::Session::open) refused to open an operation.
///
/// Separating the refusal stages lets transports map each stage according to its protocol:
/// for example, SSE streams coercion errors (and validation/cost refusals under exact
/// `Accept: text/event-stream`) while answering `GetOperation` failures with HTTP 400 JSON, and
/// `graphql-transport-ws` answers coercion errors with `next` + `complete` while answering
/// `GetOperation` and cost refusals with `error`.
///
/// [`NotReserved`](Self::NotReserved) is not one of those stages. It reports how the caller used
/// the session rather than anything the client sent, so a transport writes nothing for it.
#[derive(IsVariant, Unwrap, TryUnwrap)]
#[unwrap(ref, ref_mut)]
#[try_unwrap(ref, ref_mut)]
#[non_exhaustive]
pub enum OpenRefusal<V> {
  /// Draft §6.1 `GetOperation` or a structural [`Executor::start`](crate::Executor::start)
  /// refusal (no operation, an unknown or ambiguous operation name, a missing root type, or
  /// `StartError::NoSourceField`). Validated subscription source-creation failures surface as
  /// [`Output::Failed`](super::Output::Failed) instead.
  Request(RequestErrorResult<V>),
  /// Draft §6.1 variable coercion refused one or more variable values.
  Variables(RequestErrorResult<V>),
  /// [`cost::measure`](crate::cost::measure) refused the operation (complexity ceiling, selection
  /// depth ceiling, or disabled introspection).
  Cost(RequestErrorResult<V>),
  /// The selected operation's [`OperationKind`] is not permitted by [`OpRequest`]'s allowed kinds.
  KindNotAllowed(OperationKind),
  /// The [`OpId`](super::OpId) names no reservation: its operation is already open, or it was
  /// cancelled, refused or ended.
  ///
  /// Nothing of the request was read and no operation changed: one already open under the id keeps
  /// running. This is the caller's own sequencing, so it carries no error result to send. A client
  /// that completed the id meanwhile, for one, must hear nothing more about it.
  #[unwrap(ignore)]
  #[try_unwrap(ignore)]
  NotReserved,
}

impl<V> fmt::Debug for OpenRefusal<V> {
  fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
    match self {
      Self::Request(result) => f.debug_tuple("Request").field(result).finish(),
      Self::Variables(result) => f.debug_tuple("Variables").field(result).finish(),
      Self::Cost(result) => f.debug_tuple("Cost").field(result).finish(),
      Self::KindNotAllowed(kind) => f.debug_tuple("KindNotAllowed").field(kind).finish(),
      Self::NotReserved => f.write_str("NotReserved"),
    }
  }
}

impl<V> fmt::Display for OpenRefusal<V> {
  fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
    match self {
      Self::Request(result) | Self::Variables(result) | Self::Cost(result) => {
        for (idx, entry) in result.errors().enumerate() {
          if idx > 0 {
            f.write_str("; ")?;
          }
          fmt::Display::fmt(&entry, f)?;
        }
        Ok(())
      }
      Self::KindNotAllowed(kind) => write!(f, "operation kind `{kind}` is not allowed"),
      Self::NotReserved => f.write_str("the operation id names no reservation"),
    }
  }
}

impl<V> core::error::Error for OpenRefusal<V> {}

/// Everything [`Session::open`](super::Session::open) needs to open one reserved operation.
///
/// Every field is private and [`new`](Self::new) is the sole constructor, so callers cannot
/// fabricate or mutate a request piecemeal and transport crates can fence construction sites.
pub struct OpRequest<'i, S, Sp: Space, C, I: Input> {
  holder: Owned<S>,
  operation_name: Option<&'i str>,
  variables: &'i I,
  space: Sp,
  root: Sp::Value,
  context: C,
  kinds: OperationKinds,
  cost: Option<&'i PreparedCost>,
  limits: Limits,
}

impl<'i, S, Sp: Space, C, I: Input> OpRequest<'i, S, Sp, C, I> {
  /// Builds an opening request from its validated holder, operation selection, raw request
  /// variables, application space, root value, per-op context, allowed operation kinds, optional
  /// prepared cost plan, and executor limits.
  #[allow(
    clippy::too_many_arguments,
    reason = "single constructor pins every opening input at one census-watched call site"
  )]
  #[inline]
  pub const fn new(
    holder: Owned<S>,
    operation_name: Option<&'i str>,
    variables: &'i I,
    space: Sp,
    root: Sp::Value,
    context: C,
    kinds: OperationKinds,
    cost: Option<&'i PreparedCost>,
    limits: Limits,
  ) -> Self {
    Self {
      holder,
      operation_name,
      variables,
      space,
      root,
      context,
      kinds,
      cost,
      limits,
    }
  }

  #[inline]
  pub(crate) fn into_parts(self) -> OpRequestParts<'i, S, Sp, C, I> {
    OpRequestParts {
      holder: self.holder,
      operation_name: self.operation_name,
      variables: self.variables,
      space: self.space,
      root: self.root,
      context: self.context,
      kinds: self.kinds,
      cost: self.cost,
      limits: self.limits,
    }
  }
}

pub(crate) struct OpRequestParts<'i, S, Sp: Space, C, I: Input> {
  pub(crate) holder: Owned<S>,
  pub(crate) operation_name: Option<&'i str>,
  pub(crate) variables: &'i I,
  pub(crate) space: Sp,
  pub(crate) root: Sp::Value,
  pub(crate) context: C,
  pub(crate) kinds: OperationKinds,
  pub(crate) cost: Option<&'i PreparedCost>,
  pub(crate) limits: Limits,
}
