//! Resolver dispatch, deferred field answers, output lending, and session actions.
//!
//! A [`Session`](super::Session) multiplexes many [`Executor`](crate::Executor) instances under
//! one visitor ([`Resolve`]) and one output sink ([`Output`] / [`Flow`]). Each lent field request
//! carries a [`FieldCx`] whose [`ResolveToken`] routes a late answer back through
//! [`Session::handle_resolved`](super::Session::handle_resolved) or
//! [`Session::handle_field_error`](super::Session::handle_field_error), while subscription sources
//! route through [`OpId`].

use core::{fmt, marker::PhantomData};
use std::boxed::Box;

use derive_more::{IsVariant, TryUnwrap, Unwrap};

use crate::{
  Extensions, FieldRequest, Hold, RequestErrorResult, Response, SourceField, coerce::Coerced,
};

use super::{OpId, ResolveToken, Space};

/// A driver's resolver visitor multiplexed across every open operation of a
/// [`Session`](super::Session).
///
/// Each method may answer synchronously ([`Resolution::Value`] or [`Resolution::Error`]) or defer
/// execution ([`Resolution::Pending`]) and answer later through the session's `handle_*` methods.
pub trait Resolve<'h, S: 'h, Sp: Space, C, H: Hold<'h, S>> {
  /// Resolves one GraphQL field request, returning an immediate answer or [`Resolution::Pending`].
  ///
  /// A pending implementation keeps `cx.token()` and later delivers its outcome via
  /// [`Session::handle_resolved`](super::Session::handle_resolved) or
  /// [`Session::handle_field_error`](super::Session::handle_field_error).
  fn field(
    &mut self,
    cx: &mut FieldCx<'_, S, Sp, C>,
    field: &FieldRequest<'_, 'h, S, Sp::Value, H>,
  ) -> Resolution<Sp::Value>;

  /// Opens the draft §6.2.3.1 source event stream for a subscription's single root field.
  ///
  /// Returning [`Resolution::Value`] opens the response stream immediately and queues
  /// [`SessionAction::SourceDemand`]. Returning [`Resolution::Error`] fails the subscription with
  /// an [`Output::Failed`] result (callers carrying value-typed error `extensions` return
  /// [`Resolution::Pending`] and deliver them via
  /// [`Session::handle_source_opened`](super::Session::handle_source_opened)). Returning
  /// [`Resolution::Pending`] keeps `cx.op()` and later answers through
  /// [`Session::handle_source_opened`](super::Session::handle_source_opened).
  fn source(
    &mut self,
    cx: &mut FieldCx<'_, S, Sp, C>,
    field: &SourceField<'_, 'h, S, Sp::Value, H>,
  ) -> Resolution<()>;
}

/// The immediate or deferred outcome returned by [`Resolve::field`] or [`Resolve::source`].
#[derive(IsVariant, Unwrap, TryUnwrap)]
#[unwrap(ref, ref_mut)]
#[try_unwrap(ref, ref_mut)]
#[non_exhaustive]
pub enum Resolution<V> {
  /// The field resolved synchronously to `V`, or the subscription source opened immediately.
  Value(V),
  /// The field or source opening failed synchronously.
  Error(FieldError<V>),
  /// Resolution is deferred until the driver calls back into the session.
  #[unwrap(ignore)]
  #[try_unwrap(ignore)]
  Pending,
}

impl<V: fmt::Debug> fmt::Debug for Resolution<V> {
  fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
    match self {
      Self::Value(value) => f.debug_tuple("Value").field(value).finish(),
      Self::Error(error) => f.debug_tuple("Error").field(error).finish(),
      Self::Pending => f.write_str("Pending"),
    }
  }
}

/// Per-call context lent to [`Resolve::field`] and [`Resolve::source`].
///
/// Carries the operation's [`OpId`], its [`ResolveToken`] (for field resolutions), the per-op
/// driver context `C`, mutable access to the operation's application [`Space`], and read access to
/// its coerced variable table.
pub struct FieldCx<'c, S, Sp: Space, C> {
  op: OpId,
  token: Option<ResolveToken>,
  context: &'c C,
  space: &'c mut Sp,
  variables: &'c Coerced<Sp::Value>,
  _source: PhantomData<fn() -> S>,
}

impl<'c, S, Sp: Space, C> FieldCx<'c, S, Sp, C> {
  #[inline]
  pub(crate) fn for_field(
    op: OpId,
    token: ResolveToken,
    context: &'c C,
    space: &'c mut Sp,
    variables: &'c Coerced<Sp::Value>,
  ) -> Self {
    Self {
      op,
      token: Some(token),
      context,
      space,
      variables,
      _source: PhantomData,
    }
  }

  #[inline]
  pub(crate) fn for_source(
    op: OpId,
    context: &'c C,
    space: &'c mut Sp,
    variables: &'c Coerced<Sp::Value>,
  ) -> Self {
    Self {
      op,
      token: None,
      context,
      space,
      variables,
      _source: PhantomData,
    }
  }

  /// Returns the operation's [`OpId`].
  #[inline]
  pub const fn op(&self) -> OpId {
    self.op
  }

  /// Returns the [`ResolveToken`] for answering a deferred field asynchronously.
  ///
  /// # Panics
  ///
  /// When called inside [`Resolve::source`], where no field request id exists; source openings are
  /// answered through [`Session::handle_source_opened`](super::Session::handle_source_opened)
  /// using [`op`](Self::op).
  #[inline]
  pub const fn token(&self) -> ResolveToken {
    match self.token {
      Some(token) => token,
      None => panic!(
        "FieldCx::token() is only available in Resolve::field; use FieldCx::op() in Resolve::source"
      ),
    }
  }

  /// Returns the field's [`ResolveToken`], or `None` when called inside [`Resolve::source`].
  #[inline]
  pub const fn try_token(&self) -> Option<ResolveToken> {
    self.token
  }

  /// Returns a shared reference to the per-operation context moved into
  /// [`OpRequest::new`](super::OpRequest::new).
  #[inline]
  pub const fn context(&self) -> &'c C {
    self.context
  }

  /// Returns a mutable reference to the operation's application [`Space`].
  #[inline]
  pub const fn space(&mut self) -> &mut Sp {
    self.space
  }

  /// Returns the operation's draft §6.1 coerced variable map.
  #[inline]
  pub const fn variables(&self) -> &'c Coerced<Sp::Value> {
    self.variables
  }
}

impl<S, Sp: Space, C> fmt::Debug for FieldCx<'_, S, Sp, C> {
  fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
    f.debug_struct("FieldCx")
      .field("op", &self.op)
      .field("token", &self.token)
      .finish_non_exhaustive()
  }
}

/// A driver-supplied error for a failed field resolution or subscription source.
///
/// Carries draft §7.1.6's `message` and an optional per-error [`Extensions`] map.
pub struct FieldError<V> {
  message: Box<str>,
  extensions: Option<Extensions<V>>,
}

impl<V> FieldError<V> {
  /// Creates a field error carrying `message` and no `extensions` map.
  #[inline]
  pub fn new(message: impl Into<Box<str>>) -> Self {
    Self {
      message: message.into(),
      extensions: None,
    }
  }

  /// Attaches a draft §7.1.6 per-error `extensions` map to this error.
  #[inline]
  #[must_use]
  pub fn with_extensions(mut self, extensions: Extensions<V>) -> Self {
    self.extensions = Some(extensions);
    self
  }

  /// Returns the error's message.
  #[inline]
  pub fn message(&self) -> &str {
    &self.message
  }

  /// Returns the attached `extensions` map, if any.
  #[inline]
  pub const fn extensions(&self) -> Option<&Extensions<V>> {
    self.extensions.as_ref()
  }

  /// Unwraps this error into its message and optional `extensions` map.
  #[inline]
  pub fn into_parts(self) -> (Box<str>, Option<Extensions<V>>) {
    (self.message, self.extensions)
  }
}

impl<V> fmt::Debug for FieldError<V> {
  fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
    f.debug_struct("FieldError")
      .field("message", &self.message)
      .field("extensions", &self.extensions)
      .finish()
  }
}

impl<V> fmt::Display for FieldError<V> {
  fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
    f.write_str(&self.message)
  }
}

impl<V> core::error::Error for FieldError<V> {}

/// How an open subscription's source event stream ended (draft §6.2.3.2).
#[derive(IsVariant, Unwrap, TryUnwrap)]
#[unwrap(ref, ref_mut)]
#[try_unwrap(ref, ref_mut)]
#[non_exhaustive]
pub enum SourceEnd<V> {
  /// The source event stream completed normally.
  #[unwrap(ignore)]
  #[try_unwrap(ignore)]
  Complete,
  /// The source event stream ended with an error.
  Error(FieldError<V>),
}

impl<V> fmt::Debug for SourceEnd<V> {
  fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
    match self {
      Self::Complete => f.write_str("Complete"),
      Self::Error(error) => f.debug_tuple("Error").field(error).finish(),
    }
  }
}

/// Whether [`Session::poll_output`](super::Session::poll_output) should offer another ready output
/// in the same call.
///
/// The visitor **always encodes the output it is handed** before returning: [`Flow::Pause`] only
/// stops further offers in the current `poll_output` call, because a [`Response`] borrows its
/// executor and is yielded at most once per execution.
#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash, IsVariant)]
#[non_exhaustive]
pub enum Flow {
  /// Keep offering any further ready outputs in this call.
  Continue,
  /// Stop after the output just encoded; remaining outputs wait for the next `poll_output` call.
  Pause,
}

/// One draft §7.1.1 execution result offered by
/// [`Session::poll_output`](super::Session::poll_output).
pub struct Next<'o, S, Sp: Space, C> {
  response: Response<'o, Sp::Value>,
  source: &'o str,
  space: &'o Sp,
  context: &'o C,
  _source: PhantomData<fn() -> S>,
}

impl<'o, S, Sp: Space, C> Next<'o, S, Sp, C> {
  #[inline]
  pub(crate) fn new(
    response: Response<'o, Sp::Value>,
    source: &'o str,
    space: &'o Sp,
    context: &'o C,
  ) -> Self {
    Self {
      response,
      source,
      space,
      context,
      _source: PhantomData,
    }
  }

  /// Returns the finished draft §7.1.1 execution result.
  #[inline]
  pub const fn response(&self) -> &Response<'o, Sp::Value> {
    &self.response
  }

  /// Returns the UTF-8 source text of the operation's document for resolving error `locations`.
  #[inline]
  pub const fn source(&self) -> &'o str {
    self.source
  }

  /// Returns a shared reference to the operation's application [`Space`] for serialising leaves.
  #[inline]
  pub const fn space(&self) -> &'o Sp {
    self.space
  }

  /// Returns a shared reference to the operation's driver context.
  #[inline]
  pub const fn context(&self) -> &'o C {
    self.context
  }
}

impl<S, Sp: Space, C> fmt::Debug for Next<'_, S, Sp, C> {
  fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
    f.debug_struct("Next")
      .field("response", &self.response)
      .field("source_len", &self.source.len())
      .finish_non_exhaustive()
  }
}

/// The draft §7.1.3 error result carried by [`Output::Failed`] when a subscription source fails to
/// open or terminates with an error.
pub struct Failed<'o, Sp: Space> {
  errors: &'o RequestErrorResult<Sp::Value>,
  source_opened: bool,
  space: &'o Sp,
}

impl<'o, Sp: Space> Failed<'o, Sp> {
  #[inline]
  pub(crate) const fn new(
    errors: &'o RequestErrorResult<Sp::Value>,
    source_opened: bool,
    space: &'o Sp,
  ) -> Self {
    Self {
      errors,
      source_opened,
      space,
    }
  }

  /// Returns the request-error result describing the source failure.
  #[inline]
  pub const fn errors(&self) -> &'o RequestErrorResult<Sp::Value> {
    self.errors
  }

  /// Returns whether the source had opened before it failed.
  ///
  /// `false` when draft §6.2.3.1 created no source stream: its arguments or its selection were
  /// refused, or [`Resolve::source`] or
  /// [`Session::handle_source_opened`](super::Session::handle_source_opened) reported an error.
  /// `true` when an open stream ended with [`SourceEnd::Error`], whether or not it had emitted an
  /// event. The two have different answers on some transports: over `graphql-transport-ws`, a
  /// source that never opened is answered with `next` and `complete`, and one that failed
  /// afterwards with `error`.
  #[inline]
  pub const fn source_opened(&self) -> bool {
    self.source_opened
  }

  /// Returns a shared reference to the operation's application [`Space`] for serialising leaf
  /// values inside per-error `extensions`.
  #[inline]
  pub const fn space(&self) -> &'o Sp {
    self.space
  }
}

impl<Sp: Space> fmt::Debug for Failed<'_, Sp> {
  fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
    f.debug_struct("Failed")
      .field("errors", &self.errors)
      .field("source_opened", &self.source_opened)
      .finish_non_exhaustive()
  }
}

/// One output item lent to [`Session::poll_output`](super::Session::poll_output)'s visitor.
#[derive(IsVariant, Unwrap, TryUnwrap)]
#[unwrap(ref, ref_mut)]
#[try_unwrap(ref, ref_mut)]
#[non_exhaustive]
pub enum Output<'o, S, Sp: Space, C> {
  /// One draft §7.1.1 execution result (for a query, a mutation, or a subscription event).
  Next(Next<'o, S, Sp, C>),
  /// Normal completion of the operation's output stream.
  #[unwrap(ignore)]
  #[try_unwrap(ignore)]
  Complete,
  /// Failure of a subscription source, either at open or while streaming;
  /// [`Failed::source_opened`] says which.
  Failed(Failed<'o, Sp>),
}

impl<S, Sp: Space, C> fmt::Debug for Output<'_, S, Sp, C> {
  fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
    match self {
      Self::Next(next) => f.debug_tuple("Next").field(next).finish(),
      Self::Complete => f.write_str("Complete"),
      Self::Failed(failed) => f.debug_tuple("Failed").field(failed).finish(),
    }
  }
}

/// One side-effect obligation queued by [`Session`](super::Session) and drained through
/// [`Session::poll_action`](super::Session::poll_action).
#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash, IsVariant, Unwrap, TryUnwrap)]
#[unwrap(ref, ref_mut)]
#[try_unwrap(ref, ref_mut)]
#[non_exhaustive]
pub enum SessionAction {
  /// Draft §6.4.4 null propagation discarded a pending field request; cancel its work.
  Abandon(ResolveToken),
  /// A subscription source stream may pull its next event (one event per demand).
  SourceDemand(OpId),
  /// The operation has lent all that it can: no field is ready, or as many are out as
  /// [`max_in_flight`](crate::Limits::max_in_flight) allows. It lends again when one of them is
  /// answered, or, in a subscription, with its next event.
  ///
  /// It is for a driver that gathers fields, to answer many of them by one call: what it has
  /// gathered of this operation can go out now. That was so when this was queued. So such a driver
  /// takes the actions before its next [`poll_resolve`](super::Session::poll_resolve). Where it has
  /// put more than one answer in since it last took them, it takes all of them before it sends
  /// anything: an [`Abandon`](Self::Abandon) of a later answer stands behind this.
  ///
  /// It stands behind each `Abandon` of its own call. It can come when nothing is left of what was
  /// gathered, or for a subscription's earlier event if actions were not taken before the next
  /// event arrived. It never comes for an operation whose fields were all answered at once, nor for
  /// one that has [ended](Self::Ended).
  RoundOver(OpId),
  /// An open operation ended (completed, failed, or cancelled); release any state tagged with it.
  Ended(OpId),
}
