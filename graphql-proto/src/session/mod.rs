//! A connection's operations, and the one op-id space they share for the connection's whole life.
//!
//! An op is one GraphQL operation: an HTTP exchange's request, an SSE stream, or a
//! `graphql-transport-ws` subscription. The session identifies each by an [`OpId`], minted when
//! the op is reserved, and routes a resolver's late answer back to it through a [`ResolveToken`].
//! Neither can be made outside the session, and the session never mints the same id twice, so an
//! answer for an op that has ended lands in no other op. Each id also carries its session's brand,
//! so one handed to another session lands in none of its ops either: that session panics.

mod request;
// `Slots`'s resolution-routing helpers are wired in the next commit; keep the narrow allowance
// until then so non-test builds compile warning-free.
#[cfg_attr(not(all(test, feature = "std")), allow(dead_code))]
mod slots;
mod space;

#[cfg(all(test, feature = "std"))]
mod tests;

use core::{fmt, mem, num::NonZeroU32};
use std::{format, vec::Vec};

use smear_parser::graphql::ast::{OperationDefinition, OperationType};

use crate::{
  Executor, Extensions, Limits, Owned, RequestError, RequestErrorResult,
  coerce::{Input, coerce_variable_values},
  cost, operation,
};

pub use request::{OpRequest, OpenRefusal, OperationKind, OperationKinds, SessionLimits};
pub use slots::{OpId, ReserveRefusal, ResolveToken};
pub use space::{OpSpace, Space};

/// Truncates `s` to at most `max_bytes` on a UTF-8 character boundary.
fn truncate_to_bytes(s: &str, max_bytes: usize) -> &str {
  if s.len() <= max_bytes {
    return s;
  }
  let mut end = max_bytes;
  while end > 0 && !s.is_char_boundary(end) {
    end -= 1;
  }
  &s[..end]
}

/// Builds a single-entry driver [`RequestErrorResult`] clamped to `limits`, never panicking even
/// under tight message or extension ceilings.
pub(crate) fn request_error_from_message<V>(
  limits: &Limits,
  message: &str,
  extensions: Option<Extensions<V>>,
) -> RequestErrorResult<V> {
  let max_bytes = limits.max_request_error_message_bytes().get() as usize;
  let clamped = truncate_to_bytes(message, max_bytes);
  let mut entry = RequestError::new(limits, clamped, &[])
    .expect("clamped message with empty locations fits limits");
  if let Some(ext) = extensions {
    entry.set_extensions(ext);
    match RequestErrorResult::from_driver(limits, entry) {
      Ok(result) => return result,
      Err(refused) => {
        // Extensions exceeded `limits`; keep the error entry without the oversized map.
        let mut entry = refused.into_error();
        let _ = entry.take_extensions();
        return RequestErrorResult::from_driver(limits, entry)
          .expect("clamped message with no extensions fits limits");
      }
    }
  }
  RequestErrorResult::from_driver(limits, entry)
    .expect("clamped message with no extensions fits limits")
}

/// One open operation stored beside its slot in [`Session`].
struct ActiveOp<S: 'static, Sp: Space, C>
where
  Sp::Value: Clone,
{
  executor: Executor<'static, S, OpSpace<Sp>, Owned<S>>,
  #[allow(dead_code, reason = "read by session::resolve in E2")]
  space: OpSpace<Sp>,
  #[allow(dead_code, reason = "lent through FieldCx and Next in E2")]
  context: C,
  kind: OperationKind,
}

/// Per-slot state kept in lockstep with [`slots::Slots`], indexed by [`OpId::index`].
enum SlotState<S: 'static, Sp: Space, C>
where
  Sp::Value: Clone,
{
  Empty,
  Reserved(OpId),
  Open(ActiveOp<S, Sp, C>),
}

/// A connection's multiplexed GraphQL operations over one lifetime-long [`OpId`] slab.
///
/// One `Session` lives for the connection's entire life across phase transitions (such as an HTTP
/// upgrade to WebSocket), so an [`OpId`] or [`ResolveToken`] from an ended operation never matches
/// a later operation that reuses the same slot index.
pub struct Session<S: 'static, Sp: Space, C>
where
  Sp::Value: Clone,
{
  slots: slots::Slots<()>,
  ops: Vec<SlotState<S, Sp, C>>,
  #[allow(
    dead_code,
    reason = "used by poll_resolve round-robin scheduling in E2"
  )]
  quantum: NonZeroU32,
}

impl<S: 'static, Sp: Space, C> fmt::Debug for Session<S, Sp, C>
where
  Sp::Value: Clone,
{
  fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
    f.debug_struct("Session")
      .field("live", &self.slots.live())
      .field("quantum", &self.quantum)
      .finish()
  }
}

impl<S: 'static, Sp: Space, C> Session<S, Sp, C>
where
  Sp::Value: Clone,
{
  /// Creates an empty session governed by `limits`.
  ///
  /// # Panics
  ///
  /// When the process has already exhausted all 2⁶⁴ − 1 session brands.
  pub fn new(limits: SessionLimits) -> Self {
    Self {
      slots: slots::Slots::new(limits.max_ops()),
      ops: Vec::new(),
      quantum: limits.quantum(),
    }
  }

  /// Updates the maximum number of live operations (reserved and open together) admitted by
  /// [`reserve`](Self::reserve).
  ///
  /// Operations already live are unaffected, even past a lower limit; new reservations are refused
  /// until the live count falls below `max`.
  #[inline]
  pub fn set_max_ops(&mut self, max: u32) {
    self.slots.set_max(max);
  }

  /// Returns how many operations are currently live (reserved and open together).
  #[inline]
  pub fn live(&self) -> u32 {
    self.slots.live()
  }

  /// Reserves a slot for a new operation before anything of the request is parsed.
  ///
  /// `key` is the client's operation id (for example, a `graphql-transport-ws` subscribe id), or
  /// `None` for keyless transports such as HTTP. Reserved operations count toward `max_ops`.
  ///
  /// # Errors
  ///
  /// - [`ReserveRefusal::Duplicate`] when another live operation already holds `key` (checked
  ///   first).
  /// - [`ReserveRefusal::Full`] when the live count has reached `max_ops` or the slab is at its
  ///   maximum index/allocation limit.
  pub fn reserve(&mut self, key: Option<&[u8]>) -> Result<OpId, ReserveRefusal> {
    let id = self.slots.reserve(key)?;
    let idx = id.index() as usize;
    if idx >= self.ops.len() {
      self.ops.resize_with(idx + 1, || SlotState::Empty);
    }
    self.ops[idx] = SlotState::Reserved(id);
    Ok(id)
  }

  /// Releases a reserved slot and its key on a refused [`open`](Self::open).
  fn release_reserved(&mut self, op: OpId) {
    let _ = self.slots.release(op);
    self.ops[op.index() as usize] = SlotState::Empty;
  }

  /// Returns the live operation (reserved or open) holding `key`, if any.
  #[inline]
  pub fn op_by_key(&self, key: &[u8]) -> Option<OpId> {
    self.slots.by_key(key)
  }

  /// Opens a reserved operation: runs draft §6.1 `GetOperation`, checks that the operation's kind
  /// is permitted by `request`, runs draft §6.1 variable coercion, runs `cost::measure` when a
  /// [`PreparedCost`](crate::cost::PreparedCost) is provided, and starts an [`Executor`] over the
  /// owned holder.
  ///
  /// Returns the selected [`OperationKind`] on success. On any refusal, releases the reserved
  /// slot and its key before returning (leaving already-open operations untouched if `op` was
  /// already open).
  ///
  /// # Errors
  ///
  /// - [`OpenRefusal::Request`] on a `GetOperation` or [`Executor::start`] refusal, or when `op`
  ///   is stale or already open.
  /// - [`OpenRefusal::KindNotAllowed`] when the selected operation's kind is not permitted.
  /// - [`OpenRefusal::Variables`] on a draft §6.1 variable coercion failure.
  /// - [`OpenRefusal::Cost`] when [`cost::measure`] refuses the operation.
  ///
  /// # Panics
  ///
  /// When `op` was minted by another [`Session`].
  #[allow(
    clippy::result_large_err,
    reason = "OpenRefusal carries RequestErrorResult directly without extra boxing"
  )]
  pub fn open<I: Input>(
    &mut self,
    op: OpId,
    request: OpRequest<'_, S, Sp, C, I>,
  ) -> Result<OperationKind, OpenRefusal<Sp::Value>>
  where
    S: AsRef<[u8]>,
  {
    let parts = request.into_parts();

    // Validate brand immediately and ensure an already-open or stale op is rejected before any
    // parsing, coercion, cost check, or slot mutation runs.
    if self.slots.get(op).is_some() {
      return Err(OpenRefusal::Request(request_error_from_message(
        &parts.limits,
        "operation is already open",
        None,
      )));
    }
    let idx = op.index() as usize;
    let is_reserved = matches!(self.ops.get(idx), Some(SlotState::Reserved(id)) if *id == op);
    if !is_reserved {
      return Err(OpenRefusal::Request(request_error_from_message(
        &parts.limits,
        "operation reservation is stale",
        None,
      )));
    }

    let (kind, space) = {
      let schema = parts.holder.schema();
      let document = parts.holder.document();

      // Step 1: Draft §6.1 `GetOperation`, metered to `limits.max_selection_visits()`.
      let mut remaining_visits = parts.limits.max_selection_visits().get();
      let op_def = match operation::find(document, parts.operation_name, || {
        if remaining_visits == 0 {
          return false;
        }
        remaining_visits -= 1;
        true
      }) {
        Ok(op_def) => op_def,
        Err(err) => {
          self.release_reserved(op);
          return Err(OpenRefusal::Request(RequestErrorResult::new(
            &parts.limits,
            err,
          )));
        }
      };

      // Step 2: Operation-kind admission before coercion, cost, or execution.
      let kind = match op_def {
        OperationDefinition::Shorthand(_) => OperationKind::Query,
        OperationDefinition::Named(named) => match named.operation_type() {
          OperationType::Query(_) => OperationKind::Query,
          OperationType::Mutation(_) => OperationKind::Mutation,
          OperationType::Subscription(_) => OperationKind::Subscription,
        },
      };
      if !parts.kinds.contains(kind) {
        self.release_reserved(op);
        return Err(OpenRefusal::KindNotAllowed(kind));
      }

      // Step 3: Draft §6.1 variable coercion.
      let mut app_space = parts.space;
      let coerced = match coerce_variable_values(schema, op_def, parts.variables, &mut app_space) {
        Ok(coerced) => coerced,
        Err(errors) => {
          self.release_reserved(op);
          return Err(OpenRefusal::Variables(
            errors.to_request_error_result(&parts.limits),
          ));
        }
      };

      // Step 4: Complexity / depth / introspection admission when configured.
      if let Some(prepared) = parts.cost
        && let Err(refusal) = cost::measure(schema, prepared, document, op_def, &coerced)
      {
        self.release_reserved(op);
        return Err(OpenRefusal::Cost(request_error_from_message(
          &parts.limits,
          &format!("{refusal}"),
          None,
        )));
      }

      (kind, OpSpace::new(app_space, coerced))
    };

    // Step 5: Construct the owned executor and start the operation.
    let mut space = space;
    let mut executor = Executor::from_holder(parts.holder, parts.limits);
    if let Err(err) = executor.start(&mut space, parts.operation_name, parts.root) {
      self.release_reserved(op);
      return Err(OpenRefusal::Request(RequestErrorResult::new(
        &parts.limits,
        err,
      )));
    }

    // Step 6: Transition the slot from reserved to open.
    let filled = self.slots.fill(op, ());
    debug_assert!(filled.is_ok(), "live reserved slot must fill");
    self.ops[idx] = SlotState::Open(ActiveOp {
      executor,
      space,
      context: parts.context,
      kind,
    });
    Ok(kind)
  }

  /// Cancels a reserved or open operation, releasing its slot and its key.
  ///
  /// A stale `op` is ignored. For an open subscription, runs draft §6.2.3.3 `unsubscribe` on the
  /// underlying executor before dropping it.
  ///
  /// # Panics
  ///
  /// When `op` was minted by another [`Session`].
  pub fn cancel(&mut self, op: OpId)
  where
    S: AsRef<[u8]>,
  {
    match self.slots.release(op) {
      None => {}
      Some(None) => {
        self.ops[op.index() as usize] = SlotState::Empty;
      }
      Some(Some(())) => {
        if let SlotState::Open(mut active) =
          mem::replace(&mut self.ops[op.index() as usize], SlotState::Empty)
          && active.kind == OperationKind::Subscription
        {
          let _ = active.executor.unsubscribe();
        }
      }
    }
  }
}
