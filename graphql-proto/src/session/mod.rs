//! A connection's operations, and the one op-id space they share for the connection's whole life.
//!
//! An op is one GraphQL operation: an HTTP exchange's request, an SSE stream, or a
//! `graphql-transport-ws` subscription. The session identifies each by an [`OpId`], minted when
//! the op is reserved, and routes a resolver's late answer back to it through a [`ResolveToken`].
//! Neither can be made outside the session, and the session never mints the same id twice, so an
//! answer for an op that has ended lands in no other op. Each id also carries its session's brand,
//! so one handed to another session lands in none of its ops either: that session panics.

mod request;
mod resolve;
mod slots;
mod space;

#[cfg(all(test, feature = "std"))]
mod tests;

use core::{fmt, mem, num::NonZeroU32};
use std::{boxed::Box, collections::VecDeque, format, vec::Vec};

use smear_parser::graphql::ast::{OperationDefinition, OperationType};

use crate::{
  Executor, Extensions, Limits, Owned, ReqId, RequestError, RequestErrorResult, ResponseStream,
  StartError,
  coerce::{Input, coerce_variable_values},
  cost, operation,
};

pub use request::{OpRequest, OpenRefusal, OperationKind, OperationKinds, SessionLimits};
pub use resolve::{
  Failed, FieldCx, FieldError, Flow, Next, Output, Resolution, Resolve, SessionAction, SourceEnd,
};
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

/// Applies a [`FieldError`] to an executor, preserving any `extensions` map when it fits the
/// executor's ceilings and still recording the error if the map is oversized.
fn apply_field_error<S, Sp>(
  executor: &mut Executor<'static, S, OpSpace<Sp>, Owned<S>>,
  req_id: ReqId,
  error: FieldError<Sp::Value>,
) where
  S: AsRef<[u8]> + 'static,
  Sp: Space,
  Sp::Value: Clone,
{
  let (message, extensions) = error.into_parts();
  match extensions {
    Some(ext) => {
      let _ = executor.handle_field_error_with(req_id, &message, ext);
    }
    None => {
      executor.handle_field_error(req_id, &message);
    }
  }
}

/// A subscription source ending deferred behind an in-flight event's undelivered execution result.
enum PendingSourceEnd<V> {
  Complete,
  Failed(Box<RequestErrorResult<V>>),
}

/// Lifecycle state of an open operation inside [`Session`].
enum OpState<V> {
  /// A query or mutation executing toward its single [`Output::Next`].
  Executing,
  /// An operation whose final [`Output::Next`] has been offered (or whose idle subscription source
  /// completed) and now owes its terminal [`Output::Complete`].
  Completing,
  /// A subscription waiting for [`Session::poll_resolve`] to offer its `SourceField` to
  /// [`Resolve::source`].
  AwaitingSourceOffer,
  /// A subscription whose [`Resolve::source`] returned [`Resolution::Pending`], waiting for
  /// [`Session::handle_source_opened`].
  AwaitingSourceOpen,
  /// An open subscription (`ResponseStream::Streaming`).
  Streaming {
    pending_end: Option<PendingSourceEnd<V>>,
    demand_queued: bool,
  },
  /// A subscription whose source failed to create, failed to open, or ended with an error,
  /// waiting for [`Session::poll_output`] to offer [`Output::Failed`].
  PendingFailed {
    errors: Box<RequestErrorResult<V>>,
    source_opened: bool,
  },
}

/// One open operation stored beside its slot in [`Session`].
struct ActiveOp<S: 'static, Sp: Space, C>
where
  Sp::Value: Clone,
{
  executor: Executor<'static, S, OpSpace<Sp>, Owned<S>>,
  space: OpSpace<Sp>,
  context: C,
  kind: OperationKind,
  state: OpState<Sp::Value>,
  /// Undelivered [`SessionAction::Abandon`] entries currently queued in `Session::actions` for
  /// this operation.
  queued_abandoned: u32,
  /// Whether it has left a field pending since its last [`SessionAction::RoundOver`].
  owes_round: bool,
}

/// Per-slot state kept in lockstep with [`slots::Slots`], indexed by [`OpId::index`].
enum SlotState<S: 'static, Sp: Space, C>
where
  Sp::Value: Clone,
{
  Empty,
  Reserved(OpId),
  Open(Box<ActiveOp<S, Sp, C>>),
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
  quantum: NonZeroU32,
  resolve_cursor: u32,
  output_cursor: u32,
  actions: VecDeque<SessionAction>,
}

impl<S: 'static, Sp: Space, C> fmt::Debug for Session<S, Sp, C>
where
  Sp::Value: Clone,
{
  fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
    f.debug_struct("Session")
      .field("live", &self.slots.live())
      .field("quantum", &self.quantum)
      .field("pending_actions", &self.actions.len())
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
      resolve_cursor: 0,
      output_cursor: 0,
      actions: VecDeque::new(),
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

  /// Returns the live operation (reserved or open) holding `key`, if any.
  ///
  /// An operation holds its key until it ends or gives the key up through
  /// [`release_key`](Self::release_key).
  #[inline]
  pub fn op_by_key(&self, key: &[u8]) -> Option<OpId> {
    self.slots.by_key(key)
  }

  /// Frees the key `op` holds, and leaves `op` live. Returns whether it held one.
  ///
  /// [`reserve`](Self::reserve) admits the key again from here on, and
  /// [`op_by_key`](Self::op_by_key) no longer finds `op`. Nothing else about `op` changes: it still
  /// counts toward `max_ops`, and once open it still ends with [`SessionAction::Ended`]. Its end
  /// then has no key left to free, so it takes nothing from an operation that reserved the key
  /// since. `false` changes nothing: `op` is stale, or holds no key.
  ///
  /// The session never does this by itself. It is for a client that may use its id again while the
  /// operation it named runs on, as when a `graphql-transport-ws` client completes a mutation that
  /// has begun: the protocol frees the id, and the driver lets the mutation finish. The key may
  /// name another operation from here on, so a driver writes nothing more of `op` under it.
  ///
  /// # Panics
  ///
  /// When `op` was minted by another [`Session`].
  #[inline]
  pub fn release_key(&mut self, op: OpId) -> bool {
    self.slots.release_key(op)
  }

  /// Returns whether `op` is reserved and has not been opened.
  ///
  /// `false` for an open operation and for a stale id. [`open`](Self::open) asks this first, and
  /// refuses with [`OpenRefusal::NotReserved`] on `false`, so a caller with work of its own to do
  /// before an operation opens can ask before that work.
  ///
  /// # Panics
  ///
  /// When `op` was minted by another [`Session`].
  pub fn is_reserved(&self, op: OpId) -> bool {
    // `get` asserts the id's brand, and finds an open operation only.
    let is_open = self.slots.get(op).is_some();
    let entry = self.ops.get(op.index() as usize);
    !is_open && matches!(entry, Some(SlotState::Reserved(id)) if *id == op)
  }

  /// Pops the next queued [`SessionAction`], if any.
  ///
  /// Any [`SessionAction::SourceDemand`] whose operation has since been cancelled, ended, or
  /// already accepted a source event is skipped, and so is any [`SessionAction::RoundOver`] whose
  /// operation is no longer live. All others keep their FIFO order.
  pub fn poll_action(&mut self) -> Option<SessionAction> {
    while let Some(action) = self.actions.pop_front() {
      match action {
        SessionAction::SourceDemand(op) => {
          if self.slots.get(op).is_none() {
            continue;
          }
          let SlotState::Open(active) = &mut self.ops[op.index() as usize] else {
            continue;
          };
          let OpState::Streaming {
            pending_end: None,
            demand_queued,
          } = &mut active.state
          else {
            continue;
          };
          if !*demand_queued {
            continue;
          }
          *demand_queued = false;
          return Some(SessionAction::SourceDemand(op));
        }
        SessionAction::Abandon(token) => {
          let op = token.op();
          if self.slots.get(op).is_some()
            && let SlotState::Open(active) = &mut self.ops[op.index() as usize]
          {
            debug_assert!(
              active.queued_abandoned > 0,
              "delivered Abandon for live op must match queued_abandoned"
            );
            active.queued_abandoned = active.queued_abandoned.saturating_sub(1);
          }
          return Some(SessionAction::Abandon(token));
        }
        SessionAction::RoundOver(op) => {
          if self.slots.get(op).is_none() {
            continue;
          }
          return Some(SessionAction::RoundOver(op));
        }
        SessionAction::Ended(op) => return Some(SessionAction::Ended(op)),
      }
    }
    None
  }

  /// Removes any undelivered [`SessionAction::SourceDemand`] for `op` from the action queue,
  /// leaving all [`SessionAction::Abandon`] and [`SessionAction::Ended`] entries in FIFO order.
  fn cancel_queued_demand(&mut self, op: OpId) {
    self
      .actions
      .retain(|action| *action != SessionAction::SourceDemand(op));
  }

  /// Returns whether [`poll_resolve`](Self::poll_resolve) currently has work to lend (either a
  /// subscription awaiting its initial [`Resolve::source`] offer or an operation with a ready
  /// field under its executor's in-flight ceiling).
  pub fn has_ready_work(&self) -> bool {
    self.ops.iter().any(|entry| match entry {
      SlotState::Open(active) => match active.state {
        OpState::AwaitingSourceOffer => true,
        OpState::Executing | OpState::Streaming { .. } => {
          debug_assert!(
            !active.owes_round || active.executor.has_ready_resolve(0),
            "an operation owes a round and has nothing to lend: some call did not settle it"
          );
          active.executor.has_ready_resolve(active.queued_abandoned)
        }
        OpState::AwaitingSourceOpen | OpState::Completing | OpState::PendingFailed { .. } => false,
      },
      SlotState::Empty | SlotState::Reserved(_) => false,
    })
  }

  /// Returns whether [`poll_output`](Self::poll_output) currently has at least one ready
  /// [`Output`] (`Next`, `Complete`, or `Failed`) to offer.
  pub fn has_ready_output(&self) -> bool {
    self.ops.iter().any(|entry| match entry {
      SlotState::Open(active) => match active.state {
        OpState::Completing | OpState::PendingFailed { .. } => true,
        OpState::Executing | OpState::Streaming { .. } => active.executor.has_ready_response(),
        OpState::AwaitingSourceOffer | OpState::AwaitingSourceOpen => false,
      },
      SlotState::Empty | SlotState::Reserved(_) => false,
    })
  }

  /// Releases a reserved slot and its key on a refused [`open`](Self::open).
  fn release_reserved(&mut self, op: OpId) {
    let _ = self.slots.release(op);
    self.ops[op.index() as usize] = SlotState::Empty;
  }
}

impl<S: AsRef<[u8]> + 'static, Sp: Space, C> Session<S, Sp, C>
where
  Sp::Value: Clone,
{
  /// Opens a reserved operation: runs draft §6.1 `GetOperation`, checks that the operation's kind
  /// is permitted by `request`, runs draft §6.1 variable coercion, runs `cost::measure` when a
  /// [`PreparedCost`](crate::cost::PreparedCost) is provided, and starts an [`Executor`] over the
  /// owned holder.
  ///
  /// Returns the selected [`OperationKind`] on success. When a validated subscription fails
  /// draft §6.2.3.1 source creation inside [`Executor::start`] (source field argument coercion,
  /// argument visit budget, or root selection refusal), the operation still opens directly into its
  /// failed-output state so [`poll_output`](Self::poll_output) yields [`Output::Failed`] followed
  /// by [`SessionAction::Ended`] without invoking [`Resolve::source`]. On any refusal but
  /// [`OpenRefusal::NotReserved`], releases the reserved slot and its key before returning;
  /// `NotReserved` leaves every operation untouched.
  ///
  /// # Errors
  ///
  /// - [`OpenRefusal::NotReserved`] when `op` is stale or already open, checked before anything of
  ///   `request` is read.
  /// - [`OpenRefusal::Request`] on a `GetOperation` or structural [`Executor::start`] refusal.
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
  ) -> Result<OperationKind, OpenRefusal<Sp::Value>> {
    let parts = request.into_parts();

    // Reject another session's id, by panic, and an already-open or stale op before any lookup,
    // coercion, cost check, or slot mutation runs.
    if !self.is_reserved(op) {
      return Err(OpenRefusal::NotReserved);
    }
    let idx = op.index() as usize;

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
    let state = match executor.start(&mut space, parts.operation_name, parts.root) {
      Ok(()) => {
        executor.settle_ready();
        if kind == OperationKind::Subscription {
          OpState::AwaitingSourceOffer
        } else {
          OpState::Executing
        }
      }
      Err(
        err @ (StartError::SourceFieldArguments
        | StartError::SourceFieldArgumentBudget(_)
        | StartError::SourceSelectionRefused),
      ) => {
        debug_assert_eq!(
          kind,
          OperationKind::Subscription,
          "source-creation StartError can only arise for subscriptions"
        );
        space.clear_variables();
        OpState::PendingFailed {
          errors: Box::new(RequestErrorResult::new(&parts.limits, err)),
          source_opened: false,
        }
      }
      Err(err) => {
        self.release_reserved(op);
        return Err(OpenRefusal::Request(RequestErrorResult::new(
          &parts.limits,
          err,
        )));
      }
    };

    // Step 6: Transition the slot from reserved to open.
    let filled = self.slots.fill(op, ());
    debug_assert!(filled.is_ok(), "live reserved slot must fill");
    self.ops[idx] = SlotState::Open(Box::new(ActiveOp {
      executor,
      space,
      context: parts.context,
      kind,
      state,
      queued_abandoned: 0,
      owes_round: false,
    }));
    Ok(kind)
  }

  /// Cancels a reserved or open operation, releasing its slot and its key.
  ///
  /// A stale `op` is ignored. For an open operation, queues [`SessionAction::Ended`] (and runs
  /// draft §6.2.3.3 `unsubscribe` for subscriptions) before dropping it. Cancelling a reserved
  /// operation before [`open`](Self::open) releases its slot and key without queueing `Ended`.
  ///
  /// # Panics
  ///
  /// When `op` was minted by another [`Session`].
  pub fn cancel(&mut self, op: OpId) {
    if self.slots.get(op).is_some() {
      self.drain_abandoned(op);
    }
    match self.slots.release(op) {
      None => {}
      Some(None) => {
        self.ops[op.index() as usize] = SlotState::Empty;
      }
      Some(Some(())) => {
        if let SlotState::Open(mut active) =
          mem::replace(&mut self.ops[op.index() as usize], SlotState::Empty)
        {
          if matches!(
            active.state,
            OpState::Streaming {
              demand_queued: true,
              ..
            }
          ) {
            self.cancel_queued_demand(op);
          }
          if active.kind == OperationKind::Subscription {
            let _ = active.executor.unsubscribe();
          }
        }
        self.actions.push_back(SessionAction::Ended(op));
      }
    }
  }

  /// Lends ready field requests and subscription source openings to `resolver` round-robin in slot
  /// index order, bounded by `budget` total calls and this session's per-operation `quantum`.
  ///
  /// Synchronous [`Resolution::Value`] and [`Resolution::Error`] outcomes are applied immediately,
  /// and any discarded sibling requests are drained into [`SessionAction::Abandon`]. Returns the
  /// total number of resolver calls (`field` plus `source`) made in this turn.
  ///
  /// If a resolver or value destructor panics and the caller catches the unwind out of
  /// `poll_resolve`, the caller must call `poll_resolve` once more (so interrupted settlement
  /// drains pending abandonments and emits [`SessionAction::RoundOver`]), or
  /// [`cancel`](Self::cancel) the operation, before asking anything else of the session.
  pub fn poll_resolve(
    &mut self,
    resolver: &mut impl Resolve<'static, S, Sp, C, Owned<S>>,
    budget: usize,
  ) -> usize {
    if budget == 0 {
      return 0;
    }
    let mut lent = 0usize;
    while lent < budget {
      let Some(first) = self.slots.next_from(self.resolve_cursor) else {
        break;
      };
      let mut current = first;
      let mut progress = false;
      loop {
        let op_budget = (budget - lent).min(self.quantum.get() as usize);
        let op_lent = self.poll_resolve_one(current, resolver, op_budget);
        if op_lent > 0 {
          lent += op_lent;
          self.resolve_cursor = current.index().wrapping_add(1);
          progress = true;
          break;
        }
        let next_cursor = current.index().wrapping_add(1);
        match self.slots.next_from(next_cursor) {
          Some(next) if next != first => current = next,
          _ => break,
        }
      }
      if !progress {
        break;
      }
    }
    lent
  }

  /// Delivers a deferred field's resolved value for `token`.
  ///
  /// Ignored when `token`'s operation has ended or its request id is stale or abandoned.
  ///
  /// # Panics
  ///
  /// When `token` was minted by another [`Session`].
  pub fn handle_resolved(&mut self, token: ResolveToken, value: Sp::Value) {
    if self.slots.route(token).is_none() {
      return;
    }
    let op = token.op();
    let idx = op.index() as usize;
    let SlotState::Open(active) = &mut self.ops[idx] else {
      return;
    };
    let active = active.as_mut();
    active
      .executor
      .handle_resolved(&mut active.space, token.req(), value);
    self.drain_abandoned(op);
    self.settle_ready(op);
  }

  /// Delivers a deferred field's error for `token`.
  ///
  /// Ignored when `token`'s operation has ended or its request id is stale or abandoned.
  ///
  /// # Panics
  ///
  /// When `token` was minted by another [`Session`].
  pub fn handle_field_error(&mut self, token: ResolveToken, error: FieldError<Sp::Value>) {
    if self.slots.route(token).is_none() {
      return;
    }
    let op = token.op();
    let idx = op.index() as usize;
    let SlotState::Open(active) = &mut self.ops[idx] else {
      return;
    };
    apply_field_error(&mut active.executor, token.req(), error);
    self.drain_abandoned(op);
    self.settle_ready(op);
  }

  /// Reports the outcome of an asynchronous [`Resolve::source`] opening for `op`.
  ///
  /// On `Ok(())`, transitions the subscription's executor to streaming and queues
  /// [`SessionAction::SourceDemand`]. On `Err(error)`, closes the subscription and queues an
  /// [`Output::Failed`] result for [`poll_output`](Self::poll_output). Ignored when `op` is stale
  /// or not awaiting a source opening.
  ///
  /// # Panics
  ///
  /// When `op` was minted by another [`Session`].
  pub fn handle_source_opened(&mut self, op: OpId, result: Result<(), FieldError<Sp::Value>>) {
    if self.slots.get_mut(op).is_none() {
      return;
    }
    let idx = op.index() as usize;
    let SlotState::Open(active) = &mut self.ops[idx] else {
      return;
    };
    let active = active.as_mut();
    if !matches!(active.state, OpState::AwaitingSourceOpen) {
      return;
    }
    match result {
      Ok(()) => {
        let opened = active.executor.handle_source_stream();
        debug_assert!(opened, "Creating subscription must transition to Streaming");
        active.state = OpState::Streaming {
          pending_end: None,
          demand_queued: true,
        };
        self.actions.push_back(SessionAction::SourceDemand(op));
      }
      Err(err) => {
        let (msg, ext) = err.into_parts();
        let error_result = request_error_from_message(active.executor.limits(), &msg, ext);
        let _ = active.executor.unsubscribe();
        active.space.clear_variables();
        active.state = OpState::PendingFailed {
          errors: Box::new(error_result),
          source_opened: false,
        };
      }
    }
  }

  /// Supplies one source event for an open subscription `op` in response to
  /// [`SessionAction::SourceDemand`].
  ///
  /// Ignored when `op` is stale, not streaming, already ending, or still executing a previous
  /// event whose output has not been taken through [`poll_output`](Self::poll_output).
  ///
  /// # Panics
  ///
  /// When `op` was minted by another [`Session`].
  pub fn handle_source_event(&mut self, op: OpId, value: Sp::Value) {
    if self.slots.get_mut(op).is_none() {
      return;
    }
    let idx = op.index() as usize;
    let SlotState::Open(active) = &mut self.ops[idx] else {
      return;
    };
    let active = active.as_mut();
    let OpState::Streaming {
      pending_end,
      demand_queued,
    } = &mut active.state
    else {
      return;
    };
    if pending_end.is_some() {
      return;
    }
    let accepted = active
      .executor
      .handle_source_event(&mut active.space, value);
    if accepted.is_ok() && mem::replace(demand_queued, false) {
      self.cancel_queued_demand(op);
    }
    self.settle_ready(op);
  }

  /// Reports that an open subscription's source event stream ended normally or with an error.
  ///
  /// When an accepted event's execution is still running or undelivered, the ending is queued
  /// behind that event's [`Output::Next`] so draft §6.2.3.2 emits that result first and emits no
  /// further [`SessionAction::SourceDemand`]. Ignored when `op` is stale or not streaming.
  ///
  /// # Panics
  ///
  /// When `op` was minted by another [`Session`].
  pub fn handle_source_ended(&mut self, op: OpId, end: SourceEnd<Sp::Value>) {
    if self.slots.get_mut(op).is_none() {
      return;
    }
    let idx = op.index() as usize;
    let SlotState::Open(active) = &mut self.ops[idx] else {
      return;
    };
    let active = active.as_mut();
    let OpState::Streaming {
      pending_end,
      demand_queued,
    } = &mut active.state
    else {
      return;
    };
    if pending_end.is_some() {
      return;
    }
    let had_queued_demand = *demand_queued;
    match end {
      SourceEnd::Complete => {
        if !active.executor.handle_source_complete() {
          return;
        }
        *demand_queued = false;
        if active.executor.response_stream() == Some(ResponseStream::Streaming) {
          *pending_end = Some(PendingSourceEnd::Complete);
        } else {
          active.space.clear_variables();
          active.state = OpState::Completing;
        }
      }
      SourceEnd::Error(err) => {
        let (msg, ext) = err.into_parts();
        let error_result = request_error_from_message(active.executor.limits(), &msg, ext);
        if !active.executor.handle_source_error() {
          return;
        }
        *demand_queued = false;
        if active.executor.response_stream() == Some(ResponseStream::Streaming) {
          *pending_end = Some(PendingSourceEnd::Failed(Box::new(error_result)));
        } else {
          active.space.clear_variables();
          active.state = OpState::PendingFailed {
            errors: Box::new(error_result),
            source_opened: true,
          };
        }
      }
    }
    if had_queued_demand {
      self.cancel_queued_demand(op);
    }
  }

  /// Offers ready operation outputs (`Next`, `Complete`, and `Failed`) to `visit` round-robin in
  /// slot index order until no outputs remain or `visit` returns [`Flow::Pause`].
  ///
  /// The visitor **always encodes the output it is handed** before returning: [`Flow::Pause`]
  /// stops further offers in this call, leaving remaining outputs for the next `poll_output`. For
  /// a streaming subscription, the next [`SessionAction::SourceDemand`] is queued only after an
  /// event's [`Output::Next`] has been handed to `visit` and no source ending is pending.
  /// Delivering [`Output::Complete`] or [`Output::Failed`] releases the operation's slot and key
  /// and queues [`SessionAction::Ended`].
  ///
  /// Returns the number of outputs handed to `visit`.
  pub fn poll_output(
    &mut self,
    visit: &mut impl FnMut(OpId, Output<'_, S, Sp, C>) -> Flow,
  ) -> usize {
    let mut offered = 0usize;
    while let Some(first) = self.slots.next_from(self.output_cursor) {
      let mut current = first;
      let mut progress = false;
      loop {
        if let Some(flow) = self.try_offer_output(current, visit) {
          offered += 1;
          progress = true;
          self.output_cursor = current.index().wrapping_add(1);
          if flow == Flow::Pause {
            return offered;
          }
          break;
        }
        let next_cursor = current.index().wrapping_add(1);
        match self.slots.next_from(next_cursor) {
          Some(next) if next != first => current = next,
          _ => break,
        }
      }
      if !progress {
        break;
      }
    }
    offered
  }

  fn drain_abandoned(&mut self, op: OpId) {
    let idx = op.index() as usize;
    let SlotState::Open(active) = &mut self.ops[idx] else {
      return;
    };
    while let Some(req_id) = active.executor.poll_abandoned() {
      if let Some(token) = self.slots.token(op, req_id) {
        active.queued_abandoned = active.queued_abandoned.saturating_add(1);
        self.actions.push_back(SessionAction::Abandon(token));
      }
    }
  }

  /// Leaves `op`'s ready chain as [`has_ready_work`](Self::has_ready_work) and
  /// [`has_ready_output`](Self::has_ready_output) read it, with nothing discarded at its head.
  ///
  /// Every call that can expand, answer or discard a position ends with this. The queries take
  /// `&self`, so a discarded slot left at the head is one they could only step over each time.
  ///
  /// It also ends `op`'s round. An operation that has left a field pending owes a
  /// [`SessionAction::RoundOver`], and pays at the end of the first call behind which it has no
  /// field to lend under its ceiling. The caller has queued that call's abandonments by then, so
  /// the round's end stands behind them.
  fn settle_ready(&mut self, op: OpId) {
    if let SlotState::Open(active) = &mut self.ops[op.index() as usize] {
      active.executor.settle_ready();
      // The abandonments that the driver has still to take are no reason to end the round: they are
      // taken with it.
      if active.owes_round && !active.executor.has_ready_resolve(0) {
        active.owes_round = false;
        self.actions.push_back(SessionAction::RoundOver(op));
      }
    }
  }

  fn finish_open_op(&mut self, op: OpId) {
    self.drain_abandoned(op);
    let released = self.slots.release(op);
    debug_assert!(
      matches!(released, Some(Some(()))),
      "finished operation must occupy an open slot"
    );
    self.ops[op.index() as usize] = SlotState::Empty;
    self.actions.push_back(SessionAction::Ended(op));
  }

  fn poll_resolve_one(
    &mut self,
    op: OpId,
    resolver: &mut impl Resolve<'static, S, Sp, C, Owned<S>>,
    op_budget: usize,
  ) -> usize {
    let idx = op.index() as usize;
    let mut lent = 0usize;
    while lent < op_budget {
      let SlotState::Open(active) = &mut self.ops[idx] else {
        break;
      };
      let active = active.as_mut();
      match &active.state {
        OpState::AwaitingSourceOffer => {
          let res = {
            let Some(source_field) = active.executor.source_field() else {
              break;
            };
            let (app_space, vars) = active.space.split_mut();
            let mut cx = FieldCx::for_source(op, &active.context, app_space, vars);
            resolver.source(&mut cx, &source_field)
          };
          lent += 1;
          match res {
            Resolution::Value(()) => {
              let opened = active.executor.handle_source_stream();
              debug_assert!(opened, "Creating subscription must transition to Streaming");
              active.state = OpState::Streaming {
                pending_end: None,
                demand_queued: true,
              };
              self.actions.push_back(SessionAction::SourceDemand(op));
            }
            Resolution::Error(err) => {
              let (msg, _ext) = err.into_parts();
              let result = request_error_from_message(active.executor.limits(), &msg, None);
              let _ = active.executor.unsubscribe();
              active.space.clear_variables();
              active.state = OpState::PendingFailed {
                errors: Box::new(result),
                source_opened: false,
              };
            }
            Resolution::Pending => {
              active.executor.retire_source_offer();
              active.state = OpState::AwaitingSourceOpen;
            }
          }
          break;
        }
        OpState::Executing | OpState::Streaming { .. } => {
          if active
            .executor
            .in_flight()
            .saturating_add(active.queued_abandoned)
            >= active.executor.limits().max_in_flight().get()
          {
            break;
          }
          let outcome = match active.executor.poll_resolve(&mut active.space) {
            Some(field_req) => {
              let req_id = field_req.id();
              let token = self
                .slots
                .token(op, req_id)
                .expect("open operation mints resolve token");
              let (app_space, vars) = active.space.split_mut();
              let mut cx = FieldCx::for_field(op, token, &active.context, app_space, vars);
              let res = resolver.field(&mut cx, &field_req);
              Some((req_id, res))
            }
            None => None,
          };
          if let Some((_, Resolution::Pending)) = &outcome {
            // Record the pending round obligation before `drain_abandoned` settles any parked
            // parent value whose destructor may unwind.
            active.owes_round = true;
          }
          self.drain_abandoned(op);
          let Some((req_id, res)) = outcome else {
            break;
          };
          lent += 1;
          match res {
            Resolution::Value(value) => {
              if let SlotState::Open(active) = &mut self.ops[idx] {
                active
                  .executor
                  .handle_resolved(&mut active.space, req_id, value);
              }
              self.drain_abandoned(op);
            }
            Resolution::Error(err) => {
              if let SlotState::Open(active) = &mut self.ops[idx] {
                apply_field_error(&mut active.executor, req_id, err);
              }
              self.drain_abandoned(op);
            }
            Resolution::Pending => {}
          }
        }
        OpState::AwaitingSourceOpen | OpState::Completing | OpState::PendingFailed { .. } => break,
      }
    }
    self.settle_ready(op);
    lent
  }

  fn try_offer_output(
    &mut self,
    op: OpId,
    visit: &mut impl FnMut(OpId, Output<'_, S, Sp, C>) -> Flow,
  ) -> Option<Flow> {
    enum Step<V> {
      ToCompleting(Flow),
      ToFailed(Flow, Box<RequestErrorResult<V>>),
      EmitDemand(Flow),
      Finish(Flow),
    }

    let idx = op.index() as usize;
    let step = {
      let SlotState::Open(active) = &mut self.ops[idx] else {
        return None;
      };
      let active = active.as_mut();
      match &mut active.state {
        OpState::Executing => {
          let (response, source) = active.executor.poll_response_with_source()?;
          let next = Next::new(response, source, active.space.app(), &active.context);
          let flow = visit(op, Output::Next(next));
          Step::ToCompleting(flow)
        }
        OpState::Streaming { pending_end, .. } => {
          let (response, source) = active.executor.poll_response_with_source()?;
          let next = Next::new(response, source, active.space.app(), &active.context);
          let flow = visit(op, Output::Next(next));
          match pending_end.take() {
            Some(PendingSourceEnd::Complete) => Step::ToCompleting(flow),
            Some(PendingSourceEnd::Failed(err)) => Step::ToFailed(flow, err),
            None => Step::EmitDemand(flow),
          }
        }
        OpState::Completing => {
          let flow = visit(op, Output::Complete);
          Step::Finish(flow)
        }
        OpState::PendingFailed {
          errors,
          source_opened,
        } => {
          let flow = visit(
            op,
            Output::Failed(Failed::new(errors, *source_opened, active.space.app())),
          );
          Step::Finish(flow)
        }
        OpState::AwaitingSourceOffer | OpState::AwaitingSourceOpen => return None,
      }
    };

    match step {
      Step::ToCompleting(flow) => {
        self.drain_abandoned(op);
        if let SlotState::Open(active) = &mut self.ops[idx] {
          active.executor.retire_delivered_response();
          active.space.clear_variables();
          active.state = OpState::Completing;
        }
        Some(flow)
      }
      Step::ToFailed(flow, err) => {
        self.drain_abandoned(op);
        if let SlotState::Open(active) = &mut self.ops[idx] {
          active.executor.retire_delivered_response();
          active.space.clear_variables();
          // Only a stream that had opened can owe a failure behind an event's result.
          active.state = OpState::PendingFailed {
            errors: err,
            source_opened: true,
          };
        }
        Some(flow)
      }
      Step::EmitDemand(flow) => {
        self.drain_abandoned(op);
        if let SlotState::Open(active) = &mut self.ops[idx] {
          active.executor.retire_delivered_response();
          if let OpState::Streaming {
            pending_end: None,
            demand_queued,
          } = &mut active.state
            && !*demand_queued
          {
            *demand_queued = true;
            self.actions.push_back(SessionAction::SourceDemand(op));
          }
        }
        Some(flow)
      }
      Step::Finish(flow) => {
        self.finish_open_op(op);
        Some(flow)
      }
    }
  }
}
