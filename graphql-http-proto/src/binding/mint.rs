//! The mints, in the order an operation passes them: the classes, the application's answer, the
//! principal bound from it, the document validated under that principal, and the operation opened
//! out of both.
//!
//! Every type here that proves something has private fields and one function that builds it, and
//! this file is all of the crate that can see those fields.

use core::{
  fmt,
  num::NonZeroU32,
  ops::ControlFlow,
  sync::atomic::{AtomicUsize, Ordering},
  time::Duration,
};
use std::{collections::VecDeque, string::String, sync::Arc, vec::Vec};

use bytes_1::Bytes;
use graphql_proto::{
  Limits, Owned, RequestError, RequestErrorResult, StartError,
  cost::{CostPolicy, PreparedCost},
  session::{
    FieldError, Flow, OpId, OpRequest, OpenRefusal, OperationKind, OperationKinds, Output,
    ReserveRefusal, ResolveToken, Session, SessionAction, SessionLimits, SourceEnd,
  },
};
use smear_compiler::{
  graphql::{Budget, Diagnostic, Scratch, Sink, validate_executable},
  schema::{Schema, diagnostic::Diagnose},
};
use smear_parser::{
  graphql::{Syntactic, ast::ExecutableDocument},
  layer::Report,
  lexer::tokora::utils::IntoComponents as _,
};

use super::{SchemaClass, Ticket};
use crate::{
  Action, App, AuthInput, Challenge, Denial, DropReason, Event, Handler, Instant, Now, Principal,
  RequestHead, UploadId, UploadTable, request::Decoded,
};

/// How many operations one WebSocket runs at once where its class does not say: 32.
const SUBSCRIPTIONS_PER_SOCKET: NonZeroU32 = NonZeroU32::MIN.saturating_add(31);

/// How many schema sets this process has numbered.
static SETS: AtomicUsize = AtomicUsize::new(0);

/// One class of principals: the schema their operations run against, and the budgets they run
/// within.
///
/// A principal names its class through [`Principal::class`], with the handle [`SchemaSet::insert`]
/// answered for it. Classes may share a schema and differ in their budgets, or hold different
/// schemas. The second is how a class is kept from a field or from a whole kind of operation: a
/// document that names what its class's schema does not declare is refused before it runs.
pub struct ClassConfig {
  schema: Arc<Schema>,
  /// Prepared from `schema`, which nothing replaces, so the two cannot come apart.
  cost: PreparedCost,
  budget: Budget,
  limits: Limits,
  subscriptions_per_socket: NonZeroU32,
}

impl ClassConfig {
  /// A class over `schema`, with the default [`Budget`], [`Limits`] and [`CostPolicy`], and 32
  /// operations at once on one WebSocket.
  ///
  /// What the cost estimate needs of the schema is worked out here, once for the class, so that no
  /// request pays for it.
  pub fn new(schema: Arc<Schema>) -> Self {
    let cost = PreparedCost::new(&schema, CostPolicy::new());
    Self {
      schema,
      cost,
      budget: Budget::default(),
      limits: Limits::new(),
      subscriptions_per_socket: SUBSCRIPTIONS_PER_SOCKET,
    }
  }

  /// The same class, with its documents validated within `budget`.
  #[must_use]
  pub fn with_budget(mut self, budget: Budget) -> Self {
    self.budget = budget;
    self
  }

  /// The same class, with its operations executed within `limits`.
  #[must_use]
  pub fn with_limits(mut self, limits: Limits) -> Self {
    self.limits = limits;
    self
  }

  /// The same class, with its operations admitted by `policy`, which is prepared here against the
  /// class's schema.
  #[must_use]
  pub fn with_cost(mut self, policy: CostPolicy) -> Self {
    self.cost = PreparedCost::new(&self.schema, policy);
    self
  }

  /// The same class, with at most `max` operations at once on one WebSocket, counting those that
  /// are reserved and have not opened.
  #[must_use]
  pub fn with_subscriptions_per_socket(mut self, max: NonZeroU32) -> Self {
    self.subscriptions_per_socket = max;
    self
  }
}

impl fmt::Debug for ClassConfig {
  fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
    f.debug_struct("ClassConfig")
      .field("cost", self.cost.policy())
      .field("budget", &self.budget)
      .field("limits", &self.limits)
      .field("subscriptions_per_socket", &self.subscriptions_per_socket)
      .finish_non_exhaustive()
  }
}

/// The server's classes, each with its schema and its budgets.
///
/// The application builds one before it serves, and every connection shares it. It is not `Clone`:
/// a copy would answer to the handles of the original, and could then be given another class in the
/// place one of them names.
pub struct SchemaSet {
  /// This set's number, which no other set of the process has; `None` once they have run out.
  id: Option<u64>,
  classes: Vec<Arc<ClassConfig>>,
}

impl SchemaSet {
  /// A set with no class in it.
  ///
  /// Each set of a process has a number of its own, and none is ever given twice. A process that
  /// builds more sets than a pointer-sized integer counts gets the rest without one, and a
  /// principal that names a class of theirs is refused.
  pub fn new() -> Self {
    Self {
      id: next_number(&SETS),
      classes: Vec::new(),
    }
  }

  /// Adds `class`, and returns the handle its principals name it by.
  ///
  /// The handle names this class of this set, and nothing in any other. A principal that names a
  /// class of another set gets `500 Internal Server Error`, since the server is misconfigured.
  #[must_use = "a principal names its class by this handle, and by nothing else"]
  pub fn insert(&mut self, class: ClassConfig) -> SchemaClass {
    // `u32::MAX` names no class, so where there is no index left the handle binds nothing.
    let index = u32::try_from(self.classes.len()).unwrap_or(u32::MAX);
    if index < u32::MAX {
      self.classes.push(Arc::new(class));
    }
    SchemaClass {
      set: self.id.unwrap_or(u64::MAX),
      index,
    }
  }

  /// The class `handle` names, if this set answered the handle.
  fn class(&self, handle: SchemaClass) -> Option<&Arc<ClassConfig>> {
    if self.id != Some(handle.set) {
      return None;
    }
    self.classes.get(usize::try_from(handle.index).ok()?)
  }
}

impl Default for SchemaSet {
  #[inline]
  fn default() -> Self {
    Self::new()
  }
}

impl fmt::Debug for SchemaSet {
  fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
    f.debug_struct("SchemaSet")
      .field("classes", &self.classes)
      .finish_non_exhaustive()
  }
}

/// Takes the next number from `counter`, and never one it has given before.
///
/// `None` at the counter's last value, where it stays: a counter that wrapped would give a later
/// set an earlier one's number, and that set would then answer to the earlier one's handles.
fn next_number(counter: &AtomicUsize) -> Option<u64> {
  let mut value = counter.load(Ordering::Relaxed);
  loop {
    let following = value.checked_add(1)?;
    match counter.compare_exchange_weak(value, following, Ordering::Relaxed, Ordering::Relaxed) {
      Ok(_) => return u64::try_from(value).ok(),
      Err(current) => value = current,
    }
  }
}

/// What the application answers when it authenticates an HTTP exchange or a WebSocket.
///
/// The application alone builds one, to answer [`Action::Authenticate`]. It is not `Clone`: an
/// answer authenticates the one exchange or socket that asked.
pub struct Authorized<P> {
  /// The principal the operations of that exchange or socket run under.
  pub principal: P,
  /// When its credential expires, or `None` for one that does not.
  ///
  /// An expiry that has already passed when the answer arrives is a denial, as though the answer
  /// were [`Denial::Unauthenticated`] with this expiry's challenge.
  pub expires: Option<Expiry>,
}

/// Prints no principal, which is the application's to print.
impl<P> fmt::Debug for Authorized<P> {
  fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
    f.debug_struct("Authorized")
      .field("principal", &"<principal>")
      .field("expires", &self.expires)
      .finish()
  }
}

/// When a credential expires, and the challenge that asks its client for a fresh one.
#[derive(Debug, Clone, PartialEq, Eq, Hash)]
pub struct Expiry {
  /// The first second, counted from the Unix epoch, at which the credential no longer holds, as a
  /// JWT's `exp` counts it (RFC 7519 §4.1.4).
  pub unix: i64,
  /// The `WWW-Authenticate` value of a `401 Unauthorized` sent because of this expiry.
  pub challenge: Challenge,
}

impl Expiry {
  /// Whether the wall clock has reached this expiry.
  ///
  /// The one place the two are compared, so that the answer, the deadline and every later call
  /// agree on the second the credential ends in.
  const fn passed(&self, now: Now) -> bool {
    self.unix <= now.unix
  }
}

/// The connection's tickets, counted from zero.
struct TicketCounter {
  next: u64,
}

impl TicketCounter {
  /// The value the counter stops at, the only one it can give twice. No answer redeems it.
  const SPENT: Ticket = Ticket(u64::MAX);

  const fn new() -> Self {
    Self { next: 0 }
  }

  fn take(&mut self) -> Ticket {
    let ticket = Ticket(self.next);
    self.next = self.next.saturating_add(1);
    ticket
  }
}

/// A question the application has not answered yet: the ticket of the `Authenticate` that asks it.
///
/// [`Ops::authenticate`] alone makes one, beside the action it queues. The exchange or the socket
/// that asked keeps it until the answer.
#[derive(Debug)]
#[must_use = "an answer is redeemed against the pending ticket it names, and against nothing else"]
pub(crate) struct Pending {
  ticket: Ticket,
}

/// A principal the application answered for one ticket, with the expiry of that answer.
///
/// [`authenticated`] alone makes one.
pub(crate) struct Authenticated<P> {
  principal: P,
  expires: Option<Expiry>,
  ticket: Ticket,
}

/// Why an answer authenticated nobody.
#[derive(Debug)]
pub(crate) enum AuthRefused {
  /// The answer names another ticket. The question it does not answer is handed back, still open.
  Stale(Pending),
  /// The application refused, or its answer had expired before it arrived.
  Denied(Denial),
}

/// Redeems `answer` against the question it answers, spending both.
///
/// # Errors
///
/// - [`AuthRefused::Stale`] when `ticket` is not `pending`'s, whatever the answer says.
/// - [`AuthRefused::Denied`] when the application refused, and when the answer's expiry has already
///   passed, with that expiry's challenge.
pub(crate) fn authenticated<P>(
  pending: Pending,
  ticket: Ticket,
  answer: Result<Authorized<P>, Denial>,
  now: Now,
) -> Result<Authenticated<P>, AuthRefused> {
  if pending.ticket != ticket || ticket == TicketCounter::SPENT {
    return Err(AuthRefused::Stale(pending));
  }
  let Authorized { principal, expires } = answer.map_err(AuthRefused::Denied)?;
  match expires {
    Some(expiry) if expiry.passed(now) => Err(AuthRefused::Denied(Denial::Unauthenticated(
      expiry.challenge,
    ))),
    expires => Ok(Authenticated {
      principal,
      expires,
      ticket,
    }),
  }
}

/// A principal bound to its class, for as long as its exchange or its socket lasts.
///
/// [`bind`] alone makes one, and a [`BoundHandle`] is the only way to it.
struct Bound<A: App> {
  principal: A::Principal,
  class: Arc<ClassConfig>,
  expires: Option<Expiry>,
  ticket: Ticket,
}

/// A share of one bound principal.
///
/// An HTTP exchange holds one, and so does a WebSocket. Each operation prepared under it holds
/// another, which this module alone can take: there is no `Clone`, so nothing outside keeps a
/// principal past the exchange or the socket it was answered for.
pub(crate) struct BoundHandle<A: App> {
  bound: Arc<Bound<A>>,
}

/// The class a principal named is not one of the server's own.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub(crate) struct Misconfigured;

/// Binds an authenticated principal to the class of `set` it names.
///
/// The principal is asked for its class here and never again, so what it would answer later changes
/// nothing for the operations bound to it.
///
/// # Errors
///
/// [`Misconfigured`] when `set` did not answer the handle the principal names its class by.
pub(crate) fn bind<A: App>(
  set: &SchemaSet,
  who: Authenticated<A::Principal>,
) -> Result<BoundHandle<A>, Misconfigured> {
  let Authenticated {
    principal,
    expires,
    ticket,
  } = who;
  let class = Arc::clone(set.class(principal.class()).ok_or(Misconfigured)?);
  Ok(BoundHandle {
    bound: Arc::new(Bound {
      principal,
      class,
      expires,
      ticket,
    }),
  })
}

impl<A: App> BoundHandle<A> {
  /// Another share of the same principal, for an operation prepared under it.
  fn share(&self) -> Self {
    Self {
      bound: Arc::clone(&self.bound),
    }
  }

  /// The ticket this principal was answered for, which a revocation names it by.
  pub(crate) fn ticket(&self) -> Ticket {
    self.bound.ticket
  }

  /// The principal, for the actions that carry one: a spool's and a download's.
  pub(crate) fn principal(&self) -> &A::Principal {
    &self.bound.principal
  }

  /// The expiry this principal was answered with, if it has one.
  pub(crate) fn expiry(&self) -> Option<&Expiry> {
    self.bound.expires.as_ref()
  }

  /// When the monotonic clock reaches the expiry, for a timer armed at `now`.
  ///
  /// It is read beside [`expired`](Self::expired): a wall clock stepped forward ends the principal
  /// early through that one, and a wall clock stepped back cannot hold it past this one. An expiry
  /// that has already passed is due at once. `None` where there is no expiry, and where the span to
  /// it does not fit the clocks, which run out before it. `expired` reads that expiry all the same.
  pub(crate) fn deadline(&self, now: Now) -> Option<Instant> {
    let expiry = self.expiry()?;
    if expiry.passed(now) {
      return Some(now.mono);
    }
    let left = expiry.unix.checked_sub(now.unix)?;
    now
      .mono
      .checked_add_duration(Duration::from_secs(left.unsigned_abs()))
  }

  /// Whether the wall clock has reached the expiry.
  pub(crate) fn expired(&self, now: Now) -> bool {
    self.expiry().is_some_and(|expiry| expiry.passed(now))
  }

  /// Gives up this share of the principal, and keeps the ticket a revocation would name.
  pub(crate) fn into_ticket(self) -> Ticket {
    self.bound.ticket
  }
}

/// A request's document, parsed, with the request it was parsed from.
///
/// [`parse`] alone makes one, so a document keeps its own request's variables and operation name.
pub(crate) struct Parsed {
  document: ExecutableDocument<Bytes>,
  request: Decoded,
}

/// Parses `decoded`'s query, which may be at most `document_bytes_max` bytes long.
///
/// No class is in hand here, so the errors are held to the default [`Limits`]. Their locations are
/// spans into the query.
///
/// # Errors
///
/// A request error for a query over the limit, which is not parsed, and for each syntax error.
#[allow(
  clippy::result_large_err,
  reason = "a refusal is the request error result itself, as the session's are"
)]
pub(crate) fn parse<V>(
  decoded: Decoded,
  document_bytes_max: u32,
) -> Result<Parsed, RequestErrorResult<V>> {
  let limits = Limits::new();
  let len = decoded.query.len();
  if u64::try_from(len).unwrap_or(u64::MAX) > u64::from(document_bytes_max) {
    return Err(refusal(
      &limits,
      format_args!("the document is {len} bytes long, over the limit of {document_bytes_max}"),
    ));
  }
  let mut refusals = Refusals::new(&limits);
  let answer = Syntactic::new().executable_document(&decoded.query, &mut refusals);
  match answer {
    Ok(parsed) => Ok(Parsed {
      document: parsed.into_components().document,
      request: decoded,
    }),
    Err(_) => Err(refusals.finish("the document has a syntax error")),
  }
}

/// A document that is valid against the schema of one principal's class, with that principal.
///
/// [`validate`] alone makes one, so a document cannot be paired with another principal, nor with
/// the schema of another class.
pub(crate) struct Validated<A: App> {
  holder: Owned<Bytes>,
  request: Decoded,
  bound: BoundHandle<A>,
}

/// Validates a parsed document against the schema of `bound`'s class, within that class's budget.
///
/// # Errors
///
/// A request error for each violation, in the validator's order, as many as the class's limits
/// admit. An operation reserved for the document is still reserved: the caller drops it with
/// [`Ops::drop_unopened`].
#[allow(
  clippy::result_large_err,
  reason = "a refusal is the request error result itself, as the session's are"
)]
pub(crate) fn validate<A: App>(
  bound: &BoundHandle<A>,
  parsed: Parsed,
) -> Result<Validated<A>, RequestErrorResult<A::Value>> {
  let class = &bound.bound.class;
  let Parsed { document, request } = parsed;
  let mut violations = Violations {
    schema: &class.schema,
    refusals: Refusals::new(&class.limits),
  };
  let verdict = validate_executable(
    &class.schema,
    &document,
    &mut Scratch::new(),
    &class.budget,
    &mut violations,
  );
  if verdict.is_err() {
    return Err(violations.refusals.finish("the document is not valid"));
  }
  let Ok(holder) = Owned::new(
    Arc::clone(&class.schema),
    Arc::new(document),
    request.query.clone(),
  ) else {
    return Err(refusal(
      &class.limits,
      format_args!("the document is not UTF-8"),
    ));
  };
  Ok(Validated {
    holder,
    request,
    bound: bound.share(),
  })
}

/// What carries an operation: which HTTP method, and what its response is written as.
#[derive(Clone, Copy, PartialEq, Eq, Debug)]
pub(crate) enum Transport {
  /// An HTTP `POST` answered with one JSON result.
  PostJson,
  /// An HTTP `GET` answered with one JSON result.
  GetJson,
  /// An HTTP `POST` answered with an event stream.
  PostSse,
  /// An HTTP `GET` answered with an event stream.
  GetSse,
  /// A `graphql-transport-ws` `subscribe`.
  WebSocket,
}

impl Transport {
  /// The operation kinds this transport carries.
  ///
  /// A `GET` carries no mutation: the method is safe (RFC 9110 §9.2.1), so a cross-site link may
  /// send one. A JSON response is one result, so it carries no subscription.
  const fn kinds(self) -> OperationKinds {
    match self {
      Self::PostJson => OperationKinds::QUERY.union(OperationKinds::MUTATION),
      Self::GetJson => OperationKinds::QUERY,
      Self::GetSse => OperationKinds::QUERY.union(OperationKinds::SUBSCRIPTION),
      Self::PostSse | Self::WebSocket => OperationKinds::ALL,
    }
  }
}

/// One operation ready to open, as one value: its reserved id, its validated document and the kinds
/// its transport carries.
///
/// [`prepare`] alone makes one, so operations that wait together cannot trade their parts.
pub(crate) struct Prepared<A: App> {
  op: OpId,
  validated: Validated<A>,
  kinds: OperationKinds,
}

impl<A: App> Prepared<A> {
  /// The id reserved for this operation, for dropping it unopened.
  pub(crate) fn op(&self) -> OpId {
    self.op
  }
}

/// Joins a validated document to the id reserved for it and to the transport it arrived on.
pub(crate) fn prepare<A: App>(
  op: OpId,
  validated: Validated<A>,
  transport: Transport,
) -> Prepared<A> {
  Prepared {
    op,
    validated,
    kinds: transport.kinds(),
  }
}

/// What an operation's resolvers run under: the principal its request was authenticated as, the
/// request's head, and its uploads.
///
/// The machine makes one when it opens an operation, out of the answer that authenticated that
/// operation's own request, and nothing else can: it has no constructor and no `Clone`. A resolver
/// can therefore authorize a field by [`principal`](Self::principal) alone.
pub struct RequestContext<A: App> {
  bound: BoundHandle<A>,
  head: Arc<RequestHead>,
  uploads: UploadTable,
}

impl<A: App> RequestContext<A> {
  /// The principal the application answered for this operation's request, or for its WebSocket.
  #[inline]
  pub fn principal(&self) -> &A::Principal {
    self.bound.principal()
  }

  /// The head of the HTTP request, or of the WebSocket's upgrade request.
  #[inline]
  pub fn head(&self) -> &RequestHead {
    &self.head
  }

  /// The upload that the placeholder numbered `opaque` stands for in this operation's variables.
  #[inline]
  pub fn upload(&self, opaque: u32) -> Option<UploadId> {
    self.uploads.get(opaque)
  }

  /// This operation's uploads, by the numbers of their placeholders. Cloning the table is cheap.
  #[inline]
  pub fn uploads(&self) -> &UploadTable {
    &self.uploads
  }
}

/// Prints no principal, which is the application's to print.
impl<A: App> fmt::Debug for RequestContext<A> {
  fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
    f.debug_struct("RequestContext")
      .field("principal", &"<principal>")
      .field("head", &self.head)
      .field("uploads", &self.uploads)
      .finish()
  }
}

/// The connection's one session and its one count of tickets.
///
/// A connection builds one and keeps it for its whole life, an upgrade to a WebSocket included. A
/// second would hand out the tickets of the first again, and an answer still on its way could then
/// be redeemed for a question it was not asked.
///
/// The session is reached only through the methods here. None of them lends it, and
/// [`open`](Self::open) alone opens an operation.
pub(crate) struct Ops<A: App> {
  session: Session<Bytes, A::Space, RequestContext<A>>,
  tickets: TicketCounter,
}

impl<A: App> Ops<A> {
  /// The operations of a new connection. Called only by the connection's own constructors.
  pub(crate) fn new(limits: SessionLimits) -> Self {
    Self {
      session: Session::new(limits),
      tickets: TicketCounter::new(),
    }
  }

  /// Asks the application who sent `input`: queues the action under a new ticket, and returns the
  /// pending question that the answer to that ticket redeems.
  pub(crate) fn authenticate(
    &mut self,
    input: AuthInput,
    actions: &mut VecDeque<Action<A>>,
  ) -> Pending {
    let ticket = self.tickets.take();
    actions.push_back(Action::Authenticate { ticket, input });
    Pending { ticket }
  }

  /// Reserves an operation, under the client's own id for it where the transport has one.
  ///
  /// # Errors
  ///
  /// [`ReserveRefusal`], and then nothing is reserved.
  pub(crate) fn reserve(&mut self, key: Option<&[u8]>) -> Result<OpId, ReserveRefusal> {
    self.session.reserve(key)
  }

  /// Opens a prepared operation, and returns its kind.
  ///
  /// Everything the operation runs under comes out of `prepared`: its document and its variables,
  /// its class's schema, limits and cost policy, the kinds its transport carries, and the context
  /// that `handler` begins it under and its resolvers read. The kind is the session's own, of the
  /// operation it selected.
  ///
  /// # Errors
  ///
  /// The session's refusals. Each one releases the operation's id and its key, and drops its share
  /// of the principal. [`OpenRefusal::NotReserved`] alone finds nothing to release: the operation
  /// was dropped unopened, or has opened already, and its client is told nothing more about it.
  #[allow(
    clippy::result_large_err,
    reason = "a refusal is the request error result itself, as the session's are"
  )]
  pub(crate) fn open(
    &mut self,
    prepared: Prepared<A>,
    handler: &mut impl Handler<A>,
  ) -> Result<OperationKind, OpenRefusal<A::Value>> {
    let Prepared {
      op,
      validated,
      kinds,
    } = prepared;
    let Validated {
      holder,
      request,
      bound,
    } = validated;
    let class = Arc::clone(&bound.bound.class);
    let context = RequestContext {
      bound,
      head: Arc::clone(&request.head),
      uploads: request.uploads.clone(),
    };
    let (space, root) = handler.begin(&context);
    let variables = request.variables();
    self.session.open(
      op,
      OpRequest::new(
        holder,
        request.operation_name.as_deref(),
        &variables,
        space,
        root,
        context,
        kinds,
        Some(&class.cost),
        class.limits,
      ),
    )
  }

  /// Drops a reserved or a prepared operation that never opened, and reports it as `reason`.
  ///
  /// Its id and its key are released, and a [`Prepared`] still held for it opens nothing. An id
  /// that is already stale is ignored and reports nothing. An operation that has opened is ended
  /// with [`cancel`](Self::cancel) instead: dropping it here would report one that ran as one that
  /// did not.
  pub(crate) fn drop_unopened(
    &mut self,
    op: OpId,
    reason: DropReason,
    events: &mut VecDeque<Event>,
  ) {
    let live = self.session.live();
    self.session.cancel(op);
    if self.session.live() != live {
      events.push_back(Event::OpDropped { reason });
    }
  }

  /// Admits as many operations at once as `bound`'s class allows one WebSocket.
  pub(crate) fn set_max_ops(&mut self, bound: &BoundHandle<A>) {
    self
      .session
      .set_max_ops(bound.bound.class.subscriptions_per_socket.get());
  }

  /// The operation, reserved or open, that holds the client's id `key`.
  pub(crate) fn op_by_key(&self, key: &[u8]) -> Option<OpId> {
    self.session.op_by_key(key)
  }

  /// How many operations are reserved or open.
  pub(crate) fn live(&self) -> u32 {
    self.session.live()
  }

  /// Ends an open operation where it stands. One that is reserved and has not opened is dropped
  /// with [`drop_unopened`](Self::drop_unopened), which reports it.
  pub(crate) fn cancel(&mut self, op: OpId) {
    self.session.cancel(op);
  }

  /// Lends `handler` the fields and the sources that are ready, at most `budget` of them, and
  /// returns how many it lent.
  pub(crate) fn poll_resolve(&mut self, handler: &mut impl Handler<A>, budget: usize) -> usize {
    self.session.poll_resolve(handler, budget)
  }

  /// Whether [`poll_resolve`](Self::poll_resolve) has something to lend.
  pub(crate) fn has_ready_work(&self) -> bool {
    self.session.has_ready_work()
  }

  /// Offers `visit` the outputs that are ready, until it pauses, and returns how many it took.
  pub(crate) fn poll_output(
    &mut self,
    visit: &mut impl FnMut(OpId, Output<'_, Bytes, A::Space, RequestContext<A>>) -> Flow,
  ) -> usize {
    self.session.poll_output(visit)
  }

  /// Whether [`poll_output`](Self::poll_output) has something to offer.
  pub(crate) fn has_ready_output(&self) -> bool {
    self.session.has_ready_output()
  }

  /// What the session next needs of the driver.
  pub(crate) fn poll_action(&mut self) -> Option<SessionAction> {
    self.session.poll_action()
  }

  /// Answers a field that a resolver deferred.
  pub(crate) fn handle_resolved(&mut self, token: ResolveToken, value: A::Value) {
    self.session.handle_resolved(token, value);
  }

  /// Fails a field that a resolver deferred.
  pub(crate) fn handle_field_error(&mut self, token: ResolveToken, error: FieldError<A::Value>) {
    self.session.handle_field_error(token, error);
  }

  /// Says whether the source that a resolver deferred has opened.
  pub(crate) fn handle_source_opened(
    &mut self,
    op: OpId,
    result: Result<(), FieldError<A::Value>>,
  ) {
    self.session.handle_source_opened(op, result);
  }

  /// Takes one event of an open source.
  pub(crate) fn handle_source_event(&mut self, op: OpId, value: A::Value) {
    self.session.handle_source_event(op, value);
  }

  /// Takes the end of an open source.
  pub(crate) fn handle_source_ended(&mut self, op: OpId, end: SourceEnd<A::Value>) {
    self.session.handle_source_ended(op, end);
  }
}

/// The request errors of one refused step, in the order they were found, as many as `limits` admit.
struct Refusals<'a, V> {
  limits: &'a Limits,
  listed: Option<RequestErrorResult<V>>,
}

impl<'a, V> Refusals<'a, V> {
  const fn new(limits: &'a Limits) -> Self {
    Self {
      limits,
      listed: None,
    }
  }

  /// Lists `diagnostic`, and asks for no more once the list is full.
  fn list<D>(&mut self, diagnostic: &D) -> ControlFlow<()>
  where
    D: Diagnose + ?Sized,
  {
    let Some(error) = request_error(self.limits, diagnostic) else {
      return ControlFlow::Continue(());
    };
    let Some(listed) = &mut self.listed else {
      self.listed = RequestErrorResult::from_driver(self.limits, error).ok();
      return ControlFlow::Continue(());
    };
    match listed.push(error) {
      Ok(()) => ControlFlow::Continue(()),
      Err(_) => ControlFlow::Break(()),
    }
  }

  /// The errors listed, or one that says `otherwise` where none was.
  fn finish(self, otherwise: &str) -> RequestErrorResult<V> {
    match self.listed {
      Some(listed) => listed,
      None => refusal(self.limits, format_args!("{otherwise}")),
    }
  }
}

impl<E, V> Report<E> for Refusals<'_, V>
where
  E: Diagnose + ?Sized,
{
  fn error(&mut self, error: &E) -> ControlFlow<()> {
    self.list(error)
  }
}

/// [`Refusals`] over what the validator finds, which reads as text only beside its schema.
struct Violations<'a, V> {
  schema: &'a Schema,
  refusals: Refusals<'a, V>,
}

impl<S, V> Sink<S> for Violations<'_, V>
where
  S: AsRef<[u8]>,
{
  fn diagnostic(&mut self, diagnostic: Diagnostic<S>) -> ControlFlow<()> {
    self.refusals.list(&diagnostic.display(self.schema))
  }
}

/// `diagnostic` as one request error under `limits`.
///
/// One that quotes a name too long for the limits, or points at more places than they admit, says
/// as much as fits and points at its first place.
fn request_error<V, D>(limits: &Limits, diagnostic: &D) -> Option<RequestError<V>>
where
  D: Diagnose + ?Sized,
{
  if let Ok(error) = RequestError::from_diagnose(limits, diagnostic) {
    return Some(error);
  }
  let message = clip(limits, format_args!("{diagnostic}"));
  RequestError::new(limits, &message, diagnostic.primary().span().as_slice()).ok()
}

/// One request error under `limits` that says `message`, or as much of it as they admit.
fn refusal<V>(limits: &Limits, message: fmt::Arguments<'_>) -> RequestErrorResult<V> {
  RequestError::new(limits, &clip(limits, message), &[])
    .ok()
    .and_then(|error| RequestErrorResult::from_driver(limits, error).ok())
    // A clipped message with no location is over no limit, so this is not reached. It keeps the
    // answer a refusal without a path that panics.
    .unwrap_or_else(|| RequestErrorResult::new(limits, StartError::NoOperation))
}

/// As much of `message` as one request error may carry under `limits`, cut between two characters.
fn clip(limits: &Limits, message: fmt::Arguments<'_>) -> String {
  struct Clipped {
    kept: String,
    room: usize,
  }

  impl fmt::Write for Clipped {
    fn write_str(&mut self, s: &str) -> fmt::Result {
      let fits = s
        .get(..s.floor_char_boundary(self.room))
        .unwrap_or_default();
      self.kept.push_str(fits);
      self.room = self.room.saturating_sub(fits.len());
      if fits.len() == s.len() {
        Ok(())
      } else {
        Err(fmt::Error)
      }
    }
  }

  let room = limits.max_request_error_message_bytes().get();
  let mut clipped = Clipped {
    kept: String::new(),
    room: usize::try_from(room).unwrap_or(usize::MAX),
  };
  // An error is the end of the room, which stops the rendering there.
  let _ = fmt::write(&mut clipped, message);
  clipped.kept
}

#[cfg(all(test, feature = "std"))]
mod tests;
