//! The mints, in the order an operation passes them: the classes, the application's answer, the
//! principal bound from it, the document validated under that principal, and the operation opened
//! out of both.
//!
//! Every type here that proves something has private fields and one function that builds it, and
//! this file is all of the crate that can see those fields.

use core::{
  fmt, mem,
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
  RequestHead, UploadId, UploadTable, request::Decoded, response_headers::Slot,
};
#[cfg(feature = "std")]
use crate::{ResponseHeaderError, ResponseHeaders};

/// How many operations one WebSocket runs at once where its class does not say: 32.
const SUBSCRIPTIONS_PER_SOCKET: NonZeroU32 = NonZeroU32::MIN.saturating_add(31);

/// How many rows of the validator's working memory a connection keeps between two documents.
///
/// An ordinary document needs fewer. A small one that spreads its fragments over and over can need
/// megabytes, which would otherwise stay with the connection until it closes. The widest
/// row is 64 bytes on a 64-bit target, so what is kept is at most about 512 KiB.
const SCRATCH_ROWS_KEPT: usize = 8_192;

/// How many schema sets this process has numbered.
static SETS: AtomicUsize = AtomicUsize::new(0);

/// How many connections this process has numbered.
///
/// A 64-bit counter is never used up. A 32-bit one is, after four billion connections, which a
/// server can reach, so there it has 255 more to follow it.
static CONNECTIONS: [AtomicUsize; CONNECTION_COUNTERS] =
  [const { AtomicUsize::new(0) }; CONNECTION_COUNTERS];
const CONNECTION_COUNTERS: usize = if usize::BITS < 64 { 256 } else { 1 };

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
/// set or connection an earlier one's number, and it would then answer to the earlier one's handles
/// or tickets.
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

/// Takes the next number of a connection from `counters`, each used up before the one after it, and
/// says which gave it.
fn next_connection(counters: &[AtomicUsize]) -> Option<(usize, u64)> {
  counters
    .iter()
    .enumerate()
    .find_map(|(index, counter)| Some((index, next_number(counter)?)))
}

/// What the application answers when it authenticates an HTTP exchange or a WebSocket.
///
/// The application alone builds one, to answer [`Action::Authenticate`]. It is not `Clone`: an
/// answer authenticates the one exchange or socket that asked.
#[non_exhaustive]
pub struct Authorized<P> {
  /// The principal the operations of that exchange or socket run under.
  pub principal: P,
  /// When its credential expires, or `None` for one that does not.
  ///
  /// An expiry that has already passed when the answer arrives is a denial, as though the answer
  /// were [`Denial::Unauthenticated`] with this expiry's challenge.
  pub expires: Option<Expiry>,
}

impl<P> Authorized<P> {
  /// An answer with `principal`, whose credential does not expire.
  pub const fn new(principal: P) -> Self {
    Self {
      principal,
      expires: None,
    }
  }

  /// The same answer, with a credential that ends at `expiry`.
  #[must_use]
  pub fn with_expiry(mut self, expiry: Expiry) -> Self {
    self.expires = Some(expiry);
    self
  }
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
#[non_exhaustive]
pub struct Expiry {
  /// The first second at which the credential no longer holds, in seconds since the Unix epoch, as
  /// a JWT's `exp` counts it (RFC 7519 §4.1.4).
  ///
  /// Milliseconds given here are read as seconds, and are then an expiry that never comes.
  pub unix: i64,
  /// The `WWW-Authenticate` value of a `401 Unauthorized` sent because of this expiry.
  pub challenge: Challenge,
}

impl Expiry {
  /// The expiry of a credential that no longer holds from the second [`unix`](Self::unix) on, after
  /// which `challenge` asks for another.
  pub const fn new(unix: i64, challenge: Challenge) -> Self {
    Self { unix, challenge }
  }
}

/// An answer's expiry, as each clock tells it.
///
/// It says when a credential ends, and not whose it is. So nothing runs under one, and a socket that
/// gives its principal up can keep it.
#[derive(Clone)]
pub(crate) struct Term {
  expiry: Expiry,
  /// When the monotonic clock reaches the expiry. `None` where the clocks run out before it.
  deadline: Option<Instant>,
}

impl Term {
  /// The term of an answer that arrives at `now` with `expiry`.
  ///
  /// The deadline is worked out here and never again. The wall clock can be stepped back later, and
  /// a deadline worked out from it a second time would move with it, past the expiry.
  fn starting(expiry: Expiry, now: Now) -> Self {
    let deadline = expiry.unix.checked_sub(now.unix).and_then(|left| {
      // Below zero the expiry has passed already, and is due at once.
      let left = u64::try_from(left).unwrap_or(0);
      now.mono.checked_add_duration(Duration::from_secs(left))
    });
    Self { expiry, deadline }
  }

  /// When the monotonic clock reaches the expiry, for the timer that waits for it.
  ///
  /// It was worked out when the answer arrived, and nothing moves it. `None` where the clocks run
  /// out before it.
  pub(crate) fn deadline(&self) -> Option<Instant> {
    self.deadline
  }

  /// Whether either clock has reached the expiry at `now`.
  ///
  /// The one place an expiry is compared, so that the answer, the opening of an operation and every
  /// other call agree on the second it comes in.
  pub(crate) fn over(&self, now: Now) -> bool {
    self.expiry.unix <= now.unix || self.deadline.is_some_and(|deadline| deadline <= now.mono)
  }
}

/// One connection's tickets, counted from zero under the connection's own number.
struct TicketCounter {
  /// `None` where the process has no number left to give.
  connection: Option<(usize, u64)>,
  next: u64,
}

impl TicketCounter {
  /// The ticket given where there is none left to give, whether the connection has counted to its
  /// end or has no number. It is the only one that can be given twice, and no answer redeems it.
  const SPENT: Ticket = Ticket {
    connection: (usize::MAX, u64::MAX),
    count: u64::MAX,
  };

  fn new() -> Self {
    Self {
      connection: next_connection(&CONNECTIONS),
      next: 0,
    }
  }

  fn take(&mut self) -> Ticket {
    let (Some(connection), Some(following)) = (self.connection, self.next.checked_add(1)) else {
      return Self::SPENT;
    };
    Ticket {
      connection,
      count: mem::replace(&mut self.next, following),
    }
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

impl Pending {
  /// Whether this question was asked under `ticket`, by which a revocation that overtakes its answer
  /// names it.
  ///
  /// The ticket itself is not lent. [`authenticated`] is given the one the answer carries, and given
  /// this question's own it would redeem any answer.
  pub(crate) fn asked_under(&self, ticket: Ticket) -> bool {
    self.ticket == ticket
  }
}

/// A principal the application answered for one ticket, with the term of that answer.
///
/// [`authenticated`] alone makes one.
pub(crate) struct Authenticated<P> {
  principal: P,
  term: Option<Term>,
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
/// - [`AuthRefused::Stale`] when `ticket` is not `pending`'s, whatever the answer says. A ticket of
///   another connection never is.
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
  match expires.map(|expiry| Term::starting(expiry, now)) {
    Some(term) if term.over(now) => Err(AuthRefused::Denied(Denial::Unauthenticated(
      term.expiry.challenge,
    ))),
    term => Ok(Authenticated {
      principal,
      term,
      ticket,
    }),
  }
}

/// A principal bound to its class, for as long as its exchange or its socket lasts, and the
/// operations prepared under it: one that outlives both keeps its share.
///
/// [`bind`] alone makes one, and a [`BoundHandle`] is the only way to it.
struct Bound<A: App> {
  principal: A::Principal,
  class: Arc<ClassConfig>,
  term: Option<Term>,
  ticket: Ticket,
  /// The headers that the exchange's operation adds to its response. They stand here since the two
  /// share nothing else.
  headers: Slot,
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
/// nothing for the operations bound to it. `headers` takes what those add to the response.
///
/// # Errors
///
/// [`Misconfigured`] when `set` did not answer the handle the principal names its class by.
pub(crate) fn bind<A: App>(
  set: &SchemaSet,
  who: Authenticated<A::Principal>,
  headers: Slot,
) -> Result<BoundHandle<A>, Misconfigured> {
  let Authenticated {
    principal,
    term,
    ticket,
  } = who;
  let class = Arc::clone(set.class(principal.class()).ok_or(Misconfigured)?);
  Ok(BoundHandle {
    bound: Arc::new(Bound {
      principal,
      class,
      term,
      ticket,
      headers,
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

  /// The headers that are added to the response.
  pub(crate) fn headers(&self) -> &Slot {
    &self.bound.headers
  }

  /// The expiry this principal was answered with, if it has one.
  pub(crate) fn expiry(&self) -> Option<&Expiry> {
    self.bound.term.as_ref().map(|term| &term.expiry)
  }

  /// The term of the answer this principal came with, if its credential expires.
  pub(crate) fn term(&self) -> Option<&Term> {
    self.bound.term.as_ref()
  }

  /// Whether the expiry has come, by either clock.
  ///
  /// A wall clock stepped forward ends the principal early, and one stepped back does not hold it
  /// past [`its deadline`](Term::deadline). This only answers: an exchange that may outlive its
  /// principal's credential does not ask.
  pub(crate) fn expired(&self, now: Now) -> bool {
    self.bound.term.as_ref().is_some_and(|term| term.over(now))
  }

  /// Gives up this share of the principal, and keeps the ticket a revocation would name.
  pub(crate) fn into_ticket(self) -> Ticket {
    self.bound.ticket
  }
}

/// A request's document, parsed for one principal, with the request it was parsed from.
///
/// [`parse`] alone makes one, so nothing is parsed before its principal is known, and a document
/// keeps its own request's variables and operation name.
struct Parsed<A: App> {
  document: ExecutableDocument<Bytes>,
  request: Decoded,
  bound: BoundHandle<A>,
}

/// Parses `request`'s query, which may be at most `document_bytes_max` bytes long, for `bound`.
///
/// # Errors
///
/// A request error for a query over the limit, which is not parsed, and for each syntax error.
/// Their locations are spans into the query.
#[allow(
  clippy::result_large_err,
  reason = "a refusal is the request error result itself, as the session's are"
)]
fn parse<A: App>(
  bound: &BoundHandle<A>,
  request: Decoded,
  document_bytes_max: u32,
) -> Result<Parsed<A>, RequestErrorResult<A::Value>> {
  let limits = &bound.bound.class.limits;
  let len = request.query.len();
  if u64::try_from(len).unwrap_or(u64::MAX) > u64::from(document_bytes_max) {
    return Err(refusal(
      limits,
      format_args!("the document is {len} bytes long, over the limit of {document_bytes_max}"),
    ));
  }
  let mut refusals = Refusals::new(limits);
  let answer = Syntactic::new().executable_document(&request.query, &mut refusals);
  let Ok(parsed) = answer else {
    return Err(refusals.finish("the document has a syntax error"));
  };
  Ok(Parsed {
    document: parsed.into_components().document,
    request,
    bound: bound.share(),
  })
}

/// A document that is valid against the schema of its principal's class, with that principal.
///
/// [`validate`] alone makes one, so a document cannot be paired with another principal, nor with
/// the schema of another class.
struct Validated<A: App> {
  holder: Owned<Bytes>,
  request: Decoded,
  bound: BoundHandle<A>,
}

/// Validates a parsed document against the schema of its principal's class, within that class's
/// budget.
///
/// # Errors
///
/// A request error for each violation, in the validator's order.
#[allow(
  clippy::result_large_err,
  reason = "a refusal is the request error result itself, as the session's are"
)]
fn validate<A: App>(
  parsed: Parsed<A>,
  scratch: &mut Scratch,
) -> Result<Validated<A>, RequestErrorResult<A::Value>> {
  let Parsed {
    document,
    request,
    bound,
  } = parsed;
  let class = &bound.bound.class;
  let mut violations: Violations<'_, A::Value> = Violations {
    schema: &class.schema,
    refusals: Refusals::new(&class.limits),
  };
  validate_executable(
    &class.schema,
    &document,
    scratch,
    &class.budget,
    &mut violations,
  )
  .map_err(|_| violations.refusals.finish("the document is not valid"))?;
  let schema = Arc::clone(&class.schema);
  let Ok(holder) = Owned::new(schema, Arc::new(document), request.query.clone()) else {
    return Err(refusal(
      &class.limits,
      format_args!("the document is not UTF-8"),
    ));
  };
  Ok(Validated {
    holder,
    request,
    bound,
  })
}

/// Why a request did not become an operation ready to open, by the stage that refused it.
///
/// The errors of a refused document are in the order they were found, as many as its principal's
/// class admits.
#[derive(Debug)]
pub(crate) enum PrepareRefused<V> {
  /// The id holds no reservation: the operation was dropped while its request arrived, or it has
  /// opened. The request was not read, and its client is told nothing.
  NotReserved,
  /// The document is too long, or has a syntax error.
  Parse(RequestErrorResult<V>),
  /// The document is not valid against the schema of its principal's class, or is not UTF-8.
  Validate(RequestErrorResult<V>),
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

/// One operation ready to open, as one value: its reserved id, its valid document with the
/// principal it is valid under, and the kinds its transport carries.
///
/// [`Ops::prepare`] alone makes one, so operations that wait together cannot trade their parts.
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

/// Why a prepared operation did not open.
///
/// Its reservation is gone in every case, with its key, and so is its share of the principal.
#[derive(Debug)]
#[allow(
  clippy::large_enum_variant,
  reason = "a refusal is the request error result itself, as the session's are"
)]
pub(crate) enum OpenRefused<V> {
  /// Its principal had expired by the time it would have opened, so `Handler::begin` did not run.
  Expired,
  /// The session refused it.
  ///
  /// [`OpenRefusal::NotReserved`] comes before `Handler::begin`: the operation was dropped while it
  /// waited, or has opened already, and its client is told nothing more about it. Every other
  /// refusal comes after it.
  BySession(OpenRefusal<V>),
}

/// What an operation's resolvers run under: its principal, the head and the uploads of the request
/// it came in, and the headers they add to its response.
///
/// The machine makes one when it opens an operation, and nothing else can: it has no constructor
/// and no `Clone`. Its principal is the one the operation's document was validated for, against the
/// schema of that principal's class, so the three cannot come apart.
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

  /// Adds headers of the application's own to the response, such as a cookie or a trace id.
  ///
  /// A resolver that answers later takes the handle along. What it adds is there before its value
  /// is, so it is too late for its own field only if its client goes or its principal is withdrawn
  /// meanwhile.
  ///
  /// # Errors
  ///
  /// - [`ResponseHeaderError::Streamed`] for an operation on a WebSocket, and for one whose client
  ///   asked for an event stream. So a resolver that has to set a cookie asks here first, and does
  ///   nothing that it would have to undo.
  /// - [`ResponseHeaderError::TooLate`] once nobody waits for the response any more, as when a
  ///   mutation outlives its client.
  #[cfg(feature = "std")]
  #[cfg_attr(docsrs, doc(cfg(feature = "std")))]
  pub fn response_headers(&self) -> Result<ResponseHeaders, ResponseHeaderError> {
    self.bound.headers().handle()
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

/// The connection's one session, its one count of tickets, and the validator's working memory.
///
/// A connection builds one and keeps it for its whole life, an upgrade to a WebSocket included. The
/// ids and the tickets it gives are its own. So a late answer to its HTTP phase finds nothing in
/// it, where a second `Ops` would refuse the same answer as another connection's.
///
/// The session is reached only through the methods here. None of them lends it, and
/// [`open`](Self::open) alone opens an operation.
///
/// # Panics
///
/// Every method that takes an operation's id or a resolver's token panics on one that another
/// connection's session minted, as the session does. Only a driver that mixes two connections up
/// can hand one over.
pub(crate) struct Ops<A: App> {
  session: Session<Bytes, A::Space, RequestContext<A>>,
  tickets: TicketCounter,
  scratch: Scratch,
}

impl<A: App> Ops<A> {
  /// The operations of a new connection. Called only by the connection's own constructors.
  pub(crate) fn new(limits: SessionLimits) -> Self {
    Self {
      session: Session::new(limits),
      tickets: TicketCounter::new(),
      scratch: Scratch::new(),
    }
  }

  /// Asks the application who sent `input`: queues the action under a new ticket, and returns the
  /// pending question that the answer to that ticket redeems.
  ///
  /// A connection for which the process had no number left asks a question no answer can redeem.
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

  /// Makes the reserved operation `op` ready to open: parses the document of `request`, which may
  /// be at most `document_bytes_max` bytes long, and validates it against the schema of `bound`'s
  /// class.
  ///
  /// `op` is the id reserved for `request`, `bound` the principal of the exchange or the socket it
  /// came in on, and `transport` what carries it. They are taken as given, and are one value from
  /// here on.
  ///
  /// # Errors
  ///
  /// [`PrepareRefused`], by the stage that refused. A refused document's reservation is released
  /// with its key, and its drop is queued on `events` as [`DropReason::Refused`].
  #[allow(
    clippy::result_large_err,
    reason = "a refusal is the request error result itself, as the session's are"
  )]
  pub(crate) fn prepare(
    &mut self,
    op: OpId,
    bound: &BoundHandle<A>,
    request: Decoded,
    transport: Transport,
    document_bytes_max: u32,
    events: &mut VecDeque<Event>,
  ) -> Result<Prepared<A>, PrepareRefused<A::Value>> {
    if !self.session.is_reserved(op) {
      return Err(PrepareRefused::NotReserved);
    }
    let checked = match parse(bound, request, document_bytes_max) {
      Ok(parsed) => validate(parsed, &mut self.scratch).map_err(PrepareRefused::Validate),
      Err(errors) => Err(PrepareRefused::Parse(errors)),
    };
    if self.scratch.capacity() > SCRATCH_ROWS_KEPT {
      self.scratch = Scratch::new();
    }
    match checked {
      Ok(validated) => Ok(Prepared {
        op,
        validated,
        kinds: transport.kinds(),
      }),
      Err(refused) => {
        self.release(op, DropReason::Refused, events);
        Err(refused)
      }
    }
  }

  /// Opens a prepared operation at `now`, and returns its kind.
  ///
  /// Everything the operation runs under comes out of `prepared`: its document and its variables,
  /// its class's schema, limits and cost policy, the kinds its transport carries, and the context
  /// that `handler` begins it under and its resolvers read. The kind is the session's own, of the
  /// operation it selected.
  ///
  /// # Errors
  ///
  /// [`OpenRefused`]. An operation whose reservation is gone, or whose principal has expired by
  /// `now`, is refused before `handler` hears of it. The second is a drop, queued on `events` as
  /// [`DropReason::Expired`]. The session's own refusals come after `handler` has begun the
  /// operation.
  #[allow(
    clippy::result_large_err,
    reason = "a refusal is the request error result itself, as the session's are"
  )]
  pub(crate) fn open(
    &mut self,
    now: Now,
    prepared: Prepared<A>,
    handler: &mut impl Handler<A>,
    events: &mut VecDeque<Event>,
  ) -> Result<OperationKind, OpenRefused<A::Value>> {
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
    if !self.session.is_reserved(op) {
      return Err(OpenRefused::BySession(OpenRefusal::NotReserved));
    }
    if bound.expired(now) {
      self.release(op, DropReason::Expired, events);
      return Err(OpenRefused::Expired);
    }
    let class = Arc::clone(&bound.bound.class);
    let context = RequestContext {
      bound,
      head: Arc::clone(&request.head),
      uploads: request.uploads.clone(),
    };
    let (space, root) = handler.begin(&context);
    let variables = request.variables();
    let opening = OpRequest::new(
      holder,
      request.operation_name.as_deref(),
      &variables,
      space,
      root,
      context,
      kinds,
      Some(&class.cost),
      class.limits,
    );
    self
      .session
      .open(op, opening)
      .map_err(OpenRefused::BySession)
  }

  /// Drops an operation that is reserved and has not opened, reports it as `reason`, and returns
  /// whether there was one.
  ///
  /// Its id and its key are released, and a [`Prepared`] still held for it opens nothing. On
  /// `false` nothing has changed: `op` is open, or it has ended. So a revocation can drop whatever
  /// has not opened and never cut a mutation that has begun.
  #[must_use = "`false` is an operation that was not dropped: it is open, or it has ended"]
  pub(crate) fn drop_unopened(
    &mut self,
    op: OpId,
    reason: DropReason,
    events: &mut VecDeque<Event>,
  ) -> bool {
    let reserved = self.session.is_reserved(op);
    if reserved {
      self.release(op, reason, events);
    }
    reserved
  }

  /// Releases the reservation `op` holds, and reports the drop.
  fn release(&mut self, op: OpId, reason: DropReason, events: &mut VecDeque<Event>) {
    self.session.cancel(op);
    events.push_back(Event::OpDropped { reason });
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

  /// Frees the client's id that `op` holds, and leaves `op` live. Returns whether it held one.
  ///
  /// The client may name another operation by the id from here on, and
  /// [`op_by_key`](Self::op_by_key) no longer finds `op`. It still counts toward the operations its
  /// socket may run, and ends as it would have.
  pub(crate) fn release_key(&mut self, op: OpId) -> bool {
    self.session.release_key(op)
  }

  /// How many operations are reserved or open.
  pub(crate) fn live(&self) -> u32 {
    self.session.live()
  }

  /// Ends an open operation where it stands, and returns whether there was one.
  ///
  /// On `false` nothing has changed: `op` is reserved, and is
  /// [`drop_unopened`](Self::drop_unopened)'s to drop and report, or it has ended.
  #[must_use = "`false` is an operation that was not cancelled: it is reserved, or it has ended"]
  pub(crate) fn cancel(&mut self, op: OpId) -> bool {
    if self.session.is_reserved(op) {
      return false;
    }
    let live = self.session.live();
    self.session.cancel(op);
    self.session.live() != live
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
