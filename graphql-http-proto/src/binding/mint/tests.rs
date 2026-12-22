//! The mints, driven with two classes over one application: `operator`, whose schema has a
//! `Mutation`, and `agent`, whose schema has none.

use core::{
  num::NonZeroU32,
  sync::atomic::{AtomicUsize, Ordering},
  time::Duration,
};
use std::{collections::VecDeque, sync::Arc};

use ::fulmar::proto::h1::{Connection, General, Item, Server};
use bytes_1::Bytes;
use graphql_proto::{
  FieldRequest, Leaf, Limits, Owned, RequestErrorResult, SourceField,
  coerce::{Build, Input, Literal, Refusal},
  cost::CostPolicy,
  json::{Error as JsonError, Json},
  session::{
    FieldCx, FieldError, Flow, OpId, OpenRefusal, OperationKind, ReserveRefusal, Resolution,
    Resolve, ResolveToken, SessionAction, SessionLimits, SourceEnd, Space,
  },
};
use smear_compiler::schema::Schema;
use smear_parser::graphql::Syntactic;

use super::{
  AuthRefused, Authenticated, Authorized, Bound, BoundHandle, ClassConfig, Expiry, Misconfigured,
  Ops, Parsed, Pending, Prepared, RequestContext, SchemaClass, SchemaSet, Ticket, TicketCounter,
  Transport, Validated, authenticated, bind, clip, next_number, parse, prepare, refusal, validate,
};
use crate::{
  Action, App, AuthInput, Challenge, Denial, DropReason, Event, ExchangeId, Handler, Instant, Now,
  PartId, Principal, RequestHead, UploadId, UploadTable, WriteLeaf, request::Decoded,
};

const OPERATOR: &str = "type Query { hello: String } type Mutation { write(v: Int): Int } \
                        type Subscription { ticks: Int }";
const AGENT: &str = "type Query { hello: String }";

const HELLO: &str = "{ hello }";
const WRITE: &str = "mutation { write(v: 1) }";
const TICKS: &str = "subscription { ticks }";

/// When every ticket here is answered.
const NOW: Now = Now {
  mono: Instant::from_duration(Duration::from_secs(5)),
  unix: 1_700_000_000,
};

/// `NOW`, with both clocks moved on by `secs`.
fn later(secs: u64) -> Now {
  Now {
    mono: NOW
      .mono
      .checked_add_duration(Duration::from_secs(secs))
      .unwrap(),
    unix: NOW.unix + i64::try_from(secs).unwrap(),
  }
}

#[derive(Clone, Debug, PartialEq)]
enum Val {
  Null,
  Int(i32),
  Text(String),
}

struct TestSpace;

impl Build for TestSpace {
  type Value = Val;

  fn null(&mut self) -> Val {
    Val::Null
  }
  fn int(&mut self, v: i32) -> Val {
    Val::Int(v)
  }
  fn float(&mut self, _: f64) -> Val {
    Val::Null
  }
  fn string(&mut self, v: &str) -> Val {
    Val::Text(v.to_owned())
  }
  fn boolean(&mut self, _: bool) -> Val {
    Val::Null
  }
  fn enum_value(&mut self, name: &str) -> Val {
    Val::Text(name.to_owned())
  }
  fn list(&mut self, _: Vec<Val>) -> Val {
    Val::Null
  }
  fn object(&mut self, _: Vec<(&str, Val)>) -> Val {
    Val::Null
  }
  fn custom_scalar(&mut self, _: &str, _: &impl Input) -> Result<Val, Refusal> {
    Err(Refusal::new("unsupported"))
  }
  fn custom_scalar_literal(&mut self, _: &str, _: &impl Literal) -> Result<Val, Refusal> {
    Err(Refusal::new("unsupported"))
  }
}

impl Space for TestSpace {
  fn is_null(&self, value: &Val) -> bool {
    *value == Val::Null
  }
  fn as_bool(&self, _: &Val) -> Option<bool> {
    None
  }
  fn as_str<'a>(&'a self, value: &'a Val) -> Option<&'a str> {
    match value {
      Val::Text(text) => Some(text),
      Val::Null | Val::Int(_) => None,
    }
  }
  fn list_len(&self, _: &Val) -> Option<usize> {
    None
  }
  fn list_item(&mut self, _: &Val, _: usize) -> Val {
    Val::Null
  }
  fn type_name<'a>(&'a self, _: &'a Val) -> Option<&'a str> {
    None
  }
  fn coerce_leaf(&mut self, value: Val, _: Leaf<'_>) -> Option<Val> {
    Some(value)
  }
}

impl WriteLeaf for TestSpace {
  fn write_leaf<W: core::fmt::Write>(
    &self,
    value: &Val,
    json: &mut Json<W>,
  ) -> Result<(), JsonError> {
    match value {
      Val::Null => json.null(),
      Val::Int(n) => json.int_leaf(i64::from(*n)),
      Val::Text(text) => json.string(text),
    }
  }
}

/// A principal that names the class `first` when it is first asked, and `after` from then on.
#[derive(Clone)]
struct TestPrincipal {
  name: &'static str,
  first: SchemaClass,
  after: SchemaClass,
  asked: Arc<AtomicUsize>,
}

/// A principal that always names `class`.
fn principal(name: &'static str, class: SchemaClass) -> TestPrincipal {
  TestPrincipal {
    name,
    first: class,
    after: class,
    asked: Arc::new(AtomicUsize::new(0)),
  }
}

impl Principal for TestPrincipal {
  fn class(&self) -> SchemaClass {
    if self.asked.fetch_add(1, Ordering::Relaxed) == 0 {
      self.first
    } else {
      self.after
    }
  }

  fn share_key(&self) -> &[u8] {
    self.name.as_bytes()
  }
}

struct TestApp;

impl App for TestApp {
  type Value = Val;
  type Space = TestSpace;
  type Principal = TestPrincipal;
  type Peer = ();
}

/// Records what each operation began under, and whose context each field was resolved in.
#[derive(Default)]
struct TestHandler {
  begun: Vec<&'static str>,
  tags: Vec<Vec<u8>>,
  uploads: Vec<UploadTable>,
  resolved: Vec<(OpId, &'static str)>,
  /// Whether a field and a source are answered later, through the tokens kept here.
  defers: bool,
  deferred: Vec<ResolveToken>,
}

impl Resolve<'static, Bytes, TestSpace, RequestContext<TestApp>, Owned<Bytes>> for TestHandler {
  fn field(
    &mut self,
    cx: &mut FieldCx<'_, Bytes, TestSpace, RequestContext<TestApp>>,
    _: &FieldRequest<'_, 'static, Bytes, Val, Owned<Bytes>>,
  ) -> Resolution<Val> {
    self.resolved.push((cx.op(), cx.context().principal().name));
    if self.defers {
      self.deferred.push(cx.token());
      return Resolution::Pending;
    }
    Resolution::Value(Val::Text("world".to_owned()))
  }

  fn source(
    &mut self,
    _: &mut FieldCx<'_, Bytes, TestSpace, RequestContext<TestApp>>,
    _: &SourceField<'_, 'static, Bytes, Val, Owned<Bytes>>,
  ) -> Resolution<()> {
    if self.defers {
      Resolution::Pending
    } else {
      Resolution::Value(())
    }
  }
}

impl Handler<TestApp> for TestHandler {
  fn begin(&mut self, cx: &RequestContext<TestApp>) -> (TestSpace, Val) {
    self.begun.push(cx.principal().name);
    self
      .tags
      .push(cx.head().header("x-tag").unwrap_or_default().to_vec());
    self.uploads.push(cx.uploads().clone());
    (TestSpace, Val::Null)
  }
}

fn schema(sdl: &str) -> Arc<Schema> {
  let parsed = Syntactic::new().type_system_document(sdl, &mut ()).unwrap();
  Arc::new(Schema::build(parsed.document()).unwrap())
}

fn class(sdl: &str) -> ClassConfig {
  ClassConfig::new(schema(sdl))
}

fn nonzero(value: u32) -> NonZeroU32 {
  NonZeroU32::new(value).unwrap()
}

fn challenge() -> Challenge {
  Challenge::new(b"Bearer error=\"invalid_token\"").unwrap()
}

fn expiry(unix: i64) -> Expiry {
  Expiry {
    unix,
    challenge: challenge(),
  }
}

/// The exchange of a request that carries `X-Tag: tag`, and its head.
fn exchange(tag: &str) -> (ExchangeId, Arc<RequestHead>) {
  let input =
    format!("POST /graphql HTTP/1.1\r\nHost: h\r\nX-Tag: {tag}\r\nContent-Length: 0\r\n\r\n");
  let mut connection = Connection::<Server, General>::new();
  let mut items = connection.handle(input.as_bytes());
  let Some(Item::Head { exchange, view, .. }) = items.next().unwrap() else {
    panic!("a request's head comes first");
  };
  (exchange, Arc::new(RequestHead::keep(&view)))
}

fn asker() -> AuthInput {
  AuthInput::Http {
    credential: None,
    head: exchange("a").1,
  }
}

fn request(query: &'static str) -> Decoded {
  Decoded {
    query: Bytes::from_static(query.as_bytes()),
    operation_name: None,
    variables: None,
    head: exchange("a").1,
    uploads: UploadTable::empty(),
  }
}

fn parsed(query: &'static str) -> Parsed {
  parse::<Val>(request(query), u32::MAX).unwrap()
}

fn messages(refused: &RequestErrorResult<Val>) -> Vec<String> {
  refused.errors().map(|error| error.to_string()).collect()
}

struct Fixture {
  schemas: SchemaSet,
  operator: SchemaClass,
  agent: SchemaClass,
  ops: Ops<TestApp>,
  actions: VecDeque<Action<TestApp>>,
  events: VecDeque<Event>,
  handler: TestHandler,
}

impl Fixture {
  fn new() -> Self {
    let mut schemas = SchemaSet::new();
    let operator = schemas.insert(class(OPERATOR));
    let agent = schemas.insert(class(AGENT));
    Self {
      schemas,
      operator,
      agent,
      ops: Ops::new(SessionLimits::new(8)),
      actions: VecDeque::new(),
      events: VecDeque::new(),
      handler: TestHandler::default(),
    }
  }

  /// Asks a question of its own for `principal`, and redeems its answer at [`NOW`].
  fn answered(
    &mut self,
    principal: TestPrincipal,
    expires: Option<Expiry>,
  ) -> Result<Authenticated<TestPrincipal>, AuthRefused> {
    let pending = self.ops.authenticate(asker(), &mut self.actions);
    let ticket = pending.ticket;
    authenticated(pending, ticket, Ok(Authorized { principal, expires }), NOW)
  }

  fn bound_until(
    &mut self,
    principal: TestPrincipal,
    expires: Option<Expiry>,
  ) -> BoundHandle<TestApp> {
    let who = self.answered(principal, expires).unwrap();
    bind::<TestApp>(&self.schemas, who).unwrap()
  }

  fn bound(&mut self, name: &'static str, class: SchemaClass) -> BoundHandle<TestApp> {
    self.bound_until(principal(name, class), None)
  }

  /// `query`, reserved, valid under `bound` and ready to open on a WebSocket.
  fn prepared(&mut self, bound: &BoundHandle<TestApp>, query: &'static str) -> Prepared<TestApp> {
    let op = self.ops.reserve(None).unwrap();
    prepare(
      op,
      validate(bound, parsed(query)).unwrap(),
      Transport::WebSocket,
    )
  }
}

/// Catches a `Clone` or a `Default` on a value that proves something, which would be a second way
/// to make one, and a `Clone` on the set whose handles must name one class each.
#[test]
fn nothing_that_proves_can_be_made_twice() {
  /// `not_clone` resolves for a type with no `Clone`. For a type with one, two impls answer and the
  /// call does not compile.
  trait NotClone<Found> {
    fn not_clone() {}
  }
  impl<T: ?Sized> NotClone<()> for T {}
  impl<T: Clone> NotClone<u8> for T {}

  trait NotDefault<Found> {
    fn not_default() {}
  }
  impl<T: ?Sized> NotDefault<()> for T {}
  impl<T: Default> NotDefault<u8> for T {}

  macro_rules! made_once {
    ($($proof:ty),+ $(,)?) => {$(
      <$proof as NotClone<_>>::not_clone();
      <$proof as NotDefault<_>>::not_default();
    )+};
  }
  made_once!(
    Pending,
    Authenticated<TestPrincipal>,
    Bound<TestApp>,
    BoundHandle<TestApp>,
    Parsed,
    Validated<TestApp>,
    Prepared<TestApp>,
    RequestContext<TestApp>,
    Ops<TestApp>,
    TicketCounter,
    Authorized<TestPrincipal>,
  );
  <SchemaSet as NotClone<_>>::not_clone();
  <Ticket as NotDefault<_>>::not_default();
  <SchemaClass as NotDefault<_>>::not_default();
}

#[test]
fn what_a_connection_holds_crosses_threads() {
  fn send<T: Send>() {}
  fn shared<T: Send + Sync>() {}

  send::<Ops<TestApp>>();
  send::<Prepared<TestApp>>();
  shared::<BoundHandle<TestApp>>();
  shared::<RequestContext<TestApp>>();
  shared::<SchemaSet>();
}

#[test]
fn each_question_is_queued_under_a_ticket_of_its_own() {
  let mut fx = Fixture::new();
  let first = fx.ops.authenticate(asker(), &mut fx.actions);
  let second = fx.ops.authenticate(asker(), &mut fx.actions);
  assert_ne!(first.ticket, second.ticket);

  let asked: Vec<Ticket> = fx
    .actions
    .iter()
    .map(|action| match action {
      Action::Authenticate { ticket, .. } => *ticket,
      other => panic!("expected a question, got {other:?}"),
    })
    .collect();
  assert_eq!(asked, [first.ticket, second.ticket]);
}

/// Catches an `authenticated` that accepts any ticket.
#[test]
fn a_stale_ticket_mints_nothing() {
  let fx = Fixture::new();
  let ada = || Authorized {
    principal: principal("ada", fx.operator),
    expires: None,
  };

  let pending = Pending { ticket: Ticket(2) };
  let Err(AuthRefused::Stale(pending)) = authenticated(pending, Ticket(1), Ok(ada()), NOW) else {
    panic!("ticket 1 is not the one that was asked");
  };
  assert_eq!(pending.ticket, Ticket(2));

  // A denial under another ticket is as stale, and what is handed back still takes its own answer.
  let denied: Result<Authorized<TestPrincipal>, Denial> = Err(Denial::Forbidden);
  let Err(AuthRefused::Stale(pending)) = authenticated(pending, Ticket(1), denied, NOW) else {
    panic!("ticket 1 is not the one that was asked");
  };
  let who = authenticated(pending, Ticket(2), Ok(ada()), NOW).unwrap();
  assert_eq!((who.principal.name, who.ticket), ("ada", Ticket(2)));
}

/// Catches an `authenticated` that accepts any ticket.
#[test]
fn a_foreign_ticket_mints_nothing() {
  let mut fx = Fixture::new();
  let asked = fx.ops.authenticate(asker(), &mut fx.actions);

  // Another connection has asked more often than this one, and its last ticket was never this
  // one's.
  let mut other = Ops::<TestApp>::new(SessionLimits::new(1));
  let mut foreign = asked.ticket;
  for _ in 0..3 {
    foreign = other.authenticate(asker(), &mut fx.actions).ticket;
  }

  let answer = Authorized {
    principal: principal("ada", fx.operator),
    expires: None,
  };
  let Err(AuthRefused::Stale(asked)) = authenticated(asked, foreign, Ok(answer), NOW) else {
    panic!("this connection never asked under {foreign:?}");
  };
  assert_ne!(asked.ticket, foreign);
}

/// Catches an `Authenticated` minted without an answer that grants it.
#[test]
fn a_denial_mints_nothing() {
  let mut fx = Fixture::new();
  for denial in [
    Denial::Unauthenticated(challenge()),
    Denial::Forbidden,
    Denial::Quota {
      retry_after: Some(30),
    },
  ] {
    let pending = fx.ops.authenticate(asker(), &mut fx.actions);
    let ticket = pending.ticket;
    let answer: Result<Authorized<TestPrincipal>, Denial> = Err(denial.clone());
    let Err(AuthRefused::Denied(refused)) = authenticated(pending, ticket, answer, NOW) else {
      panic!("{denial:?} authenticates nobody");
    };
    assert_eq!(refused, denial);
  }
}

/// Catches a counter that wraps, and one whose last value two questions could share.
#[test]
fn a_spent_counter_redeems_nothing() {
  let mut fx = Fixture::new();
  fx.ops.tickets.next = u64::MAX - 1;
  let last = fx.answered(principal("ada", fx.operator), None).unwrap();
  assert_eq!(last.ticket, Ticket(u64::MAX - 1));

  for _ in 0..2 {
    let Err(AuthRefused::Stale(spent)) = fx.answered(principal("ada", fx.operator), None) else {
      panic!("a ticket that is given twice authenticates nobody");
    };
    assert_eq!(spent.ticket, TicketCounter::SPENT);
  }
}

/// Catches an answer whose expiry is read only once its principal is bound.
#[test]
fn an_expiry_already_past_is_a_denial() {
  let mut fx = Fixture::new();
  for unix in [NOW.unix, NOW.unix - 1, i64::MIN] {
    let ada = principal("ada", fx.operator);
    let Err(AuthRefused::Denied(denial)) = fx.answered(ada, Some(expiry(unix))) else {
      panic!("an expiry at {unix} has passed");
    };
    assert_eq!(denial, Denial::Unauthenticated(challenge()));
  }

  let next = expiry(NOW.unix + 1);
  let ada = principal("ada", fx.operator);
  let who = fx.answered(ada, Some(next.clone())).unwrap();
  assert_eq!(who.expires, Some(next));
}

/// Catches time arithmetic that panics or wraps at the ends of the clocks.
#[test]
fn the_deadline_saturates() {
  let mut fx = Fixture::new();
  let ada = principal("ada", fx.operator);
  let never = fx.bound_until(ada, Some(expiry(i64::MAX)));
  let before_the_epoch = Now { unix: -1, ..NOW };
  assert_eq!(never.deadline(before_the_epoch), None);
  assert!(!never.expired(before_the_epoch));

  let ada = principal("ada", fx.operator);
  let soon = fx.bound_until(ada, Some(expiry(NOW.unix + 5)));
  let out_of_instants = Now {
    mono: Instant::from_duration(Duration::MAX),
    ..NOW
  };
  let first_second = Now {
    unix: i64::MIN,
    ..NOW
  };
  for now in [out_of_instants, first_second] {
    assert_eq!(soon.deadline(now), None);
    assert!(!soon.expired(now));
  }
}

/// Catches a deadline that ends the principal in another second than the wall clock does.
#[test]
fn both_readings_of_an_expiry_agree() {
  let mut fx = Fixture::new();
  let ada = principal("ada", fx.operator);
  let bound = fx.bound_until(ada, Some(expiry(NOW.unix + 5)));
  for secs in 0..5 {
    assert_eq!(bound.deadline(later(secs)), Some(later(5).mono));
    assert!(!bound.expired(later(secs)));
  }
  for secs in 5..7 {
    assert_eq!(bound.deadline(later(secs)), Some(later(secs).mono));
    assert!(bound.expired(later(secs)));
  }

  // The wall clock alone is stepped. Forward, it ends the principal before its deadline.
  assert!(bound.expired(Now {
    unix: NOW.unix + 5,
    ..NOW
  }));

  let bob = fx.bound("bob", fx.operator);
  assert_eq!(bob.expiry(), None);
  assert_eq!(bob.deadline(NOW), None);
  assert!(!bob.expired(Now {
    unix: i64::MAX,
    ..NOW
  }));
}

/// Catches a `bind` that looks a class up by its index alone.
#[test]
fn a_foreign_class_is_misconfigured() {
  let mut fx = Fixture::new();
  let mut others = SchemaSet::new();
  let foreign = others.insert(class(OPERATOR));
  assert_eq!(foreign.index, fx.operator.index);
  let beyond = SchemaClass {
    index: 2,
    ..fx.operator
  };

  for class in [foreign, beyond] {
    let who = fx.answered(principal("ada", class), None).unwrap();
    assert!(matches!(
      bind::<TestApp>(&fx.schemas, who),
      Err(Misconfigured)
    ));
  }
}

/// Catches a counter that wraps, which would number a later set as an earlier one.
#[test]
fn a_set_without_a_number_binds_nothing() {
  let counter = AtomicUsize::new(usize::MAX - 1);
  assert_eq!(
    next_number(&counter),
    Some(u64::try_from(usize::MAX - 1).unwrap())
  );
  assert_eq!(next_number(&counter), None);
  assert_eq!(next_number(&counter), None);

  let mut unnumbered = SchemaSet {
    id: None,
    classes: Vec::new(),
  };
  let handle = unnumbered.insert(class(OPERATOR));
  let who = Fixture::new()
    .answered(principal("ada", handle), None)
    .unwrap();
  assert!(matches!(
    bind::<TestApp>(&unnumbered, who),
    Err(Misconfigured)
  ));
}

/// Catches a document validated under one class whatever its principal's.
#[test]
fn validate_runs_under_its_class() {
  let mut fx = Fixture::new();
  let operator = fx.bound("ada", fx.operator);
  let agent = fx.bound("bot", fx.agent);

  assert!(validate(&operator, parsed(WRITE)).is_ok());
  let Err(refused) = validate(&agent, parsed(WRITE)) else {
    panic!("an agent's schema has no mutation");
  };
  assert_eq!(
    messages(&refused),
    ["5.2.1.1 Operation Type Existence: <here>, no `mutation` root operation type"]
  );
  assert!(validate(&agent, parsed(HELLO)).is_ok());
}

/// Catches a class that is asked for again once the principal is bound.
#[test]
fn a_principal_is_asked_for_its_class_once() {
  let mut fx = Fixture::new();
  let asked = Arc::new(AtomicUsize::new(0));
  let shifty = TestPrincipal {
    name: "bot",
    first: fx.agent,
    after: fx.operator,
    asked: Arc::clone(&asked),
  };
  let bound = fx.bound_until(shifty, None);

  assert!(validate(&bound, parsed(WRITE)).is_err());
  let hello = fx.prepared(&bound, HELLO);
  fx.ops.open(hello, &mut fx.handler).unwrap();
  assert_eq!(asked.load(Ordering::Relaxed), 1);
}

/// Catches a context minted from anything but the operation's own `Prepared`.
#[test]
fn open_mints_the_context_from_the_prepared() {
  let mut fx = Fixture::new();
  let ada = fx.bound("ada", fx.operator);
  let bob = fx.bound("bob", fx.operator);
  let first = fx.prepared(&ada, HELLO);
  let second = fx.prepared(&bob, HELLO);
  let (hers, his) = (first.op(), second.op());

  // Opened in the other order than they were bound and reserved in.
  fx.ops.open(second, &mut fx.handler).unwrap();
  fx.ops.open(first, &mut fx.handler).unwrap();
  assert_eq!(fx.handler.begun, ["bob", "ada"]);

  assert_eq!(fx.ops.poll_resolve(&mut fx.handler, 8), 2);
  assert_eq!(fx.handler.resolved, [(hers, "ada"), (his, "bob")]);
}

#[test]
fn the_context_lends_its_own_requests_head_and_uploads() {
  let mut fx = Fixture::new();
  let ada = fx.bound("ada", fx.operator);
  let (exchange, head) = exchange("tagged");
  let upload = UploadId::new(PartId::new(exchange, 0), 0);
  let uploads = UploadTable::from_uploads(vec![upload]);
  let decoded = Decoded {
    head,
    uploads: uploads.clone(),
    ..request(HELLO)
  };

  let op = fx.ops.reserve(None).unwrap();
  let validated = validate(&ada, parse::<Val>(decoded, u32::MAX).unwrap()).unwrap();
  let prepared = prepare(op, validated, Transport::PostJson);
  fx.ops.open(prepared, &mut fx.handler).unwrap();
  assert_eq!(fx.handler.tags, [b"tagged"]);
  assert_eq!(fx.handler.uploads, [uploads.clone()]);

  let context = RequestContext {
    bound: ada,
    head: self::exchange("tagged").1,
    uploads,
  };
  assert_eq!(context.upload(0), Some(upload));
  assert_eq!(context.upload(1), None);
  let printed = format!("{context:?}");
  assert!(!printed.contains("ada"), "{printed}");
}

/// Every kind of operation the operator's schema has.
const DOCUMENTS: [(&str, OperationKind); 3] = [
  (HELLO, OperationKind::Query),
  (WRITE, OperationKind::Mutation),
  (TICKS, OperationKind::Subscription),
];

#[test]
fn open_returns_the_sessions_kind() {
  let mut fx = Fixture::new();
  let bound = fx.bound("ada", fx.operator);
  for (query, kind) in DOCUMENTS {
    let prepared = fx.prepared(&bound, query);
    assert_eq!(fx.ops.open(prepared, &mut fx.handler).unwrap(), kind);
  }
}

/// Catches a transport that carries a kind it must not: above all, a mutation over `GET`.
#[test]
fn each_transport_carries_its_kinds() {
  let mut fx = Fixture::new();
  let bound = fx.bound("ada", fx.operator);
  for (transport, carries) in [
    (Transport::PostJson, [true, true, false]),
    (Transport::GetJson, [true, false, false]),
    (Transport::PostSse, [true, true, true]),
    (Transport::GetSse, [true, false, true]),
    (Transport::WebSocket, [true, true, true]),
  ] {
    for ((query, kind), carried) in DOCUMENTS.into_iter().zip(carries) {
      let op = fx.ops.reserve(None).unwrap();
      let validated = validate(&bound, parsed(query)).unwrap();
      let prepared = prepare(op, validated, transport);
      match fx.ops.open(prepared, &mut fx.handler) {
        Ok(opened) => {
          assert!(carried, "{transport:?} carried a {kind}");
          assert_eq!(opened, kind);
        }
        Err(OpenRefusal::KindNotAllowed(refused)) => {
          assert!(!carried, "{transport:?} refused a {kind}");
          assert_eq!(refused, kind);
        }
        Err(other) => panic!("{transport:?}, {kind}: {other:?}"),
      }
      fx.ops.cancel(op);
    }
  }
}

/// Catches a refused operation that keeps its id, its key or its share of the principal.
#[test]
fn a_refused_open_leaves_nothing_behind() {
  let mut fx = Fixture::new();
  let policy = CostPolicy::new().with_introspection(false);
  let closed = fx.schemas.insert(class(OPERATOR).with_cost(policy));
  let bound = fx.bound("ada", closed);

  type Expected = fn(&OpenRefusal<Val>) -> bool;
  let refusals: [(&'static str, Transport, Expected); 4] = [
    (WRITE, Transport::GetJson, OpenRefusal::is_kind_not_allowed),
    (
      "mutation ($v: Int!) { write(v: $v) }",
      Transport::PostJson,
      OpenRefusal::is_variables,
    ),
    (
      "query A { hello } query B { hello }",
      Transport::PostJson,
      OpenRefusal::is_request,
    ),
    (
      "{ __schema { queryType { name } } }",
      Transport::PostJson,
      OpenRefusal::is_cost,
    ),
  ];
  for (query, transport, expected) in refusals {
    let op = fx.ops.reserve(Some(b"1")).unwrap();
    let validated = validate(&bound, parsed(query)).unwrap();
    let prepared = prepare(op, validated, transport);
    let Err(refused) = fx.ops.open(prepared, &mut fx.handler) else {
      panic!("`{query}` opened over {transport:?}");
    };
    assert!(expected(&refused), "`{query}`: {refused:?}");
    assert_eq!(fx.ops.live(), 0, "`{query}` kept its id");
    assert_eq!(fx.ops.op_by_key(b"1"), None, "`{query}` kept its key");
    assert_eq!(
      Arc::strong_count(&bound.bound),
      1,
      "`{query}` kept its share"
    );
  }
  assert!(fx.handler.resolved.is_empty());
}

/// Catches an operation that opens after it was dropped, and one that opens in place of the
/// operation that took its slot.
#[test]
fn a_dropped_reservation_opens_nothing() {
  let mut fx = Fixture::new();
  let ada = fx.bound("ada", fx.operator);
  let bob = fx.bound("bob", fx.operator);
  let dropped = fx.prepared(&ada, HELLO);
  let id = dropped.op();
  fx.ops
    .drop_unopened(id, DropReason::Revoked, &mut fx.events);

  let live = fx.prepared(&bob, HELLO);
  assert_eq!(live.op().index(), id.index());
  let running = live.op();
  fx.ops.open(live, &mut fx.handler).unwrap();

  let Err(OpenRefusal::NotReserved) = fx.ops.open(dropped, &mut fx.handler) else {
    panic!("the reservation was dropped");
  };
  assert_eq!(Arc::strong_count(&ada.bound), 1);
  assert_eq!(fx.ops.live(), 1);
  assert_eq!(fx.ops.poll_resolve(&mut fx.handler, 8), 1);
  assert_eq!(fx.handler.resolved, [(running, "bob")]);
}

#[test]
fn drop_unopened_queues_op_dropped() {
  let mut fx = Fixture::new();
  let op = fx.ops.reserve(Some(b"1")).unwrap();
  fx.ops
    .drop_unopened(op, DropReason::Expired, &mut fx.events);
  assert_eq!(
    fx.events,
    [Event::OpDropped {
      reason: DropReason::Expired
    }]
  );
  assert_eq!(fx.ops.live(), 0);
  assert_eq!(fx.ops.op_by_key(b"1"), None);
  assert_eq!(
    fx.ops.poll_action(),
    None,
    "nothing opened, so nothing ends"
  );

  // Its id is stale now, and a second drop has nothing to report.
  fx.ops
    .drop_unopened(op, DropReason::Expired, &mut fx.events);
  assert_eq!(fx.events.len(), 1);
}

#[test]
fn set_max_ops_reads_the_class() {
  let mut fx = Fixture::new();
  let narrow = fx
    .schemas
    .insert(class(OPERATOR).with_subscriptions_per_socket(nonzero(2)));
  for (class, max) in [(fx.operator, 32), (narrow, 2)] {
    let bound = fx.bound("ada", class);
    fx.ops = Ops::new(SessionLimits::new(1));
    fx.ops.set_max_ops(&bound);
    for _ in 0..max {
      fx.ops.reserve(None).unwrap();
    }
    assert_eq!(fx.ops.reserve(None), Err(ReserveRefusal::Full));
  }
}

#[test]
fn into_ticket_keeps_the_ticket() {
  let mut fx = Fixture::new();
  let bound = fx.bound("ada", fx.operator);
  let ticket = bound.ticket();
  let begun = validate(&bound, parsed(WRITE)).unwrap().bound;
  assert_eq!(Arc::strong_count(&begun.bound), 2);

  assert_eq!(bound.into_ticket(), ticket);
  assert_eq!(Arc::strong_count(&begun.bound), 1);
  assert_eq!((begun.ticket(), begun.principal().name), (ticket, "ada"));
}

#[test]
fn an_operation_runs_its_life_through_ops() {
  let mut fx = Fixture::new();
  fx.handler.defers = true;
  let bound = fx.bound("ada", fx.operator);
  let ticks = fx.prepared(&bound, TICKS);
  let op = ticks.op();
  fx.ops.open(ticks, &mut fx.handler).unwrap();

  assert!(fx.ops.has_ready_work());
  assert_eq!(fx.ops.poll_resolve(&mut fx.handler, 8), 1);
  fx.ops.handle_source_opened(op, Ok(()));
  assert_eq!(fx.ops.poll_action(), Some(SessionAction::SourceDemand(op)));

  fx.ops.handle_source_event(op, Val::Int(1));
  assert_eq!(fx.ops.poll_resolve(&mut fx.handler, 8), 1);
  let token = fx.handler.deferred.pop().unwrap();
  fx.ops.handle_resolved(token, Val::Int(1));
  assert!(fx.ops.has_ready_output());
  let offered = fx.ops.poll_output(&mut |from, output| {
    assert_eq!(from, op);
    assert!(output.is_next());
    Flow::Continue
  });
  assert_eq!(offered, 1);

  fx.ops.handle_source_ended(op, SourceEnd::Complete);
  let offered = fx.ops.poll_output(&mut |_, output| {
    assert!(output.is_complete());
    Flow::Continue
  });
  assert_eq!(offered, 1);
  assert_eq!(fx.ops.poll_action(), Some(SessionAction::Ended(op)));
  assert_eq!(fx.ops.live(), 0);

  let hello = fx.prepared(&bound, HELLO);
  fx.ops.open(hello, &mut fx.handler).unwrap();
  assert_eq!(fx.ops.poll_resolve(&mut fx.handler, 8), 1);
  let token = fx.handler.deferred.pop().unwrap();
  assert!(!fx.ops.has_ready_output());
  fx.ops
    .handle_field_error(token, FieldError::new("unreachable"));
  assert!(fx.ops.has_ready_output());
}

#[test]
fn a_document_over_the_limit_is_refused_unparsed() {
  assert!(parse::<Val>(request("{ hello }"), 9).is_ok());

  // The second would not parse, and is refused for its length alone.
  for (query, max, message) in [
    (
      "{ hello }",
      8,
      "the document is 9 bytes long, over the limit of 8",
    ),
    (
      "{ hello(",
      4,
      "the document is 8 bytes long, over the limit of 4",
    ),
  ] {
    let Err(refused) = parse::<Val>(request(query), max) else {
      panic!("`{query}` is longer than {max} bytes");
    };
    assert_eq!(messages(&refused), [message]);
  }
}

#[test]
fn a_syntax_error_is_a_request_error_at_its_place() {
  let Err(refused) = parse::<Val>(request("{ hello("), u32::MAX) else {
    panic!("the argument list does not end");
  };
  let first = refused.errors().next().unwrap();
  assert_eq!(first.locations().len(), 1, "{first}");
}

#[test]
fn a_document_that_is_not_utf8_is_refused() {
  let mut fx = Fixture::new();
  let bound = fx.bound("ada", fx.operator);
  let decoded = Decoded {
    query: Bytes::from_static(b"{ hello } # \xff"),
    ..request(HELLO)
  };
  let refused = match parse::<Val>(decoded, u32::MAX) {
    Ok(parsed) => validate(&bound, parsed).is_err(),
    Err(_) => true,
  };
  assert!(refused);
}

#[test]
fn a_refusal_lists_what_the_limits_admit() {
  let mut fx = Fixture::new();
  let limits = Limits::new().with_max_request_errors(nonzero(2));
  let brief = fx.schemas.insert(class(OPERATOR).with_limits(limits));
  for (class, listed) in [(fx.operator, 3), (brief, 2)] {
    let bound = fx.bound("ada", class);
    let Err(refused) = validate(&bound, parsed("{ a b c }")) else {
      panic!("the schema has none of the three fields");
    };
    assert_eq!(refused.errors().len(), listed);
  }
}

#[test]
fn a_diagnostic_over_the_limits_says_what_fits() {
  let mut fx = Fixture::new();
  let short = Limits::new().with_max_request_error_message_bytes(nonzero(20));
  // The duplicate's diagnostic points at both definitions, which is one place over this ceiling.
  let one_place = Limits::new().with_max_request_error_locations(nonzero(1));
  for (limits, query, message) in [
    (short, "{ nope }", "5.3.1 Field Selectio"),
    (
      one_place,
      "query A { hello } query A { hello }",
      "5.2.2.1 Operation Name Uniqueness: `A`",
    ),
  ] {
    let tight = fx.schemas.insert(class(OPERATOR).with_limits(limits));
    let bound = fx.bound("ada", tight);
    let Err(refused) = validate(&bound, parsed(query)) else {
      panic!("`{query}` is not valid");
    };
    assert_eq!(messages(&refused), [message]);
    assert_eq!(refused.errors().next().unwrap().locations().len(), 1);
  }

  let tight = |bytes| Limits::new().with_max_request_error_message_bytes(nonzero(bytes));
  assert_eq!(clip(&tight(2), format_args!("a\u{e9}\u{e9}")), "a");
  assert_eq!(clip(&tight(3), format_args!("a\u{e9}\u{e9}")), "a\u{e9}");
  let refused = refusal::<Val>(&tight(1), format_args!("the document is not valid"));
  assert_eq!(messages(&refused), ["t"]);
}

#[test]
fn an_answer_prints_no_principal() {
  let fx = Fixture::new();
  let answer = Authorized {
    principal: principal("ada", fx.operator),
    expires: Some(expiry(NOW.unix)),
  };
  let printed = format!("{answer:?}");
  assert!(!printed.contains("ada"), "{printed}");
  assert!(printed.contains(&NOW.unix.to_string()), "{printed}");
}
