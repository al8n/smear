//! The application the loop's tests serve, and the script it follows.

use core::{
  fmt,
  num::NonZeroU32,
  task::{Context, Poll, Waker},
};
use std::{
  collections::VecDeque,
  sync::{Arc, Mutex, MutexGuard, OnceLock},
};

use bytes_1::Bytes;
use graphql_http_proto::{
  Action, App, Authorized, ClassConfig, EndReason, Event, ExchangeId, Handler, Principal,
  RequestContext, SchemaClass, SchemaSet, Splice, Ticket, WriteLeaf,
};
use graphql_proto::{
  ArgumentSourceRef, FieldRequest, Leaf, Limits, Owned, SourceField,
  coerce::{Build, Input, Literal, Refusal},
  json::{Error, Json},
  session::{FieldCx, OpId, Resolution, Resolve, ResolveToken, SourceEnd, Space},
};
use smear_compiler::schema::Schema;
use smear_parser::graphql::{Syntactic, ast::InputValue};

use crate::conn::host::{Done, Host, SpliceError};

const SDL: &str = "type Query { hello: String slow: String users(n: Int!): [User] } \
                   type Mutation { write(v: Int): Int } \
                   type Subscription { ticks: Int } \
                   type User { id: Int }";

/// Enough for a hundred thousand users.
const MANY: NonZeroU32 = NonZeroU32::new(10_000_000).unwrap();

pub(crate) enum TestApp {}

impl App for TestApp {
  type Value = TestValue;
  type Space = TestSpace;
  type Principal = Member;
  type Peer = ();
}

struct Classes {
  set: Arc<SchemaSet>,
  member: SchemaClass,
}

fn classes() -> &'static Classes {
  static CLASSES: OnceLock<Classes> = OnceLock::new();
  CLASSES.get_or_init(|| {
    let parsed = Syntactic::new().type_system_document(SDL, &mut ()).unwrap();
    let schema = Arc::new(Schema::build(parsed.document()).unwrap());
    let limits = Limits::new()
      .with_max_response_slots(MANY)
      .with_max_response_metadata(MANY)
      .with_max_selection_visits(MANY);
    let mut set = SchemaSet::new();
    let member = set.insert(ClassConfig::new(schema).with_limits(limits));
    Classes {
      set: Arc::new(set),
      member,
    }
  })
}

/// The classes every connection of the tests shares.
pub(crate) fn schemas() -> Arc<SchemaSet> {
  Arc::clone(&classes().set)
}

#[derive(Clone)]
pub(crate) struct Member;

impl Principal for Member {
  fn class(&self) -> SchemaClass {
    classes().member
  }

  fn share_key(&self) -> &[u8] {
    b"member"
  }
}

#[derive(Clone, PartialEq, Debug)]
pub(crate) enum TestValue {
  Null,
  Int(i32),
  Text(String),
  /// A list of so many users.
  Users(i32),
  User(i32),
}

pub(crate) struct TestSpace;

impl Build for TestSpace {
  type Value = TestValue;

  fn null(&mut self) -> TestValue {
    TestValue::Null
  }

  fn int(&mut self, v: i32) -> TestValue {
    TestValue::Int(v)
  }

  fn float(&mut self, _: f64) -> TestValue {
    TestValue::Null
  }

  fn string(&mut self, v: &str) -> TestValue {
    TestValue::Text(v.to_owned())
  }

  fn boolean(&mut self, _: bool) -> TestValue {
    TestValue::Null
  }

  fn enum_value(&mut self, _: &str) -> TestValue {
    TestValue::Null
  }

  fn list(&mut self, _: Vec<TestValue>) -> TestValue {
    TestValue::Null
  }

  fn object(&mut self, _: Vec<(&str, TestValue)>) -> TestValue {
    TestValue::Null
  }

  fn custom_scalar(&mut self, _: &str, _: &impl Input) -> Result<TestValue, Refusal> {
    Err(Refusal::new("unsupported"))
  }

  fn custom_scalar_literal(&mut self, _: &str, _: &impl Literal) -> Result<TestValue, Refusal> {
    Err(Refusal::new("unsupported"))
  }
}

impl Space for TestSpace {
  fn is_null(&self, value: &TestValue) -> bool {
    *value == TestValue::Null
  }

  fn as_bool(&self, _: &TestValue) -> Option<bool> {
    None
  }

  fn as_str<'a>(&'a self, value: &'a TestValue) -> Option<&'a str> {
    match value {
      TestValue::Text(text) => Some(text),
      _ => None,
    }
  }

  fn list_len(&self, value: &TestValue) -> Option<usize> {
    match value {
      TestValue::Users(n) => usize::try_from(*n).ok(),
      _ => None,
    }
  }

  fn list_item(&mut self, _: &TestValue, index: usize) -> TestValue {
    TestValue::User(i32::try_from(index).unwrap())
  }

  fn type_name<'a>(&'a self, _: &'a TestValue) -> Option<&'a str> {
    None
  }

  fn coerce_leaf(&mut self, value: TestValue, _: Leaf<'_>) -> Option<TestValue> {
    Some(value)
  }
}

impl WriteLeaf for TestSpace {
  fn write_leaf<W: fmt::Write>(&self, value: &TestValue, json: &mut Json<W>) -> Result<(), Error> {
    match value {
      TestValue::Null => json.null(),
      TestValue::Int(n) => json.int_leaf(i64::from(*n)),
      TestValue::Text(text) => json.string(text),
      value => panic!("{value:?} is no leaf"),
    }
  }
}

/// What the application was asked, and what it answers.
pub(crate) struct Desk {
  /// Every question is answered at once, by a member.
  pub(crate) admits: bool,
  /// The ticket of each question.
  pub(crate) tickets: Vec<Ticket>,
  /// How many fields were resolved or deferred.
  pub(crate) fields: usize,
  /// Each field that waits for its value, by its response key.
  waiting: Vec<(String, ResolveToken)>,
  /// The operation whose source waits to be opened, or was.
  source: Option<OpId>,
  /// The exchange that asked for a file.
  pub(crate) download: Option<ExchangeId>,
  /// What a splice gives instead of octets.
  pub(crate) splice: SpliceError,
  /// Why each operation ended.
  pub(crate) ended: Vec<EndReason>,
  pub(crate) events: Vec<Event>,
  /// How often the loop asked for an answer that was not there, which it does once in each pass.
  pub(crate) passes: usize,
  done: VecDeque<Done<TestApp>>,
  waker: Option<Waker>,
}

impl Desk {
  /// Has an answer ready, and wakes the loop.
  fn push(&mut self, done: Done<TestApp>) {
    self.done.push_back(done);
    if let Some(waker) = self.waker.take() {
      waker.wake();
    }
  }

  /// A member sent the request that was asked about last.
  pub(crate) fn admit(&mut self) {
    let ticket = *self.tickets.last().expect("a question was asked");
    self.push(Done::Authenticated {
      ticket,
      answer: Ok(Authorized {
        principal: Member,
        expires: None,
      }),
    });
  }

  /// Withdraws the principal that the question `nth` was answered with.
  pub(crate) fn revoke(&mut self, nth: usize) {
    let ticket = self.tickets[nth];
    self.push(Done::Revoked {
      ticket,
      reason: "withdrawn",
    });
  }

  /// The connection cannot go on.
  pub(crate) fn break_off(&mut self) {
    self.push(Done::Broken);
  }

  /// The source that was asked for last opens.
  pub(crate) fn open_source(&mut self) {
    let op = self.source.expect("a source was asked for");
    self.push(Done::SourceOpened { op, answer: Ok(()) });
  }

  /// It gives an event with this number.
  pub(crate) fn give(&mut self, number: i32) {
    let op = self.source.expect("a source was asked for");
    let value = TestValue::Int(number);
    self.push(Done::SourceEvent { op, value });
  }

  /// It has no more to give.
  pub(crate) fn end_source(&mut self) {
    let op = self.source.expect("a source was asked for");
    let end = SourceEnd::Complete;
    self.push(Done::SourceEnded { op, end });
  }

  /// Whether the field `key` waits for its value.
  pub(crate) fn is_waiting(&self, key: &str) -> bool {
    self.waiting.iter().any(|(waiting, _)| waiting == key)
  }

  /// The field `key` has its value.
  pub(crate) fn answer(&mut self, key: &str, value: TestValue) {
    let mut waiting = self.waiting.iter();
    let index = waiting.position(|(waiting, _)| waiting == key);
    let (_, token) = self.waiting.remove(index.expect("the field was asked for"));
    self.push(Done::Resolved {
      token,
      answer: Ok(value),
    });
  }
}

/// The host of a connection, whose desk the test sits at too.
pub(crate) struct Script {
  desk: Arc<Mutex<Desk>>,
}

impl Script {
  pub(crate) fn new() -> (Self, Arc<Mutex<Desk>>) {
    let desk = Arc::new(Mutex::new(Desk {
      admits: true,
      tickets: Vec::new(),
      fields: 0,
      waiting: Vec::new(),
      source: None,
      download: None,
      splice: SpliceError::Unsupported,
      ended: Vec::new(),
      events: Vec::new(),
      passes: 0,
      done: VecDeque::new(),
      waker: None,
    }));
    let script = Self {
      desk: Arc::clone(&desk),
    };
    (script, desk)
  }

  fn desk(&self) -> MutexGuard<'_, Desk> {
    self.desk.lock().unwrap()
  }
}

type Cx<'c> = FieldCx<'c, Bytes, TestSpace, RequestContext<TestApp>>;

impl Resolve<'static, Bytes, TestSpace, RequestContext<TestApp>, Owned<Bytes>> for Script {
  fn field(
    &mut self,
    cx: &mut Cx<'_>,
    field: &FieldRequest<'_, 'static, Bytes, TestValue, Owned<Bytes>>,
  ) -> Resolution<TestValue> {
    let mut desk = self.desk();
    desk.fields += 1;
    match field.name() {
      "hello" => Resolution::Value(TestValue::Text("world".to_owned())),
      "users" => {
        let argument = field.arguments().get(0).unwrap();
        let ArgumentSourceRef::Literal(literal) = argument.source() else {
          panic!("`n` is written out");
        };
        let InputValue::Int(n) = &*literal else {
          panic!("`n` is an integer");
        };
        let n = core::str::from_utf8(n.source()).unwrap();
        Resolution::Value(TestValue::Users(n.parse().unwrap()))
      }
      "id" => {
        let TestValue::User(id) = field.parent_value() else {
          panic!("a user has an id");
        };
        Resolution::Value(TestValue::Int(*id))
      }
      "ticks" => Resolution::Value(field.parent_value().clone()),
      _ => {
        desk.waiting.push((field.path().to_string(), cx.token()));
        Resolution::Pending
      }
    }
  }

  fn source(
    &mut self,
    cx: &mut Cx<'_>,
    _: &SourceField<'_, 'static, Bytes, TestValue, Owned<Bytes>>,
  ) -> Resolution<()> {
    self.desk().source = Some(cx.op());
    Resolution::Pending
  }
}

impl Handler<TestApp> for Script {
  fn begin(&mut self, _: &RequestContext<TestApp>) -> (TestSpace, TestValue) {
    (TestSpace, TestValue::Null)
  }
}

impl Host<TestApp> for Script {
  fn act(&mut self, action: Action<TestApp>) {
    let mut desk = self.desk();
    match action {
      Action::Authenticate { ticket, .. } => {
        desk.tickets.push(ticket);
        if desk.admits {
          desk.admit();
        }
      }
      Action::OpEnded { reason, .. } => desk.ended.push(reason),
      Action::OpenDownload { exchange, .. } => desk.download = Some(exchange),
      _ => {}
    }
  }

  fn event(&mut self, event: Event) {
    self.desk().events.push(event);
  }

  fn poll_done(&mut self, cx: &mut Context<'_>) -> Poll<Done<TestApp>> {
    let mut desk = self.desk();
    if let Some(done) = desk.done.pop_front() {
      return Poll::Ready(done);
    }
    desk.passes += 1;
    desk.waker = Some(cx.waker().clone());
    Poll::Pending
  }

  fn poll_splice(&mut self, _: &mut Context<'_>, _: Splice) -> Poll<Result<&[u8], SpliceError>> {
    Poll::Ready(Err(self.desk().splice))
  }
}
