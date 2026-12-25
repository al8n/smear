//! The application the rows talk to: its classes of principals, and their fields.

use core::fmt;
use std::{
  collections::VecDeque,
  sync::{Arc, OnceLock},
};

use bytes_1::Bytes;
use graphql_http_proto::{
  App, ClassConfig, Handler, Principal, RequestContext, ResponseHeaderError, ResponseHeaders,
  SchemaClass, SchemaSet, Ticket, UploadId, WriteLeaf,
};
use graphql_proto::{
  ArgumentSourceRef, FieldRequest, Leaf, Owned, SourceField,
  coerce::{Build, Input, InputKind, Literal, Refusal},
  cost::CostPolicy,
  json::{Error, Json},
  session::{FieldCx, FieldError, OpId, Resolution, Resolve, ResolveToken, Space},
};
use smear_compiler::schema::Schema;
use smear_parser::graphql::{Syntactic, ast::InputValue};

const OPERATOR: &str = "scalar Upload \
                        type Query { hello: String slow: String big(n: Int!): String tag: String \
                          peek(file: Upload!): String } \
                        type Mutation { write(v: Int): Int upload(file: Upload!): String \
                          uploads(files: [Upload!]!): [String] \
                          two(a: Upload!, b: Upload!): [String] } \
                        type Subscription { ticks(n: Int): Int }";
const AGENT: &str = "type Query { hello: String slow: String big(n: Int!): String tag: String } \
                     type Subscription { ticks(n: Int): Int }";

pub enum TestApp {}

impl App for TestApp {
  type Value = TestValue;
  type Space = TestSpace;
  type Principal = TestPrincipal;
  type Peer = ();
}

/// The classes of the server.
#[derive(Clone, Copy, Debug)]
pub enum Class {
  /// Has every field.
  Operator,
  /// Has no `Mutation`.
  Agent,
  /// Has every field, and may not ask about the schema.
  Incurious,
  /// Is of another server.
  Foreign,
}

pub struct Classes {
  pub set: Arc<SchemaSet>,
  operator: SchemaClass,
  agent: SchemaClass,
  incurious: SchemaClass,
  foreign: SchemaClass,
}

impl Classes {
  /// The one set every connection of this process shares.
  pub fn get() -> &'static Self {
    static CLASSES: OnceLock<Classes> = OnceLock::new();
    CLASSES.get_or_init(|| {
      let mut set = SchemaSet::new();
      let operator = set.insert(ClassConfig::new(schema(OPERATOR)));
      let agent = set.insert(ClassConfig::new(schema(AGENT)));
      let policy = CostPolicy::new().with_introspection(false);
      let incurious = set.insert(ClassConfig::new(schema(OPERATOR)).with_cost(policy));
      let foreign = SchemaSet::new().insert(ClassConfig::new(schema(OPERATOR)));
      Self {
        set: Arc::new(set),
        operator,
        agent,
        incurious,
        foreign,
      }
    })
  }

  pub fn principal(&self, class: Class) -> TestPrincipal {
    TestPrincipal {
      class: match class {
        Class::Operator => self.operator,
        Class::Agent => self.agent,
        Class::Incurious => self.incurious,
        Class::Foreign => self.foreign,
      },
      ticket: None,
      expires: None,
    }
  }
}

fn schema(sdl: &str) -> Arc<Schema> {
  let parsed = Syntactic::new().type_system_document(sdl, &mut ()).unwrap();
  Arc::new(Schema::build(parsed.document()).unwrap())
}

#[derive(Clone)]
pub struct TestPrincipal {
  class: SchemaClass,
  /// The ticket it was answered for, where the harness gave the answer.
  pub ticket: Option<Ticket>,
  /// When its credential ends, by the harness's clocks.
  pub expires: Option<Expires>,
}

/// The end of a credential, as each of the harness's clocks tells it.
#[derive(Clone, Copy)]
pub struct Expires {
  unix: i64,
  /// In milliseconds of the monotonic clock. `None` where the clock cannot reach it.
  mono: Option<u64>,
}

impl Expires {
  /// The end of an answer that arrives at `mono` and `now` and names the second `unix`.
  pub fn answered(unix: i64, mono: u64, now: i64) -> Self {
    let left = u64::try_from(unix.saturating_sub(now)).unwrap_or(0);
    let mono = left
      .checked_mul(1_000)
      .and_then(|left| mono.checked_add(left));
    Self { unix, mono }
  }

  fn is_over(self, mono: u64, unix: i64) -> bool {
    self.unix <= unix || self.mono.is_some_and(|end| end <= mono)
  }
}

impl Principal for TestPrincipal {
  fn class(&self) -> SchemaClass {
    self.class
  }

  fn share_key(&self) -> &[u8] {
    b"share"
  }
}

#[derive(Clone, Debug, PartialEq)]
pub enum TestValue {
  Null,
  Int(i32),
  Text(String),
  /// The upload with this number.
  Opaque(u32),
  List(Vec<TestValue>),
}

pub struct TestSpace;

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

  fn enum_value(&mut self, name: &str) -> TestValue {
    TestValue::Text(name.to_owned())
  }

  fn list(&mut self, items: Vec<TestValue>) -> TestValue {
    TestValue::List(items)
  }

  fn object(&mut self, _: Vec<(&str, TestValue)>) -> TestValue {
    TestValue::Null
  }

  fn custom_scalar(&mut self, name: &str, value: &impl Input) -> Result<TestValue, Refusal> {
    match (name, value.kind()) {
      ("Upload", InputKind::Opaque(upload)) => Ok(TestValue::Opaque(upload)),
      _ => Err(Refusal::new("unsupported")),
    }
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
      TestValue::Null | TestValue::Int(_) | TestValue::Opaque(_) | TestValue::List(_) => None,
    }
  }

  fn list_len(&self, value: &TestValue) -> Option<usize> {
    match value {
      TestValue::List(items) => Some(items.len()),
      _ => None,
    }
  }

  fn list_item(&mut self, value: &TestValue, index: usize) -> TestValue {
    match value {
      TestValue::List(items) => items[index].clone(),
      value => panic!("{value:?} has no items"),
    }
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
      TestValue::Opaque(_) | TestValue::List(_) => panic!("{value:?} is no leaf"),
    }
  }
}

/// A field that waits for its value.
pub struct Waiting {
  /// Its response key.
  pub key: String,
  pub token: ResolveToken,
}

/// A field that reads uploads, and waits for its value too.
pub struct Attached {
  /// Its response key.
  pub key: String,
  pub op: OpId,
  /// It answers with one item for each upload.
  pub is_list: bool,
  /// Each upload, and the number it has in the variables.
  pub uploads: Vec<(u32, UploadId)>,
}

/// What the source of a subscription does.
pub struct Source {
  /// The field it is the source of.
  pub field: String,
  /// The operation that opened it.
  pub op: Option<OpId>,
  /// Why it does not open, if it does not.
  pub refusal: Option<&'static str>,
  /// What it gives, one for each time it is asked.
  pub steps: VecDeque<SourceStep>,
}

/// One thing a source gives.
pub enum SourceStep {
  /// An event.
  Value(TestValue),
  /// Its end.
  End,
  /// An error, which ends it.
  Fail(&'static str),
}

/// A header that the application adds to the response of an operation.
pub struct Addition {
  /// `begin`, or the name of the field whose resolver adds it.
  pub at: &'static str,
  pub name: String,
  pub value: Vec<u8>,
  /// What the application was told, once for each time that it added it.
  pub told: Vec<Result<(), ResponseHeaderError>>,
}

/// `hello`, `big` and `tag` answer at once, and so does `ticks` with its event. `slow` and `write`
/// wait, and so does each field that takes uploads.
#[derive(Default)]
pub struct TestHandler {
  /// How often an operation began.
  pub begun: usize,
  /// The most octets that `big` answers with, whatever its client asks for. The rows about the
  /// longest result need it to have no bound.
  pub big_max: Option<usize>,
  pub waiting: Vec<Waiting>,
  pub attached: Vec<Attached>,
  pub sources: Vec<Source>,
  /// The clocks of the harness, which it sets before each poll.
  pub mono: u64,
  pub unix: i64,
  /// The tickets whose principals were withdrawn.
  pub revoked: Vec<Ticket>,
  /// The headers that it adds, by itself.
  pub adds: Vec<Addition>,
  /// What each operation that began had for the headers of its response, for a row that adds them
  /// as a resolver does that answers later.
  pub headers: Option<Vec<Result<ResponseHeaders, ResponseHeaderError>>>,
  /// Each operation that asked for a field or a source, once.
  #[allow(dead_code, reason = "the fuzz targets alone read it")]
  pub ran: Vec<OpId>,
  /// How many sources a subscription asked for.
  #[allow(dead_code, reason = "the fuzz targets alone read it")]
  pub sourced: usize,
}

impl TestHandler {
  fn ran(&mut self, op: OpId) {
    if !self.ran.contains(&op) {
      self.ran.push(op);
    }
  }

  /// Adds the headers that a row has it add at `at`.
  fn add_headers(&mut self, at: &str, cx: &RequestContext<TestApp>) {
    for addition in self.adds.iter_mut().filter(|addition| addition.at == at) {
      let headers = cx.response_headers();
      let told = headers.and_then(|headers| headers.append(&addition.name, &addition.value));
      addition.told.push(told);
    }
  }
}

type Cx<'c> = FieldCx<'c, Bytes, TestSpace, RequestContext<TestApp>>;

impl Resolve<'static, Bytes, TestSpace, RequestContext<TestApp>, Owned<Bytes>> for TestHandler {
  fn field(
    &mut self,
    cx: &mut Cx<'_>,
    field: &FieldRequest<'_, 'static, Bytes, TestValue, Owned<Bytes>>,
  ) -> Resolution<TestValue> {
    self.ran(cx.op());
    self.add_headers(field.name(), cx.context());
    match field.name() {
      "hello" => Resolution::Value(TestValue::Text("world".to_owned())),
      "big" => {
        let n = match field.arguments().get(0).unwrap().source() {
          ArgumentSourceRef::Literal(literal) => match &*literal {
            InputValue::Int(n) => core::str::from_utf8(n.source())
              .ok()
              .and_then(|n| n.parse().ok())
              .unwrap_or(0),
            _ => panic!("`n` is an integer"),
          },
          ArgumentSourceRef::Variable(variable) => match variable.value() {
            TestValue::Int(n) => usize::try_from(*n).unwrap_or(0),
            value => panic!("`n` is {value:?}"),
          },
          _ => panic!("`n` has no default"),
        };
        let n = self.big_max.map_or(n, |most| n.min(most));
        Resolution::Value(TestValue::Text("x".repeat(n)))
      }
      "tag" => {
        let tag = cx.context().head().header("X-Tag").unwrap_or_default();
        Resolution::Value(TestValue::Text(String::from_utf8_lossy(tag).into_owned()))
      }
      "ticks" => Resolution::Value(field.parent_value().clone()),
      name => {
        if matches!(name, "upload" | "peek" | "uploads" | "two") {
          let mut numbers = Vec::new();
          let mut index = 0;
          while let Some(argument) = field.arguments().get(index) {
            // A list that is written out around variables is valid, and these fields take
            // none.
            let ArgumentSourceRef::Variable(variable) = argument.source() else {
              return Resolution::Error(FieldError::new("an upload is a variable"));
            };
            match variable.value() {
              TestValue::Opaque(upload) => numbers.push(*upload),
              TestValue::List(items) => numbers.extend(items.iter().map(|item| match item {
                TestValue::Opaque(upload) => *upload,
                item => panic!("{item:?} is no upload"),
              })),
              value => panic!("{value:?} is no upload"),
            }
            index += 1;
          }
          let upload = |number| (number, cx.context().upload(number).unwrap());
          self.attached.push(Attached {
            key: field.path().to_string(),
            op: cx.op(),
            is_list: matches!(name, "uploads" | "two"),
            uploads: numbers.into_iter().map(upload).collect(),
          });
        }
        self.waiting.push(Waiting {
          key: field.path().to_string(),
          token: cx.token(),
        });
        Resolution::Pending
      }
    }
  }

  fn source(
    &mut self,
    cx: &mut Cx<'_>,
    field: &SourceField<'_, 'static, Bytes, TestValue, Owned<Bytes>>,
  ) -> Resolution<()> {
    self.ran(cx.op());
    self.sourced += 1;
    let mut sources = self.sources.iter_mut();
    let source = sources.find(|source| source.op.is_none() && source.field == field.name());
    // One that no row scripted opens, and gives nothing.
    let Some(source) = source else {
      return Resolution::Value(());
    };
    source.op = Some(cx.op());
    match source.refusal {
      None => Resolution::Value(()),
      Some(message) => Resolution::Error(FieldError::new(message)),
    }
  }
}

impl Handler<TestApp> for TestHandler {
  fn begin(&mut self, cx: &RequestContext<TestApp>) -> (TestSpace, TestValue) {
    let principal = cx.principal();
    if let Some(ticket) = principal.ticket {
      assert!(
        !self.revoked.contains(&ticket),
        "an operation began for a principal that was withdrawn"
      );
    }
    if let Some(expires) = principal.expires {
      assert!(
        !expires.is_over(self.mono, self.unix),
        "an operation began for a principal whose credential had ended"
      );
    }
    self.begun += 1;
    if let Some(headers) = &mut self.headers {
      headers.push(cx.response_headers());
    }
    self.add_headers("begin", cx);
    (TestSpace, TestValue::Null)
  }
}
