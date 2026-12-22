//! The application the rows talk to: two classes of principals, and four fields.

use core::fmt;
use std::{
  collections::VecDeque,
  sync::{Arc, OnceLock},
};

use bytes_1::Bytes;
use graphql_http_proto::{
  App, ClassConfig, Handler, Principal, RequestContext, SchemaClass, SchemaSet, WriteLeaf,
};
use graphql_proto::{
  ArgumentSourceRef, FieldRequest, Leaf, Owned, SourceField,
  coerce::{Build, Input, Literal, Refusal},
  cost::CostPolicy,
  json::{Error, Json},
  session::{FieldCx, FieldError, OpId, Resolution, Resolve, ResolveToken, Space},
};
use smear_compiler::schema::Schema;
use smear_parser::graphql::{Syntactic, ast::InputValue};

const OPERATOR: &str = "type Query { hello: String slow: String big(n: Int!): String tag: String } \
                        type Mutation { write(v: Int): Int } \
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
      TestValue::Null | TestValue::Int(_) => None,
    }
  }

  fn list_len(&self, _: &TestValue) -> Option<usize> {
    None
  }

  fn list_item(&mut self, _: &TestValue, _: usize) -> TestValue {
    TestValue::Null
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
    }
  }
}

/// A field that waits for its value.
pub struct Waiting {
  /// Its response key.
  pub key: String,
  pub token: ResolveToken,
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

/// `hello`, `big` and `tag` answer at once, and so does `ticks` with its event. `slow` and `write`
/// wait.
#[derive(Default)]
pub struct TestHandler {
  /// How often an operation began.
  pub begun: usize,
  pub waiting: Vec<Waiting>,
  pub sources: Vec<Source>,
}

type Cx<'c> = FieldCx<'c, Bytes, TestSpace, RequestContext<TestApp>>;

impl Resolve<'static, Bytes, TestSpace, RequestContext<TestApp>, Owned<Bytes>> for TestHandler {
  fn field(
    &mut self,
    cx: &mut Cx<'_>,
    field: &FieldRequest<'_, 'static, Bytes, TestValue, Owned<Bytes>>,
  ) -> Resolution<TestValue> {
    match field.name() {
      "hello" => Resolution::Value(TestValue::Text("world".to_owned())),
      "big" => {
        let n = match field.arguments().get(0).unwrap().source() {
          ArgumentSourceRef::Literal(literal) => match &*literal {
            InputValue::Int(n) => core::str::from_utf8(n.source()).unwrap().parse().unwrap(),
            _ => panic!("`n` is an integer"),
          },
          ArgumentSourceRef::Variable(variable) => match variable.value() {
            TestValue::Int(n) => usize::try_from(*n).unwrap(),
            value => panic!("`n` is {value:?}"),
          },
          _ => panic!("`n` has no default"),
        };
        Resolution::Value(TestValue::Text("x".repeat(n)))
      }
      "tag" => {
        let tag = cx.context().head().header("X-Tag").unwrap();
        Resolution::Value(TestValue::Text(String::from_utf8(tag.to_vec()).unwrap()))
      }
      "ticks" => Resolution::Value(field.parent_value().clone()),
      _ => {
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
  fn begin(&mut self, _: &RequestContext<TestApp>) -> (TestSpace, TestValue) {
    self.begun += 1;
    (TestSpace, TestValue::Null)
  }
}
