//! The application of the tests: its schema, its values and its principals.

use core::{fmt, num::NonZeroU32};
use std::{
  net::SocketAddr,
  sync::{Arc, OnceLock},
};

use bytes_1::Bytes;
use graphql_http_proto::{App, ClassConfig, Principal, SchemaClass, SchemaSet, WriteLeaf};
use graphql_proto::{
  ArgumentSourceRef, FieldRequest, Leaf, Limits, Owned,
  coerce::{Build, Input, InputKind, Literal, Refusal},
  json::{Error, Json},
  session::Space,
};
use smear_compiler::schema::Schema;
use smear_parser::graphql::{Syntactic, ast::InputValue};

use super::reactor::Uploads;

const SDL: &str = "scalar Upload \
                   type Query { hello: String slow: String users(n: Int!): [User] whoami: String \
                     pair: Pair panics: String explodes: String drop_panics: String \
                     poll_and_drop_panics: String pending_drop_panics: String \
                     take(file: Upload!): String \
                     upload(file: Upload!): String all(files: [Upload!]!): String } \
                   type Pair { slow: String must: String! pending_drop_panics: String } \
                   type Mutation { write(v: Int): Int upload(file: Upload!): String \
                     explodes: String login: String } \
                   type Subscription { ticks: Int shut: Int late: Int breaks: Int pends: Int \
                     bursts: Int drop_panics: Int poll_and_drop_panics: Int \
                     output_and_drop_panics: Int stream_drop_panics: Int \
                     pending_drop_panics: Int } \
                   type User { id: Int }";

/// Enough for a hundred thousand users.
const MANY: NonZeroU32 = NonZeroU32::new(10_000_000).unwrap();

/// A field of the application's.
pub(crate) type Field<'r> = FieldRequest<'r, 'static, Bytes, TestValue, Owned<Bytes>>;

/// The number of the upload that `field` takes.
pub(crate) fn upload(field: &Field<'_>) -> u32 {
  let argument = field.arguments().get(0).unwrap();
  let ArgumentSourceRef::Variable(variable) = argument.source() else {
    panic!("a file is a variable");
  };
  let TestValue::Upload(upload) = variable.value() else {
    panic!("it is no file");
  };
  *upload
}

/// What `users` and `id` are.
pub(crate) fn user(field: &Field<'_>) -> TestValue {
  if let TestValue::User(id) = field.parent_value() {
    return TestValue::Int(*id);
  }
  let argument = field.arguments().get(0).unwrap();
  let ArgumentSourceRef::Literal(literal) = argument.source() else {
    panic!("`n` is written out");
  };
  let InputValue::Int(n) = &*literal else {
    panic!("`n` is an integer");
  };
  let n = core::str::from_utf8(n.source()).unwrap();
  TestValue::Users(n.parse().unwrap())
}

pub(crate) enum TestApp {}

impl App for TestApp {
  type Value = TestValue;
  type Space = TestSpace;
  type Principal = Member;
  type Peer = SocketAddr;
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
pub(crate) struct Member {
  pub(crate) name: String,
}

impl Member {
  pub(crate) fn named(name: &str) -> Self {
    Self {
      name: name.to_owned(),
    }
  }
}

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
  /// An object, by its number.
  User(i32),
  /// An upload, by its number in the variables.
  Upload(u32),
  List(Vec<TestValue>),
}

#[derive(Default)]
pub(crate) struct TestSpace {
  pub(crate) uploads: Uploads,
}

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

  fn list(&mut self, items: Vec<TestValue>) -> TestValue {
    TestValue::List(items)
  }

  fn object(&mut self, _: Vec<(&str, TestValue)>) -> TestValue {
    TestValue::Null
  }

  fn custom_scalar(&mut self, _: &str, value: &impl Input) -> Result<TestValue, Refusal> {
    match value.kind() {
      InputKind::Opaque(upload) => Ok(TestValue::Upload(upload)),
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
