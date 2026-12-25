use core::fmt;
use graphql_proto::{
  ArgumentSourceRef, FieldRequest, Leaf, Owned, SourceField,
  coerce::{Build, Input, InputKind, Literal, Refusal},
  cost::CostPolicy,
  json::{Error, Json},
  session::{FieldCx, FieldError, OpId, Resolution, Resolve, ResolveToken, Space},
};
pub enum TestApp {}

impl App for TestApp {
  type Value = TestValue;
  type Space = TestSpace;
  type Principal = TestPrincipal;
  type Peer = ();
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

  fn class(&self) -> SchemaClass {
    self.class
  }

  fn share_key(&self) -> &[u8] {
    b"share"
  }
}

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

  fn write_leaf<W: fmt::Write>(&self, value: &TestValue, json: &mut Json<W>) -> Result<(), Error> {
    match value {
      TestValue::Null => json.null(),
      TestValue::Int(n) => json.int_leaf(i64::from(*n)),
      TestValue::Text(text) => json.string(text),
      TestValue::Opaque(_) | TestValue::List(_) => panic!("{value:?} is no leaf"),
    }
  }
}

impl TestHandler {
  fn ran(&mut self, op: OpId) {
    if !self.ran.contains(&op) {
      self.ran.push(op);
    }
  }

