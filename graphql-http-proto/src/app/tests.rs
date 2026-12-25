use core::{fmt, marker::PhantomData};
use std::rc::Rc;

use graphql_proto::{
  Leaf,
  coerce::{Build, Input, Literal, Refusal},
  json::{Error as JsonError, Json},
  session::Space,
};

use super::{App, Challenge, Denial, InvalidChallenge, Principal, WriteLeaf};
use crate::SchemaClass;

#[test]
fn a_challenge_is_a_field_value() {
  let valid = Challenge::new(b"Bearer error=\"invalid_token\"").unwrap();
  assert_eq!(valid.as_bytes(), b"Bearer error=\"invalid_token\"");

  let obs_text = Challenge::new(b"Bearer realm=\"caf\xc3\xa9\"").unwrap();
  assert_eq!(obs_text.as_bytes(), b"Bearer realm=\"caf\xc3\xa9\"");

  let with_cr = Challenge::new(b"Bearer\rfoo").unwrap_err();
  assert_eq!(with_cr.offset(), Some(6));
  assert!(with_cr.to_string().contains('6'));

  let with_crlf = Challenge::new(b"Bearer\r\nX-Injected: 1").unwrap_err();
  assert_eq!(with_crlf.offset(), Some(6));

  let with_lf = Challenge::new(b"Bearer\nfoo").unwrap_err();
  assert_eq!(with_lf.offset(), Some(6));

  let with_nul = Challenge::new(b"Bearer\0foo").unwrap_err();
  assert_eq!(with_nul.offset(), Some(6));

  let with_del = Challenge::new(b"Bearer\x7f").unwrap_err();
  assert_eq!(with_del.offset(), Some(6));

  let with_vt = Challenge::new(b" \x0b ").unwrap_err();
  assert_eq!(with_vt.offset(), Some(1));

  let empty = Challenge::new(b"").unwrap_err();
  assert_eq!(empty.offset(), None);
  assert!(!empty.to_string().is_empty());

  let ws_only = Challenge::new(b" \t ").unwrap_err();
  assert_eq!(ws_only.offset(), None);

  let err: &dyn core::error::Error = &with_cr;
  assert!(!err.to_string().is_empty());
  let _: InvalidChallenge = with_cr;
}

#[test]
fn denial_variants_carry_their_payloads() {
  let challenge = Challenge::new(b"Bearer realm=\"api\"").unwrap();
  let unauth = Denial::Unauthenticated(challenge.clone());
  assert_eq!(unauth, Denial::Unauthenticated(challenge));

  let forbidden = Denial::Forbidden;
  assert_eq!(forbidden, Denial::Forbidden);

  let quota_none = Denial::Quota { retry_after: None };
  let quota_some = Denial::Quota {
    retry_after: Some(30),
  };
  assert_eq!(Denial::quota(None), quota_none);
  assert_eq!(Denial::quota(Some(30)), quota_some);
  assert_ne!(quota_none, quota_some);
  assert!(format!("{quota_some:?}").contains("30"));
}

#[derive(Clone, Debug)]
pub(crate) enum MockValue {
  Null,
  Int(i32),
  Float(f64),
  Str(Rc<str>),
  Bool(bool),
}

pub(crate) struct MockSpace(PhantomData<Rc<()>>);

impl Build for MockSpace {
  type Value = MockValue;

  fn null(&mut self) -> Self::Value {
    MockValue::Null
  }
  fn int(&mut self, v: i32) -> Self::Value {
    MockValue::Int(v)
  }
  fn float(&mut self, v: f64) -> Self::Value {
    MockValue::Float(v)
  }
  fn string(&mut self, v: &str) -> Self::Value {
    MockValue::Str(v.into())
  }
  fn boolean(&mut self, v: bool) -> Self::Value {
    MockValue::Bool(v)
  }
  fn enum_value(&mut self, name: &str) -> Self::Value {
    MockValue::Str(name.into())
  }
  fn list(&mut self, _: Vec<Self::Value>) -> Self::Value {
    MockValue::Null
  }
  fn object(&mut self, _: Vec<(&str, Self::Value)>) -> Self::Value {
    MockValue::Null
  }
  fn custom_scalar(&mut self, _: &str, _: &impl Input) -> Result<Self::Value, Refusal> {
    Err(Refusal::new("unsupported"))
  }
  fn custom_scalar_literal(&mut self, _: &str, _: &impl Literal) -> Result<Self::Value, Refusal> {
    Err(Refusal::new("unsupported"))
  }
}

impl Space for MockSpace {
  fn is_null(&self, value: &Self::Value) -> bool {
    matches!(value, MockValue::Null)
  }
  fn as_bool(&self, value: &Self::Value) -> Option<bool> {
    match *value {
      MockValue::Bool(b) => Some(b),
      _ => None,
    }
  }
  fn as_str<'a>(&'a self, value: &'a Self::Value) -> Option<&'a str> {
    match value {
      MockValue::Str(s) => Some(s),
      _ => None,
    }
  }
  fn list_len(&self, _: &Self::Value) -> Option<usize> {
    None
  }
  fn list_item(&mut self, _: &Self::Value, _: usize) -> Self::Value {
    MockValue::Null
  }
  fn type_name<'a>(&'a self, _: &'a Self::Value) -> Option<&'a str> {
    None
  }
  fn coerce_leaf(&mut self, value: Self::Value, _: Leaf<'_>) -> Option<Self::Value> {
    Some(value)
  }
}

impl WriteLeaf for MockSpace {
  fn write_leaf<W: fmt::Write>(
    &self,
    value: &Self::Value,
    json: &mut Json<W>,
  ) -> Result<(), JsonError> {
    match value {
      MockValue::Null => json.null(),
      MockValue::Int(n) => json.int_leaf(i64::from(*n)),
      MockValue::Float(f) => json.double(*f),
      MockValue::Str(s) => json.string(s),
      MockValue::Bool(b) => json.bool(*b),
    }
  }
}

#[derive(Clone)]
pub(crate) struct MockPrincipal {
  class: SchemaClass,
  key: Rc<[u8]>,
}

impl Principal for MockPrincipal {
  fn class(&self) -> SchemaClass {
    self.class
  }

  fn share_key(&self) -> &[u8] {
    &self.key
  }
}

/// An application of one thread: none of its types can leave it.
pub(crate) struct MockApp;

impl App for MockApp {
  type Value = MockValue;
  type Space = MockSpace;
  type Principal = MockPrincipal;
  type Peer = Rc<str>;
}

fn assert_app_bounds<A: App>() {}
fn assert_send_sync<T: Send + Sync>() {}

#[test]
fn app_and_write_leaf_contracts_work() {
  assert_app_bounds::<MockApp>();
  assert_send_sync::<Challenge>();
  assert_send_sync::<InvalidChallenge>();
  assert_send_sync::<Denial>();

  let space = MockSpace(PhantomData);
  let mut out = String::new();
  let mut json = Json::new(&mut out);
  space
    .write_leaf(&MockValue::Str("hi".into()), &mut json)
    .unwrap();
  assert_eq!(json.into_inner(), "\"hi\"");

  let mut out = String::new();
  let mut json = Json::new(&mut out);
  let err = space
    .write_leaf(&MockValue::Float(f64::NAN), &mut json)
    .unwrap_err();
  assert_eq!(err, JsonError::NonFiniteFloat);
}
