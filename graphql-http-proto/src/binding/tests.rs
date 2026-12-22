use core::fmt::Debug;
use std::sync::Arc;

use ::fulmar::proto::h1::{Connection, General, Item, Server};
use graphql_proto::json::{DEFAULT_MAX_DEPTH, read};

use super::{SchemaClass, Ticket};
use crate::{Action, App, AuthInput, InitPayload, Principal, RequestHead, WriteLeaf};

fn assert_copy_send_sync<T: Copy + Clone + Send + Sync>() {}
fn assert_ticket_traits<T: Copy + Clone + PartialEq + Eq + Debug + Send + Sync>() {}

struct TestApp;

#[derive(Clone)]
struct TestPrincipal(SchemaClass);

impl Principal for TestPrincipal {
  fn class(&self) -> SchemaClass {
    self.0
  }

  fn share_key(&self) -> &[u8] {
    b"tenant-a"
  }
}

struct TestSpace;

impl graphql_proto::coerce::Build for TestSpace {
  type Value = ();

  fn null(&mut self) -> Self::Value {}
  fn int(&mut self, _: i32) -> Self::Value {}
  fn float(&mut self, _: f64) -> Self::Value {}
  fn string(&mut self, _: &str) -> Self::Value {}
  fn boolean(&mut self, _: bool) -> Self::Value {}
  fn enum_value(&mut self, _: &str) -> Self::Value {}
  fn list(&mut self, _: Vec<Self::Value>) -> Self::Value {}
  fn object(&mut self, _: Vec<(&str, Self::Value)>) -> Self::Value {}
  fn custom_scalar(
    &mut self,
    _: &str,
    _: &impl graphql_proto::coerce::Input,
  ) -> Result<Self::Value, graphql_proto::coerce::Refusal> {
    Ok(())
  }
  fn custom_scalar_literal(
    &mut self,
    _: &str,
    _: &impl graphql_proto::coerce::Literal,
  ) -> Result<Self::Value, graphql_proto::coerce::Refusal> {
    Ok(())
  }
}

impl graphql_proto::session::Space for TestSpace {
  fn is_null(&self, _: &Self::Value) -> bool {
    true
  }
  fn as_bool(&self, _: &Self::Value) -> Option<bool> {
    None
  }
  fn as_str<'a>(&'a self, _: &'a Self::Value) -> Option<&'a str> {
    None
  }
  fn list_len(&self, _: &Self::Value) -> Option<usize> {
    None
  }
  fn list_item(&mut self, _: &Self::Value, _: usize) -> Self::Value {}
  fn type_name<'a>(&'a self, _: &'a Self::Value) -> Option<&'a str> {
    None
  }
  fn coerce_leaf(&mut self, _: Self::Value, _: graphql_proto::Leaf<'_>) -> Option<Self::Value> {
    Some(())
  }
}

impl WriteLeaf for TestSpace {
  fn write_leaf<W: core::fmt::Write>(
    &self,
    _: &Self::Value,
    json: &mut graphql_proto::json::Json<W>,
  ) -> Result<(), graphql_proto::json::Error> {
    json.null()
  }
}

impl App for TestApp {
  type Value = ();
  type Space = TestSpace;
  type Principal = TestPrincipal;
  type Peer = ();
}

fn kept_head(input: &[u8]) -> Arc<RequestHead> {
  let mut connection = Connection::<Server, General>::new();
  let mut items = connection.handle(input);
  let Some(Item::Head { view, .. }) = items.next().unwrap() else {
    panic!("expected request head");
  };
  Arc::new(RequestHead::keep(&view))
}

#[test]
fn ticket_and_schema_class_carry_their_required_traits() {
  assert_ticket_traits::<Ticket>();
  assert_copy_send_sync::<SchemaClass>();

  let a = Ticket {
    connection: (0, 7),
    count: 1,
  };
  let b = a;
  assert_eq!(a, b);
  assert_ne!(a, Ticket { count: 2, ..a });
  assert_ne!(
    a,
    Ticket {
      connection: (0, 8),
      ..a
    }
  );
  assert!(format!("{a:?}").contains("Ticket"));

  let class = SchemaClass { set: 7, index: 3 };
  let copied = class;
  assert_eq!(copied.set, 7);
  assert_eq!(copied.index, 3);
}

#[test]
fn authenticate_action_debug_redacts_credentials_and_payload() {
  let head = kept_head(
    b"GET /graphql?secret=query-secret HTTP/1.1\r\nHost: h\r\nAuthorization: Bearer top-secret\r\n\r\n",
  );
  let tape = read(
    r#"{"type":"connection_init","payload":{"token":"ws-secret"}}"#,
    DEFAULT_MAX_DEPTH,
  )
  .unwrap();
  let action = Action::<TestApp>::Authenticate {
    ticket: Ticket {
      connection: (0, 7),
      count: 9,
    },
    input: AuthInput::WsInit {
      credential: Some(Box::from(&b"Bearer top-secret"[..])),
      head,
      payload: InitPayload::new(tape),
    },
  };
  let rendered = format!("{action:?}");
  assert!(rendered.contains("Authenticate"), "{rendered}");
  assert!(rendered.contains("Ticket"), "{rendered}");
  for secret in ["top-secret", "ws-secret", "query-secret"] {
    assert!(
      !rendered.contains(secret),
      "`{secret}` leaked in {rendered}"
    );
  }
}
