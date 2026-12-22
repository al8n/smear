use core::time::Duration;
use std::sync::Arc;

use ::fulmar::proto::{h1::Item, websocket::negotiation::Negotiated};
use bytes_1::Bytes;
use graphql_proto::session::{OperationKind, SessionLimits};

use crate::{
  Instant, Options, RequestHead,
  app::tests::MockApp,
  binding::Ops,
  fulmar::build::Protos,
  http::exchange::Running,
  ws::socket::{Socket, SocketOp, SocketStage},
};

fn socket() -> Socket<MockApp> {
  let protos = Protos::new(&Options::new());
  let mut h1 = protos.h1();
  let mut items = h1.handle(b"GET /graphql HTTP/1.1\r\nHost: x\r\n\r\n");
  let Some(Item::Head { view, .. }) = items.next().unwrap() else {
    panic!("no head");
  };
  let now = Instant::from_duration(Duration::ZERO);
  Socket::new(
    protos.ws(&Negotiated::none(), now),
    protos.ws_assembler(),
    Arc::new(RequestHead::keep(&view)),
    None,
  )
}

/// A socket on which one operation of `kind` runs.
fn running(kind: OperationKind) -> Socket<MockApp> {
  let mut ops = Ops::<MockApp>::new(SessionLimits::new(1));
  let op = ops.reserve(None).unwrap();
  let run = Running {
    op,
    kind,
    source: Bytes::new(),
  };
  let mut socket = socket();
  let record = SocketOp {
    id: "1".into(),
    stage: SocketStage::Running(run),
  };
  socket.ops.insert(op, record);
  socket
}

#[test]
fn only_a_mutation_is_owed() {
  assert!(!socket().owes(0));
  assert!(running(OperationKind::Mutation).owes(0));
  // Whatever of theirs is queued, nobody waits for it.
  assert!(!running(OperationKind::Subscription).owes(0));
  assert!(!running(OperationKind::Query).owes(0));
}

#[test]
fn the_last_message_of_a_mutation_is_owed_until_it_is_written() {
  let mut socket = socket();
  socket.last_told = 10;
  assert!(socket.owes(9));
  assert!(!socket.owes(10));
}
