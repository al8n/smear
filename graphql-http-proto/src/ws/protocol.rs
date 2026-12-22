//! graphql-transport-ws: what each message of the client's does, and what an operation has to say.
//!
//! The reference is graphql-ws (`src/server.ts`). A document with a syntax error is told so by an
//! `error` here, where the reference closes the socket: the protocol gives `error` for what fails
//! before execution, and a close would end every other subscription of the client's.

use std::{boxed::Box, sync::Arc, vec::Vec};

use bytes_1::Bytes;
use graphql_proto::{
  RequestErrorResult,
  json::write_request_error_result_with,
  session::{OpId, OpenRefusal, ReserveRefusal},
};

use crate::{
  App, AuthInput, Connection, DropReason, EndReason, Event, Handler, InitPayload, LimitKind,
  StaleKind,
  binding::{BoundHandle, OpenRefused, PrepareRefused, Transport},
  connection::phase::Phase,
  fulmar::ws_message::Assembled,
  http::{
    credential::Cause,
    encode::{self, Message, RESPONSE_TOO_LARGE, RESPONSE_UNWRITABLE, Written},
    exchange::Running,
    op::Offer,
  },
  request::Decoded,
  ws::{
    close::Code,
    message::{self, ClientMessage},
    socket::{SocketOp, SocketStage, State},
  },
};

/// The message that says the principal is accepted.
const ACK: &[u8] = b"{\"type\":\"connection_ack\"}";

impl<A: App> Connection<A> {
  pub(super) fn acknowledge(&mut self) {
    self.say(&mut Vec::from(ACK), None);
  }

  /// Does what one message asks for.
  ///
  /// | the message | while | does |
  /// |---|---|---|
  /// | no message of the protocol | ever | closes 4400 |
  /// | `connection_init` | the first | asks the application |
  /// | | any other | closes 4429 |
  /// | `ping` | ever | is answered `pong` |
  /// | `pong` | ever | nothing |
  /// | `subscribe` | before the ack | closes 4401 |
  /// | | after it | [`subscribe`](Self::subscribe) |
  /// | | the socket drains | closes 4409 over an id in use, and is not answered otherwise |
  /// | `complete` | ever | [`complete`](Self::complete) |
  pub(super) fn read_message(&mut self, message: &Assembled) {
    let Some(socket) = self.phase.socket() else {
      return;
    };
    let read = match message {
      Assembled::Text(text) => message::read(text.as_str(), self.json_depth(), &socket.head),
      Assembled::Binary => Err(message::Invalid),
    };
    match read {
      Ok(ClientMessage::Init(payload)) => self.init(payload),
      Ok(ClientMessage::Ping(ping)) => {
        self.say(&mut encode::pong(message::payload(&ping)), None);
      }
      Ok(ClientMessage::Pong) => {}
      Ok(ClientMessage::Subscribe { id, request }) => {
        if socket.bound().is_some() {
          self.subscribe(id, request);
        } else if socket.drain().is_some() {
          self.subscribe_too_late(&id);
        } else {
          self.close(Code::UNAUTHORIZED, EndReason::Closed);
        }
      }
      Ok(ClientMessage::Complete { id }) => self.complete(&id),
      Err(message::Invalid) => self.close(Code::INVALID_MESSAGE, EndReason::Closed),
    }
  }

  /// Asks the application who sent the `connection_init`.
  fn init(&mut self, payload: InitPayload) {
    let Some(socket) = self.phase.socket_mut() else {
      return;
    };
    if !socket.awaits_init() {
      self.close(Code::TOO_MANY_INITS, EndReason::Closed);
      return;
    }
    let input = AuthInput::WsInit {
      credential: socket.credential.take(),
      head: Arc::clone(&socket.head),
      payload,
    };
    let pending = self.ops.authenticate(input, &mut self.actions);
    socket.state = State::Authenticating { pending };
  }

  /// Runs the socket under `bound`, the principal the application answered, and owes the ack.
  pub(crate) fn accept_socket(&mut self, bound: BoundHandle<A>) {
    let Some(socket) = self.phase.socket_mut() else {
      return;
    };
    self.ops.set_max_ops(&bound);
    socket.state = State::Acked { bound };
    socket.ack = true;
  }

  /// Makes the operation of `request` ready to open, or says why not.
  ///
  /// The binding takes it as given that the operation, the principal, the request and the transport
  /// belong together. Here all four come from one message on one socket.
  fn subscribe(&mut self, id: Box<str>, request: Decoded) {
    let op = match self.ops.reserve(Some(id.as_bytes())) {
      Ok(op) => op,
      // Whether the id is in use is looked at first, so a full socket closes over it too.
      Err(ReserveRefusal::Duplicate) => {
        self.close_duplicate(&id);
        return;
      }
      Err(_) => {
        self.events.push_back(Event::LimitHit {
          limit: LimitKind::Operations,
        });
        let text = "too many operations on this socket";
        self.say(&mut encode::error(&id, text), None);
        return;
      }
    };
    let Phase::WebSocket(socket) = &mut self.phase else {
      return;
    };
    let State::Acked { bound } = &socket.state else {
      return;
    };
    let source = request.query.clone();
    let prepared = self.ops.prepare(
      op,
      bound,
      request,
      Transport::WebSocket,
      self.options.document_bytes_max().get(),
      &mut self.events,
    );
    match prepared {
      Ok(prepared) => {
        socket.ready.push_back(op);
        let stage = SocketStage::Ready { prepared, source };
        socket.ops.insert(op, SocketOp::new(id, stage));
      }
      Err(PrepareRefused::Parse(errors) | PrepareRefused::Validate(errors)) => {
        self.refuse_op(Message::Error(&id), &errors, &source);
      }
      // It was reserved just now.
      Err(PrepareRefused::NotReserved) => self.stale_operation(),
    }
  }

  /// Drops a `subscribe` to a socket that drains. Nothing of it is reserved or parsed, and a client
  /// that reconnects sends it again.
  fn subscribe_too_late(&mut self, id: &str) {
    if self.ops.op_by_key(id.as_bytes()).is_some() {
      self.close_duplicate(id);
      return;
    }
    self.events.push_back(Event::OpDropped {
      reason: DropReason::Draining,
    });
  }

  /// Ends the operation that the client calls `id`, if one does. It hears nothing more of it.
  ///
  /// | the operation | then |
  /// |---|---|
  /// | has not opened | it is dropped |
  /// | is a mutation, which has begun | it runs on, silently, and its id is free at once |
  /// | runs, and is no mutation | it is cancelled |
  fn complete(&mut self, id: &str) {
    let Some(op) = self.ops.op_by_key(id.as_bytes()) else {
      return;
    };
    // The session says whether it has opened. A cancel of one that has not would change nothing,
    // and it would open when its turn came.
    let dropped = self
      .ops
      .drop_unopened(op, DropReason::Completed, &mut self.events);
    let Some(socket) = self.phase.socket_mut() else {
      return;
    };
    if !dropped
      && let Some(record) = socket.ops.get_mut(&op)
      && record.is_begun_mutation()
    {
      record.silent = true;
      let freed = self.ops.release_key(op);
      self.expects(freed);
      return;
    }
    socket.ready.retain(|ready| *ready != op);
    let ran = socket
      .ops
      .remove(&op)
      .is_some_and(|record| matches!(record.stage, SocketStage::Running(_)));
    self.expects(ran != dropped);
    if !dropped {
      let had_opened = self.end_op(op, EndReason::Cancelled, DropReason::Completed);
      self.expects(had_opened);
    }
  }

  /// Opens the operations that are ready, in the order they came, while there is room for what a
  /// refusal says.
  pub(crate) fn open_subscribed(&mut self, handler: &mut impl Handler<A>) {
    while self.tx.under_high_water() {
      let Some(socket) = self.phase.socket_mut() else {
        return;
      };
      let Some(op) = socket.ready.pop_front() else {
        return;
      };
      let Some(SocketOp {
        id,
        stage: SocketStage::Ready { prepared, source },
        ..
      }) = socket.ops.remove(&op)
      else {
        self.expects(false);
        return;
      };
      let now = self.clock.now();
      match self.ops.open(now, prepared, handler, &mut self.events) {
        Ok(kind) => {
          let stage = SocketStage::Running(Running { op, kind, source });
          socket.ops.insert(op, SocketOp::new(id, stage));
        }
        Err(OpenRefused::Expired) => self.credential_ended(Cause::Expired),
        Err(OpenRefused::BySession(refusal)) => match refusal {
          OpenRefusal::Request(errors) | OpenRefusal::Cost(errors) => {
            self.refuse_op(Message::Error(&id), &errors, &source);
          }
          OpenRefusal::Variables(errors) => {
            self.refuse_op(Message::Next(&id), &errors, &source);
          }
          OpenRefusal::NotReserved => self.stale_operation(),
          // A socket carries operations of every kind.
          _ => self.expects(false),
        },
      }
    }
  }

  /// Raises the event for an operation that the session does not know, and says nothing of it.
  fn stale_operation(&mut self) {
    self.events.push_back(Event::Stale {
      what: StaleKind::Operation,
    });
  }

  /// Says the `errors` of an operation that does not open, whose places point into `source`, as
  /// `message`. Where that is a `next`, `complete` goes behind it.
  fn refuse_op(
    &mut self,
    message: Message<'_>,
    errors: &RequestErrorResult<A::Value>,
    source: &Bytes,
  ) {
    // It is the query of a message, which is UTF-8.
    let document = core::str::from_utf8(source).unwrap_or_default();
    // These errors are not the application's, so no value of its is among them.
    let written = self.scratch.fill_in(Some(message), |out| {
      write_request_error_result_with(out, errors, document, |_, json| json.null())
    });
    match message {
      Message::Next(id) => self.say_last(id, written, true),
      Message::Error(id) => self.say_last(id, written, false),
    }
  }

  /// Says what the scratch holds as the last of the operation `id`, with a `complete` behind it
  /// where it `completes`, or why it holds nothing whole.
  fn say_last(&mut self, id: &str, written: Written, completes: bool) {
    if let Some(text) = self.shortfall(written) {
      self.say(&mut encode::error(id, text), None);
      return;
    }
    let mut text = self.scratch.take();
    let mut complete = completes.then(|| encode::complete(id));
    self.say(&mut text, complete.as_deref_mut());
    self.scratch.put_back(text);
  }

  /// What is said in the place of a result that is not whole, whose limit is reported here.
  fn shortfall(&mut self, written: Written) -> Option<&'static str> {
    match written {
      Written::Whole => None,
      Written::TooLarge => {
        self.events.push_back(Event::LimitHit {
          limit: LimitKind::ResponseBytes,
        });
        Some(RESPONSE_TOO_LARGE)
      }
      Written::Unwritable => Some(RESPONSE_UNWRITABLE),
    }
  }

  /// Says one output of the operation `op`, whose message is in the scratch. One whose client has
  /// completed it ends as any other does, and nothing of it is said.
  pub(crate) fn say_output(&mut self, op: OpId, output: Offer) {
    let silent = self
      .phase
      .socket()
      .and_then(|socket| socket.ops.get(&op))
      .is_some_and(|record| record.silent);
    if output == Offer::Next(Written::Whole) {
      if silent {
        return;
      }
      let mut text = self.scratch.take();
      self.say(&mut text, None);
      self.scratch.put_back(text);
      return;
    }
    // Everything else is the last of it, and its id is free behind it.
    let record = self
      .phase
      .socket_mut()
      .and_then(|socket| socket.ops.remove(&op));
    self.expects(record.is_some());
    let Some(record) = record else {
      return;
    };
    if silent {
      if let Offer::Next(written) = output {
        let had_opened = self.end_op(op, EndReason::Failed, DropReason::Closed);
        self.expects(had_opened);
        self.shortfall(written);
      }
      return;
    }
    let id = &*record.id;
    match output {
      Offer::Next(written) => {
        let had_opened = self.end_op(op, EndReason::Failed, DropReason::Closed);
        self.expects(had_opened);
        self.say_last(id, written, false);
      }
      Offer::Complete => self.say(&mut encode::complete(id), None),
      Offer::Failed { written, opened } => self.say_last(id, written, !opened),
    }
    if record.is_begun_mutation()
      && let Some(socket) = self.phase.socket_mut()
    {
      socket.last_told = self.tx.queued();
    }
  }
}
