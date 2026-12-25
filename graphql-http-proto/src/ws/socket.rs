//! An open WebSocket: what the client sent is read in order, and what the server says is queued.

use core::mem;
use std::{
  boxed::Box,
  collections::{BTreeMap, VecDeque},
  sync::Arc,
  vec::Vec,
};

use ::fulmar::proto::websocket::connection::Event as Frame;
use bytes_1::Bytes;
use graphql_proto::session::OpId;

use crate::{
  App, Connection, EndReason, Instant, RequestHead, Ticket, TransportState,
  binding::{BoundHandle, Pending, Prepared, Term},
  connection::{
    outlive::Spared,
    phase::{Opened, Phase},
    waits::Bound,
  },
  fulmar::{
    build::Proto,
    respond::RespondError,
    ws_message::{Assembled, WsAssembler},
  },
  http::exchange::Running,
  ws::close::Code,
};

/// The longest frame websocket-proto writes by itself: a control frame's header and its payload.
const FRAME_MAX: usize = 127;

/// The WebSocket phase of a connection.
pub(crate) struct Socket<A: App> {
  pub(super) proto: Proto,
  /// The head of the upgrade request, which every operation runs with.
  pub(super) head: Arc<RequestHead>,
  /// The `Authorization` of the upgrade request, until the application is asked about it.
  pub(super) credential: Option<Box<[u8]>>,
  assembler: WsAssembler,
  /// The messages that were not read yet, in arrival order.
  waiting: VecDeque<Assembled>,
  pub(crate) state: State<A>,
  /// A `connection_ack` is owed.
  pub(super) ack: bool,
  /// Every operation that is reserved or open.
  pub(super) ops: BTreeMap<OpId, SocketOp<A>>,
  /// The operations that wait to be opened, in arrival order. The order of `ops` is another, since
  /// an id is made of a place that is used again.
  pub(super) ready: VecDeque<OpId>,
  /// How many octets the connection had queued once the last message of a mutation was among them.
  /// No other operation's message counts, or a client that does not read its events would hold a
  /// revoked socket open.
  pub(super) last_told: u64,
}

/// How far a socket is.
pub(crate) enum State<A: App> {
  /// The client has not sent its `connection_init`.
  AwaitingInit,
  /// The application was asked who sent it.
  Authenticating { pending: Pending },
  /// Operations run, under this principal.
  Acked { bound: BoundHandle<A> },
  /// It closes when the mutations that had begun are through. No principal is held, so nothing new
  /// can be prepared. Each of those mutations has its own share.
  Draining(Drain),
  /// Nothing more is read or said, apart from what the closing itself takes.
  Closing,
}

/// How a socket drains.
#[derive(Clone)]
pub(crate) struct Drain {
  /// The ticket its principal was answered for, which a revocation still names it by.
  pub(super) ticket: Ticket,
  /// When that principal's credential ends. The socket still closes over it.
  term: Option<Term>,
  /// What it closes with: that the principal is gone, or that the server is.
  pub(super) code: Code,
  /// What a mutation ends as that does not finish in time.
  pub(super) why: EndReason,
  /// How long it may take, where the grace of a shutdown is not what says that.
  pub(super) bound: Option<Bound>,
}

impl Drain {
  pub(crate) const fn ticket(&self) -> Ticket {
    self.ticket
  }

  /// The time its mutations have. `None` where the grace of a shutdown is what says that.
  pub(crate) fn spared(&self) -> Option<Spared> {
    self.bound.map(|until| Spared {
      until,
      why: self.why,
    })
  }
}

/// One operation of a socket.
pub(crate) struct SocketOp<A: App> {
  /// The client's own id for it.
  pub(super) id: Box<str>,
  /// Its client has completed it, and hears nothing more of it. The id may name another by now.
  pub(super) silent: bool,
  pub(super) stage: SocketStage<A>,
}

impl<A: App> SocketOp<A> {
  pub(super) const fn new(id: Box<str>, stage: SocketStage<A>) -> Self {
    Self {
      id,
      silent: false,
      stage,
    }
  }

  /// Whether it is a mutation that has begun.
  pub(super) const fn is_begun_mutation(&self) -> bool {
    match &self.stage {
      SocketStage::Running(run) => run.begun_mutation(),
      SocketStage::Ready { .. } => false,
    }
  }
}

#[allow(
  clippy::large_enum_variant,
  reason = "each stands in a node of its own, and moves once"
)]
pub(crate) enum SocketStage<A: App> {
  /// It waits to be opened.
  Ready {
    prepared: Prepared<A>,
    /// The query, for the places its errors point at.
    source: Bytes,
  },
  Running(Running),
}

impl<A: App> Socket<A> {
  pub(crate) const fn new(
    proto: Proto,
    assembler: WsAssembler,
    head: Arc<RequestHead>,
    credential: Option<Box<[u8]>>,
  ) -> Self {
    Self {
      proto,
      head,
      credential,
      assembler,
      waiting: VecDeque::new(),
      state: State::AwaitingInit,
      ack: false,
      ops: BTreeMap::new(),
      ready: VecDeque::new(),
      last_told: 0,
    }
  }

  /// The principal its operations run under.
  pub(crate) const fn bound(&self) -> Option<&BoundHandle<A>> {
    match &self.state {
      State::Acked { bound } => Some(bound),
      State::AwaitingInit | State::Authenticating { .. } | State::Draining(_) | State::Closing => {
        None
      }
    }
  }

  /// When the credential ends that the socket runs or drains under. `None` once it drains for that
  /// very end, or for a revocation.
  pub(crate) fn term(&self) -> Option<&Term> {
    match &self.state {
      State::Acked { bound } => bound.term(),
      State::Draining(drain) if drain.code != Code::FORBIDDEN => drain.term.as_ref(),
      State::Draining(_) | State::AwaitingInit | State::Authenticating { .. } | State::Closing => {
        None
      }
    }
  }

  /// How it drains, if it does.
  pub(crate) const fn drain(&self) -> Option<&Drain> {
    match &self.state {
      State::Draining(drain) => Some(drain),
      State::AwaitingInit | State::Authenticating { .. } | State::Acked { .. } | State::Closing => {
        None
      }
    }
  }

  /// Gives up the principal and drains, if operations ran under one. Answers whether it does.
  pub(super) fn start_draining(
    &mut self,
    code: Code,
    why: EndReason,
    bound: Option<Bound>,
  ) -> bool {
    match mem::replace(&mut self.state, State::Closing) {
      State::Acked { bound: principal } => {
        let term = principal.term().cloned();
        self.state = State::Draining(Drain {
          ticket: principal.into_ticket(),
          term,
          code,
          why,
          bound,
        });
        true
      }
      state => {
        self.state = state;
        false
      }
    }
  }

  /// The mutations that have begun.
  pub(super) fn mutations(&self) -> impl Iterator<Item = &SocketOp<A>> {
    self
      .ops
      .values()
      .filter(|record| record.is_begun_mutation())
  }

  /// Forgets every operation but the mutations that have begun, and hands them out to be ended,
  /// each with whether it had opened.
  pub(super) fn take_unspared(&mut self) -> Vec<(OpId, bool)> {
    self.ready.clear();
    let mut ended = Vec::new();
    self.ops.retain(|op, record| {
      let spared = record.is_begun_mutation();
      if !spared {
        ended.push((*op, matches!(record.stage, SocketStage::Running(_))));
      }
      spared
    });
    ended
  }

  /// The question of who sent its `connection_init`, while it is open.
  pub(crate) const fn pending(&self) -> Option<&Pending> {
    match &self.state {
      State::Authenticating { pending } => Some(pending),
      State::AwaitingInit | State::Acked { .. } | State::Draining(_) | State::Closing => None,
    }
  }

  /// Takes that question. The state is the caller's to set behind it.
  pub(crate) fn take_question(&mut self) -> Option<Pending> {
    match mem::replace(&mut self.state, State::AwaitingInit) {
      State::Authenticating { pending } => Some(pending),
      state => {
        self.state = state;
        None
      }
    }
  }

  pub(crate) const fn awaits_init(&self) -> bool {
    matches!(self.state, State::AwaitingInit)
  }

  const fn is_closing(&self) -> bool {
    matches!(self.state, State::Closing)
  }

  /// Whether an operation waits to be opened.
  pub(crate) fn has_ready_operation(&self) -> bool {
    !self.ready.is_empty()
  }

  pub(crate) fn opened(&self, op: OpId) -> Option<Opened<'_>> {
    let SocketOp { id, stage, .. } = self.ops.get(&op)?;
    match stage {
      SocketStage::Running(run) => Some(Opened { id: Some(id), run }),
      SocketStage::Ready { .. } => None,
    }
  }

  /// Forgets what the client sent and nobody has read, and the ack nobody waits for any more.
  /// Hands out its operations, which are the caller's to end, or `None` if it was closing already.
  pub(super) fn begin_closing(&mut self) -> Option<BTreeMap<OpId, SocketOp<A>>> {
    if self.is_closing() {
      return None;
    }
    self.state = State::Closing;
    self.ack = false;
    self.waiting.clear();
    self.assembler.reset();
    self.ready.clear();
    Some(mem::take(&mut self.ops))
  }

  /// What still waits to be read, and how much memory it takes.
  #[cfg(feature = "assert-contracts")]
  pub(crate) fn unread(&self) -> Unread {
    let whole = self.waiting.iter().map(|message| match message {
      Assembled::Text(text) => text.len(),
      Assembled::Binary => 0,
    });
    Unread {
      waits: self.ack || !self.waiting.is_empty(),
      octets: whole.fold(self.assembler.in_flight(), usize::saturating_add),
    }
  }

  /// How many operations it has a record of.
  #[cfg(feature = "assert-contracts")]
  pub(crate) fn operations(&self) -> usize {
    self.ops.len()
  }
}

/// What a socket holds that was not read.
#[cfg(feature = "assert-contracts")]
#[derive(Clone, Copy, PartialEq, Eq, Debug)]
pub(crate) struct Unread {
  /// A message waits, or an ack that goes before the next one.
  pub(crate) waits: bool,
  /// The octets of the messages, whole or not.
  pub(crate) octets: usize,
}

impl<A: App> Connection<A> {
  /// Moves the socket, if the connection is one, until nothing it can do is left. What the client
  /// sent goes before what the server has to say, so no operation opens and no result is written
  /// while something here is left.
  ///
  /// Each step waits for room, since it may queue an answer.
  pub(crate) fn move_socket(&mut self) {
    while self.is_reading() && self.tx.under_high_water() {
      let Some(socket) = self.phase.socket_mut() else {
        return;
      };
      if mem::take(&mut socket.ack) {
        self.acknowledge();
      } else if let Some(message) = socket.waiting.pop_front() {
        self.read_message(&message);
      } else if !self.input.is_empty() {
        self.feed();
      } else if self.eof {
        self.client_left();
      } else if socket.has_drained(self.tx.written()) {
        self.close_drained();
      } else {
        return;
      }
      self.flush_frames();
    }
  }

  /// Hands the next slice of the input to websocket-proto. Each octet goes there once, since it
  /// takes the mask off in place.
  fn feed(&mut self) {
    let now = self.clock.mono();
    let Some(socket) = self.phase.socket_mut() else {
      return;
    };
    let most = usize::try_from(self.options.ws_feed_chunk().get()).unwrap_or(usize::MAX);
    let octets = self.input.front_mut(most);
    let fed = octets.len();
    let mut closed = None;
    let sound = {
      // Behind our own Close no message is read, and a ping still has its pong.
      let events = if socket.is_closing() {
        socket.proto.observe(now, octets)
      } else {
        socket.proto.handle(now, octets)
      };
      match events {
        // Every event is taken before any message is acted on: what is left in here when it is
        // dropped is lost.
        Ok(mut events) => {
          let mut sound = true;
          while let Some(event) = events.next() {
            if let Frame::Closed(last) = &event {
              closed = Some(*last);
            }
            match socket.assembler.push(&event) {
              Ok(Some(message)) => socket.waiting.push_back(message),
              Ok(None) => {}
              Err(_) => sound = false,
            }
          }
          sound
        }
        Err(_) => false,
      }
    };
    let consumed = self.input.consume(fed).is_ok();
    if !self.sound(sound && consumed) {
      return;
    }
    if let Some(closed) = closed {
      self.socket_closed(closed);
    }
  }

  /// Queues what websocket-proto has to say by itself, whatever the mark says. It is little, and
  /// the time a client has to answer a Close runs from when the Close is taken here.
  pub(crate) fn flush_frames(&mut self) {
    // A connection that is torn down sends nothing more.
    if matches!(
      self.transport(),
      TransportState::Closed | TransportState::Abort
    ) {
      return;
    }
    let now = self.clock.mono();
    let mut frame = [0_u8; FRAME_MAX];
    while let Some(socket) = self.phase.socket_mut() {
      match socket.proto.poll_transmit(now, &mut frame) {
        Ok(Some(n)) => self.tx.push_run(frame.get(..n).unwrap_or(&[])),
        Ok(None) => return,
        Err(_) => {
          self.sound(false);
          return;
        }
      }
    }
  }

  /// Queues `text` as one message, and `then` behind it as another. Both are one item.
  pub(super) fn say(&mut self, text: &mut [u8], then: Option<&mut [u8]>) {
    self.queue(|connection| {
      let Phase::WebSocket(socket) = &mut connection.phase else {
        return Ok(());
      };
      for text in [Some(text), then].into_iter().flatten() {
        let header = socket
          .proto
          .prepare_text(text)
          .map_err(|_| RespondError::InvalidState("a message on a socket that is closing"))?;
        connection
          .tx
          .push_run_with_room(header.as_slice(), text.len());
        connection.tx.push_run(text);
      }
      Ok(())
    });
  }

  /// Tells websocket-proto the time, if it waits for it, and answers whether it did.
  ///
  /// It is told the clock's own time and never the deadline, which may be older than what it was
  /// told before.
  pub(crate) fn expire_socket(&mut self) -> bool {
    let now = self.clock.mono();
    if self.socket_timeout().is_none_or(|at| at > now) {
      return false;
    }
    let Some(socket) = self.phase.socket_mut() else {
      return false;
    };
    match socket.proto.handle_timeout(now) {
      // The client did not answer our Close.
      Ok(Some(_)) => self.cut(),
      Ok(None) => self.flush_frames(),
      Err(_) => {
        self.sound(false);
      }
    }
    true
  }

  /// When websocket-proto wants to be told the time.
  pub(crate) fn socket_timeout(&self) -> Option<Instant> {
    if !self.is_reading() {
      return None;
    }
    self.phase.socket()?.proto.poll_timeout()
  }
}
