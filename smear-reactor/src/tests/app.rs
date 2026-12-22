//! The host the loop's tests give it, and the script it follows.

use core::task::{Context, Poll, Waker};
use std::{
  collections::VecDeque,
  sync::{Arc, Mutex, MutexGuard},
};

use bytes_1::Bytes;
use graphql_http_proto::{
  Action, Authorized, EndReason, Event, ExchangeId, Handler, RequestContext, Splice, Ticket,
};
use graphql_proto::{
  Owned, SourceField,
  session::{FieldCx, OpId, Resolution, Resolve, ResolveToken, SourceEnd},
};

use super::schema::{Field, Member, TestApp, TestSpace, TestValue, user};
use crate::conn::host::{Done, Host, SpliceError};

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
        principal: Member::named("member"),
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
  fn field(&mut self, cx: &mut Cx<'_>, field: &Field<'_>) -> Resolution<TestValue> {
    let mut desk = self.desk();
    desk.fields += 1;
    match field.name() {
      "hello" => Resolution::Value(TestValue::Text("world".to_owned())),
      "users" | "id" => Resolution::Value(user(field)),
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
    (TestSpace::default(), TestValue::Null)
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
