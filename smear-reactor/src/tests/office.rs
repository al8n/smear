//! What the application answers, at once or when a row says so.

use std::{
  collections::HashMap,
  net::SocketAddr,
  sync::{Arc, Mutex, MutexGuard, PoisonError},
};

use futures_channel::oneshot;
use futures_util::{
  future::ready,
  stream::{iter, unfold},
};

use super::{
  reactor::{
    Answer, AsyncHandler, AuthInput, Authorized, BoxFuture, Bytes, ConnectionId, Denial, Event,
    FieldCx, FieldError, Owned, RequestContext, Revoker, ServerEvent, SourceAnswer, SourceField,
    Ticket,
    graphql_proto::{Extensions, Limits},
  },
  schema::{Field, Member, TestApp, TestSpace, TestValue, user},
};

/// How a question is answered.
#[derive(Clone, Default)]
pub(crate) enum Auth {
  #[default]
  AtOnce,
  /// When the row says so, by the credential.
  Held,
  Panics,
  /// After its own ticket was revoked.
  Revokes(Revoker),
}

/// One question.
pub(crate) struct Asked {
  pub(crate) connection: ConnectionId,
  pub(crate) ticket: Ticket,
  pub(crate) credential: String,
}

/// What the server told.
#[derive(Clone, Copy, PartialEq, Eq, Debug)]
pub(crate) enum Told {
  Notice(ConnectionId, Event),
  Closed(ConnectionId),
  Refused {
    answered: bool,
  },
  /// With the system's own number of the error, if it is one of its own.
  AcceptFailed(Option<i32>),
}

#[derive(Default)]
pub(crate) struct Book {
  /// `hello` is answered later.
  pub(crate) later: bool,
  pub(crate) auth: Auth,
  /// The kinds of notice at which the application panics.
  pub(crate) panics_at: Option<fn(&Told) -> bool>,
  /// How many operations began.
  pub(crate) begun: usize,
  pub(crate) asked: Vec<Asked>,
  /// How many items `ticks` gave.
  pub(crate) pulled: usize,
  pub(crate) told: Vec<Told>,
  /// The answers that were dropped before they were given, by their fields.
  pub(crate) dropped: Vec<String>,
  waiting: HashMap<String, oneshot::Sender<TestValue>>,
}

/// The application. Each clone has the same book.
#[derive(Clone, Default)]
pub(crate) struct Office(Arc<Mutex<Book>>);

/// Notes that an answer was dropped before it was given.
struct Guard {
  office: Office,
  key: String,
  is_given: bool,
}

impl Drop for Guard {
  fn drop(&mut self) {
    if !self.is_given {
      self.office.book().dropped.push(self.key.clone());
    }
  }
}

impl Office {
  pub(crate) fn book(&self) -> MutexGuard<'_, Book> {
    self.0.lock().unwrap_or_else(PoisonError::into_inner)
  }

  /// Whether the answer `key` is out.
  pub(crate) fn is_waiting(&self, key: &str) -> bool {
    let book = self.book();
    book
      .waiting
      .get(key)
      .is_some_and(|sender| !sender.is_canceled())
  }

  /// Gives the answer `key`.
  pub(crate) fn answer(&self, key: &str, value: TestValue) {
    let sender = self.book().waiting.remove(key).expect("it was asked for");
    assert!(sender.send(value).is_ok(), "nobody waits for {key}");
  }

  /// How many of what was told `is` so.
  pub(crate) fn told(&self, is: impl Fn(&Told) -> bool) -> usize {
    self.book().told.iter().filter(|told| is(told)).count()
  }

  /// An answer that waits for the row.
  fn held(&self, key: String) -> impl Future<Output = TestValue> + Send + use<> {
    let (sender, receiver) = oneshot::channel();
    let guard = Guard {
      office: self.clone(),
      key: key.clone(),
      is_given: false,
    };
    self.book().waiting.insert(key, sender);
    async move {
      let mut guard = guard;
      let value = receiver.await.expect("it was asked for twice");
      guard.is_given = true;
      value
    }
  }
}

async fn panics<T>(text: &'static str) -> T {
  panic!("{text}")
}

/// An error whose extensions say its number.
fn error(message: &str) -> FieldError<TestValue> {
  let mut extensions = Extensions::new(&Limits::new());
  extensions.insert("code", TestValue::Int(7)).unwrap();
  FieldError::new(message).with_extensions(extensions)
}

type Cx<'c> = FieldCx<'c, Bytes, TestSpace, RequestContext<TestApp>>;

impl AsyncHandler<TestApp> for Office {
  fn begin(&self, _: &RequestContext<TestApp>) -> (TestSpace, TestValue) {
    self.book().begun += 1;
    (TestSpace, TestValue::Null)
  }

  fn field(&self, cx: &mut Cx<'_>, field: &Field<'_>) -> Answer<TestValue> {
    let value = match field.name() {
      "hello" => {
        let world = TestValue::Text("world".to_owned());
        if self.book().later {
          return Answer::Later(Box::pin(async { Ok(world) }));
        }
        world
      }
      "users" | "id" => user(field),
      "whoami" => TestValue::Text(cx.context().principal().name.clone()),
      "pair" => TestValue::User(0),
      "ticks" | "breaks" => field.parent_value().clone(),
      "must" => return Answer::Now(Err(FieldError::new("must"))),
      "panics" => return Answer::Later(Box::pin(panics("a secret"))),
      "explodes" => panic!("a field that panics in the call"),
      _ => {
        let held = self.held(field.path().to_string());
        return Answer::Later(Box::pin(async { Ok(held.await) }));
      }
    };
    Answer::Now(Ok(value))
  }

  fn source(
    &self,
    _: &mut Cx<'_>,
    field: &SourceField<'_, 'static, Bytes, TestValue, Owned<Bytes>>,
  ) -> SourceAnswer<TestValue> {
    match field.name() {
      "shut" => SourceAnswer::Now(Err(error("shut"))),
      "late" => SourceAnswer::Later(Box::pin(async { Err(error("late")) })),
      "breaks" => {
        let items = [
          Ok(TestValue::Int(1)),
          Ok(TestValue::Int(2)),
          Err(FieldError::new("broke")),
        ];
        SourceAnswer::Now(Ok(Box::pin(iter(items))))
      }
      _ => {
        let office = self.clone();
        let items = unfold(0, move |n| {
          office.book().pulled += 1;
          ready(Some((Ok(TestValue::Int(n)), n + 1)))
        });
        SourceAnswer::Now(Ok(Box::pin(items)))
      }
    }
  }

  fn authenticate(
    &self,
    connection: ConnectionId,
    ticket: Ticket,
    _: SocketAddr,
    input: AuthInput,
  ) -> BoxFuture<'static, Result<Authorized<Member>, Denial>> {
    let (AuthInput::Http { credential, .. } | AuthInput::WsInit { credential, .. }) = input;
    let credential = credential.map_or_else(String::new, |octets| {
      String::from_utf8(octets.into_vec()).unwrap()
    });
    let authorized = Ok(Authorized {
      principal: Member::named(&credential),
      expires: None,
    });
    let auth = self.book().auth.clone();
    self.book().asked.push(Asked {
      connection,
      ticket,
      credential: credential.clone(),
    });
    match auth {
      Auth::AtOnce => Box::pin(ready(authorized)),
      Auth::Held => {
        let held = self.held(credential);
        Box::pin(async {
          held.await;
          authorized
        })
      }
      Auth::Panics => Box::pin(panics("a question that panics")),
      Auth::Revokes(revoker) => Box::pin(async move {
        revoker.revoke(connection, ticket, "withdrawn");
        authorized
      }),
    }
  }

  fn event(&self, event: ServerEvent<'_>) {
    let told = match event {
      ServerEvent::Connection { connection, event } => Told::Notice(connection, *event),
      ServerEvent::Closed { connection } => Told::Closed(connection),
      ServerEvent::Refused { answered, .. } => Told::Refused { answered },
      ServerEvent::AcceptFailed { error } => Told::AcceptFailed(error.raw_os_error()),
      #[allow(
        unreachable_patterns,
        reason = "another crate's tests build this file too"
      )]
      event => panic!("{event:?} is unknown"),
    };
    self.book().told.push(told);
    let panics_at = self.book().panics_at;
    if panics_at.is_some_and(|panics_at| panics_at(&told)) {
      panic!("a notice that the application panics at");
    }
  }
}
