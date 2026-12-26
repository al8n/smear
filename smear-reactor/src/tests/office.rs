//! What the application answers, at once or when a row says so.

use core::num::NonZeroU32;
use std::{
  collections::HashMap,
  fs::File,
  io,
  path::PathBuf,
  sync::{Arc, Mutex, MutexGuard, PoisonError},
};

use futures_channel::oneshot;
use futures_util::{
  StreamExt as _,
  future::{pending, ready},
  stream::{iter, once, unfold},
};

use super::{
  reactor::{
    Answer, AsyncHandler, AuthInput, AuthRequest, Authorized, Body, BoxFuture, Bytes, ConnectionId,
    Denial, Download, DownloadError, DownloadRequest, DownloadSource, Event, FieldCx, FieldError,
    Owned, PullSource, Representation, RequestContext, ResponseHeaderError, ResponseHeaders,
    Revoker, ServerEvent, SourceAnswer, SourceField, Ticket, UploadError, UploadHandle,
    UploadReader, Uploads,
    graphql_proto::{Extensions, Limits},
  },
  schema::{Field, Member, TestApp, TestSpace, TestValue, upload, user},
};

/// How a question is answered.
#[derive(Clone, Default)]
pub(crate) enum Auth {
  #[default]
  AtOnce,
  /// When the row says so, by the credential.
  Held,
  Panics,
  DropPanics,
  PollAndDropPanics,
  PayloadPanics,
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
  pub(crate) panics_at_begin: bool,
  /// How many operations began.
  pub(crate) begun: usize,
  pub(crate) asked: Vec<Asked>,
  /// How many items `ticks` gave.
  pub(crate) pulled: usize,
  pub(crate) told: Vec<Told>,
  /// How the upload with a number is read, where a row says so.
  pub(crate) readers: HashMap<u32, Reads>,
  /// What each reader got.
  pub(crate) files: HashMap<u32, Got>,
  /// The handles that the application keeps.
  pub(crate) kept: Vec<UploadHandle>,
  /// What each target stands for.
  pub(crate) downloads: HashMap<String, Opens>,
  /// Each target that was opened, and for whom.
  pub(crate) opened: Vec<(String, String)>,
  /// The answers that were dropped before they were given, by their fields.
  pub(crate) dropped: Vec<String>,
  /// What each login had for the headers of its response, which the application keeps.
  pub(crate) headers: Vec<ResponseHeaders>,
  /// How many logins stored a session.
  pub(crate) sessions: usize,
  waiting: HashMap<String, oneshot::Sender<TestValue>>,
}

/// How a resolver reads its file.
#[derive(Clone, Copy, Default)]
pub(crate) struct Reads {
  /// It asks what the part says first.
  pub(crate) name_first: bool,
  /// It waits for the row before it reads, by the key `read` and the upload's number.
  pub(crate) waits: bool,
  /// It lets go behind this many octets.
  pub(crate) stops_at: Option<usize>,
  /// It keeps the handle and reads nothing.
  pub(crate) keeps: bool,
  /// It reads on a task of the application's own.
  pub(crate) on_its_own: bool,
}

/// What a reader got.
#[derive(Clone, Default, Debug)]
pub(crate) struct Got {
  pub(crate) name: Option<String>,
  pub(crate) octets: Vec<u8>,
  /// How it ended, once it has.
  pub(crate) end: Option<Result<(), UploadError>>,
}

/// What a target stands for.
#[derive(Clone)]
pub(crate) struct Opens {
  /// What the representation states.
  pub(crate) body: Body,
  pub(crate) source: OpensAs,
  /// It is opened when the row says so, by the key `open` and who asks.
  pub(crate) waits: bool,
}

#[derive(Clone)]
pub(crate) enum OpensAs {
  /// These octets, pulled.
  Pull(Arc<Vec<u8>>),
  /// The file at this path.
  File(PathBuf),
  /// Nothing: the opening panics.
  Panics,
  /// A source whose first read panics.
  PanicsAtRead,
  /// A source that never answers a read.
  Never,
}

/// A source of the application's. Its drop is noted as `source`.
struct Pulls {
  source: OpensAs,
  _guard: Guard,
}

impl PullSource for Pulls {
  fn read(&mut self, offset: u64, max: NonZeroU32) -> BoxFuture<'_, io::Result<Bytes>> {
    match &self.source {
      OpensAs::Pull(octets) => {
        let from = usize::try_from(offset).unwrap();
        let most = usize::try_from(max.get()).unwrap();
        let until = octets.len().min(from + most);
        Box::pin(ready(Ok(Bytes::copy_from_slice(&octets[from..until]))))
      }
      OpensAs::PanicsAtRead => panic!("a read that panics in the call"),
      _ => Box::pin(pending()),
    }
  }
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

  /// What the reader of the upload `number` got so far.
  pub(crate) fn got(&self, number: u32) -> Got {
    self.book().files.get(&number).cloned().unwrap_or_default()
  }

  /// Reads the upload `number` as the row says, and answers with its name and its length.
  fn read(
    &self,
    number: u32,
    handle: UploadHandle,
  ) -> BoxFuture<'static, Result<TestValue, FieldError<TestValue>>> {
    let reads = self
      .book()
      .readers
      .get(&number)
      .copied()
      .unwrap_or_default();
    let office = self.clone();
    if reads.keeps {
      self.book().kept.push(handle);
      return Box::pin(ready(Ok(TestValue::Null)));
    }
    let gate = reads.waits.then(|| self.held(format!("read{number}")));
    let answer = async move {
      let result = office.take(number, handle, reads, gate).await;
      if !matches!(result, Err(UploadError::Taken)) {
        office.book().files.entry(number).or_default().end = Some(result);
      }
      result.map_err(|error| FieldError::new(error.to_string()))?;
      let got = office.got(number);
      let name = got.name.unwrap_or_default();
      Ok(TestValue::Text(format!("{name}:{}", got.octets.len())))
    };
    if reads.on_its_own {
      tokio::spawn(answer);
      return Box::pin(pending());
    }
    Box::pin(answer)
  }

  async fn take(
    &self,
    number: u32,
    handle: UploadHandle,
    reads: Reads,
    gate: Option<impl Future<Output = TestValue>>,
  ) -> Result<(), UploadError> {
    let mut reader = handle.attach()?;
    if reads.name_first {
      self.note_name(number, &mut reader).await?;
    }
    if let Some(gate) = gate {
      gate.await;
    }
    let mut read = 0;
    while let Some(octets) = reader.next().await {
      let octets = octets?;
      read += octets.len();
      self.note_octets(number, &octets);
      if reads.stops_at.is_some_and(|at| read >= at) {
        return Ok(());
      }
    }
    self.note_name(number, &mut reader).await
  }

  fn note_octets(&self, number: u32, octets: &[u8]) {
    let mut book = self.book();
    let got = book.files.entry(number).or_default();
    got.octets.extend_from_slice(octets);
  }

  async fn note_name(&self, number: u32, reader: &mut UploadReader) -> Result<(), UploadError> {
    let name = reader.metadata().await?.filename;
    let name = name.map(|name| String::from_utf8(name.to_vec()).unwrap());
    self.book().files.entry(number).or_default().name = name;
    Ok(())
  }

  /// Signs the client in, once the row has looked at its password. The cookie comes first, and the
  /// session is stored behind it.
  fn login(&self, cx: &Cx<'_>) -> Answer<TestValue> {
    let refused = |error: ResponseHeaderError| FieldError::new(error.to_string());
    let headers = match cx.context().response_headers() {
      Ok(headers) => headers,
      Err(error) => return Answer::Now(Err(refused(error))),
    };
    self.book().headers.push(headers.clone());
    let looked_at = self.held("login".to_owned());
    let office = self.clone();
    Answer::Later(Box::pin(async move {
      let name = looked_at.await;
      let added = headers.append("Set-Cookie", "session=1; HttpOnly");
      added.map_err(refused)?;
      office.book().sessions += 1;
      Ok(name)
    }))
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

/// A future that resolves to `value` on its first poll and panics when dropped afterward.
struct DropPanics<T> {
  value: Option<T>,
  poll_text: Option<&'static str>,
  drop_text: &'static str,
}

impl<T: Unpin> Future for DropPanics<T> {
  type Output = T;

  fn poll(
    mut self: core::pin::Pin<&mut Self>,
    _cx: &mut core::task::Context<'_>,
  ) -> core::task::Poll<Self::Output> {
    if let Some(text) = self.poll_text {
      panic!("{text}");
    }
    core::task::Poll::Ready(self.value.take().expect("polled once"))
  }
}

impl<T> Drop for DropPanics<T> {
  fn drop(&mut self) {
    panic!("{}", self.drop_text);
  }
}

/// A future that waits forever once polled and panics when dropped, recording the drop first.
struct PendingDropPanics<T> {
  office: Office,
  key: String,
  sender: Option<oneshot::Sender<TestValue>>,
  _receiver: oneshot::Receiver<TestValue>,
  drop_text: &'static str,
  _output: core::marker::PhantomData<fn() -> T>,
}

impl<T> Future for PendingDropPanics<T> {
  type Output = T;

  fn poll(
    self: core::pin::Pin<&mut Self>,
    _cx: &mut core::task::Context<'_>,
  ) -> core::task::Poll<Self::Output> {
    let this = self.get_mut();
    if let Some(sender) = this.sender.take() {
      this.office.book().waiting.insert(this.key.clone(), sender);
    }
    core::task::Poll::Pending
  }
}

impl<T> Drop for PendingDropPanics<T> {
  fn drop(&mut self) {
    self.office.book().dropped.push(self.key.clone());
    panic!("{}", self.drop_text);
  }
}

/// A subscription stream that waits forever once polled and panics when dropped, recording the
/// drop first.
struct PendingPanickingStream {
  office: Office,
  key: String,
  sender: Option<oneshot::Sender<TestValue>>,
  _receiver: oneshot::Receiver<TestValue>,
  drop_text: &'static str,
}

impl futures_util::Stream for PendingPanickingStream {
  type Item = Result<TestValue, FieldError<TestValue>>;

  fn poll_next(
    self: core::pin::Pin<&mut Self>,
    _cx: &mut core::task::Context<'_>,
  ) -> core::task::Poll<Option<Self::Item>> {
    let this = self.get_mut();
    if let Some(sender) = this.sender.take() {
      this.office.book().waiting.insert(this.key.clone(), sender);
    }
    core::task::Poll::Pending
  }
}

impl Drop for PendingPanickingStream {
  fn drop(&mut self) {
    self.office.book().dropped.push(self.key.clone());
    panic!("{}", self.drop_text);
  }
}

/// A subscription stream whose destructor panics when discarded.
struct PanickingStream;

impl futures_util::Stream for PanickingStream {
  type Item = Result<TestValue, FieldError<TestValue>>;

  fn poll_next(
    self: core::pin::Pin<&mut Self>,
    _cx: &mut core::task::Context<'_>,
  ) -> core::task::Poll<Option<Self::Item>> {
    core::task::Poll::Ready(None)
  }
}

impl Drop for PanickingStream {
  fn drop(&mut self) {
    panic!("a secret in stream drop");
  }
}

/// A panic payload whose destructor also panics when dropped.
struct PanickingPayload;

impl Drop for PanickingPayload {
  fn drop(&mut self) {
    panic!("a secret in panic payload drop");
  }
}

/// An error whose extensions say its number.
fn error(message: &str) -> FieldError<TestValue> {
  let mut extensions = Extensions::new(&Limits::new());
  extensions.insert("code", TestValue::Int(7)).unwrap();
  FieldError::new(message).with_extensions(extensions)
}

type Cx<'c> = FieldCx<'c, Bytes, TestSpace, RequestContext<TestApp>>;

impl AsyncHandler<TestApp> for Office {
  fn begin(&self, _: &RequestContext<TestApp>, uploads: &Uploads) -> (TestSpace, TestValue) {
    self.book().begun += 1;
    if self.book().panics_at_begin {
      panic!("a beginning that panics");
    }
    let space = TestSpace {
      uploads: uploads.clone(),
    };
    (space, TestValue::Null)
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
      "ticks" | "breaks" | "pends" => field.parent_value().clone(),
      "upload" => {
        let number = upload(field);
        let handle = cx.space().uploads.get(number).unwrap();
        return Answer::Later(self.read(number, handle));
      }
      "login" => return self.login(cx),
      "must" => return Answer::Now(Err(FieldError::new("must"))),
      "panics" => return Answer::Later(Box::pin(panics("a secret"))),
      "explodes" => panic!("a field that panics in the call"),
      "drop_panics" => {
        return Answer::Later(Box::pin(DropPanics {
          value: Some(Ok(TestValue::Text("ok".to_owned()))),
          poll_text: None,
          drop_text: "a secret in field drop",
        }));
      }
      "poll_and_drop_panics" => {
        return Answer::Later(Box::pin(DropPanics {
          value: Some(Ok(TestValue::Text("ok".to_owned()))),
          poll_text: Some("a secret in field poll"),
          drop_text: "a secret in field drop",
        }));
      }
      "pending_drop_panics" => {
        let (sender, receiver) = oneshot::channel();
        return Answer::Later(Box::pin(PendingDropPanics {
          office: self.clone(),
          key: field.path().to_string(),
          sender: Some(sender),
          _receiver: receiver,
          drop_text: "a secret in cancelled field drop",
          _output: core::marker::PhantomData,
        }));
      }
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
      "bursts" => panic!("a source that panics in the call"),
      "drop_panics" => {
        let stream: super::reactor::SourceStream<TestValue> =
          Box::pin(iter([Ok(TestValue::Int(1))]));
        SourceAnswer::Later(Box::pin(DropPanics {
          value: Some(Ok(stream)),
          poll_text: None,
          drop_text: "a secret in source drop",
        }))
      }
      "poll_and_drop_panics" => {
        let stream: super::reactor::SourceStream<TestValue> =
          Box::pin(iter([Ok(TestValue::Int(1))]));
        SourceAnswer::Later(Box::pin(DropPanics {
          value: Some(Ok(stream)),
          poll_text: Some("a secret in source poll"),
          drop_text: "a secret in source drop",
        }))
      }
      "output_and_drop_panics" => {
        let stream: super::reactor::SourceStream<TestValue> = Box::pin(PanickingStream);
        SourceAnswer::Later(Box::pin(DropPanics {
          value: Some(Ok(stream)),
          poll_text: None,
          drop_text: "a secret in source drop",
        }))
      }
      "stream_drop_panics" => SourceAnswer::Now(Ok(Box::pin(PanickingStream))),
      "pending_drop_panics" => {
        let (sender, receiver) = oneshot::channel();
        SourceAnswer::Now(Ok(Box::pin(PendingPanickingStream {
          office: self.clone(),
          key: "pending_drop_panics".to_owned(),
          sender: Some(sender),
          _receiver: receiver,
          drop_text: "a secret in cancelled stream drop",
        })))
      }
      // One event, when the row says so.
      "pends" => {
        let held = self.held("pends".to_owned());
        SourceAnswer::Now(Ok(Box::pin(once(async { Ok(held.await) }))))
      }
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
    request: AuthRequest,
  ) -> BoxFuture<'static, Result<Authorized<Member>, Denial>> {
    let AuthRequest {
      connection,
      ticket,
      input,
      ..
    } = request;
    let (AuthInput::Http { credential, .. } | AuthInput::WsInit { credential, .. }) = input else {
      return Box::pin(ready(Err(Denial::Forbidden)));
    };
    let credential = credential.map_or_else(String::new, |octets| {
      String::from_utf8(octets.into_vec()).unwrap()
    });
    let authorized = Ok(Authorized::new(Member::named(&credential)));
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
      Auth::DropPanics => Box::pin(DropPanics {
        value: Some(authorized),
        poll_text: None,
        drop_text: "a secret in auth drop",
      }),
      Auth::PollAndDropPanics => Box::pin(DropPanics {
        value: Some(authorized),
        poll_text: Some("a secret in auth poll"),
        drop_text: "a secret in auth drop",
      }),
      Auth::PayloadPanics => Box::pin(core::future::poll_fn(|_| {
        std::panic::panic_any(PanickingPayload)
      })),
      Auth::Revokes(revoker) => Box::pin(async move {
        revoker.revoke(connection, ticket, "withdrawn");
        authorized
      }),
    }
  }

  fn open_download(
    &self,
    _: ConnectionId,
    request: DownloadRequest<TestApp>,
  ) -> BoxFuture<'static, Result<Download, DownloadError>> {
    let who = request.principal.name;
    let target = request.target.to_string();
    let opens = self.book().downloads.get(&target).cloned();
    let Some(opens) = opens else {
      return Box::pin(ready(Err(DownloadError::NotFound)));
    };
    let gate = opens.waits.then(|| self.held(format!("open{who}")));
    let office = self.clone();
    Box::pin(async move {
      if let Some(gate) = gate {
        gate.await;
      }
      office.book().opened.push((target, who));
      let source = match opens.source {
        OpensAs::Panics => panic!("an opening that panics"),
        OpensAs::File(path) => DownloadSource::File(File::open(path).unwrap()),
        source => DownloadSource::Pull(Box::new(Pulls {
          source,
          _guard: Guard {
            office,
            key: "source".to_owned(),
            is_given: false,
          },
        })),
      };
      let representation = Representation::new("text/plain", opens.body).with_seekable(true);
      Ok(Download::new(representation, source))
    })
  }

  fn event(&self, event: ServerEvent<'_>) {
    let told = match event {
      ServerEvent::Connection {
        connection, event, ..
      } => Told::Notice(connection, *event),
      ServerEvent::Closed { connection, .. } => Told::Closed(connection),
      ServerEvent::Refused { answered, .. } => Told::Refused { answered },
      ServerEvent::AcceptFailed { error, .. } => Told::AcceptFailed(error.raw_os_error()),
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
