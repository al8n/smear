#![cfg(feature = "tokio")]

use core::{
  fmt,
  future::Future,
  num::{NonZeroU32, NonZeroU64},
  pin::Pin,
  sync::atomic::{AtomicBool, AtomicU32, Ordering},
  task::{Context, Poll},
  time::Duration,
};
use std::{
  fs::{self, File, OpenOptions},
  io::{Read as _, Write as _},
  net::SocketAddr,
  path::{Path, PathBuf},
  sync::{Arc, Mutex, mpsc as std_mpsc},
  thread,
};

use futures_channel::oneshot;
use futures_util::future::ready;
use graphql_http_proto::{
  App, ClassConfig, LimitKind, Principal, RoutePath, SchemaClass, SchemaSet, WriteLeaf,
};
use graphql_proto::{
  ArgumentSourceRef, FieldRequest, Leaf, Owned, SourceField,
  coerce::{Build, Input, InputKind, Literal, Refusal},
  json::{Error as JsonError, Json},
  session::{FieldCx, FieldError, Space},
};
use smear_compiler::schema::Schema;
use smear_parser::graphql::Syntactic;
use smear_reactor::{
  Answer, AsyncHandler, AuthInput, AuthRequest, Authorized, Body, BoxFuture, Bytes, ConnectionId,
  Denial, Download, DownloadError, DownloadRequest, DownloadSource, Event, Options, Representation,
  RequestContext, Server, ServerEvent, SourceAnswer, Ticket, Uploads, shutdown,
};
use tokio::{
  io::{AsyncReadExt as _, AsyncWriteExt as _},
  net::{TcpListener, TcpStream},
  time::{sleep, timeout},
};

const SDL: &str = "scalar Upload \
                   type Query { hello: String slow: String upload(file: Upload!): String }";

enum ReactorApp {}

impl App for ReactorApp {
  type Value = Val;
  type Space = ReactorSpace;
  type Principal = User;
  type Peer = SocketAddr;
}

#[derive(Clone)]
struct User {
  class: SchemaClass,
}

impl Principal for User {
  fn class(&self) -> SchemaClass {
    self.class
  }

  fn share_key(&self) -> &[u8] {
    b"shared-principal"
  }
}

#[derive(Clone, Debug, PartialEq)]
enum Val {
  Null,
  Text(String),
  Upload(u32),
}

#[derive(Default)]
struct ReactorSpace;

impl Build for ReactorSpace {
  type Value = Val;

  fn null(&mut self) -> Val {
    Val::Null
  }

  fn int(&mut self, _: i32) -> Val {
    Val::Null
  }

  fn float(&mut self, _: f64) -> Val {
    Val::Null
  }

  fn string(&mut self, v: &str) -> Val {
    Val::Text(v.to_owned())
  }

  fn boolean(&mut self, _: bool) -> Val {
    Val::Null
  }

  fn enum_value(&mut self, v: &str) -> Val {
    Val::Text(v.to_owned())
  }

  fn list(&mut self, _: Vec<Val>) -> Val {
    Val::Null
  }

  fn object(&mut self, _: Vec<(&str, Val)>) -> Val {
    Val::Null
  }

  fn custom_scalar(&mut self, _: &str, value: &impl Input) -> Result<Val, Refusal> {
    match value.kind() {
      InputKind::Opaque(id) => Ok(Val::Upload(id)),
      _ => Err(Refusal::new("unsupported")),
    }
  }

  fn custom_scalar_literal(&mut self, _: &str, _: &impl Literal) -> Result<Val, Refusal> {
    Err(Refusal::new("unsupported"))
  }
}

impl Space for ReactorSpace {
  fn is_null(&self, value: &Val) -> bool {
    *value == Val::Null
  }

  fn as_bool(&self, _: &Val) -> Option<bool> {
    None
  }

  fn as_str<'a>(&'a self, value: &'a Val) -> Option<&'a str> {
    match value {
      Val::Text(s) => Some(s),
      _ => None,
    }
  }

  fn list_len(&self, _: &Val) -> Option<usize> {
    None
  }

  fn list_item(&mut self, _: &Val, _: usize) -> Val {
    Val::Null
  }

  fn type_name<'a>(&'a self, _: &'a Val) -> Option<&'a str> {
    None
  }

  fn coerce_leaf(&mut self, value: Val, _: Leaf<'_>) -> Option<Val> {
    Some(value)
  }
}

impl WriteLeaf for ReactorSpace {
  fn write_leaf<W: fmt::Write>(&self, value: &Val, json: &mut Json<W>) -> Result<(), JsonError> {
    match value {
      Val::Null => json.null(),
      Val::Text(s) => json.string(s),
      Val::Upload(_) => json.null(),
    }
  }
}

fn make_schemas() -> (Arc<SchemaSet>, SchemaClass) {
  let parsed = Syntactic::new()
    .type_system_document(SDL, &mut ())
    .expect("SDL parses");
  let schema = Arc::new(Schema::build(parsed.document()).expect("SDL builds"));
  let mut set = SchemaSet::new();
  let class = set.insert(ClassConfig::new(schema));
  (Arc::new(set), class)
}

struct TempDir {
  path: PathBuf,
}

impl TempDir {
  fn new(label: &str) -> Self {
    static NEXT: AtomicU32 = AtomicU32::new(0);
    let id = NEXT.fetch_add(1, Ordering::Relaxed);
    let path = std::env::temp_dir().join(format!(
      "smear-evidence-{label}-{}-{id}",
      std::process::id()
    ));
    fs::create_dir_all(&path).expect("create temp dir");
    Self { path }
  }

  fn path(&self) -> &Path {
    &self.path
  }
}

impl Drop for TempDir {
  fn drop(&mut self) {
    #[cfg(unix)]
    {
      use std::os::unix::fs::PermissionsExt as _;
      if let Ok(entries) = fs::read_dir(&self.path) {
        for entry in entries.flatten() {
          let _ = fs::set_permissions(entry.path(), fs::Permissions::from_mode(0o700));
        }
      }
      let _ = fs::set_permissions(&self.path, fs::Permissions::from_mode(0o700));
    }
    let _ = fs::remove_dir_all(&self.path);
  }
}

// ---------------------------------------------------------------------------
// Finding #2 (medium): on a late pass, `Conn::poll_read` reads at most one
// 16 KiB `InputBuffer::INITIAL_ALLOC_CAP` chunk before `Connection::handle_read`
// fires `Timer::RequestRate`, rejecting a fully-delivered body with 408.
// ---------------------------------------------------------------------------

struct RateHandler {
  class: SchemaClass,
  auth_done: Arc<AtomicBool>,
  rate_limit_hit: Arc<AtomicBool>,
}

impl AsyncHandler<ReactorApp> for RateHandler {
  fn begin(&self, _: &RequestContext<ReactorApp>, _: &Uploads) -> (ReactorSpace, Val) {
    (ReactorSpace, Val::Null)
  }

  fn field(
    &self,
    _: &mut FieldCx<'_, Bytes, ReactorSpace, RequestContext<ReactorApp>>,
    _: &FieldRequest<'_, 'static, Bytes, Val, Owned<Bytes>>,
  ) -> Answer<Val> {
    Answer::Now(Ok(Val::Text("world".to_owned())))
  }

  fn source(
    &self,
    _: &mut FieldCx<'_, Bytes, ReactorSpace, RequestContext<ReactorApp>>,
    _: &SourceField<'_, 'static, Bytes, Val, Owned<Bytes>>,
  ) -> SourceAnswer<Val> {
    SourceAnswer::Now(Err(FieldError::new("unused")))
  }

  fn authenticate(&self, _: AuthRequest) -> BoxFuture<'static, Result<Authorized<User>, Denial>> {
    self.auth_done.store(true, Ordering::SeqCst);
    Box::pin(ready(Ok(Authorized::new(User { class: self.class }))))
  }

  fn event(&self, event: ServerEvent<'_>) {
    if let ServerEvent::Connection {
      event: Event::LimitHit {
        limit: LimitKind::RequestRate,
        ..
      },
      ..
    } = event
    {
      self.rate_limit_hit.store(true, Ordering::SeqCst);
    }
  }
}

#[test]
fn evidence_http_02_late_read_pass_trips_request_rate_before_draining_socket() {
  let rt = tokio::runtime::Builder::new_multi_thread()
    .worker_threads(1)
    .enable_all()
    .build()
    .expect("1-worker runtime");

  let (status_line, saw_rate_limit, body_written_ms) = rt.block_on(async {
    let (schemas, class) = make_schemas();
    let auth_done = Arc::new(AtomicBool::new(false));
    let rate_limit_hit = Arc::new(AtomicBool::new(false));

    // Scaled equivalent of default 30s * 1 KiB/s = 30,720 B > 16,384 B initial read buffer:
    // 200ms * 150,000 B/s = 30,000 B required in one window.
    let machine = graphql_http_proto::Options::new()
      .with_rate_window(Duration::from_millis(200))
      .with_min_request_rate(NonZeroU32::new(150_000).unwrap())
      .with_body_idle_timeout(Duration::from_millis(200))
      .with_header_timeout(Duration::from_secs(10))
      .with_idle_timeout(Duration::from_secs(10));
    let options = Options::new().with_machine(machine).resolve().unwrap();

    let listener = TcpListener::bind("127.0.0.1:0").await.unwrap();
    let addr = listener.local_addr().unwrap();
    let server = Server::new(
      options,
      schemas,
      RateHandler {
        class,
        auth_done: Arc::clone(&auth_done),
        rate_limit_hit: Arc::clone(&rate_limit_hit),
      },
    );
    let (trigger, shutdown_rx) = shutdown();
    let serves = tokio::spawn(server.serve(
      agnostic_net::tokio::TcpListener::from(listener),
      shutdown_rx,
    ));

    // Build a valid 40,960-byte JSON GraphQL body (> 30,000 B required, > 16,384 B initial cap).
    let prefix = br#"{"query":"{ hello }"}"#;
    let total_body_len = 40_960usize;
    let mut body = Vec::with_capacity(total_body_len);
    body.extend_from_slice(&prefix[..prefix.len() - 1]);
    body.resize(total_body_len - 1, b' ');
    body.push(b'}');
    assert_eq!(body.len(), total_body_len);

    let (send_body_tx, send_body_rx) = std_mpsc::channel::<()>();
    let client_thread = thread::spawn(move || {
      let mut stream = std::net::TcpStream::connect(addr).expect("connect");
      stream.set_nodelay(true).unwrap();
      stream
        .set_read_timeout(Some(Duration::from_secs(10)))
        .unwrap();
      let head = format!(
        "POST /graphql HTTP/1.1\r\nHost: x\r\nContent-Type: application/json\r\n\
         Content-Length: {total_body_len}\r\nConnection: close\r\n\r\n"
      );
      stream.write_all(head.as_bytes()).expect("write head");
      stream.flush().unwrap();

      send_body_rx.recv().expect("signal to send body");
      let started = std::time::Instant::now();
      stream.write_all(&body).expect("write full 40 KiB body");
      stream.flush().unwrap();
      let write_ms = started.elapsed().as_millis();

      let mut resp = Vec::new();
      let _ = stream.read_to_end(&mut resp);
      let resp_text = String::from_utf8_lossy(&resp).into_owned();
      let status = resp_text.lines().next().unwrap_or("").to_owned();
      (status, write_ms)
    });

    // Wait until authenticate completed and the connection entered Stage::Reading with RequestRate armed.
    timeout(Duration::from_secs(5), async {
      while !auth_done.load(Ordering::SeqCst) {
        sleep(Duration::from_millis(2)).await;
      }
      sleep(Duration::from_millis(25)).await;
    })
    .await
    .expect("auth completed");

    // Stall the single Tokio worker thread past the 200ms rate window while the OS thread
    // writes the entire 40,960-byte body immediately at ~25ms.
    let stall_task = tokio::spawn(async move {
      send_body_tx.send(()).expect("trigger client body write");
      thread::sleep(Duration::from_millis(260));
    });
    stall_task.await.unwrap();

    let (status_line, write_ms) =
      tokio::task::spawn_blocking(move || client_thread.join().unwrap())
        .await
        .unwrap();

    trigger.trigger(Duration::ZERO);
    let _ = timeout(Duration::from_secs(5), serves).await;

    (status_line, rate_limit_hit.load(Ordering::SeqCst), write_ms)
  });

  eprintln!(
    "EVIDENCE http#2: 40960B body written in {body_written_ms}ms before 200ms window expired, \
     single worker paused 260ms => response_status={status_line:?}, \
     saw_request_rate_limit={saw_rate_limit} \
     (expected HTTP/1.1 200 OK and saw_request_rate_limit=false)"
  );

  assert!(
    status_line.starts_with("HTTP/1.1 200 OK") && !saw_rate_limit,
    "late read pass rejected full 40 KiB body with {status_line:?} \
     (saw_request_rate_limit={saw_rate_limit})"
  );
}

// ---------------------------------------------------------------------------
// Finding #4 (medium): revoking an open HTTP GET `Asked` question leaves the
// auth task running; when it later panics, untagged `Done::Broken` resets the
// keep-alive connection and kills an unrelated second request.
// ---------------------------------------------------------------------------

struct RevokePanicState {
  first_asked: Mutex<Option<oneshot::Sender<(ConnectionId, Ticket)>>>,
  first_panic_gate: Mutex<Option<oneshot::Receiver<()>>>,
  second_in_resolver: Mutex<Option<oneshot::Sender<()>>>,
  second_resolver_gate: Mutex<Option<oneshot::Receiver<()>>>,
  conn_closed: AtomicBool,
}

struct RevokePanicHandler {
  class: SchemaClass,
  state: Arc<RevokePanicState>,
}

impl AsyncHandler<ReactorApp> for RevokePanicHandler {
  fn begin(&self, _: &RequestContext<ReactorApp>, _: &Uploads) -> (ReactorSpace, Val) {
    (ReactorSpace, Val::Null)
  }

  fn field(
    &self,
    _: &mut FieldCx<'_, Bytes, ReactorSpace, RequestContext<ReactorApp>>,
    field: &FieldRequest<'_, 'static, Bytes, Val, Owned<Bytes>>,
  ) -> Answer<Val> {
    if field.name() == "slow" {
      if let Some(tx) = self.state.second_in_resolver.lock().unwrap().take() {
        let _ = tx.send(());
      }
      let rx = self.state.second_resolver_gate.lock().unwrap().take();
      return Answer::Later(Box::pin(async move {
        if let Some(rx) = rx {
          let _ = rx.await;
        }
        Ok(Val::Text("survived".to_owned()))
      }));
    }
    Answer::Now(Ok(Val::Text("world".to_owned())))
  }

  fn source(
    &self,
    _: &mut FieldCx<'_, Bytes, ReactorSpace, RequestContext<ReactorApp>>,
    _: &SourceField<'_, 'static, Bytes, Val, Owned<Bytes>>,
  ) -> SourceAnswer<Val> {
    SourceAnswer::Now(Err(FieldError::new("unused")))
  }

  fn authenticate(
    &self,
    request: AuthRequest,
  ) -> BoxFuture<'static, Result<Authorized<User>, Denial>> {
    let cred = match &request.input {
      AuthInput::Http { credential, .. } => credential
        .as_deref()
        .map(|b| String::from_utf8_lossy(b).into_owned())
        .unwrap_or_default(),
      _ => String::new(),
    };
    if cred == "req1" {
      if let Some(tx) = self.state.first_asked.lock().unwrap().take() {
        let _ = tx.send((request.connection, request.ticket));
      }
      let gate = self.state.first_panic_gate.lock().unwrap().take();
      return Box::pin(async move {
        if let Some(gate) = gate {
          let _ = gate.await;
        }
        panic!("stale revoked req1 auth panicked");
      });
    }
    Box::pin(ready(Ok(Authorized::new(User { class: self.class }))))
  }

  fn event(&self, event: ServerEvent<'_>) {
    if matches!(event, ServerEvent::Closed { .. }) {
      self.state.conn_closed.store(true, Ordering::SeqCst);
    }
  }
}

#[tokio::test(flavor = "multi_thread", worker_threads = 2)]
async fn evidence_http_04_revoked_auth_panic_kills_subsequent_keepalive_request() {
  let (schemas, class) = make_schemas();
  let (first_asked_tx, first_asked_rx) = oneshot::channel();
  let (first_panic_tx, first_panic_rx) = oneshot::channel();
  let (second_in_tx, second_in_rx) = oneshot::channel();
  let (second_release_tx, second_release_rx) = oneshot::channel();

  let state = Arc::new(RevokePanicState {
    first_asked: Mutex::new(Some(first_asked_tx)),
    first_panic_gate: Mutex::new(Some(first_panic_rx)),
    second_in_resolver: Mutex::new(Some(second_in_tx)),
    second_resolver_gate: Mutex::new(Some(second_release_rx)),
    conn_closed: AtomicBool::new(false),
  });

  let listener = TcpListener::bind("127.0.0.1:0").await.unwrap();
  let addr = listener.local_addr().unwrap();
  let options = Options::new().resolve().unwrap();
  let server = Server::new(
    options,
    schemas,
    RevokePanicHandler {
      class,
      state: Arc::clone(&state),
    },
  );
  let revoker = server.revoker();
  let (trigger, shutdown_rx) = shutdown();
  let serves = tokio::spawn(server.serve(
    agnostic_net::tokio::TcpListener::from(listener),
    shutdown_rx,
  ));

  let mut client = TcpStream::connect(addr).await.unwrap();

  // Request 1: body-less HTTP/1.1 GET so revocation answers 403 and keeps connection open.
  client
    .write_all(
      b"GET /graphql?query=%7B%20hello%20%7D HTTP/1.1\r\nHost: x\r\nAuthorization: req1\r\n\r\n",
    )
    .await
    .unwrap();

  let (conn_id, ticket1) = timeout(Duration::from_secs(5), first_asked_rx)
    .await
    .expect("req1 asked")
    .unwrap();
  revoker.revoke(conn_id, ticket1, "revoked");

  // Read full 403 Forbidden head (Content-Length: 0).
  let mut resp1 = Vec::new();
  timeout(Duration::from_secs(5), async {
    while !resp1.windows(4).any(|w| w == b"\r\n\r\n") {
      resp1.push(client.read_u8().await.unwrap());
    }
  })
  .await
  .expect("403 response for req1");
  let resp1_text = String::from_utf8(resp1).unwrap();
  let req1_status = resp1_text.lines().next().unwrap_or("").to_owned();
  assert!(req1_status.starts_with("HTTP/1.1 403 "), "{resp1_text}");

  // Request 2 on the SAME keep-alive connection.
  let body2 = r#"{"query":"{ slow }"}"#;
  let req2 = format!(
    "POST /graphql HTTP/1.1\r\nHost: x\r\nContent-Type: application/json\r\n\
     Authorization: req2\r\nContent-Length: {}\r\n\r\n{body2}",
    body2.len()
  );
  client.write_all(req2.as_bytes()).await.unwrap();

  // Wait until Request 2 is authenticated and executing in its resolver.
  timeout(Duration::from_secs(5), second_in_rx)
    .await
    .expect("req2 entered resolver")
    .unwrap();

  // Now let Request 1's stale, already-revoked authenticate task panic.
  let _ = first_panic_tx.send(());
  sleep(Duration::from_millis(100)).await;
  let closed_after_panic = state.conn_closed.load(Ordering::SeqCst);

  // Release Request 2's resolver and see what Request 2 got.
  let _ = second_release_tx.send(());
  let mut resp2_buf = Vec::new();
  let read_res = timeout(Duration::from_secs(2), async {
    let mut tmp = [0u8; 512];
    loop {
      match client.read(&mut tmp).await {
        Ok(0) => break,
        Ok(n) => {
          resp2_buf.extend_from_slice(&tmp[..n]);
          if resp2_buf.windows(8).any(|w| w == b"survived") {
            break;
          }
        }
        Err(_) => break,
      }
    }
  })
  .await;
  let _ = read_res;
  let resp2_text = String::from_utf8_lossy(&resp2_buf).into_owned();
  let req2_status = resp2_text.lines().next().unwrap_or("").to_owned();

  trigger.trigger(Duration::ZERO);
  let _ = timeout(Duration::from_secs(5), serves).await;

  eprintln!(
    "EVIDENCE http#4: req1_status={req1_status:?}, conn_closed_after_stale_auth_panic={closed_after_panic}, \
     req2_status={req2_status:?}, req2_body_len={} \
     (expected req2 HTTP/1.1 200 OK and conn_closed_after_stale_auth_panic=false)",
    resp2_buf.len()
  );

  assert!(
    req2_status.starts_with("HTTP/1.1 200 OK") && !closed_after_panic,
    "panic in revoked req1 authenticate task killed keep-alive connection and aborted req2 \
     (conn_closed={closed_after_panic}, req2_status={req2_status:?})"
  );
}

// ---------------------------------------------------------------------------
// Finding #5 (medium): `Server::serve` returns on shutdown while a queued
// `SpliceCopy` blocking job still holds the download `File` (and `Permit`).
// ---------------------------------------------------------------------------

struct SpliceHandler {
  class: SchemaClass,
  file_path: PathBuf,
  file_len: u64,
}

impl AsyncHandler<ReactorApp> for SpliceHandler {
  fn begin(&self, _: &RequestContext<ReactorApp>, _: &Uploads) -> (ReactorSpace, Val) {
    (ReactorSpace, Val::Null)
  }

  fn field(
    &self,
    _: &mut FieldCx<'_, Bytes, ReactorSpace, RequestContext<ReactorApp>>,
    _: &FieldRequest<'_, 'static, Bytes, Val, Owned<Bytes>>,
  ) -> Answer<Val> {
    Answer::Now(Ok(Val::Null))
  }

  fn source(
    &self,
    _: &mut FieldCx<'_, Bytes, ReactorSpace, RequestContext<ReactorApp>>,
    _: &SourceField<'_, 'static, Bytes, Val, Owned<Bytes>>,
  ) -> SourceAnswer<Val> {
    SourceAnswer::Now(Err(FieldError::new("unused")))
  }

  fn authenticate(&self, _: AuthRequest) -> BoxFuture<'static, Result<Authorized<User>, Denial>> {
    Box::pin(ready(Ok(Authorized::new(User { class: self.class }))))
  }

  fn open_download(
    &self,
    _: ConnectionId,
    _: DownloadRequest<ReactorApp>,
  ) -> BoxFuture<'static, Result<Download, DownloadError>> {
    let path = self.file_path.clone();
    let len = self.file_len;
    Box::pin(async move {
      let file = File::open(&path).map_err(|_| DownloadError::Failed)?;
      file.lock_shared().map_err(|_| DownloadError::Failed)?;
      let repr = Representation::new("application/octet-stream", Body::splice(len));
      Ok(Download::new(repr, DownloadSource::File(file)))
    })
  }
}

#[test]
fn evidence_http_05_shutdown_returns_while_splice_blocking_job_holds_file() {
  let rt = tokio::runtime::Builder::new_multi_thread()
    .worker_threads(2)
    .max_blocking_threads(1)
    .enable_all()
    .build()
    .expect("runtime with 1 blocking thread");

  let temp = TempDir::new("splice");
  let file_path = temp.path().join("payload.bin");
  fs::write(&file_path, vec![b'z'; 4_096]).unwrap();

  let (locked_immediately_after_serve, locked_after_unblock) = rt.block_on(async {
    let (schemas, class) = make_schemas();
    let machine = graphql_http_proto::Options::new()
      .with_max_uploads(0)
      .with_download_prefix(RoutePath::new("/files").unwrap());
    let options = Options::new().with_machine(machine).resolve().unwrap();

    let listener = TcpListener::bind("127.0.0.1:0").await.unwrap();
    let addr = listener.local_addr().unwrap();
    let server = Server::new(
      options,
      schemas,
      SpliceHandler {
        class,
        file_path: file_path.clone(),
        file_len: 4_096,
      },
    );
    let (trigger, shutdown_rx) = shutdown();
    let serves = tokio::spawn(server.serve(
      agnostic_net::tokio::TcpListener::from(listener),
      shutdown_rx,
    ));

    // Occupy the sole blocking thread before starting the splice download.
    let (blocker_started_tx, blocker_started_rx) = oneshot::channel::<()>();
    let (blocker_release_tx, blocker_release_rx) = std_mpsc::channel::<()>();
    let blocker = tokio::task::spawn_blocking(move || {
      let _ = blocker_started_tx.send(());
      let _ = blocker_release_rx.recv();
    });
    blocker_started_rx.await.unwrap();

    let mut client = TcpStream::connect(addr).await.unwrap();
    client
      .write_all(b"GET /files/a HTTP/1.1\r\nHost: x\r\n\r\n")
      .await
      .unwrap();

    // Wait for the 200 OK head, then allow Conn to call poll_splice and queue the blocking read.
    let mut head = Vec::new();
    timeout(Duration::from_secs(5), async {
      while !head.windows(4).any(|w| w == b"\r\n\r\n") {
        head.push(client.read_u8().await.unwrap());
      }
    })
    .await
    .expect("download 200 OK head");
    assert!(
      String::from_utf8_lossy(&head).starts_with("HTTP/1.1 200 OK\r\n"),
      "{}",
      String::from_utf8_lossy(&head)
    );
    sleep(Duration::from_millis(50)).await;

    // Trigger immediate shutdown while the blocking pool is still occupied by `blocker`.
    trigger.trigger(Duration::ZERO);
    let serve_result = timeout(Duration::from_secs(5), serves)
      .await
      .expect("serve returned while blocking job still queued")
      .unwrap();
    serve_result.unwrap();

    // Probe whether `File` (holding its shared lock) is still alive after `serve()` returned.
    let probe = OpenOptions::new()
      .read(true)
      .write(true)
      .open(&file_path)
      .unwrap();
    let immediate = probe.try_lock();
    if immediate.is_ok() {
      let _ = probe.unlock();
    }

    // Release the blocker so the queued SpliceCopy closure runs and drops its Arc<File>.
    let _ = blocker_release_tx.send(());
    blocker.await.unwrap();

    let after_unblock = timeout(Duration::from_secs(5), async {
      loop {
        match probe.try_lock() {
          Ok(()) => {
            let _ = probe.unlock();
            break Ok(());
          }
          Err(_) => sleep(Duration::from_millis(10)).await,
        }
      }
    })
    .await
    .unwrap_or(Err(()));

    (immediate.is_err(), after_unblock.is_ok())
  });

  eprintln!(
    "EVIDENCE http#5: serve() returned while splice blocking job queued; \
     file_still_locked_immediately_after_serve={locked_immediately_after_serve}, \
     lock_released_after_unblocking_pool={locked_after_unblock} \
     (expected serve() to wait until splice job drops File, so locked_immediately=false)"
  );

  assert!(
    !locked_immediately_after_serve,
    "Server::serve returned while queued SpliceCopy blocking job still held the download File"
  );
}

// ---------------------------------------------------------------------------
// Finding #6 (medium): if an `Answer::Later` future returns `Poll::Ready` and
// then panics inside `Drop`, `caught` lets the task unwind without sending
// `Done::Resolved`, stranding the HTTP request indefinitely.
// ---------------------------------------------------------------------------

struct PanicOnDropFuture;

impl Future for PanicOnDropFuture {
  type Output = Result<Val, FieldError<Val>>;

  fn poll(self: Pin<&mut Self>, _: &mut Context<'_>) -> Poll<Self::Output> {
    Poll::Ready(Ok(Val::Text("done".to_owned())))
  }
}

impl Drop for PanicOnDropFuture {
  fn drop(&mut self) {
    panic!("Answer::Later future panicked in Drop after Ready");
  }
}

struct DropPanicHandler {
  class: SchemaClass,
}

impl AsyncHandler<ReactorApp> for DropPanicHandler {
  fn begin(&self, _: &RequestContext<ReactorApp>, _: &Uploads) -> (ReactorSpace, Val) {
    (ReactorSpace, Val::Null)
  }

  fn field(
    &self,
    _: &mut FieldCx<'_, Bytes, ReactorSpace, RequestContext<ReactorApp>>,
    _: &FieldRequest<'_, 'static, Bytes, Val, Owned<Bytes>>,
  ) -> Answer<Val> {
    Answer::Later(Box::pin(PanicOnDropFuture))
  }

  fn source(
    &self,
    _: &mut FieldCx<'_, Bytes, ReactorSpace, RequestContext<ReactorApp>>,
    _: &SourceField<'_, 'static, Bytes, Val, Owned<Bytes>>,
  ) -> SourceAnswer<Val> {
    SourceAnswer::Now(Err(FieldError::new("unused")))
  }

  fn authenticate(&self, _: AuthRequest) -> BoxFuture<'static, Result<Authorized<User>, Denial>> {
    Box::pin(ready(Ok(Authorized::new(User { class: self.class }))))
  }
}

#[tokio::test(flavor = "multi_thread", worker_threads = 2)]
async fn evidence_http_06_drop_panic_in_answer_later_strands_request() {
  let (schemas, class) = make_schemas();
  let listener = TcpListener::bind("127.0.0.1:0").await.unwrap();
  let addr = listener.local_addr().unwrap();
  let options = Options::new().resolve().unwrap();
  let server = Server::new(options, schemas, DropPanicHandler { class });
  let (trigger, shutdown_rx) = shutdown();
  let serves = tokio::spawn(server.serve(
    agnostic_net::tokio::TcpListener::from(listener),
    shutdown_rx,
  ));

  let mut client = TcpStream::connect(addr).await.unwrap();
  let body = r#"{"query":"{ hello }"}"#;
  let req = format!(
    "POST /graphql HTTP/1.1\r\nHost: x\r\nContent-Type: application/json\r\n\
     Content-Length: {}\r\nConnection: close\r\n\r\n{body}",
    body.len()
  );
  client.write_all(req.as_bytes()).await.unwrap();

  let mut buf = Vec::new();
  let response = timeout(Duration::from_secs(2), client.read_to_end(&mut buf))
    .await
    .ok()
    .and_then(|res| res.ok())
    .map(|_| String::from_utf8_lossy(&buf).into_owned());

  trigger.trigger(Duration::ZERO);
  let _ = timeout(Duration::from_secs(5), serves).await;

  eprintln!(
    "EVIDENCE http#6: HTTP request with Answer::Later Drop-panic => response_within_2s={response:?} \
     (expected HTTP/1.1 200 OK answer, not stranded timeout)"
  );

  assert!(
    response
      .as_deref()
      .is_some_and(|r| r.starts_with("HTTP/1.1 200 OK")),
    "HTTP request stranded indefinitely when Answer::Later future panicked in Drop \
     (response_within_2s={response:?})"
  );
}

// ---------------------------------------------------------------------------
// Finding #9 (medium): `SpoolFile::drop` ignores `fs::remove_file` failures
// while unconditionally refunding the ledger quota, allowing subsequent
// uploads to exceed `spool_share`/`spool_total` on disk and leaving the spool
// directory orphaned after shutdown.
// ---------------------------------------------------------------------------

#[cfg(unix)]
struct SpoolGateState {
  gates: Mutex<Vec<oneshot::Receiver<()>>>,
}

#[cfg(unix)]
struct SpoolHandler {
  class: SchemaClass,
  state: Arc<SpoolGateState>,
}

#[cfg(unix)]
impl AsyncHandler<ReactorApp> for SpoolHandler {
  fn begin(&self, _: &RequestContext<ReactorApp>, _: &Uploads) -> (ReactorSpace, Val) {
    (ReactorSpace, Val::Null)
  }

  fn field(
    &self,
    _: &mut FieldCx<'_, Bytes, ReactorSpace, RequestContext<ReactorApp>>,
    field: &FieldRequest<'_, 'static, Bytes, Val, Owned<Bytes>>,
  ) -> Answer<Val> {
    // Do not attach/read the upload until gated so `upload_wait_spool` spools it to disk.
    let _ = field.arguments().get(0).map(|arg| match arg.source() {
      ArgumentSourceRef::Variable(_) => (),
      _ => (),
    });
    let gate = self.state.gates.lock().unwrap().remove(0);
    Answer::Later(Box::pin(async move {
      let _ = gate.await;
      Ok(Val::Text("ok".to_owned()))
    }))
  }

  fn source(
    &self,
    _: &mut FieldCx<'_, Bytes, ReactorSpace, RequestContext<ReactorApp>>,
    _: &SourceField<'_, 'static, Bytes, Val, Owned<Bytes>>,
  ) -> SourceAnswer<Val> {
    SourceAnswer::Now(Err(FieldError::new("unused")))
  }

  fn authenticate(&self, _: AuthRequest) -> BoxFuture<'static, Result<Authorized<User>, Denial>> {
    Box::pin(ready(Ok(Authorized::new(User { class: self.class }))))
  }
}

#[cfg(unix)]
fn build_multipart_upload(payload: &[u8]) -> Vec<u8> {
  let ops = r#"{"query":"query ($f: Upload!) { upload(file: $f) }","variables":{"f":null}}"#;
  let map = r#"{"0":["variables.f"]}"#;
  let mut body = Vec::new();
  body.extend_from_slice(
    format!(
      "--b\r\nContent-Disposition: form-data; name=\"operations\"\r\n\r\n{ops}\r\n\
       --b\r\nContent-Disposition: form-data; name=\"map\"\r\n\r\n{map}\r\n\
       --b\r\nContent-Disposition: form-data; name=\"0\"; filename=\"a.bin\"\r\n\r\n"
    )
    .as_bytes(),
  );
  body.extend_from_slice(payload);
  body.extend_from_slice(b"\r\n--b--\r\n");

  let head = format!(
    "POST /graphql HTTP/1.1\r\nHost: x\r\n\
     Content-Type: multipart/form-data; boundary=b\r\n\
     GraphQL-Require-Preflight: 1\r\nContent-Length: {}\r\nConnection: close\r\n\r\n",
    body.len()
  );
  let mut req = head.into_bytes();
  req.extend_from_slice(&body);
  req
}

#[cfg(unix)]
fn dir_entries(path: &Path) -> Vec<PathBuf> {
  fs::read_dir(path)
    .expect("read_dir")
    .map(|e| e.unwrap().path())
    .collect()
}

#[cfg(unix)]
#[tokio::test(flavor = "multi_thread", worker_threads = 2)]
async fn evidence_http_09_spool_unlink_failure_refunds_quota_and_orphans_file() {
  use std::os::unix::fs::PermissionsExt as _;

  let parent = TempDir::new("spool-quota");
  let (schemas, class) = make_schemas();

  let quota: u64 = 4_096;
  let file_bytes: usize = 3_072;

  let (gate1_tx, gate1_rx) = oneshot::channel();
  let (gate2_tx, gate2_rx) = oneshot::channel();
  let state = Arc::new(SpoolGateState {
    gates: Mutex::new(vec![gate1_rx, gate2_rx]),
  });

  let machine = graphql_http_proto::Options::new()
    .with_upload_total_max(quota)
    .with_upload_wait_spool(Duration::from_millis(20));
  let options = Options::new()
    .with_machine(machine)
    .with_spool_total(NonZeroU64::new(quota).unwrap())
    .with_spool_share(NonZeroU64::new(quota).unwrap())
    .with_spool_dir(parent.path().to_owned())
    .resolve()
    .unwrap();

  let listener = TcpListener::bind("127.0.0.1:0").await.unwrap();
  let addr = listener.local_addr().unwrap();
  let server = Server::new(
    options,
    schemas,
    SpoolHandler {
      class,
      state: Arc::clone(&state),
    },
  );
  let (trigger, shutdown_rx) = shutdown();
  let serves = tokio::spawn(server.serve(
    agnostic_net::tokio::TcpListener::from(listener),
    shutdown_rx,
  ));

  // Wait for server to create its spool subdirectory.
  let spool_dir = timeout(Duration::from_secs(5), async {
    loop {
      let dirs = dir_entries(parent.path());
      if let Some(dir) = dirs.into_iter().next() {
        return dir;
      }
      sleep(Duration::from_millis(5)).await;
    }
  })
  .await
  .expect("spool dir created");

  // Upload 1 (3,072 bytes) spools while resolver holds gate 1.
  let upload_req = build_multipart_upload(&vec![b'A'; file_bytes]);
  let mut c1 = TcpStream::connect(addr).await.unwrap();
  c1.write_all(&upload_req).await.unwrap();

  let file1 = timeout(Duration::from_secs(5), async {
    loop {
      let files = dir_entries(&spool_dir);
      if let Some(f) = files.into_iter().next()
        && fs::metadata(&f).map_or(0, |m| m.len()) == file_bytes as u64
      {
        return f;
      }
      sleep(Duration::from_millis(10)).await;
    }
  })
  .await
  .expect("file1 spooled to disk");

  // Make spool_dir read+exec only (0o500) so `SpoolFile::drop`'s `remove_file` fails with EACCES.
  fs::set_permissions(&spool_dir, fs::Permissions::from_mode(0o500)).unwrap();

  // Finish request 1 so its spool is discarded and SpoolFile::drop runs.
  let _ = gate1_tx.send(());
  let mut r1 = Vec::new();
  timeout(Duration::from_secs(5), c1.read_to_end(&mut r1))
    .await
    .expect("req1 answered")
    .unwrap();
  drop(c1);
  // Allow background `spool::delete` blocking task to run `SpoolFile::drop`.
  sleep(Duration::from_millis(150)).await;

  // Restore 0o700 so a second upload can create a new file if the ledger refunded quota.
  fs::set_permissions(&spool_dir, fs::Permissions::from_mode(0o700)).unwrap();
  assert!(
    file1.exists(),
    "file1 should remain on disk after EACCES unlink (test requires non-root user)"
  );

  // Upload 2 (another 3,072 bytes for the same principal share).
  let mut c2 = TcpStream::connect(addr).await.unwrap();
  c2.write_all(&upload_req).await.unwrap();

  // Wait up to 500ms for file2 to spool (or fail quota check).
  let _ = timeout(Duration::from_millis(500), async {
    loop {
      let files = dir_entries(&spool_dir);
      if files.len() >= 2
        && files
          .iter()
          .all(|f| fs::metadata(f).map_or(0, |m| m.len()) == file_bytes as u64)
      {
        break;
      }
      sleep(Duration::from_millis(10)).await;
    }
  })
  .await;

  let files_now = dir_entries(&spool_dir);
  let total_disk_bytes: u64 = files_now
    .iter()
    .map(|f| fs::metadata(f).map_or(0, |m| m.len()))
    .sum();

  let _ = gate2_tx.send(());
  let mut r2 = Vec::new();
  let _ = timeout(Duration::from_secs(5), c2.read_to_end(&mut r2)).await;
  drop(c2);

  trigger.trigger(Duration::ZERO);
  let _ = timeout(Duration::from_secs(5), serves).await;

  let spool_dir_left = spool_dir.exists();

  eprintln!(
    "EVIDENCE http#9: spool_total=spool_share={quota}; after EACCES unlink failure on file1({file_bytes}B) \
     and second {file_bytes}B upload => files_on_disk={}, total_disk_bytes={total_disk_bytes}, \
     spool_dir_left_after_shutdown={spool_dir_left} \
     (expected total_disk_bytes <= {quota} and spool_dir_left_after_shutdown=false)",
    files_now.len()
  );

  assert!(
    total_disk_bytes <= quota && !spool_dir_left,
    "spool unlink failure refunded quota and orphaned file/directory \
     (files_on_disk={}, total_disk_bytes={total_disk_bytes} > quota={quota}, \
     spool_dir_left_after_shutdown={spool_dir_left})",
    files_now.len()
  );
}
