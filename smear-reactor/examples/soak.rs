//! A server and its load, for a run of half an hour that looks for what grows.
//!
//! ```text
//! cargo run --release -p smear-reactor --example soak -- serve 0
//! cargo run --release -p smear-reactor --example soak -- load <port> <connections> <seconds>
//! ```
//!
//! `serve` listens on `127.0.0.1`, says where on standard error, and runs until its standard input
//! ends. Then it shuts down with a grace of 10 s. Every client has one address, so its limit of
//! connections for one address is raised. It serves one file of 4 MiB under `/files`.
//!
//! `load` is a client that checks what it reads. It exits with 1 where it read a wrong answer, was
//! answered by nothing, or fewer than 95% of its connections were served. `soak/run.sh` runs both,
//! and watches the server's memory and descriptors.

use std::{
  collections::BTreeMap,
  error::Error,
  io::{self, Write as _},
  net::SocketAddr,
  num::NonZeroU32,
  path::PathBuf,
  sync::{
    Arc, Mutex,
    atomic::{AtomicU64, Ordering},
  },
  time::Duration,
};

use futures_util::{StreamExt as _, stream};
use smear_compiler::schema::Schema;
use smear_parser::graphql::{Syntactic, ast::InputValue};
use smear_reactor::{
  Answer, App, AsyncHandler, AuthRequest, Authorized, Body, BoxFuture, Bytes, ConnectionId, Denial,
  Download, DownloadError, DownloadRequest, DownloadSource, FieldCx, FieldError, FieldRequest,
  Options, Owned, Representation, RequestContext, Server, ServerEvent, SourceAnswer, SourceField,
  UploadError, UploadHandle, Uploads,
  agnostic_net::tokio::TcpListener,
  graphql_http_proto::{ClassConfig, Principal, RoutePath, SchemaClass, SchemaSet, WriteLeaf},
  graphql_proto::{
    ArgumentSourceRef, Arguments, Leaf,
    coerce::{Build, Input, InputKind, Literal, Refusal},
    json,
    session::Space,
  },
  shutdown,
};
use tokio::{
  io::{AsyncReadExt as _, AsyncWriteExt as _},
  net::TcpStream,
  time::{Instant, sleep, timeout},
};

const SDL: &str = "
scalar Upload
type Query { hello: String }
type Mutation {
  slow(ms: Int!): String
  # The length and the sum of the octets of each file, `b` read first.
  two(a: Upload!, b: Upload!): [String]
}
type Subscription {
  # The numbers from 1 to `to`, one every `ms` milliseconds.
  count(to: Int!, ms: Int!): Int
}
";

/// The length of the one file that is served.
const FILE: usize = 4 * 1024 * 1024;
/// The length of each file of a form.
const PART: usize = 1024 * 1024;
/// How long a client waits for any one thing.
const PATIENCE: Duration = Duration::from_secs(30);
/// How long it waits for the server to give up a connection that says nothing: beyond the
/// machine's `idle_timeout`.
const IDLE: Duration = Duration::from_secs(90);

#[tokio::main]
async fn main() -> Result<(), Box<dyn Error>> {
  let args: Vec<String> = std::env::args().skip(1).collect();
  let usage = "usage: soak serve <port> | soak load <port> <connections> <seconds>";
  match args.first().map(String::as_str) {
    Some("serve") => serve(args.get(1).ok_or(usage)?.parse()?).await,
    Some("load") => {
      let port = args.get(1).ok_or(usage)?.parse()?;
      let connections = args.get(2).ok_or(usage)?.parse()?;
      let seconds = args.get(3).ok_or(usage)?.parse()?;
      load(port, connections, Duration::from_secs(seconds)).await
    }
    _ => Err(usage.into()),
  }
}

// ── The server ──────────────────────────────────────────────────────────────────────────────

enum Soak {}

impl App for Soak {
  type Value = Value;
  type Space = Store;
  type Principal = Visitor;
  type Peer = SocketAddr;
}

#[derive(Clone, Debug)]
enum Value {
  Null,
  Int(i32),
  Text(String),
  List(Vec<Value>),
  /// A file that was not read yet, by its number in the variables.
  Upload(u32),
}

struct Store {
  uploads: Uploads,
}

impl Build for Store {
  type Value = Value;

  fn null(&mut self) -> Value {
    Value::Null
  }

  fn int(&mut self, v: i32) -> Value {
    Value::Int(v)
  }

  fn float(&mut self, _: f64) -> Value {
    Value::Null
  }

  fn string(&mut self, v: &str) -> Value {
    Value::Text(v.to_owned())
  }

  fn boolean(&mut self, _: bool) -> Value {
    Value::Null
  }

  fn enum_value(&mut self, name: &str) -> Value {
    Value::Text(name.to_owned())
  }

  fn list(&mut self, items: Vec<Value>) -> Value {
    Value::List(items)
  }

  fn object(&mut self, _: Vec<(&str, Value)>) -> Value {
    Value::Null
  }

  fn custom_scalar(&mut self, _: &str, input: &impl Input) -> Result<Value, Refusal> {
    match input.kind() {
      InputKind::Opaque(upload) => Ok(Value::Upload(upload)),
      _ => Err(Refusal::new("an `Upload` is a file of a multipart request")),
    }
  }

  fn custom_scalar_literal(&mut self, _: &str, _: &impl Literal) -> Result<Value, Refusal> {
    Err(Refusal::new("an `Upload` cannot be written out"))
  }
}

impl Space for Store {
  fn is_null(&self, value: &Value) -> bool {
    matches!(value, Value::Null)
  }

  fn as_bool(&self, _: &Value) -> Option<bool> {
    None
  }

  fn as_str<'a>(&'a self, value: &'a Value) -> Option<&'a str> {
    match value {
      Value::Text(text) => Some(text),
      _ => None,
    }
  }

  fn list_len(&self, value: &Value) -> Option<usize> {
    match value {
      Value::List(items) => Some(items.len()),
      _ => None,
    }
  }

  fn list_item(&mut self, value: &Value, index: usize) -> Value {
    match value {
      Value::List(items) => items.get(index).cloned().unwrap_or(Value::Null),
      _ => Value::Null,
    }
  }

  fn type_name<'a>(&'a self, _: &'a Value) -> Option<&'a str> {
    None
  }

  fn coerce_leaf(&mut self, value: Value, _: Leaf<'_>) -> Option<Value> {
    Some(value)
  }
}

impl WriteLeaf for Store {
  fn write_leaf<W: std::fmt::Write>(
    &self,
    value: &Value,
    json: &mut json::Json<W>,
  ) -> Result<(), json::Error> {
    match value {
      Value::Int(value) => json.int_leaf(i64::from(*value)),
      Value::Text(text) => json.string(text),
      Value::Null | Value::List(_) | Value::Upload(_) => json.null(),
    }
  }
}

#[derive(Clone)]
struct Visitor {
  class: SchemaClass,
}

impl Principal for Visitor {
  fn class(&self) -> SchemaClass {
    self.class
  }

  fn share_key(&self) -> &[u8] {
    b"visitor"
  }
}

struct Application {
  class: SchemaClass,
  file: PathBuf,
  refused: AtomicU64,
}

/// The `Int` that the argument `name` has, written out or in a variable.
fn int(arguments: Arguments<'_, Bytes, Value>, name: &str) -> i32 {
  let argument = arguments.iter().find(|argument| argument.name() == name);
  match argument.map(|argument| argument.source()) {
    Some(ArgumentSourceRef::Variable(variable)) => match variable.value() {
      Value::Int(value) => *value,
      _ => 0,
    },
    Some(ArgumentSourceRef::Literal(literal)) => match &*literal {
      InputValue::Int(value) => std::str::from_utf8(value.source())
        .ok()
        .and_then(|value| value.parse().ok())
        .unwrap_or(0),
      _ => 0,
    },
    _ => 0,
  }
}

/// The file that the argument `name` stands for.
fn upload(
  store: &Store,
  arguments: Arguments<'_, Bytes, Value>,
  name: &str,
) -> Option<UploadHandle> {
  let argument = arguments.iter().find(|argument| argument.name() == name)?;
  match argument.source() {
    ArgumentSourceRef::Variable(variable) => match variable.value() {
      Value::Upload(upload) => store.uploads.get(*upload),
      _ => None,
    },
    _ => None,
  }
}

/// The sum of octets, as both ends count it.
fn sum(octets: &[u8], to: u32) -> u32 {
  octets
    .iter()
    .fold(to, |sum, &octet| sum.wrapping_add(u32::from(octet)))
}

/// Reads a file to its end, and keeps none of it.
async fn measure(file: Option<UploadHandle>) -> Result<Value, FieldError<Value>> {
  let failed = |error: UploadError| FieldError::new(error.to_string());
  let Some(file) = file else {
    return Ok(Value::Null);
  };
  let mut reader = file.attach().map_err(failed)?;
  let (mut length, mut total) = (0, 0);
  while let Some(piece) = reader.next().await {
    let piece = piece.map_err(failed)?;
    length += piece.len();
    total = sum(&piece, total);
  }
  Ok(Value::Text(format!("{length}:{total}")))
}

impl AsyncHandler<Soak> for Application {
  fn begin(&self, _: &RequestContext<Soak>, uploads: &Uploads) -> (Store, Value) {
    let store = Store {
      uploads: uploads.clone(),
    };
    (store, Value::Null)
  }

  fn field(
    &self,
    cx: &mut FieldCx<'_, Bytes, Store, RequestContext<Soak>>,
    field: &FieldRequest<'_, 'static, Bytes, Value, Owned<Bytes>>,
  ) -> Answer<Value> {
    let value = match field.name() {
      "hello" => Value::Text("world".to_owned()),
      "slow" => {
        let time = millis(int(field.arguments(), "ms"));
        return Answer::Later(Box::pin(async move {
          sleep(time).await;
          Ok(Value::Text("slow".to_owned()))
        }));
      }
      "two" => {
        let a = upload(cx.space(), field.arguments(), "a");
        let b = upload(cx.space(), field.arguments(), "b");
        // `b` comes behind `a`, so `a` is spooled while `b` is read.
        return Answer::Later(Box::pin(async move {
          let second = measure(b).await?;
          let first = measure(a).await?;
          Ok::<_, FieldError<Value>>(Value::List(vec![first, second]))
        }));
      }
      "count" => field.parent_value().clone(),
      _ => return Answer::Now(Err(FieldError::new("there is no such field"))),
    };
    Answer::Now(Ok(value))
  }

  fn source(
    &self,
    _: &mut FieldCx<'_, Bytes, Store, RequestContext<Soak>>,
    field: &SourceField<'_, 'static, Bytes, Value, Owned<Bytes>>,
  ) -> SourceAnswer<Value> {
    let to = int(field.arguments(), "to");
    let every = millis(int(field.arguments(), "ms"));
    let events = stream::iter(1..=to).then(move |n| async move {
      sleep(every).await;
      Ok::<_, FieldError<Value>>(Value::Int(n))
    });
    SourceAnswer::Now(Ok(Box::pin(events)))
  }

  fn authenticate(
    &self,
    _: AuthRequest,
  ) -> BoxFuture<'static, Result<Authorized<Visitor>, Denial>> {
    let principal = Visitor { class: self.class };
    Box::pin(async move {
      Ok(Authorized {
        principal,
        expires: None,
      })
    })
  }

  fn open_download(
    &self,
    _: ConnectionId,
    _: DownloadRequest<Soak>,
  ) -> BoxFuture<'static, Result<Download, DownloadError>> {
    let path = self.file.clone();
    Box::pin(async move {
      let opened = tokio::task::spawn_blocking(move || std::fs::File::open(path)).await;
      let file = opened
        .ok()
        .and_then(Result::ok)
        .ok_or(DownloadError::Failed)?;
      let representation = Representation {
        content_type: Box::from(&b"application/octet-stream"[..]),
        etag: None,
        last_modified_unix: None,
        extra_headers: Vec::new(),
        body: Body::Splice {
          length: FILE as u64,
        },
        seekable: true,
      };
      Ok(Download::new(representation, DownloadSource::File(file)))
    })
  }

  fn event(&self, event: ServerEvent<'_>) {
    // A server that accepts nothing has run out of something. The run shows it as clients that
    // were not served, and this says why.
    if let ServerEvent::AcceptFailed { error } = event
      && self.refused.fetch_add(1, Ordering::Relaxed) == 0
    {
      eprintln!("accept failed: {error}");
    }
  }
}

fn millis(ms: i32) -> Duration {
  Duration::from_millis(u64::try_from(ms).unwrap_or(0))
}

/// The octets of the file that is served.
fn content() -> Vec<u8> {
  (0..FILE).map(|i| ((i * 7 + 3) % 251) as u8).collect()
}

async fn serve(port: u16) -> Result<(), Box<dyn Error>> {
  let document = Syntactic::new()
    .type_system_document(SDL, &mut ())
    .expect("the schema above parses");
  let schema = Schema::build(document.document()).expect("the schema above is valid");
  let mut schemas = SchemaSet::new();
  let class = schemas.insert(ClassConfig::new(Arc::new(schema)));
  let file = std::env::temp_dir().join(format!("soak-file-{}", std::process::id()));
  std::fs::File::create(&file)?.write_all(&content())?;
  let application = Application {
    class,
    file: file.clone(),
    refused: AtomicU64::new(0),
  };
  let machine = smear_reactor::graphql_http_proto::Options::new()
    .with_download_prefix(RoutePath::new("/files")?);
  let options = Options::new()
    .with_machine(machine)
    .with_max_connections_per_address(NonZeroU32::new(10_000).ok_or("not zero")?)
    .resolve()?;

  let listener = tokio::net::TcpListener::bind(("127.0.0.1", port)).await?;
  eprintln!("listening on {}", listener.local_addr()?);
  let (trigger, stopped) = shutdown();
  std::thread::spawn(move || {
    let _ = io::copy(&mut io::stdin().lock(), &mut io::sink());
    trigger.trigger(Duration::from_secs(10));
  });
  let server = Server::<Soak, _>::new(options, Arc::new(schemas), application);
  server.serve(TcpListener::from(listener), stopped).await?;
  std::fs::remove_file(file)?;
  eprintln!("every connection has ended");
  Ok(())
}

// ── The load ────────────────────────────────────────────────────────────────────────────────

/// What a session ends as when it does not go as it should.
#[derive(Debug)]
enum Failure {
  /// The server did not answer, or the connection broke.
  Unserved(String),
  /// It answered something else.
  Wrong(String),
}

impl std::fmt::Display for Failure {
  fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
    match self {
      Self::Unserved(why) => write!(f, "not served: {why}"),
      Self::Wrong(why) => write!(f, "wrong: {why}"),
    }
  }
}

impl From<io::Error> for Failure {
  fn from(error: io::Error) -> Self {
    Self::Unserved(error.to_string())
  }
}

type Outcome<T = ()> = Result<T, Failure>;

fn wrong<T>(what: impl Into<String>) -> Outcome<T> {
  Err(Failure::Wrong(what.into()))
}

#[derive(Default)]
struct Count {
  connections: u64,
  served: u64,
}

#[derive(Default)]
struct Tally {
  kinds: Mutex<BTreeMap<&'static str, Count>>,
  answers: AtomicU64,
  wrong: AtomicU64,
  /// The first failures, to say what went wrong.
  failures: Mutex<Vec<String>>,
}

impl Tally {
  fn opened(&self, kind: &'static str) {
    let mut kinds = self.kinds.lock().unwrap_or_else(|held| held.into_inner());
    kinds.entry(kind).or_default().connections += 1;
  }

  fn served(&self, kind: &'static str) {
    let mut kinds = self.kinds.lock().unwrap_or_else(|held| held.into_inner());
    kinds.entry(kind).or_default().served += 1;
  }

  fn answered(&self) {
    self.answers.fetch_add(1, Ordering::Relaxed);
  }

  fn failed(&self, kind: &'static str, failure: Failure) {
    if matches!(failure, Failure::Wrong(_)) {
      self.wrong.fetch_add(1, Ordering::Relaxed);
    }
    let mut failures = self
      .failures
      .lock()
      .unwrap_or_else(|held| held.into_inner());
    if failures.len() < 20 {
      failures.push(format!("{kind}: {failure}"));
    }
  }
}

/// A connection of the client's, with what it read and did not use yet.
struct Client {
  stream: TcpStream,
  read: Vec<u8>,
}

/// The status of a response, and how its body is framed.
struct Head {
  status: u16,
  length: Option<usize>,
  chunked: bool,
}

impl Client {
  async fn connect(port: u16) -> Outcome<Self> {
    let stream = timeout(PATIENCE, TcpStream::connect(("127.0.0.1", port)))
      .await
      .map_err(|_| Failure::Unserved("no connection".into()))??;
    Ok(Self {
      stream,
      read: Vec::new(),
    })
  }

  async fn send(&mut self, octets: &[u8]) -> Outcome {
    timeout(PATIENCE, self.stream.write_all(octets))
      .await
      .map_err(|_| Failure::Unserved("a write stalled".into()))??;
    Ok(())
  }

  /// Reads once, and answers how many octets came: none at the end.
  async fn more(&mut self, patience: Duration) -> Outcome<usize> {
    self.read.reserve(16 * 1024);
    let n = timeout(patience, self.stream.read_buf(&mut self.read))
      .await
      .map_err(|_| Failure::Unserved("nothing came".into()))??;
    Ok(n)
  }

  /// Takes the next `n` octets.
  async fn take(&mut self, n: usize) -> Outcome<Vec<u8>> {
    while self.read.len() < n {
      if self.more(PATIENCE).await? == 0 {
        return Err(Failure::Unserved("the connection ended".into()));
      }
    }
    let rest = self.read.split_off(n);
    Ok(std::mem::replace(&mut self.read, rest))
  }

  /// Takes the octets up to `end`, which is taken with them.
  async fn until(&mut self, end: &[u8]) -> Outcome<Vec<u8>> {
    let mut from = 0;
    loop {
      let found = self.read[from..]
        .windows(end.len())
        .position(|at| at == end);
      if let Some(at) = found {
        return self.take(from + at + end.len()).await;
      }
      from = self.read.len().saturating_sub(end.len() - 1);
      if self.more(PATIENCE).await? == 0 {
        return Err(Failure::Unserved("the connection ended".into()));
      }
    }
  }

  async fn head(&mut self) -> Outcome<Head> {
    let head = self.until(b"\r\n\r\n").await?;
    let head = String::from_utf8_lossy(&head).to_ascii_lowercase();
    let status = head
      .strip_prefix("http/1.1 ")
      .and_then(|rest| rest.get(..3))
      .and_then(|status| status.parse().ok());
    let Some(status) = status else {
      return wrong(format!("no status line: {head:?}"));
    };
    Ok(Head {
      status,
      length: field(&head, "content-length:").and_then(|length| length.parse().ok()),
      chunked: field(&head, "transfer-encoding:") == Some("chunked"),
    })
  }

  /// The next chunk, or `None` at the last.
  async fn chunk(&mut self) -> Outcome<Option<Vec<u8>>> {
    let line = self.until(b"\r\n").await?;
    let size = std::str::from_utf8(&line)
      .ok()
      .and_then(|line| usize::from_str_radix(line.trim_end(), 16).ok());
    let Some(size) = size else {
      return wrong("no chunk size");
    };
    let mut data = self.take(size + 2).await?;
    if data.split_off(size) != b"\r\n" {
      return wrong("a chunk does not end where it said");
    }
    Ok((size > 0).then_some(data))
  }

  /// Reads one response with a stated length, and checks its status and its body.
  async fn answer(&mut self, expected: &str) -> Outcome {
    let head = self.head().await?;
    let Some(length) = head.length else {
      return wrong(format!("{} without a length", head.status));
    };
    let body = self.take(length).await?;
    if head.status != 200 || body != expected.as_bytes() {
      let body = String::from_utf8_lossy(&body);
      return wrong(format!("{}: {body}", head.status));
    }
    Ok(())
  }
}

/// What follows `name` on the line of a head that begins with it.
fn field<'h>(head: &'h str, name: &str) -> Option<&'h str> {
  head
    .lines()
    .find_map(|line| line.strip_prefix(name))
    .map(str::trim)
}

fn post(query: &str, accept: &str) -> Vec<u8> {
  let body = format!(r#"{{"query":"{query}"}}"#);
  format!(
    "POST /graphql HTTP/1.1\r\nHost: soak\r\nContent-Type: application/json\r\n\
     Accept: {accept}\r\nContent-Length: {}\r\n\r\n{body}",
    body.len()
  )
  .into_bytes()
}

const JSON: &str = "application/json";

/// A query every 100 ms on one connection, to the end of the run.
async fn queries(port: u16, until: Instant, tally: Arc<Tally>) -> Outcome {
  let mut client = Client::connect(port).await?;
  let request = post("{ hello }", JSON);
  let mut served = false;
  while Instant::now() < until {
    let asked = match client.send(&request).await {
      Ok(()) => client.answer(r#"{"data":{"hello":"world"}}"#).await,
      failure => failure,
    };
    // A connection that answered and then broke gave a wrong answer to what came next.
    if let Err(failure) = asked {
      return match failure {
        Failure::Unserved(why) if served => wrong(why),
        failure => Err(failure),
      };
    }
    tally.answered();
    if !served {
      tally.served("queries");
      served = true;
    }
    sleep(Duration::from_millis(100)).await;
  }
  Ok(())
}

/// An event stream that is left in the middle, after ten seconds.
async fn events(port: u16, tally: &Tally) -> Outcome {
  let mut client = Client::connect(port).await?;
  let query = "subscription { count(to: 1000000, ms: 100) }";
  client.send(&post(query, "text/event-stream")).await?;
  let head = client.head().await?;
  if head.status != 200 || !head.chunked {
    return wrong(format!("{} for a stream", head.status));
  }
  let leave = Instant::now() + Duration::from_secs(10);
  let (mut text, mut count) = (String::new(), 0);
  while Instant::now() < leave {
    let Some(chunk) = client.chunk().await? else {
      return wrong("the stream ended");
    };
    text.push_str(&String::from_utf8_lossy(&chunk));
    while let Some((event, rest)) = text.split_once("\n\n") {
      // A comment keeps a quiet stream alive.
      if !event.starts_with(':') {
        count += 1;
        let expected = format!("event: next\ndata: {{\"data\":{{\"count\":{count}}}}}");
        if event != expected {
          return wrong(format!("event {count} is {event:?}"));
        }
        tally.answered();
      }
      text = rest.to_owned();
    }
  }
  if count == 0 {
    return wrong("a stream of ten seconds had no event");
  }
  Ok(())
}

/// One masked frame of the client's, of fewer than 64 KiB.
fn frame(opcode: u8, payload: &[u8]) -> Vec<u8> {
  const MASK: [u8; 4] = [0x37, 0xfa, 0x21, 0x3d];
  let mut out = vec![0x80 | opcode];
  // A length is stated in as few octets as hold it.
  if payload.len() < 126 {
    out.push(0x80 | payload.len() as u8);
  } else {
    out.push(0x80 | 126);
    out.extend_from_slice(&(payload.len() as u16).to_be_bytes());
  }
  out.extend_from_slice(&MASK);
  out.extend(payload.iter().zip(MASK.iter().cycle()).map(|(o, m)| o ^ m));
  out
}

/// One frame of the server's: its opcode and its payload.
async fn server_frame(client: &mut Client) -> Outcome<(u8, Vec<u8>)> {
  let header = client.take(2).await?;
  if header[0] & 0xf0 != 0x80 || header[1] & 0x80 != 0 {
    return wrong(format!("a frame begins with {header:?}"));
  }
  let length = match header[1] {
    126 => {
      let octets = client.take(2).await?;
      usize::from(u16::from_be_bytes([octets[0], octets[1]]))
    }
    127 => return wrong("a frame of 64 KiB or more"),
    length => usize::from(length),
  };
  Ok((header[0] & 0x0f, client.take(length).await?))
}

/// Five subscriptions on a socket, three of which are completed, and then a close.
async fn socket(port: u16, tally: &Tally) -> Outcome {
  let mut client = Client::connect(port).await?;
  let upgrade = "GET /graphql HTTP/1.1\r\nHost: soak\r\nConnection: Upgrade\r\nUpgrade: websocket\r\n\
                 Sec-WebSocket-Version: 13\r\nSec-WebSocket-Key: dGhlIHNhbXBsZSBub25jZQ==\r\n\
                 Sec-WebSocket-Protocol: graphql-transport-ws\r\n\r\n";
  client.send(upgrade.as_bytes()).await?;
  let head = client.head().await?;
  if head.status != 101 {
    return wrong(format!("{} for an upgrade", head.status));
  }
  client
    .send(&frame(1, br#"{"type":"connection_init"}"#))
    .await?;
  let (opcode, payload) = server_frame(&mut client).await?;
  if opcode != 1 || payload != br#"{"type":"connection_ack"}"# {
    return wrong("no connection_ack");
  }
  for id in 0..5 {
    let subscribe = format!(
      r#"{{"id":"{id}","type":"subscribe","payload":{{"query":"subscription {{ count(to: 1000000, ms: 100) }}"}}}}"#
    );
    client.send(&frame(1, subscribe.as_bytes())).await?;
  }
  let mut counts = [0; 5];
  for round in 0..2 {
    let leave = Instant::now() + Duration::from_secs(2);
    while Instant::now() < leave {
      let (opcode, payload) = server_frame(&mut client).await?;
      if opcode == 9 {
        client.send(&frame(10, &payload)).await?;
        continue;
      }
      let text = String::from_utf8_lossy(&payload);
      let id = (0..5).find(|id| text.starts_with(&format!(r#"{{"id":"{id}","type":"next""#)));
      let Some(id) = id.filter(|_| opcode == 1) else {
        return wrong(format!("opcode {opcode}: {text}"));
      };
      counts[id] += 1;
      let expected = format!(r#""payload":{{"data":{{"count":{}}}}}}}"#, counts[id]);
      if !text.ends_with(&expected) {
        return wrong(format!("subscription {id}: {text}"));
      }
      tally.answered();
    }
    if round == 0 {
      if counts.contains(&0) {
        return wrong(format!("events in two seconds: {counts:?}"));
      }
      for id in 0..3 {
        let complete = format!(r#"{{"id":"{id}","type":"complete"}}"#);
        client.send(&frame(1, complete.as_bytes())).await?;
      }
    }
  }
  client.send(&frame(8, &1000u16.to_be_bytes())).await?;
  loop {
    let (opcode, _) = server_frame(&mut client).await?;
    if opcode == 8 {
      return Ok(());
    }
  }
}

/// A form of two files of 1 MiB, which the server reads in the other order.
struct Form {
  request: Vec<u8>,
  answer: String,
}

impl Form {
  fn new() -> Self {
    let first: Vec<u8> = (0..PART).map(|i| b'a' + (i % 26) as u8).collect();
    let second: Vec<u8> = (0..PART).map(|i| b'A' + (i % 26) as u8).collect();
    let mut body = Vec::new();
    let mut part = |name: &str, content: &[u8]| {
      let head = format!("--soak\r\nContent-Disposition: form-data; name=\"{name}\"\r\n\r\n");
      body.extend_from_slice(head.as_bytes());
      body.extend_from_slice(content);
      body.extend_from_slice(b"\r\n");
    };
    let operations = r#"{"query":"mutation ($a: Upload!, $b: Upload!) { two(a: $a, b: $b) }","variables":{"a":null,"b":null}}"#;
    part("operations", operations.as_bytes());
    part("map", br#"{"0":["variables.a"],"1":["variables.b"]}"#);
    part("0", &first);
    part("1", &second);
    body.extend_from_slice(b"--soak--\r\n");
    let mut request = format!(
      "POST /graphql HTTP/1.1\r\nHost: soak\r\nContent-Type: multipart/form-data; boundary=soak\r\n\
       GraphQL-Require-Preflight: 1\r\nContent-Length: {}\r\n\r\n",
      body.len()
    )
    .into_bytes();
    request.append(&mut body);
    let answer = format!(
      r#"{{"data":{{"two":["{PART}:{}","{PART}:{}"]}}}}"#,
      sum(&first, 0),
      sum(&second, 0)
    );
    Self { request, answer }
  }
}

/// Forms on one connection, one behind the other.
async fn forms(port: u16, until: Instant, tally: Arc<Tally>, form: Arc<Form>) -> Outcome {
  let mut client = Client::connect(port).await?;
  let mut served = false;
  while Instant::now() < until {
    client.send(&form.request).await?;
    client.answer(&form.answer).await?;
    tally.answered();
    if !served {
      tally.served("forms");
      served = true;
    }
    sleep(Duration::from_secs(2)).await;
  }
  Ok(())
}

/// A download of 4 MiB, which is left half way where `whole` is not.
async fn download(port: u16, whole: bool, file: &[u8]) -> Outcome {
  let mut client = Client::connect(port).await?;
  client
    .send(b"GET /files/big HTTP/1.1\r\nHost: soak\r\n\r\n")
    .await?;
  let head = client.head().await?;
  if head.status != 200 || head.length != Some(file.len()) {
    return wrong(format!("{} of {:?} octets", head.status, head.length));
  }
  let wanted = if whole { file.len() } else { file.len() / 2 };
  if client.take(wanted).await? != file[..wanted] {
    return wrong("the file's octets differ");
  }
  Ok(())
}

/// A client that does not behave: what it is by `which`.
async fn abuse(port: u16, which: usize) -> Outcome {
  let mut client = Client::connect(port).await?;
  match which {
    // It says nothing, or half a head, and the server gives it up.
    0 | 1 => {
      if which == 1 {
        client.send(b"GET /graphql HTTP/1.1\r\nHo").await?;
      }
      // Its end, or a reset: either is the server giving it up. Silence is not.
      let given_up = Instant::now() + IDLE;
      while matches!(client.more(IDLE).await, Ok(n) if n > 0) {}
      if Instant::now() >= given_up {
        return Err(Failure::Unserved(
          "the server kept a silent connection".into(),
        ));
      }
    }
    // It is gone in the middle of a body.
    2 => {
      let head = "POST /graphql HTTP/1.1\r\nHost: soak\r\nContent-Type: application/json\r\n\
                  Content-Length: 1000\r\n\r\n{\"query\":\"";
      client.send(head.as_bytes()).await?;
      sleep(Duration::from_millis(50)).await;
      client.stream.set_zero_linger()?;
    }
    // It is gone while its mutation runs.
    _ => {
      client
        .send(&post("mutation { slow(ms: 200) }", JSON))
        .await?;
      sleep(Duration::from_millis(50)).await;
      client.stream.set_zero_linger()?;
    }
  }
  Ok(())
}

/// What the connection with the number `number` does, again and again, until `until`.
async fn client(
  number: usize,
  port: u16,
  until: Instant,
  tally: Arc<Tally>,
  form: Arc<Form>,
  file: Arc<Vec<u8>>,
) {
  // The connections arrive over twenty seconds and not all at once.
  sleep(Duration::from_millis(10 * (number % 2_000) as u64)).await;
  let mut turn = 0;
  while Instant::now() < until {
    let kind = match number % 100 {
      0..40 => "queries",
      40..60 => "events",
      60..80 => "sockets",
      80..90 => "forms",
      90..95 => "downloads",
      _ => "abuse",
    };
    tally.opened(kind);
    let done = match kind {
      // These two count themselves as served at their first answer.
      "queries" => queries(port, until, Arc::clone(&tally)).await,
      "forms" => forms(port, until, Arc::clone(&tally), Arc::clone(&form)).await,
      "events" => events(port, &tally).await,
      "sockets" => socket(port, &tally).await,
      "downloads" => download(port, number.is_multiple_of(2), &file).await,
      _ => abuse(port, (number + turn) % 4).await,
    };
    match done {
      Ok(()) if !matches!(kind, "queries" | "forms") => tally.served(kind),
      Ok(()) => {}
      Err(failure) => tally.failed(kind, failure),
    }
    turn += 1;
    sleep(Duration::from_secs(1)).await;
  }
}

async fn load(port: u16, connections: usize, run: Duration) -> Result<(), Box<dyn Error>> {
  let until = Instant::now() + run;
  let tally = Arc::new(Tally::default());
  let form = Arc::new(Form::new());
  let file = Arc::new(content());
  let clients: Vec<_> = (0..connections)
    .map(|number| {
      let (tally, form, file) = (Arc::clone(&tally), Arc::clone(&form), Arc::clone(&file));
      tokio::spawn(client(number, port, until, tally, form, file))
    })
    .collect();
  for client in clients {
    client.await?;
  }

  let kinds = tally.kinds.lock().unwrap_or_else(|held| held.into_inner());
  let (mut opened, mut served) = (0, 0);
  for (kind, count) in kinds.iter() {
    println!(
      "{kind}: {} of {} connections served",
      count.served, count.connections
    );
    opened += count.connections;
    served += count.served;
  }
  let answers = tally.answers.load(Ordering::Relaxed);
  let wrong = tally.wrong.load(Ordering::Relaxed);
  println!("{served} of {opened} connections served, {answers} answers, {wrong} wrong");
  for failure in tally
    .failures
    .lock()
    .unwrap_or_else(|held| held.into_inner())
    .iter()
  {
    println!("  {failure}");
  }
  if answers == 0 {
    return Err("no request was answered".into());
  }
  if wrong > 0 {
    return Err("the client read a wrong answer".into());
  }
  if served * 100 < opened * 95 {
    return Err("fewer than 95% of the connections were served".into());
  }
  Ok(())
}
