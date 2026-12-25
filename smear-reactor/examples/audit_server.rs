//! A whole server over `smear-reactor`, which the clients of `smear-reactor/oracles` are run
//! against. Its mutations take files too.
//!
//! It listens on `127.0.0.1`, on the port of its first argument, until its standard input ends.
//! Then it shuts down with a grace of 5 s, and exits once every connection has ended, one whose
//! client is gone and whose mutation still runs among them. Ending the input rather than sending a
//! signal stops it the same way on every platform.
//!
//! ```text
//! cargo run -p smear-reactor --example audit_server -- 8080
//! ```

use std::{
  error::Error,
  net::SocketAddr,
  sync::{
    Arc,
    atomic::{AtomicU32, Ordering},
  },
  time::Duration,
};

use futures_util::{StreamExt as _, stream};
use smear_compiler::schema::Schema;
use smear_parser::graphql::{Syntactic, ast::InputValue};
use smear_reactor::{
  Answer, App, AsyncHandler, AuthInput, AuthRequest, Authorized, BoxFuture, Bytes, Denial, FieldCx,
  FieldError, FieldRequest, Options, Owned, RequestContext, Server, SourceAnswer, SourceField,
  UploadContentType, UploadError, UploadHandle, Uploads,
  agnostic_net::tokio::TcpListener,
  graphql_http_proto::{ClassConfig, Principal, SchemaClass, SchemaSet, WriteLeaf},
  graphql_proto::{
    ArgumentSourceRef, Arguments, Leaf,
    coerce::{Build, Input, InputKind, Literal, Refusal},
    json,
    session::Space,
  },
  shutdown,
};

const SDL: &str = "
# A file of a multipart request. It is only ever a variable.
scalar Upload
# A file as it was received.
type File {
  name: String
  type: String
  text: String
}
type Query {
  hello: String
  slow(ms: Int!): String
  # How many sources of `count` are alive.
  sources: Int
  # How many `slow`s, of a query or a mutation, have run to their end.
  finished: Int
}
type Mutation {
  slow(ms: Int!): String
  # Each of these reads its files to their ends.
  one(file: Upload): File
  two(a: Upload, b: Upload): [File]
  many(files: [Upload!]!): [File]
  # This one never asks for its file.
  ignore(file: Upload): Boolean
}
type Subscription {
  # The numbers from 1 to `to`, one every `ms` milliseconds, or as fast as they are taken.
  count(to: Int!, ms: Int): Int
}
";

/// The types of this application, as the server knows them.
enum Audit {}

impl App for Audit {
  type Value = Value;
  type Space = Store;
  type Principal = Visitor;
  type Peer = SocketAddr;
}

/// A value of the application's, in variables and in results.
#[derive(Clone, Debug)]
enum Value {
  Null,
  Boolean(bool),
  Int(i32),
  Float(f64),
  Text(String),
  List(Vec<Value>),
  /// A file that was not read yet, by its number in the variables.
  Upload(u32),
  File(Arc<Received>),
}

/// A file that was read. All of it is the client's word.
#[derive(Debug)]
struct Received {
  name: Option<String>,
  content_type: Option<String>,
  text: String,
}

/// Where the values of one operation live. These ones hold themselves, so what is kept here is the
/// way from the number of an upload to its file.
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

  fn float(&mut self, v: f64) -> Value {
    Value::Float(v)
  }

  fn string(&mut self, v: &str) -> Value {
    Value::Text(v.to_owned())
  }

  fn boolean(&mut self, v: bool) -> Value {
    Value::Boolean(v)
  }

  fn enum_value(&mut self, name: &str) -> Value {
    Value::Text(name.to_owned())
  }

  fn list(&mut self, items: Vec<Value>) -> Value {
    Value::List(items)
  }

  // The schema has no input object.
  fn object(&mut self, _: Vec<(&str, Value)>) -> Value {
    Value::Null
  }

  // `Upload` is the schema's one scalar of its own. A file of a request arrives as a number.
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

  fn as_bool(&self, value: &Value) -> Option<bool> {
    match value {
      Value::Boolean(value) => Some(*value),
      _ => None,
    }
  }

  // Introspection asks this for `__type(name: $name)`.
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

  // The schema has no interface and no union.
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
      Value::Boolean(value) => json.bool(*value),
      Value::Int(value) => json.int_leaf(i64::from(*value)),
      Value::Float(value) => json.double(*value),
      Value::Text(text) => json.string(text),
      // None of these is a leaf of this schema.
      Value::Null | Value::List(_) | Value::Upload(_) | Value::File(_) => json.null(),
    }
  }
}

/// Who asks. Every client is the same one.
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

/// One source of `count` that is alive, for as long as this is.
struct Alive(Arc<AtomicU32>);

impl Alive {
  fn new(sources: &Arc<AtomicU32>) -> Self {
    sources.fetch_add(1, Ordering::Relaxed);
    Self(Arc::clone(sources))
  }
}

impl Drop for Alive {
  fn drop(&mut self) {
    self.0.fetch_sub(1, Ordering::Relaxed);
  }
}

struct Application {
  class: SchemaClass,
  sources: Arc<AtomicU32>,
  finished: Arc<AtomicU32>,
}

/// The `Int` that the argument `name` has, written out or in a variable, if it has one.
fn int(arguments: Arguments<'_, Bytes, Value>, name: &str) -> Option<i32> {
  let argument = arguments.iter().find(|argument| argument.name() == name)?;
  match argument.source() {
    ArgumentSourceRef::Variable(variable) => match variable.value() {
      Value::Int(value) => Some(*value),
      _ => None,
    },
    ArgumentSourceRef::Literal(literal) => match &*literal {
      InputValue::Int(value) => std::str::from_utf8(value.source()).ok()?.parse().ok(),
      _ => None,
    },
    _ => None,
  }
}

/// What the variable of the argument `name` holds. An argument that is written out, or missing, is
/// `null` here.
fn variable(arguments: Arguments<'_, Bytes, Value>, name: &str) -> Value {
  let argument = arguments.iter().find(|argument| argument.name() == name);
  match argument.map(|argument| argument.source()) {
    Some(ArgumentSourceRef::Variable(variable)) => variable.value().clone(),
    _ => Value::Null,
  }
}

/// The file that `value` stands for, if it stands for one.
fn upload(store: &Store, value: &Value) -> Option<UploadHandle> {
  match value {
    Value::Upload(upload) => store.uploads.get(*upload),
    _ => None,
  }
}

/// What the client is told of a file that could not be read.
fn failed(error: UploadError) -> FieldError<Value> {
  FieldError::new(error.to_string())
}

/// Reads a file to its end. Where there is none, the result is `null`.
async fn read(file: Option<UploadHandle>) -> Result<Value, FieldError<Value>> {
  let Some(file) = file else {
    return Ok(Value::Null);
  };
  let mut reader = file.attach().map_err(failed)?;
  let metadata = reader.metadata().await.map_err(failed)?;
  let name = metadata
    .filename
    .map(|name| String::from_utf8_lossy(name).into_owned());
  let content_type = match metadata.content_type {
    UploadContentType::Readable(media) => Some(String::from_utf8_lossy(media).into_owned()),
    UploadContentType::Absent | UploadContentType::Unreadable(_) => None,
  };
  // A file of any size would do for an example that stays on one machine. A real application
  // bounds what it keeps in memory, or writes the pieces out as they come.
  let mut octets = Vec::new();
  while let Some(piece) = reader.next().await {
    octets.extend_from_slice(&piece.map_err(failed)?);
  }
  Ok(Value::File(Arc::new(Received {
    name,
    content_type,
    text: String::from_utf8_lossy(&octets).into_owned(),
  })))
}

/// The field of a `File`.
fn of_file(file: &Value, field: &str) -> Value {
  let Value::File(file) = file else {
    return Value::Null;
  };
  let text = match field {
    "name" => file.name.clone(),
    "type" => file.content_type.clone(),
    _ => Some(file.text.clone()),
  };
  text.map_or(Value::Null, Value::Text)
}

/// A time in milliseconds. A negative one is none.
fn millis(ms: Option<i32>) -> Duration {
  Duration::from_millis(ms.and_then(|ms| u64::try_from(ms).ok()).unwrap_or(0))
}

/// The count of a counter, as an `Int`.
fn count(counter: &AtomicU32) -> Value {
  Value::Int(i32::try_from(counter.load(Ordering::Relaxed)).unwrap_or(i32::MAX))
}

impl AsyncHandler<Audit> for Application {
  fn begin(&self, _: &RequestContext<Audit>, uploads: &Uploads) -> (Store, Value) {
    let store = Store {
      uploads: uploads.clone(),
    };
    (store, Value::Null)
  }

  fn field(
    &self,
    cx: &mut FieldCx<'_, Bytes, Store, RequestContext<Audit>>,
    field: &FieldRequest<'_, 'static, Bytes, Value, Owned<Bytes>>,
  ) -> Answer<Value> {
    let value = match (field.parent_type(), field.name()) {
      ("Query", "hello") => Value::Text("world".to_owned()),
      ("Query", "sources") => count(&self.sources),
      ("Query", "finished") => count(&self.finished),
      // The future is dropped with a query that nobody waits for, and counts nothing then. A
      // mutation that has begun is run to its end, with or without its client.
      ("Query" | "Mutation", "slow") => {
        let time = millis(int(field.arguments(), "ms"));
        let finished = Arc::clone(&self.finished);
        return Answer::Later(Box::pin(async move {
          tokio::time::sleep(time).await;
          finished.fetch_add(1, Ordering::Relaxed);
          Ok(Value::Text("slow".to_owned()))
        }));
      }
      ("Mutation", "one") => {
        let file = upload(cx.space(), &variable(field.arguments(), "file"));
        return Answer::Later(Box::pin(read(file)));
      }
      ("Mutation", "two") => {
        let a = upload(cx.space(), &variable(field.arguments(), "a"));
        let b = upload(cx.space(), &variable(field.arguments(), "b"));
        return Answer::Later(Box::pin(async move {
          Ok::<_, FieldError<Value>>(Value::List(vec![read(a).await?, read(b).await?]))
        }));
      }
      ("Mutation", "many") => {
        let store = cx.space();
        let files: Vec<_> = match variable(field.arguments(), "files") {
          Value::List(values) => values.iter().map(|value| upload(store, value)).collect(),
          _ => Vec::new(),
        };
        return Answer::Later(Box::pin(async move {
          let mut read_files = Vec::with_capacity(files.len());
          for file in files {
            read_files.push(read(file).await?);
          }
          Ok::<_, FieldError<Value>>(Value::List(read_files))
        }));
      }
      ("Mutation", "ignore") => Value::Boolean(true),
      ("File", name) => of_file(field.parent_value(), name),
      // Each event of the source is the value of the field.
      ("Subscription", "count") => field.parent_value().clone(),
      _ => return Answer::Now(Err(FieldError::new("there is no such field"))),
    };
    Answer::Now(Ok(value))
  }

  fn source(
    &self,
    _: &mut FieldCx<'_, Bytes, Store, RequestContext<Audit>>,
    field: &SourceField<'_, 'static, Bytes, Value, Owned<Bytes>>,
  ) -> SourceAnswer<Value> {
    // `count` is the one subscription.
    let to = int(field.arguments(), "to").unwrap_or(0);
    let every = millis(int(field.arguments(), "ms"));
    // It lives in the stream, so it ends when the server drops the stream.
    let alive = Alive::new(&self.sources);
    let events = stream::iter(1..=to).then(move |n| {
      let _ = &alive;
      async move {
        if !every.is_zero() {
          tokio::time::sleep(every).await;
        }
        Ok::<_, FieldError<Value>>(Value::Int(n))
      }
    });
    SourceAnswer::Now(Ok(Box::pin(events)))
  }

  fn authenticate(
    &self,
    request: AuthRequest,
  ) -> BoxFuture<'static, Result<Authorized<Visitor>, Denial>> {
    // A browser cannot set a header on a WebSocket, so a client of one says who it is in the
    // payload of `connection_init`, here as `authorization`.
    let deny = Some(&b"deny"[..]);
    let denied = match &request.input {
      AuthInput::Http { credential, .. } => credential.as_deref() == deny,
      AuthInput::WsInit {
        credential,
        payload,
        ..
      } => {
        let in_payload = match payload.get() {
          Some(json::Value::Object(mut members)) => members.any(|(name, value)| {
            name == "authorization" && matches!(value, json::Value::String("deny"))
          }),
          _ => false,
        };
        credential.as_deref() == deny || in_payload
      }
      // This client shows something that the server cannot read, so it is not let in.
      _ => true,
    };
    let principal = Visitor { class: self.class };
    Box::pin(async move {
      if denied {
        return Err(Denial::Forbidden);
      }
      Ok(Authorized::new(principal))
    })
  }
}

#[tokio::main]
async fn main() -> Result<(), Box<dyn Error>> {
  let port: u16 = std::env::args()
    .nth(1)
    .ok_or("usage: audit_server <port>")?
    .parse()?;

  let document = Syntactic::new()
    .type_system_document(SDL, &mut ())
    .expect("the schema above parses");
  let schema = Schema::build(document.document()).expect("the schema above is valid");
  let mut schemas = SchemaSet::new();
  let class = schemas.insert(ClassConfig::new(Arc::new(schema)));
  let application = Application {
    class,
    sources: Arc::default(),
    finished: Arc::default(),
  };

  let listener = tokio::net::TcpListener::bind(("127.0.0.1", port)).await?;
  eprintln!("listening on {}", listener.local_addr()?);
  let (trigger, stopped) = shutdown();
  // Reading standard input blocks, so it has a thread of its own. An error there stops the server
  // as the end of the input does.
  std::thread::spawn(move || {
    let _ = std::io::copy(&mut std::io::stdin().lock(), &mut std::io::sink());
    trigger.trigger(Duration::from_secs(5));
  });
  let server = Server::<Audit, _>::new(Options::new().resolve()?, Arc::new(schemas), application);
  server.serve(TcpListener::from(listener), stopped).await?;
  eprintln!("every connection has ended");
  Ok(())
}
