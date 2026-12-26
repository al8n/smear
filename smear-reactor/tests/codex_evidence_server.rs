//! Evidence test for the deferred-resolver destructor finding in `smear-reactor`.
//!
//! Prints a single `EVIDENCE server#4: ...` line and asserts the expected contract behavior
//! (`AsyncHandler::field` promises an internal field error on panic in `Answer::Later`).

#![cfg(feature = "tokio")]

use core::{
  fmt,
  future::Future,
  num::NonZeroU32,
  pin::Pin,
  task::{Context, Poll},
  time::Duration,
};
use std::{
  net::SocketAddr,
  sync::{
    Arc, OnceLock,
    atomic::{AtomicBool, Ordering},
  },
};

use smear_compiler::schema::Schema;
use smear_parser::graphql::Syntactic;
use smear_reactor::{
  Answer, App, AsyncHandler, AuthRequest, Authorized, BoxFuture, Bytes, Denial, FieldCx,
  FieldError, FieldRequest, Options, Owned, Server, SourceAnswer, SourceField, Uploads,
  graphql_http_proto::{ClassConfig, Principal, SchemaClass, SchemaSet, WriteLeaf},
  graphql_proto::{
    Leaf, Limits,
    coerce::{Build, Input, Literal, Refusal},
    json::{Error as JsonError, Json},
    session::Space,
  },
  shutdown,
};
use tokio::{
  io::{AsyncReadExt as _, AsyncWriteExt as _},
  net::{TcpListener, TcpStream},
  time::timeout,
};

enum EvidenceApp {}

impl App for EvidenceApp {
  type Value = Option<String>;
  type Space = EvidenceSpace;
  type Principal = EvidencePrincipal;
  type Peer = SocketAddr;
}

struct Classes {
  set: Arc<SchemaSet>,
  class: SchemaClass,
}

fn classes() -> &'static Classes {
  static CLASSES: OnceLock<Classes> = OnceLock::new();
  CLASSES.get_or_init(|| {
    let parsed = Syntactic::new()
      .type_system_document("type Query { a: String }", &mut ())
      .expect("SDL parses");
    let schema = Arc::new(Schema::build(parsed.document()).expect("SDL builds"));
    let limits = Limits::new()
      .with_max_response_slots(NonZeroU32::new(1024).unwrap())
      .with_max_response_metadata(NonZeroU32::new(1024).unwrap())
      .with_max_selection_visits(NonZeroU32::new(1024).unwrap());
    let mut set = SchemaSet::new();
    let class = set.insert(ClassConfig::new(schema).with_limits(limits));
    Classes {
      set: Arc::new(set),
      class,
    }
  })
}

#[derive(Clone)]
struct EvidencePrincipal;

impl Principal for EvidencePrincipal {
  fn class(&self) -> SchemaClass {
    classes().class
  }

  fn share_key(&self) -> &[u8] {
    b"evidence"
  }
}

#[derive(Default)]
struct EvidenceSpace;

impl Build for EvidenceSpace {
  type Value = Option<String>;

  fn null(&mut self) -> Option<String> {
    None
  }
  fn int(&mut self, _: i32) -> Option<String> {
    None
  }
  fn float(&mut self, _: f64) -> Option<String> {
    None
  }
  fn string(&mut self, v: &str) -> Option<String> {
    Some(v.to_owned())
  }
  fn boolean(&mut self, _: bool) -> Option<String> {
    None
  }
  fn enum_value(&mut self, _: &str) -> Option<String> {
    None
  }
  fn list(&mut self, _: Vec<Option<String>>) -> Option<String> {
    None
  }
  fn object(&mut self, _: Vec<(&str, Option<String>)>) -> Option<String> {
    None
  }
  fn custom_scalar(&mut self, _: &str, _: &impl Input) -> Result<Option<String>, Refusal> {
    Err(Refusal::new("unsupported"))
  }
  fn custom_scalar_literal(
    &mut self,
    _: &str,
    _: &impl Literal,
  ) -> Result<Option<String>, Refusal> {
    Err(Refusal::new("unsupported"))
  }
}

impl Space for EvidenceSpace {
  fn is_null(&self, value: &Option<String>) -> bool {
    value.is_none()
  }
  fn as_bool(&self, _: &Option<String>) -> Option<bool> {
    None
  }
  fn as_str<'a>(&'a self, value: &'a Option<String>) -> Option<&'a str> {
    value.as_deref()
  }
  fn list_len(&self, _: &Option<String>) -> Option<usize> {
    None
  }
  fn list_item(&mut self, _: &Option<String>, _: usize) -> Option<String> {
    None
  }
  fn type_name<'a>(&'a self, _: &'a Option<String>) -> Option<&'a str> {
    None
  }
  fn coerce_leaf(&mut self, value: Option<String>, _: Leaf<'_>) -> Option<Option<String>> {
    Some(value)
  }
}

impl WriteLeaf for EvidenceSpace {
  fn write_leaf<W: fmt::Write>(
    &self,
    value: &Option<String>,
    json: &mut Json<W>,
  ) -> Result<(), JsonError> {
    match value {
      Some(s) => json.string(s),
      None => json.null(),
    }
  }
}

struct PanicOnDropFuture {
  polled: Arc<AtomicBool>,
  dropped: Arc<AtomicBool>,
}

impl Future for PanicOnDropFuture {
  type Output = Result<Option<String>, FieldError<Option<String>>>;

  fn poll(self: Pin<&mut Self>, _cx: &mut Context<'_>) -> Poll<Self::Output> {
    self.polled.store(true, Ordering::SeqCst);
    Poll::Ready(Ok(Some("ok".to_owned())))
  }
}

impl Drop for PanicOnDropFuture {
  fn drop(&mut self) {
    self.dropped.store(true, Ordering::SeqCst);
    panic!("deferred resolver future destructor panicked after Ready(Ok(value))");
  }
}

#[derive(Clone)]
struct EvidenceHandler {
  polled: Arc<AtomicBool>,
  dropped: Arc<AtomicBool>,
}

impl AsyncHandler<EvidenceApp> for EvidenceHandler {
  fn begin(
    &self,
    _: &smear_reactor::RequestContext<EvidenceApp>,
    _: &Uploads,
  ) -> (EvidenceSpace, Option<String>) {
    (EvidenceSpace, None)
  }

  fn field(
    &self,
    _: &mut FieldCx<'_, Bytes, EvidenceSpace, smear_reactor::RequestContext<EvidenceApp>>,
    _: &FieldRequest<'_, 'static, Bytes, Option<String>, Owned<Bytes>>,
  ) -> Answer<Option<String>> {
    Answer::Later(Box::pin(PanicOnDropFuture {
      polled: Arc::clone(&self.polled),
      dropped: Arc::clone(&self.dropped),
    }))
  }

  fn source(
    &self,
    _: &mut FieldCx<'_, Bytes, EvidenceSpace, smear_reactor::RequestContext<EvidenceApp>>,
    _: &SourceField<'_, 'static, Bytes, Option<String>, Owned<Bytes>>,
  ) -> SourceAnswer<Option<String>> {
    SourceAnswer::Now(Err(FieldError::new("unsupported")))
  }

  fn authenticate(
    &self,
    _: AuthRequest,
  ) -> BoxFuture<'static, Result<Authorized<EvidencePrincipal>, Denial>> {
    Box::pin(async { Ok(Authorized::new(EvidencePrincipal)) })
  }
}

#[tokio::test(flavor = "multi_thread", worker_threads = 2)]
async fn server_4_deferred_resolver_drop_panic_strands_request() {
  let listener = TcpListener::bind("127.0.0.1:0")
    .await
    .expect("bind loopback");
  let address = listener.local_addr().expect("local addr");
  let polled = Arc::new(AtomicBool::new(false));
  let dropped = Arc::new(AtomicBool::new(false));
  let handler = EvidenceHandler {
    polled: Arc::clone(&polled),
    dropped: Arc::clone(&dropped),
  };

  let options = Options::new().resolve().expect("default options resolve");
  let server =
    Server::<EvidenceApp, EvidenceHandler>::new(options, Arc::clone(&classes().set), handler);
  let (trigger, shutdown) = shutdown();
  let listener = agnostic_net::tokio::TcpListener::from(listener);
  let serves = tokio::spawn(server.serve(listener, shutdown));

  let mut client = TcpStream::connect(address).await.expect("connect");
  let body = r#"{"query":"{ a }"}"#;
  let request = format!(
    "POST /graphql HTTP/1.1\r\nHost: x\r\nConnection: close\r\n\
     Content-Type: application/json\r\nContent-Length: {}\r\n\r\n{body}",
    body.len(),
  );
  client
    .write_all(request.as_bytes())
    .await
    .expect("write request");

  let mut raw = Vec::new();
  let read_outcome = timeout(Duration::from_secs(2), client.read_to_end(&mut raw)).await;

  let was_polled = polled.load(Ordering::SeqCst);
  let was_dropped = dropped.load(Ordering::SeqCst);

  // Shut down cleanly with a short grace so the test never stalls on teardown.
  drop(client);
  trigger.trigger(Duration::from_millis(200));
  let _ = timeout(Duration::from_secs(2), serves).await;

  match read_outcome {
    Ok(Ok(_)) => {
      let text = String::from_utf8_lossy(&raw);
      let has_internal_error = text.contains("internal error");
      let has_null_a = text.contains(r#""data":{"a":null}"#);
      eprintln!(
        "EVIDENCE server#4: outcome=response_received bytes={} polled={was_polled} \
         dropped={was_dropped} has_internal_error={has_internal_error} has_null_a={has_null_a} \
         response={text:?} (expected 200 OK with internal error and data.a=null)",
        raw.len(),
      );
      assert!(
        text.starts_with("HTTP/1.1 200 OK\r\n") && has_internal_error && has_null_a,
        "expected HTTP 200 response with internal field error and null `a`, got: {text:?}",
      );
    }
    Ok(Err(err)) => {
      eprintln!(
        "EVIDENCE server#4: outcome=io_error({err}) polled={was_polled} dropped={was_dropped} \
         (expected 200 OK with internal error and data.a=null)",
      );
      panic!("expected HTTP 200 response with internal field error, got io error: {err}");
    }
    Err(_) => {
      eprintln!(
        "EVIDENCE server#4: outcome=TIMED_OUT_2S bytes={} polled={was_polled} \
         dropped={was_dropped} (expected 200 OK with internal error and data.a=null; \
         request was stranded after future Drop panicked)",
        raw.len(),
      );
      panic!(
        "request for `{{ a }}` was stranded (timed out after 2s; polled={was_polled}, \
         dropped={was_dropped}, bytes={}) after Answer::Later future panicked in Drop",
        raw.len(),
      );
    }
  }
}
