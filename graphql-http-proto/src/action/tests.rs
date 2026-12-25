use core::{fmt, num::NonZeroU32};
use std::sync::Arc;

use ::fulmar::proto::h1::{Connection, General, Item, Server};
use bytes_1::Bytes;
use graphql_proto::{
  Leaf, Limits, Owned,
  coerce::{Build, Input, InputKind, Literal, Refusal},
  json::{DEFAULT_MAX_DEPTH, Error as JsonError, Json, Value, read},
  session::{
    FieldCx, OpId, OpRequest, OperationKinds, Resolution, Resolve, ResolveToken, Session,
    SessionLimits, Space,
  },
};
use smear_compiler::schema::Schema;
use smear_parser::{
  graphql::{
    GraphQL,
    ast::{ExecutableDocument, TypeSystemDocument},
    error::GraphqlErrors,
    syntactic::{GraphqlLexer, executable_document, type_system_document},
  },
  lexer::tokora::{Parse as _, Parser},
};

use super::{
  Action, AuthInput, Body, DownloadError, DownloadMethod, EndReason, InitPayload, Representation,
  SpoolError, UploadContentType, UploadError,
};
use crate::{App, ExchangeId, PartId, Principal, RequestHead, SchemaClass, UploadId, WriteLeaf};

struct TestApp;

#[derive(Clone)]
struct TestPrincipal;

impl Principal for TestPrincipal {
  fn class(&self) -> SchemaClass {
    panic!("schema class is minted only by binding")
  }

  fn share_key(&self) -> &[u8] {
    b"share"
  }
}

struct TestSpace;

impl Build for TestSpace {
  type Value = ();

  fn null(&mut self) -> Self::Value {}
  fn int(&mut self, _: i32) -> Self::Value {}
  fn float(&mut self, _: f64) -> Self::Value {}
  fn string(&mut self, _: &str) -> Self::Value {}
  fn boolean(&mut self, _: bool) -> Self::Value {}
  fn enum_value(&mut self, _: &str) -> Self::Value {}
  fn list(&mut self, _: Vec<Self::Value>) -> Self::Value {}
  fn object(&mut self, _: Vec<(&str, Self::Value)>) -> Self::Value {}
  fn custom_scalar(&mut self, _: &str, _: &impl Input) -> Result<Self::Value, Refusal> {
    Ok(())
  }
  fn custom_scalar_literal(&mut self, _: &str, _: &impl Literal) -> Result<Self::Value, Refusal> {
    Ok(())
  }
}

impl Space for TestSpace {
  fn is_null(&self, _: &Self::Value) -> bool {
    true
  }
  fn as_bool(&self, _: &Self::Value) -> Option<bool> {
    None
  }
  fn as_str<'a>(&'a self, _: &'a Self::Value) -> Option<&'a str> {
    None
  }
  fn list_len(&self, _: &Self::Value) -> Option<usize> {
    None
  }
  fn list_item(&mut self, _: &Self::Value, _: usize) -> Self::Value {}
  fn type_name<'a>(&'a self, _: &'a Self::Value) -> Option<&'a str> {
    None
  }
  fn coerce_leaf(&mut self, _: Self::Value, _: Leaf<'_>) -> Option<Self::Value> {
    Some(())
  }
}

impl WriteLeaf for TestSpace {
  fn write_leaf<W: fmt::Write>(
    &self,
    _: &Self::Value,
    json: &mut Json<W>,
  ) -> Result<(), JsonError> {
    json.null()
  }
}

impl App for TestApp {
  type Value = ();
  type Space = TestSpace;
  type Principal = TestPrincipal;
  type Peer = ();
}

struct EmptyInput;

impl Input for EmptyInput {
  fn kind(&self) -> InputKind {
    InputKind::Object
  }
  fn as_bool(&self) -> Option<bool> {
    None
  }
  fn as_number(&self) -> Option<&str> {
    None
  }
  fn as_str(&self) -> Option<&str> {
    None
  }
  fn elements(&self) -> Option<impl Iterator<Item = Self> + '_> {
    None::<core::iter::Empty<Self>>
  }
  fn members(&self) -> Option<impl Iterator<Item = (&str, Self)> + '_> {
    Some(core::iter::empty())
  }
}

struct CaptureToken(Option<ResolveToken>);

impl Resolve<'static, &'static str, TestSpace, (), Owned<&'static str>> for CaptureToken {
  fn field(
    &mut self,
    cx: &mut FieldCx<'_, &'static str, TestSpace, ()>,
    _: &graphql_proto::FieldRequest<'_, 'static, &'static str, (), Owned<&'static str>>,
  ) -> Resolution<()> {
    self.0 = Some(cx.token());
    Resolution::Pending
  }

  fn source(
    &mut self,
    _: &mut FieldCx<'_, &'static str, TestSpace, ()>,
    _: &graphql_proto::SourceField<'_, 'static, &'static str, (), Owned<&'static str>>,
  ) -> Resolution<()> {
    Resolution::Pending
  }
}

fn mint_op_and_token() -> (OpId, ResolveToken) {
  let schema_doc = Parser::with_parser::<
    GraphqlLexer<'_, str>,
    TypeSystemDocument<&str>,
    GraphqlErrors<&str>,
    _,
    GraphQL,
  >(type_system_document)
  .parse_str("type Query { hello: String }")
  .unwrap();
  let schema = Arc::new(Schema::build(&schema_doc).unwrap());
  let source = "{ hello }";
  let doc = Parser::with_parser::<
    GraphqlLexer<'_, str>,
    ExecutableDocument<&'static str>,
    GraphqlErrors<&'static str>,
    _,
    GraphQL,
  >(executable_document)
  .parse_str(source)
  .unwrap();
  let holder = Owned::new(schema, Arc::new(doc), source).unwrap();
  let mut session = Session::<&'static str, TestSpace, ()>::new(SessionLimits::new(4));
  let op = session.reserve(None).unwrap();
  let empty = EmptyInput;
  session
    .open(
      op,
      OpRequest::new(
        holder,
        None,
        &empty,
        TestSpace,
        (),
        (),
        OperationKinds::QUERY,
        None,
        Limits::default(),
      ),
    )
    .unwrap();
  let mut capture = CaptureToken(None);
  let lent = session.poll_resolve(&mut capture, 4);
  assert_eq!(lent, 1);
  (op, capture.0.unwrap())
}

fn sample_exchange_and_head() -> (ExchangeId, Arc<RequestHead>) {
  let mut connection = Connection::<Server, General>::new();
  let input = b"GET /files/report.csv?token=hunter2 HTTP/1.1\r\nHost: h\r\nAuthorization: Bearer topsecret\r\n\r\n";
  let mut items = connection.handle(input);
  let Some(Item::Head { exchange, view, .. }) = items.next().unwrap() else {
    panic!("expected request head");
  };
  (exchange, Arc::new(RequestHead::keep(&view)))
}

fn assert_send<T: Send>() {}
fn assert_send_sync<T: Send + Sync>() {}

#[test]
fn an_init_payload_finds_its_member() {
  let tape = read(
    r#"{"type":"connection_init","payload":{"token":"t"}}"#,
    DEFAULT_MAX_DEPTH,
  )
  .unwrap();
  let payload = InitPayload::new(tape);

  let Some(Value::Object(mut members)) = payload.get() else {
    panic!("expected payload to be a JSON object");
  };
  let (key, value) = members.next().unwrap();
  assert_eq!(key, "token");
  assert_eq!(value.unwrap_string(), "t");
  assert!(members.next().is_none());

  let debug = format!("{payload:?}");
  assert!(!debug.contains("token"), "{debug}");
  assert!(!debug.contains("\"t\""), "{debug}");

  let absent = InitPayload::new(read(r#"{"type":"connection_init"}"#, DEFAULT_MAX_DEPTH).unwrap());
  assert!(absent.get().is_none());

  let explicit_null = InitPayload::new(
    read(
      r#"{"type":"connection_init","payload":null}"#,
      DEFAULT_MAX_DEPTH,
    )
    .unwrap(),
  );
  assert!(matches!(explicit_null.get(), Some(Value::Null)));

  let non_object = InitPayload::new(read(r#"[]"#, DEFAULT_MAX_DEPTH).unwrap());
  assert!(non_object.get().is_none());
}

#[test]
fn auth_input_debug_redacts_credentials_and_payload() {
  let (_, head) = sample_exchange_and_head();
  let http = AuthInput::Http {
    credential: Some(Box::from(&b"Bearer topsecret"[..])),
    head: Arc::clone(&head),
  };
  let rendered_http = format!("{http:?}");
  assert!(rendered_http.contains("Http"), "{rendered_http}");
  assert!(!rendered_http.contains("topsecret"), "{rendered_http}");
  assert!(!rendered_http.contains("hunter2"), "{rendered_http}");

  let ws = AuthInput::WsInit {
    credential: Some(Box::from(&b"Bearer ws-cred"[..])),
    head,
    payload: InitPayload::new(
      read(
        r#"{"type":"connection_init","payload":{"secret":"init-secret"}}"#,
        DEFAULT_MAX_DEPTH,
      )
      .unwrap(),
    ),
  };
  let rendered_ws = format!("{ws:?}");
  assert!(rendered_ws.contains("WsInit"), "{rendered_ws}");
  assert!(!rendered_ws.contains("ws-cred"), "{rendered_ws}");
  assert!(!rendered_ws.contains("init-secret"), "{rendered_ws}");
}

#[test]
fn representation_and_body_cover_pull_and_splice() {
  assert_send_sync::<Representation>();
  assert_send_sync::<Body>();

  let pull_unknown = Representation {
    content_type: Box::from(&b"application/octet-stream"[..]),
    etag: None,
    last_modified_unix: None,
    extra_headers: Vec::new(),
    body: Body::Pull { length: None },
    seekable: false,
  };
  let made = Representation::new(b"application/octet-stream", Body::pull(None));
  assert_eq!(made, pull_unknown);

  let splice = Representation {
    content_type: Box::from(&b"text/csv; charset=utf-8"[..]),
    etag: Some(Box::from(&b"\"v1\""[..])),
    last_modified_unix: Some(1_765_000_000),
    extra_headers: vec![(Box::from("Cache-Control"), Box::from(&b"no-store"[..]))],
    body: Body::Splice { length: 4096 },
    seekable: true,
  };
  let made = Representation::new("text/csv; charset=utf-8", Body::splice(4096))
    .with_etag(r#""v1""#)
    .with_last_modified_unix(1_765_000_000)
    .with_header("Cache-Control", "no-store")
    .with_seekable(true);
  assert_eq!(made, splice);
  assert!(format!("{made:?}").contains("Splice"));

  let more = made.with_header("Vary", "Accept").with_seekable(false);
  let names = more.extra_headers.iter().map(|(name, _)| &**name);
  assert!(names.eq(["Cache-Control", "Vary"]));
  assert!(!more.seekable);
}

#[test]
fn action_variants_and_supporting_enums_behave_as_specified() {
  assert_send::<Action<TestApp>>();
  assert_send_sync::<AuthInput>();
  assert_send_sync::<InitPayload>();
  assert_send_sync::<UploadContentType>();
  assert_send_sync::<EndReason>();
  assert_send_sync::<UploadError>();
  assert_send_sync::<SpoolError>();
  assert_send_sync::<DownloadError>();
  assert_send_sync::<DownloadMethod>();

  let (op, token) = mint_op_and_token();
  let (exchange, head) = sample_exchange_and_head();
  let part = PartId::new(exchange, 0);
  let upload = UploadId::new(part, 0);

  let actions: Vec<Action<TestApp>> = vec![
    Action::Abandon { token },
    Action::RoundOver { op },
    Action::SourceDemand { op },
    Action::OpEnded {
      op,
      reason: EndReason::Complete,
    },
    Action::UploadStart {
      upload,
      filename: Some(Bytes::from_static(b"a.txt")),
      content_type: UploadContentType::Readable(Bytes::from_static(b"text/plain")),
    },
    Action::UploadData {
      upload,
      data: Bytes::from_static(b"hello"),
    },
    Action::UploadEnd {
      upload,
      result: Err(UploadError::Spool),
    },
    Action::UploadReplay {
      upload,
      offset: 0,
      len: 5,
    },
    Action::SpoolOpen {
      part,
      principal: TestPrincipal,
    },
    Action::SpoolWrite {
      part,
      offset: 0,
      data: Bytes::from_static(b"spool-secret"),
    },
    Action::SpoolFinish { part, len: 12 },
    Action::SpoolDiscard { part },
    Action::OpenDownload {
      exchange,
      target: Box::from("report.csv?token=dl-secret"),
      method: DownloadMethod::Get,
      principal: TestPrincipal,
      head,
    },
    Action::ReadDownload {
      exchange,
      offset: 10,
      max: NonZeroU32::new(1024).unwrap(),
    },
    Action::CloseDownload { exchange },
  ];

  for action in &actions {
    let rendered = format!("{action:?}");
    assert!(!rendered.is_empty());
    assert!(!rendered.contains("dl-secret"), "{rendered}");
    assert!(!rendered.contains("spool-secret"), "{rendered}");
  }

  for err in [
    UploadError::Malformed,
    UploadError::TooLarge,
    UploadError::Missing,
    UploadError::Truncated,
    UploadError::Encoded,
    UploadError::Nested,
    UploadError::SpoolFull,
    UploadError::Spool,
    UploadError::Taken,
  ] {
    let as_err: &dyn core::error::Error = &err;
    assert!(!as_err.to_string().is_empty());
  }

  for err in [SpoolError::Full, SpoolError::Failed] {
    let as_err: &dyn core::error::Error = &err;
    assert!(!as_err.to_string().is_empty());
  }

  for err in [
    DownloadError::NotFound,
    DownloadError::Forbidden,
    DownloadError::Failed,
  ] {
    let as_err: &dyn core::error::Error = &err;
    assert!(!as_err.to_string().is_empty());
  }

  assert_ne!(DownloadMethod::Get, DownloadMethod::Head);
  assert_ne!(
    UploadContentType::Absent,
    UploadContentType::Unreadable(Bytes::from_static(b"jpeg"))
  );
  for reason in [
    EndReason::Complete,
    EndReason::Cancelled,
    EndReason::Closed,
    EndReason::Revoked,
    EndReason::Expired,
    EndReason::Reset,
  ] {
    assert!(!format!("{reason:?}").is_empty());
  }
}
