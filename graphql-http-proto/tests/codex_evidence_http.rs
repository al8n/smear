#![cfg(feature = "std")]

use core::{fmt, num::NonZeroU32, panic::AssertUnwindSafe, time::Duration};
use std::{panic::catch_unwind, sync::Arc};

use bytes_1::Bytes;
use graphql_http_proto::{
  Action, App, Authorized, Body, ClassConfig, Connection, DownloadError, EndReason, Event,
  ExchangeId, Handler, Instant, LimitKind, Now, Options, Principal, Representation, RequestContext,
  RoutePath, SchemaClass, SchemaSet, Ticket, Transmit, TransportState, WriteLeaf,
};
use graphql_proto::{
  FieldRequest, Leaf, Owned, SourceField,
  coerce::{Build, Input, Literal, Refusal},
  json::{Error as JsonError, Json},
  session::{FieldCx, FieldError, Resolution, Resolve, ResolveToken, Space},
};
use smear_compiler::schema::Schema;
use smear_parser::graphql::Syntactic;

const SDL: &str = "type Query { hello: String fail: String } \
                   type Mutation { first: String second: String login: String }";

enum EvidenceApp {}

impl App for EvidenceApp {
  type Value = Val;
  type Space = AppSpace;
  type Principal = User;
  type Peer = ();
}

#[derive(Clone)]
struct User(SchemaClass);

impl Principal for User {
  fn class(&self) -> SchemaClass {
    self.0
  }

  fn share_key(&self) -> &[u8] {
    b"user"
  }
}

#[derive(Clone, Debug, PartialEq)]
enum Val {
  Null,
  Text(String),
}

struct AppSpace;

impl Build for AppSpace {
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

  fn custom_scalar(&mut self, _: &str, _: &impl Input) -> Result<Val, Refusal> {
    Err(Refusal::new("unsupported"))
  }

  fn custom_scalar_literal(&mut self, _: &str, _: &impl Literal) -> Result<Val, Refusal> {
    Err(Refusal::new("unsupported"))
  }
}

impl Space for AppSpace {
  fn is_null(&self, value: &Val) -> bool {
    *value == Val::Null
  }

  fn as_bool(&self, _: &Val) -> Option<bool> {
    None
  }

  fn as_str<'a>(&'a self, value: &'a Val) -> Option<&'a str> {
    match value {
      Val::Text(s) => Some(s),
      Val::Null => None,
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

impl WriteLeaf for AppSpace {
  fn write_leaf<W: fmt::Write>(&self, value: &Val, json: &mut Json<W>) -> Result<(), JsonError> {
    match value {
      Val::Null => json.null(),
      Val::Text(s) => json.string(s),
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

fn now_at(mono: Duration) -> Now {
  Now {
    mono: Instant::from_duration(mono),
    unix: 1_700_000_000,
  }
}

fn feed_all(conn: &mut Connection<EvidenceApp>, now: Now, mut bytes: &[u8]) {
  while !bytes.is_empty() {
    let buf = conn.read_buffer().expect("input buffer open");
    let n = buf.len().min(bytes.len());
    buf[..n].copy_from_slice(&bytes[..n]);
    bytes = &bytes[n..];
    conn.handle_read(now, n);
  }
}

fn drain_tx(conn: &mut Connection<EvidenceApp>, now: Now) -> Vec<u8> {
  let mut out = Vec::new();
  loop {
    match conn.transmit() {
      Transmit::Empty => break,
      Transmit::Bytes(chunk) => {
        let n = chunk.len();
        out.extend_from_slice(chunk);
        conn.handle_transmitted(now, n);
      }
      Transmit::Splice(_) => panic!("unexpected splice segment"),
    }
  }
  out
}

fn take_auth_ticket(conn: &mut Connection<EvidenceApp>) -> Ticket {
  while let Some(action) = conn.poll_action() {
    if let Action::Authenticate { ticket, .. } = action {
      return ticket;
    }
  }
  panic!("expected Action::Authenticate");
}

fn ws_masked_text(text: &str) -> Vec<u8> {
  const MASK: [u8; 4] = [0x37, 0xfa, 0x21, 0x3d];
  let payload = text.as_bytes();
  let mut out = vec![0x81];
  match payload.len() {
    len @ 0..=125 => out.push(0x80 | u8::try_from(len).unwrap()),
    len @ 126..=65_535 => {
      out.push(0x80 | 126);
      out.extend_from_slice(&u16::try_from(len).unwrap().to_be_bytes());
    }
    len => {
      out.push(0x80 | 127);
      out.extend_from_slice(&u64::try_from(len).unwrap().to_be_bytes());
    }
  }
  out.extend_from_slice(&MASK);
  for (i, &b) in payload.iter().enumerate() {
    out.push(b ^ MASK[i % 4]);
  }
  out
}

// ---------------------------------------------------------------------------
// Finding #1 (high): revoking a begun HTTP mutation after client EOF ignores
// `drain_timeout == 0` because `exchange.spared` was already set by EOF.
// ---------------------------------------------------------------------------

#[derive(Default)]
struct MutationHandler {
  lent: Vec<(String, ResolveToken)>,
}

impl Resolve<'static, Bytes, AppSpace, RequestContext<EvidenceApp>, Owned<Bytes>>
  for MutationHandler
{
  fn field(
    &mut self,
    cx: &mut FieldCx<'_, Bytes, AppSpace, RequestContext<EvidenceApp>>,
    field: &FieldRequest<'_, 'static, Bytes, Val, Owned<Bytes>>,
  ) -> Resolution<Val> {
    self.lent.push((field.name().to_owned(), cx.token()));
    Resolution::Pending
  }

  fn source(
    &mut self,
    _: &mut FieldCx<'_, Bytes, AppSpace, RequestContext<EvidenceApp>>,
    _: &SourceField<'_, 'static, Bytes, Val, Owned<Bytes>>,
  ) -> Resolution<()> {
    Resolution::Pending
  }
}

impl Handler<EvidenceApp> for MutationHandler {
  fn begin(&mut self, _: &RequestContext<EvidenceApp>) -> (AppSpace, Val) {
    (AppSpace, Val::Null)
  }
}

#[test]
fn evidence_http_01_revoked_mutation_after_eof_ignores_zero_drain_timeout() {
  let (schemas, class) = make_schemas();
  let options = Options::new()
    .with_abandoned_timeout(Duration::from_secs(60))
    .with_drain_timeout(Duration::ZERO);
  let now = now_at(Duration::ZERO);
  let mut conn: Connection<EvidenceApp> = Connection::new(Arc::new(options), schemas, now);
  let mut handler = MutationHandler::default();

  let body = r#"{"query":"mutation { first second }"}"#;
  let req = format!(
    "POST /graphql HTTP/1.1\r\nHost: x\r\nContent-Type: application/json\r\n\
     Content-Length: {}\r\n\r\n{body}",
    body.len()
  );
  feed_all(&mut conn, now, req.as_bytes());
  let ticket = take_auth_ticket(&mut conn);
  conn.handle_authenticated(now, ticket, Ok(Authorized::new(User(class))));
  conn.poll_resolve(now, &mut handler, 8);
  assert_eq!(handler.lent.len(), 1);
  assert_eq!(handler.lent[0].0, "first");
  let first_token = handler.lent[0].1;

  // Client half-closes before revocation, arming `abandoned_timeout` (60s).
  conn.handle_eof(now);
  while conn.poll_action().is_some() {}

  // Principal is revoked while `drain_timeout == 0` requires ending immediately.
  conn.handle_revoke(now, ticket, "revoked");
  let mut ended_on_revoke = Vec::new();
  while let Some(action) = conn.poll_action() {
    if let Action::OpEnded { reason, .. } = action {
      ended_on_revoke.push(reason);
    }
  }

  // Resolve `first` and poll again: with the bug, `second` is still lent!
  conn.handle_resolved(now, first_token, Val::Text("1".to_owned()));
  conn.poll_resolve(now, &mut handler, 8);
  let second_lent = handler.lent.iter().any(|(name, _)| name == "second");

  eprintln!(
    "EVIDENCE http#1: after EOF(abandoned_timeout=60s) + revoke(drain_timeout=0s): \
     ended_on_revoke={ended_on_revoke:?}, second_field_lent={second_lent} \
     (expected OpEnded(Revoked) immediately and second_field_lent=false)"
  );

  assert!(
    ended_on_revoke.contains(&EndReason::Revoked) && !second_lent,
    "revoked mutation after EOF ignored drain_timeout=0 \
     (ended_on_revoke={ended_on_revoke:?}, second_field_lent={second_lent})"
  );
}

// ---------------------------------------------------------------------------
// Finding #3 (medium): POST responses with `Set-Cookie` or execution errors
// omit `Cache-Control: no-store` when the application did not add a
// `Cache-Control` header (even alongside explicit cacheability headers).
// ---------------------------------------------------------------------------

enum HeaderCase {
  LoginWithCookie,
  FieldError,
}

struct HeaderHandler {
  case: HeaderCase,
}

impl Resolve<'static, Bytes, AppSpace, RequestContext<EvidenceApp>, Owned<Bytes>>
  for HeaderHandler
{
  fn field(
    &mut self,
    cx: &mut FieldCx<'_, Bytes, AppSpace, RequestContext<EvidenceApp>>,
    _: &FieldRequest<'_, 'static, Bytes, Val, Owned<Bytes>>,
  ) -> Resolution<Val> {
    let headers = cx
      .context()
      .response_headers()
      .expect("HTTP response headers");
    headers
      .append("Expires", "Thu, 01 Jan 2099 00:00:00 GMT")
      .expect("Expires allowed");
    headers
      .append("Content-Location", "/graphql")
      .expect("Content-Location allowed");
    match self.case {
      HeaderCase::LoginWithCookie => {
        headers
          .append("Set-Cookie", "session=secret; HttpOnly")
          .expect("Set-Cookie allowed");
        Resolution::Value(Val::Text("ok".to_owned()))
      }
      HeaderCase::FieldError => Resolution::Error(FieldError::new("per-user quota exceeded")),
    }
  }

  fn source(
    &mut self,
    _: &mut FieldCx<'_, Bytes, AppSpace, RequestContext<EvidenceApp>>,
    _: &SourceField<'_, 'static, Bytes, Val, Owned<Bytes>>,
  ) -> Resolution<()> {
    Resolution::Pending
  }
}

impl Handler<EvidenceApp> for HeaderHandler {
  fn begin(&mut self, _: &RequestContext<EvidenceApp>) -> (AppSpace, Val) {
    (AppSpace, Val::Null)
  }
}

fn run_post_case(query: &str, case: HeaderCase) -> String {
  let (schemas, class) = make_schemas();
  let now = now_at(Duration::ZERO);
  let mut conn: Connection<EvidenceApp> = Connection::new(Arc::new(Options::new()), schemas, now);
  let mut handler = HeaderHandler { case };

  let body = format!(r#"{{"query":"{query}"}}"#);
  let req = format!(
    "POST /graphql HTTP/1.1\r\nHost: x\r\nContent-Type: application/json\r\n\
     Content-Length: {}\r\n\r\n{body}",
    body.len()
  );
  feed_all(&mut conn, now, req.as_bytes());
  let ticket = take_auth_ticket(&mut conn);
  conn.handle_authenticated(now, ticket, Ok(Authorized::new(User(class))));
  while conn.wants_poll() {
    conn.poll_resolve(now, &mut handler, 8);
  }
  String::from_utf8(drain_tx(&mut conn, now)).expect("UTF-8 HTTP response")
}

#[test]
fn evidence_http_03_post_missing_no_store_on_set_cookie_and_errors() {
  let cookie_resp = run_post_case("mutation { login }", HeaderCase::LoginWithCookie);
  let error_resp = run_post_case("{ fail }", HeaderCase::FieldError);

  let has_no_store = |resp: &str| {
    let head = resp.split("\r\n\r\n").next().unwrap_or("");
    head
      .lines()
      .any(|line| line.eq_ignore_ascii_case("Cache-Control: no-store"))
  };

  let cookie_has_no_store = has_no_store(&cookie_resp);
  let error_has_no_store = has_no_store(&error_resp);

  assert!(cookie_resp.contains("Set-Cookie: session=secret; HttpOnly"));
  assert!(error_resp.contains("per-user quota exceeded"));

  eprintln!(
    "EVIDENCE http#3: POST+Set-Cookie+Expires has_no_store={cookie_has_no_store}, \
     POST+field_error+Expires has_no_store={error_has_no_store} \
     (expected both true)"
  );

  assert!(
    cookie_has_no_store && error_has_no_store,
    "POST responses with Set-Cookie or field errors omitted Cache-Control: no-store \
     (cookie_has_no_store={cookie_has_no_store}, error_has_no_store={error_has_no_store})"
  );
}

// ---------------------------------------------------------------------------
// Finding #8 (medium): WebSocket keepalive pings bypass `transmit_high_water`
// and grow `tx` without bound, tripping `Connection::assert_invariants`.
// ---------------------------------------------------------------------------

#[test]
fn evidence_http_08_ws_keepalive_pings_exceed_tx_high_water_invariant() {
  let (schemas, class) = make_schemas();
  let options = Options::new()
    .with_transmit_high_water(NonZeroU32::MIN)
    .with_ws_keepalive(Some(Duration::from_millis(1)))
    .with_write_stall_timeout(Duration::ZERO)
    .with_rate_window(Duration::ZERO);
  let mut t = Duration::ZERO;
  let mut conn: Connection<EvidenceApp> = Connection::new(Arc::new(options), schemas, now_at(t));

  let upgrade = "GET /graphql HTTP/1.1\r\nHost: x\r\nUpgrade: websocket\r\n\
                 Connection: Upgrade\r\nSec-WebSocket-Key: dGhlIHNhbXBsZSBub25jZQ==\r\n\
                 Sec-WebSocket-Version: 13\r\nSec-WebSocket-Protocol: graphql-transport-ws\r\n\r\n";
  feed_all(&mut conn, now_at(t), upgrade.as_bytes());
  let _ = drain_tx(&mut conn, now_at(t));

  feed_all(
    &mut conn,
    now_at(t),
    &ws_masked_text(r#"{"type":"connection_init"}"#),
  );
  let ticket = take_auth_ticket(&mut conn);
  conn.handle_authenticated(now_at(t), ticket, Ok(Authorized::new(User(class))));
  let ack = drain_tx(&mut conn, now_at(t));
  assert!(!ack.is_empty(), "connection_ack written");

  // Peer stops reading (no `handle_transmitted`), while keepalive fires 2,000 times.
  for _ in 0..2_000 {
    let next = conn.poll_timeout().expect("keepalive timeout armed");
    t = next.as_duration().max(t + Duration::from_millis(1));
    conn.handle_timeout(now_at(t));
  }

  #[cfg(feature = "assert-contracts")]
  let invariants_result = catch_unwind(AssertUnwindSafe(|| {
    conn.assert_invariants();
  }));
  #[cfg(not(feature = "assert-contracts"))]
  let invariants_result: Result<(), Box<dyn core::any::Any + Send>> = Ok(());

  let queued_bytes = drain_tx(&mut conn, now_at(t)).len();

  eprintln!(
    "EVIDENCE http#8: after 2000 1ms keepalive ticks on stalled WS (high_water=1): \
     queued_bytes={queued_bytes}, assert_invariants_ok={} \
     (expected queued_bytes <= 2500 and assert_invariants_ok=true)",
    invariants_result.is_ok()
  );

  assert!(
    queued_bytes <= 2_500 && invariants_result.is_ok(),
    "unbounded keepalive pings queued {queued_bytes} bytes past high_water=1 \
     (assert_invariants_ok={})",
    invariants_result.is_ok()
  );
}

// ---------------------------------------------------------------------------
// Finding #13 (low): mid-body download error cuts the connection yet still
// emits `Event::ExchangeDone { status: 200 }`.
// ---------------------------------------------------------------------------

#[test]
fn evidence_http_13_truncated_download_emits_exchange_done_200() {
  let (schemas, class) = make_schemas();
  let options = Options::new().with_download_prefix(RoutePath::new("/files").unwrap());
  let now = now_at(Duration::ZERO);
  let mut conn: Connection<EvidenceApp> = Connection::new(Arc::new(options), schemas, now);

  feed_all(&mut conn, now, b"GET /files/a HTTP/1.1\r\nHost: x\r\n\r\n");
  let ticket = take_auth_ticket(&mut conn);
  conn.handle_authenticated(now, ticket, Ok(Authorized::new(User(class))));

  let mut exchange: Option<ExchangeId> = None;
  while let Some(action) = conn.poll_action() {
    if let Action::OpenDownload { exchange: id, .. } = action {
      exchange = Some(id);
    }
  }
  let exchange = exchange.expect("OpenDownload emitted");

  let repr = Representation::new("text/plain", Body::pull(Some(3)));
  conn.handle_download_opened(now, exchange, Ok(repr));
  let head = String::from_utf8(drain_tx(&mut conn, now)).expect("UTF-8 download head");
  assert!(head.starts_with("HTTP/1.1 200 OK\r\n"), "{head}");

  // Drain ReadDownload and deliver 1 of 3 promised bytes.
  while conn.poll_action().is_some() {}
  conn.handle_download_data(now, exchange, Bytes::from_static(b"a"));
  let first_byte = drain_tx(&mut conn, now);
  assert_eq!(first_byte, b"a");
  while conn.poll_event().is_some() {}

  // Source fails mid-body: connection must cut WITHOUT emitting ExchangeDone.
  conn.handle_download_ended(now, exchange, Err(DownloadError::Failed));

  let mut exchange_done = Vec::new();
  while let Some(event) = conn.poll_event() {
    if let Event::ExchangeDone { status, .. } = event {
      exchange_done.push(status);
    }
  }
  let transport = conn.transport();

  eprintln!(
    "EVIDENCE http#13: after mid-body handle_download_ended(Err(Failed)) (1/3 bytes sent): \
     transport={transport:?}, exchange_done_statuses={exchange_done:?} \
     (expected empty exchange_done_statuses on truncated download)"
  );

  assert!(
    exchange_done.is_empty(),
    "truncated download emitted Event::ExchangeDone with status {exchange_done:?}"
  );
}

// ---------------------------------------------------------------------------
// Finding #14 (low): sub-millisecond `rate_window` truncates via `as_millis()`
// to 0, causing `keeps_up` to pass forever with 0 bytes and spin `RequestRate`.
// ---------------------------------------------------------------------------

#[test]
fn evidence_http_14_sub_ms_rate_window_disables_rate_enforcement() {
  let (schemas, class) = make_schemas();
  let options = Options::new()
    .with_rate_window(Duration::from_micros(500))
    .with_min_request_rate(NonZeroU32::new(1_024).unwrap())
    .with_body_idle_timeout(Duration::ZERO);
  let mut t = Duration::ZERO;
  let mut conn: Connection<EvidenceApp> = Connection::new(Arc::new(options), schemas, now_at(t));

  let head = "POST /graphql HTTP/1.1\r\nHost: x\r\nContent-Type: application/json\r\n\
              Content-Length: 100\r\n\r\n";
  feed_all(&mut conn, now_at(t), head.as_bytes());
  let ticket = take_auth_ticket(&mut conn);
  conn.handle_authenticated(now_at(t), ticket, Ok(Authorized::new(User(class))));

  let mut fired = 0usize;
  let mut saw_rate_limit = false;
  for _ in 0..20 {
    let Some(at) = conn.poll_timeout() else {
      break;
    };
    t = at.as_duration();
    conn.handle_timeout(now_at(t));
    fired += 1;
    while let Some(event) = conn.poll_event() {
      if matches!(
        event,
        Event::LimitHit {
          limit: LimitKind::RequestRate,
          ..
        }
      ) {
        saw_rate_limit = true;
      }
    }
    if saw_rate_limit || conn.transport() != TransportState::Open {
      break;
    }
  }
  let transport = conn.transport();
  let output = String::from_utf8(drain_tx(&mut conn, now_at(t))).expect("UTF-8");

  eprintln!(
    "EVIDENCE http#14: rate_window=500us, 0 body bytes => timer_fired={fired}, \
     saw_request_rate_limit={saw_rate_limit}, transport={transport:?}, \
     output_len={} (expected RequestRate limit hit and 408 timeout)",
    output.len()
  );

  assert!(
    saw_rate_limit && transport != TransportState::Open,
    "sub-millisecond rate_window(500us) fired {fired} times with 0 body bytes without \
     triggering RequestRate (transport={transport:?})"
  );
}
