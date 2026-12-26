#![cfg(feature = "std")]

use core::{
  alloc::{GlobalAlloc, Layout},
  fmt,
  num::NonZeroU32,
  sync::atomic::{AtomicUsize, Ordering},
  time::Duration,
};
use std::{alloc::System, sync::Arc};

use bytes_1::Bytes;
use graphql_http_proto::{
  Action, App, Authorized, ClassConfig, Connection, Event, Handler, Instant, LimitKind, Now,
  Options, Principal, RequestContext, SchemaClass, SchemaSet, Ticket, Transmit, WriteLeaf,
};
use graphql_proto::{
  FieldRequest, Leaf, Owned, SourceField,
  coerce::{Build, Input, Literal, Refusal},
  json::{Error as JsonError, Json},
  session::{FieldCx, Resolution, Resolve, Space},
};
use smear_compiler::schema::Schema;
use smear_parser::graphql::Syntactic;

// ---------------------------------------------------------------------------
// Finding #10 (medium): WebSocket `say_last` returns early on `Written::TooLarge`
// without calling `scratch.put_back`, leaving the oversized `Scratch::octets`
// buffer retained on the idle connection past `Scratch::KEPT` (16 KiB).
// ---------------------------------------------------------------------------

const LARGE_THRESHOLD: usize = 65_536;

static LIVE_LARGE_BYTES: AtomicUsize = AtomicUsize::new(0);

struct TrackingAlloc;

// SAFETY: delegates all allocation operations directly to `std::alloc::System`, preserving
// its alignment, pointer validity, and layout invariants while updating a lock-free atomic
// byte counter for allocations of at least `LARGE_THRESHOLD` bytes.
unsafe impl GlobalAlloc for TrackingAlloc {
  unsafe fn alloc(&self, layout: Layout) -> *mut u8 {
    // SAFETY: caller upholds `GlobalAlloc::alloc` layout invariants; delegated to `System`.
    let ptr = unsafe { System.alloc(layout) };
    if !ptr.is_null() && layout.size() >= LARGE_THRESHOLD {
      LIVE_LARGE_BYTES.fetch_add(layout.size(), Ordering::Relaxed);
    }
    ptr
  }

  unsafe fn alloc_zeroed(&self, layout: Layout) -> *mut u8 {
    // SAFETY: caller upholds `GlobalAlloc::alloc_zeroed` layout invariants; delegated to `System`.
    let ptr = unsafe { System.alloc_zeroed(layout) };
    if !ptr.is_null() && layout.size() >= LARGE_THRESHOLD {
      LIVE_LARGE_BYTES.fetch_add(layout.size(), Ordering::Relaxed);
    }
    ptr
  }

  unsafe fn dealloc(&self, ptr: *mut u8, layout: Layout) {
    if layout.size() >= LARGE_THRESHOLD {
      LIVE_LARGE_BYTES.fetch_sub(layout.size(), Ordering::Relaxed);
    }
    // SAFETY: caller upholds `GlobalAlloc::dealloc` pointer/layout invariants; delegated to `System`.
    unsafe { System.dealloc(ptr, layout) };
  }

  unsafe fn realloc(&self, ptr: *mut u8, layout: Layout, new_size: usize) -> *mut u8 {
    // SAFETY: caller upholds `GlobalAlloc::realloc` invariants; delegated to `System`.
    let new_ptr = unsafe { System.realloc(ptr, layout, new_size) };
    if !new_ptr.is_null() {
      if layout.size() >= LARGE_THRESHOLD {
        LIVE_LARGE_BYTES.fetch_sub(layout.size(), Ordering::Relaxed);
      }
      if new_size >= LARGE_THRESHOLD {
        LIVE_LARGE_BYTES.fetch_add(new_size, Ordering::Relaxed);
      }
    }
    new_ptr
  }
}

#[global_allocator]
static ALLOC: TrackingAlloc = TrackingAlloc;

fn live_large_bytes() -> usize {
  LIVE_LARGE_BYTES.load(Ordering::Relaxed)
}

const SDL: &str = "type Query { a: String b: String }";

enum WsApp {}

impl App for WsApp {
  type Value = Val;
  type Space = WsSpace;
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

#[derive(Clone)]
enum Val {
  Null,
  Text(String),
}

struct WsSpace;

impl Build for WsSpace {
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

impl Space for WsSpace {
  fn is_null(&self, value: &Val) -> bool {
    matches!(value, Val::Null)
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

impl WriteLeaf for WsSpace {
  fn write_leaf<W: fmt::Write>(&self, value: &Val, json: &mut Json<W>) -> Result<(), JsonError> {
    match value {
      Val::Null => json.null(),
      Val::Text(s) => json.string(s),
    }
  }
}

struct BigHandler {
  a_len: usize,
  b_len: usize,
}

impl Resolve<'static, Bytes, WsSpace, RequestContext<WsApp>, Owned<Bytes>> for BigHandler {
  fn field(
    &mut self,
    _: &mut FieldCx<'_, Bytes, WsSpace, RequestContext<WsApp>>,
    field: &FieldRequest<'_, 'static, Bytes, Val, Owned<Bytes>>,
  ) -> Resolution<Val> {
    let len = match field.name() {
      "a" => self.a_len,
      "b" => self.b_len,
      _ => 0,
    };
    Resolution::Value(Val::Text("x".repeat(len)))
  }

  fn source(
    &mut self,
    _: &mut FieldCx<'_, Bytes, WsSpace, RequestContext<WsApp>>,
    _: &SourceField<'_, 'static, Bytes, Val, Owned<Bytes>>,
  ) -> Resolution<()> {
    Resolution::Pending
  }
}

impl Handler<WsApp> for BigHandler {
  fn begin(&mut self, _: &RequestContext<WsApp>) -> (WsSpace, Val) {
    (WsSpace, Val::Null)
  }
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

fn now0() -> Now {
  Now {
    mono: Instant::from_duration(Duration::ZERO),
    unix: 1_700_000_000,
  }
}

fn feed_all(conn: &mut Connection<WsApp>, mut bytes: &[u8]) {
  let now = now0();
  while !bytes.is_empty() {
    let buf = conn.read_buffer().expect("input buffer open");
    let n = buf.len().min(bytes.len());
    buf[..n].copy_from_slice(&bytes[..n]);
    bytes = &bytes[n..];
    conn.handle_read(now, n);
  }
}

fn drain_tx(conn: &mut Connection<WsApp>) {
  let now = now0();
  while let Transmit::Bytes(chunk) = conn.transmit() {
    let n = chunk.len();
    conn.handle_transmitted(now, n);
  }
}

fn take_ticket(conn: &mut Connection<WsApp>) -> Ticket {
  while let Some(action) = conn.poll_action() {
    if let Action::Authenticate { ticket, .. } = action {
      return ticket;
    }
  }
  panic!("expected Action::Authenticate");
}

fn run_ws_query_and_measure_retained(
  schemas: Arc<SchemaSet>,
  class: SchemaClass,
  query: &str,
  a_len: usize,
  b_len: usize,
) -> (usize, bool) {
  let options = Options::new().with_response_bytes_max(NonZeroU32::new(131_072).unwrap());
  let mut conn: Connection<WsApp> = Connection::new(Arc::new(options), schemas, now0());

  let upgrade = "GET /graphql HTTP/1.1\r\nHost: x\r\nUpgrade: websocket\r\n\
                 Connection: Upgrade\r\nSec-WebSocket-Key: dGhlIHNhbXBsZSBub25jZQ==\r\n\
                 Sec-WebSocket-Version: 13\r\nSec-WebSocket-Protocol: graphql-transport-ws\r\n\r\n";
  feed_all(&mut conn, upgrade.as_bytes());
  drain_tx(&mut conn);

  feed_all(&mut conn, &ws_masked_text(r#"{"type":"connection_init"}"#));
  let ticket = take_ticket(&mut conn);
  conn.handle_authenticated(now0(), ticket, Ok(Authorized::new(User(class))));
  drain_tx(&mut conn);

  let sub = format!(r#"{{"id":"1","type":"subscribe","payload":{{"query":"{query}"}}}}"#);
  feed_all(&mut conn, &ws_masked_text(&sub));

  let mut handler = BigHandler { a_len, b_len };
  while conn.wants_poll() {
    conn.poll_resolve(now0(), &mut handler, 8);
  }
  drain_tx(&mut conn);

  let mut saw_too_large = false;
  while let Some(event) = conn.poll_event() {
    if matches!(
      event,
      Event::LimitHit {
        limit: LimitKind::ResponseBytes,
        ..
      }
    ) {
      saw_too_large = true;
    }
  }
  while conn.poll_action().is_some() {}

  let before_drop = live_large_bytes();
  drop(conn);
  let after_drop = live_large_bytes();
  (before_drop.saturating_sub(after_drop), saw_too_large)
}

#[test]
fn evidence_http_10_ws_too_large_retains_oversized_scratch_buffer() {
  let parsed = Syntactic::new()
    .type_system_document(SDL, &mut ())
    .expect("SDL parses");
  let schema = Arc::new(Schema::build(parsed.document()).expect("SDL builds"));
  let mut set = SchemaSet::new();
  let class = set.insert(ClassConfig::new(schema));
  let schemas = Arc::new(set);

  // Control: 100 KiB response succeeds (`Written::Whole`), calls `scratch.put_back`, shrinks to 16 KiB.
  let (retained_whole, saw_limit_whole) =
    run_ws_query_and_measure_retained(Arc::clone(&schemas), class, "{ a }", 100_000, 0);
  assert!(!saw_limit_whole);

  // Trigger: 100 KiB + 40 KiB overflows `response_bytes_max` (128 KiB) -> `Written::TooLarge`.
  let (retained_too_large, saw_limit_too_large) =
    run_ws_query_and_measure_retained(schemas, class, "{ a b }", 100_000, 40_000);
  assert!(saw_limit_too_large, "expected LimitKind::ResponseBytes");

  eprintln!(
    "EVIDENCE http#10: retained >=64KiB bytes on idle WS Connection: \
     after Written::Whole={retained_whole}, after Written::TooLarge={retained_too_large} \
     (expected 0 retained >=64KiB bytes after TooLarge, matching Scratch::KEPT=16384)"
  );

  assert_eq!(
    retained_too_large, 0,
    "idle WS Connection retained {retained_too_large} bytes in oversized Scratch after Written::TooLarge \
     (control Written::Whole retained {retained_whole} bytes)"
  );
}
