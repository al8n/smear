//! The two targets whose input is a list of steps, each made where a driver may make it.
//!
//! What a driver may not do is not a step, since a connection panics at it: more octets reported
//! than are offered, a splice reported for octets, more octets than a read asked for, a second
//! answer to one read, and the end of the input while no buffer is offered. An index picks among
//! what is there, and what is over stays in the lists, so that an answer can be stale.

use core::iter;

use arbitrary::Arbitrary;
use graphql_http_proto::{
  Body, Challenge, Denial, DownloadError, Expiry, Representation, SpoolError,
};
use graphql_proto::session::{FieldError, SourceEnd};

use crate::{
  Reach,
  app::{Class, TestValue},
  check::{self, Tally},
  harness::{
    Ack, DownloadScript, Harness, Reader, Reads, SpoolMode, Who, subscribe, who, who_until,
    ws_frame, ws_text,
  },
  options, read,
};

static HTTP: Tally = Tally::new("http_script");
static WS: Tally = Tally::new("ws_script");

/// The most steps that one input takes.
const STEPS: usize = 160;

/// An input of a script target.
#[derive(Arbitrary, Debug)]
pub struct Script {
  /// What the connection starts with: its options, and how its readers and its disk behave.
  pub setup: u8,
  pub steps: Vec<Step>,
}

#[derive(Arbitrary, Debug)]
pub enum Step {
  Request(Request),
  Raw(Vec<u8>),
  Frame {
    fin: bool,
    opcode: u8,
    payload: Vec<u8>,
  },
  Message(Message),
  Eof,
  Reset,
  Shutdown {
    grace_ms: u16,
  },
  Advance {
    ms: u32,
  },
  Sleep {
    ms: u32,
  },
  Unix {
    by: i32,
  },
  Ack(Acks),
  Report {
    octets: u16,
  },
  Answer {
    ticket: u8,
    how: Authentication,
  },
  Revoke {
    ticket: u8,
  },
  Resolve {
    nth: u8,
    value: Value,
  },
  Fail {
    nth: u8,
  },
  Source {
    nth: u8,
    what: Sourced,
  },
  Demand {
    upload: u8,
    credit: u16,
  },
  Release {
    upload: u8,
  },
  Spooled {
    part: u8,
    octets: u16,
  },
  SpoolFails {
    part: u8,
    full: bool,
  },
  Opened {
    what: Download,
  },
  Data {
    octets: u16,
  },
  Ended {
    nth: u8,
    ok: bool,
  },
}

/// A request from a template.
#[derive(Arbitrary, Debug)]
pub struct Request {
  pub kind: Kind,
  pub query: Query,
  pub accept: Accept,
  pub framing: Framing,
  pub version_10: bool,
  pub expect: bool,
  pub close: bool,
}

#[derive(Arbitrary, Debug, Clone, Copy, PartialEq, Eq)]
pub enum Kind {
  Post,
  Get,
  /// A form of one file, for `upload` or `peek`.
  Form,
  /// A form of one file at two places, which is spooled and replayed.
  Twice,
  /// A form of two files.
  Pair,
  Download,
  Head,
  Preflight,
  Upgrade,
  Elsewhere,
}

#[derive(Arbitrary, Debug, Clone, Copy)]
pub enum Query {
  Hello,
  Slow,
  Write,
  TwoWrites,
  Ticks,
  Big,
  Tag,
  Both,
  Broken,
  Unknown,
}

impl Query {
  fn text(self) -> &'static str {
    match self {
      Self::Hello => "{ hello }",
      Self::Slow => "{ slow }",
      Self::Write => "mutation { write(v: 1) }",
      Self::TwoWrites => "mutation { a: write(v: 1) b: write(v: 2) }",
      Self::Ticks => "subscription { ticks }",
      Self::Big => "{ big(n: 700) }",
      Self::Tag => "{ tag }",
      Self::Both => "{ hello slow }",
      Self::Broken => "{",
      Self::Unknown => "{ nope }",
    }
  }
}

#[derive(Arbitrary, Debug, Clone, Copy)]
pub enum Accept {
  Unstated,
  Json,
  Graphql,
  Stream,
}

#[derive(Arbitrary, Debug, Clone, Copy)]
pub enum Framing {
  Length,
  Chunked {
    size: u8,
  },
  /// It states this many octets more than it sends.
  Short {
    by: u8,
  },
}

/// A message of the client's on a socket.
#[derive(Arbitrary, Debug)]
pub enum Message {
  Init,
  Subscribe { id: u8, query: Query },
  Complete { id: u8 },
  Ping,
  Pong,
  NotJson,
  NoSuchType,
}

#[derive(Arbitrary, Debug, Clone, Copy)]
pub enum Acks {
  Whole,
  Hold,
  Pieces { seed: u8 },
  Paced { bytes_per_sec: u16 },
}

#[derive(Arbitrary, Debug, Clone, Copy)]
pub enum Authentication {
  Operator,
  Agent,
  Incurious,
  Foreign,
  Expiring { seconds: u8 },
  Expired,
  Forbidden,
  Unauthenticated,
  Quota { retry: bool },
}

/// The value of a field. A list is given to the fields that are lists, and to no other.
#[derive(Arbitrary, Debug, Clone, Copy)]
pub enum Value {
  Null,
  Int(i32),
  Text { length: u16 },
  List { length: u8 },
}

#[derive(Arbitrary, Debug, Clone, Copy)]
pub enum Sourced {
  Value(i32),
  End,
  Fail,
}

#[derive(Arbitrary, Debug, Clone, Copy)]
pub enum Download {
  NotFound,
  Forbidden,
  Failed,
  Whole { length: u16 },
  Unknown { length: u16 },
  Splice { length: u16 },
  Held { length: u16 },
  HeldUnknown { length: u16 },
  Empty { length: u16 },
  FailsAt { length: u16, octet: u16 },
  EndsAt { length: u16, octet: u16 },
}

/// Runs `script` on a new connection.
pub fn http(script: Script) -> Reach {
  let mut run = Run::new(script.setup, Harness::new(options::script(script.setup)));
  let reach = run.steps(script.steps);
  read::http(run.harness.output(), run.head);
  check::end(&mut run.harness);
  HTTP.count(reach);
  reach
}

/// Runs `script` on a connection that has just become a WebSocket. Unless the top bit of the setup
/// is set, it has been acknowledged too.
pub fn ws(script: Script) -> Reach {
  let options = options::script(script.setup);
  let harness = if script.setup & 0x80 == 0 {
    let mut harness = Harness::acked(options);
    harness.take_output_octets();
    harness
  } else {
    Harness::up(options)
  };
  let mut run = Run::new(script.setup, harness);
  let reach = run.steps(script.steps);
  read::frames(run.harness.output());
  check::end(&mut run.harness);
  WS.count(reach);
  reach
}

struct Run {
  harness: Harness,
  /// The client's side has ended, or the transport failed: nothing more is heard from it.
  eof: bool,
  reset: bool,
  /// A request with no body in its response may have been sent.
  head: bool,
}

impl Run {
  fn new(setup: u8, mut harness: Harness) -> Self {
    // Readers that the steps drive, in the place of those that read by themselves.
    if setup & 0x08 != 0 {
      for number in 0..16 {
        harness.reader(number, Reader::Never);
      }
    }
    // A disk that reports when a step says so.
    if setup & 0x10 != 0 {
      harness.spool(SpoolMode::Hold);
    }
    Self {
      harness,
      eof: false,
      reset: false,
      head: false,
    }
  }

  fn steps(&mut self, steps: Vec<Step>) -> Reach {
    let mut reach = Reach::default();
    for step in steps.into_iter().take(STEPS) {
      self.step(step);
      reach.see(&self.harness);
      check::assert_timed(&self.harness);
    }
    reach
  }

  /// Whether the client is still heard from.
  fn sends(&self) -> bool {
    !self.eof && !self.reset && !self.harness.is_transport_over()
  }

  fn feed(&mut self, octets: &[u8]) {
    if self.sends() {
      self.harness.feed(octets);
    }
  }

  fn step(&mut self, step: Step) {
    let harness = &mut self.harness;
    match step {
      Step::Request(request) => {
        self.head |= request.kind == Kind::Head;
        self.feed(&request.octets());
      }
      Step::Raw(octets) => {
        // It can be a `HEAD` of its own.
        self.head = true;
        self.feed(&octets);
      }
      Step::Frame {
        fin,
        opcode,
        payload,
      } => self.feed(&ws_frame(fin, opcode, &payload)),
      Step::Message(message) => self.feed(&ws_text(&message.text())),
      Step::Eof => {
        let sends = !self.eof && !self.reset && !harness.is_transport_over();
        if sends && harness.unread() == 0 && harness.read_buffer_open() {
          harness.eof();
          self.eof = true;
        }
      }
      Step::Reset => {
        if !self.reset && !harness.is_transport_over() {
          harness.reset();
          self.reset = true;
        }
      }
      Step::Shutdown { grace_ms } => harness.shutdown(u64::from(grace_ms)),
      // A long time passes at once, as for a loop that runs late: stepping through hours of
      // keep-alives would take the whole of a run's time.
      Step::Advance { ms } => {
        if ms < 120_000 {
          harness.advance(u64::from(ms));
        } else {
          harness.sleep(u64::from(ms));
          harness.tick();
        }
      }
      Step::Sleep { ms } => harness.sleep(u64::from(ms)),
      Step::Unix { by } => {
        let unix = harness.unix().saturating_add(i64::from(by));
        harness.set_unix(unix);
      }
      Step::Ack(acks) => {
        if !self.reset && !harness.is_transport_over() {
          harness.set_ack(match acks {
            Acks::Whole => Ack::Whole,
            Acks::Hold => Ack::Hold,
            Acks::Pieces { seed } => Ack::Pieces {
              seed: u64::from(seed),
            },
            Acks::Paced { bytes_per_sec } => Ack::Paced {
              bytes_per_sec: u32::from(bytes_per_sec),
            },
          });
          harness.settle();
        }
      }
      Step::Report { octets } => {
        let queued = harness.queued();
        if !self.reset && !harness.is_transport_over() && queued > 0 {
          harness.ack(1 + usize::from(octets) % queued);
        }
      }
      Step::Answer { ticket, how } => {
        if let Some(ticket) = pick(&harness.tickets(), ticket) {
          let answer = how.answer(harness.unix());
          harness.authenticate_ticket(ticket, answer);
        }
      }
      Step::Revoke { ticket } => {
        if let Some(ticket) = pick(&harness.tickets(), ticket) {
          harness.revoke(ticket, "a step");
        }
      }
      Step::Resolve { nth, value } => {
        let keys = harness.waiting_keys();
        if !keys.is_empty() {
          let index = usize::from(nth) % keys.len();
          let is_list = matches!(keys[index], "uploads" | "two");
          let token = harness.take_waiting(index);
          let value = value.value(is_list);
          harness.call(|connection, now| connection.handle_resolved(now, token, value));
          harness.settle();
        }
      }
      Step::Fail { nth } => {
        let waiting = harness.waiting_keys().len();
        if waiting > 0 {
          let token = harness.take_waiting(usize::from(nth) % waiting);
          harness.call(|connection, now| {
            connection.handle_field_error(now, token, FieldError::new("a step"));
          });
          harness.settle();
        }
      }
      Step::Source { nth, what } => {
        if let Some(op) = pick(&harness.asked_sources(), nth) {
          match what {
            Sourced::Value(n) => harness.give(op, TestValue::Int(n)),
            Sourced::End | Sourced::Fail => {
              harness.call(|connection, now| {
                let end = match what {
                  Sourced::Fail => SourceEnd::Error(FieldError::new("a step")),
                  _ => SourceEnd::Complete,
                };
                connection.handle_source_ended(now, op, end);
              });
              harness.settle();
            }
          }
        }
      }
      Step::Demand { upload, credit } => {
        if let Some(upload) = pick(&harness.known_uploads(), upload) {
          harness.demand(upload, u32::from(credit).max(1));
        }
      }
      Step::Release { upload } => {
        if let Some(upload) = pick(&harness.known_uploads(), upload) {
          harness.release(upload);
        }
      }
      Step::Spooled { part, octets } => {
        if let Some(part) = pick(&harness.spool_parts(), part) {
          let out = harness.unreported(part);
          let octets = u64::from(octets);
          if out > 0 {
            harness.written(part, 1 + octets % out);
          } else if harness.is_discarded(part) {
            // A report that comes too late.
            harness.written(part, 1 + octets);
          }
        }
      }
      Step::SpoolFails { part, full } => {
        if let Some(part) = pick(&harness.spool_parts(), part) {
          let error = if full {
            SpoolError::Full
          } else {
            SpoolError::Failed
          };
          harness.spool_fails(part, error);
        }
      }
      Step::Opened { what } => harness.download(what.opening()),
      Step::Data { octets } => {
        harness.answer_read(usize::from(octets));
      }
      Step::Ended { nth, ok } => {
        if ok {
          harness.end_unknown_read();
        } else if let Some(exchange) = pick(&harness.open_exchanges(), nth) {
          harness.fail_open(exchange);
        }
      }
    }
  }
}

/// The item that `index` picks among `items`, and none where there are none.
fn pick<T: Copy>(items: &[T], index: u8) -> Option<T> {
  let at = usize::from(index).checked_rem(items.len())?;
  items.get(at).copied()
}

impl Request {
  fn octets(&self) -> Vec<u8> {
    let mut fields: Vec<String> = Vec::new();
    match self.accept {
      Accept::Unstated => {}
      Accept::Json => fields.push("Accept: application/json".into()),
      Accept::Graphql => fields.push("Accept: application/graphql-response+json".into()),
      Accept::Stream => fields.push("Accept: text/event-stream".into()),
    }
    if self.expect {
      fields.push("Expect: 100-continue".into());
    }
    if self.close {
      fields.push("Connection: close".into());
    }
    let form = |fields: &mut Vec<String>| {
      fields.push("Content-Type: multipart/form-data; boundary=b".into());
      fields.push("GraphQL-Require-Preflight: 1".into());
    };
    let (line, body) = match self.kind {
      Kind::Post => {
        fields.push("Content-Type: application/json".into());
        let body = format!(r#"{{"query":"{}"}}"#, self.query.text());
        ("POST /graphql".to_owned(), body)
      }
      Kind::Get => {
        let query: String = self
          .query
          .text()
          .bytes()
          .map(|octet| format!("%{octet:02X}"))
          .collect();
        (format!("GET /graphql?query={query}"), String::new())
      }
      Kind::Form => {
        form(&mut fields);
        let query = match self.query {
          Query::Write | Query::TwoWrites => {
            "mutation ($f: Upload!) { write(v: 1) upload(file: $f) }"
          }
          Query::Slow | Query::Hello => "query ($f: Upload!) { peek(file: $f) }",
          _ => "mutation ($f: Upload!) { upload(file: $f) }",
        };
        let body = body(query, r#"{"f":null}"#, r#"{"0":["variables.f"]}"#, &["0"]);
        ("POST /graphql".to_owned(), body)
      }
      Kind::Twice | Kind::Pair => {
        form(&mut fields);
        let query = "mutation ($a: Upload!, $b: Upload!) { two(a: $a, b: $b) }";
        let variables = r#"{"a":null,"b":null}"#;
        let body = if self.kind == Kind::Twice {
          let map = r#"{"0":["variables.a","variables.b"]}"#;
          body(query, variables, map, &["0"])
        } else {
          let map = r#"{"0":["variables.a"],"1":["variables.b"]}"#;
          body(query, variables, map, &["0", "1"])
        };
        ("POST /graphql".to_owned(), body)
      }
      Kind::Download => ("GET /files/a".to_owned(), String::new()),
      Kind::Head => ("HEAD /files/a".to_owned(), String::new()),
      Kind::Preflight => {
        fields.push("Origin: http://a.test".into());
        fields.push("Access-Control-Request-Method: POST".into());
        ("OPTIONS /graphql".to_owned(), String::new())
      }
      Kind::Upgrade => {
        fields.push("Upgrade: websocket".into());
        fields.push("Connection: Upgrade".into());
        fields.push("Sec-WebSocket-Key: dGhlIHNhbXBsZSBub25jZQ==".into());
        fields.push("Sec-WebSocket-Version: 13".into());
        fields.push("Sec-WebSocket-Protocol: graphql-transport-ws".into());
        ("GET /graphql".to_owned(), String::new())
      }
      Kind::Elsewhere => ("GET /nope".to_owned(), String::new()),
    };
    let version = if self.version_10 { "1.0" } else { "1.1" };
    let has_body = !body.is_empty();
    let mut content = body.into_bytes();
    if has_body {
      match self.framing {
        Framing::Length => fields.push(format!("Content-Length: {}", content.len())),
        Framing::Short { by } => fields.push(format!(
          "Content-Length: {}",
          content.len() + usize::from(by)
        )),
        Framing::Chunked { size } => {
          fields.push("Transfer-Encoding: chunked".into());
          content = chunked(&content, usize::from(size).max(1));
        }
      }
    }
    let mut out = format!("{line} HTTP/{version}\r\nHost: x\r\n");
    for field in fields {
      out.push_str(&field);
      out.push_str("\r\n");
    }
    out.push_str("\r\n");
    let mut out = out.into_bytes();
    out.extend_from_slice(&content);
    out
  }
}

/// A form of `query`, whose files are the parts `names`.
fn body(query: &str, variables: &str, map: &str, names: &[&str]) -> String {
  let part = |name: &str, content: &str| {
    format!("--b\r\nContent-Disposition: form-data; name=\"{name}\"\r\n\r\n{content}\r\n")
  };
  let mut out = part(
    "operations",
    &format!(r#"{{"query":"{query}","variables":{variables}}}"#),
  );
  out += &part("map", map);
  for name in names {
    out += &part(name, "a file of a few octets");
  }
  out + "--b--\r\n"
}

fn chunked(content: &[u8], size: usize) -> Vec<u8> {
  let mut out = Vec::new();
  for chunk in content.chunks(size) {
    out.extend_from_slice(format!("{:x}\r\n", chunk.len()).as_bytes());
    out.extend_from_slice(chunk);
    out.extend_from_slice(b"\r\n");
  }
  out.extend_from_slice(b"0\r\n\r\n");
  out
}

impl Message {
  fn text(&self) -> String {
    let id = |id: u8| format!("s{}", id % 4);
    match *self {
      Self::Init => r#"{"type":"connection_init"}"#.into(),
      Self::Subscribe { id: n, query } => subscribe(&id(n), query.text()),
      Self::Complete { id: n } => format!(r#"{{"id":"{}","type":"complete"}}"#, id(n)),
      Self::Ping => r#"{"type":"ping"}"#.into(),
      Self::Pong => r#"{"type":"pong"}"#.into(),
      Self::NotJson => "{".into(),
      Self::NoSuchType => r#"{"type":"nope"}"#.into(),
    }
  }
}

impl Authentication {
  fn answer(self, unix: i64) -> Who {
    let challenge = || Challenge::new(b"Bearer").unwrap();
    let until = |seconds: i64| {
      who_until(
        Class::Operator,
        Some(Expiry {
          unix: unix.saturating_add(seconds),
          challenge: challenge(),
        }),
      )
    };
    match self {
      Self::Operator => who(Class::Operator),
      Self::Agent => who(Class::Agent),
      Self::Incurious => who(Class::Incurious),
      Self::Foreign => who(Class::Foreign),
      Self::Expiring { seconds } => until(i64::from(seconds)),
      Self::Expired => until(-1),
      Self::Forbidden => Err(Denial::Forbidden),
      Self::Unauthenticated => Err(Denial::Unauthenticated(challenge())),
      Self::Quota { retry } => Err(Denial::Quota {
        retry_after: retry.then_some(1),
      }),
    }
  }
}

impl Value {
  fn value(self, is_list: bool) -> TestValue {
    match self {
      Self::Null => TestValue::Null,
      Self::Int(n) => TestValue::Int(n),
      Self::Text { length } => TestValue::Text("x".repeat(usize::from(length))),
      Self::List { length } if is_list => {
        TestValue::List(iter::repeat_n(TestValue::Int(1), usize::from(length % 4)).collect())
      }
      Self::List { .. } => TestValue::Null,
    }
  }
}

impl Download {
  fn opening(self) -> Result<DownloadScript, DownloadError> {
    let (length, body, reads) = match self {
      Self::NotFound => return Err(DownloadError::NotFound),
      Self::Forbidden => return Err(DownloadError::Forbidden),
      Self::Failed => return Err(DownloadError::Failed),
      Self::Whole { length } => (length, Framed::Known, Reads::AtOnce),
      Self::Unknown { length } => (length, Framed::Unknown, Reads::AtOnce),
      Self::Splice { length } => (length, Framed::Splice, Reads::AtOnce),
      Self::Held { length } => (length, Framed::Known, Reads::Hold),
      Self::HeldUnknown { length } => (length, Framed::Unknown, Reads::Hold),
      Self::Empty { length } => (length, Framed::Known, Reads::Empty),
      Self::FailsAt { length, octet } => (
        length,
        Framed::Known,
        Reads::FailAt {
          octet: u64::from(octet),
        },
      ),
      Self::EndsAt { length, octet } => (
        length,
        Framed::Known,
        Reads::EndAt {
          octet: u64::from(octet),
        },
      ),
    };
    let length = usize::from(length);
    let stated = u64::try_from(length).unwrap();
    Ok(DownloadScript {
      representation: Representation {
        content_type: Box::from(&b"application/octet-stream"[..]),
        etag: None,
        last_modified_unix: None,
        extra_headers: Vec::new(),
        body: match body {
          Framed::Known => Body::Pull {
            length: Some(stated),
          },
          Framed::Unknown => Body::Pull { length: None },
          Framed::Splice => Body::Splice { length: stated },
        },
        seekable: true,
      },
      // Never an octet that could begin a response, which the reader of the output relies on.
      octets: (0..length).map(|i| u8::try_from(i % 64).unwrap()).collect(),
      reads,
    })
  }
}

/// How long a file says it is.
#[derive(Clone, Copy)]
enum Framed {
  Known,
  Unknown,
  Splice,
}
