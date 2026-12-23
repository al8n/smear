//! The server on real sockets, over tokio.

use std::{future::Future, io, net::SocketAddr, num::NonZeroU32, time::Duration};

use agnostic_net::TcpStream as _;
use smear_reactor::{
  ConnectionId, Event, Options, ResponseHeaderError, Revoker, Server, ShutdownTrigger, Ticket,
  graphql_http_proto::StaleKind, shutdown,
};
use tokio::{
  io::{AsyncReadExt as _, AsyncWriteExt as _},
  net::{TcpListener, TcpStream},
  task::JoinHandle,
  time::{sleep, timeout},
};

/// What `office` calls the crate, whose own tests build it too.
use smear_reactor as reactor;

#[path = "../src/tests/office.rs"]
#[allow(dead_code, reason = "the crate's own tests use the rest")]
mod office;
#[path = "../src/tests/schema.rs"]
#[allow(dead_code, reason = "the crate's own tests use the rest")]
mod schema;

use office::{Office, Told};
use schema::{TestApp, TestValue, schemas};

const HELLO: &str = r#"{"data":{"hello":"world"}}"#;

/// Longer than anything here takes, on a busy machine too.
const LONG: Duration = Duration::from_secs(20);

struct Running {
  address: SocketAddr,
  office: Office,
  revoker: Revoker,
  trigger: ShutdownTrigger,
  serves: JoinHandle<io::Result<()>>,
}

async fn start(options: Options) -> Running {
  let listener = TcpListener::bind("127.0.0.1:0").await.unwrap();
  let address = listener.local_addr().unwrap();
  let office = Office::default();
  let options = options.resolve().unwrap();
  let server = Server::<TestApp, Office>::new(options, schemas(), office.clone());
  let revoker = server.revoker();
  let (trigger, shutdown) = shutdown();
  let listener = agnostic_net::tokio::TcpListener::from(listener);
  Running {
    address,
    office,
    revoker,
    trigger,
    serves: tokio::spawn(server.serve(listener, shutdown)),
  }
}

/// One connection at a time, and `refusing` more that are answered 503.
fn one(refusing: u32) -> Options {
  Options::new()
    .with_max_connections(NonZeroU32::MIN)
    .with_max_refusing(NonZeroU32::new(refusing).unwrap())
}

/// Waits until `holds`, and fails with `what` if that takes too long.
async fn until(what: &str, holds: impl Fn() -> bool) {
  let waits = async {
    while !holds() {
      sleep(Duration::from_millis(2)).await;
    }
  };
  within(what, waits).await;
}

async fn within<T>(what: &str, future: impl Future<Output = T>) -> T {
  let result = timeout(LONG, future).await;
  result.unwrap_or_else(|_| panic!("it takes too long: {what}"))
}

struct Client(TcpStream);

impl Client {
  async fn connect(running: &Running) -> Self {
    Self(TcpStream::connect(running.address).await.unwrap())
  }

  async fn ask(&mut self, query: &str) {
    let body = format!(r#"{{"query":"{query}"}}"#);
    let request = format!(
      "POST /graphql HTTP/1.1\r\nHost: x\r\nContent-Type: application/json\r\n\
       Content-Length: {}\r\n\r\n{body}",
      body.len()
    );
    self.0.write_all(request.as_bytes()).await.unwrap();
  }

  /// Reads until what was received ends with `end`.
  async fn read_to(&mut self, end: &str) -> String {
    let mut text = Vec::new();
    let reads = async {
      while !text.ends_with(end.as_bytes()) {
        let octet = self.0.read_u8().await.unwrap();
        text.push(octet);
      }
    };
    within(end, reads).await;
    String::from_utf8(text).unwrap()
  }

  /// Asks for `hello`, and reads the answer.
  async fn hello(&mut self) {
    self.ask("{ hello }").await;
    let text = self.read_to(HELLO).await;
    assert!(text.starts_with("HTTP/1.1 200 OK\r\n"), "{text}");
  }

  /// Reads until the server's end.
  async fn read_all(&mut self) -> String {
    let mut text = Vec::new();
    let read = within("the end", self.0.read_to_end(&mut text)).await;
    read.unwrap();
    String::from_utf8(text).unwrap()
  }

  /// Whether the connection has ended, in any way.
  async fn has_ended(&mut self) -> bool {
    let mut octet = [0];
    let read = within("the end", self.0.read(&mut octet)).await;
    read.map_or(true, |octets| octets == 0)
  }

  /// Is gone, without an end.
  fn reset(self) {
    let socket = agnostic_net::tokio::TcpStream::from(self.0);
    socket.set_linger(Some(Duration::ZERO)).unwrap();
  }
}

/// The question `nth` that was asked.
fn asked(office: &Office, nth: usize) -> (ConnectionId, Ticket) {
  let book = office.book();
  (book.asked[nth].connection, book.asked[nth].ticket)
}

fn is_closed(told: &Told) -> bool {
  matches!(told, Told::Closed(_))
}

/// `serve` returns, and without an error.
async fn assert_returns(serves: JoinHandle<io::Result<()>>) {
  let returned = within("`serve` returns", serves).await;
  returned.unwrap().unwrap();
}

#[tokio::test(flavor = "multi_thread")]
async fn serves_two_clients() {
  let running = start(Options::new()).await;
  let mut first = Client::connect(&running).await;
  let mut second = Client::connect(&running).await;
  first.hello().await;
  second.hello().await;
  let ids = [0, 1].map(|nth| asked(&running.office, nth).0);
  assert_ne!(ids[0], ids[1]);
}

#[tokio::test(flavor = "multi_thread")]
async fn a_login_sets_its_cookie() {
  let running = start(Options::new()).await;
  let mut client = Client::connect(&running).await;
  client.ask("mutation { login }").await;
  until("it is asked", || running.office.is_waiting("login")).await;
  let name = TestValue::Text("ada".to_owned());
  running.office.answer("login", name);
  let text = client.read_to(r#"{"data":{"login":"ada"}}"#).await;
  let cookie = "\r\nSet-Cookie: session=1; HttpOnly\r\n";
  assert!(text.contains(cookie), "{text}");
  // The application still has the handle.
  let late = running.office.book().headers[0].append("X-Late", "1");
  assert_eq!(late, Err(ResponseHeaderError::TooLate));
}

#[tokio::test(flavor = "multi_thread")]
async fn over_the_cap_a_503() {
  let running = start(one(1)).await;
  let mut first = Client::connect(&running).await;
  first.hello().await;
  let mut second = Client::connect(&running).await;
  second.ask("{ hello }").await;
  let text = second.read_all().await;
  assert!(
    text.starts_with("HTTP/1.1 503 Service Unavailable\r\n"),
    "{text}"
  );
  let is_refused = |told: &Told| *told == Told::Refused { answered: true };
  assert_eq!(running.office.told(is_refused), 1);
}

#[tokio::test(flavor = "multi_thread")]
async fn past_that_the_socket_closes() {
  let running = start(one(1)).await;
  let mut first = Client::connect(&running).await;
  first.hello().await;
  let _refused = Client::connect(&running).await;
  let is_refused = |answered| move |told: &Told| *told == Told::Refused { answered };
  until("one is refused", || {
    running.office.told(is_refused(true)) == 1
  })
  .await;
  let mut closed = Client::connect(&running).await;
  assert!(closed.has_ended().await);
  until("it is told", || running.office.told(is_refused(false)) == 1).await;
}

#[tokio::test(flavor = "multi_thread")]
async fn a_connection_gives_its_permit_back() {
  let running = start(one(1)).await;
  let mut first = Client::connect(&running).await;
  first.hello().await;
  drop(first);
  until("it is told", || running.office.told(is_closed) == 1).await;
  Client::connect(&running).await.hello().await;
}

#[tokio::test(flavor = "multi_thread")]
async fn a_mutation_holds_its_place() {
  let running = start(one(1)).await;
  let mut first = Client::connect(&running).await;
  first.ask("mutation { write(v: 1) }").await;
  until("it began", || running.office.is_waiting("write")).await;
  first.reset();
  // The server has to have met the reset, which nothing tells: time enough for it.
  sleep(Duration::from_millis(200)).await;
  let mut second = Client::connect(&running).await;
  second.ask("{ hello }").await;
  let text = second.read_all().await;
  assert!(text.starts_with("HTTP/1.1 503 "), "{text}");
  assert_eq!(running.office.told(is_closed), 0);
  running.office.answer("write", TestValue::Int(1));
  until("it is told", || running.office.told(is_closed) == 1).await;
  Client::connect(&running).await.hello().await;
}

#[tokio::test(flavor = "multi_thread")]
async fn a_revocation_names_its_connection() {
  let running = start(Options::new()).await;
  let mut first = Client::connect(&running).await;
  first.ask("{ slow }").await;
  until("the first runs", || running.office.is_waiting("slow")).await;
  let mut second = Client::connect(&running).await;
  second.hello().await;
  let (first_id, first_ticket) = asked(&running.office, 0);
  let (second_id, _) = asked(&running.office, 1);
  let notices = |id| move |told: &Told| matches!(told, Told::Notice(of, _) if *of == id);
  let before = running.office.told(notices(second_id));

  running.revoker.revoke(first_id, first_ticket, "withdrawn");
  let text = first.read_all().await;
  assert!(text.starts_with("HTTP/1.1 403 Forbidden\r\n"), "{text}");
  drop(first);
  until("the first ended", || running.office.told(is_closed) == 1).await;
  assert_eq!(running.office.told(notices(second_id)), before);

  running.revoker.revoke(second_id, first_ticket, "withdrawn");
  let is_stale = |told: &Told| match told {
    Told::Notice(of, Event::Stale { what, .. }) => *of == second_id && *what == StaleKind::Ticket,
    _ => false,
  };
  until("the second is told", || running.office.told(is_stale) == 1).await;
  running.revoker.revoke(first_id, first_ticket, "withdrawn");
  second.hello().await;
  assert_eq!(running.office.told(is_stale), 1);
}

#[tokio::test(flavor = "multi_thread")]
async fn a_revoker_taken_before_serve_works() {
  let running = start(Options::new()).await;
  let mut client = Client::connect(&running).await;
  client.ask("{ slow }").await;
  until("it runs", || running.office.is_waiting("slow")).await;
  let (connection, ticket) = asked(&running.office, 0);
  running
    .revoker
    .clone()
    .revoke(connection, ticket, "withdrawn");
  let text = client.read_all().await;
  assert!(text.starts_with("HTTP/1.1 403 Forbidden\r\n"), "{text}");
}

#[tokio::test(flavor = "multi_thread")]
async fn a_dropped_trigger_is_no_shutdown() {
  let running = start(Options::new()).await;
  let Running {
    address,
    office,
    revoker,
    trigger,
    serves,
  } = running;
  drop(trigger);
  sleep(Duration::from_millis(50)).await;
  assert!(!serves.is_finished());
  let mut late = Client(TcpStream::connect(address).await.unwrap());
  late.hello().await;
  drop((office, revoker));
}

#[tokio::test(flavor = "multi_thread")]
async fn a_shutdown_drains() {
  let running = start(Options::new()).await;
  let mut idle = Client::connect(&running).await;
  idle.hello().await;
  let mut busy = Client::connect(&running).await;
  busy.ask("{ slow }").await;
  until("it runs", || running.office.is_waiting("slow")).await;
  let Running {
    address,
    office,
    trigger,
    serves,
    ..
  } = running;
  trigger.trigger(LONG);
  assert!(idle.has_ended().await);
  // The listener is closed, whatever still runs.
  let refused = async {
    while TcpStream::connect(address).await.is_ok() {
      sleep(Duration::from_millis(2)).await;
    }
  };
  within("a new client is refused", refused).await;
  assert!(!serves.is_finished());
  office.answer("slow", TestValue::Text("done".to_owned()));
  let text = busy.read_all().await;
  assert!(text.contains("\r\nConnection: close\r\n"), "{text}");
  assert!(text.ends_with(r#"{"data":{"slow":"done"}}"#), "{text}");
  drop(busy);
  assert_returns(serves).await;
}

#[tokio::test(flavor = "multi_thread")]
async fn a_shutdown_ends_at_its_grace() {
  let grace = Duration::from_millis(300);
  for (query, field, leaves) in [
    ("{ slow }", "slow", false),
    ("mutation { write(v: 1) }", "write", true),
  ] {
    let running = start(Options::new()).await;
    let mut client = Client::connect(&running).await;
    client.ask(query).await;
    until("it runs", || running.office.is_waiting(field)).await;
    let stays = if leaves {
      client.reset();
      sleep(Duration::from_millis(100)).await;
      None
    } else {
      Some(client)
    };
    let Running {
      trigger, serves, ..
    } = running;
    let begun = std::time::Instant::now();
    trigger.trigger(grace);
    assert_returns(serves).await;
    assert!(begun.elapsed() >= grace, "{query}");
    drop(stays);
  }
}

#[tokio::test(flavor = "multi_thread")]
async fn a_dropped_serve_lets_connections_end() {
  let running = start(Options::new()).await;
  let mut client = Client::connect(&running).await;
  client.hello().await;
  running.serves.abort();
  let ended = within("it is dropped", running.serves).await;
  assert!(ended.is_err());
  client.hello().await;
  drop(client);
  until("it is told", || running.office.told(is_closed) == 1).await;
}

#[tokio::test(flavor = "multi_thread")]
async fn events_and_the_end_reach_the_application() {
  let running = start(Options::new()).await;
  let mut client = Client::connect(&running).await;
  client.hello().await;
  client.hello().await;
  let (connection, _) = asked(&running.office, 0);
  drop(client);
  let office = running.office.clone();
  running.trigger.trigger(LONG);
  assert_returns(running.serves).await;
  let told = office.book().told.clone();
  let [notices @ .., last] = &told[..] else {
    panic!("nothing was told");
  };
  assert_eq!(*last, Told::Closed(connection));
  let done = |told: &&Told| match told {
    Told::Notice(of, Event::ExchangeDone { status, .. }) => *of == connection && *status == 200,
    _ => false,
  };
  assert_eq!(notices.iter().filter(done).count(), 2, "{notices:?}");
  assert_eq!(told.iter().filter(|told| is_closed(told)).count(), 1);
}
