//! The server on real sockets, over smol.

use std::{
  net::SocketAddr,
  time::{Duration, Instant},
};

use agnostic_net::TcpStream as _;
use smear_reactor::{Options, ResponseHeaderError, Server, shutdown};
use smol::{
  Timer,
  io::{AsyncReadExt as _, AsyncWriteExt as _},
  net::{TcpListener, TcpStream},
};

/// What `office` calls the crate, whose own tests build it too.
use smear_reactor as reactor;

#[path = "../src/tests/office.rs"]
#[allow(dead_code, reason = "the crate's own tests use the rest")]
mod office;
#[path = "../src/tests/schema.rs"]
#[allow(dead_code, reason = "the crate's own tests use the rest")]
mod schema;

use office::Office;
use schema::{TestApp, TestValue, schemas};

/// Runs `clients` against a server, which then shuts down.
fn serves(clients: impl AsyncFnOnce(SocketAddr, &Office)) {
  smol::block_on(async {
    let listener = TcpListener::bind("127.0.0.1:0").await.unwrap();
    let address = listener.local_addr().unwrap();
    let office = Office::default();
    let options = Options::new().resolve().unwrap();
    let server = Server::<TestApp, Office>::new(options, schemas(), office.clone());
    let (trigger, shutdown) = shutdown();
    let listener = agnostic_net::smol::TcpListener::from(listener);
    let serves = smol::spawn(server.serve(listener, shutdown));
    clients(address, &office).await;
    trigger.trigger(Duration::from_secs(5));
    serves.await.unwrap();
  });
}

/// Asks for `query`, as the last request of the connection.
async fn ask(client: &mut TcpStream, query: &str) {
  let body = format!(r#"{{"query":"{query}"}}"#);
  let request = format!(
    "POST /graphql HTTP/1.1\r\nHost: x\r\nConnection: close\r\n\
     Content-Type: application/json\r\nContent-Length: {}\r\n\r\n{body}",
    body.len()
  );
  client.write_all(request.as_bytes()).await.unwrap();
}

/// Sends a keep-alive GraphQL POST with extra header lines (each ending in `\r\n`).
async fn post_with(client: &mut TcpStream, query: &str, extra_headers: &str) {
  let body = format!(r#"{{"query":"{query}"}}"#);
  let request = format!(
    "POST /graphql HTTP/1.1\r\nHost: x\r\nContent-Type: application/json\r\n{extra_headers}\
     Content-Length: {}\r\n\r\n{body}",
    body.len()
  );
  client.write_all(request.as_bytes()).await.unwrap();
}

/// Ends the socket with a reset so the server drops its in-flight operations at once.
fn reset(client: TcpStream) {
  let socket = agnostic_net::smol::TcpStream::from(client);
  socket.set_linger(Some(Duration::ZERO)).unwrap();
}

/// Waits until `holds`, and fails with `what` if that takes too long.
async fn until(what: &str, holds: impl Fn() -> bool) {
  let deadline = Instant::now() + Duration::from_secs(20);
  while !holds() {
    assert!(Instant::now() < deadline, "it takes too long: {what}");
    Timer::after(Duration::from_millis(2)).await;
  }
}

/// Reads the answer, which is a result.
async fn answer(client: &mut TcpStream) -> String {
  let mut text = String::new();
  client.read_to_string(&mut text).await.unwrap();
  assert!(text.starts_with("HTTP/1.1 200 OK\r\n"), "{text}");
  text
}

#[test]
fn serves_two_clients() {
  serves(async |address, office| {
    let mut clients = [
      TcpStream::connect(address).await.unwrap(),
      TcpStream::connect(address).await.unwrap(),
    ];
    for client in &mut clients {
      ask(client, "{ hello }").await;
      let text = answer(client).await;
      assert!(text.ends_with(r#"{"data":{"hello":"world"}}"#), "{text}");
    }
    let book = office.book();
    assert_ne!(book.asked[0].connection, book.asked[1].connection);
  });
}

#[test]
fn a_login_sets_its_cookie() {
  serves(async |address, office| {
    let mut client = TcpStream::connect(address).await.unwrap();
    ask(&mut client, "mutation { login }").await;
    while !office.is_waiting("login") {
      Timer::after(Duration::from_millis(2)).await;
    }
    office.answer("login", TestValue::Text("ada".to_owned()));
    let text = answer(&mut client).await;
    let cookie = "\r\nSet-Cookie: session=1; HttpOnly\r\n";
    assert!(text.contains(cookie), "{text}");
    assert!(text.ends_with(r#"{"data":{"login":"ada"}}"#), "{text}");
    // The application still has the handle.
    let late = office.book().headers[0].append("X-Late", "1");
    assert_eq!(late, Err(ResponseHeaderError::TooLate));
  });
}

#[test]
fn a_cancelled_pending_field_drop_panic_does_not_end_the_server() {
  serves(async |address, office| {
    let mut client = TcpStream::connect(address).await.unwrap();
    post_with(&mut client, "{ pending_drop_panics }", "").await;
    until("field is pending", || {
      office.is_waiting("pending_drop_panics")
    })
    .await;
    reset(client);
    until("field was dropped", || {
      office
        .book()
        .dropped
        .iter()
        .any(|key| key == "pending_drop_panics")
    })
    .await;
    let mut second = TcpStream::connect(address).await.unwrap();
    ask(&mut second, "{ hello }").await;
    let text = answer(&mut second).await;
    assert!(text.ends_with(r#"{"data":{"hello":"world"}}"#), "{text}");
  });
}

#[test]
fn a_cancelled_pending_subscription_drop_panic_does_not_end_the_server() {
  serves(async |address, office| {
    let mut client = TcpStream::connect(address).await.unwrap();
    post_with(
      &mut client,
      "subscription { pending_drop_panics }",
      "Accept: text/event-stream\r\n",
    )
    .await;
    until("stream is pending", || {
      office.is_waiting("pending_drop_panics")
    })
    .await;
    reset(client);
    until("stream was dropped", || {
      office
        .book()
        .dropped
        .iter()
        .any(|key| key == "pending_drop_panics")
    })
    .await;
    let mut second = TcpStream::connect(address).await.unwrap();
    ask(&mut second, "{ hello }").await;
    let text = answer(&mut second).await;
    assert!(text.ends_with(r#"{"data":{"hello":"world"}}"#), "{text}");
  });
}
