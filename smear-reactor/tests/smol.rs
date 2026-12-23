//! The server on real sockets, over smol.

use std::{net::SocketAddr, time::Duration};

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
