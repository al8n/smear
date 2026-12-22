//! The server on real sockets, over smol.

use smear_reactor::{Options, Server, shutdown};
use smol::{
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
use schema::{TestApp, schemas};

#[test]
fn serves_two_clients() {
  smol::block_on(async {
    let listener = TcpListener::bind("127.0.0.1:0").await.unwrap();
    let address = listener.local_addr().unwrap();
    let office = Office::default();
    let options = Options::new().resolve().unwrap();
    let server = Server::<TestApp, Office>::new(options, schemas(), office.clone());
    let (trigger, shutdown) = shutdown();
    let listener = agnostic_net::smol::TcpListener::from(listener);
    let serves = smol::spawn(server.serve(listener, shutdown));
    let mut clients = [
      TcpStream::connect(address).await.unwrap(),
      TcpStream::connect(address).await.unwrap(),
    ];
    let body = r#"{"query":"{ hello }"}"#;
    let request = format!(
      "POST /graphql HTTP/1.1\r\nHost: x\r\nConnection: close\r\n\
       Content-Type: application/json\r\nContent-Length: {}\r\n\r\n{body}",
      body.len()
    );
    for client in &mut clients {
      client.write_all(request.as_bytes()).await.unwrap();
      let mut text = String::new();
      client.read_to_string(&mut text).await.unwrap();
      assert!(text.starts_with("HTTP/1.1 200 OK\r\n"), "{text}");
      assert!(text.ends_with(r#"{"data":{"hello":"world"}}"#), "{text}");
    }
    {
      let book = office.book();
      assert_ne!(book.asked[0].connection, book.asked[1].connection);
    }
    drop(clients);
    trigger.trigger(std::time::Duration::from_secs(5));
    serves.await.unwrap();
  });
}
