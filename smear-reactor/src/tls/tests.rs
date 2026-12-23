use core::time::Duration;
use std::{
  io::{self, Read as _},
  sync::Arc,
};

use graphql_http_proto::{Body, Options, RoutePath};
use rustls::{
  ClientConfig, ClientConnection, RootCertStore, ServerConfig,
  pki_types::{PrivateKeyDer, ServerName},
};

use super::{TlsListener, check, provider};
use crate::tests::{
  forms::{form, octets},
  office::{Office, Opens, OpensAs},
  post, post_with,
  schema::TestValue,
  site::{Client, Site, pass},
};

/// A configuration for `localhost`, and one of a client that trusts it.
fn configs() -> (ServerConfig, Arc<ClientConfig>) {
  let own = rcgen::generate_simple_self_signed(vec!["localhost".to_owned()]).unwrap();
  let certificate = own.cert.der().clone();
  let key = PrivateKeyDer::try_from(own.signing_key.serialize_der()).unwrap();
  let mut roots = RootCertStore::empty();
  roots.add(certificate.clone()).unwrap();
  let server = ServerConfig::builder_with_provider(provider())
    .with_safe_default_protocol_versions()
    .unwrap()
    .with_no_client_auth()
    .with_single_cert(vec![certificate], key)
    .unwrap();
  let client = ClientConfig::builder_with_provider(provider())
    .with_safe_default_protocol_versions()
    .unwrap()
    .with_root_certificates(roots)
    .with_no_client_auth();
  (server, Arc::new(client))
}

/// A server that speaks TLS, and what its clients trust.
struct Secure {
  site: Site,
  trusts: Arc<ClientConfig>,
}

impl Secure {
  fn open(options: Options) -> Self {
    let (config, trusts) = configs();
    let office = Office::default();
    let options = crate::Options::new().with_machine(options);
    let site = Site::run(options, office.clone(), office, |door| {
      TlsListener::new(door, Arc::new(config))
    });
    Self { site, trusts }
  }

  /// A client whose handshake is over.
  async fn enter(&self) -> TlsClient {
    let name = ServerName::try_from("localhost").unwrap();
    let mut client = TlsClient {
      socket: self.site.enter(),
      session: ClientConnection::new(Arc::clone(&self.trusts), name).unwrap(),
      taken: 0,
      received: Vec::new(),
      has_alert: false,
    };
    client.go(10).await;
    assert!(!client.session.is_handshaking());
    client
  }
}

/// A client that speaks TLS over a socket in memory.
struct TlsClient {
  socket: Client,
  session: ClientConnection,
  /// How much of what the socket received was given to the session.
  taken: usize,
  /// What the server said, decrypted.
  received: Vec<u8>,
  /// The server said that nothing more comes.
  has_alert: bool,
}

impl TlsClient {
  /// Lets `ms` pass, and reads and writes in each of them.
  async fn go(&mut self, ms: u64) {
    for _ in 0..ms {
      self.turn();
      pass(1).await;
    }
    self.turn();
  }

  fn turn(&mut self) {
    let sent = self.socket.pipe().received[self.taken..].to_vec();
    self.taken += sent.len();
    let mut sent = &sent[..];
    while !sent.is_empty() {
      self.session.read_tls(&mut sent).unwrap();
      self.session.process_new_packets().unwrap();
      let mut some = [0; 4_096];
      loop {
        match self.session.reader().read(&mut some) {
          Ok(0) => {
            self.has_alert = true;
            break;
          }
          Ok(octets) => self.received.extend_from_slice(&some[..octets]),
          Err(error) => {
            assert_eq!(error.kind(), io::ErrorKind::WouldBlock);
            break;
          }
        }
      }
    }
    let mut out = Vec::new();
    while self.session.wants_write() {
      self.session.write_tls(&mut out).unwrap();
    }
    if !out.is_empty() {
      self.socket.pipe().send_octets(&out);
    }
  }

  fn send(&mut self, octets: &[u8]) {
    // The session keeps no more than 64 KiB of these at once.
    for some in octets.chunks(16_384) {
      io::Write::write_all(&mut self.session.writer(), some).unwrap();
      self.turn();
    }
  }

  fn text(&self) -> String {
    String::from_utf8_lossy(&self.received).into_owned()
  }
}

const HELLO: &str = r#"{"data":{"hello":"world"}}"#;

fn download(octets: &[u8], body: Body) -> (String, Opens) {
  let opens = Opens {
    body,
    source: OpensAs::Pull(Arc::new(octets.to_vec())),
    waits: false,
  };
  ("a".to_owned(), opens)
}

fn options() -> Options {
  Options::new().with_download_prefix(RoutePath::new("/files").unwrap())
}

#[tokio::test(start_paused = true)]
async fn over_tls() {
  let secure = Secure::open(options());
  let mut client = secure.enter().await;
  for _ in 0..2 {
    client.received.clear();
    client.send(post("{ hello }").as_bytes());
    client.go(5).await;
    let text = client.text();
    assert!(text.starts_with("HTTP/1.1 200 OK\r\n"), "{text}");
    assert!(text.ends_with(HELLO), "{text}");
  }

  let file = octets(1, 300_000);
  let query = r#"{"query":"query ($f: Upload!) { upload(file: $f) }","variables":{"f":null}}"#;
  client.received.clear();
  client.send(&form(query, r#"{"0":["variables.f"]}"#, &[&file]));
  client.go(5).await;
  let text = client.text();
  assert!(
    text.ends_with(r#"{"data":{"upload":"0.txt:300000"}}"#),
    "{text}"
  );
  assert_eq!(secure.site.office.got(0).octets, file);

  let length = Some(300_000);
  let opens = download(&file, Body::Pull { length });
  secure.site.office.book().downloads.extend([opens]);
  client.received.clear();
  client.send(b"GET /files/a HTTP/1.1\r\nHost: x\r\n\r\n");
  client.go(5).await;
  assert!(client.received.ends_with(&file));

  client.received.clear();
  client.send(
    b"GET /graphql HTTP/1.1\r\nHost: x\r\nUpgrade: websocket\r\nConnection: Upgrade\r\n\
      Sec-WebSocket-Key: dGhlIHNhbXBsZSBub25jZQ==\r\nSec-WebSocket-Version: 13\r\n\
      Sec-WebSocket-Protocol: graphql-transport-ws\r\n\r\n",
  );
  client.go(5).await;
  let text = client.text();
  assert!(
    text.starts_with("HTTP/1.1 101 Switching Protocols\r\n"),
    "{text}"
  );
}

#[tokio::test(start_paused = true)]
async fn lingering_under_tls() {
  let secure = Secure::open(Options::new());
  let mut client = secure.enter().await;
  client.send(
    b"POST /graphql HTTP/1.1\r\nHost: x\r\nContent-Type: text/plain\r\n\
      Transfer-Encoding: chunked\r\n\r\n5\r\nhello\r\n",
  );
  client.go(5).await;
  let text = client.text();
  assert!(text.starts_with("HTTP/1.1 415 "), "{text}");
  assert!(client.has_alert);
  assert!(client.socket.pipe().is_closed);
  assert!(!client.socket.is_dropped());
  client.send(b"5\r\nhello\r\n");
  client.go(5).await;
  assert_eq!(client.socket.pipe().unread(), 0);
  client.session.send_close_notify();
  client.go(5).await;
  assert!(client.socket.is_dropped());
  assert!(!client.socket.pipe().is_reset);
}

#[tokio::test(start_paused = true)]
async fn a_handshake_that_never_ends() {
  let second = Duration::from_secs(1);
  let secure = Secure::open(Options::new().with_idle_timeout(second));
  let client = secure.site.enter();
  pass(998).await;
  assert!(!client.is_dropped());
  pass(4).await;
  assert!(client.is_dropped());
  assert_eq!(secure.site.closed(), 1);
}

#[tokio::test(start_paused = true)]
async fn a_handshake_that_fails() {
  let secure = Secure::open(Options::new());
  let client = secure.site.enter();
  client.send(&post("{ hello }"));
  pass(5).await;
  assert!(client.is_dropped());
  let mut other = secure.enter().await;
  other.send(post("{ hello }").as_bytes());
  other.go(5).await;
  assert!(other.text().ends_with(HELLO));
}

#[tokio::test(start_paused = true)]
async fn an_end_without_an_alert() {
  let secure = Secure::open(Options::new());
  let mut client = secure.enter().await;
  client.send(post("{ slow }").as_bytes());
  client.go(5).await;
  client.socket.pipe().half_close();
  client.go(5).await;
  assert!(secure.site.office.is_waiting("slow"));
  let done = TestValue::Text("done".to_owned());
  secure.site.office.answer("slow", done);
  client.go(5).await;
  let text = client.text();
  assert!(text.ends_with(r#"{"data":{"slow":"done"}}"#), "{text}");
}

#[tokio::test(start_paused = true)]
async fn a_clean_end_has_its_alert() {
  let secure = Secure::open(Options::new());
  let mut client = secure.enter().await;
  client.send(post_with("{ hello }", "Connection: close\r\n").as_bytes());
  client.go(5).await;
  assert!(client.text().ends_with(HELLO));
  assert!(client.has_alert);
  assert!(client.socket.pipe().is_closed);
  assert!(!client.socket.pipe().is_reset);
}

#[tokio::test(start_paused = true)]
async fn written_means_flushed_over_tls() {
  let secure = Secure::open(options());
  let length = Some(200_000);
  let opens = download(&octets(2, 200_000), Body::Pull { length });
  secure.site.office.book().downloads.extend([opens]);
  let mut client = secure.enter().await;
  // It stops reading with 40,000 octets to come, which rustls would take from the loop at once.
  let room = client.socket.pipe().received.len() + 160_000;
  client.socket.pipe().room = room;
  client.send(b"GET /files/a HTTP/1.1\r\nHost: x\r\n\r\n");
  client.go(5).await;
  pass(29_000).await;
  assert!(!client.socket.is_dropped());
  // The write stall is 30 s. A connection that is taken for idle would have 60.
  pass(1_100).await;
  assert!(client.socket.is_dropped());
}

#[tokio::test(start_paused = true)]
async fn a_cut_has_no_alert() {
  let secure = Secure::open(options());
  // More than the machine queues: a file that was given whole is not cut by a revocation.
  let opens = download(&octets(3, 1 << 20), Body::Pull { length: None });
  secure.site.office.book().downloads.extend([opens]);
  let mut client = secure.enter().await;
  let room = client.socket.pipe().received.len() + 100_000;
  client.socket.pipe().room = room;
  client.send(b"GET /files/a HTTP/1.0\r\nHost: x\r\n\r\n");
  client.go(5).await;
  assert!(client.received.len() > 50_000);
  let (connection, ticket) = {
    let book = secure.site.office.book();
    (book.asked[0].connection, book.asked[0].ticket)
  };
  secure.site.revoker.revoke(connection, ticket, "withdrawn");
  client.go(5).await;
  assert!(client.socket.is_dropped());
  assert!(client.socket.pipe().is_reset);
  assert_eq!(client.socket.pipe().closes, 0);
  assert!(!client.has_alert);
}

#[test]
fn a_protocol_that_is_not_spoken_is_refused() {
  let (mut config, _) = configs();
  assert!(check(&config).is_ok());
  config.alpn_protocols = vec![b"http/1.1".to_vec()];
  assert!(check(&config).is_ok());
  for other in ["h2", "http/1.0", "acme-tls/1"] {
    config.alpn_protocols = vec![b"http/1.1".to_vec(), other.as_bytes().to_vec()];
    let refused = check(&config).unwrap_err();
    assert_eq!(refused.kind(), io::ErrorKind::InvalidInput, "{other}");
  }
}

#[test]
fn early_data_is_refused() {
  let (mut config, _) = configs();
  assert_eq!(config.max_early_data_size, 0);
  config.max_early_data_size = 1;
  let refused = check(&config).unwrap_err();
  assert_eq!(refused.kind(), io::ErrorKind::InvalidInput);
}
