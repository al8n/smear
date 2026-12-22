//! The server on real sockets, over TLS.

use std::{sync::Arc, time::Duration};

use agnostic_net::tokio::{TcpListener as Listener, TcpStream as Stream};
use futures_rustls::{TlsConnector, client::TlsStream};
use futures_util::io::{AsyncReadExt as _, AsyncWriteExt as _};
use smear_reactor::{
  Options, Server, graphql_http_proto as machine, shutdown,
  tls::{
    provider,
    rustls::{
      ClientConfig, RootCertStore, ServerConfig,
      pki_types::{PrivateKeyDer, ServerName},
    },
  },
};
use tokio::{
  net::{TcpListener, TcpStream},
  time::timeout,
};

/// What `office` calls the crate, whose own tests build it too.
use smear_reactor as reactor;

#[path = "../src/tests/office.rs"]
#[allow(dead_code, reason = "the crate's own tests use the rest")]
mod office;
#[path = "../src/tests/schema.rs"]
#[allow(dead_code, reason = "the crate's own tests use the rest")]
mod schema;

use office::{Office, Opens, OpensAs};
use schema::{TestApp, schemas};

const LONG: Duration = Duration::from_secs(20);

/// A configuration for `localhost`, and a client that trusts it.
fn configs() -> (ServerConfig, TlsConnector) {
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
  (server, TlsConnector::from(Arc::new(client)))
}

async fn connect(connector: &TlsConnector, address: std::net::SocketAddr) -> TlsStream<Stream> {
  let socket = Stream::from(TcpStream::connect(address).await.unwrap());
  let name = ServerName::try_from("localhost").unwrap();
  connector.connect(name, socket).await.unwrap()
}

/// An end is an end, and a cut is an error.
#[tokio::test(flavor = "multi_thread")]
async fn a_client_can_tell_a_cut_from_an_end() {
  let (config, connector) = configs();
  let prefix = machine::RoutePath::new("/files").unwrap();
  let options = machine::Options::new().with_download_prefix(prefix);
  let options = Options::new().with_machine(options).resolve().unwrap();
  let office = Office::default();
  let opens = |source| Opens {
    body: machine::Body::Pull { length: None },
    source,
    waits: false,
  };
  let downloads = [
    (
      "whole".to_owned(),
      opens(OpensAs::Pull(Arc::new(vec![7; 100_000]))),
    ),
    ("never".to_owned(), opens(OpensAs::Never)),
  ];
  office.book().downloads.extend(downloads);
  let server = Server::<TestApp, Office>::new(options, schemas(), office.clone());
  let revoker = server.revoker();
  let listener = TcpListener::bind("127.0.0.1:0").await.unwrap();
  let address = listener.local_addr().unwrap();
  let (trigger, shutdown) = shutdown();
  let serves = tokio::spawn(server.serve_tls(Listener::from(listener), Arc::new(config), shutdown));

  let mut client = connect(&connector, address).await;
  let request = b"GET /files/whole HTTP/1.0\r\nHost: x\r\n\r\n";
  client.write_all(request).await.unwrap();
  client.flush().await.unwrap();
  let mut whole = Vec::new();
  let read = timeout(LONG, client.read_to_end(&mut whole)).await;
  read.unwrap().unwrap();
  assert!(whole.ends_with(&[7; 100_000]));

  let mut client = connect(&connector, address).await;
  let request = b"GET /files/never HTTP/1.0\r\nHost: x\r\n\r\n";
  client.write_all(request).await.unwrap();
  client.flush().await.unwrap();
  let mut first = [0; 1];
  timeout(LONG, client.read_exact(&mut first))
    .await
    .unwrap()
    .unwrap();
  let (connection, ticket) = {
    let book = office.book();
    (book.asked[1].connection, book.asked[1].ticket)
  };
  revoker.revoke(connection, ticket, "withdrawn");
  let mut rest = Vec::new();
  let read = timeout(LONG, client.read_to_end(&mut rest)).await;
  assert!(read.unwrap().is_err());

  trigger.trigger(Duration::ZERO);
  timeout(LONG, serves).await.unwrap().unwrap().unwrap();
}

/// A configuration that offers `h2` is refused before anything is accepted.
#[tokio::test]
async fn h2_is_refused() {
  let (mut config, _) = configs();
  config.alpn_protocols = vec![b"h2".to_vec(), b"http/1.1".to_vec()];
  let options = Options::new().resolve().unwrap();
  let server = Server::<TestApp, Office>::new(options, schemas(), Office::default());
  let listener = TcpListener::bind("127.0.0.1:0").await.unwrap();
  let (_trigger, shutdown) = shutdown();
  let serves = server.serve_tls(Listener::from(listener), Arc::new(config), shutdown);
  let refused = timeout(LONG, serves).await.unwrap().unwrap_err();
  assert_eq!(refused.kind(), std::io::ErrorKind::InvalidInput);
}
