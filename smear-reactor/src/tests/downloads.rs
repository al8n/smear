//! Files, from the application to the client's socket.

use core::num::NonZeroU32;
use std::{fs, net::SocketAddr, sync::Arc};

use graphql_http_proto::{Body, Options, RequestContext, RoutePath};

use super::{
  forms::{Place, octets},
  office::{Office, Opens, OpensAs},
  post,
  schema::{Field, Member, TestApp, TestSpace, TestValue},
  site::{Client, Site, pass, settle},
};
use crate::{
  Answer, AsyncHandler, AuthInput, Authorized, BoxFuture, Bytes, ConnectionId, Denial, FieldCx,
  Owned, SourceAnswer, SourceField, Ticket, Uploads,
};

fn options() -> Options {
  let prefix = RoutePath::new("/files").unwrap();
  Options::new().with_download_prefix(prefix)
}

/// A server on which `/files/a` is what `opens` says.
fn site(opens: Opens) -> Site {
  let site = Site::with(options());
  site.office.book().downloads.insert("a".to_owned(), opens);
  site
}

fn length(octets: &[u8]) -> u64 {
  u64::try_from(octets.len()).unwrap()
}

/// `octets`, pulled.
fn pulled(octets: &[u8]) -> Opens {
  Opens {
    body: Body::Pull {
      length: Some(length(octets)),
    },
    source: OpensAs::Pull(Arc::new(octets.to_vec())),
    waits: false,
  }
}

/// `octets`, from a file in `place`.
fn spliced(place: &Place, octets: &[u8]) -> Opens {
  let path = place.path().join("file");
  fs::write(&path, octets).unwrap();
  Opens {
    body: Body::Splice {
      length: length(octets),
    },
    source: OpensAs::File(path),
    waits: false,
  }
}

const GET: &str = "GET /files/a HTTP/1.1\r\nHost: x\r\n\r\n";

/// The head that `client` received, and what came behind it.
fn received(client: &Client) -> (String, Vec<u8>) {
  let received = client.pipe().received.clone();
  let end = received.windows(4).position(|window| window == b"\r\n\r\n");
  let end = end.expect("there is a head") + 4;
  let head = String::from_utf8(received[..end].to_vec()).unwrap();
  (head, received[end..].to_vec())
}

#[tokio::test(start_paused = true)]
async fn a_file_by_each_source() {
  let place = Place::new();
  let all = octets(1, 200_000);
  for opens in [pulled(&all), spliced(&place, &all)] {
    let site = site(opens);
    let client = site.enter();
    client.send(GET);
    pass(5).await;
    let (head, body) = received(&client);
    assert!(head.starts_with("HTTP/1.1 200 OK\r\n"), "{head}");
    assert_eq!(body, all);

    client.pipe().received.clear();
    client.send("GET /files/a HTTP/1.1\r\nHost: x\r\nRange: bytes=1000-\r\n\r\n");
    pass(5).await;
    let (head, body) = received(&client);
    assert!(head.starts_with("HTTP/1.1 206 "), "{head}");
    assert_eq!(body, all[1_000..]);
  }
}

#[tokio::test(start_paused = true)]
async fn a_socket_that_takes_little() {
  let place = Place::new();
  let all = octets(2, 1 << 20);
  for seed in 1..=8 {
    let site = site(spliced(&place, &all));
    let client = site.enter();
    client.pipe().seed = Some(seed);
    client.send(GET);
    pass(5).await;
    let (_, body) = received(&client);
    assert!(body == all, "seed {seed}");
  }
}

#[tokio::test(start_paused = true)]
async fn a_file_that_got_shorter() {
  let place = Place::new();
  let some = octets(3, 4_000);
  let mut opens = spliced(&place, &some);
  opens.body = Body::Splice { length: 10_000 };
  let site = site(opens);
  let client = site.enter();
  client.send(GET);
  pass(5).await;
  let (head, body) = received(&client);
  assert!(head.contains("\r\nContent-Length: 10000\r\n"), "{head}");
  assert_eq!(body, some);
  assert!(client.is_dropped());
  assert_eq!(site.closed(), 1);
}

#[tokio::test(start_paused = true)]
async fn a_source_that_disagrees() {
  let place = Place::new();
  let some = octets(4, 100);
  let mut splice = spliced(&place, &some);
  let mut pull = pulled(&some);
  core::mem::swap(&mut splice.source, &mut pull.source);
  for opens in [splice, pull] {
    let site = site(opens);
    let client = site.enter();
    client.send(GET);
    pass(5).await;
    let (head, _) = received(&client);
    assert!(head.starts_with("HTTP/1.1 500 "), "{head}");
  }
}

#[tokio::test(start_paused = true)]
async fn a_source_that_panics() {
  let opens = |source| Opens {
    source,
    ..pulled(&octets(5, 100))
  };
  let site_at_open = site(opens(OpensAs::Panics));
  let client = site_at_open.enter();
  client.send(GET);
  pass(5).await;
  let (head, _) = received(&client);
  assert!(head.starts_with("HTTP/1.1 500 "), "{head}");

  let site_at_read = site(opens(OpensAs::PanicsAtRead));
  let client = site_at_read.enter();
  client.send(GET);
  pass(5).await;
  let (head, body) = received(&client);
  assert!(head.starts_with("HTTP/1.1 200 OK\r\n"), "{head}");
  assert!(body.is_empty());
  assert!(client.is_dropped());
  assert_eq!(site_at_read.office.book().dropped, ["source"]);
}

fn never() -> Opens {
  Opens {
    source: OpensAs::Never,
    ..pulled(&octets(6, 100))
  }
}

#[tokio::test(start_paused = true)]
async fn closed_while_it_reads() {
  let site = site(never());
  let client = site.enter();
  client.send(GET);
  pass(5).await;
  assert!(site.office.book().dropped.is_empty());
  client.pipe().reset();
  pass(1).await;
  assert_eq!(site.office.book().dropped, ["source"]);
  assert_eq!(site.closed(), 1);
}

#[tokio::test(start_paused = true)]
async fn a_source_that_never_answers() {
  let site = site(never());
  let first = site.enter();
  first.send(GET);
  pass(5).await;
  let second = site.enter();
  second.send(&post("{ hello }"));
  pass(5).await;
  assert!(second.text().starts_with("HTTP/1.1 200 OK\r\n"));
  let (connection, ticket) = {
    let book = site.office.book();
    (book.asked[0].connection, book.asked[0].ticket)
  };
  site.revoker.revoke(connection, ticket, "withdrawn");
  pass(1).await;
  assert!(first.is_dropped());
  assert_eq!(site.office.book().dropped, ["source"]);
}

#[tokio::test(start_paused = true)]
async fn a_download_is_opened_for_its_own_principal() {
  let opens = Opens {
    waits: true,
    ..pulled(&octets(7, 100))
  };
  let site = site(opens);
  let clients = ["a", "b"].map(|name| {
    let client = site.enter();
    client.send(&format!(
      "GET /files/a HTTP/1.1\r\nHost: x\r\nAuthorization: {name}\r\n\r\n"
    ));
    client
  });
  pass(5).await;
  for name in ["b", "a"] {
    site.office.answer(&format!("open{name}"), TestValue::Null);
    pass(1).await;
  }
  let opened = site.office.book().opened.clone();
  let expected = ["b", "a"].map(|name| ("a".to_owned(), name.to_owned()));
  assert_eq!(opened, expected);
  for client in clients {
    assert!(client.text().starts_with("HTTP/1.1 200 OK\r\n"));
  }
}

/// A file ends by its connection where its client knows no chunks. A cut must not look like that.
#[tokio::test(start_paused = true)]
async fn a_cut_resets_where_the_end_is_the_connections() {
  let some = octets(8, 100_000);
  for is_cut in [false, true] {
    let opens = Opens {
      body: Body::Pull { length: None },
      ..pulled(&some)
    };
    let site = site(opens);
    let client = site.enter();
    client.pipe().room = if is_cut { 50_000 } else { usize::MAX };
    client.send("GET /files/a HTTP/1.0\r\nHost: x\r\n\r\n");
    pass(5).await;
    if is_cut {
      let (connection, ticket) = {
        let book = site.office.book();
        (book.asked[0].connection, book.asked[0].ticket)
      };
      site.revoker.revoke(connection, ticket, "withdrawn");
      pass(1).await;
    }
    assert!(client.is_dropped());
    assert_eq!(client.pipe().is_reset, is_cut);
    assert_eq!(client.pipe().is_closed, !is_cut);
    if !is_cut {
      assert_eq!(received(&client).1, some);
    }
  }
}

/// An application that writes nothing about downloads.
struct Plain(Office);

type Cx<'c> = FieldCx<'c, Bytes, TestSpace, RequestContext<TestApp>>;

impl AsyncHandler<TestApp> for Plain {
  fn begin(&self, cx: &RequestContext<TestApp>, uploads: &Uploads) -> (TestSpace, TestValue) {
    self.0.begin(cx, uploads)
  }

  fn field(&self, cx: &mut Cx<'_>, field: &Field<'_>) -> Answer<TestValue> {
    self.0.field(cx, field)
  }

  fn source(
    &self,
    cx: &mut Cx<'_>,
    field: &SourceField<'_, 'static, Bytes, TestValue, Owned<Bytes>>,
  ) -> SourceAnswer<TestValue> {
    self.0.source(cx, field)
  }

  fn authenticate(
    &self,
    connection: ConnectionId,
    ticket: Ticket,
    peer: SocketAddr,
    input: AuthInput,
  ) -> BoxFuture<'static, Result<Authorized<Member>, Denial>> {
    self.0.authenticate(connection, ticket, peer, input)
  }
}

#[tokio::test(start_paused = true)]
async fn nothing_to_download() {
  let office = Office::default();
  let options = crate::Options::new().with_machine(options());
  let site = Site::run(options, Plain(office.clone()), office, |door| door);
  let client = site.enter();
  client.send(GET);
  pass(5).await;
  let (head, _) = received(&client);
  assert!(head.starts_with("HTTP/1.1 404 "), "{head}");
}

/// A read of a file that is stuck is still its client's, and holds its place.
#[test]
fn a_stuck_file_holds_the_place() {
  let runtime = tokio::runtime::Builder::new_current_thread()
    .enable_all()
    .start_paused(true)
    .max_blocking_threads(1)
    .build()
    .unwrap();
  runtime.block_on(async {
    let place = Place::new();
    let options = crate::Options::new()
      .with_machine(options())
      .with_max_connections_per_address(NonZeroU32::MIN);
    let site = Site::open(options);
    let opens = spliced(&place, &octets(9, 100));
    let opens = [("a".to_owned(), opens)];
    site.office.book().downloads.extend(opens);
    pass(1).await;
    let (disk, stuck) = std::sync::mpsc::channel::<()>();
    let thread = tokio::task::spawn_blocking(move || stuck.recv().is_err());
    let client = site.enter();
    client.send(GET);
    settle().await;
    client.pipe().reset();
    settle().await;
    assert_eq!(site.closed(), 1);
    let refused = site.enter();
    refused.send(&post("{ hello }"));
    settle().await;
    assert!(refused.text().starts_with("HTTP/1.1 503 "));
    drop(disk);
    assert!(thread.await.unwrap());
    pass(1).await;
    let served = site.enter();
    served.send(&post("{ hello }"));
    pass(5).await;
    assert!(served.text().starts_with("HTTP/1.1 200 OK\r\n"));
  });
}
