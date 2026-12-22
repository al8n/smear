use core::task::Context;
use std::sync::Arc;

use agnostic_lite::tokio::TokioRuntime;
use futures_util::task::noop_waker_ref;
use graphql_http_proto::{Body, Connection, Options, Representation, RoutePath, Transmit};

use super::{Conn, End, Half, host::SpliceError, is_quiet};
use crate::{
  clock::Clock,
  shutdown,
  tests::{
    app::{Script, schemas},
    pipe::Near,
  },
};

#[test]
fn quiet_asks_for_both_halves() {
  let halves = [(false, false), (false, true), (true, false), (true, true)];
  let halves = halves.map(|(is_armed, was_polled)| Half {
    is_armed,
    was_polled,
  });
  let mut quiet = Vec::new();
  for was_ready in [false, true] {
    for wants_poll in [false, true] {
      for read in halves {
        for write in halves {
          let end = End {
            was_ready,
            wants_poll,
            read,
            write,
          };
          if is_quiet(&end) {
            quiet.push(end);
          }
        }
      }
    }
  }
  // Each half is unarmed, or was polled.
  let covered = [halves[0], halves[1], halves[3]];
  let expected: Vec<End> = covered
    .into_iter()
    .flat_map(|read| {
      covered.map(|write| End {
        was_ready: false,
        wants_poll: false,
        read,
        write,
      })
    })
    .collect();
  assert_eq!(quiet, expected);
}

/// A file that the loop is to put into the socket, and whose reader gives no octet of it.
#[tokio::test(start_paused = true)]
async fn a_splice_that_gives_nothing() {
  // The machine is told of a file that failed, and cuts. A host that splices nothing is no host for
  // this connection.
  for (error, closes) in [(SpliceError::Source, 1), (SpliceError::Unsupported, 0)] {
    let prefix = RoutePath::new("/files").unwrap();
    let options = Options::new().with_download_prefix(prefix);
    let clock = Clock::<TokioRuntime>::new();
    let machine = Connection::new(Arc::new(options), schemas(), clock.now());
    let (script, desk) = Script::new();
    let (near, pipe) = Near::<{ usize::MAX }>::new();
    let (_trigger, shutdown) = shutdown();
    let mut conn = Conn::new(machine, script, near, clock, shutdown);
    let mut cx = Context::from_waker(noop_waker_ref());
    desk.lock().unwrap().splice = error;
    let request = "GET /files/a HTTP/1.1\r\nHost: x\r\n\r\n";
    pipe.lock().unwrap().send(request);
    assert!(conn.poll(&mut cx).is_pending());

    let exchange = desk.lock().unwrap().download.expect("a file is asked for");
    let file = Representation {
      content_type: Box::from(&b"text/plain"[..]),
      etag: None,
      last_modified_unix: None,
      extra_headers: Vec::new(),
      body: Body::Splice { length: 5 },
      seekable: false,
    };
    let now = conn.clock.now();
    conn.machine.handle_download_opened(now, exchange, Ok(file));
    assert!(matches!(conn.machine.transmit(), Transmit::Bytes(_)));
    assert!(conn.poll(&mut cx).is_ready());
    let pipe = pipe.lock().unwrap();
    assert!(pipe.is_dropped);
    assert_eq!(pipe.closes, closes);
    assert!(pipe.text().starts_with("HTTP/1.1 200 OK\r\n"));
  }
}
