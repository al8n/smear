use core::num::NonZeroU32;

use ::fulmar::proto::h1::Item;

use super::{Fields, H1, Plan, RespondError, body, error_head, finish, framing, head, interim};
use crate::{
  connection::transmit::{Transmit, TxQueue},
  http::date::imf_fixdate,
};

fn make_tx() -> TxQueue {
  TxQueue::new(NonZeroU32::new(262_144).unwrap())
}

fn feed_ok(conn: &mut H1, input: &[u8]) {
  let mut items = conn.handle(input);
  while let Some(item) = items.next().unwrap() {
    let _ = item;
  }
}

#[test]
fn interim_writes_an_empty_reason() {
  let mut conn = H1::new();
  let mut tx = make_tx();

  let req =
    b"POST /graphql HTTP/1.1\r\nHost: h\r\nContent-Length: 2\r\nExpect: 100-continue\r\n\r\n";
  let mut saw_expect = false;
  {
    let mut items = conn.handle(req);
    while let Some(item) = items.next().unwrap() {
      if matches!(item, Item::ExpectContinue { .. }) {
        saw_expect = true;
      }
    }
  }
  assert!(saw_expect);

  interim(&mut conn, 100, &Fields(&[]), &mut tx).unwrap();
  assert_eq!(tx.head(), Transmit::Bytes(b"HTTP/1.1 100 \r\n\r\n"));
}

#[test]
fn a_204_states_no_content_length() {
  let mut conn = H1::new();
  let mut tx = make_tx();
  feed_ok(&mut conn, b"OPTIONS /graphql HTTP/1.1\r\nHost: h\r\n\r\n");

  let refused = head(
    &mut conn,
    204,
    b"No Content",
    &Fields(&[("Content-Length", b"0")]),
    Plan::Empty,
    &mut tx,
  );
  assert!(matches!(refused, Err(RespondError::InvalidState(_))));
  assert_eq!(tx.head(), Transmit::Empty);
  assert_eq!(tx.bytes(), 0);

  head(
    &mut conn,
    204,
    b"No Content",
    &Fields(&[]),
    Plan::Empty,
    &mut tx,
  )
  .unwrap();
  assert_eq!(
    tx.head(),
    Transmit::Bytes(b"HTTP/1.1 204 No Content\r\n\r\n")
  );
}

#[test]
fn an_empty_body_states_content_length_zero() {
  let mut conn = H1::new();
  let mut tx = make_tx();
  feed_ok(&mut conn, b"GET /nope HTTP/1.1\r\nHost: h\r\n\r\n");

  let refused = head(
    &mut conn,
    404,
    b"Not Found",
    &Fields(&[]),
    Plan::Empty,
    &mut tx,
  );
  assert!(matches!(refused, Err(RespondError::InvalidState(_))));
  assert_eq!(tx.head(), Transmit::Empty);

  head(
    &mut conn,
    404,
    b"Not Found",
    &Fields(&[("Content-Length", b"0")]),
    Plan::Empty,
    &mut tx,
  )
  .unwrap();
  assert_eq!(
    tx.head(),
    Transmit::Bytes(b"HTTP/1.1 404 Not Found\r\nContent-Length: 0\r\n\r\n")
  );
}

#[test]
fn error_head_lets_fulmar_append_close() {
  let mut conn = H1::new();
  let mut tx = make_tx();

  {
    let mut items = conn.handle(b"BAD_REQUEST_LINE\r\n\r\n");
    assert!(
      items.next().is_err(),
      "malformed request line must latch Protocol error"
    );
  }

  let date = imf_fixdate(1_700_000_000).unwrap();

  // Stating `Connection` of our own is refused and queues nothing, leaving the error answer unspent.
  let refused = error_head(
    &mut conn,
    400,
    b"Bad Request",
    &Fields(&[
      ("Content-Length", b"0"),
      ("Date", &date),
      ("Connection", b"close"),
    ]),
    &mut tx,
  );
  assert!(matches!(refused, Err(RespondError::InvalidState(_))));
  assert_eq!(tx.head(), Transmit::Empty);
  assert_eq!(tx.bytes(), 0);

  error_head(
    &mut conn,
    400,
    b"Bad Request",
    &Fields(&[("Content-Length", b"0"), ("Date", &date)]),
    &mut tx,
  )
  .unwrap();

  let expected = b"HTTP/1.1 400 Bad Request\r\n\
                   Content-Length: 0\r\n\
                   Date: Tue, 14 Nov 2023 22:13:20 GMT\r\n\
                   Connection: close\r\n\r\n";
  assert_eq!(tx.head(), Transmit::Bytes(expected));
}

#[test]
fn buffer_too_small_grows_once() {
  let mut conn = H1::new();
  let mut tx = make_tx();
  feed_ok(&mut conn, b"GET /graphql HTTP/1.1\r\nHost: h\r\n\r\n");

  // A head larger than `INITIAL_HEAD_CAP` triggers `BufferTooSmall`, grows the tail run to `need`,
  // and succeeds on the retry.
  let long_value = vec![b'x'; super::INITIAL_HEAD_CAP];
  head(
    &mut conn,
    200,
    b"OK",
    &Fields(&[("Content-Length", b"0"), ("X-Pad", &long_value)]),
    Plan::Empty,
    &mut tx,
  )
  .unwrap();

  let Transmit::Bytes(written) = tx.head() else {
    panic!("expected queued response bytes");
  };
  assert!(written.starts_with(b"HTTP/1.1 200 OK\r\nContent-Length: 0\r\nX-Pad: "));
  assert!(written.ends_with(b"\r\n\r\n"));
  assert_eq!(written.len(), tx.bytes());

  // Directly prove `encode_into_tx` retries exactly once when a small tail reservation returns
  // `BufferTooSmall`.
  let mut conn2 = H1::new();
  let mut tx2 = make_tx();
  feed_ok(&mut conn2, b"GET /graphql HTTP/1.1\r\nHost: h\r\n\r\n");
  let fields: &[(&str, &[u8])] = &[("Content-Length", b"0")];
  let mut attempts = 0usize;
  super::encode_into_tx(&mut tx2, 8, |out| {
    attempts += 1;
    conn2
      .send_response(200, b"OK", fields, ::fulmar::proto::h1::BodyPlan::None, out)
      .map(|n| (n, ()))
  })
  .unwrap();
  assert_eq!(attempts, 2, "expected one BufferTooSmall retry");
  assert_eq!(
    tx2.head(),
    Transmit::Bytes(b"HTTP/1.1 200 OK\r\nContent-Length: 0\r\n\r\n")
  );

  // An unrepresentable `BufferTooSmall { need: usize::MAX, .. }` must propagate as
  // `RespondError::InvalidState` without panicking or mutating queued bytes.
  let mut tx3 = make_tx();
  tx3.push_run(b"existing");
  let err = super::encode_into_tx::<()>(&mut tx3, 8, |out| {
    Err(::fulmar::proto::h1::Error::BufferTooSmall {
      need: usize::MAX,
      have: out.len(),
    })
  });
  assert!(matches!(err, Err(RespondError::InvalidState(_))));
  assert_eq!(tx3.bytes(), 8);
  assert_eq!(tx3.head(), Transmit::Bytes(b"existing"));
}

#[test]
fn a_preflight_head_fits_the_first_reservation() {
  let mut conn = H1::new();
  let mut tx = make_tx();
  feed_ok(&mut conn, b"OPTIONS /graphql HTTP/1.1\r\nHost: h\r\n\r\n");

  let date = imf_fixdate(1_700_000_000).unwrap();
  head(
    &mut conn,
    204,
    b"No Content",
    &Fields(&[
      ("Date", &date),
      ("Access-Control-Allow-Origin", b"https://app.example.com"),
      ("Access-Control-Allow-Credentials", b"true"),
      ("Access-Control-Allow-Methods", b"GET, POST"),
      (
        "Access-Control-Allow-Headers",
        b"Content-Type, Authorization, GraphQL-Require-Preflight, Apollo-Require-Preflight, X-Apollo-Operation-Name",
      ),
      ("Access-Control-Max-Age", b"600"),
      (
        "Vary",
        b"Origin, Access-Control-Request-Method, Access-Control-Request-Headers",
      ),
    ]),
    Plan::Empty,
    &mut tx,
  )
  .unwrap();
  assert!(
    tx.bytes() <= super::INITIAL_HEAD_CAP,
    "a preflight head of {} bytes is encoded twice",
    tx.bytes()
  );
}

#[test]
fn body_writes_what_send_body_writes() {
  type Case = (&'static [(&'static str, &'static [u8])], Plan);
  let cases: [Case; 3] = [
    (&[("Content-Length", b"300")], Plan::Counted(300)),
    (&[("Transfer-Encoding", b"chunked")], Plan::Chunked),
    (&[], Plan::CloseDelimited),
  ];
  let first = [b'a'; 280];
  let parts: [&[u8]; 3] = [&first, b"", &[b'b'; 20]];

  for (fields, plan) in cases {
    let open = || {
      let mut conn = H1::new();
      let mut tx = make_tx();
      feed_ok(&mut conn, b"GET /graphql HTTP/1.1\r\nHost: h\r\n\r\n");
      head(&mut conn, 200, b"OK", &Fields(fields), plan, &mut tx).unwrap();
      (conn, tx)
    };

    let (mut conn, mut tx) = open();
    let (mut reference, mut expected) = open();
    for part in parts {
      body(&mut conn, &[part], &mut tx).unwrap();
      let mut out = [0u8; 512];
      let written = reference.send_body(part, &mut out).unwrap();
      expected.push_run(&out[..written]);
    }
    assert_eq!(tx.head(), expected.head(), "under {plan:?}");
    assert_eq!(tx.bytes(), expected.bytes());

    // One octet past a counted body is refused, and nothing of it is queued.
    if matches!(plan, Plan::Counted(_)) {
      let refused = body(&mut conn, &[b"x"], &mut tx);
      assert!(matches!(refused, Err(RespondError::InvalidState(_))));
      assert_eq!(tx.bytes(), expected.bytes());
    }
  }
}

#[test]
fn body_framing_and_finish_encode_chunked_and_counted_responses() {
  // Chunked framing + splice prefix/suffix + finish.
  let mut conn = H1::new();
  let mut tx = make_tx();
  feed_ok(&mut conn, b"GET /file HTTP/1.1\r\nHost: h\r\n\r\n");

  head(
    &mut conn,
    200,
    b"OK",
    &Fields(&[("Transfer-Encoding", b"chunked")]),
    Plan::Chunked,
    &mut tx,
  )
  .unwrap();
  let frame = framing(&mut conn, 16, &mut tx).unwrap();
  assert_eq!(frame.suffix, b"\r\n");
  tx.push_run(b"0123456789abcdef");
  tx.push_run(frame.suffix);
  finish(&mut conn, &mut tx).unwrap();

  assert_eq!(
    tx.head(),
    Transmit::Bytes(
      b"HTTP/1.1 200 OK\r\nTransfer-Encoding: chunked\r\n\r\n10\r\n0123456789abcdef\r\n0\r\n\r\n"
    )
  );

  // Counted body via `body` + `finish`.
  let mut conn = H1::new();
  let mut tx = make_tx();
  feed_ok(&mut conn, b"GET /graphql HTTP/1.1\r\nHost: h\r\n\r\n");
  head(
    &mut conn,
    200,
    b"OK",
    &Fields(&[("Content-Length", b"5")]),
    Plan::Counted(5),
    &mut tx,
  )
  .unwrap();
  body(&mut conn, &[b"hello"], &mut tx).unwrap();
  finish(&mut conn, &mut tx).unwrap();
  assert_eq!(
    tx.head(),
    Transmit::Bytes(b"HTTP/1.1 200 OK\r\nContent-Length: 5\r\n\r\nhello")
  );
}
