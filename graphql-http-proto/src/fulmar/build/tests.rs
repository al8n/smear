use ::fulmar::proto::h1::{Error, Refusal};

use super::Protos;
use crate::options::Options;

#[test]
fn protos_h1_applies_body_and_chunk_framing_limits() {
  let opts = Options::new()
    .with_max_body_bytes(10)
    .with_max_chunk_framing_bytes(8);
  let protos = Protos::new(&opts);

  // Body exceeding `max_body_bytes` (10) is refused with `Refusal::BodyTooLarge { limit: 10 }`.
  let mut conn = protos.h1();
  let mut items =
    conn.handle(b"POST /graphql HTTP/1.1\r\nHost: h\r\nContent-Length: 11\r\n\r\n0123456789a");
  let mut saw_body_refusal = false;
  while let Some(item) = items.next().transpose() {
    if let Err(Error::Refused(Refusal::BodyTooLarge { limit, .. })) = item {
      assert_eq!(limit, 10);
      saw_body_refusal = true;
      break;
    }
  }
  assert!(
    saw_body_refusal,
    "expected h1-proto to refuse body > 10 bytes"
  );

  // Chunk framing exceeding `max_chunk_framing_bytes` (8) is refused with `ChunkFramingTooLarge`.
  let mut conn = protos.h1();
  let mut items = conn.handle(
    b"POST /graphql HTTP/1.1\r\nHost: h\r\nTransfer-Encoding: chunked\r\n\r\n\
      1\r\na\r\n1\r\nb\r\n1\r\nc\r\n0\r\n\r\n",
  );
  let mut saw_framing_refusal = false;
  while let Some(item) = items.next().transpose() {
    if let Err(Error::Refused(Refusal::ChunkFramingTooLarge { limit, .. })) = item {
      assert_eq!(limit, 8);
      saw_framing_refusal = true;
      break;
    }
  }
  assert!(
    saw_framing_refusal,
    "expected h1-proto to refuse chunk framing > 8 bytes"
  );
}
