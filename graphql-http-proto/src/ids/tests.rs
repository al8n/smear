use ::fulmar::proto::h1::{BodyPlan, Connection, General, Item, Server};

use super::{ExchangeId, PartId, UploadId};

const LENGTH_0: &[(&str, &[u8])] = &[("Content-Length", b"0")];

/// Feeds `input` and returns the exchanges whose head it yielded, and how many bytes were consumed.
fn heads(connection: &mut Connection<Server, General>, input: &[u8]) -> (Vec<ExchangeId>, usize) {
  let mut items = connection.handle(input);
  let mut seen = Vec::new();
  while let Some(item) = items.next().unwrap() {
    if let Item::Head { exchange, .. } = item {
      seen.push(exchange);
    }
  }
  (seen, items.consumed())
}

/// The ids of the first two exchanges one server connection reads. `ExchangeId` has no public
/// constructor, so a real connection is the only source.
///
/// h1-proto keeps a pipelined request unconsumed until the response before it is written (RFC 9112
/// §9.3.2), so the second head comes from offering the held bytes again after a response.
fn exchanges() -> [ExchangeId; 2] {
  let request = b"GET / HTTP/1.1\r\nHost: h\r\n\r\n";
  let pipelined = [request.as_slice(), request.as_slice()].concat();
  let mut connection = Connection::<Server, General>::new();

  let (first, consumed) = heads(&mut connection, &pipelined);
  assert_eq!(
    first.len(),
    1,
    "expected the first request's head alone, with the pipelined one held back until a response"
  );
  assert_eq!(
    consumed,
    request.len(),
    "expected exactly the first request consumed, and the second left in the buffer"
  );

  let mut out = [0u8; 64];
  connection
    .send_response(200, b"OK", LENGTH_0, BodyPlan::None, &mut out)
    .unwrap();

  let (second, _) = heads(&mut connection, pipelined.get(consumed..).unwrap());
  assert_eq!(
    second.len(),
    1,
    "expected the held request's head once the response before it was written"
  );
  [first[0], second[0]]
}

#[test]
fn a_part_reads_back_what_it_was_made_from() {
  let ids = exchanges();
  let part = PartId::new(ids[1], 3);
  assert_eq!(part.exchange(), ids[1]);
  assert_eq!(part.file(), 3);

  let upload = UploadId::new(part, 5);
  assert_eq!(upload.part(), part);
  assert_eq!(upload.path(), 5);
}

#[test]
fn ids_order_by_exchange_then_file_then_path() {
  let ids = exchanges();
  assert!(ids[0] < ids[1]);

  assert!(PartId::new(ids[0], 9) < PartId::new(ids[1], 0));
  assert!(PartId::new(ids[0], 0) < PartId::new(ids[0], 1));

  let part = PartId::new(ids[0], 0);
  assert!(UploadId::new(part, 0) < UploadId::new(part, 1));
  assert!(UploadId::new(part, 7) < UploadId::new(PartId::new(ids[0], 1), 0));
}
