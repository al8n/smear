use ::fulmar::proto::h1::{Connection, General, Item, Server};

use super::{ExchangeId, PartId, UploadId};

/// The ids of the exchanges one server connection reads from a pipelined pair of requests.
/// `ExchangeId` has no public constructor, so a real connection is the only source.
fn exchanges() -> Vec<ExchangeId> {
  let input = b"GET / HTTP/1.1\r\nHost: h\r\n\r\nGET /2 HTTP/1.1\r\nHost: h\r\n\r\n";
  let mut connection = Connection::<Server, General>::new();
  let mut items = connection.handle(input);
  let mut seen = Vec::new();
  while let Some(item) = items.next().unwrap() {
    if let Item::Head { exchange, .. } = item {
      seen.push(exchange);
    }
  }
  seen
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
