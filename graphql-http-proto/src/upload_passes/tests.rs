use ::fulmar::proto::h1::Item;

use super::UploadPasses;
use crate::{PartId, UploadError, UploadId, fulmar::respond::H1};

#[test]
fn the_second_attach_is_taken() {
  let mut h1 = H1::new();
  let mut items = h1.handle(b"GET / HTTP/1.1\r\nHost: x\r\n\r\n");
  let Some(Item::Head { exchange, .. }) = items.next().unwrap() else {
    panic!("no head");
  };
  let part = PartId::new(exchange, 0);
  let (first, second) = (UploadId::new(part, 0), UploadId::new(part, 1));

  let mut passes = UploadPasses::new();
  assert!(!passes.holds(first));
  assert_eq!(passes.attach(first), Ok(()));
  assert!(passes.holds(first));
  assert_eq!(passes.attach(first), Err(UploadError::Taken));
  assert!(!passes.holds(second));
  assert_eq!(passes.attach(second), Ok(()));
}
