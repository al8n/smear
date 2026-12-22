use ::fulmar::proto::h1::{Error, Item};

use super::{is_last_of, took_the_end};
use crate::fulmar::respond::H1;

#[test]
fn a_chunk_ends_what_its_item_covers() {
  let input = b"5\r\nhello\r\n";
  let chunk = &input[3..8];
  assert!(is_last_of(&input[..8], chunk));
  // More is covered than the chunk, and less than all of it.
  assert!(!is_last_of(input, chunk));
  assert!(!is_last_of(&input[..7], chunk));
}

#[test]
fn the_end_of_input_brings_no_item() {
  assert!(took_the_end(&Ok(None)));
  assert!(!took_the_end(&Err(Error::InvalidState("it has failed"))));
  let mut h1 = H1::new();
  let mut items = h1.handle(b"GET / HTTP/1.1\r\nHost: x\r\n\r\n");
  assert!(matches!(items.next(), Ok(Some(Item::Head { .. }))));
  let complete = items.next();
  assert!(matches!(complete, Ok(Some(Item::ExchangeComplete { .. }))));
  assert!(!took_the_end(&complete));
}
