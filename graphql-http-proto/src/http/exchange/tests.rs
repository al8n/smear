use core::num::NonZeroU64;
use std::sync::Arc;

use ::fulmar::proto::h1::{Item, Version};

use super::{BodySide, Content, Exchange};
use crate::{
  RequestHead, ResponseMedia,
  app::tests::MockApp,
  fulmar::respond::H1,
  http::{decide::Asks, negotiate::Media, status::ReplyHead},
};

/// Reads the head of `request`, and what h1-proto says of its content right after: the octets it
/// announces, and whether the request ends there.
fn read(request: &str) -> (Content, Option<u64>, bool) {
  let mut h1 = H1::new();
  let mut items = h1.handle(request.as_bytes());
  let Some(Item::Head { view, .. }) = items.next().unwrap() else {
    panic!("no head");
  };
  let content = Content::of(&RequestHead::keep(&view));
  let consumed = items.consumed();
  let announced = h1.body_progress().unwrap().announced;
  let mut items = h1.handle(&request.as_bytes()[consumed..]);
  let ends = matches!(items.next().unwrap(), Some(Item::ExchangeComplete { .. }));
  (content, announced, ends)
}

fn post(framing: &str) -> String {
  format!("POST /graphql HTTP/1.1\r\nHost: x\r\n{framing}\r\n")
}

#[test]
fn a_declared_length_is_what_h1_proto_announces() {
  let five = Content::Counted(NonZeroU64::new(5).unwrap());
  for framing in ["Content-Length: 5\r\n", "Content-Length: 5, 5\r\n"] {
    assert_eq!(read(&post(framing)), (five, Some(5), false), "{framing:?}");
  }
}

#[test]
fn a_request_without_content_ends_at_its_head() {
  for framing in ["", "Content-Length: 0\r\n"] {
    let (content, _, ends) = read(&post(framing));
    assert_eq!((content, ends), (Content::None, true), "{framing:?}");
  }
}

#[test]
fn a_chunked_request_declares_no_length() {
  assert_eq!(
    read(&post("Transfer-Encoding: chunked\r\n")),
    (Content::Chunked, None, false)
  );
}

#[test]
fn a_declared_length_costs_no_memory() {
  let request = post("Content-Length: 1048576\r\n");
  let mut h1 = H1::new();
  let mut items = h1.handle(request.as_bytes());
  let Some(Item::Head { exchange, view, .. }) = items.next().unwrap() else {
    panic!("no head");
  };
  let mut exchange = Exchange::<MockApp>::new(
    exchange,
    Arc::new(RequestHead::keep(&view)),
    Version::Http11,
    ReplyHead {
      vary: None,
      cors: None,
    },
    Asks::Graphql(Media::Json(ResponseMedia::Json)),
  );
  exchange.read_content();
  exchange.take_content(b"a");
  let BodySide::Json(body) = &exchange.body else {
    panic!("the content is not read");
  };
  assert_eq!(body.as_slice(), b"a");
  assert!(body.capacity() < 65_536, "{} octets", body.capacity());
}
