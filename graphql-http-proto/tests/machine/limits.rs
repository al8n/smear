//! What one request and one result may cost.

use graphql_http_proto::{EndReason, LimitKind, Options, TransportState};

use crate::{
  app::Class,
  harness::{Event, Harness, assert_output, check, who},
  reply::{
    ACCEPT_G, CLOSE, G, JSON, NO_BODY, VARY, asks_for, hello, one_error, post, reply, request,
    statuses,
  },
};

#[test]
fn a_document_has_a_limit() {
  for (length, admitted) in [(131_073, false), (131_072, true)] {
    let query = format!("{{ hello }}{}", " ".repeat(length - "{ hello }".len()));
    let mut harness = Harness::new(Options::new());
    harness.feed(post(&asks_for(&query)).as_bytes());
    harness.authenticate(who(Class::Operator));
    if admitted {
      assert_eq!(harness.take_output(), hello(G));
    } else {
      one_error(&harness.take_output(), "400 Bad Request", G);
    }
  }
}

fn hit(harness: &Harness, limit: LimitKind) -> bool {
  harness.events().contains(&Event::LimitHit { limit })
}

#[test]
fn a_result_has_a_limit() {
  let result = |n: usize| {
    let mut harness = Harness::new(Options::new());
    harness.feed(post(&asks_for(&format!("{{ big(n: {n}) }}"))).as_bytes());
    harness.authenticate(who(Class::Operator));
    harness
  };

  let mut harness = result(16_777_197);
  let output = harness.take_output();
  let (head, body) = output.split_once("\r\n\r\n").unwrap();
  assert!(head.contains("\r\nContent-Length: 16777216\r\n"), "{head}");
  assert_eq!(body.len(), 16_777_216);
  assert_eq!(statuses(&harness), [200]);

  let harness = result(16_777_198);
  assert_output(
    &harness,
    &reply("500 Internal Server Error", &[NO_BODY, VARY], ""),
    "one octet too many",
  );
  assert_eq!(harness.ended()[0].1, EndReason::Failed);
  assert!(hit(&harness, LimitKind::ResponseBytes));
  assert_eq!(harness.transport(), TransportState::Open);
}

/// The head of a chunked POST.
fn chunked() -> String {
  request(
    "POST /graphql",
    &[JSON, ACCEPT_G, "Transfer-Encoding: chunked"],
  )
}

#[test]
fn chunked_content_over_the_limit_is_413() {
  let chunk = format!("10000\r\n{}\r\n", "a".repeat(65_536));
  check(
    Options::new,
    |harness| {
      harness.feed(chunked().as_bytes());
      harness.authenticate(who(Class::Operator));
      for _ in 0..16 {
        harness.feed(chunk.as_bytes());
        assert_eq!(harness.transport(), TransportState::Open);
      }
      harness.feed(b"1\r\na\r\n");
      assert_eq!(harness.transport(), TransportState::Lingering);
      assert!(hit(harness, LimitKind::RequestBody));
    },
    &reply("413 Content Too Large", &[NO_BODY, VARY, CLOSE], ""),
  );
}

#[test]
fn chunk_framing_has_a_budget() {
  check(
    || Options::new().with_max_chunk_framing_bytes(64),
    |harness| {
      harness.feed(chunked().as_bytes());
      harness.authenticate(who(Class::Operator));
      harness.feed(format!("1;x={}\r\na\r\n", "a".repeat(100)).as_bytes());
      assert!(hit(harness, LimitKind::ChunkFraming));
    },
    &reply("400 Bad Request", &[NO_BODY, VARY, CLOSE], ""),
  );
}
