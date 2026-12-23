//! What a refused or broken request leaves behind.

use graphql_http_proto::{DropReason, EndReason, LimitKind, Options, TransportState};

use crate::{
  app::Class,
  harness::{Event, Harness, assert_output, who},
  reply::{
    CLOSE, G, GET_J, NO_BODY, SLOW, VARY, asks_for, hello, post, post_head, post_hello, reply,
    request, statuses,
  },
};

#[test]
fn a_refused_request_leaves_the_connection_usable() {
  let variables =
    r#"{"query":"query ($n: Int!) { big(n: $n) }","variables":{"n":null}}"#.to_owned();
  let rows = [
    (post(&asks_for("{ hello(")), Class::Operator, 400),
    (post(&asks_for("{ nope }")), Class::Operator, 400),
    (
      post(&asks_for("query A { hello } query B { hello }")),
      Class::Operator,
      400,
    ),
    (post(&variables), Class::Operator, 400),
    (
      post(&asks_for("subscription { ticks }")),
      Class::Operator,
      400,
    ),
    (
      request("GET /graphql?query=mutation%7Bwrite%7D", &[]),
      Class::Operator,
      405,
    ),
    (
      post(&asks_for("{ __schema { queryType { name } } }")),
      Class::Incurious,
      400,
    ),
  ];
  let mut harness = Harness::new(Options::new());
  let mut expected: Vec<u16> = Vec::new();
  for (request, class, status) in rows {
    harness.feed(request.as_bytes());
    harness.authenticate(who(class));
    expected.push(status);
    assert_eq!(statuses(&harness), expected, "{request}");
    let media = if status == 405 { GET_J } else { G };
    assert!(harness.take_output().contains(media), "{request}");

    harness.feed(post_hello().as_bytes());
    harness.authenticate(who(Class::Operator));
    expected.push(200);
    assert_eq!(harness.take_output(), hello(G), "after {request}");
  }
  assert_eq!(statuses(&harness), expected);
  assert_eq!(harness.transport(), TransportState::Open);
  let refused = Event::OpDropped {
    reason: DropReason::Refused,
  };
  let dropped = harness.events().iter().filter(|&&event| event == refused);
  assert_eq!(dropped.count(), 2);
}

#[test]
fn a_broken_body_ends_what_runs() {
  let head = request(SLOW, &["Transfer-Encoding: chunked"]);
  let rows = [
    (
      Options::new(),
      "zz\r\n",
      reply("400 Bad Request", &[NO_BODY, CLOSE], ""),
      400,
      TransportState::CloseAfterFlush,
    ),
    (
      Options::new().with_max_body_bytes(10),
      "b\r\naaaaaaaaaaa\r\n",
      reply("413 Content Too Large", &[NO_BODY, VARY, CLOSE], ""),
      413,
      TransportState::Lingering,
    ),
  ];
  for (options, broken, expected, status, level) in rows {
    let mut harness = Harness::new(options);
    harness.feed(head.as_bytes());
    harness.authenticate(who(Class::Operator));
    assert_eq!(harness.asked(), 1);
    harness.feed(broken.as_bytes());
    assert_output(&harness, &expected, broken);
    assert_eq!(statuses(&harness), [status]);
    assert_eq!(harness.transport(), level);
    let ended: Vec<EndReason> = harness.ended().iter().map(|(_, reason)| *reason).collect();
    assert_eq!(ended, [EndReason::Closed]);
    let limit = Event::LimitHit {
      limit: LimitKind::RequestBody,
    };
    assert_eq!(harness.events().contains(&limit), status == 413);
  }
}

#[test]
fn a_body_cut_short_ends_its_exchange() {
  for ends_first in [false, true] {
    let mut harness = Harness::new(Options::new());
    harness.feed(post_head(21, &[]).as_bytes());
    harness.feed(b"{\"query\":\"");
    if ends_first {
      harness.eof();
      assert_eq!(harness.transport(), TransportState::Open);
    }
    harness.authenticate(who(Class::Operator));
    if !ends_first {
      harness.eof();
    }
    assert_eq!(harness.transport(), TransportState::CloseAfterFlush);
    assert_output(&harness, "", "a body cut short");
    assert!(harness.events().is_empty());
    assert_eq!(harness.begun(), 0);
  }
}
