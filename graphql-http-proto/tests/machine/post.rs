//! Requests in a POST.

use graphql_http_proto::{EndReason, Options, TransportState};

use crate::{
  app::Class,
  harness::{Harness, Seen, check, who},
  reply::{
    G, J, JSON, NO_BODY, VARY, asks_for, hello, json, one_error, post, post_hello, reply, request,
    statuses,
  },
};

#[test]
fn a_query_is_answered() {
  assert_eq!(asks_for("{ hello }").len(), 21);
  check(
    Options::new,
    |harness| {
      harness.feed(post_hello().as_bytes());
      harness.authenticate(who(Class::Operator));
      assert_eq!(harness.transport(), TransportState::Open);
      assert!(matches!(
        harness.actions(),
        [
          Seen::Authenticate { .. },
          Seen::OpEnded {
            reason: EndReason::Complete,
            ..
          },
        ]
      ));
      assert_eq!(statuses(harness), [200]);
    },
    &reply(
      "200 OK",
      &[G, "Content-Length: 26", VARY],
      r#"{"data":{"hello":"world"}}"#,
    ),
  );
}

#[test]
fn null_parameters_are_absent() {
  let nulls = r#"{"query":"{ hello }","variables":null,"operationName":null,"extensions":null}"#;
  let unknown = r#"{"query":"{ hello }","id":7}"#;
  check(
    Options::new,
    |harness| {
      for body in [nulls, unknown] {
        harness.feed(post(body).as_bytes());
        harness.authenticate(who(Class::Operator));
      }
    },
    &hello(G).repeat(2),
  );
}

#[test]
fn a_request_that_is_not_well_formed_is_400() {
  let deep = format!(
    r#"{{"query":"{{ hello }}","x":{}{}}}"#,
    "[".repeat(65),
    "]".repeat(65)
  );
  let bodies: [&[u8]; 12] = [
    b"",
    b"{",
    b"[]",
    b"{}",
    br#"{"query":null}"#,
    br#"{"query":1}"#,
    br#"{"query":"{ hello }","variables":[]}"#,
    br#"{"query":"{ hello }","operationName":1}"#,
    br#"{"query":"{ hello }","extensions":1}"#,
    b"{\"query\":\"\xff\"}",
    br#"{"query":"{ hello }","query":"{ hello }"}"#,
    deep.as_bytes(),
  ];
  for body in bodies {
    for accept in [
      "Accept: application/json",
      "Accept: application/graphql-response+json",
    ] {
      let length = format!("Content-Length: {}", body.len());
      let mut octets = request("POST /graphql", &[JSON, accept, &length]).into_bytes();
      octets.extend_from_slice(body);
      let mut harness = Harness::new(Options::new());
      harness.feed(&octets);
      harness.authenticate(who(Class::Operator));
      one_error(&harness.take_output(), "400 Bad Request", J);
      assert_eq!(harness.transport(), TransportState::Open);
      assert_eq!(harness.begun(), 0);
    }
  }
}

/// `query` in a POST, answered in `media` with `status`.
fn refused(query: &str, accept: &str, status: &str, media: &str) -> String {
  let body = asks_for(query);
  let length = format!("Content-Length: {}", body.len());
  let head = request("POST /graphql", &[JSON, accept, &length]);
  let mut harness = Harness::new(Options::new());
  harness.feed((head + &body).as_bytes());
  harness.authenticate(who(Class::Operator));
  assert_eq!(harness.transport(), TransportState::Open);
  one_error(&harness.take_output(), status, media)
}

/// Each `Accept`, and what a refused document is answered with under it.
const MEDIA: [(&str, &str, &str); 2] = [
  (
    "Accept: application/graphql-response+json",
    "400 Bad Request",
    G,
  ),
  ("Accept: application/json", "200 OK", J),
];

#[test]
fn a_refused_document_follows_the_media() {
  for (accept, status, media) in MEDIA {
    let body = refused("{ nope }", accept, status, media);
    let place = r#""locations":[{"line":1,"column":3}]"#;
    assert!(body.contains(place), "{body}");
  }
}

#[test]
fn a_subscription_needs_a_stream() {
  for (accept, status, media) in MEDIA {
    assert_eq!(
      refused("subscription { ticks }", accept, status, media),
      r#"{"errors":[{"message":"a subscription needs an event stream or a WebSocket"}]}"#
    );
  }
}

#[test]
fn a_field_that_fails_is_a_result() {
  check(
    Options::new,
    |harness| {
      harness.feed(post(&asks_for("{ slow }")).as_bytes());
      harness.authenticate(who(Class::Operator));
      harness.fail("slow", "no");
    },
    &json(
      "200 OK",
      G,
      concat!(
        r#"{"errors":[{"message":"no","locations":[{"line":1,"column":3}],"path":["slow"]}],"#,
        r#""data":{"slow":null}}"#
      ),
    ),
  );
}

#[test]
fn a_foreign_class_is_500() {
  check(
    Options::new,
    |harness| {
      harness.feed(post_hello().as_bytes());
      harness.authenticate(who(Class::Foreign));
      assert_eq!(harness.transport(), TransportState::Open);
      assert_eq!(harness.begun(), 0);
    },
    &reply("500 Internal Server Error", &[NO_BODY, VARY], ""),
  );
}
