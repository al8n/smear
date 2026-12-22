//! Requests in a query string.

use graphql_http_proto::{Options, TransportState};

use crate::{
  app::Class,
  harness::{Harness, check, who},
  reply::{ACCEPT_G, G, GET_J, VARY, hello, json, one_error, post_hello, reply, request},
};

/// Sends `GET /graphql{query}` to a new connection as the operator, and hands out the harness.
fn asked(query: &str) -> Harness {
  let mut harness = Harness::new(Options::new());
  harness.feed(request(&format!("GET /graphql{query}"), &[]).as_bytes());
  harness.authenticate(who(Class::Operator));
  assert_eq!(harness.transport(), TransportState::Open, "{query}");
  harness
}

#[test]
fn a_query_string_is_decoded() {
  for query in [
    "?query=%7B%20hello%20%7D",
    "?query=%7B+hello+%7D",
    "?query=%7B%20hello%20%7D&variables=&operationName=&extensions=",
    "?query=%7B%20hello%20%7D&variables=null&extensions=null",
    "?query=%7B%20hello%20%7D&x=1",
  ] {
    assert_eq!(asked(query).take_output(), hello(GET_J), "{query}");
  }
}

#[test]
fn a_get_takes_variables_and_a_name() {
  let query = "?query=query%20Q(%24n%3AInt!)%7Bbig(n%3A%24n)%7D&variables=%7B%22n%22%3A3%7D";
  assert_eq!(
    asked(&format!("{query}&operationName=Q")).take_output(),
    json("200 OK", GET_J, r#"{"data":{"big":"xxx"}}"#)
  );
  let mut harness = asked(&format!("{query}&operationName=null"));
  one_error(&harness.take_output(), "200 OK", GET_J);
}

#[test]
fn a_query_string_that_is_not_well_formed_is_400() {
  for query in [
    "",
    "?query=%7Bhello%7D&query=%7Bhello%7D",
    "?query=%00",
    "?query=%FF",
    "?query=%7Bhello%7D&variables=1",
    "?query=%7Bhello%7D&variables=%7B",
  ] {
    one_error(&asked(query).take_output(), "400 Bad Request", GET_J);
  }
}

#[test]
fn a_mutation_over_get_is_405() {
  let mut harness = asked("?query=mutation%7Bwrite%7D");
  let body = r#"{"errors":[{"message":"Cannot perform mutations over GET"}]}"#;
  let length = format!("Content-Length: {}", body.len());
  assert_eq!(
    harness.take_output(),
    reply(
      "405 Method Not Allowed",
      &["Allow: POST", GET_J, &length, VARY],
      body
    )
  );
  assert_eq!(harness.asked(), 0);
}

#[test]
fn no_cache_may_keep_the_answer_to_a_get() {
  let got = request("GET /graphql?query=%7B%20hello%20%7D", &[ACCEPT_G]);
  check(
    Options::new,
    |harness| {
      harness.feed((got.clone() + &post_hello()).as_bytes());
      harness.authenticate(who(Class::Operator));
      harness.authenticate(who(Class::Operator));
    },
    // No cache keeps the answer to a POST unless that answer asks for it.
    &[hello(&format!("Cache-Control: no-store\r\n{G}")), hello(G)].concat(),
  );
}

#[test]
fn a_gets_content_is_dropped() {
  let line = "GET /graphql?query=%7B%20hello%20%7D";
  let input = [
    request(line, &["Content-Length: 5"]),
    "hello".to_owned(),
    post_hello(),
  ]
  .concat();
  check(
    Options::new,
    |harness| {
      harness.feed(input.as_bytes());
      harness.authenticate(who(Class::Operator));
      harness.authenticate(who(Class::Operator));
    },
    &[hello(GET_J), hello(G)].concat(),
  );
}
