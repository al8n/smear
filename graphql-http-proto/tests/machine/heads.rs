//! What a request's head decides.

use graphql_http_proto::{Event, LimitKind, Options, RoutePath, TransportState};

use crate::{
  harness::{Harness, assert_output, check, every_split},
  reply::{
    ACCEPT, CLOSE, NO_BODY, VARY, VARY_DOWNLOAD, answers, not_found, not_implemented, reply,
    request, statuses, unsupported,
  },
};

const JSON: &str = "Content-Type: application/json";
const EMPTY: &str = "Content-Length: 0";
const ALLOW: &str = "Allow: GET, POST, OPTIONS";
const ALLOW_DOWNLOAD: &str = "Allow: GET, HEAD, OPTIONS";

fn downloads(prefix: &str) -> Options {
  Options::new().with_download_prefix(RoutePath::new(prefix).unwrap())
}

/// Asks a new connection for `expected`, which leaves it open.
fn open(options: impl Fn() -> Options, request: impl AsRef<[u8]>, expected: &str) {
  answers(options, request, expected, TransportState::Open);
}

fn not_allowed() -> String {
  reply("405 Method Not Allowed", &[ALLOW, NO_BODY, VARY], "")
}

#[test]
fn an_unknown_path_is_404() {
  for line in ["GET /nope", "OPTIONS *", "HEAD /nope"] {
    open(Options::new, request(line, &[]), &not_found());
  }
}

#[test]
fn a_prefix_matches_on_a_segment() {
  let covered = reply("404 Not Found", &[NO_BODY, VARY_DOWNLOAD], "");
  let rows = [
    ("/files", "GET /filesystem", not_found()),
    ("/files", "GET /files/a", covered.clone()),
    ("/files", "GET /files", covered.clone()),
    ("/files/", "GET /files", not_found()),
    ("/files/", "GET /files/a", covered),
  ];
  for (prefix, line, expected) in rows {
    open(|| downloads(prefix), request(line, &[]), &expected);
  }
}

#[test]
fn the_graphql_path_wins_over_a_root_prefix() {
  open(
    || downloads("/"),
    request("PUT /graphql", &[]),
    &not_allowed(),
  );
  open(
    || downloads("/"),
    request("PUT /x", &[]),
    &reply(
      "405 Method Not Allowed",
      &[ALLOW_DOWNLOAD, NO_BODY, VARY_DOWNLOAD],
      "",
    ),
  );
}

#[test]
fn an_absolute_target_routes_on_its_path() {
  open(
    Options::new,
    request("PUT http://x/graphql", &[]),
    &not_allowed(),
  );
  open(Options::new, request("GET http://x", &[]), &not_found());
}

#[test]
fn a_plain_options_is_204() {
  let graphql = reply("204 No Content", &[ALLOW, VARY], "");
  open(Options::new, request("OPTIONS /graphql", &[]), &graphql);
  open(
    Options::new,
    request("OPTIONS /graphql", &["Access-Control-Request-Method: POST"]),
    &graphql,
  );
  open(
    || downloads("/files"),
    request("OPTIONS /files/a", &[]),
    &reply("204 No Content", &[ALLOW_DOWNLOAD, VARY_DOWNLOAD], ""),
  );
}

#[test]
fn a_head_of_the_graphql_path_is_405() {
  open(Options::new, request("HEAD /graphql", &[]), &not_allowed());
}

#[test]
fn an_unsupported_type_is_415() {
  let rows: [&[&str]; 6] = [
    &[EMPTY],
    &[EMPTY, "Content-Type: text/plain"],
    &[EMPTY, "Content-Type: application/graphql"],
    &[EMPTY, "Content-Type: application/json; charset=latin1"],
    &[EMPTY, "Content-Type: multipart/form-data; boundary=x"],
    &[EMPTY, JSON, JSON],
  ];
  for fields in rows {
    open(
      Options::new,
      request("POST /graphql", fields),
      &unsupported(),
    );
  }
}

#[test]
fn these_types_are_accepted() {
  for media in [
    JSON,
    "Content-Type: Application/JSON; Charset=UTF-8",
    "Content-Type: application/json;charset=\"utf-8\"",
  ] {
    open(
      Options::new,
      request("POST /graphql", &[EMPTY, media]),
      &not_implemented(),
    );
  }
}

#[test]
fn a_coded_body_is_415_and_says_so() {
  open(
    Options::new,
    request("POST /graphql", &[EMPTY, JSON, "Content-Encoding: gzip"]),
    &reply(
      "415 Unsupported Media Type",
      &["Accept-Encoding: identity", NO_BODY, VARY],
      "",
    ),
  );
  open(
    Options::new,
    request(
      "POST /graphql",
      &[EMPTY, JSON, "Content-Encoding: identity"],
    ),
    &not_implemented(),
  );
}

#[test]
fn nothing_acceptable_is_406() {
  open(
    Options::new,
    request("GET /graphql", &["Accept: text/html"]),
    &reply("406 Not Acceptable", &[ACCEPT, NO_BODY, VARY], ""),
  );
}

#[test]
fn an_expectation_it_cannot_meet_is_417() {
  for expect in ["Expect: foo", "Expect: 100-continue, foo"] {
    open(
      Options::new,
      request("POST /graphql", &[EMPTY, expect]),
      &reply("417 Expectation Failed", &[NO_BODY, VARY], ""),
    );
  }
  open(
    Options::new,
    request("GET /nope", &["Expect: foo"]),
    &not_found(),
  );
}

#[test]
fn a_declared_length_over_the_limit_is_413() {
  check(
    Options::new,
    |harness| {
      harness.feed(request("POST /graphql", &[JSON, "Content-Length: 1048577"]).as_bytes());
      assert_eq!(harness.transport(), TransportState::Lingering);
      assert_eq!(
        harness.events().first(),
        Some(&Event::LimitHit {
          limit: LimitKind::RequestBody
        })
      );
      assert_eq!(statuses(harness), [413]);
    },
    &reply("413 Content Too Large", &[NO_BODY, VARY, CLOSE], ""),
  );
  open(
    Options::new,
    request("POST /graphql", &[JSON, "Content-Length: 1048576"]),
    &not_implemented(),
  );
}

#[test]
fn csrf_on_get() {
  let options = || Options::new().with_csrf_on_get(true);
  open(
    options,
    request("GET /graphql?query=x", &[]),
    &reply("400 Bad Request", &[NO_BODY, VARY], ""),
  );
  open(
    options,
    request("GET /graphql?query=x", &["GraphQL-Require-Preflight: 1"]),
    &not_implemented(),
  );
}

#[test]
fn an_unreadable_authorization_is_400() {
  let rows: [&[&str]; 2] = [
    &["Authorization: \"x\""],
    &["Authorization: Bearer a", "Authorization: Bearer b"],
  ];
  for fields in rows {
    open(
      Options::new,
      request("GET /graphql", fields),
      &reply("400 Bad Request", &[NO_BODY, VARY], ""),
    );
  }
}

#[test]
fn a_refusing_connection_answers_503() {
  let expected = reply("503 Service Unavailable", &[NO_BODY, CLOSE], "");
  let rows = [
    (
      request("GET /graphql", &[]),
      TransportState::CloseAfterFlush,
    ),
    (
      request("POST /graphql", &[JSON, "Content-Length: 5"]),
      TransportState::Lingering,
    ),
  ];
  for (request, level) in rows {
    let mut harness = Harness::refusing(Options::new());
    harness.feed(request.as_bytes());
    assert_output(&harness, &expected, &request);
    assert_eq!(harness.transport(), level, "{request:?}");
    assert_eq!(statuses(&harness), [503]);
  }
}

#[test]
fn a_malformed_head_is_answered_and_closed() {
  let long = format!("X-Long: {}", "a".repeat(17_000));
  let rows = [
    (
      "GET  /graphql HTTP/1.1\r\nHost: x\r\n\r\n".to_owned(),
      "400 Bad Request",
    ),
    (
      "CONNECT x:443 HTTP/1.1\r\nHost: x\r\n\r\n".to_owned(),
      "400 Bad Request",
    ),
    (
      "GET / HTTP/2.0\r\nHost: x\r\n\r\n".to_owned(),
      "505 HTTP Version Not Supported",
    ),
    (
      request("POST /graphql", &["Transfer-Encoding: gzip"]),
      "501 Not Implemented",
    ),
    (
      request("GET /graphql", &[&long]),
      "431 Request Header Fields Too Large",
    ),
  ];
  for (request, status) in rows {
    check(
      Options::new,
      |harness| {
        harness.feed(request.as_bytes());
        assert_eq!(harness.transport(), TransportState::CloseAfterFlush);
        assert!(harness.events().is_empty());
      },
      &reply(status, &[NO_BODY, CLOSE], ""),
    );
  }
}

#[test]
fn every_split_gives_the_same_octets() {
  let input = [
    request(
      "POST /graphql",
      &["Content-Type: text/plain", "Content-Length: 3"],
    ),
    "abc".to_owned(),
    request("GET /nope", &[]),
    request("POST /graphql", &[JSON, "Content-Length: 2"]),
    "{}".to_owned(),
  ]
  .concat();
  let expected = [unsupported(), not_found(), not_implemented()].concat();
  every_split(input.as_bytes(), 1, |cuts| {
    let mut harness = Harness::new(Options::new());
    harness.feed_split(input.as_bytes(), cuts);
    assert_output(&harness, &expected, &format!("cut at {cuts:?}"));
    assert_eq!(harness.transport(), TransportState::Open);
    assert_eq!(statuses(&harness), [415, 404, 501]);
  });
}
