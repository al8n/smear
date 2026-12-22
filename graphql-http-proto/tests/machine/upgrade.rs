//! The request that turns a connection into a WebSocket.

use core::num::NonZeroU32;

use graphql_http_proto::{AllowedOrigins, CorsPolicy, Event, Options, Origin, TransportState};

use crate::{
  app::{Class, TestValue},
  harness::{Ack, Harness, Seen, assert_output, every_split, who, ws_text},
  reply::{
    CLOSE, GET_J, NO_BODY, OFFER, SLOW, SWITCHED, VARY, answers, is_admitted, not_found, reply,
    request, statuses, upgrade, upgrade_with,
  },
};

/// The 101 to a client that does not offer graphql-transport-ws.
const UNSPOKEN: &str = "HTTP/1.1 101 Switching Protocols\r\nUpgrade: websocket\r\n\
                        Connection: Upgrade\r\n\
                        Sec-WebSocket-Accept: s3pPLMBiTxaQ9kYGzzhZRbK+xOo=\r\n\r\n";

fn refused(status: &str) -> String {
  reply(status, &[NO_BODY, VARY], "")
}

#[test]
fn an_upgrade_is_accepted() {
  for offer in ["graphql-transport-ws", "foo, graphql-transport-ws"] {
    let offer = format!("Sec-WebSocket-Protocol: {offer}");
    let mut harness = Harness::new(Options::new());
    harness.feed(upgrade_with(&["Connection: Upgrade", &offer]).as_bytes());
    assert_eq!(harness.take_output(), SWITCHED, "{offer}");
    assert_eq!(harness.transport(), TransportState::Open);
    assert_eq!(statuses(&harness), [101]);
    assert!(harness.actions().is_empty());
  }
}

#[test]
fn another_subprotocol_is_told_4406() {
  for offer in [
    Some("Sec-WebSocket-Protocol: graphql-ws"),
    Some("Sec-WebSocket-Protocol: foo, bar"),
    None,
  ] {
    let mut fields = vec!["Connection: Upgrade"];
    fields.extend(offer);
    let mut harness = Harness::new(Options::new());
    harness.feed(upgrade_with(&fields).as_bytes());
    let mut expected = UNSPOKEN.as_bytes().to_vec();
    expected.extend([0x88, 0x1c, 0x11, 0x36]);
    expected.extend(b"Subprotocol not acceptable");
    assert_eq!(harness.output(), expected, "{offer:?}");
    assert_eq!(harness.raised(Event::WsClosed { code: 4_406 }), 1);
  }
}

#[test]
fn a_refused_upgrade_keeps_the_connection() {
  // The list has a member that is no protocol, and only the switch itself minds.
  let head = upgrade().replacen("Upgrade: websocket", "Upgrade: websocket, @", 1);
  answers(
    Options::new,
    head + &request("GET /nope", &[]),
    &(refused("400 Bad Request") + &not_found()),
    TransportState::Open,
  );
}

#[test]
fn a_refused_upgrade_that_ends_it() {
  for options in ["Connection: upgrade, @", "Connection: Upgrade, close"] {
    answers(
      Options::new,
      upgrade_with(&[options, OFFER]) + &request("GET /nope", &[]),
      &reply("400 Bad Request", &[NO_BODY, VARY, CLOSE], ""),
      TransportState::CloseAfterFlush,
    );
  }
}

#[test]
fn another_version_is_426() {
  let head = upgrade().replacen("-Version: 13", "-Version: 8", 1);
  let fields = [
    "Sec-WebSocket-Version: 13",
    "Upgrade: websocket",
    NO_BODY,
    VARY,
    "Connection: upgrade",
  ];
  answers(
    Options::new,
    head,
    &reply("426 Upgrade Required", &fields, ""),
    TransportState::Open,
  );
}

fn ours() -> Origin {
  Origin::new("https://ws.example").unwrap()
}

/// Options that let a WebSocket come from `ours`, and nothing else from anywhere.
fn sockets_from_ours() -> Options {
  Options::new().with_ws_allowed_origins(vec![ours()])
}

fn http_from(origins: AllowedOrigins) -> Options {
  Options::new().with_cors(CorsPolicy::new(origins, false).unwrap())
}

/// An upgrade from `origin`.
fn from(origin: &str) -> String {
  let origin = format!("Origin: {origin}");
  upgrade_with(&["Connection: Upgrade", OFFER, &origin])
}

#[test]
fn a_socket_has_a_list_of_its_own() {
  let forbidden = refused("403 Forbidden");
  let open = TransportState::Open;
  answers(
    sockets_from_ours,
    from("https://ws.example"),
    SWITCHED,
    open,
  );
  let get = request(
    "GET /graphql?query=%7Bhello%7D",
    &["Origin: https://ws.example"],
  );
  answers(sockets_from_ours, get, &forbidden, open);
  answers(
    || http_from(AllowedOrigins::Any),
    from("https://evil.example"),
    &forbidden,
    open,
  );
  let with_null = || {
    http_from(AllowedOrigins::List {
      origins: vec![ours()],
      null: true,
    })
  };
  answers(with_null, from("null"), &forbidden, open);
  answers(with_null, from("https://ws.example"), SWITCHED, open);
}

#[test]
fn a_doubled_field_is_400() {
  let rows: [&[&str]; 3] = [
    &["Origin: https://ws.example", "Origin: https://ws.example"],
    &["Authorization: Bearer a", "Authorization: Bearer b"],
    &["Authorization: \"x\""],
  ];
  for fields in rows {
    let mut all = vec!["Connection: Upgrade", OFFER];
    all.extend(fields);
    answers(
      sockets_from_ours,
      upgrade_with(&all),
      &refused("400 Bad Request"),
      TransportState::Open,
    );
  }
}

#[test]
fn these_are_ordinary_requests() {
  let line = "GET /graphql?query=%7Bhello%7D";
  let old = upgrade()
    .replacen("GET /graphql", line, 1)
    .replacen("HTTP/1.1", "HTTP/1.0", 1);
  is_admitted(Options::new, old);
  is_admitted(
    Options::new,
    request(line, &["Connection: Upgrade", "Upgrade: h2c"]),
  );
}

#[test]
fn an_upgrade_with_content_is_400() {
  answers(
    Options::new,
    upgrade_with(&["Connection: Upgrade", OFFER, "Content-Length: 1"]) + "x",
    &refused("400 Bad Request"),
    TransportState::Open,
  );
}

#[test]
fn an_expectation_does_not_stop_it() {
  for (field, before) in [
    ("Expect: foo", ""),
    ("Sec-WebSocket-Extensions: permessage-deflate", ""),
    ("Expect: 100-continue", "HTTP/1.1 100 \r\n\r\n"),
  ] {
    answers(
      Options::new,
      upgrade_with(&["Connection: Upgrade", OFFER, field]),
      &(before.to_owned() + SWITCHED),
      TransportState::Open,
    );
  }
}

#[test]
fn an_upgrade_waits_for_room() {
  let options = Options::new().with_transmit_high_water(NonZeroU32::MIN);
  let mut harness = Harness::new(options);
  harness.set_ack(Ack::Hold);
  harness.feed((request("GET /nope", &[]) + &upgrade()).as_bytes());
  assert_eq!(harness.queued(), not_found().len());
  harness.ack(not_found().len());
  assert_eq!(harness.take_output(), not_found());
  harness.ack(harness.queued());
  assert_output(&harness, SWITCHED, "once there is room");
}

#[test]
fn an_upgrade_behind_a_shutdown_is_not_read() {
  let mut harness = Harness::new(Options::new());
  harness.feed((request(SLOW, &[]) + &upgrade()).as_bytes());
  harness.authenticate(who(Class::Operator));
  harness.shutdown(10_000);
  harness.answer("slow", TestValue::Null);
  let body = r#"{"data":{"slow":null}}"#;
  let length = format!("Content-Length: {}", body.len());
  let last = reply("200 OK", &[GET_J, &length, VARY, CLOSE], body);
  assert_output(&harness, &last, "the answer to the request before it");
  assert_eq!(harness.transport(), TransportState::CloseAfterFlush);

  let mut harness = Harness::new(Options::new());
  harness.shutdown(10_000);
  assert!(!harness.read_buffer_open());
}

#[test]
fn what_came_with_the_request_is_read() {
  let mut input = upgrade().into_bytes();
  input.extend(ws_text(r#"{"type":"connection_init"}"#));
  every_split(&input, 5, |cuts| {
    let mut harness = Harness::new(Options::new());
    harness.feed_split(&input, cuts);
    assert_output(&harness, SWITCHED, &format!("cut at {cuts:?}"));
    assert!(
      matches!(harness.actions(), [Seen::Init { .. }]),
      "cut at {cuts:?}"
    );
  });
}
