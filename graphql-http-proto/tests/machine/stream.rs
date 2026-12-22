//! Answers as event streams.

use core::{num::NonZeroU32, time::Duration};

use graphql_http_proto::{
  Action, Challenge, EndReason, Event, Expiry, LimitKind, Options, TransportState, UploadError,
};

use crate::{
  app::{Class, SourceStep, TestValue},
  forms,
  harness::{Ack, Harness, Seen, assert_output, check, every_split, ticks, who, who_until},
  reply::{
    CLOSE, G, GET_J, J, JSON, VARY, asks_for, hello, one_error, post_hello, reply, request,
    statuses,
  },
};

const EXACT: &str = "Accept: text/event-stream";
const LOOSE: &str = "Accept: text/event-stream, application/json;q=0.5";
const TICKS: &str = "subscription { ticks }";
const WRITE: &str = "mutation { write(v: 1) }";
const GET_TICKS: &str = "GET /graphql?query=subscription%7Bticks%7D";

/// The comment, the event that finishes a stream, and the last chunk.
const K: &str = ":\n\n";
const D: &str = "event: complete\ndata:\n\n";
const LAST: &str = "";

/// The event that carries `result`.
fn n(result: &str) -> String {
  format!("event: next\ndata: {result}\n\n")
}

fn tick(value: i32) -> String {
  n(&format!(r#"{{"data":{{"ticks":{value}}}}}"#))
}

fn written() -> String {
  n(r#"{"data":{"write":1}}"#)
}

/// A POST of `query` with `fields` beside its type.
fn post(query: &str, fields: &[&str]) -> String {
  post_body(&asks_for(query), fields)
}

fn post_body(body: &str, fields: &[&str]) -> String {
  let length = format!("Content-Length: {}", body.len());
  let mut all = vec![JSON, &length];
  all.extend(fields);
  request("POST /graphql", &all) + body
}

/// The head of a chunked stream, which says that the connection closes or does not.
fn head(close: bool) -> String {
  let mut fields = vec![
    "Cache-Control: no-cache",
    "Content-Type: text/event-stream; charset=utf-8",
    "Transfer-Encoding: chunked",
    VARY,
  ];
  if close {
    fields.push(CLOSE);
  }
  reply("200 OK", &fields, "")
}

/// The chunks of a body, with `LAST` for the last one, and what follows them.
fn chunks(mut body: &str) -> (Vec<&str>, &str) {
  let mut chunks = Vec::new();
  while let Some((size, rest)) = body.split_once("\r\n") {
    let size = usize::from_str_radix(size, 16).unwrap();
    let (chunk, rest) = rest.split_at(size);
    chunks.push(chunk);
    body = rest.strip_prefix("\r\n").expect("a chunk ends its line");
    if size == 0 {
      break;
    }
  }
  (chunks, body)
}

/// Checks that `output` is one stream of the chunks `expected` and nothing else.
fn assert_stream(output: &str, close: bool, expected: &[&str]) {
  assert_eq!(after_stream(output, close, expected), "", "{output}");
}

/// Checks that `output` begins with a stream of the chunks `expected`, and hands out the rest.
fn after_stream<'o>(output: &'o str, close: bool, expected: &[&str]) -> &'o str {
  let body = output.strip_prefix(head(close).as_str());
  let (chunks, rest) = chunks(body.unwrap_or_else(|| panic!("no stream: {output}")));
  assert_eq!(chunks, expected);
  rest
}

/// Sends `input` to a new connection under `options`, as the operator.
fn sent(options: Options, input: &str, script: impl FnOnce(&mut Harness)) -> Harness {
  let mut harness = Harness::new(options);
  script(&mut harness);
  harness.feed(input.as_bytes());
  harness.authenticate(who(Class::Operator));
  harness
}

/// A new connection with an open subscription whose source gives nothing.
fn subscribed(options: Options) -> Harness {
  sent(options, &post(TICKS, &[EXACT]), |_| {})
}

/// Options under which a quiet stream says nothing.
fn silent() -> Options {
  Options::new().with_sse_keepalive(Duration::ZERO)
}

/// Why each operation ended.
fn reasons(harness: &Harness) -> Vec<EndReason> {
  harness.ended().iter().map(|(_, reason)| *reason).collect()
}

fn demands(harness: &Harness) -> usize {
  let seen = harness.actions().iter();
  seen
    .filter(|seen| matches!(seen, Seen::SourceDemand { .. }))
    .count()
}

fn two_ticks() -> impl Iterator<Item = SourceStep> {
  ticks(&[1, 2]).chain([SourceStep::End])
}

#[test]
fn a_subscription_streams() {
  let input = post("subscription { ticks(n: 2) }", &[EXACT]);
  let mut harness = sent(Options::new(), &input, |harness| {
    harness.source("ticks", two_ticks());
  });
  let output = harness.take_output();
  assert_stream(&output, false, &[K, &tick(1), &tick(2), D, LAST]);
  assert_eq!(harness.transport(), TransportState::Open);
  assert_eq!(reasons(&harness), [EndReason::Complete]);
  assert_eq!(statuses(&harness), [200]);
}

#[test]
fn the_connection_goes_on_after_a_stream() {
  let input = post(TICKS, &[EXACT]) + &post_hello();
  let mut harness = sent(Options::new(), &input, |harness| {
    harness.source("ticks", two_ticks());
  });
  harness.authenticate(who(Class::Operator));
  let output = harness.take_output();
  let rest = after_stream(&output, false, &[K, &tick(1), &tick(2), D, LAST]);
  assert_eq!(rest, hello(G));
}

#[test]
fn a_query_and_a_mutation_stream_one_result() {
  let mut harness = sent(Options::new(), &post("{ hello }", &[EXACT]), |_| {});
  let hello = n(r#"{"data":{"hello":"world"}}"#);
  assert_stream(&harness.take_output(), false, &[K, &hello, D, LAST]);
  assert_eq!(harness.transport(), TransportState::Open);

  let mut harness = sent(Options::new(), &post(WRITE, &[EXACT]), |_| {});
  harness.answer("write", TestValue::Int(1));
  assert_stream(&harness.take_output(), false, &[K, &written(), D, LAST]);
  assert_eq!(harness.transport(), TransportState::Open);
}

/// Checks that `output` is the refusal of a mutation over GET.
fn assert_no_mutation(output: &str) {
  let body = r#"{"errors":[{"message":"Cannot perform mutations over GET"}]}"#;
  let length = format!("Content-Length: {}", body.len());
  let fields = ["Allow: POST", GET_J, &length, VARY];
  assert_eq!(output, reply("405 Method Not Allowed", &fields, body));
}

#[test]
fn a_get_may_subscribe() {
  let input = request(GET_TICKS, &[EXACT]);
  let mut harness = sent(Options::new(), &input, |harness| {
    harness.source("ticks", two_ticks());
  });
  let expected = [K, &tick(1), &tick(2), D, LAST];
  assert_stream(&harness.take_output(), false, &expected);

  let input = request("GET /graphql?query=mutation%7Bwrite%7D", &[EXACT]);
  assert_no_mutation(&sent(Options::new(), &input, |_| {}).take_output());
}

#[test]
fn the_choice() {
  let answered = |accept: &str| {
    let accept = format!("Accept: {accept}");
    sent(Options::new(), &post("{ hello }", &[&accept]), |_| {}).take_output()
  };
  for accept in [
    "text/event-stream, application/json",
    "text/event-stream, text/html",
  ] {
    let output = answered(accept);
    assert!(output.starts_with(&head(false)), "{accept}: {output}");
  }
  for accept in [
    "text/event-stream;q=0.5, application/json",
    "*/*",
    "text/event-stream;q=0, */*",
  ] {
    assert_eq!(answered(accept), hello(J), "{accept}");
  }
  let mut harness = Harness::new(Options::new());
  let input = post("{ hello }", &["Accept: text/event-stream;q=0"]);
  harness.feed(input.as_bytes());
  assert_eq!(statuses(&harness), [406]);
}

/// Checks that `output` is a stream of errors and nothing else.
fn assert_errors_stream(output: &str) {
  let body = output.strip_prefix(head(false).as_str());
  let (chunks, rest) = chunks(body.unwrap_or_else(|| panic!("no stream: {output}")));
  let [comment, errors, complete, last] = chunks[..] else {
    panic!("{chunks:?}");
  };
  assert_eq!((comment, complete, last, rest), (K, D, LAST, ""));
  assert!(
    errors.starts_with("event: next\ndata: {\"errors\":[{\"message\":\""),
    "{errors}"
  );
  assert!(!errors.contains(r#""data":"#), "{errors}");
}

#[test]
fn errors_before_the_stream() {
  let variables = r#"{"query":"query ($n: Int!) { big(n: $n) }","variables":{"n":null}}"#;
  // The request, and whether its errors are streamed under each `Accept`.
  let rows = [
    ("{}".to_owned(), Class::Operator, false, false),
    (asks_for("{ hello("), Class::Operator, false, false),
    (asks_for("{ nope }"), Class::Operator, true, false),
    (
      asks_for("{ __schema { queryType { name } } }"),
      Class::Incurious,
      true,
      false,
    ),
    (
      asks_for("query A { hello } query B { hello }"),
      Class::Operator,
      false,
      false,
    ),
    (variables.to_owned(), Class::Operator, true, true),
  ];
  for (body, class, exact, loose) in rows {
    for (accept, streams) in [
      (EXACT, exact),
      ("Accept:   Text/Event-Stream  ", exact),
      (LOOSE, loose),
    ] {
      let mut harness = Harness::new(Options::new());
      harness.feed(post_body(&body, &[accept]).as_bytes());
      harness.authenticate(who(class));
      let output = harness.take_output();
      if streams {
        assert_errors_stream(&output);
      } else {
        one_error(&output, "400 Bad Request", J);
      }
      assert_eq!(harness.transport(), TransportState::Open, "{body}");
      assert_eq!(statuses(&harness).len(), 1, "{body}");
    }
  }
  for accept in [EXACT, LOOSE] {
    let input = request("GET /graphql?query=mutation%7Bwrite%7D", &[accept]);
    assert_no_mutation(&sent(Options::new(), &input, |_| {}).take_output());
  }
}

#[test]
fn validation_comes_first() {
  let two = post("{ hello } { hello }", &[EXACT]);
  let unknown = request("GET /graphql?query=mutation%7Bnope%7D", &[EXACT]);
  for input in [two, unknown] {
    let output = sent(Options::new(), &input, |_| {}).take_output();
    let body = output.strip_prefix(head(false).as_str());
    let (chunks, _) = chunks(body.unwrap_or_else(|| panic!("no stream: {output}")));
    assert_eq!((chunks[0], chunks[2], chunks[3]), (K, D, LAST));
    assert!(chunks[1].contains(r#"{"errors":["#), "{output}");
  }
}

#[test]
fn a_source_that_does_not_open() {
  let mut harness = sent(Options::new(), &post(TICKS, &[EXACT]), |harness| {
    harness.no_source("ticks", "no ticks today");
  });
  let output = harness.take_output();
  assert_errors_stream(&output);
  assert!(output.contains("no ticks today"), "{output}");
  assert_eq!(reasons(&harness), [EndReason::Failed]);
  assert_eq!(harness.transport(), TransportState::Open);
}

#[test]
fn a_source_that_fails_later() {
  let mut harness = sent(Options::new(), &post(TICKS, &[EXACT]), |harness| {
    let steps = ticks(&[1]).chain([SourceStep::Fail("lost")]);
    harness.source("ticks", steps);
  });
  assert_stream(&harness.take_output(), false, &[K, &tick(1), LAST]);
  assert_eq!(harness.transport(), TransportState::CloseAfterFlush);
  assert_eq!(reasons(&harness), [EndReason::Failed]);
  assert_eq!(statuses(&harness), [200]);
}

#[test]
fn a_result_has_a_limit_on_a_stream() {
  let too_large = n(r#"{"errors":[{"message":"response too large"}]}"#);
  let hit = Event::LimitHit {
    limit: LimitKind::ResponseBytes,
  };

  let input = post("{ big(n: 16777198) }", &[EXACT]);
  let mut harness = sent(Options::new(), &input, |_| {});
  assert_stream(&harness.take_output(), false, &[K, &too_large, D, LAST]);
  assert_eq!(harness.raised(hit), 1);
  assert_eq!(reasons(&harness), [EndReason::Failed]);

  let input = post("{ big(n: 16777197) }", &[EXACT]);
  let mut harness = sent(Options::new(), &input, |_| {});
  let output = harness.take_output();
  let (chunks, _) = chunks(output.strip_prefix(head(false).as_str()).unwrap());
  assert_eq!(chunks[1].len(), n("").len() + 16_777_216);
  assert_eq!(harness.raised(hit), 0);

  let twenty = Options::new().with_response_bytes_max(NonZeroU32::new(20).unwrap());
  let mut harness = sent(twenty, &post(TICKS, &[EXACT]), |harness| {
    harness.source("ticks", ticks(&[1, 22]));
  });
  let expected = [K, &tick(1), &too_large, D, LAST];
  assert_stream(&harness.take_output(), false, &expected);
  assert_eq!(reasons(&harness), [EndReason::Failed]);
}

#[test]
fn a_quiet_stream_says_something() {
  let mut harness = subscribed(Options::new());
  let opened = harness.take_output();
  let first = opened.strip_prefix(head(false).as_str());
  assert_eq!(first, Some("3\r\n:\n\n\r\n"));
  harness.advance(14_999);
  assert_eq!(harness.take_output(), "");
  harness.advance(1);
  assert_eq!(harness.take_output(), "3\r\n:\n\n\r\n");
  harness.advance(15_000);
  assert_eq!(harness.take_output(), "3\r\n:\n\n\r\n");

  // Nothing more while something waits to be written.
  let mut harness = Harness::new(Options::new());
  harness.set_ack(Ack::Hold);
  harness.feed(post(TICKS, &[EXACT]).as_bytes());
  harness.authenticate(who(Class::Operator));
  harness.advance(20_000);
  harness.set_ack(Ack::Whole);
  harness.tick();
  assert_eq!(harness.take_output(), opened);

  // A client that has closed its side may still read.
  let mut harness = mutating(Options::new());
  assert_eq!(harness.take_output(), opened);
  harness.eof();
  harness.advance(14_999);
  assert_eq!(harness.take_output(), "");
  harness.advance(1);
  assert_eq!(harness.take_output(), "3\r\n:\n\n\r\n");

  let mut harness = subscribed(silent());
  harness.advance(1_000_000);
  assert_eq!(harness.take_output(), opened);
  assert_eq!(harness.transport(), TransportState::Open);
}

/// A connection with a mark of one octet that writes nothing by itself, and an open subscription.
fn full() -> Harness {
  let options = silent().with_transmit_high_water(NonZeroU32::MIN);
  sent(options, &post(TICKS, &[EXACT]), |harness| {
    harness.set_ack(Ack::Hold);
    harness.source("ticks", ticks(&[1]));
  })
}

#[test]
fn no_event_is_asked_for_without_room() {
  let mut harness = full();
  assert_eq!(demands(&harness), 0);
  loop {
    let queued = harness.queued();
    assert!(queued > 0, "the source was never asked");
    let asked = harness.call(|connection, now| {
      connection.handle_transmitted(now, queued);
      matches!(connection.poll_action(), Some(Action::SourceDemand { .. }))
    });
    if asked {
      break;
    }
  }
  assert!(harness.queued() <= 1);
}

#[test]
fn a_demand_of_an_ended_operation_is_dropped() {
  let mut harness = full();
  let ticket = harness.last_ticket();
  harness.revoke(ticket, "withdrawn");
  harness.set_ack(Ack::Whole);
  harness.tick();
  assert_eq!(demands(&harness), 0);
  assert_eq!(reasons(&harness), [EndReason::Revoked]);
  assert_stream(&harness.take_output(), false, &[K, LAST]);
}

#[test]
fn a_stream_waits_for_room_to_open() {
  let options = Options::new().with_transmit_high_water(NonZeroU32::MIN);
  let invitation = "HTTP/1.1 100 \r\n\r\n";
  let input = post(TICKS, &[EXACT, "Expect: 100-continue"]);
  let (head_only, content) = input.split_at(input.len() - asks_for(TICKS).len());
  let mut harness = sent(options, head_only, |harness| harness.set_ack(Ack::Hold));
  harness.feed(content.as_bytes());
  assert_eq!(harness.queued(), invitation.len());
  assert_eq!(harness.begun(), 0);
  harness.ack(invitation.len());
  assert_output(&harness, invitation, "before the stream");
  harness.take_output();
  harness.set_ack(Ack::Whole);
  harness.tick();
  let opened = harness.take_output();
  assert_eq!(opened, head(false) + "3\r\n:\n\n\r\n");
}

#[test]
fn http_1_0_streams_until_the_close() {
  let input = post(TICKS, &[EXACT]).replacen("HTTP/1.1", "HTTP/1.0", 1);
  let fields = [
    "Cache-Control: no-cache",
    "Content-Type: text/event-stream; charset=utf-8",
    VARY,
    CLOSE,
  ];
  let mut harness = sent(Options::new(), &input, |harness| {
    harness.source("ticks", two_ticks());
  });
  let body = [K, &tick(1), &tick(2), D].concat();
  assert_eq!(harness.take_output(), reply("200 OK", &fields, &body));
  assert_eq!(harness.transport(), TransportState::CloseAfterFlush);

  let mut harness = sent(Options::new(), &input, |harness| {
    harness.source("ticks", ticks(&[1]));
  });
  let ticket = harness.last_ticket();
  harness.revoke(ticket, "withdrawn");
  let body = [K, &tick(1)].concat();
  assert_eq!(harness.take_output(), reply("200 OK", &fields, &body));
  assert_eq!(harness.transport(), TransportState::CloseAfterFlush);
}

/// A mutation that has begun, and streams its answer.
fn mutating(options: Options) -> Harness {
  sent(options, &post(WRITE, &[EXACT]), |_| {})
}

#[test]
fn the_client_leaves() {
  // The content of the last is cut short.
  for input in [
    request(GET_TICKS, &[EXACT]),
    post(TICKS, &[EXACT]),
    request(GET_TICKS, &[EXACT, "Content-Length: 5"]) + "abc",
  ] {
    let mut harness = sent(Options::new(), &input, |_| {});
    harness.eof();
    assert_stream(&harness.take_output(), false, &[K, LAST]);
    assert_eq!(harness.transport(), TransportState::CloseAfterFlush);
    assert_eq!(reasons(&harness), [EndReason::Cancelled]);
  }

  let mut harness = mutating(silent());
  harness.eof();
  harness.advance(29_999);
  harness.answer("write", TestValue::Int(1));
  assert_stream(&harness.take_output(), false, &[K, &written(), D, LAST]);
  assert_eq!(harness.transport(), TransportState::CloseAfterFlush);
  assert_eq!(reasons(&harness), [EndReason::Complete]);

  let mut harness = mutating(silent());
  harness.eof();
  harness.advance(29_999);
  assert!(harness.ended().is_empty());
  harness.advance(1);
  assert_stream(&harness.take_output(), false, &[K, LAST]);
  assert_eq!(harness.transport(), TransportState::CloseAfterFlush);
  assert_eq!(reasons(&harness), [EndReason::Cancelled]);
}

/// The body that sends the file `a.txt` to `query`.
fn form_of(query: &str) -> String {
  let file = forms::part("name=\"0\"; filename=\"a.txt\"", &[], "hello");
  let request = forms::operations(query, r#"{"f":null}"#);
  forms::body(&request, forms::MAP, &file)
}

#[test]
fn a_form_over_an_event_stream() {
  let input = forms::post_with(&form_of(forms::QUERY), &[EXACT]);
  let (first, rest) = input.split_at(input.find("llo\r\n").unwrap());
  let mut harness = sent(Options::new(), first, |_| {});
  assert_stream_begins(&harness);
  harness.feed(rest.as_bytes());
  let event = n(r#"{"data":{"upload":"a.txt:5"}}"#);
  assert_stream(&harness.take_output(), false, &[K, &event, D, LAST]);
  harness.feed(post_hello().as_bytes());
  harness.authenticate(who(Class::Operator));
  assert_eq!(harness.take_output(), hello(G));
}

#[test]
fn a_stalled_form_over_a_stream() {
  let half = |query: &str| {
    let input = forms::post_with(&form_of(query), &[EXACT]);
    let first = &input[..input.find("llo\r\n").unwrap()];
    let mut harness = sent(silent(), first, |_| {});
    harness.advance(29_999);
    assert!(forms::ends(&harness).is_empty());
    harness.advance(1);
    assert_eq!(forms::ends(&harness), [Err(UploadError::Truncated)]);
    assert_eq!(harness.transport(), TransportState::Lingering);
    harness
  };
  let mut harness = half(forms::QUERY);
  let event = n(&forms::failure(UploadError::Truncated));
  assert_stream(&harness.take_output(), false, &[K, &event, D, LAST]);
  assert_eq!(reasons(&harness), [EndReason::Complete]);

  let mut harness = half("query ($f: Upload!) { peek(file: $f) }");
  assert_stream(&harness.take_output(), false, &[K, LAST]);
  assert_eq!(reasons(&harness), [EndReason::Cancelled]);
}

#[test]
fn a_form_over_its_cap_over_a_stream() {
  let body = form_of(forms::QUERY);
  let first = &body[..body.find("llo\r\n").unwrap()];
  let input = forms::chunked_with(&[first, "llollollollo"], &[EXACT]);
  let most = u64::try_from(first.len()).unwrap() + 5;
  let options = silent().with_upload_total_max(most);
  let mut harness = sent(options, &input, |_| {});
  assert_eq!(forms::ends(&harness), [Err(UploadError::TooLarge)]);
  let hit = Event::LimitHit {
    limit: LimitKind::RequestBody,
  };
  assert_eq!(harness.raised(hit), 1);
  let event = n(&forms::failure(UploadError::TooLarge));
  assert_stream(&harness.take_output(), true, &[K, &event, D, LAST]);
  assert_eq!(harness.transport(), TransportState::Lingering);
}

#[test]
fn a_broken_form_over_a_stream() {
  let body = form_of("mutation ($f: Upload!) { write(v: 1) upload(file: $f) }");
  let first = &body[..body.find("llo\r\n").unwrap()];
  let input = forms::chunked_with(&[first], &[EXACT]);
  let options = silent().with_upload_wait_spool(Duration::ZERO);
  let mut harness = sent(options, &input, |_| {});
  let begun = head(true) + "3\r\n:\n\n\r\n";
  assert_eq!(harness.take_output(), begun);
  harness.feed(b"zz\r\n");
  assert_eq!(harness.take_output(), "");
  assert_eq!(harness.transport(), TransportState::CloseAfterFlush);
  assert!(!harness.finished());
  harness.answer("write", TestValue::Int(1));
  assert_eq!(reasons(&harness), [EndReason::Complete]);
  assert_eq!(harness.take_output(), "");
  assert!(harness.finished());
}

#[test]
fn an_event_stream_is_no_download() {
  let input = post(TICKS, &[EXACT]).replacen("HTTP/1.1", "HTTP/1.0", 1);
  let mut harness = sent(silent(), &input, |harness| harness.set_ack(Ack::Hold));
  harness.advance(30_000);
  assert_eq!(harness.transport(), TransportState::Closed);
}

/// The head of a stream was written, and its comment, and no event.
fn assert_stream_begins(harness: &Harness) {
  assert_output(
    harness,
    &(head(false) + "3\r\n:\n\n\r\n"),
    "the stream begins",
  );
}

/// Feeds a subscription to a new connection, and lets `script` run before it is known who sent it.
fn answered_after(script: impl FnOnce(&mut Harness)) -> Harness {
  let mut harness = Harness::new(Options::new());
  harness.feed(post(TICKS, &[EXACT]).as_bytes());
  script(&mut harness);
  harness.authenticate(who(Class::Operator));
  harness
}

#[test]
fn a_stream_that_opens_after_its_client_left() {
  let mut harness = answered_after(Harness::eof);
  assert_stream(&harness.take_output(), true, &[K, LAST]);
  assert_eq!(harness.transport(), TransportState::CloseAfterFlush);
  assert_eq!(reasons(&harness), [EndReason::Cancelled]);
  let next = harness.call(|connection, _| connection.poll_timeout());
  assert_eq!(next, None);
}

#[test]
fn a_stream_that_opens_at_a_shutdown() {
  let mut harness = answered_after(|harness| harness.shutdown(10_000));
  assert_stream(&harness.take_output(), true, &[K, LAST]);
  assert_eq!(harness.transport(), TransportState::CloseAfterFlush);
  assert_eq!(reasons(&harness), [EndReason::Closed]);
}

/// Withdraws the principal of the request in flight.
fn revoke(harness: &mut Harness) {
  let ticket = harness.last_ticket();
  harness.revoke(ticket, "withdrawn");
}

#[test]
fn a_revocation_ends_a_stream() {
  let mut harness = subscribed(silent());
  revoke(&mut harness);
  assert_stream(&harness.take_output(), false, &[K, LAST]);
  assert_eq!(harness.transport(), TransportState::CloseAfterFlush);
  assert_eq!(reasons(&harness), [EndReason::Revoked]);

  let mut harness = mutating(silent());
  revoke(&mut harness);
  harness.advance(29_999);
  harness.answer("write", TestValue::Int(1));
  assert_stream(&harness.take_output(), false, &[K, &written(), D, LAST]);
  assert_eq!(harness.transport(), TransportState::Open);

  let mut harness = mutating(silent());
  revoke(&mut harness);
  harness.advance(29_999);
  assert!(harness.ended().is_empty());
  harness.advance(1);
  assert_stream(&harness.take_output(), false, &[K, LAST]);
  assert_eq!(harness.transport(), TransportState::CloseAfterFlush);
  assert_eq!(reasons(&harness), [EndReason::Revoked]);
}

#[test]
fn an_expiry_ends_a_stream() {
  let until = |query: &str| {
    let challenge = Challenge::new(b"Bearer").unwrap();
    let expiry = Expiry {
      unix: 1_700_000_005,
      challenge,
    };
    let mut harness = Harness::new(silent());
    harness.feed(post(query, &[EXACT]).as_bytes());
    harness.authenticate(who_until(Class::Operator, Some(expiry)));
    harness
  };
  let mut harness = until(TICKS);
  harness.advance(4_999);
  assert!(harness.ended().is_empty());
  harness.advance(1);
  assert_stream(&harness.take_output(), false, &[K, LAST]);
  assert_eq!(harness.transport(), TransportState::CloseAfterFlush);
  assert_eq!(reasons(&harness), [EndReason::Expired]);

  let mut harness = until(WRITE);
  harness.advance(10_000);
  harness.answer("write", TestValue::Int(1));
  assert_stream(&harness.take_output(), false, &[K, &written(), D, LAST]);
  assert_eq!(harness.transport(), TransportState::Open);
}

#[test]
fn a_shutdown_ends_a_stream() {
  let mut harness = subscribed(Options::new());
  harness.shutdown(10_000);
  assert_stream(&harness.take_output(), false, &[K, LAST]);
  assert_eq!(harness.transport(), TransportState::CloseAfterFlush);
  assert_eq!(reasons(&harness), [EndReason::Closed]);

  let mut harness = mutating(Options::new());
  harness.shutdown(10_000);
  harness.answer("write", TestValue::Int(1));
  assert_stream(&harness.take_output(), false, &[K, &written(), D, LAST]);
  assert_eq!(harness.transport(), TransportState::CloseAfterFlush);

  let mut harness = mutating(Options::new());
  harness.shutdown(10_000);
  harness.advance(9_999);
  assert_eq!(harness.transport(), TransportState::Draining);
  harness.advance(1);
  assert_eq!(harness.transport(), TransportState::Closed);
  assert_stream(&harness.take_output(), false, &[K]);
}

#[test]
fn answers_and_pieces_change_nothing() {
  let input = post(TICKS, &[EXACT]);
  let expected = sent(Options::new(), &input, |harness| {
    harness.source("ticks", two_ticks());
  })
  .take_output();
  check(
    Options::new,
    |harness| {
      harness.source("ticks", two_ticks());
      harness.feed(input.as_bytes());
      harness.authenticate(who(Class::Operator));
    },
    &expected,
  );
  every_split(input.as_bytes(), 3, |cuts| {
    let mut harness = Harness::new(Options::new());
    harness.source("ticks", two_ticks());
    harness.feed_split(input.as_bytes(), cuts);
    harness.authenticate(who(Class::Operator));
    assert_output(&harness, &expected, &format!("cut at {cuts:?}"));
  });
}
