//! What the application answers, as its clients see it.

use core::num::NonZeroU32;

use graphql_http_proto::{Event, Options, StaleKind};

use super::{
  TWO,
  office::{Auth, Told},
  post, post_with,
  schema::TestValue,
  site::{Client, Site, pass},
};

fn done() -> TestValue {
  TestValue::Text("done".to_owned())
}

fn is_stale(what: StaleKind) -> impl Fn(&Told) -> bool {
  move |told| matches!(told, Told::Notice(_, Event::Stale { what: told, .. }) if *told == what)
}

/// A POST for an event stream of `query`.
fn streams(query: &str) -> String {
  post_with(query, "Accept: text/event-stream\r\n")
}

/// The connection ended, and nothing was told of it behind that.
fn assert_closed(site: &Site) {
  assert_eq!(site.closed(), 1);
  let last = site.office.book().told.last().copied();
  assert!(matches!(last, Some(Told::Closed(_))), "{last:?}");
}

#[tokio::test(start_paused = true)]
async fn now_and_later_look_alike() {
  let mut answers = Vec::new();
  for later in [false, true] {
    let site = Site::with(Options::new());
    site.office.book().later = later;
    let client = site.enter();
    client.send(&post("{ hello }"));
    pass(5).await;
    let text = client.text();
    let lines = text.lines().filter(|line| !line.starts_with("Date:"));
    answers.push(lines.map(str::to_owned).collect::<Vec<_>>());
  }
  assert_eq!(answers[0], answers[1]);
  assert_eq!(answers[0].last().unwrap(), r#"{"data":{"hello":"world"}}"#);
}

#[tokio::test(start_paused = true)]
async fn an_abandoned_field_ends() {
  let site = Site::with(Options::new());
  let client = site.enter();
  client.send(&post("{ pair { slow must } slow }"));
  pass(5).await;
  // The error of `must` ends the object, and `slow` in it with that.
  let dropped = site.office.book().dropped.clone();
  assert_eq!(dropped.len(), 1);
  assert_ne!(dropped[0], "slow");
  site.office.answer("slow", done());
  pass(5).await;
  let text = client.text();
  assert!(
    text.contains(r#""data":{"pair":null,"slow":"done"}"#),
    "{text}"
  );
}

#[tokio::test(start_paused = true)]
async fn an_ended_operation_ends_its_tasks() {
  let three = post("{ a: slow b: slow c: slow }");
  let site = Site::with(Options::new());
  let client = site.enter();
  client.send(&three);
  pass(5).await;
  assert!(site.office.is_waiting("c"));
  client.pipe().reset();
  pass(1).await;
  assert_eq!(site.office.book().dropped.len(), 3);

  let site = Site::with(Options::new());
  let client = site.enter();
  client.send(&three);
  client.pipe().half_close();
  pass(29_998).await;
  assert!(site.office.book().dropped.is_empty());
  pass(4).await;
  assert_eq!(site.office.book().dropped.len(), 3);
}

#[tokio::test(start_paused = true)]
async fn a_mutation_keeps_its_task() {
  let site = Site::with(Options::new());
  let client = site.enter();
  client.send(&post("mutation { write(v: 1) }"));
  pass(5).await;
  client.pipe().reset();
  pass(10_000).await;
  assert!(client.is_dropped());
  assert!(site.office.is_waiting("write"));
  assert!(site.office.book().dropped.is_empty());
  assert_eq!(site.closed(), 0);
  site.office.answer("write", TestValue::Int(1));
  pass(1).await;
  assert_closed(&site);
  assert!(site.office.book().dropped.is_empty());
}

#[tokio::test(start_paused = true)]
async fn an_authentication_ends_with_its_connection() {
  let site = Site::with(Options::new());
  site.office.book().auth = Auth::Held;
  let client = site.enter();
  client.send(&post("{ hello }"));
  pass(5).await;
  assert!(site.office.is_waiting(""));
  client.pipe().reset();
  pass(1).await;
  assert_eq!(site.office.book().dropped.len(), 1);
  assert_closed(&site);
}

/// One part of a form.
fn part(named: &str, content: &str) -> String {
  format!("--b\r\nContent-Disposition: form-data; {named}\r\n\r\n{content}\r\n")
}

#[tokio::test(start_paused = true)]
async fn a_file_nobody_reads_is_read_past() {
  let operations = r#"{"query":"query ($f: Upload!) { take(file: $f) }","variables":{"f":null}}"#;
  let file = "x".repeat(3_000_000);
  let body = [
    part("name=\"operations\"", operations),
    part("name=\"map\"", r#"{"0":["variables.f"]}"#),
    part("name=\"0\"; filename=\"a\"", &file),
    "--b--\r\n".to_owned(),
  ]
  .concat();
  let head = format!(
    "POST /graphql HTTP/1.1\r\nHost: x\r\nContent-Type: multipart/form-data; boundary=b\r\n\
     GraphQL-Require-Preflight: 1\r\nContent-Length: {}\r\n\r\n",
    body.len()
  );
  let site = Site::with(Options::new());
  let client = site.enter();
  client.send(&(head + &body));
  pass(3_000).await;
  assert_eq!(client.pipe().unread(), 0);
  site.office.answer("take", done());
  pass(5).await;
  client.send(&post("{ hello }"));
  pass(5).await;
  let text = client.text();
  assert_eq!(text.matches("HTTP/1.1 200 OK\r\n").count(), 2, "{text}");
  assert!(!text.contains("Connection: close"), "{text}");
}

#[tokio::test(start_paused = true)]
async fn a_late_answer_is_not_told() {
  let site = Site::with(Options::new());
  let client = site.enter();
  client.send(&post("{ slow }"));
  pass(5).await;
  // The answer is in the channel when the connection finds its client gone.
  site.office.answer("slow", done());
  client.pipe().reset();
  pass(1).await;
  assert_closed(&site);
  assert_eq!(site.office.told(is_stale(StaleKind::Operation)), 0);
}

#[tokio::test(start_paused = true)]
async fn each_question_is_asked_about_itself() {
  let asks = |name: &str| post_with("{ whoami }", &format!("Authorization: {name}\r\n"));
  let is = |client: &Client, name: &str| {
    let text = client.text();
    text.ends_with(&format!(r#"{{"data":{{"whoami":"{name}"}}}}"#))
  };
  let site = Site::with(Options::new());
  let client = site.enter();
  for name in ["a", "b"] {
    client.send(&asks(name));
    pass(5).await;
    assert!(is(&client, name), "{}", client.text());
  }
  {
    let book = site.office.book();
    let [first, second] = &book.asked[..] else {
      panic!("{} questions", book.asked.len());
    };
    assert_eq!([&*first.credential, &*second.credential], ["a", "b"]);
    assert_ne!(first.ticket, second.ticket);
    assert_eq!(first.connection, second.connection);
  }

  let site = Site::with(Options::new());
  site.office.book().auth = Auth::Held;
  let clients = ["a", "b"].map(|name| {
    let client = site.enter();
    client.send(&asks(name));
    client
  });
  pass(5).await;
  for name in ["b", "a"] {
    site.office.answer(name, TestValue::Null);
    pass(5).await;
  }
  assert!(is(&clients[0], "a"), "{}", clients[0].text());
  assert!(is(&clients[1], "b"), "{}", clients[1].text());
}

#[tokio::test(start_paused = true)]
async fn a_source_gives_one_item_for_each_demand() {
  // An event waits until the one before it is written.
  let site = Site::with(Options::new().with_transmit_high_water(NonZeroU32::MIN));
  let client = site.enter();
  client.pipe().room = 4_096;
  client.send(&streams("subscription { ticks }"));
  let mut before = 0;
  for room in [4_096, 8_192] {
    client.pipe().room = room;
    client.pipe().wake();
    pass(5).await;
    let delivered = client.text().matches(r#""ticks":"#).count();
    let pulled = site.office.book().pulled;
    assert!(delivered > before, "{delivered} events");
    assert!(pulled <= delivered + 1, "{pulled} for {delivered}");
    before = delivered;
  }
}

#[tokio::test(start_paused = true)]
async fn a_source_that_does_not_open() {
  for name in ["shut", "late"] {
    let site = Site::with(Options::new());
    let client = site.enter();
    client.send(&streams(&format!("subscription {{ {name} }}")));
    pass(5).await;
    let text = client.text();
    assert!(text.contains(&format!(r#""message":"{name}""#)), "{text}");
    assert!(text.contains(r#""extensions":{"code":7}"#), "{text}");
  }
}

#[tokio::test(start_paused = true)]
async fn a_source_that_fails() {
  let site = Site::with(Options::new());
  let client = site.enter();
  client.send(&streams("subscription { breaks }"));
  pass(5).await;
  let text = client.text();
  let places = [r#"{"breaks":1}"#, r#"{"breaks":2}"#].map(|part| {
    text
      .find(part)
      .unwrap_or_else(|| panic!("{part} in {text}"))
  });
  assert!(places.is_sorted(), "{text}");
  // A stream that failed ends without `complete`, by which its client tells.
  assert!(!text.contains("event: complete"), "{text}");
  assert!(text.ends_with("\r\n0\r\n\r\n"), "{text}");
}

/// A WebSocket's client is told why.
#[tokio::test(start_paused = true)]
async fn a_source_that_fails_on_a_socket() {
  let site = Site::with(Options::new());
  let client = socket(&site).await;
  let breaks = subscribe("1", "subscription { breaks }");
  client.pipe().send_octets(&breaks);
  pass(5).await;
  let text = client.text();
  assert!(text.contains(r#"{"breaks":2}"#), "{text}");
  assert!(text.contains(r#""id":"1","type":"error""#), "{text}");
  assert!(text.contains(r#""message":"broke""#), "{text}");
  assert!(!text.contains(r#""type":"complete""#), "{text}");
}

/// The channel wakes the task for what the adapter answers by itself.
#[tokio::test(start_paused = true)]
async fn a_source_that_fails_at_once_is_told_at_once() {
  let site = Site::with(Options::new());
  let client = socket(&site).await;
  // The first poll that lends fields stops at its budget. The second lends the rest, and the source
  // is opened behind it, when nothing else is ready any more.
  let long = subscribe("1", "{ users(n: 200) { id } slow }");
  let shut = subscribe("2", "subscription { shut }");
  client.pipe().send_octets(&[long, shut].concat());
  pass(5).await;
  assert!(site.office.is_waiting("slow"));
  let text = client.text();
  // A source that never opened is told of by a result, as graphql-ws's own server tells it.
  assert!(text.contains(r#""message":"shut""#), "{text}");
  assert!(text.contains(r#""id":"2","type":"complete""#), "{text}");
}

/// A client whose WebSocket is acknowledged.
async fn socket(site: &Site) -> Client {
  let client = site.enter();
  client.send(
    "GET /graphql HTTP/1.1\r\nHost: x\r\nUpgrade: websocket\r\nConnection: Upgrade\r\n\
     Sec-WebSocket-Key: dGhlIHNhbXBsZSBub25jZQ==\r\nSec-WebSocket-Version: 13\r\n\
     Sec-WebSocket-Protocol: graphql-transport-ws\r\n\r\n",
  );
  pass(5).await;
  client
    .pipe()
    .send_octets(&message(r#"{"type":"connection_init"}"#));
  pass(5).await;
  assert!(client.text().contains("connection_ack"));
  client
}

/// The message that asks for `query` as the operation `id`.
fn subscribe(id: &str, query: &str) -> Vec<u8> {
  message(&format!(
    r#"{{"id":"{id}","type":"subscribe","payload":{{"query":"{query}"}}}}"#
  ))
}

/// A masked text frame of the client's, of less than 65,536 octets.
fn message(text: &str) -> Vec<u8> {
  let mask = [0x37, 0xfa, 0x21, 0x3d];
  let length = u16::try_from(text.len()).unwrap();
  let mut frame = vec![0x81];
  match u8::try_from(length) {
    Ok(length @ 0..=125) => frame.push(0x80 | length),
    _ => {
      frame.push(0x80 | 126);
      frame.extend_from_slice(&length.to_be_bytes());
    }
  }
  frame.extend_from_slice(&mask);
  let masked = text.bytes().zip(mask.iter().cycle());
  frame.extend(masked.map(|(octet, mask)| octet ^ mask));
  frame
}

#[tokio::test(start_paused = true)]
async fn a_panic_costs_a_field() {
  // In what it answers, in the call, in drop, and in both poll and drop.
  for name in ["panics", "explodes", "drop_panics", "poll_and_drop_panics"] {
    let site = Site::with(Options::new());
    let client = site.enter();
    client.send(&post(&format!("{{ {name} hello }}")));
    pass(5_000).await;
    let text = client.text();
    assert!(text.contains("internal error"), "{text}");
    let data = format!(r#""data":{{"{name}":null,"hello":"world"}}"#);
    assert!(text.contains(&data), "{text}");
    assert!(!text.contains("secret"), "{text}");
  }
}

/// A deferred source-opening future whose destructor panics (after resolving — even when
/// dropping the rejected stream also panics — or after polling panics) becomes an internal error
/// rather than stranding the subscription or aborting.
#[tokio::test(start_paused = true)]
async fn a_panic_in_a_deferred_source_drop_ends_the_subscription() {
  for name in [
    "drop_panics",
    "poll_and_drop_panics",
    "output_and_drop_panics",
  ] {
    let site = Site::with(Options::new());
    let client = site.enter();
    client.send(&streams(&format!("subscription {{ {name} }}")));
    pass(5_000).await;
    let text = client.text();
    assert!(text.contains("internal error"), "{text}");
    assert!(!text.contains("secret"), "{text}");
  }
}

/// An abandoned field future whose destructor panics does not disturb the rest of the query.
#[tokio::test(start_paused = true)]
async fn an_abandoned_field_drop_panic_does_not_cost_the_query() {
  let site = Site::with(Options::new());
  let client = site.enter();
  client.send(&post("{ pair { pending_drop_panics must } slow }"));
  pass(5).await;
  let dropped = site.office.book().dropped.clone();
  assert_eq!(dropped.len(), 1);
  assert_ne!(dropped[0], "slow");
  site.office.answer("slow", done());
  pass(5).await;
  let text = client.text();
  assert!(
    text.contains(r#""data":{"pair":null,"slow":"done"}"#),
    "{text}"
  );
  assert!(!text.contains("secret"), "{text}");
}

/// A subscription stream whose destructor panics when it finishes reports an internal error and
/// keeps the connection alive.
#[tokio::test(start_paused = true)]
async fn a_stream_drop_panic_on_end_reports_an_internal_error() {
  let site = Site::with(Options::new());
  let client = socket(&site).await;
  client
    .pipe()
    .send_octets(&subscribe("1", "subscription { stream_drop_panics }"));
  pass(5).await;
  let text = client.text();
  assert!(text.contains(r#""id":"1","type":"error""#), "{text}");
  assert!(text.contains("internal error"), "{text}");
  assert!(!text.contains("secret"), "{text}");
  assert!(!text.contains(r#""type":"complete""#), "{text}");
  assert_eq!(site.closed(), 0);
}

/// What else runs on a socket goes on when a resolver panics before it returns.
#[tokio::test(start_paused = true)]
async fn a_panic_in_the_call_costs_no_other_operation() {
  for query in ["{ explodes }", "subscription { bursts }"] {
    let site = Site::with(Options::new());
    let client = socket(&site).await;
    let stream = subscribe("s", "subscription { pends }");
    let mutation = subscribe("m", "mutation { write(v: 1) }");
    client.pipe().send_octets(&[stream, mutation].concat());
    pass(5).await;
    assert!(site.office.is_waiting("write"));
    client.pipe().send_octets(&subscribe("q", query));
    pass(5).await;
    let text = client.text();
    assert!(text.contains(r#""id":"q""#), "{text}");
    assert!(text.contains("internal error"), "{text}");
    assert!(site.office.book().dropped.is_empty());

    site.office.answer("pends", TestValue::Int(5));
    site.office.answer("write", TestValue::Int(1));
    pass(5).await;
    let text = client.text();
    assert!(text.contains(r#"{"data":{"pends":5}}"#), "{text}");
    assert!(text.contains(r#"{"data":{"write":1}}"#), "{text}");
    assert!(text.contains(r#"{"id":"s","type":"complete"}"#), "{text}");
    assert_eq!(site.closed(), 0);
  }
}

/// Another client is served.
async fn assert_serves(site: &Site) {
  let client = site.enter();
  client.send(&post("{ hello }"));
  pass(5).await;
  let text = client.text();
  assert!(text.starts_with("HTTP/1.1 200 OK\r\n"), "{text}");
}

#[tokio::test(start_paused = true)]
async fn a_panic_in_authentication_resets() {
  for auth in [
    Auth::Panics,
    Auth::DropPanics,
    Auth::PollAndDropPanics,
    Auth::PayloadPanics,
  ] {
    let site = Site::with(Options::new());
    site.office.book().auth = auth;
    let client = site.enter();
    client.send(&post("{ hello }"));
    pass(5).await;
    assert!(client.is_dropped());
    assert_eq!(client.text(), "");
    assert_closed(&site);
    site.office.book().auth = Auth::AtOnce;
    assert_serves(&site).await;
  }
}

#[tokio::test(start_paused = true)]
async fn a_panic_without_an_answer_costs_the_connection() {
  let in_an_event: fn(&Told) -> bool = |told| matches!(told, Told::Notice(..));
  for panics_at in [None, Some(in_an_event)] {
    let one = NonZeroU32::MIN;
    let site = Site::open(crate::Options::new().with_max_connections(one));
    site.office.book().panics_at_begin = panics_at.is_none();
    site.office.book().panics_at = panics_at;
    let client = site.enter();
    client.send(&post("{ hello }"));
    pass(5).await;
    assert!(client.is_dropped());
    assert_eq!(site.closed(), 1);
    site.office.book().panics_at_begin = false;
    site.office.book().panics_at = None;
    assert_serves(&site).await;
  }
}

#[tokio::test(start_paused = true)]
async fn a_revocation_beats_the_answer_it_raced() {
  let site = Site::with(Options::new());
  site.office.book().auth = Auth::Revokes(site.revoker.clone());
  let client = site.enter();
  client.send(&post(TWO));
  pass(5).await;
  let text = client.text();
  assert!(text.starts_with("HTTP/1.1 403 Forbidden\r\n"), "{text}");
  assert_eq!(site.office.book().begun, 0);
  assert_eq!(site.office.told(is_stale(StaleKind::Ticket)), 1);
}
