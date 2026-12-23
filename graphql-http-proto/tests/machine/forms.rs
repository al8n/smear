//! Requests sent as multipart forms, and the files in them.

use core::num::NonZeroU32;

use graphql_http_proto::{
  Challenge, EndReason, Event, Expiry, LimitKind, Options, StaleKind, TransportState,
  UploadContentType, UploadError, UploadId,
};

use crate::{
  app::{Class, TestValue},
  harness::{Harness, Reader, Seen, every_split, who, who_until},
  reply::{
    ACCEPT_G, CLOSE, G, J, NO_BODY, VARY, hello, json, one_error, post_hello, reply, request,
    statuses, undated,
  },
};

const FORM: &str = "Content-Type: multipart/form-data; boundary=b";
const GUARD: &str = "GraphQL-Require-Preflight: 1";
pub const QUERY: &str = "mutation ($f: Upload!) { upload(file: $f) }";
pub const MAP: &str = r#"{"0":["variables.f"]}"#;
pub const END: &str = "--b--\r\n";
pub const TWO: &str = concat!(
  r#"{"query":"mutation ($a: Upload!, $b: Upload!) { two(a: $a, b: $b) }","#,
  r#""variables":{"a":null,"b":null}}"#
);

/// The JSON text that asks for `query` with the `variables`.
pub fn operations(query: &str, variables: &str) -> String {
  format!(r#"{{"query":"{query}","variables":{variables}}}"#)
}

/// `text` with as many spaces behind it as make it `length` octets long.
fn padded(text: &str, length: usize) -> String {
  text.to_owned() + &" ".repeat(length - text.len())
}

/// One part, whose disposition goes on with `named`, with the lines `fields`.
pub fn part(named: &str, fields: &[&str], content: &str) -> String {
  let mut out = format!("--b\r\nContent-Disposition: form-data; {named}\r\n");
  for field in fields {
    out.push_str(field);
    out.push_str("\r\n");
  }
  out + "\r\n" + content + "\r\n"
}

/// The body with these first two parts and then `files`.
pub fn body(operations: &str, map: &str, files: &str) -> String {
  part("name=\"operations\"", &[], operations) + &part("name=\"map\"", &[], map) + files + END
}

/// The file `0` with the lines `fields`.
fn file(named: &str, fields: &[&str]) -> String {
  part(&format!("name=\"0\"{named}"), fields, "hello")
}

fn a_txt() -> String {
  file("; filename=\"a.txt\"", &["Content-Type: text/plain"])
}

/// The body of one upload, with `files` behind its `map`.
fn upload_of(files: &str) -> String {
  body(&operations(QUERY, r#"{"f":null}"#), MAP, files)
}

/// A POST of `body`, with `fields` beside those of every form.
pub fn post_with(body: &str, fields: &[&str]) -> String {
  let length = format!("Content-Length: {}", body.len());
  let mut all = vec![FORM, GUARD, &length];
  all.extend(fields);
  request("POST /graphql", &all) + body
}

pub fn post(body: &str) -> String {
  post_with(body, &[])
}

/// The operator answers every question that is open.
pub fn answer_all(harness: &mut Harness) {
  while harness.questions() > 0 {
    harness.authenticate(who(Class::Operator));
  }
}

/// Feeds `input` to a new connection, as the operator, whose readers `script` sets.
pub fn sent(options: Options, input: &str, script: impl FnOnce(&mut Harness)) -> Harness {
  let mut harness = Harness::new(options);
  script(&mut harness);
  harness.feed(input.as_bytes());
  answer_all(&mut harness);
  harness
}

/// The same, in the pieces that `cuts` makes.
fn split(options: Options, input: &[u8], cuts: &[usize]) -> Harness {
  let mut harness = Harness::new(options);
  let ends = cuts.iter().copied().chain([input.len()]);
  let mut from = 0;
  for to in ends {
    harness.feed(&input[from..to]);
    answer_all(&mut harness);
    from = to;
  }
  harness
}

/// What the driver was asked to do about uploads.
fn of_uploads(harness: &Harness) -> Vec<Seen> {
  let mut seen = harness.folded();
  seen.retain(|seen| {
    matches!(
      seen,
      Seen::UploadStart { .. } | Seen::UploadData { .. } | Seen::UploadEnd { .. }
    )
  });
  seen
}

/// How each upload ended that did, in order.
pub fn ends(harness: &Harness) -> Vec<Result<(), UploadError>> {
  let seen = harness.actions().iter();
  seen
    .filter_map(|seen| match seen {
      Seen::UploadEnd { result, .. } => Some(*result),
      _ => None,
    })
    .collect()
}

pub fn starts(harness: &Harness) -> Vec<UploadId> {
  let seen = harness.actions().iter();
  seen
    .filter_map(|seen| match seen {
      Seen::UploadStart { upload, .. } => Some(*upload),
      _ => None,
    })
    .collect()
}

pub fn reasons(harness: &Harness) -> Vec<EndReason> {
  harness.ended().iter().map(|(_, reason)| *reason).collect()
}

/// The answer whose one field is `value`.
pub fn uploaded(value: &str) -> String {
  json(
    "200 OK",
    J,
    &format!(r#"{{"data":{{"upload":"{value}"}}}}"#),
  )
}

/// The answer whose one field failed with `error`.
pub fn failed(error: UploadError) -> String {
  json("200 OK", J, &failure(error))
}

/// The result of [`QUERY`] whose one field failed with `error`.
pub fn failure(error: UploadError) -> String {
  let column = QUERY.find("upload").unwrap() + 1;
  let place = format!(r#""locations":[{{"line":1,"column":{column}}}],"path":["upload"]"#);
  let error = format!(r#"{{"message":"{error}",{place}}}"#);
  format!(r#"{{"errors":[{error}],"data":{{"upload":null}}}}"#)
}

/// Nothing began, and nothing was said of any upload.
fn assert_unopened(harness: &Harness) {
  assert_eq!(harness.begun(), 0);
  assert!(of_uploads(harness).is_empty());
}

#[test]
fn an_upload_answers() {
  let mut harness = sent(Options::new(), &post(&upload_of(&a_txt())), |_| {});
  assert_eq!(harness.take_output(), uploaded("a.txt:5"));
  assert_eq!(harness.transport(), TransportState::Open);
  assert_eq!(ends(&harness), [Ok(())]);
  assert_eq!(harness.content(starts(&harness)[0]), b"hello");
}

#[test]
fn an_uploads_metadata() {
  let name = "; filename=\"a.txt\"";
  let quoted = r#"text/plain; charset="u\"8""#;
  let plain = UploadContentType::Readable("text/plain".into());
  let rows = [
    (a_txt(), Some("a.txt"), plain),
    (file(name, &[]), Some("a.txt"), UploadContentType::Absent),
    (
      file(name, &["Content-Type: jpeg"]),
      Some("a.txt"),
      UploadContentType::Unreadable("jpeg".into()),
    ),
    (
      file("; filename=\"\"", &[]),
      Some(""),
      UploadContentType::Absent,
    ),
    (file("", &[]), None, UploadContentType::Absent),
    (
      file(name, &[&format!("Content-Type: {quoted}")]),
      Some("a.txt"),
      UploadContentType::Readable(quoted.into()),
    ),
  ];
  for (file, expected_name, expected_type) in rows {
    let harness = sent(Options::new(), &post(&upload_of(&file)), |_| {});
    let seen = of_uploads(&harness);
    let Seen::UploadStart {
      filename,
      content_type,
      ..
    } = &seen[0]
    else {
      panic!("{file:?} begins with {seen:?}");
    };
    assert_eq!(filename.as_deref(), expected_name.map(str::as_bytes));
    assert_eq!(*content_type, expected_type);
  }
}

#[test]
fn a_file_for_two_paths_starts_twice() {
  let map = r#"{"0":["variables.a","variables.b"]}"#;
  let input = post(&body(TWO, map, &a_txt()));
  let mut harness = sent(Options::new(), &input, |harness| {
    harness.reader(1, Reader::Each { octets: 2 });
  });
  let starts = starts(&harness);
  assert_eq!(starts.len(), 2);
  assert_ne!(starts[0], starts[1]);
  let expected = r#"{"data":{"two":["a.txt:5","a.txt:5"]}}"#;
  assert_eq!(harness.take_output(), json("200 OK", J, expected));
}

#[test]
fn the_operation_starts_before_its_file_ends() {
  let input = post(&upload_of(&a_txt()));
  let (first, rest) = input.split_at(input.find("llo\r\n").unwrap());
  let mut harness = sent(Options::new(), first, |_| {});
  assert_eq!(harness.asked(), 1);
  assert_eq!(harness.content(starts(&harness)[0]), b"he");
  harness.feed(rest.as_bytes());
  assert_eq!(harness.take_output(), uploaded("a.txt:5"));
}

#[test]
fn no_csrf_header() {
  let input = post(&upload_of(&a_txt())).replacen("GraphQL-Require-Preflight: 1\r\n", "", 1);
  let mut harness = Harness::new(Options::new().with_csrf_on_get(false));
  harness.feed(input.as_bytes());
  let refused = reply("400 Bad Request", &[NO_BODY, VARY], "");
  assert_eq!(harness.take_output(), refused);
  assert!(harness.tickets().is_empty());
}

/// Requests that are no form of a request, and hold less than a kilobyte.
fn malformed() -> Vec<String> {
  let request = operations(QUERY, r#"{"f":null}"#);
  let first = part("name=\"operations\"", &[], &request);
  let second = part("name=\"map\"", &[], MAP);
  let batch = format!("[{request}]");
  let encoding = ["Content-Transfer-Encoding: base64"];
  let encoded = part("name=\"operations\"", &encoding, &request);
  let whole = post(&upload_of(&a_txt()));
  let mut inputs: Vec<String> = [
    second.clone() + &first + END,
    a_txt() + &first + &second + END,
    body(&batch, MAP, &a_txt()),
    END.to_owned(),
    encoded + &second + END,
    body(&request, "[]", ""),
    first,
  ]
  .iter()
  .map(|body| post(body))
  .collect();
  inputs.push(whole.replacen("; boundary=b", "", 1));
  inputs.push(whole.replacen("; boundary=b", "; boundary=b; boundary=b", 1));
  inputs
}

#[test]
fn refused_before_the_operation() {
  let request = operations(QUERY, r#"{"f":null}"#);
  let long = [
    post(&body(&padded(&request, 1_048_577), MAP, &a_txt())),
    post(&body(&request, &padded(MAP, 65_537), &a_txt())),
  ];
  for input in malformed().into_iter().chain(long) {
    let mut harness = sent(Options::new(), &input, |_| {});
    one_error(&harness.take_output(), "400 Bad Request", J);
    assert_eq!(statuses(&harness), [400]);
    assert_eq!(harness.events().len(), 1);
    assert_eq!(harness.transport(), TransportState::Open);
    assert_unopened(&harness);
  }
}

#[test]
fn sizes_are_inclusive() {
  let request = operations(QUERY, r#"{"f":null}"#);
  let input = body(&padded(&request, 1_048_576), &padded(MAP, 65_536), &a_txt());
  let mut harness = sent(Options::new(), &post(&input), |_| {});
  assert_eq!(harness.take_output(), uploaded("a.txt:5"));
}

#[test]
fn a_form_over_its_limits() {
  let refused = reply("413 Content Too Large", &[NO_BODY, VARY, CLOSE], "");
  let hit = Event::LimitHit {
    limit: LimitKind::RequestBody,
  };
  let head = request(
    "POST /graphql",
    &[FORM, GUARD, "Content-Length: 1073741825"],
  );
  let mut harness = sent(Options::new(), &head, |_| {});
  assert_eq!(harness.take_output(), refused);
  assert_eq!(harness.raised(hit), 1);

  let input = chunked(&[&upload_of(&a_txt())]);
  let options = Options::new().with_upload_total_max(100);
  let mut harness = sent(options, &input, |_| {});
  assert_eq!(harness.take_output(), refused);
  assert_eq!(harness.raised(hit), 1);
  assert_unopened(&harness);
}

/// A POST of a form whose body comes in `chunks`, without the last one.
pub fn chunked(chunks: &[&str]) -> String {
  chunked_with(chunks, &[])
}

/// The same, with `fields` beside those of every form.
pub fn chunked_with(chunks: &[&str], fields: &[&str]) -> String {
  let mut all = vec![FORM, GUARD, "Transfer-Encoding: chunked"];
  all.extend(fields);
  let mut out = request("POST /graphql", &all);
  for chunk in chunks {
    out += &format!("{:x}\r\n{chunk}\r\n", chunk.len());
  }
  out
}

#[test]
fn a_chunked_form() {
  let body = upload_of(&a_txt());
  let (first, rest) = body.split_at(body.find("llo\r\n").unwrap());
  let input = chunked(&[first, rest]);
  let mut harness = sent(Options::new(), &(input.clone() + "0\r\n\r\n"), |_| {});
  assert_eq!(harness.take_output(), uploaded("a.txt:5"));
  assert_eq!(harness.transport(), TransportState::Open);

  let mut harness = sent(Options::new(), &input, |_| {});
  let answer = uploaded("a.txt:5").replacen(VARY, &format!("{VARY}\r\n{CLOSE}"), 1);
  assert_eq!(harness.take_output(), answer);
}

#[test]
fn an_unmapped_part_is_skipped() {
  let unmapped = part("name=\"x\"; filename=\"x.txt\"", &[], "bye");
  let files = unmapped + &a_txt();
  let mut harness = sent(Options::new(), &post(&upload_of(&files)), |_| {});
  assert_eq!(harness.take_output(), uploaded("a.txt:5"));
  assert_eq!(starts(&harness).len(), 1);
}

#[test]
fn the_first_of_two_parts_wins() {
  let again = part("name*=utf-8''%30; filename=\"b.txt\"", &[], "bye");
  let files = a_txt() + &again;
  let mut harness = sent(Options::new(), &post(&upload_of(&files)), |_| {});
  assert_eq!(harness.take_output(), uploaded("a.txt:5"));
  let duplicate = Event::LimitHit {
    limit: LimitKind::DuplicatePart,
  };
  assert_eq!(harness.raised(duplicate), 1);
}

#[test]
fn a_file_that_never_came() {
  let mut harness = sent(Options::new(), &post(&upload_of("")), |_| {});
  assert_eq!(harness.take_output(), failed(UploadError::Missing));
  assert!(starts(&harness).is_empty());

  // The body ends in its file.
  let whole = upload_of(&a_txt());
  let short = whole.strip_suffix(END).unwrap();
  let mut harness = sent(Options::new(), &post(short), |_| {});
  assert_eq!(harness.take_output(), failed(UploadError::Truncated));

  // The closing line has no line break of its own, so the end of the body proves it.
  let bare = upload_of("");
  let bare = bare.strip_suffix("\r\n").unwrap();
  let mut harness = sent(Options::new(), &post(bare), |_| {});
  assert_eq!(harness.take_output(), failed(UploadError::Missing));
}

#[test]
fn a_part_head_is_kept_once() {
  let nulls = ["null"; 1_000].join(",");
  let query = "mutation ($f: [Upload!]!) { uploads(files: $f) }";
  let request = operations(query, &format!(r#"{{"f":[{nulls}]}}"#));
  let paths: Vec<String> = (0..1_000).map(|i| format!("\"variables.f.{i}\"")).collect();
  let map = format!(r#"{{"0":[{}]}}"#, paths.join(","));
  let name = "n".repeat(4_000);
  let input = body(
    &request,
    &map,
    &file(&format!("; filename=\"{name}\""), &[]),
  );
  let harness = sent(Options::new(), &post(&input), |harness| {
    for number in 0..1_000 {
      harness.reader(number, Reader::Never);
    }
  });
  let mut places = Vec::new();
  for seen in harness.actions() {
    if let Seen::UploadStart { filename, .. } = seen {
      let filename = filename.as_ref().unwrap();
      assert_eq!(filename.len(), 4_000);
      places.push(filename.as_ptr());
    }
  }
  assert_eq!(places.len(), 1_000);
  places.dedup();
  assert_eq!(places.len(), 1);
}

/// Forms whose file has a head that cannot be read.
fn unreadable_heads() -> Vec<String> {
  [
    "; filename=\"dir\\\"",
    "; filename=\"a\"; filename=\"b\"",
    "; filename*=UTF-8''%E4%",
  ]
  .iter()
  .map(|named| post(&upload_of(&file(named, &[]))))
  .collect()
}

#[test]
fn a_refused_part_head() {
  for input in unreadable_heads() {
    let mut harness = sent(Options::new(), &input, |_| {});
    assert_eq!(harness.take_output(), failed(UploadError::Malformed));
    assert_eq!(harness.transport(), TransportState::Open);
  }
}

#[test]
fn the_dot_net_pair() {
  let pair = part(
    "name=0; filename=a.txt; filename*=utf-8''a.txt",
    &[],
    "hello",
  );
  let mut harness = sent(Options::new(), &post(&upload_of(&pair)), |_| {});
  assert_eq!(harness.take_output(), uploaded("a.txt:5"));

  let named = "; filename=\"=?utf-8?B?5Lit5paH?=\"; filename*=utf-8''%E4%B8%AD%E6%96%87";
  let mut harness = sent(Options::new(), &post(&upload_of(&file(named, &[]))), |_| {});
  assert_eq!(harness.take_output(), failed(UploadError::Malformed));
}

#[test]
fn encoded_and_nested() {
  for (field, error) in [
    ("Content-Transfer-Encoding: base64", UploadError::Encoded),
    (
      "Content-Type: multipart/mixed; boundary=c",
      UploadError::Nested,
    ),
  ] {
    let files = file("", &[field]);
    let mut harness = sent(Options::new(), &post(&upload_of(&files)), |_| {});
    assert_eq!(harness.take_output(), failed(error));
    assert_eq!(starts(&harness).len(), 1);
  }
  let files = file("", &["Content-Transfer-Encoding: BINARY"]);
  let mut harness = sent(Options::new(), &post(&upload_of(&files)), |_| {});
  assert_eq!(harness.take_output(), uploaded(":5"));
}

#[test]
fn a_continue_waits_for_the_answer() {
  let content = upload_of(&a_txt());
  let input = post_with(&content, &["Expect: 100-continue"]);
  let head = input.strip_suffix(content.as_str()).unwrap();
  let mut harness = Harness::new(Options::new());
  harness.feed(head.as_bytes());
  assert_eq!(harness.take_output(), "");
  harness.authenticate(who(Class::Operator));
  assert_eq!(harness.take_output(), "HTTP/1.1 100 \r\n\r\n");
  harness.feed(content.as_bytes());
  assert_eq!(harness.take_output(), uploaded("a.txt:5"));
}

#[test]
fn a_refused_form_frees_its_operation() {
  let request = operations(QUERY, r#"{"f":null}"#);
  for content in [
    body(&operations("mutation {", "{}"), "{}", ""),
    body(&operations("{ nope }", "{}"), "{}", ""),
    body(&request, "{ x }", ""),
  ] {
    let input = post_with(&content, &[ACCEPT_G]) + &post_hello();
    let mut harness = sent(Options::new(), &input, |_| {});
    assert_eq!(statuses(&harness), [400, 200]);
    let output = harness.take_output();
    assert!(output.ends_with(hello(G).as_str()), "{output}");
  }
}

const START: i64 = 1_700_000_000;

#[test]
fn expired_before_it_opens() {
  let expiry = Expiry {
    unix: START + 5,
    challenge: Challenge::new(b"Bearer").unwrap(),
  };
  let mut harness = Harness::new(Options::new());
  harness.feed(post(&upload_of(&a_txt())).as_bytes());
  let ticket = harness.last_ticket();
  harness.call(|connection, now| {
    let answer = who_until(Class::Operator, Some(expiry));
    connection.handle_authenticated(now, ticket, answer);
  });
  harness.set_unix(START + 5);
  // Nothing is sent, so the first call of this turn is a poll.
  harness.feed(b"");
  // The date is that of the clock as it was moved.
  let date = "Date: Tue, 14 Nov 2023 22:13:25 GMT";
  let fields = [date, "WWW-Authenticate: Bearer", NO_BODY, VARY, CLOSE];
  assert_eq!(
    harness.take_output(),
    undated("401 Unauthorized", &fields, "")
  );
  assert_unopened(&harness);
}

#[test]
fn a_revocation_while_the_map_arrives() {
  let input = post(&upload_of(&a_txt()));
  for inside in ["mutation", "variables.f\"]"] {
    let (first, _) = input.split_at(input.find(inside).unwrap() + 4);
    let mut harness = sent(Options::new(), first, |_| {});
    let ticket = harness.last_ticket();
    harness.revoke(ticket, "withdrawn");
    let forbidden = reply("403 Forbidden", &[NO_BODY, VARY, CLOSE], "");
    assert_eq!(harness.take_output(), forbidden);
    assert_eq!(harness.transport(), TransportState::Lingering);
    assert_unopened(&harness);
  }
}

/// `operations` with a variable that is not of its type, which the session finds.
fn uncoerced() -> String {
  let query = "mutation ($f: Upload!, $v: Int) { upload(file: $f) write(v: $v) }";
  operations(query, r#"{"f":null,"v":"x"}"#)
}

#[test]
fn an_operation_refused_after_begin() {
  let input = post_with(&body(&uncoerced(), MAP, &a_txt()), &[ACCEPT_G]);
  let mut harness = sent(Options::new(), &input, |_| {});
  one_error(&harness.take_output(), "400 Bad Request", G);
  assert_eq!(harness.begun(), 1);
  assert!(starts(&harness).is_empty());
  assert_eq!(ends(&harness), [Err(UploadError::Truncated)]);
  assert_eq!(harness.transport(), TransportState::Open);
}

#[test]
fn the_tail_is_still_to_come() {
  for (behind, stays) in [(200, false), (50, true)] {
    let epilogue = "x".repeat(behind - END.len());
    let content = body(&uncoerced(), MAP, "") + &epilogue;
    let input = post_with(&content, &[ACCEPT_G]);
    let options = || Options::new().with_discard_max(100);
    let check = |cuts: &[usize]| {
      let mut harness = split(options(), input.as_bytes(), cuts);
      let output = harness.take_output();
      assert!(output.starts_with("HTTP/1.1 400 "), "{output}");
      assert_eq!(output.contains(CLOSE), !stays, "{behind} at {cuts:?}");
      let is_open = harness.transport() == TransportState::Open;
      assert_eq!(is_open, stays, "{behind} at {cuts:?}");
    };
    check(&[]);
    every_split(input.as_bytes(), 1, check);
  }
}

#[test]
fn the_opening_pumps_a_full_buffer() {
  let large = part("name=\"0\"", &[], &"x".repeat(200_000));
  let content = body(&operations("{ slow }", "{}"), r#"{"0":[]}"#, &large);
  let input = post(&content);
  let mut rest = input.as_bytes();
  // What was not read by the time of the answer would close the connection.
  let options = Options::new()
    .with_input_buffer_max(NonZeroU32::new(262_144).unwrap())
    .with_discard_max(0);
  let mut harness = Harness::new(options);
  while !rest.is_empty() {
    let n = harness.call(|connection, now| {
      let buffer = connection.read_buffer().expect("there is room");
      let n = buffer.len().min(rest.len());
      buffer[..n].copy_from_slice(&rest[..n]);
      connection.handle_read(now, n);
      n
    });
    rest = &rest[n..];
  }
  // The question is asked by a poll, and then nothing but polls comes.
  harness.feed(b"");
  harness.authenticate(who(Class::Operator));
  harness.answer("slow", TestValue::Text("done".to_owned()));
  let answer = json("200 OK", J, r#"{"data":{"slow":"done"}}"#);
  assert_eq!(harness.take_output(), answer);
  assert_eq!(harness.transport(), TransportState::Open);
}

#[test]
fn a_tail_never_becomes_a_request() {
  let smuggled = part("name=\"0\"", &[], "GET /x HTTP/1.1\r\n\r\n");
  let content = body(&uncoerced(), MAP, &smuggled);
  for (accept, status) in [(ACCEPT_G, 400), ("Accept: text/event-stream", 200)] {
    let input = post_with(&content, &[accept]) + &post_hello();
    let mut harness = sent(Options::new(), &input, |_| {});
    assert_eq!(statuses(&harness), [status, 200], "{accept}");
    assert_eq!(harness.tickets().len(), 2);
    let output = harness.take_output();
    let first = output
      .strip_suffix(hello(G).as_str())
      .expect("the second is last");
    let is_stream = first.contains("text/event-stream");
    assert_eq!(is_stream, status == 200, "{first}");
    assert_eq!(first.matches("HTTP/1.1 ").count(), 1, "{first}");
    assert_eq!(first.matches(r#"{"message":"#).count(), 1, "{first}");
  }
}

#[test]
fn a_reset_ends_every_file() {
  let half = |query: &str| {
    let content = body(&operations(query, r#"{"f":null}"#), MAP, &a_txt());
    let input = post(&content);
    let (first, _) = input.split_at(input.find("llo\r\n").unwrap());
    sent(Options::new(), first, |_| {})
  };
  let mut harness = half(QUERY);
  harness.reset();
  assert_eq!(ends(&harness), [Err(UploadError::Truncated)]);
  assert_eq!(reasons(&harness), [EndReason::Complete]);
  assert!(harness.finished());
  assert!(harness.output().is_empty());

  let mut harness = half("query ($f: Upload!) { peek(file: $f) }");
  let finished = harness.call(|connection, now| {
    connection.handle_reset(now);
    connection.is_finished()
  });
  assert!(finished);
  harness.tick();
  assert_eq!(ends(&harness), [Err(UploadError::Truncated)]);
  assert_eq!(reasons(&harness), [EndReason::Reset]);
}

/// A connection whose one file has `length` octets, and a reader that asks for nothing by itself.
fn unread(options: Options, length: usize) -> Harness {
  let large = part("name=\"0\"", &[], &"\r".repeat(length));
  sent(options, &post(&upload_of(&large)), |harness| {
    harness.reader(0, Reader::Never);
  })
}

#[test]
fn a_live_reader_gets_what_it_asked() {
  let mut harness = unread(Options::new(), 100_000);
  let upload = starts(&harness)[0];
  let mut had = 0;
  while ends(&harness).is_empty() {
    harness.demand(upload, 4_096);
    let has = harness.content(upload).len();
    assert!(has - had <= 4_096 + 73, "{} octets", has - had);
    assert!(has > had || !ends(&harness).is_empty());
    had = has;
  }
  assert_eq!(had, 100_000);
  assert_eq!(ends(&harness), [Ok(())]);
  harness.answer("upload", TestValue::Text("read".to_owned()));
  assert_eq!(harness.take_output(), uploaded("read"));
}

#[test]
fn a_credit_has_a_ceiling() {
  let options = Options::new().with_upload_credit_max(NonZeroU32::new(4_096).unwrap());
  let mut harness = unread(options, 20_000);
  let upload = starts(&harness)[0];
  harness.demand(upload, 10_000);
  let first = harness.content(upload).len();
  assert!((1..=4_096 + 73).contains(&first), "{first} octets");
  harness.tick();
  assert_eq!(harness.content(upload).len(), first);
  harness.demand(upload, 10_000);
  assert!(harness.content(upload).len() > first);
}

#[test]
fn an_upload_never_read() {
  let mut harness = unread(Options::new(), 10);
  let upload = starts(&harness)[0];
  harness.answer("upload", TestValue::Text("unread".to_owned()));
  assert_eq!(harness.take_output(), uploaded("unread"));
  assert_eq!(ends(&harness), [Err(UploadError::Truncated)]);
  assert_eq!(harness.transport(), TransportState::Open);

  // The two crossed.
  harness.release(upload);
  let stale = Event::Stale {
    what: StaleKind::Upload,
  };
  assert_eq!(harness.raised(stale), 1);
}

#[test]
fn a_late_reader_gets_its_file() {
  let input = post(&upload_of(&a_txt()));
  let mut harness = sent(Options::new(), &input, |harness| {
    harness.reader(0, Reader::After { ms: 60_000 });
  });
  harness.advance(59_999);
  assert_eq!(harness.take_output(), "");
  harness.advance(1);
  assert_eq!(harness.take_output(), uploaded("a.txt:5"));
}

#[test]
fn a_reader_that_lets_go() {
  let first = part("name=\"0\"; filename=\"a.txt\"", &[], "hello");
  let second = part("name=\"1\"; filename=\"b.txt\"", &[], "bye");
  let map = r#"{"0":["variables.a"],"1":["variables.b"]}"#;
  let input = post(&body(TWO, map, &(first + &second)));
  let (first, rest) = input.split_at(input.find("llo\r\n").unwrap());
  let mut harness = sent(Options::new(), first, |harness| {
    harness.reader(0, Reader::StopsAt { octets: 1 });
  });
  harness.feed(rest.as_bytes());
  let expected = r#"{"data":{"two":["a.txt:1","b.txt:3"]}}"#;
  assert_eq!(harness.take_output(), json("200 OK", J, expected));
  // The one that was let go is told nothing more.
  assert_eq!(ends(&harness), [Ok(())]);
  assert_eq!(harness.content(starts(&harness)[0]), b"he");
}

#[test]
fn every_split_reads_the_same_form() {
  let mut inputs = vec![post(&upload_of(&a_txt()))];
  inputs.extend(malformed());
  inputs.extend(unreadable_heads());
  for input in inputs {
    let mut whole = split(Options::new(), input.as_bytes(), &[]);
    let output = whole.take_output();
    let uploads = of_uploads(&whole);
    every_split(input.as_bytes(), 7, |cuts| {
      let mut harness = split(Options::new(), input.as_bytes(), cuts);
      assert_eq!(harness.take_output(), output, "{cuts:?} of {input}");
      assert_eq!(of_uploads(&harness), uploads, "{cuts:?} of {input}");
    });
  }
}
