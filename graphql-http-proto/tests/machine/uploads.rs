//! Where the octets of a form's files go, and what becomes of them when the client breaks off.

use core::{num::NonZeroU32, time::Duration};

use graphql_http_proto::{
  Action, Challenge, EndReason, Event, Expiry, LimitKind, Options, PartId, SpoolError, StaleKind,
  TransportState, UploadError, UploadId,
};

use crate::{
  app::{Class, TestValue},
  forms::{
    END, MAP, QUERY, TWO, answer_all, body, chunked, ends, failed, operations, part, post, reasons,
    sent, starts, uploaded,
  },
  harness::{Harness, Reader, Rng, Seen, SpoolMode, who_until},
  reply::{CLOSE, G, J, NO_BODY, VARY, hello, json, post_hello, reply, statuses},
};

/// A file for two places in the variables, and one for each.
const BOTH: &str = r#"{"0":["variables.a","variables.b"]}"#;
const EACH: &str = r#"{"0":["variables.a"],"1":["variables.b"]}"#;
/// A field of its own in front of the one that takes the file.
const WRITE_FIRST: &str = "mutation ($f: Upload!) { write(v: 1) upload(file: $f) }";
const PEEK: &str = "query ($f: Upload!) { peek(file: $f) }";

/// The file `key`, whose name is `name`.
fn file(key: &str, name: &str, content: &str) -> String {
  let named = format!("name=\"{key}\"; filename=\"{name}\"");
  part(&named, &[], content)
}

/// `length` octets, none of which can begin a delimiter.
fn plain(length: usize) -> String {
  "x".repeat(length)
}

/// The body that sends one file of `content` to `query`.
fn one(query: &str, content: &str) -> String {
  let files = file("0", "a.txt", content);
  body(&operations(query, r#"{"f":null}"#), MAP, &files)
}

/// Options under which what nobody asks for is spooled at once.
fn hasty() -> Options {
  Options::new().with_upload_wait_spool(Duration::ZERO)
}

/// All readers of a request with `count` uploads ask for nothing.
fn idle(harness: &mut Harness, count: u32) {
  for number in 0..count {
    harness.reader(number, Reader::Never);
  }
}

fn count(harness: &Harness, wanted: impl Fn(&Seen) -> bool) -> usize {
  harness.actions().iter().filter(|seen| wanted(seen)).count()
}

fn opens(harness: &Harness) -> usize {
  count(harness, |seen| matches!(seen, Seen::SpoolOpen { .. }))
}

fn discards(harness: &Harness) -> usize {
  count(harness, |seen| matches!(seen, Seen::SpoolDiscard { .. }))
}

/// What each replay offered: the first octet, and how many.
fn replays(harness: &Harness) -> Vec<(u64, u64)> {
  let seen = harness.actions().iter();
  seen
    .filter_map(|seen| match seen {
      Seen::UploadReplay { offset, len, .. } => Some((*offset, *len)),
      _ => None,
    })
    .collect()
}

/// Where each spool begins, and what was written to it.
fn spooled(harness: &Harness) -> Vec<(u64, usize)> {
  let seen = harness.folded();
  seen
    .iter()
    .filter_map(|seen| match seen {
      Seen::SpoolWrite { offset, data, .. } => Some((*offset, data.len())),
      _ => None,
    })
    .collect()
}

fn hit(limit: LimitKind) -> Event {
  Event::LimitHit { limit }
}

fn stale(what: StaleKind) -> Event {
  Event::Stale { what }
}

fn text(value: &str) -> TestValue {
  TestValue::Text(value.to_owned())
}

/// The answer of `two`, whose items are `first` and `second`.
fn two(first: &str, second: &str) -> String {
  json(
    "200 OK",
    J,
    &format!(r#"{{"data":{{"two":["{first}","{second}"]}}}}"#),
  )
}

/// `answer`, which says too that the connection closes.
fn closing(answer: &str) -> String {
  answer.replacen(VARY, &format!("{VARY}\r\n{CLOSE}"), 1)
}

/// The answer to a client that had its time.
fn unanswered() -> String {
  reply("500 Internal Server Error", &[NO_BODY, VARY, CLOSE], "")
}

#[test]
fn two_paths_spool_from_the_start() {
  let input = post(&body(TWO, BOTH, &file("0", "a.txt", "hello")));
  let mut harness = sent(Options::new(), &input, |harness| {
    harness.spool(SpoolMode::Hold);
  });
  assert_eq!(opens(&harness), 1);
  assert_eq!(spooled(&harness), [(0, 5)]);
  let part = starts(&harness)[0].part();
  assert_eq!(harness.unreported(part), 5);
  harness.written(part, 4);
  assert!(replays(&harness).is_empty());
  harness.written(part, 1);
  assert_eq!(replays(&harness), [(0, 5), (0, 5)]);
  assert_eq!(harness.take_output(), two("a.txt:5", "a.txt:5"));
  for upload in starts(&harness) {
    assert_eq!(harness.content(upload), b"hello");
  }
  assert_eq!(discards(&harness), 1);
}

#[test]
fn a_file_without_an_octet() {
  let empty = file("0", "a.txt", "");
  let mut harness = sent(Options::new(), &post(&body(TWO, BOTH, &empty)), |_| {});
  assert_eq!(harness.take_output(), two("a.txt:0", "a.txt:0"));
  assert_eq!(starts(&harness).len(), 2);
  assert_eq!(ends(&harness), [Ok(()), Ok(())]);
  assert_eq!(opens(&harness), 0);

  let mut harness = sent(Options::new(), &post(&one(QUERY, "")), |_| {});
  assert_eq!(harness.take_output(), uploaded("a.txt:0"));
  assert_eq!(starts(&harness).len(), 1);
  assert_eq!(ends(&harness), [Ok(())]);
  assert_eq!(opens(&harness), 0);
}

/// A form of two files for two uploads.
fn two_files(first: &str, second: &str) -> String {
  let files = file("0", "a.txt", first) + &file("1", "b.txt", second);
  post(&body(TWO, EACH, &files))
}

#[test]
fn a_later_file_first() {
  let mut harness = sent(Options::new(), &two_files("hello", "bye"), |harness| {
    harness.reader(0, Reader::AfterStart { number: 1 });
  });
  assert_eq!(harness.take_output(), two("a.txt:5", "b.txt:3"));
  assert_eq!(spooled(&harness), [(0, 5)]);
  let second = starts(&harness)[1];
  let is_live = |seen: &Seen| matches!(seen, Seen::UploadData { upload, .. } if *upload == second);
  assert_eq!(count(&harness, is_live), 1);
}

#[test]
fn the_replay_starts_where_the_live_octets_ended() {
  let input = two_files(&plain(10_000), "bye");
  let mut harness = sent(Options::new(), &input, |harness| idle(harness, 2));
  let [first, second] = harness.attached()[..] else {
    panic!("two are attached");
  };
  harness.demand(first, 4_096);
  assert_eq!(harness.content(first).len(), 4_096);
  assert_eq!(opens(&harness), 0);
  harness.demand(second, 1_000);
  assert_eq!(spooled(&harness), [(4_096, 5_904)]);
  assert_eq!(replays(&harness), [(4_096, 5_904)]);
  harness.reader(0, Reader::All);
  harness.reader(1, Reader::All);
  harness.tick();
  assert_eq!(harness.content(first), plain(10_000).as_bytes());
  assert_eq!(harness.take_output(), two("a.txt:10000", "b.txt:3"));
}

#[test]
fn a_wait_ends_in_a_second() {
  let input = post(&one(QUERY, "hello"));
  let mut harness = sent(Options::new(), &input, |harness| idle(harness, 1));
  harness.advance(999);
  assert_eq!(opens(&harness), 0);
  harness.advance(1);
  assert_eq!(opens(&harness), 1);
}

#[test]
fn a_reader_that_awaits_the_head() {
  let mut harness = sent(Options::new(), &two_files("hello", "bye"), |harness| {
    harness.reader(0, Reader::AfterStart { number: 1 });
    harness.reader(1, Reader::AfterStart { number: 1 });
  });
  harness.advance(999);
  assert_eq!(starts(&harness).len(), 1);
  harness.advance(1);
  assert_eq!(starts(&harness).len(), 2);
  assert_eq!(harness.take_output(), two("a.txt:5", "b.txt:3"));
}

#[test]
fn a_zero_wait_spools_at_once() {
  let input = post(&one(QUERY, "hello"));
  let harness = sent(hasty(), &input, |harness| idle(harness, 1));
  assert_eq!(opens(&harness), 1);
  assert_eq!(harness.next_timeout(), None);
}

#[test]
fn the_wait_starts_at_the_opening() {
  let mut harness = Harness::new(Options::new());
  idle(&mut harness, 1);
  harness.feed(post(&one(QUERY, "hello")).as_bytes());
  harness.advance(5_000);
  answer_all(&mut harness);
  harness.advance(999);
  assert_eq!(opens(&harness), 0);
  harness.advance(1);
  assert_eq!(opens(&harness), 1);
}

#[test]
fn a_demand_ends_the_wait() {
  let input = post(&one(QUERY, &plain(10_000)));
  let mut harness = sent(Options::new(), &input, |harness| idle(harness, 1));
  harness.advance(900);
  harness.demand(starts(&harness)[0], 4_096);
  harness.advance(999);
  assert_eq!(opens(&harness), 0);
  harness.advance(1);
  assert_eq!(spooled(&harness), [(4_096, 5_904)]);
}

#[test]
fn a_released_file_is_discarded() {
  let input = two_files(&plain(10_000), "bye");
  let mut harness = sent(Options::new(), &input, |harness| {
    harness.reader(0, Reader::Never);
    harness.reader(1, Reader::AfterStart { number: 1 });
  });
  let first = starts(&harness)[0];
  harness.demand(first, 10);
  harness.release(first);
  assert_eq!(harness.content(first).len(), 10);
  assert_eq!(harness.content(starts(&harness)[1]), b"bye");
  assert_eq!(opens(&harness), 0);
}

#[test]
fn one_reader_of_two_lets_go() {
  let input = post(&body(TWO, BOTH, &file("0", "a.txt", "hello")));
  let mut harness = sent(Options::new(), &input, |harness| {
    harness.spool(SpoolMode::Hold);
    harness.reader(0, Reader::Never);
  });
  let [first, second] = starts(&harness)[..] else {
    panic!("two start");
  };
  harness.release(first);
  assert_eq!(discards(&harness), 0);
  harness.written(first.part(), 5);
  assert_eq!(replays(&harness), [(0, 5)]);
  assert_eq!(harness.content(second), b"hello");
  assert_eq!(discards(&harness), 1);
}

#[test]
fn a_release_while_half_written() {
  let input = post(&one(QUERY, &plain(10_000)));
  let mut harness = sent(hasty(), &input, |harness| {
    harness.spool(SpoolMode::Hold);
    idle(harness, 1);
  });
  let upload = starts(&harness)[0];
  harness.written(upload.part(), 4_000);
  harness.release(upload);
  assert_eq!(discards(&harness), 1);
  harness.written(upload.part(), 6_000);
  assert_eq!(harness.raised(stale(StaleKind::Spool)), 1);
  assert_eq!(discards(&harness), 1);
  assert!(replays(&harness).is_empty());
}

#[test]
fn a_finished_spool_is_discarded() {
  let form = post(&body(TWO, BOTH, &file("0", "a.txt", "hello")));
  let harness = sent(Options::new(), &(form + &post_hello()), |_| {});
  assert_eq!(statuses(&harness), [200, 200]);
  let place = |wanted: fn(&Seen) -> bool| harness.actions().iter().rposition(wanted).unwrap();
  let discard = place(|seen| matches!(seen, Seen::SpoolDiscard { .. }));
  let next = place(|seen| matches!(seen, Seen::Authenticate { .. }));
  assert!(discard < next);
  assert_eq!(discards(&harness), 1);
}

#[test]
fn two_paths_of_an_ended_operation() {
  let input = post(&body(TWO, BOTH, &file("0", "a.txt", "hello")));
  let (first, rest) = input.split_at(input.find("name=\"0\"").unwrap());
  let mut harness = sent(Options::new(), first, |harness| idle(harness, 2));
  harness.answer("two", TestValue::List(vec![text("no"), text("no")]));
  assert_eq!(harness.take_output(), two("no", "no"));
  harness.feed((rest.to_owned() + &post_hello()).as_bytes());
  answer_all(&mut harness);
  assert_eq!(harness.take_output(), hello(G));
  assert_eq!(opens(&harness), 0);
  assert_eq!(ends(&harness), [Err(UploadError::Truncated); 2]);
}

#[test]
fn an_answer_during_a_replay() {
  let input = post(&body(TWO, BOTH, &file("0", "a.txt", "hello")));
  let mut harness = sent(Options::new(), &input, |harness| idle(harness, 2));
  assert_eq!(replays(&harness).len(), 2);
  assert_eq!(discards(&harness), 0);
  harness.answer("two", TestValue::List(vec![text("no"), text("no")]));
  assert_eq!(harness.take_output(), two("no", "no"));
  assert!(ends(&harness).is_empty());
  assert_eq!(discards(&harness), 1);
}

#[test]
fn an_operation_that_answers_first() {
  for (length, stays) in [(100, true), (2_000_000, false)] {
    let input = post(&one(QUERY, &plain(length)));
    let (first, rest) = input.split_at(input.find("xxx").unwrap());
    let mut harness = sent(Options::new(), first, |harness| idle(harness, 1));
    harness.answer("upload", text("no"));
    if stays {
      assert_eq!(harness.take_output(), uploaded("no"));
      harness.feed((rest.to_owned() + &post_hello()).as_bytes());
      answer_all(&mut harness);
      assert_eq!(harness.take_output(), hello(G));
    } else {
      assert_eq!(harness.take_output(), closing(&uploaded("no")));
      assert_eq!(harness.transport(), TransportState::Lingering);
    }
  }
}

#[test]
fn a_serial_mutation_that_takes_long() {
  let input = post(&one(WRITE_FIRST, &plain(2_000_000)));
  let mut harness = sent(Options::new(), &input, |harness| {
    harness.spool(SpoolMode::Hold);
  });
  // The disk holds all it may, and the rest of the body waits for it. Nobody waits for the client.
  harness.advance(45_000);
  let part = starts(&harness)[0].part();
  assert!(harness.unreported(part) >= 1_048_576);
  assert!(ends(&harness).is_empty());
  harness.answer("write", TestValue::Int(1));
  harness.spool(SpoolMode::AtOnce);
  let expected = r#"{"data":{"write":1,"upload":"a.txt:2000000"}}"#;
  assert_eq!(harness.take_output(), json("200 OK", J, expected));
}

#[test]
fn a_body_larger_than_the_buffer() {
  let input = post(&one(QUERY, &plain(200 * 1_024)));
  let mut harness = sent(Options::new(), &input, |_| {});
  assert_eq!(harness.take_output(), uploaded("a.txt:204800"));
}

#[test]
fn a_disk_that_fails() {
  for (e, error) in [
    (SpoolError::Full, UploadError::SpoolFull),
    (SpoolError::Failed, UploadError::Spool),
  ] {
    let input = two_files(&plain(10_000), "bye");
    let mut harness = sent(Options::new(), &input, |harness| {
      harness.spool(SpoolMode::FailsAt { octets: 5_000, e });
      harness.reader(0, Reader::AfterStart { number: 1 });
    });
    // The second file ends first: the whole form is read at its reader's demand, and the disk
    // reports only afterwards.
    assert_eq!(ends(&harness), [Ok(()), Err(error)]);
    assert_eq!(harness.content(starts(&harness)[1]), b"bye");
    assert_eq!(discards(&harness), 1);
    assert_eq!(statuses(&harness), [200]);
    let output = harness.take_output();
    assert!(output.contains(&error.to_string()), "{output}");
  }
}

#[test]
fn the_last_write_fails() {
  let input = post(&body(TWO, BOTH, &file("0", "a.txt", "hello")));
  let mut harness = sent(Options::new(), &input, |harness| {
    harness.spool(SpoolMode::Hold);
  });
  let part = starts(&harness)[0].part();
  harness.spool_fails(part, SpoolError::Failed);
  assert_eq!(ends(&harness), [Err(UploadError::Spool); 2]);
  assert!(replays(&harness).is_empty());
  assert_eq!(discards(&harness), 1);
}

#[test]
fn one_file_too_large() {
  let options = || Options::new().with_bytes_per_upload(1_000);
  let input = post(&one(QUERY, &plain(1_000)));
  let mut harness = sent(options(), &input, |_| {});
  assert_eq!(harness.take_output(), uploaded("a.txt:1000"));
  assert_eq!(harness.raised(hit(LimitKind::UploadBytes)), 0);

  let input = post(&one(QUERY, &plain(1_001)));
  let mut harness = sent(options(), &input, |_| {});
  assert_eq!(harness.take_output(), failed(UploadError::TooLarge));
  assert_eq!(harness.raised(hit(LimitKind::UploadBytes)), 1);
}

#[test]
fn a_form_error_after_the_opening() {
  let files = file("0", "a.txt", "hello") + &file("1", "dir\\", "bye");
  let mut harness = sent(Options::new(), &post(&body(TWO, EACH, &files)), |_| {});
  assert_eq!(ends(&harness), [Ok(()), Err(UploadError::Malformed)]);
  assert_eq!(harness.content(starts(&harness)[0]), b"hello");
  assert_eq!(statuses(&harness), [200]);
  let output = harness.take_output();
  assert!(output.contains(&UploadError::Malformed.to_string()));
}

#[test]
fn a_whole_file_survives_the_cut() {
  let query = "mutation ($f: [Upload!]!) { uploads(files: $f) }";
  let request = operations(query, r#"{"f":[null,null,null]}"#);
  let map = r#"{"0":["variables.f.0","variables.f.1"],"1":["variables.f.2"]}"#;
  let first = file("0", "a.txt", "hello");
  let broken = post(&body(
    &request,
    map,
    &(first.clone() + &file("1", "dir\\", "")),
  ));
  let silent = post(&body(&request, map, &(first + &file("1", "b.txt", "bye"))));
  let silent = &silent[..silent.find("ye\r\n").unwrap()];
  for (input, error) in [
    (broken.as_str(), UploadError::Malformed),
    (silent, UploadError::Truncated),
  ] {
    let mut harness = sent(Options::new(), input, |harness| {
      harness.spool(SpoolMode::Hold);
    });
    harness.advance(30_000);
    assert_eq!(ends(&harness), [Err(error)]);
    assert!(replays(&harness).is_empty());
    let uploads = harness.attached();
    harness.written(uploads[0].part(), 5);
    assert_eq!(replays(&harness), [(0, 5), (0, 5)]);
    assert_eq!(harness.content(uploads[0]), b"hello");
    assert_eq!(harness.content(uploads[1]), b"hello");
    assert_eq!(ends(&harness), [Err(error)]);
    assert_eq!(discards(&harness), 1);
  }
}

/// The body of one file for `query`, up to the middle of its `length` octets.
fn half(query: &str, length: usize) -> String {
  let whole = one(query, &plain(length));
  let middle = whole.find("xxx").unwrap() + length / 2;
  whole[..middle].to_owned()
}

#[test]
fn the_cap_after_the_opening() {
  let capped = |query: &str| {
    let first = half(query, 200);
    let within = u64::try_from(first.len()).unwrap();
    let options = hasty().with_upload_total_max(within + 10);
    sent(options, &chunked(&[&first, &plain(100)]), |_| {})
  };
  let framed = {
    let first = half(QUERY, 200);
    let options = Options::new().with_max_chunk_framing_bytes(40);
    let mut chunks = vec![first.as_str()];
    chunks.extend(["x"; 40]);
    sent(options, &chunked(&chunks), |_| {})
  };
  for (mut harness, limit) in [
    (capped(QUERY), LimitKind::RequestBody),
    (framed, LimitKind::ChunkFraming),
  ] {
    assert_eq!(ends(&harness), [Err(UploadError::TooLarge)]);
    let expected = closing(&failed(UploadError::TooLarge));
    assert_eq!(harness.take_output(), expected);
    assert_eq!(harness.raised(hit(limit)), 1);
    assert_eq!(harness.transport(), TransportState::Lingering);
  }

  // Nobody can be heard to leave from there on, so its operation has a time.
  let mut harness = capped(WRITE_FIRST);
  assert_eq!(ends(&harness), [Err(UploadError::TooLarge)]);
  assert_eq!(harness.take_output(), "");
  assert_eq!(harness.next_timeout(), Some(30_000));
  harness.advance(30_000);
  assert_eq!(harness.take_output(), unanswered());
  assert_eq!(reasons(&harness), [EndReason::Cancelled]);
}

/// A request for `query` whose client has sent half of its file.
fn halfway(options: Options, query: &str, script: impl FnOnce(&mut Harness)) -> Harness {
  let whole = post(&one(query, &plain(10_000)));
  let middle = whole.find("xxx").unwrap() + 5_000;
  sent(options, &whole[..middle], script)
}

#[test]
fn a_stalled_body_after_the_opening() {
  let stalled = || {
    let mut harness = halfway(Options::new(), QUERY, |_| {});
    harness.advance(29_999);
    assert!(ends(&harness).is_empty());
    harness.advance(1);
    assert_eq!(ends(&harness), [Err(UploadError::Truncated)]);
    assert_eq!(harness.raised(hit(LimitKind::RequestRate)), 0);
    let expected = closing(&failed(UploadError::Truncated));
    assert_eq!(harness.take_output(), expected);
    assert_eq!(harness.transport(), TransportState::Lingering);
    harness
  };
  let mut harness = stalled();
  harness.eof();
  assert_eq!(harness.transport(), TransportState::CloseAfterFlush);
  let mut harness = stalled();
  harness.advance(5_000);
  assert_eq!(harness.transport(), TransportState::Closed);

  // One that sends too slowly.
  let whole = post(&one(QUERY, &plain(100_000)));
  let (head, rest) = whole.split_at(whole.find("xxx").unwrap());
  let mut harness = Harness::new(Options::new());
  harness.feed(head.as_bytes());
  answer_all(&mut harness);
  for second in 0..30 {
    assert!(ends(&harness).is_empty(), "{second}");
    harness.feed(&rest.as_bytes()[second * 512..(second + 1) * 512]);
    harness.advance(1_000);
  }
  assert_eq!(ends(&harness), [Err(UploadError::Truncated)]);
  assert_eq!(harness.raised(hit(LimitKind::RequestRate)), 1);

  // An operation that does not answer. Until its file is spooled, the client is not what is
  // waited for.
  for (query, reader) in [(WRITE_FIRST, Reader::All), (PEEK, Reader::Never)] {
    let mut harness = halfway(Options::new(), query, |harness| harness.reader(0, reader));
    harness.advance(1_000);
    harness.feed(b"xxx");
    harness.advance(29_999);
    assert!(ends(&harness).is_empty(), "{query}");
    harness.advance(1);
    assert_eq!(ends(&harness), [Err(UploadError::Truncated)], "{query}");
    harness.advance(29_999);
    assert!(reasons(&harness).is_empty(), "{query}");
    harness.advance(1);
    assert_eq!(reasons(&harness), [EndReason::Cancelled], "{query}");
    assert_eq!(harness.take_output(), unanswered(), "{query}");
  }
}

#[test]
fn an_expiry_in_the_middle() {
  let expiry = Expiry {
    unix: 1_700_000_005,
    challenge: Challenge::new(b"Bearer").unwrap(),
  };
  let whole = post(&one(PEEK, &plain(10_000)));
  let mut harness = Harness::new(Options::new());
  harness.feed(&whole.as_bytes()[..whole.len() - 5_000]);
  harness.authenticate(who_until(Class::Operator, Some(expiry)));
  harness.advance(5_000);
  let fields = ["WWW-Authenticate: Bearer", NO_BODY, VARY, CLOSE];
  let expired = reply("401 Unauthorized", &fields, "");
  assert_eq!(harness.take_output(), expired);
  assert_eq!(ends(&harness), [Err(UploadError::Truncated)]);
  assert_eq!(reasons(&harness), [EndReason::Expired]);
}

#[test]
fn a_shutdown_in_the_middle() {
  let whole = post(&one(QUERY, &plain(10_000)));
  let (first, rest) = whole.split_at(whole.len() - 5_000);
  let mut harness = sent(Options::new(), first, |_| {});
  harness.shutdown(10_000);
  harness.feed(rest.as_bytes());
  assert_eq!(harness.take_output(), closing(&uploaded("a.txt:10000")));
  assert_eq!(harness.transport(), TransportState::CloseAfterFlush);

  let mut harness = sent(Options::new(), first, |_| {});
  harness.shutdown(10_000);
  harness.advance(9_999);
  assert!(ends(&harness).is_empty());
  harness.advance(1);
  assert_eq!(ends(&harness), [Err(UploadError::Truncated)]);
  assert_eq!(reasons(&harness), [EndReason::Closed]);
  assert_eq!(harness.transport(), TransportState::Closed);
  assert!(harness.finished());
  assert_eq!(harness.take_output(), "");
}

/// How the client breaks off.
#[derive(Clone, Copy, Debug)]
enum Cut {
  /// Its side ends.
  Eof,
  /// It sends a line that begins no chunk.
  Chunk,
}

const CUTS: [Cut; 2] = [Cut::Eof, Cut::Chunk];

/// A request for `query` that is spooled, and is cut inside its file by `cut`.
fn cut_inside(options: Options, query: &str, cut: Cut) -> Harness {
  let mut harness = match cut {
    Cut::Eof => halfway(options, query, |harness| idle(harness, 1)),
    Cut::Chunk => {
      let input = chunked(&[&half(query, 10_000)]);
      sent(options, &input, |harness| idle(harness, 1))
    }
  };
  // What nobody asks for holds the body, and what cuts it is behind that.
  harness.advance(1_000);
  assert_eq!(opens(&harness), 1);
  match cut {
    Cut::Eof => harness.eof(),
    Cut::Chunk => harness.feed(b"zz\r\n"),
  }
  assert_eq!(ends(&harness), [Err(UploadError::Truncated)], "{cut:?}");
  assert_eq!(discards(&harness), 1, "{cut:?}");
  assert_eq!(harness.transport(), TransportState::CloseAfterFlush);
  let output = harness.take_output();
  match cut {
    Cut::Eof => assert_eq!(output, ""),
    Cut::Chunk => {
      assert!(output.starts_with("HTTP/1.1 400 "), "{output}");
      assert!(output.ends_with("\r\n\r\n"), "{output}");
    }
  }
  harness
}

#[test]
fn a_cut_body_spares_what_began() {
  for cut in CUTS {
    let mut harness = cut_inside(Options::new(), WRITE_FIRST, cut);
    assert!(!harness.finished());
    harness.reader(0, Reader::All);
    harness.advance(20_000);
    assert!(reasons(&harness).is_empty(), "{cut:?}");
    harness.answer("write", TestValue::Int(1));
    assert_eq!(reasons(&harness), [EndReason::Complete], "{cut:?}");
    assert!(harness.finished());
    assert_eq!(ends(&harness).len(), 1);
    assert_eq!(harness.take_output(), "");
  }
}

#[test]
fn a_cut_body_has_its_time() {
  let options = || {
    Options::new()
      .with_abandoned_timeout(Duration::from_secs(20))
      .with_drain_timeout(Duration::from_secs(10))
  };
  for (cut, time, reason) in [
    (Cut::Eof, 20_000, EndReason::Cancelled),
    (Cut::Chunk, 10_000, EndReason::Closed),
  ] {
    let mut harness = cut_inside(options(), WRITE_FIRST, cut);
    harness.advance(time - 1);
    assert!(reasons(&harness).is_empty(), "{cut:?}");
    harness.advance(1);
    assert_eq!(reasons(&harness), [reason]);
    assert!(harness.finished());
  }
}

#[test]
fn a_cut_body_and_a_revocation() {
  let mut harness = cut_inside(Options::new(), WRITE_FIRST, Cut::Eof);
  harness.advance(10_000);
  let ticket = harness.last_ticket();
  harness.revoke(ticket, "withdrawn");
  assert_eq!(harness.raised(stale(StaleKind::Ticket)), 1);
  harness.advance(19_999);
  assert!(reasons(&harness).is_empty());
  harness.advance(1);
  assert_eq!(reasons(&harness), [EndReason::Cancelled]);
}

#[test]
fn a_waiting_reader_hears_of_the_cut() {
  let query = "mutation ($f: Upload!) { upload(file: $f) write(v: 1) }";
  let mut harness = halfway(Options::new(), query, |_| {});
  harness.eof();
  assert_eq!(ends(&harness), [Err(UploadError::Truncated)]);
  assert_eq!(harness.asked(), 1);
  harness.answer("write", TestValue::Int(1));
  assert_eq!(reasons(&harness), [EndReason::Complete]);
  assert!(harness.finished());
}

#[test]
fn a_cut_body_ends_a_query() {
  for cut in CUTS {
    let harness = cut_inside(Options::new(), PEEK, cut);
    assert_eq!(reasons(&harness), [EndReason::Closed], "{cut:?}");
    assert!(harness.finished());
  }
}

#[test]
fn a_reset_in_the_middle() {
  for (query, outlives) in [(QUERY, true), (PEEK, false)] {
    let mut harness = halfway(hasty(), query, |harness| idle(harness, 1));
    let finished = harness.call(|connection, now| {
      connection.handle_reset(now);
      connection.is_finished()
    });
    assert_eq!(finished, !outlives);
    harness.tick();
    assert_eq!(ends(&harness), [Err(UploadError::Truncated)]);
    assert_eq!(discards(&harness), 1);
    if outlives {
      harness.advance(29_999);
      assert!(reasons(&harness).is_empty());
      harness.advance(1);
    }
    assert_eq!(reasons(&harness), [EndReason::Reset], "{query}");
    assert!(harness.finished());
  }
}

/// A mutation whose two fields take a file each, one after the other.
const ONE_TWO: &str = "mutation ($f: Upload!, $g: Upload!) { one: upload(file: $f) \
                       two: upload(file: $g) }";

/// A form for [`ONE_TWO`] whose first file is whole, and whose second is cut in half.
fn one_and_a_half() -> String {
  let request = operations(ONE_TWO, r#"{"f":null,"g":null}"#);
  let map = r#"{"0":["variables.f"],"1":["variables.g"]}"#;
  let files = file("0", "a.txt", "hello") + &file("1", "b.txt", "bye");
  let whole = post(&body(&request, map, &files));
  whole[..whole.find("ye\r\n").unwrap()].to_owned()
}

/// The same, whose first file is spooled and not written yet, and whose client is gone.
fn reset_behind_a_whole_file(first: Reader) -> Harness {
  let mut harness = sent(Options::new(), &one_and_a_half(), |harness| {
    harness.spool(SpoolMode::Hold);
    harness.reader(0, first);
  });
  harness.advance(1_000);
  assert_eq!(starts(&harness).len(), 2);
  harness.reset();
  assert_eq!(ends(&harness), [Err(UploadError::Truncated)]);
  assert_eq!(discards(&harness), 0);
  assert!(replays(&harness).is_empty());
  harness
}

#[test]
fn a_whole_file_is_read_after_a_reset() {
  let mut harness = reset_behind_a_whole_file(Reader::After { ms: 20_000 });
  let first = starts(&harness)[0];
  harness.written(first.part(), 5);
  assert_eq!(replays(&harness), [(0, 5)]);
  assert_eq!(discards(&harness), 0);
  harness.advance(19_000);
  assert_eq!(harness.content(first), b"hello");
  assert_eq!(discards(&harness), 1);
  assert_eq!(reasons(&harness), [EndReason::Complete]);
  assert!(harness.finished());
}

#[test]
fn a_whole_file_nobody_reads_goes_with_its_mutation() {
  let mut harness = reset_behind_a_whole_file(Reader::Never);
  let first = starts(&harness)[0];
  harness.written(first.part(), 5);
  assert_eq!(replays(&harness), [(0, 5)]);
  harness.answer("one", text("no"));
  assert_eq!(reasons(&harness), [EndReason::Complete]);
  assert_eq!(ends(&harness), [Err(UploadError::Truncated)]);
  let seen = harness.actions();
  let discard = seen
    .iter()
    .position(|seen| matches!(seen, Seen::SpoolDiscard { .. }));
  let ended = seen
    .iter()
    .position(|seen| matches!(seen, Seen::OpEnded { .. }));
  assert!(discard.unwrap() < ended.unwrap());
  assert_eq!(discards(&harness), 1);
  assert!(harness.finished());
}

#[test]
fn a_late_report_of_an_earlier_form() {
  let input = post(&one(QUERY, "hello")) + &one_and_a_half();
  let mut harness = Harness::new(hasty());
  harness.spool(SpoolMode::Hold);
  harness.reader(0, Reader::Never);
  harness.feed(input.as_bytes());
  answer_all(&mut harness);
  let earlier = starts(&harness)[0].part();
  assert_eq!(harness.unreported(earlier), 5);
  harness.answer("upload", text("no"));
  assert_eq!(discards(&harness), 1);
  answer_all(&mut harness);
  let later = starts(&harness)[1].part();
  assert_eq!(later.file(), earlier.file());

  // It names the file of the later form that has the same place in its `map`.
  for (reset, stales) in [(false, 1), (true, 2)] {
    if reset {
      harness.reset();
    }
    harness.written(earlier, 5);
    assert_eq!(harness.raised(stale(StaleKind::Spool)), stales);
    assert!(replays(&harness).is_empty());
  }
  assert_eq!(harness.raised(stale(StaleKind::Contract)), 0);
  assert_eq!(harness.unreported(later), 5);
  harness.written(later, 5);
  assert_eq!(replays(&harness), [(0, 5)]);
}

/// A connection whose buffer is full behind the head of a file that nobody has asked for.
fn full(options: Options) -> (Harness, UploadId) {
  let input = post(&one(QUERY, &plain(1_000_000)));
  let mut harness = sent(options, &input, |harness| {
    harness.spool(SpoolMode::Hold);
    idle(harness, 1);
  });
  assert!(!harness.read_buffer_open());
  let upload = starts(&harness)[0];
  (harness, upload)
}

/// Options whose disk may hold half of a buffer.
fn half_a_buffer() -> Options {
  hasty().with_spool_inflight_max(NonZeroU32::new(32_768).unwrap())
}

#[test]
fn a_demand_resumes() {
  let (mut harness, upload) = full(Options::new());
  let credit = NonZeroU32::new(4_096).unwrap();
  for nth in 1..=8 {
    let (moves, opens) = harness.call(|connection, now| {
      connection.handle_upload_demand(now, upload, credit);
      let action = connection.poll_action();
      let moves = matches!(action, Some(Action::UploadData { .. }));
      (moves, connection.read_buffer().is_some())
    });
    assert!(moves, "the demand {nth}");
    assert_eq!(opens, nth == 8, "the demand {nth}");
  }
}

#[test]
fn a_report_resumes() {
  let (mut harness, upload) = full(half_a_buffer());
  let (moves, opens) = harness.call(|connection, now| {
    connection.handle_spool_written(now, upload.part(), 32_768);
    let action = connection.poll_action();
    let moves = matches!(action, Some(Action::SpoolWrite { .. }));
    (moves, connection.read_buffer().is_some())
  });
  assert!(moves && opens);
}

#[test]
fn the_end_of_the_wait_resumes() {
  let (mut harness, _) = full(Options::new());
  harness.sleep(1_000);
  let (moves, opens) = harness.call(|connection, now| {
    connection.handle_timeout(now);
    let action = connection.poll_action();
    let moves = matches!(action, Some(Action::SpoolOpen { .. }));
    (moves, connection.read_buffer().is_some())
  });
  assert!(moves && opens);
}

#[test]
fn a_release_resumes() {
  let (mut harness, upload) = full(Options::new());
  let opens = harness.call(|connection, now| {
    connection.handle_upload_released(now, upload);
    connection.read_buffer().is_some()
  });
  assert!(opens);
}

#[test]
fn a_failed_spool_resumes() {
  let (mut harness, upload) = full(half_a_buffer());
  let opens = harness.call(|connection, now| {
    connection.handle_spool_failed(now, upload.part(), SpoolError::Failed);
    connection.read_buffer().is_some()
  });
  assert!(opens);
}

/// A form made by chance.
struct Random {
  /// The content of each file.
  files: Vec<String>,
  /// The file of each upload.
  of: Vec<usize>,
  body: String,
}

impl Random {
  fn new(rng: &mut Rng) -> Self {
    let files: Vec<String> = (0..rng.up_to(6)).map(|_| content(rng)).collect();
    let mut of = Vec::new();
    let mut keys = Vec::new();
    for key in 0..files.len() {
      let mut paths = Vec::new();
      for _ in 0..rng.up_to(3) {
        paths.push(format!("\"variables.f.{}\"", of.len()));
        of.push(key);
      }
      keys.push(format!("\"{key}\":[{}]", paths.join(",")));
    }
    let query = "mutation ($f: [Upload!]!) { uploads(files: $f) }";
    let nulls = vec!["null"; of.len()].join(",");
    let request = operations(query, &format!(r#"{{"f":[{nulls}]}}"#));
    let map = format!("{{{}}}", keys.join(","));
    let parts: Vec<String> = files
      .iter()
      .enumerate()
      .map(|(key, content)| file(&key.to_string(), "f", content))
      .collect();
    let body = body(&request, &map, &parts.concat());
    Self { files, of, body }
  }

  /// How many octets of the body it takes to know that the file `key` has ended.
  fn end_of(&self, key: usize) -> usize {
    let behind: usize = (key + 1..self.files.len())
      .map(|key| file(&key.to_string(), "f", &self.files[key]).len())
      .sum();
    // The delimiter line that ends it is the next part's first, or the last of all.
    let next = if key + 1 < self.files.len() {
      "--b\r\n".len()
    } else {
      END.len()
    };
    self.body.len() - END.len() - behind + next
  }
}

/// At most 300,000 octets, many of which could begin a delimiter. None does: it has no `b`.
fn content(rng: &mut Rng) -> String {
  let octets = [
    "x",
    "\r",
    "\n",
    "-",
    "\r\n--",
    "yyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyy",
  ];
  let length = rng.up_to(300_000) - 1;
  let mut content = String::with_capacity(length + 40);
  while content.len() < length {
    content.push_str(octets[rng.up_to(octets.len()) - 1]);
  }
  content.truncate(length);
  content
}

/// Checks that each upload had one end, and each spool one discard.
fn assert_each_has_one_end(harness: &Harness, uploads: &[UploadId], released: &[UploadId]) {
  for upload in uploads {
    let ends = count(harness, |seen| match seen {
      Seen::UploadEnd { upload: other, .. } | Seen::UploadReplay { upload: other, .. } => {
        other == upload
      }
      _ => false,
    });
    let is_released = released.contains(upload);
    assert!(
      ends == 1 || (ends == 0 && is_released),
      "{upload:?}: {ends}"
    );
  }
  let parts = |wanted: fn(&Seen) -> Option<PartId>| {
    let mut parts: Vec<PartId> = harness.actions().iter().filter_map(wanted).collect();
    parts.sort_unstable();
    parts
  };
  let opened = parts(|seen| match seen {
    Seen::SpoolOpen { part } => Some(*part),
    _ => None,
  });
  let discarded = parts(|seen| match seen {
    Seen::SpoolDiscard { part } => Some(*part),
    _ => None,
  });
  assert_eq!(opened, discarded);
}

#[test]
fn random_forms_and_readers() {
  for seed in 1..=32 {
    let mut rng = Rng::new(seed);
    let form = Random::new(&mut rng);
    let mut harness = Harness::new(Options::new());
    harness.spool(SpoolMode::Random { seed });
    let mut readers = Vec::new();
    for (number, key) in form.of.iter().enumerate() {
      let length = u64::try_from(form.files[*key].len()).unwrap();
      let reader = match rng.up_to(5) {
        1 => Reader::All,
        2 => Reader::Each { octets: 1_000 },
        3 => Reader::After {
          ms: u64::try_from(rng.up_to(5_000)).unwrap(),
        },
        4 => Reader::StopsAt { octets: length / 2 },
        _ => Reader::Never,
      };
      harness.reader(u32::try_from(number).unwrap(), reader);
      readers.push(reader);
    }
    let input = post(&form.body);
    let mut rest = input.as_bytes();
    while !rest.is_empty() {
      let (piece, behind) = rest.split_at(rng.up_to(rest.len()).min(100_000));
      harness.feed(piece);
      answer_all(&mut harness);
      harness.advance(u64::try_from(rng.up_to(200)).unwrap());
      rest = behind;
    }
    let uploads = harness.attached();
    harness.advance(20_000);
    if readers.iter().any(|reader| matches!(reader, Reader::Never)) {
      harness.answer("uploads", TestValue::List(Vec::new()));
    }
    assert_eq!(statuses(&harness), [200], "seed {seed}");
    assert_eq!(reasons(&harness), [EndReason::Complete], "seed {seed}");
    let mut released = Vec::new();
    // There are none where every reader was done before the form had come.
    for (number, upload) in uploads.iter().enumerate() {
      let content = form.files[form.of[number]].as_bytes();
      match readers[number] {
        Reader::StopsAt { .. } => released.push(*upload),
        Reader::Never => {}
        _ => assert_eq!(harness.content(*upload), content, "seed {seed}, {number}"),
      }
    }
    if !uploads.is_empty() {
      assert_each_has_one_end(&harness, &uploads, &released);
    }
  }
}

#[test]
fn random_forms_that_are_cut() {
  for seed in 1..=32 {
    let mut rng = Rng::new(seed);
    let form = Random::new(&mut rng);
    let mut harness = Harness::new(Options::new());
    harness.spool(SpoolMode::Random { seed });
    let mut readers = Vec::new();
    for number in 0..form.of.len() {
      let reader = match rng.up_to(3) {
        1 => Reader::All,
        2 => Reader::Each { octets: 1_000 },
        _ => Reader::Never,
      };
      harness.reader(u32::try_from(number).unwrap(), reader);
      readers.push(reader);
    }
    // Behind the line that ends `map`, so the operation has begun.
    let begins = form
      .body
      .find("--b\r\nContent-Disposition: form-data; name=\"0\"");
    let begins = begins.unwrap() + "--b\r\n".len();
    let cut = begins + rng.up_to(form.body.len() - END.len() - begins);
    let sent = &form.body[..cut];
    let input = if seed % 3 == 0 {
      chunked(&[sent])
    } else {
      let whole = post(&form.body);
      whole[..whole.len() - form.body.len() + cut].to_owned()
    };
    harness.feed(input.as_bytes());
    answer_all(&mut harness);
    // Nobody waits for longer than a second for each file.
    harness.advance(10_000);
    match seed % 3 {
      0 => harness.feed(b"zz\r\n"),
      1 => harness.eof(),
      _ => harness.reset(),
    }
    harness.advance(45_000);
    assert!(harness.finished(), "seed {seed}");
    assert_eq!(reasons(&harness).len(), 1, "seed {seed}");
    let mut uploads: Vec<UploadId> = harness
      .actions()
      .iter()
      .filter_map(|seen| match seen {
        Seen::UploadEnd { upload, .. } | Seen::UploadReplay { upload, .. } => Some(*upload),
        _ => None,
      })
      .collect();
    uploads.sort_unstable();
    assert_eq!(uploads.len(), form.of.len(), "seed {seed}");
    for (number, upload) in uploads.iter().enumerate() {
      let key = form.of[number];
      let is_read = !matches!(readers[number], Reader::Never);
      if is_read && cut >= form.end_of(key) {
        let content = form.files[key].as_bytes();
        assert_eq!(harness.content(*upload), content, "seed {seed}, {number}");
      }
    }
    assert_each_has_one_end(&harness, &uploads, &[]);
  }
}
