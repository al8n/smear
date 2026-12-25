use core::{fmt::Write as _, num::NonZeroU32};

use graphql_proto::json::{DEFAULT_MAX_DEPTH, Error, read};

use super::{KEPT, Message, Scratch, Written, complete, error, message, pong};

fn scratch(most: u32) -> Scratch {
  Scratch::new(NonZeroU32::new(most).unwrap())
}

/// Writes `octets` of them into `scratch`, two at a time.
fn fill(scratch: &mut Scratch, octets: usize) -> Written {
  scratch.fill(|out| {
    for _ in 0..octets / 2 {
      out.write_str("ab")?;
    }
    if octets % 2 == 1 {
      out.write_char('c')?;
    }
    Ok(())
  })
}

#[test]
fn a_result_may_be_as_long_as_the_limit() {
  let mut scratch = scratch(5);
  assert_eq!(fill(&mut scratch, 5), Written::Whole);
  assert_eq!(scratch.take(), b"ababc");
  assert_eq!(fill(&mut scratch, 6), Written::TooLarge);
  // The next result starts over.
  assert_eq!(fill(&mut scratch, 1), Written::Whole);
  assert_eq!(scratch.take(), b"c");
}

#[test]
fn a_result_without_a_json_form_is_not_too_large() {
  let mut scratch = scratch(5);
  let written = scratch.fill(|_| Err(Error::NonFiniteFloat));
  assert_eq!(written, Written::Unwritable);
}

#[test]
fn a_large_result_gives_its_memory_back() {
  let mut scratch = scratch(1_048_576);
  assert_eq!(fill(&mut scratch, 1_048_576), Written::Whole);
  let octets = scratch.take();
  assert!(octets.capacity() >= 1_048_576);
  scratch.put_back(octets);
  assert!(scratch.octets.capacity() < KEPT * 2);

  assert_eq!(fill(&mut scratch, 1_000), Written::Whole);
  let octets = scratch.take();
  let small = octets.capacity();
  scratch.put_back(octets);
  assert_eq!(scratch.octets.capacity(), small);
}

#[test]
fn a_message_is_one_error() {
  assert_eq!(
    message("no \"query\"\n"),
    br#"{"errors":[{"message":"no \"query\"\n"}]}"#
  );
}

#[test]
fn a_message_counts_its_result_alone() {
  let result = r#"{"data":null}"#;
  let mut scratch = scratch(13);
  let next = Some(Message::Next("a\"b"));
  let written = scratch.fill_in(next, |out| Ok(out.write_str(result)?));
  assert_eq!(written, Written::Whole);
  assert_eq!(
    scratch.take(),
    br#"{"id":"a\"b","type":"next","payload":{"data":null}}"#
  );
  let written = scratch.fill_in(next, |out| Ok(write!(out, "{result} ")?));
  assert_eq!(written, Written::TooLarge);
}

#[test]
fn an_error_message_has_the_list_alone() {
  let mut scratch = scratch(64);
  let written = scratch.fill_in(Some(Message::Error("1")), |out| {
    Ok(out.write_str(r#"{"errors":[{"message":"a"},{"message":"b"}]}"#)?)
  });
  assert_eq!(written, Written::Whole);
  assert_eq!(
    scratch.take(),
    br#"{"id":"1","type":"error","payload":[{"message":"a"},{"message":"b"}]}"#
  );
  assert_eq!(
    error("1", "no"),
    br#"{"id":"1","type":"error","payload":[{"message":"no"}]}"#
  );
  assert_eq!(complete("1"), br#"{"id":"1","type":"complete"}"#);
}

#[test]
fn a_pong_gives_the_payload_back() {
  let deep = "[".repeat(63) + "{\"a\":[]}" + &"]".repeat(63);
  for payload in [
    "null",
    "true",
    "false",
    "1.50",
    "-0e+2",
    r#""a\"\\b""#,
    "\"\u{e9}\"",
    "[]",
    "{}",
    r#"[1,[2,{}],"3",null]"#,
    r#"{"a":[1.50,{"b":{}}],"c\n":false}"#,
    &deep,
  ] {
    let tape = read(payload, DEFAULT_MAX_DEPTH.max(65)).unwrap();
    assert_eq!(
      String::from_utf8(pong(Some(tape.root()))).unwrap(),
      format!(r#"{{"type":"pong","payload":{payload}}}"#)
    );
  }
  assert_eq!(pong(None), br#"{"type":"pong"}"#);
}
