use core::{fmt::Write as _, num::NonZeroU32};

use graphql_proto::json::Error;

use super::{KEPT, Scratch, Written, message};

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
