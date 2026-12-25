use super::{ResponseHeaderError, ResponseHeaders, Slot};
use crate::response_headers::{Limits, Line};

const FULL: Result<(), ResponseHeaderError> = Err(ResponseHeaderError::Full);
const TAKEN: Result<(), ResponseHeaderError> = Ok(());

fn slot(count: usize, octets: usize) -> Slot {
  Slot::new(Some(Limits { count, octets }))
}

/// The headers in `slot`, which takes no more, as they are written.
fn closed(slot: &Slot) -> Vec<String> {
  let line = |(name, value): Line| format!("{name}: {}", core::str::from_utf8(&value).unwrap());
  slot.close().into_iter().map(line).collect()
}

#[test]
fn a_handle_can_be_sent() {
  fn is<T: Clone + Send + Sync + 'static>() {}
  is::<ResponseHeaders>();
}

#[test]
fn who_adds_none_makes_no_list() {
  let slot = slot(9, 1_000);
  assert!(slot.close().is_empty());
  assert!(matches!(slot.list.get(), Some(None)));
  // Whoever asks behind that is told so, and makes none either.
  let late = slot.handle().map(|_| ());
  assert_eq!(late, Err(ResponseHeaderError::TooLate));
  assert!(matches!(slot.list.get(), Some(None)));
}

#[test]
fn a_slot_hands_out_its_headers_once() {
  let slot = slot(9, 1_000);
  let headers = slot.handle().unwrap();
  headers.append("A", "1").unwrap();
  slot.handle().unwrap().append("A", "2").unwrap();
  assert_eq!(closed(&slot), ["A: 1", "A: 2"]);
  assert_eq!(headers.append("A", "3"), Err(ResponseHeaderError::TooLate));
  assert!(slot.handle().is_err());
  assert!(slot.close().is_empty());
}

#[test]
fn a_slot_without_limits_is_a_streams() {
  let slot = Slot::new(None);
  for _ in 0..2 {
    let told = slot.handle().map(|_| ());
    assert_eq!(told, Err(ResponseHeaderError::Streamed));
    assert!(slot.close().is_empty());
  }
}

#[test]
fn there_is_room_for_so_many_headers() {
  let slot = slot(2, 1_000);
  let headers = slot.handle().unwrap();
  assert_eq!(headers.append("A", "1"), TAKEN);
  assert_eq!(headers.append("B", "1"), TAKEN);
  assert_eq!(headers.append("C", "1"), FULL);
  assert_eq!(headers.insert("C", "1"), FULL);
  // There is in the place of another.
  assert_eq!(headers.insert("a", "2"), TAKEN);
  assert_eq!(headers.append("a", "3"), FULL);
  assert_eq!(closed(&slot), ["B: 1", "a: 2"]);
}

#[test]
fn there_is_room_for_so_many_octets() {
  // `A: 1` takes 6 octets with the end of its line.
  for (octets, told) in [(11, FULL), (12, TAKEN)] {
    let slot = slot(9, octets);
    let headers = slot.handle().unwrap();
    assert_eq!(headers.append("A", "1"), TAKEN);
    assert_eq!(headers.append("B", "1"), told, "{octets}");
  }

  let slot = slot(9, 12);
  let headers = slot.handle().unwrap();
  headers.append("A", "1").unwrap();
  headers.append("B", "1").unwrap();
  // One that finds no room takes nothing away.
  assert_eq!(headers.insert("A", "22"), FULL);
  assert_eq!(headers.insert("A", "2"), TAKEN);
  assert_eq!(headers.append("A", ""), FULL);
  assert_eq!(headers.insert("A", ""), TAKEN);
  assert_eq!(closed(&slot), ["B: 1", "A: "]);
}

#[test]
fn an_insert_takes_the_place_of_each_of_its_name() {
  let slot = slot(9, 1_000);
  let headers = slot.handle().unwrap();
  for (name, value) in [("A", "1"), ("B", "1"), ("a", "2")] {
    headers.append(name, value).unwrap();
  }
  headers.insert("A", "3").unwrap();
  assert_eq!(closed(&slot), ["B: 1", "A: 3"]);
}

#[test]
fn a_secret_is_not_printed() {
  let slot = slot(9, 1_000);
  let headers = slot.handle().unwrap();
  headers.append("Set-Cookie", "session=secret").unwrap();
  assert_eq!(format!("{headers:?}"), "ResponseHeaders { .. }");
}
