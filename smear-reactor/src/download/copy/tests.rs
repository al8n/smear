use core::{
  num::NonZeroU32,
  sync::atomic::{AtomicUsize, Ordering},
  task::{Context, Poll},
};
use std::{fs, fs::File};

use futures_util::task::noop_waker_ref;

use super::SpliceCopy;
use crate::{
  conn::host::SpliceError,
  spool::tests::permit,
  tests::forms::{Place, octets},
};

const SIZE: NonZeroU32 = NonZeroU32::new(65_536).unwrap();

fn at_once(work: Box<dyn FnOnce() + Send>) {
  work();
}

/// A file in `place` that has `octets`.
fn file(place: &Place, octets: &[u8]) -> File {
  let path = place.path().join("file");
  fs::write(&path, octets).unwrap();
  File::open(path).unwrap()
}

/// What the copy has for `offset` and `n`, at once.
fn get(copy: &mut SpliceCopy, offset: usize, n: usize) -> Result<Vec<u8>, SpliceError> {
  let mut cx = Context::from_waker(noop_waker_ref());
  let [offset, n] = [offset, n].map(|count| u64::try_from(count).unwrap());
  match copy.poll(&mut cx, offset, n) {
    Poll::Ready(octets) => octets.map(<[u8]>::to_vec),
    Poll::Pending => panic!("it was read at once"),
  }
}

#[test]
fn one_read_for_many_writes() {
  static READS: AtomicUsize = AtomicUsize::new(0);
  fn counts(work: Box<dyn FnOnce() + Send>) {
    READS.fetch_add(1, Ordering::Relaxed);
    work();
  }
  let place = Place::new();
  let all = octets(1, 65_536);
  let mut copy = SpliceCopy::new(file(&place, &all), SIZE, permit(), counts);
  for offset in (0..all.len()).step_by(16_384) {
    let some = get(&mut copy, offset, all.len() - offset).unwrap();
    assert_eq!(some, all[offset..]);
  }
  assert_eq!(READS.load(Ordering::Relaxed), 1);
}

#[test]
fn each_question_names_its_octet() {
  let place = Place::new();
  let all = octets(2, 10_000);
  let small = NonZeroU32::new(1_000).unwrap();
  let mut copy = SpliceCopy::new(file(&place, &all), small, permit(), at_once);
  let mut offset = 0;
  for taken in [1, 998, 1, 700, 1_000, 3].iter().cycle() {
    // The splice point is a part of the file, and may end before that does.
    let n = 9_000 - offset;
    let some = get(&mut copy, offset, n).unwrap();
    assert!(!some.is_empty() && some.len() <= n);
    let taken = some.len().min(*taken);
    assert_eq!(some[..taken], all[offset..offset + taken]);
    offset += taken;
    if offset == 9_000 {
      break;
    }
  }
}

#[test]
fn a_file_that_got_shorter() {
  let place = Place::new();
  let all = octets(3, 4_000);
  let mut copy = SpliceCopy::new(file(&place, &all), SIZE, permit(), at_once);
  assert_eq!(get(&mut copy, 0, 10_000).unwrap(), all);
  assert_eq!(get(&mut copy, 4_000, 6_000), Err(SpliceError::Source));
}

/// Clones of a file have one position.
#[test]
fn clones_do_not_disturb_each_other() {
  let place = Place::new();
  let all = octets(4, 6_000);
  let file = file(&place, &all);
  let small = NonZeroU32::new(1_000).unwrap();
  let mut copies = [0, 1].map(|_| {
    let clone = file.try_clone().unwrap();
    SpliceCopy::new(clone, small, permit(), at_once)
  });
  let [first, second] = &mut copies;
  for step in 0..5 {
    let ahead = step * 1_000 + 1_000;
    assert_eq!(get(first, ahead, 500).unwrap(), all[ahead..ahead + 500]);
    let behind = step * 1_000;
    assert_eq!(get(second, behind, 1_000).unwrap(), all[behind..ahead]);
  }
}
