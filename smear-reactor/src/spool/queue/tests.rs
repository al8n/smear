use std::{
  fs,
  sync::{Arc, Mutex},
};

use bytes_1::Bytes;
use graphql_http_proto::{PartId, SpoolError};

use super::{Queue, work};
use crate::{
  spool::{
    Spool, SpoolFile,
    tests::{parts, permit, spool},
  },
  tests::forms::Place,
};

/// The parts of a request, each with its file.
fn files(spool: &Arc<Spool>, count: usize) -> Vec<(PartId, Arc<SpoolFile>)> {
  let parts = parts(count).into_iter();
  let file = |part: PartId| {
    let path = spool.directory().join(part.file().to_string());
    let key = Box::from(&b"share"[..]);
    let file = SpoolFile::new(Arc::clone(spool), permit(), key, path, 0);
    (part, Arc::new(file))
  };
  parts.map(file).collect()
}

/// Queues `octets` at the front of `file`.
fn push(queue: &mut Queue, (part, file): &(PartId, Arc<SpoolFile>), octets: &'static [u8]) {
  let data = Bytes::from_static(octets);
  assert_eq!(queue.push(*part, file, 0, data), Ok(()));
}

#[test]
fn a_connection_spools_on_one_thread() {
  let place = Place::new();
  let spool = spool(&place, 1_000);
  let files = files(&spool, 6);
  let mut queue = Queue::default();
  assert!(!queue.wants_job());
  for file in &files[..3] {
    push(&mut queue, file, b"octets");
  }
  assert!(queue.wants_job());
  assert_eq!(queue.take().unwrap().writes.len(), 3);
  for file in &files[3..5] {
    push(&mut queue, file, b"octets");
    assert!(!queue.wants_job());
  }
  assert_eq!(queue.take().unwrap().writes.len(), 2);
  assert!(queue.take().is_none());
  push(&mut queue, &files[5], b"octets");
  assert!(queue.wants_job());
}

#[test]
fn what_follows_joins_its_row() {
  let place = Place::new();
  let spool = spool(&place, 1_000);
  let (part, file) = files(&spool, 1).remove(0);
  let mut queue = Queue::default();
  for at in 0..100 {
    let data = Bytes::from_static(b"x");
    assert_eq!(queue.push(part, &file, at, data), Ok(()));
  }
  let batch = queue.take().unwrap();
  assert_eq!(batch.writes.len(), 1);
  assert_eq!(batch.writes[0].pieces.len(), 100);
}

#[test]
fn a_discard_frees_what_waited() {
  let place = Place::new();
  let spool = spool(&place, 1_000);
  let files = files(&spool, 2);
  let mut queue = Queue::default();
  push(&mut queue, &files[0], b"one");
  assert!(queue.wants_job());
  let out = queue.take().unwrap();
  let (part, file) = &files[0];
  let more = queue.push(*part, file, 3, Bytes::from_static(b"more"));
  assert_eq!(more, Ok(()));
  push(&mut queue, &files[1], b"other");
  assert_eq!(queue.len(), 9);
  queue.discard(*part, Arc::clone(file));
  assert_eq!(queue.len(), 5);
  let next = queue.take().unwrap();
  assert_eq!(next.writes.len(), 1);
  assert_eq!(next.writes[0].part, files[1].0);
  assert_eq!(next.removed.len(), 1);
  // What a job has not begun to write of it is not written.
  let write = out.writes.into_iter().next().unwrap();
  assert_eq!(write.run(), None);
}

#[test]
fn a_part_that_fails_fails_alone() {
  let place = Place::new();
  let spool = spool(&place, 1_000);
  let files = files(&spool, 2);
  fs::write(spool.directory().join("0"), b"planted").unwrap();
  let queue = Mutex::<Queue>::default();
  let mut told = Vec::new();
  for round in 0..2 {
    let mut queued = queue.lock().unwrap();
    for (part, file) in &files {
      let data = Bytes::from_static(b"octets");
      assert_eq!(queued.push(*part, file, round * 6, data), Ok(()));
    }
    assert!(queued.wants_job());
    drop(queued);
    work(&queue, |part, outcome| told.push((part.file(), outcome)));
  }
  let expected = [(0, Err(SpoolError::Failed)), (1, Ok(6)), (1, Ok(6))];
  assert_eq!(told, expected);
  let written = fs::read(spool.directory().join("1")).unwrap();
  assert_eq!(written, b"octetsoctets");
  assert_eq!(fs::read(spool.directory().join("0")).unwrap(), b"planted");
  fs::remove_file(spool.directory().join("0")).unwrap();
}
