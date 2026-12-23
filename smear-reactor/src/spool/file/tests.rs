use std::{
  fs,
  io::{self, ErrorKind},
  sync::Arc,
};

use bytes_1::Bytes;
use graphql_http_proto::SpoolError;

use super::{SpoolFile, why};
use crate::{
  spool::tests::{permit, spool},
  tests::forms::{Place, octets},
};

/// The file `named` in a spool of its own in `place`, whose first octet is the part's `first`.
fn file(place: &Place, first: u64) -> SpoolFile {
  let spool = spool(place, 1_000_000);
  let path = spool.directory().join("0-0-0");
  SpoolFile::new(spool, permit(), Box::from(&b"share"[..]), path, first)
}

fn read(file: &SpoolFile, at: u64, len: usize) -> io::Result<Vec<u8>> {
  let mut into = vec![0; len];
  file.read(at, &mut into).map(|()| into)
}

#[test]
fn place_is_the_same_for_both() {
  let place = Place::new();
  let file = file(&place, 4_096);
  let written = octets(1, 5_904);
  file.write(4_096, &[Bytes::from(written.clone())]).unwrap();
  assert_eq!(read(&file, 4_096, 5_904).unwrap(), written);
  assert_eq!(read(&file, 5_000, 100).unwrap(), written[904..1_004]);
  let length = fs::metadata(&place.files()[0]).unwrap().len();
  assert_eq!(length, 5_904);
  assert!(read(&file, 4_095, 1).is_err());
  let short = read(&file, 4_097, 5_904).unwrap_err();
  assert_eq!(short.kind(), ErrorKind::UnexpectedEof);
}

#[test]
fn writes_land_where_they_say() {
  let place = Place::new();
  let file = file(&place, 0);
  let all = octets(2, 20_000);
  let mut at = 0;
  for len in [1, 7_000, 12, 4_096, 8_891] {
    // Each write is of two pieces.
    let half = at + len / 2;
    let pieces = [&all[at..half], &all[half..at + len]].map(Bytes::copy_from_slice);
    file.write(u64::try_from(at).unwrap(), &pieces).unwrap();
    at += len;
  }
  assert_eq!(at, all.len());
  assert_eq!(read(&file, 0, all.len()).unwrap(), all);
}

#[test]
fn a_gap_is_refused() {
  let place = Place::new();
  let file = file(&place, 5);
  let piece = [Bytes::from_static(b"octets")];
  for at in [0, 4, 6] {
    assert!(file.write(at, &piece).is_err());
  }
  assert!(place.files().is_empty());
  file.write(5, &piece).unwrap();
  for at in [5, 10, 12] {
    assert!(file.write(at, &piece).is_err());
  }
  assert_eq!(fs::read(&place.files()[0]).unwrap(), b"octets");
}

#[test]
fn a_file_that_exists_is_not_ours() {
  let place = Place::new();
  let file = file(&place, 0);
  let directory = place.directories().remove(0);
  let planted = directory.join("0-0-0");
  fs::write(&planted, b"planted").unwrap();
  let refused = file.write(0, &[Bytes::from_static(b"octets")]);
  assert_eq!(why(&refused.unwrap_err()), SpoolError::Failed);
  drop(file);
  assert_eq!(fs::read(&planted).unwrap(), b"planted");
}

#[cfg(unix)]
#[test]
fn the_modes() {
  use std::os::unix::fs::PermissionsExt as _;

  let place = Place::new();
  let file = file(&place, 0);
  file.write(0, &[Bytes::from_static(b"octets")]).unwrap();
  let mode = |path| fs::metadata(path).unwrap().permissions().mode() & 0o777;
  let (directories, files) = (place.directories(), place.files());
  assert_eq!(mode(&directories[0]), 0o700);
  assert_eq!(mode(&files[0]), 0o600);
}

#[test]
fn the_drop_deletes_and_gives_back() {
  let place = Place::new();
  let spool = spool(&place, 10);
  let path = spool.directory().join("0-0-0");
  let file = SpoolFile::new(Arc::clone(&spool), permit(), Box::from(&b"a"[..]), path, 0);
  assert!(file.take(6));
  assert!(!file.take(5));
  file.write(0, &[Bytes::from_static(b"octets")]).unwrap();
  assert_eq!(spool.ledger().taken(), (6, 1));
  drop(file);
  assert_eq!(spool.ledger().taken(), (0, 0));
  assert!(place.files().is_empty());
}

#[test]
fn the_errors_have_their_names() {
  for kind in [
    ErrorKind::StorageFull,
    ErrorKind::QuotaExceeded,
    ErrorKind::FileTooLarge,
  ] {
    assert_eq!(why(&kind.into()), SpoolError::Full, "{kind:?}");
  }
  assert_eq!(why(&ErrorKind::NotFound.into()), SpoolError::Failed);
}
