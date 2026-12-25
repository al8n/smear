use super::{Modified, check};
use crate::{Body, Representation};

const NOW: i64 = 1_700_000_000;

fn plain() -> Representation {
  Representation {
    content_type: Box::from(&b"text/plain"[..]),
    etag: Some(Box::from(&b"\"x\""[..])),
    last_modified_unix: Some(NOW),
    extra_headers: Vec::new(),
    body: Body::Pull { length: Some(1) },
    seekable: true,
  }
}

fn with(name: &str, value: &[u8]) -> Representation {
  Representation {
    extra_headers: vec![(name.into(), value.into())],
    ..plain()
  }
}

#[test]
fn what_can_be_stated_is_taken() {
  assert!(check(&plain(), NOW).is_ok());
  for (name, value) in [
    ("Content-Disposition", &b"attachment; filename=\"a\""[..]),
    ("Vary", b"Accept"),
    ("Content-Encoding", b"gzip"),
    ("X-Empty", b""),
  ] {
    assert!(check(&with(name, value), NOW).is_ok(), "{name}");
  }
}

#[test]
fn what_cannot_is_refused() {
  let refused = [
    with("X-A", b"a\r\nX-B: b"),
    with("X A", b"a"),
    with("content-length", b"1"),
    with("Allow", b"GET"),
    with("access-control-allow-origin", b"*"),
    Representation {
      etag: Some(Box::from(&b"x"[..])),
      ..plain()
    },
    Representation {
      content_type: Box::default(),
      ..plain()
    },
    Representation {
      content_type: Box::from(&b"a\n"[..]),
      ..plain()
    },
  ];
  for representation in refused {
    assert!(check(&representation, NOW).is_err(), "{representation:?}");
  }
}

#[test]
fn a_time_that_has_not_come_is_now() {
  let now = Modified::of(NOW, NOW).unwrap();
  for ahead in [NOW + 3_600, i64::MAX] {
    let modified = Modified::of(ahead, NOW).unwrap();
    assert_eq!(modified.text, now.text);
    assert_eq!(modified.at.unix_seconds(), NOW);
  }
  assert_eq!(&now.text, b"Tue, 14 Nov 2023 22:13:20 GMT");
  assert!(Modified::of(i64::MIN, NOW).is_none());
}
