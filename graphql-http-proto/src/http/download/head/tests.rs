use super::{Modified, OWNED_NAMES, check, is_owned};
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
    ("Access-Control", b"1"),
    ("X-Empty", b""),
  ] {
    assert!(check(&with(name, value), NOW).is_ok(), "{name}");
  }
}

#[test]
fn what_cannot_is_refused() {
  let mut refused = vec![
    with("X-A", b"a\r\nX-B: b"),
    with("", b"a"),
    with("X A", b"a"),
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
  for name in OWNED_NAMES {
    refused.push(with(name, b"a"));
    refused.push(with(&name.to_ascii_lowercase(), b"a"));
  }
  refused.push(with("access-control-allow-origin", b"*"));
  for representation in refused {
    assert!(check(&representation, NOW).is_err(), "{representation:?}");
  }
  assert!(!is_owned("Content"));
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
