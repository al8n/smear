use super::{Fault, Of, RESERVED, check};

const BOTH: [Of; 2] = [Of::Operation, Of::File];

/// `name` as it is spelled, in upper case and in lower case.
fn spellings(name: &str) -> [String; 3] {
  [
    name.to_owned(),
    name.to_ascii_uppercase(),
    name.to_ascii_lowercase(),
  ]
}

#[test]
fn what_the_server_states_is_reserved() {
  let cors = [
    "Access-Control-Allow-Origin",
    "Access-Control-Allow-Credentials",
    "Access-Control-Expose-Headers",
    "Access-Control-Of-Tomorrow",
    "Access-Control-",
  ];
  for name in RESERVED.iter().chain(&cors) {
    for name in spellings(name) {
      for of in BOTH {
        assert_eq!(check(&name, b"1", of), Err(Fault::Reserved), "{name}");
      }
    }
  }
  for name in spellings("Content-Encoding") {
    let refused = check(&name, b"gzip", Of::Operation);
    assert_eq!(refused, Err(Fault::Reserved), "{name}");
    assert_eq!(check(&name, b"gzip", Of::File), Ok(()), "{name}");
  }
}

#[test]
fn everything_else_is_the_applications() {
  for name in [
    "Set-Cookie",
    "Cache-Control",
    "Vary",
    "X-Trace-Id",
    "Retry-After",
    "Content-Disposition",
    "Clear-Site-Data",
    // These only look like names that are reserved.
    "Content",
    "Access-Control",
    "X-Content-Length",
    "Dates",
    "T",
    "!#$%&'*+-.^_`|~0a",
  ] {
    for of in BOTH {
      for value in [&b"1"[..], b"", b" a\tb ", b"\x21\x7e\x80\xff"] {
        assert_eq!(check(name, value, of), Ok(()), "{name}: {value:?}");
      }
    }
  }
}

#[test]
fn what_would_split_a_response_is_refused() {
  for name in [
    "", " ", "X A", "X:", "X\r\nY", "X\n", "\0", "X\u{7f}", "É", "X,Y", "\"X\"",
  ] {
    for of in BOTH {
      assert_eq!(check(name, b"1", of), Err(Fault::Name), "{name:?}");
    }
  }
  for octet in (0..=0x1f).chain([0x7f]).filter(|octet| *octet != b'\t') {
    for value in [vec![octet], vec![b'a', octet, b'b']] {
      for of in BOTH {
        assert_eq!(check("X", &value, of), Err(Fault::Value), "{value:?}");
      }
    }
  }
  let second = check("X", b"a\r\nSet-Cookie: b=c", Of::Operation);
  assert_eq!(second, Err(Fault::Value));
}
