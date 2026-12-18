use ::fulmar::proto::h1::{Connection, General, Item, Server};

use super::RequestHead;

/// The head a server connection reads out of `input`, kept.
fn kept(input: &[u8]) -> RequestHead {
  let mut connection = Connection::<Server, General>::new();
  let mut items = connection.handle(input);
  let Some(Item::Head { view, .. }) = items.next().unwrap() else {
    panic!("the request head comes first");
  };
  RequestHead::keep(&view)
}

#[test]
fn a_kept_head_outlives_its_input() {
  let input = b"POST /graphql?x=1 HTTP/1.1\r\nHost: h\r\nContent-Type: application/json\r\n\
                Content-Length: 0\r\nX-Twice: a\r\nx-twice: b\r\n\r\n"
    .to_vec();
  let head = kept(&input);
  drop(input);

  assert_eq!(head.header("content-type"), Some(&b"application/json"[..]));
  assert_eq!(head.header("CONTENT-TYPE"), Some(&b"application/json"[..]));
  assert_eq!(head.header("absent"), None);
  let twice: Vec<&[u8]> = head.headers("X-TWICE").collect();
  assert_eq!(twice, [&b"a"[..], &b"b"[..]]);
  assert_eq!(head.method(), "POST");
  assert_eq!(head.path_and_query(), Some("/graphql?x=1"));
}

#[test]
fn a_kept_heads_view_answers_what_the_head_does() {
  let head = kept(b"GET / HTTP/1.1\r\nHost: h\r\nAccept: */*\r\n\r\n");
  assert_eq!(head.view().header("accept"), head.header("accept"));
  assert_eq!(head.view().field_count(), 2);
}

#[test]
fn a_kept_heads_debug_prints_no_value() {
  let head = kept(
    b"GET /graphql?token=hunter2 HTTP/1.1\r\nHost: secret-host\r\n\
      Authorization: Bearer s3cret\r\nCookie: session=abc\r\n\r\n",
  );
  let printed = format!("{head:?}");
  for value in [
    "s3cret",
    "Bearer",
    "session=abc",
    "secret-host",
    "hunter2",
    "token",
  ] {
    assert!(!printed.contains(value), "`{value}` appears in {printed}");
  }
  assert!(printed.contains("GET"), "{printed}");
  assert!(printed.contains("/graphql"), "{printed}");
}

#[test]
fn path_and_query_is_none_for_asterisk_form() {
  let asterisk = kept(b"OPTIONS * HTTP/1.1\r\nHost: h\r\n\r\n");
  assert_eq!(asterisk.method(), "OPTIONS");
  assert_eq!(asterisk.path_and_query(), None);

  let absolute = kept(b"GET http://x HTTP/1.1\r\nHost: x\r\n\r\n");
  assert_eq!(absolute.path_and_query(), Some(""));

  let origin = kept(b"GET /a?b HTTP/1.1\r\nHost: x\r\n\r\n");
  assert_eq!(origin.path_and_query(), Some("/a?b"));
}
