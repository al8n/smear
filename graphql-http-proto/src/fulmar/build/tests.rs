use core::{num::NonZeroU32, time::Duration};

use ::fulmar::proto::{
  formdata::{Event as FormEvent, FormDataError},
  h1::{Error, Refusal},
  websocket::{connection::Event, frame::CloseCode, negotiation::Negotiated},
};

use super::Protos;
use crate::{Instant, options::Options};

const START: Instant = Instant::from_duration(Duration::ZERO);

#[test]
fn protos_h1_applies_body_and_chunk_framing_limits() {
  let opts = Options::new()
    .with_max_body_bytes(10)
    .with_max_chunk_framing_bytes(8);
  let protos = Protos::new(&opts);

  // Body exceeding `max_body_bytes` (10) is refused with `Refusal::BodyTooLarge { limit: 10 }`.
  let mut conn = protos.h1();
  let mut items =
    conn.handle(b"POST /graphql HTTP/1.1\r\nHost: h\r\nContent-Length: 11\r\n\r\n0123456789a");
  let mut saw_body_refusal = false;
  while let Some(item) = items.next().transpose() {
    if let Err(Error::Refused(Refusal::BodyTooLarge { limit, .. })) = item {
      assert_eq!(limit, 10);
      saw_body_refusal = true;
      break;
    }
  }
  assert!(
    saw_body_refusal,
    "expected h1-proto to refuse body > 10 bytes"
  );

  // Chunk framing exceeding `max_chunk_framing_bytes` (8) is refused with `ChunkFramingTooLarge`.
  let mut conn = protos.h1();
  let mut items = conn.handle(
    b"POST /graphql HTTP/1.1\r\nHost: h\r\nTransfer-Encoding: chunked\r\n\r\n\
      1\r\na\r\n1\r\nb\r\n1\r\nc\r\n0\r\n\r\n",
  );
  let mut saw_framing_refusal = false;
  while let Some(item) = items.next().transpose() {
    if let Err(Error::Refused(Refusal::ChunkFramingTooLarge { limit, .. })) = item {
      assert_eq!(limit, 8);
      saw_framing_refusal = true;
      break;
    }
  }
  assert!(
    saw_framing_refusal,
    "expected h1-proto to refuse chunk framing > 8 bytes"
  );
}

#[test]
fn a_keepalive_of_zero_is_none() {
  let deadline = |interval| {
    let protos = Protos::new(&Options::new().with_ws_keepalive(interval));
    protos.ws(&Negotiated::none(), START).poll_timeout()
  };
  let minute = Duration::from_secs(60);
  assert_eq!(deadline(Some(minute)), Some(Instant::from_duration(minute)));
  assert_eq!(deadline(Some(Duration::ZERO)), None);
  assert_eq!(deadline(None), None);
}

#[test]
fn a_websocket_has_the_limits_of_the_options() {
  let two = NonZeroU32::new(2).unwrap();
  let three = NonZeroU32::new(3).unwrap();
  // Two frames of one message, of two octets each and with a mask of zeros.
  let frames = [
    0x01, 0x82, 0, 0, 0, 0, b'a', b'b', 0x80, 0x82, 0, 0, 0, 0, b'c', b'd',
  ];
  for (options, admitted) in [
    (Options::new(), true),
    (Options::new().with_ws_max_frame(NonZeroU32::MIN), false),
    (Options::new().with_ws_max_frame(two), true),
    (Options::new().with_ws_max_message(three), false),
  ] {
    let mut proto = Protos::new(&options).ws(&Negotiated::none(), START);
    let mut octets = frames;
    let mut events = proto.handle(START, &mut octets).unwrap();
    let mut code = None;
    while let Some(event) = events.next() {
      if let Event::Closed(closed) = event {
        code = Some(closed.code());
      }
    }
    let expected = (!admitted).then_some(CloseCode::MessageTooBig);
    assert_eq!(code, expected, "{options:?}");
  }
}

const FORM: &[u8] = b"multipart/form-data; boundary=b";

/// A part named `name` with the content `content`, behind the delimiter that begins it.
fn part(name: &str, content: &str) -> String {
  format!("--b\r\nContent-Disposition: form-data; name={name}\r\n\r\n{content}\r\n")
}

/// How many parts of `body` a parser with the limits of `options` reads, and why it stops.
fn parts(options: &Options, body: &str) -> (usize, Option<FormDataError>) {
  let protos = Protos::new(options);
  let mut parser = protos.form(FORM, protos.form_scratch()).unwrap();
  let mut parts = 0;
  let mut events = parser.feed(body.as_bytes());
  while let Some(event) = events.next() {
    match event {
      Ok(FormEvent::Part(_)) => parts += 1,
      Ok(_) => {}
      Err(error) => return (parts, Some(error)),
    }
  }
  (parts, None)
}

#[test]
fn a_form_takes_its_limits_from_the_options() {
  let options = || Options::new().with_max_uploads(1);
  let three = part("a", "x").repeat(3) + "--b--\r\n";
  assert_eq!(parts(&options(), &three), (3, None));
  let four = part("a", "x").repeat(4) + "--b--\r\n";
  assert_eq!(
    parts(&options(), &four),
    (3, Some(FormDataError::TooManyParts))
  );

  let limit = u64::try_from(three.len()).unwrap();
  let exact = options().with_upload_total_max(limit);
  assert_eq!(parts(&exact, &three), (3, None));
  let short = options().with_upload_total_max(limit - 1);
  assert_eq!(parts(&short, &three).1, Some(FormDataError::TotalTooLarge));

  // The line's own end is a part of the head.
  let head = "Content-Disposition: form-data; name=a\r\n";
  let head = u32::try_from(head.len()).unwrap();
  let exact = options().with_part_head_max(NonZeroU32::new(head).unwrap());
  assert_eq!(parts(&exact, &three), (3, None));
  let short = options().with_part_head_max(NonZeroU32::new(head - 1).unwrap());
  assert!(matches!(
    parts(&short, &three),
    (0, Some(FormDataError::Framing(_)))
  ));
}

#[test]
fn the_scratch_comes_back() {
  let protos = Protos::new(&Options::new());
  let scratch = protos.form_scratch();
  assert_eq!(scratch.len(), 8_192);
  let place = scratch.as_ptr();
  let parser = protos.form(FORM, scratch).unwrap();
  let scratch = parser.into_scratch();
  assert_eq!(scratch.as_ptr(), place);
}
