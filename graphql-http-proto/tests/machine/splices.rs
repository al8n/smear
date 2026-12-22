//! Files whose octets never enter the machine.

use core::num::NonZeroU32;

use graphql_http_proto::{Action, Body, DownloadMethod, Event, Options, TransportState};

use crate::{
  app::Class,
  downloads::{
    ETAG, GET, MODIFIED, TYPE, closes, file, file_of, octets, old, options, reads, response, serve,
    spliced, whole,
  },
  harness::{Ack, DownloadScript, Harness, who},
  reply::{CLOSE, VARY_DOWNLOAD, request, statuses},
};

/// A spliced file with this length.
fn long(length: usize) -> DownloadScript {
  spliced(&file_of(length)).unwrap()
}

/// A GET with `fields` of `script`, whose head was written. Nothing of the file was.
fn begun(fields: &[&str], script: DownloadScript) -> Harness {
  begun_with(options(), fields, script)
}

fn begun_with(options: Options, fields: &[&str], script: DownloadScript) -> Harness {
  let input = request(GET, fields);
  let mut harness = serve(options, Ack::Hold, input.as_bytes(), &[], &[Ok(script)]);
  assert_eq!(harness.splice(), None);
  harness.ack(harness.queued());
  assert!(harness.splice().is_some());
  harness
}

#[test]
fn the_pieces() {
  let mut harness = begun(&["Range: bytes=1000-"], long(10_486_760));
  harness.take_output_octets();
  for piece in [
    (1_000, 4_194_304),
    (4_195_304, 4_194_304),
    (8_389_608, 2_097_152),
  ] {
    assert_eq!(harness.splice(), Some(piece));
    harness.ack(usize::try_from(piece.1).unwrap() - 1);
    assert_eq!(harness.splice(), Some((piece.0 + piece.1 - 1, 1)));
    harness.ack(1);
  }
  assert_eq!(harness.splice(), None);
  assert!(harness.output() == &octets(10_486_760)[1_000..]);
  assert!(reads(&harness).is_empty());
  assert_eq!(statuses(&harness), [206]);
}

#[test]
fn a_short_send() {
  let mut harness = begun(&["Range: bytes=1000-"], long(10_486_760));
  harness.report_spliced(1_000);
  assert_eq!(harness.splice(), Some((2_000, 4_193_304)));
}

#[test]
fn spliced_and_pulled_are_one() {
  let small = NonZeroU32::new(300).unwrap();
  let input = [
    request(GET, &[]),
    request(GET, &["Range: bytes=100-899"]),
    request(GET, &["If-None-Match: \"x\""]),
    request(GET, &["Range: bytes=1000-"]),
    request(GET, &[]),
  ]
  .concat();
  let served = |ack: Ack, script: &DownloadScript| {
    let scripts = vec![Ok(script.clone()); 5];
    let options = options().with_splice_chunk_max(small);
    let harness = serve(options, ack, input.as_bytes(), &[], &scripts);
    assert_eq!(closes(&harness), 5);
    harness.output().to_vec()
  };
  let pulled = served(Ack::Whole, &file());
  let script = spliced(&file()).unwrap();
  assert!(served(Ack::Whole, &script) == pulled);
  for seed in 0..8 {
    assert!(served(Ack::Pieces { seed }, &script) == pulled, "{seed}");
  }
}

#[test]
fn nothing_to_splice() {
  for (line, length, method) in [
    (GET, 0, DownloadMethod::Get),
    ("HEAD /files/a", 1_000, DownloadMethod::Head),
  ] {
    let input = request(line, &[]);
    let scripts = [Ok(long(length))];
    let harness = serve(options(), Ack::Hold, input.as_bytes(), &[], &scripts);
    // It is over with its head, which is still to be written.
    assert_eq!(closes(&harness), 1, "{line}");
    assert_eq!(harness.opened()[0].1, method);
    let mut harness = serve(options(), Ack::Whole, input.as_bytes(), &[], &scripts);
    let stated = format!("Content-Length: {length}");
    let fields = [
      ETAG,
      MODIFIED,
      "Accept-Ranges: bytes",
      TYPE,
      &stated,
      VARY_DOWNLOAD,
    ];
    assert_eq!(
      harness.take_output_octets(),
      response("200 OK", &fields, b"")
    );
  }
}

#[test]
fn the_release_waits() {
  let options = options().with_splice_chunk_max(NonZeroU32::new(600).unwrap());
  let mut harness = begun_with(options, &[], long(1_000));
  for written in [599, 1, 399] {
    harness.ack(written);
    assert_eq!(closes(&harness), 0);
    assert_eq!(harness.open_files(), 1);
  }
  assert_eq!(harness.splice(), Some((999, 1)));
  let mut released = 0;
  harness.call(|connection, now| {
    connection.handle_spliced(now, 1);
    while let Some(action) = connection.poll_action() {
      released += usize::from(matches!(action, Action::CloseDownload { .. }));
    }
  });
  assert_eq!(released, 1);
}

#[test]
fn one_file_at_a_time() {
  let input = request(GET, &[]).repeat(3);
  let scripts = [Ok(long(1_000)), Ok(long(1_000)), Ok(long(1_000))];
  let mut harness = serve(options(), Ack::Hold, input.as_bytes(), &[], &scripts);
  harness.ack(harness.queued());
  assert_eq!(harness.opened().len(), 1);
  harness.ack(999);
  assert_eq!(harness.questions(), 0);
  harness.ack(1);
  harness.authenticate(who(Class::Operator));
  assert_eq!(harness.opened().len(), 2);
  assert_eq!(harness.open_files(), 1);
  assert!(harness.output() == whole());
}

/// Checks that the connection was cut in the middle of its one file.
fn is_cut(harness: &Harness) {
  assert_eq!(harness.transport(), TransportState::Closed);
  assert_eq!(harness.queued(), 0);
  assert_eq!(closes(harness), 1);
  assert_eq!(statuses(harness), [200]);
}

#[test]
fn a_file_that_got_shorter() {
  let mut harness = begun(&[], long(1_000));
  harness.ack(500);
  harness.fail_download();
  is_cut(&harness);
}

#[test]
fn a_fast_splice_is_no_stall() {
  const PER_SECOND: u64 = 10_485_760;
  let mut script = long(0);
  script.representation.body = Body::Splice { length: 1 << 40 };
  let mut harness = begun(&[], script);
  for _ in 0..60 {
    let mut left = PER_SECOND;
    while left > 0 {
      let (_, n) = harness.splice().expect("the file goes on");
      let n = n.min(left);
      harness.report_spliced(n);
      left -= n;
    }
    harness.advance(1_000);
    assert_eq!(harness.transport(), TransportState::Open);
  }
  let (offset, _) = harness.splice().unwrap();
  assert_eq!(offset, 60 * PER_SECOND);
}

#[test]
fn a_stalled_splice() {
  let mut harness = begun(&[], long(1_000));
  harness.advance(29_999);
  assert_eq!(harness.transport(), TransportState::Open);
  harness.advance(1);
  is_cut(&harness);
}

#[test]
fn a_slow_splice() {
  let mut harness = begun(&[], long(1_000_000));
  harness.set_ack(Ack::Paced { bytes_per_sec: 512 });
  for _ in 0..29 {
    harness.advance(1_000);
    assert_eq!(harness.transport(), TransportState::Open);
  }
  harness.advance(1_000);
  is_cut(&harness);
}

#[test]
fn a_splice_at_the_end_of_a_grace() {
  let mut harness = begun(&[], long(1_000));
  harness.ack(500);
  harness.shutdown(10_000);
  harness.advance(9_999);
  assert_eq!(harness.transport(), TransportState::Draining);
  harness.advance(1);
  is_cut(&harness);
}

#[test]
fn a_piece_that_is_sent_behind_a_cut_is_no_mistake() {
  let mut harness = begun(&[], long(1_000));
  let ticket = harness.last_ticket();
  harness.revoke(ticket, "withdrawn");
  is_cut(&harness);
  harness.report_spliced(500);
  is_cut(&harness);
  let mut events = harness.events().iter();
  assert!(!events.any(|event| matches!(event, Event::Stale { .. })));
}

#[test]
fn on_http10() {
  let input = old(&request(GET, &[]));
  let scripts = [Ok(long(1_000))];
  let harness = serve(options(), Ack::Whole, input.as_bytes(), &[], &scripts);
  let fields = [
    ETAG,
    MODIFIED,
    "Accept-Ranges: bytes",
    TYPE,
    "Content-Length: 1000",
    VARY_DOWNLOAD,
    CLOSE,
  ];
  assert!(harness.output() == response("200 OK", &fields, &octets(1_000)));
  assert_eq!(harness.transport(), TransportState::CloseAfterFlush);
}
