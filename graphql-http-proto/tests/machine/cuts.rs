//! A file that ends with the connection, and a cut that must not pass for its end.

use graphql_http_proto::{Body, Challenge, Expiry, TransportState};

use crate::{
  app::Class,
  downloads::{GET, closes, file_of, octets, old, options, serve},
  harness::{Ack, DownloadScript, Harness, Reads, who_until},
  reply::{request, statuses},
};

/// A file with this length, which the application does not know.
fn unknown(length: usize, reads: Reads) -> DownloadScript {
  let mut script = file_of(length);
  script.representation.body = Body::Pull { length: None };
  script.reads = reads;
  script
}

/// An HTTP/1.0 GET with `fields` of `script`.
fn begun(ack: Ack, fields: &[&str], script: DownloadScript) -> Harness {
  let input = old(&request(GET, fields));
  serve(options(), ack, input.as_bytes(), &[], &[Ok(script)])
}

/// A file of which the client has the first 1,000 octets, and does not know whether there are more.
fn under_way() -> Harness {
  let mut harness = begun(Ack::Whole, &[], unknown(1_000, Reads::Hold));
  harness.read_download();
  assert_eq!(harness.transport(), TransportState::Open);
  assert_eq!(harness.open_files(), 1);
  harness
}

fn is_aborted(harness: &Harness) {
  assert_eq!(harness.transport(), TransportState::Abort);
  assert_eq!(harness.queued(), 0);
  assert_eq!(closes(harness), 1);
  assert_eq!(statuses(harness), [200]);
}

#[test]
fn a_stall_aborts() {
  let mut harness = begun(Ack::Hold, &[], unknown(1_000_000, Reads::AtOnce));
  assert_eq!(harness.open_files(), 1);
  harness.advance(29_999);
  assert_eq!(harness.transport(), TransportState::Open);
  harness.advance(1);
  is_aborted(&harness);
}

#[test]
fn a_slow_reader_aborts() {
  let slow = Ack::Paced { bytes_per_sec: 512 };
  let mut harness = begun(slow, &[], unknown(1_000_000, Reads::AtOnce));
  for _ in 0..30 {
    assert_eq!(harness.transport(), TransportState::Open);
    harness.advance(1_000);
  }
  is_aborted(&harness);
}

#[test]
fn the_end_of_a_grace_aborts() {
  let mut harness = under_way();
  harness.shutdown(10_000);
  harness.advance(9_999);
  assert_eq!(harness.transport(), TransportState::Draining);
  harness.advance(1);
  is_aborted(&harness);
}

#[test]
fn a_failed_source_aborts() {
  is_aborted(&begun(
    Ack::Whole,
    &[],
    unknown(1_000, Reads::FailAt { octet: 500 }),
  ));
}

#[test]
fn a_revocation_aborts() {
  let mut harness = under_way();
  let ticket = harness.last_ticket();
  harness.revoke(ticket, "withdrawn");
  is_aborted(&harness);
}

#[test]
fn an_expiry_aborts() {
  let mut harness = Harness::new(options().with_expiry_ends_downloads(true));
  harness.download(Ok(unknown(1_000, Reads::Hold)));
  harness.feed(old(&request(GET, &[])).as_bytes());
  let expiry = Expiry {
    unix: 1_700_000_005,
    challenge: Challenge::new(b"Bearer").unwrap(),
  };
  harness.authenticate(who_until(Class::Operator, Some(expiry)));
  harness.read_download();
  harness.advance(4_999);
  assert_eq!(harness.transport(), TransportState::Open);
  harness.advance(1);
  is_aborted(&harness);
}

#[test]
fn the_last_flush_can_be_cut_too() {
  let mut harness = begun(Ack::Hold, &[], unknown(1_000, Reads::AtOnce));
  assert_eq!(harness.transport(), TransportState::CloseAfterFlush);
  assert_eq!(harness.open_files(), 0);
  harness.advance(30_000);
  is_aborted(&harness);
}

/// The client has all of the file, and the connection ends as one that is well does.
fn is_whole(harness: &Harness) {
  assert_eq!(harness.transport(), TransportState::CloseAfterFlush);
  assert_eq!(harness.queued(), 0);
  assert_eq!(closes(harness), 1);
  assert_eq!(statuses(harness), [200]);
  assert!(harness.output().ends_with(&octets(1_000)));
}

#[test]
fn a_clean_end_before_the_last_octet_is_written() {
  let mut harness = begun(Ack::Hold, &[], unknown(1_000, Reads::AtOnce));
  assert!(harness.queued() > 0);
  harness.set_ack(Ack::Whole);
  harness.tick();
  is_whole(&harness);
}

#[test]
fn a_clean_end_after_the_last_octet_is_written() {
  let mut harness = under_way();
  assert_eq!(harness.queued(), 0);
  harness.read_download();
  is_whole(&harness);
}

#[test]
fn a_cut_after_a_clean_end() {
  let script = unknown(1_000, Reads::AtOnce);
  let mut harness = begun(Ack::Whole, &["Content-Length: 10"], script);
  assert_eq!(harness.transport(), TransportState::Lingering);
  harness.shutdown(1_000);
  harness.advance(1_000);
  assert_eq!(harness.transport(), TransportState::Closed);
}

#[test]
fn a_file_with_a_length_is_only_closed() {
  let input = old(&request(GET, &[]));
  let scripts = [Ok(file_of(1_000_000))];
  let mut harness = serve(options(), Ack::Hold, input.as_bytes(), &[], &scripts);
  harness.advance(30_000);
  assert_eq!(harness.transport(), TransportState::Closed);
}
