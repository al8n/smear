use core::{
  num::NonZeroU32,
  task::{Context, Poll},
};
use std::sync::Arc;

use agnostic_lite::{LocalRuntimeLite as _, tokio::TokioRuntime};
use bytes_1::Bytes;
use futures_util::{FutureExt as _, StreamExt as _, task::noop_waker_ref};
use graphql_http_proto::{UploadContentType, UploadError, UploadId, UploadTable};

use super::{Head, Live, Report, Uploads};
use crate::{
  spool::{Spools, tests::permit, work},
  tests::forms::{Place, octets, uploads},
};

const CREDIT: NonZeroU32 = NonZeroU32::new(100).unwrap();

fn blocking(work: Box<dyn FnOnce() + Send>) {
  TokioRuntime::spawn_blocking_detach(work);
}

/// An operation with `count` uploads.
fn begun(count: usize) -> (Live, UploadTable, Uploads) {
  let mut live = Live::new(CREDIT, blocking);
  let table = uploads(count);
  let uploads = live.begin(&table);
  assert_eq!(uploads.len(), count);
  (live, table, uploads)
}

fn head(name: &Bytes) -> Head {
  Head {
    filename: Some(name.clone()),
    content_type: UploadContentType::Absent,
  }
}

/// What the readers have reported.
fn reports(live: &mut Live) -> Vec<Report> {
  let mut cx = Context::from_waker(noop_waker_ref());
  let mut reports = Vec::new();
  while let Poll::Ready(report) = live.poll_report(&mut cx) {
    reports.push(report);
  }
  reports
}

fn released(upload: UploadId) -> Report {
  Report::Released { upload }
}

#[test]
fn a_reader_asks_once_and_gets_what_comes() {
  let (mut live, table, uploads) = begun(1);
  let id = table.get(0).unwrap();
  let mut reader = uploads.get(0).unwrap().attach().unwrap();
  assert!(reader.next().now_or_never().is_none());
  assert!(reader.next().now_or_never().is_none());
  let demand = Report::Demand {
    upload: id,
    credit: CREDIT,
  };
  assert_eq!(reports(&mut live), [demand]);
  live.start(id, head(&Bytes::from_static(b"a.txt")));
  live.data(id, Bytes::from_static(b"some"));
  let some = reader.next().now_or_never().unwrap();
  assert_eq!(some, Some(Ok(Bytes::from_static(b"some"))));
  // 96 octets are still to come.
  assert!(reader.next().now_or_never().is_none());
  assert!(reports(&mut live).is_empty());
  live.data(id, Bytes::from(vec![0; 120]));
  assert!(reader.next().now_or_never().unwrap().is_some());
  assert!(reader.next().now_or_never().is_none());
  assert_eq!(reports(&mut live), [demand]);
  live.end(id, Ok(()));
  assert_eq!(reader.next().now_or_never(), Some(None));
  assert_eq!(reader.next().now_or_never(), Some(None));
  drop(reader);
  assert!(
    reports(&mut live).is_empty(),
    "its end was told by the machine"
  );
}

#[test]
fn metadata_is_the_machines_own_text() {
  let (mut live, table, uploads) = begun(1);
  let id = table.get(0).unwrap();
  let mut reader = uploads.get(0).unwrap().attach().unwrap();
  assert!(reader.metadata().now_or_never().is_none());
  assert!(reports(&mut live).is_empty());
  let name = Bytes::from(b"a.txt".to_vec());
  live.start(id, head(&name));
  let got = reader.metadata().now_or_never().unwrap().unwrap();
  assert_eq!(got.filename.unwrap().as_ptr(), name.as_ptr());
  assert_eq!(*got.content_type, UploadContentType::Absent);
}

#[test]
fn an_upload_that_never_came() {
  let (mut live, table, uploads) = begun(1);
  let mut reader = uploads.get(0).unwrap().attach().unwrap();
  live.end(table.get(0).unwrap(), Err(UploadError::Missing));
  let metadata = reader.metadata().now_or_never().unwrap();
  assert_eq!(metadata.unwrap_err(), UploadError::Missing);
  let next = reader.next().now_or_never();
  assert_eq!(next, Some(Some(Err(UploadError::Missing))));
  assert_eq!(reader.next().now_or_never(), Some(None));
}

#[test]
fn one_pass_for_every_clone() {
  let (_live, _, uploads) = begun(2);
  let handle = uploads.get(0).unwrap();
  let _reader = handle.clone().attach().unwrap();
  assert_eq!(handle.attach().unwrap_err(), UploadError::Taken);
  let again = uploads.clone().get(0).unwrap().attach();
  assert_eq!(again.unwrap_err(), UploadError::Taken);
  assert!(uploads.get(1).unwrap().attach().is_ok());
  assert!(uploads.get(2).is_none());
}

#[test]
fn an_unread_handle_says_nothing() {
  let (mut live, table, uploads) = begun(2);
  drop(uploads.get(0));
  assert!(reports(&mut live).is_empty());
  drop(uploads.get(1).unwrap().attach());
  let id = table.get(1).unwrap();
  assert_eq!(reports(&mut live), [released(id)]);
}

#[test]
fn a_connection_that_ends_ends_its_uploads() {
  let (live, _, uploads) = begun(1);
  let mut reader = uploads.get(0).unwrap().attach().unwrap();
  assert!(reader.next().now_or_never().is_none());
  drop(live);
  let next = reader.next().now_or_never();
  assert_eq!(next, Some(Some(Err(UploadError::Truncated))));
}

/// A replay is read to its end or dropped before, and is reported once. The file goes with it.
#[tokio::test]
async fn a_replay_is_let_go_of_once() {
  let all = octets(3, 200_000);
  for (reads, is_short) in [(4, false), (1, false), (1, true)] {
    let place = Place::new();
    let mut spools = Spools::new(
      Some(crate::spool::tests::spool(&place, 1_000_000)),
      permit(),
      0,
    );
    let (mut live, table, uploads) = begun(1);
    let id = table.get(0).unwrap();
    let part = id.part();
    spools.open(part, b"share");
    let data = Bytes::from(all[50..].to_vec());
    spools.write(part, 50, data).unwrap();
    work(&spools.job().unwrap(), |_, outcome| {
      assert!(outcome.is_ok())
    });
    if is_short {
      let file = std::fs::File::options().write(true).open(&place.files()[0]);
      file.unwrap().set_len(10).unwrap();
    }

    live.start(id, head(&Bytes::from_static(b"a.txt")));
    live.data(id, Bytes::from(all[..50].to_vec()));
    live.replay(id, spools.file(part).unwrap(), 50, 199_950);
    let mut reader = uploads.get(0).unwrap().attach().unwrap();
    let mut read = Vec::new();
    for _ in 0..reads {
      match reader.next().await.unwrap() {
        Ok(octets) => read.extend_from_slice(&octets),
        Err(error) => panic!("{error}"),
      }
    }
    if is_short {
      assert_eq!(reader.next().await, Some(Err(UploadError::Spool)));
      assert_eq!(reader.next().await, None);
    } else if reads == 4 {
      let rest = reader.next().await.unwrap().unwrap();
      read.extend_from_slice(&rest);
      assert_eq!(reader.next().await, None);
      assert_eq!(read, all);
    }
    drop(reader);
    assert_eq!(reports(&mut live), [released(id)]);
    live.discard(part);
    spools.discard(part);
    work(&spools.job().unwrap(), |_, _| {});
    assert!(place.files().is_empty());
  }
}

#[test]
fn a_kept_handle_keeps_no_file() {
  let place = Place::new();
  let spool = crate::spool::tests::spool(&place, 100);
  let mut spools = Spools::new(Some(Arc::clone(&spool)), permit(), 0);
  let (mut live, table, uploads) = begun(1);
  let id = table.get(0).unwrap();
  let part = id.part();
  spools.open(part, b"share");
  spools.write(part, 0, Bytes::from_static(b"some")).unwrap();
  work(&spools.job().unwrap(), |_, _| {});
  live.start(id, head(&Bytes::from_static(b"a.txt")));
  live.replay(id, spools.file(part).unwrap(), 0, 4);
  let kept = uploads.get(0).unwrap();
  live.discard(part);
  spools.discard(part);
  work(&spools.job().unwrap(), |_, _| {});
  assert!(place.files().is_empty());
  assert_eq!(spool.ledger().taken(), (0, 0));
  let mut reader = kept.attach().unwrap();
  let next = reader.next().now_or_never();
  assert_eq!(next, Some(Some(Err(UploadError::Truncated))));
}

#[test]
fn a_reader_is_send() {
  fn check<T: Send + 'static>() {}
  check::<super::UploadReader>();
  check::<super::Uploads>();
}

/// A reader that outlives its operation has the last hold of its file, and can be dropped on any
/// thread. It deletes nothing there, whether it had begun with the file or not.
#[test]
fn a_file_is_not_deleted_where_its_reader_is_dropped() {
  for has_begun in [false, true] {
    let place = Place::new();
    let (spool, mut released) = crate::spool::tests::spool_and_released(&place, 1_000_000);
    let mut spools = Spools::new(Some(spool), permit(), 0);
    let (mut live, table, uploads) = begun(1);
    let id = table.get(0).unwrap();
    let part = id.part();
    spools.open(part, b"share");
    let data = Bytes::from(octets(4, 200_000));
    spools.write(part, 0, data).unwrap();
    work(&spools.job().unwrap(), |_, _| {});
    live.start(id, head(&Bytes::from_static(b"a.txt")));
    live.replay(id, spools.file(part).unwrap(), 0, 200_000);
    let mut reader = uploads.get(0).unwrap().attach().unwrap();
    if has_begun {
      let mut cx = Context::from_waker(noop_waker_ref());
      let runtime = tokio::runtime::Runtime::new().unwrap();
      let entered = runtime.enter();
      // It reads the first of several pieces, and that may be back at once.
      let _ = reader.poll_next_unpin(&mut cx);
      drop(entered);
      drop(runtime);
    }
    live.discard(part);
    spools.discard(part);
    work(&spools.job().unwrap(), |_, _| {});
    drop(reader);
    assert_eq!(place.files().len(), 1);
    let file = released.next().now_or_never().unwrap();
    drop(file.expect("it was handed over"));
    assert!(place.files().is_empty());
  }
}

/// The machine ends an upload before it gives up its spool. A reader does not rest on that.
#[test]
fn a_spool_that_goes_ends_a_reader_that_waits() {
  let (mut live, table, uploads) = begun(1);
  let mut reader = uploads.get(0).unwrap().attach().unwrap();
  assert!(reader.next().now_or_never().is_none());
  live.discard(table.get(0).unwrap().part());
  let next = reader.next().now_or_never();
  assert_eq!(next, Some(Some(Err(UploadError::Truncated))));
}
