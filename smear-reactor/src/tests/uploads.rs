//! Files, from the client's socket to a resolver.

use std::fs;

use graphql_http_proto::UploadError;

use super::{
  forms::{Place, form, octets},
  office::{Reads, Told},
  post,
  schema::TestValue,
  site::{Client, Site, pass, settle},
};
use crate::Options;

/// Reads one file.
const ONE: &str = r#"{"query":"query ($f: Upload!) { upload(file: $f) }","variables":{"f":null}}"#;
const ONE_MAP: &str = r#"{"0":["variables.f"]}"#;
const TWO_MAP: &str = r#"{"0":["variables.f"],"1":["variables.g"]}"#;
/// One file, for two paths.
const BOTH_MAP: &str = r#"{"0":["variables.f","variables.g"]}"#;

/// Reads the files `f` and `g`, by `fields`.
fn two(kind: &str, fields: &str) -> String {
  let query = format!("{kind} ($f: Upload!, $g: Upload!) {{ {fields} }}");
  format!(r#"{{"query":"{query}","variables":{{"f":null,"g":null}}}}"#)
}

const FIELDS: &str = "one: upload(file: $f) two: upload(file: $g)";

const WAITS: Reads = Reads {
  name_first: false,
  waits: true,
  stops_at: None,
  keeps: false,
  on_its_own: false,
};

/// A server that spools in `place`.
fn site(place: &Place) -> Site {
  Site::open(Options::new().with_spool_dir(place.path().to_owned()))
}

/// The octets of the answer, once it has come.
fn assert_answered(client: &Client, body: &str) {
  let text = client.text();
  assert!(text.starts_with("HTTP/1.1 200 OK\r\n"), "{text}");
  assert!(text.ends_with(body), "{text}");
}

/// Nothing of any request is left in the directory of the server.
fn assert_empty(place: &Place) {
  assert_eq!(place.files(), Vec::<std::path::PathBuf>::new());
  assert_eq!(place.directories().len(), 1);
}

#[tokio::test(start_paused = true)]
async fn an_upload_is_read() {
  let place = Place::new();
  let site = site(&place);
  let client = site.enter();
  client.pipe().send_octets(&form(ONE, ONE_MAP, &[b"hello"]));
  pass(5).await;
  assert_answered(&client, r#"{"data":{"upload":"0.txt:5"}}"#);
  assert_eq!(site.office.got(0).octets, b"hello");
  assert_empty(&place);
}

#[tokio::test(start_paused = true)]
async fn metadata_comes_first() {
  let place = Place::new();
  let site = site(&place);
  site.office.book().readers.insert(
    0,
    Reads {
      name_first: true,
      ..WAITS
    },
  );
  let client = site.enter();
  let request = form(ONE, ONE_MAP, &[b"hello"]);
  let head = b"--b\r\nContent-Disposition: form-data; name=\"0\"";
  let at = request
    .windows(head.len())
    .position(|window| window == head)
    .unwrap();
  // The delimiter ends `map`, so the operation begins.
  let at = at + 5;
  client.pipe().send_octets(&request[..at]);
  pass(5).await;
  assert_eq!(site.office.book().begun, 1);
  assert_eq!(site.office.got(0).name, None);
  client.pipe().send_octets(&request[at..]);
  pass(5).await;
  let got = site.office.got(0);
  assert_eq!(got.name.as_deref(), Some("0.txt"));
  assert!(got.octets.is_empty());
  site.office.answer("read0", TestValue::Null);
  pass(5).await;
  assert_answered(&client, r#"{"data":{"upload":"0.txt:5"}}"#);
}

#[tokio::test(start_paused = true)]
async fn the_name_of_a_later_file() {
  let place = Place::new();
  let site = site(&place);
  let name_first = Reads {
    name_first: true,
    ..Reads::default()
  };
  site
    .office
    .book()
    .readers
    .extend([(0, WAITS), (1, name_first)]);
  let files = [octets(1, 100_000), octets(2, 50_000)];
  let request = form(&two("query", FIELDS), TWO_MAP, &[&files[0], &files[1]]);
  let client = site.enter();
  client.pipe().send_octets(&request);
  // Nobody reads the first file until its readers have had their second.
  pass(990).await;
  assert_eq!(site.office.got(1).name, None);
  pass(20).await;
  assert_eq!(site.office.got(1).name.as_deref(), Some("1.txt"));
  site.office.answer("read0", TestValue::Null);
  pass(5).await;
  assert_answered(
    &client,
    r#"{"data":{"one":"0.txt:100000","two":"1.txt:50000"}}"#,
  );
  assert_eq!(site.office.got(0).octets, files[0]);
  assert_eq!(site.office.got(1).octets, files[1]);
  assert_empty(&place);
}

#[tokio::test(start_paused = true)]
async fn a_file_that_never_came() {
  let place = Place::new();
  let site = site(&place);
  let client = site.enter();
  client.pipe().send_octets(&form(ONE, ONE_MAP, &[]));
  pass(5).await;
  let message = UploadError::Missing.to_string();
  assert!(client.text().contains(&message), "{}", client.text());
  assert_eq!(site.office.got(0).end, Some(Err(UploadError::Missing)));
}

#[tokio::test(start_paused = true)]
async fn a_second_attach_is_taken() {
  let place = Place::new();
  let site = site(&place);
  let client = site.enter();
  let again = ONE.replacen(
    "upload(file: $f)",
    "a: upload(file: $f) b: upload(file: $f)",
    1,
  );
  client
    .pipe()
    .send_octets(&form(&again, ONE_MAP, &[b"hello"]));
  pass(5).await;
  let text = client.text();
  assert_eq!(text.matches("0.txt:5").count(), 1, "{text}");
  let message = UploadError::Taken.to_string();
  assert_eq!(text.matches(&message).count(), 1, "{text}");
}

/// Two files that are read in the other order, and one that is read by two, however the client
/// sends them.
#[tokio::test(start_paused = true)]
async fn replayed_and_live_look_alike() {
  for seed in 1..=16 {
    let place = Place::new();
    let site = site(&place);
    let sizes = [seed * 13_441 % 200_000, seed * 7_919 % 90_000 + 1];
    let files = sizes.map(|size| octets(seed, size));
    let in_one = seed % 2 == 0;
    let request = if in_one {
      form(&two("query", FIELDS), BOTH_MAP, &[&files[0]])
    } else {
      site.office.book().readers.insert(0, WAITS);
      form(&two("query", FIELDS), TWO_MAP, &[&files[0], &files[1]])
    };
    let client = site.enter();
    for piece in request.chunks(seed * 997) {
      client.pipe().send_octets(piece);
      tokio::task::yield_now().await;
    }
    pass(1_100).await;
    if !in_one {
      assert_eq!(site.office.got(1).octets, files[1], "seed {seed}");
      site.office.answer("read0", TestValue::Null);
      pass(5).await;
    }
    let of_second = if in_one { &files[0] } else { &files[1] };
    assert_eq!(site.office.got(0).octets, files[0], "seed {seed}");
    assert_eq!(site.office.got(1).octets, *of_second, "seed {seed}");
    assert!(client.text().starts_with("HTTP/1.1 200 OK\r\n"));
    assert_empty(&place);
  }
}

#[tokio::test(start_paused = true)]
async fn a_reader_that_stops_early() {
  let place = Place::new();
  let site = site(&place);
  let stops = Reads {
    stops_at: Some(100_000),
    ..WAITS
  };
  site.office.book().readers.insert(0, stops);
  let file = octets(1, 200_000);
  let client = site.enter();
  client.pipe().send_octets(&form(ONE, ONE_MAP, &[&file]));
  pass(1_100).await;
  assert_eq!(place.files().len(), 1);
  site.office.answer("read0", TestValue::Null);
  pass(5).await;
  let got = site.office.got(0).octets;
  assert_eq!(got, file[..got.len()]);
  assert!((100_000..200_000).contains(&got.len()));
  assert_empty(&place);
}

#[tokio::test(start_paused = true)]
async fn a_replay_that_comes_up_short() {
  let place = Place::new();
  let site = site(&place);
  site.office.book().readers.insert(0, WAITS);
  let client = site.enter();
  let request = form(ONE, ONE_MAP, &[&octets(1, 200_000)]);
  client.pipe().send_octets(&request);
  pass(1_100).await;
  let file = fs::File::options().write(true).open(&place.files()[0]);
  file.unwrap().set_len(100_000).unwrap();
  site.office.answer("read0", TestValue::Null);
  pass(5).await;
  assert_eq!(site.office.got(0).end, Some(Err(UploadError::Spool)));
  let message = UploadError::Spool.to_string();
  assert!(client.text().contains(&message), "{}", client.text());
  assert_empty(&place);
}

#[tokio::test(start_paused = true)]
async fn a_kept_handle_keeps_no_file() {
  let place = Place::new();
  let site = site(&place);
  let keeps = Reads {
    keeps: true,
    ..Reads::default()
  };
  site.office.book().readers.insert(1, keeps);
  let client = site.enter();
  let request = form(&two("query", FIELDS), BOTH_MAP, &[b"hello"]);
  client.pipe().send_octets(&request);
  pass(1_100).await;
  assert_answered(&client, r#"{"data":{"one":"0.txt:5","two":null}}"#);
  assert_eq!(site.office.book().kept.len(), 1);
  assert_empty(&place);
}

#[tokio::test(start_paused = true)]
async fn a_reader_outlives_its_connection() {
  let place = Place::new();
  let site = site(&place);
  let own = Reads {
    on_its_own: true,
    ..Reads::default()
  };
  site.office.book().readers.insert(0, own);
  let client = site.enter();
  let request = form(ONE, ONE_MAP, &[&octets(1, 100_000)]);
  client.pipe().send_octets(&request[..50_000]);
  pass(5).await;
  assert!(!site.office.got(0).octets.is_empty());
  client.pipe().reset();
  pass(1).await;
  assert_eq!(site.closed(), 1);
  assert_eq!(site.office.got(0).end, Some(Err(UploadError::Truncated)));
}

/// The first file is read as it comes and the second one is on disk, in part, when the client goes.
#[tokio::test(start_paused = true)]
async fn a_reset_leaves_nothing() {
  for kind in ["query", "mutation"] {
    let place = Place::new();
    let site = site(&place);
    site.office.book().readers.insert(1, WAITS);
    let files = [octets(1, 1_000), octets(2, 300_000)];
    // A query's fields run at once. A mutation's second does not begin before its first ends.
    let request = form(&two(kind, FIELDS), TWO_MAP, &[&files[0], &files[1]]);
    let client = site.enter();
    client.pipe().send_octets(&request[..200_000]);
    pass(1_100).await;
    assert_eq!(site.office.got(0).octets, files[0], "{kind}");
    assert_eq!(place.files().len(), 1, "{kind}");
    client.pipe().reset();
    pass(1).await;
    if kind == "mutation" {
      assert_eq!(site.closed(), 0);
      site.office.answer("read1", TestValue::Null);
      pass(1).await;
      assert_eq!(site.office.got(1).end, Some(Err(UploadError::Truncated)));
    }
    assert_eq!(site.closed(), 1, "{kind}");
    assert_empty(&place);
  }
}

#[tokio::test(start_paused = true)]
async fn a_whole_file_is_read_after_a_reset() {
  let place = Place::new();
  let site = site(&place);
  site.office.book().readers.insert(0, WAITS);
  let files = [octets(1, 150_000), octets(2, 100_000)];
  let request = form(&two("mutation", FIELDS), TWO_MAP, &[&files[0], &files[1]]);
  let client = site.enter();
  client.pipe().send_octets(&request[..200_000]);
  pass(1_100).await;
  client.pipe().reset();
  pass(5_000).await;
  assert!(client.is_dropped());
  assert_eq!(site.closed(), 0);
  site.office.answer("read0", TestValue::Null);
  pass(5).await;
  assert_eq!(site.office.got(0).octets, files[0]);
  assert_eq!(site.office.got(0).end, Some(Ok(())));
  assert_eq!(site.office.got(1).end, Some(Err(UploadError::Truncated)));
  assert_eq!(site.closed(), 1);
  assert_empty(&place);
}

#[tokio::test(start_paused = true)]
async fn a_panic_leaves_nothing() {
  let place = Place::new();
  let site = site(&place);
  let operations = concat!(
    r#"{"query":"mutation ($f: Upload!) { write(v: 1) upload(file: $f) }","#,
    r#""variables":{"f":null}}"#
  );
  let client = site.enter();
  let request = form(operations, ONE_MAP, &[&octets(1, 100_000)]);
  client.pipe().send_octets(&request[..90_000]);
  pass(1_100).await;
  assert_eq!(place.files().len(), 1);
  // The connection's task panics at its next notice.
  site.office.book().panics_at = Some(|told| matches!(told, Told::Notice(..)));
  let (connection, ticket) = {
    let book = site.office.book();
    (book.asked[0].connection, book.asked[0].ticket)
  };
  site.revoker.revoke(connection, ticket, "withdrawn");
  pass(1).await;
  assert_eq!(site.closed(), 1);
  assert_empty(&place);
}

/// What a request had is given back: another may have as much, and there is no more than that.
#[tokio::test(start_paused = true)]
async fn a_share_comes_back() {
  let place = Place::new();
  let limit = 120_000;
  let some = core::num::NonZeroU64::new(limit).unwrap();
  let machine = graphql_http_proto::Options::new().with_upload_total_max(limit);
  let options = Options::new()
    .with_machine(machine)
    .with_spool_total(some)
    .with_spool_share(some)
    .with_spool_dir(place.path().to_owned());
  let site = Site::open(options);
  let file = octets(1, 100_000);
  let in_one = form(&two("query", FIELDS), BOTH_MAP, &[&file]);
  let request = form(ONE, ONE_MAP, &[&file]);
  for _ in 0..2 {
    site.office.book().files.clear();
    site.office.book().readers.insert(0, WAITS);
    let client = site.enter();
    client.pipe().send_octets(&request);
    pass(1_100).await;
    // A file that two read is stored at once.
    site.office.book().readers.clear();
    let other = site.enter();
    other.pipe().send_octets(&in_one);
    pass(5).await;
    let message = UploadError::SpoolFull.to_string();
    assert!(other.text().contains(&message), "{}", other.text());
    assert_eq!(place.files().len(), 1);
    site.office.answer("read0", TestValue::Null);
    pass(5).await;
    assert_answered(&client, r#"{"data":{"upload":"0.txt:100000"}}"#);
    assert_empty(&place);
  }
}

#[tokio::test(start_paused = true)]
async fn the_directory_goes_with_serve() {
  let place = Place::new();
  let mut site = site(&place);
  let client = site.enter();
  client.pipe().send_octets(&form(ONE, ONE_MAP, &[b"hello"]));
  pass(5).await;
  assert_empty(&place);
  site.shut_down(1_000);
  site.returned().await.unwrap();
  assert!(place.directories().is_empty());
}

#[tokio::test(start_paused = true)]
async fn no_uploads_no_directory() {
  let place = Place::new();
  let machine = graphql_http_proto::Options::new().with_max_uploads(0);
  let options = Options::new()
    .with_machine(machine)
    .with_spool_dir(place.path().to_owned());
  let site = Site::open(options);
  let client = site.enter();
  client.send(&post("{ hello }"));
  pass(5).await;
  assert_answered(&client, r#"{"data":{"hello":"world"}}"#);
  assert!(place.directories().is_empty());
}

#[tokio::test(start_paused = true)]
async fn a_directory_that_cannot_be_made() {
  let place = Place::new();
  let file = place.path().join("file");
  fs::write(&file, b"").unwrap();
  let site = Site::open(Options::new().with_spool_dir(file));
  let client = site.enter();
  client.send(&post("{ hello }"));
  assert!(site.returned().await.is_err());
  assert_eq!(client.text(), "");
}

/// What a client leaves on a disk that is stuck is still its own: it has no other place until that
/// is done.
#[test]
fn a_stuck_disk_holds_the_place() {
  let runtime = tokio::runtime::Builder::new_current_thread()
    .enable_all()
    .start_paused(true)
    .max_blocking_threads(1)
    .build()
    .unwrap();
  runtime.block_on(async {
    let place = Place::new();
    let options = Options::new()
      .with_max_connections_per_address(core::num::NonZeroU32::MIN)
      .with_spool_dir(place.path().to_owned());
    let site = Site::open(options);
    pass(1).await;
    // The one thread that may block does nothing else until this is dropped.
    let (disk, stuck) = std::sync::mpsc::channel::<()>();
    let thread = tokio::task::spawn_blocking(move || stuck.recv().is_err());

    let client = site.enter();
    let request = form(&two("query", FIELDS), BOTH_MAP, &[&octets(1, 100_000)]);
    client.pipe().send_octets(&request[..50_000]);
    settle().await;
    client.pipe().reset();
    settle().await;
    assert_eq!(site.closed(), 1);
    let refused = site.enter();
    refused.send(&post("{ hello }"));
    settle().await;
    let text = refused.text();
    assert!(text.starts_with("HTTP/1.1 503 "), "{text}");

    drop(disk);
    assert!(thread.await.unwrap());
    pass(1).await;
    assert_empty(&place);
    let served = site.enter();
    served.send(&post("{ hello }"));
    pass(5).await;
    assert_answered(&served, r#"{"data":{"hello":"world"}}"#);
  });
}
