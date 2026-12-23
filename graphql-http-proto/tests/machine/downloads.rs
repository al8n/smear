//! Files, sent by way of the machine.

use graphql_http_proto::{
  AllowedOrigins, Body, Challenge, CorsPolicy, Denial, DownloadError, DownloadMethod, EndReason,
  Event, Options, Origin, Representation, RoutePath, StaleKind, TransportState,
};

use crate::{
  app::Class,
  harness::{Ack, DownloadScript, Harness, Reads, Seen, every_split, who},
  reply::{
    CLOSE, G, NO_BODY, VARY_DOWNLOAD, hello, not_found, post_hello, reply, request, statuses,
  },
};

pub const ETAG: &str = "ETag: \"x\"";
/// A day before the harness's clock, that day, and two days before.
pub const MODIFIED: &str = "Last-Modified: Mon, 13 Nov 2023 22:13:20 GMT";
const YESTERDAY: &str = "Mon, 13 Nov 2023 22:13:20 GMT";
const TODAY: &str = "Tue, 14 Nov 2023 22:13:20 GMT";
const EARLIER: &str = "Sun, 12 Nov 2023 22:13:20 GMT";
const NOW: i64 = 1_700_000_000;
const RANGES: &str = "Accept-Ranges: bytes";
pub const TYPE: &str = "Content-Type: application/octet-stream";
const LENGTH: &str = "Content-Length: 1000";
const CHUNKED: &str = "Transfer-Encoding: chunked";
pub const GET: &str = "GET /files/a";

const STALE: Event = Event::Stale {
  what: StaleKind::Download,
};

/// What the application answers an opening with.
pub type Opening = Result<DownloadScript, DownloadError>;

pub fn options() -> Options {
  Options::new().with_download_prefix(RoutePath::new("/files").unwrap())
}

/// The octets of a file with this length.
pub fn octets(length: usize) -> Vec<u8> {
  (0..length)
    .map(|i| u8::try_from((i * 7 + 3) % 251).unwrap())
    .collect()
}

/// A file with this length, which it states.
pub fn file_of(length: usize) -> DownloadScript {
  DownloadScript {
    representation: Representation {
      content_type: Box::from(&b"application/octet-stream"[..]),
      etag: Some(Box::from(&b"\"x\""[..])),
      last_modified_unix: Some(NOW - 86_400),
      extra_headers: Vec::new(),
      body: Body::Pull {
        length: Some(u64::try_from(length).unwrap()),
      },
      seekable: true,
    },
    octets: octets(length),
    reads: Reads::AtOnce,
  }
}

pub fn file() -> DownloadScript {
  file_of(1_000)
}

/// `file`, with its representation changed by `change`.
pub fn with(change: impl FnOnce(&mut Representation)) -> DownloadScript {
  let mut script = file();
  change(&mut script.representation);
  script
}

pub fn unknown_length() -> DownloadScript {
  with(|file| file.body = Body::Pull { length: None })
}

fn extra(name: &str, value: &[u8]) -> (Box<str>, Box<[u8]>) {
  (name.into(), value.into())
}

/// Sends `input` in the pieces that `cuts` makes, and answers every question of who sent it. The
/// openings are answered from `scripts`, in order.
pub fn serve(
  options: Options,
  ack: Ack,
  input: &[u8],
  cuts: &[usize],
  scripts: &[Opening],
) -> Harness {
  let mut harness = Harness::new(options);
  harness.set_ack(ack);
  for script in scripts {
    harness.download(script.clone());
  }
  harness.feed_split(input, cuts);
  while harness.questions() > 0 {
    harness.authenticate(who(Class::Operator));
  }
  harness
}

/// How often what the application opened was released, by what it was asked.
pub fn closes(harness: &Harness) -> usize {
  let seen = harness.actions().iter();
  seen
    .filter(|seen| matches!(seen, Seen::CloseDownload { .. }))
    .count()
}

pub fn reads(harness: &Harness) -> Vec<(u64, u32)> {
  let seen = harness.actions().iter();
  seen
    .filter_map(|seen| match seen {
      Seen::ReadDownload { offset, max } => Some((*offset, *max)),
      _ => None,
    })
    .collect()
}

/// The same file, which the driver puts into the transport itself. `None` for one whose length is
/// not known.
pub fn spliced(script: &DownloadScript) -> Option<DownloadScript> {
  let Body::Pull {
    length: Some(length),
  } = script.representation.body
  else {
    return None;
  };
  let mut script = script.clone();
  script.representation.body = Body::Splice { length };
  Some(script)
}

/// Checks that `input` is answered with `expected` and leaves the connection at `level`, however
/// the client's octets come and however the server's go, and whether the files are pulled or
/// spliced. Every file that was opened is released once.
fn answered(
  options: impl Fn() -> Options,
  input: &str,
  scripts: &[Opening],
  expected: &[u8],
  level: TransportState,
) {
  let input = input.as_bytes();
  let opened = scripts.iter().filter(|script| script.is_ok()).count();
  let check = |ack: Ack, cuts: &[usize], scripts: &[Opening]| {
    let harness = serve(options(), ack, input, cuts, scripts);
    assert!(
      harness.output() == expected,
      "{ack:?}, cut at {cuts:?}:\n{}\nfor\n{}",
      String::from_utf8_lossy(harness.output()),
      String::from_utf8_lossy(expected)
    );
    assert_eq!(harness.transport(), level, "{ack:?}, cut at {cuts:?}");
    assert_eq!(harness.open_files(), 0);
    assert_eq!(closes(&harness), opened);
  };
  let splices: Option<Vec<Opening>> = scripts
    .iter()
    .map(|script| match script {
      Ok(script) => spliced(script).map(Ok),
      Err(error) => Some(Err(*error)),
    })
    .collect();
  for scripts in [Some(scripts), splices.as_deref()].into_iter().flatten() {
    for seed in 0..8 {
      check(Ack::Pieces { seed }, &[], scripts);
    }
    check(Ack::Whole, &[], scripts);
  }
  every_split(input, 7, |cuts| check(Ack::Whole, cuts, scripts));
}

/// [`answered`] for one GET with `fields` of the file `script`.
fn get(fields: &[&str], script: &DownloadScript, expected: &[u8]) {
  answered(
    options,
    &request(GET, fields),
    &[Ok(script.clone())],
    expected,
    TransportState::Open,
  );
}

/// A response with `status`, `fields` and `body`.
pub fn response(status: &str, fields: &[&str], body: &[u8]) -> Vec<u8> {
  let mut out = reply(status, fields, "").into_bytes();
  out.extend_from_slice(body);
  out
}

/// The 200 with all of [`file`].
pub fn whole() -> Vec<u8> {
  let fields = [ETAG, MODIFIED, RANGES, TYPE, LENGTH, VARY_DOWNLOAD];
  response("200 OK", &fields, &octets(1_000))
}

/// The same, for a file that a range cannot be asked of.
fn whole_without_ranges() -> Vec<u8> {
  let fields = [ETAG, MODIFIED, TYPE, LENGTH, VARY_DOWNLOAD];
  response("200 OK", &fields, &octets(1_000))
}

/// The 206 with the octets from `first` to `last` of [`file`].
fn part(first: usize, last: usize) -> Vec<u8> {
  let range = format!("Content-Range: bytes {first}-{last}/1000");
  let length = format!("Content-Length: {}", last + 1 - first);
  let fields = [ETAG, MODIFIED, RANGES, &range, TYPE, &length, VARY_DOWNLOAD];
  response("206 Partial Content", &fields, &octets(1_000)[first..=last])
}

/// `body` in chunks, which end where a read did.
fn chunks(body: &[u8]) -> Vec<u8> {
  let mut out = Vec::new();
  for piece in body.chunks(65_536) {
    out.extend_from_slice(format!("{:x}\r\n", piece.len()).as_bytes());
    out.extend_from_slice(piece);
    out.extend_from_slice(b"\r\n");
  }
  out.extend_from_slice(b"0\r\n\r\n");
  out
}

/// A response without a body that states a length of 0.
fn refused(status: &str) -> Vec<u8> {
  response(status, &[NO_BODY, VARY_DOWNLOAD], b"")
}

#[test]
fn whole_file() {
  get(&[], &file(), &whole());
}

#[test]
fn one_range() {
  for (range, first, last) in [
    ("bytes=0-99", 0, 99),
    ("bytes=900-", 900, 999),
    ("bytes=-10", 990, 999),
    ("bytes=999-5000", 999, 999),
    ("bytes=0-0", 0, 0),
  ] {
    let range = format!("Range: {range}");
    get(&[&range], &file(), &part(first, last));
  }
}

#[test]
fn an_unsatisfiable_range() {
  let expected = response(
    "416 Range Not Satisfiable",
    &["Content-Range: bytes */1000", NO_BODY, VARY_DOWNLOAD],
    b"",
  );
  for range in ["bytes=1000-", "bytes=2000-3000", "bytes=-0"] {
    get(&[&format!("Range: {range}")], &file(), &expected);
  }
}

#[test]
fn a_range_nobody_honours() {
  for range in ["bytes=0-9,20-29", "lines=0-9", "bytes=9-0"] {
    get(&[&format!("Range: {range}")], &file(), &whole());
  }
  get(&["Range: bytes=0-9", "Range: bytes=0-9"], &file(), &whole());
  let fixed = with(|file| file.seekable = false);
  get(&["Range: bytes=0-9"], &fixed, &whole_without_ranges());
  let fields = [ETAG, MODIFIED, TYPE, CHUNKED, VARY_DOWNLOAD];
  let expected = response("200 OK", &fields, &chunks(&octets(1_000)));
  get(&["Range: bytes=0-9"], &unknown_length(), &expected);
}

#[test]
fn if_range() {
  let range = "Range: bytes=0-99";
  get(&[range, "If-Range: \"x\""], &file(), &part(0, 99));
  let by_date = format!("If-Range: {YESTERDAY}");
  for condition in ["If-Range: \"y\"", "If-Range: W/\"x\"", &by_date] {
    get(&[range, condition], &file(), &whole());
  }
}

/// A 304 of a file with an entity-tag.
fn not_modified_response() -> Vec<u8> {
  response("304 Not Modified", &[ETAG, VARY_DOWNLOAD], b"")
}

#[test]
fn not_modified() {
  let today = format!("If-Modified-Since: {TODAY}");
  let rows: [&[&str]; 6] = [
    &["If-None-Match: \"x\""],
    &["If-None-Match: W/\"x\""],
    &["If-None-Match: *"],
    &["If-None-Match: \"a\", \"x\""],
    &["If-None-Match: \"a\"", "If-None-Match: \"x\""],
    &[&today],
  ];
  for fields in rows {
    get(fields, &file(), &not_modified_response());
  }
}

#[test]
fn not_modified_without_a_tag() {
  let untagged = with(|file| file.etag = None);
  let expected = response("304 Not Modified", &[MODIFIED, VARY_DOWNLOAD], b"");
  let today = format!("If-Modified-Since: {TODAY}");
  get(&[&today], &untagged, &expected);
}

/// [`answered`] for one HEAD with `fields` of the file `script`.
fn head(fields: &[&str], script: &DownloadScript, expected: &[u8]) {
  answered(
    options,
    &request("HEAD /files/a", fields),
    &[Ok(script.clone())],
    expected,
    TransportState::Open,
  );
}

#[test]
fn not_modified_on_head() {
  head(&["If-None-Match: \"x\""], &file(), &not_modified_response());
}

#[test]
fn a_precondition_that_holds() {
  for condition in ["If-Match: \"x\"", "If-Match: *"] {
    get(&[condition], &file(), &whole());
  }
}

#[test]
fn a_failed_precondition() {
  let earlier = format!("If-Unmodified-Since: {EARLIER}");
  for condition in ["If-Match: \"y\"", &earlier] {
    get(&[condition], &file(), &refused("412 Precondition Failed"));
  }
}

#[test]
fn no_date_to_compare() {
  let undated = with(|file| file.last_modified_unix = None);
  let fields = [ETAG, RANGES, TYPE, LENGTH, VARY_DOWNLOAD];
  let expected = response("200 OK", &fields, &octets(1_000));
  for condition in [
    format!("If-Modified-Since: {TODAY}"),
    format!("If-Unmodified-Since: {EARLIER}"),
  ] {
    get(&[&condition], &undated, &expected);
  }
}

#[test]
fn a_weak_tag_and_if_range() {
  let weak = with(|file| file.etag = Some(Box::from(&b"W/\"x\""[..])));
  let fields = [
    "ETag: W/\"x\"",
    MODIFIED,
    RANGES,
    TYPE,
    LENGTH,
    VARY_DOWNLOAD,
  ];
  let expected = response("200 OK", &fields, &octets(1_000));
  for condition in ["If-Range: W/\"x\"", "If-Range: \"x\""] {
    get(&["Range: bytes=0-99", condition], &weak, &expected);
  }
}

#[test]
fn a_tag_list_that_does_not_parse() {
  get(&["If-None-Match: x"], &file(), &refused("400 Bad Request"));
  let tags = vec!["\"a\""; 17].join(", ");
  get(
    &[&format!("If-None-Match: {tags}")],
    &file(),
    &refused("431 Request Header Fields Too Large"),
  );
}

#[test]
fn a_304_wins_over_a_range() {
  get(
    &["If-None-Match: \"x\"", "Range: bytes=0-99"],
    &file(),
    &not_modified_response(),
  );
}

#[test]
fn a_head_has_no_body() {
  let fields = [ETAG, MODIFIED, RANGES, TYPE, LENGTH, VARY_DOWNLOAD];
  head(
    &["Range: bytes=0-99"],
    &file(),
    &response("200 OK", &fields, b""),
  );
  let fields = [ETAG, MODIFIED, TYPE, VARY_DOWNLOAD];
  head(&[], &unknown_length(), &response("200 OK", &fields, b""));

  let input = request("HEAD /files/a", &[]);
  let harness = serve(options(), Ack::Whole, input.as_bytes(), &[], &[Ok(file())]);
  assert_eq!(harness.opened(), [("a".to_owned(), DownloadMethod::Head)]);
  assert!(reads(&harness).is_empty());
}

#[test]
fn an_empty_file() {
  let empty = file_of(0);
  let fields = [ETAG, MODIFIED, RANGES, TYPE, NO_BODY, VARY_DOWNLOAD];
  let whole = response("200 OK", &fields, b"");
  let none = response(
    "416 Range Not Satisfiable",
    &["Content-Range: bytes */0", NO_BODY, VARY_DOWNLOAD],
    b"",
  );
  let rows: [(&[&str], &[u8]); 3] = [
    (&[], &whole),
    (&["Range: bytes=0-"], &none),
    (&["Range: bytes=-5"], &whole),
  ];
  for (fields, expected) in rows {
    get(fields, &empty, expected);
    let input = request(GET, fields);
    let scripts = [Ok(empty.clone())];
    let harness = serve(options(), Ack::Whole, input.as_bytes(), &[], &scripts);
    assert!(reads(&harness).is_empty());
  }
}

/// A request over HTTP/1.0.
pub fn old(request: &str) -> String {
  request.replacen("HTTP/1.1", "HTTP/1.0", 1)
}

#[test]
fn an_unknown_length() {
  let mut long = file_of(100_000);
  long.representation.body = Body::Pull { length: None };
  let fields = [ETAG, MODIFIED, TYPE, CHUNKED, VARY_DOWNLOAD];
  get(
    &[],
    &long,
    &response("200 OK", &fields, &chunks(&octets(100_000))),
  );
  let fields = [ETAG, MODIFIED, TYPE, VARY_DOWNLOAD, CLOSE];
  answered(
    options,
    &old(&request(GET, &[])),
    &[Ok(long)],
    &response("200 OK", &fields, &octets(100_000)),
    TransportState::CloseAfterFlush,
  );
}

#[test]
fn the_target_is_raw() {
  for (target, below) in [
    ("/files/a%2Fb?x=1", "a%2Fb?x=1"),
    ("/files", ""),
    ("/files/", ""),
    ("/files?x=1", "?x=1"),
  ] {
    let input = request(&format!("GET {target}"), &[]);
    let harness = serve(options(), Ack::Whole, input.as_bytes(), &[], &[Ok(file())]);
    assert_eq!(harness.opened(), [(below.to_owned(), DownloadMethod::Get)]);
  }
  let mut harness = Harness::new(options());
  harness.feed(request("GET /filesystem", &[]).as_bytes());
  assert_eq!(harness.take_output(), not_found());
  assert!(harness.actions().is_empty());
}

#[test]
fn what_a_page_may_read() {
  let from = || {
    let origins = AllowedOrigins::List {
      origins: vec![Origin::new("https://app.example").unwrap()],
      null: false,
    };
    options().with_cors(CorsPolicy::new(origins, false).unwrap())
  };
  let fields = [
    ETAG,
    MODIFIED,
    RANGES,
    TYPE,
    LENGTH,
    VARY_DOWNLOAD,
    "Access-Control-Allow-Origin: https://app.example",
    "Access-Control-Expose-Headers: Content-Length, Content-Range, Accept-Ranges, ETag, \
     Last-Modified, Content-Disposition",
  ];
  let origin = "Origin: https://app.example";
  answered(
    from,
    &request(GET, &[origin]),
    &[Ok(file())],
    &response("200 OK", &fields, &octets(1_000)),
    TransportState::Open,
  );
  let input = request("GET /graphql?query=%7Bhello%7D", &[origin]);
  let harness = serve(from(), Ack::Whole, input.as_bytes(), &[], &[]);
  let output = String::from_utf8(harness.output().to_vec()).unwrap();
  let exposed = "\r\nAccess-Control-Expose-Headers: Retry-After, WWW-Authenticate\r\n";
  assert!(output.contains(exposed), "{output}");
}

#[test]
fn who_may_read() {
  let mut harness = Harness::new(options());
  harness.feed(request(GET, &[]).as_bytes());
  let challenge = Challenge::new(b"Bearer").unwrap();
  harness.authenticate(Err(Denial::Unauthenticated(challenge)));
  let fields = ["WWW-Authenticate: Bearer", NO_BODY, VARY_DOWNLOAD];
  assert_eq!(
    harness.take_output(),
    reply("401 Unauthorized", &fields, "")
  );
  assert!(harness.opened().is_empty());

  for (error, status) in [
    (DownloadError::NotFound, "404 Not Found"),
    (DownloadError::Forbidden, "403 Forbidden"),
    (DownloadError::Failed, "500 Internal Server Error"),
  ] {
    answered(
      options,
      &request(GET, &[]),
      &[Err(error)],
      &refused(status),
      TransportState::Open,
    );
  }
}

#[test]
fn extras() {
  let script = with(|file| {
    file.extra_headers = vec![
      extra("Content-Disposition", b"attachment"),
      extra("Cache-Control", b"no-store"),
      extra("Content-Encoding", b"gzip"),
      extra("X-Any", b"1"),
      extra("vary", b"Accept"),
    ];
  });
  let fields = [
    ETAG,
    MODIFIED,
    RANGES,
    "Content-Disposition: attachment",
    "Cache-Control: no-store",
    "Content-Encoding: gzip",
    "X-Any: 1",
    TYPE,
    LENGTH,
    "Vary: Origin, Accept",
  ];
  get(&[], &script, &response("200 OK", &fields, &octets(1_000)));
  // A cache keys on the same `Vary` that the 200 has (RFC 9110 §15.4.5).
  let fields = [ETAG, "Cache-Control: no-store", "Vary: Origin, Accept"];
  get(
    &["If-None-Match: \"x\""],
    &script,
    &response("304 Not Modified", &fields, b""),
  );
}

/// Checks that `script` is answered 500, and that an operator hears why.
fn cannot_be_stated(script: DownloadScript) {
  let what = format!("{:?}", script.representation);
  let input = request(GET, &[]);
  let harness = serve(options(), Ack::Whole, input.as_bytes(), &[], &[Ok(script)]);
  let expected = refused("500 Internal Server Error");
  assert_eq!(harness.output(), expected, "{what}");
  assert_eq!(closes(&harness), 1, "{what}");
  let events = harness.events().iter();
  let told = events.filter(|event| matches!(event, Event::DownloadRefused { .. }));
  assert_eq!(told.count(), 1, "{what}");
}

#[test]
fn a_name_the_machine_owns() {
  for name in [
    "Content-Length",
    "Transfer-Encoding",
    "Trailer",
    "TE",
    "Upgrade",
    "Connection",
    "Keep-Alive",
    "Proxy-Connection",
    "Date",
    "Allow",
    "Content-Type",
    "ETag",
    "Last-Modified",
    "Content-Range",
    "Accept-Ranges",
    "Access-Control-Allow-Origin",
    "Access-Control-Anything",
  ] {
    for name in [name.to_ascii_uppercase(), name.to_ascii_lowercase()] {
      cannot_be_stated(with(|file| file.extra_headers = vec![extra(&name, b"1")]));
    }
  }
}

#[test]
fn values_that_are_not_values() {
  cannot_be_stated(with(|file| {
    file.extra_headers = vec![extra("X-A", b"a\r\nX-B: b")];
  }));
  cannot_be_stated(with(|file| file.extra_headers = vec![extra("", b"a")]));
  cannot_be_stated(with(|file| file.etag = Some(Box::from(&b"x"[..]))));
  cannot_be_stated(with(|file| file.content_type = Box::default()));
}

#[test]
fn times() {
  let as_of_now = format!("Last-Modified: {TODAY}");
  let year_12_000 = 316_516_204_800;
  for (at, stated) in [
    (NOW + 3_600, Some(&as_of_now)),
    (year_12_000, Some(&as_of_now)),
    (i64::MIN, None),
  ] {
    let mut fields = vec![ETAG];
    fields.extend(stated.map(String::as_str));
    fields.extend([RANGES, TYPE, LENGTH, VARY_DOWNLOAD]);
    get(
      &[],
      &with(|file| file.last_modified_unix = Some(at)),
      &response("200 OK", &fields, &octets(1_000)),
    );
  }
}

#[test]
fn reads_follow_each_other() {
  let input = request(GET, &["Range: bytes=1000-"]);
  let scripts = [Ok(file_of(200_000))];
  let harness = serve(options(), Ack::Whole, input.as_bytes(), &[], &scripts);
  assert_eq!(
    reads(&harness),
    [
      (1_000, 65_536),
      (66_536, 65_536),
      (132_072, 65_536),
      (197_608, 2_392)
    ]
  );
  assert!(harness.output().ends_with(&octets(200_000)[1_000..]));
  assert_eq!(statuses(&harness), [206]);
}

#[test]
fn no_read_over_high_water() {
  let input = request(GET, &[]);
  let scripts = [Ok(file_of(1_000_000))];
  let mut harness = serve(options(), Ack::Hold, input.as_bytes(), &[], &scripts);
  assert_eq!(reads(&harness).len(), 4);
  let queued = harness.queued();
  assert!(queued > 262_144, "{queued}");
  harness.ack(queued - 262_145);
  assert_eq!(reads(&harness).len(), 4);
  harness.ack(1);
  assert_eq!(reads(&harness).len(), 5);
}

#[test]
fn a_source_that_lies() {
  let long = file_of(200_000);
  let scripts = [
    (long.clone(), Reads::TooMany),
    (long, Reads::Empty),
    (file(), Reads::EndAt { octet: 500 }),
    (file(), Reads::FailAt { octet: 500 }),
  ];
  for (mut script, reads) in scripts {
    script.reads = reads;
    let input = request(GET, &[]);
    let harness = serve(options(), Ack::Whole, input.as_bytes(), &[], &[Ok(script)]);
    assert_eq!(harness.transport(), TransportState::Closed, "{reads:?}");
    assert_eq!(harness.queued(), 0);
    assert_eq!(closes(&harness), 1, "{reads:?}");
    assert_eq!(statuses(&harness), [200], "{reads:?}");
  }
  // A body without a length is cut before its last chunk.
  let mut script = unknown_length();
  script.reads = Reads::FailAt { octet: 500 };
  let input = request(GET, &[]);
  let harness = serve(options(), Ack::Whole, input.as_bytes(), &[], &[Ok(script)]);
  assert!(!harness.output().ends_with(b"0\r\n\r\n"));
  assert_eq!(harness.transport(), TransportState::Closed);
}

#[test]
fn an_answer_nobody_waits_for() {
  for (opening, released) in [(Ok(file()), 1), (Err(DownloadError::Failed), 0)] {
    let input = request(GET, &[]);
    let mut harness = serve(options(), Ack::Whole, input.as_bytes(), &[], &[]);
    assert_eq!(harness.opened().len(), 1);
    harness.reset();
    harness.call_opened(opening);
    assert_eq!(harness.raised(STALE), 1);
    assert_eq!(closes(&harness), released);
    assert!(harness.output().is_empty());
  }
}

/// Every row that goes through [`answered`] checks this too. Here are the ends it could be
/// forgotten at, one behind the other on one connection.
#[test]
fn one_release_for_each_opening() {
  let conditions: [&[&str]; 5] = [
    &[],
    &["Range: bytes=0-99"],
    &["If-None-Match: \"x\""],
    &["If-Match: \"y\""],
    &["Range: bytes=1000-"],
  ];
  let mut input: String = conditions
    .iter()
    .map(|fields| request(GET, fields))
    .collect();
  input += &request("HEAD /files/a", &[]);
  input += &request(GET, &[]).repeat(2);
  let mut scripts = vec![Ok(file()); 6];
  scripts.push(Ok(with(|file| file.content_type = Box::default())));
  scripts.push(Err(DownloadError::NotFound));
  let harness = serve(options(), Ack::Whole, input.as_bytes(), &[], &scripts);
  assert_eq!(statuses(&harness), [200, 206, 304, 412, 416, 200, 500, 404]);
  assert_eq!(harness.opened().len(), 8);
  assert_eq!(closes(&harness), 7);
  assert_eq!(harness.open_files(), 0);
}

#[test]
fn a_pipelined_request_behind_it() {
  let input = request(GET, &[]) + &post_hello();
  let mut expected = whole();
  expected.extend(hello(G).into_bytes());
  answered(
    options,
    &input,
    &[Ok(file())],
    &expected,
    TransportState::Open,
  );

  let mut script = file();
  script.reads = Reads::Hold;
  let mut harness = serve(options(), Ack::Whole, input.as_bytes(), &[], &[Ok(script)]);
  assert_eq!(harness.questions(), 0);
  assert_eq!(harness.begun(), 0);
  harness.read_download();
  assert_eq!(harness.output(), whole());
  harness.authenticate(who(Class::Operator));
  assert_eq!(harness.begun(), 1);
  assert_eq!(harness.ended()[0].1, EndReason::Complete);
}

#[test]
fn a_get_with_content_downloads() {
  let with_content = request(GET, &["Content-Length: 10"]);
  let mut expected = whole();
  expected.extend(hello(G).into_bytes());
  answered(
    options,
    &(with_content.clone() + "0123456789" + &post_hello()),
    &[Ok(file())],
    &expected,
    TransportState::Open,
  );

  // The content never comes, and the file takes longer than the client has for its content.
  let mut script = file();
  script.reads = Reads::Hold;
  let input = with_content.as_bytes();
  let mut harness = serve(options(), Ack::Whole, input, &[], &[Ok(script)]);
  harness.advance(40_000);
  harness.read_download();
  assert_eq!(harness.output(), whole());
  harness.advance(29_999);
  assert_eq!(harness.transport(), TransportState::Open);
  harness.advance(1);
  assert_eq!(harness.transport(), TransportState::Closed);
  assert_eq!(statuses(&harness), [200]);
}

#[test]
fn a_shutdown_waits_for_the_file() {
  let mut script = file();
  script.reads = Reads::Hold;
  let input = request(GET, &[]);
  let mut harness = serve(options(), Ack::Whole, input.as_bytes(), &[], &[Ok(script)]);
  harness.shutdown(10_000);
  assert_eq!(harness.transport(), TransportState::Draining);
  harness.read_download();
  assert_eq!(harness.output(), whole());
  assert_eq!(harness.transport(), TransportState::CloseAfterFlush);
}

/// Checks that the last report was refused as the driver's mistake.
fn breaks_the_contract(harness: &Harness) {
  let contract = Event::Stale {
    what: StaleKind::Contract,
  };
  assert_eq!(harness.raised(contract), 1);
  assert_eq!(harness.transport(), TransportState::Open);
}

#[test]
#[cfg_attr(
  feature = "assert-contracts",
  should_panic(expected = "the driver reported what the connection never offered")
)]
fn a_second_opening_breaks_the_contract() {
  let mut script = file();
  script.reads = Reads::Hold;
  let input = request(GET, &[]);
  let mut harness = serve(options(), Ack::Whole, input.as_bytes(), &[], &[Ok(script)]);
  harness.call_opened(Err(DownloadError::NotFound));
  breaks_the_contract(&harness);
}

#[test]
#[cfg_attr(
  feature = "assert-contracts",
  should_panic(expected = "the driver reported what the connection never offered")
)]
fn data_nobody_asked_for_breaks_the_contract() {
  let input = request(GET, &[]);
  let mut harness = serve(options(), Ack::Whole, input.as_bytes(), &[], &[]);
  let exchange = harness.last_download();
  harness.call(|connection, now| {
    connection.handle_download_data(now, exchange, vec![1].into());
  });
  harness.tick();
  breaks_the_contract(&harness);
}
