//! A principal that is withdrawn, or whose credential expires.

use core::time::Duration;

use graphql_http_proto::{
  Challenge, DropReason, EndReason, Event, Expiry, Options, StaleKind, TransportState, UploadError,
};

use crate::{
  app::{Class, TestValue},
  downloads, forms,
  harness::{Ack, DownloadScript, Harness, Reads, Who, check, who, who_until},
  reply::{
    CLOSE, G, NO_BODY, SLOW, VARY, VARY_DOWNLOAD, asks_for, hello, json, post, post_head,
    post_hello, reply, request, statuses,
  },
};

/// The wall clock when a harness starts.
const START: i64 = 1_700_000_000;
const REASON: &str = "withdrawn";
const REVOKED: Event = Event::Revoked { reason: REASON };
const STALE: Event = Event::Stale {
  what: StaleKind::Ticket,
};
const MUTATION: &str = "mutation { write(v: 1) }";

/// The operator, whose credential expires at `unix`.
fn until(unix: i64) -> Who {
  let challenge = Challenge::new(b"Bearer error=\"invalid_token\"").unwrap();
  who_until(Class::Operator, Some(Expiry { unix, challenge }))
}

/// The answer to a request whose principal was withdrawn.
fn forbidden() -> String {
  reply("403 Forbidden", &[NO_BODY, VARY, CLOSE], "")
}

/// The answer to a request whose principal expired.
fn expired() -> String {
  let challenge = "WWW-Authenticate: Bearer error=\"invalid_token\"";
  reply("401 Unauthorized", &[challenge, NO_BODY, VARY, CLOSE], "")
}

fn written() -> String {
  json("200 OK", G, r#"{"data":{"write":1}}"#)
}

/// Why each operation ended.
fn reasons(harness: &Harness) -> Vec<EndReason> {
  harness.ended().iter().map(|(_, reason)| *reason).collect()
}

fn dropped(reason: DropReason) -> Event {
  Event::OpDropped { reason }
}

/// Withdraws the principal that the last question was about.
fn revoke(harness: &mut Harness) {
  let ticket = harness.last_ticket();
  harness.revoke(ticket, REASON);
}

#[test]
fn a_revocation_before_the_result_is_403() {
  check(
    Options::new,
    |harness| {
      harness.feed(post_head(21, &[]).as_bytes());
      harness.authenticate(who(Class::Operator));
      harness.feed(b"{\"query\":\"");
      revoke(harness);
      assert_eq!(harness.transport(), TransportState::Lingering);
      assert_eq!(harness.raised(REVOKED), 1);
    },
    &forbidden(),
  );
  check(
    Options::new,
    |harness| {
      harness.feed(request(SLOW, &[]).as_bytes());
      harness.authenticate(who(Class::Operator));
      revoke(harness);
      assert_eq!(harness.transport(), TransportState::CloseAfterFlush);
      assert_eq!(reasons(harness), [EndReason::Revoked]);
      assert_eq!(harness.raised(REVOKED), 1);
    },
    &forbidden(),
  );
}

#[test]
fn a_revocation_answers_an_open_question() {
  check(
    Options::new,
    |harness| {
      harness.feed(post_hello().as_bytes());
      revoke(harness);
      assert_eq!(harness.transport(), TransportState::Open);
      assert_eq!(statuses(harness), [403]);
      assert_eq!(harness.raised(REVOKED), 1);

      harness.authenticate(who(Class::Operator));
      assert_eq!(harness.raised(STALE), 1);
      assert_eq!(statuses(harness), [403]);
      assert_eq!(harness.begun(), 0);

      harness.feed(post_hello().as_bytes());
      harness.authenticate(who(Class::Operator));
    },
    &[reply("403 Forbidden", &[NO_BODY, VARY], ""), hello(G)].concat(),
  );
}

#[test]
fn a_spent_question_is_revoked_once() {
  check(
    Options::new,
    |harness| {
      harness.feed(post_hello().as_bytes());
      revoke(harness);
      assert_eq!(harness.raised(STALE), 0);
      revoke(harness);
      assert_eq!(harness.raised(STALE), 1);
      assert_eq!(harness.raised(REVOKED), 1);
    },
    &reply("403 Forbidden", &[NO_BODY, VARY], ""),
  );
}

#[test]
fn another_ticket_leaves_the_question_open() {
  let mut other = Harness::new(Options::new());
  other.feed(post_hello().as_bytes());
  let foreign = other.last_ticket();
  check(
    Options::new,
    |harness| {
      harness.feed(post_hello().repeat(2).as_bytes());
      harness.authenticate(who(Class::Operator));
      for ticket in [harness.tickets()[0], foreign] {
        harness.revoke(ticket, REASON);
        assert_eq!(statuses(harness), [200]);
      }
      assert_eq!(harness.raised(STALE), 2);
      assert_eq!(harness.raised(REVOKED), 0);
      harness.authenticate(who(Class::Operator));
    },
    &hello(G).repeat(2),
  );
}

#[test]
fn a_revoked_question_owes_no_100() {
  check(
    Options::new,
    |harness| {
      harness.feed(post_head(21, &["Expect: 100-continue"]).as_bytes());
      revoke(harness);
      assert_eq!(harness.transport(), TransportState::Lingering);
      assert_eq!(harness.raised(REVOKED), 1);
    },
    &forbidden(),
  );
}

#[test]
fn a_revoked_question_drops_what_waited() {
  let body = format!(
    r#"{{"query":"{{ hello }}","padding":"{}"}}"#,
    "a".repeat(200 * 1024)
  );
  check(
    Options::new,
    |harness| {
      harness.feed(post(&body).as_bytes());
      assert!(!harness.read_buffer_open());
      revoke(harness);
      assert_eq!(harness.transport(), TransportState::Open);
      assert!(harness.read_buffer_open());
      // The answer to the spent question comes, and names nothing.
      harness.authenticate(who(Class::Operator));
      harness.feed(post_hello().as_bytes());
      harness.authenticate(who(Class::Operator));
    },
    &[reply("403 Forbidden", &[NO_BODY, VARY], ""), hello(G)].concat(),
  );
}

#[test]
fn a_revocation_at_a_shutdown() {
  check(
    Options::new,
    |harness| {
      harness.feed(post_hello().as_bytes());
      harness.shutdown(10_000);
      revoke(harness);
      assert_eq!(harness.transport(), TransportState::Lingering);
    },
    &forbidden(),
  );
}

#[test]
fn an_expiry_is_401_with_its_challenge() {
  check(
    Options::new,
    |harness| {
      harness.feed(request(SLOW, &[]).as_bytes());
      harness.authenticate(until(START + 5));
      harness.advance(4_999);
      assert_eq!(harness.transport(), TransportState::Open);
      harness.advance(1);
      assert_eq!(reasons(harness), [EndReason::Expired]);
    },
    &expired(),
  );
  // The wall clock alone reaches it, and the call that sees that is a poll.
  check(
    Options::new,
    |harness| {
      harness.feed(request(SLOW, &[]).as_bytes());
      harness.authenticate(until(START + 5));
      harness.set_unix(START + 5);
      harness.advance(0);
      assert_eq!(reasons(harness), [EndReason::Expired]);
    },
    &expired().replace("22:13:20", "22:13:25"),
  );
}

#[test]
fn an_expiry_during_the_content_is_401() {
  let body = asks_for("{ hello }");
  let (half, rest) = body.split_at(10);
  check(
    Options::new,
    |harness| {
      harness.feed(post_head(body.len(), &[]).as_bytes());
      harness.authenticate(until(START + 5));
      harness.feed(half.as_bytes());
      harness.advance(5_000);
      assert_eq!(harness.raised(dropped(DropReason::Expired)), 0);
    },
    &expired(),
  );
  check(
    Options::new,
    |harness| {
      harness.feed(post_head(body.len(), &[]).as_bytes());
      harness.authenticate(until(START + 5));
      harness.feed(half.as_bytes());
      harness.sleep(5_000);
      harness.feed(rest.as_bytes());
      assert_eq!(harness.raised(dropped(DropReason::Expired)), 1);
      assert_eq!(harness.begun(), 0);
    },
    &expired(),
  );
}

#[test]
fn a_wall_clock_set_back_extends_nothing() {
  check(
    Options::new,
    |harness| {
      harness.feed(request(SLOW, &[]).as_bytes());
      harness.authenticate(until(START + 5));
      harness.set_unix(START - 1_000);
      harness.advance(4_999);
      assert_eq!(harness.transport(), TransportState::Open);
      // The reply states the clock's own time.
      harness.set_unix(START);
      harness.advance(1);
    },
    &expired(),
  );
}

#[test]
fn a_mutation_that_has_begun_outlives_its_expiry() {
  check(
    Options::new,
    |harness| {
      harness.feed(post(&asks_for(MUTATION)).as_bytes());
      harness.authenticate(until(START + 5));
      harness.advance(60_000);
      harness.answer("write", TestValue::Int(1));
      assert_eq!(harness.transport(), TransportState::Open);
      assert_eq!(reasons(harness), [EndReason::Complete]);
    },
    &written(),
  );
}

#[test]
fn it_has_thirty_seconds_after_a_revocation() {
  let mutation = post(&asks_for(MUTATION));
  check(
    Options::new,
    |harness| {
      harness.feed(mutation.as_bytes());
      harness.authenticate(who(Class::Operator));
      revoke(harness);
      harness.advance(29_999);
      harness.answer("write", TestValue::Int(1));
      assert_eq!(harness.transport(), TransportState::Open);
      harness.feed(post_hello().as_bytes());
      assert_eq!(harness.tickets().len(), 2);
    },
    &written(),
  );
  check(
    Options::new,
    |harness| {
      harness.feed(mutation.as_bytes());
      harness.authenticate(who(Class::Operator));
      revoke(harness);
      harness.advance(29_999);
      assert_eq!(harness.transport(), TransportState::Open);
      harness.advance(1);
      assert_eq!(reasons(harness), [EndReason::Revoked]);
    },
    &forbidden(),
  );
}

#[test]
fn a_revocation_after_an_expiry_starts_the_bound() {
  check(
    Options::new,
    |harness| {
      harness.feed(post(&asks_for(MUTATION)).as_bytes());
      harness.authenticate(until(START + 5));
      harness.advance(10_000);
      revoke(harness);
      harness.advance(29_999);
      assert_eq!(harness.transport(), TransportState::Open);
      harness.advance(1);
      assert_eq!(reasons(harness), [EndReason::Revoked]);
    },
    &forbidden(),
  );
}

#[test]
fn a_second_revocation_does_not_extend_it() {
  check(
    Options::new,
    |harness| {
      harness.feed(post(&asks_for(MUTATION)).as_bytes());
      harness.authenticate(who(Class::Operator));
      revoke(harness);
      harness.advance(20_000);
      revoke(harness);
      harness.advance(9_999);
      assert_eq!(harness.transport(), TransportState::Open);
      harness.advance(1);
      assert_eq!(statuses(harness), [403]);
    },
    &forbidden(),
  );
}

#[test]
fn no_bound_is_now() {
  check(
    || Options::new().with_drain_timeout(Duration::ZERO),
    |harness| {
      harness.feed(post(&asks_for(MUTATION)).as_bytes());
      harness.authenticate(who(Class::Operator));
      revoke(harness);
      assert_eq!(reasons(harness), [EndReason::Revoked]);
    },
    &forbidden(),
  );
}

#[test]
fn the_ticket_of_an_earlier_request_is_stale() {
  check(
    Options::new,
    |harness| {
      harness.feed((post_hello() + &post(&asks_for("{ slow }"))).as_bytes());
      harness.authenticate(who(Class::Operator));
      let first = harness.tickets()[0];
      harness.authenticate(who(Class::Operator));
      harness.revoke(first, REASON);
      assert_eq!(harness.raised(STALE), 1);
      assert_eq!(harness.raised(REVOKED), 0);
      harness.answer("slow", TestValue::Text("done".to_owned()));
    },
    &[hello(G), json("200 OK", G, r#"{"data":{"slow":"done"}}"#)].concat(),
  );
}

#[test]
fn nothing_opens_after_a_revocation() {
  check(
    Options::new,
    |harness| {
      harness.feed(post_hello().as_bytes());
      let ticket = harness.last_ticket();
      harness.call(|connection, now| {
        connection.handle_authenticated(now, ticket, who(Class::Operator));
      });
      harness.call(|connection, now| connection.handle_revoke(now, ticket, REASON));
      harness.tick();
      assert_eq!(harness.begun(), 0);
      assert_eq!(harness.raised(dropped(DropReason::Revoked)), 1);
    },
    &forbidden(),
  );
}

#[test]
fn nothing_opens_at_an_expiry() {
  check(
    Options::new,
    |harness| {
      harness.feed(post_hello().as_bytes());
      let ticket = harness.last_ticket();
      harness.call(|connection, now| {
        connection.handle_authenticated(now, ticket, until(START + 5));
      });
      harness.sleep(5_000);
      // Nothing is sent, so the first call of this turn is a poll.
      harness.feed(b"");
      assert_eq!(harness.begun(), 0);
      assert_eq!(harness.raised(dropped(DropReason::Expired)), 1);
    },
    &expired(),
  );
}

#[test]
fn an_expiry_the_clock_cannot_reach() {
  let mut harness = Harness::new(Options::new());
  harness.set_unix(-1);
  harness.feed(post_hello().as_bytes());
  harness.authenticate(until(i64::MAX));
  assert_eq!(statuses(&harness), [200]);
  let output = harness.take_output();
  assert!(
    output.ends_with(r#"{"data":{"hello":"world"}}"#),
    "{output}"
  );
}

/// A GET of a file under a credential that expires after 5 s. It is opened from `script`, or not
/// yet.
fn download_until(options: Options, script: Option<DownloadScript>) -> Harness {
  let mut harness = Harness::new(options);
  if let Some(script) = script {
    harness.download(Ok(script));
  }
  harness.feed(request(downloads::GET, &[]).as_bytes());
  let expiry = Expiry {
    unix: 1_700_000_005,
    challenge: Challenge::new(b"Bearer").unwrap(),
  };
  harness.authenticate(who_until(Class::Operator, Some(expiry)));
  harness
}

/// A file that the application reads when the row says so.
fn held() -> DownloadScript {
  let mut script = downloads::file();
  script.reads = Reads::Hold;
  script
}

const STALE_DOWNLOAD: Event = Event::Stale {
  what: StaleKind::Download,
};

/// Checks that `harness` has written `status` with `fields` before `close` and nothing of a file,
/// which is opened only now.
fn assert_refused(mut harness: Harness, status: &str, fields: &[&str]) {
  let mut all = fields.to_vec();
  all.extend([NO_BODY, VARY_DOWNLOAD, CLOSE]);
  let expected = reply(status, &all, "");
  assert_eq!(harness.transport(), TransportState::CloseAfterFlush);
  assert_eq!(downloads::closes(&harness), 0);
  harness.download(Ok(downloads::file()));
  assert_eq!(harness.take_output(), expected);
  assert_eq!(harness.raised(STALE_DOWNLOAD), 1);
  assert_eq!(downloads::closes(&harness), 1);
}

#[test]
fn revoked_before_the_head() {
  let mut harness = download_until(downloads::options(), None);
  let ticket = harness.last_ticket();
  harness.revoke(ticket, "withdrawn");
  assert_refused(harness, "403 Forbidden", &[]);
}

#[test]
fn revoked_in_flight() {
  let mut chunked = downloads::unknown_length();
  chunked.reads = Reads::Hold;
  let spliced = downloads::spliced(&downloads::file()).unwrap();
  for script in [spliced, chunked] {
    let mut harness = Harness::new(downloads::options());
    harness.set_ack(Ack::Hold);
    harness.download(Ok(script));
    harness.feed(request(downloads::GET, &[]).as_bytes());
    harness.authenticate(who(Class::Operator));
    harness.ack(harness.queued());
    harness.take_output_octets();
    let ticket = harness.last_ticket();
    harness.revoke(ticket, "withdrawn");
    harness.set_ack(Ack::Whole);
    harness.tick();
    assert_eq!(harness.transport(), TransportState::Closed);
    assert!(harness.output().is_empty());
    assert_eq!(downloads::closes(&harness), 1);
  }
}

#[test]
fn expired_with_the_switch_off() {
  let mut by_deadline = download_until(downloads::options(), Some(held()));
  by_deadline.advance(6_000);
  let mut by_wall_clock = download_until(downloads::options(), Some(held()));
  by_wall_clock.set_unix(1_700_000_006);
  by_wall_clock.tick();
  for mut harness in [by_deadline, by_wall_clock] {
    harness.read_download();
    assert_eq!(harness.output(), downloads::whole());
    assert_eq!(harness.transport(), TransportState::Open);
  }
}

#[test]
fn expired_with_the_switch_on() {
  let options = || downloads::options().with_expiry_ends_downloads(true);
  let mut harness = download_until(options(), None);
  harness.advance(5_000);
  assert_refused(harness, "401 Unauthorized", &["WWW-Authenticate: Bearer"]);

  let steady = download_until(options(), Some(held()));
  let mut stepped_back = download_until(options(), Some(held()));
  stepped_back.set_unix(1_700_000_000 - 86_400);
  stepped_back.tick();
  for mut harness in [steady, stepped_back] {
    harness.advance(4_999);
    assert_eq!(harness.transport(), TransportState::Open);
    harness.advance(1);
    assert_eq!(harness.transport(), TransportState::Closed);
    assert_eq!(downloads::closes(&harness), 1);
  }
}

#[test]
fn an_earlier_response_goes_with_it() {
  let mut harness = Harness::new(downloads::options());
  harness.set_ack(Ack::Hold);
  harness.download(Ok(held()));
  let input = request("GET /nope", &[]) + &request(downloads::GET, &[]);
  harness.feed(input.as_bytes());
  harness.authenticate(who(Class::Operator));
  assert!(harness.queued() > 0);
  let ticket = harness.last_ticket();
  harness.revoke(ticket, "withdrawn");
  harness.set_ack(Ack::Whole);
  harness.tick();
  assert_eq!(harness.transport(), TransportState::Closed);
  assert!(harness.output().is_empty());
}

#[test]
fn a_revoked_upload() {
  let content = "x".repeat(100_000);
  let file = forms::part("name=\"0\"", &[], &content);
  let request = forms::operations(forms::QUERY, r#"{"f":null}"#);
  let input = forms::post(&forms::body(&request, forms::MAP, &file));
  let (first, rest) = input.split_at(input.find("xxx").unwrap());
  let mut harness = Harness::new(Options::new());
  harness.feed(first.as_bytes());
  harness.authenticate(who(Class::Operator));
  revoke(&mut harness);
  assert_eq!(harness.raised(REVOKED), 1);
  // As slow as a client may be, and not slower.
  for second in rest.as_bytes().chunks(1_024).take(30) {
    assert!(harness.ended().is_empty());
    harness.feed(second);
    harness.advance(1_000);
  }
  assert_eq!(forms::ends(&harness), [Err(UploadError::Truncated)]);
  assert_eq!(reasons(&harness), [EndReason::Revoked]);
  assert_eq!(harness.take_output(), forbidden());
}
