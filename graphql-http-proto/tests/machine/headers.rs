//! The headers that an application adds to the response of an operation.

use core::num::NonZeroU32;
use std::thread;

use fulmar::proto::h1;
use graphql_http_proto::{
  Challenge, Event, Expiry, Options, ResponseHeaderError, ResponseHeaders, StaleKind,
  TransportState,
};

use crate::{
  app::{Class, TestValue},
  harness::{Ack, Harness, Rng, who, who_until},
  reply::{
    CLOSE, G, J, JSON, NO_BODY, SLOW, VARY, asks_for, json, post, post_hello, reply, request,
  },
};

const WRITE: &str = "mutation { write(v: 1) }";
const WRITTEN: &str = r#"{"data":{"write":1}}"#;
const TRACE: &str = "X-Trace-Id: 7";
const NO_STORE: &str = "Cache-Control: no-store";

type Told = Result<(), ResponseHeaderError>;
const TAKEN: Told = Ok(());
const FULL: Told = Err(ResponseHeaderError::Full);
const LATE: Told = Err(ResponseHeaderError::TooLate);
const STREAMED: Told = Err(ResponseHeaderError::Streamed);

/// [`json`], with the headers that the application `added`.
fn json_with(status: &str, added: &[&str], media: &str, body: &str) -> String {
  let length = format!("Content-Length: {}", body.len());
  let mut fields = added.to_vec();
  fields.extend([media, &length, VARY]);
  reply(status, &fields, body)
}

/// A connection that has answered nothing yet, and what the application keeps for the headers of
/// the response to `input`, whose one field waits for its value.
fn waiting(input: &str) -> (Harness, ResponseHeaders) {
  let mut harness = Harness::new(Options::new());
  harness.keep_headers();
  harness.feed(input.as_bytes());
  harness.authenticate(who(Class::Operator));
  assert_eq!(harness.asked(), 1);
  let headers = harness.headers().unwrap();
  (harness, headers)
}

fn writing() -> (Harness, ResponseHeaders) {
  waiting(&post(&asks_for(WRITE)))
}

fn written(harness: &mut Harness) {
  harness.answer("write", TestValue::Int(1));
}

fn withdraw(harness: &mut Harness) {
  let ticket = harness.last_ticket();
  harness.revoke(ticket, "withdrawn");
}

#[test]
fn a_resolver_that_answers_later_adds_headers() {
  let (mut harness, headers) = writing();
  // It has a thread of its own by then, and no context any more.
  let login = thread::spawn(move || {
    headers.append("Set-Cookie", "session=1; HttpOnly")?;
    headers.append("set-cookie", "theme=dark")?;
    headers.insert("X-Trace-Id", "6")?;
    headers.insert("x-trace-id", "7")
  });
  assert_eq!(login.join().unwrap(), TAKEN);
  written(&mut harness);
  let added = [
    "Set-Cookie: session=1; HttpOnly",
    "set-cookie: theme=dark",
    "x-trace-id: 7",
  ];
  let expected = json_with("200 OK", &added, G, WRITTEN);
  assert_eq!(harness.take_output(), expected);
}

#[test]
fn begin_and_each_resolver_add_headers() {
  let mut harness = Harness::new(Options::new());
  harness.adds("begin", "X-Trace-Id", "7");
  harness.adds("hello", "Link", "</a>; rel=preload");
  harness.feed(post(&asks_for("{ a: hello b: hello }")).as_bytes());
  harness.authenticate(who(Class::Operator));
  assert_eq!(harness.told(), [TAKEN; 3]);
  let link = "Link: </a>; rel=preload";
  let body = r#"{"data":{"a":"world","b":"world"}}"#;
  let expected = json_with("200 OK", &[TRACE, link, link], G, body);
  assert_eq!(harness.take_output(), expected);
}

/// What `script` has a new connection write, without a trace id and with one that
/// `Handler::begin` adds.
fn twice(options: impl Fn() -> Options, script: impl Fn(&mut Harness)) -> [String; 2] {
  [false, true].map(|adds| {
    let mut harness = Harness::new(options());
    if adds {
      harness.adds("begin", "X-Trace-Id", "7");
    }
    script(&mut harness);
    if adds {
      assert_eq!(harness.told(), [TAKEN]);
    }
    harness.take_output()
  })
}

/// Sends `input` as one of `class`.
fn sends(input: String, class: Class) -> impl Fn(&mut Harness) {
  move |harness| {
    harness.feed(input.as_bytes());
    harness.authenticate(who(class));
  }
}

/// Checks that a trace id stands once in the answer that `script` gets, and changes nothing else.
fn traced(options: impl Fn() -> Options, script: impl Fn(&mut Harness)) -> String {
  let [plain, traced] = twice(options, script);
  assert_eq!(traced.matches(TRACE).count(), 1, "{traced}");
  assert_eq!(traced.replacen(&format!("{TRACE}\r\n"), "", 1), plain);
  traced
}

#[test]
fn an_operation_that_is_refused_states_what_begin_added() {
  let unknown = post(r#"{"query":"query A { hello }","operationName":"B"}"#);
  let variables = post(r#"{"query":"query ($n: Int!) { big(n: $n) }","variables":{"n":null}}"#);
  let costly = post(&asks_for("{ __schema { queryType { name } } }"));
  let subscription = post(&asks_for("subscription { ticks }"));
  for (input, class) in [
    (unknown, Class::Operator),
    (variables, Class::Operator),
    (costly, Class::Incurious),
    (subscription, Class::Operator),
  ] {
    let output = traced(Options::new, sends(input, class));
    assert!(output.starts_with("HTTP/1.1 400 "), "{output}");
  }
  let get = request("GET /graphql?query=mutation%7Bwrite%7D", &[]);
  let output = traced(Options::new, sends(get, Class::Operator));
  let own = format!("\r\nAllow: POST\r\n{TRACE}\r\nCache-Control: no-store\r\n");
  assert!(output.contains(&own), "{output}");
}

#[test]
fn a_500_states_them() {
  let tiny = || Options::new().with_response_bytes_max(NonZeroU32::MIN);
  let output = traced(tiny, sends(post_hello(), Class::Operator));
  let failed = "500 Internal Server Error";
  assert_eq!(output, reply(failed, &[TRACE, NO_BODY, VARY], ""));

  // Its client has closed its side, and its time is over.
  let slow = sends(post(&asks_for("{ slow }")), Class::Operator);
  let output = traced(Options::new, |harness| {
    slow(harness);
    harness.eof();
    harness.advance(30_000);
  });
  assert_eq!(output, reply(failed, &[TRACE, NO_BODY, VARY, CLOSE], ""));
}

/// The operator, whose credential expires in 5 s.
fn expiring(harness: &mut Harness) {
  let expiry = Expiry {
    unix: 1_700_000_005,
    challenge: Challenge::new(b"Bearer").unwrap(),
  };
  harness.authenticate(who_until(Class::Operator, Some(expiry)));
}

/// A way an operation is turned away, and the status that says so.
struct Refusal {
  status: &'static str,
  end: fn(&mut Harness),
}

#[test]
fn an_answer_that_turns_the_client_away_states_none() {
  let slow = |harness: &mut Harness| {
    harness.feed(request(SLOW, &["Transfer-Encoding: chunked"]).as_bytes());
  };
  let ends = [
    Refusal {
      status: "401",
      end: |harness| {
        expiring(harness);
        harness.advance(5_000);
      },
    },
    Refusal {
      status: "403",
      end: |harness| {
        harness.authenticate(who(Class::Operator));
        withdraw(harness);
      },
    },
    Refusal {
      status: "413",
      end: |harness| {
        harness.authenticate(who(Class::Operator));
        harness.feed(b"b\r\naaaaaaaaaaa\r\n");
      },
    },
    Refusal {
      status: "400",
      end: |harness| {
        harness.authenticate(who(Class::Operator));
        harness.feed(b"zz\r\n");
      },
    },
  ];
  for Refusal { status, end } in ends {
    let options = || Options::new().with_max_body_bytes(10);
    let [plain, added] = twice(options, |harness| {
      slow(harness);
      end(harness);
    });
    assert!(plain.starts_with(&format!("HTTP/1.1 {status} ")), "{plain}");
    assert_eq!(added, plain);
  }
}

#[test]
fn a_withdrawal_takes_them_back_from_a_mutation() {
  let (mut harness, headers) = writing();
  headers
    .append("Set-Cookie", "session=renewed; HttpOnly")
    .unwrap();
  withdraw(&mut harness);
  assert_eq!(headers.append("Set-Cookie", "session=again"), LATE);
  // Its client still hears what became of it.
  written(&mut harness);
  assert_eq!(harness.take_output(), json("200 OK", G, WRITTEN));
}

#[test]
fn a_withdrawal_behind_the_result_changes_nothing() {
  let (mut harness, headers) = writing();
  harness.set_ack(Ack::Hold);
  headers.append("Set-Cookie", "session=renewed").unwrap();
  written(&mut harness);
  assert!(harness.queued() > 0);
  withdraw(&mut harness);
  let stale = Event::Stale {
    what: StaleKind::Ticket,
  };
  assert_eq!(harness.raised(stale), 1);
  harness.set_ack(Ack::Whole);
  harness.tick();
  let cookie = "Set-Cookie: session=renewed";
  let expected = json_with("200 OK", &[cookie], G, WRITTEN);
  assert_eq!(harness.take_output(), expected);
}

#[test]
fn an_expiry_takes_nothing_back_from_a_mutation() {
  let mut harness = Harness::new(Options::new());
  harness.keep_headers();
  harness.feed(post(&asks_for(WRITE)).as_bytes());
  expiring(&mut harness);
  harness.advance(5_000);
  let headers = harness.headers().unwrap();
  assert_eq!(headers.append("X-Trace-Id", "7"), TAKEN);
  written(&mut harness);
  let expected = json_with("200 OK", &[TRACE], G, WRITTEN);
  assert_eq!(harness.take_output(), expected);
}

#[test]
fn a_response_that_is_queued_takes_no_more() {
  let (mut harness, headers) = writing();
  harness.set_ack(Ack::Hold);
  written(&mut harness);
  assert_eq!(headers.append("X-Trace-Id", "7"), LATE);
  assert_eq!(headers.insert("X-Trace-Id", "7"), LATE);
  // What is wrong with a header is said first.
  let refused = headers.append("X-Trace-Id", "7\r\n");
  assert_eq!(refused, Err(ResponseHeaderError::Value));
  harness.set_ack(Ack::Whole);
  harness.tick();
  assert_eq!(harness.take_output(), json("200 OK", G, WRITTEN));
}

#[test]
fn a_response_that_nobody_waits_for_takes_none() {
  let ends: [fn(&mut Harness); 3] = [Harness::reset, |harness| harness.shutdown(0), withdraw];
  for query in [WRITE, "{ slow }"] {
    for end in ends {
      let (mut harness, headers) = waiting(&post(&asks_for(query)));
      end(&mut harness);
      assert_eq!(headers.append("X-Trace-Id", "7"), LATE);
    }
  }
  let (harness, headers) = writing();
  drop(harness);
  assert_eq!(headers.append("X-Trace-Id", "7"), LATE);
}

#[test]
fn a_mutation_that_outlives_its_client_is_told() {
  let two = post(&asks_for("mutation { a: write(v: 1) b: write(v: 2) }"));
  // Whether somebody asked while the client was there makes no difference.
  for asked_before in [true, false] {
    let mut harness = Harness::new(Options::new());
    if asked_before {
      harness.keep_headers();
    }
    harness.feed(two.as_bytes());
    harness.authenticate(who(Class::Operator));
    harness.reset();
    harness.adds("write", "X-Trace-Id", "7");
    harness.answer("a", TestValue::Int(1));
    assert_eq!(harness.told(), [LATE]);
    harness.answer("b", TestValue::Int(2));
    assert_eq!(harness.transport(), TransportState::Closed);
    assert!(harness.finished());
  }
}

#[test]
fn a_handle_adds_to_its_own_response_alone() {
  let (mut harness, first) = writing();
  written(&mut harness);
  harness.feed(post(&asks_for(WRITE)).as_bytes());
  harness.authenticate(who(Class::Operator));
  let second = harness.headers().unwrap();
  assert_eq!(first.append("Set-Cookie", "session=first"), LATE);
  assert_eq!(second.append("Set-Cookie", "session=second"), TAKEN);
  written(&mut harness);
  let cookie = "Set-Cookie: session=second";
  let expected = [
    json("200 OK", G, WRITTEN),
    json_with("200 OK", &[cookie], G, WRITTEN),
  ];
  assert_eq!(harness.take_output(), expected.concat());
}

#[test]
fn a_stream_and_a_socket_take_none() {
  let accept = "Accept: text/event-stream";
  let body = asks_for("{ hello }");
  let length = format!("Content-Length: {}", body.len());
  let hello = request("POST /graphql", &[JSON, &length, accept]) + &body;
  // This one is answered as JSON. Its operation was told the same.
  let refused = request("GET /graphql?query=mutation%7Bwrite%7D", &[accept]);
  for (input, told) in [(hello, vec![STREAMED; 2]), (refused, vec![STREAMED])] {
    let [mut plain, mut harness] = [(); 2].map(|()| Harness::new(Options::new()));
    for at in ["begin", "hello"] {
      harness.adds(at, "X-Trace-Id", "7");
    }
    for harness in [&mut plain, &mut harness] {
      harness.feed(input.as_bytes());
      harness.authenticate(who(Class::Operator));
    }
    assert_eq!(harness.told(), told);
    assert_eq!(harness.take_output(), plain.take_output());
  }

  let mut harness = Harness::acked(Options::new());
  for at in ["begin", "hello"] {
    harness.adds(at, "X-Trace-Id", "7");
  }
  harness.subscribe("1", "{ hello }");
  assert_eq!(harness.told(), [STREAMED; 2]);
}

/// What is added to the answer of one field, whether the field fails, and what is stated of caches
/// for a GET and for a POST.
struct Caching {
  adds: &'static [&'static str],
  fails: bool,
  by_get: &'static [&'static str],
  by_post: &'static [&'static str],
}

#[test]
fn a_rule_for_caches() {
  const RULE: &str = "Cache-Control: max-age=60";
  const COOKIE: &str = "Set-Cookie: a=b";
  const EXPIRES: &str = "Expires: Thu, 01 Jan 2099 00:00:00 GMT";
  let get = request(SLOW, &[]);
  let post = post(&asks_for("{ slow }"));
  let rows = [
    Caching {
      adds: &[],
      fails: false,
      by_get: &[NO_STORE],
      by_post: &[],
    },
    Caching {
      adds: &[RULE],
      fails: false,
      by_get: &[RULE],
      by_post: &[RULE],
    },
    Caching {
      adds: &[RULE],
      fails: true,
      by_get: &[NO_STORE],
      by_post: &[NO_STORE],
    },
    Caching {
      adds: &[RULE, COOKIE],
      fails: false,
      by_get: &[COOKIE, NO_STORE],
      by_post: &[COOKIE, NO_STORE],
    },
    // An `Expires` alone would let a cache keep the cookie for the next client, to a POST too.
    Caching {
      adds: &[COOKIE, EXPIRES, RULE],
      fails: false,
      by_get: &[COOKIE, EXPIRES, NO_STORE],
      by_post: &[COOKIE, EXPIRES, NO_STORE],
    },
    Caching {
      adds: &[COOKIE],
      fails: true,
      by_get: &[COOKIE, NO_STORE],
      by_post: &[COOKIE],
    },
    // It says nothing, so it leaves the server's word as it is.
    Caching {
      adds: &["Cache-Control: ,"],
      fails: false,
      by_get: &["Cache-Control: ,", NO_STORE],
      by_post: &["Cache-Control: ,"],
    },
  ];
  for Caching {
    adds,
    fails,
    by_get,
    by_post,
  } in rows
  {
    for (input, media, stated) in [(&get, J, by_get), (&post, G, by_post)] {
      let (mut harness, headers) = waiting(input);
      for line in adds {
        let (name, value) = line.split_once(": ").unwrap();
        assert_eq!(headers.append(name, value), TAKEN);
      }
      if fails {
        harness.fail("slow", "not today");
      } else {
        harness.answer("slow", TestValue::Text("done".to_owned()));
      }
      let output = harness.take_output();
      let (_, body) = output.split_once("\r\n\r\n").unwrap();
      assert_eq!(body.contains("errors"), fails, "{body}");
      assert_eq!(output, json_with("200 OK", stated, media, body));
    }
  }
}

#[test]
fn a_500_keeps_no_rule_for_caches() {
  let get = request("GET /graphql?query=%7Bhello%7D", &[]);
  for (input, adds, stated) in [
    (&get, None, &[NO_BODY, VARY][..]),
    (&get, Some("max-age=60"), &[NO_STORE, NO_BODY, VARY]),
    (
      &post_hello(),
      Some("max-age=60"),
      &[NO_STORE, NO_BODY, VARY],
    ),
  ] {
    let options = Options::new().with_response_bytes_max(NonZeroU32::MIN);
    let mut harness = Harness::new(options);
    if let Some(rule) = adds {
      harness.adds("begin", "Cache-Control", rule);
    }
    harness.feed(input.as_bytes());
    harness.authenticate(who(Class::Operator));
    let expected = reply("500 Internal Server Error", stated, "");
    assert_eq!(harness.take_output(), expected);
  }
}

#[test]
fn a_vary_is_joined() {
  let (mut harness, headers) = writing();
  headers.append("Vary", "Cookie").unwrap();
  headers.append("vary", "Accept-Language").unwrap();
  written(&mut harness);
  let plain = json("200 OK", G, WRITTEN);
  let joined = plain.replacen(VARY, &format!("{VARY}, Cookie, Accept-Language"), 1);
  assert_eq!(harness.take_output(), joined);
}

#[test]
fn a_list_does_not_fill_a_response() {
  let fields: String = (0..10).map(|i| format!("f{i}: hello ")).collect();
  let input = post(&asks_for(&format!("{{ {fields}}}")));
  for (most, room) in [(0, 0), (2, 2), (9, 9)] {
    let mut harness = Harness::new(Options::new().with_max_response_headers(most));
    harness.adds("hello", "Link", "</a>");
    harness.feed(input.as_bytes());
    harness.authenticate(who(Class::Operator));
    let told = harness.told();
    assert_eq!(told[..room], vec![TAKEN; room]);
    assert_eq!(told[room..], vec![FULL; 10 - room]);
    let output = harness.take_output();
    assert!(output.starts_with("HTTP/1.1 200 "), "{output}");
    assert_eq!(output.matches("Link: </a>\r\n").count(), room);
  }
  // `Link: </a>` takes 12 octets with the end of its line.
  let options = Options::new().with_response_header_bytes_max(NonZeroU32::new(35).unwrap());
  let mut harness = Harness::new(options);
  harness.adds("hello", "Link", "</a>");
  harness.feed(input.as_bytes());
  harness.authenticate(who(Class::Operator));
  assert_eq!(harness.told()[..3], [TAKEN, TAKEN, FULL]);
}

/// A header made by chance, which need not be one.
fn header(rng: &mut Rng) -> (String, Vec<u8>) {
  const NAMES: [&str; 13] = [
    "Set-Cookie",
    "X-",
    "a",
    "Z",
    "0",
    "!",
    "~",
    ":",
    " ",
    "\r\n",
    "\n",
    "\0",
    "é",
  ];
  const VALUES: [&[u8]; 16] = [
    b"a",
    b"=",
    b"; ",
    b",",
    b"\"",
    b"\t",
    b" ",
    b"~",
    b"\x80",
    b"\xff",
    b"\r\n",
    b"\r",
    b"\n",
    b"\0",
    b"\x7f",
    b"\r\nContent-Length: 0\r\n\r\n",
  ];
  let count = rng.up_to(3);
  let name = (0..count).map(|_| NAMES[rng.up_to(13) - 1]).collect();
  let count = rng.up_to(4);
  let value = (0..count).map(|_| VALUES[rng.up_to(16) - 1]);
  (name, value.collect::<Vec<_>>().concat())
}

/// Reads `output` as a client does: the headers of the one response in it, and its content.
fn read(output: &[u8]) -> (Vec<(String, Vec<u8>)>, Vec<u8>) {
  let mut client = h1::Connection::<h1::Client, h1::General>::new();
  let target = h1::Target::Origin {
    path_and_query: "/graphql",
  };
  let host: &[(&str, &[u8])] = &[("Host", b"x")];
  let mut sent = [0; 256];
  client
    .open_request("GET", &target, host, h1::BodyPlan::None, &mut sent)
    .unwrap();
  let mut items = client.handle(output);
  let mut headers = Vec::new();
  let mut content = Vec::new();
  loop {
    match items.next().unwrap().expect("the response is whole") {
      h1::Item::Head { view, .. } => {
        let lines = view.headers();
        headers = lines
          .map(|(name, value)| (name.to_owned(), value.to_vec()))
          .collect();
      }
      h1::Item::BodyChunk { data, .. } => content.extend_from_slice(data),
      h1::Item::ExchangeComplete { .. } => break,
      _ => panic!("no response of this server has more"),
    }
  }
  assert_eq!(items.consumed(), output.len(), "more than one response");
  (headers, content)
}

#[test]
fn a_client_reads_what_was_taken_and_nothing_beside_it() {
  let mut taken = 0;
  for seed in 0..64 {
    let mut rng = Rng::new(seed);
    let (mut harness, headers) = writing();
    let mut expected = Vec::new();
    for _ in 0..100 {
      let (name, value) = header(&mut rng);
      if headers.append(&name, &value).is_ok() {
        // The white space around a value is no part of it.
        let value = value.trim_ascii().to_vec();
        expected.push((name, value));
      }
    }
    taken += expected.len();
    written(&mut harness);
    let (lines, content) = read(&harness.take_output_octets());
    // `Date` stands in front, and the type, the length and `Vary` behind.
    assert_eq!(lines[1..lines.len() - 3], expected, "seed {seed}");
    assert_eq!(content, WRITTEN.as_bytes(), "seed {seed}");
  }
  assert!(taken > 500, "{taken} headers are too few to say anything");
}
