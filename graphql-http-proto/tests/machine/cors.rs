//! What a browser is told, and who may ask.

use graphql_http_proto::{AllowedOrigins, CorsPolicy, Options, Origin, TransportState};

use crate::reply::{ACCEPT, NO_BODY, VARY, answers, reply, request};

const HTML: &str = "Accept: text/html";
const APP: &str = "Origin: https://app.example";
const EVIL: &str = "Origin: https://evil.example";
const ALLOW_APP: &str = "Access-Control-Allow-Origin: https://app.example";
const VARY_PREFLIGHT: &str =
  "Vary: Origin, Access-Control-Request-Method, Access-Control-Request-Headers";
const EXPOSE: &str = "Access-Control-Expose-Headers: Retry-After, WWW-Authenticate";
const POST: &str = "Access-Control-Request-Method: POST";
const CONTENT_TYPE: &str = "Access-Control-Request-Headers: content-type";

fn listed(null: bool, credentials: bool) -> Options {
  let origins = vec![Origin::new("https://app.example").unwrap()];
  let origins = AllowedOrigins::list(origins).with_null(null);
  Options::new().with_cors(CorsPolicy::new(origins, credentials).unwrap())
}

fn app() -> Options {
  listed(false, false)
}

fn any() -> Options {
  Options::new().with_cors(CorsPolicy::new(AllowedOrigins::Any, false).unwrap())
}

fn open(options: impl Fn() -> Options, request: impl AsRef<[u8]>, expected: &str) {
  answers(options, request, expected, TransportState::Open);
}

/// The answer to a preflight that is allowed, for a response that names `origin`.
fn allowed(origin: &str) -> String {
  reply(
    "204 No Content",
    &[
      VARY_PREFLIGHT,
      origin,
      "Access-Control-Allow-Methods: GET, POST",
      "Access-Control-Allow-Headers: content-type",
      "Access-Control-Max-Age: 600",
    ],
    "",
  )
}

/// The 406 with the `Access-Control-*` fields `cors`.
fn not_acceptable(cors: &[&str]) -> String {
  let mut fields = vec![ACCEPT, NO_BODY, VARY];
  fields.extend(cors);
  reply("406 Not Acceptable", &fields, "")
}

#[test]
fn a_preflight_is_answered() {
  open(
    app,
    request("OPTIONS /graphql", &[APP, POST, CONTENT_TYPE]),
    &allowed(ALLOW_APP),
  );
}

#[test]
fn a_preflight_is_refused() {
  let rows: [&[&str]; 4] = [
    &[APP, "Access-Control-Request-Method: PUT", CONTENT_TYPE],
    &[APP, POST, "Access-Control-Request-Headers: x-other"],
    &[APP, POST, "Access-Control-Request-Headers: content type"],
    &[EVIL, POST, CONTENT_TYPE],
  ];
  for fields in rows {
    open(
      app,
      request("OPTIONS /graphql", fields),
      &reply("403 Forbidden", &[NO_BODY, VARY_PREFLIGHT], ""),
    );
  }
}

#[test]
fn any_is_a_star() {
  open(
    any,
    request("OPTIONS /graphql", &[APP, POST, CONTENT_TYPE]),
    &allowed("Access-Control-Allow-Origin: *"),
  );
}

/// A GET whose `Origin` is the octet `0xff`, which no text holds.
fn from_no_text() -> Vec<u8> {
  let mut octets = b"GET /graphql HTTP/1.1\r\nHost: x\r\nAccept: text/html\r\nOrigin: ".to_vec();
  octets.push(0xff);
  octets.extend_from_slice(b"\r\n\r\n");
  octets
}

#[test]
fn an_origin_that_is_not_allowed_is_403() {
  let path = request("GET /graphql", &[HTML, "Origin: https://app.example/path"]);
  let rows = [
    request("GET /graphql", &[HTML, EVIL]).into_bytes(),
    request("GET /graphql", &[HTML, APP, APP]).into_bytes(),
    path.clone().into_bytes(),
    from_no_text(),
  ];
  for octets in rows {
    open(app, octets, &reply("403 Forbidden", &[NO_BODY, VARY], ""));
  }
  for octets in [path.into_bytes(), from_no_text()] {
    open(
      any,
      octets,
      &not_acceptable(&["Access-Control-Allow-Origin: *", EXPOSE]),
    );
  }
}

#[test]
fn null_needs_its_flag() {
  let request = request("GET /graphql", &[HTML, "Origin: null"]);
  open(app, &request, &reply("403 Forbidden", &[NO_BODY, VARY], ""));
  open(
    || listed(true, false),
    &request,
    &not_acceptable(&["Access-Control-Allow-Origin: null", EXPOSE]),
  );
}

#[test]
fn an_error_is_readable_across_origins() {
  let request = request("GET /graphql", &[HTML, APP]);
  open(app, &request, &not_acceptable(&[ALLOW_APP, EXPOSE]));
  open(
    || listed(false, true),
    &request,
    &not_acceptable(&[ALLOW_APP, "Access-Control-Allow-Credentials: true", EXPOSE]),
  );
}

#[test]
fn an_origin_is_compared_in_its_canonical_form() {
  open(
    app,
    request("GET /graphql", &[HTML, "Origin: https://APP.example:443"]),
    &not_acceptable(&[
      "Access-Control-Allow-Origin: https://APP.example:443",
      EXPOSE,
    ]),
  );
}
