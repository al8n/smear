use core::time::Duration;

use super::{AllowedOrigins, CorsError, CorsPolicy, HeaderName, Origin, OriginError};

#[test]
fn any_with_credentials_is_refused() {
  assert_eq!(
    CorsPolicy::new(AllowedOrigins::Any, true),
    Err(CorsError::AnyWithCredentials)
  );
  assert!(CorsPolicy::new(AllowedOrigins::Any, false).is_ok());

  let origin = Origin::new("https://app.example").unwrap();
  assert!(CorsPolicy::new(AllowedOrigins::list(vec![origin]), true).is_ok());
}

/// Catches a list that admits `null` unasked, a setter that only ever sets, and one that makes
/// something else of `Any`.
#[test]
fn a_list_admits_null_only_when_it_is_told_to() {
  let list = || AllowedOrigins::list(vec![Origin::new("https://app.example").unwrap()]);
  let stated = |null| AllowedOrigins::List {
    origins: vec![Origin::new("https://app.example").unwrap()],
    null,
  };
  assert_eq!(list(), stated(false));
  assert_eq!(list().with_null(true), stated(true));
  assert_eq!(list().with_null(true).with_null(false), stated(false));
  assert_eq!(AllowedOrigins::Any.with_null(false), AllowedOrigins::Any);
}

#[test]
fn null_with_credentials_is_refused() {
  let listing_null =
    || AllowedOrigins::list(vec![Origin::new("https://app.example").unwrap()]).with_null(true);
  assert_eq!(
    CorsPolicy::new(listing_null(), true),
    Err(CorsError::NullWithCredentials)
  );

  let policy = CorsPolicy::new(listing_null(), false).unwrap();
  assert_eq!(policy.allowed_origins(), &listing_null());
}

#[test]
fn cors_defaults_are_the_expected_values() {
  let policy = CorsPolicy::default();
  assert_eq!(
    policy.allowed_origins(),
    &AllowedOrigins::List {
      origins: Vec::new(),
      null: false,
    }
  );
  assert!(!policy.allow_credentials());
  assert_eq!(policy.max_age(), Duration::from_secs(600));

  let allowed: Vec<&str> = policy
    .allowed_headers()
    .iter()
    .map(HeaderName::as_str)
    .collect();
  assert_eq!(
    allowed,
    [
      "Content-Type",
      "Authorization",
      "GraphQL-Require-Preflight",
      "Apollo-Require-Preflight",
      "X-Apollo-Operation-Name",
    ]
  );

  let expose_graphql: Vec<&str> = policy
    .expose_graphql()
    .iter()
    .map(HeaderName::as_str)
    .collect();
  assert_eq!(expose_graphql, ["Retry-After", "WWW-Authenticate"]);

  let expose_downloads: Vec<&str> = policy
    .expose_downloads()
    .iter()
    .map(HeaderName::as_str)
    .collect();
  assert_eq!(
    expose_downloads,
    [
      "Content-Length",
      "Content-Range",
      "Accept-Ranges",
      "ETag",
      "Last-Modified",
      "Content-Disposition",
    ]
  );

  for header in policy
    .allowed_headers()
    .iter()
    .chain(policy.expose_graphql())
    .chain(policy.expose_downloads())
  {
    assert!(
      HeaderName::new(header.as_str()).is_ok(),
      "default header `{}` must pass HeaderName::new",
      header.as_str()
    );
  }
}

#[test]
fn origins_are_validated_at_construction() {
  for good in [
    "https://example.com",
    "http://localhost:8080",
    "https://[::1]:8443",
    "https://sub.example.com",
    "app://desktop.local",
  ] {
    let origin = Origin::new(good).unwrap_or_else(|e| panic!("expected `{good}` accepted: {e}"));
    assert_eq!(origin.as_str(), good);
  }

  for bad in [
    "",
    "null",
    "*",
    "example.com",
    "https://example.com/",
    "https://example.com/graphql",
    "https://example.com?a=1",
    "https://example.com#frag",
    "https://user@example.com",
    "https://example.com:",
    "https://example.com:99999",
    "1http://example.com",
    "https://example.com\r\nX-Injected: 1",
    "https://example.com ",
  ] {
    assert!(Origin::new(bad).is_err(), "expected `{bad}` refused");
  }
}

#[test]
fn origins_are_stored_as_a_browser_spells_them() {
  for (given, stored) in [
    ("https://Example.com", "https://example.com"),
    ("https://example.com:443", "https://example.com"),
    ("https://example.com:0443", "https://example.com"),
    ("HTTP://example.com:80", "http://example.com"),
    ("https://example.com:80", "https://example.com:80"),
    ("http://localhost:08080", "http://localhost:8080"),
    ("https://[2001:DB8::1]:443", "https://[2001:db8::1]"),
    ("https://[::1]", "https://[::1]"),
    ("app://Desktop.local:443", "app://desktop.local:443"),
  ] {
    let origin = Origin::new(given).unwrap_or_else(|e| panic!("expected `{given}` accepted: {e}"));
    assert_eq!(origin.as_str(), stored, "for `{given}`");
    assert_eq!(origin, Origin::new(stored).unwrap());
  }

  assert_eq!(
    Origin::new("https://ex%61mple.com"),
    Err(OriginError::PercentEncodedHost)
  );
}

#[test]
fn header_names_follow_rfc_9110_token() {
  let a = HeaderName::new("Content-Type").unwrap();
  let b = HeaderName::new("content-type").unwrap();
  assert_eq!(a, b);
  assert_eq!(a.as_str(), "Content-Type");
  assert_eq!(b.as_str(), "content-type");

  for bad in ["", "X Bad", "X:Bad", "X\r\nBad", "X/Bad", "héader"] {
    assert!(HeaderName::new(bad).is_err(), "expected `{bad}` refused");
  }
}

#[test]
fn explicit_origins_never_expose_any() {
  let any = CorsPolicy::new(AllowedOrigins::Any, false).unwrap();
  assert!(any.explicit_origins().is_empty());

  let origin = Origin::new("https://a.example").unwrap();
  let list = CorsPolicy::new(
    AllowedOrigins::list(vec![origin.clone()]).with_null(true),
    false,
  )
  .unwrap();
  assert_eq!(list.explicit_origins(), &[origin]);
}
