//! The headers that a resolver adds to its response.

use graphql_http_proto::Options;

use super::{
  post, post_with,
  schema::TestValue,
  site::{Client, Site, pass},
};
use crate::ResponseHeaderError;

const LOGIN: &str = "mutation { login }";

/// A client whose login waits until its password is looked at.
async fn signing_in() -> (Site, Client) {
  let site = Site::with(Options::new());
  let client = site.enter();
  client.send(&post(LOGIN));
  pass(5).await;
  assert!(site.office.is_waiting("login"));
  (site, client)
}

/// The password is right.
async fn passes(site: &Site) {
  let name = TestValue::Text("ada".to_owned());
  site.office.answer("login", name);
  pass(5).await;
}

#[tokio::test(start_paused = true)]
async fn a_login_sets_its_cookie() {
  let (site, client) = signing_in().await;
  passes(&site).await;
  let text = client.text();
  let cookie = "\r\nSet-Cookie: session=1; HttpOnly\r\n";
  assert!(text.contains(cookie), "{text}");
  assert!(text.ends_with(r#"{"data":{"login":"ada"}}"#), "{text}");
  assert_eq!(site.office.book().sessions, 1);

  // The application still has the handle, which adds to no other response of the connection.
  client.send(&post("{ slow }"));
  pass(5).await;
  let late = site.office.book().headers[0].append("Set-Cookie", "session=2");
  assert_eq!(late, Err(ResponseHeaderError::TooLate));
  let done = TestValue::Text("done".to_owned());
  site.office.answer("slow", done);
  pass(5).await;
  let text = client.text();
  assert!(text.ends_with(r#"{"data":{"slow":"done"}}"#), "{text}");
  assert_eq!(text.matches("Set-Cookie").count(), 1, "{text}");
}

#[tokio::test(start_paused = true)]
async fn a_client_that_has_gone_is_not_signed_in() {
  let (site, client) = signing_in().await;
  client.pipe().reset();
  pass(5).await;
  // The mutation has begun, so it runs on. Its cookie is refused, and no session is stored.
  assert!(site.office.is_waiting("login"));
  passes(&site).await;
  assert_eq!(site.closed(), 1);
  assert_eq!(site.office.book().sessions, 0);
}

#[tokio::test(start_paused = true)]
async fn a_login_over_a_stream_is_refused_at_once() {
  let site = Site::with(Options::new());
  let client = site.enter();
  client.send(&post_with(LOGIN, "Accept: text/event-stream\r\n"));
  pass(5).await;
  assert!(!site.office.is_waiting("login"));
  let text = client.text();
  assert!(text.contains(r#""data":{"login":null}"#), "{text}");
  assert!(!text.contains("Set-Cookie"), "{text}");
}
