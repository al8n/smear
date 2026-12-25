use core::time::Duration;
use std::time::UNIX_EPOCH;

use agnostic_lite::tokio::TokioRuntime;
use graphql_http_proto::Instant;

use super::{Clock, unix};

#[test]
fn a_wall_clock_before_1970_is_negative() {
  assert_eq!(unix(UNIX_EPOCH), 0);
  assert_eq!(unix(UNIX_EPOCH + Duration::from_millis(1_999)), 1);
  assert_eq!(unix(UNIX_EPOCH - Duration::from_secs(3)), -3);
  assert_eq!(unix(UNIX_EPOCH - Duration::from_millis(1)), -1);
}

#[tokio::test(start_paused = true)]
async fn the_origin_is_where_it_was_made() {
  let clock = Clock::<TokioRuntime>::new();
  assert_eq!(clock.now().mono, Instant::default());
  tokio::time::advance(Duration::from_millis(5)).await;
  let five = Instant::from_duration(Duration::from_millis(5));
  assert_eq!(clock.now().mono, five);
  assert_eq!(clock.at(five), Some(tokio::time::Instant::now()));
}

#[tokio::test]
async fn a_deadline_no_clock_can_say() {
  let clock = Clock::<TokioRuntime>::new();
  assert_eq!(clock.at(Instant::from_duration(Duration::MAX)), None);
}
