use core::time::Duration;

use ::fulmar::proto::websocket::time::Instant as WebSocketInstant;

use super::{Instant, Now};

#[test]
fn instant_math_is_checked() {
  let last = Instant::from_duration(Duration::MAX);
  assert_eq!(last.checked_add_duration(Duration::from_nanos(1)), None);
  assert_eq!(last.checked_add_duration(Duration::ZERO), Some(last));

  let a = Instant::from_duration(Duration::from_millis(1_000));
  let b = a.checked_add_duration(Duration::from_millis(500)).unwrap();
  assert_eq!(b.as_duration(), Duration::from_millis(1_500));
  assert_eq!(
    b.checked_duration_since(a),
    Some(Duration::from_millis(500))
  );
  assert_eq!(a.checked_duration_since(b), None);
  assert_eq!(a.checked_duration_since(a), Some(Duration::ZERO));
}

#[test]
fn the_default_is_the_origin() {
  assert_eq!(Instant::default().as_duration(), Duration::ZERO);
  assert!(Instant::default() < Instant::from_duration(Duration::from_nanos(1)));
}

#[test]
fn the_websocket_trait_answers_what_the_inherent_methods_answer() {
  fn through_the_trait<I: WebSocketInstant>(at: I, by: Duration) -> (Option<I>, Option<Duration>) {
    (at.checked_add_duration(by), at.checked_duration_since(at))
  }

  let at = Instant::from_duration(Duration::from_secs(7));
  let (sum, since) = through_the_trait(at, Duration::from_secs(1));
  assert_eq!(sum, at.checked_add_duration(Duration::from_secs(1)));
  assert_eq!(since, Some(Duration::ZERO));

  let (overflow, _) = through_the_trait(
    Instant::from_duration(Duration::MAX),
    Duration::from_nanos(1),
  );
  assert_eq!(overflow, None);
}

#[test]
fn now_carries_both_clocks() {
  let now = Now {
    mono: Instant::from_duration(Duration::from_secs(3)),
    unix: 1_765_000_000,
  };
  let copy = now;
  assert_eq!(copy.mono, now.mono);
  assert_eq!(copy.unix, 1_765_000_000);
}
