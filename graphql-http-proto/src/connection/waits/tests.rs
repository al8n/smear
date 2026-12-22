use core::{num::NonZeroU32, time::Duration};

use super::{Bound, keeps_up};
use crate::Instant;

#[test]
fn a_window_asks_for_the_rate_and_no_more() {
  let rate = NonZeroU32::new(1_024).unwrap();
  assert!(keeps_up(30_720, rate, 30_000));
  assert!(!keeps_up(30_719, rate, 30_000));
  assert!(keeps_up(u64::MAX, rate, 30_000));
  assert!(!keeps_up(u64::MAX, NonZeroU32::MAX, u128::MAX));
}

#[test]
fn a_bound_is_at_once_at_an_instant_or_never() {
  let now = Instant::from_duration(Duration::from_secs(1));
  let second = Duration::from_secs(1);
  assert_eq!(Bound::after(Duration::ZERO, now), Bound::AtOnce);
  assert_eq!(
    Bound::after(second, now),
    Bound::At(Instant::from_duration(second * 2))
  );
  assert_eq!(Bound::after(Duration::MAX, now), Bound::Never);
}
