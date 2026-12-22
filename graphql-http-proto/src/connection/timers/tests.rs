use core::time::Duration;

use super::{Clock, ClockObservation, Timer, Timers};
use crate::time::{Instant, Now};

fn instant(secs: u64) -> Instant {
  Instant::from_duration(Duration::from_secs(secs))
}

fn now(mono_secs: u64, unix: i64) -> Now {
  Now {
    mono: instant(mono_secs),
    unix,
  }
}

#[test]
fn a_backwards_clock_is_clamped() {
  let start = now(10, 1_700_000_000);
  let mut clock = Clock::new(start);

  assert_eq!(
    clock.observe(now(15, 1_700_000_005)),
    ClockObservation::Forward
  );
  assert_eq!(clock.mono(), instant(15));
  assert_eq!(clock.now().mono, instant(15));
  assert_eq!(clock.unix(), 1_700_000_005);

  // Equal instant is still Forward.
  assert_eq!(
    clock.observe(now(15, 1_700_000_005)),
    ClockObservation::Forward
  );

  // Backwards monotonic reading is reported and clamped to the last instant (15 s).
  assert_eq!(
    clock.observe(now(12, 1_700_000_006)),
    ClockObservation::Backwards
  );
  assert_eq!(clock.mono(), instant(15));
  assert_eq!(clock.now().mono, instant(15));

  // Unreasonable wall-clock seconds (year 1899 and year 10000) are reported while mono advances.
  assert_eq!(
    clock.observe(now(20, -2_208_988_801)),
    ClockObservation::Unreasonable
  );
  assert_eq!(clock.mono(), instant(20));

  assert_eq!(
    clock.observe(now(21, 253_402_300_800)),
    ClockObservation::Unreasonable
  );
  assert_eq!(clock.mono(), instant(21));

  // A fault in each clock is reported by the one call that shows both.
  assert_eq!(
    clock.observe(now(20, 253_402_300_800)),
    ClockObservation::BackwardsAndUnreasonable
  );
  assert_eq!(clock.mono(), instant(21));
}

#[test]
fn no_due_timer_is_left_armed() {
  let mut timers = Timers::new();
  assert_eq!(timers.next(), None);

  timers.arm(Timer::Header, instant(10));
  timers.arm(Timer::BodyIdle, instant(5));
  timers.arm(Timer::Drain, instant(10));
  timers.arm(Timer::Idle, instant(20));

  assert_eq!(timers.next(), Some(instant(5)));
  assert_eq!(timers.assert_no_due(instant(4)), Ok(()));
  assert_eq!(timers.assert_no_due(instant(5)), Err(Timer::BodyIdle));

  let fired: Vec<Timer> = timers.fire_due(instant(10)).collect();
  assert_eq!(fired, [Timer::Header, Timer::BodyIdle, Timer::Drain]);

  // After firing due timers at `now`, no due timer may remain armed.
  assert_eq!(
    timers.assert_no_due(instant(10)),
    Ok(()),
    "a due timer was left armed after fire_due"
  );
  assert_eq!(timers.next(), Some(instant(20)));
  assert_eq!(timers.deadline(Timer::Header), None);
  assert_eq!(timers.deadline(Timer::BodyIdle), None);
  assert_eq!(timers.deadline(Timer::Drain), None);
  assert_eq!(timers.deadline(Timer::Idle), Some(instant(20)));

  let rest: Vec<Timer> = timers.fire_due(instant(20)).collect();
  assert_eq!(rest, [Timer::Idle]);
  assert_eq!(timers.assert_no_due(instant(20)), Ok(()));
  assert_eq!(timers.next(), None);
}

#[test]
fn arm_after_overflow_neither_overflows_nor_fires() {
  let mut timers = Timers::new();
  let near_max = Instant::from_duration(Duration::MAX - Duration::from_secs(1));
  timers.arm_after(Timer::Expiry, near_max, Duration::from_secs(10));
  assert_eq!(timers.deadline(Timer::Expiry), None);
  assert_eq!(timers.next(), None);
  assert!(
    timers
      .fire_due(Instant::from_duration(Duration::MAX))
      .next()
      .is_none()
  );
}

#[test]
fn zero_arms_nothing() {
  let mut timers = Timers::new();
  timers.arm(Timer::Idle, instant(1));
  timers.arm_after(Timer::Idle, instant(0), Duration::ZERO);
  assert_eq!(timers.deadline(Timer::Idle), None);
  assert_eq!(timers.next(), None);
}
