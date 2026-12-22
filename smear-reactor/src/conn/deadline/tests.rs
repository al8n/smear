use core::{
  task::{Context, Poll},
  time::Duration,
};
use std::sync::Arc;

use agnostic_lite::tokio::TokioRuntime;
use futures_util::task::noop_waker_ref;
use graphql_http_proto::{Connection, Instant, Now, Options, TransportState};

use super::{Alarm, Sleeper, keep};
use crate::{
  clock::Clock,
  tests::schema::{TestApp, schemas},
};

fn at(ms: u64) -> Now {
  Now {
    mono: Instant::from_duration(Duration::from_millis(ms)),
    unix: 1_700_000_000,
  }
}

/// An alarm that goes off whatever it is asked for, as one does whose time comes between two
/// readings of the clock.
struct Fired;

impl Alarm for Fired {
  fn poll_until(&mut self, _: &mut Context<'_>, at: Option<Instant>) -> Poll<()> {
    assert!(at.is_some());
    Poll::Ready(())
  }
}

#[test]
fn a_sleep_that_fires_in_the_pass_is_not_lost() {
  let mut machine: Connection<TestApp> =
    Connection::new(Arc::new(Options::new()), schemas(), at(0));
  // The pass began 1 ms before the idle deadline.
  machine.handle_timeout(at(59_999));
  assert_eq!(machine.transport(), TransportState::Open);
  let mut cx = Context::from_waker(noop_waker_ref());
  let was_ready = keep(&mut machine, &mut Fired, || at(60_000), &mut cx);
  assert!(was_ready);
  assert_eq!(machine.transport(), TransportState::Closed);
}

#[tokio::test(start_paused = true)]
async fn it_is_set_again_once_it_has_fired() {
  let mut cx = Context::from_waker(noop_waker_ref());
  let mut sleeper = Sleeper::<TokioRuntime>::new(Clock::new());
  let five = Some(at(5).mono);
  assert!(sleeper.poll_until(&mut cx, five).is_pending());
  tokio::time::advance(Duration::from_millis(5)).await;
  assert!(sleeper.poll_until(&mut cx, five).is_ready());
  // The machine named an instant that has passed.
  assert!(sleeper.poll_until(&mut cx, five).is_ready());
  assert!(sleeper.poll_until(&mut cx, Some(at(9).mono)).is_pending());
}

#[tokio::test(start_paused = true)]
async fn nothing_sleeps_for_what_no_clock_can_say() {
  let mut cx = Context::from_waker(noop_waker_ref());
  let mut sleeper = Sleeper::<TokioRuntime>::new(Clock::new());
  assert!(sleeper.poll_until(&mut cx, Some(at(5).mono)).is_pending());
  let never = Instant::from_duration(Duration::MAX);
  for wait in [Some(never), None] {
    assert!(sleeper.poll_until(&mut cx, wait).is_pending());
  }
  // Nor is what it waited for before forgotten, or waited for from anew.
  tokio::time::advance(Duration::from_millis(5)).await;
  assert!(sleeper.poll_until(&mut cx, None).is_pending());
  assert!(sleeper.poll_until(&mut cx, Some(at(5).mono)).is_ready());
}
