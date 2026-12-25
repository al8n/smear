use core::{
  task::{Context, Poll},
  time::Duration,
};

use futures_util::{FutureExt, task::noop_waker_ref};

use super::shutdown;

const GRACE: Duration = Duration::from_secs(3);

#[test]
fn every_holder_hears_it_once() {
  let mut cx = Context::from_waker(noop_waker_ref());
  let (trigger, mut first) = shutdown();
  let mut second = first.clone();
  assert_eq!(first.poll_unpin(&mut cx), Poll::Pending);
  trigger.trigger(GRACE);
  for holder in [&mut first, &mut second] {
    assert_eq!(holder.poll_unpin(&mut cx), Poll::Ready(GRACE));
    assert_eq!(holder.poll_unpin(&mut cx), Poll::Pending);
  }
}

#[test]
fn a_dropped_trigger_says_nothing() {
  let mut cx = Context::from_waker(noop_waker_ref());
  let (trigger, mut shutdown) = shutdown();
  drop(trigger);
  assert_eq!(shutdown.poll_unpin(&mut cx), Poll::Pending);
  assert_eq!(shutdown.poll_unpin(&mut cx), Poll::Pending);
}
