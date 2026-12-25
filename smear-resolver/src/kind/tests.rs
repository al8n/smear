use std::{
  rc::Rc,
  thread::{self, ThreadId},
};

use crate::{
  Boxed, Kind, Local, Shared, pin,
  testing::{block_on, step_back},
};

async fn thread_after(steps: usize) -> ThreadId {
  step_back(steps).await;
  thread::current().id()
}

/// What wants a box says of which kind it is.
fn run<T, K: Kind>(boxed: Boxed<'_, T, K>, _: K) -> T {
  block_on(boxed)
}

#[test]
fn a_future_of_a_shared_program_goes_to_another_thread() {
  let boxed: Boxed<'_, _> = pin(thread_after(2));
  let there = thread::spawn(move || block_on(boxed)).join().unwrap();
  assert_ne!(there, thread::current().id());
}

#[test]
fn a_future_of_a_local_program_may_have_an_rc() {
  let count = Rc::new(5);
  let borrowed = &count;
  let doubled = pin(async move {
    let kept = Rc::clone(borrowed);
    step_back(1).await;
    *kept * 2
  });
  assert_eq!(run(doubled, Local), 10);
  assert_eq!(Rc::strong_count(&count), 1);
}

#[test]
fn a_box_borrows_as_long_as_its_future() {
  let name = String::from("tea");
  let length = pin(async { name.len() });
  assert_eq!(format!("{length:?}"), "Boxed { .. }");
  assert_eq!(run(length, Shared), 3);
}
