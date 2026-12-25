//! One connection in the hands of a test.

use core::{
  future::poll_fn,
  sync::atomic::{AtomicUsize, Ordering},
  task::{Context, Poll, Waker},
  time::Duration,
};
use std::{
  sync::{Arc, Mutex, MutexGuard},
  task::Wake,
};

use agnostic_lite::tokio::TokioRuntime;
use graphql_http_proto::{Connection, Event, Options, StaleKind};
use tokio::time::timeout;

use super::{
  app::{Desk, Script},
  pipe::{Near, Pipe},
  schema::{TestApp, schemas},
};
use crate::{ShutdownTrigger, clock::Clock, conn::Conn, shutdown};

/// Counts how often a task was woken.
#[derive(Default)]
struct Wakes(AtomicUsize);

impl Wake for Wakes {
  fn wake(self: Arc<Self>) {
    self.0.fetch_add(1, Ordering::Relaxed);
  }
}

/// A connection whose wire takes any write.
pub(crate) type Rig = RigOf<{ usize::MAX }>;

pub(crate) struct RigOf<const MAX: usize> {
  conn: Conn<TestApp, Script, Near<MAX>, TokioRuntime>,
  desk: Arc<Mutex<Desk>>,
  pipe: Arc<Mutex<Pipe>>,
  /// Dropped, it tells the loop nothing.
  pub(crate) trigger: Option<ShutdownTrigger>,
  wakes: Arc<Wakes>,
}

impl<const MAX: usize> RigOf<MAX> {
  /// A connection that is served under `options`.
  pub(crate) fn new(options: Options) -> Self {
    let clock = Clock::new();
    let machine = Connection::new(Arc::new(options), schemas(), clock.now());
    Self::of(machine, clock)
  }

  /// A connection that is refused.
  pub(crate) fn refusing(options: Arc<Options>) -> Self {
    let clock = Clock::new();
    Self::of(Connection::refusing(options, clock.now()), clock)
  }

  fn of(machine: Connection<TestApp>, clock: Clock<TokioRuntime>) -> Self {
    let (script, desk) = Script::new();
    let (near, pipe) = Near::new();
    let (trigger, shutdown) = shutdown();
    Self {
      conn: Conn::new(machine, script, near, clock, shutdown),
      desk,
      pipe,
      trigger: Some(trigger),
      wakes: Arc::default(),
    }
  }

  pub(crate) fn desk(&self) -> MutexGuard<'_, Desk> {
    self.desk.lock().unwrap()
  }

  pub(crate) fn pipe(&self) -> MutexGuard<'_, Pipe> {
    self.pipe.lock().unwrap()
  }

  /// Tells the loop to stop, `ms` after which nothing runs.
  pub(crate) fn shut_down(&mut self, ms: u64) {
    let trigger = self.trigger.take().expect("it was told once");
    trigger.trigger(Duration::from_millis(ms));
  }

  /// Polls the task once. Answers whether the connection is over.
  pub(crate) fn poll(&mut self) -> bool {
    let waker = Waker::from(Arc::clone(&self.wakes));
    self.conn.poll(&mut Context::from_waker(&waker)).is_ready()
  }

  /// Polls the task until `count` fields were asked for, while the time stands still.
  pub(crate) fn poll_to(&mut self, count: usize) {
    for _ in 0..10_000 {
      if self.desk().fields >= count {
        return;
      }
      assert!(!self.poll(), "it is over");
    }
    panic!("{count} fields were not asked for");
  }

  /// How often the task was woken since this was asked last. A task that wakes itself in a poll
  /// counts.
  pub(crate) fn woken(&self) -> usize {
    self.wakes.0.swap(0, Ordering::Relaxed)
  }

  /// Runs the task for `ms` at most. Answers whether the connection is over.
  pub(crate) async fn run(&mut self, ms: u64) -> bool {
    let task = poll_fn(|cx| -> Poll<()> { self.conn.poll(cx) });
    let is_over = timeout(Duration::from_millis(ms), task).await.is_ok();
    let is_mistake =
      |event: &Event| matches!(event, Event::Stale { what, .. } if *what == StaleKind::Contract);
    let is_sound = !self.desk().events.iter().any(is_mistake);
    assert!(is_sound, "the loop told the machine what cannot be");
    is_over
  }
}
