//! What every target asserts, and what an input reached.

use std::sync::atomic::{AtomicU64, Ordering};

use crate::harness::{Harness, Seen};

/// How far one input came.
#[derive(Clone, Copy, Debug, Default)]
pub struct Reach {
  /// Something was written.
  pub answered: bool,
  /// A field of a mutation waited for its value.
  pub mutation: bool,
  /// A subscription asked for its source.
  pub subscription: bool,
  /// An upload was replayed from its spool.
  pub replay: bool,
  /// A download was written by way of a splice point.
  pub splice: bool,
}

impl Reach {
  /// Adds what the harness shows now.
  pub(crate) fn see(&mut self, harness: &Harness) {
    self.answered |= !harness.output().is_empty();
    self.subscription |= harness.sourced() > 0;
    self.splice |= harness.spliced() > 0;
    let mut keys = harness.waiting_keys().into_iter();
    self.mutation |=
      keys.any(|key| matches!(key, "write" | "a" | "b" | "upload" | "uploads" | "two"));
    let mut actions = harness.actions().iter();
    self.replay |= actions.any(|seen| matches!(seen, Seen::UploadReplay { .. }));
  }
}

/// The inputs one target has run, and how many of them reached each thing.
pub(crate) struct Tally {
  name: &'static str,
  runs: AtomicU64,
  answered: AtomicU64,
  mutations: AtomicU64,
  subscriptions: AtomicU64,
  replays: AtomicU64,
  splices: AtomicU64,
}

impl Tally {
  pub(crate) const fn new(name: &'static str) -> Self {
    Self {
      name,
      runs: AtomicU64::new(0),
      answered: AtomicU64::new(0),
      mutations: AtomicU64::new(0),
      subscriptions: AtomicU64::new(0),
      replays: AtomicU64::new(0),
      splices: AtomicU64::new(0),
    }
  }

  /// Counts one input, and prints the counts at every power of two.
  pub(crate) fn count(&self, reach: Reach) {
    let add = |counter: &AtomicU64, holds: bool| {
      counter.fetch_add(u64::from(holds), Ordering::Relaxed);
    };
    add(&self.answered, reach.answered);
    add(&self.mutations, reach.mutation);
    add(&self.subscriptions, reach.subscription);
    add(&self.replays, reach.replay);
    add(&self.splices, reach.splice);
    let runs = self.runs.fetch_add(1, Ordering::Relaxed) + 1;
    if runs.is_power_of_two() && runs >= 1_024 {
      let read = |counter: &AtomicU64| counter.load(Ordering::Relaxed);
      eprintln!(
        "{}: {runs} inputs, {} answered, {} began a mutation, {} subscribed, {} replayed, {} \
         spliced",
        self.name,
        read(&self.answered),
        read(&self.mutations),
        read(&self.subscriptions),
        read(&self.replays),
        read(&self.splices),
      );
    }
  }
}

/// What outlives its client has a time: once the transport is over, a connection that is not
/// finished names an instant.
pub(crate) fn assert_timed(harness: &Harness) {
  if harness.is_transport_over() && !harness.finished() {
    assert!(
      harness.next_timeout().is_some(),
      "the transport is over, something still runs, and no time bounds it"
    );
  }
}

/// Ends a connection, however it stands, and checks that everything opened is closed.
pub(crate) fn end(harness: &mut Harness) {
  if !harness.is_transport_over() {
    harness.reset();
  }
  harness.shutdown(0);
  assert!(
    harness.finished(),
    "a shutdown with no grace left something running"
  );
  assert_eq!(
    harness.next_timeout(),
    None,
    "a connection that is finished still waits for a time"
  );

  let actions = harness.actions();
  for part in harness.spool_parts() {
    let of_part = |wanted: fn(&Seen) -> Option<graphql_http_proto::PartId>| {
      actions
        .iter()
        .filter(|seen| wanted(seen) == Some(part))
        .count()
    };
    let opens = of_part(|seen| match seen {
      Seen::SpoolOpen { part } => Some(*part),
      _ => None,
    });
    let discards = of_part(|seen| match seen {
      Seen::SpoolDiscard { part } => Some(*part),
      _ => None,
    });
    assert_eq!(
      (opens, discards),
      (1, 1),
      "the spool of {part:?}: opens and discards"
    );
  }
  assert_eq!(harness.open_files(), 0, "a download was left open");

  let ended = harness.ended();
  for (index, (op, _)) in ended.iter().enumerate() {
    let again = ended.iter().skip(index + 1).any(|(other, _)| other == op);
    assert!(!again, "{op:?} ended twice");
  }
  for op in harness.ran() {
    assert!(
      ended.iter().any(|(other, _)| other == op),
      "{op:?} ran and never ended"
    );
  }
  assert_eq!(
    harness.unsettled_uploads(),
    [],
    "uploads that started were told of no end"
  );
}
