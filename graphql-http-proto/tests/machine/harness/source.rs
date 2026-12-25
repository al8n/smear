//! The sources of subscriptions, by script.

use std::collections::VecDeque;

use graphql_proto::session::{FieldError, OpId, SourceEnd};

use super::{Harness, Seen};
use crate::app::{Source, SourceStep, TestValue};

impl Harness {
  /// The next subscription to `field` has a source that opens at once, and gives one of `steps`
  /// each time it is asked. After the last it stays open and gives nothing.
  pub fn source(&mut self, field: &str, steps: impl IntoIterator<Item = SourceStep>) {
    self.add_source(field, None, steps.into_iter().collect());
  }

  /// The next subscription to `field` has a source that does not open.
  pub fn no_source(&mut self, field: &str, refusal: &'static str) {
    self.add_source(field, Some(refusal), VecDeque::new());
  }

  fn add_source(
    &mut self,
    field: &str,
    refusal: Option<&'static str>,
    steps: VecDeque<SourceStep>,
  ) {
    self.handler.sources.push(Source {
      field: field.to_owned(),
      op: None,
      refusal,
      steps,
    });
  }

  /// The source of `op` gives `value`, whether it was asked or not.
  pub fn give(&mut self, op: OpId, value: TestValue) {
    self.call(|connection, now| connection.handle_source_event(now, op, value));
    self.run();
  }

  /// The operations whose source was ever asked for an event, by the order of the first time.
  pub fn asked_sources(&self) -> Vec<OpId> {
    let mut ops = Vec::new();
    for seen in &self.seen {
      if let Seen::SourceDemand { op } = *seen
        && !ops.contains(&op)
      {
        ops.push(op);
      }
    }
    ops
  }

  /// Gives the oldest demand what its source has for it. Answers whether there was anything.
  pub(super) fn serve_source(&mut self) -> bool {
    while let Some(op) = self.demanded.pop_front() {
      let mut sources = self.handler.sources.iter_mut();
      let source = sources.find(|source| source.op == Some(op));
      let Some(step) = source.and_then(|source| source.steps.pop_front()) else {
        continue;
      };
      self.call(|connection, now| match step {
        SourceStep::Value(value) => connection.handle_source_event(now, op, value),
        SourceStep::End => connection.handle_source_ended(now, op, SourceEnd::Complete),
        SourceStep::Fail(message) => {
          let end = SourceEnd::Error(FieldError::new(message));
          connection.handle_source_ended(now, op, end);
        }
      });
      return true;
    }
    false
  }
}

/// Events with the numbers `values`.
pub fn ticks(values: &[i32]) -> impl Iterator<Item = SourceStep> {
  let values = values.to_vec();
  values
    .into_iter()
    .map(|n| SourceStep::Value(TestValue::Int(n)))
}
