//! What a lowering refuses, each mistake said once for a place and a code.

use std::{collections::BTreeSet, format};

use tokora::{SimpleSpan, diagnostic::Location};

use crate::graphqlx::{
  code::DiagnosticKind,
  diagnostic::{Collector, Diagnostic, DiagnosticBuilder, Diagnostics},
};

/// Where a report stands and its code, by which it is said once: many instantiations may repeat one
/// mistake.
#[derive(Clone, Copy, PartialEq, Eq, PartialOrd, Ord)]
struct Said {
  /// Its source.
  source: u32,
  /// Where its span starts.
  start: usize,
  /// Where its span ends.
  end: usize,
  /// Its code.
  kind: DiagnosticKind,
}

/// The reports of one lowering.
pub(super) struct Reports {
  /// Those kept.
  kept: Collector,
  /// Which were said.
  said: BTreeSet<Said>,
}

impl Reports {
  /// None yet, of which `ceiling` are kept.
  pub(super) fn new(ceiling: usize) -> Self {
    Self {
      kept: Collector::new(ceiling),
      said: BTreeSet::new(),
    }
  }

  /// A report of `kind` at `at`; `None` when one was said there. It is asked for before the text is
  /// written, which may be long and is then written once.
  pub(super) fn start(&mut self, kind: DiagnosticKind, at: Location) -> Option<DiagnosticBuilder> {
    let new = at.span().is_none_or(|span: SimpleSpan| {
      self.said.insert(Said {
        source: at.source(),
        start: span.start(),
        end: span.end(),
        kind,
      })
    });
    new.then(|| {
      Diagnostic::builder(kind.code(), at)
        .severity(kind.severity())
        .primary_label(kind.title())
    })
  }

  /// Keeps `report`.
  pub(super) fn keep(&mut self, report: DiagnosticBuilder) {
    self.kept.report(report.build());
  }

  /// Says that the text of a schema is longer than `max` octets, at the type being written.
  pub(super) fn full(&mut self, at: Location, max: u32) {
    let Some(report) = self.start(DiagnosticKind::ResourceLimit, at) else {
      return;
    };
    self.keep(
      report
        .message(format!(
          "the text of the schema is longer than `Lowering::with_max_text_bytes`, {max}, admits"
        ))
        .help(
          "raise the bound with `Lowering::with_max_text_bytes`, or leave members out with \
           `Lowering::without`",
        ),
    );
  }

  /// Says that the budget of `max` rows is passed, at the occurrence being followed.
  pub(super) fn passed(&mut self, at: Location, max: u32) {
    let Some(report) = self.start(DiagnosticKind::ResourceLimit, at) else {
      return;
    };
    self.keep(
      report
        .message(format!(
          "the lowering makes more rows than `Lowering::with_max_rows`, {max}, admits"
        ))
        .help(
          "raise the bound with `Lowering::with_max_rows`, or leave members out with \
           `Lowering::without`",
        ),
    );
  }

  /// Every report kept.
  pub(super) fn into_list(self) -> Diagnostics {
    self.kept.finish()
  }

  /// `Err` with the reports, when there is one.
  pub(super) fn finish(self) -> Result<(), Diagnostics> {
    let reports = self.kept.finish();
    if reports.has_errors() {
      Err(reports)
    } else {
      Ok(())
    }
  }
}
