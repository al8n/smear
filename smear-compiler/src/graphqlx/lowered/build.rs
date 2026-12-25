//! The lowered schema, built of its text by GraphQL's own builder, so that every rule of GraphQL
//! judges every result; and what it refuses, said at the GraphQLx source.

use std::{collections::BTreeSet, format};

use smear_parser::graphql::{
  GraphQL,
  ast::TypeSystemDocument,
  error::{GraphqlError, GraphqlErrors},
  syntactic::{GraphqlLexer, type_system_document},
};
use tokora::{
  Parse as _, Parser, SimpleSpan,
  diagnostic::{Diagnose, Location},
};

use crate::{
  graphqlx::{
    code::DiagnosticKind,
    diagnostic::{Collector, Diagnostic, Diagnostics},
  },
  schema::{Schema, SchemaError, SchemaErrors},
};

use super::Lowered;

/// Where a report stands and its code, by which it is said once: each instantiation of a generic
/// definition repeats its mistakes.
#[derive(Clone, Copy, PartialEq, Eq, PartialOrd, Ord)]
struct Said {
  /// Its source.
  source: u32,
  /// Where its span starts; `None` for a whole source.
  start: Option<usize>,
  /// Its code.
  code: &'static str,
}

impl Lowered<'_> {
  /// The schema, built of [`sdl`](Self::sdl) by the one builder there is,
  /// [`Schema::build`](crate::schema::Schema::build). `Err` with what GraphQL refuses, each under
  /// the schema builder's code and at the GraphQLx source, once for a place and a code; a text that
  /// does not parse, which is a fault of the lowering, is an
  /// [`UnsupportedInGraphql`](crate::graphqlx::DiagnosticKind::UnsupportedInGraphql).
  #[cfg_attr(docsrs, doc(cfg(feature = "graphql")))]
  pub fn schema(&self) -> Result<Schema, Diagnostics> {
    let document = Parser::with_parser::<
      GraphqlLexer<'_, str>,
      TypeSystemDocument<&str>,
      GraphqlErrors<&str>,
      _,
      GraphQL,
    >(type_system_document)
    .parse_str(self.sdl())
    .map_err(|errors: GraphqlErrors<&str>| {
      self.unreadable(
        errors
          .first()
          .map_or(0, |error: &GraphqlError<&str>| error.span().start()),
      )
    })?;
    Schema::build(&document).map_err(|errors: SchemaErrors| self.refused(&errors))
  }

  /// Where the text at `offset` comes from, or the whole of the first source before its first
  /// word.
  fn source_of(&self, offset: usize) -> Location {
    self.location(offset).unwrap_or_else(|| Location::entire(0))
  }

  /// The report of a text that could not be read at `offset`.
  fn unreadable(&self, offset: usize) -> Diagnostics {
    let kind = DiagnosticKind::UnsupportedInGraphql;
    let mut kept = Collector::new(self.ceiling);
    kept.report(
      Diagnostic::builder(kind.code(), self.source_of(offset))
        .primary_label(kind.title())
        .message("the text that this lowers to could not be read")
        .build(),
    );
    kept.finish()
  }

  /// What GraphQL's `errors` say of the GraphQLx source.
  fn refused(&self, errors: &SchemaErrors) -> Diagnostics {
    let mut kept = Collector::new(self.ceiling);
    let mut said: BTreeSet<Said> = BTreeSet::new();
    for error in errors.errors() {
      let error: &SchemaError = error;
      // A position in the builder's own definitions is none in this text.
      let at = if error.document() == 0 {
        self.source_of(error.span().start())
      } else {
        Location::entire(0)
      };
      let code = error.code();
      let new = said.insert(Said {
        source: at.source(),
        start: at.span().map(|span: SimpleSpan| span.start()),
        code: code.as_str(),
      });
      if !new {
        continue;
      }
      let mut report = Diagnostic::builder(code, at)
        .severity(error.severity())
        .message(format!("{error}, in the GraphQL that this lowers to"))
        .primary_label(error.kind().message());
      if error.related_document() == Some(0)
        && let (Some(related), Some(label)) = (error.related(), error.kind().related_label())
      {
        report = report.label(self.source_of(related.start()), label);
      }
      if let Some(help) = error.kind().help() {
        report = report.help(help);
      }
      kept.report(report.build());
    }
    if !errors.is_exhaustive() {
      kept.count_unlisted(1);
    }
    kept.finish()
  }
}
