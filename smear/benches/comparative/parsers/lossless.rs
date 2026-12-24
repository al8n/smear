//! The lossless pair: smear's lossless tree against `apollo-parser`'s.

use std::hint::black_box;

use smear::parser::graphql::{kinds::SyntaxKind, lossless};
use tokora::emitter::Severity;

use super::{Counts, Subject, ast};

fn refused(parse: &lossless::Parse) -> bool {
  parse
    .diagnostics()
    .iter()
    .any(|diagnostic| diagnostic.severity() == Severity::Error)
}

fn executable(source: &str) -> bool {
  let parsed = lossless::parse_executable_document(source);
  let accepted = !refused(&parsed);
  drop(black_box(parsed));
  accepted
}

fn type_system(source: &str) -> bool {
  let parsed = lossless::parse_type_system_document(source);
  let accepted = !refused(&parsed);
  drop(black_box(parsed));
  accepted
}

fn counts(parse: &lossless::Parse) -> Result<Counts, String> {
  if refused(parse) {
    return Err(format!("{:?}", parse.diagnostics().first()));
  }
  let root = parse.syntax();
  let definitions = root
    .children()
    .find(|node| {
      matches!(
        node.kind(),
        SyntaxKind::Document | SyntaxKind::ExecutableDocument | SyntaxKind::TypeSystemDocument
      )
    })
    .map_or(0, |document| document.children().count());
  let fields = root
    .descendants()
    .filter(|node| match node.kind() {
      SyntaxKind::Field | SyntaxKind::FieldDefinition => true,
      SyntaxKind::InputValueDefinition => node
        .parent()
        .is_some_and(|parent| parent.kind() == SyntaxKind::InputFieldsDefinition),
      _ => false,
    })
    .count();
  Ok(Counts {
    definitions,
    fields: Some(fields),
  })
}

fn check_executable(source: &str) -> Result<Counts, String> {
  counts(&lossless::parse_executable_document(source))
}

fn check_type_system(source: &str) -> Result<Counts, String> {
  counts(&lossless::parse_type_system_document(source))
}

/// smear first.
pub const EXECUTABLE: &[Subject] = &[
  Subject {
    name: "smear-lossless",
    parse: executable,
    check: check_executable,
  },
  ast::APOLLO_PARSER,
];

/// smear first.
pub const TYPE_SYSTEM: &[Subject] = &[
  Subject {
    name: "smear-lossless",
    parse: type_system,
    check: check_type_system,
  },
  ast::APOLLO_PARSER,
];
