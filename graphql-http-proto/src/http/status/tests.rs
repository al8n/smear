use super::{Outcome, Status, of_outcome};
use crate::ResponseMedia::{self, GraphqlResponseJson, Json};

/// The code of each cell, and what its body is written as, under one media type.
fn cells(media: ResponseMedia) -> [(u16, Option<ResponseMedia>); 5] {
  [
    Outcome::NotWellFormed,
    Outcome::Refused,
    Outcome::Result,
    Outcome::MutationOverGet,
    Outcome::Unanswerable,
  ]
  .map(|outcome| {
    let cell = of_outcome(outcome, media);
    (cell.status.code(), cell.media)
  })
}

#[test]
fn every_outcome_has_its_cell() {
  assert_eq!(
    cells(GraphqlResponseJson),
    [
      (400, Some(Json)),
      (400, Some(GraphqlResponseJson)),
      (200, Some(GraphqlResponseJson)),
      (405, Some(Json)),
      (500, None),
    ]
  );
  assert_eq!(
    cells(Json),
    [
      (400, Some(Json)),
      (200, Some(Json)),
      (200, Some(Json)),
      (405, Some(Json)),
      (500, None),
    ]
  );
}

#[test]
fn a_mutation_over_get_names_the_method_that_would_do() {
  for media in [Json, GraphqlResponseJson] {
    let cell = of_outcome(Outcome::MutationOverGet, media);
    assert_eq!(cell.status, Status::METHOD_NOT_ALLOWED);
    let field = cell.field.unwrap();
    assert_eq!((field.name, field.value), ("Allow", &b"POST"[..]));
  }
}
