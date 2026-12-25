use super::{Outcome, Status, of_outcome};
use crate::{ResponseMedia, http::negotiate::Media};

const JSON: Media = Media::Json(ResponseMedia::Json);
const GRAPHQL: Media = Media::Json(ResponseMedia::GraphqlResponseJson);
const EXACT: Media = Media::EventStream { exact: true };
const LOOSE: Media = Media::EventStream { exact: false };

/// The code of each cell, and what its body is written as, under one media type.
fn cells(media: Media) -> [(u16, Option<Media>); 8] {
  [
    Outcome::NotWellFormed,
    Outcome::Unparsed,
    Outcome::Invalid,
    Outcome::NoOperation,
    Outcome::BadVariables,
    Outcome::Result { has_errors: false },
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
  let bad = (400, Some(JSON));
  let method = (405, Some(JSON));
  let failed = (500, None);
  for (media, refused) in [(GRAPHQL, 400), (JSON, 200)] {
    let refused = (refused, Some(media));
    let result = (200, Some(media));
    assert_eq!(
      cells(media),
      [
        bad, refused, refused, refused, refused, result, method, failed
      ]
    );
  }
  let exact = (200, Some(EXACT));
  assert_eq!(
    cells(EXACT),
    [bad, bad, exact, bad, exact, exact, method, failed]
  );
  let loose = (200, Some(LOOSE));
  assert_eq!(
    cells(LOOSE),
    [bad, bad, bad, bad, loose, loose, method, failed]
  );
}

#[test]
fn a_mutation_over_get_names_the_method_that_would_do() {
  for media in [JSON, GRAPHQL, EXACT, LOOSE] {
    let cell = of_outcome(Outcome::MutationOverGet, media);
    assert_eq!(cell.status, Status::METHOD_NOT_ALLOWED);
    let field = cell.field.unwrap();
    assert_eq!((field.name, field.value), ("Allow", &b"POST"[..]));
  }
}
