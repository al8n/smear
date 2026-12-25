use packvec::Utf8Bytes;
use smear_codegen_fixture::unions::unions::{Edge, Either, Page, Repo, SearchResult, Shelf, User};

fn user(name: &'static str) -> User {
  User::new(Utf8Bytes::from_static(name))
}

fn repo(url: &'static str) -> Repo {
  Repo::new(Utf8Bytes::from_static(url))
}

#[test]
fn a_union_holds_itself_through_an_object() {
  let inner = repo("/inner").with_last(Box::new(SearchResult::User(user("someone"))));
  let outer = repo("/outer").with_last(Box::new(SearchResult::Repo(inner)));
  let printed = format!("{:?}", SearchResult::Repo(outer.clone()));
  assert!(
    printed.contains("/inner") && printed.contains("someone"),
    "{printed}"
  );
  let last = outer.last().expect("a result");
  assert!(last.is_repo());
  assert_eq!(last.unwrap_repo_ref().url(), "/inner");
}

#[test]
fn a_generic_union_holds_what_is_never_null() {
  // A parameter that is never read as it stands is the non-null type, and one read both ways has its
  // argument's nullness.
  let pair: Either<User, Repo> = Either::A(user("someone"));
  let edge: Edge<Option<User>> = Edge::PageA(Page::new(user("first"), None));
  let shelf = Shelf::new(pair, edge);
  assert!(shelf.pair().is_a());
  assert_eq!(shelf.pair().unwrap_a_ref().name(), "someone");
  assert_eq!(shelf.edge().unwrap_page_a_ref().first().name(), "first");
  let printed = format!("{shelf:?}");
  assert!(
    printed.contains("someone") && printed.contains("first"),
    "{printed}"
  );
}

#[test]
fn a_variant_is_taken_out() {
  let hit = SearchResult::User(user("someone"));
  let hit = hit.try_unwrap_repo().expect_err("a user");
  assert_eq!(hit.unwrap_user().name(), "someone");
}
