//! The `aliases` tree: a schema's aliases, named by Rust code.
#![allow(
  clippy::mutable_key_type,
  reason = "clippy takes packvec's text for a key that can change"
)]

use packvec::Utf8Bytes;
use smear_codegen_fixture::aliases::app::{self, Color, Found, Page, Query, User};

fn text(text: &'static str) -> Utf8Bytes {
  Utf8Bytes::from_static(text)
}

fn count(ids: &app::Ids) -> usize {
  ids.len()
}

/// No generated field names this instantiation as a type of its own.
fn first(users: &app::Users) -> &User {
  users.first()
}

#[test]
fn an_alias_is_the_type_a_field_holds() {
  let counts: app::Dict<Utf8Bytes, i32> = [(text("a"), 1)].into();
  let query = Query::new(vec![text("1"), text("2")], counts);
  let ids: app::Ids = query.one().to_vec();
  assert_eq!(count(&ids), 2);
  assert_eq!(query.counts().len(), 1);
  assert!(query.ids().is_none());
}

#[test]
fn an_alias_takes_its_arguments() {
  // It asks for an impl of `Nullness`, which the tree has for what `Page` is passed.
  let both: app::Both<Option<Color>> = [(Color::Red, None)].into();
  assert_eq!(both.get(&Color::Red), Some(&None));
  let named: app::Named = [(text("a"), Some(1))].into();
  assert_eq!(named.len(), 1);
  let same: app::Same<i32> = 3;
  assert_eq!(same, 3);
  let colors: app::color_map = vec![Color::Red];
  assert_eq!(colors, [Color::Red]);
}

#[test]
fn a_variant_is_named_by_the_alias() {
  let users: app::Users = Page::new(User::new(text("1")), None);
  assert_eq!(first(&users).id(), "1");
  assert!(Found::Users(users).is_users());
}
