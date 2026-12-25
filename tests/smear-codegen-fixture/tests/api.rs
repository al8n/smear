use std::collections::{BTreeMap, HashMap};

use packvec::Utf8Bytes;
use smear_codegen_fixture::app::app::{
  CycleA, CycleB, Filter, Node, Params, Pick, User, Wrapper,
  models::{Priority, Status},
};

fn sample_user() -> User {
  User::new(
    Utf8Bytes::from_static("u1"),
    Utf8Bytes::from_static("alice"),
    true,
    vec![Utf8Bytes::from_static("admin")],
    Status::InProgress,
    HashMap::new(),
    BTreeMap::new(),
  )
}

#[test]
fn a_struct_is_built_read_and_changed() {
  let mut user = sample_user();
  assert_eq!(user.id(), "u1");
  assert_eq!(user.name(), "alice");
  assert_eq!(user.name_ref().as_str(), "alice");

  user.set_name(Utf8Bytes::from_static("bob"));
  assert_eq!(user.name(), "bob");

  *user.name_mut() = Utf8Bytes::from_static("carol");
  assert_eq!(user.name(), "carol");

  *user.name_ref_mut() = Utf8Bytes::from_static("dave");
  assert_eq!(user.name(), "dave");

  user.update_name(|n| *n = Utf8Bytes::from_static("eve"));
  assert_eq!(user.name(), "eve");

  let taken = user.take_name();
  assert_eq!(taken.as_str(), "eve");
  assert_eq!(user.name(), "");

  let built = user.with_name(Utf8Bytes::from_static("frank"));
  assert_eq!(built.into_name().as_str(), "frank");
}

#[test]
fn a_list_field_takes_its_rows() {
  let mut user = sample_user().with_tag(Utf8Bytes::from_static("rust"));
  user.push_tag(Utf8Bytes::from_static("graphql"));

  assert_eq!(user.tags_len(), 3);
  assert!(!user.tags_is_empty());
  assert!(user.contains_tag(&Utf8Bytes::from_static("rust")));
  assert!(!user.contains_tag(&Utf8Bytes::from_static("missing")));

  let collected: Vec<&str> = user.tags_iter().map(Utf8Bytes::as_str).collect();
  assert_eq!(collected, ["admin", "rust", "graphql"]);

  assert_eq!(
    user.pop_tag().as_ref().map(Utf8Bytes::as_str),
    Some("graphql")
  );
  assert_eq!(user.tags_len(), 2);
}

#[test]
fn an_optional_field_takes_maybe_and_clear() {
  let mut user = sample_user();
  assert_eq!(user.nickname(), None);

  user.maybe_set_nickname(Some(Utf8Bytes::from_static("ali")));
  assert_eq!(user.nickname(), Some("ali"));

  user.clear_nickname();
  assert_eq!(user.nickname(), None);

  let mut user = user.maybe_with_nickname(Some(Utf8Bytes::from_static("ace")));
  assert_eq!(
    user.take_nickname().as_ref().map(Utf8Bytes::as_str),
    Some("ace")
  );
  assert_eq!(user.nickname(), None);

  let user = user
    .with_nickname(Utf8Bytes::from_static("zen"))
    .without_nickname();
  assert_eq!(user.nickname(), None);
}

#[test]
fn a_bool_field_toggles() {
  let mut user = sample_user();
  assert!(user.active());

  user.toggle_active();
  assert!(!user.active());

  user.set_active_if(true);
  assert!(user.active());

  user.clear_active();
  assert!(!user.active());

  let user = user.with_active_if(true);
  assert!(user.active());
}

#[test]
fn an_enum_names_itself() {
  assert_eq!(Status::InProgress.as_str(), "IN_PROGRESS");
  assert!(Status::InProgress.is_in_progress());
  assert!(!Status::InProgress.is_done());
  assert_eq!(Status::Done.as_str(), "DONE");
  assert!(Status::Done.is_done());

  assert!(Priority::Low < Priority::Medium);
  assert!(Priority::Medium < Priority::High);
}

#[test]
fn a_one_of_holds_its_variant_and_its_box() {
  let pick = Pick::Id(Utf8Bytes::from_static("42"));
  assert!(pick.is_id());
  assert!(!pick.is_name());
  assert_eq!(pick.unwrap_id_ref().as_str(), "42");
  let pick = pick.try_unwrap_name().expect_err("variant is Id");
  assert_eq!(pick.unwrap_id().as_str(), "42");

  let filter = Filter::Not(Box::new(Filter::Eq(Utf8Bytes::from_static("hello"))));
  assert!(filter.is_not());
  assert_eq!(filter.unwrap_not_ref().unwrap_eq_ref().as_str(), "hello");
}

#[test]
fn a_cycle_is_boxed() {
  let tail = Node::new(2);
  let head = Node::new(1).with_next(Box::new(tail));
  assert_eq!(head.value(), 1);
  assert_eq!(head.next().map(Node::value), Some(2));

  let a = CycleA::new(CycleB::new());
  let b = CycleB::new().with_a(Box::new(a));
  assert!(b.a().is_some());
}

#[test]
fn new_starts_every_default() {
  let p = Params::new(1);
  assert_eq!(p.a(), Some(3));
  assert_eq!(p.b(), 1);
  assert_eq!(p.c(), None);
  assert_eq!(p.custom(), Some(7));

  let w = Wrapper::new();
  assert_eq!(w.params().a(), Some(3));
  assert_eq!(w.params().b(), 1);
  assert_eq!(w.params().c(), None);
  assert_eq!(w.params().custom(), Some(5));
  assert_eq!(
    w.defaults().get(&Utf8Bytes::from_static("alpha")),
    Some(&Some(10))
  );
  assert_eq!(
    w.defaults().get(&Utf8Bytes::from_static("beta")),
    Some(&None)
  );
  assert!(w.pick().is_id());
  assert_eq!(w.pick().unwrap_id_ref().as_str(), "7");
  assert!(w.filter().is_not());
  assert_eq!(w.filter().unwrap_not_ref().unwrap_eq_ref().as_str(), "x");
}

#[test]
fn a_map_field_is_reached_through_its_storage() {
  let mut user = sample_user();
  user
    .scores_ref_mut()
    .insert(Utf8Bytes::from_static("math"), 99);
  assert_eq!(
    user.scores().get(&Utf8Bytes::from_static("math")),
    Some(&99)
  );
}

#[test]
fn a_directive_states_a_fields_default() {
  let settings = smear_codegen_fixture::app::app::PageSettings::new(Utf8Bytes::from_static("a"));
  assert_eq!(settings.limit(), 10);
  assert_eq!(settings.order().len(), 1);
}
