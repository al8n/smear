use packvec::Utf8Bytes;
use smear_codegen_fixture::{
  Inline,
  interfaces::{
    Typename,
    interfaces::{
      Kept, Listing,
      code::Repo,
      nodes::{Node, NodeExt, NodeValue, Resource, ResourceExt},
      people::{Team, User},
    },
  },
};

fn text(text: &'static str) -> Utf8Bytes {
  Utf8Bytes::from_static(text)
}

fn user(id: &'static str) -> User {
  User::new(text(id), text("someone"))
}

fn repo(id: &'static str) -> Repo {
  Repo::new(text(id), text("/repo"), Inline(1))
}

fn id_of(node: &dyn Node) -> &str {
  node.id()
}

#[test]
fn a_trait_object_answers_for_each_type() {
  let nodes: Vec<Box<dyn Node>> = vec![Box::new(user("u")), Box::new(repo("r"))];
  let seen: Vec<_> = nodes
    .iter()
    .map(|node| (node.id(), node.name(), node.typename()))
    .collect();
  assert_eq!(seen, [("u", Some("someone"), "User"), ("r", None, "Repo")]);
}

#[test]
fn a_child_is_passed_where_its_parent_is_wanted() {
  let repo = repo("r").with_size(3);
  let resource: &dyn Resource = &repo;
  assert_eq!((resource.url(), resource.size()), ("/repo", Some(3)));
  assert_eq!(id_of(resource), "r");
  assert_eq!(repo.typename(), "Repo");
}

#[test]
fn a_value_holds_any_implementor() {
  let value = NodeExt::into_value(user("u"));
  assert_eq!((value.id(), value.typename()), ("u", "User"));
  assert_eq!(value.unwrap_user().name(), "someone");
  assert_eq!(<Repo as ResourceExt>::TYPENAME, "Repo");

  let inner = repo("inner").with_owner(Box::new(NodeValue::User(user("u"))));
  let outer = repo("outer").with_owner(Box::new(NodeExt::into_value(inner)));
  let printed = format!("{outer:?}");
  assert!(
    printed.contains("inner") && printed.contains("someone"),
    "{printed}"
  );
}

#[test]
fn a_trait_of_another_module_reads_a_type_of_the_schema() {
  let team = Team::new(vec![user("u")]);
  let listing: &dyn Listing = &team;
  assert_eq!(listing.users().len(), 1);
}

#[test]
fn a_marker_bounds_what_lists_it() {
  fn kept<T: Kept>(value: T) -> T {
    value
  }
  assert_eq!(kept(user("u")).id(), "u");
  assert_eq!(kept(3_u64), 3);
}
