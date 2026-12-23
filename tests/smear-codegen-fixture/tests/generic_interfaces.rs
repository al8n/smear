//! The `generic_interfaces` tree: traits with type parameters, bounds, and what implements them.

use packvec::Utf8Bytes;
use smear_codegen_fixture::generic_interfaces::generic_interfaces::{
  Board, BothIdValue, Chain, Coin, Count, CountI32NonNullValue, CountI32Value, Edge, EdgeExt,
  EdgeUserValue, Holder, Label, LinkI32Value, NamedValue, Node, Rack, Row, Shelf, Stand, Tag,
  Twice, User, UserEdge, Users,
};

fn user(id: &'static str) -> User {
  User::new(Utf8Bytes::from_static(id))
}

fn row(id: &'static str) -> Row<Option<User>> {
  Row::new(user(id), None, vec![user("other")])
}

/// The bound on the trait's own projection is known through `dyn`.
fn first(shelf: &dyn Shelf<Option<User>>) -> &str {
  Node::id(shelf.item())
}

fn node(edge: &dyn Edge<User>) -> &User {
  edge.node()
}

fn held<H: Holder<Option<User>>>(holder: &H) -> usize {
  holder.items().len() + usize::from(holder.maybe().is_some())
}

#[test]
fn a_generic_object_implements_a_generic_interface() {
  let row = row("a");
  assert_eq!(first(&row), "a");
  assert_eq!(held(&row), 1);
  let printed = format!("{:?}", row.clone());
  assert!(
    printed.contains("Row") && printed.contains("other"),
    "{printed}"
  );
}

#[test]
fn an_object_implements_one_instantiation() {
  assert_eq!(node(&UserEdge::new(user("b"))).id(), "b");
  let users = Users::new(user("c"), vec![user("d")]).with_maybe(user("e"));
  assert_eq!(held(&users), 2);
}

#[test]
fn an_object_of_two_instantiations_is_called_by_the_trait() {
  let twice = Twice::new().with_n(2);
  assert_eq!(<Twice as Count<i32>>::n(&twice), Some(2));
  let named = NamedValue::Twice(twice.clone());
  assert_eq!(Count::<Option<i32>>::n(&named), Some(2));

  let stand = Stand::new().with_count(twice);
  let lent = Rack::count(&stand).expect("a count");
  assert_eq!(lent.n(), Some(2));
}

#[test]
fn each_instantiation_has_its_own_enum() {
  let twice = || Twice::new().with_n(2);
  let board = Board::new()
    .with_one(CountI32Value::Twice(twice()))
    .with_other(CountI32NonNullValue::Twice(twice()))
    .with_both(BothIdValue::Label(Label::new().with_n(3)))
    .with_edge(UserEdge::new(user("b")).into_value());
  let one = board.one().expect("one");
  assert_eq!(Count::<Option<i32>>::n(one), Some(2));
  let other = board.other().expect("the other");
  assert_eq!(Count::<i32>::n(other), Some(2));
  let both = board.both().expect("both");
  assert_eq!(Count::<Option<Utf8Bytes>>::n(both), Some(3));
  let edge: &EdgeUserValue = board.edge().expect("an edge");
  assert_eq!(node(edge).id(), "b");
  assert_eq!(edge.clone().unwrap_user_edge().node().id(), "b");
}

#[test]
fn an_object_holds_the_enum_that_it_is_a_variant_of() {
  let link = |v, next: Option<Chain>| {
    let next = next.map(|next| Box::new(LinkI32Value::Chain(next)));
    Chain::new().with_v(v).maybe_with_next(next)
  };
  let chain = link(1, Some(link(2, Some(link(3, None)))));
  let printed = format!("{chain:?}");
  for v in ["Some(1)", "Some(2)", "Some(3)"] {
    assert!(printed.contains(v), "{printed}");
  }
}

#[test]
fn a_generic_scalar_has_the_impl_that_its_marker_asks_for() {
  fn tagged<T: Tag<Coin>>(_: &T) {}
  tagged(&smear_codegen_fixture::Inline(Coin::new().with_n(1)));
}
