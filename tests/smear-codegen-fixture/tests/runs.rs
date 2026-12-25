use packvec::Utf8Bytes;
use smear_codegen_fixture::{
  api::{
    self,
    app::{Paint, Parcel, Shipment, TitledValue},
  },
  facts_types::Cents,
  rows::{
    self,
    app::{
      Author, AuthorRef, Bill, Billable, Charge, Color, Fee, Links, Money, Post, PostFilter,
      Priced, PricedValue, Range, Upto,
    },
  },
};

fn text(text: &'static str) -> Utf8Bytes {
  Utf8Bytes::from_static(text)
}

fn post() -> Post {
  Post::new(
    text("p"),
    text("P"),
    AuthorRef(7),
    Color::Green,
    Range::new(1, 5_000_000_000),
  )
}

#[test]
fn a_held_type_is_read_by_copy() {
  let post = post();
  let author: AuthorRef = post.author();
  assert_eq!(author, AuthorRef(7));
  assert_eq!(post.author(), author);
}

#[test]
fn an_item_has_the_members_the_plan_keeps() {
  // Each is all that its `new` takes.
  let _: Links = Links::new();
  assert_eq!(Author::new(text("a"), text("A")).id(), "a");
}

#[test]
fn a_named_tree_takes_the_non_null_type() {
  let upto: Upto<Utf8Bytes> = Upto::new(text("z"));
  let filter = PostFilter::new().with_ids(upto);
  assert_eq!(filter.ids().map(|upto| upto.max().as_str()), Some("z"));
  let number: Upto = Upto::new(3);
  assert_eq!(number.max(), &3);
}

#[test]
fn a_post_of_one_tree_becomes_one_of_the_other() {
  let author = api::app::Author::new(text("a"), text("A"), Vec::new());
  let post = api::app::Post::from((post(), (author, None)));
  assert_eq!((post.id(), post.author().id()), ("p", "a"));
  // One type in both trees, and as its own owner made it.
  assert_eq!(post.color(), Color::Green);
  let range: &Range = post.range();
  assert_eq!(range.max(), 5_000_000_000_i64);
}

#[test]
fn an_item_holds_what_the_other_tree_wrote() {
  let paint = Paint::new().with_least(Upto::new(3));
  assert_eq!(paint.c(), Some(Color::Green));
  assert_eq!(paint.least().map(|upto| *upto.max()), Some(3));
}

#[test]
fn a_found_interface_is_one_in_both_trees() {
  let row = post()
    .with_charge(Charge::Fee(Fee::new(5, 2)))
    .with_priced(PricedValue::Money(Money::new(3)));
  let author = api::app::Author::new(text("a"), text("A"), Vec::new());
  let whole = api::app::Post::from((row, (author, None)));
  let Some(Charge::Fee(fee)) = whole.charge() else {
    panic!("another charge");
  };
  let lent: &dyn Priced = fee;
  assert_eq!((lent.cents(), fee.rate()), (5, 2));
  assert_eq!(whole.priced().map(Priced::cents), Some(3));
}

#[test]
fn each_tree_has_the_interface_it_writes() {
  // The tree that holds an `Author` as another type has the trait and its impls, and no enum of them.
  let author = Author::new(text("a"), text("A"));
  let of_rows: &dyn rows::app::Titled = &author;
  assert_eq!(of_rows.title(), "A");
  let author = api::app::Author::new(text("a"), text("B"), Vec::new());
  let of_api: &dyn api::app::Titled = &TitledValue::Author(author);
  assert_eq!(of_api.title(), "B");
}

/// That a type has the one impl of the marker.
fn billable<T: Billable>(_: &T) {}

#[test]
fn a_found_marker_bounds_a_type_of_the_other_tree() {
  let shipment = Shipment::new()
    .with_parcel(Bill::new(Parcel::new(3)))
    .with_coin(Bill::new(Cents(4)))
    .with_cents(Bill::new(Cents(5)));
  let parcel = shipment.parcel().expect("a parcel");
  billable(parcel.item());
  assert_eq!(parcel.item().size(), 3);
  assert_eq!(shipment.coin().map(|coin| coin.item().0), Some(4));
  billable(&Cents(6));
}

#[test]
fn two_records_tell_one_member() {
  use api::app::{Subject, same};
  let author = || api::app::Author::new(text("a"), text("A"), Vec::new());
  let whole = Subject::Post(api::app::Post::from((post(), (author(), None))));
  assert!(same(&rows::app::Subject::Post(post()), &whole));
  assert!(!same(&rows::app::Subject::Author(AuthorRef(7)), &whole));
  let whole = Subject::Author(author());
  assert!(same(&rows::app::Subject::Author(AuthorRef(7)), &whole));
}
