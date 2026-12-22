use core::time::Duration;

use packvec::Utf8Bytes;
use smear_codegen_fixture::borrowed::borrowed::{Filter, Uses, Wrap};
use smear_codegen_ops::schema::ops::{Each, Equal, Order, Slot, Test, text::Like};
use vitrina::Presence;

#[test]
fn a_tree_names_the_items_of_another_crate() {
  let second = Duration::from_secs(1);
  let filter = Filter::new(Slot::new(Some(3)));
  assert_eq!(filter.order(), Some(Order::Desc));
  assert_eq!(filter.slot().value(), &Some(3));
  assert!(filter.at().is_none());
  assert!(filter.test().is_absent());

  let filter = filter
    .with_at(Equal::new(second).with_any(vec![second]))
    .with_order(Order::Asc)
    .with_like(Like::new(Utf8Bytes::from_static("a%")))
    .with_test(Test::new().with_eq(second));
  let at: &Equal<Duration> = filter.at().expect("it was set");
  assert_eq!(at.eq(), &second);
  assert_eq!(at.any(), Some(&[second][..]));
  assert_eq!(filter.order(), Some(Order::Asc));
  assert_eq!(filter.like().map(Like::pattern), Some("a%"));
  let Presence::Value(test) = filter.test() else {
    panic!("it was set");
  };
  assert_eq!(test.eq(), Presence::Value(&second));
  assert!(test.any().is_absent());

  let every = Filter::new(Slot::new(None)).with_all(Box::new(Each::new(filter)));
  let all = every.all().expect("it was set");
  assert!(all.all().at().is_some());
}

#[test]
fn a_parameter_passed_on_is_its_non_null_type() {
  let second = Duration::from_secs(1);
  let wrap: Wrap<Option<Duration>> = Wrap::new(Equal::new(second));
  let uses = Uses::new().with_w(wrap);
  assert_eq!(uses.w().map(|wrap| wrap.eq().eq()), Some(&second));
}
