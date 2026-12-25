use core::{
  cell::Cell,
  fmt, ptr,
  sync::atomic::{AtomicI32, AtomicUsize, Ordering},
};
use std::{
  collections::{BTreeMap, HashMap},
  sync::Arc,
  thread,
};

use super::{Held, Holds};
use crate::{Local, testing::in_both_kinds};

struct Money {
  cents: i32,
}

struct Product {
  name: String,
  price: Money,
  reviews: Vec<Option<Money>>,
}

fn tea() -> Product {
  Product {
    name: "tea".into(),
    price: Money { cents: 250 },
    reviews: vec![None, Some(Money { cents: 7 })],
  }
}

in_both_kinds! {
  a_part_is_the_place_in_the_whole,
  a_part_may_not_be_there,
  a_part_outlives_all_that_it_was_reached_by,
  the_last_part_drops_the_whole_and_drops_it_once,
  what_lives_for_ever_is_a_part,
  a_part_of_what_is_held_inside,
  a_part_may_have_no_size_of_its_own,
  the_entries_of_a_map_are_two_parts_each,
  what_changes_behind_a_reference_changes_for_all,
  a_value_of_any_alignment_and_of_no_size,
  it_prints_what_it_lends,
}

fn a_part_is_the_place_in_the_whole<K: Holds<Product>>() {
  let whole = Held::<_, K>::new(tea());
  let price = whole.clone().part(|product| &product.price);
  assert!(ptr::eq(price.get(), &whole.get().price));
  let cents = price.part(|price| &price.cents);
  assert!(ptr::eq(cents.get(), &whole.get().price.cents));
  // What is lent is the same place, for as long as the holder is borrowed.
  let name: &str = whole.lend().part(|product| &product.name).get();
  assert!(ptr::eq(name, &*whole.get().name));
}

fn a_part_may_not_be_there<K: Holds<Product>>() {
  fn second(product: &Product) -> Option<&Money> {
    product.reviews.get(1)?.as_ref()
  }
  let whole = Held::<_, K>::new(tea());
  let lent = whole.lend();
  assert_eq!(
    lent.try_part(second).map(|money| money.get().cents),
    Some(7)
  );
  assert!(lent.try_part(|product| product.reviews.get(2)).is_none());
  let none = whole.clone().try_part(|product| product.reviews.get(2));
  let second = whole.try_part(second);
  assert!(none.is_none() && second.is_some_and(|money| money.get().cents == 7));
}

fn a_part_outlives_all_that_it_was_reached_by<K: Holds<Vec<Product>>>() {
  let cents = {
    let list = Held::<_, K>::new(vec![tea(), tea()]);
    let product = list.try_part(|list| list.last()).unwrap();
    let price = product.part(|product| &product.price);
    price.lend().part(|price| &price.cents).keep()
  };
  // Its owner has moved in the meantime, and it is where it was.
  let moved = Box::new([cents.clone(), cents]);
  assert_eq!((*moved[0].get(), *moved[1].get()), (250, 250));
}

/// Counts how often it was dropped.
struct Counted(Arc<AtomicUsize>);

impl Drop for Counted {
  fn drop(&mut self) {
    self.0.fetch_add(1, Ordering::Relaxed);
  }
}

fn the_last_part_drops_the_whole_and_drops_it_once<K: Holds<(Product, Counted)>>() {
  let drops = Arc::new(AtomicUsize::new(0));
  let dropped = || drops.load(Ordering::Relaxed);
  let whole = Held::<_, K>::new((tea(), Counted(Arc::clone(&drops))));
  let product = whole.clone().part(|(product, _)| product);
  let (name, price) = (
    product.lend().part(|product| &product.name).keep(),
    product.part(|product| &product.price),
  );
  drop((whole, name));
  assert_eq!((dropped(), price.get().cents), (0, 250));
  drop(price);
  assert_eq!(dropped(), 1);
  // A part that is not there lets the whole go.
  let whole = Held::<_, K>::new((tea(), Counted(Arc::clone(&drops))));
  let none = whole.try_part(|(product, _)| product.reviews.get(2));
  assert_eq!((none.is_none(), dropped()), (true, 2));
}

fn what_lives_for_ever_is_a_part<K: Holds<()>>() {
  static MONEY: Money = Money { cents: 9 };
  let money = Held::<_, K>::new(()).part(|()| &MONEY);
  assert!(ptr::eq(money.get(), &MONEY));
}

fn a_part_of_what_is_held_inside<K: Holds<Money> + Holds<Vec<Held<Money, K>>>>() {
  let inner = Held::<_, K>::new(Money { cents: 3 });
  let outer = Held::<_, K>::new(vec![inner]);
  let cents = outer.part(|outer| &outer[0].get().cents);
  assert_eq!(*cents.get(), 3);
}

fn a_part_may_have_no_size_of_its_own<K: Holds<Product>>() {
  let whole = Held::<_, K>::new(tea());
  let lent = whole.lend();
  let text: Held<str, K> = lent.part(|product| &product.name[1..]).keep();
  let items: Held<[Option<Money>], K> = lent.part(|product| &product.reviews[1..]).keep();
  let shown = whole.part::<dyn fmt::Display>(|product| &product.price.cents);
  assert_eq!(
    (text.get(), items.get().len(), shown.get().to_string()),
    ("ea", 1, "250".to_owned())
  );
}

fn the_entries_of_a_map_are_two_parts_each<K>()
where
  K: Holds<HashMap<String, Money>> + Holds<BTreeMap<u8, Money>>,
{
  let stock = HashMap::from([("tea".to_owned(), Money { cents: 5 })]);
  let stock = Held::<_, K>::new(stock);
  let entries = stock.lend().entries();
  let entries: Vec<_> = entries
    .map(|(key, value)| (key.keep(), value.keep()))
    .collect();
  drop(stock);
  let [(key, value)] = &entries[..] else {
    panic!("one entry");
  };
  assert_eq!((&**key.get(), value.get().cents), ("tea", 5));

  let sorted = BTreeMap::from([(2, Money { cents: 20 }), (1, Money { cents: 10 })]);
  let sorted = Held::<_, K>::new(sorted);
  let entries = sorted.lend().entries();
  let entries: Vec<_> = entries
    .map(|(key, value)| (*key.get(), value.get().cents))
    .collect();
  assert_eq!(entries, [(1, 10), (2, 20)]);
}

fn what_changes_behind_a_reference_changes_for_all<K: Holds<(AtomicI32, u8)>>() {
  let whole = Held::<_, K>::new((AtomicI32::new(1), 5));
  let number = whole.clone().part(|whole| &whole.0);
  let beside = whole.clone().part(|whole| &whole.1);
  number.get().store(2, Ordering::Relaxed);
  let all = whole.get();
  assert_eq!((all.0.load(Ordering::Relaxed), *beside.get()), (2, 5));
  all.0.store(3, Ordering::Relaxed);
  assert_eq!(number.get().load(Ordering::Relaxed), 3);
}

#[repr(align(128))]
struct Wide(u8);

fn a_value_of_any_alignment_and_of_no_size<K: Holds<(u8, Wide)> + Holds<[u64; 0]>>() {
  let wide = Held::<_, K>::new((1, Wide(2)));
  let wide = wide.part(|(_, wide)| wide);
  let wide = wide.get();
  assert_eq!((wide.0, ptr::from_ref(wide).addr() % 128), (2, 0));
  let none = Held::<_, K>::new([0_u64; 0]);
  assert!(none.clone().get().is_empty());
}

fn it_prints_what_it_lends<K: Holds<Vec<i32>>>() {
  let list = Held::<_, K>::new(vec![1, 2]);
  assert_eq!(format!("{list:?} {:?}", list.lend()), "[1, 2] [1, 2]");
}

#[test]
fn a_part_crosses_threads_and_drops_the_whole_there() {
  let drops = Arc::new(AtomicUsize::new(0));
  let whole: Held<_> = Held::new((tea(), Counted(Arc::clone(&drops))));
  let price = whole.part(|(product, _)| &product.price);
  thread::scope(|scope| {
    // One thread shares it, and another has a clone of its own.
    scope.spawn(|| assert_eq!(price.get().cents, 250));
    let price = price.clone();
    scope.spawn(move || assert_eq!(price.get().cents, 250));
  });
  thread::spawn(move || drop(price)).join().unwrap();
  assert_eq!(drops.load(Ordering::Relaxed), 1);
}

#[test]
fn a_cell_of_a_local_program_is_changed_through_its_parts() {
  let whole: Held<_, Local> = Held::new((Cell::new(1), Cell::new(2)));
  let one = whole.clone().part(|whole| &whole.0);
  let two = whole.clone().part(|whole| &whole.1);
  one.get().set(two.get().replace(one.get().get()));
  assert_eq!((whole.get().0.get(), whole.get().1.get()), (2, 1));
}

#[test]
fn it_is_three_words_and_has_a_niche() {
  assert_eq!(size_of::<Held<u8>>(), 3 * size_of::<usize>());
  assert_eq!(size_of::<Option<Held<u8>>>(), size_of::<Held<u8>>());
}
